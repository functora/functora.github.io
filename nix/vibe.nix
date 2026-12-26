# Sandboxed opencode environment with tailscale-only connectivity.
#
# services.functora.vibeServer: headless "vibe-server" sandbox running
#   `opencode serve` as a systemd user service, also joining the tailnet as
#   the server node.
# services.functora.vibeClient: interactive "vibe-client" sandbox (alacritty +
#   tmux) whose `opencode` binary is a thin client attaching to the server
#   node.
#
# Both variants run their own tailscaled in userspace-networking mode inside
# their own network namespace, so no port is forwarded into or out of the host
# network and the sandbox restrictions (pasta isolate) stay unchanged.
{
  config,
  lib,
  pkgs,
  ...
}: let
  unst = import ./nixpkgs-unstable.nix;
  commonBridge = import ./common-bridge.nix {inherit pkgs;};
  agentsMd = ../AGENTS.md;
  nixLd = pkgs.nix-ld;
  gpu = import ./gpu.nix;
  nixLdLibraryPath = lib.makeLibraryPath [
    pkgs.glibc
    pkgs.stdenv.cc.cc.lib
    pkgs.zlib
    pkgs.openssl
    pkgs.libffi
  ];

  #
  # functora-opencode plugin (OpenCode V2 API). One package that provides the
  # desktop audio notification, the ntfy.sh mobile notification and the
  # per-session /auto-continue-enable and /auto-continue-disable commands. With
  # auto-continue enabled the notifications only fire when the task finishes or
  # waits for user input, and a failed "continue" delivery is retried with
  # exponential backoff capped at one hour.
  #
  # The plugin itself is loaded by opencode from the plugins directory listed in
  # the global configuration (see the overlay below). This derivation builds
  # and tests the same sources deterministically; @opencode/plugin is provided
  # by the OpenCode host runtime and must not be vendored.
  #
  functoraOpencodePluginVersion = "1.0.0";

  functoraOpencodePluginSrc = lib.cleanSourceWith {
    src = ../pub/functora-opencode;
    filter = path: _type: let
      name = baseNameOf (toString path);
    in
      name != "dist" && name != "node_modules" && name != "result";
  };

  functoraNodeTypesSrc = pkgs.fetchurl {
    url = "https://registry.npmjs.org/@types/node/-/node-25.2.3.tgz";
    sha256 = "0h4vwj599h7fwivdj6icmwidbss0c240q37qhpj0z1lif2iqs2qq";
  };

  functoraOpencodePlugin = pkgs.stdenv.mkDerivation {
    name = "functora-opencode-${functoraOpencodePluginVersion}";
    src = functoraOpencodePluginSrc;
    nativeBuildInputs = [pkgs.typescript pkgs.nodejs];
    doCheck = true;

    buildPhase = ''
      mkdir -p node_modules/@types/node
      ${pkgs.gnutar}/bin/tar -xzf ${functoraNodeTypesSrc} --strip-components=1 \
        -C node_modules/@types/node
      ${pkgs.typescript}/bin/tsc -p tsconfig.json
    '';

    checkPhase = ''
      ${pkgs.nodejs}/bin/node --test tests/*.test.mjs
    '';

    installPhase = ''
      mkdir -p $out/dist
      cp -r dist/* $out/dist
      printf '{"name":"functora-opencode","version":"%s","type":"module","private":true,"exports":{".":"./dist/index.js"}}\n' \
        "${functoraOpencodePluginVersion}" > $out/package.json
    '';
  };

  opencodeGoalPluginVersion = "1.4.0";

  opencodeGoalPlugin = pkgs.fetchzip {
    name = "opencode-goal-${opencodeGoalPluginVersion}";
    url = "https://registry.npmjs.org/@bybrawe/opencode-goal/-/opencode-goal-${opencodeGoalPluginVersion}.tgz";
    hash = "sha512-qREooX2OJFVF+dig6DOOVrcVbMz7hOYLW4lkhzf9Tn7rVzg5VYoucaLzmUNoeBelZXWL3LAe9AuG7vElgWDa+A==";
    stripRoot = true;
  };

  loopbackAddress = "127.0.0.1";
  opencodePort = 4096;
  tailscaleProxyPort = 1055;
  tailscaleProxyListenAddress = "${loopbackAddress}:${toString tailscaleProxyPort}";
  tailscaleProxyUrl = "http://${loopbackAddress}:${toString tailscaleProxyPort}";
  noProxyHosts = "localhost,127.0.0.1,::1";

  sleepBin = "${pkgs.coreutils}/bin/sleep";
  waitAttempts = 100;
  waitIntervalSeconds = "0.1";
  omnirouteReadyTimeoutSeconds = 120;
  router9ReadyTimeoutSeconds = 120;
  tailscaleUpTimeout = "60s";

  secretsRelativePath = ".config/vibe/secrets";
  secretsDir = "$HOME/${secretsRelativePath}";
  serverAuthKeyFile = "${secretsDir}/TS_SERVER_AUTHKEY";
  clientAuthKeyFile = "${secretsDir}/TS_CLIENT_AUTHKEY";
  opencodePasswordFile = "${secretsDir}/OPENCODE_SERVER_PASSWORD";
  ntfyTopicFile = "${secretsDir}/NTFY_TOPIC";
  tailscaledSocketName = "tailscaled.sock";

  requireSecretFile = secretPath: ''
    if [ ! -r "${secretPath}" ] || [ ! -s "${secretPath}" ]; then
      echo "vibe: missing, unreadable, or empty secret file: ${secretPath}" >&2
      exit 1
    fi
  '';

  secretPreflight = authKeyFile:
    requireSecretFile authKeyFile + requireSecretFile opencodePasswordFile;

  ntfyEnabled = config.services.functora.vibeServer.enable && config.services.functora.vibeNtfy.enable;

  ntfyPreflight = lib.optionalString ntfyEnabled (requireSecretFile ntfyTopicFile);

  #
  # The local Strata server. It answers on a Unix socket in its own home
  # directory (nix/strata.nix owns the socket and declares the options read
  # here; nix/configuration.nix imports both modules). The Vibe server sandbox
  # mounts that directory under the Strata server's name and bridges the socket
  # to a loopback port, which is the endpoint opencode's provider talks to.
  #
  strata = config.services.functora.strata;
  strataSocketPath = strata.socketPath;
  strataSocketDir = builtins.dirOf strataSocketPath;

  #
  # The local OmniRoute gateway. It answers on a Unix socket in its dedicated
  # host runtime directory (nix/omniroute.nix owns the socket and declares the
  # options read here; nix/configuration.nix imports both modules). The Vibe
  # server sandbox mounts only that runtime directory at a dedicated consumer
  # path and bridges the socket to a loopback port, which is the endpoint
  # opencode's provider talks to. The gateway database and credentials stay
  # outside this sandbox.
  #
  omniroute = config.services.functora.omniroute;
  omnirouteRuntimePath = omniroute.runtimePath;
  omnirouteSocketPath = omniroute.socketPath;
  omnirouteSocketDir = builtins.dirOf omnirouteSocketPath;

  #
  # The local router9 gateway. It answers on a Unix socket in its dedicated
  # host runtime directory (nix/router9.nix owns the socket and declares the
  # options read here; nix/configuration.nix imports both modules). The Vibe
  # server sandbox mounts only that runtime directory at a dedicated consumer
  # path and bridges the socket to a loopback port, which is the endpoint
  # opencode's provider talks to. The gateway database and credentials stay
  # outside this sandbox.
  #
  router9 = config.services.functora.router9;
  router9RuntimePath = router9.runtimePath;
  router9SocketPath = router9.socketPath;
  router9SocketDir = builtins.dirOf router9SocketPath;

  #
  # The global opencode config of the sandboxes. nix/opencode-config.nix owns
  # the complete configuration; provider endpoints come from the modules that
  # own the corresponding services.
  #
  llamaCppBaseURL = "http://localhost:${toString config.services.llama-cpp.port}";
  opencodeConfig = pkgs.writeText "opencode.jsonc" (builtins.toJSON (import ./opencode-config.nix {
    inherit llamaCppBaseURL;
    strata =
      if strata.enable
      then {
        model = strata.model;
        baseURL = strata.apiBaseURL;
        contextLimit = strata.contextLimit;
      }
      else null;
    omniroute =
      if omniroute.enable
      then {
        model = omniroute.model;
        baseURL = omniroute.apiBaseURL;
        discovery =
          if builtins.compareVersions unst.opencode.version "2.6.0" >= 0
          then {format = "openai";}
          else null;
      }
      else null;
    router9 =
      if router9.enable
      then {
        model = router9.model;
        baseURL = router9.apiBaseURL;
        discovery =
          if builtins.compareVersions unst.opencode.version "2.6.0" >= 0
          then {format = "openai";}
          else null;
      }
      else null;
  }));

  functoraOpencodeJson = pkgs.writeText "functora-opencode.json" (builtins.toJSON {
    notify = {
      enabled = true;
      command = "notify-user";
    };
    ntfy = {
      enabled = true;
      server = "https://ntfy.sh";
      topic = "{file:~/${secretsRelativePath}/NTFY_TOPIC}";
      priority = "default";
      deeplink = "opencodemobile://session/{sessionID}?project={projectPath}";
    };
    events = {
      "session.execution.succeeded" = {enabled = true;};
      "session.execution.failed" = {enabled = true;};
      "session.execution.interrupted" = {enabled = true;};
      "permission.asked" = {enabled = true;};
      "form.created" = {enabled = true;};
      "session.idle" = {enabled = true;};
    };
    autoContinue = {
      retry = {
        initialDelayMs = 5000;
        factor = 2;
        maxDelayMs = 3600000;
      };
    };
  });

  opencodePasswordScript = ''
    ${requireSecretFile opencodePasswordFile}
    unset OPENCODE_PASSWORD OPENCODE_SERVER_PASSWORD
    opencode_password="$(<"${opencodePasswordFile}")"
    if [ -z "$opencode_password" ]; then
      echo "vibe: empty secret file: ${opencodePasswordFile}" >&2
      exit 1
    fi
    export OPENCODE_SERVER_PASSWORD="$opencode_password"
  '';

  mkTailscaleUpCommand = {
    hostname,
    timeout ? null,
  }: let
    timeoutArg = lib.optionalString (timeout != null) " --timeout=${timeout}";
  in ''tailscale --socket="$tailscaled_socket" up --auth-key="$tailscale_auth_key" --hostname="${hostname}" --accept-dns=false${timeoutArg}'';

  mkTailscaledScript = {
    authKeyFile,
    stateDir,
    hostname,
    block ? true,
    extraCleanup ? "",
  }: let
    upCommand =
      if block
      then ''
        if ! ${mkTailscaleUpCommand {
          inherit hostname;
          timeout = tailscaleUpTimeout;
        }}; then
          echo "vibe: tailscale up failed" >&2
          exit 1
        fi
      ''
      else ''
        ${mkTailscaleUpCommand {inherit hostname;}} &
      '';
  in ''
    tailscale_state_dir="${stateDir}"
    ${pkgs.coreutils}/bin/mkdir -p "$tailscale_state_dir"
    tailscaled_socket="$tailscale_state_dir/${tailscaledSocketName}"

    ${lib.optionalString block ''
      if [ -S "$tailscaled_socket" ] && ! tailscale --socket="$tailscaled_socket" status >/dev/null 2>&1; then
        echo "vibe: removing stale tailscaled socket: $tailscaled_socket" >&2
        ${pkgs.coreutils}/bin/rm -f "$tailscaled_socket"
      fi
    ''}

    tailscaled \
      --tun=userspace-networking \
      --statedir="$tailscale_state_dir" \
      --socket="$tailscaled_socket" \
      --socks5-server=${tailscaleProxyListenAddress} \
      --outbound-http-proxy-listen=${tailscaleProxyListenAddress} &
    tailscaled_pid=$!

    cleanup() {
      kill "$tailscaled_pid" 2>/dev/null || true
      ${extraCleanup}
    }
    trap cleanup EXIT
    trap 'cleanup; exit 143' TERM INT

    for ((attempt = 0; attempt < ${toString waitAttempts}; attempt++)); do
      if [ -S "$tailscaled_socket" ]; then
        break
      fi
      ${sleepBin} ${waitIntervalSeconds}
    done

    tailscale_auth_key="$(<"${authKeyFile}")"
    if [ -z "$tailscale_auth_key" ]; then
      echo "vibe: empty secret file: ${authKeyFile}" >&2
      exit 1
    fi

    ${upCommand}
  '';

  mkRuntimeInputs = server:
    (with pkgs; [
      (import ./../pub/vi/nix/default.nix {})
      fontconfig
      busybox
      findutils
      procps
      gnutar
      bash
      curl
      wget
      git
      gcc
      ripgrep
      alacritty
      xdg-utils
      tmux
      nix
      direnv
      nix-direnv
      asciinema
      asciinema-agg
      tailscale
      (
        if server
        then unst.opencode
        else opencodeClient
      )
      #
      # Plugins
      #
      functoraOpencodePlugin
      (writeShellApplication {
        name = "notify-user";
        text = ''
          # The desktop session's LD_LIBRARY_PATH overrides the RUNPATH of the
          # pinned Nix mpv and breaks its audio libraries with glibc mismatches.
          unset LD_LIBRARY_PATH
          for _ in 1 2 3; do
            ${pkgs.mpv}/bin/mpv \
              "${pkgs.sound-theme-freedesktop}/share/sounds/freedesktop/stereo/complete.oga"
          done
        '';
      })
      #
      # Web
      #
      chromium
      qutebrowser
      playwright
      playwright-test
      cloudflared
      #
      # Scripting
      #
      uv
      nodejs
      python3Minimal
      nixLd
      #
      sleek
      prettier
      html-tidy
      alejandra
      topiary
      taplo
    ]);

  serverHostname = "vibe-server";
  serverStateDir = "$HOME/.local/state/tailscale/server";

  serverProxyEnvClear = ''
    unset HTTP_PROXY HTTPS_PROXY ALL_PROXY http_proxy https_proxy all_proxy NO_PROXY no_proxy
  '';

  proxyExports = ''
    export HTTP_PROXY="${tailscaleProxyUrl}"
    export ALL_PROXY="${tailscaleProxyUrl}"
    export HTTPS_PROXY="${tailscaleProxyUrl}"
    export http_proxy="${tailscaleProxyUrl}"
    export all_proxy="${tailscaleProxyUrl}"
    export https_proxy="${tailscaleProxyUrl}"
    export NO_PROXY="${noProxyHosts}"
    export no_proxy="${noProxyHosts}"
  '';

  ntfyEgress = lib.optionalString ntfyEnabled proxyExports;

  # The bridge from the Strata socket to the loopback port opencode talks to.
  # The socket appears when the Strata sandbox starts, which may be after this
  # one, so the bridge waits for it before it starts.
  strataBridgeStart = lib.optionalString strata.enable ''
    strata_bridge_pid=""
    strata_bridge_socket="$HOME/${strataSocketPath}"
    strata_bridge_cleanup() {
      if [ -n "$strata_bridge_pid" ]; then
        kill "$strata_bridge_pid" 2>/dev/null || true
        wait "$strata_bridge_pid" 2>/dev/null || true
      fi
    }
    ${commonBridge.waitForSocket {
      socketPath = "\$strata_bridge_socket";
      attempts = waitAttempts;
    }}
    if [ -S "$strata_bridge_socket" ]; then
      ${commonBridge.listenTcp {
        socketPath = "\$strata_bridge_socket";
        tcpAddress = strata.apiAddress;
        tcpPort = strata.apiPort;
      }} &
      strata_bridge_pid=$!
    else
      echo "vibe: no Strata socket at $strata_bridge_socket; the local provider stays unavailable" >&2
    fi
  '';

  strataBridgeCleanup = lib.optionalString strata.enable "strata_bridge_cleanup";

  # The bridge from the OmniRoute socket to the loopback port opencode talks
  # to. The gateway may start after this service, so readiness is checked
  # through the socket before opencode starts. The listener itself is kept
  # running: a gateway restart replaces the socket inode at the same path and
  # later connections use the new one.
  omnirouteBridgeStart = lib.optionalString omniroute.enable ''
    omniroute_bridge_pid=""
    omniroute_bridge_socket="$HOME/${omnirouteSocketPath}"
    omniroute_bridge_cleanup() {
      if [ -n "$omniroute_bridge_pid" ]; then
        kill "$omniroute_bridge_pid" 2>/dev/null || true
        wait "$omniroute_bridge_pid" 2>/dev/null || true
      fi
    }

    omniroute_ready_deadline=$(($(date +%s) + ${toString omnirouteReadyTimeoutSeconds}))
    omniroute_ready=0
    while [ "$(date +%s)" -le "$omniroute_ready_deadline" ]; do
      if [ -S "$omniroute_bridge_socket" ] \
        && curl --fail --silent --max-time 1 \
          --unix-socket "$omniroute_bridge_socket" \
          "${omniroute.apiRootURL}/healthz" >/dev/null 2>&1; then
        omniroute_ready=1
        break
      fi
      sleep 0.1
    done
    if [ "$omniroute_ready" -ne 1 ]; then
      echo "vibe: OmniRoute did not become ready at $omniroute_bridge_socket; the local provider stays unavailable for now" >&2
    fi

    ${commonBridge.listenTcp {
      socketPath = "\$omniroute_bridge_socket";
      tcpAddress = omniroute.apiAddress;
      tcpPort = omniroute.apiPort;
    }} &
    omniroute_bridge_pid=$!
  '';

  omnirouteBridgeCleanup = lib.optionalString omniroute.enable "omniroute_bridge_cleanup";

  # The bridge from the router9 socket to the loopback port opencode talks
  # to. The gateway may start after this service, so readiness is checked
  # through the socket before opencode starts. The listener itself is kept
  # running: a gateway restart replaces the socket inode at the same path and
  # later connections use the new one.
  router9BridgeStart = lib.optionalString router9.enable ''
    router9_bridge_pid=""
    router9_bridge_socket="$HOME/${router9SocketPath}"
    router9_bridge_cleanup() {
      if [ -n "$router9_bridge_pid" ]; then
        kill "$router9_bridge_pid" 2>/dev/null || true
        wait "$router9_bridge_pid" 2>/dev/null || true
      fi
    }

    router9_ready_deadline=$(($(date +%s) + ${toString router9ReadyTimeoutSeconds}))
    router9_ready=0
    while [ "$(date +%s)" -le "$router9_ready_deadline" ]; do
      if [ -S "$router9_bridge_socket" ] \
        && curl --fail --silent --max-time 1 \
          --unix-socket "$router9_bridge_socket" \
          "${router9.apiRootURL}/api/health" >/dev/null 2>&1; then
        router9_ready=1
        break
      fi
      sleep 0.1
    done
    if [ "$router9_ready" -ne 1 ]; then
      echo "vibe: 9Router did not become ready at $router9_bridge_socket; the local provider stays unavailable for now" >&2
    fi

    ${commonBridge.listenTcp {
      socketPath = "\$router9_bridge_socket";
      tcpAddress = router9.apiAddress;
      tcpPort = router9.apiPort;
    }} &
    router9_bridge_pid=$!
  '';

  router9BridgeCleanup = lib.optionalString router9.enable "router9_bridge_cleanup";

  serverScript =
    secretPreflight serverAuthKeyFile
    + ntfyPreflight
    + serverProxyEnvClear
    + strataBridgeStart
    + omnirouteBridgeStart
    + router9BridgeStart
    + mkTailscaledScript {
      authKeyFile = serverAuthKeyFile;
      stateDir = serverStateDir;
      hostname = serverHostname;
      extraCleanup = lib.concatStringsSep "\n" [strataBridgeCleanup omnirouteBridgeCleanup router9BridgeCleanup];
    }
    + ntfyEgress
    + ''

      ${opencodePasswordScript}

      opencode serve --port ${toString opencodePort} --hostname ${loopbackAddress}
    '';

  clientHostname = "vibe-client";
  clientInstanceId = "\${VIBE_INSTANCE_ID:?vibe: VIBE_INSTANCE_ID is not set}";
  clientStateDir = "/tmp/vibe-ts-${clientInstanceId}";
  clientSocketPath = "${clientStateDir}/${tailscaledSocketName}";

  clientScript =
    secretPreflight clientAuthKeyFile
    + ntfyPreflight
    + mkTailscaledScript {
      authKeyFile = clientAuthKeyFile;
      stateDir = clientStateDir;
      hostname = "${clientHostname}-${clientInstanceId}";
      block = false;
    }
    + ''

      alacritty
    '';

  opencodeClient = pkgs.writeShellApplication {
    name = "opencode";
    runtimeInputs = [pkgs.tailscale];
    text = ''
      ${opencodePasswordScript}

      tailscaled_socket="${clientSocketPath}"

      for ((attempt = 0; attempt < ${toString waitAttempts}; attempt++)); do
        if tailscale --socket="$tailscaled_socket" ip -4 >/dev/null 2>&1; then
          break
        fi
        ${sleepBin} ${waitIntervalSeconds}
      done

      if ! tailscale --socket="$tailscaled_socket" ip -4 >/dev/null 2>&1; then
        echo "vibe: tailscale is not connected; tailscale status:" >&2
        tailscale --socket="$tailscaled_socket" status >&2 || true
        exit 1
      fi

      ${proxyExports}
      exec ${unst.opencode}/bin/opencode --server "http://${serverHostname}:${toString opencodePort}" "$@"
    '';
  };

  mkRoBinds = sloth:
    map (rel: let
      sub =
        if lib.hasPrefix "/" rel
        then rel
        else "/${rel}";
    in [
      (sloth.concat' sloth.homeDir "/vibe${sub}")
      (sloth.concat' sloth.homeDir sub)
    ])
    config.services.functora.vibeRelativeRo;

  mkOverlayFor = sloth: server: [
    {
      path = ["fonts" "fonts"];
      update = _:
        builtins.filter pkgs.lib.attrsets.isDerivation (
          builtins.attrValues pkgs.nerd-fonts
        )
        ++ [
          pkgs.dejavu_fonts
          pkgs.noto-fonts-color-emoji
        ];
    }
    {
      path = ["bubblewrap" "bind" "ro"];
      update = prev:
        prev
        ++ gpu.roBinds
        ++ mkRoBinds sloth
        ++ [
          "/bin/sh"
          "/usr/bin/env"
          "/run/current-system/sw/bin/bash"
          "/run/current-system/sw/bin/less"
          ["${pkgs.bash}/bin/bash" "/bin/bash"]
          ["${nixLd}/libexec/nix-ld" "/lib64/ld-linux-x86-64.so.2"]
          (sloth.concat' sloth.homeDir "/.bashrc")
          (sloth.concat' sloth.homeDir "/.bash_profile")
          (sloth.concat' sloth.homeDir "/${secretsRelativePath}")
          (sloth.concat' sloth.homeDir "/.config/tmux")
          (sloth.concat' sloth.homeDir "/.config/alacritty")
          (sloth.concat' sloth.homeDir "/.config/nvim/coc-settings.json")
          [
            (toString agentsMd)
            (sloth.concat' sloth.homeDir "/.config/opencode/AGENTS.md")
          ]
          [
            (toString opencodeConfig)
            (sloth.concat' sloth.homeDir "/.config/opencode/opencode.jsonc")
          ]
          [
            (toString ../pub/functora-opencode)
            (sloth.concat' sloth.homeDir "/.config/opencode/plugins/functora-opencode")
          ]
          [
            (toString opencodeGoalPlugin)
            (sloth.concat' sloth.homeDir "/.config/opencode/plugins/opencode-goal")
          ]
        ]
        ++ lib.optionals ntfyEnabled [
          [
            (toString functoraOpencodeJson)
            (sloth.concat' sloth.homeDir "/.config/opencode/functora-opencode.json")
          ]
        ];
    }
    {
      path = ["bubblewrap" "bind" "ro"];
      update = prev:
        prev
        ++ lib.optionals (server && strata.enable) [
          [
            (sloth.mkdir (sloth.concat' sloth.homeDir "/${strataSocketDir}"))
            (sloth.concat' sloth.homeDir "/${strataSocketDir}")
          ]
        ]
        ++ lib.optionals (server && omniroute.enable) [
          [
            (sloth.mkdir (sloth.concat' sloth.homeDir "/${omnirouteRuntimePath}"))
            (sloth.concat' sloth.homeDir "/${omnirouteSocketDir}")
          ]
        ]
        ++ lib.optionals (server && router9.enable) [
          [
            (sloth.mkdir (sloth.concat' sloth.homeDir "/${router9RuntimePath}"))
            (sloth.concat' sloth.homeDir "/${router9SocketDir}")
          ]
        ];
    }
    {
      path = ["bubblewrap" "bind"];
      update = prev: prev // {dev = [gpu.devices.kfd];};
    }
    {
      path = ["bubblewrap" "env"];
      update = prev:
        prev
        // {
          SSL_CERT_FILE = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
          SYSTEM_CERTIFICATE_PATH = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";
          VIBE_INSTANCE_ID = sloth.instanceId;
          NIX_CONFIG = ''
            experimental-features = nix-command flakes
            tarball-ttl = 604800
            flake-registry =
          '';
          NIXPKGS_ALLOW_UNFREE = "1";
          NIX_LD = pkgs.stdenv.cc.bintools.dynamicLinker;
          NIX_LD_LIBRARY_PATH = nixLdLibraryPath;
          ANDROID_USER_HOME = "~/.android";
          GRADLE_USER_HOME = "~/.gradle";
        };
    }
  ];

  mkVibeSandbox = {
    name,
    script,
    server,
  }:
    import ./bubble.nix {
      inherit pkgs name;
      text = script;
      runtimeInputs = mkRuntimeInputs server;
      user = "vibe";
      network = true;
      home = "vibe";
      mkOverlay = sloth: mkOverlayFor sloth server;
    };

  clientSandbox = mkVibeSandbox {
    name = clientHostname;
    script = clientScript;
    server = false;
  };

  serverSandbox = mkVibeSandbox {
    name = serverHostname;
    script = serverScript;
    server = true;
  };
in {
  options.services.functora.vibeServer = {
    enable = lib.mkEnableOption "sandboxed opencode vibe-server on the tailnet";
    package = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      description = ''
        Sandbox derivation providing bin/vibe-server. Owned by this
        module and immutable: any attempt to set it fails evaluation.
      '';
    };
  };

  options.services.functora.vibeClient = {
    package = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      description = ''
        Sandbox derivation providing bin/vibe-client. Owned by this
        module and immutable: any attempt to set it fails evaluation.
      '';
    };
  };

  options.services.functora.vibeRelativeRo = lib.mkOption {
    type = lib.types.listOf (lib.types.mkOptionType {
      name = "vibeMountPath";
      description = "path relative to ~/vibe without a \"..\" component";
      check = rel: lib.isString rel && (! lib.elem ".." (lib.splitString "/" rel));
    });
    default = [];
    description = ''
      Paths (relative to ~/vibe on the host and mirrored at $HOME inside both
      sandboxes) that are mounted read-only at launch. A leading slash is
      optional, ".." path components are rejected, and missing paths are
      silently skipped.
    '';
    example = ["/alpha/.git" "/beta.git" "/gamma/docs"];
  };

  options.services.functora.vibeNtfy.enable = lib.mkEnableOption "ntfy.sh push notifications via the functora-opencode plugin";

  config = lib.mkMerge [
    {
      services.functora.vibeServer.package = serverSandbox;
      services.functora.vibeClient.package = clientSandbox;
    }
    (lib.mkIf config.services.functora.vibeServer.enable {
      systemd.user.services.vibe-server = {
        wantedBy = ["default.target"];
        serviceConfig = {
          ExecStart = "${config.services.functora.vibeServer.package}/bin/vibe-server";
          Restart = "always";
          RestartSec = 5;
          NoNewPrivileges = true;
          RestrictSUIDSGID = true;
          LockPersonality = true;
          RestrictRealtime = true;
        };
      };
    })
    (lib.mkIf (config.services.functora.vibeServer.enable && omniroute.enable) {
      systemd.user.services.vibe-server = {
        after = ["omniroute.service"];
        wants = ["omniroute.service"];
      };
    })
    (lib.mkIf (config.services.functora.vibeServer.enable && router9.enable) {
      systemd.user.services.vibe-server = {
        after = ["router9.service"];
        wants = ["router9.service"];
      };
    })
  ];
}
