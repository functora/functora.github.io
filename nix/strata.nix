{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.services.functora.strata;
  commonBridge = import ./common-bridge.nix {inherit pkgs;};

  strataRevision = "f464cd92b7d407e65a9a56bc345e12b9d21983eb";
  strataNarHash = "sha256-BbnztRetsT0QqDneW+NyJ15fYh/TVHGu3wfp5b7lYrk=";
  strataFlake = builtins.getFlake "tarball+https://github.com/functora/Strata/archive/${strataRevision}.tar.gz?narHash=${strataNarHash}";
  strataSystem = pkgs.stdenv.hostPlatform.system;
  strataPackage = strataFlake.packages.${strataSystem}.strata-obliterated;

  # The model the pinned upstream package serves, under the id its Terminal gives it. New Strata packages
  # carry the id themselves; the lock fallback keeps older pinned packages working.
  strataModel =
    strataPackage.modelId or (let
      lock = builtins.fromJSON (builtins.readFile "${strataFlake.outPath}/flake.lock");
      url = lock.nodes."model-obliterated".locked.url or "";
      matched = builtins.match ".*/([^/]+)" url;
      name =
        if matched == null
        then "model"
        else builtins.head matched;
    in
      lib.replaceStrings ["."] ["-"] (lib.toLower (lib.replaceStrings ["_"] ["-"] name)));

  # The name of the server's home directory. The server and UI sandboxes share
  # it, while other sandboxes mount it inside their own home under the
  # server's name.
  homeName = "strata";

  # The socket the server answers on. It lives in the server's home directory,
  # the one place the sandbox writes to, so the socket needs no bind of its
  # own.
  socketName = "strata.sock";
  socketPath = "${homeName}/${socketName}";

  apiAddress = "127.0.0.1";
  apiPort = 8080;
  apiRootURL = "http://${apiAddress}:${toString apiPort}";
  apiBaseURL = "${apiRootURL}/v1";

  # The pinned upstream package starts the engine with --max-context 32768.
  contextLimit = strataPackage.contextLimit or 32768;
  uiSocketWaitAttempts = 300;
  uiHealthWaitAttempts = 30;

  gpu = import ./gpu.nix;

  strataScript = ''
    umask 077

    strata_socket="$HOME/${socketName}"

    strata_pid=""
    bridge_pid=""
    cleanup() {
      if [ -n "$bridge_pid" ]; then
        kill "$bridge_pid" 2>/dev/null || true
        wait "$bridge_pid" 2>/dev/null || true
      fi
      if [ -n "$strata_pid" ]; then
        kill "$strata_pid" 2>/dev/null || true
        wait "$strata_pid" 2>/dev/null || true
      fi
    }
    trap cleanup EXIT
    trap 'exit 143' TERM
    trap 'exit 130' INT

    bash "${strataPackage}/bin/strata" serve \
      --host ${apiAddress} \
      --port ${toString apiPort} \
      --offline &
    strata_pid=$!

    # Socat bridge: strata listens on Unix socket, connects to TCP
    ${commonBridge.listenUnix {
      socketPath = "\$strata_socket";
      tcpAddress = apiAddress;
      tcpPort = apiPort;
    }} &
    bridge_pid=$!

    wait -n "$strata_pid" "$bridge_pid"
  '';

  strataUiScript = ''
    strata_socket="$HOME/${socketName}"
    strata_ui_bridge_pid=""
    strata_ui_browser_pid=""

    cleanup() {
      if [ -n "$strata_ui_bridge_pid" ]; then
        kill "$strata_ui_bridge_pid" 2>/dev/null || true
        wait "$strata_ui_bridge_pid" 2>/dev/null || true
      fi
    }

    stop() {
      if [ -n "$strata_ui_browser_pid" ]; then
        kill "$strata_ui_browser_pid" 2>/dev/null || true
        wait "$strata_ui_browser_pid" 2>/dev/null || true
      fi
      exit "$1"
    }

    trap cleanup EXIT
    trap 'stop 143' TERM
    trap 'stop 130' INT

    # Wait for the socket to appear
    ${commonBridge.waitForSocket {
      socketPath = "\$strata_socket";
      attempts = uiSocketWaitAttempts;
    }}
    if [ ! -S "$strata_socket" ]; then
      echo "strata-ui: no Strata socket at $strata_socket" >&2
      exit 1
    fi

    # Socat bridge: UI connects via TCP to the Unix socket
    ${commonBridge.listenTcp {
      socketPath = "\$strata_socket";
      tcpAddress = apiAddress;
      tcpPort = apiPort;
    }} &
    strata_ui_bridge_pid=$!

    # Health check
    strata_ui_ready=0
    for ((attempt = 0; attempt < ${toString uiHealthWaitAttempts}; attempt++)); do
      if curl --fail --silent --max-time 1 "${apiRootURL}/health" >/dev/null 2>&1; then
        strata_ui_ready=1
        break
      fi
      sleep 0.1
    done
    if [ "$strata_ui_ready" -ne 1 ]; then
      echo "strata-ui: the Strata service at $strata_socket did not become ready" >&2
      exit 1
    fi

    ${pkgs.qutebrowser}/bin/qutebrowser -C ${../cfg/qutebrowser.py} "${apiRootURL}/" &
    strata_ui_browser_pid=$!
    wait "$strata_ui_browser_pid"
  '';

  # The upstream package brings the engine, the ROCm 5.7 it was compiled against, the Python runtime,
  # the tokenizer and the model: its closure is what the sandbox binds. bash and coreutils are what the
  # upstream wrapper needs (its shebang is /usr/bin/env bash; it calls dirname, readlink and mkdir). The
  # bridge script invokes socat through its explicit store path.
  runtimeInputs = [
    strataPackage
    pkgs.bash
    pkgs.coreutils
  ];

  strataUiRuntimeInputs = [
    pkgs.qutebrowser
    pkgs.bash
    pkgs.coreutils
    pkgs.curl
  ];

  # The sandbox needs no bind of its own: the home directory it already has
  # writable is where the server keeps its files and its socket, and the GPU
  # is reached through the device and sysfs paths.
  mkOverlay = _: [
    {
      path = ["bubblewrap" "sockets"];
      update = prev:
        prev
        // {
          pulse = false;
          wayland = false;
        };
    }
    {
      path = ["bubblewrap" "bind" "ro"];
      update = prev:
        prev
        ++ gpu.roBinds;
    }
    {
      path = ["bubblewrap" "bind"];
      update = prev: prev // {dev = [gpu.devices.kfd];};
    }
    {
      path = ["bubblewrap"];
      update = prev:
        prev
        // {
          clearEnv = true;
          bindEntireStore = false;
        };
    }
  ];

  strataUiOverlay = sloth: [
    {
      path = ["bubblewrap"];
      update = prev:
        prev
        // {
          clearEnv = true;
          bindEntireStore = false;
        };
    }
  ];

  strataSandbox = import ./bubble.nix {
    inherit pkgs;
    name = "strata";
    text = strataScript;
    inherit runtimeInputs;
    user = "strata";
    home = homeName;
    network = false;
    inherit mkOverlay;
    mkExtend = _: {
      dbus.enable = false;
    };
  };

  strataUiSandbox = import ./bubble.nix {
    inherit pkgs;
    name = "strata-ui";
    text = strataUiScript;
    runtimeInputs = strataUiRuntimeInputs;
    user = homeName;
    home = homeName;
    network = false;
    mkOverlay = strataUiOverlay;
    mkExtend = _: {
      dbus.enable = false;
    };
  };
in {
  options.services.functora.strata = {
    enable = lib.mkEnableOption "sandboxed Strata inference server on a local Unix socket";

    model = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The model id the server reports, taken from the pinned upstream model.
      '';
    };

    apiAddress = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The loopback address where sandboxed consumers reach the Strata API.
      '';
    };

    apiPort = lib.mkOption {
      type = lib.types.port;
      readOnly = true;
      description = ''
        The loopback TCP port where sandboxed consumers reach the
        OpenAI-compatible Strata API. The server and each consumer use separate
        network namespaces, so the same port can be exposed in each.
      '';
    };

    apiBaseURL = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The OpenAI-compatible API base URL used by sandboxed consumers.
      '';
    };

    contextLimit = lib.mkOption {
      type = lib.types.ints.positive;
      readOnly = true;
      description = ''
        The context window served by the pinned Strata model.
      '';
    };

    socketPath = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The Unix socket the server is reached through, as a path relative to
        the home directory of a sandbox that mounts the server's home under the
        server's name. The UI shares the server's home instead.
      '';
    };

    package = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      description = ''
        Offline sandbox derivation providing bin/strata.
      '';
    };

    uiPackage = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      description = ''
        Offline sandbox derivation providing bin/strata-ui. The browser reaches
        the Strata web UI through the server's mounted Unix socket.
      '';
    };
  };

  config = lib.mkMerge [
    {
      services.functora.strata.model = strataModel;
      services.functora.strata.apiAddress = apiAddress;
      services.functora.strata.apiPort = apiPort;
      services.functora.strata.apiBaseURL = apiBaseURL;
      services.functora.strata.contextLimit = contextLimit;
      services.functora.strata.socketPath = socketPath;
      services.functora.strata.package = strataSandbox;
      services.functora.strata.uiPackage = strataUiSandbox;
    }
    (lib.mkIf cfg.enable {
      systemd.user.services.strata = {
        description = "Sandboxed Strata inference server on a local Unix socket";
        wantedBy = ["default.target"];
        serviceConfig = {
          ExecStart = "${cfg.package}/bin/strata";
          Restart = "always";
          RestartSec = 5;
          NoNewPrivileges = true;
          RestrictSUIDSGID = true;
          LockPersonality = true;
          RestrictRealtime = true;
        };
      };
    })
  ];
}
