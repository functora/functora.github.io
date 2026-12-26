# Sandboxed OmniRoute gateway and its web UI.
#
# The gateway listens only on the loopback interface of its private network
# namespace. A Unix socket in a dedicated runtime directory is the only host
# interface to it. The UI and the vibe-server bridge that socket to their own
# loopback interfaces, so no OmniRoute TCP port is exposed in the host network
# namespace. Only that runtime directory is shared with consumers; the
# gateway's database and credentials remain private to the gateway sandbox.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.services.functora.omniroute;
  unst = import ./nixpkgs-unstable.nix;
  commonBridge = import ./common-bridge.nix {inherit pkgs;};

  # The gateway owns the persistent home directory. Its database and secrets
  # stay below that directory; only the runtime directory is shared with the
  # UI and other sandboxed consumers.
  homeName = "omniroute";
  runtimeDirName = "runtime";
  runtimePath = "${homeName}/${runtimeDirName}";
  consumerRuntimeDirName = "omniroute-runtime";
  socketName = "omniroute.sock";
  socketPath = "${consumerRuntimeDirName}/${socketName}";

  # The UI has its own persistent home so it never inherits the gateway's
  # database or credential files.
  uiHomeName = "omniroute-ui";

  apiAddress = "127.0.0.1";
  apiPort = 20128;
  apiRootURL = "http://${apiAddress}:${toString apiPort}";
  apiBaseURL = "${apiRootURL}/v1";

  # OpenCode 2.5.1 needs an explicit model, while newer OpenCode versions can
  # discover the gateway's complete catalog through /v1/models.
  model = "auto/lkgp";

  readyTimeoutSeconds = 120;
  socketWaitAttempts = 1200;
  # EX_CONFIG from sysexits.h. Configuration failures require operator action,
  # so systemd must not restart the gateway in a loop.
  startupConfigurationExitCode = 78;

  # OmniRoute applies String(value).trim().toLowerCase() to the persisted
  # feature flag. Use the same JavaScript semantics for the fail-closed
  # startup preflight instead of approximating them with shell trimming.
  requireApiKeyNormalizer = pkgs.writeText "normalize-require-api-key.mjs" ''
    let value = "";
    process.stdin.setEncoding("utf8");
    process.stdin.on("data", (chunk) => {
      value += chunk;
    });
    process.stdin.on("end", () => {
      process.stdout.write(String(value).trim().toLowerCase());
    });
  '';

  omnirouteScript = ''
    umask 077

    export DATA_DIR="$HOME/data"
    export OMNIROUTE_SERVER_HOST="${apiAddress}"
    export PORT="${toString apiPort}"
    export REQUIRE_API_KEY="false"
    export PROVIDER_COOLDOWN_ENABLED="true"
    # The dashboard's live WebSocket has a separate private listener. Advertise
    # the main-port relay so the UI reaches it through the same Unix-socket
    # bridge without exposing that second TCP port.
    export LIVE_WS_PUBLIC_URL="ws://${apiAddress}:${toString apiPort}/live-ws"

    omniroute_runtime_dir="$HOME/${runtimeDirName}"
    omniroute_socket="$omniroute_runtime_dir/${socketName}"
    omniroute_database="$DATA_DIR/storage.sqlite"
    omniroute_pid=""
    bridge_pid=""

    mkdir -p "$DATA_DIR" "$omniroute_runtime_dir"

    if [ -f "$omniroute_database" ]; then
      require_api_key_override="$(
        ${pkgs.sqlite}/bin/sqlite3 -readonly -batch -noheader "$omniroute_database" \
          "SELECT value FROM key_value WHERE namespace = 'feature_flags' AND key = 'REQUIRE_API_KEY' LIMIT 1;"
      )" || {
        echo "omniroute: cannot read the persisted REQUIRE_API_KEY override from $omniroute_database; refusing to start" >&2
        exit ${toString startupConfigurationExitCode}
      }

      normalized_require_api_key_override="$(
        printf '%s' "$require_api_key_override" | ${pkgs.nodejs}/bin/node ${requireApiKeyNormalizer}
      )" || {
        echo "omniroute: cannot normalize the persisted REQUIRE_API_KEY override; refusing to start" >&2
        exit ${toString startupConfigurationExitCode}
      }

      case "$normalized_require_api_key_override" in
        true|1|yes)
          echo "omniroute: the persisted REQUIRE_API_KEY override enables API-key authentication; refusing to start the keyless gateway; delete or disable the feature_flags.REQUIRE_API_KEY override in $omniroute_database, then restart omniroute.service" >&2
          exit ${toString startupConfigurationExitCode}
          ;;
      esac
    fi

    cleanup() {
      if [ -n "$bridge_pid" ]; then
        kill "$bridge_pid" 2>/dev/null || true
        wait "$bridge_pid" 2>/dev/null || true
      fi
      if [ -n "$omniroute_pid" ]; then
        kill "$omniroute_pid" 2>/dev/null || true
        wait "$omniroute_pid" 2>/dev/null || true
      fi
      rm -f "$omniroute_socket"
    }

    trap cleanup EXIT
    trap 'exit 143' TERM
    trap 'exit 130' INT

    ${unst.omniroute}/bin/omniroute serve --no-open --no-tray --port ${toString apiPort} &
    omniroute_pid=$!

    ready_deadline=$(($(date +%s) + ${toString readyTimeoutSeconds}))
    omniroute_ready=0
    while [ "$(date +%s)" -le "$ready_deadline" ]; do
      if ! kill -0 "$omniroute_pid" 2>/dev/null; then
        echo "omniroute: the server exited before becoming ready" >&2
        wait "$omniroute_pid" 2>/dev/null || true
        exit 1
      fi
      if curl --fail --silent --max-time 1 "${apiRootURL}/healthz" >/dev/null 2>&1; then
        omniroute_ready=1
        break
      fi
      sleep 0.1
    done

    if [ "$omniroute_ready" -ne 1 ]; then
      echo "omniroute: the server did not become ready within ${toString readyTimeoutSeconds}s" >&2
      exit 1
    fi

    # Socat bridge: omniroute listens on Unix socket, connects to TCP
    ${commonBridge.listenUnix {
      socketPath = "$omniroute_socket";
      tcpAddress = "${apiAddress}";
      tcpPort = apiPort;
    }} &
    bridge_pid=$!

    wait -n "$omniroute_pid" "$bridge_pid"
  '';

  omnirouteUiScript = ''
    omniroute_socket="$HOME/${consumerRuntimeDirName}/${socketName}"
    omniroute_ui_bridge_pid=""
    omniroute_ui_browser_pid=""

    cleanup() {
      if [ -n "$omniroute_ui_bridge_pid" ]; then
        kill "$omniroute_ui_bridge_pid" 2>/dev/null || true
        wait "$omniroute_ui_bridge_pid" 2>/dev/null || true
      fi
    }

    stop() {
      if [ -n "$omniroute_ui_browser_pid" ]; then
        kill "$omniroute_ui_browser_pid" 2>/dev/null || true
        wait "$omniroute_ui_browser_pid" 2>/dev/null || true
      fi
      exit "$1"
    }

    trap cleanup EXIT
    trap 'stop 143' TERM
    trap 'stop 130' INT

    # Wait for the socket to appear
    ${commonBridge.waitForSocket {
      socketPath = "$omniroute_socket";
      attempts = socketWaitAttempts;
    }}
    if [ ! -S "$omniroute_socket" ]; then
      echo "omniroute-ui: no OmniRoute socket at $omniroute_socket" >&2
      exit 1
    fi

    # Socat bridge: UI connects via TCP to the Unix socket
    ${commonBridge.listenTcp {
      socketPath = "$omniroute_socket";
      tcpAddress = "${apiAddress}";
      tcpPort = apiPort;
    }} &
    omniroute_ui_bridge_pid=$!

    ready_deadline=$(($(date +%s) + ${toString readyTimeoutSeconds}))
    omniroute_ui_ready=0
    while [ "$(date +%s)" -le "$ready_deadline" ]; do
      if curl --fail --silent --max-time 1 "${apiRootURL}/healthz" >/dev/null 2>&1; then
        omniroute_ui_ready=1
        break
      fi
      sleep 0.1
    done
    if [ "$omniroute_ui_ready" -ne 1 ]; then
      echo "omniroute-ui: OmniRoute did not become ready through $omniroute_socket" >&2
      exit 1
    fi

    ${pkgs.firefox}/bin/firefox "${apiRootURL}/" &
    omniroute_ui_browser_pid=$!
    wait "$omniroute_ui_browser_pid"
  '';

  runtimeInputs = [
    unst.omniroute
    pkgs.bash
    pkgs.coreutils
    pkgs.curl
    pkgs.nodejs
    pkgs.sqlite
  ];

  omnirouteUiRuntimeInputs = [
    pkgs.bash
    pkgs.coreutils
    pkgs.curl
  ];

  # The gateway has no desktop, GPU or D-Bus requirements. Clearing the host
  # environment keeps service configuration inside the sandbox.
  omnirouteOverlay = _: [
    {
      path = ["bubblewrap"];
      update = prev:
        prev
        // {
          clearEnv = true;
          bindEntireStore = false;
        };
    }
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
      path = ["gpu"];
      update = prev: prev // {enable = false;};
    }
    {
      path = ["fonts"];
      update = prev: prev // {enable = false;};
    }
  ];

  # The gateway runtime is exposed at the same dedicated consumer path in
  # every sandbox. Mounting the directory, rather than the socket inode,
  # keeps the path usable when the gateway replaces the socket on restart.
  omnirouteRuntimeMount = sloth: [
    (sloth.mkdir (sloth.concat' sloth.homeDir "/${runtimePath}"))
    (sloth.concat' sloth.homeDir "/${consumerRuntimeDirName}")
  ];

  omnirouteUiOverlay = sloth: [
    {
      path = ["bubblewrap"];
      update = prev:
        prev
        // {
          clearEnv = true;
          bindEntireStore = false;
        };
    }
    {
      path = ["bubblewrap" "bind" "ro"];
      update = prev:
        prev
        ++ [(omnirouteRuntimeMount sloth)];
    }
  ];

  omnirouteSandbox = import ./bubble.nix {
    inherit pkgs;
    name = "omniroute";
    text = omnirouteScript;
    inherit runtimeInputs;
    user = homeName;
    home = homeName;
    network = true;
    mkOverlay = omnirouteOverlay;
  };

  omnirouteUiSandbox = import ./bubble.nix {
    inherit pkgs;
    name = "omniroute-ui";
    text = omnirouteUiScript;
    runtimeInputs = omnirouteUiRuntimeInputs;
    user = uiHomeName;
    home = uiHomeName;
    network = true;
    mkOverlay = omnirouteUiOverlay;
  };
in {
  options.services.functora.omniroute = {
    enable = lib.mkEnableOption "sandboxed OmniRoute gateway on a local Unix socket";

    model = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The model id used as the OpenCode fallback until gateway model
        discovery is available.
      '';
    };

    apiAddress = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The loopback address where sandboxed consumers reach the OmniRoute API.
      '';
    };

    apiPort = lib.mkOption {
      type = lib.types.port;
      readOnly = true;
      description = ''
        The loopback TCP port where sandboxed consumers reach OmniRoute. The
        gateway, vibe-server and UI use separate network namespaces, so the
        same port can be exposed in each.
      '';
    };

    apiRootURL = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The root URL of the OmniRoute HTTP service inside a consumer sandbox.
      '';
    };

    apiBaseURL = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The OpenAI-compatible API base URL used by sandboxed consumers.
      '';
    };

    runtimePath = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The host runtime directory shared with consumers, as a path relative
        to the host home directory. Only this directory is mounted into the
        UI and vibe-server sandboxes; the gateway database and credentials
        remain private.
      '';
    };

    socketPath = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The Unix socket the gateway is reached through, as a path relative to
        the home directory of a sandbox that mounts the gateway runtime
        directory at its dedicated consumer path.
      '';
    };

    package = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      description = ''
        Sandbox derivation providing bin/omniroute.
      '';
    };

    uiPackage = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      description = ''
        Sandbox derivation providing bin/omniroute-ui. The browser reaches the
        OmniRoute web UI through the gateway's mounted Unix socket.
      '';
    };
  };

  config = lib.mkMerge [
    {
      services.functora.omniroute.model = model;
      services.functora.omniroute.apiAddress = apiAddress;
      services.functora.omniroute.apiPort = apiPort;
      services.functora.omniroute.apiRootURL = apiRootURL;
      services.functora.omniroute.apiBaseURL = apiBaseURL;
      services.functora.omniroute.runtimePath = runtimePath;
      services.functora.omniroute.socketPath = socketPath;
      services.functora.omniroute.package = omnirouteSandbox;
      services.functora.omniroute.uiPackage = omnirouteUiSandbox;
    }
    (lib.mkIf cfg.enable {
      systemd.user.services.omniroute = {
        description = "Sandboxed OmniRoute gateway on a local Unix socket";
        wantedBy = ["default.target"];
        serviceConfig = {
          ExecStart = "${cfg.package}/bin/omniroute";
          Restart = "always";
          RestartPreventExitStatus = [startupConfigurationExitCode];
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
