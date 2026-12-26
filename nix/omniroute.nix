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
  commonGateway = import ./common-gateway.nix {inherit pkgs;};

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

  # OpenCode discovers the gateway catalog from /v1/models; keep one explicit
  # model as a fallback while discovery loads or is unavailable.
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

    ${commonGateway.waitForGateway {
      label = "omniroute";
      serverPid = "$omniroute_pid";
      healthURL = "${apiRootURL}/healthz";
      timeoutSeconds = readyTimeoutSeconds;
    }}

    # Socat bridge: omniroute listens on Unix socket, connects to TCP
    ${commonBridge.listenUnix {
      socketPath = "$omniroute_socket";
      tcpAddress = "${apiAddress}";
      tcpPort = apiPort;
    }} &
    bridge_pid=$!

    wait -n "$omniroute_pid" "$bridge_pid"
  '';

  omnirouteUiScript = commonGateway.mkUiScript {
    label = "omniroute-ui";
    displayName = "OmniRoute";
    inherit socketPath apiAddress apiPort apiRootURL readyTimeoutSeconds socketWaitAttempts;
    healthPath = "/healthz";
    browserCommand = "${pkgs.firefox}/bin/firefox";
  };

  runtimeInputs = [
    unst.omniroute
    pkgs.bash
    pkgs.coreutils
    pkgs.curl
    pkgs.nodejs
    pkgs.sqlite
  ];

  omnirouteSandbox = import ./bubble.nix {
    inherit pkgs;
    name = "omniroute";
    text = omnirouteScript;
    inherit runtimeInputs;
    user = homeName;
    home = homeName;
    network = true;
    mkOverlay = commonGateway.overlay;
  };

  omnirouteUiSandbox = import ./bubble.nix {
    inherit pkgs;
    name = "omniroute-ui";
    text = omnirouteUiScript;
    runtimeInputs = commonGateway.uiRuntimeInputs;
    user = uiHomeName;
    home = uiHomeName;
    network = true;
    mkOverlay = commonGateway.uiOverlay {inherit runtimePath consumerRuntimeDirName;};
  };
in {
  options.services.functora.omniroute = {
    enable = lib.mkEnableOption "sandboxed OmniRoute gateway on a local Unix socket";

    model = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The model id used as the OpenCode fallback while gateway model
        discovery loads or is unavailable.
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
