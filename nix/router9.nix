# Sandboxed router9 gateway and its web UI.
#
# The gateway listens only on the loopback interface of its private network
# namespace. A Unix socket in a dedicated runtime directory is the only host
# interface to it. The UI and the vibe-server bridge that socket to their own
# loopback interfaces, so no router9 TCP port is exposed in the host network
# namespace. Only that runtime directory is shared with consumers; the
# gateway's database and credentials remain private to the gateway sandbox.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.services.functora.router9;
  unst = import ./nixpkgs-unstable.nix;
  commonBridge = import ./common-bridge.nix {inherit pkgs;};
  commonGateway = import ./common-gateway.nix {inherit pkgs;};

  # The gateway owns the persistent home directory. Its database and secrets
  # stay below that directory; only the runtime directory is shared with the
  # UI and other sandboxed consumers.
  homeName = "router9";
  runtimeDirName = "runtime";
  runtimePath = "${homeName}/${runtimeDirName}";
  consumerRuntimeDirName = "router9-runtime";
  socketName = "router9.sock";
  socketPath = "${consumerRuntimeDirName}/${socketName}";

  # The UI has its own persistent home so it never inherits the gateway's
  # database or credential files.
  uiHomeName = "router9-ui";

  apiAddress = "127.0.0.1";
  apiPort = 20128;
  apiRootURL = "http://${apiAddress}:${toString apiPort}";
  apiBaseURL = "${apiRootURL}/v1";

  # OpenCode discovers the gateway catalog from /v1/models; keep one explicit
  # model as a fallback while discovery loads or is unavailable.
  model = "oc/deepseek-v4.1-flash-free";

  readyTimeoutSeconds = 120;
  socketWaitAttempts = 1200;
  # EX_CONFIG from sysexits.h. Configuration failures require operator action,
  # so systemd must not restart the gateway in a loop.
  startupConfigurationExitCode = 78;

  # The gateway enforces the persisted settings.requireApiKey flag on every
  # API request, and a missing key falls back to the default true. The keyless
  # gateway therefore seeds requireApiKey false before the server opens the
  # database and refuses to run while a persisted truthy value enables
  # authentication. Node 24's node:sqlite keeps the preflight
  # dependency-free, and the truthiness test mirrors the server's own
  # settings handling.
  settingsPreflight = pkgs.writeText "router9-settings-preflight.mjs" ''
    import { DatabaseSync } from "node:sqlite";
    import fs from "node:fs";
    import path from "node:path";

    const databasePath = process.argv[2] || "";
    const configurationExitCode = ${toString startupConfigurationExitCode};

    function refuse(message) {
      console.error("router9: " + message);
      process.exit(configurationExitCode);
    }

    function readSettings(row) {
      if (!row) return {};
      try {
        const parsed = JSON.parse(row.data);
        if (parsed && typeof parsed === "object" && !Array.isArray(parsed)) return parsed;
      } catch {
        // ignore parse errors
      }
      return {};
    }

    if (!databasePath) refuse("the settings database path is missing");

    try {
      fs.mkdirSync(path.dirname(databasePath), { recursive: true });
      const db = new DatabaseSync(databasePath);
      db.exec("CREATE TABLE IF NOT EXISTS settings (id INTEGER PRIMARY KEY CHECK (id = 1), data TEXT NOT NULL)");

      const settings = readSettings(db.prepare("SELECT data FROM settings WHERE id = 1").get());
      if (settings.requireApiKey === undefined) {
        const next = { ...settings, requireApiKey: false };
        db.prepare("INSERT INTO settings(id, data) VALUES(1, ?) ON CONFLICT(id) DO UPDATE SET data = excluded.data")
           .run(JSON.stringify(next));
      } else if (settings.requireApiKey) {
        refuse("the persisted settings enable API-key authentication (requireApiKey) in " + databasePath + "; disabling requireApiKey in the router9 endpoint settings, then restart router9.service");
      }

      db.close();
    } catch (error) {
      refuse("cannot prepare the settings database at " + (databasePath || "missing") + ": " + (error && error.message ? error.message : error));
    }
  '';

  # wreq-js is a lazy runtime dependency of the OpenCode executors: the server
  # resolves it from <DATA_DIR>/runtime/node_modules when the free lane needs
  # a browser-like TLS client. Node resolves the native binding relative to the
  # realpath of wreq-js, so both packages must be real sibling directories in
  # one derivation; the service symlinks them into its writable runtime
  # directory at startup, which keeps the on-demand npm install offline.
  wreqJsRuntime = pkgs.runCommand "router9-wreq-js" {} ''
    mkdir -p "$out/lib/node_modules/@wreq-js"
    cp -r ${pkgs.fetchzip {
      url = "https://registry.npmjs.org/wreq-js/-/wreq-js-3.2.0.tgz";
      hash = "sha256-j4HLcIhTmxVwiFjkXZEdL+T1yv6X2a6GqM0evLwA3eQ=";
    }} "$out/lib/node_modules/wreq-js"
    cp -r ${pkgs.fetchzip {
      url = "https://registry.npmjs.org/@wreq-js/binding-linux-x64-gnu/-/binding-linux-x64-gnu-3.2.0.tgz";
      hash = "sha256-qvGZvY9REvDXxhpyyaVGflV6XKQU3P/XN21l0zfGj7g=";
    }} "$out/lib/node_modules/@wreq-js/binding-linux-x64-gnu"
  '';

  router9Script = ''
    umask 077

    export DATA_DIR="$HOME/data"
    # app/custom-server.js reads HOSTNAME for the bind address and PORT for the
    # listener. The packaged bin/9router wrapper is not used because its CLI
    # performs update checks and spawns detached helper processes; the
    # foreground app/custom-server.js wraps the same server and stamps the
    # trusted peer headers the dashboard guard requires.
    export HOSTNAME="${apiAddress}"
    export PORT="${toString apiPort}"

    router9_runtime_dir="$HOME/${runtimeDirName}"
    router9_socket="$router9_runtime_dir/${socketName}"
    router9_database="$DATA_DIR/db/data.sqlite"
    router9_wreq_runtime="$DATA_DIR/runtime"
    router9_pid=""
    bridge_pid=""

    mkdir -p "$DATA_DIR/db" "$router9_runtime_dir"

    ${unst.nodejs}/bin/node ${settingsPreflight} "$router9_database"

    mkdir -p "$router9_wreq_runtime/node_modules/@wreq-js"
    if [ ! -f "$router9_wreq_runtime/package.json" ]; then
      printf '%s\n' '{"name":"router9-runtime","private":true}' > "$router9_wreq_runtime/package.json"
    fi
    ln -sfn "${wreqJsRuntime}/lib/node_modules/wreq-js" "$router9_wreq_runtime/node_modules/wreq-js"
    ln -sfn "${wreqJsRuntime}/lib/node_modules/@wreq-js/binding-linux-x64-gnu" "$router9_wreq_runtime/node_modules/@wreq-js/binding-linux-x64-gnu"

    cleanup() {
      if [ -n "$bridge_pid" ]; then
        kill "$bridge_pid" 2>/dev/null || true
        wait "$bridge_pid" 2>/dev/null || true
      fi
      if [ -n "$router9_pid" ]; then
        kill "$router9_pid" 2>/dev/null || true
        wait "$router9_pid" 2>/dev/null || true
      fi
      rm -f "$router9_socket"
    }

    trap cleanup EXIT
    trap 'exit 143' TERM
    trap 'exit 130' INT

    ${unst.nodejs}/bin/node "${unst._9router}/lib/node_modules/9router/app/custom-server.js" &
    router9_pid=$!

    ${commonGateway.waitForGateway {
      label = "router9";
      serverPid = "$router9_pid";
      healthURL = "${apiRootURL}/api/health";
      timeoutSeconds = readyTimeoutSeconds;
    }}

    # Socat bridge: router9 listens on Unix socket, connects to TCP
    ${commonBridge.listenUnix {
      socketPath = "$router9_socket";
      tcpAddress = "${apiAddress}";
      tcpPort = apiPort;
    }} &
    bridge_pid=$!

    wait -n "$router9_pid" "$bridge_pid"
  '';

  router9UiScript = commonGateway.mkUiScript {
    label = "router9-ui";
    displayName = "router9";
    inherit socketPath apiAddress apiPort apiRootURL readyTimeoutSeconds socketWaitAttempts;
    healthPath = "/api/health";
    browserCommand = "${pkgs.firefox}/bin/firefox";
  };

  runtimeInputs = [
    unst._9router
    unst.nodejs
    wreqJsRuntime
    pkgs.bash
    pkgs.coreutils
    pkgs.curl
  ];

  router9Sandbox = import ./bubble.nix {
    inherit pkgs;
    name = "router9";
    text = router9Script;
    inherit runtimeInputs;
    user = homeName;
    home = homeName;
    network = true;
    mkOverlay = commonGateway.overlay;
  };

  router9UiSandbox = import ./bubble.nix {
    inherit pkgs;
    name = "router9-ui";
    text = router9UiScript;
    runtimeInputs = commonGateway.uiRuntimeInputs;
    user = uiHomeName;
    home = uiHomeName;
    network = true;
    mkOverlay = commonGateway.uiOverlay {inherit runtimePath consumerRuntimeDirName;};
  };
in {
  options.services.functora.router9 = {
    enable = lib.mkEnableOption "sandboxed router9 gateway on a local Unix socket";

    model = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The router9 model id used as the OpenCode fallback while gateway model
        discovery loads or is unavailable.
      '';
    };

    apiAddress = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The loopback address where sandboxed consumers reach the router9 API.
      '';
    };

    apiPort = lib.mkOption {
      type = lib.types.port;
      readOnly = true;
      description = ''
        The loopback TCP port where sandboxed consumers reach router9. The
        gateway, vibe-server and UI use separate network namespaces, so the
        same port can be exposed in each.
      '';
    };

    apiRootURL = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The root URL of the router9 HTTP service inside a consumer sandbox.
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
        Sandbox derivation providing bin/router9.
      '';
    };

    uiPackage = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      description = ''
        Sandbox derivation providing bin/router9-ui. The browser reaches the
        router9 web UI through the gateway's mounted Unix socket.
      '';
    };
  };

  config = lib.mkMerge [
    {
      services.functora.router9.model = model;
      services.functora.router9.apiAddress = apiAddress;
      services.functora.router9.apiPort = apiPort;
      services.functora.router9.apiRootURL = apiRootURL;
      services.functora.router9.apiBaseURL = apiBaseURL;
      services.functora.router9.runtimePath = runtimePath;
      services.functora.router9.socketPath = socketPath;
      services.functora.router9.package = router9Sandbox;
      services.functora.router9.uiPackage = router9UiSandbox;
    }
    (lib.mkIf cfg.enable {
      systemd.user.services.router9 = {
        description = "Sandboxed router9 gateway on a local Unix socket";
        wantedBy = ["default.target"];
        serviceConfig = {
          ExecStart = "${cfg.package}/bin/router9";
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
