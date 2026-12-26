# Shared building blocks for sandboxed local gateways and their web UI.
{pkgs}: let
  commonBridge = import ./common-bridge.nix {inherit pkgs;};
  curl = "${pkgs.curl}/bin/curl";
  date = "${pkgs.coreutils}/bin/date";
  sleep = "${pkgs.coreutils}/bin/sleep";

  checkedTimeout = timeout:
    if !(builtins.isInt timeout)
    then throw "common-gateway: timeoutSeconds must be an integer, got ${builtins.typeOf timeout}"
    else if timeout < 0
    then throw "common-gateway: timeoutSeconds must be non-negative, got ${toString timeout}"
    else timeout;

  runtimeMount = {
    runtimePath,
    consumerRuntimeDirName,
  }: sloth: [
    (sloth.mkdir (sloth.concat' sloth.homeDir "/${runtimePath}"))
    (sloth.concat' sloth.homeDir "/${consumerRuntimeDirName}")
  ];
in {
  # The gateway has no desktop, GPU or D-Bus requirements. Clearing the host
  # environment keeps service configuration inside the sandbox.
  overlay = _: [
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

  # The gateway runtime is exposed at the same dedicated consumer path in every
  # sandbox. Mounting the directory, rather than the socket inode, keeps the
  # path usable when the gateway replaces the socket on restart.
  uiOverlay = {
    runtimePath,
    consumerRuntimeDirName,
  }: sloth: [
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
        ++ [(runtimeMount {inherit runtimePath consumerRuntimeDirName;} sloth)];
    }
  ];

  uiRuntimeInputs = [
    pkgs.bash
    pkgs.coreutils
    pkgs.curl
  ];

  # Wait for the gateway health endpoint before opencode starts. If the server
  # exits during startup, fail immediately instead of waiting for the timeout.
  waitForGateway = {
    label,
    serverPid,
    healthURL,
    timeoutSeconds,
  }: let
    timeout = checkedTimeout timeoutSeconds;
  in ''
    ready_deadline=$(($(${date} +%s) + ${toString timeout}))
    gateway_ready=0
    while [ "$(${date} +%s)" -le "$ready_deadline" ]; do
      if ! kill -0 "${serverPid}" 2>/dev/null; then
        echo "${label}: the server exited before becoming ready" >&2
        wait "${serverPid}" 2>/dev/null || true
        exit 1
      fi
      if ${curl} --fail --silent --max-time 1 "${healthURL}" >/dev/null 2>&1; then
        gateway_ready=1
        break
      fi
      ${sleep} 0.1
    done
    if [ "$gateway_ready" -ne 1 ]; then
      echo "${label}: the server did not become ready within ${toString timeout}s" >&2
      exit 1
    fi
  '';

  mkUiScript = {
    label,
    displayName,
    socketPath,
    apiAddress,
    apiPort,
    apiRootURL,
    healthPath,
    readyTimeoutSeconds,
    socketWaitAttempts,
    browserCommand,
  }: let
    timeout = checkedTimeout readyTimeoutSeconds;
  in ''
    gateway_socket="$HOME/${socketPath}"
    gateway_ui_bridge_pid=""
    gateway_ui_browser_pid=""

    cleanup() {
      if [ -n "$gateway_ui_bridge_pid" ]; then
        kill "$gateway_ui_bridge_pid" 2>/dev/null || true
        wait "$gateway_ui_bridge_pid" 2>/dev/null || true
      fi
    }

    stop() {
      if [ -n "$gateway_ui_browser_pid" ]; then
        kill "$gateway_ui_browser_pid" 2>/dev/null || true
        wait "$gateway_ui_browser_pid" 2>/dev/null || true
      fi
      exit "$1"
    }

    trap cleanup EXIT
    trap 'stop 143' TERM
    trap 'stop 130' INT

    # Wait for the socket to appear
    ${commonBridge.waitForSocket {
      socketPath = "$gateway_socket";
      attempts = socketWaitAttempts;
    }}
    if [ ! -S "$gateway_socket" ]; then
      echo "${label}: no ${displayName} socket at $gateway_socket" >&2
      exit 1
    fi

    # Socat bridge: UI connects via TCP to the Unix socket
    ${commonBridge.listenTcp {
      socketPath = "$gateway_socket";
      tcpAddress = apiAddress;
      tcpPort = apiPort;
    }} &
    gateway_ui_bridge_pid=$!

    ready_deadline=$(($(${date} +%s) + ${toString timeout}))
    gateway_ui_ready=0
    while [ "$(${date} +%s)" -le "$ready_deadline" ]; do
      if ${curl} --fail --silent --max-time 1 "${apiRootURL}${healthPath}" >/dev/null 2>&1; then
        gateway_ui_ready=1
        break
      fi
      ${sleep} 0.1
    done
    if [ "$gateway_ui_ready" -ne 1 ]; then
      echo "${label}: ${displayName} did not become ready through $gateway_socket" >&2
      exit 1
    fi

    ${browserCommand} "${apiRootURL}/" &
    gateway_ui_browser_pid=$!
    wait "$gateway_ui_browser_pid"
  '';
}
