# Shared building blocks for the sandboxed Unix-socket bridges.
#
# A bridge has exactly two shapes:
#
#   listenTcp  — listen on TCP at tcpAddress:tcpPort and forward each
#                connection to the Unix socket at socketPath.
#   listenUnix — listen on the Unix socket at socketPath and forward each
#                connection to TCP at tcpAddress:tcpPort.
#
# Both return the socat command line to start in the background. Callers keep
# ownership of child-process cleanup, readiness checks, and error reporting.
{pkgs}:
let
  socat = "${pkgs.socat}/bin/socat";
  sleep = "${pkgs.coreutils}/bin/sleep";

  # Validate invariants at evaluation time so malformed values never reach a
  # shell script.
  checkedPort = port:
    if !(builtins.isInt port)
    then throw "common-bridge: tcpPort must be an integer, got ${builtins.typeOf port}"
    else if port < 1 || port > 65535
    then throw "common-bridge: tcpPort must be in 1..65535, got ${toString port}"
    else port;

  checkedAttempts = attempts:
    if !(builtins.isInt attempts)
    then throw "common-bridge: attempts must be an integer, got ${builtins.typeOf attempts}"
    else if attempts < 0
    then throw "common-bridge: attempts must be non-negative, got ${toString attempts}"
    else attempts;
in {
  listenTcp = {
    socketPath,
    tcpAddress,
    tcpPort,
  }:
    "${socat} \"TCP-LISTEN:${toString (checkedPort tcpPort)},bind=${tcpAddress},reuseaddr,fork\" \"UNIX-CONNECT:${socketPath}\"";

  listenUnix = {
    socketPath,
    tcpAddress,
    tcpPort,
  }:
    "${socat} \"UNIX-LISTEN:${socketPath},fork,mode=0600,unlink-early\" \"TCP:${tcpAddress}:${toString (checkedPort tcpPort)}\"";

  # Wait up to `attempts` × 0.1s for the Unix socket at socketPath to appear.
  waitForSocket = {
    socketPath,
    attempts,
  }:
    let
      count = checkedAttempts attempts;
    in
      if count == 0
      then ""
      else ''
        for ((attempt = 0; attempt < ${toString count}; attempt++)); do
          if [ -S "${socketPath}" ]; then
            break
          fi
          ${sleep} 0.1
        done
      '';
}
