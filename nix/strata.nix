{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.services.functora.strata;

  strataRevision = "f464cd92b7d407e65a9a56bc345e12b9d21983eb";
  strataNarHash = "sha256-BbnztRetsT0QqDneW+NyJ15fYh/TVHGu3wfp5b7lYrk=";
  strataFlake = builtins.getFlake "tarball+https://github.com/functora/Strata/archive/${strataRevision}.tar.gz?narHash=${strataNarHash}";
  strataSystem = pkgs.stdenv.hostPlatform.system;
  strataPackage = strataFlake.packages.${strataSystem}.strata-obliterated;

  # The model the pinned upstream package serves, under the id its Terminal gives it. New Strata packages
  # carry the id themselves; the lock fallback keeps older pinned packages working.
  strataModel = strataPackage.modelId or (let
    lock = builtins.fromJSON (builtins.readFile "${strataFlake.outPath}/flake.lock");
    url = lock.nodes."model-obliterated".locked.url or "";
    matched = builtins.match ".*/([^/]+)" url;
    name = if matched == null then "model" else builtins.head matched;
  in
    lib.replaceStrings ["."] ["-"] (lib.toLower (lib.replaceStrings ["_"] ["-"] name)));

  # The name of the server's home directory. It is the directory the sandbox
  # that talks to the server mounts inside its own home, so the socket is at
  # the same place for both sides.
  homeName = "strata";

  # The socket the server answers on. It lives in the server's home directory,
  # the one place the sandbox writes to, so the socket needs no bind of its
  # own. The sandbox that talks to the server reaches it by mounting that
  # directory inside its own home, under the server's name, where the socket
  # sits among the server's files.
  socketName = "strata.sock";
  socketPath = "${homeName}/${socketName}";

  gpuRoBinds = [
    "/sys/class/drm"
    "/sys/class/kfd/kfd"
    "/sys/devices/system"
    "/sys/devices/virtual/kfd/kfd"
  ];
  gpuDevBinds = [
    "/dev/kfd"
  ];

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
      --host 127.0.0.1 \
      --port 8080 \
      --offline &
    strata_pid=$!

    socat "UNIX-LISTEN:$strata_socket,fork,mode=0600,unlink-early" "TCP:127.0.0.1:8080" &
    bridge_pid=$!

    wait -n "$strata_pid" "$bridge_pid"
  '';

  # The upstream package brings the engine, the ROCm 5.7 it was compiled against, the Python runtime,
  # the tokenizer and the model: its closure is what the sandbox binds. bash and coreutils are what the
  # upstream wrapper needs (its shebang is /usr/bin/env bash; it calls dirname, readlink and mkdir), and
  # socat carries the Unix socket the server answers on.
  runtimeInputs = [
    strataPackage
    pkgs.bash
    pkgs.coreutils
    pkgs.socat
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
        ++ gpuRoBinds;
    }
    {
      path = ["bubblewrap" "bind"];
      update = prev: prev // {dev = gpuDevBinds;};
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

    socketPath = lib.mkOption {
      type = lib.types.str;
      readOnly = true;
      description = ''
        The Unix socket the server is reached through, as a path relative to
        the home directory of the sandbox that talks to it: the server's home
        directory is mounted there under the server's name.
      '';
    };
  };

  config = lib.mkMerge [
    {
      services.functora.strata.model = strataModel;
      services.functora.strata.socketPath = socketPath;
    }
    (lib.mkIf cfg.enable {
      systemd.user.services.strata = {
        description = "Sandboxed Strata inference server on a local Unix socket";
        wantedBy = ["default.target"];
        serviceConfig = {
          ExecStart = "${strataSandbox}/bin/strata";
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
