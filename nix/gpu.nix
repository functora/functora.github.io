{
  roBinds = [
    "/sys/class/drm"
    "/sys/class/kfd/kfd"
    "/sys/devices/system"
    "/sys/devices/virtual/kfd/kfd"
  ];
  devices = {
    kfd = "/dev/kfd";
  };
}
