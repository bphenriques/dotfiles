# systemd hardening for the units the microvm host module creates.
{
  # Confines the unprivileged VMM to this VM's state; cloud-hypervisor is tap-native so empty caps don't break networking.
  vmSandbox = {
    ProtectSystem = "strict";
    PrivateTmp = true;
    ProtectHome = true;
    NoNewPrivileges = true;
    CapabilityBoundingSet = "";
    LockPersonality = true;
    RestrictSUIDSGID = true;
    ProtectClock = true;
    ProtectKernelTunables = true;
    ProtectKernelModules = true;
    ProtectControlGroups = true;
    ProtectProc = "invisible";
    ProcSubset = "pid";
    DevicePolicy = "closed";
    DeviceAllow = [ "/dev/kvm rw" "/dev/net/tun rw" ];
    RestrictNamespaces = true;
    SystemCallArchitectures = "native";
    RestrictRealtime = true;
    MemoryDenyWriteExecute = true;
    RestrictAddressFamilies = [ "AF_UNIX" "AF_INET" "AF_INET6" "AF_NETLINK" ];
    SystemCallFilter = [ "@system-service" ];
  };
}
