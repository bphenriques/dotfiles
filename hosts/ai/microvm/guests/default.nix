# Allocation table: listed in ../../../microvms.nix, read by ../host.nix to drive the bridge and seal.
{
  bridge = {
    name = "ai-microvm";
    gateway = "10.20.2.1";
    prefixLength = 24;
  };

  guests = {
    agent-alfredo-vm = {
      ip = "10.20.2.13";
      mac = "02:00:00:00:02:13";
      vsockCid = 5;
      serviceConfig.MemoryMax = "5G";   # guest RAM plus hypervisor overhead: the cap has to sit above microvm.mem
      credentials.image = "/run/microvm-credentials/agent-alfredo-vm.img";   # files: ./agent-alfredo-vm/credentials.nix
    };
    # Built and installed by its own project (`qv-admin deploy`), which keeps the same values in its deploy
    # parameters and checks them against /etc/microvm-slots/agent-jorge-vm.json. Change both in one sitting.
    agent-jorge-vm = {
      managed = "external";
      ip = "10.20.2.14";
      mac = "02:00:00:00:02:14";
      vsockCid = 6;
      serviceConfig.MemoryMax = "5G";   # above the guest's 4096 MiB
      credentials.image = "/run/microvm-credentials/agent-jorge-vm.img";   # files: ./agent-jorge-vm/credentials.nix
      slot = {
        tap = "vm-jorge";
        volume = "/var/lib/microvms/agent-jorge-vm/jorge-state.img";   # the guest's one persistent volume
        stateRoot = "/var/lib/jorge";   # where the guest mounts it; monitoring alerts on it
        ports = { api = 8643; site = 8080; second = 8081; };   # fronted by compute (hosts/compute/selfhost/services/jorge.nix)
      };
    };
  };
}
