{ jorgeVm, ... }:
{
  microvm = {
    hypervisor = "cloud-hypervisor";
    vcpu = 2;
    mem = 4096;
    balloon = true;        # the host reclaims what the guest is not using
    deflateOnOOM = true;

    volumes = [
      { image = "jorge-state.img"; label = "jorge-state"; mountPoint = jorgeVm.stateRoot; size = 8192; } # host key, agent state, runs and store
    ];
  };
}
