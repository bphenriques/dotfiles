{
  # The RTX 4060 re-transcribes a window in 1.0s, the 780M in 3.4s (large-v3-turbo, 2026-11-13).
  services.voxtype.environment.VK_LOADER_DRIVERS_SELECT = "*nvidia*";
}
