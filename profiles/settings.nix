{
  nix.settings = {
    experimental-features = [ "nix-command" "flakes" ]; # Enable nix flakes.
    use-xdg-base-directories = true;                    # Hide ~/.nix-profile and ~/.nix-defexpr
    warn-dirty = false;                                 # I know...
    auto-optimise-store = true;                         # Optimise the store when building
    extra-substituters = [ "https://nix-community.cachix.org" ];   # unfree and out-of-Hydra builds (libretro cores)
    extra-trusted-public-keys = [ "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs=" ];
  };
  nixpkgs.config.allowUnfree = true; # I was maintaining a list.. because it was _nicer_ and _explicit_ but.. I am lazy.
}
