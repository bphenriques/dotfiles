{
  description = "bphenriques's fleet";
  nixConfig = {
    extra-substituters = [
      "https://nix-community.cachix.org"
      "https://nixpkgs-wayland.cachix.org"
   ];
    extra-trusted-public-keys = [
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      "nixpkgs-wayland.cachix.org-1:3lwxaILxMRkVhehr5StQprHdEo4IrE8sRho9R9HOLYA="
   ];
  };

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";          # Stable(ish) enough. Plus home-manager is _always_ on unstable.

    # Personal flakes
    dotfiles-private.url = "git+ssh://git@github.com/bphenriques/dotfiles-private"; # Private dotfiles
    dotfiles-private.inputs.nixpkgs.follows = "nixpkgs";
    selfhost-nix.url = "github:bphenriques/selfhost-nix";                           # Selfhost abstractions
    selfhost-nix.inputs.nixpkgs.follows = "nixpkgs";
    agents-alfredo.url = "github:bphenriques/agents-alfredo";                       # Household assistant
    agents-alfredo.inputs.nixpkgs.follows = "nixpkgs";
    agents-alfredo.inputs.hermes-agent.follows = "hermes-agent";
    quick-key.url = "github:bphenriques/quick-key/v0.27.0";                         # Keyboard menu (Quickshell)
    quick-key.inputs.nixpkgs.follows = "nixpkgs";
    quick-key.inputs.home-manager.follows = "home-manager";

    # Community flakes
    ## Basic
    home-manager.url = "github:nix-community/home-manager";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";
    nix-darwin.url = "github:lnl7/nix-darwin/master";
    nix-darwin.inputs.nixpkgs.follows = "nixpkgs";
    stylix.url = "github:danth/stylix";                                 # Consistent coloring across my system. I can still tweak manually.
    tinted-schemes.follows = "stylix/tinted-schemes";
    sops-nix.url = "github:Mic92/sops-nix";                             # Manage secrets using sops
    sops-nix.inputs.nixpkgs.follows = "nixpkgs";
    disko.url = "github:nix-community/disko";                           # Declaratively describe my disks layout
    disko.inputs.nixpkgs.follows = "nixpkgs";
    treefmt-nix.url = "github:numtide/treefmt-nix";                     # Unified formatter for multiple languages
    nix-index-database.url = "github:nix-community/nix-index-database"; # Pre-built nix-index database for comma
    nix-index-database.inputs.nixpkgs.follows = "nixpkgs";

    ## Extra packages
    nur.url = "github:nix-community/nur";                               # Collection of packages. Use it for Firefox extensions
    microvm.url = "github:microvm-nix/microvm.nix";                     # Lightweight, isolated guests
    microvm.inputs.nixpkgs.follows = "nixpkgs";
    hermes-agent.url = "github:NousResearch/hermes-agent/v0.23.5";   # Local-LLM assistant
    # Own nixpkgs until hermes stops patching patchelf: the patch targets 0.19.2 and nixpkgs is back on 0.15.2.
    hermes-agent.inputs.home-manager.follows = "home-manager";
    omp.url = "github:can1357/oh-my-pi/v19.4.0";                        # Terminal coding agent. No binary cache, so keep upstream's tested nixpkgs.

    ## Data
    nerd-fonts-glyphs.url = "file+https://raw.githubusercontent.com/ryanoasis/nerd-fonts/v3.5.0/glyphnames.json"; # Glyph names, the release nixpkgs ships
    nerd-fonts-glyphs.flake = false;
  };

  outputs = inputs @ { self, nixpkgs, treefmt-nix, ... }:
    let
      generators = import ./lib/generators.nix { inherit (nixpkgs) lib; };
      hostBuilders = import ./lib/hosts.nix { inherit nixpkgs self inputs; };
      inherit (generators) forAllSystems readModulesAttrs;
      inherit (hostBuilders) mkNixosHost mkMicrovmGuest mkDarwinHost;

      evalChecks = system: nixpkgs.lib.mapAttrs'
        (name: cfg: nixpkgs.lib.nameValuePair "nixos-${name}" cfg.config.system.build.toplevel)
        (nixpkgs.lib.filterAttrs (_: cfg: cfg.pkgs.stdenv.hostPlatform.system == system) self.nixosConfigurations);
      treefmtEval = forAllSystems (system: treefmt-nix.lib.evalModule nixpkgs.legacyPackages.${system} ./treefmt.nix);
      fleetFacts = import ./lib/fleet.nix {
        inherit (self) nixosConfigurations;
        inherit (nixpkgs) lib;
        producers = [ "compute" ];   # selfhost hosts that supply landing-page services
      };
    in {
      # Nerd Font glyphs by name, e.g. self.lib.glyphs."md-cog".
      lib.glyphs =
        let
          names = builtins.fromJSON (builtins.readFile inputs.nerd-fonts-glyphs);
          shipped = builtins.head (nixpkgs.lib.splitString "+" nixpkgs.legacyPackages.x86_64-linux.nerd-fonts.hack.version);
        in
        assert nixpkgs.lib.assertMsg (names.METADATA.version == shipped)
          "nerd-fonts-glyphs is ${names.METADATA.version} but nixpkgs ships ${shipped}: point its URL at that release";
        nixpkgs.lib.mapAttrs (_: glyph: glyph.char) (removeAttrs names [ "METADATA" ]);
      lib.builders = forAllSystems (system:
        import ./lib/builders.nix {
          inherit (nixpkgs) lib;
          pkgs = nixpkgs.legacyPackages.${system};
        }
      );
      apps      = import ./apps { inherit nixpkgs self generators fleetFacts; };
      packages  = import ./packages { inherit nixpkgs generators; builders = self.lib.builders; };
      overlays  = import ./overlays inputs;
      checks    = forAllSystems (system:
        let pkgs = nixpkgs.legacyPackages.${system}; in {
          formatting = treefmtEval.${system}.config.build.check self;
          fleet-json = pkgs.runCommandLocal "fleet-json-check" { } ''
            diff -u ${./fleet.json} ${(pkgs.callPackage ./apps/fleet-json { inherit fleetFacts; }).json} \
              || { echo "fleet.json is stale: nix run .#fleet-json" >&2; exit 1; }
            touch "$out"
          '';
        } // evalChecks system);
      formatter = forAllSystems (system: treefmtEval.${system}.config.build.wrapper);
      devShells = forAllSystems (system: {
        default = import ./shell.nix { pkgs = nixpkgs.legacyPackages.${system}; };
        infra = import ./infra/shell.nix { pkgs = nixpkgs.legacyPackages.${system}; };
      });

      # Modules
      nixosModules        = readModulesAttrs ./modules/nixos;
      homeManagerModules  = readModulesAttrs ./modules/home-manager;

      # Hosts
      nixosConfigurations = let
        # External guests (`managed = "external"`) are built by their own project; the host keeps only their slot.
        hostManaged = nixpkgs.lib.filterAttrs (_: entry: (entry.managed or "host") == "host");
        microvmGuests = nixpkgs.lib.concatMapAttrs (host: table: nixpkgs.lib.mapAttrs (name: entry: mkMicrovmGuest {
          hostName = name;
          configPath = ./hosts/${host}/microvm/guests/${name};
          inherit fleetFacts;
          guestPlacement = {
            inherit (entry) ip mac vsockCid;
            inherit (table.bridge) gateway prefixLength;
            credentials = entry.credentials or { };
          };
        }) (hostManaged table.guests)) (import ./hosts/microvms.nix);
      in {
        laptop = mkNixosHost {
          hostName = "laptop";
          configPath = ./hosts/laptop;
          extraOverlays = [ inputs.nur.overlays.default ];
        };
        compute = mkNixosHost {
          hostName = "compute";
          configPath = ./hosts/compute;
        };
        storage = mkNixosHost {
          hostName = "storage";
          configPath = ./hosts/storage;
        };
        ai = mkNixosHost {
          hostName = "ai";
          configPath = ./hosts/ai;
        };
      } // microvmGuests;

      darwinConfigurations.work-macos = mkDarwinHost {
        hostName = "work-macos";
        configPath = ./hosts/work-macos;
      };
    };
}
