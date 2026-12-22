{ self, inputs, private, lib, ... }:
{
  imports = [ inputs.home-manager.darwinModules.home-manager ];

  home-manager = {
    useGlobalPkgs = true;
    useUserPackages = true;
    sharedModules = lib.attrValues self.homeModules;
    extraSpecialArgs = { inherit self inputs private; };  # mirror the host's specialArgs into HM
  };
}
