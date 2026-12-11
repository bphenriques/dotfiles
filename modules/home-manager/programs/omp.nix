{ lib, pkgs, ... }:
{
  options.my.programs.omp = {
    providers = lib.mkOption {
      type = lib.types.attrsOf (pkgs.formats.yaml { }).type;
      default = { };
      description = "Model providers written to omp's models.yml";
    };
  };
}
