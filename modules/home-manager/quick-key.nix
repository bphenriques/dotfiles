{ lib, ... }:
let
  named = description: lib.mkOption {
    type = lib.types.attrsOf (lib.types.listOf lib.types.anything);
    default = { };
    inherit description;
  };
in
{
  options.my.quick-key = {
    entries = named "quick-key's top-level entries by name, each module its own; menuOrder in the quick-key profile places them";
    bar = named "Items of quick-key's bar (its right) by name, each module its own; barGroups in the quick-key profile places them";
  };
}
