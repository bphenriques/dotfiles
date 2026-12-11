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
    bar = named "Items of quick-key's bar (its right) by name, each module its own; barOrder in the quick-key profile places them";
    desktop = lib.mkOption { type = lib.types.listOf lib.types.anything; default = [ ]; description = "Rows other modules add to the laptop's Desktop level"; };
  };
}
