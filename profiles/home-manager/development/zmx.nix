# Persistent terminal sessions, resumable from any device: `zz` (packages/cli/zz). Inside one, ctrl+\ detaches.
{ pkgs, self, ... }:
let
  zz = self.packages.zz;
in
{
  home.packages = [ zz pkgs.zmx ];   # zmx's own commands too: list, kill, tail, wait
  programs.zsh.plugins = [
    { inherit (zz) name; src = zz; file = "share/zsh/plugins/${zz.name}/${zz.name}.plugin.zsh"; }
  ];
}
