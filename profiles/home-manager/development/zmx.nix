# Persistent terminal sessions, resumable from any device: `zz` (packages/cli/zz). Inside one, ctrl+\ detaches.
{ lib, pkgs, self, ... }:
let
  zz = self.packages.zz;
in
{
  home.packages = [ zz pkgs.zmx ];   # zmx's own commands too: list, kill, tail, wait
  programs.zsh.plugins = [
    { inherit (zz) name; src = zz; file = "share/zsh/plugins/${zz.name}/${zz.name}.plugin.zsh"; }
  ];
  # After the prompt's own setup, which clears RPROMPT.
  programs.zsh.initContent = lib.mkAfter ''
    if [[ -n $ZMX_SESSION ]]; then RPROMPT="%F{8}$ZMX_SESSION%f"; fi
  '';
}
