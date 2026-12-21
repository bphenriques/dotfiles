# How I work and the skills every coding agent can load (./agents), given to Claude Code and omp alike.
{ lib, pkgs, self, ... }:
let
  engineering = builtins.replaceStrings [ "@ntfyUrl@" ] [ "${self.lib.fleet.publicUrls.ntfy}/public" ]
    (builtins.readFile ./agents/engineering.md);
  skills = ./agents/skills;
in
{
  config = lib.mkMerge [
    {
      programs.claude-code.context = engineering;
      # By name, so the skills Claude Code syncs into the same directory stay.
      programs.claude-code.skills = lib.genAttrs [ "delegate" ] (name: skills + "/${name}");
    }
    (lib.mkIf pkgs.stdenv.hostPlatform.isLinux {   # omp is Linux-only (./omp.nix)
      home.file.".omp/agent/AGENTS.md".text = engineering;
      programs.omp.settings.skills.customDirectories = [ "${skills}" ];
    })
  ];
}
