# How I work (./agents), given to Claude Code and omp, and the skill only Claude Code uses.
{ lib, pkgs, self, ... }:
let
  inherit (pkgs.stdenv.hostPlatform) isLinux;
  # The forge, notify topic and skills are personal; the work Mac gets only the shared rules.
  personal = builtins.replaceStrings [ "@ntfyUrl@" ] [ "${self.lib.fleet.publicUrls.ntfy}/public" ]
    (builtins.readFile ./agents/personal.md);
  context = builtins.readFile ./agents/engineering.md + lib.optionalString isLinux "\n${personal}";
in
{
  config = lib.mkMerge [
    { programs.claude-code.context = context; }
    (lib.mkIf isLinux {   # personal, and omp is Linux-only (./omp.nix)
      # By name, so the skills Claude Code syncs into the same directory stay.
      programs.claude-code.skills.delegate = ./agents/skills/delegate;
      home.file.".omp/agent/AGENTS.md".text = context;
    })
  ];
}
