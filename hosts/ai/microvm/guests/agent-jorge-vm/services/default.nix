{ pkgs, inputs, jorgeVm, ... }:
{
  imports = [
    ./quero-ver.nix
    ./hermes-agent.nix
  ];

  # The agent's definition lives in the project repository. Its tools run from the checkout's own environment.
  _module.args.jorge = inputs.quero-ver.lib.jorge {
    inherit pkgs;
    facts.tools = [
      "${pkgs.coreutils}/bin/env" "QUERO_VER_HOME=${jorgeVm.work}"
      "${jorgeVm.repo}/.venv/bin/python" "-m" "quero_ver.app.jorge_mcp"
    ];
  };
}
