_:
let
  username = "bruno.henriques";
in
{
  imports = [
    ../../profiles/darwin
  ];

  homebrew = {
    taps = [
      { name = "Scalr/scalr"; trusted = true; }
    ];

    casks = [
      "cursor"
      "cursor-cli"
      "visual-studio-code"
    ];

    brews = [
      # Infrastructure / DevOps
      "scalr"
      "helm"
      "colima"
      "docker"
      "docker-compose"

      # Scala (JDK via SDKMAN, ./sdkman.nix)
      "bazelisk"
      "sbt"
      "scala-cli"
      "metals"

      # Typescript
      "yarn"    # Package manager
      "pnpm@10" # Package Manager: Requires brew link --overwrite pnpm@10
    ];
  };

  nix.settings.trusted-users = [ username ];
  system.primaryUser = username;

  users.users.${username}.home = "/Users/${username}";
  home-manager.users.${username} = ./brunohenriques.nix;

  system.stateVersion = 6;
}
