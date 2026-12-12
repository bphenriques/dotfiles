{ pkgs, lib, ... }:
let
  session = {
    command = ''${lib.getExe pkgs.tuigreet} --asterisks --time --remember'';
  };
in
{
  services.greetd = {
    enable = true;
    settings = {
      default_session = session;
    };
  };

  security.pam.services.greetd.enableGnomeKeyring = true; # unlock the login keyring on login
}
