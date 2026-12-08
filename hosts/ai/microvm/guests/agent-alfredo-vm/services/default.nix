{ config, lib, pkgs, self, alfredoVm, private, inputs, calendarsSync, ... }:
let
  inherit (config.my.microvm.guest) gateway;
in
{
  imports = [
    ./calendars-sync.nix
    ./cookidoo-sync.nix
    ./hermes-agent.nix
  ];

  _module.args.alfredo = inputs.agents-alfredo.lib.alfredo {
    inherit pkgs;
    facts = {
      inherit (alfredoVm) vaultRoot recipesRoot stateRoot;
      recipesUrl = self.lib.fleet.publicUrls.cook-recipes;
      speechUrl = "http://${gateway}:${toString config.fleet.ai.speechEndpoint.port}/inference";
      modelUrl = "http://${gateway}:${toString config.fleet.ai.endpoint.port}/v1";
      model = config.fleet.ai.agentModel;
      inherit (config.fleet.ai) rerankModel;
      cookidooCollection = private.cookidoo.collection;
      inherit (alfredoVm) calendarsRoot;
      defaultCalendar = private.calendars.default;
      syncCalendars = lib.getExe calendarsSync;
      budgetRoot = "${alfredoVm.vaultRoot}/finance";
      paperlessUrl = self.lib.fleet.publicUrls.paperless;
      paperlessUser = config.fleet.agents.alfredo.serviceAccount;
      paperlessPasswordFile = "/run/documents-credentials/paperless-password";   # ./hermes-agent.nix
    };
  };
}
