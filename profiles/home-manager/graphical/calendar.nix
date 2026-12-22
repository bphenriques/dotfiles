{ config, lib, pkgs, self, ... }:
let
  inherit (config.programs.quick-key.calendarSync) eventsFile tasksFile exec;
  # Both levels' bars: the calendar status alone knows when the shared sync runs.
  sync = { key = "s"; desc = "Sync"; icon = self.lib.glyphs."md-sync"; status = "calendar"; format = "{updated}"; cmd = exec.sync; closes = false; };
in
lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
  programs.quick-key.calendarSync.enable = true;
  programs.quick-key.settings = {
    plugins.tasks = {
      file = tasksFile;
      inherit (exec) done reopen sync add;
      icon = self.lib.glyphs."md-format_list_checks";
    };
    # The input island on top (filtering, a new task's text), the tasks pinned below it on the top level only, then the menu and the bar.
    menu.layout = [ "input" { level = "t"; } "body" "bar" ];
    menu.bar.center = [ { desc = "Clock"; status = "clock"; } ];
    # Where you are in niri: the columns in view, the workspaces around.
    plugins.niriMinimap = { };
    menu.bar.left = [ { desc = "Workspaces"; status = "niriMinimap"; } ];
  };

  my.quick-key.entries.calendar = [
    { key = "c"; desc = "Calendar"; icon = self.lib.glyphs."md-calendar"; status = "calendar"; format = "{when} {title}|{more}"; width = 960; view = "calendar"; bar.right = [ sync ]; submenu = [
      { key = "l"; desc = "Calendars..."; icon = self.lib.glyphs."md-calendar_multiple"; action = "calendars"; }
    ]; }
  ];

  my.quick-key.entries.tasks = [
    { key = "t"; desc = "Tasks"; list = "tasks"; limit = 5; submenu = [
      { key = "t"; desc = "New task..."; action = "add"; }
      { key = "s"; desc = "Sort"; action = "sort"; }
      { key = "h"; desc = "Done"; action = "completed"; }
      (removeAttrs sync [ "status" "format" ] // { key = "y"; })   # its age stays on the Calendar bar, so the Tasks legend keeps its labels
    ]; }
  ];

  home.packages = [ (self.packages.calendar-cli.override { stateDir = dirOf eventsFile; }) ];
}
