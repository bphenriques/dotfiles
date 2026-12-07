{ lib, pkgs, config, self, ... }:
let
  mkIcon = self.lib.builders.mkNerdFontIcon { textColor = config.lib.stylix.colors.withHashtag.base07; };

  glyphs = {
    music = self.lib.glyphs."md-music";
    shuffle = self.lib.glyphs."md-shuffle_variant";
    repeat = self.lib.glyphs."md-repeat";
  };

  package = self.packages.mpc-plus.override {
    musicIcon = mkIcon "mpc-plus-track" glyphs.music;
    artistIcon = mkIcon "mpc-plus-artist" self.lib.glyphs."md-account_music";
    albumIcon = mkIcon "mpc-plus-album" self.lib.glyphs."md-album";
    # Notifications only: theme icons by name, drawn beside the text; the glyphs above are the picker's, and a file would show as album art.
    stoppedIcon = "media-playback-stop-symbolic";
    deviceIcon = "audio-speakers-symbolic";
    errorIcon = "dialog-error-symbolic";
  };
  mpc-plus = lib.getExe package;

  inherit (config.services.mpd.network) listenAddress port;
in
lib.mkIf pkgs.stdenv.hostPlatform.isLinux {
  home.packages = [ pkgs.mpc package ];

  xdg.configFile."mpc-plus/local.json".text = builtins.toJSON { host = listenAddress; inherit port; };

  # PartOf only propagates stops, so mpd starting must pull the notifier back in.
  systemd.user.services.mpc-plus-local = {
    Install.WantedBy = [ "graphical-session.target" "mpd.service" ];
    Unit = {
      Description = "mpc-plus notifications for local";
      After = [ "mpd.service" ];
      PartOf = [ "mpd.service" ];
    };
    Service = {
      Type = "simple";
      Restart = "on-failure";
      RestartSec = "5s";
      Environment = [ "MPC_PLUS_SINGLE_DEVICE=local" ];
      ExecStart = "${mpc-plus} notifications-daemon";
    };
  };

  # Short lists quick-key shows as levels, the station playing and the server in use lit.
  programs.quick-key.settings.plugins = {
    radio = { type = "command"; read = "${mpc-plus} radio-items ${self.lib.glyphs."md-radio"}"; select = "${mpc-plus} play-radio"; };
    mpdServer = { type = "command"; read = "${mpc-plus} server-items ${self.lib.glyphs."md-server"}"; select = "${mpc-plus} select-server"; };
  };

  my.quick-key.entries.music = [
    { key = "m"; desc = "Music"; width = 640; status = "music"; bar = {
      left = [ { desc = "Song"; status = "music"; format = "{song}"; } ];
      right = [
        { key = "z"; desc = "Repeat"; icon = glyphs.repeat; activeWhen = "repeat"; cmd = "${mpc-plus} toggle-repeat"; keepOpen = true; }
        { key = "x"; desc = "Shuffle"; icon = glyphs.shuffle; activeWhen = "shuffle"; cmd = "${mpc-plus} toggle-random"; keepOpen = true; }
      ];
    }; submenu = [
      { key = "p"; desc = "Play/pause"; icon = self.lib.glyphs."md-play_pause"; cmd = "${mpc-plus} play-pause"; keepOpen = true; }
      { key = "s"; desc = "Stop"; icon = self.lib.glyphs."md-stop"; cmd = "${mpc-plus} stop"; }
      { key = [ "Left" "Right" ]; desc = "Track"; icon = self.lib.glyphs."md-skip_next"; cmd = [ "${mpc-plus} previous" "${mpc-plus} next" ]; keepOpen = true; }
      { key = [ "Down" "Up" ]; desc = "Volume"; icon = self.lib.glyphs."md-volume_high"; cmd = [ "${mpc-plus} volume-decrease" "${mpc-plus} volume-increase" ]; keepOpen = true; }
      { key = [ "Ctrl+Left" "Ctrl+Right" ]; desc = "Seek"; icon = self.lib.glyphs."md-fast_forward"; cmd = [ "${mpc-plus} seek-backward" "${mpc-plus} seek-forward" ]; keepOpen = true; }
      { key = "f"; desc = "Play file..."; icon = self.lib.glyphs."md-file_music"; cmd = "${mpc-plus} dmenu-file-exec play"; }
      { key = "r"; desc = "Radio..."; icon = self.lib.glyphs."md-radio"; list = "radio"; }
      { key = "a"; desc = "Play all shuffled"; icon = self.lib.glyphs."md-playlist_play"; cmd = "${mpc-plus} play-shuffled"; }
      { key = "d"; desc = "Server..."; icon = self.lib.glyphs."md-server"; list = "mpdServer"; }
    ]; }
  ];
}
