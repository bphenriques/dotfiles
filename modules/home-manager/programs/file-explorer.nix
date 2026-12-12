{ lib, pkgs, config, self, ... }:
let
  inherit (builtins) listToAttrs replaceStrings;
  inherit (lib) nameValuePair;

  cfg = config.my.programs.file-explorer;

  fileBookmarkOpt = lib.types.submodule {
    options = {
      name = lib.mkOption { type = lib.types.str; };
      path = lib.mkOption { type = lib.types.str; };
      icon = lib.mkOption { type = lib.types.nullOr lib.types.str; default = null; };
    };
  };

  mkIcon = self.lib.builders.mkNerdFontIcon { textColor = config.lib.stylix.colors.withHashtag.base07; };
in
{
  options.my.programs.file-explorer = {
    enable = lib.mkEnableOption "file-explorer";
    browser = lib.mkOption {
      description = "Package or executable to run that supports a single path argument";
      type = lib.types.coercedTo lib.types.package lib.getExe lib.types.str;
    };

    bookmarks = lib.mkOption {
      description = "File bookmarks";
      type = lib.types.listOf fileBookmarkOpt;
      default = [ ];
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [ (lib.hm.assertions.assertPlatform "my.programs.file-explorer" pkgs lib.platforms.linux) ];

    home.packages = [
      (pkgs.makeDesktopItem {
        name = "file-explorer";
        desktopName = "File Explorer";
        icon = mkIcon "file-explorer" self.lib.glyphs."md-folder_open";
        exec = cfg.browser;
        actions = let
          bookmarkToAction = b: nameValuePair (replaceStrings [" "] ["-"] b.name) {
            inherit (b) name icon;
            exec = "${cfg.browser} ${b.path}";
          };
        in listToAttrs (lib.map bookmarkToAction cfg.bookmarks);
      })
    ];
    my.xdgDefaultApps.fileBrowser = lib.mkBefore [ "file-explorer.desktop" ];

    # Set some sane defaults
    my.programs.file-explorer.bookmarks = lib.mkDefault [
      {
        name = "Documents";
        icon = mkIcon "documents" self.lib.glyphs."md-folder_file";
        path = config.xdg.userDirs.documents;
      }
      {
        name = "Pictures";
        icon = mkIcon "pictures" self.lib.glyphs."md-folder_image";
        path = config.xdg.userDirs.pictures;
      }
      {
        name = "Music";
        icon = mkIcon "music" self.lib.glyphs."md-folder_music";
        path = config.xdg.userDirs.music;
      }
      {
        name = "Downloads";
        icon = mkIcon "downloads" self.lib.glyphs."md-folder_download";
        path = config.xdg.userDirs.download;
      }
    ];
  };
}
