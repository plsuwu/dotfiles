{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.systemModules.lutris;
in
{
  options.systemModules.lutris = {
    enable = lib.mkEnableOption "lutris";
  };

  config = lib.mkIf cfg.enable {
    programs.lutris = {
      enable = true;
      steamPackage = pkgs.steam;

      protonPackages = [ pkgs.proton-ge-bin ];
      winePackages = [ pkgs.wine64Packages.full ];
      defaultWinePackage = pkgs.proton-ge-bin;
      extraPackages = with pkgs; [
        mangohud
        winetricks
        protontricks
        gamescope
        gamemode
      ];

      runners.wine.settings = {
        runner = {
          esync = true;
          fsync = true;
        };
        # "Default installation folder" for Wine games. Lutris's install flow uses
        # `<game_path>/<game-slug>` as each game's own prefix, so this keeps prefixes
        # off the NTFS drive (system.yml still sets /data/shared/Games for other runners).
        system.game_path = "/data/Games";
      };
    };
    # xdg.desktopEntries."net.lutris.Lutris" = {
    #   name = "Lutris";
    #   exec = "env WINEPREFIX=/data/shared/__gamedata/.main lutris %U";
    #   icon = "net.lutris.Lutris";
    #   categories = [ "Game" ];
    #   mimeType = [ "x-scheme-handler/lutris" ];
    # };
  };
}
