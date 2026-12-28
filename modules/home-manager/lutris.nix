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

        system = {
          game_path = "/data/Games";
          env = {
            UMU_CONTAINER_NSENTER = "1";
            PRESSURE_VESSEL_FILESYSTEMS_RW = "/data/Games/cheat-engine";
          };
        };
      };
    };
  };
}
