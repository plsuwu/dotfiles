{
  lib,
  config,
  pkgs,
  inputs,
  ...
}:
let
  cfg = config.systemModules.greeter;
in
{
  imports = [ inputs.noctalia-greeter.nixosModules.default ];
  options.systemModules.greeter = {
    enable = lib.mkEnableOption "greeter";
  };

  config = lib.mkIf cfg.enable {
    environment.pathsToLink = [
      "/share/applications"
      "/share/xdg-desktop-portal"
    ];

    programs.hyprland.enable = true;

    services.displayManager.noctalia-greeter = {
      enable = true;
      passwordless-sync-users = [ "please" ];
      settings = {
        cursor = {
          theme = "myramors";
          size = 32;
          path = pkgs.myramors;
        };
      };
    };
  };
}
