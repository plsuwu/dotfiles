{
  pkgs,
  lib,
  config,
  ...
}:
let
  cfg = config.systemModules.desktop;
  inherit (pkgs.stdenv.hostPlatform) isLinux;
in
{
  config = lib.mkIf (cfg.enable && isLinux) {
    xdg.portal = {
      enable = true;
      # The Hyprland module adds xdg-desktop-portal-hyprland itself.
      extraPortals = with pkgs; [
        xdg-desktop-portal-gtk
        gnome-keyring
      ];

      config = {
        hyprland = {
          default = [
            "hyprland"
            "gtk"
          ];
          "org.freedesktop.impl.portal.Secret" = [ "gnome-keyring" ];
        };
        common.default = [ "gtk" ];
      };
    };

    xdg.autostart.enable = true;

    xdg.userDirs = {
      enable = true;
      setSessionVariables = true;
      pictures = "${config.home.homeDirectory}/Pictures";
    };
  };
}
