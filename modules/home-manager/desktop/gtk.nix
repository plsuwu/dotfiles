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
    gtk = {
      enable = true;
      cursorTheme = {
        name = "myramors";
        package = pkgs.myramors;
      };
      theme = {
        name = "Tokyonight-Dark";
        package = pkgs.tokyonight-gtk-theme;
      };

      iconTheme = {
        name = "Adwaita";
        package = pkgs.adwaita-icon-theme;
      };

      gtk4.theme = config.gtk.theme;
    };

    xdg.configFile."gtk-4.0/gtk.css".force = true;

    dconf = {
      settings = {
        "org/gnome/desktop/interface" = {
          color-scheme = "prefer-dark";
        };
      };
    };

    home.pointerCursor = {
      enable = true;
      size = 32;
      package = pkgs.myramors;
      name = "myramors";
    };
  };
}
