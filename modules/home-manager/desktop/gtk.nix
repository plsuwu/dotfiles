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

      # TODO find a nice icon package, perhaps...
      iconTheme = {
        name = "Adwaita-dark";
        package = pkgs.adwaita-icon-theme;
      };

      gtk4.theme = config.gtk.theme;
    };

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
