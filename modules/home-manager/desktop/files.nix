{
  inputs,
  pkgs,
  config,
  lib,
  ...
}:
let
  cfg = config.systemModules.desktop;
  inherit (pkgs.stdenv.hostPlatform) isLinux;
in
{
  config = lib.mkIf (cfg.enable && isLinux) {
    xdg.desktopEntries.luciole = {
      name = "Luciole";
      exec = "${
        inputs.luciole.packages.${pkgs.stdenv.hostPlatform.system}.default
      }/bin/luciole";
    };

    xdg.mimeApps = {
      enable = true;
      defaultApplications = {
        "inode/directory" = [ "luciole.desktop" ];
        "application/x-gnome-saved-search" = [ "luciole.desktop" ];
      };
    };
  };
}
