{
  lib,
  pkgs,
  config,
  ...
}:
let
  cfg = config.systemModules.desktop;
  inherit (pkgs.stdenv.hostPlatform) isLinux;
in
{
  config = lib.mkIf (cfg.enable && isLinux) {
    qt = {
      enable = true;
      platformTheme.name = "gtk3";
    };
  };
}
