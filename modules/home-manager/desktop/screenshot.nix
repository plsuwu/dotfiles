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
    home.packages = [
      pkgs.grimblast
      pkgs.wf-recorder
      pkgs.slurp
    ];
  };
}
