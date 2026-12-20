{
  inputs,
  pkgs,
  config,
  lib,
  ...
}:
let
  inherit (pkgs.stdenv.hostPlatform) isLinux;
  cfg = config.systemModules.noctalia;
in
{
  imports = [
    inputs.luciole.homeModules.default
    inputs.noctalia.homeModules.default
  ];

  options.systemModules = {
    noctalia.enable = lib.mkEnableOption "noctalia";
  };

  config = lib.mkIf (cfg.enable && isLinux) {
    programs.noctalia = {
      enable = true;
    };

    # home.packages = [
    #   pkgs.ddcutil
    #   pkgs.bitwarden-cli
    #   pkgs.slurp
    #   pkgs.gpu-screen-recorder
    # ];

    programs.luciole.enable = true;
  };
}
