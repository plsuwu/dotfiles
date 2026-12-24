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
  noctaliaPath = "${config.home.homeDirectory}/src/dotfiles/modules/home-manager/noctalia";
  link = path: config.lib.file.mkOutOfStoreSymlink "${noctaliaPath}/${path}";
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
    home.packages = [ pkgs.libnotify ];
    programs.luciole.enable = true;

    programs.noctalia = {
      enable = true;

      # patch to order workspaces statically by number instead of grouping
      # them by monitor
      package =
        inputs.noctalia.packages.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs
          (prev: {
            patches = (prev.patches or [ ]) ++ [ ./workspaces-global-order.patch ];
          });
    };

    xdg.stateFile."noctalia/settings.toml".source = link "settings.toml";
    xdg.configFile."noctalia/palettes".source = link "palettes";
    home.file."Pictures/wallpapers".source = link "wallpapers";
  };
}
