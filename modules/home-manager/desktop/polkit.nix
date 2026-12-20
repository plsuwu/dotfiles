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
    # systemd.user.services.polkit-gnome-authentication-agent-1 = {
    #   Unit.Description = "Polkit Gnome Authentication Agent";
    #
    #   Service = {
    #     type = "simple";
    #     ExecStart = "${pkgs.polkit_gnome}/libexec/polkit-gnome-authentication-agent-1";
    #     Restart = "on-failure";
    #     RestartSec = 1;
    #     TimeoutStopSec = 10;
    #   };
    #
    #   Install.WantedBy = [ "hyprland-session.target" ];
    # };
  };
}
