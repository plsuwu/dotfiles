{
  lib,
  config,
  pkgs,
  ...
}:
let
  cfg = config.systemModules.display;
in
{
  options.systemModules.display = {
    enable = lib.mkEnableOption "display";
  };

  config = lib.mkIf cfg.enable {
    programs.hyprland.enable = true;

    services.gnome.gnome-keyring.enable = true;
    services.dbus.packages = [ pkgs.gcr_4 ];

    programs.gpu-screen-recorder.enable = true;
    environment.systemPackages = [
      pkgs.ddcutil
      pkgs.bitwarden-cli
    ];

    hardware = {
      graphics = {
        enable = true;
      };

      nvidia = {
        open = true;
        package = config.boot.kernelPackages.nvidiaPackages.latest;

        nvidiaSettings = true;
        modesetting.enable = true;
      };
    };

    services.xserver.videoDrivers = [ "nvidia" ];
    environment.sessionVariables = {
      NIXOS_OZONE_WL = "1";
      __GL_SHADER_DISK_CACHE_SIZE = "12000000000";
      __GL_SHADER_DISK_CACHE_SKIP_CLEANUP = "1";
    };
  };
}
