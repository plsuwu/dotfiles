{
  pkgs,
  config,
  lib,
  ...
}:
{
  config = {
    environment.systemPackages = with pkgs; [
      file-roller
      ffmpegthumbnailer
    ];

    services.tuned.enable = true;
    services.upower.enable = true;

    services.gvfs.enable = true;
    services.tumbler.enable = true;
  };
}
