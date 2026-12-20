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
    home.packages = with pkgs; [
      openmoji-color
      font-awesome_5
      iosevka
      inter
      aporetic
      nerd-fonts.iosevka
      nerd-fonts.symbols-only

      noto-fonts
      noto-fonts-color-emoji

      # fix broken chinese/japanese/.. font rendering in chromium derivatives
      noto-fonts-cjk-serif
      noto-fonts-cjk-sans
      rodinNTLG
    ];

    fonts.fontconfig = {
      enable = true;
      defaultFonts.emoji = [ "Noto Color Emoji" ];
    };
  };
}
