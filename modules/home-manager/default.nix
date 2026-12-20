{
  pkgs,
  lib,
  ...
}:
{
  imports = [
    ./desktop
    ./nvim
    ./shell
    ./terminal
    ./vesktop
    ./noctalia

    ./browsers.nix
    ./direnv.nix
    ./git.nix
    ./zoom.nix
    ./lutris.nix
  ];

  programs.mullvad-vpn.enable = true;
  home.packages = [
    pkgs.claude-code
  ]
  ++ (import ../../packages { inherit pkgs lib; });
}
