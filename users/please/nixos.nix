{ username }:
{
  inputs,
  pkgs,
  config,
  lib,
  ...
}:
{
  users.users.${username} = {
    isNormalUser = true;
    shell = pkgs.zsh;
    extraGroups = [
      "wheel"
      "networkmanager"
    ]
    ++ lib.optional config.hardware.i2c.enable config.hardware.i2c.group
    ++ lib.optional config.systemModules.docker.enable "docker"
    ++ lib.optional config.systemModules.virt.enable "libvirtd"
    ++ lib.optional config.programs.gamemode.enable "gamemode";

  };

  nix.registry.pls.flake = inputs.self;

  programs.zsh = {
    enable = true;
    # avoid running `compinit` multiple times
    enableGlobalCompInit = false;
    promptInit = "";
  };
  environment.variables = {
    XDG_DATA_HOME = "$HOME/.local/share";
  };

  programs.solaar = {
    enable = true;
    userService = {
      enable = true;
      window = "hide";
      batteryIcons = "symbolic";
    };
  };

  environment.systemPackages = with pkgs; [
    reaper

    opencode
    opencode-claude-auth

    umu-launcher
    winetricks
    protonup-qt
    wine64Packages.full # supports both X11 and Wayland
  ];

  programs = {
    steam = {
      enable = true;
      package = pkgs.steam;
      extraCompatPackages = [ pkgs.proton-ge-bin ];
      protontricks.enable = true;
    };
    gamemode = {
      enable = true;
      settings.general.renice = 10;
    };
  };

  # recent Wine/Proton use /dev/ntsync for Windows sync primitives when it exists.
  boot.kernelModules = [ "ntsync" ];
}
