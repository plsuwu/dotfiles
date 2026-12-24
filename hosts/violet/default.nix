{
  inputs,
  hostname,
  ...
}:
{
  imports = [ ./hardware-configuration.nix ];

  config.systemModules = {
    boot.enable = true;
    display.enable = true;
    docker.enable = true;
    greeter.enable = true;
    nh.enable = true;
    nix-ld.enable = true;
    obs.enable = true;
    sound.enable = true;
    # NOTE: SSH needs authorized key (`users.users.<name>.openssh.authorizedKeys.keys`)
    #       prior to enabling
    sshd.enable = false;
    virt.enable = true;
    # noctalia.enable = true;
  };

  config = {
    fonts.enableDefaultPackages = true;
    networking.hostName = hostname;
    time.timeZone = "Australia/Brisbane";
    system.stateVersion = "25.11";
    i18n.defaultLocale = "en_US.UTF-8";

    services.fstrim.enable = true;
    nixpkgs.config.allowUnfree = true;
    nix.settings = {
      download-buffer-size = 524288000;
      extra-substituters = [ "https://noctalia.cachix.org" ];
      extra-trusted-public-keys = [
        "noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
      ];
      experimental-features = [
        "nix-command"
        "flakes"
      ];

      trusted-users = [
        "root"
        "@wheel"
      ];
    };
    documentation = {
      enable = true;
      man.enable = true;
      man.cache.enable = true;
    };
  };
}
