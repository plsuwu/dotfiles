{
  config,
  lib,
  pkgs,
  username,
  ...
}:
let
  inherit (config.users.users.${username}) home;
  mkOVPNPath = name: "config ${home}/Documents/OVPN/${name}.ovpn";
in
{
  networking = {
    networkmanager = {
      enable = lib.mkDefault true;
      plugins = [
        pkgs.networkmanager-openvpn
      ];
    };

    firewall = {
      enable = lib.mkDefault true;
      logReversePathDrops = true;
    };
  };

  networking.nftables.enable = true;
  services.resolved = {
    enable = true;
    settings.Resolve = {
      DNS = "127.0.0.1";
      Domains = "~htb";
    };
  };

  services.dnsmasq = {
    enable = true;
    resolveLocalQueries = false;
    settings = {
      hostsdir = "/var/lib/htb-hosts";
      listen-address = "127.0.0.1";
      bind-interfaces = true;
      no-resolv = true;
      local = "/htb/";
    };
  };

  systemd.tmpfiles.rules = [ "d /var/lib/htb-hosts 0775 root wheel -" ];

  services.mullvad-vpn.enable = true;
  hardware.bluetooth.enable = false;

  services.openvpn.servers = {
    htbAU2 = {
      config = mkOVPNPath "machines_au-2";
      autoStart = false;
    };
    htbArenaAU = {
      config = mkOVPNPath "release_arena_au-release-1";
      autoStart = false;
    };
  };
}
