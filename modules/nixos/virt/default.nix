{
  lib,
  config,
  pkgs,
  ...
}:
let
  cfg = config.systemModules.virt;
in
{
  imports = [
    ./inetsim
  ];

  options.systemModules.virt = {
    enable = lib.mkEnableOption "virt";
    inetsim = lib.mkOption {
      type = lib.types.bool;
      default = true;
    };
  };

  config = lib.mkIf cfg.enable {
    # This no-host-IP bridge carries transparent proxy replies with public
    # source addresses. Host reverse-path routing is not meaningful for peers.
    networking.firewall.extraReversePathFilterRules = ''
      iifname "virbr-mal" accept comment "analysis-lab bridge peer traffic"
    '';
    networking.nftables.tables.analysis_lab_boundary = {
      family = "inet";
      content = ''
        chain input {
          type filter hook input priority -20; policy accept;
          iifname "virbr-mal" counter drop
        }
        chain forward {
          type filter hook forward priority -20; policy accept;
          iifname "virbr-mal" oifname != "virbr-mal" counter drop
          iifname != "virbr-mal" oifname "virbr-mal" counter drop
        }
      '';
    };

    virtualisation.libvirtd = {
      enable = true;
      qemu = {
        package = pkgs.qemu_kvm;
        runAsRoot = false;
        swtpm.enable = true;
      };

      onBoot = "ignore";
      onShutdown = "shutdown";
    };

    environment = {
      systemPackages = [
        pkgs.virt-manager
        pkgs.dmidecode
        pkgs.inetsim
        pkgs.mitmproxy
      ];
      etc."qemu/firmware".source =
        "${config.virtualisation.libvirtd.qemu.package}/share/qemu/firmware";
    };

    networking.firewall.interfaces."virbr0".allowedTCPPortRanges = [
      {
        from = 8000;
        to = 10000;
      }
    ];
  };
}
