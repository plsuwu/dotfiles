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
  options.systemModules.virt = {
    enable = lib.mkEnableOption "virt";
  };

  config = lib.mkIf cfg.enable {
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
        pkgs.mitmproxy
      ];
      etc."qemu/firmware".source =
        "${config.virtualisation.libvirtd.qemu.package}/share/qemu/firmware";
    };

    networking.firewall.interfaces = lib.mkMerge [
      (lib.genAttrs
        [
          "virbr0"
          "virbr1"
          "virbr2"
        ]
        (_: {
          allowedTCPPorts = [ 53 ];
          allowedUDPPorts = [
            53
            67
          ];
        })
      )

      # virbr1 is the bridge of the `nat100` network.
      {
        "virbr1".allowedTCPPortRanges = [
          {
            from = 8000;
            to = 10000;
          }
        ];
      }
    ];
  };
}
