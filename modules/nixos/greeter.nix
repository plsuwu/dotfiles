{
  lib,
  config,
  pkgs,
  inputs,
  username,
  ...
}:
let
  cfg = config.systemModules.greeter;
in
{
  imports = [ inputs.noctalia-greeter.nixosModules.default ];
  options.systemModules.greeter = {
    enable = lib.mkEnableOption "greeter";
  };

  config = lib.mkIf cfg.enable {
    services.displayManager.noctalia-greeter = {
      enable = true;
      passwordless-sync-users = [ username ];
      settings = {
        cursor = {
          theme = "myramors";
          size = 32;
          path = pkgs.myramors;
        };
      };
    };
  };
}
