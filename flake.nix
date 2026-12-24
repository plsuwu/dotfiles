{
  description = "flake :)";
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    home-manager = {
      url = "github:nix-community/home-manager/release-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    zen-browser = {
      url = "github:youwen5/zen-browser-flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    noctalia = {
      url = "github:noctalia-dev/noctalia";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    luciole.url = "github:noctalia-dev/luciole/cachix";
    noctalia-greeter.url = "github:noctalia-dev/noctalia-greeter/cachix";
    noctalia-plugins = {
      url = "github:noctalia-dev/official-plugins";
      flake = false;
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      home-manager,
      noctalia,
      noctalia-plugins,
      noctalia-greeter,
      luciole,
      ...
    }@inputs:
    let
      templates = import ./templates;

      mkNixOS =
        {
          host,
          system,
          users,
        }:
        nixpkgs.lib.nixosSystem {
          inherit system;
          specialArgs = { inherit inputs; };
          modules = [
            {
              networking.hostName = host;
              nixpkgs.overlays = import ./overlays;

              _module.args = {
                hostname = host;
                username = builtins.head users;
              };
            }
            ./hosts/${host}
            ./modules/nixos
            home-manager.nixosModules.home-manager
            {
              home-manager.useGlobalPkgs = true;
              home-manager.useUserPackages = true;
              home-manager.extraSpecialArgs = { inherit inputs; };
              environment.pathsToLink = [
                "/share/applications"
                "/share/xdg-desktop-portal"
              ];
              home-manager.users = nixpkgs.lib.genAttrs users (username: {
                imports = [ ./users/${username}/home.nix ];
                _module.args.username = username;
              });
            }
          ]
          ++ map (
            username:
            nixpkgs.lib.modules.importApply ./users/${username}/nixos.nix {
              inherit username;
            }
          ) users;
        };
    in
    {
      inherit templates;

      nixosConfigurations = {
        violet = mkNixOS {
          host = "violet";
          system = "x86_64-linux";
          users = [ "please" ];
        };
      };
    };
}
