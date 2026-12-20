{
  description = "flake :)";
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    nur.url = "github:nix-community/NUR";
    home-manager = {
      url = "github:nix-community/home-manager/release-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nh = {
      url = "github:nix-community/nh";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    zen-browser = {
      url = "github:youwen5/zen-browser-flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    luciole.url = "github:noctalia-dev/luciole";
    noctalia = {
      url = "github:noctalia-dev/noctalia";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    noctalia-plugins = {
      url = "github:noctalia-dev/official-plugins";
      flake = false;
    };
    noctalia-greeter = {
      url = "github:noctalia-dev/noctalia-greeter";
      inputs.nixpkgs.follows = "nixpkgs";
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
            }
            ./hosts/${host}
            ./modules/nixos
            home-manager.nixosModules.home-manager
            {
              home-manager.useGlobalPkgs = true;
              home-manager.useUserPackages = true;
              home-manager.extraSpecialArgs = { inherit inputs; };
              home-manager.users = nixpkgs.lib.genAttrs users (username: {
                imports = [ ./users/${username}/home.nix ];
                _module.args.username = username;
              });
            }
          ]
          ++ map (username: {
            imports = [ ./users/${username}/nixos.nix ];
            _module.args.username = username;
            _module.args.hostname = host;
          }) users;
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
