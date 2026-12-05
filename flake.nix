{
  inputs = {
    nixpkgs.url = "https://flakehub.com/f/DeterminateSystems/nixpkgs-26.05-chilled/0.1";
    nixpkgs-unstable.url = "https://flakehub.com/f/DeterminateSystems/nixpkgs-weekly/0.1";
    darwin.url = "github:lnl7/nix-darwin/nix-darwin-26.05";
    darwin.inputs.nixpkgs.follows = "nixpkgs";
    disko.url = "github:nix-community/disko";
    disko.inputs.nixpkgs.follows = "nixpkgs";
    kolide-launcher.url = "github:/kolide/nix-agent/main";
    kolide-launcher.inputs.nixpkgs.follows = "nixpkgs";
    flake-utils.url = "github:numtide/flake-utils";
    rex.url = "https://pkgs.superlogical.com/rex/nix/stable.tar.gz";
    rex.inputs.nixpkgs.follows = "nixpkgs";
  };
  outputs = { self, nixpkgs, nixpkgs-unstable, darwin, disko, kolide-launcher, flake-utils, ... }@attrs:
    let
      unstablePkgsFor = system: import nixpkgs-unstable {
        inherit system;
        overlays = [
          (_: prev: {
            # emacs -> mailutils -> nss_wrapper is broken on darwin
            notmuch = prev.notmuch.override { withEmacs = !prev.stdenv.hostPlatform.isDarwin; };
          })
        ];
      };
      specialArgsFor = system: attrs // { unstablePkgs = unstablePkgsFor system; };
    in
    {
      nixosConfigurations.habitat = nixpkgs.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = specialArgsFor "x86_64-linux";
        modules = [
          disko.nixosModules.disko
          kolide-launcher.nixosModules.kolide-launcher
          ./hosts/habitat/configuration.nix
          ./lib/work.nix
        ];
      };
      darwinConfigurations.fa = darwin.lib.darwinSystem {
        system = "aarch64-darwin";
        specialArgs = specialArgsFor "aarch64-darwin";
        modules = [
          ./hosts/darwin/darwin-configuration.nix
          ./hosts/darwin/work.nix
          ./lib/work.nix
        ];
      };
      darwinConfigurations.cliche = darwin.lib.darwinSystem {
        system = "x86_64-darwin";
        specialArgs = specialArgsFor "x86_64-darwin";
        modules = [ ./hosts/darwin/darwin-configuration.nix ];
      };
      darwinConfigurations.real = darwin.lib.darwinSystem {
        system = "x86_64-darwin";
        specialArgs = specialArgsFor "x86_64-darwin";
        modules = [ ./hosts/darwin/darwin-configuration.nix ];
      };
    } // flake-utils.lib.eachDefaultSystem (system:
      let pkgs = nixpkgs.legacyPackages.${system}; in
      {
        formatter = pkgs.nixpkgs-fmt;
        packages = {
          counsel-repo = pkgs.callPackage ./lib/counsel-repo.nix { };
        };
      }
    );
}
