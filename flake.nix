{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    nixpkgs-unstable.url = "https://flakehub.com/f/DeterminateSystems/nixpkgs-weekly/0.1";
    darwin.url = "github:lnl7/nix-darwin/nix-darwin-26.11";
    darwin.inputs.nixpkgs.follows = "nixpkgs";
    disko.url = "github:nix-community/disko";
    disko.inputs.nixpkgs.follows = "nixpkgs";
    kolide-launcher.url = "github:/kolide/nix-agent/main";
    kolide-launcher.inputs.nixpkgs.follows = "nixpkgs";
    flake-utils.url = "github:numtide/flake-utils";
    rex.url = "https://pkgs.superlogical.com/rex/nix/stable.tar.gz";
    rex.inputs.nixpkgs.follows = "nixpkgs";
    rex-rune.url = "github:shuv1337/rex-rune";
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
          attrs.rex.nixosModules.default
          ({ pkgs, ... }: {
            environment.systemPackages = [ attrs.rex-rune.packages.${pkgs.stdenv.hostPlatform.system}.default ];
          })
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
