{
  inputs = {
    nixpkgs.url = "https://channels.nixos.org/nixos-26.11/nixexprs.tar.zst";
    home-manager = {
      url = "github:nix-community/home-manager/release-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    preservation.url = "github:nix-community/preservation?rev=00be7f7dd1a11ae0605386f2272288de7cf33abe";
    disko = {
      url = "github:nix-community/disko?rev=b4b178f363e2e301a6137d734414b1c0182690aa";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    minimal-emacs-src = {
      url = "github:jamescherti/minimal-emacs.d";
      flake = false;
    };
    luciole = {
      url = "github:noctalia-dev/luciole";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };
  outputs = inputs@{ self, nixpkgs, home-manager, preservation, disko, ... }: {
    nixosConfigurations.PeaceNixArch = nixpkgs.lib.nixosSystem {
      modules = [
        preservation.nixosModules.default
        disko.nixosModules.default
	home-manager.nixosModules.home-manager
	{
          home-manager.extraSpecialArgs = {
            inherit (inputs) minimal-emacs-src;
          };
	  home-manager.sharedModules = [ inputs.luciole.homeModules.default ];
	}
	inputs.luciole.nixosModules.default

        ./configuration.nix
        ./preservation.nix
        ./disko.nix
      ];
    };
  };
}
