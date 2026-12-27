{
  description = "Samim's reproducible Home Manager config (NixOS distrobox)";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # OpenGL/Vulkan wrapper for non-NixOS hosts
    nixgl = {
      url = "github:nix-community/nixGL";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = {
    self,
    nixpkgs,
    home-manager,
    nixgl,
    ...
  } @ inputs: let
    system = "x86_64-linux";
    pkgs = nixpkgs.legacyPackages.${system};

    mkHome = {
      username,
      homeDirectory ? "/var/home/${username}",
      dotfilesDir ? "${homeDirectory}/.dotfiles",
    }:
      home-manager.lib.homeManagerConfiguration {
        inherit pkgs;
        extraSpecialArgs = {
          inherit inputs username homeDirectory dotfilesDir;
        };
        modules = [./home/home.nix];
      };
  in {
    homeConfigurations = {
      samim = mkHome {username = "samim";};
    };

    formatter.${system} = pkgs.alejandra;
  };
}
