{
  description = "Samim's reproducible Home Manager configuration";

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

    agent-sandbox = {
      url = "github:archie-judd/agent-sandbox.nix";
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
      homeDirectory ? "/home/${username}",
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
      # Current host (Fedora Kinoite uses /var/home; /home is a symlink to it).
      samim = mkHome {
        username = "samim";
        homeDirectory = "/var/home/samim";
      };

      # Standard Linux layout for other distributions.
      samim-standard = mkHome {username = "samim";};
    };

    formatter.${system} = pkgs.alejandra;
  };
}
