{
  pkgs,
  username,
  homeDirectory,
  ...
}: {
  imports = [
    ./modules/nvim.nix
    ./modules/ghostty.nix
    ./modules/zsh.nix
    ./modules/yazi.nix
    ./modules/tmux.nix
    ./modules/lazygit.nix
    ./modules/git.nix
    ./modules/emacs.nix
    ./modules/syncthing.nix
    ./modules/agents.nix
    ./modules/kanata.nix
  ];

  home.username = username;
  home.homeDirectory = homeDirectory;

  # Bump this only when making breaking state changes.
  # See: https://nix-community.github.io/home-manager/options.xhtml#opt-home.stateVersion
  home.stateVersion = "25.11";

  programs.home-manager.enable = true;
  xdg.enable = true;
  fonts.fontconfig.enable = true;

  home.packages = with pkgs; [
    hicolor-icon-theme
    git
    curl
    unzip
    hledger
    bat
    gnumake
    gnupg
  ];
}
