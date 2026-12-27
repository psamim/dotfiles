{
  config,
  pkgs,
  lib,
  dotfilesDir,
  ...
}: let
  mkLink = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";
in {
  home.packages = with pkgs; [
    zsh
    fzf
    zoxide
    direnv
  ];

  home.file.".zshrc" = {
    source = mkLink "zsh/zshrc";
    force = true;
  };

  home.file.".p10k.zsh" = {
    source = mkLink "zsh/p10k.zsh";
    force = true;
  };

  # Expose zsh on ~/.local/bin (normally on PATH) so `command = zsh`
  # in ghostty/config and # can find the Home Manager zsh
  home.file.".local/bin/zsh".source = "${pkgs.zsh}/bin/zsh";
}
