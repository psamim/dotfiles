{
  config,
  pkgs,
  lib,
  dotfilesDir,
  ...
}: let
  mkLink = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";
in {
  # Don't use programs.tmux: it generates ~/.config/tmux/tmux.conf, which tmux
  # prefers over ~/.tmux.conf and would shadow the repo's config/TPM plugins.
  home.packages = with pkgs; [
    tmux
    fzf
    xclip
    lazygit
  ];

  home.file.".tmux.conf" = {
    source = mkLink "tmux/tmux.conf";
    force = true;
  };

  home.file.".tmux" = {
    source = mkLink "tmux";
    force = true;
  };

  home.activation.installTmuxPlugins = lib.hm.dag.entryAfter ["onFilesChange"] ''
    export PATH="${lib.makeBinPath [pkgs.tmux pkgs.git pkgs.gawk pkgs.coreutils]}:$HOME/.nix-profile/bin:$PATH"
    mkdir -p "$HOME/.tmux/plugins"
    ln -sfn "${dotfilesDir}/tpm" "$HOME/.tmux/plugins/tpm"
    if [ -x "$HOME/.tmux/plugins/tpm/bin/install_plugins" ]; then
      "$HOME/.tmux/plugins/tpm/bin/install_plugins" || true
    fi
    if [ -d "$HOME/.tmux/plugins/tmux-which-key" ]; then
      ln -sfn "${dotfilesDir}/tmux/which-key.yaml" "$HOME/.tmux/plugins/tmux-which-key/config.yaml"
    fi
  '';
}
