{
  config,
  pkgs,
  lib,
  dotfilesDir,
  ...
}: let
  mkLink = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";
in {
  # Don't use programs.git: it generates ~/.config/git/config
  home.packages = with pkgs; [
    git
    delta
    rbw
  ];

  home.file.".gitconfig" = {
    source = mkLink "git/config";
    force = true;
  };

  home.file.".gitignore" = {
    source = mkLink "git/ignore";
    force = true;
  };

  # Seed machine-specific config on first install,
  # but never overwrite a user's existing ~/.gitconfig.local.
  home.activation.installGitLocal = lib.hm.dag.entryAfter ["onFilesChange"] ''
    export PATH="${lib.makeBinPath [pkgs.coreutils]}:$PATH"
    if [ ! -f "$HOME/.gitconfig.local" ]; then
      cp "${dotfilesDir}/git/config.local.example" "$HOME/.gitconfig.local"
    fi
  '';
}
