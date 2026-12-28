{
  config,
  pkgs,
  lib,
  dotfilesDir,
  ...
}: let
  mkLink = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";

  emacs = pkgs.emacs-gtk;

  mikhak = pkgs.stdenvNoCC.mkDerivation rec {
    pname = "mikhak-font";
    version = "3.4";
    src = pkgs.fetchzip {
      url = "https://github.com/aminabedi68/Mikhak/releases/download/${version}/Mikhak-v${version}.zip";
      hash = "sha256-HGHjJIP34B7Xy+8LapvId1OOvB/A8b0SnVcLCbJSlhI=";
    };
    installPhase = ''
      runHook preInstall
      mkdir -p "$out/share/fonts/truetype/mikhak"
      find . -type f -name '*.ttf' -exec install -m644 {} "$out/share/fonts/truetype/mikhak/" \;
      runHook postInstall
    '';
  };

  iosevka = pkgs.iosevka-bin;
  iosevkaEtoile = pkgs.iosevka-bin.override {variant = "Etoile";};
in {
  home.packages = with pkgs; [
    emacs
    ripgrep
    fd
    pandoc
    dejavu_fonts
    nerd-fonts.symbols-only
    iosevka
    iosevkaEtoile
    mikhak
  ];

  # Link Doom's private config directory.
  home.file.".doom.d" = {
    source = mkLink "doom";
    force = true;
  };

  # Install Doom Emacs core into ~/.emacs.d and keep it synced with the config.
  home.activation.installDoom = lib.hm.dag.entryAfter ["onFilesChange"] ''
    export PATH="${lib.makeBinPath [emacs pkgs.git pkgs.ripgrep pkgs.fd pkgs.coreutils pkgs.gnutar pkgs.gzip pkgs.findutils]}:/usr/bin:/bin:$PATH"
    # Use plain HTTPS for Doom's public clones; the dotfiles gitconfig rewrites
    # GitHub HTTPS URLs to SSH, which may not be available during activation.
    export GIT_CONFIG_GLOBAL=/dev/null

    if [ ! -x "$HOME/.emacs.d/bin/doom" ]; then
      rm -rf "$HOME/.emacs.d"
      git clone --depth 1 https://github.com/doomemacs/core "$HOME/.emacs.d"
      git -C "$HOME/.emacs.d" submodule update --init --recursive --depth 1
    fi

    "$HOME/.emacs.d/bin/doom" sync \
      || echo "Doom sync failed; run ~/.emacs.d/bin/doom sync manually." >&2
  '';
}
