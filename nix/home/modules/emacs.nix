{
  config,
  pkgs,
  lib,
  dotfilesDir,
  ...
}: let
  mkLink = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";

  emacs = pkgs.emacs-gtk;
  emacsDesktop = "${emacs}/share/applications/emacs.desktop";

  # GUI apps launched via distrobox-enter inherit the host session's
  # FONTCONFIG_FILE, which can go stale after a Home Manager switch. Source the
  # current session vars before starting Emacs so Nix-installed fonts are found.
  emacsWrapped = pkgs.symlinkJoin {
    name = "emacs-${emacs.version}-wrapped";
    paths = [emacs];
    nativeBuildInputs = [pkgs.makeWrapper];
    postBuild = ''
      wrapProgram $out/bin/emacs \
        --run 'if [ -f "$HOME/.nix-profile/etc/profile.d/hm-session-vars.sh" ]; then . "$HOME/.nix-profile/etc/profile.d/hm-session-vars.sh"; fi'
    '';
  };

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

  # The host application menu does not include ~/.nix-profile/bin in PATH, so
  # the exported entry must invoke Emacs by absolute path inside the container.
  emacsExportDesktop = pkgs.runCommand "emacs-export.desktop" {} ''
    mkdir -p $out/share/applications
    cp ${emacsDesktop} $out/share/applications/emacs.desktop
    substituteInPlace $out/share/applications/emacs.desktop \
      --replace-fail 'Exec=emacs %F' 'Exec=${emacsWrapped}/bin/emacs %F'
  '';
in {
  home.packages = with pkgs; [
    emacsWrapped
    ripgrep
    fd
    pandoc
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
    # GitHub HTTPS URLs to SSH, which is unavailable in this container.
    export GIT_CONFIG_GLOBAL=/dev/null

    if [ ! -x "$HOME/.emacs.d/bin/doom" ]; then
      rm -rf "$HOME/.emacs.d"
      git clone --depth 1 https://github.com/doomemacs/core "$HOME/.emacs.d"
      git -C "$HOME/.emacs.d" submodule update --init --recursive --depth 1
    fi

    "$HOME/.emacs.d/bin/doom" sync \
      || echo "Doom sync failed; run ~/.emacs.d/bin/doom sync manually." >&2
  '';

  # Export Emacs to the host application menu, similar to Ghostty.
  home.activation.exportEmacsDesktop = lib.hm.dag.entryAfter ["onFilesChange"] ''
    export PATH="${lib.makeBinPath [pkgs.coreutils pkgs.gnused pkgs.gnugrep pkgs.findutils]}:/usr/bin:/bin:$PATH"
    if command -v distrobox-export >/dev/null 2>&1 && [ -f "${emacsExportDesktop}/share/applications/emacs.desktop" ]; then
      distrobox-export --app "${emacsExportDesktop}/share/applications/emacs.desktop" --export-label " (nix)" || true
    fi
  '';
}
