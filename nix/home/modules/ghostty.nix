{
  config,
  pkgs,
  lib,
  inputs,
  dotfilesDir,
  ...
}: let
  mkLink = path: config.lib.file.mkOutOfStoreSymlink "${dotfilesDir}/${path}";

  isLinux = pkgs.stdenv.hostPlatform.isLinux;
  hasNixGL = inputs ? nixgl;
  nixGLIntel =
    if hasNixGL
    then inputs.nixgl.packages.${pkgs.stdenv.hostPlatform.system}.nixGLIntel
    else null;

  # The Nix-built ghostty needs a GL/EGL bridge to the host GPU on non-NixOS
  ghosttyPkg =
    if isLinux && hasNixGL
    then
      pkgs.symlinkJoin {
        name = "ghostty-nixgl";
        paths = [pkgs.ghostty];
        nativeBuildInputs = [pkgs.makeWrapper];
        postBuild = ''
          rm -f $out/bin/ghostty
          makeWrapper ${nixGLIntel}/bin/nixGLIntel $out/bin/ghostty \
            --add-flags ${lib.escapeShellArg "${pkgs.ghostty}/bin/ghostty"}

          # D-Bus/systemd activation files point directly at the unwrapped
          # package binary; point them at the NixGL wrapper instead.
          for f in \
            $out/share/dbus-1/services/com.mitchellh.ghostty.service \
            $out/share/systemd/user/app-com.mitchellh.ghostty.service; do
            src="$(readlink -f "$f")"
            rm -f "$f"
            substitute "$src" "$f" \
              --replace-fail '${pkgs.ghostty}/bin/ghostty' "$out/bin/ghostty"
          done
          substituteInPlace $out/share/dbus-1/services/com.mitchellh.ghostty.service \
            --replace-fail 'SystemdService=app-com.mitchellh.ghostty.service' ""
        '';
      }
    else pkgs.ghostty;
in {
  home.packages =
    [
      ghosttyPkg
    ]
    ++ lib.optionals isLinux [
      pkgs.nerd-fonts.iosevka
    ];

  xdg.configFile."ghostty/config".source = mkLink "ghostty/config";
  xdg.configFile."ghostty/shaders".source = mkLink "ghostty/shaders";
}
