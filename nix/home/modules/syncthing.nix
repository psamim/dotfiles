{
  pkgs,
  lib,
  ...
}: {
  home.packages = [pkgs.syncthing];

  # The built-in services.syncthing writes systemd units as symlinks into
  # /nix/store, which host systemd cannot read from outside the distrobox.
  # Instead, write a host-visible unit that launches Syncthing via distrobox.
  home.activation.installSyncthingService = lib.hm.dag.entryAfter ["onFilesChange"] ''
        export PATH="${lib.makeBinPath [pkgs.coreutils]}:$PATH"
        unitDir="$HOME/.config/systemd/user"
        unitFile="$unitDir/syncthing.service"
        mkdir -p "$unitDir"
        rm -f "$unitFile" "$unitDir/default.target.wants/syncthing.service"
        cat > "$unitFile" <<'EOF'
    [Unit]
    Description=Syncthing (nix distrobox)
    After=network.target

    [Service]
    ExecStart=/home/linuxbrew/.linuxbrew/bin/distrobox-enter --name nix --no-tty -- ${pkgs.syncthing}/bin/syncthing serve --no-browser --no-restart --no-upgrade --gui-address=127.0.0.1:8384
    Restart=on-failure
    RestartSec=5
    RestartForceExitStatus=3
    RestartForceExitStatus=4
    SuccessExitStatus=3
    SuccessExitStatus=4

    [Install]
    WantedBy=default.target
    EOF
        if command -v distrobox-host-exec >/dev/null 2>&1; then
          distrobox-host-exec systemctl --user daemon-reload >/dev/null 2>&1 || true
          distrobox-host-exec systemctl --user enable syncthing.service >/dev/null 2>&1 || true
          distrobox-host-exec systemctl --user restart syncthing.service >/dev/null 2>&1 || true
        fi
  '';
}
