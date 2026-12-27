# Nix (flakes + Home Manager) for this dotfiles repo

Flake-based, reproducible Home Manager setup for using this repo. Nix is
installed directly on the host; no distrobox container is required.

Configs are linked into `$HOME` via out-of-store symlinks (not copied into
the Nix store). Editing files in this repo takes effect immediately, and
tools like lazy.nvim/Mason/TPM can write their state normally.

## Prerequisites

Initialize the git submodules used by the configs (from the repo root):

```sh
git submodule update --init --recursive zgen tpm
```

Install Nix with flakes enabled on the host. The
[Determinate Nix installer](https://github.com/DeterminateSystems/nix-installer)
is one option:

```sh
curl --proto '=https' --tlsv1.2 -sSf -L https://install.determinate.systems/nix \
  | sh -s -- install
```

### Fedora Kinoite / Silverblue (composefs root)

The Nix store needs `/nix` to be writable. On an OSTree/composefs system,
enable a transient root and track the config file, then reboot before
running the installer:

```sh
sudo mkdir -p /etc/ostree
sudo tee /etc/ostree/prepare-root.conf >/dev/null <<'EOF'
[composefs]
enabled = yes

[root]
transient = true
EOF
sudo rpm-ostree initramfs-etc --track=/etc/ostree/prepare-root.conf
```

This step is only needed on Fedora Atomic/Kinoite hosts; other distributions
can install Nix normally.

## Usage

For the first switch (before Home Manager itself is installed in the user
profile), run it through Nix:

```sh
cd ~/.dotfiles/nix
nix run github:nix-community/home-manager -- switch --flake .#samim
```

After that, `home-manager` from the managed profile can be used directly:

```sh
cd ~/.dotfiles/nix
home-manager switch --flake .#samim
```

Build without applying:

```sh
home-manager build --flake .#samim
```

## Host paths and portability

`mkHome` in `flake.nix` accepts `username`, `homeDirectory` and `dotfilesDir`.
The default home directory is `/home/<username>`.

- `.#samim` is configured for this host's Fedora Kinoite home directory
  (`/var/home/samim`).
- `.#samim-standard` uses the standard Linux `/home/samim` layout, suitable
  for other distributions.

On a different host or username, edit or extend `homeConfigurations` in
`flake.nix` with the appropriate `username` and `homeDirectory`.

Desktop entries for Emacs and Ghostty are installed natively into
`~/.local/share/applications`, with icons staged under
`~/.local/share/icons/hicolor`; nothing relies on `distrobox-export`.
Home Manager also manages the native user Syncthing service. Its existing
config in `~/.local/state/syncthing/` is preserved; the UI listens at
<http://127.0.0.1:8384/>. Check it with:

```sh
systemctl --user status syncthing.service
```

## Updating

```sh
cd ~/.dotfiles/nix
nix flake update
home-manager switch --flake .#samim
```
