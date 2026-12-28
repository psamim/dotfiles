# Nix (flakes + Home Manager) for this dotfiles repo

Flake-based, reproducible Home Manager setup for using this repo.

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

### Kanata

Kanata's user service needs read access to `/dev/input/event*` and write
access to `/dev/uinput`. Fedora's `70-uaccess.rules` does not tag keyboards
with `uaccess`, so add a udev rule for both:

```sh
sudo tee /etc/udev/rules.d/71-kanata-uaccess.rules >/dev/null <<'EOF'
KERNEL=="uinput", SUBSYSTEM=="misc", TAG+="uaccess", OPTIONS+="static_node=uinput"
SUBSYSTEM=="input", KERNEL=="event*", ENV{ID_INPUT_KEYBOARD}=="1", TAG+="uaccess"
EOF
sudo udevadm control --reload
sudo udevadm trigger --subsystem-match=input --action=add
systemctl --user restart kanata.service
```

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

## Updating

```sh
cd ~/.dotfiles/nix
nix flake update
home-manager switch --flake .#samim
```
