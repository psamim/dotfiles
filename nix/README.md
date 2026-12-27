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

Inside the `nix`:

- Nix with flakes enabled (the `nix-toolbox` image already has
  `experimental-features = nix-command flakes`)
- Home Manager available (`home-manager` is already present; otherwise use
  `nix run home-manager -- ...`)

## Usage

```sh
cd ~/.dotfiles/nix
home-manager switch --flake .#samim
```

Build without applying:

```sh
home-manager build --flake .#samim
```

## Distrobox

### Create the `nix` distrobox

```sh
distrobox create --name nix --image ghcr.io/thrix/nix-toolbox:44 \
  --init --additional-packages systemd
```

`--init` enables systemd inside the container; `--additional-packages systemd`
is needed because the `nix-toolbox` image does not ship systemd.

### Set default shell
  ```sh
  distrobox enter nix -- bash -lc '
    grep -qxF /var/home/samim/.local/bin/zsh /etc/shells ||
      sudo sh -c "echo /var/home/samim/.local/bin/zsh >> /etc/shells"
    sudo chsh -s /var/home/samim/.local/bin/zsh samim
  '
  ```

## Updating

```sh
cd ~/.dotfiles/nix
nix flake update
home-manager switch --flake .#samim
```
