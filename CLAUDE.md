# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Repository Overview

Personal dotfiles repository for NixOS and macOS systems using Nix flakes. Manages multiple machines with reproducible, modular configurations. Architecture heavily inspired by [hlissner's dotfiles](https://github.com/hlissner/dotfiles).

## Common Commands

### Building System Configurations

```bash
# Build a NixOS configuration (dry-run)
nix build .#nixosConfigurations.<hostname>.config.system.build.toplevel

# Apply configuration on current machine (never prefix sudo; --sudo elevates only activation)
nixos-rebuild --sudo --flake .# switch

# Apply Darwin configuration on macOS (here sudo goes in front)
sudo darwin-rebuild switch --flake .#eos
```

### Remote Deployment

```bash
# Deploy to a remote host using deploy-rs
nix run '.#deploy-rs' '.#<hostname>'

# Available remote hosts: atlas, pallas, hecate, janus, vulcan, prometheus
```

The `deploy-rs` app and the dev shell's `deploy` pass `--skip-checks` themselves, because deploy-rs's pre-deploy `nix flake check` evaluates every host and one broken host would block deploying any other. Run `nix flake check` by hand to get that check back; passing `-s` as well is harmless.

### Development Environment

```bash
# Enter dev shell (nil LSP, deploy-rs, sops-nix, codegraph, dix, sops, rage, skopeo, pre-commit)
nix develop

# Format Nix files
nix fmt
```

### Building Installer Images

```bash
nix build .#rpi3-installer              # Raspberry Pi 3 SD card image
nix build .#x86_64-installer            # x86_64 install ISO
nix build .#rpi5-installer              # Raspberry Pi 5 SD card image
```

Installer image modules live in `nix/images/`.

## Architecture

### Module System

The configuration uses a custom module system in `nix/modules/`. The purpose is to simplify or standardize underlying configuration. Modules are toggled on/off per-host via the `modules` attribute:

```nix
# In a host configuration (e.g., nix/hosts/hyperion/configuration.nix)
modules = {
  programs.emacs.enable = true;
  services.docker.enable = true;
  desktop.enable = true;
  desktop.environment.niri.enable = true;
};
```

Module locations:
- `nix/modules/programs/` - User programs (emacs, git, nushell, sops, etc.)
- `nix/modules/linux/services/` - System services (zfs, nix-cache, netbird, keepalived, nfs, sudo-rs, etc.)
- `nix/modules/ssh/` - SSH client, server, and pinned fleet keys
- `nix/modules/linux/services/desktop/` - Window managers and compositors
- `nix/modules/linux/services/hardware/` - Hardware-specific modules (nvidia, intel-gpu, bluetooth, zsa)
- `nix/modules/linux/oci/` - Podman-backed OCI container services
- `nix/modules/darwin/` - macOS-only modules
- `nix/modules/themes/` - Base16 theming
- `nix/modules/hardware/` - Board-specific modules shared between a host and an image. Unlike every other dir here these are **not** in `nix/modules/default.nix`'s import list — they set unconditional config and need vendor `specialArgs`, so consumers import them by relative path (as images already do for `../modules/ssh/keys.nix`).

### Library Functions

Custom helpers in `nix/lib/` (see `nix/lib/nixos.nix` and `nix/lib/default.nix`):
- `mkNixOSHost` / `mkDarwinHost` - Create host configurations (auto-import `nix/modules` and wire home-manager)
- `mkOpt` / `mkOptDesc` - Option definition helpers
- `writeNushellScriptBin` - Wrap a Nushell script as a package
- `hostnameFromPath` - Derive hostname from `nix/hosts/<hostname>/configuration.nix`

Host builders pass `specialArgs` containing `inputs`, `lib`, `hostname`, `hostDir`, `isLinux`, and `isDarwin`.

### Host Configurations

| Host | System | Description |
|------|--------|-------------|
| hyperion | x86_64-linux | Primary desktop (Niri, NVIDIA, ZFS) |
| atlas | x86_64-linux | Media server (headless, NVIDIA, Podman/OCI) |
| vulcan | x86_64-linux | Secondary media + CI host (Intel GPU, ZFS, GitHub Actions runners) |
| janus | x86_64-linux | Cloud VPS (disko-managed disk) |
| pallas | aarch64-linux | Raspberry Pi 4 server |
| hecate | aarch64-linux | Raspberry Pi 3 backup DNS / keepalived peer |
| prometheus | aarch64-linux | Raspberry Pi 5, vendor kernel, aarch64 GitHub Actions runner |
| eos | aarch64-darwin | macOS development machine |

Host directories under `nix/hosts/` without a corresponding `nixosConfigurations` entry in `flake.nix` are retired/unused — do not assume they build.

### Secrets Management

Uses SOPS with age encryption. Keys configured in `.sops.yaml`. Access secrets in modules via:
```nix
config.sops.secrets.<name>.path
```

**Login passwords:** `modules.services.login-passwords` sets root's and ryan's passwords on every NixOS host from yescrypt hashes under `users/` in that host's `secrets.yaml`. Users are immutable there, so `passwd` changes are reverted at the next activation. The readable passwords for the servers live in 1Password as `<host> console login`; to rotate one, change it there, replace the hash (`mkpasswd -m yescrypt`) with `sops edit`, and deploy.

### Theme System

Base16 theming via `modules.themes.active`. Generates JSON/SCSS globals consumed by applications. Set per-host:
```nix
modules.themes.active = "tokyo-night-dark";
```

### Configuration Files

Application configs live in `/config/` and are symlinked to `~/.config/`. Notable:
- `/generated/` - Rendered ghostty/nushell/zellij configs for hosts NOT managed by Nix (external consumers copy them; nothing in-repo reads them — see its README). Refresh with `nix build .#generated-configs`.
- `/doom.d/` - Doom Emacs configuration
- `/config/nushell/` - Nushell with host-specific configs in `hosts/`
- `/config/iota/` - iota's `init.lua` and any Lua modules it requires
- Niri (the active Wayland compositor) is configured inline in `nix/modules/linux/services/desktop/environment/niri/`, not under `/config/`

### Custom Scripts

Nushell scripts in `/bin/` for system tasks:
- `zfs-manage.nu` - ZFS pool/dataset management
- `extract-embedded-subs.nu` - Extract embedded subtitle tracks to sidecar files to avoid Jellyfin's full-container NFS demux
- `random-wallpaper.nu` - Wallpaper rotation from a local pool of images; `seed <user>` downloads an Unsplash user's likes into it by hand (the API guidelines bar automated wallpaper fetching)
- `exec-emacs-project.nu` - Pick a directory under `~/Projects` via `noctalia dmenu` and start Emacs in it
- `open-zellij-workspace.nu` - Pick a project via `noctalia dmenu` and open it in a zellij session
- `open-ssh-session.nu` - Pick a login host from `~/.ssh/config` via `noctalia dmenu` and open (or re-attach) an `ssh-<host>` zellij session running `ssh <host>`
- `launch-executable.nu` - Pick an executable from PATH via `noctalia dmenu` and run it
- `bandcamp-import.nu` - Import Bandcamp purchases into the atlas music library. Batch mode (the drop-directory service) files each release through Lidarr: album import when MusicBrainz matches the release, artist registration plus placement when only the artist matches, plain placement otherwise. The interactive mode only places files and registers the artists in Lidarr; `resolve` is a read-only check of how a credit would resolve
- `build-fan-out.nu` - Build every host's toplevel in parallel
- `nix-lines-history.nu` - Emit CSV of file line counts sampled across git history
- `vpn.nu` - Switch NetworkManager VPN profiles (`status`, `up`, `down`, `toggle [name]`); packaged as `vpn` by `modules.services.airvpn`, default profile from `VPN_PROFILE`
- `wolf-pair.nu` - Approve a Moonlight device waiting to pair with Wolf by typing the PIN it shows (`pending` lists waiting devices); needs root for Wolf's management socket, so from another machine run `ssh -t vulcan sudo wolf-pair`. Packaged as `wolf-pair` by `modules.linux.oci.services.wolf`, socket from `WOLF_SOCKET`
- `scheduled-reboot.nu` - Reboot a server when a reboot is due (new kernel, or up 30 days) and nothing it would interrupt is running, though not in its first hour up: `run` does that, `check` prints the decision and what is in the way without rebooting (both need root), `status` writes the metrics node_exporter publishes, and `tasks` writes which backups, CI jobs, builds, scrubs and deploys are running. Packaged as `scheduled-reboot` by `modules.services.scheduled-reboot`, settings from the JSON file in `SCHEDULED_REBOOT_CONFIG`; a host without a `schedule` only reports that a reboot is due
- `whos-on.nu` - Report who is watching, listening or playing on Jellyfin, Plex, Navidrome and Wolf: `check` prints it (`ssh -t vulcan sudo whos-on check`), `publish` writes counts for node_exporter and a JSON file of names and titles that the "Who's on" Grafana dashboard reads live. Names and titles must never become Prometheus labels, which would keep a record of them. A service that can't be asked is "unknown", never "nobody". Packaged as `whos-on` by `modules.services.whos-on` on vulcan, settings from the JSON file in `WHOS_ON_CONFIG`
- `claude-memory.nu` - Opt the current repo into Claude Code memory synced between machines: writes `autoMemoryDirectory = <root>/<repo>` to the checkout's `.claude/settings.local.json` and seeds that directory from the default per-path one; packaged as `claude-memory` by `modules.programs.claude` when `memoryRoot` is set, root from `CLAUDE_MEMORY_ROOT`
- `git-sign.nu` - Sign every unpushed, unsigned commit on the named branches (default: the current one) with one touch of the YubiKey, without touching the working tree; `check-push` is the global pre-push hook that refuses unsigned commits, and `complete-branches` lists the branches with something to sign for tab completion, through a carapace spec. Packaged as `git-sign` (so `git sign`) by `modules.programs.git`; Claude Code commits unsigned and leaves signing to the user
- `project-notes.nu` - Replace the current repo's untracked `notes` directory with a symlink to `<root>/<repo>` in a Syncthing-synced root, moving existing notes across and refusing to overwrite a same-named synced file; adds `/notes` to `.git/info/exclude` when a `notes/` pattern no longer matches the symlink; packaged as `project-notes` by `modules.programs.project-notes`, root from `PROJECT_NOTES_ROOT` (default `~/.project-notes`)
- `update-oci-digests.nu` - Refresh pinned container digests in `nix/hosts/*/oci-images.json`, and warn when an explicitly-versioned entry has a newer upstream release on the same tag line (a digest refresh can't move those). Dual-purpose: run by hand for an urgent bump, and invoked by `oci-update.yml` weekly. The `update <host>.<path> [version]` subcommand bumps one pinned entry, writing version and digest together; `update-all [host ...]` bumps every pinned entry to the newest tag on its current major, leaving database images and new majors for `update`. Needs `skopeo`.

### CI / Automation

- `.github/workflows/` - GitHub Actions CI. `build-and-cache.yml` builds every host's toplevel on the self-hosted runners (vulcan for x86_64, prometheus for aarch64) after each push to main; closures land in the runner hosts' stores, which harmonia serves as binary caches. `eval.yml` evaluates every host's toplevel on GitHub-hosted runners for PRs (fork-safe, no LAN access). `flake-update.yml` updates every flake input nightly (skipped when nixpkgs hasn't moved), fans the bump out across the 7-host build matrix, and opens a PR with a per-host result table and every independent build failure (`--keep-going`, parsed out of the log by `build-failures.nu`), closing any older bump PRs still open. `oci-update.yml` refreshes every pinned container digest weekly and opens a PR. `doom-lint.yml` reads and byte-compiles the `doom.d` elisp on PRs and pushes that touch it.
- `.github/hosts.json` - Single source of truth for which hosts CI covers and which runner label builds them.
- eos is not in `hosts.json`: no fleet host can build aarch64-darwin. `build-and-cache.yml` builds it on a GitHub-hosted macOS runner instead, and only when vulcan's eos cache lacks that exact system: a hosted Mac evaluates its out path (doom's import-from-derivation keeps Linux from evaluating eos at all) and a job on vulcan checks for the matching narinfo. The build exports the closure paths no public cache serves as a binary cache signed with the `eos-cache-1` key (`EOS_CACHE_SIGNING_KEY` secret), and a follow-up job on vulcan merges them into `/var/lib/eos-cache`. vulcan serves that statically on :4966 (`nix/hosts/vulcan/eos-cache.nix`), and eos substitutes from it over netbird. It is outside vulcan's nix store on purpose: only eos trusts that key.
- `.github/scripts/` - Nushell helpers invoked from the workflows.
- Self-hosted runners are managed natively by `modules.services.github-runner` (`nix/modules/linux/services/github-runner/`), registered per-repo with an ephemeral lifecycle.
- The runners are `allowed-users` but deliberately **not** `trusted-users` on the host nix daemon. Two consequences bind every workflow: a job-supplied `NIX_CONFIG` with `extra-substituters`/`extra-trusted-public-keys` is silently ignored (substituters come from the host's own `nix.settings`), and `nix copy --no-check-sigs` cannot work. Build straight into the host store instead.
- Their PATH carries only `nix`, `nu`, `git`, `bash` and core utilities — reach anything else (`skopeo`, `jq`, `gh`, `curl`) via `nix shell nixpkgs#<pkg> --command ...`.
- Any `run:` step containing a pipe needs an explicit `shell: bash`. Without it steps execute under `sh -e`, which has no `pipefail`, so a failing command upstream of a pipe reports success.

### OCI Container Services

Declarative container management via `modules.linux.oci`. Uses Podman with systemd integration.

```nix
modules.linux.oci = {
  enable = true;
  services.plex = {
    enable = true;
    baseDir = "/apps/plex";
    mediaDirs = { movies = "/mnt/media/movies"; tv = "/mnt/media/tv"; };
    gpu = "nvidia";   # or "intel"; omit for no GPU passthrough
  };
};
```

Each service is one file in `nix/modules/linux/oci/`, named after its `services.<name>` option; list that directory for the current set.

**Secrets handling:** Service modules accept `*File` options for secrets (e.g., `webPasswordFile`, `tokenFile`, `secretsFile`). These should be sops-nix secret or template paths. Environment files must be in `KEY=value` format — use `sops.templates` to render them.

**Naming convention:** Follows compose2nix patterns — networks are `${hostname}_${name}`, services wire to `podman-compose-${hostname}-root.target`.

**Networks:** Each service joins a network named after itself, so containers can't reach each other unless a host config puts them on a shared one. Databases and Redis sit on an internal `<service>_db` network with only their app. An app behind a Pangolin tunnel needs its network in newt's `networks` on that host.

**LAN access:** Containers may open connections to the internet, but `modules.linux.oci.lanFilter` (atlas, vulcan) covers everything private: LAN and netbird addresses, the host itself, and other apps' published ports. Whatever a container needs there goes in its network's `lanAccess` in the host config, including addresses set in an app's own UI. With `enforce` off, unlisted connections go through and are logged; read them in Loki with `{job="systemd-journal", unit=""} |= "oci-lan"`.

**ZFS integration:** When `modules.linux.oci.zfs.enable = true` with a `pool` set, service modules that declare host paths auto-register datasets via `_managedPaths`, which are then materialized by `modules.services.zfs.datasets`. Services gain an ordering dependency on `zfs-manage-datasets.service`.

**Service helpers:** Service modules should build their systemd unit via `config.modules.linux.oci.lib.mkServiceConfig { networks, volumes, ... }` to inherit the root-target wiring, restart policy, and network/volume dependencies.

## Key Patterns

**Module option pattern:**
```nix
{config, lib, ...}: let
  cfg = config.modules.services.example;
in {
  options.modules.services.example = {
    enable = lib.mkEnableOption "example service";
  };
  config = lib.mkIf cfg.enable {
    # configuration here
  };
}
```

**Desktop environment assertion:** When `modules.desktop.enable = true`, a desktop environment must be selected. Niri is the only one in the repo.

**Platform flags:** Use the `isLinux` and `isDarwin` module arguments for platform-specific logic within modules. The display server is an option, not an argument: read `config.modules.desktop.environment.isWayland` or `.isX11`.
