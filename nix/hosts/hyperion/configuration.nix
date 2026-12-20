{
  config,
  pkgs,
  lib,
  inputs,
  ...
}: {
  imports = [
    ./hardware-configuration.nix
    ./gpu-log.nix
    inputs.determinate.nixosModules.default
  ];

  nix.extraOptions = ''
    !include ${config.sops.templates."nix-access-tokens.conf".path}
  '';

  sops.templates."nix-access-tokens.conf" = {
    content = ''
      access-tokens = github.com=${config.sops.placeholder.github}
    '';
    owner = config.user.name;
    group = config.user.group;
    mode = "0440";
  };

  modules = {
    nix = {
      bigHost = true;
      # Deploys to the whole fleet build here.
      substituters.enable = true;
    };
    programs = {
      btop.enable = true;
      emacs = {
        enable = true;
        package = pkgs.emacs-git;
      };
      ghostty = {
        enable = true;
        fontSize = 20;
      };
      _1password = {
        enable = true;
        autostart = true;
      };
      git = {
        enable = true;
        useDelta = true;
      };
      nushell = {
        enable = true;
        setDefault = true;
        zoxide.enable = true;
        carapace.enable = true;
        # `hints` (command-history ghost text) defaults to the bright-blue ANSI
        # slot; dim it to the comment grey so it reads as a suggestion, not input.
        colorOverrides.hints = config.modules.themes.colors.grey;
        plugins = with pkgs.nushellPlugins; [
          # rustPlatform's cargoSetupHook forces zstd-sys, aws-lc-sys and (via
          # the nu-command dev-dependency built for checkPhase) libgit2-sys onto
          # system libraries, but nixpkgs' polars doesn't list them. Drop the
          # override once upstream adds them to buildInputs.
          (polars.overrideAttrs (old: {
            buildInputs = old.buildInputs ++ [pkgs.zstd pkgs.aws-lc pkgs.libgit2];
          }))
        ];
      };
      direnv.enable = true;
      devenv.enable = true;
      zellij = {
        enable = true;
        web.enable = true;
      };
      sops = let
        userSecret = {
          owner = config.user.name;
          inherit (config.user) group;
          mode = "0400";
        };
      in {
        enable = true;
        # On zroot/enc/keys, mounted in the initrd by the fileSystems entry
        # below.
        keyFile = "/var/lib/host-keys/sops.age";
        secrets =
          {
            # used by nix.extraOptions to set access-tokens for github.com
            # and avoid rate limits when fetching flake inputs
            github = {};
            "netbird/setup-key" = {};
            # root's dispatch key for remote builds on vulcan
            vulcan-builder-ssh-key = {};
            # yescrypt hashes for users.users.*.hashedPasswordFile, decrypted
            # before the activation script writes /etc/shadow
            "users/ryan-password-hash".neededForUsers = true;
            "users/root-password-hash".neededForUsers = true;
          }
          // lib.genAttrs [
            "anthropic-api-key"
            "openrouter-opencode-api-key"
            # GitHub PAT for the hosted GitHub MCP server, shared by every
            # agent opted into it in modules.programs.mcp
            "github_mcp"
            # Vikunja API token (with mcp:access) for its built-in MCP server
            "vikunja_mcp"
            # eBay developer keyset the local eBay MCP server mints its
            # application tokens from
            "ebay-mcp/client-id"
            "ebay-mcp/client-secret"
          ] (_: userSecret);
      };
      claude = {
        enable = true;
        memoryRoot = "~/.claude-memory";
      };
      mcp.servers = {
        codegraph.agents = {
          claude = true;
          crush = true;
          opencode = true;
        };
        github.agents = {
          claude = true;
          crush = true;
          opencode = true;
        };
        ebay.agents.claude = true;
        vikunja.agents.claude = true;
      };
      project-notes.enable = true;
      steam.enable = true;
      heroic.enable = true;
      nvtop.enable = true;
      gh.enable = true;
      openchamber = {
        desktop.enable = true;
        cli.enable = true;
      };
      opencode = {
        enable = true;
        openrouterApiKeySecret = "openrouter-opencode-api-key";
      };
    };
    services = {
      zfs = {
        enable = true;
        # Cache-class data on its own datasets, opted out of auto-snapshots.
        # Both directories churn by the tens of GB (nix tarball cache, browser
        # and spotify caches, rootless podman layers), and any snapshot of
        # them retains every deleted byte — while home was snapshotted it held
        # 4x its live size in snapshots. Flat names with explicit
        # mountpoints: nesting under `.local/share` would make `zfs create -p`
        # mount intermediate datasets over the live ~/.local.
        datasets = let
          cacheDataset = mountpoint: {
            properties = {
              inherit mountpoint;
              "com.sun:auto-snapshot" = "false";
            };
            owner = config.user.name;
            group = config.user.group;
            mode = "0700";
            backup = false;
          };
          # Game installs, re-downloadable.
          publicDataset = mountpoint: {
            properties = {
              inherit mountpoint;
            };
            backup = false;
            owner = config.user.name;
            group = config.user.group;
            mode = "0755";
          };
        in {
          # systemd-tmpfiles grants wheel read access to /var/log/journal
          # through POSIX ACLs, which ZFS's default acltype=off silently drops.
          "zroot/root" = {
            properties.acltype = "posix";
            backup = false;
          };
          "zroot/enc/home/${config.user.name}/cache" = cacheDataset "${config.user.home}/.cache";
          "zroot/enc/home/${config.user.name}/containers" = cacheDataset "${config.user.home}/.local/share/containers";
          "games/steam" = publicDataset "/games/steam";
          "games/heroic" = publicDataset "/games/heroic";
        };
      };
      # The only undo for home: this host takes no ZFS snapshots.
      backup = {
        enable = true;
        # Off nights and weekends, so mid-morning, with a missed run caught up
        # at the next boot.
        schedule = "*-*-* 10:00:00";
        inhibitsSleep = true;
        # Created by hand under the zroot/enc encryption root, not declared in
        # `zfs.datasets` above.
        datasets = ["zroot/enc/home/${config.user.name}"];
        # Cargo's target/ directories carry CACHEDIR.TAG and drop out on their
        # own. These are the other re-downloadable bulk.
        exclude = let
          home = "${config.modules.services.backup.stageRoot}/zroot/enc/home/${config.user.name}";
        in
          ["node_modules" ".direnv"]
          ++ map (p: "${home}/${p}") [
            ".rustup/toolchains"
            ".rustup/downloads"
            ".cargo/registry"
            ".cargo/git"
            "go/pkg/mod"
            ".m2/repository"
            ".npm/_cacache"
            ".local/share/pnpm"
          ];
      };
      sudo-rs.enable = true;
      printing = {
        enable = true;
        client = true;
      };
      gpg.enable = true;
      systemd.modules.tmp-downloads.enable = true;
      ssh = {
        enable = true;
        client = {
          enable = true;
          sudoAgent.enable = true;
          identities = {
            default = "id_host_mldsa";
            forge = "id_forge";
          };
          remoteCompletion = {
            enable = true;
            hosts = ["atlas" "vulcan" "janus" "pallas" "hecate"];
            sshCommands = true;
          };
        };
      };
      yubikey = {
        enable = true;
        pinAtLogin = true;
      };
      syncthing.enable = true;
      cachix.enable = true;
      remote-builder.client = {
        enable = true;
        sshKey = config.sops.secrets.vulcan-builder-ssh-key.path;
      };
      netbird = {
        enable = true;
        setupKeyFile = config.sops.secrets."netbird/setup-key".path;
      };
      airvpn = {
        enable = true;
        # AirVPN's rotating US pool on entry IP 3, the one that carries IPv6
        # inside the tunnel. Any endpoint from the config generator works.
        endpoint = "america3.vpn.airdns.org:1637";
      };
      keystats.enable = true;
      llama-server = {
        enable = true;
        gpu = "nvidia";
        # The RTX 4080 is Ada (sm_89); the default set compiles every
        # architecture the toolkit supports.
        cudaCapabilities = ["8.9"];
        dataDir = "/bulk/llm";
        dataset = "bulk/llm";
        agents = {
          crush = true;
          opencode = true;
          pi = true;
          llm = true;
        };
        models = import ./models.nix;
      };
    };
    # No OCI services run here; registryAuth alone gives interactive
    # podman/skopeo credentials for the forgejo registry. The auth file is
    # user-owned and sits in the user's XDG path, which rootless
    # podman/skopeo already search — no REGISTRY_AUTH_FILE needed.
    linux.oci.registryAuth = {
      enable = true;
      registries."git.3679.space".secret = "registry-auth/forgejo";
      authFile = "${config.user.home}/.config/containers/auth.json";
      owner = config.user.name;
    };
    hardware = {
      bluetooth.enable = true;
      zsa.enable = true;
      sensors = {
        enable = true;
        # asus_ec_sensors exposes only the chipset fan on this board; CPU and
        # case tachometers need the Nuvoton driver. Baseline for the CPU swap.
        superIO.enable = true;
      };
      nvidia = {
        enable = true;
        useOpenDrivers = true;
      };
    };
    desktop = {
      enable = true;
      environment.niri = {
        enable = true;
        outputs = {
          # LG HDR 4K, left
          "DP-2" = {
            mode = {
              width = 3840;
              height = 2160;
              refresh = 59.997;
            };
            scale = 1;
            transform.rotation = 0;
            position = {
              x = 0;
              y = 0;
            };
          };
          # Dell U2723QE, right
          "DP-3" = {
            mode = {
              width = 3840;
              height = 2160;
              refresh = 59.997;
            };
            scale = 1;
            transform.rotation = 0;
            position = {
              x = 3840;
              y = 0;
            };
          };
        };
      };
      noctalia = {
        # wt0 (netbird) egresses over this link, so sampling both would count
        # overlay traffic twice.
        networkInterface = "enp5s0";
        wallpaper.enable = true;
        # Nothing suspends, so work left running unattended keeps going. Once
        # the session is locked, by idle, bind or panel, locked_timeout blanks
        # the outputs; screen-off's own timeout only matters if the idle lock
        # never lands.
        idle.behavior = {
          lock = {
            enabled = true;
            action = "lock";
            timeout = 300;
          };
          screen-off = {
            enabled = true;
            action = "screen_off";
            timeout = 360;
            locked_timeout = 10;
          };
        };
      };
      random-wallpaper = {
        enable = true;
        perDisplay = true;
      };
      monitors = ["DP-2" "DP-3"];
      # US symbols everywhere; AltGr adds á é í ó ú ü ñ ¿ ¡.
      keyboard.variant = "altgr-intl";
      # Rime (rime-ice pinyin) behind Super+Space.
      inputMethod.enable = true;
      sound.enable = true;
      firefox = {
        enable = true;
        setDefaultPDFViewer = true;
      };
      # misc packages that don't cleanly belong inside of a module
      extraPackages = with pkgs; [
        inputs.rz.packages.${pkgs.stdenv.hostPlatform.system}.with-xz2-bzip2
        codegraph
        feishin
        moonlight-qt
        (llm.withPlugins
          {
            llm-anthropic = true;
            llm-openrouter = true;
          })
        readest
        signal-desktop
        ungoogled-chromium
      ];
      autostart = {
        enable = true;
        entries = [
          "${pkgs.signal-desktop}/share/applications/signal.desktop"
        ];
      };
    };
    themes.active = "tokyo-night-dark";
  };

  boot = {
    kernelPackages = pkgs.linuxPackages;
    kernelParams = ["nohibernate"];

    loader = {
      systemd-boot = {
        enable = true;
        configurationLimit = 5;
      };

      efi = {
        canTouchEfiVariables = true;
        efiSysMountPoint = "/boot";
      };
    };

    binfmt.emulatedSystems = ["aarch64-linux"];

    zfs = {
      extraPools = ["zroot" "games" "bulk"];
      forceImportRoot = false;
      # Home lives under this encryption root, unlocked by the initrd prompt
      # before stage 2 mounts anything. Pinned rather than left to the zfs
      # module's boolean: that flips to false as soon as this host gains an
      # `encryptedDatasets` entry, which would drop the prompt and leave Home
      # Manager writing into the bare /home/ryan mountpoint.
      requestEncryptionCredentials = ["zroot/enc"];
    };
  };

  # I have never used snapshotting on this host, and everything on it is replaceable. it just eats up space while enabled
  services.zfs.autoSnapshot.enable = false;

  # TODO move, set defaults
  # TODO separate hardware config
  networking = {
    hostName = "hyperion";
    hostId = "836be91c";
    # NetworkManager alone owns enp5s0. With networkd also DHCP-ing the link
    # the interface carried two addresses and two default routes, and
    # resolved treated it as networkd's, refusing NM's per-link DNS updates
    # (LinkBusy) whenever a VPN profile tried to take over default-route DNS.
    networkmanager.enable = true;
  };

  # NM's split DNS, netbird's per-link resolver and the VPN's routing domain
  # all go through resolved; it used to be enabled only as a side effect of
  # networkd.
  services.resolved.enable = true;

  hardware.cpu.amd.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;

  # TODO move
  virtualisation.podman = {
    enable = true;
    dockerCompat = true;
  };

  # TODO put elsewhere?
  fileSystems."/var/lib/host-keys" = {
    device = "zroot/enc/keys";
    fsType = "zfs";
    options = ["zfsutil"];
    neededForBoot = true;
  };

  # Passwords live in sops, so a reinstall restores them and `passwd` changes
  # are reverted at the next activation: rotate them in secrets.yaml instead.
  # Immutable users are the only way hashedPasswordFile reaches an account
  # that already exists. root needs its own hash, or it is locked and
  # sulogin refuses the rescue and emergency targets.
  users = {
    mutableUsers = false;
    users = {
      ${config.user.name}.hashedPasswordFile = config.sops.secrets."users/ryan-password-hash".path;
      root.hashedPasswordFile = config.sops.secrets."users/root-password-hash".path;
    };
  };
}
