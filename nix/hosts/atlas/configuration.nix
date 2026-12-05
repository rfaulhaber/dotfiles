{
  config,
  pkgs,
  inputs,
  ...
}: {
  imports = [
    ../../modules
    ./hardware-configuration.nix
    ./oci.nix
    ./blackbox.nix
    inputs.determinate.nixosModules.default
  ];

  modules = {
    nix.bigHost = true;
    programs = {
      btop.enable = true;
      nushell = {
        enable = true;
        setDefault = true;
        zoxide.enable = true;
        carapace.enable = true;
      };
      sops = {
        enable = true;
        secrets = {
          "netbird/setup-key" = {};
        };
      };
    };
    services = {
      zfs = {
        enable = true;
        datasets = {
          # Media/library datasets, adopted here from install-time legacy
          # mounts. Note data/files and data/tv have child datasets with
          # their own mountpoints outside the parent's tree (/data/archive,
          # /data/gundam, ...).
          "data/books".properties.mountpoint = "/data/books";
          "data/files".properties.mountpoint = "/data/files";
          "data/movies".properties.mountpoint = "/data/movies";
          "data/tv".properties.mountpoint = "/data/tv";
          # Book drop folders: calibre's auto-add watch and CWA's ingest dir,
          # siblings of the bandcamp importer's dataset under data/import and
          # exposed over WebDAV by sftpgo; shelfmark delivers into calibre's.
          # Host-level rather than module-owned, like graphene-backups: the
          # folders are the user-facing contract and outlive whichever app
          # drains them. ryan:users is 1000:100, the uid every container
          # writing or draining them runs as — the consumer must be able to
          # delete what it has imported.
          "data/import/calibre" = {
            properties.mountpoint = "/data/import/calibre";
            owner = "ryan";
            group = "users";
            mode = "0755";
          };
          "data/import/calibre-web" = {
            properties.mountpoint = "/data/import/calibre-web";
            owner = "ryan";
            group = "users";
            mode = "0755";
          };
          # LLM model store shared to vulcan over NFS (ollama blobs are
          # multi-GB sequential files, hence the large recordsize).
          "data/llm/models".properties = {
            mountpoint = "/data/llm/models";
            recordsize = "1M";
          };
          # GrapheneOS WebDAV backup target, declared host-level (not via a
          # service module) so it survives swapping out the file server
          # that fronts it. Blobs are ~1MB client-side-encrypted chunks,
          # hence the large recordsize; ZFS encryption on top because every
          # volume the file server mounts is encrypted at rest regardless of
          # payload. The sftpgo container runs as 1000:100 — note
          # zfs-manage only chowns auto-mounted datasets, so on a recreate
          # the owner/mode below must be applied by hand after unlock.
          "data/files/graphene-backups" = {
            properties = {
              mountpoint = "/data/graphene-backups";
              recordsize = "1M";
              encryption = "aes-256-gcm";
              keyformat = "raw";
              keylocation = "file://${config.sops.secrets."graphene-backups/zfs-key".path}";
              canmount = "noauto";
            };
            owner = "ryan";
            group = "users";
            mode = "0770";
          };
        };
        encryptedDatasets = {
          filebrowser-files = {
            dataset = "data/apps/filebrowser/files";
            keyFile = config.sops.secrets."filebrowser/zfs-key".path;
            consumers = ["podman-filebrowser.service"];
          };
          sync = {
            dataset = "data/files/sync";
            keyFile = config.sops.secrets."sync/zfs-key".path;
            consumers = ["podman-syncthing.service"];
          };
          org = {
            dataset = "data/files/org";
            keyFile = config.sops.secrets."org/zfs-key".path;
            consumers = ["podman-syncthing.service"];
          };
          graphene-backups = {
            dataset = "data/files/graphene-backups";
            keyFile = config.sops.secrets."graphene-backups/zfs-key".path;
            consumers = ["podman-sftpgo.service"];
          };
        };
      };
      sudo-rs.enable = true;
      observability-agent = {
        enable = true;
        prometheus = {
          openFirewall = true;
          interface = "eno2";
          smartctl.enable = true;
        };
      };
      systemd.modules = {
        updatedb.enable = true;
      };
      printing = {
        enable = true;
        server = true;
      };
      ssh = {
        enable = true;
        server = {
          enable = true;
          extraConfig = ''
            MaxStartups 30:30:60
          '';
        };
      };
      netbird = {
        enable = true;
        setupKeyFile = config.sops.secrets."netbird/setup-key".path;
      };
      nfs.serve = {
        enable = true;
        interface = "eno2";
        # root_squash on purpose: everything on vulcan writes as uid 1000
        # (jellyfin/plex) or 994 (ollama), never root — verified against
        # on-disk ownership 2026-08. vulcan's CI trust domain reaches host
        # root there; squashing keeps a rogue job from writing as root
        # into these datasets.
        exports = {
          movies = {
            path = "/data/movies";
            clients = "192.168.0.105(rw,sync,no_subtree_check,root_squash)";
          };
          tv = {
            path = "/data/tv";
            clients = "192.168.0.105(rw,sync,no_subtree_check,root_squash)";
          };
          # ro: the ROM library is canonical here; emulators only ever read it
          # (wolf's saves/states live in vulcan's app state). vulcan keeps its
          # own entry so its uids pass through like the other exports — a
          # specific host matches ahead of the subnet. Everything else on the
          # LAN (Steam Deck and other handhelds, on DHCP addresses) is
          # anonymous: all_squash maps every client uid to nobody, since
          # AUTH_SYS would otherwise trust whatever uid an unmanaged device
          # claims. NFSv4 clients may mount the roms/ subdirectory directly.
          roms = {
            path = "/data/games/roms";
            clients = "192.168.0.105(ro,sync,no_subtree_check,root_squash) 192.168.0.0/24(ro,sync,no_subtree_check,all_squash)";
          };
        };
      };
      bandcamp-import = {
        enable = true;
        zfsDataset = "data/import/bandcamp";
      };
      extract-embedded-subs = {
        enable = true;
        linger = true;
      };
      archivr = {
        enable = true;
        archiveRoot = "/data/archive/tumblr/archivr";
        mountPoint = "/data/archive/tumblr";
        jobs = {
          html = {
            blogSecret = "archivr/blog";
            extraArgs = ["--save-images"];
          };
          json = {
            blogSecret = "archivr/blog";
            # The database lives here rather than in the HTML archive because
            # only a --json archive can backfill it offline (--sqlite-from-json).
            extraArgs = ["--json" "--save-images" "--sqlite"];
          };
        };
      };
    };

    # NOTE: the open drivers do not work on atlas (GTX 1050 Ti, Pascal)
    hardware.nvidia = {
      enable = true;
      package = config.boot.kernelPackages.nvidiaPackages.legacy_580;
    };

    themes.active = "tokyo-night-dark";
  };

  boot = {
    loader = {
      systemd-boot.enable = true;
      efi.canTouchEfiVariables = true;
      grub.device = "nodev";
    };

    kernelPackages = pkgs.linuxPackages;
    kernelParams = ["nohibernate"];

    zfs = {
      extraPools = ["system" "data"];
      forceImportRoot = false;
    };
  };

  # Exporting a path before its dataset is mounted silently drops the export
  # until a manual `exportfs -r`; order the server behind dataset creation.
  systemd.services.nfs-server.after = ["zfs-manage-datasets.service"];

  # Without a scope avahi publishes across every podman bridge and veth pair
  # (~40 interfaces here) plus the netbird overlay; the printer only belongs on
  # the LAN.
  services.avahi.settings.server.allow-interfaces = ["eno2"];

  sops.secrets = {
    "filebrowser/zfs-key" = {
      format = "binary";
      sopsFile = ./secrets/filebrowser-zfs-key;
    };
    "sync/zfs-key" = {
      format = "binary";
      sopsFile = ./secrets/sync-zfs-key;
    };
    "org/zfs-key" = {
      format = "binary";
      sopsFile = ./secrets/org-zfs-key;
    };
    "graphene-backups/zfs-key" = {
      format = "binary";
      sopsFile = ./secrets/graphene-backups-zfs-key;
    };
  };

  networking = {
    hostName = "atlas";
    hostId = "d6acc614";

    useDHCP = false;

    # Privacy addresses rotate the v6 address every few minutes; servers want a
    # stable, predictable address.
    tempAddresses = "disabled";

    interfaces = {
      eno1.useDHCP = true;
      eno2.useDHCP = true;
    };

    # should only get its static ip address from the pihole
    dhcpcd.extraConfig = ''
      blacklist 192.168.0.1
    '';

    firewall = {
      enable = true;
      # required for pihole
      allowedTCPPorts = [8085 80 53 67];
      allowedUDPPorts = [53 67 68 546 547];
      extraCommands = ''
        iptables -I INPUT 1 -p tcp -m tcp --dport 4711 -i lo -j ACCEPT
        iptables -I INPUT -m conntrack --ctstate RELATED,ESTABLISHED -j ACCEPT
      '';
      # The Prometheus container scrapes atlas's own exporters via
      # host.containers.internal, which lands on a podman bridge rather than
      # eno2, so the agent's eno2-scoped allow doesn't cover it. Wildcarded
      # because podman numbers its bridges by creation order.
      interfaces."podman+".allowedTCPPorts = with config.services.prometheus.exporters; [node.port smartctl.port zfs.port];
    };
  };
}
