{
  config,
  lib,
  pkgs,
  inputs,
  ...
}: {
  imports = [
    inputs.disko.nixosModules.disko
    ./disko.nix
    ./hardware.nix
    inputs.determinate.nixosModules.default
    ./oci.nix
    ./eos-cache.nix
  ];

  nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";

  modules = {
    nix = {
      bigHost = true;
      # The CI runners build every x86_64 host's closure through this host's
      # nix daemon, so the daemon needs the shared list. (The Forgejo
      # workflows composed this per-job in configure-nix.nu; native runners
      # inherit the daemon's config instead.)
      substituters.enable = true;
    };
    programs = {
      btop.enable = true;
      nvtop.enable = true;
      nushell = {
        enable = true;
        setDefault = true;
        zoxide.enable = true;
        carapace.enable = true;
      };
      sops = {
        enable = true;
        secrets = {
          nix-cache = {};
          "netbird/setup-key" = {};
          "github-runner/token" = {};
          "whos-on/jellyfin-api-key" = {};
          "whos-on/plex-token" = {};
          "whos-on/navidrome-api-key" = {};
        };
      };
    };
    services = {
      zfs = {
        enable = true;
        # systemd-tmpfiles grants wheel read access to /var/log/journal through
        # POSIX ACLs. With ZFS's default acltype=off those rules fail silently
        # and only root can read the journal. Declared here as well as in
        # disko.nix because disko never runs on the installed host.
        datasets = {
          "zroot/root" = {
            properties.acltype = "posix";
            # Rebuilt from this repo. The host identity keys on it are backed
            # up from the live filesystem.
            backup = false;
          };
          # The only auto-snapshotted datasets on this host. zfstools skips any
          # dataset whose com.sun:auto-snapshot isn't true; retention is set by
          # services.zfs.autoSnapshot below.
          "zroot/apps/plex".properties."com.sun:auto-snapshot" = "true";
          "zroot/apps/jellyfin".properties."com.sun:auto-snapshot" = "true";
        };
      };
      backup = {
        enable = true;
        # Clear of the router's weekly reboot, Mondays at 03:00, and after
        # atlas's run has started, since both share the house's uplink.
        schedule = "*-*-* 04:30:00";
        # Wolf's per-profile app state, created by disko.
        datasets = ["store/games/state"];
        exclude = let
          stage = config.modules.services.backup.stageRoot;
          heroic = "${stage}/store/games/heroic";
          wolfApps = "${stage}/store/games/state/profile-data/*";
        in [
          # Only the Wine prefixes, where saves live. The games download
          # again from GOG.
          "${heroic}/*"
          "!${heroic}/Prefixes"

          # Every emulator picks its own save directory, so Wolf's state is
          # kept whole apart from what downloads again. Steam's saves are in
          # Steam Cloud.
          "${wolfApps}/WolfSteam"
          "${wolfApps}/WolfHeroic/.config/heroic/tools"
          "${wolfApps}/WolfHeroic/.local/share/umu"
          "${wolfApps}/*/.cache"
        ];
      };
      login-passwords.enable = true;
      sudo-rs.enable = true;
      observability-agent = {
        enable = true;
        prometheus = {
          openFirewall = true;
          interface = "lan0";
          smartctl.enable = true;
        };
        loki.extraLabels.role = "ci";
      };
      scheduled-reboot = {
        enable = true;
        checks.openFilesUnder = ["/mnt/media/movies" "/mnt/media/tv"];
      };
      # Runs here because only root on this host can open Wolf's socket.
      whos-on = {
        enable = true;
        port = 4967;
        interface = "lan0";
        # Grafana, on atlas.
        allowedSources = [(import ../../modules/ssh/fleet.nix).hosts.atlas.address];
        services = {
          jellyfin = {
            url = "http://127.0.0.1:8096";
            tokenFile = config.sops.secrets."whos-on/jellyfin-api-key".path;
          };
          plex = {
            url = "http://127.0.0.1:32400";
            tokenFile = config.sops.secrets."whos-on/plex-token".path;
          };
          navidrome = {
            server = "atlas";
            url = "https://music.h.3679.space";
            tokenFile = config.sops.secrets."whos-on/navidrome-api-key".path;
          };
          wolf.socket = "/tmp/sockets/wolf.sock";
        };
      };
      ssh = {
        enable = true;
        server = {
          enable = true;
          port = 13308;
          remoteCompletion.enable = true;
        };
      };
      netbird = {
        enable = true;
        setupKeyFile = config.sops.secrets."netbird/setup-key".path;
      };
      nix-cache = {
        enable = true;
        port = 4965;
        interface = "lan0";
        secretKeyFile = config.sops.secrets.nix-cache.path;
      };
      remote-builder.server = {
        enable = true;
        authorizedKeys = [
          "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAC9fN27VTFhpZfbIw449quEh0t0x1Ze4j9+146J4YRoswehw02aojpIgNL/XTS5FUxiEIrn4QF7w2M4b/BjV6t+ELB5tEvWmmM+U6dnP3oG3+RQMxhj6bthrTzG5dL5ZiXQAO560kecvYSpfS2cFgHiD8c70yc2Dmb9YNH0OTkWb/dZYrCcbNmKT5NyaSRe6upbwfCEOjmTEs9tflzySVu26fE/eeDjgzW5TGCZ8VvY4S1go5ymaaNgqPeuD0mJ3Qn6JuNHYk+Z2sn9o1kKdngwe6/1baltt5huAwdCJHA3+u8MnGPr8TLX1QA/Z7q3TBQWwaYJ6Z+p334cOhZLdX0hmmlhOXCl++JsF09E9XTqvEdO5ENSPnkQtvRzIseGaxkZdJDo5WcaXEyjuAkpgTLae21M5UivGtODJzezHUSkZE3Evmt2aIOcmPQUVQG5Iyib+R2saivYWwvAOuDVVrL8FK3t+rpqswkvP8599yLPNTR6U6JvSCq7ozE186y5NrZzD3wYuALEtlLTmPUrMQb41o/GxlIu6O39HK9jLzgQ7LyWvJQwnXR9mj+6Ppue2XlZJTEwXxrlS8FozCH3VUWXuBttNGArrnQBjZ0JnAZ9AcMuFW4P6baVxUfzTN6AGWjVoC+h61KQ0ncn3BNR4vxxwkbatSYVQXncbdF9aN+Kcnacd5lefTdDLhnBzzLmFUzyu5xKNOO3XtCY+PRmEPdfh/x8OpXMgLmG5Tk55xkHvgNhCO0z4L02BGXpK0enZvoLBK2zexHhu8Czb8N35ll/quB6MqBJuDv4vK7U1Awnymfp0pr74NJdyPEkE9omfp3XUB08+ZwnoYT/0TVy5j/NditwtzJS5E40hmyAqr+SbPZWYFpcz8/lbpsUrJVDsFg2CNux50juFWlR1L2g2yZsFwJiZdnFDMo4YoGMdIPA0/i9AlkLe3eftJSpeRYblG7JInARyn9v1cqDHXmTjAGQpUJzn8AkDzb1HagRynHagZ5ak9h5dBNcsXUAP47hkDOPg7Fgy/Qz/GSQGN8kxJ21K9uoFzowZ1GpOLPyTMr5oADsSTBn1BStyAUQ3/vkHYc2C82+Mmqjl+0V6As0WpfVVqh59iIheIgtsi0oLNsrTMBJweB5pZIS8pWh9DaHwXDHbhqC4E9JO0L34mE3xFkuBU9vysKyKGxYUikb2+DaU+cpBgGjidefJJEHN0bmGYxcS7Iku4HF8iTfoDxjLXxsE7PyNEpR9I4hyapJ3HE4y5SNa9ngNfKzPe+YT4++Nfn7wJ1LauSmTMYL68C1S/FBO4cHmrkxAPIAFi6o6bt+Rxpgf9gpzGb+GVBi7cINV/8FwWoktXow3akhcDkRnHo9Qtbo4XT9zJx8Efxhu56yq+Fl1OrTOJZ+DTds1mZcyKT/U1WX3UuMn8ekWQojc8YsebIld2daKq6CvznhcLZb/krer4yQdnr8IiAzWrNZ03SOTpr+kNqZbaxSptkoJwR7k+rcF1bgb7naZFqSwlXKN607KiTOjeV0FcolNhNrYMThEK/ecBTQbVo4ksCfAjm8XGK7YPuOFlf5cubtMCweNbwOkrKYCn3ftsW4mChY4mMyfrKLQS+6x3oE/X3wE1tFOzeiXnOidQqSnsSpd1xNANN1vrEGPIQ5L45Fh2U6MZrxNkjBRX+eND/l67gQxlFW7+FKjqFR9N3FtQY9U4lBFUaS30rj7iIaYbnIi9T/w08mdEs7md6gWJmbgjc6dCZftP6zencrH1uhggWh2wyTCidFwiOwoBOhdy/rURdD1n root@hyperion vulcan-builder"
        ];
      };
      github-runner = {
        enable = true;
        url = "https://github.com/rfaulhaber/dotfiles";
        tokenFile = config.sops.secrets."github-runner/token".path;
        # Four instances so the x86_64 half of the build matrix runs
        # fully parallel, matching the old Forgejo runner's capacity.
        count = 4;
        extraLabels = ["nix"];
      };
      nfs.mount = {
        enable = true;
        mounts = {
          "/mnt/media/movies" = {
            server = "atlas";
            path = "/data/movies";
          };
          "/mnt/media/tv" = {
            server = "atlas";
            path = "/data/tv";
          };
          # ROM library for wolf's EmulationStation: its roms/ subdirectory is
          # bound into sessions at /ROMs by wolf.appMounts.es-de in oci.nix.
          "/mnt/games/roms" = {
            server = "atlas";
            path = "/data/games/roms";
          };
        };
      };
    };

    hardware.intel-gpu.enable = true;

    themes.active = "tokyo-night-dark";
  };

  # Plex's rolling database backups and Jellyfin's metadata rewrite gigabytes
  # a week, and the NixOS default of 4 weeklies and 12 monthlies pinned more
  # of that churn than the live data. The dailies keep a week of rollback.
  # A count of 0 also makes zfstools destroy any existing snapshots of that
  # interval when its timer next fires.
  services.zfs.autoSnapshot = {
    weekly = 0;
    monthly = 0;
  };

  # The CI runners build every x86_64 host into this store without GC roots,
  # leaving 50-70 GiB of dead paths a week on a 236G pool shared with Plex and
  # Jellyfin; the weekly GC alone lets the pool reach the ZfsPoolFull alert
  # (90% allocated). When free space drops below min-free during a build, the
  # daemon collects garbage until max-free is available. 40G free is roughly
  # 80% allocated, so this fires ahead of the alert but only when space is
  # tight: like the weekly GC, it can delete paths that a concurrent build is
  # substituting from this host's harmonia.
  nix.settings = {
    min-free = 40 * 1024 * 1024 * 1024;
    max-free = 80 * 1024 * 1024 * 1024;
  };

  boot = {
    binfmt.emulatedSystems = ["aarch64-linux"];
    loader = {
      systemd-boot.enable = true;
      efi.canTouchEfiVariables = true;
    };
    kernelPackages = pkgs.linuxPackages;
    kernelParams = ["nohibernate"];
    zfs = {
      extraPools = ["zroot" "store"];
      forceImportRoot = false;
    };
  };

  networking = {
    hostName = "vulcan";
    hostId = "896980a5";

    useDHCP = false;

    # The router's short IPv6 lifetimes expire addresses every few minutes. A
    # stable address comes straight back and connections resume; a temporary one
    # is replaced by a new random address, which kills them.
    tempAddresses = "disabled";

    # The NIC shares the B550 chipset bridge with M2_2, so PCI-slot-derived
    # names shift whenever a device lands there — installing the store NVMe
    # renamed enp4s0 to enp5s0 and silently orphaned every reference. lan0 is
    # pinned to the NIC's MAC via systemd.network.links below.
    interfaces.lan0.useDHCP = true;
    # Leave addresses configured when dhcpcd stops, so a daemon restart never
    # severs the SSH session a deploy is riding on.
    dhcpcd.persistent = true;

    # Pin atlas to its LAN IPv4 so NFS mounts use the local path. Without
    # this, DNS returns a public AAAA record and atlas's NFS exports (keyed
    # on 192.168.0.105) reject the IPv6 source.
    hosts."192.168.0.3" = ["atlas"];

    firewall.enable = true;
  };

  # Stable name for the onboard Realtek NIC, keyed on hardware identity
  # instead of PCI topology. Applied by udev at device add — a rename takes
  # effect on reboot, not at activation.
  systemd.network.links."10-lan0" = {
    matchConfig.PermanentMACAddress = "9c:6b:00:d7:3d:f1";
    linkConfig.Name = "lan0";
  };

  sops.secrets = {
    "newt/id" = {};
    "newt/secret" = {};
  };

  hardware.cpu.amd.updateMicrocode = lib.mkDefault config.hardware.enableRedistributableFirmware;
}
