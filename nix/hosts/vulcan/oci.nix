{
  config,
  lib,
  ...
}: {
  modules.linux.oci = {
    enable = true;
    zfs = {
      enable = true;
      pool = "zroot";
    };
    registryAuth = {
      enable = true;
      # The same forgejo registry atlas reaches as localhost:2835, here via
      # its public name — credentials are keyed by the literal host string in
      # the image ref, so each name needs its own entry even for one server.
      # The secret is base64("<user>:<PAT with read:packages>").
      registries."git.3679.space".secret = "registry-auth/forgejo";
    };
    # newt's control channel to Pangolin carries the site secret and the
    # WireGuard config for the tunnel every public request rides. Plex and the
    # alt-text bot hold plex.tv and API tokens; Jellyfin installs plugin DLLs
    # it downloads.
    hostTrustStore = {
      newt = {};
      jellyfin = {};
      # Plex Media Server's HTTP client verifies against its own bundle.
      plex.bundlePaths = ["/usr/lib/plexmediaserver/Resources/cacert.pem"];
    };
    # Jellyfin's KnownProxies (runtime network.xml, not managed here) names
    # the default subnet so it trusts X-Forwarded-For from Newt. Unpinned,
    # podman hands out the first free /24 whenever the network units recreate
    # the networks, and which one comes up first is a race.
    networks = {
      default.subnet = "10.89.1.0/24";
      observability.subnet = "10.89.0.0/24";
    };
    # Image versions/digests come from oci-images.json so an
    # auto-update workflow can rewrite plain JSON instead of nix.
    services = lib.recursiveUpdate (lib.importJSON ./oci-images.json) {
      plex = {
        enable = true;
        baseDir = "/zroot/apps/plex";
        gpu = "intel";
        openFirewall = true;
        mediaDirs = {
          movies = "/mnt/media/movies";
          tv = "/mnt/media/tv";
        };
      };
      jellyfin = {
        enable = true;
        baseDir = "/zroot/apps/jellyfin";
        gpu = "intel";
        openFirewall = true;
        tvDir = "/mnt/media/tv";
        moviesDir = "/mnt/media/movies";
      };
      immich-ml = {
        enable = true;
        gpu = "intel";
        openFirewall = true;
      };
      newt = {
        enable = true;
        pangolinEndpoint = "https://pangolin.3679.space";
        dns = "192.168.0.2";
        # The filtered proxy socket, never the real one — direct access is
        # root-equivalent, and on vulcan the blast radius includes the binary
        # cache via the trust-boundary note below.
        dockerSocket = "unix:///var/run/docker.sock";
        hostSocket = config.modules.services.docker-socket-proxy.socketPath;
      };
      podman-exporter = {
        enable = true;
        # Open so atlas's Prometheus can scrape over the LAN at :9882.
        openFirewall = true;
      };

      # TRUST BOUNDARY: like the forgejo runners below, Wolf holds the rootful
      # podman socket — anyone who completes Moonlight pairing can trigger
      # session containers that run with real device access. Pairing requires
      # PIN confirmation against Wolf's local API, and the protocol ports are
      # LAN-only (openFirewall, no tunnel exposure) — keep it that way.
      wolf = {
        enable = true;
        baseDir = "/zroot/apps/wolf";
        # store pool (games NVMe): Proton prefixes and shader caches land on
        # the small-record dataset. The 1M-record /store/games/steam dataset is
        # for the Steam library; point Steam at it via the app's mounts in
        # config.toml once Wolf has generated it — at a subpath like
        # /home/retro/games, NOT /home/retro itself: Wolf implicitly mounts
        # the app state folder there and podman rejects the duplicate mount
        # destination that docker tolerates (wolf issue #461).
        appStateDir = "/store/games/state";
        gpu = "intel";
        openFirewall = true;
        # Heroic's library, on the 1M-record dataset below rather than the
        # 128K appStateDir it would otherwise inherit. Deliberately a
        # sibling of Heroic's Prefixes/ dir instead of a mount over
        # Games/Heroic itself: wine prefixes are thousands of small files
        # rewritten during play and belong on the small record size.
        # Heroic's own "Default Install Path" has to point here — it is
        # runtime state in config.json, not something nix sets.
        appMounts.heroic = ["/store/games/heroic:/home/retro/Games/Heroic/Library:rw"];
        # atlas's ROM library (NFS, see configuration.nix). Read-only: saves
        # and states live in each profile's app state, not beside the ROMs.
        appMounts.es-de = ["/mnt/games/roms/roms:/ROMs:ro"];

        # Picked inside the Wolf UI session; each profile keeps its own
        # Steam login and per-app state, shared across every device that
        # person pairs. PINs can be added later via `pin = "...."` — they
        # gate the picker UI only, nothing cryptographic.
        # EmulationStation swaps the image-default entry for the catalog one
        # so its ROM mount is declared rather than hand-edited live.
        profiles = {
          ryan = {
            baseApps = ["Steam"];
            includeApps = ["es-de" "heroic"];
          };
          juni = {
            baseApps = ["Steam"];
            includeApps = ["es-de" "heroic"];
          };
        };
      };

      # Off because it has no login and fronts wolf's root-equivalent socket.
      # Binding its port to loopback does not contain it: every container on
      # its network reaches it directly, and CI jobs share the host's loopback.
      # Approve new Moonlight devices with: ssh -t vulcan sudo wolf-pair
      wolf-den = {
        enable = false;
        baseDir = "/zroot/apps/wolf-den";
      };
    };
  };

  # Read-only container visibility for newt's target picker: list containers
  # and watch start/stop, nothing else.
  modules.services.docker-socket-proxy = {
    enable = true;
    allowedApiSections = ["containers" "events"];
  };

  # Game content for the Heroic session app: large files read sequentially,
  # so the same 1M record as store/games/steam. Declared here rather than in
  # disko.nix because disko only runs from an installer — zfs-manage-datasets
  # creates this on the live host during activation, and adopts it on a
  # from-scratch rebuild. Owned by ryan (uid 1000) to match the uid Wolf
  # lobby sessions run as; a root-owned mount source would be read-only to
  # the container.
  modules.services.zfs.datasets."store/games/heroic" = {
    properties = {
      mountpoint = "/store/games/heroic";
      recordsize = "1M";
    };
    owner = "ryan";
    group = "users";
    mode = "0755";
    # For the Wine prefixes only; configuration.nix excludes the game installs.
    backup = true;
  };

  # Ordering only — the bind-mount source must exist when podman-newt starts
  # (podman errors on a missing volume source rather than creating it).
  # Deliberately no Requires=: the picker is optional, the tunnel is not, and
  # if the proxy is down newt's Restart=always retries cover the gap.
  systemd.services."podman-newt".after = ["docker-socket-proxy.service"];
}
