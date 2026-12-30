{
  config,
  lib,
  ...
}: let
  lan = lib.mapAttrs (_: h: h.address) (import ../../modules/ssh/fleet.nix).hosts;
  inherit (lib.importJSON ../janus/ips.json) netbirdOverlay;
in {
  modules.linux.oci = {
    enable = true;

    zfs = {
      enable = true;
      pool = "data";
    };

    registryAuth = {
      enable = true;
      # The forgejo container registry on this host, via its published
      # web port; the secret is base64("<user>:<PAT with read:packages>").
      registries."localhost:2835".secret = "registry-auth/forgejo";
    };

    # The apps that fetch files. Radarr and Sonarr count: Prowlarr redirects
    # every Usenet grab to the indexer, so they download the .nzb themselves.
    # Lidarr would too if it were given a Usenet client. FlareSolverr fetches
    # pages on Shelfmark's behalf, so it has to leave through the same exit.
    vpnOnly = [
      "transmission"
      "nzbget"
      "slskd"
      "shelfmark"
      "prowlarr"
      "bazarr"
      "flaresolverr"
      "radarr"
      "sonarr"
    ];

    # Logging only: `enforce` drops what the logs show.
    lanFilter.enable = true;
    # Every private address a container may dial, whether in this file or in
    # the app's own settings.
    networks = {
      # Prometheus's scrape targets.
      observability.lanAccess = let
        inherit (config.services.prometheus.exporters) node smartctl zfs blackbox;
        podmanExporter = config.modules.linux.oci.services.podman-exporter.port;
      in [
        {
          address = "host";
          tcpPorts = [node.port smartctl.port zfs.port blackbox.port];
        }
        {
          address = lan.vulcan;
          tcpPorts = [node.port smartctl.port zfs.port podmanExporter];
        }
        {
          address = lan.pallas;
          tcpPorts = [node.port];
        }
        {
          address = lan.hecate;
          tcpPorts = [node.port];
        }
        {
          address = lan.prometheus;
          tcpPorts = [node.port];
        }
        {
          address = netbirdOverlay;
          tcpPorts = [node.port podmanExporter];
        }
      ];
      # Machine learning.
      immich.lanAccess = [
        {
          address = lan.vulcan;
          tcpPorts = [3003];
        }
      ];
      # Jellyfin.
      seerr.lanAccess = [
        {
          address = lan.vulcan;
          tcpPorts = [8096];
        }
      ];
      # Plex.
      tautulli.lanAccess = [
        {
          address = lan.vulcan;
          tcpPorts = [32400];
        }
      ];
      # Peers have changing addresses, so all of the LAN.
      syncthing.lanAccess = [
        {
          address = "192.168.0.0/24";
          tcpPorts = [22000];
          udpPorts = [22000];
        }
      ];
    };

    # Containers whose outbound TLS guards more than a public page: newt's
    # tunnel control channel; services that sign users in through Pocket-ID,
    # validating ID tokens against keys fetched from auth.3679.space across
    # the internet; everything in gluetun's network namespace, whose traffic
    # all crosses a VPN exit; and services holding third-party credentials.
    hostTrustStore =
      lib.genAttrs [
        "newt"
        # Pocket-ID sign-in
        "sftpgo"
        "paperless"
        "sure"
        "sure_worker"
        "grafana"
        "vikunja"
        "miniflux"
        "kitchenowl"
        "linkding"
        "forgejo"
        "calibre-web-auto"
        # gluetun's network namespace
        "gluetun"
        "prowlarr"
        "sonarr"
        "radarr"
        "bazarr"
        "transmission"
        "slskd"
        "flaresolverr"
        "shelfmark"
        # what drives the downloads
        "lidarr"
        "recyclarr"
        "soularr"
        # third-party credentials
        "requestrr"
        "tautulli"
      ] (_: {})
      // {
        # Pocket-ID sign-in, set up in its web UI
        bookorbit.node = true;
        immich_server.node = true;
        seerr.node = true;
        job-ops.node = true;
        # NZBGet verifies usenet servers against its CertStore,
        # ${AppDir}/cacert.pem, not the system bundle.
        nzbget.bundlePaths = ["/app/nzbget/cacert.pem"];
      };

    # Image versions/digests come from oci-images.json so an
    # auto-update workflow can rewrite plain JSON instead of nix.
    services =
      lib.importJSON ./oci-images.json
      |> lib.recursiveUpdate {
        gluetun = {
          enable = true;
          baseDir = "/data/apps/gluetun";
          # FlareSolverr solves Cloudflare challenges over IPv4 while
          # Prowlarr's Happy Eyeballs replays the clearance cookie over IPv6;
          # the cookie is bound to the exit address, so indexers stay blocked.
          ipv4Only = true;
        };

        transmission = {
          enable = true;
          baseDir = "/data/apps/transmission";
          downloadsDir = "/data/transmission";
          useGluetun = true;
          ratioLimit = 2.0;
          ratioLimitEnabled = true;
          idleSeedingLimit = 30;
          idleSeedingLimitEnabled = true;
          peerLimits = {
            global = 200;
            perTorrent = 50;
          };
          uploadSlotsPerTorrent = 14;
        };

        flaresolverr = {
          enable = true;
          useGluetun = true;
        };

        prowlarr = {
          enable = true;
          baseDir = "/data/apps/prowlarr";
          useGluetun = true;
          dependsOn = ["flaresolverr"];
        };

        radarr = {
          enable = true;
          baseDir = "/data/apps/radarr";
          useGluetun = true;
          dependsOn = ["prowlarr" "transmission"];
          mediaDirs = {
            movies = "/data/movies";
            "downloads/transmission" = "/data/transmission";
            "downloads/nzb" = "/data/nzb";
          };
        };

        sonarr = {
          enable = true;
          baseDir = "/data/apps/sonarr";
          useGluetun = true;
          dependsOn = ["prowlarr" "transmission"];
          mediaDirs = {
            tv = "/data/tv";
            "downloads/transmission" = "/data/transmission";
            "downloads/nzb" = "/data/nzb";
          };
        };

        bazarr = {
          enable = true;
          baseDir = "/data/apps/bazarr";
          useGluetun = true;
          dependsOn = ["radarr" "sonarr"];
          mediaDirs = {
            movies = "/data/movies";
            tv = "/data/tv";
          };
        };

        nzbget = {
          enable = true;
          baseDir = "/data/apps/nzbget";
          downloadsDir = "/data/nzb";
          useGluetun = true;
          passwordSecret = "nzbget/password";
        };

        slskd = {
          enable = true;
          baseDir = "/data/apps/slskd";
          downloadsDir = "/data/slskd";
          musicDir = "/data/music";
          useGluetun = true;
          apiKeys.soularr.secretName = "slskd/soularr-api-key";
          apiKeys.shelfmark.secretName = "slskd/shelfmark-api-key";
          listenPortSecret = "slskd/listen-port";
          # KiB/s; about a quarter of a conservative AirVPN tunnel estimate,
          # which transmission and the *arr apps also share.
          settings.transfers.upload.speed_limit = 10240;
        };

        lidarr = {
          enable = true;
          baseDir = "/data/apps/lidarr";
          networks = ["arr" "downloads"];
          dependsOn = ["prowlarr" "transmission" "slskd"];
          mediaDirs = {
            music = "/data/music";
            "downloads/transmission" = "/data/transmission";
            "downloads/slskd" = "/data/slskd";
            "downloads/bandcamp" = config.modules.services.bandcamp-import.watchDir;
          };
        };

        soularr = {
          enable = true;
          baseDir = "/data/apps/soularr";
          slskdDownloadsDir = "/data/slskd";
          networks = ["arr" "downloads"];
          # One search per album per run otherwise accumulates in slskd for
          # the full search retention and bogs down its UI.
          slskd.deleteSearches = true;
        };

        requestrr = {
          enable = true;
          baseDir = "/data/apps/requestrr";
          networks = ["arr" "downloads"];
          discord = {
            monitoredChannelSecrets = ["requestrr/discord-channel-main"];
            notificationChannelSecrets = ["requestrr/discord-channel-main"];
          };
          radarr = {
            enable = true;
            hostname = "radarr";
            apiKeySecret = "recyclarr/radarr-main-api-key";
            categories = [
              {
                Id = 0;
                Name = "movie";
                # Radarr-instance-local quality profile id; 8 is the
                # recyclarr-managed "HD Bluray + WEB".
                ProfileId = 8;
                RootFolder = "/movies";
                MinimumAvailability = "released";
                Tags = [];
              }
            ];
          };
          sonarr = {
            enable = true;
            hostname = "sonarr";
            apiKeySecret = "recyclarr/sonarr-main-api-key";
            categories = [
              {
                Id = 0;
                Name = "tv";
                # Sonarr-instance-local quality profile id; 8 is the
                # recyclarr-managed "WEB-1080p (Alternative)".
                ProfileId = 8;
                RootFolder = "/tv";
                Tags = [];
                LanguageId = 1;
                UseSeasonFolders = true;
                SeriesType = "standard";
              }
            ];
          };
        };

        recyclarr = {
          enable = true;
          baseDir = "/data/apps/recyclarr";
          networks = ["arr" "downloads"];
        };

        shelfmark = {
          enable = true;
          baseDir = "/data/apps/shelfmark";
          ingestDir = "/data/import/calibre";
          calibreLibraryDir = "/data/books";
          useGluetun = true;
          prowlarr.url = "http://localhost:9696";
          transmission.url = "http://localhost:9091";
          nzbget.url = "http://localhost:6789";
          slskd = {
            url = "http://localhost:5030";
            downloadPath = "/downloads/slskd";
          };
          externalBypasserUrl = "http://localhost:8191";
          # Both clients report paths under their own /downloads, so these
          # need Transmission and NZBGet path mappings (/downloads ->
          # /downloads/transmission, /downloads -> /downloads/nzb) set once
          # in the UI. NZBGet's is writable because shelfmark moves Usenet
          # results out and deletes the job; torrents are copied and seed on.
          # slskd's needs no mapping (slskd.downloadPath covers it) and is
          # writable for shelfmark's per-download folder cleanup.
          extraVolumes = [
            "/data/transmission:/downloads/transmission:ro"
            "/data/nzb:/downloads/nzb:rw"
            "/data/slskd:/downloads/slskd:rw"
          ];
        };

        immich = {
          enable = true;
          baseDir = "/data/apps/immich";
          filesEncryption = {
            enable = true;
            keyFile = ./secrets/immich-zfs-key;
          };
          machineLearning = {
            enable = false;
            # atlas delegates ML to vulcan instead of running a local sidecar.
            url = "http://vulcan.lan:3003";
          };
        };

        miniflux = {
          enable = true;
          baseDir = "/data/apps/miniflux";
          postgres.pgdata = "/var/lib/postgresql/data/18/docker";
          oidc = {
            enable = true;
            discoveryEndpoint = "https://auth.3679.space";
            redirectUrl = "https://rss.3679.space/oauth2/oidc/callback";
            providerName = "PocketID";
            userCreation = true;
          };
        };

        forgejo = {
          enable = true;
          baseDir = "/data/apps/forgejo";
          domain = "git.3679.space";
          rootUrl = "https://git.3679.space";
          sshDomain = "git.3679.space";
          # Logins go through PocketID, so the reverse-proxy auth header
          # stays off (module default) and this only governs which peers
          # may set X-Forwarded-For: newt, from the podman nets, and
          # pallas' caddy. Narrow it to newt's address once observed.
          trustedProxies = ["10.89.0.0/16" "192.168.0.2/32"];
        };

        calibre = {
          enable = true;
          baseDir = "/data/apps/calibre";
          booksDir = "/data/books";
          importDir = "/data/import/calibre";
          # The embedded content server has had no client since the
          # retired Readarr stopped syncing in 2025-07; Calibre-Web covers
          # OPDS and the web UI. Its user DB also stores passwords in
          # plaintext, so autolaunch stays off in the GUI and the port
          # stays unpublished.
          contentPort = null;
        };

        calibre-web-auto = {
          enable = true;
          baseDir = "/data/apps/calibre-web";
          libraryDir = "/data/books";
          ingestDir = "/data/import/calibre-web";
        };

        bookorbit = {
          enable = true;
          baseDir = "/data/apps/bookorbit";
          calibreLibraryDir = "/data/books";
          url = "https://bookorbit.h.3679.space";
        };

        sftpgo = {
          enable = true;
          baseDir = "/data/apps/sftpgo";
          dataDir = "/data/apps/sftpgo/data";
          configEncryption = {
            enable = true;
            keyFile = ./secrets/sftpgo-config-zfs-key;
          };
          dataEncryption = {
            enable = true;
            keyFile = ./secrets/sftpgo-data-zfs-key;
          };
          # The shared backup dataset becomes the phone user's home, so
          # the phone's backup URL is just https://dav.3679.space/.
          extraVolumes = [
            "/data/graphene-backups:/srv/sftpgo/data/phone"
            # Drop folders under /data/import, grafted into user trees as
            # shared virtual folders (provider-side config). Their consumers
            # — the bandcamp importer (ryan:users), calibre's auto-add and
            # CWA's ingest (both 1000:100) — match the container user, so
            # uploads are import-ready without ownership fixup. Bandcamp
            # exposes only incoming/; archive/ and failed/ stay host-side.
            "/data/import/bandcamp/incoming:/srv/sftpgo/mounts/bandcamp"
            "/data/import/calibre:/srv/sftpgo/mounts/calibre"
            "/data/import/calibre-web:/srv/sftpgo/mounts/calibre-web"
          ];
          oidc = {
            enable = true;
            configUrl = "https://auth.3679.space";
            redirectBaseUrl = "https://files.3679.space";
          };
        };

        linkding = {
          enable = true;
          baseDir = "/data/apps/linkding";
          oidc = {
            enable = true;
            authorizationEndpoint = "https://auth.3679.space/authorize";
            tokenEndpoint = "https://auth.3679.space/api/oidc/token";
            userEndpoint = "https://auth.3679.space/api/oidc/userinfo";
            jwksEndpoint = "https://auth.3679.space/.well-known/jwks.json";
          };
        };

        navidrome = {
          enable = true;
          baseDir = "/data/apps/navidrome";
          musicDir = "/data/music";
        };

        paperless = {
          enable = true;
          baseDir = "/data/apps/paperless";
          url = "https://paperless.3679.space";
          dataEncryption = {
            enable = true;
            keyFile = ./secrets/paperless-data-zfs-key;
          };
          mediaEncryption = {
            enable = true;
            keyFile = ./secrets/paperless-media-zfs-key;
          };
          dbEncryption = {
            enable = true;
            keyFile = ./secrets/paperless-db-zfs-key;
          };
          oidc = {
            enable = true;
            serverUrl = "https://auth.3679.space/.well-known/openid-configuration";
          };
        };

        job-ops = {
          enable = true;
          baseDir = "/data/apps/job-ops";
          publicBaseUrl = "https://jobs.3679.space";
        };

        trading-bot = {
          enable = true;
          baseDir = "/data/apps/trading-bot";
          paper.enable = true;
        };

        syncthing = {
          enable = true;
          baseDir = "/data/apps/syncthing";
          syncDirs = {
            data = "/data/sync";
            "data/org" = "/data/org";
          };
        };

        tautulli = {
          enable = true;
          baseDir = "/data/apps/tautulli";
        };

        seerr = {
          enable = true;
          baseDir = "/data/apps/seerr";
          # downloads is where it reaches Radarr and Sonarr; seerr is where
          # newt reaches it.
          networks = ["downloads" "seerr"];
        };

        kitchenowl = {
          enable = true;
          baseDir = "/data/apps/kitchenowl";
          frontUrl = "https://kitchenowl.3679.space";
          oidc = {
            enable = true;
            issuer = "https://auth.3679.space";
          };
        };

        kept = {
          enable = true;
          baseDir = "/data/apps/kept";
        };

        vikunja = {
          enable = true;
          baseDir = "/data/apps/vikunja";
          publicUrl = "https://tasks.3679.space";
          # The Pangolin resource lets /api through without SSO so the apps
          # work, which also exposes /api/v1/register to anyone. Accounts come
          # from Pocket ID, whose OIDC logins create users regardless.
          extraEnv.VIKUNJA_SERVICE_ENABLEREGISTRATION = "false";
          auth.openid = {
            enable = true;
            redirectUrl = "https://tasks.3679.space/auth/openid/pocketid";
            providers.PocketID = {
              displayName = "Pocket ID";
              authUrl = "https://auth.3679.space";
            };
          };
        };

        prometheus = {
          enable = true;
          baseDir = "/data/apps/prometheus";
          openFirewall = true;
          alertmanagers = ["alertmanager:9093"];
          # Only `critical` and `notice` reach the phone (see the alertmanager
          # routes); anything milder belongs in Grafana.
          ruleGroups = let
            # Drive letters can move between disks on a reboot, so series are
            # keyed by serial number. For a few minutes after a swap a letter
            # maps to two disks; those samples are dropped. A disk that moves to
            # an unused letter is on both for as long, so its series are merged
            # with max, which unlike sum doesn't count it twice.
            disks = "group by (host, device, serial_number) (smartctl_device)";
            bySerial = metric: "max by (host, serial_number) (${metric} * on (host, device) group_left (serial_number) (${disks} unless on (host, device) (count by (host, device) (${disks}) > 1)))";
            growing = metric: "delta((${bySerial metric})[6h:1m]) > 0";
          in [
            {
              name = "meta";
              rules = [
                {
                  alert = "Watchdog";
                  expr = "vector(1)";
                  labels.severity = "none";
                  annotations.summary = "Always firing; its absence at healthchecks.io means the alert pipeline is down.";
                }
              ];
            }
            {
              name = "fleet";
              rules = [
                {
                  alert = "HostDown";
                  expr = ''up{job="node"} == 0'';
                  for = "5m";
                  labels.severity = "critical";
                  annotations.summary = "{{ $labels.host }} has not answered a scrape for 5 minutes";
                }
                {
                  alert = "CriticalUnitDown";
                  # Units whose loss cuts off access to the fleet or the
                  # data on it. Restart=always keeps a crashing container
                  # "activating" rather than "failed", so not-active is
                  # the signal. Units absent from a host never match.
                  expr = let
                    units = [
                      "sshd"
                      "netbird"
                      "keepalived"
                      "podman-newt"
                      "zfs-(import-.+|mount|zed|manage-datasets|load-key-.+)"
                      "podman-(traefik|gerbil|pangolin|crowdsec|pocket-id|ntfy|netbird-(mgmt|signal|relay))"
                    ];
                  in ''node_systemd_unit_state{state="active", name=~`(${lib.concatStringsSep "|" units})\.service`} == 0'';
                  for = "10m";
                  labels.severity = "critical";
                  annotations.summary = "{{ $labels.name }} on {{ $labels.host }} has not been active for 10 minutes";
                }
                {
                  alert = "FilesystemFull";
                  # ZFS datasets report pool free space, so pools are
                  # watched by ZfsPoolFull instead.
                  expr = ''node_filesystem_avail_bytes{fstype=~"ext4|xfs|btrfs"} / node_filesystem_size_bytes < 0.10'';
                  for = "15m";
                  labels.severity = "critical";
                  annotations.summary = "{{ $labels.mountpoint }} on {{ $labels.host }} has under 10% free";
                }
                {
                  alert = "JanusMemoryLow";
                  # janus has no swap; Pangolin, netbird and Pocket-ID share
                  # 2 GiB and the OOM killer picks among them.
                  expr = ''node_memory_MemAvailable_bytes{host="janus"} < 200 * 1024 * 1024'';
                  for = "10m";
                  labels.severity = "warning";
                  annotations.summary = "janus has under 200 MiB of memory available";
                }
              ];
            }
            {
              name = "dns";
              rules = [
                {
                  alert = "LanDnsDown";
                  expr = ''probe_success{job="dns-local", resolver="vip"} == 0'';
                  for = "3m";
                  labels.severity = "critical";
                  annotations.summary = "LAN DNS (192.168.0.254) is not answering for local names";
                }
                {
                  alert = "LanDnsUpstreamDown";
                  expr = ''probe_success{job="dns-upstream", resolver="vip"} == 0'';
                  for = "10m";
                  labels.severity = "critical";
                  annotations.summary = "LAN DNS (192.168.0.254) cannot resolve internet names";
                }
                {
                  alert = "DnsResolverDown";
                  # One Pi-hole down leaves the LAN on the other with no
                  # failover, and pallas's also serves DHCP.
                  expr = ''probe_success{job="dns-local", resolver!="vip"} == 0'';
                  for = "30m";
                  labels.severity = "critical";
                  annotations.summary = "The Pi-hole on {{ $labels.host }} has not answered for 30 minutes";
                }
              ];
            }
            {
              name = "storage";
              rules = [
                {
                  alert = "ZfsPoolUnhealthy";
                  expr = ''node_zfs_zpool_state{state!="online"} == 1'';
                  for = "1m";
                  labels.severity = "critical";
                  annotations.summary = "ZFS pool {{ $labels.zpool }} on {{ $labels.host }} is {{ $labels.state }}";
                }
                {
                  alert = "ZfsPoolFull";
                  expr = "zfs_pool_allocated_bytes / zfs_pool_size_bytes > 0.90";
                  for = "15m";
                  labels.severity = "critical";
                  annotations.summary = ''ZFS pool {{ $labels.pool }} on {{ $labels.host }} is {{ $value | humanizePercentage }} full'';
                }
                {
                  alert = "SmartFailing";
                  expr = "smartctl_device_smart_status == 0";
                  labels.severity = "critical";
                  annotations.summary = "{{ $labels.device }} on {{ $labels.host }} reports a failing SMART health status";
                }
                {
                  alert = "DiskDefectsGrowing";
                  # The counters are lifetime totals, and older drives carry
                  # nonzero ones, so only growth is news.
                  expr = growing "smartctl_scsi_grown_defect_list";
                  labels.severity = "critical";
                  annotations.summary = "{{ $labels.serial_number }} on {{ $labels.host }} has grown new defects in the last 6 hours";
                }
                {
                  alert = "DiskUncorrectedErrors";
                  expr = lib.concatMapStringsSep " or " (op: ''label_replace(${growing "smartctl_${op}_total_uncorrected_errors"}, "op", "${op}", "", "")'') ["read" "write" "verify"];
                  labels.severity = "critical";
                  annotations.summary = "{{ $labels.serial_number }} on {{ $labels.host }} hit uncorrected {{ $labels.op }} errors in the last 6 hours";
                }
                {
                  alert = "NvmeMediaErrors";
                  expr = "${growing "smartctl_device_media_errors"} or ${bySerial "smartctl_device_critical_warning"} > 0";
                  labels.severity = "critical";
                  annotations.summary = "NVMe {{ $labels.serial_number }} on {{ $labels.host }} reports media errors or a critical warning";
                }
                {
                  alert = "SataLinkErrors";
                  # CRC errors are corrupted transfers on the cable or
                  # connector, not the media; reseating the cable is the
                  # first fix.
                  expr = growing ''smartctl_device_attribute{attribute_name="UDMA_CRC_Error_Count", attribute_value_type="raw"}'';
                  labels.severity = "critical";
                  annotations.summary = "{{ $labels.serial_number }} on {{ $labels.host }} logged new SATA link CRC errors in the last 6 hours";
                }
              ];
            }
            {
              name = "monitoring";
              rules = [
                {
                  alert = "ExporterDown";
                  # These exporters' alerts can't fire while they are down.
                  expr = ''up{job=~"smartctl|zfs|dns-.+|loki"} == 0'';
                  for = "30m";
                  labels.severity = "critical";
                  annotations.summary = "The {{ $labels.job }} scrape of {{ $labels.instance }} has failed for 30 minutes, so its alerts are blind";
                }
              ];
            }
            {
              # modules.services.scheduled-reboot publishes these metrics. A
              # single failed scrape marks a series stale, which would resolve a
              # notice only to send it again an hour later, so each rule looks
              # back over the last few scrapes.
              name = "reboots";
              rules = [
                {
                  alert = "RebootDue";
                  expr = ''last_over_time(scheduled_reboot_due{mode="manual"}[15m]) == 1'';
                  for = "1h";
                  labels.severity = "notice";
                  annotations.summary = "{{ $labels.host }} needs a reboot";
                }
                {
                  alert = "RebootOverdue";
                  # A host on a schedule skips its slot while busy, so only
                  # a run of skipped slots is news.
                  expr = ''time() - last_over_time(scheduled_reboot_due_since_timestamp_seconds{mode="automatic"}[15m]) > 14 * 86400'';
                  for = "1h";
                  labels.severity = "notice";
                  annotations.summary = "{{ $labels.host }} has needed a reboot for two weeks; it is skipping its slot or coming back on its old kernel";
                }
                {
                  alert = "RebootCheckStopped";
                  # node_exporter goes on publishing a stale file, so only
                  # its age shows that nothing is writing it.
                  expr = ''time() - last_over_time(node_textfile_mtime_seconds{file=~".*/scheduled_reboot.prom"}[15m]) > 86400'';
                  for = "1h";
                  labels.severity = "notice";
                  annotations.summary = "{{ $labels.host }} has stopped checking whether it needs a reboot";
                }
                {
                  alert = "RebootCheckMissing";
                  # Every host in the node job publishes the file, and
                  # RebootCheckStopped only sees one that exists.
                  expr = ''max_over_time(up{job="node"}[15m]) == 1 unless on (host) last_over_time(node_textfile_mtime_seconds{file=~".*/scheduled_reboot.prom"}[15m])'';
                  for = "1d";
                  labels.severity = "notice";
                  annotations.summary = "{{ $labels.host }} isn't reporting whether it needs a reboot";
                }
              ];
            }
          ];
          extraScrapeConfigs =
            [
              {
                job_name = "node";
                static_configs = [
                  {
                    # atlas self-scrape uses podman's host-gateway DNS to avoid
                    # a circular dependency through the local pi-hole.
                    targets = ["host.containers.internal:9100"];
                    labels.host = "atlas";
                  }
                  {
                    targets = ["vulcan.lan:9100"];
                    labels.host = "vulcan";
                  }
                  {
                    targets = ["pallas.lan:9100"];
                    labels.host = "pallas";
                  }
                  {
                    targets = ["hecate.lan:9100"];
                    labels.host = "hecate";
                  }
                  {
                    targets = ["prometheus.lan:9100"];
                    labels.host = "prometheus";
                  }
                  {
                    # janus is a cloud VPS — no LAN DNS, reached over the
                    # netbird overlay. Resolution works inside this container
                    # because podman inherits the host's resolver.
                    targets = ["janus.netbird.selfhosted:9100"];
                    labels.host = "janus";
                  }
                ];
                # Copy the explicit `host` label onto `instance` so community
                # node-exporter dashboards (which template on `instance`) show
                # readable host names instead of `vulcan.lan:9100`.
                relabel_configs = [
                  {
                    source_labels = ["host"];
                    target_label = "instance";
                  }
                ];
              }
              {
                job_name = "smartctl";
                # The exporter refreshes from smartctl once a minute at most.
                scrape_interval = "60s";
                static_configs = [
                  {
                    targets = ["host.containers.internal:9633"];
                    labels.host = "atlas";
                  }
                  {
                    targets = ["vulcan.lan:9633"];
                    labels.host = "vulcan";
                  }
                ];
                relabel_configs = [
                  {
                    source_labels = ["host"];
                    target_label = "instance";
                  }
                ];
              }
              {
                job_name = "zfs";
                static_configs = [
                  {
                    targets = ["host.containers.internal:9134"];
                    labels.host = "atlas";
                  }
                  {
                    targets = ["vulcan.lan:9134"];
                    labels.host = "vulcan";
                  }
                ];
                relabel_configs = [
                  {
                    source_labels = ["host"];
                    target_label = "instance";
                  }
                ];
              }
            ]
            ++ map (module: {
              job_name = "dns-${module}";
              metrics_path = "/probe";
              params.module = ["dns_${module}"];
              static_configs = [
                {
                  # The address clients get from DHCP, held by keepalived.
                  targets = ["192.168.0.254:53"];
                  labels.resolver = "vip";
                }
                {
                  targets = ["192.168.0.2:53"];
                  labels = {
                    resolver = "pallas";
                    host = "pallas";
                  };
                }
                {
                  targets = ["192.168.0.77:53"];
                  labels = {
                    resolver = "hecate";
                    host = "hecate";
                  };
                }
              ];
              relabel_configs = [
                {
                  source_labels = ["__address__"];
                  target_label = "__param_target";
                }
                {
                  source_labels = ["resolver"];
                  target_label = "instance";
                }
                {
                  target_label = "__address__";
                  replacement = "host.containers.internal:${toString config.services.prometheus.exporters.blackbox.port}";
                }
              ];
            }) ["local" "upstream"]
            ++ [
              {
                job_name = "loki";
                # Its log-based alerts stop with it, so ExporterDown watches
                # this scrape.
                static_configs = [
                  {
                    targets = ["loki:3100"];
                    labels.host = "atlas";
                  }
                ];
                relabel_configs = [
                  {
                    source_labels = ["host"];
                    target_label = "instance";
                  }
                ];
              }
              {
                job_name = "podman-exporter";
                static_configs = [
                  {
                    # atlas's podman-exporter shares the observability network
                    # with prometheus, so the container alias resolves directly —
                    # no host port hop, no firewall dependency.
                    targets = ["podman-exporter:9882"];
                    labels.host = "atlas";
                  }
                  {
                    targets = ["vulcan.lan:9882"];
                    labels.host = "vulcan";
                  }
                  {
                    targets = ["janus.netbird.selfhosted:9882"];
                    labels.host = "janus";
                  }
                ];
                relabel_configs = [
                  {
                    source_labels = ["host"];
                    target_label = "instance";
                  }
                ];
              }
            ];
        };

        alertmanager = {
          enable = true;
          baseDir = "/data/apps/alertmanager";
          secrets = [
            "alertmanager/ntfy-token"
            "alertmanager/smtp-password"
            "alertmanager/healthchecks-url"
          ];
          settings = let
            ph = config.sops.placeholder;
            # ntfy's built-in alertmanager template sets title and body but
            # not priority, so the priority rides on the URL.
            ntfy = priority: tags: {
              url = "https://ntfy.3679.space/alerts?template=alertmanager&priority=${toString priority}&tags=${tags}";
              send_resolved = true;
              http_config.authorization.credentials = ph."alertmanager/ntfy-token";
            };
            ntfyCritical = ntfy 5 "rotating_light";
          in {
            global = {
              smtp_smarthost = "smtp.fastmail.com:587";
              smtp_require_tls = true;
              smtp_from = "Alertmanager <no-reply@3679.space>";
              smtp_auth_username = "ryf@sent.as";
              smtp_auth_password = ph."alertmanager/smtp-password";
            };
            route = {
              # Anything not matched below (warnings) stays in the UI only.
              receiver = "null";
              # Kept narrow: ntfy titles a notification after the first
              # alert in a group and rejects bodies over 4 KiB.
              group_by = ["alertname" "host"];
              group_wait = "30s";
              group_interval = "5m";
              repeat_interval = "4h";
              routes = [
                {
                  # Dead-man's switch: healthchecks.io alerts when these
                  # pings stop, which covers atlas, its WAN and Alertmanager
                  # itself going dark. A ping lands every ~5m; the check's
                  # period and grace on healthchecks.io must exceed that.
                  matchers = ["alertname = Watchdog"];
                  receiver = "healthchecks";
                  group_wait = "0s";
                  group_interval = "1m";
                  repeat_interval = "5m";
                }
                {
                  # ntfy runs on janus, so a janus outage can't announce
                  # itself there; email is the path that survives it.
                  matchers = ["severity = critical" "host = janus"];
                  receiver = "janus";
                }
                {
                  matchers = ["severity = critical"];
                  receiver = "ntfy";
                }
                {
                  # Reminders rather than faults, so they repeat rarely. The
                  # interval must stay under Alertmanager's 5 day retention,
                  # past which it forgets what it has sent.
                  matchers = ["severity = notice"];
                  receiver = "notice";
                  repeat_interval = "4d";
                }
              ];
            };
            inhibit_rules = [
              {
                # A host that is down takes its other alerts with it.
                source_matchers = ["alertname = HostDown"];
                target_matchers = ["alertname != HostDown"];
                equal = ["host"];
              }
              {
                # Prometheus reaches the LAN hosts by .lan name, so a DNS
                # outage makes every one of them look down.
                source_matchers = ["alertname = LanDnsDown"];
                target_matchers = ["alertname = HostDown"];
              }
            ];
            receivers = [
              {name = "null";}
              {
                name = "ntfy";
                webhook_configs = [ntfyCritical];
              }
              {
                name = "janus";
                webhook_configs = [ntfyCritical];
                email_configs = [
                  {
                    to = "ryf@sent.as";
                    send_resolved = true;
                  }
                ];
              }
              {
                name = "notice";
                webhook_configs = [(ntfy 3 "arrows_counterclockwise")];
              }
              {
                name = "healthchecks";
                webhook_configs = [
                  {
                    url = ph."alertmanager/healthchecks-url";
                    # If Prometheus dies the Watchdog resolves, and a
                    # resolved POST would count as a healthy ping.
                    send_resolved = false;
                  }
                ];
              }
            ];
          };
        };

        loki = {
          enable = true;
          baseDir = "/data/apps/loki";
          openFirewall = true;
          alertmanagerUrl = "http://alertmanager:9093";
          ruleGroups = let
            # Kernel and ZED lines carry no unit; everything else does,
            # including Loki's own query log, which would otherwise echo
            # these patterns back whenever someone searches for them.
            kernel = ''{job="systemd-journal", unit=""}'';
            # An hour's window keeps a burst firing long enough to notice,
            # so "resolved" means an hour without new lines.
            lastHour = pattern: ''sum by (host) (count_over_time(${kernel} |~ `${pattern}` [1h])) > 0'';
            hosts = ["atlas" "vulcan" "pallas" "hecate" "prometheus" "janus"];
          in [
            {
              name = "kernel";
              rules = [
                {
                  alert = "DiskIoErrors";
                  # Kernel block-layer and ZFS zio failures, plus ZED's
                  # checksum and unrecoverable-data events, which the
                  # kernel never logs.
                  expr = lastHour "I/O error, dev |zio pool=|class=(io|checksum|data) ";
                  labels.severity = "critical";
                  annotations.summary = "{{ $labels.host }} logged disk I/O or ZFS checksum errors in the last hour";
                }
                {
                  alert = "StorageCommandTimeouts";
                  # How atlas's HBA misbehaves before it drops the pool.
                  # Hot-plugging a drive logs resets and device_block but
                  # none of these.
                  expr = lastHour "attempting task abort|rejecting I/O to offline|Device offlined|fault_state|IOC reset|Host reset|class=delay ";
                  labels.severity = "critical";
                  annotations.summary = "Disk commands on {{ $labels.host }} stalled and were aborted or reset in the last hour";
                }
                {
                  alert = "HbaMassDisconnect";
                  # The 2026-05-30 failure blocked all 20 drives at once;
                  # a hot-plug blocks one at a time.
                  expr = ''count by (host) (sum by (host, target) (count_over_time(${kernel} |= "device_block" | regexp `^sd (?P<target>[0-9:]+): device_block` [2m]))) >= 5'';
                  labels.severity = "critical";
                  annotations.summary = "{{ $value }} drives on {{ $labels.host }} dropped off the HBA within 2 minutes";
                }
                {
                  alert = "OomKill";
                  expr = lastHour "(?i)out of memory: killed process";
                  labels.severity = "critical";
                  annotations.summary = "The kernel killed a process on {{ $labels.host }} for lack of memory in the last hour";
                }
              ];
            }
            {
              name = "logs";
              rules = [
                {
                  alert = "LogsMissing";
                  # The kernel rules can't see a host whose agent has
                  # stopped delivering.
                  expr = lib.concatMapStringsSep " or " (host: ''absent_over_time({job="systemd-journal", host="${host}"}[30m])'') hosts;
                  labels.severity = "critical";
                  annotations.summary = "No logs from {{ $labels.host }} have reached Loki for 30 minutes";
                }
              ];
            }
          ];
        };

        podman-exporter = {
          enable = true;
          # Prometheus scrapes via the shared observability network alias,
          # so the host-port publish is unused here — pin it to loopback.
          # Without a bindAddress podman publishes on 0.0.0.0 through a
          # PREROUTING DNAT the NixOS firewall never sees, so openFirewall
          # = false alone does not keep :9882 off the LAN.
          bindAddress = "127.0.0.1";
        };

        grafana = {
          enable = true;
          baseDir = "/data/apps/grafana";
          openFirewall = true;
          # The PocketID client's redirect URI must match this exactly.
          rootUrl = "https://grafana.h.3679.space";
          dashboardsPath = ./dashboards;
          oidc = {
            enable = true;
            issuerUrl = "https://auth.3679.space";
            providerName = "PocketID";
            adminGroup = "admin";
          };
        };

        sure = {
          enable = true;
          baseDir = "/data/apps/sure";
          appUrl = "https://sure.3679.space";
          oidc = {
            enable = true;
            issuer = "https://auth.3679.space";
          };
          anthropic = {
            enable = true;
            model = "claude-sonnet-5-5";
          };
          onboardingState = "closed";
          localLogin.enabled = false;
          dbEncryption = {
            enable = true;
            keyFile = ./secrets/sure-db-zfs-key;
          };
          storageEncryption = {
            enable = true;
            keyFile = ./secrets/sure-storage-zfs-key;
          };
        };

        newt = {
          enable = true;
          pangolinEndpoint = "https://pangolin.3679.space";
          dns = "192.168.0.2";
          networks = [
            "calibre-web-auto"
            "forgejo"
            "immich"
            "job-ops"
            "kept"
            "kitchenowl"
            "linkding"
            "miniflux"
            "navidrome"
            "paperless"
            "seerr"
            "sftpgo"
            "sure"
            "vikunja"
          ];
          # The filtered proxy socket, never the real one — direct access is
          # root-equivalent, and a compromise of newt (or of the Pangolin
          # control plane on janus that it trusts) would reach root on atlas.
          dockerSocket = "unix:///var/run/docker.sock";
          hostSocket = config.modules.services.docker-socket-proxy.socketPath;
        };
      };
  };

  # Read-only container visibility for newt's target picker: list containers
  # and watch start/stop, nothing else.
  modules.services.docker-socket-proxy = {
    enable = true;
    allowedApiSections = ["containers" "events"];
  };

  # Ordering only — the bind-mount source must exist when podman-newt starts
  # (podman errors on a missing volume source rather than creating it).
  # Deliberately no Requires=: the picker is optional, the tunnel is not, and
  # if the proxy is down newt's Restart=always retries cover the gap.
  systemd.services."podman-newt".after = ["docker-socket-proxy.service"];
}
