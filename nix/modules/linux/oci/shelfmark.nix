{
  config,
  lib,
  ...
}:
with lib;
let
  cfg = config.modules.linux.oci.services.shelfmark;
  ociLib = config.modules.linux.oci.lib;
  imageLib = import ./lib.nix {inherit lib;};
in {
  options.modules.linux.oci.services.shelfmark = {
    enable = mkEnableOption "Shelfmark book and audiobook downloader";

    image = imageLib.mkImageOptions {
      repository = "ghcr.io/calibrain/shelfmark";
      version = "latest";
    };

    baseDir = mkOption {
      description = ''
        Base directory for shelfmark state (mounted at /config): the settings
        JSON files, the users SQLite database and the cover cache. Settings
        supplied through the environment are copied into these files in
        plaintext on every start.
      '';
      type = types.str;
      example = "/data/apps/shelfmark";
    };

    ingestDir = mkOption {
      description = ''
        Host directory finished downloads are delivered to (mounted at
        /books). Point it at a library's drop folder, such as calibre's
        auto-add folder, to have downloads imported. Calibre only scans the
        top level of that folder, so keep the default "rename" file
        organization rather than "organize", which writes into
        per-author subfolders.
      '';
      type = types.str;
      example = "/data/import/calibre";
    };

    calibreLibraryDir = mkOption {
      description = ''
        Host directory of a calibre library, mounted read-only at
        /calibre-library to mark search results already in it. The folder is
        mounted rather than metadata.db alone so SQLite sees the -wal/-shm
        sidecars of a library that is being written to.
      '';
      type = types.nullOr types.str;
      default = null;
      example = "/data/books";
    };

    webPort = mkOption {
      description = "Host port for the web UI (forwarded onto gluetun when useGluetun = true).";
      type = types.port;
      default = 8084;
    };

    authMethod = mkOption {
      description = ''
        AUTH_METHOD. Set from the environment, which locks it against changes
        in the UI. "builtin" never falls back to open access when no local
        admin exists, so a fresh install has no one who can sign in: start it
        once with "none", create the admin under Settings > Users, then
        switch back.
      '';
      type = types.enum ["none" "builtin"];
      default = "builtin";
    };

    user = {
      uid = mkOption {
        description = "UID the app drops to (PUID); owns delivered files.";
        type = types.int;
        default = 1000;
      };
      gid = mkOption {
        description = "GID the app drops to (PGID); owns delivered files.";
        type = types.int;
        default = 100;
      };
    };

    timezone = mkOption {
      description = "Timezone for the container.";
      type = types.str;
      default = "America/New_York";
    };

    useGluetun = mkOption {
      description = ''
        Route all traffic through the gluetun VPN container by joining its
        network namespace. Disables this container's own port mappings;
        gluetun publishes the web port to the host instead. Recommended:
        shadow-library mirrors and the bundled Chromium Cloudflare bypass
        otherwise reach out from the host's own address.
      '';
      type = types.bool;
      default = false;
    };

    gluetunContainer = mkOption {
      description = "Name of the gluetun container to share netns with.";
      type = types.str;
      default = "gluetun";
    };

    networks = mkOption {
      description = "Networks to join (only used when useGluetun = false).";
      type = types.listOf types.str;
      default = ["shelfmark"];
    };

    dependsOn = mkOption {
      description = "Other oci-containers this service depends on.";
      type = types.listOf types.str;
      default = [];
    };

    extraVolumes = mkOption {
      description = ''
        Additional bind mounts in podman's host:container[:options] form.
        Shelfmark reads a download client's completed files at the path the
        client reports, so mount its download directory at the same
        container path the client itself uses.
      '';
      type = types.listOf types.str;
      default = [];
      example = ["/data/transmission:/downloads:ro"];
    };

    prowlarr = {
      url = mkOption {
        description = ''
          Prowlarr base URL. Setting it enables Prowlarr as a release source;
          searches use the fixed newznab categories 7000 (books) and 3030
          (audiobooks).
        '';
        type = types.nullOr types.str;
        default = null;
        example = "http://localhost:9696";
      };
      apiKeySecret = mkOption {
        description = "Sops secret holding the Prowlarr API key.";
        type = types.str;
        default = "prowlarr/api-key";
      };
    };

    transmission = {
      url = mkOption {
        description = ''
          Transmission RPC base URL. Setting it makes Transmission the torrent
          client for Prowlarr grabs. Shelfmark opens completed files at the
          path Transmission reports, so its download directory must be
          mounted (see extraVolumes) and, if mounted at a different path,
          mapped under Settings > Advanced > Remote Path Mappings, which
          cannot be set from the environment.
        '';
        type = types.nullOr types.str;
        default = null;
        example = "http://localhost:9091";
      };
      usernameSecret = mkOption {
        description = "Sops secret holding the Transmission RPC username.";
        type = types.str;
        default = "transmission/username";
      };
      passwordSecret = mkOption {
        description = "Sops secret holding the Transmission RPC password.";
        type = types.str;
        default = "transmission/password";
      };
    };

    nzbget = {
      url = mkOption {
        description = ''
          NZBGet base URL. Setting it makes NZBGet the Usenet client for
          Prowlarr grabs; the same path caveat as transmission.url applies.
          Jobs are filed under the "Books" category.
        '';
        type = types.nullOr types.str;
        default = null;
        example = "http://localhost:6789";
      };
      passwordSecret = mkOption {
        description = "Sops secret holding the NZBGet control password (the username stays nzbget).";
        type = types.str;
        default = "nzbget/password";
      };
    };

    slskd = {
      url = mkOption {
        description = ''
          slskd base URL. Setting it enables Soulseek as a release source.
          Each download lands in its own folder under slskd's downloads
          directory, which needs slskd 0.26 or newer.
        '';
        type = types.nullOr types.str;
        default = null;
        example = "http://localhost:5030";
      };
      apiKeySecret = mkOption {
        description = ''
          Sops secret holding a readwrite API key that slskd accepts; register
          the same secret in slskd's apiKeys.
        '';
        type = types.str;
        default = "slskd/shelfmark-api-key";
      };
      downloadPath = mkOption {
        description = ''
          Container path where slskd's downloads directory is mounted (see
          extraVolumes). Null uses the path slskd reports, which only works
          when both containers mount it at the same path.
        '';
        type = types.nullOr types.str;
        default = null;
        example = "/downloads/slskd";
      };
    };

    externalBypasserUrl = mkOption {
      description = ''
        FlareSolverr-compatible endpoint used for Cloudflare challenges in
        place of the bundled Chromium. Clearance cookies are bound to the
        solver's exit address, so it must egress where shelfmark does.
      '';
      type = types.nullOr types.str;
      default = null;
      example = "http://localhost:8191";
    };

    extraEnv = mkOption {
      description = "Additional environment variables (any setting key from the upstream env reference).";
      type = types.attrsOf types.str;
      default = {};
    };

    configProperties = mkOption {
      description = "ZFS properties applied to the baseDir dataset. Defaults tuned for SQLite.";
      type = types.attrsOf types.str;
      default = {recordsize = "64K";};
    };
  };

  config = mkIf cfg.enable (let
    portMappings = ["${toString cfg.webPort}:8084"];
    ph = config.sops.placeholder;
    useProwlarr = cfg.prowlarr.url != null;
    useTransmission = cfg.transmission.url != null;
    useNzbget = cfg.nzbget.url != null;
    useSlskd = cfg.slskd.url != null;

    # Shelfmark has no *_FILE variants, so secrets arrive as plain
    # environment through a rendered env file.
    secretEnv =
      optionalAttrs useProwlarr {
        PROWLARR_API_KEY = cfg.prowlarr.apiKeySecret;
      }
      // optionalAttrs useTransmission {
        TRANSMISSION_USERNAME = cfg.transmission.usernameSecret;
        TRANSMISSION_PASSWORD = cfg.transmission.passwordSecret;
      }
      // optionalAttrs useNzbget {
        NZBGET_PASSWORD = cfg.nzbget.passwordSecret;
      }
      // optionalAttrs useSlskd {
        SLSKD_API_KEY = cfg.slskd.apiKeySecret;
      };
    hasSecrets = secretEnv != {};

    # An empty value still counts as set and locks the field in the UI,
    # so only configured integrations contribute variables.
    integrationEnv =
      optionalAttrs useProwlarr {
        PROWLARR_ENABLED = "true";
        PROWLARR_URL = cfg.prowlarr.url;
      }
      // optionalAttrs useTransmission {
        PROWLARR_TORRENT_CLIENT = "transmission";
        TRANSMISSION_URL = cfg.transmission.url;
      }
      // optionalAttrs useNzbget {
        PROWLARR_USENET_CLIENT = "nzbget";
        NZBGET_URL = cfg.nzbget.url;
      }
      // optionalAttrs useSlskd (
        {
          SLSKD_ENABLED = "true";
          SLSKD_URL = cfg.slskd.url;
        }
        // optionalAttrs (cfg.slskd.downloadPath != null) {
          SLSKD_DOWNLOAD_PATH = cfg.slskd.downloadPath;
        }
      )
      // optionalAttrs (cfg.externalBypasserUrl != null) {
        USING_EXTERNAL_BYPASSER = "true";
        EXT_BYPASSER_URL = cfg.externalBypasserUrl;
      };

    arr = ociLib.mkArrService {
      name = "shelfmark";
      image = imageLib.renderImage cfg.image;
      extraOptions = imageLib.mkImageLabels {
        module = "shelfmark";
        inherit (cfg) image;
      };
      inherit (cfg) baseDir configProperties;
      mediaMounts =
        ["${cfg.ingestDir}:/books:rw"]
        ++ optional (cfg.calibreLibraryDir != null) "${cfg.calibreLibraryDir}:/calibre-library:ro"
        ++ cfg.extraVolumes;
      inherit (cfg) useGluetun gluetunContainer networks user timezone dependsOn;
      extraEnv =
        {AUTH_METHOD = cfg.authMethod;}
        // optionalAttrs (cfg.calibreLibraryDir != null) {
          LIBRARY_CHECK_CALIBRE_ENABLED = "true";
        }
        // integrationEnv
        // cfg.extraEnv;
      environmentFiles = optional hasSecrets config.sops.templates."shelfmark-env".path;
      sopsTemplates = optional hasSecrets "shelfmark-env";
      ports = portMappings;
      gluetunPorts = portMappings;
    };
  in {
    sops = mkIf hasSecrets {
      secrets = genAttrs (attrValues secretEnv) (_: {});
      templates."shelfmark-env".content = concatStrings (
        mapAttrsToList (var: secret: "${var}=${ph.${secret}}\n") secretEnv
      );
    };

    virtualisation.oci-containers.containers.shelfmark = arr.container;
    systemd.services."podman-shelfmark" = arr.serviceConfig;
    modules.linux.oci._managedPaths = arr.managedPaths;
    modules.linux.oci._gluetunPorts = arr.gluetunPorts;
    modules.linux.oci.networks = arr.networks;
  });
}
