{
  config,
  lib,
  pkgs,
  ...
}:
with lib;
let
  cfg = config.modules.linux.oci.services.bookorbit;
  ociLib = config.modules.linux.oci.lib;
  imageLib = import ./lib.nix {inherit lib;};
  networkName = "bookorbit";
  dbNetworkName = "${networkName}_db";
in {
  options.modules.linux.oci.services.bookorbit = {
    enable = mkEnableOption "BookOrbit e-book library and reader";

    image = imageLib.mkImageOptions {
      repository = "ghcr.io/bookorbit/bookorbit";
      version = "3.14.0";
    };

    baseDir = mkOption {
      description = ''
        Parent directory for BookOrbit state. Two children are bind-mounted:
        <baseDir>/data → /data (covers, uploads, the Book Dock) and
        <baseDir>/db → /var/lib/postgresql/data.
      '';
      type = types.str;
      example = "/data/apps/bookorbit";
    };

    calibreLibraryDir = mkOption {
      description = ''
        Host directory of a Calibre library, mounted read-only at /books.
        BookOrbit scans the book files and the metadata.opf Calibre keeps
        beside them; it never reads metadata.db. Add /books as a library in
        the UI with "Read-only library" on and metadata.opf first among the
        metadata sources.
      '';
      type = types.str;
      example = "/data/books";
    };

    url = mkOption {
      description = ''
        URL the browser uses to reach BookOrbit, without a trailing slash.
        OIDC logins return to <url>/oauth2-callback.
      '';
      type = types.str;
      example = "https://bookorbit.example.com";
    };

    port = mkOption {
      description = "Host port for the web interface.";
      type = types.port;
      default = 7352;
    };

    user = {
      uid = mkOption {
        description = "UID to run the container as. It must be able to read calibreLibraryDir.";
        type = types.int;
        default = 1000;
      };
      gid = mkOption {
        description = "GID to run the container as.";
        type = types.int;
        default = 100;
      };
    };

    timezone = mkOption {
      description = "Timezone for the container.";
      type = types.str;
      default = "America/New_York";
    };

    dependsOn = mkOption {
      description = "Other oci-containers this service depends on (in addition to bookorbit_db).";
      type = types.listOf types.str;
      default = [];
    };

    extraEnv = mkOption {
      description = "Additional environment variables for the BookOrbit container.";
      type = types.attrsOf types.str;
      default = {};
    };

    postgres = {
      # BookOrbit needs the pgvector extension, which the stock image lacks.
      image = imageLib.mkImageOptions {
        repository = "pgvector/pgvector";
        version = "1.0.0-pg18-trixie";
      };

      user = mkOption {
        description = "PostgreSQL username. Must stay a superuser: BookOrbit creates its extensions at startup.";
        type = types.str;
        default = "bookorbit";
      };

      database = mkOption {
        description = "PostgreSQL database name.";
        type = types.str;
        default = "bookorbit";
      };
    };

    dataProperties = mkOption {
      description = "ZFS properties applied to the data dataset.";
      type = types.attrsOf types.str;
      default = {};
    };

    dbProperties = mkOption {
      description = "ZFS properties applied to the db dataset. Defaults tuned for postgres.";
      type = types.attrsOf types.str;
      default = {recordsize = "8K";};
    };
  };

  config = mkIf cfg.enable {
    modules.linux.oci._managedPaths = {
      # Parent dataset has no mountpoint — only its children are mounted.
      "${cfg.baseDir}".properties.mountpoint = "none";
      "${cfg.baseDir}/data" = {
        properties = cfg.dataProperties;
        # Converted copies of library books, and uploads in progress.
        backupExclude = [
          ".kepub-cache"
          ".delivery-cache"
          "book-dock-covers"
          "tmp"
          "upload-sessions"
        ];
      };
      "${cfg.baseDir}/db" = {
        properties = cfg.dbProperties;
        # Dumped instead; see modules.services.backup.postgres below.
        backup = false;
      };
    };

    modules.services.backup.postgres.bookorbit = {
      container = "bookorbit_db";
      inherit (cfg.postgres) user database;
    };

    # Postgres sits on the second network, without internet access.
    modules.linux.oci.networks = {
      ${networkName}.enable = true;
      ${dbNetworkName} = {
        enable = true;
        internal = true;
      };
    };

    sops.secrets = {
      "bookorbit/db-password" = {};
      "bookorbit/jwt-secret" = {};
      "bookorbit/setup-token" = {};
      "bookorbit/email-encryption-key" = {};
    };

    sops.templates = {
      "bookorbit-db-env".content = ''
        POSTGRES_PASSWORD=${config.sops.placeholder."bookorbit/db-password"}
      '';
      # BOOK_REQUEST_ENCRYPTION_KEY is left out on purpose. Without it
      # BookOrbit refuses to save indexer and download-client credentials,
      # and this container must not fetch books outside the VPN.
      "bookorbit-env".content = ''
        JWT_SECRET=${config.sops.placeholder."bookorbit/jwt-secret"}
        SETUP_BOOTSTRAP_TOKEN=${config.sops.placeholder."bookorbit/setup-token"}
        EMAIL_ENCRYPTION_KEY=${config.sops.placeholder."bookorbit/email-encryption-key"}
      '';
    };

    virtualisation.oci-containers.containers = {
      "bookorbit_db" = {
        image = imageLib.renderImage cfg.postgres.image;
        environment = {
          "POSTGRES_USER" = cfg.postgres.user;
          "POSTGRES_DB" = cfg.postgres.database;
          # The 18 images refuse a mount at /var/lib/postgresql/data unless
          # PGDATA points inside it.
          "PGDATA" = "/var/lib/postgresql/data/pgdata";
        };
        environmentFiles = [config.sops.templates."bookorbit-db-env".path];
        volumes = ["${cfg.baseDir}/db:/var/lib/postgresql/data"];
        extraOptions =
          [
            "--network-alias=bookorbit_db"
            "--network=${ociLib.networkName dbNetworkName}"
          ]
          ++ imageLib.mkImageLabels {
            module = "bookorbit.postgres";
            image = cfg.postgres.image;
          };
        log-driver = "journald";
      };

      "bookorbit" = {
        image = imageLib.renderImage cfg.image;
        dependsOn = ["bookorbit_db"] ++ cfg.dependsOn;
        environment =
          {
            "TZ" = cfg.timezone;
            "HOME" = "/tmp";
            "APP_URL" = cfg.url;
            "CLIENT_URL" = cfg.url;
            "POSTGRES_HOST" = "bookorbit_db";
            "POSTGRES_USER" = cfg.postgres.user;
            "POSTGRES_DB" = cfg.postgres.database;
            "LIBRARY_BROWSE_ROOT" = "/books";
            # The Calibre-Web importer only opens copies of app.db and
            # metadata.db placed under this directory.
            "MIGRATION_IMPORT_ROOT" = "/data/migration-import";
          }
          // cfg.extraEnv;
        environmentFiles = [
          config.sops.templates."bookorbit-db-env".path
          config.sops.templates."bookorbit-env".path
        ];
        volumes = [
          "${cfg.baseDir}/data:/data"
          "${cfg.calibreLibraryDir}:/books:ro"
        ];
        ports = ["${toString cfg.port}:3000"];
        extraOptions =
          [
            "--network-alias=bookorbit"
            "--network=${ociLib.networkName networkName}"
            "--network=${ociLib.networkName dbNetworkName}"
            # Started unprivileged, the entrypoint skips its chown and su-exec
            # and needs no capabilities.
            "--user=${toString cfg.user.uid}:${toString cfg.user.gid}"
            "--cap-drop=all"
            "--security-opt=no-new-privileges:true"
            "--read-only"
            # Uploads and comic extraction are staged here, in memory.
            "--tmpfs=/tmp:rw,size=4g,mode=1777"
          ]
          ++ imageLib.mkImageLabels {
            module = "bookorbit";
            inherit (cfg) image;
          };
        log-driver = "journald";
      };
    };

    systemd.services = {
      "podman-bookorbit_db" = ociLib.mkServiceConfig {
        networks = [dbNetworkName];
        sopsTemplates = ["bookorbit-db-env"];
      };

      "podman-bookorbit" = mkMerge [
        (ociLib.mkServiceConfig {
          networks = [networkName dbNetworkName];
          sopsTemplates = ["bookorbit-db-env" "bookorbit-env"];
        })
        {
          # A new dataset is root-owned, and the unprivileged entrypoint
          # can't fix that itself.
          serviceConfig.ExecStartPre = [
            "+${pkgs.coreutils}/bin/install -d -o ${toString cfg.user.uid} -g ${toString cfg.user.gid} -m 0755 ${cfg.baseDir}/data"
          ];
        }
      ];
    };
  };
}
