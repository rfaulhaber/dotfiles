{
  config,
  lib,
  pkgs,
  ...
}:
with lib;
let
  cfg = config.modules.linux.oci.services.pocket-id;
  ociLib = config.modules.linux.oci.lib;
  imageLib = import ./lib.nix {inherit lib;};
in {
  options.modules.linux.oci.services.pocket-id = {
    enable = mkEnableOption "Pocket-ID OIDC provider";

    appUrl = mkOption {
      description = "Public URL for Pocket-ID.";
      type = types.str;
      example = "https://auth.3679.space";
    };

    bindAddress = mkOption {
      description = "IP address to bind the published port to.";
      type = types.str;
      example = "66.63.168.244";
    };

    port = mkOption {
      description = "Host port for Pocket-ID.";
      type = types.port;
      default = 1411;
    };

    baseDir = mkOption {
      description = "Directory for Pocket-ID persistent data.";
      type = types.str;
      example = "/data/apps/pocket-id";
    };

    cacheDir = mkOption {
      description = ''
        Directory for regenerable files (GeoLite database, default profile
        pictures, the one-shot v2 upgrade tool). Needs no backup, but must be
        on a filesystem that allows executing programs.
      '';
      type = types.str;
      default = "/var/cache/pocket-id";
    };

    networks = mkOption {
      description = "Networks this container should join.";
      type = types.listOf types.str;
      default = ["pocket-id"];
    };

    image = imageLib.mkImageOptions {
      repository = "ghcr.io/pocket-id/pocket-id";
      version = "latest";
    };

    user = {
      uid = mkOption {
        type = types.int;
        default = 1000;
      };
      gid = mkOption {
        type = types.int;
        default = 1000;
      };
    };
  };

  config = mkIf cfg.enable {
    modules.linux.oci.networks = listToAttrs (
      map (n: nameValuePair n {enable = true;}) cfg.networks
    );

    systemd.tmpfiles.rules = [
      "d ${cfg.cacheDir} 0700 ${toString cfg.user.uid} ${toString cfg.user.gid} -"
    ];

    sops.secrets."pocket-id/encryption-key" = {};

    sops.templates."pocket-id-env".content = ''
      ENCRYPTION_KEY=${config.sops.placeholder."pocket-id/encryption-key"}
    '';

    virtualisation.oci-containers.containers."pocket-id" = {
      image = imageLib.renderImage cfg.image;
      # The image has no privilege-dropping entrypoint (PUID/PGID are not
      # read) and defaults to 65532, so run directly as baseDir's owner.
      user = "${toString cfg.user.uid}:${toString cfg.user.gid}";
      environment = {
        "APP_URL" = cfg.appUrl;
        "TRUST_PROXY" = "true";
      };
      environmentFiles = [
        config.sops.templates."pocket-id-env".path
      ];
      ports = [
        "${cfg.bindAddress}:${toString cfg.port}:1411"
      ];
      volumes = [
        "${cfg.baseDir}:/app/data:rw"
        "${cfg.cacheDir}:/app/cache:rw"
      ];
      extraOptions =
        ["--network-alias=pocket-id"]
        ++ (map (n: "--network=${ociLib.networkName n}") cfg.networks)
        ++ imageLib.mkImageLabels {
          module = "pocket-id";
          inherit (cfg) image;
        };
      log-driver = "journald";
    };

    systemd.services."podman-pocket-id" = mkMerge [
      (ociLib.mkServiceConfig {
        inherit (cfg) networks;
        sopsTemplates = ["pocket-id-env"];
      })
      {
        serviceConfig.ExecStartPre = [
          "${pkgs.writeShellScript "pocket-id-dir-init" ''
            mkdir -p ${cfg.baseDir}
          ''}"
        ];
      }
    ];
  };
}
