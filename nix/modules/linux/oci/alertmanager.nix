{
  config,
  lib,
  pkgs,
  ...
}:
with lib; let
  cfg = config.modules.linux.oci.services.alertmanager;
  ociLib = config.modules.linux.oci.lib;
  imageLib = import ./lib.nix {inherit lib;};
in {
  options.modules.linux.oci.services.alertmanager = {
    enable = mkEnableOption "Prometheus Alertmanager";

    image = imageLib.mkImageOptions {
      repository = "docker.io/prom/alertmanager";
      version = "v0.35.1";
    };

    baseDir = mkOption {
      description = "State directory for silences and the notification log, mounted at /alertmanager.";
      type = types.str;
      example = "/data/apps/alertmanager";
    };

    bindAddress = mkOption {
      description = ''
        Address the UI/API port is published on. Prometheus reaches
        Alertmanager by alias over the shared network, so the publish is
        only for a human; podman's DNAT bypasses the host firewall, so
        anything other than loopback is reachable from the LAN.
      '';
      type = types.str;
      default = "127.0.0.1";
    };

    port = mkOption {
      description = "Host port for the Alertmanager UI / API.";
      type = types.port;
      default = 9093;
    };

    externalUrl = mkOption {
      description = "URL Alertmanager links back to in notifications (--web.external-url).";
      type = types.nullOr types.str;
      default = null;
    };

    networks = mkOption {
      description = "Networks to join; must include the one Prometheus is on.";
      type = types.listOf types.str;
      default = ["observability"];
    };

    settings = mkOption {
      description = ''
        The alertmanager.yml document (route, receivers, inhibit_rules,
        global). Rendered through a sops template, so secrets declared in
        `secrets` can be embedded with config.sops.placeholder.
      '';
      type = types.attrs;
    };

    secrets = mkOption {
      description = ''
        sops secret names this module declares for use as placeholders in
        `settings`, e.g. "alertmanager/smtp-password".
      '';
      type = types.listOf types.str;
      default = [];
    };

    user = {
      uid = mkOption {
        description = "UID inside the container. Default 65534 (nobody) matches the upstream image.";
        type = types.int;
        default = 65534;
      };
      gid = mkOption {
        description = "GID inside the container.";
        type = types.int;
        default = 65534;
      };
    };

    configProperties = mkOption {
      description = "ZFS properties applied to baseDir. Only small snapshot files live here.";
      type = types.attrsOf types.str;
      default = {recordsize = "16K";};
    };
  };

  config = mkIf cfg.enable {
    modules.linux.oci._managedPaths.${cfg.baseDir}.properties = cfg.configProperties;

    modules.linux.oci.networks = listToAttrs (
      map (n: nameValuePair n {enable = true;}) cfg.networks
    );

    sops.secrets = genAttrs cfg.secrets (_: {});

    # Owned by the container user rather than world-readable: unlike the
    # Prometheus config, this one carries credentials.
    sops.templates."alertmanager-config" = {
      content = builtins.toJSON cfg.settings;
      inherit (cfg.user) uid gid;
      mode = "0400";
    };

    virtualisation.oci-containers.containers.alertmanager = {
      image = imageLib.renderImage cfg.image;
      volumes = [
        "${cfg.baseDir}:/alertmanager"
        "${config.sops.templates."alertmanager-config".path}:/etc/alertmanager/alertmanager.yml:ro"
      ];
      cmd =
        [
          "--config.file=/etc/alertmanager/alertmanager.yml"
          "--storage.path=/alertmanager"
          # Single instance: no HA gossip listener on :9094.
          "--cluster.listen-address="
        ]
        ++ optional (cfg.externalUrl != null) "--web.external-url=${cfg.externalUrl}";
      ports = ["${cfg.bindAddress}:${toString cfg.port}:9093"];
      extraOptions =
        [
          "--network-alias=alertmanager"
          "--user=${toString cfg.user.uid}:${toString cfg.user.gid}"
        ]
        ++ (map (n: "--network=${ociLib.networkName n}") cfg.networks)
        ++ imageLib.mkImageLabels {
          module = "alertmanager";
          inherit (cfg) image;
        };
      log-driver = "journald";
    };

    systemd.services."podman-alertmanager" = mkMerge [
      (ociLib.mkServiceConfig {
        inherit (cfg) networks;
        sopsTemplates = ["alertmanager-config"];
      })
      {
        serviceConfig.ExecStartPre = [
          "+${pkgs.coreutils}/bin/install -d -o ${toString cfg.user.uid} -g ${toString cfg.user.gid} -m 0750 ${cfg.baseDir}"
        ];
      }
    ];
  };
}
