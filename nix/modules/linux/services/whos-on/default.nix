# Checks who is watching, listening or playing on the media servers, for the
# "Who's on" Grafana dashboard. The asking is done by bin/whos-on.nu. Counts go
# to Prometheus through node_exporter; names and titles go only into a JSON file
# that Grafana reads from here, because Prometheus would keep a record of them.
{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (lib) mkIf mkOption mkEnableOption types concatMapStrings filterAttrs mapAttrs;
  cfg = config.modules.services.whos-on;
  agent = config.modules.services.observability-agent;

  stateDir = "/var/lib/whos-on";

  configFile = pkgs.writeText "whos-on.json" (builtins.toJSON {
    state_dir = stateDir;
    services =
      mapAttrs (_: service:
        filterAttrs (_: value: value != null) {
          inherit (service) server url socket;
          token_file = service.tokenFile;
        })
      cfg.services;
  });

  whos-on = lib.my.writeNushellScriptBin pkgs "whos-on" (
    ''
      $env.PATH = ($env.PATH | prepend ("${lib.makeBinPath [pkgs.coreutils pkgs.curl]}" | split row ":"))
      $env.WHOS_ON_CONFIG = ($env.WHOS_ON_CONFIG? | default "${configFile}")
    ''
    + builtins.readFile "${config.dotfiles.binDir}/whos-on.nu"
  );
in {
  options.modules.services.whos-on = {
    enable = mkEnableOption "reporting who is using the media servers";

    port = mkOption {
      type = types.port;
      description = "Port that serves the list of names and titles.";
    };

    interface = mkOption {
      type = types.str;
      example = "lan0";
      description = "Interface the port is opened on.";
    };

    allowedSources = mkOption {
      type = types.listOf types.str;
      example = ["192.168.0.3"];
      description = ''
        IPv4 addresses that may read the list. It has no login and says who is
        watching what, so this should be Grafana's host alone.
      '';
    };

    services = mkOption {
      default = {};
      description = "The services to ask. Only jellyfin, plex, navidrome and wolf are understood.";
      type = types.attrsOf (types.submodule {
        options = {
          server = mkOption {
            type = types.str;
            default = config.networking.hostName;
            defaultText = lib.literalExpression "config.networking.hostName";
            description = "Host the service runs on, as the dashboard names it.";
          };

          url = mkOption {
            type = types.str;
            default = "http://localhost";
            description = "Base URL of the service, without a trailing slash.";
          };

          socket = mkOption {
            type = types.nullOr types.str;
            default = null;
            description = "Unix socket to reach the URL through. Wolf only.";
          };

          tokenFile = mkOption {
            type = types.nullOr types.str;
            default = null;
            description = "File holding a Jellyfin API key, a Plex token or a Navidrome API key.";
          };
        };
      });
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = agent.enable && agent.prometheus.enable;
        message = "modules.services.whos-on: needs modules.services.observability-agent.prometheus to publish the counts.";
      }
      {
        # The script skips a service it doesn't know, which would drop it from
        # the dashboard without a word.
        assertion = lib.all (name: lib.elem name ["jellyfin" "plex" "navidrome" "wolf"]) (lib.attrNames cfg.services);
        message = "modules.services.whos-on: services may only be jellyfin, plex, navidrome and wolf.";
      }
      {
        assertion = lib.all lib.id (lib.mapAttrsToList (name: service:
            if name == "wolf"
            then service.socket != null
            else service.tokenFile != null)
          cfg.services);
        message = "modules.services.whos-on: wolf needs a socket, and every other service a tokenFile.";
      }
    ];

    environment.systemPackages = [whos-on];

    # node_exporter reads from a directory that has to exist before the first
    # check.
    systemd.tmpfiles.rules = [
      "d ${stateDir} 0755 root root -"
      "d ${stateDir}/metrics 0755 root root -"
      "d ${stateDir}/public 0755 root root -"
    ];

    services.prometheus.exporters.node.extraFlags = ["--collector.textfile.directory=${stateDir}/metrics"];

    systemd.services = {
      whos-on = {
        description = "Check who is using the media servers";
        after = ["network-online.target"];
        wants = ["network-online.target"];
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${whos-on}/bin/whos-on publish";
          TimeoutStartSec = "60s";
          # Keeps systemd's two lines per run out of the journal, but not what
          # the script prints, which would otherwise be logged as info.
          LogLevelMax = "notice";
          SyslogLevel = "notice";
          # Root owns Wolf's socket and the credentials, so it needs none of
          # its other powers.
          CapabilityBoundingSet = "";
          NoNewPrivileges = true;
          ProtectSystem = "strict";
          ReadWritePaths = [stateDir];
          ProtectHome = true;
          PrivateDevices = true;
          RestrictAddressFamilies = ["AF_UNIX" "AF_INET" "AF_INET6"];
        };
      };

      whos-on-serve = {
        description = "Serve who is using the media servers to Grafana";
        wantedBy = ["multi-user.target"];
        serviceConfig = {
          ExecStart = lib.concatStringsSep " " [
            "${pkgs.static-web-server}/bin/static-web-server"
            "--host 0.0.0.0"
            "--port ${toString cfg.port}"
            "--root ${stateDir}/public"
            # Grafana has to get the current list, not one it already holds.
            "--cache-control-headers false"
          ];
          Restart = "always";
          DynamicUser = true;
          CapabilityBoundingSet = "";
          NoNewPrivileges = true;
          ProtectSystem = "strict";
          ProtectHome = true;
          PrivateDevices = true;
          RestrictAddressFamilies = ["AF_INET"];
        };
      };
    };

    systemd.timers.whos-on = {
      wantedBy = ["timers.target"];
      timerConfig = {
        OnBootSec = "1min";
        OnUnitActiveSec = "30s";
        AccuracySec = "1s";
      };
    };

    networking.firewall.extraCommands =
      concatMapStrings (source: ''
        iptables -A nixos-fw -i ${cfg.interface} -p tcp -s ${source} --dport ${toString cfg.port} -j nixos-fw-accept
      '')
      cfg.allowedSources;
  };
}
