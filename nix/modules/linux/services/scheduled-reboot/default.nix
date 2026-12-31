# Reboots a server in its slot when a reboot is due and nothing is running that
# it would interrupt, and publishes through node_exporter whether one is due.
# The decisions are made by bin/scheduled-reboot.nu.
{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (lib) mkIf mkOption mkEnableOption types optional literalExpression;
  cfg = config.modules.services.scheduled-reboot;
  agent = config.modules.services.observability-agent;

  # The script writes here and takes no setting for it.
  metricsDir = "/var/lib/scheduled-reboot/metrics";

  # A host with none of these has no work of its own worth watching for.
  reportTasks = cfg.checks.ciJobs || cfg.checks.nixBuilds || cfg.checks.backup || cfg.checks.scrub;

  configFile = pkgs.writeText "scheduled-reboot.json" (builtins.toJSON {
    manual = cfg.schedule == null;
    max_uptime_days = cfg.maxUptimeDays;
    peer_dns = cfg.checks.peerDns;
    open_files_under = cfg.checks.openFilesUnder;
    ci_jobs = cfg.checks.ciJobs;
    nix_builds = cfg.checks.nixBuilds;
    inherit (cfg.checks) backup scrub wolf;
  });

  tools =
    [pkgs.coreutils pkgs.findutils pkgs.procps pkgs.dig pkgs.curl config.systemd.package]
    ++ optional config.boot.zfs.enabled config.boot.zfs.package;

  scheduled-reboot = lib.my.writeNushellScriptBin pkgs "scheduled-reboot" (
    # The script resolves its tools from PATH and takes its settings from the
    # environment, so it runs and debugs unchanged from bin/. The packaged copy
    # has to work from a bare `sudo` as well as from its units.
    ''
      $env.PATH = ($env.PATH | prepend ("${lib.makeBinPath tools}" | split row ":"))
      $env.SCHEDULED_REBOOT_CONFIG = ($env.SCHEDULED_REBOOT_CONFIG? | default "${configFile}")
    ''
    + builtins.readFile "${config.dotfiles.binDir}/scheduled-reboot.nu"
  );
in {
  options.modules.services.scheduled-reboot = {
    enable = mkEnableOption "reporting when a reboot is due, and rebooting on a schedule";

    schedule = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "Tue *-*-* 06:30:00";
      description = ''
        systemd OnCalendar expression for the reboot slot. Null leaves the host
        to be rebooted by hand: it only reports that a reboot is due.
      '';
    };

    maxUptimeDays = mkOption {
      type = types.ints.positive;
      default = 30;
      description = "Uptime in days after which a reboot is due even without a new kernel.";
    };

    checks = {
      peerDns = mkOption {
        type = types.nullOr types.str;
        default = null;
        description = "Address of the other DNS server, which must be answering before this one reboots.";
      };

      openFilesUnder = mkOption {
        type = types.listOf types.str;
        default = [];
        example = ["/mnt/media/movies"];
        description = "Mounts that must have no file open on them.";
      };

      ciJobs = mkOption {
        type = types.bool;
        default = config.modules.services.github-runner.enable;
        defaultText = literalExpression "config.modules.services.github-runner.enable";
        description = "Wait for CI jobs to finish.";
      };

      nixBuilds = mkOption {
        type = types.bool;
        default = config.modules.services.github-runner.enable || config.modules.services.remote-builder.server.enable;
        defaultText = literalExpression "config.modules.services.github-runner.enable || config.modules.services.remote-builder.server.enable";
        description = "Wait for Nix builds to finish.";
      };

      backup = mkOption {
        type = types.bool;
        default = config.modules.services.backup.enable;
        defaultText = literalExpression "config.modules.services.backup.enable";
        description = "Wait for the offsite backup to finish.";
      };

      scrub = mkOption {
        type = types.bool;
        default = config.boot.zfs.enabled;
        defaultText = literalExpression "config.boot.zfs.enabled";
        description = "Wait for a ZFS scrub or resilver to finish.";
      };

      wolf = mkOption {
        type = types.bool;
        default = config.modules.linux.oci.services.wolf.enable;
        defaultText = literalExpression "config.modules.linux.oci.services.wolf.enable";
        description = "Wait for Wolf sessions and lobbies to close.";
      };
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = agent.enable && agent.prometheus.enable;
        message = "modules.services.scheduled-reboot: needs modules.services.observability-agent.prometheus to publish whether a reboot is due.";
      }
    ];

    environment.systemPackages = [scheduled-reboot];

    systemd.tmpfiles.rules = ["d ${metricsDir} 0755 root root -"];

    services.prometheus.exporters.node.extraFlags = ["--collector.textfile.directory=${metricsDir}"];

    systemd.services = {
      scheduled-reboot-status = {
        description = "Record whether a reboot is due";
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${scheduled-reboot}/bin/scheduled-reboot status";
        };
      };

      # For the "Who's on" dashboard, which lists what a restart would interrupt.
      server-tasks = mkIf reportTasks {
        description = "Record which of the host's own tasks are running";
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${scheduled-reboot}/bin/scheduled-reboot tasks";
          # Keeps systemd's two lines per run out of the journal, but not what
          # the script prints, which would otherwise be logged as info.
          LogLevelMax = "notice";
          SyslogLevel = "notice";
        };
      };

      scheduled-reboot = mkIf (cfg.schedule != null) {
        description = "Reboot if one is due and nothing is in the way";
        # A deploy must never be what runs this.
        restartIfChanged = false;
        serviceConfig = {
          Type = "oneshot";
          ExecStart = "${scheduled-reboot}/bin/scheduled-reboot run";
          TimeoutStartSec = "5min";
        };
      };
    };

    systemd.timers = {
      scheduled-reboot-status = {
        wantedBy = ["timers.target"];
        timerConfig = {
          OnBootSec = "1min";
          OnCalendar = "hourly";
        };
      };

      server-tasks = mkIf reportTasks {
        wantedBy = ["timers.target"];
        timerConfig = {
          OnBootSec = "1min";
          OnUnitActiveSec = "30s";
          AccuracySec = "1s";
        };
      };

      scheduled-reboot = mkIf (cfg.schedule != null) {
        wantedBy = ["timers.target"];
        timerConfig = {
          OnCalendar = cfg.schedule;
          # A slot missed while the host was off is not made up. That alone
          # doesn't keep the timer from firing just after boot, so the script
          # also refuses to reboot a host that has only just come up.
          Persistent = false;
        };
      };
    };
  };
}
