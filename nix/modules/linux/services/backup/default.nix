# Nightly offsite backup to one restic repository per host, over SFTP to a
# Hetzner Storage Box sub-account.
#
# Three units cooperate:
#   offsite-backup.service           orchestrator: runs each job in turn and
#                                    reports to healthchecks.io
#   restic-backups-offsite.service   the file job, then forget --prune
#   backup-stage.service             snapshots and mounts the staged datasets
#
# The credentials are fixed sops keys in the host's secrets.yaml:
# backup/{repository,password,ssh-key,known-hosts,healthcheck-backup}.
{
  config,
  lib,
  pkgs,
  ...
}: let
  inherit (lib) mkIf mkOption mkEnableOption types optional optionals optionalString concatMapStringsSep concatStringsSep escapeShellArgs attrNames filterAttrs groupBy mapAttrsToList genAttrs unique head splitString;
  cfg = config.modules.services.backup;
  zfsDatasets = config.modules.services.zfs.datasets;

  secret = name: config.sops.secrets."backup/${name}".path;
  secretNames = ["repository" "password" "ssh-key" "known-hosts"] ++ optional cfg.healthcheck.enable "healthcheck-backup";

  stageRoot = "/run/backup/src";
  snapshotName = "offsite-backup";

  stagedDatasets = unique (attrNames (filterAttrs (_: ds: ds.backup == true) zfsDatasets) ++ cfg.datasets);
  undecidedDatasets = attrNames (filterAttrs (_: ds: ds.backup == null) zfsDatasets);

  # Identity a rebuilt host needs back before its first activation: the sops
  # identity decrypts every secret it holds, and the hubs pin its SSH host key.
  identityPaths =
    optional (config.modules.programs.sops.enable && config.modules.programs.sops.keyFile != null) config.modules.programs.sops.keyFile
    ++ optionals config.services.openssh.enable (lib.concatMap (k: [k.path "${k.path}.pub"]) config.services.openssh.hostKeys);

  # Run in order. The file job stays last: its prune takes the repository's
  # exclusive lock, which would fail any job running beside it.
  jobUnits = ["restic-backups-offsite.service"];

  stageScripts = let
    pools = groupBy (ds: head (splitString "/" ds)) stagedDatasets;
    teardown = pkgs.writeShellScript "backup-stage-teardown" ''
      set -u
      status=0
      for ds in ${escapeShellArgs stagedDatasets}; do
        dir=${stageRoot}/$ds
        if mountpoint -q "$dir"; then
          umount "$dir" || status=1
        fi
        if zfs list -H -t snapshot -o name "$ds@${snapshotName}" >/dev/null 2>&1; then
          zfs destroy "$ds@${snapshotName}" || status=1
        fi
      done
      exit "$status"
    '';
    setup = pkgs.writeShellScript "backup-stage-setup" ''
      set -euo pipefail
      # A crashed run can leave its snapshot behind, and `zfs snapshot` refuses
      # to overwrite one.
      ${teardown}
      install -d -m 0700 /run/backup ${stageRoot}
      # One command per pool: the snapshots in it are taken atomically, so the
      # datasets read back mutually consistent. Atomicity cannot span pools.
      ${concatStringsSep "\n" (mapAttrsToList (_: dss: "zfs snapshot ${escapeShellArgs (map (ds: "${ds}@${snapshotName}") dss)}") pools)}
      for ds in ${escapeShellArgs stagedDatasets}; do
        mkdir -p "${stageRoot}/$ds"
        mount -t zfs -o ro "$ds@${snapshotName}" "${stageRoot}/$ds"
      done
    '';
  in {inherit setup teardown;};

  orchestrate = pkgs.writeShellScript "offsite-backup" ''
    set -u
    ping() {
      ${optionalString cfg.healthcheck.enable ''
      # Only unit names ever leave the host, never journal text.
      curl -fsS -m 10 --retry 5 -o /dev/null --data-raw "''${2:-}" "$(cat ${secret "healthcheck-backup"})$1" \
        || echo "healthchecks.io ping '$1' failed" >&2
    ''}
      :
    }

    ping /start
    failed=()
    for unit in ${escapeShellArgs jobUnits}; do
      systemctl start "$unit" || failed+=("$unit")
    done

    if [ "''${#failed[@]}" -eq 0 ]; then
      ping ""
    else
      ping /fail "failed: ''${failed[*]}"
      echo "failed: ''${failed[*]}" >&2
      exit 1
    fi
  '';
in {
  options.modules.services.backup = {
    enable = mkEnableOption "nightly offsite restic backup";

    schedule = mkOption {
      type = types.str;
      default = "*-*-* 02:30:00";
      description = "systemd OnCalendar expression for the orchestrator.";
    };

    persistent = mkOption {
      type = types.bool;
      default = true;
      description = "Run a missed backup at the next boot, for hosts that are not always on.";
    };

    inhibitsSleep = mkOption {
      type = types.bool;
      default = false;
      description = "Block suspend while restic runs.";
    };

    uploadLimitKiB = mkOption {
      type = types.nullOr types.ints.positive;
      default = null;
      description = "restic --limit-upload, in KiB/s. Useful while seeding a large repository.";
    };

    retention = {
      daily = mkOption {
        type = types.ints.unsigned;
        default = 7;
      };
      weekly = mkOption {
        type = types.ints.unsigned;
        default = 5;
      };
      monthly = mkOption {
        type = types.ints.unsigned;
        default = 12;
      };
      yearly = mkOption {
        type = types.ints.unsigned;
        default = 3;
      };
    };

    datasets = mkOption {
      type = types.listOf types.str;
      default = [];
      example = ["zroot/enc/home/ryan"];
      description = ''
        ZFS datasets to stage from a snapshot, beyond those declared in
        `modules.services.zfs.datasets` with `backup = true`. For datasets
        created outside that option, such as by disko or by hand.
      '';
    };

    paths = mkOption {
      type = types.listOf types.str;
      default = [];
      description = "Paths read from the live filesystem, beyond the host's sops identity and SSH host keys.";
    };

    exclude = mkOption {
      type = types.listOf types.str;
      default = [];
      description = ''
        restic exclude patterns. Staged datasets appear under `stageRoot`, so an
        anchored pattern names the path there. Directories carrying a
        CACHEDIR.TAG are always excluded.
      '';
    };

    healthcheck.enable = mkOption {
      type = types.bool;
      default = true;
      description = "Ping the healthchecks.io check in backup/healthcheck-backup at start, success and failure.";
    };

    stageRoot = mkOption {
      type = types.str;
      default = stageRoot;
      readOnly = true;
      description = "Where staged datasets are mounted, for building anchored exclude patterns.";
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = undecidedDatasets == [];
        message = ''
          modules.services.backup: every dataset in modules.services.zfs.datasets
          needs `backup = true` or `backup = false`. Undecided:
          ${concatMapStringsSep "\n" (ds: "  - ${ds}") undecidedDatasets}
        '';
      }
      {
        assertion = stagedDatasets == [] || config.modules.services.zfs.enable;
        message = "modules.services.backup: staged datasets need modules.services.zfs.enable.";
      }
    ];

    sops.secrets = genAttrs (map (n: "backup/${n}") secretNames) (_: {});

    services.restic.backups.offsite = {
      repositoryFile = secret "repository";
      passwordFile = secret "password";
      initialize = true;
      paths = map (ds: "${stageRoot}/${ds}") stagedDatasets ++ identityPaths ++ cfg.paths;
      inherit (cfg) exclude inhibitsSleep;
      extraBackupArgs = ["--exclude-caches"] ++ optional (cfg.uploadLimitKiB != null) "--limit-upload=${toString cfg.uploadLimitKiB}";
      # restic splits sftp.args shell-style. BatchMode turns a missing key or
      # unknown host key into an immediate failure instead of a prompt nobody
      # answers; the keepalives stop a stalled upload hanging forever.
      extraOptions = [
        "sftp.args='-i ${secret "ssh-key"} -o IdentitiesOnly=yes -o UserKnownHostsFile=${secret "known-hosts"} -o GlobalKnownHostsFile=/dev/null -o StrictHostKeyChecking=yes -o BatchMode=yes -o ServerAliveInterval=60 -o ServerAliveCountMax=5'"
      ];
      pruneOpts = [
        "--keep-daily ${toString cfg.retention.daily}"
        "--keep-weekly ${toString cfg.retention.weekly}"
        "--keep-monthly ${toString cfg.retention.monthly}"
        "--keep-yearly ${toString cfg.retention.yearly}"
      ];
      # Only the orchestrator is scheduled.
      timerConfig = null;
      # restic-offsite on PATH, with the repository and credentials wired in.
      createWrapper = true;
    };

    systemd.services = {
      restic-backups-offsite = mkIf (stagedDatasets != []) {
        # The mounts must exist before this unit starts: its PrivateTmp gives
        # it a private mount namespace, which inherits mounts made beforehand
        # but is not guaranteed to see ones made from inside it.
        requires = ["backup-stage.service"];
        after = ["backup-stage.service"];
      };

      backup-stage = mkIf (stagedDatasets != []) {
        description = "Snapshot and mount datasets for the offsite backup";
        path = [config.boot.zfs.package pkgs.util-linux pkgs.coreutils];
        restartIfChanged = false;
        # Torn down as soon as the backup job stops, whether it succeeded,
        # failed or was killed.
        unitConfig.StopWhenUnneeded = true;
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
          ExecStart = stageScripts.setup;
          # ExecStopPost, unlike ExecStop, also runs after a failed start, so
          # a half-built stage is cleaned up too.
          ExecStopPost = stageScripts.teardown;
        };
      };

      offsite-backup = {
        description = "Offsite backup orchestrator";
        wants = ["network-online.target"];
        after = ["network-online.target"];
        path = [config.systemd.package pkgs.curl pkgs.coreutils];
        restartIfChanged = false;
        serviceConfig = {
          Type = "oneshot";
          ExecStart = orchestrate;
        };
      };
    };

    systemd.timers.offsite-backup = {
      wantedBy = ["timers.target"];
      timerConfig = {
        OnCalendar = cfg.schedule;
        Persistent = cfg.persistent;
      };
    };
  };
}
