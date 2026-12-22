# Nightly offsite backup to one restic repository per host, over SFTP to a
# Hetzner Storage Box sub-account.
#
# The units:
#   offsite-backup.service           orchestrator: runs each job in turn and
#                                    reports to healthchecks.io
#   restic-backups-pg-<name>.service one Postgres dump each, streamed in as
#                                    /<name>.sql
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
  inherit (lib) mkIf mkMerge mkForce mkOption mkEnableOption types optional optionals optionalString concatMapStringsSep concatStringsSep escapeShellArgs attrNames filterAttrs groupBy mapAttrsToList mapAttrs' nameValuePair genAttrs unique head splitString sort lessThan reverseList;
  cfg = config.modules.services.backup;
  zfsDatasets = config.modules.services.zfs.datasets;

  secret = name: config.sops.secrets."backup/${name}".path;
  secretNames = ["repository" "password" "ssh-key" "known-hosts"] ++ optional cfg.healthcheck.enable "healthcheck-backup";

  stageRoot = "/run/backup/src";
  snapshotName = "offsite-backup";

  # Sorted so a parent is mounted before any child staged inside it.
  stagedDatasets = sort lessThan (unique (attrNames (filterAttrs (_: ds: ds.backup == true) zfsDatasets) ++ cfg.datasets));
  undecidedDatasets = attrNames (filterAttrs (_: ds: ds.backup == null) zfsDatasets);

  # Identity a rebuilt host needs back before its first activation: the sops
  # identity decrypts every secret it holds, and the hubs pin its SSH host key.
  identityPaths =
    optional (config.modules.programs.sops.enable && config.modules.programs.sops.keyFile != null) config.modules.programs.sops.keyFile
    ++ optionals config.services.openssh.enable (lib.concatMap (k: [k.path "${k.path}.pub"]) config.services.openssh.hostKeys);

  podman = "${config.virtualisation.podman.package}/bin/podman";
  pgJob = name: "pg-${name}";

  # Run in order. The file job stays last: its prune takes the repository's
  # exclusive lock, which would fail any job running beside it.
  jobUnits = map (name: "restic-backups-${pgJob name}.service") (attrNames cfg.postgres) ++ ["restic-backups-offsite.service"];

  uploadLimit = optional (cfg.uploadLimitKiB != null) "--limit-upload=${toString cfg.uploadLimitKiB}";

  commonJob = {
    repositoryFile = secret "repository";
    passwordFile = secret "password";
    initialize = true;
    inherit (cfg) inhibitsSleep;
    # restic splits sftp.args shell-style. BatchMode turns a missing key or
    # unknown host key into an immediate failure instead of a prompt nobody
    # answers; the keepalives stop a stalled upload hanging forever. IPv4 only,
    # because the LAN's IPv6 addresses expire every few minutes, and a host
    # using temporary ones comes back with a different address, killing any
    # upload in progress.
    extraOptions = [
      "sftp.args='-i ${secret "ssh-key"} -o IdentitiesOnly=yes -o UserKnownHostsFile=${secret "known-hosts"} -o GlobalKnownHostsFile=/dev/null -o StrictHostKeyChecking=yes -o BatchMode=yes -o AddressFamily=inet -o ServerAliveInterval=60 -o ServerAliveCountMax=5'"
    ];
    # Only the orchestrator is scheduled.
    timerConfig = null;
  };

  stageScripts = let
    pools = groupBy (ds: head (splitString "/" ds)) stagedDatasets;
    teardown = pkgs.writeShellScript "backup-stage-teardown" ''
      set -u
      status=0
      # Children first: a parent's mount stays busy while one is mounted on it.
      for ds in ${escapeShellArgs (reverseList stagedDatasets)}; do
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
        if ! mkdir -p "${stageRoot}/$ds"; then
          echo "$ds: no mount point under ${stageRoot}; a staged parent's snapshot lacks the directory" >&2
          exit 1
        fi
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

    postgres = mkOption {
      type = types.attrsOf (types.submodule ({config, ...}: {
        options = {
          container = mkOption {
            type = types.str;
            description = "Container running the database server.";
          };
          user = mkOption {
            type = types.str;
            description = "Role to dump as, over the container's local socket.";
          };
          database = mkOption {
            type = types.str;
          };
          dumpCommand = mkOption {
            type = types.listOf types.str;
            default = [podman "exec" config.container "pg_dump" "--no-password" "--clean" "--if-exists" "--username=${config.user}" "--dbname=${config.database}"];
            defaultText = lib.literalExpression ''[podman "exec" container "pg_dump" "--no-password" "--clean" "--if-exists" "--username=''${user}" "--dbname=''${database}"]'';
            description = ''
              Command whose standard output is the dump. Plain SQL, uncompressed:
              restic compresses and deduplicates it better than it could a
              compressed dump.
            '';
          };
        };
      }));
      default = {};
      description = ''
        Postgres databases dumped into the repository each run, as `/<name>.sql`
        tagged `pg-<name>`. The dump is the only backup of a database, so its
        data directory should be left out of the file job.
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

    services.restic.backups =
      {
        offsite =
          commonJob
          // {
            paths = map (ds: "${stageRoot}/${ds}") stagedDatasets ++ identityPaths ++ cfg.paths;
            inherit (cfg) exclude;
            extraBackupArgs = ["--exclude-caches"] ++ uploadLimit;
            # forget groups snapshots by host and path, so each /<name>.sql
            # keeps its own history under the same policy.
            pruneOpts = [
              "--keep-daily ${toString cfg.retention.daily}"
              "--keep-weekly ${toString cfg.retention.weekly}"
              "--keep-monthly ${toString cfg.retention.monthly}"
              "--keep-yearly ${toString cfg.retention.yearly}"
            ];
            # restic-offsite on PATH, with the repository and credentials wired in.
            createWrapper = true;
          };
      }
      // mapAttrs' (name: pg:
        nameValuePair (pgJob name) (commonJob
          // {
            # restic saves no snapshot when the command exits non-zero, so a
            # stopped container fails the job rather than storing an empty dump.
            command = pg.dumpCommand;
            extraBackupArgs = ["--stdin-filename=${name}.sql" "--tag=pg-${name}"] ++ uploadLimit;
            createWrapper = false;
          }))
      cfg.postgres;

    systemd.services = mkMerge [
      # One cache for every job: they run one at a time, and a cache per job
      # would each hold a copy of the repository's index.
      (mapAttrs' (name: _:
          nameValuePair "restic-backups-${pgJob name}" {
            environment.RESTIC_CACHE_DIR = mkForce "/var/cache/restic-backups-offsite";
            serviceConfig.CacheDirectory = mkForce "restic-backups-offsite";
          })
        cfg.postgres)
      {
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
      }
    ];

    systemd.timers.offsite-backup = {
      wantedBy = ["timers.target"];
      timerConfig = {
        OnCalendar = cfg.schedule;
        Persistent = cfg.persistent;
      };
    };
  };
}
