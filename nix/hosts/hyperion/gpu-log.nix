# Per-second GPU telemetry, kept so that the state just before an Xid 79
# ("GPU has fallen off the bus") survives the hard power-off that follows.
# Read it with `journalctl --namespace=gpu`.
{
  config,
  pkgs,
  ...
}: let
  fields = [
    "timestamp"
    "pstate"
    "power.draw.instant"
    "power.draw.average"
    "clocks.gr"
    "clocks.mem"
    "temperature.gpu"
    "temperature.memory"
    "fan.speed"
    "utilization.gpu"
    "pcie.link.gen.current"
    "pcie.link.width.current"
    "clocks_event_reasons.active"
  ];
in {
  # A namespace of its own keeps ~86k lines a day out of the system journal and
  # caps them separately. The short sync interval matters: the default 5 min
  # would lose exactly the minutes before a crash.
  environment.etc."systemd/journald@gpu.conf".text = ''
    [Journal]
    Storage=persistent
    SyncIntervalSec=5s
    SystemMaxUse=512M
  '';

  systemd.services.gpu-log = {
    description = "Log NVIDIA GPU telemetry every second";
    wantedBy = ["multi-user.target"];
    after = ["systemd-modules-load.service"];
    serviceConfig = {
      LogNamespace = "gpu";
      # nvidia-smi block-buffers stdout into a pipe, which would hold back
      # the last samples before the GPU drops off the bus.
      ExecStart = "${pkgs.coreutils}/bin/stdbuf -oL ${config.hardware.nvidia.package.bin}/bin/nvidia-smi --query-gpu=${builtins.concatStringsSep "," fields} --format=csv,noheader -l 1";
      Restart = "on-failure";
      RestartSec = "10s";
      DynamicUser = true;
      SupplementaryGroups = ["video"];
    };
  };
}
