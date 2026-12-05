# Temporary overlay: smartctl_exporter answers every scrape with HTTP 500 on a
# host with SAS disks.
#
#   collected metric smartctl_verify_total_uncorrected_errors ... with
#   unregistered descriptor ...
#
# For each SCSI device the exporter emits the `verify` row of the error counter
# log and the SSD endurance indicator, but its Describe method never declares
# those five descriptors. It serves from a pedantic registry, which rejects
# undeclared metrics, and promhttp's default error handling fails the whole
# response. SATA and NVMe devices never emit them, so only SAS hosts break.
# https://github.com/prometheus-community/smartctl_exporter/issues/406
#
# Mirrors the main.go half of the upstream fix, which adds the missing
# descriptors to Describe.
# https://github.com/prometheus-community/smartctl_exporter/pull/397
#
# Remove once a release containing that PR reaches the pinned nixpkgs. The
# check below stops matching on any version bump, which turns the enabled
# warning into a removal reminder; confirm the new release has the fix first.
(import ../../lib/temporary-overlay.nix).mkTemporaryOverlay {
  id = "smartctl_exporter_20261205";
  attrPath = ["prometheus-smartctl-exporter"];
  fix = _final: prev: {
    needed = prev.prometheus-smartctl-exporter.version == "0.15.0";
    reason = "smartctl_exporter ${prev.prometheus-smartctl-exporter.version}";
    patched = prev.prometheus-smartctl-exporter.overrideAttrs (old: {
      patches = (old.patches or []) ++ [./describe-scsi-metrics.patch];
    });
  };
}
