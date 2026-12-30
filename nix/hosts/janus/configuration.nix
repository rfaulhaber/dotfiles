{
  config,
  lib,
  inputs,
  ...
}: let
  inherit (lib.importJSON ./ips.json) pangolin netbird;
  pangolinIp = pangolin;
  netbirdIp = netbird;
in {
  imports = [
    ../../modules
    ./oci.nix
    ./hardware.nix
    inputs.disko.nixosModules.disko
    ./disko.nix
  ];

  modules = {
    programs = {
      btop.enable = true;
      nushell = {
        enable = true;
        setDefault = true;
        zoxide.enable = true;
        carapace.enable = true;
      };
      sops = {
        enable = true;
        secrets = {
          "netbird-client/setup-key" = {};
        };
      };
    };
    services = {
      login-passwords.enable = true;
      sudo-rs.enable = true;
      observability-agent = {
        enable = true;
        loki = {
          # atlas.lan doesn't resolve on a cloud VPS — reach atlas's loki
          # over the netbird overlay instead.
          url = "http://atlas.netbird.selfhosted:3100";
          extraLabels.role = "cloud-vps";
        };
        # Leave prometheus.openFirewall = false (default); 9100 is narrowed
        # to the wt0 interface below so node_exporter isn't exposed to the
        # public internet on janus's ens3.
      };
      scheduled-reboot.enable = true;
      ssh = {
        enable = true;
        server = {
          enable = true;
          port = 6674;
          remoteCompletion.enable = true;
          # Overlay-only: ens3 faces the internet, and the provider's web
          # console is the fallback if netbird is down.
          allowedSources = [];
        };
      };
      netbird = {
        enable = true;
        setupKeyFile = config.sops.secrets."netbird-client/setup-key".path;
      };
    };

    themes.active = "tokyo-night-dark";
  };

  boot = {
    loader.grub = {
      enable = true;
      efiSupport = true;
      efiInstallAsRemovable = true;
    };
  };

  # journald's default cap is 10% of the filesystem; on janus's 29G root that
  # reserves ~2.9G for logs on a host that has no room to spare.
  services.journald.settings.Journal.SystemMaxUse = "500M";

  networking = {
    hostName = "janus";
    hostId = "66a2b43a";

    interfaces.ens3 = {
      useDHCP = true;
      ipv4.addresses = [
        {
          address = netbirdIp;
          prefixLength = 24;
        }
        {
          address = pangolinIp;
          prefixLength = 24;
        }
      ];
    };

    # Expose the metrics exporters only over the netbird overlay; ens3 is
    # public, so we deliberately don't toggle `openFirewall` on the agent.
    firewall = {
      interfaces.wt0.allowedTCPPorts = [
        9100 # node_exporter
        9882 # podman-exporter
      ];
      # Containers leave through wt0 with janus's own overlay address, so
      # NetBird's policies grant them whatever janus itself may reach. Only
      # new connections are dropped: podman-exporter still has to answer
      # atlas. A reload doesn't flush FORWARD, hence the matching delete.
      extraCommands = ''
        ip46tables -I FORWARD -i podman+ -o wt0 -m conntrack --ctstate NEW -j DROP
      '';
      extraStopCommands = ''
        ip46tables -D FORWARD -i podman+ -o wt0 -m conntrack --ctstate NEW -j DROP 2>/dev/null || true
      '';
    };
  };
}
