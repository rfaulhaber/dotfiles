{
  config,
  lib,
  pkgs,
  ...
}:
with lib;
let
  cfg = config.modules.services.netbird;
in {
  options.modules.services.netbird = {
    enable = mkEnableOption false;
    autoStart = mkOption {
      type = types.bool;
      default = true;
      description = "Whether or not to auto start the default netbird interface.";
    };
    manageDNS = mkOption {
      type = types.bool;
      default = true;
      description = ''
        Whether Netbird manages system DNS by rewriting /etc/resolv.conf to
        point at its embedded resolver.

        Set this to false on a host that is itself the network's Pi-hole
        resolver. Netbird takes over resolv.conf exclusively, replacing the
        declared `networking.nameservers` with a single entry pointing at its
        own resolver — which ultimately depends on Pi-hole. When the Pi-hole
        container briefly stops (e.g. mid-activation during an image-bump
        deploy) the host is left with no working resolver, so outbound lookups
        — including the container image pull itself — fail and deadlock the
        deploy. Disabling DNS management keeps NixOS in control of resolv.conf
        so the declared non-Pi-hole fallback survives Pi-hole downtime.
      '';
    };
    setupKeyFile = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = literalExpression ''config.sops.secrets."netbird/setup-key".path'';
      description = ''
        Path to a file containing a Netbird Setup Key. When set, the client
        auto-enrolls and connects to the network on first boot via a sibling
        `netbird-login.service` (no manual `netbird up` required).
      '';
    };
    postQuantum = mkOption {
      type = types.enum ["off" "permissive" "strict"];
      default = "permissive";
      description = ''
        ML-KEM post-quantum key exchange (netbird >= 0.85), which mixes a
        hybrid ML-KEM-1024 + X25519 secret into each tunnel's WireGuard
        preshared key. Only takes effect with peers that run it too.

        `permissive` falls back to classic WireGuard with peers that don't run
        the exchange. `strict` drops all traffic to such peers, including
        phones and any client older than 0.85; enable it only once
        `netbird status -d` reports "Quantum resistance: true" for every peer
        this host must reach.

        The dashboard's account-wide "Post-Quantum Key Exchange" setting is a
        floor: it can raise this mode but never lower it.
      '';
    };
  };

  config = mkIf cfg.enable {
    services.netbird = {
      enable = true;
      clients.default = {
        inherit (cfg) autoStart;
        # Point the client at the self-hosted Netbird control plane. Merged
        # into /var/lib/netbird/config.json at preStart, so the daemon enrolls
        # against the right management server (default would be api.netbird.io).
        #
        # ManagementURL/AdminURL are typed `*url.URL` in netbird's Config; Go's
        # encoding/json serializes them as nested objects and cannot unmarshal
        # a plain string here. Match the on-disk shape netbird itself writes.
        # The management API is exposed on :33073 by the OCI module
        # (nix/modules/linux/oci/netbird.nix); the dashboard is on :443.
        config =
          {
            ManagementURL = {
              Scheme = "https";
              Host = "netbird.3679.space:33073";
            };
            AdminURL = {
              Scheme = "https";
              Host = "netbird.3679.space:443";
            };
          }
          # On a Pi-hole host (manageDNS = false) Netbird must stay off system
          # DNS entirely. DisableDNS stops it rewriting resolv.conf, but its
          # embedded resolver still binds <netbird-ip>:53 — which collides with
          # Pi-hole's wildcard 0.0.0.0:53 bind (dns.listeningMode = SINGLE),
          # losing the port-53 race on restart and silently taking Pi-hole's
          # DNS resolver down. Pinning Netbird's resolver to a loopback high
          # port keeps port 53 free for Pi-hole. (netbird >=0.74 no longer frees
          # the socket via DisableDNS alone.)
          #
          # Netbird also DNATs <resolver-ip>:53 to that port, so the IP must be
          # one nothing else queries: on 127.0.0.1 it captured the host's own
          # lookups and answered them REFUSED. 127.0.0.153 is the address
          # netbird itself falls back to for the same reason.
          // optionalAttrs (!cfg.manageDNS) {
            DisableDNS = true;
            CustomDNSAddress = "127.0.0.153:5053";
          };
        login = mkIf (cfg.setupKeyFile != null) {
          enable = true;
          inherit (cfg) setupKeyFile;
          # sops-nix only has an install unit in systemd-activation mode; by
          # default it writes secrets during activation, before services start.
          # A Requires= on the missing unit makes systemd drop this one silently.
          systemdDependencies =
            lib.optional
            (config.modules.programs.sops.enable && config.sops.useSystemdActivation)
            "sops-install-secrets.service";
        };
        environment = optionalAttrs (cfg.postQuantum != "off") {
          NB_ENABLE_PQ_MLKEM = "true";
          NB_PQ_MLKEM_STRICT = boolToString (cfg.postQuantum == "strict");
        };
      };
    };

    # The exchange rekeys over UDP 51833 on the NetBird interface. NetBird
    # accepts that interface ahead of nixos-fw and filters it with its own
    # policies, so this rule only counts if NetBird's firewall is turned off;
    # permissive mode would then silently stay on classic WireGuard without
    # it. If the port is taken netbird picks another one, which this rule
    # won't cover.
    networking.firewall.interfaces.${config.services.netbird.clients.default.interface}.allowedUDPPorts =
      optional (cfg.postQuantum != "off") 51833;

    user.packages = with pkgs;
      [
        netbird
      ]
      ++ lib.optionals config.modules.desktop.enable [
        netbird-ui
      ];
  };
}
