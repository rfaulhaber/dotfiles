{
  config,
  lib,
  ...
}: let
  # LAN-only names under a domain we own, so public ACME can issue for them
  # and every client trusts the certificate without a private CA. The
  # Pi-holes answer for them; public DNS never points here.
  lanDomain = "h.3679.space";

  homeLan = import ./reverse-proxies.nix;
  # Each home.lan service is also served as <name>.${lanDomain} over https.
  # The home.lan names stay because apps and OIDC clients have them
  # configured as their own URL.
  tlsProxies = lib.mapAttrs' (name: proxy:
    lib.nameValuePair "${name}-tls" (proxy
      // {
        hosts = map (h: "${lib.removeSuffix ".home.lan" h}.${lanDomain}") proxy.hosts;
        scheme = "https";
        tls = null;
        acmeCert = lanDomain;
        showInIndex = false;
      }))
  homeLan;
in {
  security.acme = {
    acceptTerms = true;
    certs.${lanDomain} = {
      domain = "*.${lanDomain}";
      dnsProvider = "porkbun";
      # The Pi-holes answer every name under lanDomain locally; lego's zone
      # and challenge lookups need the public view.
      dnsResolver = "1.1.1.1:53";
      credentialFiles = {
        PORKBUN_API_KEY_FILE = config.sops.secrets."porkbun/api-key".path;
        PORKBUN_SECRET_API_KEY_FILE = config.sops.secrets."porkbun/secret-api-key".path;
      };
    };
  };

  modules.linux.oci = {
    enable = true;
    services =
      lib.importJSON ./oci-images.json
      |> lib.recursiveUpdate {
        pihole = {
          enable = true;
          baseDir = "/docker/pihole";
          interface = "end0";
          webPasswordFile = config.sops.templates."pihole-env".path;
          dhcp = {
            enable = true;
            start = "192.168.0.3";
            end = "192.168.0.253";
            router = "192.168.0.1";
            ipv6 = true;
            rapidCommit = true;
            dnsServer = "192.168.0.254";
            dnsServerV6 = "2600:1702:6710:117F::FE";
            # atlas serves Loki, Prometheus and the NFS media exports; the
            # fleet reaches it by name.
            hosts = ["0C:C4:7A:0A:93:49,192.168.0.3,atlas"];
          };
          # Both DNS hosts are statically addressed, so neither gets a
          # lease-derived record, and hecate has no leases at all; every
          # dhcp.hosts reservation needs a record here too. Must match
          # hecate's list for failover.
          dns.hostRecords = [
            "pallas.lan,192.168.0.2"
            "hecate.lan,192.168.0.77"
            "atlas.lan,192.168.0.3"
          ];
          # Every name under these lands on caddy below, which routes by
          # Host header; must match hecate's list for failover.
          dns.addressRecords = {
            "home.lan" = "192.168.0.2";
            ${lanDomain} = "192.168.0.2";
          };
        };
        caddy = {
          enable = true;
          baseDir = "/docker/caddy";
          reverseProxies = homeLan // tlsProxies;
          index = {
            enable = true;
            hosts = ["home.lan"];
            title = "Service Index";
            description = "Available services on the local network";
          };
        };
      };
  };
}
