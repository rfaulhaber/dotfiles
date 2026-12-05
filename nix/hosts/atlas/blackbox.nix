{
  config,
  pkgs,
  ...
}: let
  dns = queryName: {
    prober = "dns";
    timeout = "5s";
    dns = {
      query_name = queryName;
      query_type = "A";
      transport_protocol = "udp";
      preferred_ip_protocol = "ip4";
      ip_protocol_fallback = false;
      valid_rcodes = ["NOERROR"];
      # An empty NOERROR answer is still a broken resolver.
      validate_answer_rrs.fail_if_none_matches_regexp = [".*\tIN\tA\t.*"];
    };
  };
in {
  # Probes the Pi-holes from the LAN side, as a client would. Prometheus
  # scrapes it from its container through the podman bridge.
  services.prometheus.exporters.blackbox = {
    enable = true;
    configFile = (pkgs.formats.yaml {}).generate "blackbox.yml" {
      modules = {
        # Answered from Pi-hole's own records, so it tests the resolver
        # alone; the upstream module also needs the internet path.
        dns_local = dns "pallas.lan";
        dns_upstream = dns "example.com";
      };
    };
  };

  networking.firewall.interfaces."podman+".allowedTCPPorts = [config.services.prometheus.exporters.blackbox.port];
}
