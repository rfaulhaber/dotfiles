{
  config,
  lib,
  pkgs,
  ...
}:
with lib;
let
  ociCfg = config.modules.linux.oci;
  cfg = ociCfg.lanFilter;
  ociLib = ociCfg.lib;

  table = "oci-lan-filter";
  logPrefix =
    if cfg.enforce
    then "oci-lan-blocked: "
    else "oci-lan-would-block: ";

  networks = filterAttrs (_: n: n.enable) ociCfg.networks;
  allowed = filterAttrs (_: n: n.lanAccess != []) networks;
  chainName = name: "allow-${name}";

  # A published port has its destination rewritten before these chains run, so
  # addresses and ports are compared with what the container dialed. "host"
  # needs no such care: it means the host's own processes, never a port
  # published for another container.
  mkRule = rule: protocol: ports: let
    portSet = "{ ${concatMapStringsSep ", " toString ports} }";
  in
    optionalString (ports != []) (
      if rule.address == "host"
      then "fib daddr type local ${protocol} dport ${portSet} accept"
      else "meta l4proto ${protocol} ct original ip daddr ${rule.address} ct original proto-dst ${portSet} accept"
    );
  mkChain = name: network: ''
    chain ${chainName name} {
      ${concatStringsSep "\n    " (filter (r: r != "") (concatMap (rule: [
        (mkRule rule "tcp" rule.tcpPorts)
        (mkRule rule "udp" rule.udpPorts)
      ])
      network.lanAccess))}
    }
  '';

  # In a table of its own, so reloading the NixOS firewall leaves it alone. An
  # accept here only ends this table: the host firewall and netavark still
  # have their say.
  ruleset = pkgs.writeText "oci-lan-filter.nft" ''
    table inet ${table}
    delete table inet ${table}
    table inet ${table} {
      set private {
        type ipv4_addr
        flags interval
        elements = { 10.0.0.0/8, 100.64.0.0/10, 169.254.0.0/16, 172.16.0.0/12, 192.168.0.0/16 }
      }

      set seen4 {
        type ipv4_addr . ipv4_addr . inet_proto . inet_service
        flags dynamic, timeout
        timeout 1h
      }

      set seen6 {
        type ipv6_addr . ipv6_addr . inet_proto . inet_service
        flags dynamic, timeout
        timeout 1h
      }

      ${concatStringsSep "\n" (mapAttrsToList mkChain allowed)}

      # Each source, destination and port is logged once an hour, so a busy
      # connection can't crowd out a rare one.
      chain log-once {
        meta l4proto { tcp, udp } ip saddr . ip daddr . meta l4proto . th dport @seen4 return
        meta l4proto { tcp, udp } ip6 saddr . ip6 daddr . meta l4proto . th dport @seen6 return
        meta nfproto ipv4 meta l4proto { tcp, udp } limit rate 10/second burst 200 packets add @seen4 { ip saddr . ip daddr . meta l4proto . th dport } log prefix "${logPrefix}" level info return
        meta nfproto ipv6 meta l4proto { tcp, udp } limit rate 10/second burst 200 packets add @seen6 { ip6 saddr . ip6 daddr . meta l4proto . th dport } log prefix "${logPrefix}" level info return
        meta l4proto != { tcp, udp } limit rate 6/minute log prefix "${logPrefix}" level info
      }

      chain unlisted {
        ${optionalString (allowed != {}) "iifname vmap { ${concatStringsSep ", " (mapAttrsToList (name: network: ''"${network.interfaceName}" : jump ${chainName name}'') allowed)} }"}
        jump log-once
        counter ${optionalString cfg.enforce "drop"}
      }

      chain forward {
        type filter hook forward priority filter - 5; policy accept;
        iifname != "podman*" accept
        ${optionalString (cfg.exemptInterfaces != []) "iifname { ${concatMapStringsSep ", " (i: ''"${i}"'') cfg.exemptInterfaces} } accept"}
        ct state != new accept
        # Bound for the bridge it came from: a container reaching its own
        # published port, or a neighbor on kernels with br_netfilter loaded.
        fib daddr . iif oif exists accept
        ip daddr @private jump unlisted
        # LAN hosts have public IPv6 addresses, so no range tells them from
        # the internet. No podman network here has IPv6.
        meta nfproto ipv6 jump unlisted
      }

      chain input {
        type filter hook input priority filter - 5; policy accept;
        iifname != "podman*" accept
        ${optionalString (cfg.exemptInterfaces != []) "iifname { ${concatMapStringsSep ", " (i: ''"${i}"'') cfg.exemptInterfaces} } accept"}
        ct state != new accept
        # podman's resolver, on the container's own gateway address.
        fib daddr . iif type local meta l4proto { tcp, udp } th dport 53 accept
        jump unlisted
      }
    }
  '';
in {
  options.modules.linux.oci.lanFilter = {
    enable =
      mkEnableOption ""
      // {
        description = ''
          Filter what containers may open connections to outside their own
          networks: the internet stays open, while private addresses, the
          netbird overlay, the host itself and other apps' published ports need
          an entry in the network's `lanAccess`. Containers on the host's
          network are not covered.
        '';
      };

    enforce = mkOption {
      type = types.bool;
      default = false;
      description = ''
        Drop unlisted connections. When off they go through and are only
        logged, with the prefix "oci-lan-would-block". Dropped ones are logged
        as "oci-lan-blocked". Changing this restarts no container.
      '';
    };

    exemptInterfaces = mkOption {
      type = types.listOf types.str;
      default = [];
      example = ["podman0"];
      description = "Bridges left unfiltered, for containers this config doesn't create.";
    };
  };

  config = mkIf (ociCfg.enable && cfg.enable) {
    systemd.services.${table} = {
      description = "Limit which private addresses containers can reach";
      wantedBy = ["multi-user.target"];
      before = mapAttrsToList (name: _: "${ociLib.networkServiceName name}.service") networks;
      # A restart would leave a gap without rules between stop and start;
      # loading the file replaces the table in one step.
      reloadIfChanged = true;
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        ExecStart = "${pkgs.nftables}/bin/nft -f ${ruleset}";
        ExecReload = "${pkgs.nftables}/bin/nft -f ${ruleset}";
        ExecStop = "${pkgs.nftables}/bin/nft delete table inet ${table}";
      };
    };
  };
}
