{
  config,
  lib,
  pkgs,
  ...
}:
with lib;
let
  cfg = config.modules.linux.oci.services.gluetun;
  ociLib = config.modules.linux.oci.lib;
  ociCfg = config.modules.linux.oci;
  imageLib = import ./lib.nix {inherit lib;};

  # gluetun's way out to the VPN server. Nothing else joins it.
  egressNetwork = "gluetun";
  bridge = ociCfg.networks.${egressNetwork}.interfaceName;

  # Holds even if gluetun's own firewall and routing are gone while the
  # containers in its namespace live on. A table of its own, because reloading
  # the NixOS firewall drops and re-adds the rules in its extraCommands.
  killSwitch = pkgs.writeText "gluetun-kill-switch.nft" ''
    table inet gluetun-kill-switch
    delete table inet gluetun-kill-switch
    table inet gluetun-kill-switch {
      chain forward {
        type filter hook forward priority filter - 10; policy accept;
        iifname != "${bridge}" accept
        ct state established,related accept
        udp dport ${toString cfg.wireguardEndpointPort} accept
        counter drop
      }
      chain input {
        type filter hook input priority filter - 10; policy accept;
        iifname != "${bridge}" accept
        ct state established,related accept
        counter drop
      }
    }
  '';
in {
  options.modules.linux.oci.services.gluetun = {
    enable = mkEnableOption "Gluetun VPN gateway";

    image = imageLib.mkImageOptions {
      repository = "qmcgaw/gluetun";
      version = "latest";
    };

    baseDir = mkOption {
      description = "Base directory for gluetun state (mounted at /gluetun).";
      type = types.str;
      example = "/data/apps/gluetun";
    };

    vpnProvider = mkOption {
      description = "VPN service provider (gluetun VPN_SERVICE_PROVIDER).";
      type = types.str;
      default = "airvpn";
      example = "mullvad";
    };

    vpnType = mkOption {
      description = "VPN protocol (gluetun VPN_TYPE).";
      type = types.enum ["wireguard" "openvpn"];
      default = "wireguard";
    };

    ownedOnly = mkOption {
      description = ''
        Restrict to provider-owned servers only. Mullvad-specific; only
        emitted as OWNED_ONLY when vpnProvider is "mullvad".
      '';
      type = types.bool;
      default = true;
    };

    usePresharedKey = mkOption {
      description = ''
        Whether the provider requires a WireGuard preshared key. AirVPN's
        config generator always issues one; Mullvad does not use them. When
        true, the gluetun/wireguard-preshared-key sops secret must exist.
      '';
      type = types.bool;
      default = cfg.vpnProvider == "airvpn";
    };

    serverCountries = mkOption {
      description = "Restrict server selection to these countries (SERVER_COUNTRIES).";
      type = types.listOf types.str;
      default = [];
      example = ["Netherlands" "Switzerland"];
    };

    serverCities = mkOption {
      description = "Restrict server selection to these cities (SERVER_CITIES).";
      type = types.listOf types.str;
      default = [];
    };

    serverNames = mkOption {
      description = "Restrict server selection to these server names (SERVER_NAMES).";
      type = types.listOf types.str;
      default = [];
    };

    wireguardEndpointPort = mkOption {
      description = ''
        UDP port gluetun connects to (WIREGUARD_ENDPOINT_PORT), keeping
        provider server selection. It is also the only port the host lets
        gluetun out on. The value must be one the provider accepts or gluetun
        aborts at startup; AirVPN allows only 1637 or 47107.
      '';
      type = types.port;
      default = 1637;
      example = 47107;
    };

    timezone = mkOption {
      description = "Timezone for the container.";
      type = types.str;
      default = "America/New_York";
    };

    networks = mkOption {
      description = ''
        Networks where other containers reach the apps behind gluetun, by the
        names in modules.linux.oci.vpnOnly. Created internal: an app behind
        gluetun must not find a second way out through them.
      '';
      type = types.listOf types.str;
      default = ["downloads"];
    };

    ipv4Only = mkOption {
      description = ''
        Disable IPv6 inside gluetun's network namespace, which every
        useGluetun container shares. Podman leaves a link-local address on
        the container interface even on an IPv4-only network, and gluetun
        treats any IPv6 route as IPv6 support: it then brings up the
        provider's IPv6 tunnel address and routes ::/0 through the VPN. A
        dual-stack exit breaks anything that binds state to the client IP
        across two HTTP clients, notably Cloudflare clearance cookies solved
        by FlareSolverr over IPv4 and replayed by Prowlarr over IPv6.
      '';
      type = types.bool;
      default = false;
    };

    extraPorts = mkOption {
      description = ''
        Additional host port mappings to publish on gluetun, beyond those
        contributed by downstream services via _gluetunPorts. Use for
        gluetun's own services (HTTP proxy, shadowsocks).
      '';
      type = types.listOf types.str;
      default = [];
      example = ["8888:8888/tcp" "8388:8388/tcp" "8388:8388/udp"];
    };

    extraEnv = mkOption {
      description = "Additional environment variables.";
      type = types.attrsOf types.str;
      default = {};
    };
  };

  config = mkIf cfg.enable {
    modules.linux.oci._managedPaths.${cfg.baseDir} = {};

    assertions = [
      {
        assertion = cfg.vpnType == "wireguard";
        message = "modules.linux.oci.services.gluetun: the kill switch only lets WireGuard out, so vpnType must be \"wireguard\".";
      }
    ];

    modules.linux.oci.networks =
      listToAttrs (
        map (n:
          nameValuePair n {
            enable = true;
            internal = true;
          })
        cfg.networks
      )
      // {
        ${egressNetwork} = {
          enable = true;
          interfaceName = "podman-gluetun";
          # Without a resolver here, podman's answers container names only, so
          # no lookup can reach the internet through the host.
          dns = false;
        };
      };

    sops.secrets =
      {
        "gluetun/wireguard-private-key" = {};
        # Assigned VPN IP is identifying material — kept in sops so it
        # never appears in the nix store.
        "gluetun/wireguard-addresses" = {};
      }
      // optionalAttrs cfg.usePresharedKey {
        "gluetun/wireguard-preshared-key" = {};
      };

    sops.templates."gluetun-env".content =
      ''
        WIREGUARD_PRIVATE_KEY=${config.sops.placeholder."gluetun/wireguard-private-key"}
        WIREGUARD_ADDRESSES=${config.sops.placeholder."gluetun/wireguard-addresses"}
      ''
      + optionalString cfg.usePresharedKey ''
        WIREGUARD_PRESHARED_KEY=${config.sops.placeholder."gluetun/wireguard-preshared-key"}
      ''
      + optionalString (ociCfg._gluetunVpnInputPortSecrets != []) ''
        FIREWALL_VPN_INPUT_PORTS=${concatMapStringsSep "," (s: config.sops.placeholder.${s}) ociCfg._gluetunVpnInputPortSecrets}
      '';

    virtualisation.oci-containers.containers."gluetun" = {
      image = imageLib.renderImage cfg.image;
      environment =
        {
          "VPN_SERVICE_PROVIDER" = cfg.vpnProvider;
          "VPN_TYPE" = cfg.vpnType;
          "TZ" = cfg.timezone;
          "WIREGUARD_ENDPOINT_PORT" = toString cfg.wireguardEndpointPort;
        }
        // optionalAttrs (cfg.vpnProvider == "mullvad") {
          "OWNED_ONLY" =
            if cfg.ownedOnly
            then "yes"
            else "no";
        }
        // optionalAttrs (cfg.serverCountries != []) {
          "SERVER_COUNTRIES" = concatStringsSep "," cfg.serverCountries;
        }
        // optionalAttrs (cfg.serverCities != []) {
          "SERVER_CITIES" = concatStringsSep "," cfg.serverCities;
        }
        // optionalAttrs (cfg.serverNames != []) {
          "SERVER_NAMES" = concatStringsSep "," cfg.serverNames;
        }
        // cfg.extraEnv;
      environmentFiles = [config.sops.templates."gluetun-env".path];
      volumes = [
        "${cfg.baseDir}:/gluetun"
      ];
      ports = cfg.extraPorts ++ ociCfg._gluetunPorts;
      extraOptions =
        [
          "--cap-add=NET_ADMIN"
          "--device=/dev/net/tun:/dev/net/tun"
          "--network=${ociLib.networkName egressNetwork}"
        ]
        # The tunnel interface is created after the container starts, so
        # "default" is set alongside "all" to make the coverage explicit.
        ++ optionals cfg.ipv4Only [
          "--sysctl=net.ipv6.conf.all.disable_ipv6=1"
          "--sysctl=net.ipv6.conf.default.disable_ipv6=1"
        ]
        ++ (map (
            n: "--network=${ociLib.networkName n}:${concatMapStringsSep "," (a: "alias=${a}") (["gluetun"] ++ ociCfg.vpnOnly)}"
          )
          cfg.networks)
        ++ imageLib.mkImageLabels {
          module = "gluetun";
          inherit (cfg) image;
        };
      log-driver = "journald";
    };

    systemd.services."podman-gluetun" = ociLib.mkServiceConfig {
      networks = [egressNetwork] ++ cfg.networks;
      extraAfter = ["gluetun-kill-switch.service"];
      extraRequires = ["gluetun-kill-switch.service"];
      sopsTemplates = ["gluetun-env"];
    };

    systemd.services.gluetun-kill-switch = {
      description = "Block traffic from gluetun that is not bound for the VPN server";
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        ExecStart = "${pkgs.nftables}/bin/nft -f ${killSwitch}";
        ExecStop = "${pkgs.nftables}/bin/nft delete table inet gluetun-kill-switch";
      };
    };
  };
}
