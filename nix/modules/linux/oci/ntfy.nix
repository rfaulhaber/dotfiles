{
  config,
  lib,
  pkgs,
  ...
}:
with lib; let
  cfg = config.modules.linux.oci.services.ntfy;
  ociLib = config.modules.linux.oci.lib;
  imageLib = import ./lib.nix {inherit lib;};

  # Non-root can't bind ntfy's default :80.
  containerPort = 8080;

  userSecret = name: "ntfy/users/${name}/password-hash";
  tokenSecret = name: "ntfy/users/${name}/token";
  tokenUsers = filterAttrs (_: u: u.token) cfg.users;

  # ntfy splits each NTFY_AUTH_* value on commas. bcrypt hashes and tk_
  # tokens never contain one, and podman's --env-file takes values
  # literally, so the hashes' `$` needs no escaping.
  authUsers = concatStringsSep "," (mapAttrsToList (name: u: "${name}:${config.sops.placeholder.${userSecret name}}:${u.role}") cfg.users);
  authAccess = concatStringsSep "," (concatLists (mapAttrsToList (name: u: mapAttrsToList (topic: perm: "${name}:${topic}:${perm}") u.access) cfg.users));
  authTokens = concatStringsSep "," (mapAttrsToList (name: _: "${name}:${config.sops.placeholder.${tokenSecret name}}") tokenUsers);
in {
  options.modules.linux.oci.services.ntfy = {
    enable = mkEnableOption "ntfy push notification server";

    image = imageLib.mkImageOptions {
      repository = "docker.io/binwiederhier/ntfy";
      version = "v2.38.3";
    };

    baseUrl = mkOption {
      description = "Public URL clients reach ntfy at (no path; ntfy does not support sub-path hosting).";
      type = types.str;
      example = "https://ntfy.example.com";
    };

    baseDir = mkOption {
      description = "State directory holding the message cache and the auth database, mounted at /var/lib/ntfy.";
      type = types.str;
      example = "/data/apps/ntfy";
    };

    bindAddress = mkOption {
      description = ''
        Address the host port is published on. Defaults to loopback: the
        public route goes through a reverse proxy that reaches the
        container by alias on a shared network, and podman's DNAT for a
        published port bypasses the host firewall.
      '';
      type = types.str;
      default = "127.0.0.1";
    };

    port = mkOption {
      description = "Host port for the published listener.";
      type = types.port;
      default = 37029;
    };

    networks = mkOption {
      description = "Networks to join; must include the reverse proxy's network.";
      type = types.listOf types.str;
      default = ["default"];
    };

    memoryLimit = mkOption {
      description = ''
        Hard memory cap for the container. ntfy shares small hosts with
        ingress; a cap makes a runaway ntfy get OOM-killed inside its own
        cgroup instead of the kernel picking the largest process on the host.
      '';
      type = types.str;
      default = "128m";
    };

    users = mkOption {
      description = ''
        Declaratively provisioned accounts. Each needs a bcrypt hash
        (`ntfy user hash`) in sops at ntfy/users/<name>/password-hash, and,
        with `token = true`, a 32-character tk_ token (`ntfy token generate`)
        at ntfy/users/<name>/token. Removing an account here deletes it on
        the next restart. Anonymous access is denied, so every client needs
        an account.
      '';
      type = types.attrsOf (types.submodule {
        options = {
          role = mkOption {
            description = "Account role. Only `user` accounts can carry ACL entries; admins see everything.";
            type = types.enum ["user" "admin"];
            default = "user";
          };
          access = mkOption {
            description = "Topic pattern → permission (rw, ro, wo, deny).";
            type = types.attrsOf (types.enum ["rw" "ro" "wo" "deny" "read-write" "read-only" "write-only"]);
            default = {};
            example = {alerts = "wo";};
          };
          token = mkOption {
            description = "Provision an access token for this account, for publishers that send `Authorization: Bearer`.";
            type = types.bool;
            default = false;
          };
        };
      });
      default = {};
    };

    user = {
      uid = mkOption {
        description = "UID the container runs as; baseDir is chowned to it.";
        type = types.int;
        default = 2586;
      };
      gid = mkOption {
        description = "GID the container runs as.";
        type = types.int;
        default = 2586;
      };
    };

    configProperties = mkOption {
      description = "ZFS properties applied to baseDir. Defaults tuned for SQLite.";
      type = types.attrsOf types.str;
      default = {recordsize = "64K";};
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = all (u: u.role == "user" || u.access == {}) (attrValues cfg.users);
        message = "modules.linux.oci.services.ntfy: ACL entries are only allowed on role = \"user\" accounts.";
      }
    ];

    modules.linux.oci._managedPaths.${cfg.baseDir}.properties = cfg.configProperties;

    modules.linux.oci.networks = listToAttrs (
      map (n: nameValuePair n {enable = true;}) cfg.networks
    );

    sops.secrets = listToAttrs (
      map (name: nameValuePair (userSecret name) {}) (attrNames cfg.users)
      ++ map (name: nameValuePair (tokenSecret name) {}) (attrNames tokenUsers)
    );

    sops.templates."ntfy-env".content =
      ''
        NTFY_AUTH_USERS=${authUsers}
      ''
      + optionalString (authAccess != "") ''
        NTFY_AUTH_ACCESS=${authAccess}
      ''
      + optionalString (authTokens != "") ''
        NTFY_AUTH_TOKENS=${authTokens}
      '';

    virtualisation.oci-containers.containers.ntfy = {
      image = imageLib.renderImage cfg.image;
      # The image has an ENTRYPOINT of `ntfy` and no CMD.
      cmd = ["serve"];
      environment = {
        NTFY_BASE_URL = cfg.baseUrl;
        NTFY_LISTEN_HTTP = ":${toString containerPort}";
        # Without this every client counts as the proxy's address for rate
        # limiting.
        NTFY_BEHIND_PROXY = "true";
        NTFY_CACHE_FILE = "/var/lib/ntfy/cache.db";
        # Declarative provisioning is silently skipped without an auth file.
        NTFY_AUTH_FILE = "/var/lib/ntfy/user.db";
        NTFY_AUTH_DEFAULT_ACCESS = "deny-all";
        # Clients are the phone app and webhooks; the web UI is surface
        # nobody uses.
        NTFY_WEB_ROOT = "disable";
      };
      environmentFiles = [config.sops.templates."ntfy-env".path];
      volumes = ["${cfg.baseDir}:/var/lib/ntfy"];
      ports = ["${cfg.bindAddress}:${toString cfg.port}:${toString containerPort}"];
      extraOptions =
        [
          "--network-alias=ntfy"
          "--user=${toString cfg.user.uid}:${toString cfg.user.gid}"
          "--memory=${cfg.memoryLimit}"
        ]
        ++ (map (n: "--network=${ociLib.networkName n}") cfg.networks)
        ++ imageLib.mkImageLabels {
          module = "ntfy";
          inherit (cfg) image;
        };
      log-driver = "journald";
    };

    systemd.services."podman-ntfy" = mkMerge [
      (ociLib.mkServiceConfig {
        inherit (cfg) networks;
        sopsTemplates = ["ntfy-env"];
      })
      {
        serviceConfig.ExecStartPre = [
          "+${pkgs.coreutils}/bin/install -d -o ${toString cfg.user.uid} -g ${toString cfg.user.gid} -m 0750 ${cfg.baseDir}"
        ];
      }
    ];
  };
}
