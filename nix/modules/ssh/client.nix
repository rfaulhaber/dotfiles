{
  config,
  lib,
  pkgs,
  isDarwin,
  ...
}: let
  inherit (lib) mkOption types mkIf optional optionalAttrs listToAttrs concatLists mapAttrsToList imap0;
  cfg = config.modules.services.ssh.client;
in {
  options.modules.services.ssh.client = {
    enable = mkOption {
      description = "If true, enables SSH client.";
      type = types.bool;
      default = false;
    };

    sshPath = mkOption {
      description = "Path to SSH directory.";
      type = types.either types.str types.path;
      default = "${config.user.home}/.ssh";
      apply = builtins.toString;
    };

    # ssh_config accumulates IdentityFile across every matching Host block and
    # the "*" block is written last, so the fleet and forge keys are offered
    # before the default one rather than instead of it.
    identities = {
      default = mkOption {
        description = "Key file under sshPath offered to every host, after any more specific key below.";
        type = types.str;
        default = "id_host";
      };

      fleet = mkOption {
        description = "Key file under sshPath offered first to fleet hosts. Null offers only the default.";
        type = types.nullOr types.str;
        default = null;
      };

      forge = mkOption {
        description = "Key file under sshPath offered first to git forges. Null offers only the default.";
        type = types.nullOr types.str;
        default = null;
      };
    };

    sudoAgent.enable = mkOption {
      description = ''
        If true, run a dedicated ssh-agent holding only id_janus_deploy, a
        key spokes trust for pam_ssh_agent_auth sudo but not for login, and
        forward it to every fleet host in place of the login agent. Runs as
        a systemd user unit on Linux and a launchd user agent on macOS.
      '';
      type = types.bool;
      default = false;
    };
  };

  config = let
    sudoAgentSocket = "${cfg.sshPath}/sudo-agent.sock";
    sudoAgentKey = "${cfg.sshPath}/id_janus_deploy";
    # The login agent is never forwarded: root on a spoke could use it as a
    # signing oracle to log into every other host that trusts these keys.
    # The sudo agent's key grants sudo only to someone already logged in, so
    # forwarding it gives root nothing it doesn't already have.
    sudoForward = optionalAttrs cfg.sudoAgent.enable {
      ForwardAgent = sudoAgentSocket;
    };
    hostKeys = import ./host-keys.nix;
    inherit (import ./fleet.nix) netbirdName hostKeyAlgorithms;
    fleet = (import ./fleet.nix).hosts;
    identityFile = file:
      optionalAttrs (file != null) {IdentityFile = "${cfg.sshPath}/${file}";};
    forgeIdentity = identityFile cfg.identities.forge;
    # An unknown or changed host key fails outright instead of prompting: a
    # prompt accepted for an impostor would hand it the forwarded agent.
    fleetAlias = name: hostName:
      {
        HostName = hostName;
        User = config.user.name;
        Port = fleet.${name}.port;
        StrictHostKeyChecking = "yes";
        HostKeyAlgorithms = hostKeyAlgorithms;
      }
      // identityFile cfg.identities.fleet;
    lanAlias = name: fleetAlias name fleet.${name}.address // sudoForward;
    netbirdAlias = name: fleetAlias name (netbirdName name) // sudoForward;
  in
    mkIf cfg.enable ({
        # knownHosts takes one key per entry, so each pinned key gets its own.
        # Name by position, not key type: during a rotation the old and new
        # keys share a type, and a type-based name would keep only one.
        programs.ssh.knownHosts = listToAttrs (concatLists (mapAttrsToList (name: host:
            imap0 (i: key: {
              name = "${name}-${toString i}";
              value = {
                hostNames =
                  map (h: "[${h}]:${toString host.port}")
                  (optional (host.address != null) host.address ++ [(netbirdName name)]);
                publicKey = key;
              };
            })
            hostKeys.${name})
          fleet));

        home.programs.ssh = {
          enable = true;
          enableDefaultConfig = false;

          settings = let
            mkLocalHostname = n: "192.168.0.${n}";
            defaultIdentityFile = "${cfg.sshPath}/${cfg.identities.default}";
          in {
            "*" =
              {
                IdentitiesOnly = true;
                IdentityFile = defaultIdentityFile;
                HashKnownHosts = true;
                AddKeysToAgent = "yes";

                # home-manager's programs.ssh default configuration
                ForwardAgent = false;
                Compression = false;
                ServerAliveInterval = 0;
                ServerAliveCountMax = 3;
                UserKnownHostsFile = "~/.ssh/known_hosts";
                ControlMaster = "no";
                ControlPath = "~/.ssh/master-%r@%n:%p";
                ControlPersist = "no";
              }
              // optionalAttrs isDarwin {
                # macOS: use Keychain for SSH key passphrases
                UseKeychain = "yes";
              };

            "atlas" = lanAlias "atlas";
            "atlas-netbird" = netbirdAlias "atlas";

            "github.com" =
              {
                HostName = "github.com";
                PreferredAuthentications = "publickey";
              }
              // forgeIdentity;

            "git.3679.space" =
              {
                HostName = "git.3679.space";
                Port = 3402;
                PreferredAuthentications = "publickey";
              }
              // forgeIdentity;

            "pallas" = lanAlias "pallas";
            "pallas-netbird" = netbirdAlias "pallas";

            "nix-installer" = {
              HostName = mkLocalHostname "190";
              User = "nixos";
              AddKeysToAgent = "yes";
            };

            # janus accepts no SSH on its public address; if the overlay is
            # down, the provider's web console is the way in.
            "janus" = netbirdAlias "janus";

            "hecate" = lanAlias "hecate";
            "hecate-netbird" = netbirdAlias "hecate";
            "vulcan" = lanAlias "vulcan";
            "vulcan-netbird" = netbirdAlias "vulcan";
            "prometheus" = lanAlias "prometheus";
            "prometheus-netbird" = netbirdAlias "prometheus";
          };
        };
      }
      // optionalAttrs (!isDarwin) {
        systemd.user.services.sudo-agent = mkIf cfg.sudoAgent.enable {
          description = "Scoped ssh-agent for fleet sudo";
          wantedBy = ["default.target"];
          unitConfig = {
            ConditionUser = "!@system";
            ConditionPathExists = sudoAgentKey;
          };
          serviceConfig = {
            Type = "forking";
            Environment = "SSH_AUTH_SOCK=${sudoAgentSocket}";
            ExecStartPre = "${pkgs.coreutils}/bin/rm -f ${sudoAgentSocket}";
            ExecStart = "${pkgs.openssh}/bin/ssh-agent -a ${sudoAgentSocket}";
            # The key is deliberately passphrase-less so this add is
            # non-interactive; its only authority is sudo for a session that
            # already logged in, and hub compromise already yields the login
            # agent.
            ExecStartPost = "${pkgs.openssh}/bin/ssh-add ${sudoAgentKey}";
            StandardOutput = "null";
            Restart = "on-failure";
            SuccessExitStatus = "0 2";
          };
        };
      }
      // optionalAttrs isDarwin {
        launchd.user.agents.sudo-agent = mkIf cfg.sudoAgent.enable {
          serviceConfig = {
            Label = "com.user.sudo-agent";
            # launchd needs a job that stays in the foreground. In command
            # mode ssh-agent execs its command as that job and serves the
            # socket from a child that exits once the command does, so the
            # script re-enters itself as the command to load the key and hold.
            ProgramArguments = [
              (lib.getExe (pkgs.writeShellApplication {
                name = "sudo-agent";
                runtimeInputs = [pkgs.openssh pkgs.coreutils];
                text = ''
                  if [ "''${1:-}" = hold ]; then
                    ssh-add "${sudoAgentKey}"
                    exec sleep infinity
                  fi
                  [ -f "${sudoAgentKey}" ] || exit 0
                  rm -f "${sudoAgentSocket}"
                  exec ssh-agent -a "${sudoAgentSocket}" "$0" hold
                '';
              }))
            ];
            RunAtLoad = true;
            KeepAlive = {SuccessfulExit = false;};
            StandardErrorPath = "/tmp/sudo-agent.err";
          };
        };
      });
}
