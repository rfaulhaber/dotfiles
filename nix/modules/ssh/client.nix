{
  config,
  lib,
  pkgs,
  isDarwin,
  ...
}: let
  inherit (lib) mkOption types mkIf optional optionalAttrs mapAttrs;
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

    deployAgent.enable = mkOption {
      description = ''
        If true, run a dedicated ssh-agent holding only the janus deploy
        key and forward it to janus, restoring pam_ssh_agent_auth sudo
        there without exposing the fleet agent. Runs as a systemd user
        unit on Linux and a launchd user agent on macOS.
      '';
      type = types.bool;
      default = false;
    };
  };

  config = let
    deployAgentSocket = "${cfg.sshPath}/janus-deploy.sock";
    deployAgentKey = "${cfg.sshPath}/id_janus_deploy";
    deployForward = optionalAttrs cfg.deployAgent.enable {
      ForwardAgent = deployAgentSocket;
    };
    hostKeys = import ./host-keys.nix;
    inherit (import ./fleet.nix) netbirdName;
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
      }
      // identityFile cfg.identities.fleet;
    lanAlias = name: fleetAlias name fleet.${name}.address // {ForwardAgent = true;};
    netbirdAlias = name: fleetAlias name (netbirdName name) // {ForwardAgent = true;};
  in
    mkIf cfg.enable ({
        programs.ssh.knownHosts =
          mapAttrs (name: host: {
            hostNames =
              map (h: "[${h}]:${toString host.port}")
              (optional (host.address != null) host.address ++ [(netbirdName name)]);
            publicKey = hostKeys.${name};
          })
          fleet;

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

            # The fleet agent is never forwarded to janus: it terminates
            # untrusted internet traffic, so root there could use a forwarded
            # agent socket as a signing oracle against every host that trusts
            # these keys. With deployAgent enabled we instead forward a
            # dedicated agent holding only the janus deploy key, giving
            # pam_ssh_agent_auth a key to challenge for sudo while the socket
            # grants nothing janus's root doesn't already have.
            #
            # janus accepts no SSH on its public address; if the overlay is
            # down, the provider's web console is the way in.
            "janus" = fleetAlias "janus" (netbirdName "janus") // deployForward;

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
        systemd.user.services.janus-deploy-agent = mkIf cfg.deployAgent.enable {
          description = "Scoped ssh-agent for janus deploy sudo";
          wantedBy = ["default.target"];
          unitConfig = {
            ConditionUser = "!@system";
            ConditionPathExists = deployAgentKey;
          };
          serviceConfig = {
            Type = "forking";
            Environment = "SSH_AUTH_SOCK=${deployAgentSocket}";
            ExecStartPre = "${pkgs.coreutils}/bin/rm -f ${deployAgentSocket}";
            ExecStart = "${pkgs.openssh}/bin/ssh-agent -a ${deployAgentSocket}";
            # The deploy key is deliberately passphrase-less so this add is
            # non-interactive; its only authority is login/sudo on janus,
            # and hyperion compromise already yields the primary agent.
            ExecStartPost = "${pkgs.openssh}/bin/ssh-add ${deployAgentKey}";
            StandardOutput = "null";
            Restart = "on-failure";
            SuccessExitStatus = "0 2";
          };
        };
      }
      // optionalAttrs isDarwin {
        launchd.user.agents.janus-deploy-agent = mkIf cfg.deployAgent.enable {
          serviceConfig = {
            Label = "com.user.janus-deploy-agent";
            # launchd needs a job that stays in the foreground. In command
            # mode ssh-agent execs its command as that job and serves the
            # socket from a child that exits once the command does, so the
            # script re-enters itself as the command to load the key and hold.
            ProgramArguments = [
              (lib.getExe (pkgs.writeShellApplication {
                name = "janus-deploy-agent";
                runtimeInputs = [pkgs.openssh pkgs.coreutils];
                text = ''
                  if [ "''${1:-}" = hold ]; then
                    ssh-add "${deployAgentKey}"
                    exec sleep infinity
                  fi
                  [ -f "${deployAgentKey}" ] || exit 0
                  rm -f "${deployAgentSocket}"
                  exec ssh-agent -a "${deployAgentSocket}" "$0" hold
                '';
              }))
            ];
            RunAtLoad = true;
            KeepAlive = {SuccessfulExit = false;};
            StandardErrorPath = "/tmp/janus-deploy-agent.err";
          };
        };
      });
}
