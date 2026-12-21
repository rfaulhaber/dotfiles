{
  config,
  lib,
  pkgs,
  isLinux,
  isDarwin,
  ...
}: let
  inherit (lib) mkEnableOption mkIf optionalAttrs optionals;
  cfg = config.modules.services.gpg;
in {
  options.modules.services.gpg = {
    enable = mkEnableOption false;
  };

  # Unlocking on Linux runs through pinentry, not through any gpg component of
  # the keyring — gnome-keyring has not had one for years. pinentry-gnome3 links
  # libsecret, so when gpg-agent hands it SETKEYINFO it looks the passphrase up
  # in the Secret Service under schema org.gnupg.Passphrase, keyed by the
  # cache-mode-prefixed keyinfo ("n/<keygrip>", "s/<keygrip>" for ssh). A hit is
  # returned with no dialog, which is why unlocking the keyring is what stops
  # the prompts. gnome-keyring serves that Secret Service, so it is required
  # here rather than merely a desktop nicety.
  #
  # Nothing else is needed: the dbus registrations for gnome-keyring and gcr
  # come from services.gnome.gnome-keyring and from the nixpkgs gnupg module
  # (which adds gcr for any gnome3-flavored pinentry), and that same module
  # already sets security.pam.services.login.enableGnomeKeyring.
  #
  # On Linux the SSH agent is gcr-ssh-agent, which gnome-keyring enables by
  # default, rather than gpg-agent: gpg-agent's ssh emulation refuses
  # mldsa44-ed25519 keys. gcr wraps OpenSSH's own ssh-agent and keeps key
  # passphrases in the same keyring. nixpkgs starts it but leaves
  # SSH_AUTH_SOCK to the desktop session, so it is exported here.
  config = mkIf cfg.enable ({
      programs.gnupg.agent =
        {
          enable = true;
          enableSSHSupport = isDarwin;
        }
        // optionalAttrs isLinux {
          enableBrowserSocket = true;
          pinentryPackage = pkgs.pinentry-gnome3;
        };

      # somehow, for some reason, programs.gnupg.agent.enable does not imply a gpg installation on darwin
      user.packages = optionals isDarwin [
        pkgs.gnupg
        pkgs.pinentry_mac
      ];

      home.file.gpgconf = mkIf isDarwin {
        text = "pinentry-program /etc/profiles/per-user/${config.user.name}/bin/pinentry-mac";
        target = "${config.user.home}/.gnupg/gpg-agent.conf";
      };

      # pcscd (enabled by the yubikey module, and what ykman talks to) claims
      # the YubiKey's CCID interface whenever it is running. scdaemon's own
      # CCID driver then fails to open the device and does not fall back to
      # PC/SC, so gpg reports "Card not present".
      #
      # Don't add pcsc-shared: it turns off scdaemon's PIN cache, so every
      # signature asks for the PIN again. ykman doesn't need it, because it
      # kills scdaemon when it can't open the card and gpg starts a new one.
      home.file.scdaemonConf = mkIf isLinux {
        text = ''
          disable-ccid
        '';
        target = "${config.user.home}/.gnupg/scdaemon.conf";
      };
    }
    # merged inside the mkIf call, not onto its result: `mkIf c {...} // {...}`
    # yields {_type="if"; condition; content;} plus stray keys that
    # dischargeProperties never reads, so the extra attrs vanish silently.
    // optionalAttrs isLinux {
      services.gnome.gnome-keyring.enable = true;
      environment.extraInit = mkIf config.services.gnome.gcr-ssh-agent.enable ''
        if [ -z "$SSH_AUTH_SOCK" ] && [ -n "$XDG_RUNTIME_DIR" ]; then
          export SSH_AUTH_SOCK="$XDG_RUNTIME_DIR/gcr/ssh"
        fi
      '';
    });
}
