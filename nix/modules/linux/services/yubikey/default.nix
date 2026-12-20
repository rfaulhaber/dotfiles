{
  config,
  lib,
  pkgs,
  ...
}:
with lib;
let
  cfg = config.modules.services.yubikey;
  pinGated = cfg.enable && cfg.pinAtLogin;
  authRules = svc: config.security.pam.services.${svc}.rules.auth;

  # Gates pam_u2f on input shaped like this key's numeric PIN, so a mistyped
  # password is never spent against the PIN retry counter. pam_exec writes the
  # secret to stdin without a trailing newline; `read` keeps it intact. The
  # digits are spelled out because a UTF-8 locale lets `[0-9]` match
  # fullwidth and Arabic-Indic digits too.
  pinShaped = pkgs.writeShellScript "pam-pin-shaped" ''
    IFS= read -r -d "" secret || true
    [[ $secret =~ ^[0123456789]{4,63}$ ]]
  '';
in {
  options.modules.services.yubikey = {
    enable = mkEnableOption false;
    pinAtLogin = mkEnableOption ''
      requiring the key's FIDO2 PIN, not just a touch, in the `login` PAM
      stack and in {option}`passwordOrPinServices`. Those services take the
      password or the PIN in the same field and pass only all-digit input to
      the key, so the PIN must be numeric. Other services (sudo, polkit)
      stay touch-only. Set the PIN on the key first
      (`ykman fido access change-pin`), or touch logins fall back to the
      password
    '';

    passwordOrPinServices = mkOption {
      internal = true;
      type = types.listOf types.str;
      default = [];
      description = ''
        PAM services whose single field holds either the account password or
        the key's PIN, under {option}`pinAtLogin`. Each must already run
        pam_unix as its `unix` auth rule and must answer the PIN prompt that
        follows it with the same text. The password is tried first; a failure
        there costs no wait, because libpam applies the failure delay only
        when the whole stack fails.
      '';
    };
  };

  config = mkIf cfg.enable {
    services.udev.packages = with pkgs; [yubikey-personalization libu2f-host];
    services.pcscd.enable = true;

    security.pam.u2f = {
      enable = true;
      settings = {
        cue = true;
        openasuser = true;
        origin = "pam://yubi";
        # the setting in nixpkgs is "authFile" but the setting in the pam-u2f documentation is "authfile"
        # the former does not work while this does
        authfile = pkgs.writeText "u2f-mappings" (lib.concatStrings [
          config.user.name
          ":mEWrvBLxquMeVyb7wN0MQ5+qQobyMQDPm7EbSasf4O7obEgcngY40mq+Tq9gc/IIbIiLkA9p++7vGzb8k1mkpw==,T45SuFOGn+U+wiQ39BQ/xTG3oBHf1JjzEgckVt1mEItFjdDuPf3dHhqM71cylSfueOPh1Ox8x36mgfz0i+hV1g==,es256,+presence"
          ":dZHv9JRgYWuzXXTpFsayd23nkGlOF4WpiI7PomATSuki75VAA85A9boB6IFyCAXurwoCcPKIDbIHt5gHdlaTcw==,Jz34hI0hqZW4JY/NL0b5z9tn55tILOkUFyR3Gn4Xjp9ynqlFfu7yYmHpImUIgpPNdm6O4X3922b3Aezb/n18AA==,es256,+presence"
        ]);
      };
    };

    security.pam.services = mkMerge [
      # A key that never leaves its port makes a touch alone enough for anyone
      # at the keyboard. Scoped to `login` because an attacker already inside
      # the unlocked session gains nothing from sudo prompting for a PIN too.
      {
        login.rules.auth.u2f.settings = mkIf cfg.pinAtLogin {
          pinverification = 1;
        };
      }

      # The password first, then the same text as the key's PIN plus a touch.
      (mkIf pinGated (genAttrs cfg.passwordOrPinServices (svc: {
        rules.auth = {
          # pam_exec reports a failed check as PAM_SYSTEM_ERR, which a login
          # screen would show as "System error" after a mistyped password.
          # Skipping u2f lands on pam_deny instead, so the attempt fails as an
          # ordinary authentication failure.
          pin-shaped = {
            order = (authRules svc).unix.order + 25;
            control = "[success=ok default=1]";
            modulePath = "${config.security.pam.package}/lib/security/pam_exec.so";
            args = ["quiet" "quiet_log" "expose_authtok" "${pinShaped}"];
          };
          u2f = {
            order = (authRules svc).unix.order + 50;
            settings.pinverification = 1;
          };
        };
      })))
    ];

    # The pin-shaped rule's jump skips exactly one rule, so anything a future
    # nixpkgs inserts between it and pam_deny would be the rule skipped, and
    # u2f would see a non-PIN secret.
    assertions = optionals pinGated (map (svc: let
        auth = authRules svc;
      in {
        assertion = attrNames (filterAttrs (_: r: r.enable && r.order > auth.pin-shaped.order && r.order < auth.deny.order) auth) == ["u2f"];
        message = "PAM service ${svc}: u2f must be the only auth rule between pin-shaped and deny";
      })
      cfg.passwordOrPinServices);

    user.packages = with pkgs; [
      yubikey-manager
      yubikey-personalization
    ];
  };
}
