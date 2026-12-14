{
  config,
  lib,
  pkgs,
  ...
}:
with lib; let
  cfg = config.modules.services.yubikey;
in {
  options.modules.services.yubikey = {
    enable = mkEnableOption false;
    pinAtLogin = mkEnableOption ''
      requiring the key's FIDO2 PIN, not just a touch, in the `login` PAM
      stack: TTY logins and the greeter. The noctalia lock screen takes the
      password or the PIN in the same field, and passes only all-digit input
      to the key, so the PIN must be numeric. Other services (sudo, polkit)
      stay touch-only. Set the PIN on the key first
      (`ykman fido access change-pin`), or touch logins fall back to the
      password
    '';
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

    # A key that never leaves its port makes a touch alone enough for anyone
    # at the keyboard. Scoped to `login` because an attacker already inside
    # the unlocked session gains nothing from sudo prompting for a PIN too.
    security.pam.services.login.rules.auth.u2f.settings = mkIf cfg.pinAtLogin {
      pinverification = 1;
    };

    user.packages = with pkgs; [
      yubikey-manager
      yubikey-personalization
    ];
  };
}
