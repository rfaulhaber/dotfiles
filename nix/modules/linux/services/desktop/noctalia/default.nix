{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
with lib; let
  cfg = config.modules.desktop.noctalia;
  yubikey = config.modules.services.yubikey;

  # When the key wants its PIN, the lock screen gets a PAM service of its own:
  # the `login` stack asks for the PIN first, and the lock screen's single
  # text field would then have no way to reach the password.
  pinLock = yubikey.enable && yubikey.pinAtLogin;
  lockPamService = "noctalia-lock";
  lockAuth = config.security.pam.services.${lockPamService}.rules.auth;

  # Gates pam_u2f on input shaped like this key's numeric PIN, so a mistyped
  # password is never spent against the PIN retry counter. pam_exec writes the
  # secret to stdin without a trailing newline; `read` keeps it intact. The
  # digits are spelled out because a UTF-8 locale lets `[0-9]` match
  # fullwidth and Arabic-Indic digits too.
  pinShaped = pkgs.writeShellScript "noctalia-lock-pin-shaped" ''
    IFS= read -r -d "" secret || true
    [[ $secret =~ ^[0123456789]{4,63}$ ]]
  '';

  noctaliaSettings = import ./config.nix {
    inherit lib;
    inherit (config.modules.themes) font;
    inherit (cfg) networkInterface;
    builtinScheme = cfg.theme.builtin;
    greeterSync = config.modules.desktop.noctalia-greeter.enable;
    allowEmptyPassword = yubikey.enable && !yubikey.pinAtLogin;
    inherit (config.userInfo) location;
    idleBehavior = cfg.idle.behavior;
    lockscreenOutputs = attrNames config.modules.desktop.environment.niri.outputs;
    vpn = {
      inherit (config.modules.services.airvpn) enable profile;
    };
    llm = {
      inherit (config.modules.services.llama-server) enable;
    };
    ime = {
      inherit (config.modules.desktop.inputMethod) enable layoutInputMethod;
    };
    wallpaper = {
      inherit (cfg.wallpaper) enable;
      directory = config.modules.desktop.random-wallpaper.poolDir;
      tile = config.modules.desktop.random-wallpaper.enable;
    };
  };
in {
  options.modules.desktop.noctalia = {
    enable = mkEnableOption false;

    wallpaper.enable = lib.my.mkOptDesc types.bool false ''
      Let noctalia paint the wallpaper on its own background layer. awww is
      dropped, the random-wallpaper service drives noctalia over IPC instead,
      and the control center gains a tile that picks a new wallpaper for the
      focused monitor.
    '';

    theme.builtin = lib.my.mkOptDesc types.str "Tokyo-Night" ''
      noctalia builtin color scheme. The greeter ships the same builtins and
      mirrors this, so the login screen follows the shell's palette.
    '';

    networkInterface = lib.my.mkOptDesc types.str "" ''
      Interface the bar's network throughput widgets sample. Left empty, sysmon
      sums every non-loopback interface, so an overlay like netbird's wt0 is
      counted alongside the physical link it already egresses over.
    '';

    idle.behavior = mkOption {
      description = ''
        noctalia `[idle.behavior.*]` entries, keyed by behavior name. Keys
        beyond `action` and `timeout` (`enabled`, `locked_timeout`, `command`,
        `resume_command`) are forwarded verbatim. Declaring any entry replaces
        noctalia's built-in set; left empty, those defaults apply and every
        behavior is disabled.
      '';
      type = types.attrsOf (types.submodule {
        freeformType = types.attrsOf types.anything;
        # noctalia starts a declared entry from a blank record rather than the
        # same-named default, so a missing action or timeout makes it a silent
        # no-op instead of an error.
        options = {
          action = mkOption {
            description = "What the behavior does once its timeout elapses.";
            type = types.enum ["lock" "screen_off" "suspend" "lock_and_suspend" "command"];
          };
          timeout = mkOption {
            description = "Seconds without input before the action runs.";
            type = types.ints.positive;
          };
        };
      });
      default = {};
      example = literalExpression ''
        {
          lock = { enabled = true; action = "lock"; timeout = 600; };
          screen-off = { enabled = true; action = "screen_off"; timeout = 660; };
        }
      '';
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        # The pin-shaped rule's jump skips exactly one rule, so anything a
        # future nixpkgs inserts between it and pam_deny would be the rule
        # skipped, and u2f would see a non-PIN secret.
        assertion =
          !pinLock
          || attrNames (filterAttrs (_: r: r.enable && r.order > lockAuth.pin-shaped.order && r.order < lockAuth.deny.order) lockAuth) == ["u2f"];
        message = "PAM service ${lockPamService}: u2f must be the only auth rule between pin-shaped and deny";
      }
      {
        assertion = config.modules.desktop.environment.isWayland;
        message = "Must use noctalia with a wayland desktop";
      }
      {
        assertion = !config.modules.desktop.waybar.enable;
        message = "noctalia and waybar both claim the bar; enable only one";
      }
    ];

    nixpkgs.overlays = [inputs.noctalia.overlays.default];

    # home-manager ships programs.noctalia upstream now; importing
    # inputs.noctalia.homeModules.default alongside it double-declares the
    # option. Only the package still comes from the flake (via the overlay).
    home.programs.noctalia = {
      enable = true;
      # The PAM service is fixed at build time, and the helper otherwise
      # answers only the first secret prompt, which pam_unix takes below.
      package =
        if pinLock
        then
          pkgs.noctalia.overrideAttrs (old: {
            patches = (old.patches or []) ++ [./pam-helper-two-answers.patch];
            mesonFlags = (old.mesonFlags or []) ++ ["-Dpam_service=${lockPamService}"];
          })
        else pkgs.noctalia;
      systemd.enable = true;
      settings = noctaliaSettings;
    };

    # The password first, then the same text as the key's PIN plus a touch.
    # A PIN failing pam_unix on the way costs no wait: libpam applies the
    # failure delay only when the whole stack fails.
    security.pam.services.${lockPamService} = mkIf pinLock {
      rules.auth = {
        # pam_exec reports a failed check as PAM_SYSTEM_ERR, which the lock
        # screen would show as "System error" after a mistyped password.
        # Skipping u2f lands on pam_deny instead, so the attempt fails as an
        # ordinary authentication failure.
        pin-shaped = {
          order = lockAuth.unix.order + 25;
          control = "[success=ok default=1]";
          modulePath = "${config.security.pam.package}/lib/security/pam_exec.so";
          args = ["quiet" "quiet_log" "expose_authtok" "${pinShaped}"];
        };
        u2f = {
          order = lockAuth.unix.order + 50;
          settings.pinverification = 1;
        };
      };
    };
  };
}
