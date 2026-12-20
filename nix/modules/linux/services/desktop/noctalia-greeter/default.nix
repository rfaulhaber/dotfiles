{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
with lib;
let
  cfg = config.modules.desktop.noctalia-greeter;
  yubikey = config.modules.services.yubikey;
  pinLogin = yubikey.enable && yubikey.pinAtLogin;

  # greetd's auth is a bare `substack login`, which asks for the PIN first.
  # Under pinLogin it takes copies of login's rules instead, so the yubikey
  # module can reorder them here without touching TTY logins. `order` is a
  # default so that reordering wins; `args` is left to be derived from
  # `settings` again, since copying both would list every argument twice.
  copyRule = rule:
    {
      order = mkDefault rule.order;
    }
    // getAttrs ["enable" "control" "modulePath" "settings"] rule;

  # The greeter runs its own compositor and cannot read niri's config, so the
  # output geometry has to be restated in its own syntax. Derive it from the
  # niri outputs rather than duplicating coordinates that would drift apart.
  niriOutputs = config.modules.desktop.environment.niri.outputs;

  joinOutputs = f: concatStringsSep "; " (mapAttrsToList f niriOutputs);

  layout = joinOutputs (name: o: "${name}:${toString o.position.x},${toString o.position.y}");
  scales = joinOutputs (name: o: "${name}:${toString o.scale}");
  transforms = joinOutputs (name: _: "${name}:normal");

  # Bounding box of every output, which is what the greeter wants for its
  # virtual screen rather than a per-output size.
  spanFor = axis: dim:
    foldl' max 0 (mapAttrsToList (_: o: o.position.${axis} + o.mode.${dim}) niriOutputs);

  derivedSettings = {
    session.default = "niri";
    # Equivalent of tuigreet's --remember.
    user.default = config.user.name;
    # pam_u2f is `sufficient` and first in the auth stack, so PAM's opening
    # message is the FIDO touch cue and no password is ever requested. The
    # greeter still holds create_session — and therefore that cue — behind a
    # non-empty password field until empty submissions are permitted. With
    # pinAtLogin the field carries the password or the FIDO2 PIN instead,
    # which an empty submission can never satisfy.
    auth.allow_empty_password = yubikey.enable && !pinLogin;
    # Wallpaper is deliberately absent: any key here would shadow the
    # per-output images the shell syncs into the greeter's state dir. Font and
    # theme mode are absent too, because the greeter honors them here only
    # alongside a complete [appearance.palette]; with a builtin scheme the font
    # comes from the shell's sync.
    appearance = {
      scheme = config.modules.desktop.noctalia.theme.builtin;
      hide_logo = true;
      # A pinned scheme overrides any pick made on the login screen.
      scheme_selector_position = "hidden";
    };
    # The lock screen's time format, and the bar's date tooltip minus the year.
    clock = {
      time_format = "{:%I:%M %p}";
      date_format = "%A, %B %d";
    };
    output = {
      # The keys below already beat sync's layout; this also stops the synced
      # layout from filling in for any of them that niri leaves empty.
      use_synced_settings = false;
      inherit layout transforms scales;
      width = spanFor "x" "width";
      height = spanFor "y" "height";
    };
  };
in {
  imports = [inputs.noctalia-greeter.nixosModules.default];

  options.modules.desktop.noctalia-greeter = {
    enable = mkEnableOption false;
    settings = mkOption {
      description = ''
        Extra `greeter.toml` settings, merged over the session and output
        geometry derived from the niri output configuration.
      '';
      type = types.attrsOf types.anything;
      default = {};
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = config.modules.desktop.environment.niri.enable;
        message = "noctalia-greeter derives its output layout from the niri module";
      }
    ];

    nixpkgs.overlays = [inputs.noctalia-greeter.overlays.default];

    # The greeter discovers sessions by scanning the system path; with nothing
    # found it silently logs into /bin/sh. tuigreet never needed this because it
    # was handed `--cmd niri-session` directly.
    environment.pathsToLink = ["/share/wayland-sessions"];

    security.pam.services.greetd.rules.auth = mkIf pinLogin (
      {login.enable = false;}
      // mapAttrs (_: copyRule) config.security.pam.services.login.rules.auth
    );
    modules.services.yubikey.passwordOrPinServices = mkIf pinLogin ["greetd"];

    services.displayManager.noctalia-greeter = {
      enable = true;
      # The greeter answers only the first secret prompt with the typed input
      # and shows any later one as a fresh prompt; the patch hands the same
      # input to the PIN prompt that follows a failed password.
      package =
        if pinLogin
        then
          pkgs.noctalia-greeter.overrideAttrs (old: {
            patches = (old.patches or []) ++ [./reuse-secret-for-pin.patch];
          })
        else pkgs.noctalia-greeter;
      settings = recursiveUpdate derivedSettings cfg.settings;
      # Auto-sync fires on every wallpaper rotation, usually unattended, so
      # without this each one would raise an authentication prompt. The
      # upstream rule covers only the constrained `--sync` helper mode, so this
      # grants no general root access.
      passwordless-sync-users = optional config.modules.desktop.noctalia.enable config.user.name;
    };
  };
}
