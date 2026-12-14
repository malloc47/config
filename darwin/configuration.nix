{
  pkgs,
  pkgs-unstable,
  config,
  ...
}:

let
  # nixpkgs' roboto-mono (since 26.05) installs the family three times (static OTF,
  # static TTF, and variable fonts), so a lookup by family name has several
  # candidates per style and terminals can resolve a lighter face than
  # intended. 25.11 shipped only the static TTFs; install just those.
  robotoMonoStatic = pkgs.runCommand "roboto-mono-static-${pkgs.roboto-mono.version}" { } ''
    mkdir -p $out/share/fonts/truetype
    for f in ${pkgs.roboto-mono}/share/fonts/truetype/*.ttf; do
      case "$f" in
        *wght*) ;;
        *) cp "$f" $out/share/fonts/truetype/ ;;
      esac
    done
  '';
in
{
  imports = [
    ../modules/settings.nix
  ];

  environment.systemPackages = with pkgs; [
    curl
    docker-compose
    exfat
    feh
    gitMinimal
    man-pages
    man-pages-posix
    vim
    watch
    wget
  ];

  fonts.packages = with pkgs; [
    corefonts
    geosanslight
    inconsolata-unstable
    libertine
    libre-baskerville
    emacs-all-the-icons-fonts
    robotoMonoStatic
    nerd-fonts.fira-code
    roboto-slab
  ];

  nix.settings.experimental-features = [
    "nix-command"
    "flakes"
  ];

  # llm-agents.nix's binary cache, so codex & co. substitute instead of
  # compiling. Set at the daemon level: flake.nix's nixConfig only applies
  # when building this flake itself, not lab-config or work-config.
  nix.settings.extra-substituters = [ "https://cache.numtide.com" ];
  nix.settings.extra-trusted-public-keys = [
    "niks3.numtide.com-1:DTx8wZduET09hRmMtKdQDxNNthLQETkc/yaX7M4qK0g="
  ];

  nixpkgs.config = {
    allowUnfree = true;
    allowBroken = false;
    allowUnsupportedSystem = true;
  };
  nixpkgs.overlays = [
    (import ../pkgs/default.nix)
    # nix-homebrew expects Ruby 4 for Homebrew 5.1.x, but nixpkgs 25.11 does
    # not provide it yet.
    (_final: _prev: {
      ruby_4_0 = pkgs-unstable.ruby_4_0;
    })
    # macFUSE 5's headers (macfuse-stubs 5.x, since nixpkgs 26.11) enable
    # Darwin extensions by default, which change the getattr, readdir, and
    # statfs callback signatures. exfat 1.4.0 targets the portable libfuse3
    # API, so build it with the extensions off.
    (_final: prev: {
      exfat = prev.exfat.overrideAttrs (old: {
        env = (old.env or { }) // {
          NIX_CFLAGS_COMPILE = "-DFUSE_DARWIN_ENABLE_EXTENSIONS=0";
        };
      });
    })
  ];

  # services.karabiner-elements.enable = true;

  system = {
    keyboard = {
      enableKeyMapping = true;
      remapCapsLockToControl = true;
    };

    defaults = {
      NSGlobalDomain = {
        KeyRepeat = 2;
        InitialKeyRepeat = 25;
        ApplePressAndHoldEnabled = false;
        NSWindowShouldDragOnGesture = true;

        # Visual optimization
        NSAutomaticWindowAnimationsEnabled = false;
        NSScrollAnimationEnabled = false;
        NSWindowResizeTime = .001;
      };

      CustomUserPreferences = {
        NSGlobalDomain = {
          NSBrowserColumnAnimationSpeedMultiplier = 0.0;
          NSScrollViewRubberbanding = 0;
          QLPanelAnimationDuration = 0.0;
          NSDocumentRevisionsWindowTransformAnimation = false;
          NSToolbarFullScreenAnimationDuration = 0.0;
        };

        # Run ./keyboard-to-nix.sh to snapshot current keyboard settings
        "com.apple.symbolichotkeys" = (import ../darwin/keyboard.nix);

        "org.nixos.xquartz.X11" = {
          enable_render_extension = 1;
          no_auth = true;
          nolisten_tcp = false;
        };
        "org.xquartz.X11" = {
          enable_render_extension = 1;
          no_auth = true;
          nolisten_tcp = false;
        };

        "com.apple.finder".DisableAllAnimations = true;

        "com.apple.dock" = {
          springboard-show-duration = 0.0;
          springboard-hide-duration = 0.0;
          springboard-page-duration = 0.0;
        };
      };

      dock = {
        mru-spaces = false;
        expose-group-apps = true;

        # Disable animations
        autohide-time-modifier = 0.0;
        autohide-delay = 0.0;
        expose-animation-duration = 0.0;
        mineffect = "scale";
      };

    };

    activationScripts.extraActivation.text =
      let
        user = config.settings.username;
      in
      ''
        # These initializations may not be needed, but waiting until something blows up to confirm
        # sudo -u ${user} -- plutil -insert 'Window Settings' -json '{}' /Users/${user}/Library/Preferences/com.apple.Terminal.plist > /dev/null 2>&1 || true
        # sudo -u ${user} -- plutil -insert 'Window Settings'.Basic -json '{}' /Users/${user}/Library/Preferences/com.apple.Terminal.plist > /dev/null 2>&1 || true
        sudo -u ${user} -- plutil -replace 'Window Settings'.Basic.useOptionAsMetaKey -bool YES /Users/${user}/Library/Preferences/com.apple.Terminal.plist
        sudo -u ${user} -- plutil -replace 'Window Settings'.Basic.shellExitAction -integer 1 /Users/${user}/Library/Preferences/com.apple.Terminal.plist
        sudo -u ${user} -- defaults write com.apple.Terminal "Default Window Settings" -string "Basic"
      '';
  };

  security.pam.services.sudo_local.touchIdAuth = true;
}
