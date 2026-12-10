{
  config,
  pkgs,
  pkgs-unstable,
  ...
}:
let
  mod = "alt";
  # AeroSpace from github.com/malloc47/AeroSpace (branch jw/v0.21.3-Beta):
  # the upstream release plus fixes for the focus race after closing a
  # window (nikitabobko/AeroSpace#1097), which isn't fixed upstream yet.
  # The fork's CI builds the zip with upstream's release script, so only
  # the version and src change. Each fork release is signed to run
  # locally, so its Accessibility permission has to be granted again.
  pkgs-aerospace = pkgs-unstable.aerospace.overrideAttrs (
    finalAttrs: _old: {
      version = "0.21.3-Beta-jw.1";
      src = pkgs.fetchzip {
        url = "https://github.com/malloc47/AeroSpace/releases/download/v${finalAttrs.version}/AeroSpace-v${finalAttrs.version}.zip";
        hash = "sha256-34saGFyvhy8LgB+Tv8F+whwTmmPM8LAlZjaO6NPxnX0=";
      };
    }
  );
in
with pkgs.lib;
{
  imports = [
    ../modules/settings.nix
  ];

  home.packages = with pkgs; [
    # albert
    autoraise
    flameshot
    swipe-aerospace
  ];

  launchd.agents.autoraise = {
    enable = true;
    config = {
      ProgramArguments = [
        "${pkgs.autoraise}/bin/autoraise"
        "-delay"
        "0"
        "-focusDelay"
        "1"
        "-mouseDelta"
        "0.5"
      ];
      ProcessType = "Interactive";
      KeepAlive = {
        SuccessfulExit = true;
      };
      RunAtLoad = true;
    };
  };

  programs.aerospace = {
    enable = true;
    package = pkgs-aerospace;
    launchd.enable = true;
    settings = {
      enable-normalization-flatten-containers = true;
      enable-normalization-opposite-orientation-for-nested-containers = true;
      default-root-container-layout = "tiles";
      default-root-container-orientation = "auto";
      automatically-unhide-macos-hidden-apps = true;

      mode.main.binding = {
        # Ghostty is installed via Homebrew cask (darwin/homebrew.nix), not nix
        # (nixpkgs ghostty requires wayland and doesn't build on darwin).
        "${mod}-enter" = "exec-and-forget /Applications/Ghostty.app/Contents/MacOS/ghostty";
        "${mod}-shift-n" = ''
          exec-and-forget osascript -e '
                    tell app "Terminal"
                      activate
                      do script "sudo darwin-rebuild switch; read -s -k \\?COMPLETE ; exit"
                    end tell'
        '';
        "${mod}-n" = "exec-and-forget open -na \"Google Chrome\" --args --new-window";
        "${mod}-shift-e" = "exec-and-forget ${pkgs.emacs}/bin/emacsclient -c -e \"(x-focus-frame nil)\"";
        # Switch to the homebrew Albert for now
        "${mod}-o" = "exec-and-forget /Applications/Albert.app/Contents/MacOS/Albert show \"clipboard \"";
        "${mod}-p" = "exec-and-forget /Applications/Albert.app/Contents/MacOS/Albert show \"apps \"";
        # "${mod}-o" = "exec-and-forget ${pkgs.albert}/bin/albert show \"clipboard \"";
        # "${mod}-p" = "exec-and-forget ${pkgs.albert}/bin/albert show \"apps \"";
        "${mod}-h" = "focus left";
        "${mod}-j" = "focus down";
        "${mod}-k" = "focus up";
        "${mod}-l" = "focus right";
        "${mod}-shift-h" = "move left";
        "${mod}-shift-j" = "move down";
        "${mod}-shift-k" = "move up";
        "${mod}-shift-l" = "move right";
        "${mod}-shift-ctrl-h" = "join-with left";
        "${mod}-shift-ctrl-j" = "join-with down";
        "${mod}-shift-ctrl-k" = "join-with up";
        "${mod}-shift-ctrl-l" = "join-with right";
        "${mod}-space" = "layout tiles accordion";
        "${mod}-shift-space" = "layout vertical horizontal";
        "${mod}-f" = [
          "layout floating tiling"
          ''
            exec-and-forget osascript -e '
              set windowTitle to ""
              tell application "System Events" to tell (first process whose frontmost is true) to set windowTitle to name of window 1
              if (windowTitle is not equal to "Zoom Meeting") then
                error number -128
              end if
              tell application "System Events"
                tell process "zoom.us"
                  click menu item "Keep on top" of menu 1 of menu bar item "Meeting" of menu bar 1
                end tell
              end tell'
          ''
        ];
        "${mod}-shift-f" = "fullscreen";
        "${mod}-shift-ctrl-cmd-l" = "exec-and-forget pmset displaysleepnow";
        # "${mod}-backtick" = "workspace 1";
        "${mod}-1" = "workspace 1";
        "${mod}-2" = "workspace 2";
        "${mod}-3" = "workspace 3";
        "${mod}-4" = "workspace 4";
        "${mod}-5" = "workspace 5";
        "${mod}-6" = "workspace 6";
        "${mod}-7" = "workspace 7";
        "${mod}-8" = "workspace 8";
        "${mod}-9" = "workspace 9";
        "${mod}-0" = "workspace 10";
        "${mod}-shift-1" = "move-node-to-workspace 1";
        "${mod}-shift-2" = "move-node-to-workspace 2";
        "${mod}-shift-3" = "move-node-to-workspace 3";
        "${mod}-shift-4" = "move-node-to-workspace 4";
        "${mod}-shift-5" = "move-node-to-workspace 5";
        "${mod}-shift-6" = "move-node-to-workspace 6";
        "${mod}-shift-7" = "move-node-to-workspace 7";
        "${mod}-shift-8" = "move-node-to-workspace 8";
        "${mod}-shift-9" = "move-node-to-workspace 9";
        "${mod}-shift-0" = "move-node-to-workspace 10";
        "${mod}-tab" = "workspace-back-and-forth";
        "${mod}-shift-equal" = "balance-sizes";
        "${mod}-minus" = "workspace prev";
        "${mod}-equal" = "workspace next";
        "${mod}-shift-c" = "close";
        "${mod}-r" = "mode resize";
        "${mod}-esc" = [
          "mode vm"
          "exec-and-forget ssh jwaggoner@localhost -p 2222 'i3-msg -s /run/user/*/i3/ipc-socket*  mode default'"
        ];
        "${mod}-shift-x" = "exec-and-forget ${pkgs.flameshot}/bin/flameshot gui";
      };

      mode.resize.binding = {
        h = "resize width -150";
        j = "resize height +150";
        k = "resize height -150";
        l = "resize width +150";
        enter = "mode main";
        esc = "mode main";
      };

      # on-focus-changed = [
      #   "exec-and-forget ${config.home.homeDirectory}/bin/aerospace-focus"
      # ];

      # Free all the keybindings for the vm
      mode.vm.binding = {
        "${mod}-backtick" = "workspace 1";
        "${mod}-minus" = "workspace prev";
        "${mod}-equal" = "workspace next";
        "${mod}-esc" = [
          "mode main"
          "exec-and-forget ssh jwaggoner@localhost -p 2222 'i3-msg -s /run/user/*/i3/ipc-socket*  mode window'"
        ];
      };

      # on-window-detected = [{
      #     "if".app-id = "com.vmware.fusion";
      #     check-further-callbacks = false;
      #     run = ["move-node-to-workspace 2"];
      #   }
      # ];

      on-window-detected = [
        {
          "if".app-id = "org.flameshot";
          run = [ "layout floating" ];
        }
      ];

      gaps = {
        inner.horizontal = 20;
        inner.vertical = 20;
        outer.left = 10;
        outer.bottom = 10;
        outer.top = 5;
        outer.right = 10;
      };
      workspace-to-monitor-force-assignment = {
        "1" = "main";
        "2" = "main";
        "3" = "main";
        "4" = "main";
        "5" = "main";
        "6" = "main";
        "7" = "main";
        "8" = "main";
        "9" = "main";
        "10" = "main";
      };
    };
  };

  home.file."bin/aerospace-focus" = {
    target = "bin/aerospace-focus";
    executable = true;
    text = ''
      #!/usr/bin/env bash
      focused () {
        echo $(${pkgs-aerospace}/bin/aerospace list-windows --focused --format "%{app-bundle-id}")
      }
      if [[ "$(focused)" == "com.vmware.fusion" ]]; then
        sendkeys --targeted --no-activate --initial-delay 0 --application-name "VMWare Fusion" -c '<c:g:command>'
      #else
      #    ${pkgs-aerospace}/bin/aerospace mode main
      fi
    '';
  };

  services.jankyborders = {
    enable = true;
    settings = {
      hidpi = true;
      active_color = "0xffd33682"; # match I3 color
      width = 10.0;
    };
  };

  launchd.agents.swipe-aerospace = {
    enable = true;
    config = {
      ProgramArguments = [
        "${pkgs.swipe-aerospace}/Applications/SwipeAeroSpace.app/Contents/MacOS/SwipeAeroSpace"
      ];
      ProcessType = "Interactive";
      KeepAlive = {
        SuccessfulExit = true;
      };
      RunAtLoad = true;
    };
  };

  targets.darwin.defaults = {
    "club.mediosz.SwipeAeroSpace" = {
      "skip-empty" = 1;
      fingers = "Three";
      threshold = 0.3;
    };
  };

  home.file."Library/Preferences/albert/config" = {
    target = "Library/Preferences/albert/config";
    source = ./. + "/../home/albert.conf";
  };

  launchd.agents.albert = {
    enable = true;
    config = {
      ProgramArguments = [
        # "${pkgs.albert}/Applications/Albert.app/Contents/MacOS/Albert"
        "/Applications/Albert.app/Contents/MacOS/Albert"
      ];
      ProcessType = "Interactive";
      KeepAlive = {
        SuccessfulExit = true;
      };
      RunAtLoad = true;
    };
  };

  launchd.agents.flameshot = {
    enable = true;
    config = {
      ProgramArguments = [ "${pkgs.flameshot}/bin/flameshot" ];
      ProcessType = "Interactive";
      KeepAlive = {
        SuccessfulExit = true;
      };
      RunAtLoad = true;
    };
  };

  xdg.configFile."flameshot/flameshot.ini".text = ''
    [General]
    disabledTrayIcon=true
    useJpgForClipboard=true
    savePath=${config.home.homeDirectory}/Downloads

    [Shortcuts]
    SCREENSHOT_HISTORY=
    TAKE_SCREENSHOT=
  '';

  xdg.configFile."karabiner/karabiner.json".source = ./karabiner.json;

  ## This is not yet available in 25.05
  #programs.sketchybar = {
  #  enable = true;
  #};

}
