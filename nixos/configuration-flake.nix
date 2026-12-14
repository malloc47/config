{
  lib,
  pkgs,
  config,
  ...
}:
{
  imports = [
    ../modules/settings.nix
  ];

  time.timeZone = "America/New_York";

  virtualisation.vmware.guest.enable = lib.mkIf (config.settings.vm) true;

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
  nixpkgs.overlays = [ (import ../pkgs/default.nix) ];

  environment.systemPackages =
    with pkgs;
    map lib.lowPrio [
      curl
      gitMinimal
      docker-compose
      exfat
      feh
      man-pages
      man-pages-posix
      dnsutils
      vim
      wget
      xkill
    ];

  documentation.enable = true;
  documentation.man.enable = true;
  documentation.dev.enable = true;

  environment.wordlist.enable = true;

  fonts.packages = with pkgs; [
    corefonts
    geosanslight
    inconsolata-unstable
    libertine
    libre-baskerville
    emacs-all-the-icons-fonts
    roboto-mono
    nerd-fonts.fira-code
    roboto-slab
  ];

  programs.zsh.enable = true;

  services.journald.settings.Journal.SystemMaxUse = "2G";

  users.users.root.openssh.authorizedKeys.keys = [
    (builtins.readFile (
      config.settings.sshKeys + "/${config.settings.profile}/${config.settings.sshKeyName}.pub"
    ))
  ];

}
