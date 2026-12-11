(final: prev: {
  albert = prev.callPackage albert/default.nix { };
  autoraise = prev.callPackage autoraise/default.nix { };
  geosanslight = prev.callPackage geosanslight/default.nix { };
  inconsolata-unstable = prev.callPackage inconsolata-unstable/default.nix { };
  aws-okta = prev.callPackage aws-okta/default.nix { };
  term-do = prev.callPackage term-do/default.nix { };
  carve = prev.callPackage carve/default.nix { };
  swipe-aerospace = prev.callPackage swipe-aerospace/default.nix { };
  workmux = prev.callPackage workmux/default.nix { };
  worktrunk = prev.callPackage worktrunk/default.nix { };
  pertmux = prev.callPackage pertmux/default.nix { };
  clipaste = prev.callPackage clipaste/default.nix { };
  clipssh = prev.callPackage clipssh/default.nix { };
  claude-history = prev.callPackage claude-history/default.nix { };
  tramp-rpc-server = prev.callPackage tramp-rpc-server/default.nix { };
  karakeep-extension = prev.callPackage karakeep-extension/default.nix { };
  # Overrides nixpkgs' mosh, so pass the previous one explicitly (callPackage
  # would resolve `mosh` to this attribute and recurse).
  mosh = prev.callPackage mosh/default.nix { inherit (prev) mosh; };
})
