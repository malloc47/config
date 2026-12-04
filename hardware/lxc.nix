{
  config,
  lib,
  modulesPath,
  ...
}:

{
  imports = [
    "${modulesPath}/virtualisation/lxc-container.nix"
  ];

  # https://discourse.nixos.org/t/howto-setup-lxd-on-nixos-with-nixos-guest-using-unmanaged-bridge-network-interface/21591
  boot.isContainer = true;
  # command-not-found turns itself on when nixpkgs ships programs.sqlite
  # (channel tarballs); flake-sourced nixpkgs has none, and since 26.11 forcing
  # it on there fails evaluation.
  documentation.enable = true;
  environment.variables.NIX_REMOTE = lib.mkForce "";
  systemd.services."console-getty".enable = false;
  systemd.services."getty@".enable = false;

}
