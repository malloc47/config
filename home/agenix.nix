{ inputs }:
{ config, ... }:
{
  imports = [
    ../modules/settings.nix
    inputs.agenix.homeManagerModules.default
  ];

  # The key belongs in the home directory, put there by hand. The `personal`
  # input's copy is in the world-readable store: a fallback, until every host
  # has its own (agenix skips the ones that aren't there).
  age.identityPaths = [
    "${config.home.homeDirectory}/.config/age/keys.txt"
    "${inputs.personal}/age/${config.settings.profile}/keys.txt"
  ];
}
