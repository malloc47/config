{
  config,
  pkgs,
  lib,
  ...
}:
let
  inherit (pkgs) stdenv;
in
{
  imports = [
    ../../modules/settings.nix
  ];

  config = {
    users.users.${config.settings.username} = (
      {
        createHome = true;
        home =
          "/" + (if (stdenv.hostPlatform.isDarwin) then "Users" else "home") + "/" + config.settings.username;
        description = "Jarrell Waggoner";
        openssh.authorizedKeys.keys = [
          (builtins.readFile (
            config.settings.sshKeys + "/${config.settings.profile}/${config.settings.sshKeyName}.pub"
          ))
        ];
        shell = pkgs.zsh;
      }
      // lib.optionalAttrs (!stdenv.hostPlatform.isDarwin) {
        uid = 1000;
        isNormalUser = true;
        extraGroups = config.settings.extraGroups;
      }
    );

    settings.extraGroups = [ "wheel" ];
    nix.settings.trusted-users = [ "@wheel" ];

    security.sudo =
      { } // lib.optionalAttrs (!stdenv.hostPlatform.isDarwin) { wheelNeedsPassword = false; };
  };
}
