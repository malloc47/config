{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.programs.karakeep-extension;
in
{
  options.programs.karakeep-extension = {
    enable = lib.mkEnableOption "the patched Karakeep browser extension (pkgs/karakeep-extension), for Chrome's \"Load unpacked\"";

    directory = lib.mkOption {
      type = lib.types.str;
      default = "${config.home.homeDirectory}/.local/share/karakeep-extension";
      description = ''
        Where the unpacked extension is put. Load this directory once in
        chrome://extensions (Developer mode, "Load unpacked"); after an update
        click the extension's reload button there.
      '';
    };
  };

  config = lib.mkIf cfg.enable {
    # A copy, not a symlink: Chrome resolves an unpacked extension's path, so a
    # link into the store would pin one build and break once it's collected.
    # Only replaced when the build changes, to leave a loaded copy alone.
    home.activation.karakeepExtension = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      src=${pkgs.karakeep-extension}
      dst=${lib.escapeShellArg cfg.directory}
      if [ "$(readlink "$dst.source" 2>/dev/null)" != "$src" ]; then
        run rm -rf "$dst"
        run mkdir -p "$(dirname "$dst")"
        run ${pkgs.coreutils}/bin/cp -r --no-preserve=mode "$src" "$dst"
        run ln -sfn "$src" "$dst.source"
        verboseEcho "Karakeep extension updated: reload it in chrome://extensions"
      fi
    '';
  };
}
