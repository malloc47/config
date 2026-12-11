# Karakeep's browser extension, built from the same source as the server in
# nixpkgs (so it always speaks the server's API) with local patches. Load the
# output in Chrome with "Load unpacked" (see home/modules/karakeep-extension.nix).
{
  lib,
  stdenv,
  karakeep,
  nodejs,
  pnpm_11,
  pnpmConfigHook,
}:

stdenv.mkDerivation {
  pname = "karakeep-extension";
  inherit (karakeep) version src pnpmDeps;
  # Install only the extension and the workspace packages it imports.
  pnpmWorkspaces = [ "@karakeep/browser-extension..." ];

  patches =
    karakeep.patches
    ++ map (p: ./patches + "/${p}") (
      lib.filter (lib.hasSuffix ".patch") (lib.attrNames (builtins.readDir ./patches))
    );

  postPatch = ''
    substituteInPlace package.json \
      --replace-fail '"prepare": "husky",' ""
  '';

  nativeBuildInputs = [
    nodejs
    pnpmConfigHook
    pnpm_11
  ];

  buildPhase = ''
    runHook preBuild
    pnpm --dir apps/browser-extension run build
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    cp -r apps/browser-extension/dist $out
    runHook postInstall
  '';

  meta = {
    description = "Karakeep browser extension with local patches";
    homepage = "https://github.com/karakeep-app/karakeep";
    license = lib.licenses.agpl3Only;
    platforms = lib.platforms.all;
  };
}
