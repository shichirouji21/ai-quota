# The nokori-meter package, built from the Haskell package set of the given
# nixpkgs. No import-from-derivation: the Haskell derivation is written out
# here, and the version is read from the cabal file, its only home.
{ pkgs }:
let
  lib = pkgs.lib;
  hp = pkgs.haskellPackages;
  root = ../.;

  cabalFile = builtins.readFile ../nokori-meter.cabal;
  version = builtins.head (builtins.match ".*\nversion:[ ]*([0-9.]+)\n.*" cabalFile);

  src = lib.cleanSourceWith {
    src = root;
    filter = path: _type:
      let rel = lib.removePrefix (toString root + "/") (toString path);
      in builtins.elem rel [ "nokori-meter.cabal" "LICENSE" "README.md" "CHANGELOG.md" "docs" "src" "app" "test" "cbits" ]
        || lib.any (dir: lib.hasPrefix dir rel) [ "docs/" "src/" "app/" "test/" "cbits/" ];
  };

  # Haskell dependencies, shared with the development shell.
  libraryDeps = p: with p; [ aeson bytestring case-insensitive containers crypton crypton-connection crypton-x509-store directory filepath http-client http-client-tls http-types process scientific text time tls toml-parser tz unicode-transforms unix ];
  testDeps = p: with p; [ aeson crypton-x509-store directory filepath network process scientific tasty tasty-hunit tasty-quickcheck temporary tls unix ];

  # The library, the executable and the test suite. The test suite runs in
  # this build; the executable is linked without Haskell shared libraries,
  # so neither GHC nor its libraries are in the runtime closure.
  built = pkgs.haskell.lib.justStaticExecutables (hp.callPackage ({ mkDerivation }: mkDerivation {
    buildTools = [ pkgs.removeReferencesTo pkgs.makeBinaryWrapper ];
    pname = "nokori-meter";
    inherit version src;
    isLibrary = true;
    isExecutable = true;
    libraryHaskellDepends = [ hp.base ] ++ libraryDeps hp;
    executableHaskellDepends = [ hp.base ];
    testHaskellDepends = [ hp.base ] ++ libraryDeps hp ++ testDeps hp;
    doCheck = true;
    # Executable-level tests start the program built in this derivation.
    preCheck = ''
      export NOKORI_EXE="$PWD/dist/build/nokori/nokori"
    '';
    testFlags = [ "--color=never" ];
    # The zone database is compiled into the program. The tzdata library
    # still embeds its own store paths for a file loader nokori does not
    # use; they would pull GHC into the runtime closure. Then the program
    # is wrapped so that it trusts the pinned CA bundle by default
    # (SSL_CERT_FILE, when set, still comes first).
    postInstall = ''
      remove-references-to -t ${hp.tzdata} -t ${hp.tzdata.data} "$out/bin/nokori"
      wrapProgram "$out/bin/nokori" --set-default NOKORI_CA_BUNDLE "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt"
    '';
    description = "Remaining AI quota and personal spend for Codex, GitHub Copilot and Claude";
    homepage = "https://github.com/shichirouji21/nokori-meter";
    license = lib.licenses.mit;
    mainProgram = "nokori";
  }) { });

  # The executable-level tests run once more against the installed
  # program: wrapped, scrubbed and stripped as it is shipped.
  package = built.overrideAttrs (_: {
    doInstallCheck = true;
    installCheckPhase = ''
      runHook preInstallCheck
      # The builder's output is a terminal: without TERM=dumb the test
      # runner draws its result lines with terminal escapes.
      TERM=dumb NOKORI_EXE="$out/bin/nokori" ./dist/build/nokori-test/nokori-test --pattern '/executable/' --color=never
      runHook postInstallCheck
    '';
  });
in
{
  inherit package version;
  developmentGhc = hp.ghcWithPackages (p: libraryDeps p ++ testDeps p);
}
