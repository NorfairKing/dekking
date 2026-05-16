{ lib, haskell, haskellPackages, rsync }:
{ exceptions ? [ ]
}:
pkg:

# Add a 'coverable' output to a package by plugging in the 'Dekking' plugin and
# outputting all the source files and '.coverables' files.

let
  # Inspired by:
  # https://github.com/mpickering/haskell-nix-plugin/blob/2553ab0ff24d0d5752295acb4cf8b1b9dbcb8c76/add-plugin.nix
  pluginOpts = builtins.map (e: "--exception=" + e) exceptions;
  # Build the plugin options.
  stringOpt = arg: "-fplugin-opt=Dekking.Plugin:${arg}";
  stringOpts = lib.concatStringsSep " " (builtins.map stringOpt pluginOpts);
in
(haskell.lib.overrideCabal pkg (old: {
  # Patch the .cabal file to add dekking-value as a build-depends.
  # This is necessary because the source transformation adds imports of
  # Dekking.ValueLevelAdapter, and we need dekking-value to be properly
  # registered as a dependency in the package database (package.conf).
  # Without this, downstream packages that link against the transformed
  # library will fail with undefined symbol errors for adaptValue.
  prePatch = (old.prePatch or "") + ''
    # Find the .cabal file
    cabalFile=$(find . -maxdepth 1 -name "*.cabal" | head -1)
    if [ -n "$cabalFile" ]; then
      echo "Adding dekking-value to build-depends in $cabalFile"
      # Add dekking-value to the library's build-depends section
      # We look for "build-depends:" and append dekking-value after the first dependency
      ${lib.getExe haskellPackages.cabal-fmt} -i "$cabalFile" 2>/dev/null || true
      sed -i 's/^  build-depends:/  build-depends:\n    dekking-value,/' "$cabalFile"
    fi
  '';
  # This is necessary to get the nixpkgs infrastructure to not pass in `pie` to `hardeningDisable`.
  # so that we don't get this error:
  # ```
  # ld.gold: error: dist/build/Paths_foobar.o: requires unsupported dynamic reloc 11; recompile with -fPIC
  # ```
  # I don't understand why, so please fill this in if you know why.
  enableStaticLibraries = false;
  buildFlags = (old.buildFlags or [ ]) ++ [
    # The '-fplugin' option is required to actually run the plugin at parse-time.
    "--ghc-option=-fplugin=Dekking.Plugin"
    # The '-plugin-package' flag is required for GHC to know in which haskell package to find the plugin with module name ${pluginName}
    # This works because we also add dekking to the 'buildDepends' below.
    "--ghc-option=-plugin-package=dekking-plugin"
    # Turn off warnings because the converted code may produce warnings and we
    # don't care about them.
    # Doing this from inside the plugin doesn't seem to work anymore as of GHC
    # 9.4 so we do it here instead.
    # [ref:TurningOffWarnings]
    "--ghc-option=-w"
    "--ghc-option=-Wwarn"
    # Here we pass the command-line options to the 'Dekking' plugin
    "--ghc-options=\"${stringOpts}\""
    # The -package option is required because the result of the plugin's
    # source-to-source transformation adds an import of
    # Dekking.ValueLevelAdapter that would not resolve otherwise, without the
    # build-depends in the to-cover haskell package's cabal file.
    "--ghc-option=-package=dekking-value"
    # Diagnostic: turn off optimization to test whether the "Entered absent arg"
    # crash is W/W related.
    "--ghc-option=-O0"
  ];
  buildDepends = (old.buildDepends or [ ]) ++ [
    haskellPackages.dekking-plugin
  ];
  # We use libraryHaskellDepends instead of buildDepends because that's what
  # cabal2nix generates, see default.nix in any of the package directories, but
  # I don't think it actually matters.
  libraryHaskellDepends = (old.libraryHaskellDepends or [ ]) ++ [
    haskellPackages.dekking-value
  ];
  # --exclude='*test/': Exclude test directories so we don't produce coverables for the test suite code
  # --include='*/': Include all other directories
  # --include='*.hs': Include Haskell source files
  # --include='*.hs.coverables': Include Haskell source files
  # --include='*.lhs': Include literate Haskell source files
  # --include='*.lhs.coverables': Include literate Haskell source files
  # --exclude='*': Exclude everything else
  postBuild = (old.postBuild or "") + ''
    mkdir -p $coverables
    ${rsync}/bin/rsync -am \
      --exclude='test/' \
      --include='*/' \
      --include='*.hs.coverables' \
      --include='*.lhs.coverables' \
      --exclude='*' \
      . $coverables
  '';
})).overrideAttrs
  (old: {
    outputs = (old.outputs or [ ]) ++ [ "coverables" ];
  })
