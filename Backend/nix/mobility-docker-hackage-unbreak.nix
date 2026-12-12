# Re-pin broken Hackage packages for mobility-docker shellFor IFD (beam-migrate / rider-app closure).
{ pkgs, lib }:
self: super:
let
  hl = pkgs.haskell.lib;
  # shellFor/jailbreak can pass -fuse_crypton without crypton-* in the configure package-db (run #47).
  cryptostoreNoCrypton =
    drv:
    hl.dontCheck (hl.overrideCabal (hl.doJailbreak drv) (cabal: {
      configureFlags =
        lib.filter (f: f != "-fuse_crypton" && f != "+use_crypton") (cabal.configureFlags or [])
        ++ [ "-f-use_crypton" ];
    }));
  unbreak = name: ver:
    hl.markUnbroken (hl.doJailbreak (super.callHackage name ver { }));
in
{
  int-cast = unbreak "int-cast" "0.2.0.0";
  wire-streams = unbreak "wire-streams" "0.1.1.0";
  record-dot-preprocessor =
    let
      ghc910Patch = ./patches/record-dot-preprocessor-ghc910.patch;
      base = hl.markUnbroken (hl.doJailbreak (super.callHackage "record-dot-preprocessor" "0.2.17" { }));
    in base.overrideAttrs (old: {
      patches = (old.patches or []) ++ [ ghc910Patch ];
    });
  # GHC 9.10 test failure only; library builds without tests (run #31).
  unix-memory =
    hl.markUnbroken (hl.dontCheck (hl.doJailbreak (super.callHackage "unix-memory" "0.1.2" { })));
  text-format = unbreak "text-format" "0.3.2.1";
  kleene = unbreak "kleene" "0.1";
  # shellFor enables library profiling; prometheus deps lack matching .p libs (runs #40, #59).
  prometheus-client = hl.disableLibraryProfiling super.prometheus-client;
  prometheus-proc = hl.disableLibraryProfiling super.prometheus-proc;
  prometheus-metrics-ghc =
    hl.dontCheck (hl.disableLibraryProfiling super.prometheus-metrics-ghc);
  wai-middleware-prometheus = hl.disableLibraryProfiling super.wai-middleware-prometheus;
  cryptostore = cryptostoreNoCrypton super.cryptostore;
  # jwt links x509 + crypton-x509; PEM readers return crypton PubKey (run #87 / GHC 9.10 shard).
  jwt =
    let
      base = hl.markUnbroken (hl.doJailbreak (super.callHackage "jwt" "0.11.0" { }));
      swapX509Cabal = ''
        substituteInPlace jwt.cabal \
          --replace ', x509-store' ', crypton-x509-store' \
          --replace ', x509' ', crypton-x509'
      '';
    in
    hl.dontCheck (base.overrideAttrs (old: {
      postPatch = (old.postPatch or "") + swapX509Cabal;
    }));
  # GHC 9.10: Data.Text.show clashes with Prelude.show (run #89 / sequelize IFD).
  sequelize =
    let
      fixAmbiguousShow = ''
        substituteInPlace src/Sequelize/SQLObject.hs \
          --replace 'T.pack $ show v' 'T.pack $ Prelude.show v'
      '';
    in super.sequelize.overrideAttrs (old: {
      postPatch = (old.postPatch or "") + fixAmbiguousShow;
    });
  # GHC 9.10 + RecordDotPreprocessor: Logger TypeOperators + export incCounter (run #91).
  euler-hs =
    let
      patch = ''
        substituteInPlace src/EulerHS/Logger/Runtime.hs \
          --replace '{-# OPTIONS_GHC -Wno-incomplete-record-updates #-}' \
          '{-# LANGUAGE TypeOperators #-}\n{-# OPTIONS_GHC -Wno-incomplete-record-updates #-}'
        substituteInPlace src/EulerHS/Logger/Runtime.hs \
          --replace 'incLogCounter,' 'incLogCounter,\n    incCounter,'
        substituteInPlace src/EulerHS/Logger/Interpreter.hs \
          --replace '{-# LANGUAGE BangPatterns #-}' \
          '{-# LANGUAGE BangPatterns #-}\n{-# LANGUAGE TypeOperators #-}'
        substituteInPlace src/EulerHS/Logger/Interpreter.hs \
          --replace 'scHandle.incCounter msgLogLevel' \
          'R.incCounter scHandle msgLogLevel'
      '';
    in super.euler-hs.overrideAttrs (old: {
      postPatch = (old.postPatch or "") + patch;
    });
}