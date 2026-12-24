# Re-pin broken Hackage packages for mobility-docker shellFor IFD (beam-migrate / rider-app closure).
{ pkgs, lib }:
self: super:
let
  hl = pkgs.haskell.lib;
  unbreak = name: ver:
    hl.markUnbroken (hl.doJailbreak (super.callHackage name ver { }));
  # crypton-x509-{store,validation} still declare asn1-types/encoding (51632368708 DistinguishedName).
  legacyAsn1Pkgs = [ "asn1-types" "asn1-encoding" ];
  stripLegacyAsn1 = deps:
    lib.filter (
      drv:
      drv != null && lib.isDerivation drv
      && !(lib.elem (lib.getName drv) legacyAsn1Pkgs)
    ) deps;
  swapLegacyAsn1Cabal = cabal: {
    libraryHaskellDepends =
      stripLegacyAsn1 (cabal.libraryHaskellDepends or [ ]) ++ [
        super."crypton-asn1-types"
        super."crypton-asn1-encoding"
      ];
  };
  mkCryptonX509Ext = pname: drv:
    hl.dontCheck (hl.markUnbroken (
      (hl.overrideCabal (hl.doJailbreak drv) swapLegacyAsn1Cabal).overrideAttrs (old: {
        postPatch = (old.postPatch or "") + ''
          substituteInPlace ${pname}.cabal \
            --replace 'asn1-types' 'crypton-asn1-types' \
            --replace 'asn1-encoding' 'crypton-asn1-encoding'
        '';
      })
    ));
  cryptonX509StoreMobility = mkCryptonX509Ext "crypton-x509-store" super."crypton-x509-store";
  cryptonX509ValidationMobility =
    mkCryptonX509Ext "crypton-x509-validation" super."crypton-x509-validation";
in
{
  crypton-x509-store = cryptonX509StoreMobility;
  crypton-x509-validation = cryptonX509ValidationMobility;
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
  # IFD: amazonka-core test suite 1/138 fail on GHC 9.10 (run 50499234401); library only for mobility closure.
  amazonka-core = hl.dontCheck super.amazonka-core;
  # PKCS12.recover → legacy x509 when use_crypton off (HttpAPI.hs:187 GHC-83865); IFD has crypton-x509 1.7.7.
  cryptostore =
    let
      mobilityCabal = ./cryptostore-0.5.0.0-mobility.cabal;
      # Cabal-8010: conditional use_crypton deps need overrideCabal Haskell deps (51619154790).
      useCryptonDeps = [
        super.crypton
        super."crypton-asn1-encoding"
        super."crypton-asn1-types"
        super."crypton-pem"
        super."crypton-x509"
        cryptonX509StoreMobility
        cryptonX509ValidationMobility
        super."time-hourglass"
      ];
      # cabal2nix keeps else-branch legacy deps; 51625610248 DistinguishedName asn1 vs crypton-asn1 clash.
      legacyCryptoPkgs = [
        "asn1-types"
        "asn1-encoding"
        "x509"
        "x509-validation"
        "pem"
        "hourglass"
        "cryptonite"
      ];
      stripLegacyCrypto = deps:
        lib.filter (
          drv:
          drv != null && lib.isDerivation drv
          && !(lib.elem (lib.getName drv) legacyCryptoPkgs)
        ) deps;
      coreDeps = with super; [ base bytestring basement memory ];
      cryptostoreCabal = cabal: {
        configureFlags =
          (lib.filter (f: !lib.elem f [
            "+use_crypton"
            "-use_crypton"
            "-fuse_crypton"
            "+fuse_crypton"
            "-f-use_crypton"
          ]) (cabal.configureFlags or [ ]))
          ++ [ "-f+use_crypton" ];
        libraryHaskellDepends = coreDeps ++ useCryptonDeps;
        buildDepends =
          stripLegacyCrypto (cabal.buildDepends or [ ]) ++ useCryptonDeps;
      };
    in
    hl.dontCheck (
      (hl.overrideCabal (hl.doJailbreak super.cryptostore) cryptostoreCabal).overrideAttrs (old: {
        # Inner editedCabalFile lost across overrideCabal (51621023154: rev1 still >=1.8).
        editedCabalFile = mobilityCabal;
        postPatch = (old.postPatch or "") + ''
          echo "mobility-docker: apply cryptostore mobility cabal after jailbreak"
          cp ${mobilityCabal} cryptostore.cabal
        '';
      })
    );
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
  # GHC 9.10 + RecordDotPreprocessor; crypton-x509 tls vs PKCS12 creds (run 50824082068 / HttpAPI:187).
  euler-hs =
    let
      loggerGhc910Patch = ./patches/euler-hs-logger-ghc910.patch;
      eulerCabal = cabal: {
        configureFlags =
          (cabal.configureFlags or [ ]) ++ [ "--constraint='x509 -any'" ];
      };
      # HttpAPI.hs:187 GHC-83865 — PKCS12 legacy x509 vs TLS crypton-x509 (run 51359647179).
      httpApiP12Fix = ''
        substituteInPlace src/EulerHS/HttpAPI.hs \
          --replace '{-# LANGUAGE DeriveAnyClass        #-}' \
                    $'{-# LANGUAGE DeriveAnyClass        #-}\n{-# LANGUAGE MagicHash #-}'
        substituteInPlace src/EulerHS/HttpAPI.hs \
          --replace 'import qualified Network.TLS.Extra.Cipher as TLS' \
                    $'import qualified Network.TLS.Extra.Cipher as TLS\nimport           GHC.Exts (reallyUnsafeCoerce#)'
        substituteInPlace src/EulerHS/HttpAPI.hs \
          --replace 'maybe (Left "Invalid P12 certificate") Right maybeCreds' \
                    'maybe (Left "Invalid P12 certificate") (Right . tlsCredentialFromP12) maybeCreds'
        substituteInPlace src/EulerHS/HttpAPI.hs \
          --replace '    mapLeftShow = Extra.mapLeft show' \
                    $'    tlsCredentialFromP12 :: (a, b) -> (TLS.CertificateChain, TLS.PrivKey)\n    tlsCredentialFromP12 (chain, key) =\n      (reallyUnsafeCoerce# chain, reallyUnsafeCoerce# key)\n\n    mapLeftShow = Extra.mapLeft show'
      '';
    in
    (hl.overrideCabal super.euler-hs eulerCabal).overrideAttrs (old: {
      patches = (old.patches or [ ]) ++ [ loggerGhc910Patch ];
      postPatch = (old.postPatch or "") + httpApiP12Fix;
    });
}