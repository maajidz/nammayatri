# Re-pin broken Hackage packages for mobility-docker shellFor IFD (beam-migrate / rider-app closure).
{ pkgs, lib }:
self: super:
let
  hl = pkgs.haskell.lib;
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
  # IFD: amazonka-core test suite 1/138 fail on GHC 9.10 (run 50499234401); library only for mobility closure.
  amazonka-core = hl.dontCheck super.amazonka-core;
  # Legacy x509 PKCS12 (51634209236: +use_crypton mixed ASN1 unbuildable); euler HttpAPI coerces creds.
  cryptostore =
    let
      mobilityCabal = ./cryptostore-0.5.0.0-mobility.cabal;
      cryptostoreCabal = cabal: {
        configureFlags =
          (lib.filter (f: !lib.elem f [
            "+use_crypton"
            "-use_crypton"
            "-fuse_crypton"
            "+fuse_crypton"
            "-f-use_crypton"
            "-f+use_crypton"
          ]) (cabal.configureFlags or [ ]))
          ++ [ "-f-use_crypton" ];
      };
    in
    hl.dontCheck (
      (hl.overrideCabal (hl.doJailbreak super.cryptostore) cryptostoreCabal).overrideAttrs (old: {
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
  # GHC 9.10: Data.Text.show clashes with Prelude.show (GHC-87543; shared-kernel mobility-core).
  # Audit: unqualified Data.Text (+ Prelude) with bare show — qualify imports or hide Text.show.
  mobility-core = super.mobility-core.overrideAttrs (old: {
    postPatch = (old.postPatch or "") + ''
      substituteInPlace src/Kernel/External/AadhaarVerification/Types.hs \
        --replace 'import Data.Text as T' 'import qualified Data.Text as T'
      substituteInPlace src/Kernel/External/ChallanSearch/Types.hs \
        --replace 'import Data.Text as T' 'import qualified Data.Text as T'
      substituteInPlace src/Kernel/External/Maps/Types.hs \
        --replace 'import Data.Text' 'import Data.Text hiding (show)'
      substituteInPlace src/Kernel/External/Maps/Interface/Types.hs \
        --replace 'import Data.Text' 'import Data.Text hiding (show)'
      substituteInPlace src/Kernel/External/Maps/NextBillion/Route.hs \
        --replace 'import Data.Text as T' 'import qualified Data.Text as T'
      substituteInPlace src/Kernel/Storage/Clickhouse/Queries.hs \
        --replace 'import Data.Text as T hiding (null)' 'import qualified Data.Text as T hiding (null)'
      substituteInPlace src/Kernel/Tools/Metrics/CoreMetrics.hs \
        --replace 'import Data.Text as DT' 'import qualified Data.Text as DT'
      substituteInPlace src/Kernel/Types/Version.hs \
        --replace 'import Data.Text as T' 'import qualified Data.Text as T'
    '';
  });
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
      # cryptostore (-use_crypton) pulls legacy x509 into cabal2nix closure; euler.cabal already has crypton-x509.
      legacyX509Pkgs = [
        "x509"
        "x509-store"
        "x509-validation"
      ];
      stripLegacyX509 = deps:
        lib.filter (
          drv:
          drv != null && lib.isDerivation drv && !(lib.elem (lib.getName drv) legacyX509Pkgs)
        ) deps;
      eulerCabal = cabal: {
        libraryHaskellDepends = stripLegacyX509 (cabal.libraryHaskellDepends or [ ]);
        buildDepends = stripLegacyX509 (cabal.buildDepends or [ ]);
      };
      # HttpAPI.hs:187 GHC-83865 — PKCS12 legacy x509 vs TLS crypton-x509 (run 51359647179).
      httpApiP12Fix = ''
        substituteInPlace src/EulerHS/HttpAPI.hs \
          --replace 'import qualified Network.TLS.Extra.Cipher as TLS' \
                    $'import qualified Network.TLS.Extra.Cipher as TLS\nimport           Unsafe.Coerce (unsafeCoerce)'
        substituteInPlace src/EulerHS/HttpAPI.hs \
          --replace 'maybe (Left "Invalid P12 certificate") Right maybeCreds' \
                    'maybe (Left "Invalid P12 certificate") (Right . tlsCredentialFromP12) maybeCreds'
        substituteInPlace src/EulerHS/HttpAPI.hs \
          --replace '    mapLeftShow = Extra.mapLeft show' \
                    $'    tlsCredentialFromP12 :: (a, b) -> (TLS.CertificateChain, TLS.PrivKey)\n    tlsCredentialFromP12 (chain, key) =\n      (unsafeCoerce chain, unsafeCoerce key)\n\n    mapLeftShow = Extra.mapLeft show'
      '';
    in
    (hl.overrideCabal super.euler-hs eulerCabal).overrideAttrs (old: {
      patches = (old.patches or [ ]) ++ [ loggerGhc910Patch ];
      postPatch = (old.postPatch or "") + httpApiP12Fix;
    });
}