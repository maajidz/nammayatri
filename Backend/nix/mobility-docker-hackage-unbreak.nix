# Re-pin broken Hackage packages for mobility-docker shellFor IFD (beam-migrate / rider-app closure).
{ pkgs }:
self: super:
let
  hl = pkgs.haskell.lib;
  lib = pkgs.lib;
  unbreak = name: ver:
    hl.markUnbroken (hl.doJailbreak (super.callHackage name ver { }));
in
{
  # GHC 9.10 IFD: Hackage 0.5.0.0 defaults -fuse_crypton but crypton-* may be absent from shellFor DB (XOX-6).
  cryptostore =
    hl.overrideCabal super.cryptostore (drv: {
      configureFlags =
        lib.filter (f: !(lib.hasInfix "use_crypton" f)) drv.configureFlags
        ++ [ "--flags=-use_crypton" ];
    });
  int-cast = unbreak "int-cast" "0.2.0.0";
  wire-streams = unbreak "wire-streams" "0.1.1.0";
  record-dot-preprocessor =
    let
      base = hl.markUnbroken (hl.doJailbreak (super.callHackage "record-dot-preprocessor" "0.2.17" { }));
      # GHC 9.10: SrcAnn / SrcSpanAnn' removed from selective >=902 CPP paths (run #43).
      ghc910Cpp = ''
        sed -i \
          -e '67s/#if __GLASGOW_HASKELL__ >= 902/#if __GLASGOW_HASKELL__ >= 902 \&\& __GLASGOW_HASKELL__ < 910/' \
          -e '78s/#if __GLASGOW_HASKELL__ < 902/#if __GLASGOW_HASKELL__ < 902 || __GLASGOW_HASKELL__ >= 910/' \
          -e '146s/#if __GLASGOW_HASKELL__ >= 902/#if __GLASGOW_HASKELL__ >= 902 \&\& __GLASGOW_HASKELL__ < 910/' \
          -e '14s/^import GHC$/import GHC hiding (reLoc)/' \
          -e '43s/import GHC.Hs as Compat/import GHC.Hs as Compat hiding (reLoc)/' \
          plugin/Compat.hs
      '';
    in base.overrideAttrs (old: {
      postPatch = (old.postPatch or "") + ghc910Cpp;
    });
  # GHC 9.10 test failure only; library builds without tests (run #31).
  unix-memory =
    hl.markUnbroken (hl.dontCheck (hl.doJailbreak (super.callHackage "unix-memory" "0.1.2" { })));
  text-format = unbreak "text-format" "0.3.2.1";
  kleene = unbreak "kleene" "0.1";
  # shellFor enables library profiling; prometheus deps need non-prof .p_o (runs #40/#46).
  prometheus-client = hl.disableLibraryProfiling super.prometheus-client;
  prometheus-proc = hl.disableLibraryProfiling super.prometheus-proc;
  prometheus-metrics-ghc =
    hl.dontCheck (hl.disableLibraryProfiling super.prometheus-metrics-ghc);
  wai-middleware-prometheus = hl.disableLibraryProfiling super.wai-middleware-prometheus;
}