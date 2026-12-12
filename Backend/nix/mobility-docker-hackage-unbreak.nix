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
      base = hl.markUnbroken (hl.doJailbreak (super.callHackage "record-dot-preprocessor" "0.2.17" { }));
      # GHC 9.10: SrcAnn / SrcSpanAnn' removed from selective >=902 CPP paths (run #43).
      # Cap only SrcAnn / SrcSpanAnn' blocks (67, 146). Do not widen <902 at 78 — GHC 9.10
      # exports reLoc from GHC.Hs; a local reLoc stub causes GHC-87543 at ~300 (run #52).
      ghc910Cpp = ''
        sed -i \
          -e '67s/#if __GLASGOW_HASKELL__ >= 902/#if __GLASGOW_HASKELL__ >= 902 \&\& __GLASGOW_HASKELL__ < 910/' \
          -e '146s/#if __GLASGOW_HASKELL__ >= 902/#if __GLASGOW_HASKELL__ >= 902 \&\& __GLASGOW_HASKELL__ < 910/' \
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
  # shellFor enables library profiling; metrics-ghc .p_o needs prof prometheus-client (run #40).
  prometheus-metrics-ghc =
    hl.dontCheck (hl.disableLibraryProfiling super.prometheus-metrics-ghc);
  cryptostore = cryptostoreNoCrypton super.cryptostore;
}