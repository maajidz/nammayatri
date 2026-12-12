# Shared haskell-flake package pins and settings for default + mobility-docker projects.
# Keep mobility-docker jailbreak/broken overrides here so CI preflight and nix develop .#backend stay aligned.
{ lib, inputs, system, localBuild }:
let
  extraConfigureFlags =
    (lib.optional (system == "aarch64-linux") "--ghc-options=-O1")
    ++ (lib.optionals localBuild [
      "--ghc-options=-O0"
      "--ghc-options=-funfolding-use-threshold20"
      "--ghc-options=-fno-cse"
      "--ghc-options=-fmax-simplifier-iterations1"
      "--ghc-options=-fno-specialise-aggressively"
    ]);
in
{
  inherit extraConfigureFlags;

  packagePins = {
    streamly.source = "0.10.1";
    unicode-data.source = "0.3.1";
    zip-archive.source = inputs.zip-archive-hs;
    namma-dsl.source = inputs.namma-dsl + /lib/namma-dsl;
    json-logic-hs.source = inputs.json-logic-hs;
    google-cloud-pubsub.source = inputs.google-cloud-haskell + /lib/google-cloud-pubsub;
    google-cloud-common.source = inputs.google-cloud-haskell + /lib/google-cloud-common;
  };

  settings = {
    namma-dsl.libraryProfiling = false;
    location-updates.check = false;
    singletons-th.jailbreak = true;
    singletons-base = {
      jailbreak = true;
      check = false;
    };
    streamly.jailbreak = true;
    base32.jailbreak = true;
    cryptostore.check = false;
    cryptostore.jailbreak = true;
    tls.check = false;
    store.check = false;
    conduit-extra.check = false;
    zip-archive.check = false;
    google-cloud-pubsub.check = false;
    google-cloud-common.check = false;
    unicode-data.jailbreak = true;
    rust-docs.broken = false;
    unicode-data.check = false;
    webauthn = {
      broken = false;
      jailbreak = true;
      check = false;
    };
    int-cast = {
      broken = false;
      jailbreak = true;
      check = false;
    };
    unix-memory = {
      broken = false;
      jailbreak = true;
      check = false;
    };
    text-format = {
      broken = false;
      jailbreak = true;
      check = false;
    };
    kleene = {
      broken = false;
      jailbreak = true;
      check = false;
    };
    prometheus-client.libraryProfiling = false;
    prometheus-metrics-ghc = {
      check = false;
      libraryProfiling = false;
    };
    prometheus-proc.libraryProfiling = false;
    wai-middleware-prometheus.libraryProfiling = false;
  };
}