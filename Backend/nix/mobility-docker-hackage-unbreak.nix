# Re-pin broken Hackage packages for mobility-docker shellFor IFD (whatsapp-bot closure).
{ pkgs }:
self: super:
let
  hl = pkgs.haskell.lib;
  unbreak = name: ver:
    hl.markUnbroken (hl.doJailbreak (super.callHackage name ver { }));
in
{
  int-cast = unbreak "int-cast" "0.2.0.0";
  wire-streams = unbreak "wire-streams" "0.1.1.0";
  record-dot-preprocessor = unbreak "record-dot-preprocessor" "0.2.17";
  unix-memory = unbreak "unix-memory" "0.1.2";
  text-format = unbreak "text-format" "0.3.2.1";
  kleene = unbreak "kleene" "0.1";
}