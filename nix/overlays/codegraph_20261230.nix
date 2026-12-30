# Temporary overlay: codegraph exits 1 on every invocation, `--version`
# included, with a banner on stderr:
#
#   [CodeGraph] Unsupported Node.js version: 26.15.1
#
# In Claude Code the codegraph MCP server fails to connect ("Connection
# closed") and `codegraph prompt-hook` reports a hook error on every prompt.
#
# codegraph refuses to start on Node.js 25 and later, where V8's WASM compiler
# can run out of memory while loading its tree-sitter grammars. The official
# release bundles Node.js 24, but nixpkgs replaces that copy with its default
# nodejs-slim (NixOS/nixpkgs#576488), which has since moved to 26.
# https://github.com/colbymchenry/codegraph/issues/81
#
# Mirrors NixOS/nixpkgs#608927, which pins the package to nodejs-slim_24.
# https://github.com/NixOS/nixpkgs/pull/608927
#
# Self-disabling: once the PR reaches the pinned nixpkgs, the package no longer
# takes `nodejs-slim`, so codegraph passes through untouched and the eval
# warning flips to a removal reminder. Remove it by hand if a codegraph release
# starts supporting the default Node.js first.
# https://nixpk.gs/pr-tracker.html?pr=608927
(import ../lib/temporary-overlay.nix).mkTemporaryOverlay {
  id = "codegraph_20261230";
  attrPath = ["codegraph"];
  fix = _final: prev: let
    inherit (prev) lib;
    takesDefaultNode = lib.functionArgs prev.codegraph.override ? nodejs-slim;
  in {
    needed = takesDefaultNode && lib.versionAtLeast prev.nodejs-slim.version "25";
    reason =
      if takesDefaultNode
      then "nixpkgs nodejs-slim is ${prev.nodejs-slim.version}"
      else "nixpkgs codegraph no longer uses the default nodejs-slim";
    patched = prev.codegraph.override {nodejs-slim = prev.nodejs-slim_24;};
  };
}
