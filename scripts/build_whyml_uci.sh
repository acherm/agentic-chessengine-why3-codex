#!/usr/bin/env bash
set -euo pipefail

SWITCH="${WHY3_OPAM_SWITCH:-chess-rocq-flambda}"
SHARE_DIR="$(opam exec --switch="$SWITCH" -- opam var share)"
DRIVER="${WHY3_OCAML_DRIVER:-$SHARE_DIR/why3/extraction_drivers/ocaml64.drv}"

if [[ ! -f "$DRIVER" ]]; then
  echo "OCaml extraction driver not found: $DRIVER" >&2
  exit 1
fi

echo "Extracting WhyML -> OCaml with driver: $DRIVER"
opam exec --switch="$SWITCH" -- why3 extract -D "$DRIVER" -o src/uci_ocaml/engine_extracted.ml src/whyml/engine.mlw

echo "Building UCI engine binary with dune"
opam exec --switch="$SWITCH" -- dune build src/uci_ocaml/main.exe

mkdir -p build
cp _build/default/src/uci_ocaml/main.exe build/whyml_uci_engine.new
chmod +x build/whyml_uci_engine.new
mv -f build/whyml_uci_engine.new build/whyml_uci_engine

echo "Built: build/whyml_uci_engine"
