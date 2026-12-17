#!/bin/sh
# Download the trained Japanese BERT JP-HEC OOV oracle models (3-seed) into $LIGHTBLUE/data/oov_models/.
set -eu
: "${LIGHTBLUE:?set LIGHTBLUE to the lightblue directory}"
REL="${OOV_MODELS_URL:-https://github.com/hono-mame/lightblue/releases/download/oov-oracle-models-v1}"
DEST="$LIGHTBLUE/data/oov_models"
mkdir -p "$DEST" && cd "$DEST"
curl -fsSL "$REL/jp_hec_82k_cfixed_v1.tar.gz" -o jp_hec_82k_cfixed_v1.tar.gz
curl -fsSL "$REL/SHA256SUMS" -o SHA256SUMS
if command -v sha256sum >/dev/null 2>&1; then
  sha256sum -c SHA256SUMS
else
  shasum -a 256 -c SHA256SUMS
fi
tar -xzf jp_hec_82k_cfixed_v1.tar.gz
echo "Downloaded and verified OOV oracle models in $DEST"
