#!/bin/sh
# Set up the optional Python environment (.venv-oov) and download OOV oracle models for lightblue.
set -eu
: "${LIGHTBLUE:?set LIGHTBLUE to the lightblue directory}"

PYTHON_BIN="${PYTHON:-python3}"
VENV_DIR="$LIGHTBLUE/.venv-oov"

if [ ! -d "$VENV_DIR" ]; then
  echo "Creating virtual environment in $VENV_DIR ..."
  "$PYTHON_BIN" -m venv "$VENV_DIR"
fi

echo "Installing OOV oracle Python dependencies ..."
"$VENV_DIR/bin/pip" install --upgrade pip
"$VENV_DIR/bin/pip" install -r "$LIGHTBLUE/scripts/requirements-oov-oracle.txt"

if [ ! -f "$LIGHTBLUE/data/Embedding.csv" ]; then
  echo "Downloading base Embedding.csv ..."
  sh "$LIGHTBLUE/scripts/fetch-oracle-embedding.sh"
fi

echo "Downloading OOV oracle model weights ..."
sh "$LIGHTBLUE/scripts/fetch-oov-models.sh"

echo "Setup complete. You can now run lightblue with: --enableOovOracle"
