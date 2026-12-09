#!/bin/sh
# Downloads the repository of van Kesteren & Bergkamp (data, fitted models,
# original code) into f1model/ at the version used for our analyses.
set -e
COMMIT=bc1117450d818e63a2e4f69e6c2b9dca022ca24e
if [ ! -d f1model ]; then
  git clone https://github.com/vankesteren/f1model.git f1model
fi
git -C f1model checkout --quiet "$COMMIT"
echo "f1model/ is at commit $COMMIT"
