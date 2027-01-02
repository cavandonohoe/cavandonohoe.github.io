#!/usr/bin/env bash
set -euo pipefail
# Keep CI and production on the same published npm release.
npm install --global @google/clasp@3.4.1
clasp --version
