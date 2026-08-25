#!/bin/sh
# Quarto post-render: gt bundles ~18 MB of Liberation web fonts; the page sets its own font stack, so drop them.
set -e
cd "$(dirname "$0")/../docs"
rm -rf site_libs/liberation-*
sed -i '' '/site_libs\/liberation-/d' index.html
