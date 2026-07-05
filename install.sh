#!/usr/bin/env bash
# ui-utils.hx installation script.
#
# Copies the library into ~/.steel/cogs/ui-utils.hx/ - the same location
# Steel's forge package manager uses - so plugin requires like
# (require "ui-utils.hx/strings.scm") resolve the same way whether the
# library was installed via forge or this script. Pure Scheme; no dylib.

set -e

RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m'

error()   { echo -e "${RED}Error: $1${NC}" >&2; exit 1; }
success() { echo -e "${GREEN}✓ $1${NC}"; }
info()    { echo -e "${YELLOW}→ $1${NC}"; }

# Run from the repository root.
[ -f "cog.scm" ] || error "cog.scm not found. Run this from the ui-utils.hx repository root."

DEST="$HOME/.steel/cogs/ui-utils.hx"

info "Installing into $DEST..."
mkdir -p "$DEST"
cp cog.scm "$DEST/"
# Library modules live at the repo root; tests are not installed.
find . -maxdepth 1 -name '*.scm' ! -name 'cog.scm' -exec cp {} "$DEST/" \;
success "Installed ui-utils.hx"

echo ""
info "Plugins require modules as e.g. (require \"ui-utils.hx/strings.scm\")"
