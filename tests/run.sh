#!/usr/bin/env bash
# Run ui-utils.hx's pure unit tests. Requires `steel` on PATH and must run
# from the repository root so module requires resolve. The stdin form matters:
# `steel tests/ui-tests.scm` (file argument) resolves requires from
# ~/.steel/cogs instead and will not find these modules.
set -e
cd "$(dirname "$0")/.."
steel < tests/ui-tests.scm
