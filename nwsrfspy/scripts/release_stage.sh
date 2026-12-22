#!/usr/bin/env bash
set -euo pipefail

# ==============================================================================
# PyPI Release Staging Script
# ==============================================================================
#
# Build the nwsrfspy source distribution in a clean staging directory.
# Staging replaces the entire contents of STAGE_DIR.
#
# Run with --help for usage and the complete release workflow.
#
# ==============================================================================

usage() {
  cat <<'EOF'
Usage:
  pixi run stage-py-release [PIXI_ENV] [STAGE_DIR]
  ./nwsrfspy/scripts/release_stage.sh [PIXI_ENV] [STAGE_DIR]

Description:
  Create a clean staging copy of nwsrfspy, materialize symlinked files,
  remove compiled artifacts, and build the source distribution (.tar.gz).
  Staging replaces the entire contents of STAGE_DIR.

Complete Release Workflow:
  Run commands from the repository root. Choose one command per script step.

  1. Stage the source distribution:
       pixi run stage-py-release
       (or: ./nwsrfspy/scripts/release_stage.sh)

  2. Download the wheels-*.zip artifacts from GitHub Actions and extract
     each archive into its own folder under ~/Downloads. Copy the wheels
     into the staging directory (default path shown):
       cp ~/Downloads/wheels-*/*.whl ~/tmp/nwsrfspy_release/nwsrfspy/dist/

  3. Upload to TestPyPI:
       pixi run publish-py-testpypi
       (or: ./nwsrfspy/scripts/publish_pypi.sh testpypi)

  4. Verify the TestPyPI installation:
       pixi run verify-py-testpypi
       (or: ./nwsrfspy/scripts/verify_testpypi.sh)

  5. Upload to production PyPI:
       pixi run publish-py-pypi
       (or: ./nwsrfspy/scripts/publish_pypi.sh pypi)

Arguments:
  PIXI_ENV    Optional Pixi environment (default, py311, py312, py313, py314, py315).
              Default: default
  STAGE_DIR   Optional staging directory.
              Default: $HOME/tmp/nwsrfspy_release

Options:
  -h, --help  Show this help message and exit.
EOF
}

if [[ "${1:-}" == "-h" || "${1:-}" == "--help" ]]; then
  usage
  exit 0
fi

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PKG_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"
REPO_ROOT="$(cd "${PKG_DIR}/.." && pwd)"

PIXI_ENV="${1:-default}"
DEFAULT_TMP_BASE="$HOME/tmp"
STAGE_DIR="${2:-${DEFAULT_TMP_BASE}/nwsrfspy_release}"
RELEASE_DIR="${STAGE_DIR}/nwsrfspy"

# Verify pixi is available in PATH
if ! command -v pixi >/dev/null 2>&1; then
  echo "ERROR: 'pixi' command not found in PATH."
  echo "Please install pixi (https://pixi.sh) before running this script."
  exit 1
fi

echo "Using Pixi environment: ${PIXI_ENV}"

# Verify build and twine tools are available in the target pixi environment
if ! pixi run -e "${PIXI_ENV}" --manifest-path "${REPO_ROOT}/pixi.toml" python -c "import build, twine" >/dev/null 2>&1; then
  echo "ERROR: Missing required build tools ('build' and/or 'twine') in Pixi environment '${PIXI_ENV}'."
  echo "Ensure 'python-build' and 'twine' are specified in pixi.toml."
  exit 1
fi

echo "Preparing staging directory: ${STAGE_DIR}"
rm -rf "${STAGE_DIR}"
git clone --local "${REPO_ROOT}" "${STAGE_DIR}"

echo "Materializing symlinked build inputs"
if [[ -L "${RELEASE_DIR}/src" || ! -d "${RELEASE_DIR}/src" ]]; then
  rm -rf "${RELEASE_DIR}/src"
  cp -R "${REPO_ROOT}/model_source" "${RELEASE_DIR}/src"
fi

if [[ -L "${RELEASE_DIR}/LICENSE" || ! -f "${RELEASE_DIR}/LICENSE" ]]; then
  rm -f "${RELEASE_DIR}/LICENSE"
  cp "${REPO_ROOT}/LICENSE" "${RELEASE_DIR}/LICENSE"
fi

if [[ -L "${RELEASE_DIR}/NOTICE" || ! -f "${RELEASE_DIR}/NOTICE" ]]; then
  rm -f "${RELEASE_DIR}/NOTICE"
  cp "${REPO_ROOT}/NOTICE" "${RELEASE_DIR}/NOTICE"
fi

echo "Removing compiled artifacts from staged src/"
find "${RELEASE_DIR}/src" -type f \
  \( -name '*.o' -o -name '*.so' -o -name '*.dylib' -o -name '*.a' -o -name '*.mod' -o -name '*.smod' \) \
  -delete

echo "Committing staged materialization for meson dist"
(
  cd "${RELEASE_DIR}"
  git config user.name "release-stage"
  git config user.email "release-stage@local"
  git add -A src LICENSE NOTICE
  if ! git diff --cached --quiet; then
    git -c commit.gpgsign=false commit -q -m "Temporary release materialization"
  fi
)

echo "Building distribution artifacts via Pixi"
(
  cd "${RELEASE_DIR}"
  pixi run -e "${PIXI_ENV}" --manifest-path "${STAGE_DIR}/pixi.toml" python -m build --sdist
  pixi run -e "${PIXI_ENV}" --manifest-path "${STAGE_DIR}/pixi.toml" python -m twine check dist/*
)

echo "Staging build complete"
echo "Source distribution artifacts are in: ${RELEASE_DIR}/dist"
echo ""
echo "Next Steps:"
echo "1. Copy downloaded wheels from GitHub Actions into: ${RELEASE_DIR}/dist/"
echo "2. Run 'pixi run publish-py-testpypi' (or './nwsrfspy/scripts/publish_pypi.sh testpypi') to test upload."
