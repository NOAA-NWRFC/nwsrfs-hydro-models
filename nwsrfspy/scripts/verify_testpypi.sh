#!/usr/bin/env bash
set -euo pipefail

# ==============================================================================
# TestPyPI Installation Verification Script
# ==============================================================================
#
# Install a TestPyPI wheel in a temporary environment and check the import.
# For nwsrfspy, use the version in pyproject.toml and run the NRKW1 simulation.
# Remove the temporary environment on exit.
#
# Run with --help for usage and the complete release workflow.
#
# ==============================================================================

usage() {
  cat <<'EOF'
Usage:
  pixi run verify-py-testpypi [PKG_NAME] [MODULE_NAME]
  ./nwsrfspy/scripts/verify_testpypi.sh [PKG_NAME] [MODULE_NAME]

Description:
  Install a TestPyPI wheel in a temporary virtual environment, check the
  module import, and remove the environment on exit. For nwsrfspy, use
  the version in pyproject.toml and run the NRKW1 simulation.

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
  PKG_NAME     Distribution name to download from TestPyPI.
               Default: nwsrfspy
  MODULE_NAME  Python module to import after installation.
               Default: nwsrfspy

Options:
  -h, --help  Show this help message and exit.

Examples:
  Verify a distribution whose import name differs from its package name:
       pixi run verify-py-testpypi example-package example_package
       (or: ./nwsrfspy/scripts/verify_testpypi.sh example-package example_package)
EOF
}

# Check for help flags
if [[ "${1:-}" == "-h" || "${1:-}" == "--help" ]]; then
  usage
  exit 0
fi

PKG_NAME="${1:-nwsrfspy}"
MODULE_NAME="${2:-nwsrfspy}"
REQUIREMENT="$PKG_NAME"
if [[ "$PKG_NAME" == "nwsrfspy" ]]; then
  SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
  VERSION=$(python -c 'import sys, tomllib; print(tomllib.load(open(sys.argv[1], "rb"))["project"]["version"])' "$SCRIPT_DIR/../pyproject.toml")
  REQUIREMENT="nwsrfspy==$VERSION"
fi

echo "========================================================"
echo "  Verifying TestPyPI Installation: ${PKG_NAME}"
echo "  Testing Module Import: ${MODULE_NAME}"
echo "========================================================"

# Create a unique temporary directory
TMP_DIR=$(mktemp -d -t nwsrfspy_verify_XXXXXX)

# Trap EXIT signal to guarantee cleanup even if script fails or is aborted
trap 'echo ""; echo "Cleaning up temporary environment: $TMP_DIR"; rm -rf "$TMP_DIR"' EXIT

echo "Creating temporary virtual environment in: $TMP_DIR"
python -m venv "$TMP_DIR/venv"

# Activate temporary environment (supports macOS/Linux and Windows Git Bash)
if [[ -f "$TMP_DIR/venv/bin/activate" ]]; then
  source "$TMP_DIR/venv/bin/activate"
elif [[ -f "$TMP_DIR/venv/Scripts/activate" ]]; then
  source "$TMP_DIR/venv/Scripts/activate"
else
  echo "ERROR: Could not find virtual environment activation script."
  exit 1
fi

echo "Upgrading pip in temporary environment..."
pip install --quiet --upgrade pip

echo "Downloading ${REQUIREMENT} from TestPyPI..."
# Keep the release candidate separate from dependency resolution on PyPI.
python -m pip --isolated download --no-cache-dir --no-deps --only-binary=:all: \
  --index-url https://test.pypi.org/simple/ \
  --dest "$TMP_DIR" "${REQUIREMENT}"
python -m pip install "$TMP_DIR"/*.whl

echo "Testing package import: import ${MODULE_NAME}..."
python -I -c 'import importlib, sys; importlib.import_module(sys.argv[1])' "$MODULE_NAME"
if [[ "$PKG_NAME" == "nwsrfspy" ]]; then
  python -I - <<'PY'
from nwsrfspy import simulation

flow = simulation.NwsrfsRun.load_example("NRKW1").sim
if flow.empty or not flow.notna().all() or not flow.max() > 0:
    raise SystemExit("NRKW1 simulation failed")
PY
fi

echo "========================================================"
echo "  SUCCESS: TestPyPI package verified successfully!"
echo "========================================================"
