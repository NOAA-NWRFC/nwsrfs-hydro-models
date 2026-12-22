#!/usr/bin/env bash
set -euo pipefail

# ==============================================================================
# PyPI Artifact Publishing Script
# ==============================================================================
#
# Check for a source archive and wheels, then upload the staged files
# to TestPyPI or PyPI with Twine. Production uploads require typing PUBLISH.
#
# Run with --help for usage and the complete release workflow.
#
# ==============================================================================

usage() {
  cat <<'EOF'
Usage:
  pixi run publish-py-testpypi [STAGE_DIR]
  pixi run publish-py-pypi [STAGE_DIR]
  ./nwsrfspy/scripts/publish_pypi.sh [TARGET] [STAGE_DIR]

Description:
  Check for a source archive (.tar.gz) and at least one wheel (.whl),
  then upload the staged files with Twine after confirmation.
  Production uploads require typing PUBLISH.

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
  TARGET      Upload destination ('testpypi' or 'pypi'). Pixi sets this
              automatically based on the task name.
              Default: testpypi
  STAGE_DIR   Directory containing the release artifacts. For a custom
              staging root, use its nwsrfspy/dist subdirectory.
              Default: $HOME/tmp/nwsrfspy_release/nwsrfspy/dist

Options:
  -h, --help  Show this help message and exit.

Examples:
  Upload from a custom distribution directory to TestPyPI:
       pixi run publish-py-testpypi /path/to/custom/dist
       (or: ./nwsrfspy/scripts/publish_pypi.sh testpypi /path/to/custom/dist)
EOF
}

# Check for help flags
if [[ "${1:-}" == "-h" || "${1:-}" == "--help" ]]; then
  usage
  exit 0
fi

TARGET="${1:-testpypi}"
STAGE_DIR="${2:-$HOME/tmp/nwsrfspy_release/nwsrfspy/dist}"

# 1. Verify staging directory exists
if [ ! -d "$STAGE_DIR" ]; then
  echo "ERROR: Staging dist directory does not exist!"
  echo "Expected path: $STAGE_DIR"
  echo "Ensure you ran 'pixi run stage-py-release' first."
  echo ""
  usage
  exit 1
fi

# 2. Check for required artifact types (.tar.gz and .whl)
shopt -s nullglob
SDISTS=("$STAGE_DIR"/*.tar.gz)
WHEELS=("$STAGE_DIR"/*.whl)
shopt -u nullglob

if [ ${#SDISTS[@]} -eq 0 ]; then
  echo "ERROR: Missing source tarball (.tar.gz) in staging directory!"
  echo "Expected path: $STAGE_DIR"
  echo "Run 'pixi run stage-py-release' to generate the source distribution."
  exit 1
fi

if [ ${#WHEELS[@]} -eq 0 ]; then
  echo "ERROR: Missing binary wheels (.whl) in staging directory!"
  echo "Expected path: $STAGE_DIR"
  echo "Download the wheel artifacts from GitHub Actions and copy them into dist/:"
  echo "  cp ~/Downloads/wheels-*/*.whl $STAGE_DIR/"
  exit 1
fi

echo "Staged artifacts ready for upload (${#SDISTS[@]} sdist, ${#WHEELS[@]} wheel(s)):"
ls -lh "$STAGE_DIR"
echo ""

# 3. Target verification & upload prompts
if [ "$TARGET" = "pypi" ]; then
  echo "========================================================"
  echo "  WARNING: YOU ARE ABOUT TO PUBLISH TO PRODUCTION PyPI  "
  echo "========================================================"
  read -r -p "Type 'PUBLISH' to confirm production release: " response
  if [ "$response" = "PUBLISH" ]; then
    twine upload "$STAGE_DIR"/*
    echo "!!! CONGRATULATIONS 'nwsrfspy' has been uploaded to PyPI !!!"
  else
    echo "Production PyPI release aborted."
    exit 1
  fi
elif [ "$TARGET" = "testpypi" ]; then
  read -r -p "Upload these artifacts to TestPyPI? (y/N): " response
  if [[ "$response" =~ ^[yY] ]]; then
    twine upload --repository testpypi "$STAGE_DIR"/*
    echo "!!! CONGRATULATIONS 'nwsrfspy' has been uploaded to TestPyPI !!!"
    echo "" 
    echo "Next Steps:"
    echo "Verify TestPyPI installation of nwsrfspy. Run 'pixi run verify-py-testpypi'"
  else
    echo "TestPyPI upload cancelled."
    exit 1
  fi
else
  echo "ERROR: Unknown target '$TARGET'. Must be 'testpypi' or 'pypi'."
  echo ""
  usage
  exit 1
fi