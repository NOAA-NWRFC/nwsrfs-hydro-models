# Release nwsrfspy to PyPI

Run the commands from the repository root. For each script, choose either
the Pixi task or the direct Bash command. Run the script with `--help` for
optional arguments and defaults.

## Before you start

- Check out the release commit with a clean working tree. Confirm the version
  in [pyproject.toml](../pyproject.toml) matches the intended release.
- Have Git, Bash, and Pixi available. Staging uses Pixi even when invoked
  directly. Direct publishing requires `twine` on your PATH, and direct
  verification requires Python 3.11 or newer.
- Have upload credentials ready for both TestPyPI and production PyPI.

## 1. Stage the source distribution

**Staging deletes and recreates the entire staging directory.** The default
is `~/tmp/nwsrfspy_release`. Keep any files you need outside that directory.

```bash
pixi run stage-py-release
# Or run directly
# ./nwsrfspy/scripts/release_stage.sh
```

The script clones the repository, replaces the `src`, `LICENSE`, and `NOTICE`
symlinks with copies, removes compiled artifacts, and builds the source
archive. It runs `twine check` on the archive in
`~/tmp/nwsrfspy_release/nwsrfspy/dist/`.

## 2. Add the binary wheels

Open the successful [Build Wheels workflow](https://github.com/NOAA-NWRFC/nwsrfs-hydro-models/actions/workflows/cibuildwheel.yml)
run for the same release commit. Download and extract each artifact into
its own folder under `~/Downloads/`.

- `wheels-ubuntu-latest`
- `wheels-macos-latest`
- `wheels-windows-latest`

Check that the folders contain only wheels from this run, then copy them
alongside the source archive.

```bash
cp ~/Downloads/wheels-{ubuntu,macos,windows}-latest/*.whl ~/tmp/nwsrfspy_release/nwsrfspy/dist/
```

If you used a custom staging root, copy the wheels to its `nwsrfspy/dist/`
subdirectory and pass that **distribution directory** to both upload commands.

## 3. Upload to TestPyPI

```bash
pixi run publish-py-testpypi
# Or run directly
# ./nwsrfspy/scripts/publish_pypi.sh testpypi
```

The publisher checks for at least one source archive and one wheel.
Review the file list before entering `y`. Twine receives every file
matched by `dist/*`, so check the version and confirm that all expected
wheels are present.

## 4. Verify the TestPyPI installation

```bash
pixi run verify-py-testpypi
# Or run directly
# ./nwsrfspy/scripts/verify_testpypi.sh
```

The verifier downloads a compatible wheel from TestPyPI for the exact
version in `pyproject.toml`. It installs the wheel and its dependencies in
a temporary virtual environment, imports `nwsrfspy`, and runs the bundled
NRKW1 simulation to exercise the compiled Fortran extension.

The simulated flow series must be nonempty, contain no missing values,
and include at least one positive value. The script removes the temporary
environment on exit. This check covers the current platform and Python
version. The wheel workflow covers the full build matrix.

## 5. Publish to production PyPI

After verification succeeds, publish the same staged files. Running the
staging step again would remove the downloaded wheels.

```bash
pixi run publish-py-pypi
# Or run directly
# ./nwsrfspy/scripts/publish_pypi.sh pypi
```

Review the file list one last time. Type `PUBLISH` in uppercase to confirm
the production upload. Any other response cancels it.
