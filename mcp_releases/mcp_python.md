# Publishing the MCP server in Python: PyPI, the Claude Desktop extension and the MCP registry

Part of [Releasing bartMachine for other languages](../foreign_language_releases/README.md). The other two servers: [mcp_r.md](mcp_r.md), [mcp_javascript.md](mcp_javascript.md).

The package is `bartmachine-mcp` on PyPI (`mcp/python/`, started by `uvx bartmachine-mcp`). The workflow `release-mcp.yml` builds, tests and publishes it
**together with the JavaScript server**, on one tag, `mcp-vX.Y.Z`. Built and tested on GitHub; not tried yet: publishing, and the extension in Claude Desktop
(2026-12-23).

## Before the first time

- `bartmachine` 2.3.0 is on PyPI ([python.md](../foreign_language_releases/python.md)): this package depends on it, and so does its extension.
- On GitHub, the environment `pypi` exists (made for `foreign_language_releases/python.md`).
- On PyPI, add a pending trusted publisher: project `bartmachine-mcp`, owner `kapelner`, repository `bartMachine`, workflow `release-mcp.yml`, environment `pypi`.
- Do the setup of [mcp_javascript.md](mcp_javascript.md) too, since the tag is shared.

## Still missing in this server

Ordinal models: `tune` in `fit_model`, `variable_importance`, `variable_selection` and `importance_test` take them in R's server only; this one refuses them and
says so. It needs the functions of ROADMAP.md's item "Ordinal models in the other languages" in the package `bartmachine` first. This does not stop a release.

## Step by step

1. For a later version, raise it together in `mcp/python/src/bartmachine_mcp/__init__.py`, `mcp/javascript/package.json` and both `manifest.json`
   (`mcp/python/tests/test_units.py` compares them). Commit. (The first version is 0.2.0, already set.)
2. Test: `scripts/dev/run mcp-test`; the last `release-mcp` run of the commit on GitHub must have passed.
3. Tag the commit and push the tag, which must be the version:

   ```sh
   git tag mcp-v0.2.0 && git push origin mcp-v0.2.0
   ```

   The workflow tests everything again, publishes to PyPI (approve the environment `pypi` if it asks), and makes a GitHub release with both `.mcpb` files.
4. Check <https://pypi.org/project/bartmachine-mcp/>, and the server itself: `python3 mcp/test_server.py uvx bartmachine-mcp`.
5. Open `bartmachine-python-0.2.0.mcpb` from the GitHub release in Claude Desktop, and fit a model with it.
6. Add the package to `packages` in `mcp/server.json`. Do it only now: the registry refuses a package that is not published.

   ```json
   { "registryType": "pypi", "identifier": "bartmachine-mcp", "version": "0.2.0", "runtimeHint": "uvx", "transport": { "type": "stdio" } }
   ```

   The registry checks that it is ours by the line `mcp-name` in `mcp/python/README.md`, which is there. Add the JavaScript entries in the same edit.
7. If that `version` of `server.json` is in the registry already, raise it. Then, in `mcp/`, `mcp-publisher validate`, `mcp-publisher login github` and
   `mcp-publisher publish` ([mcp_r.md](mcp_r.md) has the installation and the limits of the file).
8. In `mcp/README.md`, delete the sentence that says that the packages are not published yet.

A version on PyPI cannot be uploaded again: a bad release is yanked there and followed by the next patch number.
