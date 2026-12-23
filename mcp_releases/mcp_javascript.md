# Publishing the MCP server in JavaScript: npm, the Claude Desktop extension and the MCP registry

Part of [Releasing bartMachine for other languages](../foreign_language_releases/README.md). The other two servers: [mcp_r.md](mcp_r.md), [mcp_python.md](mcp_python.md).

The package is `bartmachine-mcp` on npm (`mcp/javascript/`, started by `npx -y bartmachine-mcp`). It carries the engine as WebAssembly, so it does not need
the npm package `bartmachine`, and nothing has to be published before it. The workflow `release-mcp.yml` builds, tests and publishes it **together with the
Python server**, on one tag, `mcp-vX.Y.Z`. Built and tested on GitHub; not tried yet: publishing, and the extension in Claude Desktop (2026-12-23).

The tag also starts the upload to PyPI, which is not to happen before `bartmachine` is there. To publish the JavaScript server earlier, do only step 3 of
"The first release" with the tarball of a rehearsal run, and leave the tag, and with it the extensions, for later.

## Still missing in this server

Ordinal models: `tune` in `fit_model`, `variable_importance`, `variable_selection` and `importance_test` take them in R's server only; this one refuses them and
says so. It needs the functions of ROADMAP.md's item "Ordinal models in the other languages" in `javascript/` first. This does not stop a release.

## The first release

npm has no pending trusted publishers, so the first version is published by hand.

1. Do steps 1 to 3 of [mcp_python.md](mcp_python.md): the version, the tests and the tag `mcp-v0.2.0`. The workflow's job `npm` is skipped, since the variable
   of step 4 is not set.
2. Find the workflow's run on that tag and download its npm tarball:

   ```sh
   gh run list --workflow release-mcp.yml --branch mcp-v0.2.0
   gh run download <run id> --name npm-tarball
   ```
3. Publish it, with two-factor authentication:

   ```sh
   npm login
   npm publish --access public ./bartmachine-mcp-0.2.0.tgz
   ```
4. On npmjs.com, in the package's settings, set the trusted publisher: owner `kapelner`, repository `bartMachine`, workflow `release-mcp.yml`, environment
   `npm`. Make that environment on GitHub if `foreign_language_releases/javascript.md` has not, and set the repository's variable:

   ```sh
   gh variable set NPM_MCP_TRUSTED_PUBLISHING --body true
   ```
5. Go on with "After every release".

## Later releases

Raise the version and push the tag (steps 1 to 3 of [mcp_python.md](mcp_python.md)): the job `npm` publishes the package.

## After every release

1. Check <https://www.npmjs.com/package/bartmachine-mcp>, and the server itself: `python3 mcp/test_server.py npx -y bartmachine-mcp`.
2. Open `bartmachine-javascript-0.2.0.mcpb` from the GitHub release in Claude Desktop, and fit a model with it.
3. Add the npm package and the extension to `packages` in `mcp/server.json`. Do it only now: the registry refuses a package that is not published.

   ```json
   { "registryType": "npm", "identifier": "bartmachine-mcp", "version": "0.2.0", "runtimeHint": "npx", "transport": { "type": "stdio" } },
   { "registryType": "mcpb", "identifier": "https://github.com/kapelner/bartMachine/releases/download/mcp-v0.2.0/bartmachine-javascript-0.2.0.mcpb",
     "fileSha256": "<sha256sum of the file>", "transport": { "type": "stdio" } }
   ```

   The registry checks that the package is ours by `mcpName` in `mcp/javascript/package.json`, which is there.
4. If that `version` of `server.json` is in the registry already, raise it. Then, in `mcp/`, `mcp-publisher validate`, `mcp-publisher login github` and
   `mcp-publisher publish` ([mcp_r.md](mcp_r.md) has the installation and the limits of the file).
5. In `mcp/README.md`, delete the sentence that says that the packages are not published yet.
