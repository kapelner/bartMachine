# Publishing the MCP server in R: the container image and the MCP registry

Part of [Releasing bartMachine for other languages](../foreign_language_releases/README.md). The other two servers: [mcp_python.md](mcp_python.md), [mcp_javascript.md](mcp_javascript.md).
What the servers do and how users set them up: [`mcp/README.md`](../mcp/README.md).

The R server is in the R package (`bartMachine::mcp_serve()`), so CRAN publishes it with bartMachine 2.3.0 ([R.md](../foreign_language_releases/R.md)) and nothing more is needed for users
who have R. What this file publishes is the container image `ghcr.io/kapelner/bartmachine-mcp`, for users with Docker and without R, and the server's entry
in the [MCP registry](https://registry.modelcontextprotocol.io), which all three servers share (`mcp/server.json`). Nothing has been published yet (2026-12-23).

## Before the first time

- bartMachine 2.3.0 is released and has its GitHub release, so that the image holds a released version.
- `.github/workflows/mcp-image.yml` is on `master`: GitHub starts a workflow by hand only if its file is there.
- `description` in `mcp/server.json` has at most 100 characters, the limit of the registry's schema (it has 96).
- `mcp-publisher` is installed: `brew install mcp-publisher`, or the binary from <https://github.com/modelcontextprotocol/registry/releases>.
- Read the licence question of the image in ROADMAP.md ("Licences: what is left of the audit"): it is labelled MIT, but also holds R and a Linux distribution.

## Step by step

1. For a later version, raise together: `version` and the image's tag in `mcp/server.json`, and `SERVER_VERSION` in
   `bartMachine/inst/mcp/bartmachine_mcp.R`. Commit. (The first version is 0.2.0, already set.)
2. Test: `scripts/dev/run mcp-test`.
3. Build, smoke-test and push the image, on the release tag. Without `push=true` the workflow only builds and tests it:

   ```sh
   gh workflow run mcp-image.yml --ref <tag> -f push=true
   ```

   It pushes the tags `<version of mcp/server.json>` and `latest`.
4. First time only: make the package public in its settings on GitHub (new packages start private). The registry cannot check a private image.
5. Try it as a user would: `docker logout ghcr.io`, then `docker run -i --rm ghcr.io/kapelner/bartmachine-mcp:0.2.0` must start.
6. Publish the entry in the MCP registry, in the folder `mcp/`:

   ```sh
   mcp-publisher validate
   mcp-publisher login github
   mcp-publisher publish
   ```

   The login as `kapelner` gives the right to the name `io.github.kapelner/bartmachine`. The registry checks that the image is ours by the label
   `io.modelcontextprotocol.server.name` in `mcp/Dockerfile`.
7. Look the server up: `curl "https://registry.modelcontextprotocol.io/v0.1/servers?search=io.github.kapelner/bartmachine"`.

A published version of the registry cannot change. If the Python and JavaScript packages come later than the image, add them to `packages` and raise
`version` in `server.json` (for example to 0.2.1) before publishing it again; the image's `identifier` keeps the tag that was pushed.
