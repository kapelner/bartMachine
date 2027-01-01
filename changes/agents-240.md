# What bartMachine offers to AI agents, for 2.4.0

## NEWS: Other
* The MCP servers (`mcp_serve()`) take `variance_prior_sd` in `fit_model` and `cross_validate`, and those in Python and JavaScript also `tune` with `heteroskedastic`, as R's did, and tell `sampling_error` in `summarize_model`.
  R's server loads RDS files of count models, which it refused. Its version is 0.3.0, and it needs bartMachine 2.4.0.
* The Agent Skill has a recipe for models built in the background, with their progress and an early stop, in R and the 13 other languages.

## FINISHED: 2.4.0: for CRAN and the registries of the other languages
- [x] **The MCP servers for 2.4.0** (`R/inst/mcp/`, `mcp/`, `mcp_releases/`): version 0.3.0 in all of them, on bartMachine 2.4.0, which is the first version on the registries. Compared with what 2.4.0
      added, they lacked `variance_prior_sd` (now in `fit_model` and `cross_validate`), and in Python and JavaScript `tune` of heteroskedastic models (refused, unlike in R) and `sampling_error` in the numbers of
      `summarize_model`. R's server refused the RDS file of a count model that it had saved itself. The servers now tell a client what makes a call long. Publishing them is open.
- [x] **The Agent Skill for 2.4.0** (`skills/bartmachine/`, plugin 0.4.0): a recipe "Building in the background: progress, and stopping early" in the recipe files of all 14 languages. Each asks for 1,000,000 draws and
      stops once there are 1,000, so it takes a second on any machine and checks that the model has fewer. SKILL.md says when to use it and what 2.4.0 added, and no longer advises against BART for counts.
      The plugin's and the marketplace's descriptions name all 14 languages. `llms.txt` names the count models and the checks, and that a factor may have more than two levels.

## ROADMAP
- "(2.4.0) Raise the servers' version from 0.2.0 ...": done but for the publishing, so it becomes: "- [ ] (2.4.0) Publish the MCP servers, version 0.3.0 (`mcp_releases/`), after `bartmachine` is on PyPI."
- "(2.4.0) The Agent Skill: a recipe for a build in the background ...": remove, done.
- New item under "The MCP server without R or a clone of the repository", no version planned: "- [ ] Fits in the background in the MCP servers. A client that stops waiting for a long call loses the model, as a server answers when a fit
  is done. Wanted: an option of the fit tools that returns a `build_id` at once, and a tool that tells the progress, stops the build or turns it into a `model_id`. R and Python have it from the package (`wait = FALSE`); the
  JavaScript server runs WebAssembly on one thread, so it would need a worker for the engine, without the draws made before a stop."
- New item: "- [ ] The recipes of the 13 other languages (`skills/bartmachine/references/`) run only with `scripts/dev/run test-lang LANG`, not on GitHub: `languages.yml` does not run them, `R-tests.yml -f checks=skill-recipes` only R's."
