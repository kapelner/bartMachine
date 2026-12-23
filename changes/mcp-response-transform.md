# response_transform = "log" in the MCP servers

## NEWS: New options
* The MCP servers (R, Python and JavaScript) fit models of `log(y)`: `fit_model` and `cross_validate` have `response_transform: "log"` for a positive
  response. Predictions and the errors of `cross_validate` are on the scale of `y`; the other tools' answers are about `log(y)` and say so in `scale`. The
  tools that check the noise suggest it, besides `heteroskedastic`, for a positive right-skewed response.

## FINISHED: Models of log(y) (`response_transform`)
- [x] **`response_transform` in the three MCP servers**: an argument of `fit_model` (also with `tune`) and of `cross_validate`, whose errors are on the scale of y
      for the comparison with a model of y. In Python and JavaScript the package has a model of log(y) as an `ExtendedModel`; the servers use its trees and the
      logarithms of the response, so that every tool that R's server has for such a model works (importance, selection, tests, partial dependence, the checks
      of the noise, convergence, plots). A linear part, random intercepts and heteroskedastic noise are refused by the tools that refuse them for a model of
      y. A response with values of 0 or below, classes and censoring are refused with the same message by all three. Evidence: `mcp/test_server.py` compares every
      tool with the same tool of a model fitted to the logarithms, and the prediction intervals with the exponentials of that model's;
      `mcp/test_same_answers.py` compares the three servers (also with additions, tuned, cross-validated and through each other's model files).

## ROADMAP
- Remove the item "`response_transform` in the MCP servers" with its heading (2.4.0): done. In FINISHED.md, the entry on `response_transform` in the C and C++
  interfaces ends with "The MCP servers do not offer it yet (ROADMAP.md, 2.4.0)": drop that sentence.
