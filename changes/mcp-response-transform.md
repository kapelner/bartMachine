# response_transform = "log" in the MCP servers

## NEWS: New options
* The MCP servers (R, Python and JavaScript) fit models of `log(y)`: `fit_model` and `cross_validate` have `response_transform: "log"` for a positive
  response. Predictions and the errors of `cross_validate` are on the scale of `y`; the other tools' answers are about `log(y)` and say so in `scale`. The
  tools that check the noise suggest it, besides `heteroskedastic`, for a positive right-skewed response.
