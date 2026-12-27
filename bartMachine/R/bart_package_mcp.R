#' Serve bartMachine to AI Assistants (an MCP Server)
#'
#' @description
#' Starts a server of the Model Context Protocol (MCP) on standard input and output, so that AI assistants and agents that do not write R
#' (Claude Desktop, Claude Code, Cursor, VS Code, ...) can fit bartMachine models and use them: fits for regression and classification
#' (also multiclass, ordinal and censored), causal effects, survival, competing risks, recurrent events and hurdle models, predictions with
#' credible and prediction intervals, summaries, variable importance and selection, permutation tests, convergence diagnostics, partial
#' dependence, cross-validation, and saving and loading models in the model file that every language of bartMachine reads. The call
#' returns when the client closes the connection.
#'
#' @details
#' An assistant starts the server itself, as a program: its MCP configuration names the command \code{Rscript} with the arguments
#' \code{-e} and \code{bartMachine::mcp_serve()}. For example, in Claude Code:
#' \preformatted{claude mcp add bartmachine -- Rscript -e "bartMachine::mcp_serve()"}
#' and in the JSON configuration of Claude Desktop, Cursor and other clients:
#' \preformatted{"bartmachine": {"command": "Rscript", "args": ["-e", "bartMachine::mcp_serve()"]}}
#' Installing bartMachine and the package \pkg{jsonlite} is the whole setup. The tools and their arguments are listed in \code{mcp/README.md}
#' of the repository; the server's own description of them is what the assistant reads.
#'
#' Only protocol messages are written to standard output; the package's own output goes to standard error. Models live in the server
#' until it stops. The server sets \code{options(bartMachine.verbose = FALSE)}. Do not call this function in an interactive session:
#' it reads standard input until it is closed.
#'
#' @param threads The number of threads of the engine, or \code{NULL} for the environment variable \code{BARTMACHINE_MCP_THREADS}, else 2.
#'   Results for a given seed do not depend on it.
#'
#' @return \code{NULL}, invisibly, when the client has closed the connection.
#'
#' @seealso \code{\link{bartMachine}}, \code{\link{bart_machine_save}}
#' @author Adam Kapelner
#' @examples
#' \dontrun{
#' # from a shell, as an MCP client starts it:
#' #   Rscript -e "bartMachine::mcp_serve()"
#' }
#' @export
mcp_serve = function(threads = NULL){
	assert_int(threads, lower = 1, null.ok = TRUE)
	if (!requireNamespace("jsonlite", quietly = TRUE)){
		stop("mcp_serve() needs the package jsonlite: install.packages(\"jsonlite\").", call. = FALSE)
	}
	if (!is.null(threads)){
		Sys.setenv(BARTMACHINE_MCP_THREADS = as.integer(threads))
	}
	script = system.file("mcp", "bartmachine_mcp.R", package = "bartMachine")
	if (!nzchar(script)){
		stop("The MCP server is missing from this installation of bartMachine: reinstall the package.", call. = FALSE)
	}
	sys.source(script, envir = new.env(parent = globalenv()), keep.source = FALSE)
	invisible(NULL)
}
