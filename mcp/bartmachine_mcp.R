#!/usr/bin/env Rscript
# The MCP server now comes with the R package (bartMachine >= 2.3.0): start it with
#   Rscript -e "bartMachine::mcp_serve()"
# This file is kept so that client configurations naming it keep working; it starts the installed package's server.
bartMachine::mcp_serve()
