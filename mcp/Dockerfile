# The bartMachine MCP server as a container image, for the MCP registry (server.json) and for clients that start servers with
# docker. Build from the repository root, so that the package is installed from the same commit:
#   docker build -f mcp/Dockerfile -t ghcr.io/kapelner/bartmachine-mcp:0.2.0 .
# Run (stdio): docker run -i --rm -v "$PWD:/data" ghcr.io/kapelner/bartmachine-mcp:0.2.0
FROM rocker/r-ver:4.5.2
LABEL io.modelcontextprotocol.server.name="io.github.kapelner/bartmachine"
LABEL org.opencontainers.image.source="https://github.com/kapelner/bartMachine"
LABEL org.opencontainers.image.description="MCP server for bartMachine: Bayesian additive regression trees with uncertainty"
# no label org.opencontainers.image.licenses: bartMachine is MIT, but the image also holds R (GPL), its packages and a Linux distribution (README.md)
RUN install2.r --error --skipinstalled Rcpp RcppEigen dqrng BH ggplot2 checkmate matrixStats jsonlite
COPY bartMachine /tmp/bartMachine
RUN rm -rf /tmp/bartMachine/vignettes && sed -i '/^VignetteBuilder/d' /tmp/bartMachine/DESCRIPTION \
    && R CMD INSTALL --no-docs /tmp/bartMachine && rm -rf /tmp/bartMachine
ENV BARTMACHINE_MCP_THREADS=2
WORKDIR /data
ENTRYPOINT ["Rscript", "-e", "bartMachine::mcp_serve()"]
