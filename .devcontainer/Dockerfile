# The agent-sandbox R image plus what arl's checks need that it lacks: the
# suggested packages (binaries, from r2u) and the tools R CMD check calls. The
# agent has no sudo, so system packages are added here.
FROM ghcr.io/wwbrannon/agent-sandbox-r:v2.2.0@sha256:d0d8385daa8d4e11afaea603add903b92c7f446780307244595ba88492e798c0

USER root
RUN apt-get update -qq && apt-get install -y --no-install-recommends \
        r-cran-covr r-cran-jinjar r-cran-lintr \
        aspell aspell-en tidy \
    && apt-get clean && rm -rf /var/lib/apt/lists/*
USER agent
# The agent's own R library, since it can't write the system one. R only uses it
# if it exists.
RUN mkdir -p "$(Rscript -e 'cat(path.expand(Sys.getenv("R_LIBS_USER")))')"
