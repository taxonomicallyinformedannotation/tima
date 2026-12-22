# Use the Bioconductor base image
FROM bioconductor/bioconductor_docker:RELEASE_3_24-R-4.6.2

# Add a non-root user and set up the R library and working directories
RUN useradd -m tima-user && \
    mkdir -p /home/tima-user/R/site-library && \
    mkdir -p /home/tima-user/.tima/data && \
    mkdir -p /home/tima-user/.tima/_targets && \
    chown -R tima-user:tima-user /home/tima-user

# Set the R library path to the new directory
ENV R_LIBS_USER=/home/tima-user/R/site-library

# Make pak resolve the Bioconductor release of the base image rather than the
# release its own R-to-Bioconductor mapping guesses
ENV R_BIOC_VERSION=${BIOCONDUCTOR_VERSION}

# Switch to the non-root user
USER tima-user
WORKDIR /home/tima-user

# Install Rust toolchain needed to compile the mztabm dependency from source
RUN curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y --default-toolchain 1.100.1 --profile minimal
ENV PATH="/home/tima-user/.cargo/bin:${PATH}"

# Base dependency installation (cached across builds)
RUN Rscript -e "install.packages('pak')"

# Install R/Bioconductor dependencies from DESCRIPTION (cached across code-only commits)
COPY --chown=tima-user:tima-user DESCRIPTION /home/tima-user/app/DESCRIPTION
WORKDIR /home/tima-user/app
RUN Rscript -e "options(timeout = 600); pak::local_install_deps('/home/tima-user/app', dependencies = TRUE, ask = FALSE); pak::cache_clean()" && \
    rm -rf /home/tima-user/.cargo/registry/cache /home/tima-user/.cargo/registry/src

# Invalidate layer cache and embed metadata when a new Git commit is pushed
ARG GIT_COMMIT=unknown
ENV GIT_COMMIT=${GIT_COMMIT}
LABEL org.opencontainers.image.revision="${GIT_COMMIT}"

# Copy the repository source code into the container with correct permissions
COPY --chown=tima-user:tima-user . /home/tima-user/app
WORKDIR /home/tima-user/app

# Install package locally from the current commit without reinstalling deps,
# then run the post-install setup (Python env and ~/.tima workspace with _targets.R).
# install_tima() is not used here because it would reinstall tima from
# r-universe instead of keeping the current commit.
RUN Rscript -e "options(timeout = 600); pak::local_install('/home/tima-user/app', dependencies = FALSE, ask = FALSE)" && \
    Rscript -e "tima:::setup_virtualenv(); tima:::copy_backbone()"

# Expose the necessary ports for Shiny
EXPOSE 3838

# Disable healthcheck
HEALTHCHECK NONE

# Define default command
CMD ["Rscript", "-e", "tima::run_app(reinstall = FALSE)"]
