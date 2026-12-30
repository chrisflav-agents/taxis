# Build context is the repository root (see docker-compose.yaml's `build.context: ..`), so every
# COPY below is relative to the repo root, not this file's directory.

# ---- Frontend build ----
FROM node:22-slim AS frontend
WORKDIR /src
COPY frontend/package.json frontend/package-lock.json ./
RUN npm ci
COPY frontend/ ./
RUN npm run build

# ---- Backend build ----
# No official Lean4 base image is used here: elan is installed directly so the toolchain pinned by
# lean-toolchain (currently v4.37.1) is fetched exactly as `lake` would locally.
FROM debian:bookworm-slim AS backend
# `build-essential` provides a `cc` for leansqlite's bundled SQLite amalgamation (C bindings) —
# the Lean toolchain's own bundled clang isn't wired up as `cc`. `zlib1g-dev` provides the headers
# for `bindings/gzip.c`, which compresses API responses.
RUN apt-get update && apt-get install -y --no-install-recommends \
      ca-certificates curl git build-essential zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*
ENV ELAN_HOME=/root/.elan
ENV PATH="${ELAN_HOME}/bin:${PATH}"
# elan comes from a fixed release, checked against the SHA-256 of that release's asset, rather than
# from whatever the installer script on elan's default branch happens to be. To upgrade, change
# ELAN_VERSION and replace both checksums with `sha256sum` of the new release's tarballs.
ARG ELAN_VERSION=v4.5.0
ARG ELAN_SHA256_X86_64=797beeb1244d07a6887942f85b32b5c03339c5a69adbb24ffa6ca747eb6bd5e4
ARG ELAN_SHA256_AARCH64=bcbd317af7c5b6a14c55cbaa601045f4bd2513ec36ae38cc0764bd894e270695
RUN set -eu; \
    arch="$(uname -m)"; \
    case "$arch" in \
      x86_64) sum="$ELAN_SHA256_X86_64" ;; \
      aarch64) sum="$ELAN_SHA256_AARCH64" ;; \
      *) echo "no pinned elan build for $arch" >&2; exit 1 ;; \
    esac; \
    curl -sSfL -o /tmp/elan.tar.gz \
      "https://github.com/leanprover/elan/releases/download/${ELAN_VERSION}/elan-${arch}-unknown-linux-gnu.tar.gz"; \
    echo "${sum}  /tmp/elan.tar.gz" | sha256sum -c -; \
    tar -xzf /tmp/elan.tar.gz -C /tmp; \
    /tmp/elan-init -y --no-modify-path --default-toolchain none; \
    rm -f /tmp/elan.tar.gz /tmp/elan-init
WORKDIR /src
COPY lean-toolchain lakefile.lean lake-manifest.json Taxis.lean Main.lean Tests.lean ./
COPY Taxis ./Taxis
# The C sources the lakefile builds into the FFI library.
COPY bindings ./bindings
# `lake build taxis` (not the default `lake build`) so this doesn't also compile the `test` exe.
RUN lake build taxis

# ---- Runtime ----
FROM debian:bookworm-slim AS runtime
# `zlib1g` is what the binary's `-lz` resolves against at run time. It is already present in the
# base image (dpkg and apt depend on it), but naming it keeps that from being a coincidence.
RUN apt-get update && apt-get install -y --no-install-recommends \
      ca-certificates curl zlib1g \
    && rm -rf /var/lib/apt/lists/*
WORKDIR /app
COPY --from=backend /src/.lake/build/bin/taxis ./taxis
COPY --from=frontend /src/dist ./frontend/dist

# ISSUES_HOST must be 0.0.0.0 (not the default 127.0.0.1) to be reachable from outside the
# container. ISSUES_DB lives on the /data volume so the database survives container recreation.
ENV ISSUES_HOST=0.0.0.0 \
    ISSUES_PORT=8080 \
    ISSUES_DB=/data/issues.sqlite \
    ISSUES_FRONTEND_DIR=/app/frontend/dist

EXPOSE 8080
VOLUME ["/data"]

HEALTHCHECK --interval=30s --timeout=3s --start-period=5s \
  CMD curl -sf http://127.0.0.1:${ISSUES_PORT}/api/health || exit 1

ENTRYPOINT ["./taxis"]
