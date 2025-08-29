# Multi-stage build for optimal image size
FROM haskell:9.4.8 AS builder

WORKDIR /app

# Install system dependencies
RUN apt-get update && apt-get install -y \
    libpq-dev \
    pkg-config \
    && rm -rf /var/lib/apt/lists/*

# Copy cabal files first for better caching
COPY climate-monitor.cabal cabal.project ./

# Update cabal and install dependencies
RUN cabal update && cabal build --only-dependencies

# Copy source code
COPY . .

# Build the application
RUN cabal build --enable-optimization=2

# Find and copy the executable
RUN find dist-newstyle -name "climate-monitor-server" -type f -executable -exec cp {} /app/climate-monitor-server \;

# Runtime stage
FROM debian:bullseye-slim

# Install runtime dependencies
RUN apt-get update && apt-get install -y \
    libpq5 \
    ca-certificates \
    && rm -rf /var/lib/apt/lists/*

# Create non-root user
RUN useradd -m -u 1000 climate

WORKDIR /app

# Copy executable from builder stage
COPY --from=builder /app/climate-monitor-server /app/climate-monitor-server

# Copy configuration files
COPY --chown=climate:climate config/ /app/config/

# Set ownership
RUN chown -R climate:climate /app

USER climate

EXPOSE 8080

HEALTHCHECK --interval=30s --timeout=10s --start-period=5s --retries=3 \
    CMD curl -f http://localhost:8080/health || exit 1

CMD ["/app/climate-monitor-server"]
