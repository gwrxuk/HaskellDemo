# Climate Monitor Makefile

.PHONY: help build test clean run docker setup lint format docs

# Default target
help:
	@echo "Climate Monitor - Available commands:"
	@echo "  build     - Build the project"
	@echo "  test      - Run all tests"
	@echo "  run       - Run the server"
	@echo "  clean     - Clean build artifacts"
	@echo "  setup     - Setup development environment"
	@echo "  docker    - Build and run with Docker"
	@echo "  lint      - Run linter (hlint)"
	@echo "  format    - Format code (ormolu)"
	@echo "  docs      - Generate documentation"
	@echo "  db-setup  - Setup database"
	@echo "  db-reset  - Reset database"

# Build the project
build:
	cabal build

# Run tests
test:
	cabal test --test-show-details=always

# Run the server
run:
	cabal run climate-monitor-server

# Clean build artifacts
clean:
	cabal clean
	rm -rf dist-newstyle/

# Setup development environment
setup:
	cabal update
	cabal build --only-dependencies --enable-tests --enable-benchmarks
	@echo "Development environment setup complete"

# Docker commands
docker:
	docker-compose up --build

docker-test:
	docker-compose -f docker-compose.test.yml up --build --abort-on-container-exit

# Code quality
lint:
	hlint src/ app/ test/

format:
	find src app test -name "*.hs" | xargs ormolu --mode inplace

format-check:
	find src app test -name "*.hs" | xargs ormolu --mode check

# Documentation
docs:
	cabal haddock --enable-doc-index

# Database management
db-setup:
	docker-compose up -d postgres
	sleep 10
	psql -h localhost -U climate_user -d climate_monitor -f database/init.sql

db-reset:
	docker-compose down -v
	docker-compose up -d postgres
	sleep 10
	psql -h localhost -U climate_user -d climate_monitor -f database/init.sql

# Development helpers
watch:
	ghcid --command="cabal repl" --test=":main"

repl:
	cabal repl

# Benchmarks
bench:
	cabal bench

# Coverage
coverage:
	cabal test --enable-coverage
	@echo "Coverage report generated in dist-newstyle/"

# CI/CD simulation
ci: format-check lint test
	@echo "CI checks passed!"

# Release preparation
release-check: clean build test docs
	@echo "Release ready!"

# Quick development cycle
dev: format build test
	@echo "Development cycle complete!"
