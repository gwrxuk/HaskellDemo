{ pkgs ? import <nixpkgs> {} }:

let
  ghcVersion = "ghc948";
  hsPkgs = pkgs.haskell.packages.${ghcVersion};
in
pkgs.mkShell {
  buildInputs = with pkgs; [
    # Haskell toolchain
    hsPkgs.ghc
    hsPkgs.cabal-install
    hsPkgs.haskell-language-server
    hsPkgs.hlint
    hsPkgs.ormolu
    hsPkgs.ghcid
    
    # Database
    postgresql_15
    
    # Development tools
    docker
    docker-compose
    git
    curl
    jq
    
    # System dependencies
    pkg-config
    zlib
    
    # For beam-postgres
    libpq
  ];

  shellHook = ''
    echo "Climate Monitor Development Environment"
    echo "======================================"
    echo "GHC version: $(ghc --version)"
    echo "Cabal version: $(cabal --version)"
    echo ""
    echo "Available commands:"
    echo "  cabal build         - Build the project"
    echo "  cabal test          - Run tests"
    echo "  cabal run           - Run the server"
    echo "  docker-compose up   - Start PostgreSQL"
    echo ""
    
    # Set up PostgreSQL if not running
    export PGDATA="$PWD/.postgres"
    export PGHOST="localhost"
    export PGPORT="5432"
    export PGDATABASE="climate_monitor"
    export PGUSER="climate_user"
    export PGPASSWORD="climate_pass"
  '';
}
