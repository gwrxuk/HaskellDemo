# Climate Monitor

A comprehensive climate change monitoring system built with Haskell, featuring extreme weather tracking, data analytics, and real-time monitoring capabilities.

## Features

- **Real-time Weather Monitoring**: Track weather data from multiple stations worldwide
- **Extreme Weather Detection**: Automatically detect and classify extreme weather events
- **Climate Analytics**: Advanced analytics and trend analysis using statistical methods
- **Alert System**: Real-time alerts and warnings for extreme weather conditions
- **RESTful API**: Complete REST API built with Servant framework
- **Event Sourcing**: CQRS and Event Sourcing patterns for data consistency
- **PostgreSQL Integration**: Robust data storage with Beam ORM
- **Comprehensive Testing**: Property-based testing with QuickCheck

## Technology Stack

- **Language**: Haskell (GHC 9.4.8)
- **Framework**: Servant (RESTful API)
- **Database**: PostgreSQL with Beam ORM
- **Architecture**: CQRS + Event Sourcing
- **Testing**: Hspec + QuickCheck
- **DevOps**: Docker, Nix, GitHub Actions, Cachix
- **Build System**: Cabal

## Quick Start

### Prerequisites

- GHC 9.4.8 or later
- Cabal 3.10 or later
- PostgreSQL 15
- Docker (optional)

### Using Nix (Recommended)

```bash
# Enter development shell
nix-shell

# Build the project
cabal build

# Run tests
cabal test

# Start the server
cabal run climate-monitor-server
```

### Using Docker

```bash
# Start services
docker-compose up -d

# The API will be available at http://localhost:8080
```

### Manual Setup

1. **Install dependencies**:
   ```bash
   cabal update
   cabal build --only-dependencies
   ```

2. **Setup PostgreSQL**:
   ```bash
   createdb climate_monitor
   psql climate_monitor < database/init.sql
   ```

3. **Configure environment**:
   ```bash
   export DATABASE_URL="postgresql://climate_user:climate_pass@localhost:5432/climate_monitor"
   export WEATHER_API_KEY="your-api-key"
   ```

4. **Build and run**:
   ```bash
   cabal build
   cabal run climate-monitor-server
   ```

## API Documentation

The API provides endpoints for:

### Weather Data
- `GET /api/v1/weather` - Get weather data with filtering and pagination
- `POST /api/v1/weather` - Submit new weather data
- `GET /api/v1/weather/latest` - Get latest data from all stations
- `GET /api/v1/weather/{stationId}` - Get data for specific station

### Climate Events
- `GET /api/v1/events` - Get climate events
- `GET /api/v1/events/active` - Get active events
- `GET /api/v1/events/type/{type}` - Get events by type
- `GET /api/v1/events/location/{location}` - Get events by location

### Weather Stations
- `GET /api/v1/stations` - Get all weather stations
- `POST /api/v1/stations` - Register new station
- `PUT /api/v1/stations/{id}/status` - Update station status

### Alerts
- `GET /api/v1/alerts` - Get active alerts
- `POST /api/v1/alerts` - Issue new alert
- `DELETE /api/v1/alerts/{id}` - Deactivate alert

### Analytics
- `GET /api/v1/analytics/temperature-trends` - Temperature trend analysis
- `GET /api/v1/analytics/extreme-weather` - Extreme weather statistics
- `GET /api/v1/analytics/station/{id}/stats` - Station statistics

## Architecture

The system follows CQRS (Command Query Responsibility Segregation) and Event Sourcing patterns:

### Commands
- `RecordWeatherData` - Record new weather measurements
- `RegisterStation` - Register new weather station
- `IssueAlert` - Issue weather alert
- `DeactivateAlert` - Deactivate existing alert

### Events
- `WeatherDataReceived` - Weather data was recorded
- `ExtremeWeatherDetected` - Extreme weather conditions detected
- `AlertIssued` - Alert was issued
- `StationRegistered` - New station registered

### Read Models
- Weather data projections for queries
- Climate event aggregations
- Alert status views
- Analytics and statistics

## Database Schema

The system uses PostgreSQL with the following main tables:

- `weather_stations` - Weather monitoring stations
- `weather_data` - Real-time weather measurements
- `climate_events` - Extreme weather events
- `climate_alerts` - Weather alerts and warnings
- `stored_events` - Event sourcing store

## Testing

The project includes comprehensive tests:

```bash
# Run all tests
cabal test

# Run specific test suite
cabal test climate-monitor-test

# Run with coverage
cabal test --enable-coverage
```

### Test Categories

- **Unit Tests**: Individual component testing
- **Property Tests**: QuickCheck property-based testing
- **Integration Tests**: Database and API testing
- **Performance Tests**: Benchmarking with Criterion

## Development

### Code Style

The project follows standard Haskell conventions:

- Use `ormolu` for formatting
- Use `hlint` for linting
- Follow naming conventions in existing code

### Adding New Features

1. Define types in `ClimateMonitor.Types`
2. Add database schema in `ClimateMonitor.Database.Schema`
3. Implement queries in `ClimateMonitor.Database.Queries`
4. Add commands/events for CQRS
5. Extend API endpoints
6. Add comprehensive tests

### Performance Considerations

- Use database indexes for frequent queries
- Implement connection pooling
- Cache frequently accessed data
- Use materialized views for analytics

## Deployment

### Production Deployment

1. **Build Docker image**:
   ```bash
   docker build -t climate-monitor .
   ```

2. **Deploy with Docker Compose**:
   ```bash
   docker-compose -f docker-compose.prod.yml up -d
   ```

3. **Environment Variables**:
   - `DATABASE_URL` - PostgreSQL connection string
   - `WEATHER_API_KEY` - External weather API key
   - `PORT` - Server port (default: 8080)
   - `LOG_LEVEL` - Logging level (INFO, DEBUG, etc.)

### CI/CD Pipeline

The project uses GitHub Actions for:

- Automated testing on multiple GHC versions
- Code quality checks (hlint, ormolu)
- Docker image building and publishing
- Deployment to staging/production

## Configuration

Configuration can be provided via:

1. **YAML file** (`config/app.yaml`)
2. **Environment variables**
3. **Command line arguments**

Example configuration:

```yaml
database:
  host: "localhost"
  port: 5432
  name: "climate_monitor"
  user: "climate_user"
  password: "climate_pass"
  poolSize: 10

server:
  port: 8080
  host: "0.0.0.0"
  logLevel: "INFO"

weatherApiKey: "your-api-key"
```

## Contributing

1. Fork the repository
2. Create a feature branch
3. Make your changes with tests
4. Ensure all tests pass
5. Submit a pull request

## License

This project is licensed under the BSD-3-Clause License - see the LICENSE file for details.

## Acknowledgments

- Weather data provided by OpenWeatherMap API
- Built with the excellent Haskell ecosystem
- Inspired by modern climate monitoring needs
