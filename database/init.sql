-- Climate Monitor Database Initialization Script
-- This script sets up the initial database structure and sample data

-- Create extensions
CREATE EXTENSION IF NOT EXISTS "uuid-ossp";
CREATE EXTENSION IF NOT EXISTS "postgis";

-- Create enum types
DO $$ BEGIN
    CREATE TYPE extreme_weather_type AS ENUM (
        'Hurricane', 'Tornado', 'Flood', 'Drought', 
        'Heatwave', 'Blizzard', 'Wildfire', 'Earthquake'
    );
EXCEPTION
    WHEN duplicate_object THEN null;
END $$;

DO $$ BEGIN
    CREATE TYPE alert_level AS ENUM ('Info', 'Warning', 'Severe', 'Critical');
EXCEPTION
    WHEN duplicate_object THEN null;
END $$;

-- Insert sample weather stations
INSERT INTO weather_stations (
    id, name, latitude, longitude, elevation, country, region, active, installation_date
) VALUES 
    ('NYC001', 'New York Central Park', 40.7829, -73.9654, 42.0, 'USA', 'Northeast', true, NOW()),
    ('LON001', 'London Heathrow', 51.4700, -0.4543, 25.0, 'UK', 'Southeast', true, NOW()),
    ('TOK001', 'Tokyo Haneda', 35.5494, 139.7798, 6.0, 'Japan', 'Kanto', true, NOW()),
    ('SYD001', 'Sydney Observatory Hill', -33.8591, 151.2057, 39.0, 'Australia', 'NSW', true, NOW()),
    ('BER001', 'Berlin Tempelhof', 52.4728, 13.4034, 50.0, 'Germany', 'Brandenburg', true, NOW())
ON CONFLICT (id) DO NOTHING;

-- Insert sample weather data
INSERT INTO weather_data (
    id, station_id, timestamp, temperature, humidity, pressure, 
    wind_speed, wind_direction, rainfall, visibility, uv_index
) VALUES 
    (uuid_generate_v4(), 'NYC001', NOW() - INTERVAL '1 hour', 22.5, 65.0, 1013.25, 3.2, 180.0, 0.0, 10.0, 5.0),
    (uuid_generate_v4(), 'NYC001', NOW() - INTERVAL '2 hours', 21.8, 68.0, 1012.80, 2.8, 175.0, 0.0, 10.0, 4.0),
    (uuid_generate_v4(), 'LON001', NOW() - INTERVAL '1 hour', 15.2, 78.0, 1018.50, 4.5, 220.0, 2.5, 8.0, 2.0),
    (uuid_generate_v4(), 'LON001', NOW() - INTERVAL '2 hours', 14.8, 80.0, 1019.20, 5.2, 225.0, 3.2, 7.5, 1.0),
    (uuid_generate_v4(), 'TOK001', NOW() - INTERVAL '1 hour', 28.5, 72.0, 1008.75, 2.1, 90.0, 0.0, 12.0, 8.0),
    (uuid_generate_v4(), 'SYD001', NOW() - INTERVAL '1 hour', 18.3, 55.0, 1022.40, 6.8, 135.0, 0.0, 15.0, 3.0),
    (uuid_generate_v4(), 'BER001', NOW() - INTERVAL '1 hour', 12.7, 82.0, 1015.60, 3.9, 200.0, 1.8, 9.0, 2.0)
ON CONFLICT DO NOTHING;

-- Insert sample climate events
INSERT INTO climate_events (
    id, type, location, latitude, longitude, start_time, end_time,
    intensity, description, affected_area, estimated_damage
) VALUES 
    (uuid_generate_v4(), 'Hurricane', 'Gulf Coast', 29.7604, -95.3698, NOW() - INTERVAL '6 hours', NULL, 
     8.5, 'Category 3 hurricane approaching Gulf Coast', 2500.0, 50000000.0),
    (uuid_generate_v4(), 'Heatwave', 'Phoenix Metro', 33.4484, -112.0740, NOW() - INTERVAL '2 days', NULL,
     9.2, 'Extreme heat warning with temperatures exceeding 45°C', 1200.0, 5000000.0),
    (uuid_generate_v4(), 'Flood', 'Mississippi Valley', 38.6270, -90.1994, NOW() - INTERVAL '1 day', NOW() - INTERVAL '6 hours',
     6.8, 'Flash flooding due to heavy rainfall', 800.0, 15000000.0)
ON CONFLICT DO NOTHING;

-- Insert sample climate alerts
INSERT INTO climate_alerts (
    id, level, type, location, message, issued_at, valid_until, active
) VALUES 
    (uuid_generate_v4(), 'Severe', 'Hurricane', 'Gulf Coast', 
     'Hurricane warning in effect. Seek shelter immediately.', 
     NOW() - INTERVAL '2 hours', NOW() + INTERVAL '12 hours', true),
    (uuid_generate_v4(), 'Critical', 'Heatwave', 'Phoenix Metro',
     'Extreme heat warning. Avoid outdoor activities during peak hours.',
     NOW() - INTERVAL '1 day', NOW() + INTERVAL '2 days', true),
    (uuid_generate_v4(), 'Warning', 'Flood', 'Mississippi Valley',
     'Flood watch in effect. Monitor local conditions.',
     NOW() - INTERVAL '6 hours', NOW() + INTERVAL '6 hours', true)
ON CONFLICT DO NOTHING;

-- Create indexes for better performance
CREATE INDEX IF NOT EXISTS idx_weather_data_station_time ON weather_data(station_id, timestamp DESC);
CREATE INDEX IF NOT EXISTS idx_weather_data_temperature ON weather_data(temperature);
CREATE INDEX IF NOT EXISTS idx_climate_events_type_time ON climate_events(type, start_time DESC);
CREATE INDEX IF NOT EXISTS idx_climate_events_location ON climate_events USING gin(to_tsvector('english', location));
CREATE INDEX IF NOT EXISTS idx_climate_alerts_level_active ON climate_alerts(level, active) WHERE active = true;
CREATE INDEX IF NOT EXISTS idx_stored_events_type_time ON stored_events(event_type, timestamp);

-- Create materialized view for weather statistics
CREATE MATERIALIZED VIEW IF NOT EXISTS weather_statistics AS
SELECT 
    station_id,
    DATE_TRUNC('day', timestamp) as date,
    AVG(temperature) as avg_temperature,
    MIN(temperature) as min_temperature,
    MAX(temperature) as max_temperature,
    AVG(humidity) as avg_humidity,
    AVG(pressure) as avg_pressure,
    AVG(wind_speed) as avg_wind_speed,
    MAX(wind_speed) as max_wind_speed,
    SUM(rainfall) as total_rainfall,
    COUNT(*) as data_points
FROM weather_data
GROUP BY station_id, DATE_TRUNC('day', timestamp)
ORDER BY station_id, date;

-- Create unique index on the materialized view
CREATE UNIQUE INDEX IF NOT EXISTS weather_statistics_station_date_idx 
ON weather_statistics(station_id, date);

-- Create function to refresh weather statistics
CREATE OR REPLACE FUNCTION refresh_weather_statistics()
RETURNS void AS $$
BEGIN
    REFRESH MATERIALIZED VIEW CONCURRENTLY weather_statistics;
END;
$$ LANGUAGE plpgsql;

-- Create function to cleanup old data
CREATE OR REPLACE FUNCTION cleanup_old_data(days_to_keep INTEGER DEFAULT 90)
RETURNS void AS $$
BEGIN
    -- Delete old weather data (keep last 90 days by default)
    DELETE FROM weather_data 
    WHERE timestamp < NOW() - (days_to_keep || ' days')::INTERVAL;
    
    -- Delete old stored events (keep last 90 days by default)
    DELETE FROM stored_events 
    WHERE timestamp < NOW() - (days_to_keep || ' days')::INTERVAL;
    
    -- Deactivate old alerts
    UPDATE climate_alerts 
    SET active = false 
    WHERE valid_until < NOW() AND active = true;
    
    -- Refresh statistics after cleanup
    PERFORM refresh_weather_statistics();
END;
$$ LANGUAGE plpgsql;

-- Grant permissions
GRANT ALL PRIVILEGES ON ALL TABLES IN SCHEMA public TO climate_user;
GRANT ALL PRIVILEGES ON ALL SEQUENCES IN SCHEMA public TO climate_user;
GRANT EXECUTE ON ALL FUNCTIONS IN SCHEMA public TO climate_user;

-- Create trigger to automatically refresh statistics daily
CREATE OR REPLACE FUNCTION schedule_statistics_refresh()
RETURNS void AS $$
BEGIN
    -- This would typically be handled by a cron job or scheduler
    -- For demo purposes, we'll just create the function
    PERFORM refresh_weather_statistics();
END;
$$ LANGUAGE plpgsql;

COMMENT ON DATABASE climate_monitor IS 'Climate monitoring and extreme weather tracking system';
COMMENT ON TABLE weather_stations IS 'Weather monitoring stations worldwide';
COMMENT ON TABLE weather_data IS 'Real-time weather measurements from stations';
COMMENT ON TABLE climate_events IS 'Extreme weather events and climate incidents';
COMMENT ON TABLE climate_alerts IS 'Weather alerts and warnings for public safety';
COMMENT ON TABLE stored_events IS 'Event sourcing store for all domain events';
COMMENT ON MATERIALIZED VIEW weather_statistics IS 'Daily aggregated weather statistics by station';
