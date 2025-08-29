#!/usr/bin/env python3
"""
Climate Monitor Demo Server
A simple Python server to demonstrate the Climate Monitor API
"""

from flask import Flask, jsonify, request, send_from_directory
from flask_cors import CORS
import json
import random
from datetime import datetime, timedelta
import uuid

app = Flask(__name__)
CORS(app)

# Sample data
sample_stations = [
    {
        "id": "NYC001",
        "name": "New York Central Park",
        "latitude": 40.7829,
        "longitude": -73.9654,
        "elevation": 42.0,
        "country": "USA",
        "region": "Northeast",
        "active": True,
        "installationDate": "2023-01-01T00:00:00Z"
    },
    {
        "id": "LON001", 
        "name": "London Heathrow",
        "latitude": 51.4700,
        "longitude": -0.4543,
        "elevation": 25.0,
        "country": "UK",
        "region": "Southeast",
        "active": True,
        "installationDate": "2023-01-01T00:00:00Z"
    },
    {
        "id": "TOK001",
        "name": "Tokyo Haneda", 
        "latitude": 35.5494,
        "longitude": 139.7798,
        "elevation": 6.0,
        "country": "Japan",
        "region": "Kanto",
        "active": True,
        "installationDate": "2023-01-01T00:00:00Z"
    }
]

def generate_weather_data(station_id, hours_ago=0):
    base_temp = {"NYC001": 20, "LON001": 15, "TOK001": 25}.get(station_id, 20)
    return {
        "id": str(uuid.uuid4()),
        "stationId": station_id,
        "timestamp": (datetime.now() - timedelta(hours=hours_ago)).isoformat() + "Z",
        "temperature": base_temp + random.uniform(-5, 5),
        "humidity": random.uniform(40, 80),
        "pressure": random.uniform(1000, 1020),
        "windSpeed": random.uniform(0, 15),
        "windDirection": random.uniform(0, 360),
        "rainfall": random.uniform(0, 10),
        "visibility": random.uniform(5, 15),
        "uvIndex": random.uniform(1, 10) if random.random() > 0.2 else None
    }

def generate_climate_event():
    event_types = ["Hurricane", "Flood", "Heatwave", "Tornado"]
    locations = ["Gulf Coast", "California", "Florida", "Texas"]
    
    return {
        "id": str(uuid.uuid4()),
        "type": random.choice(event_types),
        "location": random.choice(locations),
        "latitude": random.uniform(25, 45),
        "longitude": random.uniform(-125, -70),
        "startTime": (datetime.now() - timedelta(hours=random.randint(1, 48))).isoformat() + "Z",
        "endTime": None if random.random() > 0.5 else (datetime.now() - timedelta(hours=random.randint(0, 24))).isoformat() + "Z",
        "intensity": random.uniform(5, 10),
        "description": f"Extreme weather event detected in the region",
        "affectedArea": random.uniform(100, 2000),
        "estimatedDamage": random.uniform(1000000, 50000000) if random.random() > 0.3 else None
    }

def generate_alert():
    alert_levels = ["Info", "Warning", "Severe", "Critical"]
    event_types = ["Hurricane", "Flood", "Heatwave", "Tornado"]
    locations = ["New York", "London", "Tokyo", "Sydney"]
    
    return {
        "id": str(uuid.uuid4()),
        "level": random.choice(alert_levels),
        "type": random.choice(event_types),
        "location": random.choice(locations),
        "message": f"Weather alert issued for {random.choice(locations)}",
        "issuedAt": (datetime.now() - timedelta(hours=random.randint(0, 6))).isoformat() + "Z",
        "validUntil": (datetime.now() + timedelta(hours=random.randint(6, 24))).isoformat() + "Z",
        "active": True
    }

# Serve frontend files
@app.route('/')
def index():
    return send_from_directory('frontend', 'index.html')

@app.route('/<path:filename>')
def serve_static(filename):
    return send_from_directory('frontend', filename)

# API Routes
@app.route('/api/v1/health')
def health():
    return "Climate Monitor API is healthy (Demo Mode)"

@app.route('/api/v1/weather')
def get_weather():
    station = request.args.get('station')
    limit = int(request.args.get('limit', 50))
    
    weather_data = []
    stations_to_use = [station] if station else [s["id"] for s in sample_stations]
    
    for station_id in stations_to_use:
        for i in range(min(limit // len(stations_to_use), 10)):
            weather_data.append(generate_weather_data(station_id, i))
    
    return jsonify({
        "data": weather_data,
        "total": len(weather_data),
        "page": 1,
        "perPage": limit
    })

@app.route('/api/v1/weather/latest')
def get_latest_weather():
    latest_data = []
    for station in sample_stations:
        latest_data.append(generate_weather_data(station["id"]))
    return jsonify(latest_data)

@app.route('/api/v1/weather/<station_id>')
def get_weather_by_station(station_id):
    limit = int(request.args.get('limit', 10))
    weather_data = [generate_weather_data(station_id, i) for i in range(limit)]
    return jsonify(weather_data)

@app.route('/api/v1/stations')
def get_stations():
    return jsonify(sample_stations)

@app.route('/api/v1/stations/active')
def get_active_stations():
    active_stations = [s for s in sample_stations if s["active"]]
    return jsonify(active_stations)

@app.route('/api/v1/events')
def get_events():
    limit = int(request.args.get('limit', 5))
    events = [generate_climate_event() for _ in range(limit)]
    return jsonify(events)

@app.route('/api/v1/events/active')
def get_active_events():
    events = [generate_climate_event() for _ in range(3)]
    # Make some events active (no end time)
    for event in events:
        if random.random() > 0.5:
            event["endTime"] = None
    return jsonify([e for e in events if e["endTime"] is None])

@app.route('/api/v1/alerts')
def get_alerts():
    alerts = [generate_alert() for _ in range(random.randint(2, 6))]
    return jsonify({
        "alerts": alerts,
        "activeCount": len(alerts)
    })

@app.route('/api/v1/analytics/temperature-trends')
def get_temperature_trends():
    # Generate sample temperature trend data
    now = datetime.now()
    data_points = []
    
    for i in range(24):  # Last 24 hours
        timestamp = now - timedelta(hours=23-i)
        temperature = 20 + 5 * random.random() + 2 * (i/24)  # Slight upward trend
        data_points.append([timestamp.isoformat() + "Z", temperature])
    
    return jsonify(data_points)

@app.route('/api/v1/analytics/extreme-weather')
def get_extreme_weather_stats():
    stats = [
        ["Hurricane", random.randint(1, 5)],
        ["Flood", random.randint(2, 8)],
        ["Heatwave", random.randint(1, 3)],
        ["Tornado", random.randint(0, 2)]
    ]
    return jsonify(stats)

if __name__ == '__main__':
    print("🌍 Climate Monitor Demo Server Starting...")
    print("📊 Dashboard: http://localhost:8080")
    print("🔌 API: http://localhost:8080/api/v1/health")
    print("⚠️  Note: This is a demo server with simulated data")
    print()
    
    app.run(host='0.0.0.0', port=8080, debug=True)

