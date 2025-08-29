// Climate Monitor Dashboard JavaScript

class ClimateMonitor {
    constructor() {
        this.apiBase = '/api/v1';
        this.temperatureChart = null;
        this.refreshInterval = null;
        this.lastUpdateTime = null;
        
        this.init();
    }

    async init() {
        this.setupEventListeners();
        await this.loadInitialData();
        this.startAutoRefresh();
        this.hideLoading();
    }

    setupEventListeners() {
        // Refresh button
        document.getElementById('refreshBtn').addEventListener('click', () => {
            this.refreshData();
        });

        // Time range selector
        document.getElementById('timeRange').addEventListener('change', (e) => {
            this.updateTemperatureChart(e.target.value);
        });

        // Dismiss alert
        document.getElementById('dismissAlert').addEventListener('click', () => {
            this.hideAlert();
        });
    }

    async loadInitialData() {
        try {
            await Promise.all([
                this.loadSummaryData(),
                this.loadTemperatureChart(),
                this.loadAlerts(),
                this.loadStations(),
                this.loadEvents()
            ]);
            this.updateLastUpdateTime();
        } catch (error) {
            console.error('Failed to load initial data:', error);
            this.showAlert('Failed to load climate data. Please try refreshing.', 'error');
        }
    }

    async loadSummaryData() {
        try {
            // Get latest weather data for summary
            const response = await fetch(`${this.apiBase}/weather/latest`);
            const weatherData = await response.json();

            if (weatherData.length > 0) {
                const avgTemp = this.calculateAverage(weatherData.map(d => d.temperature));
                const avgHumidity = this.calculateAverage(weatherData.map(d => d.humidity));
                const avgWindSpeed = this.calculateAverage(weatherData.map(d => d.windSpeed));

                document.getElementById('avgTemp').textContent = `${avgTemp.toFixed(1)}°C`;
                document.getElementById('avgHumidity').textContent = `${avgHumidity.toFixed(0)}%`;
                document.getElementById('avgWindSpeed').textContent = `${avgWindSpeed.toFixed(1)} m/s`;
            }

            // Get active alerts count
            const alertsResponse = await fetch(`${this.apiBase}/alerts`);
            const alertsData = await alertsResponse.json();
            document.getElementById('activeAlerts').textContent = alertsData.activeCount || 0;

        } catch (error) {
            console.error('Failed to load summary data:', error);
        }
    }

    async loadTemperatureChart(timeRange = '24h') {
        try {
            const endTime = new Date().toISOString();
            const startTime = this.getStartTime(timeRange).toISOString();
            
            const response = await fetch(
                `${this.apiBase}/analytics/temperature-trends?start=${startTime}&end=${endTime}`
            );
            const trendData = await response.json();

            this.renderTemperatureChart(trendData);
        } catch (error) {
            console.error('Failed to load temperature chart:', error);
        }
    }

    async loadAlerts() {
        try {
            const response = await fetch(`${this.apiBase}/alerts`);
            const data = await response.json();
            
            this.renderAlerts(data.alerts || []);
            
            // Show critical alerts as banner
            const criticalAlerts = (data.alerts || []).filter(alert => 
                alert.level === 'Critical' && alert.active
            );
            
            if (criticalAlerts.length > 0) {
                this.showAlert(
                    `Critical Alert: ${criticalAlerts[0].message}`, 
                    'critical'
                );
            }
        } catch (error) {
            console.error('Failed to load alerts:', error);
        }
    }

    async loadStations() {
        try {
            const response = await fetch(`${this.apiBase}/stations`);
            const stations = await response.json();
            this.renderStations(stations);
        } catch (error) {
            console.error('Failed to load stations:', error);
        }
    }

    async loadEvents() {
        try {
            const response = await fetch(`${this.apiBase}/events?limit=5`);
            const events = await response.json();
            this.renderEvents(events);
        } catch (error) {
            console.error('Failed to load events:', error);
        }
    }

    renderTemperatureChart(data) {
        const ctx = document.getElementById('temperatureChart').getContext('2d');
        
        if (this.temperatureChart) {
            this.temperatureChart.destroy();
        }

        const labels = data.map(point => new Date(point[0]).toLocaleTimeString());
        const temperatures = data.map(point => point[1]);

        this.temperatureChart = new Chart(ctx, {
            type: 'line',
            data: {
                labels: labels,
                datasets: [{
                    label: 'Temperature (°C)',
                    data: temperatures,
                    borderColor: 'rgb(59, 130, 246)',
                    backgroundColor: 'rgba(59, 130, 246, 0.1)',
                    borderWidth: 2,
                    fill: true,
                    tension: 0.4
                }]
            },
            options: {
                responsive: true,
                maintainAspectRatio: false,
                scales: {
                    y: {
                        beginAtZero: false,
                        title: {
                            display: true,
                            text: 'Temperature (°C)'
                        }
                    },
                    x: {
                        title: {
                            display: true,
                            text: 'Time'
                        }
                    }
                },
                plugins: {
                    legend: {
                        display: false
                    }
                }
            }
        });
    }

    renderAlerts(alerts) {
        const container = document.getElementById('alertsList');
        
        if (alerts.length === 0) {
            container.innerHTML = `
                <div class="text-center py-8 text-gray-500">
                    <i class="fas fa-shield-alt text-3xl mb-2"></i>
                    <p>No active alerts</p>
                </div>
            `;
            return;
        }

        container.innerHTML = alerts.slice(0, 5).map(alert => `
            <div class="p-3 rounded-lg border-l-4 ${this.getAlertColor(alert.level)}">
                <div class="flex items-start justify-between">
                    <div class="flex-1">
                        <div class="flex items-center mb-1">
                            <span class="text-sm font-medium text-gray-900">${alert.level}</span>
                            <span class="ml-2 text-xs text-gray-500">${alert.type}</span>
                        </div>
                        <p class="text-sm text-gray-700">${alert.message}</p>
                        <p class="text-xs text-gray-500 mt-1">${alert.location}</p>
                    </div>
                    <span class="text-xs text-gray-400">
                        ${this.formatTime(alert.issuedAt)}
                    </span>
                </div>
            </div>
        `).join('');
    }

    renderStations(stations) {
        const container = document.getElementById('stationsList');
        
        container.innerHTML = stations.slice(0, 5).map(station => `
            <div class="flex items-center justify-between p-3 bg-gray-50 rounded-lg">
                <div class="flex items-center">
                    <div class="w-3 h-3 rounded-full ${station.active ? 'bg-green-400' : 'bg-red-400'} mr-3"></div>
                    <div>
                        <p class="text-sm font-medium text-gray-900">${station.name}</p>
                        <p class="text-xs text-gray-500">${station.country}, ${station.region}</p>
                    </div>
                </div>
                <div class="text-right">
                    <p class="text-xs text-gray-500">${station.id}</p>
                    <p class="text-xs text-gray-400">
                        ${station.latitude.toFixed(2)}°, ${station.longitude.toFixed(2)}°
                    </p>
                </div>
            </div>
        `).join('');
    }

    renderEvents(events) {
        const container = document.getElementById('eventsList');
        
        if (events.length === 0) {
            container.innerHTML = `
                <div class="text-center py-8 text-gray-500">
                    <i class="fas fa-calendar-check text-3xl mb-2"></i>
                    <p>No recent events</p>
                </div>
            `;
            return;
        }

        container.innerHTML = events.map(event => `
            <div class="p-3 border-l-4 ${this.getEventColor(event.type)} bg-gray-50 rounded-r-lg">
                <div class="flex items-start justify-between">
                    <div class="flex-1">
                        <div class="flex items-center mb-1">
                            <span class="text-sm font-medium text-gray-900">${event.type}</span>
                            <span class="ml-2 px-2 py-1 text-xs bg-gray-200 text-gray-700 rounded">
                                Intensity: ${event.intensity}/10
                            </span>
                        </div>
                        <p class="text-sm text-gray-700">${event.description}</p>
                        <p class="text-xs text-gray-500 mt-1">${event.location}</p>
                    </div>
                    <span class="text-xs text-gray-400">
                        ${this.formatTime(event.startTime)}
                    </span>
                </div>
            </div>
        `).join('');
    }

    showAlert(message, type = 'info') {
        const banner = document.getElementById('alertBanner');
        const messageEl = document.getElementById('alertMessage');
        
        messageEl.textContent = message;
        
        // Remove existing classes
        banner.classList.remove('bg-blue-500', 'bg-yellow-500', 'bg-red-500', 'alert-critical');
        
        // Add appropriate class based on type
        switch (type) {
            case 'critical':
                banner.classList.add('bg-red-500', 'alert-critical');
                break;
            case 'warning':
                banner.classList.add('bg-yellow-500');
                break;
            case 'error':
                banner.classList.add('bg-red-500');
                break;
            default:
                banner.classList.add('bg-blue-500');
        }
        
        banner.classList.remove('hidden');
    }

    hideAlert() {
        document.getElementById('alertBanner').classList.add('hidden');
    }

    async refreshData() {
        this.showLoading();
        await this.loadInitialData();
        this.hideLoading();
    }

    startAutoRefresh() {
        // Refresh every 5 minutes
        this.refreshInterval = setInterval(() => {
            this.refreshData();
        }, 5 * 60 * 1000);
    }

    updateLastUpdateTime() {
        this.lastUpdateTime = new Date();
        document.getElementById('lastUpdate').textContent = 
            `Last updated: ${this.lastUpdateTime.toLocaleTimeString()}`;
    }

    showLoading() {
        document.getElementById('loadingOverlay').classList.remove('hidden');
    }

    hideLoading() {
        document.getElementById('loadingOverlay').classList.add('hidden');
    }

    // Utility functions
    calculateAverage(values) {
        return values.reduce((sum, val) => sum + val, 0) / values.length;
    }

    getStartTime(timeRange) {
        const now = new Date();
        switch (timeRange) {
            case '24h':
                return new Date(now.getTime() - 24 * 60 * 60 * 1000);
            case '7d':
                return new Date(now.getTime() - 7 * 24 * 60 * 60 * 1000);
            case '30d':
                return new Date(now.getTime() - 30 * 24 * 60 * 60 * 1000);
            default:
                return new Date(now.getTime() - 24 * 60 * 60 * 1000);
        }
    }

    getAlertColor(level) {
        switch (level) {
            case 'Critical':
                return 'border-red-500 bg-red-50';
            case 'Severe':
                return 'border-orange-500 bg-orange-50';
            case 'Warning':
                return 'border-yellow-500 bg-yellow-50';
            default:
                return 'border-blue-500 bg-blue-50';
        }
    }

    getEventColor(type) {
        const colors = {
            'Hurricane': 'border-red-500',
            'Tornado': 'border-orange-500',
            'Flood': 'border-blue-500',
            'Drought': 'border-yellow-500',
            'Heatwave': 'border-red-400',
            'Blizzard': 'border-blue-400',
            'Wildfire': 'border-orange-400',
            'Earthquake': 'border-purple-500'
        };
        return colors[type] || 'border-gray-500';
    }

    formatTime(isoString) {
        const date = new Date(isoString);
        const now = new Date();
        const diffInMinutes = Math.floor((now - date) / (1000 * 60));
        
        if (diffInMinutes < 60) {
            return `${diffInMinutes}m ago`;
        } else if (diffInMinutes < 1440) {
            return `${Math.floor(diffInMinutes / 60)}h ago`;
        } else {
            return `${Math.floor(diffInMinutes / 1440)}d ago`;
        }
    }

    async updateTemperatureChart(timeRange) {
        await this.loadTemperatureChart(timeRange);
    }
}

// Initialize the dashboard when DOM is loaded
document.addEventListener('DOMContentLoaded', () => {
    new ClimateMonitor();
});

// Handle visibility change to pause/resume updates
document.addEventListener('visibilitychange', () => {
    if (document.hidden) {
        // Page is hidden, could pause updates
        console.log('Dashboard hidden');
    } else {
        // Page is visible, resume updates
        console.log('Dashboard visible');
    }
});
