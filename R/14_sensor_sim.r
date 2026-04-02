# =====================================================
# 14_sensor_sim.r
# Simulates reading from a physical AQI sensor
# Covers the "perceive from environment" requirement
# of the Learning Agent cycle
# =====================================================

simulate_sensor_reading <- function(base_pollution = NULL) {
  # Simulate raw sensor readings with realistic noise
  # In a real deployment, this would interface with
  # hardware sensors (e.g., SDS011, MQ-135)

  if (is.null(base_pollution)) {
    base_pollution <- runif(1, min = 20, max = 300)
  }

  reading <- list(
    timestamp   = Sys.time(),
    pm2_5       = round(base_pollution + rnorm(1, mean = 0, sd = 5),  2),
    co          = round(runif(1, 0.1, 15.4) + rnorm(1, 0, 0.5),      2),
    no2         = round(runif(1, 0, 200)    + rnorm(1, 0, 3),         2),
    raw_aqi     = round(base_pollution      + rnorm(1, mean = 0, sd = 8), 2),
    source      = "simulated_sensor"
  )

  cat("=== SENSOR READING ===\n")
  cat(sprintf("Timestamp : %s\n",   reading$timestamp))
  cat(sprintf("PM2.5     : %.2f µg/m³\n", reading$pm2_5))
  cat(sprintf("CO        : %.2f mg/m³\n", reading$co))
  cat(sprintf("NO2       : %.2f µg/m³\n", reading$no2))
  cat(sprintf("Raw AQI   : %.2f\n",       reading$raw_aqi))
  cat("======================\n\n")

  return(reading)
}