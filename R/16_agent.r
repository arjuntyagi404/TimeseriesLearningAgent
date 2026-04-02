# =====================================================
# 16_agent.r
# Learning Agent — core decision-making module
#
# Responsibilities:
#   1. Select best model based on critic reward scores
#   2. Respond to drift by flagging retraining
#   3. Issue AQI health alerts based on forecast
# =====================================================

# AQI breakpoints (US EPA standard)
AQI_LEVELS <- data.frame(
  level   = c("Good", "Moderate", "Unhealthy for Sensitive Groups",
               "Unhealthy", "Very Unhealthy", "Hazardous"),
  min_aqi = c(0,   51,  101, 151, 201, 301),
  max_aqi = c(50, 100,  150, 200, 300, 500),
  action  = c(
    "No action needed. Air quality is satisfactory.",
    "Unusually sensitive people should limit prolonged outdoor exertion.",
    "Sensitive groups should reduce outdoor activity.",
    "Everyone should limit prolonged outdoor exertion.",
    "Everyone should avoid outdoor activity.",
    "EMERGENCY: Everyone should stay indoors and keep windows closed."
  ),
  stringsAsFactors = FALSE
)

# -----------------------------------------------------
# agent_select_model()
# Picks the model with the highest cumulative reward
# Falls back to Prophet if no history exists
# -----------------------------------------------------
agent_select_model <- function(log_path = "logs/performance_log.csv") {

  scores <- get_model_scores(log_path)

  if (nrow(scores) == 0 || all(scores$score == 0)) {
    cat("[AGENT] No history found. Defaulting to Prophet.\n")
    return("Prophet")
  }

  best <- scores$model[which.max(scores$score)]

  cat("\n[AGENT] === Model Selection ===\n")
  for (i in seq_len(nrow(scores))) {
    marker <- ifelse(scores$model[i] == best, "✓", " ")
    cat(sprintf("  [%s] %s — cumulative reward: %+d\n",
                marker, scores$model[i], scores$score[i]))
  }
  cat(sprintf("[AGENT] Selected: %s\n\n", best))

  return(best)
}

# -----------------------------------------------------
# agent_handle_drift()
# Called after critic runs — responds to drift signals
# -----------------------------------------------------
agent_handle_drift <- function(prophet_drift, arimax_drift) {

  cat("[AGENT] === Drift & Retrain Status ===\n")

  handle_one <- function(model_name, drift_result) {
    if (drift_result$should_retrain) {
      cat(sprintf("  [%s] Retraining recommended (reward: %d)\n",
                  model_name, drift_result$cumulative_reward))
      cat(sprintf("  → Action: Schedule retrain on latest data window\n"))
    } else if (drift_result$drift_detected) {
      cat(sprintf("  [%s] Drift detected but reward still above retrain threshold\n", model_name))
      cat(sprintf("  → Action: Monitor closely for next window\n"))
    } else {
      cat(sprintf("  [%s] Stable (reward: %+d)\n",
                  model_name, drift_result$cumulative_reward))
    }
  }

  handle_one("Prophet", prophet_drift)
  handle_one("ARIMAX",  arimax_drift)
  cat("\n")
}

# -----------------------------------------------------
# agent_aqi_alert()
# Issues health recommendation based on forecast AQI
# -----------------------------------------------------
agent_aqi_alert <- function(forecast_values) {

  mean_forecast <- mean(forecast_values, na.rm = TRUE)
  peak_forecast <- max(forecast_values,  na.rm = TRUE)

  get_level <- function(aqi_val) {
    idx <- which(AQI_LEVELS$min_aqi <= aqi_val & AQI_LEVELS$max_aqi >= aqi_val)
    if (length(idx) == 0) idx <- nrow(AQI_LEVELS)
    return(AQI_LEVELS[idx[1], ])
  }

  mean_level <- get_level(mean_forecast)
  peak_level <- get_level(peak_forecast)

  cat("[AGENT] === AQI Health Alert ===\n")
  cat(sprintf("  Forecast Mean AQI : %.1f  → %s\n", mean_forecast, mean_level$level))
  cat(sprintf("  Forecast Peak AQI : %.1f  → %s\n", peak_forecast, peak_level$level))
  cat(sprintf("  Recommendation    : %s\n",          peak_level$action))
  cat("\n")

  return(invisible(list(
    mean_aqi   = mean_forecast,
    peak_aqi   = peak_forecast,
    level      = peak_level$level,
    action     = peak_level$action
  )))
}

# -----------------------------------------------------
# run_agent()
# Master function — runs the full agent cycle
# Call this after both models have produced forecasts
# -----------------------------------------------------
run_agent <- function(prophet_forecast, prophet_actual,
                      arimax_forecast,  arimax_actual,
                      log_path = "logs/performance_log.csv") {

  cat("\n========================================\n")
  cat("       LEARNING AGENT — CYCLE START\n")
  cat("========================================\n\n")

  # --- CRITIC: score both models ---
  cat("[AGENT] Running critic evaluation...\n")
  evaluate_forecast("Prophet", prophet_forecast, prophet_actual, log_path)
  evaluate_forecast("ARIMAX",  arimax_forecast,  arimax_actual,  log_path)
  cat("\n")

  # --- CRITIC: detect drift ---
  prophet_drift <- detect_drift("Prophet", log_path)
  arimax_drift  <- detect_drift("ARIMAX",  log_path)

  # --- AGENT: handle drift / retraining ---
  agent_handle_drift(prophet_drift, arimax_drift)

  # --- AGENT: select best model for next cycle ---
  best_model <- agent_select_model(log_path)

  # --- AGENT: issue AQI alert based on best model's forecast ---
  best_forecast <- if (best_model == "Prophet") prophet_forecast else arimax_forecast
  alert <- agent_aqi_alert(best_forecast)

  cat("========================================\n")
  cat("       LEARNING AGENT — CYCLE END\n")
  cat("========================================\n\n")

  return(invisible(list(
    best_model      = best_model,
    prophet_drift   = prophet_drift,
    arimax_drift    = arimax_drift,
    alert           = alert
  )))
}