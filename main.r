# =====================================================
# main.r  —  AQI Learning Agent Pipeline
# =====================================================

# --- existing pipeline scripts ---
source("R/01_load_data.r")
source("R/02_clean_data.r")
source("R/03_decompose.r")
source("R/04_lag.r")
source("R/05_split.r")
source("R/06_exogenous_features.r")
source("R/07_ARIMAX.r")
source("R/08_reconstruct.r")
source("R/09_prophet_prepare.r")
source("R/10_prophet_model.r")
source("R/11_prophet_eval.r")
source("R/12_split_prophet.r")
source("R/13_run_models.r")

# --- learning agent scripts ---
source("R/14_sensor_sim.r")
source("R/15_critic.r")
source("R/16_agent.r")

# =====================================================
# Global configuration
# =====================================================
MODE <- "FAST"   # FAST | FULL
H    <- 14       # forecast horizon

if (MODE == "FAST") {
  TEST_WINDOW <- 14
  STEP_SIZE   <- 14
} else {
  TEST_WINDOW <- 180
  STEP_SIZE   <- 30
}

# =====================================================
# PERCEIVE: Simulate sensor reading from environment
# =====================================================
sensor <- simulate_sensor_reading()

# =====================================================
# Load & clean data
# =====================================================
raw_data   <- load_data("data/LSTM-Multivariate_pollution.csv")
clean_data <- clean_data(raw_data)

# =====================================================
# PROPHET PIPELINE
# =====================================================
cat("\nRunning Prophet pipeline...\n")

prophet_df   <- prepare_prophet_df(clean_data)
splitp       <- split_prophet(prophet_df, test_window = TEST_WINDOW)
prophet_model  <- train_prophet(splitp$train_df)
prophet_results <- evaluate_prophet(prophet_model, splitp$test_df)

prophet_predicted <- prophet_results$forecast$predicted
prophet_actual    <- prophet_results$forecast$actual

print(prophet_results$accuracy)

# =====================================================
# ARIMAX PIPELINE
# =====================================================
cat("\nRunning ARIMAX rolling evaluation...\n")

y           <- ts(clean_data$pollution, frequency = 365)
decomp_data <- decompose_df(y, clean_data)
lagged_data <- create_lag(decomp_data)
splits      <- split_df(lagged_data, test_window = TEST_WINDOW)
train_base  <- splits$train_df
test_df     <- splits$test_df

arimax_predicted <- c()
arimax_actual    <- c()

for (i in seq(1, nrow(test_df) - H + 1, by = STEP_SIZE)) {

  train_expanded <- rbind(train_base, test_df[1:(i - 1), ])
  train_ts       <- ts(train_expanded$remainder, frequency = 365)

  exoregs <- exogenous_regressors(train_expanded, test_df[i:(i + H - 1), ])

  fc_rem   <- fit_arima(train_ts, exoregs$xreg_train, exoregs$xreg_test, h = H)
  final_fc <- recons(fc_rem, train_expanded$trend, train_expanded$seasonal, h = H)

  actual           <- test_df$pollution[i:(i + H - 1)]
  arimax_predicted <- c(arimax_predicted, final_fc)
  arimax_actual    <- c(arimax_actual,    actual)
}

RMSE <- sqrt(mean((arimax_actual - arimax_predicted)^2))
MAE  <- mean(abs(arimax_actual - arimax_predicted))
cat("Rolling RMSE:", RMSE, "\n")
cat("Rolling MAE :", MAE,  "\n")

# =====================================================
# LEARNING AGENT CYCLE
# Critic  → scores both models, detects drift
# Agent   → selects best model, issues AQI alert
# =====================================================
agent_result <- run_agent(
  prophet_forecast = prophet_predicted,
  prophet_actual   = prophet_actual,
  arimax_forecast  = arimax_predicted,
  arimax_actual    = arimax_actual
)

# =====================================================
# Done
# =====================================================
message("Pipeline finished successfully")
message(paste("Agent selected model:", agent_result$best_model))
message(paste("AQI Alert Level     :", agent_result$alert$level))
message(paste("Recommendation      :", agent_result$alert$action))