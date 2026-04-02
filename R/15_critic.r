# =====================================================
# 15_critic.r
# Critic module for the Learning Agent
#
# Responsibilities:
#   1. Score each forecast with a reward signal (+1/-1)
#   2. Detect concept drift from reward trends
#   3. Persist performance log to logs/performance_log.csv
# =====================================================

REWARD_THRESHOLD  <- 0.10   # within 10% of actual = good forecast
DRIFT_WINDOW      <- 3      # consecutive bad windows = drift
RETRAIN_THRESHOLD <- -2     # cumulative reward below this = retrain

# -----------------------------------------------------
# evaluate_forecast()
# Scores a single forecast window and appends to log
# -----------------------------------------------------
evaluate_forecast <- function(model_name, predicted, actual, log_path = "logs/performance_log.csv") {

  if (length(predicted) != length(actual)) {
    stop("predicted and actual vectors must be the same length")
  }

  rmse   <- sqrt(mean((actual - predicted)^2))
  mae    <- mean(abs(actual - predicted))

  # Reward signal: +1 if mean % error within threshold, -1 otherwise
  pct_errors <- abs(actual - predicted) / pmax(abs(actual), 1e-6)
  mean_pct   <- mean(pct_errors)
  reward     <- ifelse(mean_pct <= REWARD_THRESHOLD, 1, -1)

  log_row <- data.frame(
    timestamp  = as.character(Sys.time()),
    model      = model_name,
    rmse       = round(rmse,  4),
    mae        = round(mae,   4),
    mean_pct_error = round(mean_pct, 4),
    reward     = reward,
    stringsAsFactors = FALSE
  )

  # Create logs/ directory if it doesn't exist
  if (!dir.exists("logs")) dir.create("logs")

  if (file.exists(log_path)) {
    write.table(log_row, log_path, append = TRUE, sep = ",",
                col.names = FALSE, row.names = FALSE)
  } else {
    write.csv(log_row, log_path, row.names = FALSE)
  }

  cat(sprintf("[CRITIC] %s | RMSE: %.2f | MAE: %.2f | Reward: %+d\n",
              model_name, rmse, mae, reward))

  return(invisible(log_row))
}

# -----------------------------------------------------
# detect_drift()
# Reads the log and checks for concept drift
# Returns list(drift_detected, cumulative_reward, should_retrain)
# -----------------------------------------------------
detect_drift <- function(model_name, log_path = "logs/performance_log.csv") {

  if (!file.exists(log_path)) {
    return(list(drift_detected = FALSE, cumulative_reward = 0, should_retrain = FALSE))
  }

  log_data <- read.csv(log_path, stringsAsFactors = FALSE)
  model_log <- log_data[log_data$model == model_name, ]

  if (nrow(model_log) < DRIFT_WINDOW) {
    return(list(drift_detected = FALSE, cumulative_reward = sum(model_log$reward), should_retrain = FALSE))
  }

  # Check last N windows for consecutive negative rewards
  recent_rewards    <- tail(model_log$reward, DRIFT_WINDOW)
  cumulative_reward <- sum(model_log$reward)
  drift_detected    <- all(recent_rewards == -1)
  should_retrain    <- cumulative_reward <= RETRAIN_THRESHOLD

  if (drift_detected) {
    cat(sprintf("[CRITIC] ⚠️  DRIFT DETECTED for %s — %d consecutive bad windows!\n",
                model_name, DRIFT_WINDOW))
  }

  if (should_retrain) {
    cat(sprintf("[CRITIC] 🔁 RETRAIN TRIGGERED for %s — cumulative reward: %d\n",
                model_name, cumulative_reward))
  }

  return(list(
    drift_detected    = drift_detected,
    cumulative_reward = cumulative_reward,
    should_retrain    = should_retrain
  ))
}

# -----------------------------------------------------
# get_model_scores()
# Returns cumulative reward per model from log
# Used by the agent to pick the better model
# -----------------------------------------------------
get_model_scores <- function(log_path = "logs/performance_log.csv") {

  if (!file.exists(log_path)) {
    return(data.frame(model = c("Prophet", "ARIMAX"), score = c(0, 0)))
  }

  log_data <- read.csv(log_path, stringsAsFactors = FALSE)

  scores <- aggregate(reward ~ model, data = log_data, FUN = sum)
  colnames(scores) <- c("model", "score")

  return(scores)
}