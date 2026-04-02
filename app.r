library(shiny)
library(ggplot2)
library(dplyr)
library(patchwork)   # install.packages("patchwork") if needed

# ── Pipeline ──────────────────────────────────────────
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

# ── Learning Agent ────────────────────────────────────
source("R/14_sensor_sim.r")
source("R/15_critic.r")
source("R/16_agent.r")

# ── Data (loaded once at startup) ─────────────────────
raw_data    <- load_data("data/LSTM-Multivariate_pollution.csv")
clean_data  <- clean_data(raw_data)

# Pre-compute history df for the history tab (avoids scoping issues in renderPlot)
history_df <- clean_data %>%
  tail(180) %>%
  mutate(
    date  = as.Date(date),
    level = cut(
      pollution,
      breaks = c(-Inf, 50, 100, 150, 200, 300, Inf),
      labels = c("Good", "Moderate", "USG", "Unhealthy", "Very Unhealthy", "Hazardous")
    )
  )

# ── AQI colour helper ────────────────────────────────
aqi_level <- function(val) {
  if      (val <= 50)  list(label = "Good",                           color = "#00e400")
  else if (val <= 100) list(label = "Moderate",                       color = "#ffff00")
  else if (val <= 150) list(label = "Unhealthy for Sensitive Groups", color = "#ff7e00")
  else if (val <= 200) list(label = "Unhealthy",                      color = "#ff0000")
  else if (val <= 300) list(label = "Very Unhealthy",                 color = "#8f3f97")
  else                 list(label = "Hazardous",                      color = "#7e0023")
}

# ═══════════════════════════════════════════════════════
# UI
# ═══════════════════════════════════════════════════════
ui <- fluidPage(

  tags$head(tags$style(HTML("
    body { background-color:#0f1117; color:#e0e0e0;
           font-family:'Segoe UI',sans-serif; margin:0; padding:12px; }

    .title-bar { background:linear-gradient(135deg,#1a1f2e,#252b3b);
                 padding:18px 28px; border-radius:10px; margin-bottom:18px;
                 border-left:4px solid #4fc3f7; }
    .title-bar h2 { margin:0; color:#4fc3f7; font-size:22px; letter-spacing:1px; }
    .title-bar p  { margin:4px 0 0; color:#888; font-size:12px; }

    .card { background:#1a1f2e; border-radius:10px; padding:16px 18px;
            margin-bottom:14px; border:1px solid #2a2f3e; }
    .card-title { font-size:11px; text-transform:uppercase; color:#666;
                  letter-spacing:1px; margin-bottom:8px; }

    .metric-row  { display:flex; gap:10px; margin-bottom:14px; flex-wrap:wrap; }
    .metric-box  { flex:1; min-width:130px; background:#1a1f2e; border-radius:10px;
                   padding:14px 10px; border:1px solid #2a2f3e; text-align:center; }
    .metric-val  { font-size:26px; font-weight:700; color:#4fc3f7; }
    .metric-lbl  { font-size:10px; color:#666; text-transform:uppercase;
                   letter-spacing:1px; margin-top:4px; }
    .aqi-badge   { display:inline-block; padding:4px 14px; border-radius:20px;
                   font-weight:700; font-size:13px; margin-top:6px; }

    .agent-box   { background:#12161f; border-radius:8px; padding:12px 14px;
                   border-left:3px solid #4fc3f7; font-size:13px; line-height:1.9; }
    .agent-label { color:#4fc3f7; font-weight:600; }
    .reward-pos  { color:#69f0ae; font-weight:700; }
    .reward-neg  { color:#ff5252; font-weight:700; }

    .sidebar-card { background:#1a1f2e; border-radius:10px; padding:16px;
                    border:1px solid #2a2f3e; }
    .sidebar-card label { color:#aaa !important; font-size:13px; }

    #run { width:100%; background:#4fc3f7; color:#0f1117; border:none;
           border-radius:8px; padding:10px; font-weight:700;
           font-size:14px; margin-top:10px; cursor:pointer; transition:0.2s; }
    #run:hover { background:#81d4fa; }

    .nav-tabs { border-bottom:1px solid #2a2f3e; }
    .nav-tabs > li > a { color:#777; background:transparent;
                         border:none !important; padding:9px 16px; font-size:13px; }
    .nav-tabs > li.active > a { color:#4fc3f7 !important;
                                border-bottom:2px solid #4fc3f7 !important;
                                background:transparent !important; }
    .tab-content { padding-top:14px; }

    hr { border-color:#2a2f3e; margin:8px 0; }

    /* Fix selectize dark theme */
    .selectize-input { background:#0f1117 !important; color:#e0e0e0 !important;
                       border:1px solid #2a2f3e !important; border-radius:6px !important; }
    .selectize-dropdown { background:#1a1f2e !important; color:#e0e0e0 !important;
                          border:1px solid #2a2f3e !important; }
    .selectize-dropdown .option:hover { background:#2a2f3e !important; }
  "))),

  # ── Title ─────────────────────────────────────────
  div(class = "title-bar",
    tags$h2("⟨ AirCast ⟩  AQI Learning Agent Dashboard"),
    tags$p("PM2.5 Forecasting · Critic Evaluation · Drift Detection · Adaptive Model Selection")
  ),

  fluidRow(

    # ── Sidebar ───────────────────────────────────
    column(3,

      div(class = "sidebar-card",
        tags$h4(style = "color:#4fc3f7; margin-top:0; font-size:14px;", "⚙ Controls"),

        # Agent-controlled model display — user cannot override
        tags$div(style = "margin-bottom:12px;",
          tags$label(style = "color:#aaa; font-size:13px; display:block; margin-bottom:4px;",
                     "Active Model"),
          tags$div(style = "background:#0f1117; border:1px solid #2a2f3e; border-radius:6px;
                            padding:8px 12px; display:flex; align-items:center; gap:8px;",
            tags$span(style = "color:#666; font-size:11px;", "🤖 Agent selected:"),
            uiOutput("active_model_badge", inline = TRUE)
          ),
          tags$div(style = "color:#555; font-size:11px; margin-top:5px; padding-left:2px;",
            "The critic automatically selects the best-performing model based on reward history.")
        ),

        selectInput("horizon", "Forecast Horizon (days)", choices = c(7, 14, 30), selected = 14),
        actionButton("run", "▶  Run Forecast")
      ),

      br(),

      div(class = "card",
        div(class = "card-title", "🌡 Live Sensor Reading"),
        uiOutput("sensor_ui")
      ),

      br(),

      conditionalPanel("output.ran",
        div(class = "card",
          div(class = "card-title", "🤖 Agent Decision"),
          uiOutput("agent_ui")
        )
      )
    ),

    # ── Main ──────────────────────────────────────
    column(9,

      conditionalPanel("output.ran", uiOutput("metric_row")),

      tabsetPanel(id = "tabs",

        tabPanel("📈 Forecast",
          div(class = "card", plotOutput("forecast_plot", height = "360px"))
        ),

        tabPanel("📉 Error Analysis",
          div(class = "card", plotOutput("error_plot", height = "360px"))
        ),

        tabPanel("🔁 Residuals",
          div(class = "card", plotOutput("resid_plot", height = "360px"))
        ),

        tabPanel("📊 AQI History",
          div(class = "card", plotOutput("history_plot", height = "360px"))
        )
      )
    )
  )
)

# ═══════════════════════════════════════════════════════
# SERVER
# ═══════════════════════════════════════════════════════
server <- function(input, output, session) {

  # ── Sensor (on load) ────────────────────────────
  sensor_data <- simulate_sensor_reading()

  output$sensor_ui <- renderUI({
    tagList(
      tags$div(style = "font-size:13px; line-height:2.1;",
        tags$span(style="color:#888;","PM2.5  "),
        tags$span(style="color:#fff;font-weight:600;", paste0(sensor_data$pm2_5," µg/m³")), tags$br(),
        tags$span(style="color:#888;","CO     "),
        tags$span(style="color:#fff;font-weight:600;", paste0(sensor_data$co,   " mg/m³")), tags$br(),
        tags$span(style="color:#888;","NO₂    "),
        tags$span(style="color:#fff;font-weight:600;", paste0(sensor_data$no2,  " µg/m³")), tags$br(),
        tags$span(style="color:#888;","Raw AQI "),
        tags$span(style="color:#4fc3f7;font-weight:700;font-size:17px;", sensor_data$raw_aqi)
      )
    )
  })

  # ── Run BOTH models, feed critic, agent picks winner ──
  both_results <- eventReactive(input$run, {
    withProgress(message = "Running Prophet...", value = 0.2, {
      h <- as.numeric(input$horizon)

      prophet_res <- run_models(clean_data, "Prophet", h, "FAST")

      setProgress(value = 0.6, message = "Running ARIMAX...")
      arimax_res  <- run_models(clean_data, "ARIMAX",  h, "FAST")

      setProgress(value = 0.85, message = "Agent evaluating...")
      agent <- run_agent(
        prophet_forecast = prophet_res$forecast$predicted,
        prophet_actual   = prophet_res$forecast$actual,
        arimax_forecast  = arimax_res$forecast$predicted,
        arimax_actual    = arimax_res$forecast$actual
      )

      list(
        prophet = prophet_res,
        arimax  = arimax_res,
        agent   = agent
      )
    })
  })

  # Convenience: the agent-selected model's results
  results <- reactive({
    req(both_results())
    b <- both_results()
    if (b$agent$best_model == "Prophet") b$prophet else b$arimax
  })

  agent_out <- reactive({
    req(both_results())
    both_results()$agent
  })

  output$ran <- reactive({ input$run > 0 })
  outputOptions(output, "ran", suspendWhenHidden = FALSE)

  # ── Metric row ───────────────────────────────────
  output$metric_row <- renderUI({
    req(results())
    acc      <- results()$accuracy
    df       <- results()$forecast
    peak_aqi <- max(df$predicted, na.rm = TRUE)
    lvl      <- aqi_level(peak_aqi)
    reward_val <- tryCatch(agent_out()$prophet_drift$cumulative_reward, error = function(e) 0)
    reward_cls <- if (reward_val >= 0) "reward-pos" else "reward-neg"
    reward_str <- if (reward_val >= 0) paste0("+", reward_val) else as.character(reward_val)

    div(class = "metric-row",
      div(class = "metric-box",
        div(class = "metric-val", round(acc$RMSE, 2)),
        div(class = "metric-lbl", "RMSE")
      ),
      div(class = "metric-box",
        div(class = "metric-val", round(acc$MAE, 2)),
        div(class = "metric-lbl", "MAE")
      ),
      div(class = "metric-box",
        div(class = "metric-val", round(peak_aqi, 1)),
        div(class = "metric-lbl", "Peak Forecast AQI"),
        tags$div(
          class = "aqi-badge",
          style = paste0("background:", lvl$color, "; color:",
                         ifelse(peak_aqi <= 100, "#000", "#fff"), ";"),
          lvl$label
        )
      ),
      div(class = "metric-box",
        tags$div(class = reward_cls,
                 style = "font-size:26px; font-weight:700;", reward_str),
        div(class = "metric-lbl", "Cumulative Reward")
      )
    )
  })

  # ── Active model badge (sidebar) ─────────────────
  output$active_model_badge <- renderUI({
    if (input$run == 0) {
      tags$span(style = "color:#555; font-size:13px;", "—")
    } else {
      req(agent_out())
      model_name <- agent_out()$best_model
      color <- if (model_name == "Prophet") "#69f0ae" else "#4fc3f7"
      tags$span(
        style = paste0("color:", color, "; font-weight:700; font-size:14px;"),
        model_name
      )
    }
  })

  # ── Agent panel ──────────────────────────────────
  output$agent_ui <- renderUI({
    req(agent_out(), both_results())
    a    <- agent_out()
    b    <- both_results()

    p_rmse  <- round(b$prophet$accuracy$RMSE, 2)
    ax_rmse <- round(b$arimax$accuracy$RMSE,  2)
    p_score  <- tryCatch(get_model_scores()$score[get_model_scores()$model == "Prophet"],  error = function(e) 0)
    ax_score <- tryCatch(get_model_scores()$score[get_model_scores()$model == "ARIMAX"],   error = function(e) 0)
    if (length(p_score)  == 0) p_score  <- 0
    if (length(ax_score) == 0) ax_score <- 0

    p_winner  <- a$best_model == "Prophet"
    drft      <- a$prophet_drift
    drift_txt  <- if (drft$drift_detected) "⚠️ Drift detected" else "✅ Stable"
    rtrain_txt <- if (drft$should_retrain) "🔁 Retrain triggered" else "—"

    mk_row <- function(name, rmse, score, is_winner) {
      border <- if (is_winner) "border-left:3px solid #69f0ae;" else "border-left:3px solid #2a2f3e;"
      crown  <- if (is_winner) " 👑" else ""
      tags$div(
        style = paste0("background:#0f1117; border-radius:6px; padding:8px 10px;
                        margin-bottom:6px; ", border),
        tags$span(style = "color:#ccc; font-weight:600; font-size:13px;",
                  paste0(name, crown)),
        tags$div(style = "display:flex; gap:16px; margin-top:4px;",
          tags$span(style = "color:#888; font-size:11px;",
                    paste0("RMSE: ", rmse)),
          tags$span(
            style = paste0("font-size:11px; font-weight:700; ",
                           if (score >= 0) "color:#69f0ae;" else "color:#ff5252;"),
            paste0("Reward: ", if (score >= 0) paste0("+", score) else score)
          )
        )
      )
    }

    div(
      mk_row("Prophet", p_rmse,  p_score,  p_winner),
      mk_row("ARIMAX",  ax_rmse, ax_score, !p_winner),
      tags$hr(),
      div(class = "agent-box",
        tags$span(class="agent-label","AQI Level: "), a$alert$level,  tags$br(),
        tags$span(class="agent-label","Drift: "),     drift_txt,       tags$br(),
        tags$span(class="agent-label","Retrain: "),   rtrain_txt,      tags$br(),
        tags$hr(),
        tags$span(style="color:#aaa;font-size:12px;", a$alert$action)
      )
    )
  })

  # ── Shared dark theme ────────────────────────────
  dark_theme <- function(base_size = 12) {
    theme_minimal(base_size = base_size) +
    theme(
      plot.background   = element_rect(fill = "#1a1f2e", color = NA),
      panel.background  = element_rect(fill = "#1a1f2e", color = NA),
      panel.grid.major  = element_line(color = "#252b3b", linewidth = 0.5),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#e0e0e0"),
      axis.text         = element_text(color = "#777"),
      axis.title        = element_text(color = "#aaa", size = 11),
      legend.background = element_rect(fill = "#1a1f2e", color = NA),
      legend.key        = element_rect(fill = "#1a1f2e", color = NA),
      legend.text       = element_text(color = "#ccc"),
      plot.title        = element_text(color = "#4fc3f7", size = 13, face = "bold"),
      plot.subtitle     = element_text(color = "#666", size = 10),
      plot.margin       = margin(10, 15, 10, 10)
    )
  }

  # ── Tab 1: Forecast ──────────────────────────────
  output$forecast_plot <- renderPlot({
    req(results())
    df  <- results()$forecast
    mdl <- results()$model

    # Ensure date column is proper Date
    df$date <- as.Date(df$date)

    ggplot(df, aes(x = date)) +
      geom_ribbon(
        aes(ymin = predicted * 0.88, ymax = predicted * 1.12),
        fill = "#4fc3f7", alpha = 0.10
      ) +
      geom_line(aes(y = actual,    color = "Actual"),
                linewidth = 1.2) +
      geom_line(aes(y = predicted, color = "Forecast"),
                linewidth = 1.1, linetype = "dashed") +
      geom_point(aes(y = actual,    color = "Actual"),   size = 2.5) +
      geom_point(aes(y = predicted, color = "Forecast"), size = 2.5, shape = 17) +
      scale_color_manual(
        values = c("Actual" = "#e0e0e0", "Forecast" = "#4fc3f7"),
        name   = NULL
      ) +
      scale_x_date(date_labels = "%b %d", date_breaks = "2 days") +
      labs(
        title    = paste(mdl, "— PM2.5 Forecast vs Actual"),
        subtitle = paste0(nrow(df), "-day window  ·  shaded band = ±12% confidence interval"),
        x = NULL, y = "PM2.5 (µg/m³)"
      ) +
      dark_theme()
  }, bg = "#1a1f2e")

  # ── Tab 2: Error analysis ────────────────────────
  output$error_plot <- renderPlot({
    req(results())
    df  <- results()$forecast
    mdl <- results()$model
    df$date      <- as.Date(df$date)
    df$abs_error <- abs(df$actual - df$predicted)
    df$reward    <- ifelse(
      abs(df$actual - df$predicted) / pmax(abs(df$actual), 1) <= 0.10,
      "+1 (Hit)", "-1 (Miss)"
    )
    mean_err <- mean(df$abs_error)

    ggplot(df, aes(x = date, y = abs_error, fill = reward)) +
      geom_col(width = 0.7, alpha = 0.9) +
      geom_hline(yintercept = mean_err, color = "#ffeb3b",
                 linetype = "dashed", linewidth = 0.9) +
      geom_text(aes(x = min(date), y = mean_err + max(abs_error) * 0.04,
                    label = paste("Mean:", round(mean_err, 2))),
                color = "#ffeb3b", hjust = 0, size = 3.5, inherit.aes = FALSE) +
      scale_fill_manual(
        values = c("+1 (Hit)" = "#69f0ae", "-1 (Miss)" = "#ff5252"),
        name   = "Critic Reward"
      ) +
      scale_x_date(date_labels = "%b %d", date_breaks = "2 days") +
      labs(
        title    = paste(mdl, "— Daily Absolute Error  ·  Critic Reward Signal"),
        subtitle = "Green = within 10% of actual (+1)  ·  Red = outside threshold (-1)",
        x = NULL, y = "Absolute Error"
      ) +
      dark_theme()
  }, bg = "#1a1f2e")

  # ── Tab 3: Residuals ─────────────────────────────
  output$resid_plot <- renderPlot({
    req(results())
    df  <- results()$forecast
    mdl <- results()$model
    df$date     <- as.Date(df$date)
    df$residual <- df$actual - df$predicted

    p1 <- ggplot(df, aes(x = date, y = residual)) +
      geom_hline(yintercept = 0, color = "#4fc3f7", linewidth = 0.8, linetype = "dashed") +
      geom_line(color = "#ff7043", linewidth = 1) +
      geom_point(aes(color = residual > 0), size = 3, show.legend = FALSE) +
      scale_color_manual(values = c("TRUE" = "#69f0ae", "FALSE" = "#ff5252")) +
      scale_x_date(date_labels = "%b %d", date_breaks = "2 days") +
      labs(
        title    = paste(mdl, "— Residuals Over Time"),
        subtitle = "Green = over-forecast  ·  Red = under-forecast",
        x = NULL, y = "Residual (Actual − Forecast)"
      ) +
      dark_theme()

    p2 <- ggplot(df, aes(x = residual)) +
      geom_histogram(bins = 10, fill = "#4fc3f7", alpha = 0.75, color = "#1a1f2e") +
      geom_vline(xintercept = 0,              color = "#ffeb3b", linetype = "dashed", linewidth = 0.9) +
      geom_vline(xintercept = mean(df$residual), color = "#ff7043", linetype = "solid", linewidth = 0.9) +
      annotate("text", x = mean(df$residual), y = Inf,
               label = paste(" Mean:", round(mean(df$residual), 2)),
               color = "#ff7043", vjust = 2, hjust = 0, size = 3.5) +
      labs(
        title    = "Residual Distribution",
        subtitle = "Yellow = zero  ·  Orange = mean bias",
        x = "Residual", y = "Count"
      ) +
      dark_theme()

    p1 + p2    # patchwork side-by-side
  }, bg = "#1a1f2e")

  # ── Tab 4: AQI history ───────────────────────────
  output$history_plot <- renderPlot({

    # history_df is pre-computed at startup — no scoping issues
    ggplot(history_df, aes(x = date, y = pollution, color = level)) +
      geom_line(color = "#2a2f3e", linewidth = 0.5) +
      geom_point(size = 1.6, alpha = 0.85) +
      geom_smooth(method = "loess", se = TRUE, color = "#4fc3f7",
                  fill = "#4fc3f7", alpha = 0.08,
                  linewidth = 1.3, span = 0.25) +
      scale_color_manual(
        values = c(
          "Good"           = "#00e400",
          "Moderate"       = "#d4d400",
          "USG"            = "#ff7e00",
          "Unhealthy"      = "#ff0000",
          "Very Unhealthy" = "#8f3f97",
          "Hazardous"      = "#7e0023"
        ),
        name = "AQI Level"
      ) +
      scale_x_date(date_labels = "%b '%y", date_breaks = "1 month") +
      labs(
        title    = "Historical PM2.5 — Last 180 Days",
        subtitle = "Blue line = LOESS trend  ·  dots coloured by EPA AQI category",
        x = NULL, y = "PM2.5 (µg/m³)"
      ) +
      dark_theme()
  }, bg = "#1a1f2e")

}

shinyApp(ui, server)