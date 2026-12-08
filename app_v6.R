# ==============================================================================
# Pleating Roller Digital Shadow v0 (v6)
# Pure ASCII source file (Turkish display labels use safe \uXXXX escapes)
# Fixes implemented in v5:
# 1. Parameter recovery table: fixed scalar ifelse() recycling bug
# 2. Taguchi S/N: standard trial-level S/N (per 3 replicates) then level mean
# 3. Feature importance: normalized Mean Decrease Gini (sum = 1) for RF;
#    explicit "rpart variable importance (including surrogates)" label for CART
# 4. CSV upload schema validation via validate(need(...))
# 5. Turkish comma decimal separators (decimal.mark = ',') on all plots & labels
# 6. Removed redundant 'Adet' color legend on Confusion Matrix + optional clean panel titles
# ==============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(tidyr)
library(DT)
library(writexl)
library(rpart)
library(randomForest)
library(scales)

# --- 1. SYNTHETIC DATA GENERATORS (SEED-CONTROLLED) ---------------------------

generate_set_a <- function(seed = 2026) {
  set.seed(seed)
  l9 <- data.frame(
    L9_Run   = 1:9,
    Speed    = c(15, 15, 15, 25, 25, 25, 35, 35, 35),
    Gap      = c(0.4, 0.6, 0.8, 0.4, 0.6, 0.8, 0.4, 0.6, 0.8),
    Humidity = c(35, 50, 65, 50, 65, 35, 65, 35, 50)
  )
  design <- tidyr::crossing(
    l9,
    PaperType = factor(c("Tip_A", "Tip_B"), levels = c("Tip_A", "Tip_B")),
    Replicate = 1:3
  ) %>%
    arrange(PaperType, L9_Run, Replicate) %>%
    mutate(Run_ID = row_number())

  n <- nrow(design)
  paper_eff <- ifelse(design$PaperType == "Tip_B", 1, 0)

  # Realistic 1.5 - 2.2 kW workshop induction motor active power (Watts)
  power_w <- 680 + 24 * design$Speed + 520 * (0.85 - design$Gap) +
    3.5 * design$Humidity + 75 * paper_eff + rnorm(n, 0, 35)
  energy <- power_w / (60 * design$Speed)

  pitch_err <- 0.14 + 0.010 * design$Speed +
    2.0 * (design$Gap - 0.58)^2 +
    0.0005 * (design$Humidity - 45)^2 +
    0.05 * paper_eff + abs(rnorm(n, 0, 0.025))

  quality <- 97.5 - 24 * pitch_err - 8.5 * abs(design$Gap - 0.60) -
    0.10 * abs(design$Humidity - 45) - 1.5 * paper_eff + rnorm(n, 0, 0.85)
  quality <- pmin(99.5, pmax(55, quality))

  design %>%
    mutate(
      Power_W       = round(power_w, 1),
      Energy_Wh_m   = round(energy, 4),
      PitchError_mm = round(pitch_err, 3),
      QualityScore  = round(quality, 2)
    ) %>%
    select(Run_ID, L9_Run, PaperType, Replicate, Speed, Gap, Humidity,
           Power_W, Energy_Wh_m, PitchError_mm, QualityScore)
}

generate_set_b <- function(seed = 2026, D_mm = 120) {
  set.seed(seed + 100)
  conditions <- c("Normal", "Dengesizlik", "Eksen_Kacikligi", "Yatak_Gevsekligi")
  design <- tidyr::crossing(
    Condition = factor(conditions, levels = conditions),
    Speed     = c(15, 25, 35),
    Replicate = 1:3
  ) %>%
    arrange(Condition, Speed, Replicate) %>%
    mutate(Run_ID = row_number())

  sf <- design$Speed / 25
  n <- nrow(design)
  D_m <- D_mm / 1000
  rms_x <- numeric(n); rms_y <- numeric(n); rms_z <- numeric(n)
  kurt  <- numeric(n); peak_f <- numeric(n)

  for (i in seq_len(n)) {
    cond <- as.character(design$Condition[i])
    s <- sf[i]
    # Roller fundamental frequency: f_m = v / (60 * pi * D)
    fm <- design$Speed[i] / (60 * pi * D_m)
    if (cond == "Normal") {
      rms_x[i]  <- 0.55 * s + rnorm(1, 0, 0.08)
      rms_y[i]  <- 0.50 * s + rnorm(1, 0, 0.08)
      rms_z[i]  <- 0.35 * s + rnorm(1, 0, 0.06)
      kurt[i]   <- 3.00 + rnorm(1, 0, 0.20)
      peak_f[i] <- 1.0 * fm + rnorm(1, 0, 0.06)
    } else if (cond == "Dengesizlik") {
      rms_x[i]  <- 2.25 * (s^1.3) + rnorm(1, 0, 0.25)
      rms_y[i]  <- 2.10 * (s^1.3) + rnorm(1, 0, 0.25)
      rms_z[i]  <- 0.60 * s + rnorm(1, 0, 0.12)
      kurt[i]   <- 3.20 + rnorm(1, 0, 0.25)
      peak_f[i] <- 1.0 * fm + rnorm(1, 0, 0.08)
    } else if (cond == "Eksen_Kacikligi") {
      rms_x[i]  <- 1.40 * s + rnorm(1, 0, 0.22)
      rms_y[i]  <- 1.30 * s + rnorm(1, 0, 0.22)
      rms_z[i]  <- 2.05 * s + rnorm(1, 0, 0.22)
      kurt[i]   <- 3.60 + rnorm(1, 0, 0.30)
      peak_f[i] <- 2.0 * fm + rnorm(1, 0, 0.10)
    } else {
      rms_x[i]  <- 1.75 * s + rnorm(1, 0, 0.25)
      rms_y[i]  <- 1.90 * s + rnorm(1, 0, 0.25)
      rms_z[i]  <- 1.45 * s + rnorm(1, 0, 0.22)
      kurt[i]   <- 5.55 + rnorm(1, 0, 0.50)
      peak_f[i] <- 3.0 * fm + rnorm(1, 0, 0.15)
    }
  }

  design %>%
    mutate(
      RMS_X       = round(pmax(0.1, rms_x), 3),
      RMS_Y       = round(pmax(0.1, rms_y), 3),
      RMS_Z       = round(pmax(0.1, rms_z), 3),
      Kurtosis    = round(pmax(2.2, kurt), 3),
      PeakFreq_Hz = round(pmax(0.3, peak_f), 3)
    ) %>%
    select(Run_ID, Condition, Speed, Replicate, RMS_X, RMS_Y, RMS_Z, Kurtosis, PeakFreq_Hz)
}

# --- 2. DISPLAY LABELS & ANALYSIS HELPERS -------------------------------------

target_labels <- c(
  Energy_Wh_m   = "\u00d6zg\u00fcl Enerji (Wh/m)",
  PitchError_mm = "Plise Ad\u0131m Sapmas\u0131 (mm)",
  QualityScore  = "Plise Kalite Skoru (0-100)"
)

cond_display_map <- c(
  Normal           = "Normal",
  Dengesizlik      = "Dengesizlik",
  Eksen_Kacikligi  = "Eksen ka\u00e7\u0131kl\u0131\u011f\u0131",
  Yatak_Gevsekligi = "Yatak gev\u015fekli\u011fi"
)

feat_display_map <- c(
  Speed       = "Hat h\u0131z\u0131 (m/dk)",
  RMS_X       = "Titre\u015fim h\u0131z\u0131 RMS_X (mm/s)",
  RMS_Y       = "Titre\u015fim h\u0131z\u0131 RMS_Y (mm/s)",
  RMS_Z       = "Titre\u015fim h\u0131z\u0131 RMS_Z (mm/s)",
  Kurtosis    = "Bas\u0131kl\u0131k (Kurtosis)",
  PeakFreq_Hz = "Bask\u0131n frekans (merdane mili, Hz)"
)

map_labels <- function(x, lookup) {
  xc <- as.character(x)
  ifelse(xc %in% names(lookup), unname(lookup[xc]), xc)
}

fmt_tr <- function(x, digits = 3) {
  format(round(x, digits), nsmall = digits, decimal.mark = ",", trim = TRUE)
}

fmt_tr_level <- function(x) {
  vapply(x, function(v) {
    if (abs(v - round(v)) < 1e-9) {
      as.character(round(v))
    } else {
      format(v, decimal.mark = ",", trim = TRUE)
    }
  }, character(1))
}

theme_pub <- function(base_size = 12) {
  theme_bw(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 0.5),
      plot.subtitle    = element_text(size = base_size - 1.5, color = "#444444"),
      plot.caption     = element_text(size = base_size - 2.5, color = "#555555", hjust = 0),
      axis.title       = element_text(face = "bold"),
      strip.text       = element_text(face = "bold"),
      strip.background = element_rect(fill = "#eef2f6", color = "#cccccc"),
      legend.position  = "bottom",
      panel.grid.minor = element_blank()
    )
}

calc_reg_metrics <- function(actual, pred) {
  rmse <- sqrt(mean((actual - pred)^2))
  mae  <- mean(abs(actual - pred))
  r2   <- 1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2)
  data.frame(RMSE = round(rmse, 4), MAE = round(mae, 4), R2 = round(r2, 4))
}

calc_class_metrics <- function(actual, pred) {
  lvls <- levels(actual)
  cm <- table(Actual = actual, Predicted = factor(pred, levels = lvls))
  n_ok <- sum(diag(cm))
  n_tot <- sum(cm)
  acc <- n_ok / n_tot
  ci <- binom.test(n_ok, n_tot, conf.level = 0.95)$conf.int

  per_class <- lapply(lvls, function(cl) {
    tp <- cm[cl, cl]
    fp <- sum(cm[, cl]) - tp
    fn <- sum(cm[cl, ]) - tp
    prec <- ifelse((tp + fp) == 0, 0, tp / (tp + fp))
    rec  <- ifelse((tp + fn) == 0, 0, tp / (tp + fn))
    f1   <- ifelse((prec + rec) == 0, 0, 2 * prec * rec / (prec + rec))
    data.frame(Class = cl, Precision = round(prec, 3),
               Recall = round(rec, 3), F1_Score = round(f1, 3))
  })
  list(
    cm        = cm,
    n_ok      = n_ok,
    n_tot     = n_tot,
    accuracy  = round(acc, 4),
    ci_low    = round(ci[1], 4),
    ci_high   = round(ci[2], 4),
    per_class = bind_rows(per_class)
  )
}

# Standard Taguchi S/N: compute per-trial S/N from replicates first, then level means
compute_taguchi_sn <- function(df, response_col, goal = c("smaller", "larger")) {
  goal <- match.arg(goal)
  sn_fun <- if (goal == "smaller") {
    function(y) -10 * log10(mean(y^2, na.rm = TRUE))
  } else {
    function(y) -10 * log10(mean(1 / (y^2), na.rm = TRUE))
  }

  trials <- df %>%
    group_by(PaperType, Speed, Gap, Humidity) %>%
    summarise(
      SN            = sn_fun(.data[[response_col]]),
      Mean_Response = mean(.data[[response_col]], na.rm = TRUE),
      .groups       = "drop"
    )

  labs <- c(
    Speed    = "Hat h\u0131z\u0131 (m/dk)",
    Gap      = "Merdane aral\u0131\u011f\u0131 (mm)",
    Humidity = "Ortam ba\u011f\u0131l nemi (%RH)"
  )

  out <- bind_rows(lapply(names(labs), function(f) {
    trials %>%
      group_by(Level_Num = .data[[f]]) %>%
      summarise(
        Mean_Response = round(mean(Mean_Response, na.rm = TRUE), 4),
        SN_dB         = round(mean(SN, na.rm = TRUE), 4),
        .groups       = "drop"
      ) %>%
      mutate(
        Factor = labs[[f]],
        Level  = as.character(Level_Num)
      ) %>%
      arrange(Level_Num)
  }))

  # Attach Delta and Rank per factor
  deltas <- out %>%
    group_by(Factor) %>%
    summarise(Delta_dB = round(max(SN_dB) - min(SN_dB), 4), .groups = "drop") %>%
    mutate(Rank = rank(-Delta_dB, ties.method = "min"))

  out %>%
    left_join(deltas, by = "Factor") %>%
    select(Factor, Level, Level_Num, Mean_Response, SN_dB, Delta_dB, Rank)
}

compute_anova_table <- function(df, response_col) {
  form <- as.formula(paste(
    response_col,
    "~ factor(Speed) + factor(Gap) + factor(Humidity) + factor(PaperType)"
  ))
  fit <- aov(form, data = df)
  sm <- summary(fit)[[1]]
  raw_names <- trimws(rownames(sm))
  name_map <- c(
    "factor(Speed)"     = "Hat h\u0131z\u0131 (m/dk)",
    "factor(Gap)"       = "Merdane aral\u0131\u011f\u0131 (mm)",
    "factor(Humidity)"  = "Ortam ba\u011f\u0131l nemi (%RH)",
    "factor(PaperType)" = "K\u00e2\u011f\u0131t t\u00fcr\u00fc",
    "Residuals"         = "Hata (Art\u0131k)"
  )
  clean_names <- ifelse(raw_names %in% names(name_map), unname(name_map[raw_names]), raw_names)
  data.frame(
    Source         = clean_names,
    DF             = sm[["Df"]],
    Sum_Sq         = round(sm[["Sum Sq"]], 4),
    Mean_Sq        = round(sm[["Mean Sq"]], 4),
    F_Value        = round(sm[["F value"]], 3),
    p_Value        = round(sm[["Pr(>F)"]], 5),
    Contribution_P = round(100 * sm[["Sum Sq"]] / sum(sm[["Sum Sq"]], na.rm = TRUE), 2),
    stringsAsFactors = FALSE
  )
}

compute_recovery_table <- function(df, is_syn) {
  fit <- lm(Power_W ~ Speed + Gap + Humidity + PaperType, data = df)
  sm <- summary(fit)$coefficients
  ci <- confint(fit, level = 0.95)
  true_vals <- c(1122.0, 24.0, -520.0, 3.5, 75.0)
  lbls <- c("Intercept_W", "Speed_W_per_m_min", "Gap_W_per_mm", "Humidity_W_per_RH", "PaperType_TipB_W")

  if (nrow(sm) == 5) {
    out <- data.frame(
      Parameter  = lbls,
      True_Value = if (is_syn) true_vals else rep(NA_real_, 5),
      OLS_Est    = round(sm[, 1], 3),
      Std_Error  = round(sm[, 2], 3),
      CI_95_Low  = round(ci[, 1], 3),
      CI_95_High = round(ci[, 2], 3),
      In_95_CI   = if (is_syn) ifelse(true_vals >= ci[, 1] & true_vals <= ci[, 2], "Yes", "No") else rep("N/A", 5),
      stringsAsFactors = FALSE
    )
    s_hat <- summary(fit)$sigma
    df_r <- df.residual(fit)
    s_lo <- sqrt(df_r * s_hat^2 / qchisq(0.975, df_r))
    s_hi <- sqrt(df_r * s_hat^2 / qchisq(0.025, df_r))
    sig_row <- data.frame(
      Parameter  = "Residual_Sigma_W",
      True_Value = if (is_syn) 35.0 else NA_real_,
      OLS_Est    = round(s_hat, 3),
      Std_Error  = NA_real_,
      CI_95_Low  = round(s_lo, 3),
      CI_95_High = round(s_hi, 3),
      In_95_CI   = if (is_syn) ifelse(35.0 >= s_lo & 35.0 <= s_hi, "Yes", "No") else "N/A",
      stringsAsFactors = FALSE
    )
    r2_row <- data.frame(
      Parameter  = "Model_R2_and_AdjR2",
      True_Value = NA_real_,
      OLS_Est    = round(summary(fit)$r.squared, 4),
      Std_Error  = round(summary(fit)$adj.r.squared, 4),
      CI_95_Low  = NA_real_,
      CI_95_High = NA_real_,
      In_95_CI   = "Info",
      stringsAsFactors = FALSE
    )
    bind_rows(out, sig_row, r2_row)
  } else {
    data.frame(Parameter = rownames(sm), OLS_Est = round(sm[, 1], 3), stringsAsFactors = FALSE)
  }
}

fit_set_b_model <- function(df, model_type = c("rf", "rpart"), seed = 2026) {
  model_type <- match.arg(model_type)
  set.seed(seed)
  if ("Replicate" %in% names(df) && length(unique(df$Replicate)) >= 3) {
    tr_idx <- which(df$Replicate %in% sort(unique(df$Replicate))[1:2])
  } else {
    tr_idx <- unlist(lapply(split(seq_len(nrow(df)), df$Condition), function(idx) {
      sample(idx, size = max(1, floor(0.7 * length(idx))))
    }))
  }
  tr <- df[tr_idx, ]
  te <- df[-tr_idx, ]
  form <- Condition ~ Speed + RMS_X + RMS_Y + RMS_Z + Kurtosis + PeakFreq_Hz
  all_feats <- c("Speed", "RMS_X", "RMS_Y", "RMS_Z", "Kurtosis", "PeakFreq_Hz")

  if (model_type == "rf") {
    set.seed(seed)
    mod <- randomForest(form, data = tr, ntree = 300, importance = TRUE)
    preds <- predict(mod, te, type = "response")
    imp_raw <- importance(mod, type = 2)
    raw_v <- as.numeric(imp_raw[, 1])
    norm_v <- if (sum(raw_v) > 0) raw_v / sum(raw_v) else raw_v
    imp_df <- data.frame(
      Feature         = rownames(imp_raw),
      Raw_Score       = round(raw_v, 4),
      Norm_Importance = round(norm_v, 4),
      stringsAsFactors = FALSE
    )
  } else {
    mod <- rpart(form, data = tr, method = "class", control = rpart.control(minsplit = 4, cp = 0.005))
    preds <- predict(mod, te, type = "class")
    vi <- mod$variable.importance
    raw_v <- setNames(rep(0, length(all_feats)), all_feats)
    if (!is.null(vi)) {
      raw_v[names(vi)] <- as.numeric(vi)
    }
    norm_v <- if (sum(raw_v) > 0) raw_v / sum(raw_v) else raw_v
    imp_df <- data.frame(
      Feature         = names(raw_v),
      Raw_Score       = round(as.numeric(raw_v), 4),
      Norm_Importance = round(as.numeric(norm_v), 4),
      stringsAsFactors = FALSE
    )
  }

  eval_obj <- calc_class_metrics(te$Condition, preds)
  list(model = mod, eval = eval_obj, imp = imp_df, test_n = nrow(te), model_type = model_type)
}

# --- 3. USER INTERFACE (UI) ---------------------------------------------------

ui <- navbarPage(
  title = "Pleating Digital Shadow v0 (v6)",
  theme = bs_theme(version = 5, bootswatch = "flatly"),

  tabPanel(
    "1. Data & Overview",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        h5("Data Source & Reproducibility"),
        radioButtons(
          "data_mode", "Data Mode:",
          choices = c(
            "Synthetic Pipeline Demo Data (1.3-2.1 kW)" = "synthetic",
            "Upload Experimental CSV" = "upload"
          ),
          selected = "synthetic"
        ),
        numericInput("seed", "Random Seed:", value = 2026, min = 1, max = 99999),
        conditionalPanel(
          condition = "input.data_mode == 'upload'",
          fileInput("file_set_a", "Upload Set A CSV (Taguchi L9)", accept = ".csv"),
          fileInput("file_set_b", "Upload Set B CSV (Vibration)", accept = ".csv"),
          helpText("Required Set A columns: Speed, Gap, Humidity, PaperType, Replicate + responses.")
        ),
        hr(),
        h6("Master Manuscript Export"),
        downloadButton("dl_master_xlsx", "All Paper Tables + Info (.xlsx)", class = "btn-success btn-sm w-100 mb-2"),
        downloadButton("dl_data_xlsx", "Set A + Set B + Recovery (.xlsx)", class = "btn-primary btn-sm w-100 mb-2"),
        downloadButton("dl_seta_csv", "Download Set A (CSV)", class = "btn-outline-secondary btn-sm w-100 mb-2"),
        downloadButton("dl_setb_csv", "Download Set B (CSV)", class = "btn-outline-secondary btn-sm w-100")
      ),
      mainPanel(
        width = 9,
        uiOutput("mode_banner"),
        fluidRow(
          column(3, wellPanel(h6("Set A Runs"), h3(textOutput("kpi_n_a")))),
          column(3, wellPanel(h6("Set B Runs"), h3(textOutput("kpi_n_b")))),
          column(3, wellPanel(h6("Mean Specific Energy"), h3(textOutput("kpi_mean_e")))),
          column(3, wellPanel(h6("Mean Active Power"), h3(textOutput("kpi_mean_p"))))
        ),
        tabsetPanel(
          tabPanel("Set A: Taguchi L9 (54 Runs)", br(), DTOutput("tbl_set_a")),
          tabPanel("Set B: Vibration States (36 Runs)", br(), DTOutput("tbl_set_b")),
          tabPanel("Parameter Recovery Test (Power P)", br(),
                   p("OLS parameter recovery check on Active Power P (W) with 95% confidence intervals:"),
                   DTOutput("tbl_recovery")),
          tabPanel("R Session Info", br(), DTOutput("tbl_session"))
        )
      )
    )
  ),

  tabPanel(
    "2. Taguchi S/N & ANOVA",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        selectInput(
          "taguchi_target", "Response Variable:",
          choices = c(
            "Specific Energy (Wh/m) - Smaller is Better" = "Energy_Wh_m",
            "Pleat Pitch Error (mm) - Smaller is Better" = "PitchError_mm",
            "Pleat Quality Score (0-100) - Larger is Better" = "QualityScore"
          )
        ),
        helpText("Standard Taguchi S/N: calculated per trial (3 replicates) first, then averaged by factor level."),
        hr(),
        downloadButton("dl_sn_png", "S/N Plot (600 DPI PNG)", class = "btn-success btn-sm w-100 mb-2"),
        downloadButton("dl_taguchi_xlsx", "S/N + ANOVA (Excel .xlsx)", class = "btn-primary btn-sm w-100 mb-2")
      ),
      mainPanel(
        width = 9,
        plotOutput("plot_taguchi_sn", height = "420px"),
        hr(),
        fluidRow(
          column(6, h5("Taguchi S/N Response Table (Standard)"), DTOutput("tbl_sn")),
          column(6, h5("Analysis of Variance (ANOVA)"), DTOutput("tbl_anova"))
        )
      )
    )
  ),

  tabPanel(
    "3. Prediction & What-If",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        selectInput(
          "reg_model_type", "Regression Model:",
          choices = c(
            "Quadratic Linear Regression (LM)" = "lm",
            "Decision Tree (CART / rpart)" = "rpart",
            "Random Forest (RF)" = "rf"
          ),
          selected = "lm"
        ),
        selectInput(
          "surf_target", "Response Surface Target:",
          choices = c(
            "Specific Energy (Wh/m)" = "Energy_Wh_m",
            "Pleat Quality Score (0-100)" = "QualityScore",
            "Pleat Pitch Error (mm)" = "PitchError_mm"
          )
        ),
        hr(),
        sliderInput("wi_speed", "Line Speed (m/min):", min = 15, max = 35, value = 25, step = 1),
        sliderInput("wi_gap", "Roller Gap (mm):", min = 0.40, max = 0.80, value = 0.60, step = 0.02),
        sliderInput("wi_hum", "Ambient Humidity (%RH):", min = 35, max = 65, value = 50, step = 1),
        selectInput("wi_paper", "Paper Type:", choices = c("Tip_A", "Tip_B")),
        textInput("wi_label", "Scenario Name:", value = "Referans-1"),
        actionButton("btn_add_scenario", "Add Scenario", class = "btn-primary btn-sm w-100 mb-2"),
        actionButton("btn_clear_scenario", "Clear Scenarios", class = "btn-outline-danger btn-sm w-100"),
        hr(),
        downloadButton("dl_surf_png", "Response Surface (600 DPI PNG)", class = "btn-success btn-sm w-100 mb-2"),
        downloadButton("dl_reg_xlsx", "Model Metrics + Scenarios (.xlsx)", class = "btn-primary btn-sm w-100")
      ),
      mainPanel(
        width = 9,
        h5("Live Prediction (Baseline: 25 m/min, 0.60 mm, 50% RH, Tip_A)"),
        fluidRow(
          column(4, wellPanel(h6("Predicted Energy"), h4(textOutput("pred_energy")), textOutput("delta_energy"))),
          column(4, wellPanel(h6("Predicted Quality"), h4(textOutput("pred_quality")), textOutput("delta_quality"))),
          column(4, wellPanel(h6("Predicted Pitch Error"), h4(textOutput("pred_pitch")), textOutput("delta_pitch")))
        ),
        plotOutput("plot_surface", height = "420px"),
        hr(),
        fluidRow(
          column(6, h5("Test Metrics (Rep 3: Repeatability)"), DTOutput("tbl_reg_metrics")),
          column(6, h5("Logged What-If Scenarios"), DTOutput("tbl_scenarios"))
        )
      )
    )
  ),

  tabPanel(
    "4. Vibration Condition Monitoring",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        selectInput(
          "clf_model_type", "Algorithm:",
          choices = c(
            "Random Forest (RF)" = "rf",
            "Decision Tree (CART / rpart)" = "rpart"
          ),
          selected = "rf"
        ),
        checkboxInput("panel_labels", "Use (a)/(b) panel titles (no duplicate headers)", value = TRUE),
        hr(),
        sliderInput("vib_speed", "Line Speed (m/min):", min = 15, max = 35, value = 25, step = 1),
        sliderInput("vib_rx", "Vel. RMS_X (mm/s, acc. int.):", min = 0.2, max = 4.0, value = 0.6, step = 0.1),
        sliderInput("vib_ry", "Vel. RMS_Y (mm/s, acc. int.):", min = 0.2, max = 4.0, value = 0.5, step = 0.1),
        sliderInput("vib_rz", "Vel. RMS_Z (mm/s, acc. int.):", min = 0.2, max = 3.5, value = 0.4, step = 0.1),
        sliderInput("vib_kurt", "Kurtosis (acc.):", min = 2.5, max = 7.5, value = 3.0, step = 0.1),
        sliderInput("vib_freq", "Roller Shaft Peak Freq (Hz, f_m):", min = 0.4, max = 6.0, value = 1.1, step = 0.1),
        hr(),
        downloadButton("dl_cm_png", "Confusion Matrix (600 DPI PNG)", class = "btn-success btn-sm w-100 mb-2"),
        downloadButton("dl_imp_png", "Feature Importance (600 DPI PNG)", class = "btn-success btn-sm w-100 mb-2"),
        downloadButton("dl_clf_xlsx", "Classification Report (.xlsx)", class = "btn-primary btn-sm w-100")
      ),
      mainPanel(
        width = 9,
        uiOutput("vib_status_box"),
        fluidRow(
          column(6, plotOutput("plot_cm", height = "390px")),
          column(6, plotOutput("plot_imp", height = "390px"))
        ),
        hr(),
        fluidRow(
          column(6, h5("Per-Class Metrics (Test n = 12)"), DTOutput("tbl_clf_metrics")),
          column(6, h5("Live Condition Probabilities"), DTOutput("tbl_vib_probs"))
        )
      )
    )
  )
)

# --- 4. SERVER LOGIC ----------------------------------------------------------

server <- function(input, output, session) {

  data_set_a <- reactive({
    if (input$data_mode == "upload" && !is.null(input$file_set_a)) {
      df <- read.csv(input$file_set_a$datapath, stringsAsFactors = FALSE)
      validate(need(
        all(c("Speed", "Gap", "Humidity", "PaperType", "Replicate") %in% names(df)),
        "Set A CSV'de zorunlu s\u00fctunlar eksik (Speed, Gap, Humidity, PaperType, Replicate)."
      ))
      validate(need(
        all(c("Energy_Wh_m", "QualityScore", "PitchError_mm") %in% names(df)),
        "Set A CSV'de tepki s\u00fctunlar\u0131 eksik (Energy_Wh_m, QualityScore, PitchError_mm)."
      ))
      df$PaperType <- factor(df$PaperType)
      df
    } else {
      generate_set_a(input$seed)
    }
  })

  data_set_b <- reactive({
    if (input$data_mode == "upload" && !is.null(input$file_set_b)) {
      df <- read.csv(input$file_set_b$datapath, stringsAsFactors = FALSE)
      validate(need(
        all(c("Condition", "Speed", "Replicate", "RMS_X", "RMS_Y", "RMS_Z", "Kurtosis", "PeakFreq_Hz") %in% names(df)),
        "Set B CSV'de zorunlu s\u00fctunlar eksik (Condition, Speed, Replicate, RMS_X, RMS_Y, RMS_Z, Kurtosis, PeakFreq_Hz)."
      ))
      df$Condition <- factor(df$Condition)
      df
    } else {
      generate_set_b(input$seed)
    }
  })

  observe({
    lvls <- levels(data_set_a()$PaperType)
    updateSelectInput(session, "wi_paper", choices = lvls, selected = lvls[1])
  })

  session_info_df <- reactive({
    data.frame(
      Item  = c("R_Version", "randomForest", "rpart", "shiny", "ggplot2", "Seed", "Data_Mode"),
      Value = c(
        R.version.string,
        as.character(packageVersion("randomForest")),
        as.character(packageVersion("rpart")),
        as.character(packageVersion("shiny")),
        as.character(packageVersion("ggplot2")),
        as.character(input$seed),
        input$data_mode
      ),
      stringsAsFactors = FALSE
    )
  })
  output$tbl_session <- renderDT(datatable(session_info_df(), options = list(pageLength = 10, dom = "t")))

  caption_tag <- reactive({
    if (input$data_mode == "upload" && !is.null(input$file_set_a)) {
      "Kaynak: Y\u00fcklenen deneysel veri seti | Dijital G\u00f6lge v0"
    } else {
      paste0("Not: Sentetik boru hatt\u0131 do\u011frulama verisi (Seed = ", input$seed,
             ") | Ger\u00e7ek deney \u00f6l\u00e7\u00fcm\u00fc de\u011fildir.")
    }
  })

  output$mode_banner <- renderUI({
    if (input$data_mode == "synthetic") {
      div(class = "alert alert-warning",
          strong("Sentetik Boru Hatt\u0131 G\u00f6sterimi: "),
          "De\u011ferler 1,3-2,1 kW at\u00f6lye motoru \u00f6l\u00e7e\u011finde \u00fcretilmi\u015f sentetik verilerdir; s\u00fcre\u00e7 bulgusu de\u011fildir.")
    } else {
      div(class = "alert alert-info",
          strong("Deneysel Veri Modu: "),
          "Y\u00fcklenen CSV dosyalar\u0131 \u00fczerinden analiz \u00e7al\u0131\u015f\u0131yor.")
    }
  })

  output$kpi_n_a <- renderText(nrow(data_set_a()))
  output$kpi_n_b <- renderText(nrow(data_set_b()))
  output$kpi_mean_e <- renderText(paste0(round(mean(data_set_a()$Energy_Wh_m), 3), " Wh/m"))
  output$kpi_mean_p <- renderText({
    df <- data_set_a()
    if ("Power_W" %in% names(df)) paste0(round(mean(df$Power_W) / 1000, 2), " kW") else "N/A"
  })

  output$tbl_set_a <- renderDT(datatable(data_set_a(), options = list(pageLength = 10, scrollX = TRUE)))
  output$tbl_set_b <- renderDT(datatable(data_set_b(), options = list(pageLength = 10, scrollX = TRUE)))

  recovery_df <- reactive({
    df <- data_set_a()
    validate(need(
      "Power_W" %in% names(df),
      "Parametre geri bulma testi i\u00e7in Set A verisinde Power_W s\u00fctunu gereklidir."
    ))
    compute_recovery_table(df, is_syn = (input$data_mode == "synthetic"))
  })
  output$tbl_recovery <- renderDT(datatable(recovery_df(), options = list(pageLength = 10, dom = "t", scrollX = TRUE)))

  # --- TAGUCHI S/N & ANOVA ---
  taguchi_sn_df <- reactive({
    goal <- ifelse(input$taguchi_target == "QualityScore", "larger", "smaller")
    compute_taguchi_sn(data_set_a(), input$taguchi_target, goal = goal)
  })
  taguchi_anova_df <- reactive(compute_anova_table(data_set_a(), input$taguchi_target))

  p_sn_plot <- reactive({
    sn_df <- taguchi_sn_df()
    target_lbl <- unname(target_labels[input$taguchi_target])
    goal_lbl <- ifelse(input$taguchi_target == "QualityScore",
                       "Daha B\u00fcy\u00fck Daha \u0130yi", "Daha K\u00fc\u00e7\u00fck Daha \u0130yi")
    sn_df <- sn_df %>%
      mutate(Level_Lbl = fmt_tr_level(Level_Num))
    sn_df$Level_Lbl <- factor(sn_df$Level_Lbl, levels = unique(sn_df$Level_Lbl[order(sn_df$Level_Num)]))
    ggplot(sn_df, aes(x = Level_Lbl, y = SN_dB, group = 1)) +
      geom_line(linewidth = 1.0, color = "#1f4e79") +
      geom_point(size = 3.2, color = "#c0392b") +
      facet_wrap(~ Factor, scales = "free_x") +
      scale_y_continuous(labels = scales::label_number(decimal.mark = ",")) +
      labs(
        title    = paste("Taguchi L9 S/N Oran\u0131 Temel Etki Grafi\u011fi:", target_lbl),
        subtitle = paste("Optimizasyon Kriteri:", goal_lbl, "| Standart deneme bazl\u0131 S/N ortalamas\u0131"),
        x        = "Fakt\u00f6r Seviyesi",
        y        = "S/N Oran\u0131 (dB)",
        caption  = caption_tag()
      ) +
      theme_pub(12)
  })
  output$plot_taguchi_sn <- renderPlot(p_sn_plot())
  output$tbl_sn <- renderDT(datatable(taguchi_sn_df(), options = list(pageLength = 9, dom = "t", scrollX = TRUE)))
  output$tbl_anova <- renderDT(datatable(taguchi_anova_df(), options = list(pageLength = 6, dom = "t", scrollX = TRUE)))

  # --- REGRESSION MODELS & WHAT-IF ---
  reg_models <- reactive({
    df <- data_set_a()
    set.seed(input$seed)
    if ("Replicate" %in% names(df) && length(unique(df$Replicate)) >= 3) {
      tr_idx <- which(df$Replicate %in% sort(unique(df$Replicate))[1:2])
    } else {
      tr_idx <- sample(seq_len(nrow(df)), size = floor(0.7 * nrow(df)))
    }
    tr <- df[tr_idx, ]
    te <- df[-tr_idx, ]
    fit_for <- function(target) {
      f_lm <- as.formula(paste(target, "~ Speed + I(Speed^2) + Gap + I(Gap^2) + Humidity + PaperType"))
      f_ml <- as.formula(paste(target, "~ Speed + Gap + Humidity + PaperType"))
      m_lm <- lm(f_lm, data = tr)
      m_rp <- rpart(f_ml, data = tr, control = rpart.control(minsplit = 6, cp = 0.005))
      set.seed(input$seed)
      m_rf <- randomForest(f_ml, data = tr, ntree = 300)
      metrics <- bind_rows(
        cbind(Target = target, Model = "LM",   calc_reg_metrics(te[[target]], predict(m_lm, te))),
        cbind(Target = target, Model = "CART", calc_reg_metrics(te[[target]], predict(m_rp, te))),
        cbind(Target = target, Model = "RF",   calc_reg_metrics(te[[target]], predict(m_rf, te)))
      )
      list(lm = m_lm, rpart = m_rp, rf = m_rf, metrics = metrics)
    }
    list(
      Energy_Wh_m   = fit_for("Energy_Wh_m"),
      QualityScore  = fit_for("QualityScore"),
      PitchError_mm = fit_for("PitchError_mm")
    )
  })

  predict_point <- function(speed, gap, hum, paper, mtype = input$reg_model_type) {
    mods <- reg_models()
    nd <- data.frame(
      Speed     = speed,
      Gap       = gap,
      Humidity  = hum,
      PaperType = factor(paper, levels = levels(data_set_a()$PaperType))
    )
    list(
      energy  = as.numeric(predict(mods$Energy_Wh_m[[mtype]], nd)),
      quality = as.numeric(predict(mods$QualityScore[[mtype]], nd)),
      pitch   = as.numeric(predict(mods$PitchError_mm[[mtype]], nd))
    )
  }

  current_pred <- reactive(predict_point(input$wi_speed, input$wi_gap, input$wi_hum, input$wi_paper))
  base_pred    <- reactive(predict_point(25, 0.60, 50, levels(data_set_a()$PaperType)[1]))

  ref_scenario_all_models <- reactive({
    p1 <- levels(data_set_a()$PaperType)[1]
    bind_rows(lapply(c("lm", "rpart", "rf"), function(mt) {
      pr <- predict_point(25, 0.60, 50, p1, mtype = mt)
      data.frame(
        Model          = toupper(mt),
        Speed_m_min    = 25,
        Gap_mm         = 0.60,
        Humidity_RH    = 50,
        PaperType      = p1,
        Energy_Wh_m    = round(pr$energy, 4),
        Est_Power_W    = round(pr$energy * 60 * 25, 1),
        Quality_Score  = round(pr$quality, 2),
        Pitch_Error_mm = round(pr$pitch, 3),
        stringsAsFactors = FALSE
      )
    }))
  })

  output$pred_energy  <- renderText(paste0(round(current_pred()$energy, 3), " Wh/m"))
  output$pred_quality <- renderText(paste0(round(current_pred()$quality, 2), " / 100"))
  output$pred_pitch   <- renderText(paste0(round(current_pred()$pitch, 3), " mm"))
  output$delta_energy  <- renderText(sprintf("Referansa g\u00f6re: %+.3f Wh/m", current_pred()$energy - base_pred()$energy))
  output$delta_quality <- renderText(sprintf("Referansa g\u00f6re: %+.2f puan", current_pred()$quality - base_pred()$quality))
  output$delta_pitch   <- renderText(sprintf("Referansa g\u00f6re: %+.3f mm", current_pred()$pitch - base_pred()$pitch))

  p_surf_plot <- reactive({
    mod <- reg_models()[[input$surf_target]][[input$reg_model_type]]
    grid_df <- expand.grid(
      Speed     = seq(15, 35, length.out = 60),
      Gap       = seq(0.40, 0.80, length.out = 60),
      Humidity  = input$wi_hum,
      PaperType = factor(input$wi_paper, levels = levels(data_set_a()$PaperType))
    )
    grid_df$Pred <- as.numeric(predict(mod, grid_df))
    target_lbl <- unname(target_labels[input$surf_target])
    pt_val <- as.numeric(predict(mod, data.frame(
      Speed = input$wi_speed, Gap = input$wi_gap, Humidity = input$wi_hum,
      PaperType = factor(input$wi_paper, levels = levels(data_set_a()$PaperType))
    )))
    ggplot(grid_df, aes(x = Speed, y = Gap, z = Pred)) +
      geom_tile(aes(fill = Pred)) +
      geom_contour(color = "white", alpha = 0.85, bins = 8) +
      annotate("point", x = input$wi_speed, y = input$wi_gap,
               color = "#e74c3c", size = 4.2, shape = 18) +
      scale_x_continuous(labels = scales::label_number(accuracy = 1, decimal.mark = ",")) +
      scale_y_continuous(labels = scales::label_number(accuracy = 0.01, decimal.mark = ",")) +
      scale_fill_viridis_c(option = "D", name = target_lbl,
                           labels = scales::label_number(decimal.mark = ",")) +
      labs(
        title    = paste0("\u00d6ng\u00f6r\u00fclen 2B Yan\u0131t Y\u00fczeyi: ", target_lbl,
                          " (", toupper(input$reg_model_type), " Modeli)"),
        subtitle = paste0("Sabitler: Ortam Ba\u011f\u0131l Nemi = %", input$wi_hum,
                          " RH, K\u00e2\u011f\u0131t = ", input$wi_paper,
                          " | K\u0131rm\u0131z\u0131 nokta (", input$wi_speed, " m/dk; ",
                          fmt_tr(input$wi_gap, 2), " mm): ", fmt_tr(pt_val, 3)),
        x        = "Hat H\u0131z\u0131 (m/dk)",
        y        = "Merdane Aral\u0131\u011f\u0131 (mm)",
        caption  = caption_tag()
      ) +
      theme_pub(12)
  })
  output$plot_surface <- renderPlot(p_surf_plot())

  all_reg_metrics <- reactive({
    m <- reg_models()
    bind_rows(m$Energy_Wh_m$metrics, m$QualityScore$metrics, m$PitchError_mm$metrics)
  })
  output$tbl_reg_metrics <- renderDT(datatable(all_reg_metrics(), options = list(pageLength = 9, dom = "t", scrollX = TRUE)))

  scenarios_rv <- reactiveVal(data.frame(
    Scenario = character(), Model = character(), Speed = numeric(), Gap = numeric(),
    Humidity_RH = numeric(), PaperType = character(), Energy_Wh_m = numeric(),
    Quality_Score = numeric(), Pitch_Error_mm = numeric(), stringsAsFactors = FALSE
  ))
  observeEvent(input$btn_add_scenario, {
    cp <- current_pred()
    scenarios_rv(bind_rows(scenarios_rv(), data.frame(
      Scenario = input$wi_label, Model = toupper(input$reg_model_type),
      Speed = input$wi_speed, Gap = input$wi_gap, Humidity_RH = input$wi_hum,
      PaperType = input$wi_paper, Energy_Wh_m = round(cp$energy, 3),
      Quality_Score = round(cp$quality, 2), Pitch_Error_mm = round(cp$pitch, 3),
      stringsAsFactors = FALSE
    )))
  })
  observeEvent(input$btn_clear_scenario, scenarios_rv(scenarios_rv()[0, ]))
  output$tbl_scenarios <- renderDT(datatable(scenarios_rv(), options = list(pageLength = 6, scrollX = TRUE)))

  # --- VIBRATION CLASSIFICATION (SET B) ---
  clf_rf_obj   <- reactive(fit_set_b_model(data_set_b(), "rf", input$seed))
  clf_cart_obj <- reactive(fit_set_b_model(data_set_b(), "rpart", input$seed))
  clf_results  <- reactive(if (input$clf_model_type == "rf") clf_rf_obj() else clf_cart_obj())

  p_cm_plot <- reactive({
    res <- clf_results()
    ev <- res$eval
    cm_df <- as.data.frame(ev$cm)
    lvl_order <- map_labels(levels(data_set_b()$Condition), cond_display_map)
    cm_df$Actual_Lbl    <- factor(map_labels(cm_df$Actual, cond_display_map), levels = rev(lvl_order))
    cm_df$Predicted_Lbl <- factor(map_labels(cm_df$Predicted, cond_display_map), levels = lvl_order)
    mdl_lbl <- ifelse(res$model_type == "rf", "Rastgele Orman (RF)", "Karar A\u011fac\u0131 (CART / rpart)")

    cm_title <- if (isTRUE(input$panel_labels)) {
      paste0("(a) ", mdl_lbl, " Kar\u0131\u015f\u0131kl\u0131k Matrisi")
    } else {
      paste0("Kar\u0131\u015f\u0131kl\u0131k Matrisi: ", mdl_lbl)
    }
    ggplot(cm_df, aes(x = Predicted_Lbl, y = Actual_Lbl, fill = Freq)) +
      geom_tile(color = "white", linewidth = 0.8) +
      geom_text(aes(label = Freq, color = Freq >= 2), size = 5, fontface = "bold", show.legend = FALSE) +
      scale_color_manual(values = c("FALSE" = "#1A202C", "TRUE" = "white")) +
      scale_fill_gradient(low = "#f7fbff", high = "#2171b5", guide = "none") +
      labs(
        title    = cm_title,
        subtitle = paste0("Test = %", fmt_tr(100 * ev$accuracy, 1),
                          " (", ev$n_ok, "/", ev$n_tot, "; %95 kesin GA: [%",
                          fmt_tr(100 * ev$ci_low, 1), " ; %", fmt_tr(100 * ev$ci_high, 1), "])"),
        x        = "Tahmin Edilen Durum",
        y        = "Ger\u00e7ek Durum",
        caption  = caption_tag()
      ) +
      theme_pub(11) +
      theme(legend.position = "none", axis.text.x = element_text(angle = 20, hjust = 1))
  })

  p_imp_plot <- reactive({
    res <- clf_results()
    imp_df <- res$imp %>%
      mutate(Feature_Lbl = map_labels(Feature, feat_display_map)) %>%
      arrange(Norm_Importance)
    imp_df$Feature_Lbl <- factor(imp_df$Feature_Lbl, levels = imp_df$Feature_Lbl)

    is_rf <- (res$model_type == "rf")
    ttl <- if (is_rf) {
      if (isTRUE(input$panel_labels)) "(b) RF \u00d6znitelik \u00d6nem Skorlar\u0131" else "RF \u00d6znitelik \u00d6nem Skorlar\u0131"
    } else {
      if (isTRUE(input$panel_labels)) "(b) CART (rpart) De\u011fi\u015fken \u00d6nemi" else "CART (rpart) De\u011fi\u015fken \u00d6nemi"
    }
    sub_ttl <- if (is_rf) {
      "\u00d6l\u00e7\u00fct: Normalize Ortalama Gini Azalmas\u0131 (toplam = 1)"
    } else {
      "\u00d6l\u00e7\u00fct: rpart de\u011fi\u015fken \u00f6nemi (vekil b\u00f6lmeler dahil, normalize)"
    }
    y_lbl <- if (is_rf) {
      "Normalize Ortalama Gini Azalmas\u0131"
    } else {
      "Normalize rpart De\u011fi\u015fken \u00d6nemi"
    }

    imp_df$Val_Lbl <- fmt_tr(imp_df$Norm_Importance, 3)
    ggplot(imp_df, aes(x = Feature_Lbl, y = Norm_Importance)) +
      geom_col(fill = "#2c7fb8", width = 0.65) +
      geom_text(aes(label = Val_Lbl), hjust = -0.15, size = 3.5) +
      coord_flip() +
      scale_y_continuous(
        limits = c(0, max(imp_df$Norm_Importance, 0.1) * 1.18),
        labels = scales::label_number(accuracy = 0.1, decimal.mark = ",")
      ) +
      labs(
        title    = ttl,
        subtitle = sub_ttl,
        x        = "\u00d6znitelik",
        y        = y_lbl,
        caption  = caption_tag()
      ) +
      theme_pub(11)
  })

  output$plot_cm  <- renderPlot(p_cm_plot())
  output$plot_imp <- renderPlot(p_imp_plot())
  output$tbl_clf_metrics <- renderDT(datatable(clf_results()$eval$per_class, options = list(pageLength = 5, dom = "t")))

  live_vib_pred <- reactive({
    res <- clf_results()
    mod <- res$model
    nd <- data.frame(
      Speed = input$vib_speed, RMS_X = input$vib_rx, RMS_Y = input$vib_ry,
      RMS_Z = input$vib_rz, Kurtosis = input$vib_kurt, PeakFreq_Hz = input$vib_freq
    )
    pr <- predict(mod, nd, type = "prob")
    cl <- as.character(predict(mod, nd, type = ifelse(res$model_type == "rf", "response", "class")))
    list(
      label = map_labels(cl, cond_display_map),
      probs = data.frame(
        Condition       = map_labels(colnames(pr), cond_display_map),
        Probability_Pct = round(100 * as.numeric(pr[1, ]), 1)
      ) %>% arrange(desc(Probability_Pct))
    )
  })

  output$vib_status_box <- renderUI({
    st <- live_vib_pred()$label
    div(class = ifelse(st == "Normal", "alert alert-success", "alert alert-danger"),
        strong(paste("\u00d6ng\u00f6r\u00fclen Durum:", st)))
  })
  output$tbl_vib_probs <- renderDT(datatable(live_vib_pred()$probs, options = list(pageLength = 5, dom = "t")))

  # --- 5. EXPORTS (ALL v5 FILENAMES + MASTER MANUSCRIPT WORKBOOK) -------------

  output$dl_master_xlsx <- downloadHandler(
    filename = function() paste0("Pliseleme_Bildiri_Tum_Tablolar_v6_Seed", input$seed, ".xlsx"),
    content = function(file) {
      rf_r   <- clf_rf_obj()
      cart_r <- clf_cart_obj()
      rf_sum <- data.frame(
        Model = "RF", Correct = rf_r$eval$n_ok, Total = rf_r$eval$n_tot,
        Accuracy_Pct = round(100 * rf_r$eval$accuracy, 1),
        CI_95_Low_Pct = round(100 * rf_r$eval$ci_low, 1),
        CI_95_High_Pct = round(100 * rf_r$eval$ci_high, 1),
        Macro_F1 = round(mean(rf_r$eval$per_class$F1_Score), 3)
      )
      cart_sum <- data.frame(
        Model = "CART", Correct = cart_r$eval$n_ok, Total = cart_r$eval$n_tot,
        Accuracy_Pct = round(100 * cart_r$eval$accuracy, 1),
        CI_95_Low_Pct = round(100 * cart_r$eval$ci_low, 1),
        CI_95_High_Pct = round(100 * cart_r$eval$ci_high, 1),
        Macro_F1 = round(mean(cart_r$eval$per_class$F1_Score), 3)
      )
      sheets <- list(
        "Session_Info"        = session_info_df(),
        "SetA_TaguchiL9"      = data_set_a(),
        "SetB_Titresim"       = data_set_b(),
        "Taguchi_SN_Energy"   = compute_taguchi_sn(data_set_a(), "Energy_Wh_m", "smaller"),
        "ANOVA_Energy"        = compute_anova_table(data_set_a(), "Energy_Wh_m"),
        "Reg_Metrics"         = all_reg_metrics(),
        "Ref_Scenario"        = ref_scenario_all_models(),
        "Clf_Summary"         = bind_rows(rf_sum, cart_sum),
        "RF_Class_Metrics"    = rf_r$eval$per_class,
        "RF_CM"               = as.data.frame.matrix(rf_r$eval$cm),
        "RF_Gini_Norm"        = rf_r$imp,
        "CART_Class_Metrics"  = cart_r$eval$per_class,
        "CART_CM"             = as.data.frame.matrix(cart_r$eval$cm),
        "CART_VarImp"         = cart_r$imp
      )
      if ("Power_W" %in% names(data_set_a())) {
        sheets[["Param_Recovery"]] <- compute_recovery_table(data_set_a(), input$data_mode == "synthetic")
      }
      write_xlsx(sheets, file)
    }
  )

  output$dl_data_xlsx <- downloadHandler(
    filename = function() paste0("Pliseleme_Veri_v6_Seed", input$seed, ".xlsx"),
    content = function(file) {
      sheets <- list("SetA_TaguchiL9" = data_set_a(), "SetB_Titresim" = data_set_b())
      if ("Power_W" %in% names(data_set_a())) {
        sheets[["Param_Recovery"]] <- recovery_df()
      }
      write_xlsx(sheets, file)
    }
  )
  output$dl_seta_csv <- downloadHandler(
    filename = function() paste0("SetA_TaguchiL9_v6_Seed", input$seed, ".csv"),
    content = function(file) write.csv(data_set_a(), file, row.names = FALSE)
  )
  output$dl_setb_csv <- downloadHandler(
    filename = function() paste0("SetB_Titresim_v6_Seed", input$seed, ".csv"),
    content = function(file) write.csv(data_set_b(), file, row.names = FALSE)
  )
  output$dl_sn_png <- downloadHandler(
    filename = function() paste0("Taguchi_SN_", input$taguchi_target, "_v6_600dpi.png"),
    content = function(file) ggsave(file, p_sn_plot(), width = 8.8, height = 4.6, dpi = 600, bg = "white")
  )
  output$dl_taguchi_xlsx <- downloadHandler(
    filename = function() paste0("Taguchi_ANOVA_", input$taguchi_target, "_v6.xlsx"),
    content = function(file) write_xlsx(list("SN_Standard" = taguchi_sn_df(), "ANOVA" = taguchi_anova_df()), file)
  )
  output$dl_surf_png <- downloadHandler(
    filename = function() paste0("YanitYuzeyi_", input$surf_target, "_", input$reg_model_type, "_v6_600dpi.png"),
    content = function(file) ggsave(file, p_surf_plot(), width = 8.2, height = 5.2, dpi = 600, bg = "white")
  )
  output$dl_reg_xlsx <- downloadHandler(
    filename = function() paste0("Ongoru_Senaryolar_", input$reg_model_type, "_v6.xlsx"),
    content = function(file) write_xlsx(list(
      "Metrics"      = all_reg_metrics(),
      "Ref_Scenario" = ref_scenario_all_models(),
      "Scenarios"    = scenarios_rv()
    ), file)
  )
  output$dl_cm_png <- downloadHandler(
    filename = function() paste0("KarisiklikMatrisi_", input$clf_model_type, "_v6_600dpi.png"),
    content = function(file) ggsave(file, p_cm_plot(), width = 6.5, height = 5.2, dpi = 600, bg = "white")
  )
  output$dl_imp_png <- downloadHandler(
    filename = function() paste0("OznitelikOnemi_", input$clf_model_type, "_v6_600dpi.png"),
    content = function(file) ggsave(file, p_imp_plot(), width = 6.8, height = 4.8, dpi = 600, bg = "white")
  )
  output$dl_clf_xlsx <- downloadHandler(
    filename = function() paste0("Titresim_Siniflandirma_", input$clf_model_type, "_v6.xlsx"),
    content = function(file) write_xlsx(list(
      "Metrics"    = clf_results()$eval$per_class,
      "CM"         = as.data.frame.matrix(clf_results()$eval$cm),
      "Importance" = clf_results()$imp
    ), file)
  )
}

shinyApp(ui = ui, server = server)
