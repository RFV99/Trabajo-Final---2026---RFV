library(tidyverse)
library(readxl)
library(openxlsx)

# =============================================================================
# ASSET PRICING REGRESSION ANALYSIS
# CAPM | FF3 | FF5 | FF5 + INFO Factor + GRS Test
# =============================================================================

# --- CONFIGURATION ---
input_file  <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/EW/FF5+INFO+INDUSTRY50.xlsx"

output_file_models     <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/EW/INDUSTRY_Regression_Results_AllModels.xlsx"
output_file_redundancy <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/EW/INDUSTRY_Redundancy_Test_EXCCOV.xlsx"
output_file_comparison <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/EW/INDUSTRY_Model_Comparison.xlsx"

cat("📊 ASSET PRICING REGRESSION ANALYSIS\n")
cat("══════════════════════════════════════════════════════════════\n\n")

# --- STEP 1: Load data ---
cat("📂 Loading data...\n")
df <- read_excel(input_file)
cat("  Columns found:", paste(names(df), collapse = ", "), "\n\n")
# --- STEP 2: Identify columns ---
mkt_col  <- grep("^Mkt.RF$|^MKT.RF$|^Mkt-RF$", names(df), value = TRUE)[1]
smb_col  <- grep("^SMB$", names(df), value = TRUE, ignore.case = TRUE)[1]
hml_col  <- grep("^HML$", names(df), value = TRUE, ignore.case = TRUE)[1]
rmw_col  <- grep("^RMW$", names(df), value = TRUE, ignore.case = TRUE)[1]
cma_col  <- grep("^CMA$", names(df), value = TRUE, ignore.case = TRUE)[1]
info_col <- grep("EXC_COV_Factor|OrthoAnalyst_Factor|EXC.COV|INFO|Coverage_Factor|COV_FACT",
                 names(df), value = TRUE, ignore.case = TRUE)[1]

# 🔄 CAMBIO: 49 industry portfolios
industry_names <- c("Agric", "Food", "Soda", "Beer", "Smoke", "Toys", "Fun",
                    "Books", "Hshld", "Clths", "Hlth", "MedEq", "Drugs", "Chems",
                    "Rubbr", "Txtls", "BldMt", "Cnstr", "Steel", "FabPr", "Mach",
                    "ElcEq", "Autos", "Aero", "Ships", "Guns", "Gold", "Mines",
                    "Coal", "Oil", "Util", "Telcm", "PerSv", "BusSv", "Hardw",
                    "Softw", "Chips", "LabEq", "Paper", "Boxes", "Trans", "Whlsl",
                    "Rtail", "Meals", "Banks", "Insur", "RlEst", "Fin", "Other")

# Match trimming whitespace in column names
portfolio_cols <- names(df)[trimws(names(df)) %in% industry_names]

# Fallback: partial match if exact fails
if (length(portfolio_cols) == 0) {
  portfolio_cols <- names(df)[sapply(names(df), function(x) 
    any(startsWith(trimws(x), industry_names)))]
}

cat("✓ Market factor:    ", mkt_col,  "\n")
cat("✓ SMB:              ", smb_col,  "\n")
cat("✓ HML:              ", hml_col,  "\n")
cat("✓ RMW:              ", rmw_col,  "\n")
cat("✓ CMA:              ", cma_col,  "\n")
cat("✓ INFO/COV factor:  ", info_col, "\n")
cat("✓ Portfolios found: ", length(portfolio_cols), "\n")
cat("  ", paste(portfolio_cols, collapse = ", "), "\n\n")

# --- STEP 3: Clean data ---
# 🔄 CAMBIO: reemplazar missing values de industry portfolios (-99.99 y -999)
df <- df %>%
  mutate(across(all_of(portfolio_cols), 
                ~ if_else(. %in% c(-99.99, -999) | . < -99, NA_real_, .)))

all_factor_cols <- c(mkt_col, smb_col, hml_col, rmw_col, cma_col, info_col)
all_factor_cols <- all_factor_cols[!is.na(all_factor_cols)]

df <- df %>%
  mutate(across(all_of(c(all_factor_cols, portfolio_cols)),
                ~ as.numeric(as.character(.))))

df_clean <- df %>%
  filter(!is.na(.data[[mkt_col]]) &
           !is.na(.data[[smb_col]]) &
           !is.na(.data[[hml_col]]))

cat("✓ Clean observations:", nrow(df_clean), "\n\n")
# =============================================================================
# HELPER FUNCTIONS
# =============================================================================

extract_decile <- function(port_name) {
  # Para industrias, usar el índice en el vector de nombres
  idx <- which(industry_names == trimws(port_name))
  if (length(idx) > 0) return(as.numeric(idx))
  # Fallback para otros formatos
  num <- as.numeric(str_extract(port_name, "[0-9]+$"))
  ifelse(is.na(num), 99, num)
}

run_model <- function(formula_str, data, port_name, model_name, coef_names) {
  reg_data <- data %>% filter(!is.na(Y))
  if (nrow(reg_data) < 24) return(NULL)
  tryCatch({
    model <- lm(as.formula(formula_str), data = reg_data)
    s     <- summary(model)
    coefs <- coef(s)
    result <- tibble(
      Portfolio   = port_name,
      Model       = model_name,
      Mean_Return = mean(reg_data$Y, na.rm = TRUE),
      N_obs       = nrow(reg_data),
      R2          = s$r.squared,
      Adj_R2      = s$adj.r.squared
    )
    for (cname in coef_names) {
      if (cname %in% rownames(coefs)) {
        result[[paste0("b_", cname)]] <- coefs[cname, 1]
        result[[paste0("t_", cname)]] <- coefs[cname, 3]
      } else {
        result[[paste0("b_", cname)]] <- NA_real_
        result[[paste0("t_", cname)]] <- NA_real_
      }
    }
    result
  }, error = function(e) {
    cat("    ❌ Error in", model_name, "for", port_name, ":", e$message, "\n")
    NULL
  })
}

build_model_sheets <- function(results_df) {
  results_df <- results_df %>%
    mutate(Decile = extract_decile(Portfolio)) %>%
    arrange(Decile)
  
  # Rename (Intercept) to Alpha
  names(results_df) <- str_replace_all(names(results_df),
                                       fixed("(Intercept)"), "Alpha")
  
  b_cols <- names(results_df)[str_detect(names(results_df), "^b_")]
  t_cols <- names(results_df)[str_detect(names(results_df), "^t_")]
  
  # Coefficients table
  coef_table <- results_df %>%
    select(Portfolio, Mean_Return, all_of(b_cols), R2, Adj_R2, N_obs)
  
  avg_row_coef <- coef_table %>%
    summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE))) %>%
    mutate(Portfolio = "AVERAGE")
  
  coef_final <- bind_rows(coef_table, avg_row_coef) %>%
    mutate(across(where(is.numeric), ~ round(.x, 5)))
  
  # t-stats table
  tstat_table <- results_df %>%
    select(Portfolio, all_of(t_cols), N_obs)
  
  avg_row_tstat <- tstat_table %>%
    summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE))) %>%
    mutate(Portfolio = "AVERAGE")
  
  tstat_final <- bind_rows(tstat_table, avg_row_tstat) %>%
    mutate(across(where(is.numeric), ~ round(.x, 3)))
  
  list(coefs = coef_final, tstats = tstat_final)
}

write_model_tab <- function(wb, tab_name, coef_df, tstat_df) {
  addWorksheet(wb, tab_name)
  writeData(wb, tab_name, "COEFFICIENTS", startRow = 1, startCol = 1)
  writeData(wb, tab_name, coef_df, startRow = 2, startCol = 1)
  tstat_start <- nrow(coef_df) + 5
  writeData(wb, tab_name, "t-STATISTICS", startRow = tstat_start, startCol = 1)
  writeData(wb, tab_name, tstat_df, startRow = tstat_start + 1, startCol = 1)
}

# =============================================================================
# STEP 4: RUN REGRESSIONS
# =============================================================================
cat("🔬 Running regressions for all portfolios...\n\n")

results_all <- list()

for (port in portfolio_cols) {
  cat("  →", port, "\n")
  
  base_data <- df_clean %>%
    mutate(
      Y    = .data[[port]],
      MKT  = .data[[mkt_col]],
      SMB  = .data[[smb_col]],
      HML  = .data[[hml_col]],
      RMW  = .data[[rmw_col]],
      CMA  = .data[[cma_col]],
      INFO = .data[[info_col]]
    )
  
  r <- run_model("Y ~ MKT", base_data, port, "CAPM",
                 c("(Intercept)", "MKT"))
  if (!is.null(r)) results_all[["CAPM"]] <- bind_rows(results_all[["CAPM"]], r)
  
  r <- run_model("Y ~ MKT + SMB + HML", base_data, port, "FF3",
                 c("(Intercept)", "MKT", "SMB", "HML"))
  if (!is.null(r)) results_all[["FF3"]] <- bind_rows(results_all[["FF3"]], r)
  
  r <- run_model("Y ~ MKT + SMB + HML + RMW + CMA", base_data, port, "FF5",
                 c("(Intercept)", "MKT", "SMB", "HML", "RMW", "CMA"))
  if (!is.null(r)) results_all[["FF5"]] <- bind_rows(results_all[["FF5"]], r)
  
  r <- run_model("Y ~ MKT + SMB + HML + RMW + CMA + INFO", base_data, port, "FF5_INFO",
                 c("(Intercept)", "MKT", "SMB", "HML", "RMW", "CMA", "INFO"))
  if (!is.null(r)) results_all[["FF5_INFO"]] <- bind_rows(results_all[["FF5_INFO"]], r)
}

cat("\n✓ All regressions complete\n\n")

# =============================================================================
# STEP 5: EXPORT FILE 1 — REGRESSION RESULTS BY MODEL
# =============================================================================
cat("💾 Exporting File 1: Regression results by model...\n")

sheets_capm     <- build_model_sheets(results_all$CAPM)
sheets_ff3      <- build_model_sheets(results_all$FF3)
sheets_ff5      <- build_model_sheets(results_all$FF5)
sheets_ff5_info <- build_model_sheets(results_all$FF5_INFO)

wb1 <- createWorkbook()
write_model_tab(wb1, "CAPM",     sheets_capm$coefs,     sheets_capm$tstats)
write_model_tab(wb1, "FF3",      sheets_ff3$coefs,      sheets_ff3$tstats)
write_model_tab(wb1, "FF5",      sheets_ff5$coefs,      sheets_ff5$tstats)
write_model_tab(wb1, "FF5_INFO", sheets_ff5_info$coefs, sheets_ff5_info$tstats)

saveWorkbook(wb1, output_file_models, overwrite = TRUE)
cat("  ✓ Saved:", basename(output_file_models), "\n\n")

# =============================================================================
# STEP 6: EXPORT FILE 2 — REDUNDANCY TEST
# =============================================================================
cat("🔬 Running redundancy tests on EXC-COV factor...\n")

redundancy_data <- df_clean %>%
  mutate(
    Y   = .data[[info_col]],
    MKT = .data[[mkt_col]],
    SMB = .data[[smb_col]],
    HML = .data[[hml_col]],
    RMW = .data[[rmw_col]],
    CMA = .data[[cma_col]]
  ) %>%
  filter(!is.na(Y))

run_redundancy <- function(formula_str, model_name, data) {
  model <- lm(as.formula(formula_str), data = data)
  s     <- summary(model)
  coefs <- coef(s)
  tibble(
    Coefficient = rownames(coefs),
    Estimate    = round(coefs[, 1], 5),
    Std_Error   = round(coefs[, 2], 5),
    t_stat      = round(coefs[, 3], 3),
    p_value     = round(coefs[, 4], 4),
    Model       = model_name,
    R2          = round(s$r.squared,     4),
    Adj_R2      = round(s$adj.r.squared, 4),
    N_obs       = nrow(data)
  )
}

add_summary_row <- function(df) {
  bind_rows(
    tibble(Coefficient = "--- Model Summary ---",
           Estimate = NA, Std_Error = NA, t_stat = NA, p_value = NA,
           Model = df$Model[1], R2 = df$R2[1],
           Adj_R2 = df$Adj_R2[1], N_obs = df$N_obs[1]),
    df
  )
}

redund_ff3 <- run_redundancy("Y ~ MKT + SMB + HML",
                             "EXC-COV ~ FF3", redundancy_data) %>%
  add_summary_row()

redund_ff5 <- run_redundancy("Y ~ MKT + SMB + HML + RMW + CMA",
                             "EXC-COV ~ FF5", redundancy_data) %>%
  add_summary_row()

wb2 <- createWorkbook()

addWorksheet(wb2, "EXC-COV vs FF3")
writeData(wb2, "EXC-COV vs FF3",
          "REDUNDANCY TEST: EXC-COV Factor ~ FF3 Factors", startRow = 1)
writeData(wb2, "EXC-COV vs FF3", redund_ff3, startRow = 3)

addWorksheet(wb2, "EXC-COV vs FF5")
writeData(wb2, "EXC-COV vs FF5",
          "REDUNDANCY TEST: EXC-COV Factor ~ FF5 Factors", startRow = 1)
writeData(wb2, "EXC-COV vs FF5", redund_ff5, startRow = 3)

saveWorkbook(wb2, output_file_redundancy, overwrite = TRUE)
cat("  ✓ Saved:", basename(output_file_redundancy), "\n\n")

# =============================================================================
# STEP 7: GRS TEST
# =============================================================================
cat("🔬 Running GRS tests...\n")

df_grs <- df_clean %>%
  mutate(
    MKT  = .data[[mkt_col]],
    SMB  = .data[[smb_col]],
    HML  = .data[[hml_col]],
    RMW  = .data[[rmw_col]],
    CMA  = .data[[cma_col]],
    INFO = .data[[info_col]]
  )

grs_test <- function(results_df, factor_cols_used, data) {
  
  ports <- results_df %>%
    mutate(Decile = extract_decile(Portfolio)) %>%
    arrange(Decile) %>%
    pull(Portfolio)
  
  N <- length(ports)
  K <- length(factor_cols_used)
  
  # Use only rows complete across ALL portfolios AND factors simultaneously
  complete_rows <- data %>%
    select(all_of(c(ports, factor_cols_used))) %>%
    complete.cases()
  
  data_complete <- data[complete_rows, ]
  T_obs <- nrow(data_complete)
  
  cat(sprintf("    T = %d, N = %d, K = %d, df2 = %d\n", 
              T_obs, N, K, T_obs - N - K))
  
  # Check sufficient degrees of freedom
  if ((T_obs - N - K) <= 0) {
    cat("    ⚠️  Insufficient degrees of freedom for GRS. Skipping.\n")
    return(tibble(
      GRS_stat = NA_real_, p_value = NA_real_,
      df1 = N, df2 = T_obs - N - K,
      Avg_Abs_Alpha = NA_real_, Avg_R2 = NA_real_, Avg_AdjR2 = NA_real_,
      N_portfolios = N, T_obs = T_obs, K_factors = K
    ))
  }
  
  resid_matrix <- matrix(NA, nrow = T_obs, ncol = N)
  alpha_vec    <- numeric(N)
  
  for (i in seq_along(ports)) {
    port <- ports[i]
    reg_data <- data_complete %>%
      mutate(Y = .data[[port]]) %>%
      select(Y, all_of(factor_cols_used))
    
    formula_str <- paste("Y ~", paste(factor_cols_used, collapse = " + "))
    model <- lm(as.formula(formula_str), data = reg_data)
    
    alpha_vec[i]      <- coef(model)[1]
    resid_matrix[, i] <- residuals(model)
  }
  
  # Check for any constant columns in residuals (perfect collinearity)
  col_sd <- apply(resid_matrix, 2, sd)
  if (any(col_sd < 1e-10)) {
    cat("    ⚠️  Near-zero variance in residuals for some portfolios.\n")
    cat("    Portfolios affected:", ports[col_sd < 1e-10], "\n")
  }
  
  # Residual covariance matrix with regularization to avoid singularity
  Sigma_raw <- cov(resid_matrix)
  
  # Ridge regularization: add small diagonal term proportional to mean variance
  lambda    <- 1e-6 * mean(diag(Sigma_raw))
  Sigma_reg <- Sigma_raw + diag(lambda, N)
  
  # Check condition number before inverting
  cond_num <- kappa(Sigma_reg, exact = FALSE)
  cat(sprintf("    Condition number of Sigma: %.2e\n", cond_num))
  
  if (cond_num > 1e12) {
    cat("    ⚠️  Sigma still highly ill-conditioned after regularization.\n")
    cat("    Consider removing highly correlated portfolios.\n")
  }
  
  Sigma_inv <- tryCatch(
    solve(Sigma_reg),
    error = function(e) {
      cat("    ❌ Could not invert Sigma:", e$message, "\n")
      return(NULL)
    }
  )
  
  if (is.null(Sigma_inv)) {
    return(tibble(
      GRS_stat = NA_real_, p_value = NA_real_,
      df1 = N, df2 = T_obs - N - K,
      Avg_Abs_Alpha = mean(abs(alpha_vec)),
      Avg_R2 = mean(results_df$R2, na.rm = TRUE),
      Avg_AdjR2 = mean(results_df$Adj_R2, na.rm = TRUE),
      N_portfolios = N, T_obs = T_obs, K_factors = K
    ))
  }
  
  # Factor moments
  factor_data <- data_complete %>%
    select(all_of(factor_cols_used))
  
  mu_f      <- colMeans(factor_data)
  Omega_f   <- cov(factor_data)
  Omega_inv <- solve(Omega_f)
  
  # GRS statistic
  alpha_quad <- as.numeric(t(alpha_vec) %*% Sigma_inv %*% alpha_vec)
  factor_adj <- as.numeric(1 + t(mu_f) %*% Omega_inv %*% mu_f)
  
  GRS_stat <- (T_obs / N) * ((T_obs - N - K) / (T_obs - K - 1)) *
    (alpha_quad / factor_adj)
  
  df1   <- N
  df2   <- T_obs - N - K
  p_val <- pf(GRS_stat, df1, df2, lower.tail = FALSE)
  
  tibble(
    GRS_stat      = round(GRS_stat,                          4),
    p_value       = round(p_val,                             4),
    df1           = df1,
    df2           = df2,
    Avg_Abs_Alpha = round(mean(abs(alpha_vec)),               5),
    Avg_R2        = round(mean(results_df$R2,    na.rm = TRUE), 4),
    Avg_AdjR2     = round(mean(results_df$Adj_R2, na.rm = TRUE), 4),
    N_portfolios  = N,
    T_obs         = T_obs,
    K_factors     = K
  )
}
grs_capm     <- grs_test(results_all$CAPM,     c("MKT"),                                    df_grs)
grs_ff3      <- grs_test(results_all$FF3,      c("MKT", "SMB", "HML"),                      df_grs)
grs_ff5      <- grs_test(results_all$FF5,      c("MKT", "SMB", "HML", "RMW", "CMA"),        df_grs)
grs_ff5_info <- grs_test(results_all$FF5_INFO, c("MKT", "SMB", "HML", "RMW", "CMA", "INFO"), df_grs)

grs_table <- bind_rows(
  grs_capm     %>% mutate(Model = "CAPM",      .before = 1),
  grs_ff3      %>% mutate(Model = "FF3",       .before = 1),
  grs_ff5      %>% mutate(Model = "FF5",       .before = 1),
  grs_ff5_info %>% mutate(Model = "FF5 + INFO", .before = 1)
)

cat("  ✓ GRS tests complete\n\n")
cat("  GRS Results:\n")
for (i in 1:nrow(grs_table)) {
  cat(sprintf("  %-12s  GRS = %.4f  p = %.4f  Avg|α| = %.5f  AvgR² = %.4f\n",
              grs_table$Model[i],
              grs_table$GRS_stat[i],
              grs_table$p_value[i],
              grs_table$Avg_Abs_Alpha[i],
              grs_table$Avg_R2[i]))
}
cat("\n")

# =============================================================================
# STEP 8: EXPORT FILE 3 — MODEL COMPARISON + GRS
# =============================================================================
cat("📊 Building model comparison tables...\n")

get_alpha_r2 <- function(results_df, suffix) {
  results_df %>%
    mutate(Decile = extract_decile(Portfolio)) %>%
    arrange(Decile) %>%
    select(
      Portfolio,
      !!paste0("Alpha_",  suffix) := `b_(Intercept)`,
      !!paste0("tAlpha_", suffix) := `t_(Intercept)`,
      !!paste0("R2_",     suffix) := R2,
      !!paste0("AdjR2_",  suffix) := Adj_R2
    )
}

comp <- get_alpha_r2(results_all$CAPM,     "CAPM") %>%
  left_join(get_alpha_r2(results_all$FF3,      "FF3"),     by = "Portfolio") %>%
  left_join(get_alpha_r2(results_all$FF5,      "FF5"),     by = "Portfolio") %>%
  left_join(get_alpha_r2(results_all$FF5_INFO, "FF5INFO"), by = "Portfolio") %>%
  mutate(
    dAbsAlpha_CAPM_FF3    = abs(Alpha_FF3)     - abs(Alpha_CAPM),
    dAbsAlpha_FF3_FF5     = abs(Alpha_FF5)     - abs(Alpha_FF3),
    dAbsAlpha_FF5_FF5INFO = abs(Alpha_FF5INFO) - abs(Alpha_FF5),
    dR2_CAPM_FF3          = R2_FF3     - R2_CAPM,
    dR2_FF3_FF5           = R2_FF5     - R2_FF3,
    dR2_FF5_FF5INFO       = R2_FF5INFO - R2_FF5,
    dAdjR2_CAPM_FF3       = AdjR2_FF3     - AdjR2_CAPM,
    dAdjR2_FF3_FF5        = AdjR2_FF5     - AdjR2_FF3,
    dAdjR2_FF5_FF5INFO    = AdjR2_FF5INFO - AdjR2_FF5
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 5)))

avg_comp <- comp %>%
  summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE))) %>%
  mutate(Portfolio = "AVERAGE")

comp_final <- bind_rows(comp, avg_comp)

alpha_table <- comp_final %>%
  select(Portfolio,
         Alpha_CAPM,    tAlpha_CAPM,
         Alpha_FF3,     tAlpha_FF3,
         Alpha_FF5,     tAlpha_FF5,
         Alpha_FF5INFO, tAlpha_FF5INFO)

r2_table <- comp_final %>%
  select(Portfolio,
         R2_CAPM,    AdjR2_CAPM,
         R2_FF3,     AdjR2_FF3,
         R2_FF5,     AdjR2_FF5,
         R2_FF5INFO, AdjR2_FF5INFO)

delta_table <- comp_final %>%
  select(Portfolio,
         dAbsAlpha_CAPM_FF3, dAbsAlpha_FF3_FF5, dAbsAlpha_FF5_FF5INFO,
         dR2_CAPM_FF3,       dR2_FF3_FF5,       dR2_FF5_FF5INFO,
         dAdjR2_CAPM_FF3,    dAdjR2_FF3_FF5,    dAdjR2_FF5_FF5INFO)

wb3 <- createWorkbook()

addWorksheet(wb3, "Alpha_Comparison")
writeData(wb3, "Alpha_Comparison",
          "ALPHA COMPARISON ACROSS MODELS (with t-statistics)", startRow = 1)
writeData(wb3, "Alpha_Comparison", alpha_table, startRow = 3)

addWorksheet(wb3, "R2_Comparison")
writeData(wb3, "R2_Comparison",
          "R² AND ADJUSTED R² ACROSS MODELS", startRow = 1)
writeData(wb3, "R2_Comparison", r2_table, startRow = 3)

addWorksheet(wb3, "Delta_Models")
writeData(wb3, "Delta_Models",
          "CHANGES ACROSS MODELS (negative alpha change = improvement | positive R² change = improvement)",
          startRow = 1)
writeData(wb3, "Delta_Models", delta_table, startRow = 3)

addWorksheet(wb3, "GRS_Test")
writeData(wb3, "GRS_Test",
          "GRS TEST (Gibbons, Ross, Shanken 1989) — H0: all alphas jointly = 0",
          startRow = 1)
writeData(wb3, "GRS_Test",
          "Interpretation: F(N, T-N-K) | p < 0.05 rejects H0 → model does not fully price the portfolios",
          startRow = 2)
writeData(wb3, "GRS_Test", grs_table, startRow = 4)

saveWorkbook(wb3, output_file_comparison, overwrite = TRUE)
cat("  ✓ Saved:", basename(output_file_comparison), "\n\n")

# =============================================================================
# STEP 9: CONSOLE SUMMARY
# =============================================================================
cat("══════════════════════════════════════════════════════════════\n")
cat("SUMMARY\n")
cat("══════════════════════════════════════════════════════════════\n\n")

for (m in list(
  list(name = "CAPM",     res = results_all$CAPM),
  list(name = "FF3",      res = results_all$FF3),
  list(name = "FF5",      res = results_all$FF5),
  list(name = "FF5+INFO", res = results_all$FF5_INFO)
)) {
  alphas <- m$res$`b_(Intercept)`
  tstats <- m$res$`t_(Intercept)`
  r2s    <- m$res$R2
  cat("📊", m$name, ":\n")
  cat("  Avg |Alpha|:         ", round(mean(abs(alphas), na.rm = TRUE), 5), "\n")
  cat("  Avg R²:              ", round(mean(r2s,         na.rm = TRUE), 4), "\n")
  cat("  Sig. alphas (|t|>2): ", sum(abs(tstats) > 2,   na.rm = TRUE),
      "of", length(tstats), "\n\n")
}

cat("📊 GRS TEST:\n")
for (i in 1:nrow(grs_table)) {
  sig <- ifelse(grs_table$p_value[i] < 0.01, "***",
                ifelse(grs_table$p_value[i] < 0.05, "**",
                       ifelse(grs_table$p_value[i] < 0.10, "*", "")))
  cat(sprintf("  %-12s  GRS = %.4f%s  p = %.4f  Avg|α| = %.5f  AvgR² = %.4f\n",
              grs_table$Model[i],
              grs_table$GRS_stat[i],
              sig,
              grs_table$p_value[i],
              grs_table$Avg_Abs_Alpha[i],
              grs_table$Avg_R2[i]))
}

cat("\n📊 REDUNDANCY TEST (EXC-COV factor):\n")
alpha_ff3_r <- redund_ff3 %>% filter(Coefficient == "(Intercept)")
alpha_ff5_r <- redund_ff5 %>% filter(Coefficient == "(Intercept)")
cat("  Alpha vs FF3:", round(alpha_ff3_r$Estimate, 5),
    " (t =", round(alpha_ff3_r$t_stat, 3), ")  R² =", redund_ff3$R2[1], "\n")
cat("  Alpha vs FF5:", round(alpha_ff5_r$Estimate, 5),
    " (t =", round(alpha_ff5_r$t_stat, 3), ")  R² =", redund_ff5$R2[1], "\n\n")

cat("📁 Files exported:\n")
cat("  1.", basename(output_file_models),     "\n")
cat("  2.", basename(output_file_redundancy), "\n")
cat("  3.", basename(output_file_comparison), "\n\n")
cat("✅ ANALYSIS COMPLETE\n")