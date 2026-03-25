library(tidyverse)
library(DBI)
library(RSQLite)
library(readr)
library(writexl)
library(lubridate)

# --- CONFIGURATION ---
db_path <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/fullpanel_database.sqlite"

SPLIT_YEAR <- 2010

output_path_returns_p1  <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/TRIPLEORTHO10_OrthoAnalyst_PRE2010.xlsx"
output_path_averages_p1 <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/TRIPLEORTHOOrthoAnalyst_Averages_PRE2010.xlsx"
output_path_fm_p1       <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/TRIPLEORTHOFM_Coefficients_PRE2010.xlsx"

output_path_returns_p2  <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/TRIPLEORTHO10_OrthoAnalyst_POST2010.xlsx"
output_path_averages_p2 <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/TRIPLEORTHOOrthoAnalyst_Averages_POST2010.xlsx"
output_path_fm_p2       <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/TRIPLEORTHOFM_Coefficients_POST2010.xlsx"
output_path_summary     <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/Summary_OrthoAnalyst_Deciles.xlsx"

SORT_START_YEAR    <- 1994
FIRST_RETURN_MONTH <- "1995-07-01"

cat("📊 ANÁLISIS CON ORTHOGONALIZACIÓN - DECILES\n")
cat("   Modelo: COV ~ alfa + Beta1*log(Size) + Beta2*log(BE/ME) + Beta3*Momentum\n")
cat("   Retornos: Equal-Weighted\n")
cat("   Año de corte:", SPLIT_YEAR, "\n\n")

# --- PASO 1: Cargar datos ---
con <- dbConnect(SQLite(), db_path)

analysts_annual <- dbReadTable(con, "analysts_long") %>%
  select(Identifier, Year, AnalystCount, ExchangeName)

mktcap_annual <- dbReadTable(con, "mktcap_long") %>%
  select(Identifier, Year, MarketCap)

beme_columns <- dbListFields(con, "beme_long")
cat("📋 Columnas en beme_long:", paste(beme_columns, collapse = ", "), "\n\n")

beme_annual <- dbReadTable(con, "beme_long")

if ("BEME" %in% names(beme_annual)) {
  beme_annual <- beme_annual %>% select(Identifier, Year, BEME)
} else if ("BM" %in% names(beme_annual)) {
  beme_annual <- beme_annual %>% select(Identifier, Year, BM) %>% rename(BEME = BM)
} else if ("BookToMarket" %in% names(beme_annual)) {
  beme_annual <- beme_annual %>% select(Identifier, Year, BookToMarket) %>% rename(BEME = BookToMarket)
} else if ("BE_ME" %in% names(beme_annual)) {
  beme_annual <- beme_annual %>% select(Identifier, Year, BE_ME) %>% rename(BEME = BE_ME)
} else {
  cat("❌ ERROR: No se encontró columna de BE/ME\n")
  dbDisconnect(con)
  stop("No se puede continuar sin datos de BE/ME")
}

excess_monthly <- dbReadTable(con, "excess_long") %>%
  select(Identifier, Date, ExcessReturn) %>%
  mutate(Date = as_date(Date))

dbDisconnect(con)
cat("✓ Datos cargados.\n\n")

# --- PASO 1B: Calcular Momentum anual (retorno acumulado año fiscal t-1) ---
cat("🔄 Calculando momentum anual...\n")

momentum_annual <- excess_monthly %>%
  mutate(
    FiscalYear = if_else(month(Date) >= 7, year(Date), year(Date) - 1)
  ) %>%
  group_by(Identifier, FiscalYear) %>%
  summarise(
    AnnualReturn = prod(1 + ExcessReturn, na.rm = TRUE) - 1,
    N_months     = n(),
    .groups = "drop"
  ) %>%
  filter(N_months >= 10) %>%
  rename(SortYear = FiscalYear) %>%
  mutate(SortYear = SortYear + 1) %>%
  select(Identifier, SortYear, Momentum = AnnualReturn)

cat("  ✓ Momentum calculado para", n_distinct(momentum_annual$Identifier),
    "firmas y", n_distinct(momentum_annual$SortYear), "años\n\n")

# --- FUNCIÓN PRINCIPAL ---
process_orthogonal_period <- function(period_name,
                                      sort_year_filter,
                                      return_date_filter,
                                      output_returns,
                                      output_averages,
                                      output_fm_coefs) {
  
  cat("═══════════════════════════════════════════════════════════════\n")
  cat("PROCESANDO:", period_name, "\n")
  cat("═══════════════════════════════════════════════════════════════\n\n")
  
  # --- PASO 2: Base de sorteo ---
  annual_sort_data <- mktcap_annual %>%
    inner_join(analysts_annual, by = c("Identifier", "Year")) %>%
    inner_join(beme_annual,     by = c("Identifier", "Year")) %>%
    filter(sort_year_filter(Year)) %>%
    rename(SortYear = Year) %>%
    inner_join(momentum_annual, by = c("Identifier", "SortYear")) %>%
    filter(!is.na(MarketCap) & !is.na(AnalystCount) &
             !is.na(BEME)      & !is.na(Momentum))
  
  if (nrow(annual_sort_data) == 0) {
    cat("⚠️ No hay datos. Saltando...\n\n")
    return(NULL)
  }
  
  cat("✓ Base de sorteo inicial:", nrow(annual_sort_data), "obs\n")
  cat("  Años:", min(annual_sort_data$SortYear), "-",
      max(annual_sort_data$SortYear), "\n\n")
  
  # --- PASO 2B: Winsorize BE/ME (1% - 99%) ---
  cat("🔧 Winsorizing BE/ME (1st y 99th percentiles)...\n")
  
  beme_p01 <- quantile(annual_sort_data$BEME, 0.01, na.rm = TRUE)
  beme_p99 <- quantile(annual_sort_data$BEME, 0.99, na.rm = TRUE)
  
  annual_sort_data <- annual_sort_data %>%
    mutate(
      BEME_original = BEME,
      BEME = case_when(
        BEME < beme_p01 ~ beme_p01,
        BEME > beme_p99 ~ beme_p99,
        TRUE ~ BEME
      )
    )
  
  n_wins <- sum(annual_sort_data$BEME != annual_sort_data$BEME_original, na.rm = TRUE)
  cat(sprintf("  ✓ Winsorized %d obs (%.2f%%) | Rango final: %.4f - %.4f\n\n",
              n_wins,
              n_wins / nrow(annual_sort_data) * 100,
              beme_p01, beme_p99))
  
  # --- PASO 3: Preparar variables de regresión ---
  # 🔄 CAMBIO: variable dependiente es COV (niveles), no log(1+COV)
  annual_sort_data <- annual_sort_data %>%
    filter(MarketCap > 0, AnalystCount >= 0, BEME > 0) %>%
    mutate(
      LogSize = log(MarketCap),
      LogBEME = log(BEME)
      # AnalystCount entra en niveles como variable dependiente
      # Momentum entra en niveles
    ) %>%
    filter(is.finite(LogSize) & is.finite(LogBEME) & is.finite(Momentum))
  
  cat("  ✓ Variables preparadas:", nrow(annual_sort_data), "obs válidas\n\n")
  
  # --- PASO 4: Fama-MacBeth — regresiones anuales ---
  cat("🔬 Ejecutando orthogonalización FM...\n")
  cat("   Modelo: COV ~ alfa + Beta1*log(Size) + Beta2*log(BE/ME) + Beta3*Momentum\n\n")
  
  fm_results <- annual_sort_data %>%
    group_by(SortYear) %>%
    filter(n() >= 10) %>%
    do({
      tryCatch({
        model <- lm(AnalystCount ~ LogSize + LogBEME + Momentum, data = .)
        data.frame(
          Intercept  = coef(model)[1],
          Beta_Size  = coef(model)[2],
          Beta_Value = coef(model)[3],
          Beta_Mom   = coef(model)[4],
          R_squared  = summary(model)$r.squared,
          N_obs      = nrow(.)
        )
      }, error = function(e) {
        data.frame(
          Intercept = NA_real_, Beta_Size = NA_real_,
          Beta_Value = NA_real_, Beta_Mom = NA_real_,
          R_squared = NA_real_, N_obs = nrow(.)
        )
      })
    }) %>%
    ungroup()
  
  cat("  ✓ Regresiones completadas\n")
  cat("  Beta promedio log(Size):   ", round(mean(fm_results$Beta_Size,  na.rm = TRUE), 4), "\n")
  cat("  Beta promedio log(BE/ME):  ", round(mean(fm_results$Beta_Value, na.rm = TRUE), 4), "\n")
  cat("  Beta promedio Momentum:    ", round(mean(fm_results$Beta_Mom,   na.rm = TRUE), 4), "\n")
  cat("  R² promedio:               ", round(mean(fm_results$R_squared,  na.rm = TRUE), 4), "\n\n")
  
  tryCatch({
    writexl::write_xlsx(fm_results, output_fm_coefs)
    cat("  ✓ Coeficientes FM guardados\n\n")
  }, error = function(e) cat("  ❌ ERROR FM:", e$message, "\n\n"))
  
  # --- PASO 5: Orthogonalizar — residuos ---
  cat("🔧 Calculando residuos (AnalystCount ortogonalizado)...\n")
  
  data_with_ortho <- annual_sort_data %>%
    group_by(SortYear) %>%
    filter(n() >= 10) %>%
    mutate(
      AnalystCount_Predicted = tryCatch({
        model <- lm(AnalystCount ~ LogSize + LogBEME + Momentum, data = cur_data())
        predict(model, nVWdata = cur_data())
      }, error = function(e) NA_real_),
      AnalystCount_Ortho = AnalystCount - AnalystCount_Predicted
    ) %>%
    ungroup() %>%
    filter(!is.na(AnalystCount_Ortho) & is.finite(AnalystCount_Ortho))
  
  cat("  ✓ Orthogonalización completa:", nrow(data_with_ortho), "obs\n")
  
  cor_size <- cor(data_with_ortho$AnalystCount_Ortho, data_with_ortho$LogSize,  use = "complete.obs")
  cor_val  <- cor(data_with_ortho$AnalystCount_Ortho, data_with_ortho$LogBEME,  use = "complete.obs")
  cor_mom  <- cor(data_with_ortho$AnalystCount_Ortho, data_with_ortho$Momentum, use = "complete.obs")
  
  cat(sprintf("  Corr(Ortho, log(Size)):   %.4f  %s\n", cor_size,
              ifelse(abs(cor_size) < 0.05, "✓ Excelente", ifelse(abs(cor_size) < 0.1, "✓ Bueno", "⚠️ Revisar"))))
  cat(sprintf("  Corr(Ortho, log(BE/ME)):  %.4f  %s\n", cor_val,
              ifelse(abs(cor_val)  < 0.05, "✓ Excelente", ifelse(abs(cor_val)  < 0.1, "✓ Bueno", "⚠️ Revisar"))))
  cat(sprintf("  Corr(Ortho, Momentum):    %.4f  %s\n\n", cor_mom,
              ifelse(abs(cor_mom)  < 0.05, "✓ Excelente", ifelse(abs(cor_mom)  < 0.1, "✓ Bueno", "⚠️ Revisar"))))
  
  # --- PASO 6: Breakpoints NYSE + asignación de deciles ---
  assign_decile <- function(x, d1, d2, d3, d4, d5, d6, d7, d8, d9) {
    case_when(
      x <= d1 ~ 1L, x <= d2 ~ 2L, x <= d3 ~ 3L,
      x <= d4 ~ 4L, x <= d5 ~ 5L, x <= d6 ~ 6L,
      x <= d7 ~ 7L, x <= d8 ~ 8L, x <= d9 ~ 9L,
      TRUE ~ 10L
    )
  }
  
  breakpoints_ortho_nyse <- data_with_ortho %>%
    filter(ExchangeName == "NYSE") %>%
    group_by(SortYear) %>%
    summarise(
      D1 = quantile(AnalystCount_Ortho, 0.1, na.rm = TRUE),
      D2 = quantile(AnalystCount_Ortho, 0.2, na.rm = TRUE),
      D3 = quantile(AnalystCount_Ortho, 0.3, na.rm = TRUE),
      D4 = quantile(AnalystCount_Ortho, 0.4, na.rm = TRUE),
      D5 = quantile(AnalystCount_Ortho, 0.5, na.rm = TRUE),
      D6 = quantile(AnalystCount_Ortho, 0.6, na.rm = TRUE),
      D7 = quantile(AnalystCount_Ortho, 0.7, na.rm = TRUE),
      D8 = quantile(AnalystCount_Ortho, 0.8, na.rm = TRUE),
      D9 = quantile(AnalystCount_Ortho, 0.9, na.rm = TRUE),
      .groups = "drop"
    )
  
  full_portfolio_data <- data_with_ortho %>%
    left_join(breakpoints_ortho_nyse, by = "SortYear") %>%
    rowwise() %>%
    mutate(
      OrthoAnalyst_Decile = assign_decile(
        AnalystCount_Ortho, D1, D2, D3, D4, D5, D6, D7, D8, D9
      )
    ) %>%
    ungroup() %>%
    mutate(Portfolio_Name = paste0("OrthoAnalyst_D", OrthoAnalyst_Decile)) %>%
    filter(!is.na(OrthoAnalyst_Decile))
  
  cat("✓ Acciones asignadas a 10 deciles\n\n")
  
  portfolio_averages <- full_portfolio_data %>%
    group_by(SortYear, Portfolio_Name, OrthoAnalyst_Decile) %>%
    summarise(
      Avg_MarketCap          = mean(MarketCap,          na.rm = TRUE),
      Avg_BEME               = mean(BEME,               na.rm = TRUE),
      Avg_AnalystCount       = mean(AnalystCount,       na.rm = TRUE),
      Avg_AnalystCount_Ortho = mean(AnalystCount_Ortho, na.rm = TRUE),
      Avg_Momentum           = mean(Momentum,           na.rm = TRUE),
      Num_Stocks             = n(),
      .groups = "drop"
    ) %>%
    arrange(SortYear, OrthoAnalyst_Decile)
  
  tryCatch({
    writexl::write_xlsx(portfolio_averages, output_averages)
    cat("  ✓ Promedios guardados\n\n")
  }, error = function(e) cat("  ❌ ERROR promedios:", e$message, "\n\n"))
  
  # --- PASO 7: Asignaciones fiscales ---
  portfolio_assignments_fiscal <- full_portfolio_data %>%
    select(Identifier, SortYear, Portfolio_Name, OrthoAnalyst_Decile, MarketCap) %>%  # 🔄 agregar MarketCap
    mutate(
      FiscalYear_Start = make_date(SortYear + 1, 7, 1),
      FiscalYear_End   = make_date(SortYear + 2, 6, 30)
    )
  
  # --- PASO 8: Retornos Value-Weighted ---
  excess_monthly_filtered <- excess_monthly %>%
    filter(return_date_filter(Date))
  
  cat("  Retornos desde:", as.character(min(excess_monthly_filtered$Date)),
      "hasta:", as.character(max(excess_monthly_filtered$Date)), "\n")
  
  portfolio_returns_long <- excess_monthly_filtered %>%
    inner_join(portfolio_assignments_fiscal, by = "Identifier",
               relationship = "many-to-many") %>%
    filter(Date >= FiscalYear_Start & Date <= FiscalYear_End) %>%
    group_by(Date, Portfolio_Name) %>%
    summarise(
      MonthlyReturn = weighted.mean(ExcessReturn, w = MarketCap, na.rm = TRUE),  # 🔄
      Num_Stocks    = n(),
      .groups = "drop"
    )
  
  portfolio_returns_wide <- portfolio_returns_long %>%
    select(Date, Portfolio_Name, MonthlyReturn) %>%
    pivot_wider(names_from = Portfolio_Name, values_from = MonthlyReturn) %>%
    arrange(Date)
  
  # --- PASO 9: Factor Long-Short (Top 3 - Bottom 3) ---
  factor_returns <- portfolio_returns_long %>%
    left_join(
      full_portfolio_data %>% select(Portfolio_Name, OrthoAnalyst_Decile) %>% distinct(),
      by = "Portfolio_Name"
    ) %>%
    mutate(
      FactorGroup = case_when(
        OrthoAnalyst_Decile <= 3 ~ "Short_Low_Coverage",
        OrthoAnalyst_Decile >= 8 ~ "Long_High_Coverage",
        TRUE                     ~ "Middle"
      )
    ) %>%
    filter(FactorGroup != "Middle") %>%
    group_by(Date, FactorGroup) %>%
    summarise(GroupReturn = mean(MonthlyReturn, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = FactorGroup, values_from = GroupReturn) %>%
    mutate(
      OrthoAnalyst_Factor = if_else(
        !is.na(Long_High_Coverage) & !is.na(Short_Low_Coverage),
        Long_High_Coverage - Short_Low_Coverage,
        NA_real_
      )
    ) %>%
    select(Date, OrthoAnalyst_Factor)
  
  portfolio_returns_final <- portfolio_returns_wide %>%
    left_join(factor_returns, by = "Date") %>%
    arrange(Date)
  
  cat("✓ Retornos Value-Weighted calculados:", nrow(portfolio_returns_final), "meses\n\n")
  # Comparación directa
factor_from_series <- mean(results_pre2010$returns$OrthoAnalyst_Factor, na.rm = TRUE)
factor_from_table  <- exc_cov_factor(avg_pre)

cat("Factor serie mensual:", round(factor_from_series * 100, 4), "%\n")
cat("Factor tabla resumen:", round(factor_from_table  * 100, 4), "%\n")
  tryCatch({
    writexl::write_xlsx(portfolio_returns_final, output_returns)
    cat("✅ Retornos exportados\n\n")
  }, error = function(e) cat("❌ ERROR retornos:", e$message, "\n\n"))
  
  return(list(
    returns        = portfolio_returns_final,
    fm_coefs       = fm_results,
    portfolio_data = full_portfolio_data
  ))
}

# --- PROCESAR PERÍODOS ---
results_pre2010 <- process_orthogonal_period(
  period_name        = "PERÍODO 1: PRE-2010",
  sort_year_filter   = function(year) year >= SORT_START_YEAR & year < (SPLIT_YEAR - 1),
  return_date_filter = function(date) date >= as_date(FIRST_RETURN_MONTH) &
    date < as_date(paste0(SPLIT_YEAR, "-07-01")),
  output_returns     = output_path_returns_p1,
  output_averages    = output_path_averages_p1,
  output_fm_coefs    = output_path_fm_p1
)

results_post2010 <- process_orthogonal_period(
  period_name        = "PERÍODO 2: POST-2010",
  sort_year_filter   = function(year) year >= (SPLIT_YEAR - 1),
  return_date_filter = function(date) date >= as_date(paste0(SPLIT_YEAR, "-07-01")),
  output_returns     = output_path_returns_p2,
  output_averages    = output_path_averages_p2,
  output_fm_coefs    = output_path_fm_p2
)

# --- RESUMEN COMPARATIVO ---
cat("═══════════════════════════════════════════════════════════════\n")
cat("RESUMEN COMPARATIVO\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

for (res in list(
  list(label = "PRE-2010",  obj = results_pre2010),
  list(label = "POST-2010", obj = results_post2010)
)) {
  if (!is.null(res$obj)) {
    cat("📊 PERÍODO", res$label, ":\n")
    cat("  Meses:", nrow(res$obj$returns), "\n")
    cat("  Período:", as.character(min(res$obj$returns$Date)), "a",
        as.character(max(res$obj$returns$Date)), "\n")
    cat("  Beta Size:     ", round(mean(res$obj$fm_coefs$Beta_Size,  na.rm = TRUE), 4), "\n")
    cat("  Beta BE/ME:    ", round(mean(res$obj$fm_coefs$Beta_Value, na.rm = TRUE), 4), "\n")
    cat("  Beta Momentum: ", round(mean(res$obj$fm_coefs$Beta_Mom,   na.rm = TRUE), 4), "\n")
    cat("  Factor (Top3-Bot3):",
        round(mean(res$obj$returns$OrthoAnalyst_Factor, na.rm = TRUE) * 100, 3), "%/mes\n\n")
  }
}

# --- TABLA RESUMEN ESTILO PAPER ---
cat("═══════════════════════════════════════════════════════════════\n")
cat("GENERANDO TABLA RESUMEN\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

col_labels  <- c("Low Exc. Cov.", "C2", "C3", "C4", "C5",
                 "C6", "C7", "C8", "C9", "High Exc. Cov.")
decile_cols <- paste0("OrthoAnalyst_D", 1:10)

get_avg_returns <- function(returns_df) {
  returns_df %>%
    select(all_of(decile_cols)) %>%
    summarise(across(everything(), ~ mean(.x, na.rm = TRUE)))
}

avg_pre  <- get_avg_returns(results_pre2010$returns)
avg_post <- get_avg_returns(results_post2010$returns)

returns_full <- bind_rows(results_pre2010$returns, results_post2010$returns)
avg_full     <- get_avg_returns(returns_full)

exc_cov_factor <- function(avg_row) {
  top <- (as.numeric(avg_row[paste0("OrthoAnalyst_D", 8)]) +
            as.numeric(avg_row[paste0("OrthoAnalyst_D", 9)]) +
            as.numeric(avg_row[paste0("OrthoAnalyst_D", 10)])) / 3
  bot <- (as.numeric(avg_row[paste0("OrthoAnalyst_D", 1)]) +
            as.numeric(avg_row[paste0("OrthoAnalyst_D", 2)]) +
            as.numeric(avg_row[paste0("OrthoAnalyst_D", 3)])) / 3
  top - bot
}

returns_section <- tibble(
  Metric = c(
    "Retorno promedio (1995-2010)",
    "Retorno promedio (2011-2025)",
    "Retorno promedio (1995-2025)"
  )
) %>%
  bind_cols(
    bind_rows(
      avg_pre  %>% select(all_of(decile_cols)),
      avg_post %>% select(all_of(decile_cols)),
      avg_full %>% select(all_of(decile_cols))
    )
  ) %>%
  mutate(`EXC-COV Factor` = c(
    exc_cov_factor(avg_pre),
    exc_cov_factor(avg_post),
    exc_cov_factor(avg_full)
  ))

names(returns_section)[2:11] <- col_labels

# --- Características promedio (toda la muestra) ---
portfolio_data_all <- bind_rows(
  results_pre2010$portfolio_data,
  results_post2010$portfolio_data
)

n_years_all <- n_distinct(portfolio_data_all$SortYear)

chars <- portfolio_data_all %>%
  group_by(OrthoAnalyst_Decile) %>%
  summarise(
    Avg_MarketCap    = mean(MarketCap,    na.rm = TRUE),
    Avg_AnalystCount = mean(AnalystCount, na.rm = TRUE),
    Avg_Num_Stocks   = n() / n_years_all,
    Avg_BEME         = mean(BEME,         na.rm = TRUE),
    Avg_Momentum     = mean(Momentum,     na.rm = TRUE),  # 🔄 agregado
    .groups = "drop"
  ) %>%
  arrange(OrthoAnalyst_Decile)

build_chars_row <- function(label, var_values, digits = 3) {
  row <- tibble(Metric = label)
  for (i in 1:10) row[[col_labels[i]]] <- round(var_values[i], digits)
  row[["EXC-COV Factor"]] <- NA_real_
  row
}

chars_section <- bind_rows(
  build_chars_row("Avg Market Cap (M)",  chars$Avg_MarketCap,    digits = 0),
  build_chars_row("Avg Analyst Count",   chars$Avg_AnalystCount, digits = 0),
  build_chars_row("Avg # of stocks",     chars$Avg_Num_Stocks,   digits = 0),
  build_chars_row("Avg BE/ME",           chars$Avg_BEME,         digits = 2),
  build_chars_row("Avg Momentum",        chars$Avg_Momentum,     digits = 3)
)

separator <- tibble(Metric = "", .rows = 1) %>%
  bind_cols(setNames(
    as_tibble(matrix(NA_real_, 1, 11)),
    c(col_labels, "EXC-COV Factor")
  ))

summary_table <- bind_rows(returns_section, separator, chars_section)

tryCatch({
  writexl::write_xlsx(summary_table, output_path_summary)
  cat("✓ Tabla resumen exportada:", basename(output_path_summary), "\n")
}, error = function(e) cat("❌ ERROR tabla resumen:", e$message, "\n"))

cat("\n✅ ANÁLISIS COMPLETO\n")
cat("   Modelo: COV ~ alfa + Beta1*log(Size) + Beta2*log(BE/ME) + Beta3*Momentum\n")
cat("   Retornos: Equal-Weighted\n")
cat("   Factor: Avg(D8,D9,D10) - Avg(D1,D2,D3)\n\n")