library(tidyverse)
library(DBI)
library(RSQLite)
library(readr)
library(writexl)
library(lubridate)

# --- CONFIGURATION ---
db_path <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/fullpanel_database.sqlite"

# 🚩 SPLIT YEAR
SPLIT_YEAR <- 2010

# 🚩 Output paths - PERIOD 1 (Pre-2010)
output_path_returns_p1 <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/10_Analyst_Deciles_PRE2010.xlsx"
output_path_averages_p1 <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/Analyst_Averages_PRE2010.xlsx"

# 🚩 Output paths - PERIOD 2 (Post-2010)
output_path_returns_p2 <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/10_Analyst_Deciles_POST2010.xlsx"
output_path_averages_p2 <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/Analyst_Averages_POST2010.xlsx"

# 🚩 Configuration
SORT_START_YEAR <- 1994
FIRST_RETURN_MONTH <- "1995-07-01"

cat("📊 ANÁLISIS UNIVARIADO - DECILES DE ANALYST COVERAGE\n")
cat("   Año de corte:", SPLIT_YEAR, "\n")
cat("   Período 1: Retornos hasta Jun-", SPLIT_YEAR, "\n")
cat("   Período 2: Retornos desde Jul-", SPLIT_YEAR, "\n")
cat("   Año fiscal: Julio-Junio\n\n")

# --- PASO 1: Cargar datos ---
con <- dbConnect(SQLite(), db_path)

analysts_annual <- dbReadTable(con, "analysts_long") %>%
  select(Identifier, Year, AnalystCount, ExchangeName)

mktcap_annual <- dbReadTable(con, "mktcap_long") %>%
  select(Identifier, Year, MarketCap)

excess_monthly <- dbReadTable(con, "excess_long") %>%
  select(Identifier, Date, ExcessReturn) %>% 
  mutate(Date = as_date(Date))

dbDisconnect(con)
cat("✓ Datos cargados.\n\n")

# --- FUNCIÓN PARA PROCESAR UN PERÍODO ---
process_period <- function(period_name, 
                           sort_year_filter, 
                           return_date_filter,
                           output_returns,
                           output_averages) {
  
  cat("═══════════════════════════════════════════════════════════════\n")
  cat("PROCESANDO:", period_name, "\n")
  cat("═══════════════════════════════════════════════════════════════\n\n")
  
  # --- PASO 2: Base de sorteo ---
  annual_sort_data <- mktcap_annual %>%
    inner_join(analysts_annual, by = c("Identifier", "Year")) %>%
    filter(sort_year_filter(Year)) %>%
    rename(SortYear = Year) %>%
    filter(!is.na(MarketCap) & !is.na(AnalystCount))
  
  cat("✓ Base de sorteo creada:", nrow(annual_sort_data), "obs\n")
  cat("  Años de sorteo:", min(annual_sort_data$SortYear), "-", 
      max(annual_sort_data$SortYear), "\n\n")
  
  # --- PASO 3: Calcular Breakpoints (NYSE) ---
  assign_decile <- function(x, d1, d2, d3, d4, d5, d6, d7, d8, d9) {
    case_when(
      x <= d1 ~ 1L,
      x <= d2 ~ 2L,
      x <= d3 ~ 3L,
      x <= d4 ~ 4L,
      x <= d5 ~ 5L,
      x <= d6 ~ 6L,
      x <= d7 ~ 7L,
      x <= d8 ~ 8L,
      x <= d9 ~ 9L,
      TRUE ~ 10L
    )
  }
  
  # Breakpoints de ANALYST COUNT (usando NYSE)
  breakpoints_nyse <- annual_sort_data %>%
    filter(ExchangeName == "NYSE") %>%
    group_by(SortYear) %>%
    summarise(
      D1 = quantile(AnalystCount, 0.1, na.rm = TRUE),
      D2 = quantile(AnalystCount, 0.2, na.rm = TRUE),
      D3 = quantile(AnalystCount, 0.3, na.rm = TRUE),
      D4 = quantile(AnalystCount, 0.4, na.rm = TRUE),
      D5 = quantile(AnalystCount, 0.5, na.rm = TRUE),
      D6 = quantile(AnalystCount, 0.6, na.rm = TRUE),
      D7 = quantile(AnalystCount, 0.7, na.rm = TRUE),
      D8 = quantile(AnalystCount, 0.8, na.rm = TRUE),
      D9 = quantile(AnalystCount, 0.9, na.rm = TRUE),
      .groups = "drop"
    )
  
  cat("✓ Breakpoints calculados\n")
  
  # --- PASO 4: Asignar portfolios ---
  full_portfolio_data <- annual_sort_data %>%
    left_join(breakpoints_nyse, by = "SortYear") %>%
    rowwise() %>%
    mutate(
      Analyst_Decile = assign_decile(
        AnalystCount, D1, D2, D3, D4, D5, D6, D7, D8, D9
      )
    ) %>%
    ungroup() %>%
    mutate(
      Portfolio_Name = paste0("Analyst_D", Analyst_Decile)
    ) %>%
    filter(!is.na(Analyst_Decile))
  
  cat("✓ Acciones asignadas a 10 deciles\n")
  
  # Promedios de portfolio
  portfolio_averages <- full_portfolio_data %>%
    group_by(SortYear, Portfolio_Name, Analyst_Decile) %>%
    summarise(
      Avg_MarketCap = mean(MarketCap, na.rm = TRUE),
      Avg_AnalystCount = mean(AnalystCount, na.rm = TRUE),
      Num_Stocks = n(),
      .groups = "drop"
    ) %>%
    arrange(SortYear, Analyst_Decile)
  
  tryCatch({
    writexl::write_xlsx(portfolio_averages, output_averages)
    cat("  ✓ Promedios guardados\n")
  }, error = function(e) {
    cat("  ❌ ERROR AL GUARDAR PROMEDIOS:", e$message, "\n")
  })
  
  # --- PASO 5: Asignaciones fiscales ---
  portfolio_assignments_fiscal <- full_portfolio_data %>%
    # 🔄 CAMBIO: agregar MarketCap para usar como peso
    select(Identifier, SortYear, Portfolio_Name, Analyst_Decile, MarketCap) %>%
    mutate(
      FiscalYear_Start = make_date(SortYear + 1, 7, 1),
      FiscalYear_End   = make_date(SortYear + 2, 6, 30)
    )
  
  cat("✓ Asignaciones fiscales creadas\n")
  
  # --- PASO 6: Calcular retornos ---
  excess_monthly_filtered <- excess_monthly %>%        # ← línea que faltaba
    filter(return_date_filter(Date))
  
  cat("  Retornos desde:", as.character(min(excess_monthly_filtered$Date)), 
      "hasta:", as.character(max(excess_monthly_filtered$Date)), "\n")
  
  portfolio_returns_long <- excess_monthly_filtered %>%
    inner_join(
      portfolio_assignments_fiscal,
      by       = "Identifier",
      relationship = "many-to-many"
    ) %>%
    filter(Date >= FiscalYear_Start & Date <= FiscalYear_End) %>%
    group_by(Date, Portfolio_Name) %>%
    summarise(
      MonthlyReturn = weighted.mean(ExcessReturn, w = MarketCap, na.rm = TRUE),
      Num_Stocks    = n(),
      .groups = "drop"
    )
  
  # Pivot to wide format (10 deciles)
  portfolio_returns_wide <- portfolio_returns_long %>%
    select(Date, Portfolio_Name, MonthlyReturn) %>%
    pivot_wider(
      names_from = Portfolio_Name,
      values_from = MonthlyReturn
    ) %>%
    arrange(Date)
  
  # --- PASO 7: Calcular factores Long-Short ---
  cat("  Calculando factores Long-Short...\n")
  
  # Necesitamos el Analyst_Decile para cada portfolio
  portfolio_decile_map <- full_portfolio_data %>%
    select(Portfolio_Name, Analyst_Decile) %>%
    distinct()
  
  factor_returns <- portfolio_returns_long %>%
    left_join(portfolio_decile_map, by = "Portfolio_Name") %>%
    group_by(Date, Analyst_Decile) %>%
    summarise(DecileReturn = mean(MonthlyReturn, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(
      names_from = Analyst_Decile,
      values_from = DecileReturn,
      names_prefix = "D"
    ) %>%
    mutate(
      # Factor 1: Top 1 decile - Bottom 1 decile (D10 - D1)
      Factor_D10_D1 = D10 - D1,
      
      # Factor 2: Top 2 deciles - Bottom 2 deciles (Avg(D9,D10) - Avg(D1,D2))
      Factor_Top2_Bot2 = ((D9 + D10) / 2) - ((D1 + D2) / 2),
      
      # Factor 3: Top 3 deciles - Bottom 3 deciles (Avg(D8,D9,D10) - Avg(D1,D2,D3))
      Factor_Top3_Bot3 = ((D8 + D9 + D10) / 3) - ((D1 + D2 + D3) / 3)
    ) %>%
    select(Date, Factor_D10_D1, Factor_Top2_Bot2, Factor_Top3_Bot3)
  
  # Combinar deciles y factores
  portfolio_returns_final <- portfolio_returns_wide %>%
    left_join(factor_returns, by = "Date") %>%
    arrange(Date)
  
  cat("✓ Retornos calculados:", nrow(portfolio_returns_final), "meses\n")
  cat("  - 10 deciles individuales\n")
  cat("  - Factor D10-D1 (top 1 - bottom 1)\n")
  cat("  - Factor Top2-Bot2 (top 2 - bottom 2)\n")
  cat("  - Factor Top3-Bot3 (top 3 - bottom 3)\n")
  
  # --- PASO 8: Exportar ---
  tryCatch({
    writexl::write_xlsx(portfolio_returns_final, output_returns)
    cat("✓ Retornos exportados exitosamente\n")
  }, error = function(e) {
    cat("❌ ERROR AL GUARDAR RETORNOS:", e$message, "\n")
  })
  
  cat("\n")
  
  return(portfolio_returns_final)
}

# --- PROCESAR PERÍODO 1: PRE-2010 ---
returns_pre2010 <- process_period(
  period_name = "PERÍODO 1: PRE-2010",
  sort_year_filter = function(year) year >= SORT_START_YEAR & year < (SPLIT_YEAR - 1),
  return_date_filter = function(date) date >= as_date(FIRST_RETURN_MONTH) & 
    date < as_date(paste0(SPLIT_YEAR, "-07-01")),
  output_returns = output_path_returns_p1,
  output_averages = output_path_averages_p1
)

# --- PROCESAR PERÍODO 2: POST-2010 ---
returns_post2010 <- process_period(
  period_name = "PERÍODO 2: POST-2010",
  sort_year_filter = function(year) year >= (SPLIT_YEAR - 1),
  return_date_filter = function(date) date >= as_date(paste0(SPLIT_YEAR, "-07-01")),
  output_returns = output_path_returns_p2,
  output_averages = output_path_averages_p2
)

# --- RESUMEN COMPARATIVO ---
cat("═══════════════════════════════════════════════════════════════\n")
cat("RESUMEN COMPARATIVO\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

cat("📊 PERÍODO 1 (PRE-2010):\n")
cat("  Meses de retorno:", nrow(returns_pre2010), "\n")
cat("  Período:", as.character(min(returns_pre2010$Date)), "a", 
    as.character(max(returns_pre2010$Date)), "\n")
cat("  Factor D10-D1 promedio:", 
    round(mean(returns_pre2010$Factor_D10_D1, na.rm = TRUE) * 100, 3), "%/mes\n")
cat("  Factor Top2-Bot2 promedio:", 
    round(mean(returns_pre2010$Factor_Top2_Bot2, na.rm = TRUE) * 100, 3), "%/mes\n")
cat("  Factor Top3-Bot3 promedio:", 
    round(mean(returns_pre2010$Factor_Top3_Bot3, na.rm = TRUE) * 100, 3), "%/mes\n\n")

cat("📊 PERÍODO 2 (POST-2010):\n")
cat("  Meses de retorno:", nrow(returns_post2010), "\n")
cat("  Período:", as.character(min(returns_post2010$Date)), "a", 
    as.character(max(returns_post2010$Date)), "\n")
cat("  Factor D10-D1 promedio:", 
    round(mean(returns_post2010$Factor_D10_D1, na.rm = TRUE) * 100, 3), "%/mes\n")
cat("  Factor Top2-Bot2 promedio:", 
    round(mean(returns_post2010$Factor_Top2_Bot2, na.rm = TRUE) * 100, 3), "%/mes\n")
cat("  Factor Top3-Bot3 promedio:", 
    round(mean(returns_post2010$Factor_Top3_Bot3, na.rm = TRUE) * 100, 3), "%/mes\n\n")

cat("✅ ANÁLISIS COMPLETO\n")
cat("   Método: Univariate sorts (10 deciles de Analyst Coverage)\n")
cat("   Factores calculados:\n")
cat("     - D10-D1: Top decile - Bottom decile\n")
cat("     - Top2-Bot2: Average(D9,D10) - Average(D1,D2)\n")
cat("     - Top3-Bot3: Average(D8,D9,D10) - Average(D1,D2,D3)\n\n")

cat("📁 Archivos exportados:\n")
cat("  Pre-2010:\n")
cat("    -", basename(output_path_returns_p1), "\n")
cat("    -", basename(output_path_averages_p1), "\n")
cat("  Post-2010:\n")
cat("    -", basename(output_path_returns_p2), "\n")
cat("    -", basename(output_path_averages_p2), "\n")

# --- TABLA RESUMEN FINAL (estilo paper) ---
cat("═══════════════════════════════════════════════════════════════\n")
cat("GENERANDO TABLA RESUMEN CONSOLIDADA\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

output_path_summary <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/Summary_Analyst_Deciles.xlsx"

# Helper: retorno promedio mensual por decil para un dataframe de retornos
get_avg_returns <- function(returns_df) {
  returns_df %>%
    select(starts_with("Analyst_D")) %>%
    summarise(across(everything(), ~ mean(.x, na.rm = TRUE))) 
}

# --- FILA 1: Retornos promedio por período ---
avg_pre  <- get_avg_returns(returns_pre2010)
avg_post <- get_avg_returns(returns_post2010)

# Retorno full period: combinar ambos dataframes y promediar
returns_full <- bind_rows(returns_pre2010, returns_post2010)
avg_full <- get_avg_returns(returns_full)

# Estandarizar nombres de columnas (Analyst_D1 ... Analyst_D10)
decile_cols <- paste0("Analyst_D", 1:10)
col_labels  <- c("Low Coverage", "C2", "C3", "C4", "C5", 
                 "C6", "C7", "C8", "C9", "High Coverage")

# COV Factor = Avg(D8, D9, D10) - Avg(D1, D2, D3)
cov_factor_pre  <- (as.numeric(avg_pre["Analyst_D8"])  + as.numeric(avg_pre["Analyst_D9"])  + as.numeric(avg_pre["Analyst_D10"]))  / 3 -
  (as.numeric(avg_pre["Analyst_D1"])  + as.numeric(avg_pre["Analyst_D2"])  + as.numeric(avg_pre["Analyst_D3"]))  / 3

cov_factor_post <- (as.numeric(avg_post["Analyst_D8"]) + as.numeric(avg_post["Analyst_D9"]) + as.numeric(avg_post["Analyst_D10"])) / 3 -
  (as.numeric(avg_post["Analyst_D1"]) + as.numeric(avg_post["Analyst_D2"]) + as.numeric(avg_post["Analyst_D3"])) / 3

cov_factor_full <- (as.numeric(avg_full["Analyst_D8"]) + as.numeric(avg_full["Analyst_D9"]) + as.numeric(avg_full["Analyst_D10"])) / 3 -
  (as.numeric(avg_full["Analyst_D1"]) + as.numeric(avg_full["Analyst_D2"]) + as.numeric(avg_full["Analyst_D3"])) / 3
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
  mutate(`COV Factor` = c(cov_factor_pre, cov_factor_post, cov_factor_full))

# Renombrar columnas de deciles a etiquetas legibles
names(returns_section)[2:11] <- col_labels

# --- FILA 2: Avg Market Cap, Analyst Count, # Stocks ---
# Usar full_portfolio_data de ambos períodos
# Necesitamos reconstruirlo — lo más limpio es repetir el join dentro de cada período
# Usamos annual_sort_data completo (sin filtro de período) para las características

annual_sort_data_full <- mktcap_annual %>%
  inner_join(analysts_annual, by = c("Identifier", "Year")) %>%
  filter(!is.na(MarketCap) & !is.na(AnalystCount))

# Breakpoints NYSE sobre toda la muestra
breakpoints_nyse_full <- annual_sort_data_full %>%
  filter(ExchangeName == "NYSE") %>%
  group_by(Year) %>%
  summarise(
    D1 = quantile(AnalystCount, 0.1, na.rm = TRUE),
    D2 = quantile(AnalystCount, 0.2, na.rm = TRUE),
    D3 = quantile(AnalystCount, 0.3, na.rm = TRUE),
    D4 = quantile(AnalystCount, 0.4, na.rm = TRUE),
    D5 = quantile(AnalystCount, 0.5, na.rm = TRUE),
    D6 = quantile(AnalystCount, 0.6, na.rm = TRUE),
    D7 = quantile(AnalystCount, 0.7, na.rm = TRUE),
    D8 = quantile(AnalystCount, 0.8, na.rm = TRUE),
    D9 = quantile(AnalystCount, 0.9, na.rm = TRUE),
    .groups = "drop"
  )

assign_decile <- function(x, d1, d2, d3, d4, d5, d6, d7, d8, d9) {
  case_when(
    x <= d1 ~ 1L, x <= d2 ~ 2L, x <= d3 ~ 3L,
    x <= d4 ~ 4L, x <= d5 ~ 5L, x <= d6 ~ 6L,
    x <= d7 ~ 7L, x <= d8 ~ 8L, x <= d9 ~ 9L,
    TRUE ~ 10L
  )
}

full_portfolio_data_all <- annual_sort_data_full %>%
  left_join(breakpoints_nyse_full, by = "Year") %>%
  rowwise() %>%
  mutate(
    Analyst_Decile = assign_decile(AnalystCount, D1, D2, D3, D4, D5, D6, D7, D8, D9)
  ) %>%
  ungroup() %>%
  filter(!is.na(Analyst_Decile))

characteristics_section <- full_portfolio_data_all %>%
  group_by(Analyst_Decile) %>%
  summarise(
    Avg_MarketCap    = mean(MarketCap, na.rm = TRUE),
    Avg_AnalystCount = mean(AnalystCount, na.rm = TRUE),
    Avg_Num_Stocks   = n() / n_distinct(full_portfolio_data_all$Year),
    .groups = "drop"
  ) %>%
  arrange(Analyst_Decile)

# Pivot a formato wide (una fila por métrica)
chars_wide <- tibble(
  Metric = c("Avg Market Cap (M)", "Avg Analyst Count", "Avg # of stocks")
) %>%
  bind_cols(
    tibble(
      `Low Coverage` = c(
        round(characteristics_section$Avg_MarketCap[1]),
        round(characteristics_section$Avg_AnalystCount[1], 0),
        round(characteristics_section$Avg_Num_Stocks[1], 0)
      ),
      C2  = c(round(characteristics_section$Avg_MarketCap[2]),  round(characteristics_section$Avg_AnalystCount[2], 0),  round(characteristics_section$Avg_Num_Stocks[2], 0)),
      C3  = c(round(characteristics_section$Avg_MarketCap[3]),  round(characteristics_section$Avg_AnalystCount[3], 0),  round(characteristics_section$Avg_Num_Stocks[3], 0)),
      C4  = c(round(characteristics_section$Avg_MarketCap[4]),  round(characteristics_section$Avg_AnalystCount[4], 0),  round(characteristics_section$Avg_Num_Stocks[4], 0)),
      C5  = c(round(characteristics_section$Avg_MarketCap[5]),  round(characteristics_section$Avg_AnalystCount[5], 0),  round(characteristics_section$Avg_Num_Stocks[5], 0)),
      C6  = c(round(characteristics_section$Avg_MarketCap[6]),  round(characteristics_section$Avg_AnalystCount[6], 0),  round(characteristics_section$Avg_Num_Stocks[6], 0)),
      C7  = c(round(characteristics_section$Avg_MarketCap[7]),  round(characteristics_section$Avg_AnalystCount[7], 0),  round(characteristics_section$Avg_Num_Stocks[7], 0)),
      C8  = c(round(characteristics_section$Avg_MarketCap[8]),  round(characteristics_section$Avg_AnalystCount[8], 0),  round(characteristics_section$Avg_Num_Stocks[8], 0)),
      C9  = c(round(characteristics_section$Avg_MarketCap[9]),  round(characteristics_section$Avg_AnalystCount[9], 0),  round(characteristics_section$Avg_Num_Stocks[9], 0)),
      `High Coverage` = c(round(characteristics_section$Avg_MarketCap[10]), round(characteristics_section$Avg_AnalystCount[10], 0), round(characteristics_section$Avg_Num_Stocks[10], 0))
    )
  ) %>%
  mutate(`COV Factor` = NA_real_)

# --- COMBINAR Y EXPORTAR ---
separator <- tibble(
  Metric = "",
  `Low Coverage` = NA_real_, C2 = NA_real_, C3 = NA_real_, C4 = NA_real_,
  C5 = NA_real_, C6 = NA_real_, C7 = NA_real_, C8 = NA_real_, C9 = NA_real_,
  `High Coverage` = NA_real_, `COV Factor` = NA_real_
)

summary_table <- bind_rows(returns_section, separator, chars_wide)

tryCatch({
  writexl::write_xlsx(summary_table, output_path_summary)
  cat("✓ Tabla resumen exportada:", basename(output_path_summary), "\n")
}, error = function(e) {
  cat("❌ ERROR AL GUARDAR TABLA RESUMEN:", e$message, "\n")
})