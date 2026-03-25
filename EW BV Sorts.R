
library(tidyverse)
library(DBI)
library(RSQLite)
library(readr)
library(writexl)
library(lubridate)

# --- CONFIGURATION ---
db_path <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/EW/fullpanel_database.sqlite"

# 🚩 Define paths for the 3 separate output files
output_path_returns <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/EW/25_Size_Analyst_Portfolios.xlsx"
output_path_breakpoints <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/EW/AnnualBreakpoints.xlsx"
output_path_averages <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/EWAverageCharacteristics.xlsx"

# 🚩 NUEVO: Configuración para año fiscal
SORT_START_YEAR <- 1994  # Usamos data de 1994 para sortear
FIRST_RETURN_MONTH <- "1995-07-01"  # Primer mes de retornos (Julio 1995)

cat("📊 Iniciando el análisis de 25 Portafolios (Size x Analyst Count)\n")
cat("   Año fiscal: Julio-Junio\n")
cat("   Primer sorteo: datos de", SORT_START_YEAR, "\n")
cat("   Primeros retornos: desde", FIRST_RETURN_MONTH, "\n\n")

# --- PASO 1: Cargar datos de la base de datos ---
con <- dbConnect(SQLite(), db_path)

analysts_annual <- dbReadTable(con, "analysts_long") %>%
  select(Identifier, Year, AnalystCount, ExchangeName) 

mktcap_annual <- dbReadTable(con, "mktcap_long") %>%
  select(Identifier, Year, MarketCap)

excess_monthly <- dbReadTable(con, "excess_long") %>%
  select(Identifier, Date, ExcessReturn) %>% 
  mutate(Date = as_date(Date))

beme_annual <- dbReadTable(con, "beme_long")

if ("BEME" %in% names(beme_annual)) {
  beme_annual <- beme_annual %>% select(Identifier, Year, BEME)
} else if ("BM" %in% names(beme_annual)) {
  beme_annual <- beme_annual %>% select(Identifier, Year, BM) %>% rename(BEME = BM)
} else if ("BookToMarket" %in% names(beme_annual)) {
  beme_annual <- beme_annual %>% select(Identifier, Year, BookToMarket) %>% rename(BEME = BookToMarket)
} else if ("BE_ME" %in% names(beme_annual)) {
  beme_annual <- beme_annual %>% select(Identifier, Year, BE_ME) %>% rename(BEME = BE_ME)
}

dbDisconnect(con)
cat("✓ Datos anuales y mensuales cargados.\n")

# --- PASO 2: Crear la base de datos de Sorteo Anual ---
annual_sort_data <- mktcap_annual %>%
  inner_join(analysts_annual, by = c("Identifier", "Year")) %>%
  filter(Year >= SORT_START_YEAR) %>%
  rename(SortYear = Year) %>%
  filter(!is.na(MarketCap) & !is.na(AnalystCount))

cat("✓ Base de datos anual de sorteo creada (", nrow(annual_sort_data), " obs).\n")
cat("  Rango de años de sorteo:", min(annual_sort_data$SortYear), "-", 
    max(annual_sort_data$SortYear), "\n\n")

# --- PASO 3: Calcular Breakpoints (Quintiles) - NYSE only ---

assign_quintile <- function(x, q1, q2, q3, q4) {
  case_when(
    x <= q1 ~ 1L,
    x <= q2 ~ 2L,
    x <= q3 ~ 3L,
    x <= q4 ~ 4L,
    TRUE    ~ 5L
  )
}

# 1. Breakpoints de TAMAÑO (Size)
breakpoints_nyse_size <- annual_sort_data %>%
  filter(ExchangeName == "NYSE") %>%
  group_by(SortYear) %>%
  summarise(
    Size_Q1 = quantile(MarketCap, 0.2, na.rm = TRUE),
    Size_Q2 = quantile(MarketCap, 0.4, na.rm = TRUE),
    Size_Q3 = quantile(MarketCap, 0.6, na.rm = TRUE),
    Size_Q4 = quantile(MarketCap, 0.8, na.rm = TRUE),
    .groups = "drop"
  )

# 2. Asignar quintil de TAMAÑO
data_with_size_quintile <- annual_sort_data %>%
  left_join(breakpoints_nyse_size, by = "SortYear") %>%
  mutate(
    Size_Quintile = assign_quintile(MarketCap, Size_Q1, Size_Q2, Size_Q3, Size_Q4)
  ) %>%
  filter(!is.na(Size_Quintile)) 

# 3. Breakpoints de ANALYST COUNT (Dependiente)
analyst_breakpoints_nyse <- data_with_size_quintile %>%
  filter(ExchangeName == "NYSE") %>%
  group_by(SortYear, Size_Quintile) %>%
  summarise(
    Analyst_Q1 = quantile(AnalystCount, 0.2, na.rm = TRUE),
    Analyst_Q2 = quantile(AnalystCount, 0.4, na.rm = TRUE),
    Analyst_Q3 = quantile(AnalystCount, 0.6, na.rm = TRUE),
    Analyst_Q4 = quantile(AnalystCount, 0.8, na.rm = TRUE),
    .groups = "drop"
  )

cat("✓ Breakpoints de TAMAÑO (NYSE) y ANALYST COUNT (NYSE por Size) calculados.\n")

# --- PASO 3.B: Exportar Breakpoints ---
cat("💾 Exportando breakpoints anuales...\n")

all_breakpoints <- full_join(
  breakpoints_nyse_size, 
  analyst_breakpoints_nyse, 
  by = "SortYear"
) %>%
  arrange(SortYear, Size_Quintile) 

tryCatch({
  writexl::write_xlsx(all_breakpoints, output_path_breakpoints)
  cat("  ✓ Breakpoints guardados en:", output_path_breakpoints, "\n")
}, error = function(e) {
  cat("  ❌ ERROR AL GUARDAR BREAKPOINTS:", e$message, "\n")
})

# --- PASO 4: Asignar a los 25 portafolios ---

full_portfolio_data <- data_with_size_quintile %>%
  inner_join(analyst_breakpoints_nyse, by = c("SortYear", "Size_Quintile")) %>%
  rowwise() %>% 
  mutate(
    Analyst_Quintile = assign_quintile(
      AnalystCount, Analyst_Q1, Analyst_Q2, Analyst_Q3, Analyst_Q4
    )
  ) %>%
  ungroup() %>%
  mutate(
    Portfolio_Name = paste0("Analyst", Analyst_Quintile, "Size", Size_Quintile)
  ) %>%
  filter(!is.na(Portfolio_Name))

cat("✓ Acciones asignadas a los 25 portafolios (Analyst x Size).\n")

# --- PASO 4.B: Calcular y Exportar Promedios de Portafolio ---
cat("🔄 Calculando promedios por portafolio (Size y Analyst Count)...\n")

portfolio_averages <- full_portfolio_data %>%
  group_by(SortYear, Portfolio_Name) %>%
  summarise(
    Avg_MarketCap = mean(MarketCap, na.rm = TRUE),
    Avg_AnalystCount = mean(AnalystCount, na.rm = TRUE),
    Num_Stocks = n(),
    .groups = "drop"
  ) %>%
  arrange(SortYear, Portfolio_Name)

tryCatch({
  writexl::write_xlsx(portfolio_averages, output_path_averages)
  cat("  ✓ Promedios de portafolio guardados en:", output_path_averages, "\n\n")
}, error = function(e) {
  cat("  ❌ ERROR AL GUARDAR PROMEDIOS:", e$message, "\n\n")
})

# --- PASO 5: 🚩 NUEVO - Crear asignaciones por AÑO FISCAL (Julio-Junio) ---
cat("🔄 Creando asignaciones por año fiscal (Julio-Junio)...\n")

# Para cada SortYear, las asignaciones aplican desde Julio SortYear+1 hasta Junio SortYear+2
# Por ejemplo: datos de 1994 → retornos desde Julio 1995 hasta Junio 1996

portfolio_assignments_fiscal <- full_portfolio_data %>%
  select(Identifier, SortYear, Portfolio_Name) %>%
  # Generar el rango de fechas para cada año fiscal
  # Año fiscal comienza en Julio del año siguiente al sorteo
  mutate(
    FiscalYear_Start = make_date(SortYear + 1, 7, 1),
    FiscalYear_End = make_date(SortYear + 2, 6, 30)
  )

cat("  ✓ Asignaciones fiscales creadas.\n")
cat("  Primer año fiscal:", min(portfolio_assignments_fiscal$FiscalYear_Start), 
    "a", min(portfolio_assignments_fiscal$FiscalYear_End), "\n")
cat("  Último año fiscal:", max(portfolio_assignments_fiscal$FiscalYear_Start), 
    "a", max(portfolio_assignments_fiscal$FiscalYear_End), "\n\n")

# --- PASO 6: Calcular retornos mensuales usando año fiscal ---
cat("🔄 Calculando retornos mensuales por portafolio...\n")

# Filtrar solo retornos desde Julio 1995 en adelante
excess_monthly_filtered <- excess_monthly %>%
  filter(Date >= as_date(FIRST_RETURN_MONTH))

cat("  Retornos disponibles desde:", min(excess_monthly_filtered$Date), 
    "hasta", max(excess_monthly_filtered$Date), "\n")

# Hacer el join usando el rango de fechas fiscales
# Esto asigna cada mes a su portafolio correspondiente según el año fiscal
portfolio_returns_long <- excess_monthly_filtered %>%
  inner_join(
    portfolio_assignments_fiscal,
    by = "Identifier",
    relationship = "many-to-many"
  ) %>%
  # Mantener solo los meses que caen dentro del año fiscal correspondiente
  filter(Date >= FiscalYear_Start & Date <= FiscalYear_End) %>%
  group_by(Date, Portfolio_Name) %>%
  summarise(
    MonthlyReturn = mean(ExcessReturn, na.rm = TRUE),
    Num_Stocks = n(),
    .groups = "drop"
  )

cat("  ✓ Retornos calculados para", n_distinct(portfolio_returns_long$Date), "meses.\n")

# Pivot a formato wide
portfolio_returns_final <- portfolio_returns_long %>%
  select(Date, Portfolio_Name, MonthlyReturn) %>%
  pivot_wider(
    names_from = Portfolio_Name,
    values_from = MonthlyReturn
  ) %>%
  arrange(Date) %>%
  rename(`Date` = Date)

cat("✓ Retornos mensuales igual-ponderados calculados.\n")
cat("  Período de Retornos:", as.character(min(portfolio_returns_final$Date)), 
    "a", as.character(max(portfolio_returns_final$Date)), "\n")
cat("  Total de meses:", nrow(portfolio_returns_final), "\n")
cat("  Total de portafolios:", ncol(portfolio_returns_final) - 1, "\n\n")

# --- PASO 7: Exportar a Excel (Retornos) ---
cat("💾 Exportando tabla de retornos...\n")

tryCatch({
  writexl::write_xlsx(portfolio_returns_final, output_path_returns)
  
  cat("\n✅ Tarea principal finalizada.\n")
  cat(paste0("  Tabla de retornos exportada exitosamente a:\n    ", output_path_returns, "\n\n"))
  cat("  Filas de la tabla final (meses):", nrow(portfolio_returns_final), "\n")
  cat("  Columnas (Fecha + Portafolios):", ncol(portfolio_returns_final), "\n")
  
  # Verificar cobertura de años fiscales
  cat("\n📊 Resumen de cobertura:\n")
  fiscal_years_covered <- portfolio_returns_final %>%
    mutate(
      FiscalYear = case_when(
        month(Date) >= 7 ~ paste0("FY", year(Date), "-", year(Date) + 1),
        TRUE ~ paste0("FY", year(Date) - 1, "-", year(Date))
      )
    ) %>%
    group_by(FiscalYear) %>%
    summarise(Months = n(), .groups = "drop")
  
  cat("  Años fiscales cubiertos:", nrow(fiscal_years_covered), "\n")
  cat("  Primer año fiscal:", fiscal_years_covered$FiscalYear[1], 
      "(", fiscal_years_covered$Months[1], "meses)\n")
  cat("  Último año fiscal:", tail(fiscal_years_covered$FiscalYear, 1), 
      "(", tail(fiscal_years_covered$Months, 1), "meses)\n")
  
}, error = function(e) {
  cat("\n❌ ERROR AL GUARDAR EL ARCHIVO DE RETORNOS:\n")
  cat("  Asegúrese de que el archivo no esté abierto en Excel.\n")
  cat("  Error R:", e$message, "\n")
})

# --- PASO 8: TABLAS RESUMEN (Avg Returns, AnalystCount, MarketCap, Num_Stocks) ---
cat("═══════════════════════════════════════════════════════════════\n")
cat("GENERANDO TABLAS RESUMEN 5x5\n")
cat("═══════════════════════════════════════════════════════════════\n\n")

output_path_summary_5x5 <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/EW/Summary_25Portfolios.xlsx"

# Labels
size_labels     <- c("S1 Small", "S2", "S3", "S4", "S5 Big")
analyst_labels  <- c("C1 Low Cov", "C2", "C3", "C4", "C5 High Cov")

# Helper: construir una tibble 5x5 con row labels
build_5x5 <- function(values_matrix, row_label_col) {
  as_tibble(values_matrix, .name_repair = "minimal") %>%
    setNames(analyst_labels) %>%
    mutate(!!row_label_col := size_labels, .before = 1)
}

# ── TABLA 1: Avg Excess Returns ──────────────────────────────────────
# portfolio_returns_final tiene columnas tipo "Analyst1Size1" ... "Analyst5Size5"
# Calcular promedio de cada portfolio sobre todos los meses

avg_returns_vec <- portfolio_returns_final %>%
  select(-Date) %>%
  summarise(across(everything(), ~ mean(.x, na.rm = TRUE))) %>%
  pivot_longer(everything(), names_to = "Portfolio_Name", values_to = "AvgReturn")

# Extraer Size y Analyst quintile del nombre
avg_returns_matrix <- avg_returns_vec %>%
  mutate(
    Analyst_Q = as.integer(str_extract(Portfolio_Name, "(?<=Analyst)\\d")),
    Size_Q    = as.integer(str_extract(Portfolio_Name, "(?<=Size)\\d"))
  ) %>%
  select(Size_Q, Analyst_Q, AvgReturn) %>%
  pivot_wider(names_from = Analyst_Q, values_from = AvgReturn) %>%
  arrange(Size_Q) %>%
  select(-Size_Q) %>%
  as.matrix()

table_returns <- build_5x5(avg_returns_matrix, "Avg Exc. Returns")

# ── TABLA 2: Avg Analyst Count ───────────────────────────────────────
avg_analyst_matrix <- full_portfolio_data %>%
  group_by(Size_Quintile, Analyst_Quintile) %>%
  summarise(Avg = mean(AnalystCount, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Analyst_Quintile, values_from = Avg) %>%
  arrange(Size_Quintile) %>%
  select(-Size_Quintile) %>%
  mutate(across(everything(), ~ round(.x, 0))) %>%
  as.matrix()

table_analyst <- build_5x5(avg_analyst_matrix, "Avg_AnalystCount")

# ── TABLA 3: Avg Market Cap ──────────────────────────────────────────
avg_mktcap_matrix <- full_portfolio_data %>%
  group_by(Size_Quintile, Analyst_Quintile) %>%
  summarise(Avg = mean(MarketCap, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Analyst_Quintile, values_from = Avg) %>%
  arrange(Size_Quintile) %>%
  select(-Size_Quintile) %>%
  mutate(across(everything(), ~ round(.x, 0))) %>%
  as.matrix()

table_mktcap <- build_5x5(avg_mktcap_matrix, "Avg MarketCap")

# ── TABLA 4: Avg Num Stocks ──────────────────────────────────────────
n_years <- n_distinct(full_portfolio_data$SortYear)

avg_stocks_matrix <- full_portfolio_data %>%
  group_by(Size_Quintile, Analyst_Quintile) %>%
  summarise(Avg = n() / n_years, .groups = "drop") %>%
  pivot_wider(names_from = Analyst_Quintile, values_from = Avg) %>%
  arrange(Size_Quintile) %>%
  select(-Size_Quintile) %>%
  mutate(across(everything(), ~ round(.x, 0))) %>%
  as.matrix()

table_stocks <- build_5x5(avg_stocks_matrix, "Num_Stocks")

# ── TABLA 5: Avg BE/ME ───────────────────────────────────────────────
full_portfolio_data_beme <- full_portfolio_data %>%
  left_join(beme_annual, by = c("Identifier", "SortYear" = "Year"))

avg_beme_matrix <- full_portfolio_data_beme %>%
  group_by(Size_Quintile, Analyst_Quintile) %>%
  summarise(Avg = mean(BEME, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = Analyst_Quintile, values_from = Avg) %>%
  arrange(Size_Quintile) %>%
  select(-Size_Quintile) %>%
  mutate(across(everything(), ~ round(.x, 2))) %>%
  as.matrix()

table_beme <- build_5x5(avg_beme_matrix, "Avg BE/ME")

tryCatch({
  writexl::write_xlsx(
    list(
      "Avg Excess Returns"  = table_returns,
      "Avg Analyst Count"   = table_analyst,
      "Avg Market Cap"      = table_mktcap,
      "Avg Num Stocks"      = table_stocks,
      "Avg BE_ME"           = table_beme       # ← nuevo
    ),
    output_path_summary_5x5
  )
  cat("✓ Tablas resumen 5x5 exportadas:", basename(output_path_summary_5x5), "\n")
}, error = function(e) {
  cat("❌ ERROR AL GUARDAR TABLAS RESUMEN:", e$message, "\n")
})