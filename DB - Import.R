library(tidyverse)
library(readxl)
library(DBI)
library(RSQLite)
library(lubridate)

file_path <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/Main DB - Filtered.xlsx"
db_path   <- "C:/Users/ramav/OneDrive/Desktop/MFin/Tesis/Trabajo empirico/VW/fullpanel_database.sqlite"

cat("📊 Iniciando conversión Excel → SQLite\n\n")

# --- PASO 1: Leer datos con headers automáticos ---
cat("📖 Leyendo Excel...\n")
data_raw <- read_excel(file_path)

cat("✓ Datos cargados:", nrow(data_raw), "empresas\n")
cat("✓ Columnas:", ncol(data_raw), "\n\n")

# --- PASO 2: Identificar columnas por patrón (sin hardcodear posiciones) ---
cat("📋 Identificando columnas...\n")

# Buscar columnas usando patrones flexibles
analyst_cols <- grep("^NumberOfAnalysts_[0-9]{4}$", names(data_raw), value = TRUE)
beme_cols    <- grep("^BE/ME_[0-9]{4}$", names(data_raw), value = TRUE)
excess_cols  <- grep("^Excess_[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$", names(data_raw), value = TRUE)
mktcap_cols  <- grep("^Mktcap_[0-9]{4}$", names(data_raw), value = TRUE)

cat("  - Analistas:", length(analyst_cols), "años\n")
cat("  - BE/ME:", length(beme_cols), "años\n")
cat("  - Excess:", length(excess_cols), "meses\n")
cat("  - MktCap:", length(mktcap_cols), "años\n\n")

# Verificar que se encontraron todas las columnas
if(length(beme_cols) == 0) {
  stop("❌ No se encontraron columnas BE/ME. Revisa el formato del archivo.")
}

# --- PASO 3: Procesar datos anuales ---
cat("🔄 Procesando datos anuales...\n")

# Función para extraer año del nombre de columna
extract_year <- function(col_name) {
  year_str <- str_extract(col_name, "[0-9]{4}")
  return(as.integer(year_str))
}

# Procesar Analistas
analysts_long <- data_raw %>%
  select(Identifier, CompanyName, ExchangeName, all_of(analyst_cols)) %>%
  pivot_longer(
    cols = all_of(analyst_cols),
    names_to = "ColName",
    values_to = "AnalystCount",
    values_drop_na = FALSE
  ) %>%
  mutate(Year = map_int(ColName, extract_year)) %>%
  filter(!is.na(Year)) %>%
  select(-ColName)

# Procesar BE/ME
beme_long <- data_raw %>%
  select(Identifier, CompanyName, ExchangeName, all_of(beme_cols)) %>%
  pivot_longer(
    cols = all_of(beme_cols),
    names_to = "ColName",
    values_to = "BE_ME",
    values_drop_na = FALSE
  ) %>%
  mutate(Year = map_int(ColName, extract_year)) %>%
  filter(!is.na(Year)) %>%
  select(-ColName)

# Procesar MktCap
mktcap_long <- data_raw %>%
  select(Identifier, CompanyName, ExchangeName, all_of(mktcap_cols)) %>%
  pivot_longer(
    cols = all_of(mktcap_cols),
    names_to = "ColName",
    values_to = "MarketCap",
    values_drop_na = FALSE
  ) %>%
  mutate(Year = map_int(ColName, extract_year)) %>%
  filter(!is.na(Year)) %>%
  select(-ColName)

cat("  ✓ Analysts:", nrow(analysts_long), "filas\n")
cat("  ✓ BE/ME:", nrow(beme_long), "filas\n")
cat("  ✓ MktCap:", nrow(mktcap_long), "filas\n\n")

# --- PASO 4: Procesar retornos mensuales ---
cat("🔄 Procesando retornos mensuales...\n")

excess_long <- data_raw %>%
  select(Identifier, CompanyName, ExchangeName, all_of(excess_cols)) %>%
  pivot_longer(
    cols = all_of(excess_cols),
    names_to = "Date_raw",
    values_to = "ExcessReturn",
    values_drop_na = FALSE
  ) %>%
  mutate(
    # Extraer fecha: "Excess_2025-8-31" -> "2025-8-31"
    Date_str = str_remove(Date_raw, "^Excess_"),
    # Convertir a Date
    Date = ymd(Date_str))
cat("  ✓ Fechas parseadas:", nrow(excess_long), "observaciones\n")
cat("  ✓ Rango:", as.character(min(excess_long$Date)), "a", 
    as.character(max(excess_long$Date)), "\n")
cat("  ✓ Meses únicos:", n_distinct(excess_long$Date), "\n\n")

# --- PASO 5: Completar grid mensual ---
cat("🔄 Completando grid mensual...\n")

date_min <- min(excess_long$Date)
date_max <- max(excess_long$Date)

# Generar todas las fechas fin de mes entre min y max
all_months <- seq.Date(date_min, date_max, by = "month")
all_end_of_month_dates <- ceiling_date(all_months, "month") - days(1)
all_end_of_month_dates <- unique(all_end_of_month_dates)

cat("  ✓ Fechas fin de mes a generar:", length(all_end_of_month_dates), "\n")

# Completar grid con NAs para meses faltantes
full_excess <- excess_long %>%
  group_by(Identifier) %>%
  complete(Date = all_end_of_month_dates) %>%
  ungroup()

cat("  ✓ Grid completo:", nrow(full_excess), "observaciones\n\n")

# --- PASO 6: Guardar en SQLite ---
cat("💾 Guardando en SQLite...\n")

con <- dbConnect(SQLite(), db_path)

dbWriteTable(con, "analysts_long", analysts_long, overwrite = TRUE)
dbWriteTable(con, "beme_long", beme_long, overwrite = TRUE)
dbWriteTable(con, "mktcap_long", mktcap_long, overwrite = TRUE)
dbWriteTable(con, "excess_long", 
             full_excess %>% mutate(Date = as.character(Date)), 
             overwrite = TRUE)

cat("  ✓ Tablas guardadas\n\n")

# --- PASO 7: Reporte final ---
cat("╔════════════════════════════════════════╗\n")
cat("║         RESUMEN FINAL                  ║\n")
cat("╚════════════════════════════════════════╝\n\n")

empresas <- dbGetQuery(con, "SELECT COUNT(DISTINCT Identifier) FROM analysts_long")[[1]]
meses_unicos <- dbGetQuery(con, "SELECT COUNT(DISTINCT Date) FROM excess_long")[[1]]
date_range <- dbGetQuery(con, "SELECT MIN(Date) AS min, MAX(Date) AS max FROM excess_long")

year_range_analysts <- dbGetQuery(con, "SELECT MIN(Year) AS min, MAX(Year) AS max FROM analysts_long")
year_range_beme <- dbGetQuery(con, "SELECT MIN(Year) AS min, MAX(Year) AS max FROM beme_long")

cat("  📊 Empresas:", empresas, "\n")
cat("  📅 Años anuales (Analysts):", year_range_analysts$min, "-", year_range_analysts$max, "\n")
cat("  📅 Años anuales (BE/ME):", year_range_beme$min, "-", year_range_beme$max, "\n")
cat("  📈 Fechas mensuales:", date_range$min, "a", date_range$max, "\n")
cat("  🗓️  Meses únicos:", meses_unicos, "\n")
cat("  📦 Total observaciones mensuales:", nrow(full_excess), "\n\n")

# Verificar primeras fechas
sample_dates <- dbGetQuery(con, "SELECT DISTINCT Date FROM excess_long ORDER BY Date LIMIT 10")
cat("  🔍 Primeras 10 fechas:\n")
for (d in sample_dates$Date) {
  cat("      ", d, "\n")
}

# Verificar últimas fechas
sample_dates_last <- dbGetQuery(con, "SELECT DISTINCT Date FROM excess_long ORDER BY Date DESC LIMIT 5")
cat("\n  🔍 Últimas 5 fechas:\n")
for (d in sample_dates_last$Date) {
  cat("      ", d, "\n")
}

dbDisconnect(con)

cat("\n✅ Base de datos creada exitosamente en:\n")
cat("    ", db_path, "\n\n")