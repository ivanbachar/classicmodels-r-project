# ================================================================================
# SCRIPT 01: TESTOVANIE PRIPOJENIA A ZÁKLADNÝ PREHĽAD
# Súbor: scripts/01_connection_test.R
# Účel: Otestovanie pripojenia k databáze a základná explorácia
# ================================================================================

# Vyčistenie prostredia
rm(list = ls())
cat("\014")

# Načítanie konfigurácie
source("config/db_config.R")

# Načítanie knižníc
suppressPackageStartupMessages({
  library(DBI)
  library(RMySQL)
  library(dplyr)
})

cat("\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("  SCRIPT 01: TEST PRIPOJENIA A ZÁKLADNÝ PREHĽAD DATABÁZY\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("\n")

# ================================================================================
# TEST PRIPOJENIA
# ================================================================================

cat("📊 KROK 1: Testovanie pripojenia\n")
cat("────────────────────────────────────────────────────────────────\n")

# Použitie funkcie z config súboru
test_success <- test_db_connection()

if (!test_success) {
  stop("Test pripojenia zlyhal. Skontrolujte konfiguráciu.")
}

# ================================================================================
# DETAILNÝ PREHĽAD DATABÁZY
# ================================================================================

cat("\n📊 KROK 2: Detailný prehľad štruktúry\n")
cat("────────────────────────────────────────────────────────────────\n")

# Vytvorenie pripojenia
con <- get_db_connection(verbose = FALSE)

# Získanie všetkých tabuliek
tables <- dbListTables(con)

# Pre každú tabuľku zobrazíme štruktúru
for (table_name in tables) {
  
  cat(sprintf("\n📋 Tabuľka: %s\n", table_name))
  cat(strrep("─", 60), "\n")
  
  # Počet záznamov
  count_query <- sprintf("SELECT COUNT(*) as n FROM %s", table_name)
  row_count <- dbGetQuery(con, count_query)$n
  
  # Štruktúra tabuľky
  structure_query <- sprintf("DESCRIBE %s", table_name)
  structure <- dbGetQuery(con, structure_query)
  
  cat(sprintf("Počet záznamov: %s\n", format(row_count, big.mark = " ")))
  cat(sprintf("Počet stĺpcov: %d\n\n", nrow(structure)))
  
  # Zobrazenie stĺpcov
  cat("Stĺpce:\n")
  for (i in 1:nrow(structure)) {
    cat(sprintf("  %-25s %-20s %s\n", 
                structure$Field[i], 
                structure$Type[i],
                ifelse(structure$Key[i] == "PRI", "🔑 PRIMARY KEY", "")))
  }
  
  # Ukážka dát (prvé 3 riadky)
  cat("\nUkážka dát:\n")
  sample_query <- sprintf("SELECT * FROM %s LIMIT 3", table_name)
  sample_data <- dbGetQuery(con, sample_query)
  print(head(sample_data, 3))
}

# ================================================================================
# RELÁCIE MEDZI TABUĽKAMI
# ================================================================================

cat("\n\n📊 KROK 3: Relácie medzi tabuľkami\n")
cat("────────────────────────────────────────────────────────────────\n")

relationships <- dbGetQuery(con, "
  SELECT 
    TABLE_NAME as 'Tabuľka',
    COLUMN_NAME as 'Stĺpec',
    REFERENCED_TABLE_NAME as 'Odkazuje na tabuľku',
    REFERENCED_COLUMN_NAME as 'Odkazuje na stĺpec'
  FROM information_schema.KEY_COLUMN_USAGE
  WHERE TABLE_SCHEMA = 'classicmodels'
    AND REFERENCED_TABLE_NAME IS NOT NULL
  ORDER BY TABLE_NAME
")

if (nrow(relationships) > 0) {
  cat("\nCudzíe kľúče (Foreign Keys):\n\n")
  print(relationships, row.names = FALSE)
} else {
  cat("⚠️ Žiadne cudzíe kľúče nenájdené\n")
}

# ================================================================================
# ZÁKLADNÉ ŠTATISTIKY
# ================================================================================

cat("\n\n📊 KROK 4: Základné štatistiky databázy\n")
cat("────────────────────────────────────────────────────────────────\n")

stats <- list(
  total_customers = dbGetQuery(con, "SELECT COUNT(*) as n FROM customers")$n,
  total_employees = dbGetQuery(con, "SELECT COUNT(*) as n FROM employees")$n,
  total_offices = dbGetQuery(con, "SELECT COUNT(*) as n FROM offices")$n,
  total_orders = dbGetQuery(con, "SELECT COUNT(*) as n FROM orders")$n,
  total_products = dbGetQuery(con, "SELECT COUNT(*) as n FROM products")$n,
  total_productlines = dbGetQuery(con, "SELECT COUNT(*) as n FROM productlines")$n
)

cat("\n📈 Súhrnné čísla:\n")
cat(sprintf("  • Zákazníci:        %6d\n", stats$total_customers))
cat(sprintf("  • Zamestnanci:      %6d\n", stats$total_employees))
cat(sprintf("  • Pobočky:          %6d\n", stats$total_offices))
cat(sprintf("  • Objednávky:       %6d\n", stats$total_orders))
cat(sprintf("  • Produkty:         %6d\n", stats$total_products))
cat(sprintf("  • Produktové línie: %6d\n", stats$total_productlines))

# Časové rozpätie dát
date_range <- dbGetQuery(con, "
  SELECT 
    MIN(orderDate) as first_order,
    MAX(orderDate) as last_order,
    DATEDIFF(MAX(orderDate), MIN(orderDate)) as days_span
  FROM orders
")

cat(sprintf("\n📅 Časové rozpätie objednávok:\n"))
cat(sprintf("  • Prvá objednávka:  %s\n", date_range$first_order))
cat(sprintf("  • Posledná objednávka: %s\n", date_range$last_order))
cat(sprintf("  • Celkové rozpätie: %d dní (%.1f rokov)\n", 
            date_range$days_span, 
            date_range$days_span / 365.25))

# ================================================================================
# EXPORT INFORMÁCIÍ
# ================================================================================

cat("\n\n📊 KROK 5: Export informácií\n")
cat("────────────────────────────────────────────────────────────────\n")

# Vytvorenie sumárneho reportu
summary_report <- data.frame(
  Metrika = c("Zákazníci", "Zamestnanci", "Pobočky", "Objednávky", 
              "Produkty", "Produktové línie"),
  Hodnota = c(stats$total_customers, stats$total_employees, stats$total_offices,
              stats$total_orders, stats$total_products, stats$total_productlines),
  stringsAsFactors = FALSE
)

# Export do CSV
write.csv(summary_report, "output/database_summary.csv", row.names = FALSE)
cat("✓ Súhrnný report exportovaný: output/database_summary.csv\n")

# Export štruktúry všetkých tabuliek
all_structures <- data.frame()
for (table_name in tables) {
  structure <- dbGetQuery(con, sprintf("DESCRIBE %s", table_name))
  structure$Table <- table_name
  all_structures <- rbind(all_structures, structure)
}

write.csv(all_structures, "output/database_structure.csv", row.names = FALSE)
cat("✓ Štruktúra tabuliek exportovaná: output/database_structure.csv\n")

# ================================================================================
# UZAVRETIE
# ================================================================================

close_db_connection(con)

cat("\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("  ✓ SCRIPT 01 ÚSPEŠNE DOKONČENÝ\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("\n")
cat("Ďalšie kroky:\n")
cat("  → Spustite: source('scripts/02_customer_analysis.R')\n")
cat("\n")