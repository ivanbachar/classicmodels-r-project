# ================================================================================
# MASTER SCRIPT: SPUSTENIE VŠETKÝCH ANALÝZ
# Súbor: run_all_analyses.R
# Účel: Automatické spustenie všetkých analytických skriptov
# ================================================================================

cat("\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║                                                              ║\n")
cat("║    CLASSICMODELS DATABASE - KOMPLETNÁ ANALYTICKÁ SADA       ║\n")
cat("║                                                              ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n")
cat("\n")

# Záznam času spustenia
start_time <- Sys.time()

# ================================================================================
# PRÍPRAVA PROSTREDIA
# ================================================================================

cat("🔧 PRÍPRAVA PROSTREDIA\n")
cat("────────────────────────────────────────────────────────────────\n")

# Vytvorenie adresárovej štruktúry ak neexistuje
dirs <- c("output", "output/plots", "output/reports")
for (dir in dirs) {
  if (!dir.exists(dir)) {
    dir.create(dir, recursive = TRUE)
    cat(sprintf("✓ Vytvorený adresár: %s\n", dir))
  }
}

# Kontrola závislostí
required_packages <- c("RMySQL", "DBI", "dplyr", "ggplot2", "tidyr", "lubridate")
missing_packages <- required_packages[!required_packages %in% installed.packages()[,"Package"]]

if (length(missing_packages) > 0) {
  cat("\n⚠️ CHÝBAJÚCE BALÍČKY:\n")
  cat(paste(missing_packages, collapse = ", "), "\n")
  cat("\nNainštalovať teraz? (y/n): ")
  
  if (interactive()) {
    answer <- readline()
    if (tolower(answer) == "y") {
      install.packages(missing_packages)
      cat("✓ Balíčky nainštalované\n")
    } else {
      stop("Inštalácia zrušená. Nainštalujte chýbajúce balíčky manuálne.")
    }
  } else {
    cat("⚠️ Spustite: install.packages(c('", paste(missing_packages, collapse = "', '"), "'))\n")
  }
} else {
  cat("✓ Všetky potrebné balíčky sú nainštalované\n")
}

cat("\n")

# ================================================================================
# DEFINÍCIA SKRIPTOV
# ================================================================================

scripts <- list(
  list(
    name = "01_connection_test.R",
    description = "Testovanie pripojenia a prehľad databázy",
    path = "scripts/01_connection_test.R"
  ),
  list(
    name = "02_customer_analysis.R",
    description = "Analýza zákazníkov a RFM segmentácia",
    path = "scripts/02_customer_analysis.R"
  ),
  list(
    name = "03_sales_analysis.R",
    description = "Analýza predaja a produktových línií",
    path = "scripts/03_sales_analysis.R"
  ),
  list(
    name = "04_predictive_analysis.R",
    description = "Prediktívna analýza a forecasting",
    path = "scripts/04_predictive_analysis.R"
  )
)

# ================================================================================
# SPUSTENIE ANALÝZ
# ================================================================================

results <- list()
errors <- list()

for (i in seq_along(scripts)) {
  script <- scripts[[i]]
  
  cat("╔══════════════════════════════════════════════════════════════╗\n")
  cat(sprintf("║  SCRIPT %d/%d: %-47s║\n", i, length(scripts), script$name))
  cat(sprintf("║  %s%-58s║\n", "Popis: ", script$description))
  cat("╚══════════════════════════════════════════════════════════════╝\n")
  cat("\n")
  
  script_start <- Sys.time()
  
  tryCatch({
    # Spustenie scriptu
    if (file.exists(script$path)) {
      source(script$path, echo = FALSE)
      
      script_time <- as.numeric(difftime(Sys.time(), script_start, units = "secs"))
      
      results[[script$name]] <- list(
        status = "SUCCESS",
        time = script_time
      )
      
      cat("\n")
      cat(sprintf("✓ Script dokončený za %.2f sekúnd\n", script_time))
      cat("\n")
      
    } else {
      stop(sprintf("Súbor nenájdený: %s", script$path))
    }
    
  }, error = function(e) {
    script_time <- as.numeric(difftime(Sys.time(), script_start, units = "secs"))
    
    errors[[script$name]] <- list(
      message = e$message,
      time = script_time
    )
    
    results[[script$name]] <- list(
      status = "ERROR",
      time = script_time
    )
    
    cat("\n")
    cat("✗ CHYBA PRI VYKONÁVANÍ SCRIPTU!\n")
    cat(sprintf("Chybová správa: %s\n", e$message))
    cat("\n")
  })
  
  # Prestávka medzi skriptami
  if (i < length(scripts)) {
    cat("⏸️  Prestávka 2 sekundy...\n\n")
    Sys.sleep(2)
  }
}

# ================================================================================
# SÚHRNNÝ REPORT
# ================================================================================

total_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))

cat("\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║                     SÚHRNNÝ REPORT                          ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n")
cat("\n")

# Tabuľka výsledkov
cat("📊 PREHĽAD SPUSTENÝCH SKRIPTOV:\n")
cat("────────────────────────────────────────────────────────────────\n")
cat(sprintf("%-35s %-10s %-10s\n", "Script", "Status", "Čas (s)"))
cat("────────────────────────────────────────────────────────────────\n")

for (script_name in names(results)) {
  result <- results[[script_name]]
  status_symbol <- if (result$status == "SUCCESS") "✓" else "✗"
  cat(sprintf("%-35s %s %-8s %8.2f\n", 
              script_name, 
              status_symbol,
              result$status, 
              result$time))
}

cat("────────────────────────────────────────────────────────────────\n")
cat(sprintf("Celkový čas: %.2f sekúnd (%.2f minút)\n", total_time, total_time/60))
cat("\n")

# Štatistiky
success_count <- sum(sapply(results, function(x) x$status == "SUCCESS"))
error_count <- sum(sapply(results, function(x) x$status == "ERROR"))

cat("📈 ŠTATISTIKY:\n")
cat(sprintf("  • Úspešne dokončené: %d/%d\n", success_count, length(scripts)))
cat(sprintf("  • Chyby: %d/%d\n", error_count, length(scripts)))
cat(sprintf("  • Úspešnosť: %.1f%%\n", (success_count/length(scripts))*100))
cat("\n")

# Výpis chýb ak existujú
if (length(errors) > 0) {
  cat("⚠️ CHYBY:\n")
  cat("────────────────────────────────────────────────────────────────\n")
  for (script_name in names(errors)) {
    cat(sprintf("Script: %s\n", script_name))
    cat(sprintf("Chyba: %s\n\n", errors[[script_name]]$message))
  }
}

# Zoznam vytvorených súborov
cat("📁 VYTVORENÉ SÚBORY:\n")
cat("────────────────────────────────────────────────────────────────\n")

# Grafy
plot_files <- list.files("output/plots", pattern = "\\.png$", full.names = FALSE)
if (length(plot_files) > 0) {
  cat(sprintf("Grafy (output/plots/): %d súborov\n", length(plot_files)))
  for (file in plot_files) {
    cat(sprintf("  • %s\n", file))
  }
} else {
  cat("  • Žiadne grafy\n")
}

cat("\n")

# CSV súbory
csv_files <- list.files("output", pattern = "\\.csv$", full.names = FALSE)
if (length(csv_files) > 0) {
  cat(sprintf("CSV súbory (output/): %d súborov\n", length(csv_files)))
  for (file in csv_files) {
    file_size <- file.size(file.path("output", file))
    cat(sprintf("  • %-40s (%s KB)\n", file, round(file_size/1024, 2)))
  }
} else {
  cat("  • Žiadne CSV súbory\n")
}

cat("\n")

# ================================================================================
# VYTVORENIE SUMÁRNEHO HTML REPORTU
# ================================================================================

cat("📄 Vytvárám HTML sumárny report...\n")

html_content <- sprintf('
<!DOCTYPE html>
<html>
<head>
    <meta charset="UTF-8">
    <title>Classicmodels Database - Analytický Report</title>
    <style>
        body { 
            font-family: Arial, sans-serif; 
            margin: 40px; 
            background: #f5f5f5; 
        }
        .container { 
            max-width: 1200px; 
            margin: 0 auto; 
            background: white; 
            padding: 30px; 
            border-radius: 10px; 
            box-shadow: 0 2px 10px rgba(0,0,0,0.1);
        }
        h1 { 
            color: #2E86AB; 
            border-bottom: 3px solid #2E86AB; 
            padding-bottom: 10px; 
        }
        h2 { 
            color: #333; 
            margin-top: 30px; 
        }
        .stats { 
            display: grid; 
            grid-template-columns: repeat(auto-fit, minmax(200px, 1fr)); 
            gap: 20px; 
            margin: 20px 0; 
        }
        .stat-box { 
            background: #f8f9fa; 
            padding: 20px; 
            border-radius: 8px; 
            border-left: 4px solid #2E86AB; 
        }
        .stat-value { 
            font-size: 2em; 
            font-weight: bold; 
            color: #2E86AB; 
        }
        .stat-label { 
            color: #666; 
            margin-top: 5px; 
        }
        table { 
            width: 100%%; 
            border-collapse: collapse; 
            margin: 20px 0; 
        }
        th, td { 
            padding: 12px; 
            text-align: left; 
            border-bottom: 1px solid #ddd; 
        }
        th { 
            background: #2E86AB; 
            color: white; 
        }
        .success { color: #2ECC71; }
        .error { color: #E74C3C; }
        .timestamp { 
            color: #999; 
            font-style: italic; 
        }
        .gallery { 
            display: grid; 
            grid-template-columns: repeat(auto-fit, minmax(300px, 1fr)); 
            gap: 20px; 
            margin
            ');