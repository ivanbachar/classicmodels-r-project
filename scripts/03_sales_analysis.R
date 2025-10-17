# ================================================================================
# SCRIPT 03: ANALÝZA PREDAJA
# Súbor: scripts/03_sales_analysis.R
# Účel: Komplexná analýza predajných dát a trendov
# ================================================================================

rm(list = ls())
cat("\014")

source("config/db_config.R")

suppressPackageStartupMessages({
  library(DBI)
  library(RMySQL)
  library(dplyr)
  library(ggplot2)
  library(tidyr)
  library(lubridate)
})

cat("\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("  SCRIPT 03: ANALÝZA PREDAJA\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("\n")

con <- get_db_connection(verbose = FALSE)

# ================================================================================
# ČASŤ 1: NAČÍTANIE A PRÍPRAVA PREDAJNÝCH DÁT
# ================================================================================

cat("📊 ČASŤ 1: Načítanie predajných dát\n")
cat("────────────────────────────────────────────────────────────────\n\n")

sales_data <- dbGetQuery(con, "
  SELECT 
    o.orderNumber,
    o.orderDate,
    o.requiredDate,
    o.shippedDate,
    o.status,
    c.customerNumber,
    c.customerName,
    c.country,
    p.productCode,
    p.productName,
    p.productLine,
    od.quantityOrdered,
    od.priceEach,
    (od.quantityOrdered * od.priceEach) AS lineTotal,
    p.buyPrice,
    ((od.priceEach - p.buyPrice) * od.quantityOrdered) AS profit
  FROM orders o
  INNER JOIN customers c ON o.customerNumber = c.customerNumber
  INNER JOIN orderdetails od ON o.orderNumber = od.orderNumber
  INNER JOIN products p ON od.productCode = p.productCode
")

# Konverzia dátumov
sales_data <- sales_data %>%
  mutate(
    orderDate = as.Date(orderDate),
    requiredDate = as.Date(requiredDate),
    shippedDate = as.Date(shippedDate),
    year = year(orderDate),
    month = month(orderDate, label = TRUE),
    quarter = quarter(orderDate),
    year_month = format(orderDate, "%Y-%m"),
    year_quarter = paste0(year, "-Q", quarter)
  )

cat(sprintf("Načítaných predajných záznamov: %s\n", 
            format(nrow(sales_data), big.mark = " ")))
cat(sprintf("Časové rozpätie: %s až %s\n", 
            min(sales_data$orderDate), max(sales_data$orderDate)))
cat(sprintf("Počet unikátnych objednávok: %s\n\n", 
            format(n_distinct(sales_data$orderNumber), big.mark = " ")))

# Základné štatistiky
overall_stats <- sales_data %>%
  summarise(
    total_revenue = sum(lineTotal),
    total_profit = sum(profit),
    profit_margin = (sum(profit) / sum(lineTotal)) * 100,
    total_quantity = sum(quantityOrdered),
    avg_order_value = mean(lineTotal),
    unique_customers = n_distinct(customerNumber),
    unique_products = n_distinct(productCode)
  )

cat("📈 Celkové štatistiky:\n")
cat(sprintf("  • Celkové tržby:        $%s\n", 
            format(overall_stats$total_revenue, big.mark = " ", nsmall = 2)))
cat(sprintf("  • Celkový zisk:         $%s\n", 
            format(overall_stats$total_profit, big.mark = " ", nsmall = 2)))
cat(sprintf("  • Priemerná marža:      %.2f%%\n", overall_stats$profit_margin))
cat(sprintf("  • Predané kusy:         %s\n", 
            format(overall_stats$total_quantity, big.mark = " ")))
cat(sprintf("  • Priemerná hodnota:    $%.2f\n", overall_stats$avg_order_value))
cat(sprintf("  • Aktívnych zákazníkov: %d\n", overall_stats$unique_customers))
cat(sprintf("  • Predávaných produktov: %d\n\n", overall_stats$unique_products))


# ================================================================================
# ČASŤ 2: ČASOVÁ ANALÝZA - TRENDY
# ================================================================================

cat("\n📊 ČASŤ 2: Časová analýza predaja\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Mesačné tržby
monthly_sales <- sales_data %>%
  group_by(year_month, year) %>%
  summarise(
    revenue = sum(lineTotal),
    profit = sum(profit),
    orders = n_distinct(orderNumber),
    quantity = sum(quantityOrdered),
    .groups = 'drop'
  ) %>%
  arrange(year_month)

cat("📅 Mesačné štatistiky:\n")
cat(sprintf("  • Najlepší mesiac: %s ($%.0f)\n", 
            monthly_sales$year_month[which.max(monthly_sales$revenue)],
            max(monthly_sales$revenue)))
cat(sprintf("  • Najhorší mesiac: %s ($%.0f)\n", 
            monthly_sales$year_month[which.min(monthly_sales$revenue)],
            min(monthly_sales$revenue)))
cat(sprintf("  • Priemerné mesačné tržby: $%.0f\n\n", mean(monthly_sales$revenue)))

# Vizualizácia 1: Mesačný trend
p1 <- ggplot(monthly_sales, aes(x = year_month, y = revenue / 1000, group = 1)) +
  geom_line(color = "#2E86AB", size = 1.2) +
  geom_point(color = "#E06666", size = 2.5) +
  geom_smooth(method = "loess", se = TRUE, color = "#93C47D", 
              fill = "#93C47D", alpha = 0.2) +
  labs(title = "Mesačný vývoj tržieb s trendom",
       subtitle = "Modrá = skutočné hodnoty, zelená = trend LOESS",
       x = "Mesiac", y = "Tržby (tisíce USD)") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

print(p1)
ggsave("output/plots/06_monthly_sales_trend.png", p1, width = 12, height = 6, dpi = 300)
cat("✓ Graf uložený: output/plots/06_monthly_sales_trend.png\n\n")

# Kvartálna analýza
quarterly_sales <- sales_data %>%
  group_by(year_quarter, year, quarter) %>%
  summarise(
    revenue = sum(lineTotal),
    profit = sum(profit),
    profit_margin = (sum(profit) / sum(lineTotal)) * 100,
    .groups = 'drop'
  ) %>%
  arrange(year_quarter)

# Vizualizácia 2: Kvartálne tržby a zisk
p2 <- quarterly_sales %>%
  pivot_longer(cols = c(revenue, profit), names_to = "metric", values_to = "value") %>%
  ggplot(aes(x = year_quarter, y = value / 1000, fill = metric)) +
  geom_col(position = "dodge", alpha = 0.8) +
  scale_fill_manual(values = c(revenue = "#3498DB", profit = "#2ECC71"),
                    labels = c("Zisk", "Tržby")) +
  labs(title = "Kvartálne tržby a zisk",
       x = "Kvartál", y = "Hodnota (tisíce USD)", fill = "Metrika") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )

print(p2)
ggsave("output/plots/07_quarterly_revenue_profit.png", p2, width = 12, height = 6, dpi = 300)
cat("✓ Graf uložený: output/plots/07_quarterly_revenue_profit.png\n\n")


# ================================================================================
# ČASŤ 3: ANALÝZA PRODUKTOVÝCH LÍNIÍ
# ================================================================================

cat("\n📊 ČASŤ 3: Analýza produktových línií\n")
cat("────────────────────────────────────────────────────────────────\n\n")

productline_analysis <- sales_data %>%
  group_by(productLine) %>%
  summarise(
    revenue = sum(lineTotal),
    profit = sum(profit),
    quantity = sum(quantityOrdered),
    orders = n_distinct(orderNumber),
    avg_price = mean(priceEach),
    profit_margin = (sum(profit) / sum(lineTotal)) * 100,
    .groups = 'drop'
  ) %>%
  arrange(desc(revenue)) %>%
  mutate(
    revenue_pct = round(revenue / sum(revenue) * 100, 2)
  )

cat("🏆 Produktové línie - výkonnosť:\n")
print(productline_analysis, row.names = FALSE)

# Vizualizácia 3: Produktové línie
p3 <- ggplot(productline_analysis, 
             aes(x = reorder(productLine, revenue), y = revenue / 1000)) +
  geom_col(aes(fill = profit_margin), alpha = 0.8) +
  geom_text(aes(label = sprintf("$%.0fk\n%.1f%%", revenue/1000, revenue_pct)),
            hjust = -0.1, size = 3, lineheight = 0.9) +
  coord_flip() +
  scale_fill_gradient(low = "#FFA07A", high = "#228B22", name = "Marža (%)") +
  labs(title = "Tržby podľa produktových línií",
       subtitle = "Farba indikuje ziskovú maržu",
       x = "Produktová línia", y = "Tržby (tisíce USD)") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.major.y = element_blank()
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2)))

print(p3)
ggsave("output/plots/08_productline_revenue.png", p3, width = 10, height = 6, dpi = 300)
cat("\n✓ Graf uložený: output/plots/08_productline_revenue.png\n\n")


# ================================================================================
# ČASŤ 4: ANALÝZA TOP PRODUKTOV
# ================================================================================

cat("\n📊 ČASŤ 4: Analýza najlepších produktov\n")
cat("────────────────────────────────────────────────────────────────\n\n")

top_products <- sales_data %>%
  group_by(productCode, productName, productLine) %>%
  summarise(
    revenue = sum(lineTotal),
    profit = sum(profit),
    quantity = sum(quantityOrdered),
    orders = n_distinct(orderNumber),
    profit_margin = (sum(profit) / sum(lineTotal)) * 100,
    .groups = 'drop'
  ) %>%
  arrange(desc(revenue)) %>%
  head(20)

cat("🥇 Top 20 produktov podľa tržieb:\n")
print(top_products %>% select(productName, productLine, revenue, profit_margin), 
      row.names = FALSE)

# Vizualizácia 4: Top produkty
p4 <- ggplot(top_products, 
             aes(x = reorder(productName, revenue), y = revenue / 1000)) +
  geom_col(aes(fill = productLine), alpha = 0.8) +
  geom_text(aes(label = sprintf("$%.0fk", revenue/1000)),
            hjust = -0.1, size = 2.5) +
  coord_flip() +
  scale_fill_brewer(palette = "Set3") +
  labs(title = "Top 20 produktov podľa tržieb",
       subtitle = "Farebne rozlíšené podľa produktovej línie",
       x = "Produkt", y = "Tržby (tisíce USD)", fill = "Produktová línia") +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    axis.text.y = element_text(size = 7),
    legend.position = "bottom"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)))

print(p4)
ggsave("output/plots/09_top_products.png", p4, width = 12, height = 10, dpi = 300)
cat("\n✓ Graf uložený: output/plots/09_top_products.png\n\n")


# ================================================================================
# ČASŤ 5: ANALÝZA PODĽA STATUSU OBJEDNÁVKY
# ================================================================================

cat("\n📊 ČASŤ 5: Analýza podľa statusu objednávky\n")
cat("────────────────────────────────────────────────────────────────\n\n")

status_analysis <- sales_data %>%
  group_by(status) %>%
  summarise(
    orders = n_distinct(orderNumber),
    revenue = sum(lineTotal),
    profit = sum(profit),
    .groups = 'drop'
  ) %>%
  arrange(desc(orders)) %>%
  mutate(
    orders_pct = round(orders / sum(orders) * 100, 2),
    revenue_pct = round(revenue / sum(revenue) * 100, 2)
  )

cat("📦 Štatistiky podľa statusu:\n")
print(status_analysis, row.names = FALSE)

# Vizualizácia 5: Status objednávok
p5 <- ggplot(status_analysis, aes(x = "", y = orders, fill = status)) +
  geom_col(width = 1, alpha = 0.8) +
  geom_text(aes(label = sprintf("%s\n%d (%.1f%%)", 
                                status, orders, orders_pct)),
            position = position_stack(vjust = 0.5), size = 4) +
  coord_polar("y", start = 0) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Distribúcia objednávok podľa statusu",
       fill = "Status") +
  theme_void(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    legend.position = "right"
  )

print(p5)
ggsave("output/plots/10_order_status.png", p5, width = 10, height = 6, dpi = 300)
cat("\n✓ Graf uložený: output/plots/10_order_status.png\n\n")


# ================================================================================
# ČASŤ 6: GEOGRAFICKÁ ANALÝZA PREDAJA
# ================================================================================

cat("\n📊 ČASŤ 6: Geografická analýza predaja\n")
cat("────────────────────────────────────────────────────────────────\n\n")

country_sales <- sales_data %>%
  group_by(country) %>%
  summarise(
    customers = n_distinct(customerNumber),
    orders = n_distinct(orderNumber),
    revenue = sum(lineTotal),
    profit = sum(profit),
    avg_order_value = mean(lineTotal),
    .groups = 'drop'
  ) %>%
  arrange(desc(revenue)) %>%
  mutate(
    revenue_pct = round(revenue / sum(revenue) * 100, 2)
  )

cat("🌍 Top 15 krajín podľa predaja:\n")
print(head(country_sales, 15), row.names = FALSE)

# Vizualizácia 6: Geografický predaj
p6 <- ggplot(head(country_sales, 15), 
             aes(x = reorder(country, revenue), y = revenue / 1000)) +
  geom_col(fill = "#E67E22", alpha = 0.8) +
  geom_text(aes(label = sprintf("$%.0fk (%.1f%%)", revenue/1000, revenue_pct)),
            hjust = -0.1, size = 3) +
  coord_flip() +
  labs(title = "Top 15 krajín podľa tržieb",
       x = "Krajina", y = "Tržby (tisíce USD)") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.major.y = element_blank()
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)))

print(p6)
ggsave("output/plots/11_country_sales.png", p6, width = 10, height = 6, dpi = 300)
cat("\n✓ Graf uložený: output/plots/11_country_sales.png\n\n")


# ================================================================================
# ČASŤ 7: EXPORT VÝSLEDKOV
# ================================================================================

cat("\n📊 ČASŤ 7: Export výsledkov\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Export mesačných dát
write.csv(monthly_sales, "output/monthly_sales.csv", row.names = FALSE)
cat("✓ Mesačné tržby: output/monthly_sales.csv\n")

# Export produktových línií
write.csv(productline_analysis, "output/productline_analysis.csv", row.names = FALSE)
cat("✓ Produktové línie: output/productline_analysis.csv\n")

# Export top produktov
write.csv(top_products, "output/top_products.csv", row.names = FALSE)
cat("✓ Top produkty: output/top_products.csv\n")

# Export geografickej analýzy
write.csv(country_sales, "output/country_sales.csv", row.names = FALSE)
cat("✓ Krajiny: output/country_sales.csv\n")

# Uloženie do MySQL
dbWriteTable(con, "analysis_monthly_sales", monthly_sales, 
             overwrite = TRUE, row.names = FALSE)
cat("✓ Mesačné tržby uložené do MySQL: analysis_monthly_sales\n")

dbWriteTable(con, "analysis_productline", productline_analysis, 
             overwrite = TRUE, row.names = FALSE)
cat("✓ Produktové línie uložené do MySQL: analysis_productline\n")


# ================================================================================
# UZAVRETIE
# ================================================================================

close_db_connection(con)

cat("\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("  ✓ SCRIPT 03 ÚSPEŠNE DOKONČENÝ\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("\n")
cat("Vytvorené výstupy:\n")
cat("  • 6 grafov v output/plots/\n")
cat("  • 4 CSV súbory v output/\n")
cat("  • 2 nové tabuľky v MySQL databáze\n")
cat("\n")
cat("Ďalšie kroky:\n")
cat("  → Spustite: source('scripts/04_predictive_analysis.R')\n")
cat("\n")