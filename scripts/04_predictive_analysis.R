# ================================================================================
# SCRIPT 04: PREDIKTÍVNA ANALÝZA A ŠTATISTICKÉ MODELY
# Súbor: scripts/04_predictive_analysis.R
# Účel: Predikcia predaja, regresné modely, forecasting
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
cat("  SCRIPT 04: PREDIKTÍVNA ANALÝZA\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("\n")

con <- get_db_connection(verbose = FALSE)

# ================================================================================
# ČASŤ 1: PRÍPRAVA DÁT PRE MODELOVANIE
# ================================================================================

cat("📊 ČASŤ 1: Príprava dát\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Agregované mesačné dáta
monthly_data <- dbGetQuery(con, "
  SELECT 
    DATE_FORMAT(orderDate, '%Y-%m-01') as month_date,
    YEAR(orderDate) as year,
    MONTH(orderDate) as month,
    QUARTER(orderDate) as quarter,
    COUNT(DISTINCT orderNumber) as order_count,
    COUNT(DISTINCT customerNumber) as customer_count,
    SUM(quantityOrdered * priceEach) as revenue,
    AVG(quantityOrdered * priceEach) as avg_order_value,
    SUM(quantityOrdered) as total_quantity
  FROM orders o
  JOIN orderdetails od ON o.orderNumber = od.orderNumber
  GROUP BY DATE_FORMAT(orderDate, '%Y-%m-01')
  ORDER BY month_date
")

monthly_data$month_date <- as.Date(monthly_data$month_date)
monthly_data$time_index <- 1:nrow(monthly_data)

cat(sprintf("Mesačných záznamov: %d\n", nrow(monthly_data)))
cat(sprintf("Časové rozpätie: %s až %s\n\n", 
            min(monthly_data$month_date), max(monthly_data$month_date)))


# ================================================================================
# ČASŤ 2: LINEÁRNA REGRESIA - TREND PREDAJA
# ================================================================================

cat("\n📊 ČASŤ 2: Lineárna regresia trendu\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Model 1: Jednoduchá lineárna regresia
model_linear <- lm(revenue ~ time_index, data = monthly_data)

cat("═══ MODEL 1: Lineárna regresia ═══\n")
print(summary(model_linear))

# Predikcia
monthly_data$predicted_linear <- predict(model_linear, monthly_data)

# R-squared
r_squared <- summary(model_linear)$r.squared
cat(sprintf("\n📈 R-squared: %.4f (%.2f%% variability vysvetlenej)\n", 
            r_squared, r_squared * 100))

# Vizualizácia 1: Lineárny trend
p1 <- ggplot(monthly_data, aes(x = month_date)) +
  geom_line(aes(y = revenue / 1000, color = "Skutočné"), size = 1) +
  geom_line(aes(y = predicted_linear / 1000, color = "Predikcia"), 
            size = 1, linetype = "dashed") +
  scale_color_manual(values = c("Skutočné" = "#2E86AB", "Predikcia" = "#E74C3C")) +
  labs(title = "Lineárny trend mesačných tržieb",
       subtitle = sprintf("R² = %.4f", r_squared),
       x = "Dátum", y = "Tržby (tisíce USD)", color = "Typ") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.position = "top"
  )

print(p1)
ggsave("output/plots/12_linear_trend.png", p1, width = 12, height = 6, dpi = 300)
cat("\n✓ Graf uložený: output/plots/12_linear_trend.png\n")


# ================================================================================
# ČASŤ 3: POLYNOMIÁLNA REGRESIA
# ================================================================================

cat("\n\n📊 ČASŤ 3: Polynomiálna regresia\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Model 2: Polynomiálna regresia (2. stupeň)
model_poly <- lm(revenue ~ poly(time_index, 2), data = monthly_data)

cat("═══ MODEL 2: Polynomiálna regresia (2. stupeň) ═══\n")
print(summary(model_poly))

monthly_data$predicted_poly <- predict(model_poly, monthly_data)

r_squared_poly <- summary(model_poly)$r.squared
cat(sprintf("\n📈 R-squared: %.4f (%.2f%% variability vysvetlenej)\n", 
            r_squared_poly, r_squared_poly * 100))

# Vizualizácia 2: Porovnanie modelov
p2 <- ggplot(monthly_data, aes(x = month_date)) +
  geom_line(aes(y = revenue / 1000, color = "Skutočné"), size = 1.2) +
  geom_line(aes(y = predicted_linear / 1000, color = "Lineárny"), 
            size = 0.8, linetype = "dashed") +
  geom_line(aes(y = predicted_poly / 1000, color = "Polynomiálny"), 
            size = 0.8, linetype = "dotdash") +
  scale_color_manual(values = c("Skutočné" = "#2E86AB", 
                                  "Lineárny" = "#E74C3C",
                                  "Polynomiálny" = "#2ECC71")) +
  labs(title = "Porovnanie regresných modelov",
       subtitle = sprintf("Lineárny R² = %.4f | Polynomiálny R² = %.4f", 
                         r_squared, r_squared_poly),
       x = "Dátum", y = "Tržby (tisíce USD)", color = "Model") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.position = "top"
  )

print(p2)
ggsave("output/plots/13_model_comparison.png", p2, width = 12, height = 6, dpi = 300)
cat("\n✓ Graf uložený: output/plots/13_model_comparison.png\n")


# ================================================================================
# ČASŤ 4: MULTIPLE REGRESSION - VIACFAKTOROVÝ MODEL
# ================================================================================

cat("\n\n📊 ČASŤ 4: Multiple regression\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Model 3: Viacnásobná regresia s viacerými prediktormi
model_multiple <- lm(revenue ~ time_index + order_count + customer_count + 
                               month + quarter, 
                     data = monthly_data)

cat("═══ MODEL 3: Multiple regression ═══\n")
print(summary(model_multiple))

monthly_data$predicted_multiple <- predict(model_multiple, monthly_data)

r_squared_multi <- summary(model_multiple)$r.squared
cat(sprintf("\n📈 R-squared: %.4f (%.2f%% variability vysvetlenej)\n", 
            r_squared_multi, r_squared_multi * 100))

# Analýza reziduí
residuals_df <- data.frame(
  fitted = fitted(model_multiple),
  residuals = residuals(model_multiple)
)

# Vizualizácia 3: Analýza reziduí
p3 <- ggplot(residuals_df, aes(x = fitted / 1000, y = residuals / 1000)) +
  geom_point(alpha = 0.6, color = "#3498DB") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(method = "loess", se = TRUE, color = "#2ECC71") +
  labs(title = "Analýza reziduí - Multiple Regression Model",
       subtitle = "Kontrola homoskedasticity a linearity",
       x = "Fitted values (tisíce USD)", 
       y = "Residuals (tisíce USD)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14))

print(p3)
ggsave("output/plots/14_residuals_analysis.png", p3, width = 10, height = 6, dpi = 300)
cat("\n✓ Graf uložený: output/plots/14_residuals_analysis.png\n")


# ================================================================================
# ČASŤ 5: FORECASTING - PREDPOVEĎ NA BUDÚCE MESIACE
# ================================================================================

cat("\n\n📊 ČASŤ 5: Forecasting - Predikcia budúcich tržieb\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Vytvorenie budúcich mesiacov (6 mesiacov vpred)
last_date <- max(monthly_data$month_date)
future_months <- seq(last_date + months(1), by = "month", length.out = 6)

future_data <- data.frame(
  month_date = future_months,
  time_index = (max(monthly_data$time_index) + 1):(max(monthly_data$time_index) + 6)
)

# Predikcia s konfidenčným intervalom
predictions_linear <- predict(model_linear, future_data, interval = "confidence", level = 0.95)
predictions_poly <- predict(model_poly, future_data, interval = "confidence", level = 0.95)

forecast_results <- data.frame(
  month_date = future_months,
  predicted_linear = predictions_linear[, "fit"],
  linear_lower = predictions_linear[, "lwr"],
  linear_upper = predictions_linear[, "upr"],
  predicted_poly = predictions_poly[, "fit"],
  poly_lower = predictions_poly[, "lwr"],
  poly_upper = predictions_poly[, "upr"]
)

cat("🔮 Predikcia tržieb na nasledujúcich 6 mesiacov:\n\n")
cat("Lineárny model:\n")
print(forecast_results %>% 
        select(month_date, predicted_linear, linear_lower, linear_upper) %>%
        mutate(across(where(is.numeric), ~round(., 2))))

cat("\nPolynomiálny model:\n")
print(forecast_results %>% 
        select(month_date, predicted_poly, poly_lower, poly_upper) %>%
        mutate(across(where(is.numeric), ~round(., 2))))

# Vizualizácia 4: Forecast
combined_data <- bind_rows(
  monthly_data %>% 
    select(month_date, revenue) %>% 
    mutate(type = "Historické"),
  forecast_results %>% 
    select(month_date, revenue = predicted_poly) %>% 
    mutate(type = "Predikcia")
)

p4 <- ggplot() +
  geom_line(data = monthly_data, 
            aes(x = month_date, y = revenue / 1000), 
            color = "#2E86AB", size = 1.2) +
  geom_line(data = forecast_results, 
            aes(x = month_date, y = predicted_poly / 1000), 
            color = "#E74C3C", size = 1.2, linetype = "dashed") +
  geom_ribbon(data = forecast_results,
              aes(x = month_date, ymin = poly_lower / 1000, ymax = poly_upper / 1000),
              alpha = 0.2, fill = "#E74C3C") +
  geom_vline(xintercept = last_date, linetype = "dotted", color = "gray50") +
  annotate("text", x = last_date, y = max(monthly_data$revenue) / 1000 * 1.1,
           label = "Začiatok predikcie", hjust = -0.1, size = 3.5) +
  labs(title = "Predikcia mesačných tržieb na 6 mesiacov",
       subtitle = "Polynomiálny model s 95% konfidenčným intervalom",
       x = "Dátum", y = "Tržby (tisíce USD)") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14)
  )

print(p4)
ggsave("output/plots/15_sales_forecast.png", p4, width = 12, height = 6, dpi = 300)
cat("\n✓ Graf uložený: output/plots/15_sales_forecast.png\n")


# ================================================================================
# ČASŤ 6: ANALÝZA ZÁKAZNÍCKEJ HODNOTY (CLV PREDICTION)
# ================================================================================

cat("\n\n📊 ČASŤ 6: Predikcia zákazníckej hodnoty (CLV)\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Načítanie zákazníckych dát pre CLV analýzu
customer_metrics <- dbGetQuery(con, "
  SELECT 
    c.customerNumber,
    c.customerName,
    c.country,
    c.creditLimit,
    COUNT(DISTINCT o.orderNumber) as total_orders,
    SUM(od.quantityOrdered * od.priceEach) as total_spent,
    AVG(od.quantityOrdered * od.priceEach) as avg_order_value,
    DATEDIFF(MAX(o.orderDate), MIN(o.orderDate)) as customer_lifetime_days,
    DATEDIFF(CURDATE(), MAX(o.orderDate)) as days_since_last_order
  FROM customers c
  INNER JOIN orders o ON c.customerNumber = o.customerNumber
  INNER JOIN orderdetails od ON o.orderNumber = od.orderNumber
  GROUP BY c.customerNumber
  HAVING total_orders >= 3
")

cat(sprintf("Zákazníkov s min. 3 objednávkami: %d\n\n", nrow(customer_metrics)))

# CLV predikčný model
clv_model <- lm(total_spent ~ total_orders + avg_order_value + 
                customer_lifetime_days + creditLimit, 
                data = customer_metrics)

cat("═══ CLV PREDIKČNÝ MODEL ═══\n")
print(summary(clv_model))

# Predikcia budúcej hodnoty
customer_metrics$predicted_clv <- predict(clv_model, customer_metrics)
customer_metrics$clv_gap <- customer_metrics$predicted_clv - customer_metrics$total_spent

# Identifikácia high-potential zákazníkov
high_potential <- customer_metrics %>%
  filter(clv_gap > 0) %>%
  arrange(desc(clv_gap)) %>%
  head(20)

cat("\n🎯 Top 20 zákazníkov s najväčším potenciálom rastu:\n")
print(high_potential %>% 
        select(customerName, country, total_spent, predicted_clv, clv_gap) %>%
        mutate(across(where(is.numeric), ~round(., 2))),
      row.names = FALSE)

# Vizualizácia 5: CLV actual vs predicted
p5 <- ggplot(customer_metrics, aes(x = total_spent / 1000, y = predicted_clv / 1000)) +
  geom_point(alpha = 0.5, color = "#3498DB") +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "red") +
  geom_smooth(method = "lm", se = TRUE, color = "#2ECC71") +
  labs(title = "CLV Analýza: Skutočná vs Predikovaná hodnota",
       subtitle = "Červená čiara = perfektná predikcia",
       x = "Skutočné výdavky (tisíce USD)",
       y = "Predikované výdavky (tisíce USD)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14))

print(p5)
ggsave("output/plots/16_clv_prediction.png", p5, width = 10, height = 8, dpi = 300)
cat("\n✓ Graf uložený: output/plots/16_clv_prediction.png\n")


# ================================================================================
# ČASŤ 7: CHURN RISK ANALÝZA
# ================================================================================

cat("\n\n📊 ČASŤ 7: Analýza rizika churn (strata zákazníka)\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Kategorizácia rizika churn
customer_metrics <- customer_metrics %>%
  mutate(
    churn_risk = case_when(
      days_since_last_order > 365 ~ "Vysoké riziko",
      days_since_last_order > 180 ~ "Stredné riziko",
      days_since_last_order > 90 ~ "Nízke riziko",
      TRUE ~ "Aktívny"
    ),
    churn_risk = factor(churn_risk, 
                        levels = c("Aktívny", "Nízke riziko", 
                                   "Stredné riziko", "Vysoké riziko"))
  )

churn_summary <- customer_metrics %>%
  group_by(churn_risk) %>%
  summarise(
    count = n(),
    total_revenue = sum(total_spent),
    avg_revenue = mean(total_spent),
    .groups = 'drop'
  ) %>%
  mutate(
    pct_customers = round(count / sum(count) * 100, 2),
    pct_revenue = round(total_revenue / sum(total_revenue) * 100, 2)
  )

cat("⚠️ Distribúcia churn rizika:\n")
print(churn_summary, row.names = FALSE)

# Vizualizácia 6: Churn risk
p6 <- ggplot(churn_summary, aes(x = churn_risk, y = count, fill = churn_risk)) +
  geom_col(alpha = 0.8) +
  geom_text(aes(label = sprintf("%d\n(%.1f%%)", count, pct_customers)),
            vjust = -0.5, size = 4) +
  scale_fill_manual(values = c("Aktívny" = "#2ECC71",
                                 "Nízke riziko" = "#F39C12",
                                 "Stredné riziko" = "#E67E22",
                                 "Vysoké riziko" = "#E74C3C")) +
  labs(title = "Distribúcia zákazníkov podľa churn rizika",
       subtitle = "Založené na dňoch od poslednej objednávky",
       x = "Úroveň rizika", y = "Počet zákazníkov",
       fill = "Churn riziko") +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.position = "none"
  )

print(p6)
ggsave("output/plots/17_churn_risk.png", p6, width = 10, height = 6, dpi = 300)
cat("\n✓ Graf uložený: output/plots/17_churn_risk.png\n")


# ================================================================================
# ČASŤ 8: KORELÁČNÁ ANALÝZA
# ================================================================================

cat("\n\n📊 ČASŤ 8: Koreláčná analýza kľúčových metrík\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Výber numerických premenných
correlation_data <- customer_metrics %>%
  select(total_orders, total_spent, avg_order_value, 
         customer_lifetime_days, creditLimit, days_since_last_order)

# Výpočet korelačnej matice
cor_matrix <- cor(correlation_data, use = "complete.obs")

cat("📊 Korelačná matica:\n")
print(round(cor_matrix, 3))

# Konverzia pre vizualizáciu
cor_melted <- as.data.frame(as.table(cor_matrix))
names(cor_melted) <- c("Var1", "Var2", "Correlation")

# Vizualizácia 7: Correlation heatmap
p7 <- ggplot(cor_melted, aes(x = Var1, y = Var2, fill = Correlation)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", Correlation)), size = 3) +
  scale_fill_gradient2(low = "#E74C3C", mid = "white", high = "#2ECC71",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(title = "Korelačná matica kľúčových metrík",
       x = "", y = "", fill = "Korelácia") +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

print(p7)
ggsave("output/plots/18_correlation_matrix.png", p7, width = 10, height = 8, dpi = 300)
cat("\n✓ Graf uložený: output/plots/18_correlation_matrix.png\n")


# ================================================================================
# ČASŤ 9: POROVNANIE MODELOV A METRIKY
# ================================================================================

cat("\n\n📊 ČASŤ 9: Súhrnné porovnanie modelov\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Výpočet MAE, RMSE, MAPE
calculate_metrics <- function(actual, predicted) {
  mae <- mean(abs(actual - predicted))
  rmse <- sqrt(mean((actual - predicted)^2))
  mape <- mean(abs((actual - predicted) / actual)) * 100
  
  return(data.frame(MAE = mae, RMSE = rmse, MAPE = mape))
}

model_comparison <- data.frame(
  Model = c("Lineárny", "Polynomiálny", "Multiple Regression"),
  R_squared = c(
    summary(model_linear)$r.squared,
    summary(model_poly)$r.squared,
    summary(model_multiple)$r.squared
  ),
  Adj_R_squared = c(
    summary(model_linear)$adj.r.squared,
    summary(model_poly)$adj.r.squared,
    summary(model_multiple)$adj.r.squared
  ),
  AIC = c(AIC(model_linear), AIC(model_poly), AIC(model_multiple))
)

# Pridanie error metrík
model_comparison <- cbind(
  model_comparison,
  rbind(
    calculate_metrics(monthly_data$revenue, monthly_data$predicted_linear),
    calculate_metrics(monthly_data$revenue, monthly_data$predicted_poly),
    calculate_metrics(monthly_data$revenue, monthly_data$predicted_multiple)
  )
)

cat("📊 Porovnanie výkonnosti modelov:\n")
print(model_comparison, row.names = FALSE)

cat("\n💡 Interpretácia:\n")
best_model <- model_comparison$Model[which.max(model_comparison$R_squared)]
cat(sprintf("  • Najlepší model: %s (najvyššie R²)\n", best_model))
cat(sprintf("  • R² od %.4f do %.4f\n", 
            min(model_comparison$R_squared), 
            max(model_comparison$R_squared)))
cat(sprintf("  • MAPE (chybovosť): %.2f%% - %.2f%%\n",
            min(model_comparison$MAPE),
            max(model_comparison$MAPE)))


# ================================================================================
# ČASŤ 10: EXPORT VÝSLEDKOV
# ================================================================================

cat("\n\n📊 ČASŤ 10: Export výsledkov\n")
cat("────────────────────────────────────────────────────────────────\n\n")

# Export forecastu
write.csv(forecast_results, "output/sales_forecast.csv", row.names = FALSE)
cat("✓ Forecast: output/sales_forecast.csv\n")

# Export high-potential zákazníkov
write.csv(high_potential, "output/high_potential_customers.csv", row.names = FALSE)
cat("✓ High-potential zákazníci: output/high_potential_customers.csv\n")

# Export churn analýzy
churn_customers <- customer_metrics %>%
  filter(churn_risk %in% c("Stredné riziko", "Vysoké riziko")) %>%
  arrange(desc(days_since_last_order))

write.csv(churn_customers, "output/churn_risk_customers.csv", row.names = FALSE)
cat("✓ Churn riziko: output/churn_risk_customers.csv\n")

# Export porovnania modelov
write.csv(model_comparison, "output/model_comparison.csv", row.names = FALSE)
cat("✓ Porovnanie modelov: output/model_comparison.csv\n")

# Uloženie do MySQL
dbWriteTable(con, "analysis_sales_forecast", forecast_results, 
             overwrite = TRUE, row.names = FALSE)
cat("✓ Forecast uložený do MySQL: analysis_sales_forecast\n")

dbWriteTable(con, "analysis_high_potential", high_potential, 
             overwrite = TRUE, row.names = FALSE)
cat("✓ High-potential zákazníci uložení do MySQL: analysis_high_potential\n")

dbWriteTable(con, "analysis_churn_risk", churn_customers, 
             overwrite = TRUE, row.names = FALSE)
cat("✓ Churn riziko uložené do MySQL: analysis_churn_risk\n")


# ================================================================================
# BONUS: BUSINESS INSIGHTS A ODPORÚČANIA
# ================================================================================

cat("\n\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("  📊 BUSINESS INSIGHTS A ODPORÚČANIA\n")
cat("════════════════════════════════════════════════════════════════\n\n")

cat("🎯 KĽÚČOVÉ ZISTENIA:\n\n")

# 1. Trend analýza
avg_monthly_growth <- (tail(monthly_data$revenue, 1) - head(monthly_data$revenue, 1)) / 
                      nrow(monthly_data)
cat(sprintf("1. TREND PREDAJA:\n"))
cat(sprintf("   • Priemerný mesačný rast: $%.2f\n", avg_monthly_growth))
cat(sprintf("   • Predikcia nasledujúceho mesiaca: $%.2f\n", 
            forecast_results$predicted_poly[1]))

# 2. Zákaznícke riziko
high_risk_count <- sum(customer_metrics$churn_risk == "Vysoké riziko")
high_risk_revenue <- sum(customer_metrics$total_spent[
  customer_metrics$churn_risk == "Vysoké riziko"])

cat(sprintf("\n2. CHURN RIZIKO:\n"))
cat(sprintf("   • Zákazníkov s vysokým rizikom: %d\n", high_risk_count))
cat(sprintf("   • Ohrozené tržby: $%.2f\n", high_risk_revenue))
cat(sprintf("   • Odporúčanie: Re-engagement kampaň pre týchto zákazníkov\n"))

# 3. Growth opportunity
total_potential <- sum(high_potential$clv_gap)
cat(sprintf("\n3. GROWTH PRÍLEŽITOSTI:\n"))
cat(sprintf("   • Identifikovaných high-potential zákazníkov: %d\n", nrow(high_potential)))
cat(sprintf("   • Potenciálne dodatočné tržby: $%.2f\n", total_potential))
cat(sprintf("   • Odporúčanie: Targeted upsell a cross-sell kampane\n"))


# ================================================================================
# UZAVRETIE
# ================================================================================

close_db_connection(con)

cat("\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("  ✓ SCRIPT 04 ÚSPEŠNE DOKONČENÝ\n")
cat("════════════════════════════════════════════════════════════════\n")
cat("\n")
cat("Vytvorené výstupy:\n")
cat("  • 7 grafov v output/plots/\n")
cat("  • 4 CSV súbory v output/\n")
cat("  • 3 nové tabuľky v MySQL databáze\n")
cat("  • Business insights a odporúčania\n")
cat("\n")
cat("✨ VŠETKY ANALÝZY DOKONČENÉ! ✨\n")
cat("\n")