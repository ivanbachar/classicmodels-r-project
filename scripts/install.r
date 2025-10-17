# Nastavenie CRAN mirror (dôležité!)
options(repos = c(CRAN = "https://cloud.r-project.org"))

# Inštalácia po jednom

install.packages("dplyr")        # ← tento vám chýba
install.packages("ggplot2")
install.packages("tidyr")
install.packages("lubridate")
install.packages("readr")