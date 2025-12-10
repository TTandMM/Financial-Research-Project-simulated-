library(dplyr)

financial_data <- read.csv("data/raw/simulated_financial_data.csv")

cleaned_data <- financial_data %>%
  filter(
    !is.na(leverage_ratio),
    !is.na(roa),
    leverage_ratio > 0 & leverage_ratio < 1,
    current_ratio > 0,
    total_assets > 0,
    net_income > -total_assets * 0.1 
  ) %>%
  group_by(company_id) %>%
  mutate(
    leverage_lag = lag(leverage_ratio),
    roa_lag = lag(roa)
  ) %>%
  ungroup() %>%
  filter(!is.na(leverage_lag)) 

write.csv(cleaned_data, "data/processed/cleaned_financial_data.csv", row.names = FALSE)

cat("Data cleaning completed!\n")
cat("Final dataset:", nrow(cleaned_data), "observations\n")
cat("Companies remaining:", n_distinct(cleaned_data$company_id), "\n")