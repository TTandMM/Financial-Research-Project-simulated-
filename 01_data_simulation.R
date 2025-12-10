library(dplyr)
library(ggplot2)

set.seed(123)

n_companies <- 100
n_years <- 8

company_base <- data.frame(
  company_id = 1:n_companies,
  company_name = paste0("Firm_", sprintf("%03d", 1:n_companies)),
  industry = sample(c("Real Estate", "Manufacturing", "Technology", "Consumer Goods"), 
                    n_companies, replace = TRUE, prob = c(0.3, 0.25, 0.25, 0.2)),
  region = sample(c("East", "South", "West", "North"), n_companies, replace = TRUE),
  base_quality = rnorm(n_companies, 0, 0.5), # Unobserved management quality
  innate_leverage_pref = runif(n_companies, 0.4, 0.8) # Company's natural leverage tendency
)

financial_data <- data.frame()

for (i in 1:n_companies) {
  for (year in 2016:2023) {
    year_index <- year - 2015
    
    macro_growth <- 0.03 + 0.005 * year_index # General growth trend
    crisis_effect <- ifelse(year >= 2020, -0.02, 0) # COVID impact
    recovery_effect <- ifelse(year >= 2021, 0.015, 0) # Post-COVID recovery
    
    management_effect <- company_base$base_quality[i] * 0.1
    industry_shock <- rnorm(1, 0, 0.02)

    total_assets <- exp(20 + 0.1 * year_index + management_effect + rnorm(1, 0, 0.1))
    
    leverage <- company_base$innate_leverage_pref[i] + 
      0.1 * company_base$base_quality[i] + 
      crisis_effect + 
      rnorm(1, 0, 0.05)
    leverage <- max(0.2, min(0.9, leverage))

    base_profitability <- 0.08 + management_effect * 0.15 - leverage * 0.1
    roa <- base_profitability + industry_shock + rnorm(1, 0, 0.02)

    current_ratio <- 1.5 - leverage * 0.8 + rnorm(1, 0, 0.3)
    asset_turnover <- 0.6 + management_effect * 0.1 + rnorm(1, 0, 0.05)
    
    financial_data <- rbind(financial_data, data.frame(
      company_id = company_base$company_id[i],
      company_name = company_base$company_name[i],
      industry = company_base$industry[i],
      region = company_base$region[i],
      year = year,
      total_assets = total_assets,
      total_liabilities = total_assets * leverage,
      net_income = total_assets * roa,
      current_assets = total_assets * (0.3 + rnorm(1, 0, 0.05)),
      current_liabilities = total_assets * leverage * (0.4 + rnorm(1, 0, 0.05)),
      revenue = total_assets * asset_turnover
    ))
  }
}

financial_data <- financial_data %>%
  mutate(
    leverage_ratio = total_liabilities / total_assets,
    roa = net_income / total_assets,
    current_ratio = current_assets / current_liabilities,
    size_log = log(total_assets)
  )

write.csv(financial_data, "data/raw/simulated_financial_data.csv", row.names = FALSE)

cat("Simulated data generation completed!\n")
cat("Dataset contains", nrow(financial_data), "observations from", n_companies, "companies\n")