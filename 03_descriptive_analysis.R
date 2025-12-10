library(dplyr)
library(ggplot2)

cleaned_data <- read.csv("data/processed/cleaned_financial_data.csv")

yearly_summary <- cleaned_data %>%
  group_by(year) %>%
  summarise(
    n_companies = n_distinct(company_id),
    avg_leverage = mean(leverage_ratio),
    avg_roa = mean(roa),
    avg_current_ratio = mean(current_ratio),
    sd_leverage = sd(leverage_ratio)
  )

print("Yearly Summary Statistics:")
print(yearly_summary)

industry_analysis <- cleaned_data %>%
  group_by(industry) %>%
  summarise(
    companies = n_distinct(company_id),
    avg_leverage = mean(leverage_ratio),
    avg_roa = mean(roa)
  )

print("Industry Analysis:")
print(industry_analysis)

write.csv(yearly_summary, "output/tables/yearly_summary_stats.csv", row.names = FALSE)
write.csv(industry_analysis, "output/tables/industry_analysis.csv", row.names = FALSE)