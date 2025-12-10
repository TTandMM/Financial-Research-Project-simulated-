library(dplyr)

cleaned_data <- read.csv("data/processed/cleaned_financial_data.csv")

portfolio_results <- cleaned_data %>%
  group_by(year) %>%
  mutate(
    leverage_tercile = cut(leverage_ratio,
                           breaks = quantile(leverage_ratio, probs = c(0, 0.33, 0.67, 1), na.rm = TRUE),
                           labels = c("Low Leverage", "Medium Leverage", "High Leverage"),
                           include.lowest = TRUE)
  ) %>%
  group_by(year, leverage_tercile) %>%
  summarise(
    n_companies = n(),
    avg_leverage = mean(leverage_ratio),
    avg_roa = mean(roa),
    avg_current_ratio = mean(current_ratio),
    roa_volatility = sd(roa),
    .groups = 'drop'
  )

hedge_returns <- portfolio_results %>%
  select(year, leverage_tercile, avg_roa) %>%
  tidyr::pivot_wider(names_from = leverage_tercile, values_from = avg_roa) %>%
  mutate(
    hedge_return = `Low Leverage` - `High Leverage`
  )

print("Portfolio Performance:")
print(portfolio_results)

print("Hedge Portfolio Returns (Low - High Leverage):")
print(hedge_returns)

write.csv(portfolio_results, "output/tables/portfolio_analysis.csv", row.names = FALSE)
write.csv(hedge_returns, "output/tables/hegde_portfolio_returns.csv", row.names = FALSE)