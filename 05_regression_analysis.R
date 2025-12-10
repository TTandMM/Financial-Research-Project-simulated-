library(dplyr)
library(plm)
library(lmtest)

cleaned_data <- read.csv("data/processed/cleaned_financial_data.csv")

panel_data <- cleaned_data %>%
  arrange(company_id, year) %>%
  mutate(
    size_log = log(total_assets)
  )

panel_data <- pdata.frame(panel_data, index = c("company_id", "year"))

model1 <- plm(roa ~ leverage_lag + size_log + current_ratio + factor(industry),
              data = panel_data, model = "pooling")

model2 <- plm(roa ~ leverage_lag + size_log + current_ratio,
              data = panel_data, model = "within")

model3 <- plm(roa ~ leverage_lag + size_log + current_ratio,
              data = panel_data, model = "random")

sink("output/tables/regression_results.txt")
cat("REGRESSION ANALYSIS RESULTS\n")
cat("==========================\n")

cat("MODEL 1: Pooled OLS\n")
cat("-------------------\n")
print(summary(model1))

cat("\nMODEL 2: Fixed Effects\n")
cat("---------------------\n")
print(summary(model2))

cat("\nMODEL 3: Random Effects\n")
cat("----------------------\n")
print(summary(model3))

cat("\nHAUSMAN TEST (Fixed vs Random Effects)\n")
cat("--------------------------------------\n")
print(phtest(model2, model3))
sink()

cat("Regression analysis completed! Results saved to output/tables/regression_results.txt\n")