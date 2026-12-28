

# 1. Load packages
library(quantmod)
library(PerformanceAnalytics)
library(ggplot2)
library(dplyr)
library(tidyr)

# 2. Pull 5 years of daily price data from Yahoo Finance
start_date <- Sys.Date() - (365 * 5)
getSymbols(c("SPY", "AGG"), from = start_date, auto.assign = TRUE)

# 3. Grab Adjusted Close prices & calculate daily percentage returns
prices <- merge(Ad(SPY), Ad(AGG))
colnames(prices) <- c("SPY", "AGG")
returns <- na.omit(ROC(prices, type = "discrete"))

# 4. Build 60/40 Portfolio (rebalanced quarterly) & compare to 100% SPY
port_60_40 <- Return.portfolio(returns, weights = c(0.60, 0.40), rebalance_on = "quarters")
colnames(port_60_40) <- "60/40 Portfolio"

comp <- merge(returns$SPY, port_60_40)
colnames(comp) <- c("100% SPY", "60/40 Portfolio")

# 5. Print key risk & return metrics to Console
cat("\n--- ANNUALIZED RETURNS, VOLATILITY & SHARPE RATIO ---\n")
print(table.AnnualizedReturns(comp, Rf = 0.04 / 252))

cat("\n--- MAXIMUM DRAWDOWN ---\n")
print(maxDrawdown(comp))

# 6. Prepare data & graph cumulative growth of $10,000
cum_df <- data.frame(
  Date = index(comp),
  SPY_100 = as.numeric(cumprod(1 + comp$`100% SPY`)) * 10000,
  Port_60_40 = as.numeric(cumprod(1 + comp$`60/40 Portfolio`)) * 10000
) %>%
  pivot_longer(
    cols = c(SPY_100, Port_60_40),
    names_to = "Allocation",
    values_to = "Value"
  ) %>%
  mutate(
    Allocation = recode(
      Allocation,
      SPY_100 = "100% SPY",
      Port_60_40 = "60/40 Portfolio"
    )
  )

p <- ggplot(cum_df, aes(x = Date, y = Value, color = Allocation)) +
  geom_line(linewidth = 0.9) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title = "5-Year Cumulative Growth of $10,000: 60/40 vs. 100% SPY",
    subtitle = "Quarterly rebalanced portfolio (SPY / AGG)",
    y = "Portfolio Value",
    x = "",
    color = "Portfolio"
  ) +
  theme_minimal()

# 7. Display plot & save high-res PNG to your working directory
print(p)
ggsave("portfolio_backtest.png", plot = p, width = 8, height = 5, dpi = 300)