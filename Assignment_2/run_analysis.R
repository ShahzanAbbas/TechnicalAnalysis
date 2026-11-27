## BDA400 Assignment 2 - Shahad Rasool
## run_analysis.R : runs everything in order
## (set working directory to the Assignment_2 folder first)

source("functions.R")
source("display.R")

# 1. load the data for every ticker in portfolio.txt
stocks <- load_stock_data("portfolio.txt", years = 1)

# 2. stats for each stock
results <- lapply(stocks, calculate_statistics)
stats_df <- stats_table(results)

# 3. show everything
show_data(stocks)
print(stats_df)
for (tk in names(results)) show_card(results[[tk]], tk)

# 4. charts
for (tk in names(results)) {
  plot_with_sma(results[[tk]], tk)
  plot_candles(stocks[[tk]], tk)
}
plot_returns_box(results)

# save the stats table for the next assignment
write.csv(stats_df, "portfolio_stats.csv")
