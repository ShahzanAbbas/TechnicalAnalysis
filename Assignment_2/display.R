## BDA400 Assignment 2 - Shahad Rasool
## display.R : functions for showing the data and the stats

library(quantmod)


## show_data()
## prints the first and last few rows of every stock
show_data <- function(stocks, n = 3) {
  for (tk in names(stocks)) {
    df <- stocks[[tk]]
    cat("\n####", tk, "|", nrow(df), "rows |", format(df$date[1]), "->",
        format(df$date[nrow(df)]), "####\n")
    print(rbind(head(df, n), tail(df, n)), row.names = FALSE, digits = 6)
  }
}


## show_card()
## a small "key stats" card, kind of like the box on google/yahoo finance
show_card <- function(res, tk) {
  d <- res$data
  s <- res$stats
  n <- nrow(d)
  chg <- d$close[n] - d$close[n - 1]
  trend <- ifelse(s$last_close > s$sma50, "ABOVE", "BELOW")

  cat("\n+-------------------------------+\n")
  cat(sprintf("| %-8s %10.2f %+9.2f |\n", tk, d$close[n], chg))
  cat("+-------------------------------+\n")
  cat(sprintf("| %-18s %10s |\n", "date", format(d$date[n])))
  cat(sprintf("| %-18s %10.2f |\n", "day high", d$high[n]))
  cat(sprintf("| %-18s %10.2f |\n", "day low", d$low[n]))
  cat(sprintf("| %-18s %10.2f |\n", "1y high", s$max))
  cat(sprintf("| %-18s %10.2f |\n", "1y low", s$min))
  cat(sprintf("| %-18s %10.2f |\n", "10 day SMA", s$sma10))
  cat(sprintf("| %-18s %10.2f |\n", "50 day SMA", s$sma50))
  cat(sprintf("| %-18s %10s |\n", "price vs 50 SMA", trend))
  cat("+-------------------------------+\n")
}


## plot_with_sma()
## close price with the 10 and 50 day moving averages
plot_with_sma <- function(res, tk) {
  d <- res$data
  plot(d$date, d$close, type = "l", col = "black",
       main = paste(tk, "- close price, 10 & 50 day SMA"),
       xlab = "", ylab = "price")
  lines(d$date, d$sma_short, col = "blue", lty = 2)
  lines(d$date, d$sma_long, col = "red", lwd = 2)
  legend("topleft", c("close", "SMA 10", "SMA 50"),
         col = c("black", "blue", "red"), lty = c(1, 2, 1), cex = 0.8)
}


## plot_candles()
## candlestick chart of the last ~3 months with volume (quantmod chart_Series)
plot_candles <- function(df, tk, days = 65) {
  df <- tail(df, days)
  x <- xts(df[, c("open", "high", "low", "close", "volume")], order.by = df$date)
  colnames(x) <- c("Open", "High", "Low", "Close", "Volume")
  print(chart_Series(x, name = paste(tk, "(last 3 months)"), TA = "add_Vo()"))
}


## plot_returns_box()
## boxplot of the daily returns for every stock so I can compare the risk
plot_returns_box <- function(results) {
  rets <- lapply(results, function(r) r$data$return * 100)
  boxplot(rets, main = "Daily returns (%) by stock", ylab = "% change",
          las = 2, col = "grey90")
  abline(h = 0, lty = 3)
}
