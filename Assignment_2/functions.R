## BDA400 Assignment 2 - Shahad Rasool
## functions.R : loading the stock data + computing the statistics

library(quantmod)
library(TTR)


## load_stock_data()
## reads the tickers from portfolio.txt and downloads daily prices
## from yahoo for each one. returns a named list of data frames
## (one data frame per ticker).
load_stock_data <- function(path = "portfolio.txt", years = 1) {
  # scan() skips the comment line because of comment.char
  tickers <- scan(path, what = "character", comment.char = "#", quiet = TRUE)
  tickers <- toupper(trimws(tickers))
  start <- Sys.Date() - 365 * years

  data_env <- new.env()   # getSymbols puts each ticker in here
  ok <- character(0)

  for (tk in tickers) {
    res <- try(getSymbols(tk, src = "yahoo", from = start, env = data_env),
               silent = TRUE)
    if (inherits(res, "try-error")) {
      cat("  !! could not load", tk, "\n")
    } else {
      cat("  loaded", tk, "\n")
      ok <- c(ok, tk)
    }
  }

  # turn every xts object into a normal data frame with short column names
  out <- lapply(ok, function(tk) {
    x  <- get(tk, envir = data_env)
    df <- data.frame(date = as.Date(index(x)), coredata(x))
    names(df) <- c("date", "open", "high", "low", "close", "volume", "adjusted")
    na.omit(df)
  })
  names(out) <- ok
  out
}


## get_mode()
## R doesnt have a mode function for stats (mode() gives the type).
## prices almost never repeat exactly so I round to the nearest dollar
## and then take the value that shows up the most with table().
get_mode <- function(v) {
  tbl <- table(round(v, 0))
  as.numeric(names(tbl)[which.max(tbl)])
}


## calculate_statistics()
## input : one stock data frame
## adds 10 and 50 day moving averages + daily returns to the data,
## and works out mean, median, mode, sd etc of the closing price.
calculate_statistics <- function(df, short = 10, long = 50) {
  cl <- df$close

  df$sma_short <- SMA(cl, n = short)
  df$sma_long  <- SMA(cl, n = long)
  df$return    <- c(NA, diff(cl) / head(cl, -1))   # daily % change

  stats <- list(
    mean       = mean(cl),
    median     = median(cl),
    mode       = get_mode(cl),
    sd         = sd(cl),
    min        = min(cl),
    max        = max(cl),
    avg_ret_pct = mean(df$return, na.rm = TRUE) * 100,
    vol_pct    = sd(df$return, na.rm = TRUE) * 100,   # daily volatility
    last_close = tail(cl, 1),
    sma10      = tail(df$sma_short, 1),
    sma50      = tail(df$sma_long, 1)
  )

  list(data = df, stats = stats)
}


## stats_table()
## puts the stats of all the stocks into one data frame (1 row per stock)
stats_table <- function(results) {
  tab <- t(sapply(results, function(r) unlist(r$stats)))
  round(as.data.frame(tab), 2)
}
