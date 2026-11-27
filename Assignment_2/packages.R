## BDA400 Assignment 2 - Shahad Rasool
## packages.R : install + load the packages needed for the project
## (only need to run the install lines once)

install.packages("quantmod")   # this also pulls in xts, zoo and TTR
install.packages("TTR")

library(quantmod)
library(TTR)

# check versions
packageVersion("quantmod")
packageVersion("TTR")
packageVersion("xts")
