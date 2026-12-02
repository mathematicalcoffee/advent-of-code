rm(list=ls())
library(testthat)
source("../../handy.R")
ex <- get_and_save_example_input()
input <- get_and_save_input()

# Q1
freqs <- sort(table(input), decreasing=TRUE)
top3 <- as.integer(names(freqs)[1:3])
prod(top3)

# Q2
n3 <- function (x, decreasing, n=3) {
  freqs <- sort(table(x), decreasing=decreasing)
  top3 <- as.integer(names(freqs)[1:n])
  return(prod(top3))
}

expect_equal(n3(ex, TRUE), 186276)
expect_equal(n3(input, TRUE), 71020800)
expect_equal(n3(ex, FALSE), 193050)

n3(input, FALSE)
