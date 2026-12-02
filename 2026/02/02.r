rm(list=ls())
library(data.table)
library(testthat)
source("../../handy.R")
ex <- get_and_save_example_input()
input <- get_and_save_input()

# Q1
# the waypoints are a repeating string.
# so just get the position mod6 and then work out when you need to +6 to
#  handle the r -> r case
calc_dist <- function (prog, wps=chars('roygbv')) {
  instructions <- prog
  if (length(prog) == 1)
    instructions <- chars(prog)
  # let's go 0-based because this is f'n stupid
  n <- length(wps)
  is <- match(instructions, wps) 
  
  # 0-based positions
  diff_mod6 <- c(is[1] - 1, diff(is) %% n)
  
  # if diff is 0 it's a + wrap-around
  dist <- sum(ifelse(diff_mod6 == 0, n, diff_mod6))
  return(dist)
}

library(testthat)
expect_equal(calc_dist('roygbv'), 11)
expect_equal(calc_dist('vbgyor'), 30)
expect_equal(calc_dist('vvvvvv'), 35)
calc_dist(input)

# part 2: fark me
# OK so you always get max distance going self -> self (e.g. r->r, o->o)
# means the answer is all like letters together, and it's just the order in
#  which you arrange the r o y g b v
# Going from r -> r at the start is most expensive (since you start on an r)
# then just go backwards so that you walk the most distance to the next letter

# tests...
# unique(chars('groovyyoyo'))
# table(chars('groovyyoyo'))
# calc_dist('rvgyyyoooo')

# r v b g y o   is the biggest distance
best_order <- chars('rvbgyo')
freqs <- table(chars(input))

# not all letters are there, just skip them
next_best <- best_order[best_order %in% names(freqs)]

rearranged_program <- rep(
  next_best,
  freqs[next_best]
)
calc_dist(rearranged_program)

# dumbos