rm(list=ls())
library(data.table)
library(testthat)
source("../../handy.R")
ex <- get_and_save_example_input()
input <- get_and_save_input()

barcode <- chars('rgbrgbrgbr')

# inverse of chars
collapse0 <- function(...) { collapse(..., sep='') }

# print instructions
bprint <- function(instructions, len) {
  rep(instructions, length.out=len)
}

expect_equal(bprint(chars('rgb'), 10), chars('rgbrgbrgbr'))

# operates on strings
instruction_produces <- function(instruction_str, barcode_str) {
  instruction_produces_v(
    chars(instruction_str),
    chars(barcode_str)
  ) 
}

# operates on vectors of characters
#  (should probs use factors/ints not characters for faster R)
instruction_produces_v <- function(instructions, barcode) {
  n_instructions <- length(instructions)
  fps <- fixed_points(barcode)
  
  # grug brain, recycle the instructions to match the length
  # output <- bprint(instructions, length(barcode))
  # only non-? need to match  
  # isTRUE(all(output[fixed_points] == barcode[fixed_points]))
 
  # smarter version... 
  # should be able to operate mod |instructions| rather than actually repeating
  #  the string out. Instead for each fixed point find what instruction character
  #  it would map to and compare it.
  # cursed 1-based integers!!
  fps_in_instruction_coords <- ((fps - 1) %% n_instructions) + 1
  
  isTRUE(all(
    instructions[fps_in_instruction_coords] == barcode[fps]
  ))
}

# return coordinates of fixed chars
fixed_points <- function(barcode) {
  which(barcode != '?')
}


# rgbrgbrgbr -> rgb
expect_true(instruction_produces('rgb', ex[1]))
# ?rv
expect_true(instruction_produces('vr', ex[2]))
# o??v???y
expect_true(instruction_produces('ovyvo', ex[3]))
# ??bg?v??
expect_true(instruction_produces('bvbg', ex[4]))
# ??b?????
expect_true(instruction_produces('b', ex[5]))
# ???
expect_true(instruction_produces('b', ex[6]))

min_instructions <- function (barcode_str) {
  barcode <- chars(barcode_str)
  n <- length(barcode)
  fps <- fixed_points(barcode)
  
  # all question-marks or only 1 unique char
  if (length(fps) <= 1)
    return(1)
 
  n.instructions <- 1
  while (n.instructions <= length(barcode)) {
    # If the instruction sequence is valid, every `n`th character from 1 through
    #  to full instruction set, will be exactly the same character.
    # So we will check.
    
    good <- TRUE 
    for (start.i in 1:n.instructions) {
      # only bother checking the non-question marks
      every_nth_char <- intersect(fps, seq(start.i, n, by=n.instructions))
      if (uniqueN(barcode[every_nth_char]) > 1) {
        # means there's more than 1 character every nth character - no good.
        good <- FALSE
        break
      }
    }
    if (good) # means the whole instruction length produced
      return(n.instructions)
    n.instructions <- n.instructions + 1
  }
  stop("Unreachable?")
  # this is slower than I thought. I suppose that instead of generating the
  #  entire set of 'every nth instruction' I could simply go one at a time
  #  and quit the first time I see a non-'?' character that I have not seen
  #  before.
}

# rgbrgbrgbr -> rgb
expect_equal(min_instructions(ex[1]), 3)
# ?rv
expect_equal(min_instructions(ex[2]), 2)
# o??v???y
expect_equal(min_instructions(ex[3]), 5)
# ??bg?v??
expect_equal(min_instructions(ex[4]), 4)
# ??b?????
expect_equal(min_instructions(ex[5]), 1)
# ???
expect_equal(min_instructions(ex[6]), 1)

# --- this is pretty slow ---
# part 1
o <- Map(min_instructions, input)
sum(unlist(o))

# part 2 - very surprised my part 1 translates!
p2 <- collapse0(input)
print(n <- min_instructions(p2))


# ------- draw a picture time ??? -------- #
# plot it as a barcode?
# I need to get the instruction string back out lol
p2 <- chars(p2)
n.input <- length(p2)
n.instructions <- n

# just wrap it around every n.instructions characters
instructions <- matrix(rep_len(p2, ceiling(n.input/n.instructions)*n.instructions), nrow=n.instructions)
instructions <- apply(
  instructions, 1,
  function (chars) {
    chars[which.max(chars != '?')]
  }
)

cols <- c(r='red', o='orange', y='yellow', g='green', b='blue', v='violet','?'='black')
par(mar=c(0, 0, 0, 0), pty='m')
image(
  1:n.input, 1, t(t(rep_len(match(instructions, names(cols)), n.input))),
  col=unname(cols),
  breaks=c(0, seq_along(cols)) + 0.5,
  axes=FALSE
)
dev.print(png, file="day4-part2.png", width=800, height=800)
