rm(list=ls())
library(testthat)
library(paletteer) # v cool library!!
source("../../handy.R")
ex <- get_and_save_example_input()
input <- get_and_save_input()
TREE <- '#'

# Q2 After thinking about it a bit more, here is what I came up with much later
#  in the evening.
# I wish I'd thought of this initially.
#
# Idea: each pair of vertices is an edge, this defines 2 potential squares
#   (one either side)
# Calc each and see if the other corners exist.
# Store the coords so you don't double up

# have modified this function to return coordinates and stuff to make cool pics.
# it's also been retrofitted to part 1

hash <- function(i, j, k, l, n) {
  # convert 4 ints between 1 and n to a single unique number that is
  # invariant to the order of the 4 ints.
  # e.g. hash(1,2,3,4, 10) == hash(3,4,1,2, 10)
  # bit like storing sets of 4 ints and checking for existing.
  # bit ugly.
  # assume i,j,k,l between 1 and n
  sorted <- sort(c(i,j,k,l))
  sum(sorted * c(n^3, n^2, n, 1))
}

input_to_grid <- function (lines) {
  # coordinates of the trees
  x <- lines2matrix(lines)
  print_matrix(x)
  x
}

nsquares <- function (lines, include.rotated.squares=FALSE) {
  x <- input_to_grid(lines)
  o <- coordinates_of_squares(x, include.rotated.squares)
  N <- nrow(o$vertices)
  print(N)
  return(N)
}

coordinates_of_squares <- function (grid, include.rotated.squares=FALSE) {
  dims <- dim(grid)
  tree_coords <- which(grid == TREE, arr.ind=TRUE)
  tree_coords <- t(tree_coords) # slightly easier: R is col-major
  tree_is <- ij2i(tree_coords['row', ], tree_coords['col', ], dims)
  ntrees <- length(tree_is)
  
  n <- prod(dims)
  
  seen <- c()
  sidelens <- c()
  coords <- NULL
  
  n_squares <- 0
  # these i/j are index into `trees` not into the grid.
  for (i in seq_len(ntrees - 1)) {
    for (j in seq(i + 1, ntrees)) {
      first2 <- tree_coords[, c(i, j)]
      axis1 <- first2[, 2] - first2[, 1]
     
      # part 1 vs part 2: only include horz/vert lines in part1 
      if (!include.rotated.squares && !any(axis1 == 0))
        next
      
      # find orthogonal vector of same length
      axis2 <- rev(axis1) * c(-1, 1)
     
      # I only need to check one direction of the axis (should technically do
      #  +axis2 and -axis2 as a given vector can be the side of 2 disting squares)
      # But if it a square and it happens to be on the other 'side', I'll find it
      #  on _that_ side... (I think)
      
      # Find other 2 vertices by going out 90degrees from first 2 vertices
      other2 <- first2 + axis2
      
      if (any(other2 < 1)) # oob
        next
      
      # indices into X not into tree_is
      kl <- ij2i(other2['row', ], other2['col', ], dims)
      
      if (any(kl > n))  # oob
        next
      
      klt <- match(kl, tree_is)
      if (anyNA(klt)) # are the other things trees?
        next
      
      # have we seen this tree before?
      h <- hash(i, j, klt[1], klt[2], ntrees)
      if (h %in% seen)
        next
     
      seen <- c(seen, h) 
      # record size for sorting prior to drawing later
      len <- norm(axis1, type='2')
      sidelens <- c(sidelens, len)
        
      # record coords
      coords <- rbind(
        coords,
        c(i, j, klt)
      )
      n_squares <- n_squares + 1
    }
  }
  list(
    coords=tree_coords,
    vertices=coords,
    side.lengths=sidelens
  )
}

p1 <- function (x) nsquares(x, include.rotated.squares=FALSE)
p2 <- function (x) nsquares(x, include.rotated.squares=TRUE)

expect_equal(p1(ex[[1]]), 1)
expect_equal(p1(ex[[2]]), 1)
expect_equal(p1(ex[[3]]), 1)
expect_equal(p1(ex[[4]]), 1)

expect_equal(p1(ex[[5]]), 2)
expect_equal(p1(ex[[6]]), 2)
expect_equal(p1(ex[[7]]), 2)
expect_equal(p1(ex[[8]]), 2)

expect_equal(p1(ex[[9]]), 5)

expect_equal(p1(ex[[10]]), 30)

# --- my input --
expect_equal(p1(input), 336)


# -- part 2 -- #
expect_equal(p2(ex[[11]]), 1)
expect_equal(p2(ex[[12]]), 1)
expect_equal(p2(ex[[13]]), 1)
expect_equal(p2(ex[[14]]), 1)

expect_equal(p2(ex[[15]]), 6)
expect_equal(p2(ex[[16]]), 6)

expect_equal(p2(ex[[17]]), 5)

expect_equal(p2(ex[[18]]), 196)

o <- coordinates_of_squares(input_to_grid(input), TRUE)
expect_equal(nrow(o$vertices), 1548)

# ----- DRAW PICTURES ----- #
  
plot.squares <- function (o, palette) {
  N <- nrow(o$vertices)
  
  # separate polygons by NAs
  # taking a guess that flipping the last 2 coords generally makes
  #  a convex shape (since R is colmajor and I've gone in ascending order)
  dims <- apply(X=o$coord, MARGIN=1, FUN=max)
  
  toplot <- order(o$side.lengths, decreasing=TRUE)
  coord.is <- as.vector(t(cbind(o$vertices[toplot, c(1,2,4,3)], NA)))
 
  # plot as square with no annotations 
  par(mar=c(0, 0, 0, 0), pty='s')
  plot(
    c(0, dims['col']), c(-dims['row'], 0),
    type='n', axes=FALSE, asp=1, ann=FALSE
  )
  # make squares
  # it is a little nicer if you shuffle the colours
  cols <- sample(paletteer_d(palette, n=N, type="continuous", direction=-1))
  polygon(
    o$coords['col', coord.is],
    -o$coords['row', coord.is],
    #border=darker(cols, 0.7),
    border=NA,
    col=alpha(cols, 0.8)
  )
  invisible(NULL)
}
o.p1 <- coordinates_of_squares(input_to_grid(input), FALSE)
plot.squares(o.p1, 'Redmonder::qMSOStd')
dev.print(png, file="day3-part1.png", width=800, height=800)

plot.squares(o, 'Redmonder::qMSOStd')
dev.print(png, file="day3-part2.png", width=800, height=800)
