rm(list=ls())
library(data.table)
library(testthat)
source("../../handy.R")
ex <- get_and_save_example_input()
input <- get_and_save_input()
TREE <- '#'



find_squares <- function (tree_coords) {
  squares <- NULL
  for (row_i in 1:nrow(tree_coords)) {
    tree.ij <- tree_coords[row_i]
    TL.i <- tree.ij$row
    TL.j <- tree.ij$col
    
    # find all other potential squares with this as the top-left corner (say)
    corner_candidates <- tree_coords[row == TL.i & col > TL.j]
    for (TR.j in corner_candidates$col) {
      d <- TR.j - TL.j
      
      # bot_left <- c(TL.i + d, TL.j)
      # bot_right <- c(TL.i + d, TR.j)
      
      bot_corners <- data.table(row=TL.i+d, col=c(TL.j, TR.j))
      n_match <- nrow(tree_coords[bot_corners, on=.(row, col), nomatch=NULL])
      
      # find the other 2 corners
      if (n_match == 2) {
        squares <- rbind(
          squares,
          c(TL.i, TL.j, d)
        )
      }
    }
  }
  return(squares)
}

parse_input <- function (lines) {
  # coordinates of the trees
  x <- lines2matrix(lines)
  print_matrix(x)
  x
}

nsquares <- function (lines) {
  x <- parse_input(lines)
  tree_coords <- as.data.table(which(x == TREE, arr.ind=TRUE))
  setkey(tree_coords, row, col) # ordering
  
  out <- find_squares(tree_coords)
  if (is.null(out))
    return(0)
  return(nrow(out))
}


expect_equal(nsquares(ex[[1]]), 1)
expect_equal(nsquares(ex[[2]]), 1)
expect_equal(nsquares(ex[[3]]), 1)
expect_equal(nsquares(ex[[4]]), 1)

expect_equal(nsquares(ex[[5]]), 2)
expect_equal(nsquares(ex[[6]]), 2)
expect_equal(nsquares(ex[[7]]), 2)
expect_equal(nsquares(ex[[8]]), 2)

expect_equal(nsquares(ex[[9]]), 5)

expect_equal(nsquares(ex[[10]]), 30)


# Q2, f-me, should have gone with something that measured on distance matrix.
# I'm not proud of it but I constructed a graph with edges only of equal length,
#  and then looked for cycles of length 4 within that graph.
# And then did some ugly stuff to work out which were rhombus vs squares because
#  I forgot rhombus was a thing.
# Terrible and SLOW.
library(igraph)

almost.equal <- function (scalar, vector, TOL=1e-8) {
  abs(scalar - vector) < TOL
}

nsquares <- function (lines) {
  v <- NULL
  
  x <- lines2matrix(lines)
  if (length(lines) <= 15) print_matrix(x)
  tree_coords <- as.data.table(which(x == TREE, arr.ind=TRUE))

  tree_coords$linear_i <- 1:nrow(tree_coords)
  tree_coords$symbol <- '#'
  tree_coords[, node_label := sprintf("%i,%i", row, col)]
  tree_coords[, node_id := linear_i]

  edges <- build_edges(
    tree_coords,
    function(from, to) { from$symbol == '#'  & to$symbol == '#' & from$linear_i > to$linear_i }
  )
  dd <- as.matrix(dist(tree_coords[, .(row, col)]))
  edges$cost <- dd[as.matrix(edges[, .(from_node_id, to_node_id)])]

  udd <- sort(setdiff(unique(dd), 0))
  n_squares <- 0
  
  for (d in udd) {
    # need at least 4 sides
    if (sum(dd == d) / 2 < 4) next()
    # need at least 2 with the cross-distance too
    if (sum(almost.equal(sqrt(2)*d, dd)) / 2 < 2) next()

    g <- build_graph(tree_coords, edges[edges$cost == d], directed=F)
    #plot_graph_on_grid(g)
    # get rid of rhombus and keep only square...
    potentials <- simple_cycles(g, max=4, min=4)
    squares <- Filter(
      function (p) {
        # 0 (diags), square len, diag len
        uniqueN(dd[p, p]) <= 3
      },
      potentials$vertices
    )
    new_squares <- length(squares)
    if (new_squares > 0)
      print(sprintf("found %i squares of dist %f", new_squares, d))
    n_squares <- n_squares + new_squares
  }
  n_squares
}

expect_equal(nsquares(ex[[11]]), 1)
expect_equal(nsquares(ex[[12]]), 1)
expect_equal(nsquares(ex[[13]]), 1)
expect_equal(nsquares(ex[[14]]), 1)

expect_equal(nsquares(ex[[15]]), 6)
expect_equal(nsquares(ex[[16]]), 6)

expect_equal(nsquares(ex[[17]]), 5)

expect_equal(nsquares(ex[[18]]), 196)

# wow, it's slow.
o <- nsquares(input)
print(o)
