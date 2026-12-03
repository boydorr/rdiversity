context("Testing phy2dist() phylogenetic distances")

# The tree ((A:1,B:2):1,C:4), built by hand so that the tests use ape only
# through phy2dist()
tree <- structure(
  list(
    edge = matrix(c(4L, 5L, 5L, 4L, 5L, 1L, 2L, 3L), ncol = 2),
    edge.length = c(1, 1, 2, 4),
    tip.label = c("A", "B", "C"),
    Nnode = 2L
  ),
  class = "phylo"
)

test_that("phy2dist() gives the distances between the tips of a tree", {
  skip_if_not_installed("ape")
  d <- phy2dist(tree)
  expect_s4_class(d, "distance")
  expect_equal(d@dat_id, "phylogenetic")
  tips <- c("A", "B", "C")
  expect_equal(
    d@distance,
    matrix(c(0, 3, 6, 3, 0, 7, 6, 7, 0), nrow = 3, dimnames = list(tips, tips))
  )
})

test_that("phy2dist() says that it needs ape when ape is not installed", {
  testthat::local_mocked_bindings(
    ape_available = function() FALSE,
    .package = "rdiversity"
  )
  expect_error(phy2dist(tree), "needs the `ape` package")
  expect_error(phy2dist(tree), "install.packages", fixed = TRUE)
})

test_that("phy2dist() gives an error where its distance matrix is ruled out", {
  skip_if_not_installed("ape")
  expect_equal(dim(phy2dist(tree, precompute_dist = TRUE)@distance), c(3, 3))
  expect_equal(dim(phy2dist(tree, precompute_dist = 3)@distance), c(3, 3))

  # There is no calculation without a matrix for a phylogeny
  refusal <- "allows no distance matrix for the 3 species of this tree"
  expect_error(phy2dist(tree, precompute_dist = FALSE), refusal)
  expect_error(phy2dist(tree, precompute_dist = 2), refusal)
  expect_error(phy2dist(tree, precompute_dist = FALSE), "`precompute_dist = TRUE`", fixed = TRUE)
})

test_that("phy2dist() builds no distance matrix by default for more than 10,000 species", {
  # Only the number of tips is read before ape is asked for. With ape taken
  # to be missing, a tree whose size is accepted stops there, so no matrix of
  # this size is built here
  testthat::local_mocked_bindings(
    ape_available = function() FALSE,
    .package = "rdiversity"
  )
  big <- tree
  big$tip.label <- paste0("t", seq_len(10001))
  expect_error(phy2dist(big), "By default phy2dist() builds a distance matrix", fixed = TRUE)
  expect_error(phy2dist(big), "10,001 species would take 0.8 GB")
  expect_error(phy2dist(big), "Set `precompute_dist = TRUE` to build it.", fixed = TRUE)
  accepted <- "needs the `ape` package"
  expect_error(phy2dist(big, precompute_dist = TRUE), accepted)
  expect_error(phy2dist(big, precompute_dist = 20000), accepted)
  refusal <- "allows no distance matrix for the 10,001 species"
  expect_error(phy2dist(big, precompute_dist = 10000), refusal)

  big$tip.label <- paste0("t", seq_len(10000))
  expect_error(phy2dist(big), accepted)
})
