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
