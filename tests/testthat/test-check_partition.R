context("Testing check_partition()")

test_that("The function check_partition() is correct", {
  pop_vec <- data.frame(a = 1, b = 3)
  pop_df <- data.frame(a = 1:2, b = 3:4)

  expect_silent(pv <- check_partition(pop_vec))
  expect_silent(pd <- check_partition(pop_df))
  expect_equal(class(pd), class(pv))
})

test_that(
  "check_partition() returns the same community dimensions when a single species is present",
  {
    single_sp <- matrix(c(1, 3), nrow = 1)
    colnames(single_sp) <- c("a", "b")
    rownames(single_sp) <- "sp1"

    expect_silent(checked <- check_partition(single_sp))
    expect_equal(dim(checked), dim(single_sp))
  }
)

test_that(
  "check_partition() returns the same community dimensions when a single subcommunity is present",
  {
    single_sc <- matrix(c(1, 3), ncol = 1)
    rownames(single_sc) <- c("sp1", "sp2")
    colnames(single_sc) <- "a"

    expect_silent(checked <- check_partition(single_sc))
    expect_equal(dim(checked), dim(single_sc))
  }
)

test_that("check_partition() normalises counts and says nothing", {
  counts <- matrix(c(1, 2, 0, 3, 1, 3), nrow = 3)
  expect_silent(checked <- check_partition(counts))
  expect_equal(checked, counts / 10)

  whole <- counts
  storage.mode(whole) <- "integer"
  expect_silent(checked <- check_partition(whole))
  expect_equal(checked, counts / 10)

  # A partition that sums to 1 is returned as it is
  expect_silent(checked <- check_partition(counts / 10))
  expect_equal(checked, counts / 10)
})

test_that("check_partition() warns when it normalises anything but counts", {
  floats <- matrix(c(0.5, 0.25, 0.25, 0.25, 0.5, 0.25), nrow = 3)
  expect_warning(checked <- check_partition(floats), "normalised to sum to 1")
  expect_equal(checked, floats / 2)
  expect_warning(check_partition(c(0.5, 1.5)), "normalised to sum to 1")
})

test_that("check_partition() refuses a partition with a missing value", {
  absent <- matrix(c(0.5, NA, 0.25, 0.25), nrow = 2)
  expect_error(check_partition(absent), "must not contain missing values")
  expect_error(metacommunity(absent), "must not contain missing values")
  absent[2, 1] <- NaN
  expect_error(check_partition(absent), "must not contain missing values")
  counts <- data.frame(a = c(1L, NA), b = 1:2)
  expect_error(check_partition(counts), "must not contain missing values")
})

test_that("check_partition() refuses a partition that sums to zero", {
  expect_error(check_partition(matrix(0, nrow = 3, ncol = 2)), "must not sum to zero")
})

test_that("a partition that needs normalising is reported once", {
  count_warnings <- function(expr) {
    n <- 0
    withCallingHandlers(expr, warning = function(w) {
      n <<- n + 1
      invokeRestart("muffleWarning")
    })
    n
  }
  species <- paste0("sp", 1:3)
  floats <- matrix(c(0.5, 0.25, 0.25, 0.25, 0.5, 0.25),
    nrow = 3, dimnames = list(species, c("a", "b"))
  )
  z <- matrix(c(1, 0.5, 0.2, 0.5, 1, 0.3, 0.2, 0.3, 1), nrow = 3, dimnames = list(species, species))
  # The tree ((sp1:1,sp2:2):1,sp3:4), built by hand
  tree <- structure(
    list(
      edge = matrix(c(4L, 5L, 5L, 4L, 5L, 1L, 2L, 3L), ncol = 2),
      edge.length = c(1, 1, 2, 4),
      tip.label = species,
      Nnode = 2L
    ),
    class = "phylo"
  )
  lookup <- data.frame(Species = species, Genus = c("g1", "g1", "g2"), stringsAsFactors = FALSE)
  no_matrix <- dist2sim(tax2dist(lookup, c(Species = 0, Genus = 1, Other = 2), FALSE))

  expect_equal(count_warnings(metacommunity(floats)), 1)
  expect_equal(count_warnings(metacommunity(floats, similarity(z))), 1)
  expect_equal(count_warnings(metacommunity(floats, phy2branch(tree, floats))), 1)
  expect_equal(count_warnings(metacommunity(floats, no_matrix)), 1)

  # Counts are reported on none of those paths
  counts <- 4 * floats
  expect_equal(count_warnings(metacommunity(counts)), 0)
  expect_equal(count_warnings(metacommunity(counts, similarity(z))), 0)
  expect_equal(count_warnings(metacommunity(counts, phy2branch(tree, counts))), 0)
  expect_equal(count_warnings(metacommunity(counts, no_matrix)), 0)
})
