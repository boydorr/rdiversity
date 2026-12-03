context("Testing inddiv() individual-level diversity")

pop <- cbind.data.frame(A = c(1, 1), B = c(2, 0), C = c(3, 1))
row.names(pop) <- paste0("sp", 1:2)
pop <- pop / sum(pop)
meta <- metacommunity(pop)

std_cols <- c(
  "measure", "q", "type_level", "type_name",
  "partition_level", "partition_name", "diversity"
)

test_that("inddiv() on a powermean returns one row per type x subcommunity x q", {
  out <- inddiv(raw_gamma(meta), 0:2)
  expect_true(is.data.frame(out))
  expect_true(all(std_cols %in% names(out)))
  # 2 types x 3 subcommunities x 3 q values
  expect_equal(nrow(out), 2 * 3 * 3)
  expect_equivalent(unique(out$measure), "Gamma")
  # Ground-truth gamma ordinariness values at q = 0
  expect_equivalent(
    inddiv(raw_gamma(meta), 0)$diversity,
    c(4 / 3, 4, 4 / 3, 4, 4 / 3, 4)
  )
})

test_that("inddiv() on a relativeentropy (beta) works", {
  out <- inddiv(raw_beta(meta), 0:2)
  expect_true(is.data.frame(out))
  expect_equal(nrow(out), 2 * 3 * 3)
  expect_equivalent(unique(out$measure), "RawBeta")
})

test_that("inddiv() on a metacommunity returns all seven measures", {
  out <- inddiv(meta, 0:2)
  # 7 measures x 2 types x 3 subcommunities x 3 q values
  expect_equal(nrow(out), 7 * 2 * 3 * 3)
  expect_equal(length(unique(out$measure)), 7)
})

test_that("the measures have the names that Diversity.jl gives them", {
  measures <- c(
    "RawAlpha", "NormalisedAlpha", "RawBeta", "NormalisedBeta", "RawRho", "NormalisedRho", "Gamma"
  )
  expect_equal(unique(inddiv(meta, 1)$measure), measures)
  expect_equal(unique(subdiv(meta, 1)$measure), measures)
  expect_equal(unique(metadiv(meta, 1)$measure), measures)
})

test_that("the names of types and subcommunities in a result are character", {
  named <- inddiv(raw_gamma(meta), 1)
  expect_identical(named$type_name, rep(c("sp1", "sp2"), 3))
  expect_identical(named$partition_name, rep(c("A", "B", "C"), each = 2))
  expect_identical(subdiv(raw_gamma(meta), 1)$partition_name, c("A", "B", "C"))
  expect_identical(subdiv(raw_gamma(meta), 1)$type_name, rep("", 3))
  expect_identical(metadiv(raw_gamma(meta), 1)$partition_name, "")

  # Names that look like numbers stay as they were written
  years <- as.matrix(pop)
  dimnames(years) <- list(c("10", "2"), c("2019", "2020", "2021"))
  numbered <- inddiv(raw_gamma(metacommunity(years)), 1)
  expect_identical(numbered$type_name, rep(c("10", "2"), 3))
  expect_identical(numbered$partition_name, rep(c("2019", "2020", "2021"), each = 2))

  # With no names, the types and subcommunities are numbered from 1
  bare <- inddiv(raw_gamma(metacommunity(unname(as.matrix(pop)))), 1)
  expect_identical(bare$type_name, rep(c("1", "2"), 3))
  expect_identical(bare$partition_name, rep(c("1", "2", "3"), each = 2))

  # The orders are the numbers that were asked for
  qs <- c(0, 1 / 3, 2, Inf)
  expect_identical(inddiv(raw_gamma(meta), qs)$q, rep(qs, each = 6))
  expect_identical(subdiv(raw_gamma(meta), qs)$q, rep(qs, each = 3))
  expect_identical(metadiv(raw_gamma(meta), qs)$q, qs)
  expect_identical(subdiv(raw_beta(meta), qs)$q, rep(qs, each = 3))
  expect_identical(metadiv(raw_beta(meta), qs)$q, qs)

  # Results of two levels bind into one table of the same kind
  both <- rbind(subdiv(meta, 1), metadiv(meta, 1))
  expect_type(both$partition_name, "character")
  expect_type(both$type_name, "character")
})

test_that("a result has the kind of similarity first, as div_type", {
  columns <- c(
    "div_type", "measure", "q", "type_level", "type_name", "partition_level", "partition_name",
    "diversity", "transformation", "normalised", "k", "max_d"
  )
  for (component in list(raw_gamma(meta), raw_beta(meta), meta)) {
    expect_identical(names(inddiv(component, 1)), columns)
    expect_identical(names(subdiv(component, 1)), columns)
    expect_identical(names(metadiv(component, 1)), columns)
  }
  expect_identical(unique(subdiv(meta, 1)$div_type), "naive")
  named <- similarity(diag(2), dat_id = "my_similarity")
  expect_identical(unique(metadiv(metacommunity(pop, named), 1)$div_type), "my_similarity")
})
