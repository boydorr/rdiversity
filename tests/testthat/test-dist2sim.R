context("Testing dist2sim() distance to similarity conversion")

species <- paste0("sp", 1:3)
d <- matrix(c(0, 1, 2, 1, 0, 4, 2, 4, 0), nrow = 3, dimnames = list(species, species))
zero <- matrix(0, nrow = 3, ncol = 3, dimnames = list(species, species))

# Two genera of two species each, for the taxonomic conversions
lookup <- data.frame(
  Species = paste0("sp", 1:4),
  Genus = c("g1", "g1", "g2", "g2"),
  stringsAsFactors = FALSE
)

test_that("dist2sim() normalises by the largest distance and then transforms", {
  linear <- dist2sim(distance(d), "linear")
  expect_s4_class(linear, "similarity")
  expect_equivalent(linear@similarity, 1 - d / 4)
  expect_equal(linear@parameters$max_d, 4)

  exponential <- dist2sim(distance(d), "exponential", k = 2)
  expect_equivalent(exponential@similarity, exp(-2 * d / 4))

  # The linear transform stops at zero
  clamped <- dist2sim(distance(d), "linear", k = 2)
  expect_equivalent(clamped@similarity, pmax(1 - 2 * d / 4, 0))
  expect_equal(clamped@similarity["sp2", "sp3"], 0)

  unnormalised <- dist2sim(distance(d), "linear", k = 0.1, normalise = FALSE)
  expect_equivalent(unnormalised@similarity, 1 - 0.1 * d)

  # A largest distance supplied by the caller replaces the one in the matrix
  rescaled <- dist2sim(distance(d), "linear", max_d = 8)
  expect_equivalent(rescaled@similarity, 1 - d / 8)
})

test_that("dist2sim() applies the linear transform by default", {
  linear <- dist2sim(distance(d), "linear")
  default <- dist2sim(distance(d))
  expect_equal(default@similarity, linear@similarity)
  expect_equal(default@parameters$transform, "linear")

  tax_distance <- c(Species = 0, Genus = 1, Other = 2)
  by_row <- dist2sim(tax2dist(lookup, tax_distance, FALSE))
  expect_equivalent(by_row@components$tax_similarity, c(1, 0.5, 0))
  expect_equal(by_row@parameters$transform, "linear")
})

test_that("dist2sim() refuses a transform that it does not know", {
  refusal <- "`transform` must be \"linear\" or \"exponential\""
  unknown <- list("sqrt", "", "Linear", "linearly", NA_character_, 1, c("linear", "exponential"))
  for (transform in unknown) {
    expect_error(dist2sim(distance(d), transform), refusal, fixed = TRUE)
  }

  tax_distance <- c(Species = 0, Genus = 1, Other = 2)
  precomputed <- tax2dist(lookup, tax_distance)
  by_row <- tax2dist(lookup, tax_distance, FALSE)
  for (transform in c("sqrt", "")) {
    expect_error(dist2sim(precomputed, transform), refusal, fixed = TRUE)
    expect_error(dist2sim(by_row, transform), refusal, fixed = TRUE)
  }
})

test_that("dist2sim() takes the first letters of a transform's name", {
  linear <- dist2sim(distance(d), "l")
  expect_equivalent(linear@similarity, 1 - d / 4)
  expect_equal(linear@parameters$transform, "linear")

  exponential <- dist2sim(distance(d), "exp")
  expect_equivalent(exponential@similarity, exp(-d / 4))
  expect_equal(exponential@parameters$transform, "exponential")

  tax_distance <- c(Species = 0, Genus = 1, Other = 2)
  by_row <- dist2sim(tax2dist(lookup, tax_distance, FALSE), "e")
  expect_equivalent(by_row@components$tax_similarity, exp(-c(0, 0.5, 1)))
  expect_equal(by_row@parameters$transform, "exponential")
})

test_that("types no distance apart have a similarity of 1", {
  for (transform in c("linear", "exponential")) {
    for (normalise in c(TRUE, FALSE)) {
      s <- dist2sim(distance(zero), transform, normalise = normalise)
      expect_equivalent(s@similarity, matrix(1, nrow = 3, ncol = 3))
    }
  }

  # Types that are all alike make a metacommunity of one effective type
  partition <- matrix(1:6, nrow = 3, dimnames = list(species, c("a", "b")))
  partition <- partition / sum(partition)
  meta <- metacommunity(partition, dist2sim(distance(zero), "linear"))
  expect_equal(meta_gamma(meta, c(0, 1, 2, Inf))$diversity, rep(1, 4))
})

test_that("dist2sim() gives a similarity of 1 to a taxonomy with no distances", {
  tax_distance <- c(Species = 0, Genus = 0, Other = 0)
  for (transform in c("linear", "exponential")) {
    precomputed <- dist2sim(tax2dist(lookup, tax_distance), transform)
    expect_equivalent(precomputed@similarity, matrix(1, nrow = 4, ncol = 4))

    by_row <- dist2sim(tax2dist(lookup, tax_distance, FALSE), transform)
    expect_equivalent(by_row@components$tax_similarity, c(1, 1, 1))
  }
})

test_that("a max_d of zero is refused unless every distance is zero", {
  expect_error(dist2sim(distance(d), "linear", max_d = 0), "max_d")
  expect_error(
    dist2sim(distance(d), "linear", normalise = FALSE, max_d = 0),
    "max_d"
  )
  expect_error(dist2sim(distance(d), "exponential", max_d = 0), "max_d")

  tax_distance <- c(Species = 0, Genus = 1, Other = 2)
  expect_error(
    dist2sim(tax2dist(lookup, tax_distance), "linear", max_d = 0),
    "max_d"
  )
  expect_error(
    dist2sim(tax2dist(lookup, tax_distance, FALSE), "linear", max_d = 0),
    "max_d"
  )

  # It is accepted when the caller's distances are all zero too
  s <- dist2sim(distance(zero), "linear", max_d = 0)
  expect_equivalent(s@similarity, matrix(1, nrow = 3, ncol = 3))
  expect_equal(s@parameters$max_d, 0)
  no_distance <- c(Species = 0, Genus = 0, Other = 0)
  by_row <- dist2sim(tax2dist(lookup, no_distance, FALSE), "linear", max_d = 0)
  expect_equivalent(by_row@components$tax_similarity, c(1, 1, 1))
})

test_that("dist2sim() converts the distances of a taxonomy rank by rank", {
  tax_distance <- c(Species = 0, Genus = 1, Other = 2)
  by_row <- dist2sim(tax2dist(lookup, tax_distance, FALSE), "linear")
  expect_equivalent(by_row@components$tax_similarity, c(1, 0.5, 0))
  expect_equal(by_row@parameters$max_d, 2)
})
