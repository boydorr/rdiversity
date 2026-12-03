context("Testing diversity-components")

rdirichlet <- function(n, alpha) {
  k <- length(alpha)
  r <- matrix(0, nrow = n, ncol = k)
  for (i in 1:k) {
    r[, i] <- rgamma(n, alpha[i], 1)
  }
  r <- matrix(mapply(function(r, s) {
    return(r / s)
  }, r, rowSums(r)), ncol = k)
  return(r)
}

numspecies <- 100
weights <- t(rdirichlet(1, rep(1, numspecies)))
numcommunities <- 8
manyweights <- t(rdirichlet(numcommunities, rep(1, numspecies)))

pop <- data.frame(a = c(1, 1, 0), b = c(2, 0, 0), c = c(3, 1, 0))
pop <- pop / sum(pop)

meta <- metacommunity(pop)

test_that("subdiv() returns expected values", {
  raw_alpha <- raw_alpha(meta)

  # Class
  expect_equal(as.character(class(raw_alpha)), "powermean")

  # Slots
  expect_equal(
    raw_alpha@results,
    as.matrix(data.frame(
      a = c(8, 8, Inf),
      b = c(4, Inf, Inf),
      c = c(8 / 3, 8, Inf)
    ))
  )
  expect_equal(raw_alpha@measure, "RawAlpha")
  expect_equal(
    raw_alpha@type_abundance,
    as.matrix(data.frame(
      a = c(0.125, 0.125, 0),
      b = c(0.25, 0, 0),
      c = c(0.375, 0.125, 0)
    ))
  )
  expect_equal(
    raw_alpha@ordinariness,
    as.matrix(data.frame(
      a = c(0.125, 0.125, 0),
      b = c(0.25, 0, 0),
      c = c(0.375, 0.125, 0)
    ))
  )
  expect_equal(
    raw_alpha@subcommunity_weights,
    setNames(c(0.25, 0.25, 0.5), c(letters[1:3]))
  )
  expect_equal(
    raw_alpha@type_weights,
    as.matrix(data.frame(
      a = c(0.5, 0.5, 0),
      b = c(1, 0, 0),
      c = c(0.75, 0.25, 0)
    ))
  )
  expect_equal(raw_alpha@dat_id, "naive")
  expect_equal(raw_alpha@similarity_components, list())
  expect_equal(raw_alpha@similarity_parameters, list(
    transform = NA,
    k = NA,
    normalise = NA,
    max_d = NA
  ))


  # Results
  expect_equivalent(
    subdiv(norm_alpha(meta), 0)$diversity,
    c(2, 1, 2)
  )
  expect_equivalent(
    subdiv(raw_beta(meta), 0)$diversity,
    c(1 / 4, 1 / 3, 1 / 2)
  )
  expect_equivalent(
    subdiv(norm_beta(meta), 0)$diversity,
    c(1, 4 / 3, 1)
  )
  expect_equivalent(
    subdiv(raw_rho(meta), 0)$diversity,
    c(4, 3, 2)
  )
  expect_equivalent(
    subdiv(norm_rho(meta), 0)$diversity,
    c(1, 3 / 4, 1)
  )
  expect_equivalent(
    subdiv(raw_gamma(meta), 0)$diversity,
    c(8 / 3, 4 / 3, 2)
  )
})

test_that("a type absent from a subcommunity has the values that the formulas give", {
  # The third type is absent from the first subcommunity
  absent <- matrix(c(2, 1, 0, 1, 2, 4) / 10, nrow = 3)
  value <- function(component, meta) component(meta)@results[3, 1]

  # With no similarity, nothing like it is there
  naive <- metacommunity(absent)
  expect_equal(value(raw_alpha, naive), Inf)
  expect_equal(value(norm_alpha, naive), Inf)
  expect_equal(value(raw_beta, naive), 0)
  expect_equal(value(norm_beta, naive), 0)
  expect_equal(value(raw_rho, naive), Inf)
  expect_equal(value(norm_rho, naive), Inf)
  expect_equal(value(raw_gamma, naive), 2.5)

  # With a similarity, the first type is half like it
  Z <- matrix(c(1, 0.5, 0.5, 0.5, 1, 0, 0.5, 0, 1), nrow = 3)
  alike <- metacommunity(absent, similarity(Z))
  expect_equal(alike@ordinariness[3, 1], 0.1)
  expect_equal(value(raw_alpha, alike), 10)
  expect_equal(value(norm_alpha, alike), 3)
  expect_equal(value(raw_beta, alike), 0.1 / 0.55)
  expect_equal(value(norm_beta, alike), 0.1 / 0.55 / 0.3)
  expect_equal(value(raw_rho, alike), 5.5)
  expect_equal(value(norm_rho, alike), 1.65)
  expect_equal(value(raw_gamma, alike), 1 / 0.55)

  # Gamma is the same in every subcommunity
  expect_equal(raw_gamma(alike)@results[, 1], raw_gamma(alike)@results[, 2])

  # The ordinariness is kept as it is worked out
  expect_equal(naive@ordinariness[3, 1], 0)

  # A type that is nowhere, and an empty subcommunity
  nowhere <- metacommunity(matrix(c(2, 1, 0, 1, 2, 0, 0, 0, 0) / 6, nrow = 3))
  expect_equal(raw_gamma(nowhere)@results[3, ], rep(Inf, 3))
  expect_equal(raw_alpha(nowhere)@results[3, ], rep(Inf, 3))
  expect_true(all(is.nan(raw_rho(nowhere)@results[3, ])))
  expect_true(all(is.nan(norm_alpha(nowhere)@results[, 3])))
  empty <- subdiv(nowhere, 1)
  expect_true(all(is.nan(empty$diversity[empty$partition_name == "3"])))
})
