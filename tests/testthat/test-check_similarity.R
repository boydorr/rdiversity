context("Testing check_similarity()")

test_that("The function check_similarity() gives the correct errors", {
  partition <- matrix(rep(1, 9), nrow = 3)

  expect_error(check_similarity(matrix(rep(-1, 9), nrow = 3), partition))
  expect_error(check_similarity(matrix(rep(1, 6), nro = 3), partition))
  expect_error(check_similarity(matrix(rep(1, 4), nrow = 2), partition))
})

test_that("similarity() warns once of values above 1 and keeps them", {
  species <- paste0("sp", 1:3)
  z <- matrix(c(1, 0.5, 0.2, 0.5, 1, 0.3, 0.2, 0.3, 1), nrow = 3, dimnames = list(species, species))
  expect_silent(similarity(z))
  expect_silent(similarity(matrix(1, nrow = 3, ncol = 3)))

  expect_warning(s <- similarity(3 * z), "values above 1")
  expect_equal(s@similarity, 3 * z)
  expect_warning(similarity(3 * z, "genetic"), "values above 1")

  # The warning is not repeated when the similarity is used
  partition <- matrix(c(1, 2, 0, 3, 1, 3), nrow = 3, dimnames = list(species, c("a", "b")))
  expect_silent(meta <- metacommunity(partition, s))
  expect_equal(meta@similarity, 3 * z)
  expect_silent(repartition(meta, partition[3:1, ]))
})
