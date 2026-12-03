context("Testing tax2dist() and the taxonomic similarity")

tax_distance <- c(Species = 0, Genus = 1, Family = 2, Other = 3)

# A taxonomy with its species dealt in turn among the genera, and its genera
# among the families
taxonomy <- function(species, genera, families) {
  genus <- rep_len(seq_len(genera), species)
  family <- rep_len(seq_len(families), genera)[genus]
  data.frame(
    Species = paste0("sp", seq_len(species)),
    Genus = paste0("g", genus),
    Family = paste0("f", family),
    stringsAsFactors = FALSE
  )
}

# Two subcommunities of the species of a taxonomy, each lacking one species
abundances <- function(lookup) {
  n <- nrow(lookup)
  partition <- cbind(a = seq_len(n), b = rev(seq_len(n))^2)
  partition[1, "a"] <- 0
  partition[n, "b"] <- 0
  row.names(partition) <- lookup$Species
  partition / sum(partition)
}

# One epithet in two genera
epithets <- data.frame(
  Species = c("alba", "alba", "rubra", "nigra"),
  Genus = c("Quercus", "Salix", "Quercus", "Salix"),
  Family = c("Fagaceae", "Salicaceae", "Fagaceae", "Salicaceae"),
  stringsAsFactors = FALSE
)

# One name for a genus in two families
split_genus <- data.frame(
  Species = paste0("sp", 1:4),
  Genus = c("g1", "g1", "g2", "g3"),
  Family = c("f1", "f2", "f1", "f2"),
  stringsAsFactors = FALSE
)

test_that("tax2dist() gives two species the distance of the lowest rank they share", {
  lookup <- data.frame(
    Species = paste0("sp", 1:5),
    Genus = c("g1", "g1", "g2", "g3", "g3"),
    Family = c("f1", "f1", "f1", "f2", "f2"),
    stringsAsFactors = FALSE
  )
  ans <- matrix(
    c(
      0, 1, 2, 3, 3,
      1, 0, 2, 3, 3,
      2, 2, 0, 3, 3,
      3, 3, 3, 0, 1,
      3, 3, 3, 1, 0
    ),
    nrow = 5, dimnames = list(lookup$Species, lookup$Species)
  )
  dist <- tax2dist(lookup, tax_distance)
  expect_s4_class(dist, "distance")
  expect_equal(dist@distance, ans)
  expect_equal(dist@dat_id, "taxonomic")

  # The ranks are found by name, and ordered by their distances
  shuffled <- cbind(Note = "x", lookup[, c("Family", "Species", "Genus")])
  expect_equal(tax2dist(shuffled, rev(tax_distance))@distance, ans)
})

test_that("a taxon is its name together with the names of the ranks above it", {
  # The two species called alba share nothing
  ans <- matrix(c(0, 3, 1, 3, 3, 0, 3, 1, 1, 3, 0, 3, 3, 1, 3, 0), nrow = 4)
  expect_equivalent(tax2dist(epithets, tax_distance)@distance, ans)

  # The two species of g1 are in two genera, and each shares a family with
  # one of the others
  ans <- matrix(c(0, 3, 2, 3, 3, 0, 3, 2, 2, 3, 0, 3, 3, 2, 3, 0), nrow = 4)
  expect_equivalent(tax2dist(split_genus, tax_distance)@distance, ans)

  groups <- tax2dist(epithets, tax_distance, precompute_dist = FALSE)@components$tax_groups
  expect_equivalent(groups, cbind(1:4, c(1, 2, 1, 2), c(1, 2, 1, 2)))
})

test_that("a taxonomy gives the same ordinariness with and without a distance matrix", {
  lookups <- list(
    taxonomy(10, 5, 2), taxonomy(10, 5, 1), taxonomy(12, 9, 3), taxonomy(6, 1, 1),
    taxonomy(7, 7, 7), taxonomy(3, 1, 1)[c(1, 1, 1), ], epithets, split_genus
  )
  for (lookup in lookups) {
    partition <- abundances(lookup)
    precomputed <- tax2dist(lookup, tax_distance)
    no_matrix <- tax2dist(lookup, tax_distance, precompute_dist = FALSE)
    expect_length(no_matrix@distance, 0)
    for (transform in c("linear", "exponential")) {
      for (k in c(1, 0.5, 3)) {
        for (normalise in c(TRUE, FALSE)) {
          kept <- metacommunity(partition, dist2sim(precomputed, transform, k, normalise))
          not_kept <- metacommunity(partition, dist2sim(no_matrix, transform, k, normalise))
          expect_equal(not_kept@ordinariness, kept@ordinariness)
          expect_equal(not_kept@similarity_parameters, kept@similarity_parameters)
        }
      }
    }
  }

  # The diversity follows the ordinariness
  lookup <- taxonomy(10, 5, 2)
  partition <- abundances(lookup)
  precomputed <- dist2sim(tax2dist(lookup, tax_distance), "exponential")
  no_matrix <- dist2sim(tax2dist(lookup, tax_distance, FALSE), "exponential")
  kept <- metacommunity(partition, precomputed)
  not_kept <- metacommunity(partition, no_matrix)
  expect_equal(norm_sub_beta(not_kept, c(0, 1, 2)), norm_sub_beta(kept, c(0, 1, 2)))
  expect_equal(meta_gamma(not_kept, c(0, 1, 2)), meta_gamma(kept, c(0, 1, 2)))
})

test_that("the similarity of species that share no rank is counted", {
  lookup <- data.frame(Species = c("sp1", "sp2"), Genus = c("g1", "g2"), stringsAsFactors = FALSE)
  partition <- matrix(c(0.25, 0.75), dimnames = list(lookup$Species, "a"))
  sim <- dist2sim(tax2dist(lookup, c(Species = 0, Genus = 1, Other = 2), FALSE), "exponential")
  ans <- matrix(c(0.25 + 0.75 * exp(-1), 0.25 * exp(-1) + 0.75), dimnames = dimnames(partition))
  expect_equal(metacommunity(partition, sim)@ordinariness, ans)
})

test_that("a taxonomy with no distances makes a metacommunity of one effective type", {
  lookup <- taxonomy(10, 5, 2)
  no_distance <- c(Species = 0, Genus = 0, Family = 0, Other = 0)
  for (precompute_dist in c(TRUE, FALSE)) {
    sim <- dist2sim(tax2dist(lookup, no_distance, precompute_dist))
    meta <- metacommunity(abundances(lookup), sim)
    expect_equal(meta_gamma(meta, c(0, 1, 2, Inf))$diversity, rep(1, 4))
  }
})

test_that("the ordinariness of a large taxonomy is right without a distance matrix", {
  # 6000 species, four to a genus, twelve to a family and 120 to an order
  species <- 0:5999
  lookup <- data.frame(
    Species = paste0("sp", species),
    Genus = paste0("g", species %/% 4),
    Family = paste0("f", species %/% 12),
    Order = paste0("o", species %/% 120),
    stringsAsFactors = FALSE
  )
  ranks <- c(Species = 0, Genus = 1, Family = 2, Order = 3, Other = 4)
  partition <- matrix(1 / 6000, nrow = 6000, dimnames = list(lookup$Species, "a"))
  meta <- metacommunity(partition, dist2sim(tax2dist(lookup, ranks, precompute_dist = FALSE)))

  # A species has itself, 3 more of its genus, 8 more of its family and 108
  # more of its order
  ans <- (1 + 3 * 0.75 + 8 * 0.5 + 108 * 0.25) / 6000
  expect_equal(unname(meta@ordinariness[, "a"]), rep(ans, 6000))
  expect_equal(meta_gamma(meta, c(0, 1, 2))$diversity, rep(1 / ans, 3))
})

test_that("metacommunity() refuses a partition of another size than the taxonomy", {
  sim <- dist2sim(tax2dist(taxonomy(10, 5, 2), tax_distance, precompute_dist = FALSE))
  expect_error(metacommunity(matrix(1:18, ncol = 2), sim), "must have equal types")
})

test_that("metacommunity() refuses a similarity with neither a matrix nor its groups", {
  lookup <- taxonomy(10, 5, 2)
  sim <- dist2sim(tax2dist(lookup, tax_distance, precompute_dist = FALSE))
  sim@components$tax_groups <- NULL
  expect_error(metacommunity(abundances(lookup), sim), "tax2dist()", fixed = TRUE)
})

test_that("tax2dist() takes a taxonomy of one rank", {
  lookup <- data.frame(Species = paste0("sp", 1:3), stringsAsFactors = FALSE)
  one_rank <- c(Species = 0, Other = 1)
  expect_equivalent(tax2dist(lookup, one_rank)@distance, 1 - diag(3))

  # Its species are as distinct as types with no similarity
  partition <- abundances(lookup)
  for (precompute_dist in c(TRUE, FALSE)) {
    meta <- metacommunity(partition, dist2sim(tax2dist(lookup, one_rank, precompute_dist)))
    expect_equivalent(meta@ordinariness, metacommunity(partition)@ordinariness)
  }
})

test_that("tax2dist() refuses a taxonomy with a missing name", {
  lookup <- taxonomy(10, 5, 2)
  lookup$Genus[3] <- NA
  refusal <- "must not contain missing values"
  expect_error(tax2dist(lookup, tax_distance), refusal)
  expect_error(tax2dist(lookup, tax_distance, precompute_dist = FALSE), refusal)
})

test_that("tax2dist() keeps a distance matrix up to a given number of species", {
  lookup <- taxonomy(10, 5, 2)
  expect_equal(dim(tax2dist(lookup, tax_distance, precompute_dist = 10)@distance), c(10, 10))
  expect_length(tax2dist(lookup, tax_distance, precompute_dist = 9)@distance, 0)
})

test_that("tax2dist() builds no distance matrix by default for more than 10,000 species", {
  lookup <- taxonomy(10001, 2500, 100)
  expect_error(tax2dist(lookup, tax_distance), "at most 10,000 species")
  # The error gives the size of the matrix, and the two ways on
  expect_error(tax2dist(lookup, tax_distance), "10,001 species would take 0.8 GB")
  expect_error(tax2dist(lookup, tax_distance), "`precompute_dist = FALSE`", fixed = TRUE)
  expect_error(tax2dist(lookup, tax_distance), "`precompute_dist = TRUE`", fixed = TRUE)

  # Without a matrix there is no limit
  expect_length(tax2dist(lookup, tax_distance, precompute_dist = FALSE)@distance, 0)
  expect_length(tax2dist(lookup, tax_distance, precompute_dist = 100)@distance, 0)

  expect_equal(check_matrix_size(10000, "tax2dist", TRUE), 10000)
  expect_error(check_matrix_size(10001, "tax2dist", TRUE), "at most 10,000 species")
  expect_error(check_matrix_size(4e+05, "tax2dist", TRUE), "400,000 species would take 1,280 GB")
  expect_equal(check_matrix_size(10, "tax2dist", TRUE, limit = 10), 10)
  expect_error(check_matrix_size(11, "tax2dist", TRUE, limit = 10), "at most 10 species")
})

test_that("tax2dist() builds a distance matrix of any size when asked for one", {
  # This taxonomy is refused for its missing name once its size is accepted,
  # so no matrix of this size is built here
  lookup <- taxonomy(10001, 2500, 100)
  lookup$Genus[3] <- NA
  accepted <- "must not contain missing values"
  expect_error(tax2dist(lookup, tax_distance), "at most 10,000 species")
  expect_error(tax2dist(lookup, tax_distance, precompute_dist = TRUE), accepted)
  expect_error(tax2dist(lookup, tax_distance, precompute_dist = 20000), accepted)
})
