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

  # Without a matrix, the taxon of each species at each rank is kept
  groups <- tax2dist(lookup, tax_distance, precompute_dist = FALSE)@components$tax_groups
  expect_equivalent(groups, cbind(1:5, c(1, 1, 2, 3, 3), c(1, 1, 1, 2, 2)))

  # The ranks are found by name, whatever the order of the columns
  shuffled <- cbind(Note = "x", lookup[, c("Family", "Species", "Genus")])
  expect_equal(tax2dist(shuffled, tax_distance)@distance, ans)
})

test_that("tax2dist() takes ranks at the same distance in the order given", {
  # sp1 and sp2 share a genus, sp3 shares their family, and sp4 shares nothing
  lookup <- data.frame(
    Species = paste0("sp", 1:4),
    Genus = c("g1", "g1", "g2", "g3"),
    Family = c("f1", "f1", "f1", "f2"),
    stringsAsFactors = FALSE
  )
  named <- list(lookup$Species, lookup$Species)
  tied <- list(
    c(Species = 0, Genus = 2, Family = 2, Other = 3),
    c(Species = 0, Genus = 0, Family = 2, Other = 3),
    c(Species = 0, Genus = 1, Family = 3, Other = 3)
  )
  ans <- list(
    matrix(c(0, 2, 2, 3, 2, 0, 2, 3, 2, 2, 0, 3, 3, 3, 3, 0), nrow = 4, dimnames = named),
    matrix(c(0, 0, 2, 3, 0, 0, 2, 3, 2, 2, 0, 3, 3, 3, 3, 0), nrow = 4, dimnames = named),
    matrix(c(0, 1, 3, 3, 1, 0, 3, 3, 3, 3, 0, 3, 3, 3, 3, 0), nrow = 4, dimnames = named)
  )
  partition <- abundances(lookup)
  for (i in seq_along(tied)) {
    expect_equal(tax2dist(lookup, tied[[i]])@distance, ans[[i]])
    kept <- metacommunity(partition, dist2sim(tax2dist(lookup, tied[[i]])))
    not_kept <- metacommunity(partition, dist2sim(tax2dist(lookup, tied[[i]], FALSE)))
    expect_equal(not_kept@ordinariness, kept@ordinariness)
  }
})

test_that("tax2dist() refuses distances not listed from the lowest rank up", {
  lookup <- taxonomy(10, 5, 2)
  falls <- "must not decrease"
  expect_error(tax2dist(lookup, rev(tax_distance)), falls)
  expect_error(tax2dist(lookup, c(Species = 0, Family = 2, Genus = 1, Other = 3)), falls)
  expect_error(tax2dist(lookup, c(Species = 0, Genus = 1, Family = 3, Other = 2)), falls)
  expect_error(tax2dist(lookup, c(Species = 0, Genus = 1, Family = 2, Other = 3), FALSE), NA)
  expect_error(tax2dist(lookup, c(Species = 0, Family = 2, Genus = 1, Other = 3), FALSE), falls)

  # Two ranks at one distance cannot be told apart unless they are in order
  expect_error(tax2dist(lookup, c(Other = 3, Family = 2, Genus = 2, Species = 0)), falls)
  expect_error(tax2dist(lookup, c(Family = 2, Genus = 2, Species = 0, Other = 3)), falls)
})

test_that("tax2dist() takes its last distance to be that of species that share no rank", {
  lookup <- taxonomy(10, 5, 2)
  no_other <- "must end with the distance of species that share no level"
  expect_error(tax2dist(lookup, c(Species = 0, Genus = 1, Family = 2)), no_other)
  expect_error(tax2dist(lookup, c(Species = 0, Other = 2, Genus = 2, Family = 2)), no_other)
  expect_error(tax2dist(lookup, c(Other = 0, Family = 0, Genus = 0, Species = 0)), no_other)
  expect_error(
    tax2dist(lookup, c(Species = 0, Tribe = 1, Genus = 1, Other = 3)),
    "not columns of `lookup`: Tribe. Only its last entry",
    fixed = TRUE
  )
  expect_error(
    tax2dist(lookup, c(Kind = 0, Species = 0, Tribe = 1, Other = 3)),
    "not columns of `lookup`: Kind, Tribe. Only its last entry",
    fixed = TRUE
  )
  unnamed <- "must be a named vector of distances"
  expect_error(tax2dist(lookup, c(0, 1, 2, 3)), unnamed)
  expect_error(tax2dist(lookup, c(Species = 0, Genus = NA, Family = 2, Other = 3)), unnamed)
  expect_error(tax2dist(lookup, c(Other = 1)), "at least one level before")
  expect_error(
    tax2dist(lookup, c(Species = 0, Genus = 1, Genus = 2, Other = 3)),
    "gives these levels more than once: Genus.",
    fixed = TRUE
  )

  # Its name is free, and its distance can equal that of the highest rank
  expect_equal(
    tax2dist(lookup, c(Species = 0, Genus = 1, Family = 2, Unrelated = 3))@distance,
    tax2dist(lookup, tax_distance)@distance
  )
  expect_equal(max(tax2dist(lookup, c(Species = 0, Genus = 1, Family = 2, Other = 2))@distance), 2)
})

test_that("tax2dist() refuses a taxonomy that uses one name for two taxa", {
  twice <- taxonomy(10, 5, 2)[c(1, 2, 3, 3, 4, 2), ]
  two_orders <- cbind(taxonomy(10, 5, 2), Order = rep(c("o1", "o2"), each = 5))
  with_order <- c(tax_distance[1:3], Order = 3, Other = 4)
  for (precompute_dist in c(TRUE, FALSE)) {
    # A species is named in one row, whatever is above it
    expect_error(
      tax2dist(epithets, tax_distance, precompute_dist),
      "more than one row at the lowest level of the taxonomy, Species: alba. Each row",
      fixed = TRUE
    )
    expect_error(tax2dist(twice, tax_distance, precompute_dist), "Species: sp3, sp2. Each row")

    # A name of a higher rank is under the same names wherever it is
    expect_error(
      tax2dist(split_genus, tax_distance, precompute_dist),
      "at the level Genus are under more than one name at the level Family: g1. A name",
      fixed = TRUE
    )
    expect_error(
      tax2dist(two_orders, with_order, precompute_dist),
      "at the level Family are under more than one name at the level Order: f1, f2. A name",
      fixed = TRUE
    )
  }

  # A long list of names is cut short
  many <- taxonomy(20, 10, 2)
  many$Family <- paste0("f", 1:20)
  expect_error(
    tax2dist(many, tax_distance),
    "Family: g1, g2, g3, g4, g5, and 5 more. A name",
    fixed = TRUE
  )
})

test_that("a taxonomy gives the same ordinariness with and without a distance matrix", {
  lookups <- list(
    taxonomy(10, 5, 2), taxonomy(10, 5, 1), taxonomy(12, 9, 3), taxonomy(6, 1, 1),
    taxonomy(7, 7, 7), taxonomy(3, 1, 1), taxonomy(9, 3, 3), taxonomy(8, 4, 2)[8:1, ]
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
  # Names do not let a partition that lacks a species through
  named <- matrix(1:18, ncol = 2, dimnames = list(paste0("sp", 1:9), c("a", "b")))
  expect_error(metacommunity(named, sim), "must have equal types")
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
