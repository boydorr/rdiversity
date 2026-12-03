# rdiversity 2.4.0

* `dist2sim()` now gives a similarity of 1, not `NaN`, when every distance is zero
  and `normalise = TRUE`: types no distance apart are as similar as a type is to
  itself
* `dist2sim()` now gives an error for a `max_d` of zero when any distance is above
  zero
* `dist2sim()` now gives an error for a `transform` that is neither "linear" nor
  "exponential", where it returned the distances unconverted. `transform` is now
  "linear" by default
* `metacommunity()` now gives an error for a partition with a missing value, or one
  that sums to zero, where it returned a metacommunity of missing values
* A partition that does not sum to 1 is still normalised. Counts are now normalised
  with nothing said, and any other values with a warning, where both drew a message
* `similarity()` now gives a warning for a matrix with values above 1. The matrix
  is used as it is
* `phy2dist()` now loads the `ape` package itself, so it no longer fails when
  nothing else has loaded it. Where `ape` is not installed, the error says so
* `metacommunity()` now gives the right diversity for a taxonomy from
  `tax2dist(precompute_dist = FALSE)`. It now works from the abundance of each
  taxon, and is very quick, even at scale
* `tax2dist()` now gives an error for a taxonomy that uses one name for two taxa:
  a species named in two rows, or a name at a higher level under two names at the
  level above. They were taken to be one taxon, with nothing said
* `dist2sim()` now normalises a taxonomy with no distance matrix by the largest
  distance between two of its species by default, as it does one with a matrix
* `tax2dist()` now takes a taxonomy of one level, and its error for a missing name
  says what is wrong
* `tax2dist()` now gives an error for more than 10,000 species when
  `precompute_dist` is not set, since their distance matrix takes over 0.8 GB.
  `precompute_dist = FALSE` works without a matrix, and `precompute_dist = TRUE`
  builds a matrix of any size
* `tax2dist()` now builds its distance matrix far faster
* `phy2dist()` now reads `precompute_dist`, which it ignored. It cannot work
  without a distance matrix, so FALSE is an error, as is a tree with more species
  than a number given. When `precompute_dist` is not set, a tree of more than
  10,000 species is an error because of its size
* `metacommunity()` no longer has a method for a similarity with no partition. It
  gave an error for every input
* `metacommunity()` now matches the types of the partition and of the similarity by
  name where both have names. The same names in another order are matched, with a
  warning, and names that differ are an error. The types were paired by position,
  whatever their names
* The `measure` column of a result now names the measures as Diversity.jl does:
  "RawAlpha", "NormalisedAlpha", "RawBeta", "NormalisedBeta", "RawRho",
  "NormalisedRho" and "Gamma", where it had "raw alpha" and so on
* The `dat_id` column of a result is now `div_type`, and is the first column, as in
  Diversity.jl. Its values are Diversity.jl's too: "Unique", "Arbitrary Z",
  "Taxonomy", "Phylogenetic Distance", "Phylogenetic Branch" and "Genetic (VCF)".
  The slot and the argument called `dat_id`, and their values, are unchanged
* The `type_name` and `partition_name` columns of a result are now always character.
  They were factors, or numbers where the names looked like numbers or were missing.
  The `q` column of `subdiv()` and `metadiv()` now holds the orders exactly as given
* `inddiv()` now gives a type that is absent from a subcommunity the values that the
  formulas give, as Diversity.jl does: `Inf` for alpha and rho and 0 for beta where
  nothing like it is there, and its own value for gamma. They were `NaN`, and 0 for
  gamma. Subcommunity and metacommunity values are unchanged
* The `ordinariness` of a metacommunity now holds 0 where it held `NaN`
* `gen2dist()` now names its distances by the samples whatever `biallelic` is. They
  were numbered when `biallelic` was FALSE
* The citation of the package now gives its current version, and slips in the
  README and in three help pages are corrected
* `tax2dist()` now needs `tax_distance` to list the levels from the lowest up, with
  distances that do not decrease, ending with the distance of species that share no
  level. Anything else is an error. The distances were sorted, which cannot order
  two levels at the same distance

# rdiversity 2.3.0

* Fixed `repartition()` for non-phylogenetic metacommunities: it previously passed a
  bare similarity matrix to `metacommunity()`, which has not accepted matrices for a
  while
* Added tests for `gen2dist()`, `inddiv()`, `repartition()` and the high-level
  diversity-measure wrappers
* Corrected the `gen2dist()` documentation
* Removed the vendored `binary.R` library; the taxonomic and genetic bit handling
  is now implemented directly in base R
* **Breaking:** `as.binary()` (and its associated S3 methods) is no longer
  exported, as it was only ever an internal implementation detail
* Dropped the `reshape2` dependency (superseded upstream); the `melt()` calls in
  `inddiv()`/`subdiv()`/`metadiv()` are replaced by a small internal base-R helper
* Migrated continuous integration from Travis CI and AppVeyor to GitHub Actions
* Added `lint`, `pr-commands` and R-hub v2 (`rhub`) workflows
* Formatted the codebase with `styler` and added a `.lintr` configuration so the
  package passes `lintr::lint_package()` cleanly
* Added a `cran-comments.md` template and tidied the repository (ignore rules,
  build artefacts).

# rdiversity 2.2.0

* Added internal support for binary (base-2) number objects, used when encoding
  taxonomic and genetic data as similarities (`taxid()`, `taxvec()`,
  `taxmask()`).
* Fixed CRAN check notes and corrected the package URL and maintainer field.

# rdiversity 2.1.3

* Add dependency on markdown to fix win-builder warning

# rdiversity 2.1.2

* Add vignette
* Remove deprecated functionality - `metacommunity()` no longer allows matrices as a similarity argument
* Increase unit tests coverage

# rdiversity 2.0

* Standardised metacommunity input
* New functions added to calculate genetic similarity matrices

# rdiversity 1.2.1

* Fix problems that occur when user doesn't have row names in the partition object
* Update citation

# rdiversity 1.2

* Allow partition types to be input in any order, or with missing or additional types
* Tests added for new functionality

# rdiversity 1.1

* Removed redundant argument `chainsaw(depth)`
* Renamed `chainsaw(interval)` to `chainsaw(depth)`
* Minor edits to documentation

# rdiversity 1.0

* Initial submission to CRAN
