## Submission

This is an update of the CRAN package `rdiversity` from 2.3.0 to 2.4.0.

This release corrects several results, and brings the package into agreement
with its Julia counterpart, Diversity.jl. Two kinds of change may affect
existing code:

* Some calls that returned a wrong or meaningless result now give an error.
  `tax2dist()`, `phy2dist()`, `dist2sim()` and `metacommunity()` check their
  arguments more strictly.
* The table of results has changed. The `measure`, `type_name` and
  `partition_name` columns hold different values, and the `dat_id` column is
  now `div_type`.

`NEWS.md` lists each change. There are no reverse dependencies on CRAN, so no
other packages are affected.

## Test environments

* local macOS install (R 4.6.2)
* GitHub Actions:
  * ubuntu-latest (R devel, release, oldrel-1)
  * windows-latest (R release)
  * macos-latest (R release)
* R-hub v2 (linux, windows, macos; R devel)

## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

There are no reverse dependencies.
