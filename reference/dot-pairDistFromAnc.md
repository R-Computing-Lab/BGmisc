# Reduce an ancestor distance matrix to a pairwise generational distance matrix

Given the `n x n` ancestor distance matrix returned by
`ped2com(component = "distance")`, computes a pairwise distance matrix
`D` where `D[i, j]` summarizes the relationship between individuals `i`
and `j` through their common ancestors.

## Usage

``` r
.pairDistFromAnc(ancDist, method, flatten_diag = FALSE)
```

## Arguments

- ancDist:

  Ancestor distance matrix from `ped2com(component = "distance")`:
  `ancDist[i, j]` is the minimum number of parent-child steps from
  individual `i` up to ancestor `j`; `NA` if `j` is not an ancestor of
  `i`; diagonal = 0.

- method:

  One of `"path"`, `"mrca_min"`, `"mrca_max"`, or `"mrca_all"`.

- flatten_diag:

  If `TRUE`, the diagonal of the returned matrix will be set to 0. If
  you force the diagonal to 0, mrca_max behaves more like a conventional
  distance matrix. If you keep the computed diagonal, you preserve extra
  pedigree information about how deep each person sits in the ancestry
  structure.

## Value

A symmetric numeric `n x n` matrix; `NA` for unrelated pairs. If
`ancDist` is sparse, the returned matrix is also sparse.

## Details

For each potential common ancestor column `c`, the combined step count
`ancDist[i, c] + ancDist[j, c]` is computed for all pairs simultaneously
via `outer`, then collapsed across ancestors with `pmin`/`pmax`.
