# fcmfd 0.2.0

## Changes affecting results

* The weighted fuzzy distance is now computed on the left and right spreads
  (c - l and r - c) of each TFN, following the formulation of D'Urso et al.
  (2016). Previously it was computed on the lower and upper bounds (l, r).
  Memberships, adaptive weights (wc, ws), objective values and Xie-Beni
  values differ from those of earlier versions. Prototypes are still
  reported as (l, c, r).
* With constant spreads (e.g. the default symmetric dictionary away from the
  scale bounds) the spread term is almost null, so the weights are
  wc = ws = 0.5 and the method behaves essentially as classical fuzzy
  c-means on the centers. Informative weights require spreads that vary
  across observations (e.g. asymmetric dictionaries).

## New behaviour

* New argument `n_init` (default 10): for each candidate number of clusters,
  the algorithm is run from `n_init` random initializations of the
  membership matrix and the solution with the smallest objective function is
  retained, which reduces the risk of local minima.
* New argument `seed`: optional integer that initializes the random number
  generator for reproducible results. With `seed = NULL` the current random
  state is used.
* The Xie-Beni index returns `Inf` when two prototypes are (nearly)
  coincident: when their squared fuzzy distance is below 1e-6 or below 1e-4
  times the largest squared distance between any pair of prototypes.
* `fcmTFN()` now returns `converged`, and a warning is issued if the maximum
  number of iterations is reached without convergence.
* `summary()` reports convergence and labels degenerate values of k.
* `plot_xb()` handles `Inf` values, marking them at the top of the plot.
* The Xie-Beni index treats prototypes as coincident when their squared
  fuzzy distance is below 1e-6.

## Other changes

* Extensive input validation in the internal functions, and a new unit test
  suite (testthat) covering exported and internal functions.
* New internal function `compute_objective()`.

## Documentation

* Added D'Urso et al. (2016) to the references.

