## Update from 0.1.2 to 0.2.0

* The weighted fuzzy distance is now computed on the spreads of the
  triangular fuzzy numbers (see NEWS.md), so results differ from 0.1.2.
* New arguments n_init and seed; degenerate Xie-Beni values are reported as Inf.

## Checks

* R CMD check on Windows 10 (R 4.5.2): 0 errors | 0 warnings | 0 notes
* win-builder (R-devel): Status OK
