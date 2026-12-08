## Local release preparation

On Ubuntu 22.04.5 with R 4.6.2 and antitrust candidate 02492f2, ordinary
R CMD check on the built source tarball completed with status OK. All three
vignettes, examples, tests and the PDF manual ran. The local CRAN-style
run with incoming checks disabled produced two notes. The host could not
verify network time and the HTML Tidy executable was unavailable.

Incoming feasibility was blocked by unavailable CRAN index hosts. The
Windows, macOS and R-devel workflow configurations await execution. The
published antitrust dependency must satisfy the minimum version before
submission. Detailed economic benchmarks and check evidence are in the
dated repository audit under artifacts/.
