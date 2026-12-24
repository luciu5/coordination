## Historical release preparation for coordination 0.1.0

coordination 0.1.0 was checked on Ubuntu 22.04.5, R 4.6.2, with antitrust
0.99.43.9000 from candidate 02492f2. Ordinary R CMD check on the built
source tarball finished with status OK. Examples, tests, all three vignettes
and the PDF manual ran. The local CRAN-style check with incoming disabled
finished with zero errors, zero warnings and two notes concerning network
time and the unavailable HTML Tidy executable.

The full incoming check stopped because the host could not resolve the
CRAN index. Hosted Windows, macOS ARM and R-devel certification is pending.
Submission also awaits a compatible published antitrust (minimum 0.99.43)
and a clean-library check against that publication. The economic benchmarks,
independent review and local check results are recorded in the December 7
readiness repairs report under artifacts/.
