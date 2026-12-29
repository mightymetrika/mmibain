## mmibain 0.2.1

At the request of the lavaan maintainer, this maintenance release replaces
two direct reads of the @test slot in one unit test with calls to
lavaan::lavInspect(..., "test") for compatibility with lavaan 2.0.
The test still compares the same standard test statistic. No package
functions or user-facing behavior have changed.

## R CMD check --as-cran

Windows 11 x64, R 4.6.0, lavaan 0.7-4

0 errors | 0 warnings | 0 notes

All 37 test expectations passed. The testthat logs for 0.2.0 and 0.2.1
show the same 16 igraph deprecation warnings in the game tests.
