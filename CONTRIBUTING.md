# Contributing

Issues and pull requests are welcome. Keep changes modular, preserve strict
same-product activity matching, and add focused tests for changes to analysis
units, date windows, missing-value handling, or statistical metrics.

Before opening a pull request, run:

```r
devtools::document()
devtools::test()
devtools::check()
pkgdown::build_site()
```
