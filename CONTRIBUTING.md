# Contributing to sapid

## Setup

You need R `>= 4.5.0`, the [Quarto CLI](https://quarto.org/),
[air](https://posit-dev.github.io/air/) and
[jarl](https://jarl.etiennebacher.com/). [prek](https://prek.j178.dev/) runs
the hooks in `prek.toml` and is optional.

Dependencies come from CRAN, Bioconductor (`AlpsNMR`) and R-universe
(`cascade`):

```r
install.packages("pak", repos = "https://cloud.r-project.org")
options(repos = c(
  adafede = "https://adafede.r-universe.dev",
  tima = "https://taxonomicallyinformedannotation.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))
pak::local_install_deps(dependencies = TRUE)
pak::pak(c("lintr", "spelling", "roxygen2", "grateful", "covr"))
```

## Never install from the repository root

`sapid` uses `LazyData: TRUE`. If your working copy holds the study's raw files
under `data/` (ignored by Git), `R CMD INSTALL .`, `pkgload::load_all(".")`,
`roxygen2::roxygenise()` and `covr::package_coverage()` scan them and stall.
Build the tarball, which applies `.Rbuildignore`, and install it into a
temporary library:

```sh
export TMP=$(mktemp -d)
R CMD build --no-build-vignettes --no-manual .
mv sapid_*.tar.gz "$TMP/"
mkdir -p "$TMP/lib" "$TMP/pkg"
R CMD INSTALL -l "$TMP/lib" "$TMP"/sapid_*.tar.gz
export R_LIBS_USER="$TMP/lib:$(Rscript -e 'cat(paste(.libPaths(), collapse = ":"))')"
```

The commands below assume that shell.

## Checks

CI runs all of these and requires them to be clean, with 100% line coverage.

```sh
# Tests; they must not leave Rplots*.pdf behind
Rscript -e 'tinytest::test_package("sapid")'

# Format and lint
air format . --check
jarl check .

# lintr needs the installed package, or object_usage_linter reports
# false positives
tar -xzf "$TMP"/sapid_*.tar.gz -C "$TMP/pkg"
cp .lintr "$TMP/pkg/sapid/.lintr"
Rscript -e '
  lints <- lintr::lint_package(file.path(Sys.getenv("TMP"), "pkg", "sapid"))
  print(lints)
  quit(status = length(lints) > 0L)
'

# Undeclared global variables and functions
Rscript -e '
  out <- tools:::.check_code_usage_in_package("sapid")
  writeLines(out)
  quit(status = length(out) > 0L)
'

# Spelling (en-US); add only real domain terms to inst/WORDLIST
Rscript -e '
  res <- spelling::spell_check_package(".")
  print(res)
  quit(status = nrow(res) > 0L)
'

R CMD build --no-manual .
R CMD check --no-manual sapid_*.tar.gz
```

## Documentation

- After changing roxygen comments, run `roxygen2::roxygenise()` in a copy of
  the tracked files (`git ls-files`) and copy `man/` and `NAMESPACE` back.
- `README.md` is generated: edit `README.qmd` and run
  `quarto render README.qmd --to gfm`.
- Describe user-visible changes in `NEWS.md`.

## Pull requests

- A bug fix comes with a test in `inst/tinytest/` that fails without it.
- A change to a statistic states what it computes and is tested against an
  independent reference (`stats::cor.test()`, a closed form, an exact
  enumeration).
- The checks above pass.
