# Paper and slides

- `rj_submit/nowcast.Rmd` is the paper and `slides/slides.qmd` the slides.
- `make_figures.R` draws the figures and writes the tables that both use. Run it
  from the package root. It needs the development version of the package.
- `coverage.R` simulates how often the prediction intervals hold when the
  quarter is not over, and writes `tables/coverage.csv`.
- `data/` holds the FRED series as downloaded in April 2026. Consumer sentiment
  (UMCSENT) is not included, since the University of Michigan holds the
  copyright: the script downloads it from FRED.
- This version replaces the one of April 2026. The paper ends with a list of
  corrections.
