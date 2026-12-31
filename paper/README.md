# Paper and slides

- `rj_submit/nowcast.Rmd` is the paper and `slides/slides.qmd` the slides.
- `make_figures.R` draws the figures and writes the tables that both use. Run it
  from the package root. It needs the development version of the package.
- `coverage.R` simulates how often the prediction intervals hold when the
  quarter is not over, and writes `tables/coverage.csv`.
- `real_time.R` nowcasts each quarter from the figures known at the time and
  writes `tables/real_time.csv`. It downloads them from ALFRED and needs a FRED
  API key in the environment variable `FRED_API_KEY`.
- `outcome.R` downloads what GDP growth in the first quarter of 2026 turned out to
  be, at each release, and writes `tables/outcome.csv`. It needs the same key.
- `data/` holds the FRED series as downloaded in April 2026. Consumer sentiment
  (UMCSENT) is not included, since the University of Michigan holds the
  copyright: the script downloads it from FRED.
- This version replaces those of April and 26 to 29 December 2026. The paper ends
  with a list of corrections.
