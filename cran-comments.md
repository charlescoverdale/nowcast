# CRAN submission comments: nowcast 0.1.1

## Reason for this submission

Minor fix, and the first update since 0.1.0: the print method for
nowcast results showed the interval level as a quoted string
(`"95%" CI`); it prints as `95% CI` again. Details in NEWS.md.

## R CMD check results

0 errors | 0 warnings | 0 notes (`R CMD check --as-cran --run-donttest`
with the remote incoming checks, R 4.5.2, macOS).

The check machine printed a note about itself rather than the package:
"Skipping checking HTML validation" (its HTML Tidy is too old).

The package makes no network calls.

## Downstream dependencies

One: fred, by the same maintainer, suggests nowcast and uses it only in
a vignette that runs when a FRED API key is set. This release changes
only a print method, so fred is unaffected.
