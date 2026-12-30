# SIconfronta 1.4.0

* Values expressed by very small numbers, with a range lower than 1e-10, are no
  longer reported as equal to each other (defect of v1.3.0).
* The panels of the first page have different ids.
* Functions shared with SIprecisa are in files that are the same in the two
  packages (`R/utils_common.R` and `R/fct_loadfile02.R`).
* The minimum number of values is defined in one place only, its value is unchanged.
* R 4.6.2 and packages from CRAN as of 2026-12-29, the same versions used by
  SIprecisa. Calculations and verdicts are unchanged.

# SIconfronta 1.3.0

* The pdf report is created with Quarto and Typst: LaTeX is no longer required.
* The Word summary comes from the same template and has the same plots.
* Confidence intervals in the Word summary have the dash between the two limits.
* Names and texts provided by the user are printed as they are, without
  interpreting the Markdown syntax.
* The versions of Quarto and Typst are included in the report.
* Artificial delays removed from the creation of the reports. The sessioninfo and
  rmarkdown packages are no longer direct dependencies.
* The legend of the plots always shows removed and not removed points.
* Plots are no longer separated from their captions in the pdf report.
* Analytes follow the order of the csv file both in the menu and in the reports.
* The results of the tests are no longer split by the cards of the app.
* csv files with semicolons and dots are also imported when they have columns of
  integers.
* Information pages updated.

# SIconfronta 1.2.1

Calculation fixes: previously issued reports may be affected.

* The t-test verdict was obtained by comparing strings: a significant difference
  could be reported as not significant when the experimental t was 10 or higher
  (two samples, and one sample against a reference value).
* The F-test verdict is based on the exact p-value instead of the rounded one.
* Two-sided p-values can no longer be greater than 1.
* Two groups with the same mean, standard deviation or value are no longer
  reported as a group compared with itself.
* Values lower than 0.0001 are no longer shown as 0.
* The points of the report plots are drawn at their value: they were also moved
  along the vertical axis by a random amount.
* The choice of the hypotheses and the significance level are unchanged.

Data import fixes:

* csv files with empty cells are rejected, showing the row and the column.
* csv files that can only be read in part are rejected: rows following an empty
  or malformed line were silently discarded.
* The columns for analytes, groups, responses and uncertainties must be different
  and the uncertainties can't be negative.

Traceability fixes:

* Results can't be saved when values are fewer than the required minimum or all
  equal, and stored results are never partially updated.
* Removed points are restored when going back to a saved analyte, and a second
  click on the same point is no longer ignored.
* Analytes selected but not saved no longer stop the report or shift the captions.
* The reported version is the installed one instead of the latest GitHub release.
  The gh package and the internet connection are no longer required.

# SIconfronta 1.2.0

Dockerfile added for docker and shinyproxy deployment.

# SIconfronta 1.1.2

* bug fixed in report layout;
* automatic check on output of stat tests.
  
# SIconfronta 1.1.1

* bug fixed in outlier tests.

# SIconfronta 1.1.0

* reports in Word format;
* csv files with semicolon as field separator and comma as decimal mark.

# SIconfronta 1.0.0

* First stable release.
* Package renamed from {comparat} to {SIconfronta}.
* new {bslib} UI based on cosmo bootswatch bootstrap 5 theme.
* new logo for the pdf report.
* added documentations for the validation tests.
* added documentations for the base structure of the app.

# comparat 0.0.0.9000

* Development version which compares:
  - two of independent sets of values;
  - two independent sets of values, one of which is only summarised by
  mean, standard deviation and number of values;
  - one set of values and a reference value;
  - two measurement values with extended uncertainty.
* Automatic validation tests by Github Actions and {testthat} R package.

# comparat 0.0.0.5000

* First development version for comparing two independent series of numeric values.
* Added a `NEWS.md` file to track changes to the package.

