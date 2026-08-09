# Run with: Rscript tests/testthat.R   (from the project root)
library(testthat)

# This is a Shiny app rather than a package, so the helpers are sourced
# directly instead of being loaded from a namespace.
for (f in list.files("R", pattern = "[.][Rr]$", full.names = TRUE)) source(f)

test_dir("tests/testthat", stop_on_failure = TRUE)
