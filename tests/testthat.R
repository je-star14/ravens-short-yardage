# Runs the test suite from the project root: Rscript tests/testthat.R
# (Loading testthat here also lets renv record it in renv.lock.)
library(testthat)
test_dir(file.path("tests", "testthat"), stop_on_failure = TRUE)
