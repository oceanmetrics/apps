# run the repo's checks: Rscript tests/testthat.R (from the repo root)
librarian::shelf(
  testthat,
  quiet = T)

dir_tests <- if (dir.exists("tests/testthat")) "tests/testthat" else "testthat"
test_dir(dir_tests, stop_on_failure = T)
