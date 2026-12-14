# Run from the repo root: Rscript analysis/amf-bednets/tests/run_tests.R
testthat::test_dir("analysis/amf-bednets/tests/testthat", reporter = "summary", stop_on_failure = TRUE)
