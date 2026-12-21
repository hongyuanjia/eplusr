library(testthat)
library(eplusr)
eplusr_option(verbose_info = FALSE)

runner <- Sys.getenv("_EPLUSR_TEST_RUNNER_")
if (nzchar(runner) && file.exists(runner)) {
    source(runner, local = TRUE)
} else {
    test_check("eplusr")
}
