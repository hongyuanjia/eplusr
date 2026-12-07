.onLoad <- function(libname, pkgname) {
    # To get rid of the CRAN check NOTE like:
    # > Running R code in 'testthat.R' had CPU time 6.6 times elapsed time
    # See: https://github.com/Rdatatable/data.table/issues/5658
    if (any(grepl("_R_CHECK", names(Sys.getenv()), fixed = TRUE))) {
        data.table::setDTthreads(2)
    }
    S7::S7_on_load()
}

.onUnload <- function(libpath) {
    S7::S7_on_unload()
}

# Clean up external generic bindings (e.g., `as.list`, `print`) created by
# top-level `S7::method()` calls so standard `S3method()` registrations target
# the real generics (e.g., `base::as.list`, `base::print`).
S7::S7_on_build()
