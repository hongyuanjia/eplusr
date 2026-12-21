# Skip tests that exercise external programs or network services unless the
# single integration-test mode is explicitly enabled.
skip_if_not_integration <- function() {
    skip_if_not(
        identical(Sys.getenv("_EPLUSR_RUN_INTEGRATION_TESTS_"), "true"),
        "integration tests are disabled"
    )
}

# Check whether background callr workers load a version of eplusr whose
# energyplus() supports the `output` profile argument.
eplus_bg_has_output <- function() {
    tryCatch(
        callr::r(function() "output" %in% names(formals(eplusr::energyplus))),
        error = function(e) FALSE
    )
}

# Check whether background callr workers load a version of eplusr whose
# run_multi() supports the `on_finish` callback argument.
eplus_bg_has_on_finish <- function() {
    tryCatch(
        callr::r(function() "on_finish" %in% names(formals(eplusr::run_multi))),
        error = function(e) FALSE
    )
}

# Check whether background callr workers load a version of eplusr whose
# run_multi() supports the `skip` argument.
eplus_bg_has_skip <- function() {
    tryCatch(
        callr::r(function() "skip" %in% names(formals(eplusr::run_multi))),
        error = function(e) FALSE
    )
}

# Create a minimal fake EnergyPlus installation directory with an executable
# and versioned Energy+.idd for discovery and runner tests.
fake_eplus_install <- function(parent, ver = LATEST_EPLUS_VER, name = NULL) {
    ver <- standardize_ver(ver)
    if (is.null(name)) {
        name <- paste0("EnergyPlus-", gsub(".", "-", ver, fixed = TRUE))
    }

    dir <- file.path(parent, name)
    dir.create(dir, recursive = TRUE)
    writeLines(paste0("!IDD_Version ", ver), file.path(dir, "Energy+.idd"))
    exe <- file.path(
        dir,
        paste0("energyplus", if (is_windows()) ".exe" else "")
    )
    file.create(exe)
    if (!is_windows()) {
        Sys.chmod(exe, "755")
    }
    dir
}

# Build a test double for eplus_default_path() rooted under `root` (with an
# optional separate `local_root` for user-level default paths).
mock_eplus_default_path <- function(root, local_root = root) {
    function(ver, local = FALSE) {
        ver <- convert_to_eplus_ver(ver, all_ver = eplus_known_versions())
        ver_dash <- paste0(ver[, 1L], "-", ver[, 2L], "-", ver[, 3L])
        parent <- if (isTRUE(local)) local_root else root
        file.path(parent, paste0("EnergyPlus-", ver_dash))
    }
}

# Run `code` with an isolated EnergyPlus discovery cache (all 4 .globals fields,
# options(eplusr.eplus_dirs), and all EPLUSR_* discovery env vars) and restore
# the prior state on exit.
with_clean_eplus_cache <- function(code) {
    old_eplus <- .globals$eplus
    old_source <- .globals$eplus_source
    old_updater <- .globals$eplus_updater
    old_scanned <- .globals$eplus_scanned
    old_sig <- .globals$eplus_env_sig
    old_dirs <- getOption("eplusr.eplus_dirs")
    env_vars <- c(
        "EPLUSR_EPLUS_DIRS",
        "EPLUSR_CACHE_DIR",
        "EPLUSR_STRICT",
        "EPLUSR_EPLUS_VERSIONS"
    )
    old_env <- Sys.getenv(env_vars, unset = NA_character_)
    empty_cache <- tempfile("eplus-empty-cache-")
    on.exit(
        {
            .globals$eplus <- old_eplus
            .globals$eplus_source <- old_source
            .globals$eplus_updater <- old_updater
            .globals$eplus_scanned <- old_scanned
            .globals$eplus_env_sig <- old_sig
            options(eplusr.eplus_dirs = old_dirs)
            for (nm in env_vars) {
                if (is.na(old_env[[nm]])) {
                    Sys.unsetenv(nm)
                } else {
                    do.call(
                        Sys.setenv,
                        stats::setNames(list(old_env[[nm]]), nm)
                    )
                }
            }
            unlink(empty_cache, recursive = TRUE, expand = FALSE)
        },
        add = TRUE
    )

    .globals$eplus <- list()
    .globals$eplus_source <- list()
    .globals$eplus_updater <- list()
    .globals$eplus_scanned <- FALSE
    .globals$eplus_env_sig <- NULL
    options(eplusr.eplus_dirs = NULL)
    Sys.unsetenv(c(
        "EPLUSR_EPLUS_DIRS",
        "EPLUSR_STRICT",
        "EPLUSR_EPLUS_VERSIONS"
    ))
    Sys.setenv(EPLUSR_CACHE_DIR = empty_cache)

    force(code)
}
if (
    identical(Sys.getenv("NOT_CRAN"), "true") &&
        identical(Sys.getenv("CI"), "true") &&
        !is_avail_eplus(LATEST_EPLUS_VER)
) {
    install_eplus(LATEST_EPLUS_VER, local = TRUE)
    # NOTE: From EnergyPlus v23.1, the supported oldest version for transition
    # is v9.0. Have to install at least one version before v23.1 for testing
    # older version transitions
    if (
        identical(Sys.getenv("_EPLUSR_RUN_INTEGRATION_TESTS_"), "true") &&
            !is_avail_eplus("22.2")
    ) {
        install_eplus("22.2", local = TRUE)
    }
}
