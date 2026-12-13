fake_eplus_install <- function(parent, ver = LATEST_EPLUS_VER, name = NULL) {
    ver <- standardize_ver(ver)
    if (is.null(name)) name <- paste0("EnergyPlus-", gsub(".", "-", ver, fixed = TRUE))

    dir <- file.path(parent, name)
    dir.create(dir, recursive = TRUE)
    writeLines(paste0("!IDD_Version ", ver), file.path(dir, "Energy+.idd"))
    file.create(file.path(dir, paste0("energyplus", if (is_windows()) ".exe" else "")))
    dir
}

with_clean_eplus_cache <- function(code) {
    old_eplus <- .globals$eplus
    old_source <- .globals$eplus_source
    old_scanned <- .globals$eplus_scanned
    old_sig <- .globals$eplus_env_sig
    old_dirs <- getOption("eplusr.eplus_dirs")
    env_vars <- c("EPLUSR_EPLUS_DIRS", "EPLUSR_CACHE_DIR", "EPLUSR_STRICT", "EPLUSR_EPLUS_VERSIONS")
    old_env <- Sys.getenv(env_vars, unset = NA_character_)
    empty_cache <- tempfile("eplus-empty-cache-")
    on.exit({
        .globals$eplus <- old_eplus
        .globals$eplus_source <- old_source
        .globals$eplus_scanned <- old_scanned
        .globals$eplus_env_sig <- old_sig
        options(eplusr.eplus_dirs = old_dirs)
        for (nm in env_vars) {
            if (is.na(old_env[[nm]])) {
                Sys.unsetenv(nm)
            } else {
                do.call(Sys.setenv, stats::setNames(list(old_env[[nm]]), nm))
            }
        }
        unlink(empty_cache, recursive = TRUE)
    }, add = TRUE)

    .globals$eplus <- list()
    .globals$eplus_source <- list()
    .globals$eplus_scanned <- FALSE
    .globals$eplus_env_sig <- NULL
    options(eplusr.eplus_dirs = NULL)
    Sys.unsetenv(c("EPLUSR_EPLUS_DIRS", "EPLUSR_STRICT", "EPLUSR_EPLUS_VERSIONS"))
    Sys.setenv(EPLUSR_CACHE_DIR = empty_cache)

    force(code)
}

test_that(".onLoad() does not locate EnergyPlus", {
    with_clean_eplus_cache({
        get(".onLoad", envir = asNamespace("eplusr"))("", "eplusr")

        expect_identical(.globals$eplus, list())
        expect_false(.globals$eplus_scanned)
    })
})

test_that("EnergyPlus can be lazily located from eplusr.eplus_dirs", {
    with_clean_eplus_cache({
        root <- tempfile()
        fake <- fake_eplus_install(root)
        options(eplusr.eplus_dirs = root)

        cfg <- eplus_config(LATEST_EPLUS_VER)

        expect_identical(cfg$dir, normalizePath(fake))
        expect_false(.globals$eplus_scanned)
    })
})

test_that("avail_eplus() performs full lazy discovery once", {
    with_clean_eplus_cache({
        root <- tempfile()
        fake_eplus_install(root)
        options(eplusr.eplus_dirs = root)

        expect_true(numeric_version(LATEST_EPLUS_VER) %in% avail_eplus())
        expect_true(.globals$eplus_scanned)
    })
})

test_that("locate_eplus() accepts extra parent and exact installation dirs", {
    with_clean_eplus_cache({
        root <- tempfile()
        fake <- fake_eplus_install(root)

        expect_true(numeric_version(LATEST_EPLUS_VER) %in% locate_eplus(dirs = root))

        .globals$eplus <- list()
        .globals$eplus_scanned <- FALSE

        expect_true(numeric_version(LATEST_EPLUS_VER) %in% locate_eplus(dirs = fake))
    })
})

test_that("locate_eplus() preserves existing custom EnergyPlus paths", {
    with_clean_eplus_cache({
        custom <- fake_eplus_install(tempfile(), name = "custom-eplus")
        root <- tempfile()
        fake_eplus_install(root)

        suppressMessages(use_eplus(custom))
        locate_eplus(dirs = root)

        expect_identical(eplus_config(LATEST_EPLUS_VER)$dir, normalizePath(custom))
    })
})

test_that("invalid extra EnergyPlus dirs are ignored quietly", {
    with_clean_eplus_cache({
        expect_silent(locate_eplus(dirs = file.path(tempdir(), "missing-eplus-dir")))
    })
})

test_that("locate_eplus() and use_eplus() honor candidate priority and highest-version tie-breaking", {
    with_clean_eplus_cache({
        root_explicit <- tempfile("eplus-explicit-")
        root_opt1 <- tempfile("eplus-opt1-")
        root_opt2 <- tempfile("eplus-opt2-")
        on.exit(unlink(c(root_explicit, root_opt1, root_opt2), recursive = TRUE), add = TRUE)

        explicit_901 <- fake_eplus_install(root_explicit, ver = "9.0.1")
        opt1_901 <- fake_eplus_install(root_opt1, ver = "9.0.1")
        opt2_900 <- fake_eplus_install(root_opt2, ver = "9.0.0")

        # Highest version wins regardless of order, and ties pick the first candidate
        options(eplusr.eplus_dirs = c(root_opt2, root_opt1, explicit_901))
        cfg_auto <- suppressMessages(use_eplus("9.0"))
        expect_identical(cfg_auto$dir, normalizePath(opt1_901))

        # Explicit dirs in locate_eplus() overrides previously auto-discovered entry
        locate_eplus(dirs = root_explicit)
        expect_identical(eplus_config("9.0.1")$dir, normalizePath(explicit_901))

        # Updated options(eplusr.eplus_dirs) also refreshes auto-discovered entries
        options(eplusr.eplus_dirs = root_opt1)
        locate_eplus()
        expect_identical(eplus_config("9.0.1")$dir, normalizePath(opt1_901))
    })
})

test_that("EnergyPlus discovery enforces 4-tier precedence across explicit, env, option, cache, and default", {
    with_clean_eplus_cache({
        base <- tempfile("eplus-tiers-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        dir_explicit <- fake_eplus_install(file.path(base, "explicit"), ver = "25.1.0", name = "custom-25-1-0")
        root_env1 <- file.path(base, "env1")
        root_env2 <- file.path(base, "env2")
        root_opt <- file.path(base, "opt")
        cache_root <- file.path(base, "cache")
        root_def <- file.path(base, "default")

        env1_251 <- fake_eplus_install(root_env1, ver = "25.1.0")
        env2_251 <- fake_eplus_install(root_env2, ver = "25.1.0")
        opt_251 <- fake_eplus_install(root_opt, ver = "25.1.0")
        cache_251 <- fake_eplus_install(file.path(cache_root, "eplus"), ver = "25.1.0")
        def_251 <- fake_eplus_install(root_def, ver = "25.1.0")

        local_mocked_bindings(
            eplus_default_path = function(ver, local = FALSE) {
                ver <- convert_to_eplus_ver(ver, all_ver = eplus_known_versions())
                ver_dash <- paste0(ver[, 1L], "-", ver[, 2L], "-", ver[, 3L])
                if (local) file.path(root_def, "missing", paste0("EnergyPlus-", ver_dash))
                else file.path(root_def, paste0("EnergyPlus-", ver_dash))
            }
        )

        # Tier 4: default install path when higher tiers are empty
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(def_251))

        # Tier 3: EPLUSR_CACHE_DIR (<cache_root>/eplus) beats Tier 4
        Sys.setenv(EPLUSR_CACHE_DIR = cache_root)
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(cache_251))
        expect_identical(idd_cache_dir(), file.path(path.expand(cache_root), "idd"))

        # Tier 3 default root via tools::R_user_dir() when EPLUSR_CACHE_DIR is unset
        r_user_cache <- file.path(base, "r-user-cache")
        old_r_cache <- Sys.getenv("R_USER_CACHE_DIR", unset = NA_character_)
        on.exit(
            if (is.na(old_r_cache)) Sys.unsetenv("R_USER_CACHE_DIR") else Sys.setenv(R_USER_CACHE_DIR = old_r_cache),
            add = TRUE
        )
        Sys.setenv(R_USER_CACHE_DIR = r_user_cache)
        Sys.unsetenv("EPLUSR_CACHE_DIR")
        r_cache_251 <- fake_eplus_install(file.path(tools::R_user_dir("eplusr", "cache"), "eplus"), ver = "25.1.0")
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(r_cache_251))
        Sys.setenv(EPLUSR_CACHE_DIR = cache_root)

        # Tier 2b: options(eplusr.eplus_dirs) beats Tier 3
        options(eplusr.eplus_dirs = root_opt)
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(opt_251))

        # Tier 2a: EPLUSR_EPLUS_DIRS (split by .Platform$path.sep) beats Tier 2b
        Sys.setenv(EPLUSR_EPLUS_DIRS = paste(root_env1, root_env2, sep = .Platform$path.sep))
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(env1_251))
        Sys.setenv(EPLUSR_EPLUS_DIRS = paste(root_env2, root_env1, sep = .Platform$path.sep))
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(env2_251))

        # Tier 1: explicit use_eplus(path) beats Tier 2a and survives locate_eplus() and env changes
        suppressMessages(use_eplus(dir_explicit))
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(dir_explicit))
        expect_identical(suppressMessages(use_eplus("25.1.0"))$dir, normalizePath(dir_explicit))
        locate_eplus(dirs = root_env1)
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(dir_explicit))
    })
})

test_that("locate_eplus() upgrades non-explicit entries when higher tiers appear and drops removed installs", {
    with_clean_eplus_cache({
        base <- tempfile("eplus-rescan-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        cache_root <- file.path(base, "cache")
        root_def <- file.path(base, "default")
        def_251 <- fake_eplus_install(root_def, ver = "25.1.0")

        local_mocked_bindings(
            eplus_default_path = function(ver, local = FALSE) {
                ver <- convert_to_eplus_ver(ver, all_ver = eplus_known_versions())
                ver_dash <- paste0(ver[, 1L], "-", ver[, 2L], "-", ver[, 3L])
                file.path(root_def, paste0("EnergyPlus-", ver_dash))
            }
        )

        # Start with EPLUSR_CACHE_DIR already pointing at empty cache_root
        Sys.setenv(EPLUSR_CACHE_DIR = cache_root)
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(def_251))

        # Installing into the same cache_root without changing env vars: locate_eplus() upgrades Tier 4 -> Tier 3
        cache_251 <- fake_eplus_install(file.path(cache_root, "eplus"), ver = "25.1.0")
        locate_eplus()
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(cache_251))

        # Removing the cached install under strict mode: locate_eplus() drops the stale dead entry
        Sys.setenv(EPLUSR_STRICT = "true")
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(cache_251))
        unlink(cache_251, recursive = TRUE)
        expect_null(locate_eplus())
        expect_false(is_avail_eplus("25.1.0"))
    })
})

test_that("EPLUSR_STRICT skips user/system defaults while allowing explicit, env, option, and cache paths", {
    with_clean_eplus_cache({
        base <- tempfile("eplus-strict-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        root_def <- file.path(base, "default")
        def_251 <- fake_eplus_install(root_def, ver = "25.1.0")
        cache_root <- file.path(base, "cache")
        cache_242 <- fake_eplus_install(file.path(cache_root, "eplus"), ver = "24.2.0")
        explicit_251 <- fake_eplus_install(file.path(base, "explicit"), ver = "25.1.0", name = "custom-25-1-0")

        local_mocked_bindings(
            eplus_default_path = function(ver, local = FALSE) {
                ver <- convert_to_eplus_ver(ver, all_ver = eplus_known_versions())
                ver_dash <- paste0(ver[, 1L], "-", ver[, 2L], "-", ver[, 3L])
                file.path(root_def, paste0("EnergyPlus-", ver_dash))
            }
        )

        # Without strict mode, Tier 4 default path is discovered
        expect_true(is_avail_eplus("25.1.0"))
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(def_251))

        # Truthy EPLUSR_STRICT values immediately invalidate cached Tier 4 discovery and skip defaults
        for (flag in c("true", "1", "YES")) {
            Sys.setenv(EPLUSR_STRICT = flag)
            expect_false(is_avail_eplus("25.1.0"))
            expect_null(avail_eplus())
            expect_null(locate_eplus())
            expect_warning(cfg <- eplus_config("25.1.0"), class = "eplusr_warning_miss_eplus_config")
            expect_identical(cfg, list())
            expect_error(use_eplus("25.1.0"), "EPLUSR_STRICT", class = "eplusr_error_locate_eplus")
        }

        # Cache (Tier 3) and explicit path (Tier 1) still work under strict mode
        Sys.setenv(EPLUSR_CACHE_DIR = cache_root)
        expect_true(is_avail_eplus("24.2.0"))
        expect_identical(eplus_config("24.2.0")$dir, normalizePath(cache_242))
        expect_identical(avail_eplus(), numeric_version("24.2.0"))

        suppressMessages(use_eplus(explicit_251))
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(explicit_251))
        expect_identical(avail_eplus(), numeric_version(c("24.2.0", "25.1.0")))

        # Non-truthy EPLUSR_STRICT restores default discovery
        Sys.setenv(EPLUSR_STRICT = "false")
        rm_global_cache("eplus", "25.1.0")
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(def_251))
    })
})

test_that("EPLUSR_EPLUS_VERSIONS enforces exact version allowlist across discovery functions", {
    with_clean_eplus_cache({
        base <- tempfile("eplus-allowlist-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        root_env <- file.path(base, "env")
        dir_242 <- fake_eplus_install(root_env, ver = "24.2.0")
        dir_251 <- fake_eplus_install(root_env, ver = "25.1.0")
        dir_900 <- fake_eplus_install(root_env, ver = "9.0.0")
        fake_eplus_install(root_env, ver = "9.0.1")

        # Pre-register 25.1.0 explicitly before enabling the allowlist
        suppressMessages(use_eplus(dir_251))

        Sys.setenv(
            EPLUSR_EPLUS_DIRS = root_env,
            EPLUSR_EPLUS_VERSIONS = "24.2.0, 9.0.0"
        )

        # Allowed versions work, and minor lookup "9.0" restricts to allowed patch "9.0.0"
        expect_true(is_avail_eplus("24.2.0"))
        expect_identical(eplus_config("24.2.0")$dir, normalizePath(dir_242))
        expect_identical(eplus_config("9.0")$dir, normalizePath(dir_900))
        expect_identical(avail_eplus(), numeric_version(c("9.0.0", "24.2.0")))
        expect_identical(locate_eplus(), numeric_version(c("9.0.0", "24.2.0")))

        # Disallowed versions fail with typed error even when installed or previously registered
        expect_false(is_avail_eplus("25.1.0"))
        expect_false(is_avail_eplus("9.0.1"))
        expect_error(eplus_config("25.1.0"), class = "eplusr_error_eplus_version_not_allowed")
        expect_error(use_eplus("25.1.0"), class = "eplusr_error_eplus_version_not_allowed")
        expect_error(use_eplus(dir_251), class = "eplusr_error_eplus_version_not_allowed")
        expect_error(eplus_config("9.0.1"), class = "eplusr_error_eplus_version_not_allowed")

        # Malformed allowlist raises a clear typed error
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "24.2")
        expect_error(eplus_config("24.2.0"), class = "eplusr_error_invalid_eplus_versions")
    })
})

test_that("EPLUSR_* discovery env vars propagate cleanly to callr child processes", {
    skip_on_cran()

    with_clean_eplus_cache({
        base <- tempfile("eplus-callr-env-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        root_env <- file.path(base, "env")
        cache_root <- file.path(base, "cache")
        env_242 <- fake_eplus_install(root_env, ver = "24.2.0")
        cache_251 <- fake_eplus_install(file.path(cache_root, "eplus"), ver = "25.1.0")

        Sys.setenv(
            EPLUSR_EPLUS_DIRS = root_env,
            EPLUSR_CACHE_DIR = cache_root,
            EPLUSR_STRICT = "true",
            EPLUSR_EPLUS_VERSIONS = "24.2.0,25.1.0"
        )

        pkg_root <- if (requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("eplusr")) {
            getNamespaceInfo(asNamespace("eplusr"), "path")
        } else {
            NULL
        }

        res <- callr::r(
            function(pkg_root) {
                if (!is.null(pkg_root)) {
                    pkgload::load_all(pkg_root, quiet = TRUE)
                }
                err_cls <- tryCatch(
                    {
                        eplusr::eplus_config("26.2.0")
                        character()
                    },
                    error = function(e) class(e)
                )
                list(
                    avail = as.character(eplusr::avail_eplus()),
                    dir_242 = eplusr::eplus_config("24.2.0")$dir,
                    dir_251 = eplusr::eplus_config("25.1.0")$dir,
                    avail_262 = eplusr::is_avail_eplus("26.2.0"),
                    err_cls = err_cls
                )
            },
            args = list(pkg_root = pkg_root),
            libpath = .libPaths()
        )

        expect_identical(res$avail, c("24.2.0", "25.1.0"))
        expect_identical(res$dir_242, normalizePath(env_242))
        expect_identical(res$dir_251, normalizePath(cache_251))
        expect_false(res$avail_262)
        expect_true("eplusr_error_eplus_version_not_allowed" %in% res$err_cls)
    })
})

test_that("install_eplus() appends versioned subdir for macOS portable custom dir", {
    with_clean_eplus_cache({
        parent <- tempfile("eplus-macos-portable-")
        tarball <- tempfile(fileext = ".tar.gz")
        file.create(tarball)
        on.exit(unlink(c(parent, tarball), recursive = TRUE), add = TRUE)

        local_mocked_bindings(
            os_type = function() "macos",
            download_eplus = function(ver, dir, portable = FALSE) {
                res <- 0L
                attr(res, "file") <- tarball
                res
            },
            install_eplus_portable = function(ver, file, dir) {
                res <- 0L
                attr(res, "path") <- dir
                res
            },
            use_eplus = function(eplus) invisible(list(dir = eplus))
        )

        res <- install_eplus("26.2", dir = parent, portable = TRUE, force = TRUE)
        expected <- normalizePath(file.path(parent, "EnergyPlus-26-2-0"), mustWork = FALSE)
        expect_identical(attr(res, "path"), expected)
    })
})

test_that("macOS Qt installer executable is found inside a mounted app bundle", {
    skip_on_os("windows")

    no_ext <- "EnergyPlus-9.4.0-998c4b761e-Darwin-macOS10.15-x86_64"
    mount_dir <- tempfile()
    exec_dir <- file.path(mount_dir, paste0(no_ext, ".app"), "Contents", "MacOS")
    dir.create(exec_dir, recursive = TRUE)

    exec <- file.path(exec_dir, no_ext)
    file.create(exec)
    Sys.chmod(exec, "755")

    expect_identical(macos_qt_installer_exec(mount_dir, no_ext), normalizePath(exec))
})

test_that("macOS Qt installer executable can be found at mounted volume root", {
    skip_on_os("windows")

    no_ext <- "EnergyPlus-9.4.0-998c4b761e-Darwin-macOS10.15-x86_64"
    mount_dir <- tempfile()
    dir.create(mount_dir)

    exec <- file.path(mount_dir, no_ext)
    file.create(exec)
    Sys.chmod(exec, "755")

    expect_identical(macos_qt_installer_exec(mount_dir, no_ext), normalizePath(exec))
})

test_that("macOS Qt installer uses executable from mounted DMG", {
    skip_on_os("windows")

    no_ext <- "EnergyPlus-9.4.0-998c4b761e-Darwin-macOS10.15-x86_64"
    inst <- file.path(tempdir(), paste0(no_ext, ".dmg"))
    mount_dir <- tempfile()
    qt_exec <- file.path(mount_dir, paste0(no_ext, ".app"), "Contents", "MacOS", no_ext)
    used_exec <- NULL
    unmounted <- FALSE

    local_mocked_bindings(
        macos_mount_dmg = function(exec, no_ext) {
            res <- 0L
            attr(res, "mount_dir") <- mount_dir
            res
        },
        macos_unmount_dmg = function(mount_dir) {
            unmounted <<- TRUE
            0L
        },
        macos_qt_installer_exec = function(mount_dir, no_ext) qt_exec,
        install_eplus_qt = function(ver, exec, dir, local = FALSE) {
            used_exec <<- exec
            0L
        }
    )

    res <- install_eplus_macos("9.4", inst, local = TRUE)

    expect_identical(used_exec, qt_exec)
    expect_true(unmounted)
    expect_identical(attr(res, "path"),
        normalizePath("~/Applications/EnergyPlus-9-4-0", mustWork = FALSE)
    )
})

test_that("uninstall_eplus() delegates to platform uninstallers", {
    with_clean_eplus_cache({
        root <- tempfile()
        fake <- fake_eplus_install(root, ver = "23.1")
        dir.create(file.path(fake, "maintenancetool.app", "Contents", "MacOS"), recursive = TRUE)
        file.create(file.path(fake, "maintenancetool.app", "Contents", "MacOS", "maintenancetool"))
        suppressMessages(use_eplus(fake))

        called <- NULL
        local_mocked_bindings(
            os_type = function() "macos",
            uninstall_eplus_macos = function(ver, dir) {
                called <<- "macos"
                0L
            },
            uninstall_eplus_portable = function(ver, dir) {
                called <<- "portable"
                0L
            }
        )

        expect_equal(ignore_attr = TRUE, uninstall_eplus("23.1"), 0L)
        expect_identical(called, "macos")
    })
})

test_that("macOS Qt installations use the maintenance tool", {
    dir <- tempfile()
    mt <- file.path(dir, "maintenancetool.app", "Contents", "MacOS", "maintenancetool")
    dir.create(dirname(mt), recursive = TRUE)
    file.create(mt)

    called <- NULL
    local_mocked_bindings(
        os_type = function() "macos",
        uninstall_eplus_qt = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        }
    )

    expect_identical(uninstall_eplus_macos("9.4", dir), 0L)
    expect_identical(called, list(ver = "9.4.0", dir = dir))
})

test_that("macOS installs without maintenance tools are removed directly", {
    dir <- fake_eplus_install(tempfile(), ver = "9.4")

    local_mocked_bindings(
        os_type = function() "macos",
        uninstall_eplus_qt = function(ver, dir) {
            abort("Qt uninstaller should not be used.")
        }
    )

    expect_identical(uninstall_eplus_macos("9.4", dir), 0L)
    expect_false(dir.exists(dir))
})

test_that("Windows Qt installations use the maintenance tool", {
    dir <- tempfile()
    dir.create(dir)
    file.create(file.path(dir, "maintenancetool.exe"))

    called <- NULL
    local_mocked_bindings(
        os_type = function() "windows",
        uninstall_eplus_qt = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        },
        uninstall_eplus_portable = function(ver, dir) {
            abort("Portable uninstaller should not be used.")
        }
    )

    expect_identical(uninstall_eplus_win("23.1", dir), 0L)
    expect_identical(called, list(ver = "23.1.0", dir = dir))
})

test_that("Windows installs without uninstallers are removed directly", {
    dir <- tempfile()
    dir.create(dir)

    called <- NULL
    local_mocked_bindings(
        os_type = function() "windows",
        uninstall_eplus_portable = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        }
    )

    expect_identical(uninstall_eplus_win("23.1", dir), 0L)
    expect_identical(called, list(ver = "23.1.0", dir = dir))
})

test_that("Linux installs without uninstall.sh are removed directly", {
    dir <- tempfile()
    dir.create(dir)

    called <- NULL
    local_mocked_bindings(
        uninstall_eplus_portable = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        }
    )

    expect_identical(uninstall_eplus_linux("23.1", dir), 0L)
    expect_identical(called, list(ver = "23.1.0", dir = dir))
})

test_that("Install EnergyPlus v9.0 and below", {
    skip_on_cran()
    skip_if_not_integration()
    skip_if_not(testthat:::on_ci())

    expect_equal(sort(as.character(avail_eplus())), sort(names(.globals$eplus)))

    if (is_avail_eplus("8.8")) {
        expect_error(install_eplus("8.8", local = TRUE))
    } else {
        install_eplus("8.8", local = TRUE)
    }
})

test_that("Install EnergyPlus v9.1 and above", {
    skip_on_cran()
    skip_if_not(testthat:::on_ci())

    expect_equal(sort(as.character(avail_eplus())), sort(names(.globals$eplus)))

    # test if patch on EnergyPlus v9.1 and above works
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        expect_equal(ignore_attr = TRUE,
            res <- install_eplus(LATEST_EPLUS_VER, local = TRUE),
            0L
        )
        installer <- attr(res, "installer")

        # can update EnergyPlus config
        expect_true(is_avail_eplus(LATEST_EPLUS_VER))

        # can uninstall EnergyPlus
        expect_equal(ignore_attr = TRUE, uninstall_eplus(LATEST_EPLUS_VER), 0L)

        # can remove EnergyPlus config
        expect_false(LATEST_EPLUS_VER %in% as.character(avail_eplus()))

        # still need latest EnergyPlus for testing transitions
        install_eplus_from_file(LATEST_EPLUS_VER, installer, TRUE)
        # refresh config database
        expect_s3_class(locate_eplus(), "numeric_version")
    }
})

# Verify platform asset names against the official v26.2 release inventory.
test_that("EnergyPlus v26.2 download URLs match platform assets", {
    download_url <- eplus_download_url
    platform <- new.env(parent = environment(download_url))
    environment(download_url) <- platform
    for (os in c("macos", "linux", "windows")) {
        for (arch in c("x86_64", "arm64")) {
            # Keep platform overrides local to this copy of the URL function.
            platform$os_type <- function() os
            platform$Sys.info <- function() c(machine = arch)
            platform$os_version <- function() "99.0"
            platform$linux_dist <- function() "ubuntu"
            suffix <- switch(
                os,
                macos = paste0(
                    "Darwin-",
                    if (arch == "arm64") "macOS14.0" else "macOS13.3",
                    "-",
                    arch
                ),
                linux = paste0("Linux-Ubuntu24.04-", arch),
                windows = paste0("Windows-", arch)
            )
            for (portable in c(FALSE, TRUE)) {
                ext <- if (portable) {
                    if (os == "windows") "zip" else "tar.gz"
                } else {
                    switch(os, macos = "dmg", linux = "sh", windows = "exe")
                }
                expect_equal(
                    basename(download_url("26.2.0", portable)),
                    paste0("EnergyPlus-26.2.0-4bd7a1f26f-", suffix, ".", ext)
                )
            }
        }
    }
    platform$Sys.info <- function() c(machine = "i386")
    expect_error(
        download_url("26.2.0"),
        "does not provide a Windows i386 non-portable installer"
    )
    expect_equal(
        basename(download_url("26.2.0", TRUE)),
        "EnergyPlus-26.2.0-4bd7a1f26f-Windows-i386.zip"
    )
})

# Enforce the shared i386 guard while retaining releases with portable archives.
test_that("Windows i386 installer availability follows release assets", {
    download_url <- eplus_download_url
    platform <- new.env(parent = environment(download_url))
    environment(download_url) <- platform
    platform$os_type <- function() "windows"
    platform$Sys.info <- function() c(machine = "i386")

    for (ver in c("24.2.0", "25.1.0", "25.2.0", "26.1.0", "26.2.0")) {
        expect_error(
            download_url(ver),
            paste0(
                "EnergyPlus v",
                ver,
                " does not provide a Windows i386 non-portable installer."
            ),
            fixed = TRUE
        )
        if (ver %in% c("24.2.0", "26.1.0")) {
            expect_error(
                download_url(ver, TRUE),
                paste0(
                    "EnergyPlus v",
                    ver,
                    " does not provide a Windows i386 portable installer."
                ),
                fixed = TRUE
            )
        } else {
            expect_match(
                basename(download_url(ver, TRUE)),
                "Windows-i386.zip",
                fixed = TRUE
            )
        }
    }
})
# vim: set fdm=marker:
