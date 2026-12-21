test_that(".onLoad() does not locate EnergyPlus", {
    with_clean_eplus_cache({
        get(".onLoad", envir = asNamespace("eplusr"))("", "eplusr")

        expect_identical(.globals$eplus, list())
        expect_false(.globals$eplus_scanned)
    })
})

test_that("EnergyPlus can be lazily located from eplusr.eplus_dirs", {
    skip_on_cran()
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
    skip_on_cran()
    with_clean_eplus_cache({
        root <- tempfile()
        fake_eplus_install(root)
        options(eplusr.eplus_dirs = root)

        expect_true(numeric_version(LATEST_EPLUS_VER) %in% avail_eplus())
        expect_true(.globals$eplus_scanned)
    })
})

test_that("locate_eplus() accepts extra parent and exact installation dirs", {
    skip_on_cran()
    with_clean_eplus_cache({
        root <- tempfile()
        fake <- fake_eplus_install(root)

        expect_true(
            numeric_version(LATEST_EPLUS_VER) %in% locate_eplus(dirs = root)
        )

        .globals$eplus <- list()
        .globals$eplus_scanned <- FALSE

        expect_true(
            numeric_version(LATEST_EPLUS_VER) %in% locate_eplus(dirs = fake)
        )
    })
})

test_that("locate_eplus() preserves existing custom EnergyPlus paths", {
    skip_on_cran()
    with_clean_eplus_cache({
        custom <- fake_eplus_install(tempfile(), name = "custom-eplus")
        root <- tempfile()
        fake_eplus_install(root)

        suppressMessages(use_eplus(custom))
        locate_eplus(dirs = root)

        expect_identical(
            eplus_config(LATEST_EPLUS_VER)$dir,
            normalizePath(custom)
        )
    })
})

test_that("invalid extra EnergyPlus dirs are ignored quietly", {
    skip_on_cran()
    with_clean_eplus_cache({
        expect_silent(locate_eplus(
            dirs = file.path(tempdir(), "missing-eplus-dir")
        ))
    })
})

test_that("locate_eplus() and use_eplus() honor candidate priority and highest-version tie-breaking", {
    skip_on_cran()
    with_clean_eplus_cache({
        root_explicit <- tempfile("eplus-explicit-")
        root_opt1 <- tempfile("eplus-opt1-")
        root_opt2 <- tempfile("eplus-opt2-")
        on.exit(
            unlink(
                c(root_explicit, root_opt1, root_opt2),
                recursive = TRUE,
                expand = FALSE
            ),
            add = TRUE
        )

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
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-tiers-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        dir_explicit <- fake_eplus_install(
            file.path(base, "explicit"),
            ver = "25.1.0",
            name = "custom-25-1-0"
        )
        root_env1 <- file.path(base, "env1")
        root_env2 <- file.path(base, "env2")
        root_opt <- file.path(base, "opt")
        cache_root <- file.path(base, "cache")
        root_def <- file.path(base, "default")

        env1_251 <- fake_eplus_install(root_env1, ver = "25.1.0")
        env2_251 <- fake_eplus_install(root_env2, ver = "25.1.0")
        opt_251 <- fake_eplus_install(root_opt, ver = "25.1.0")
        cache_251 <- fake_eplus_install(
            file.path(cache_root, "eplus"),
            ver = "25.1.0"
        )
        def_251 <- fake_eplus_install(root_def, ver = "25.1.0")

        local_mocked_bindings(
            eplus_default_path = mock_eplus_default_path(
                root_def,
                local_root = file.path(root_def, "missing")
            )
        )

        # Tier 4: default install path when higher tiers are empty
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(def_251))

        # Tier 3: EPLUSR_CACHE_DIR (<cache_root>/eplus) beats Tier 4
        Sys.setenv(EPLUSR_CACHE_DIR = cache_root)
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(cache_251))

        # Tier 3 default root via tools::R_user_dir() when EPLUSR_CACHE_DIR is unset
        r_user_cache <- file.path(base, "r-user-cache")
        old_r_cache <- Sys.getenv("R_USER_CACHE_DIR", unset = NA_character_)
        on.exit(
            if (is.na(old_r_cache)) {
                Sys.unsetenv("R_USER_CACHE_DIR")
            } else {
                Sys.setenv(R_USER_CACHE_DIR = old_r_cache)
            },
            add = TRUE
        )
        Sys.setenv(R_USER_CACHE_DIR = r_user_cache)
        Sys.unsetenv("EPLUSR_CACHE_DIR")
        r_cache_251 <- fake_eplus_install(
            file.path(tools::R_user_dir("eplusr", "cache"), "eplus"),
            ver = "25.1.0"
        )
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(r_cache_251))
        Sys.setenv(EPLUSR_CACHE_DIR = cache_root)

        # Tier 2b: options(eplusr.eplus_dirs) beats Tier 3
        options(eplusr.eplus_dirs = root_opt)
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(opt_251))

        # Tier 2a: EPLUSR_EPLUS_DIRS (split by .Platform$path.sep) beats Tier 2b
        Sys.setenv(
            EPLUSR_EPLUS_DIRS = paste(
                root_env1,
                root_env2,
                sep = .Platform$path.sep
            )
        )
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(env1_251))
        Sys.setenv(
            EPLUSR_EPLUS_DIRS = paste(
                root_env2,
                root_env1,
                sep = .Platform$path.sep
            )
        )
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(env2_251))

        # Tier 1: explicit use_eplus(path) beats Tier 2a and survives locate_eplus() and env changes
        suppressMessages(use_eplus(dir_explicit))
        expect_identical(
            eplus_config("25.1.0")$dir,
            normalizePath(dir_explicit)
        )
        expect_identical(
            suppressMessages(use_eplus("25.1.0"))$dir,
            normalizePath(dir_explicit)
        )
        locate_eplus(dirs = root_env1)
        expect_identical(
            eplus_config("25.1.0")$dir,
            normalizePath(dir_explicit)
        )
    })
})

test_that("locate_eplus() upgrades non-explicit entries when higher tiers appear and drops removed installs", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-rescan-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        cache_root <- file.path(base, "cache")
        root_def <- file.path(base, "default")
        def_251 <- fake_eplus_install(root_def, ver = "25.1.0")

        local_mocked_bindings(
            eplus_default_path = mock_eplus_default_path(root_def)
        )

        # Start with EPLUSR_CACHE_DIR already pointing at empty cache_root
        Sys.setenv(EPLUSR_CACHE_DIR = cache_root)
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(def_251))

        # Installing into the same cache_root without changing env vars: locate_eplus() upgrades Tier 4 -> Tier 3
        cache_251 <- fake_eplus_install(
            file.path(cache_root, "eplus"),
            ver = "25.1.0"
        )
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
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-strict-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        root_def <- file.path(base, "default")
        def_251 <- fake_eplus_install(root_def, ver = "25.1.0")
        cache_root <- file.path(base, "cache")
        cache_242 <- fake_eplus_install(
            file.path(cache_root, "eplus"),
            ver = "24.2.0"
        )
        explicit_251 <- fake_eplus_install(
            file.path(base, "explicit"),
            ver = "25.1.0",
            name = "custom-25-1-0"
        )

        local_mocked_bindings(
            eplus_default_path = mock_eplus_default_path(root_def)
        )

        # Without strict mode, Tier 4 default path is discovered
        expect_true(is_avail_eplus("25.1.0"))
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(def_251))

        # Truthy EPLUSR_STRICT immediately invalidates cached Tier 4 discovery and skips defaults
        Sys.setenv(EPLUSR_STRICT = "true")
        expect_false(is_avail_eplus("25.1.0"))
        expect_null(avail_eplus())
        expect_null(locate_eplus())
        expect_warning(
            cfg <- eplus_config("25.1.0"),
            class = "eplusr_warning_miss_eplus_config"
        )
        expect_identical(cfg, list())
        expect_error(
            use_eplus("25.1.0"),
            "EPLUSR_STRICT",
            class = "eplusr_error_locate_eplus"
        )

        # Additional truthy spellings enable the same strict behavior
        Sys.setenv(EPLUSR_STRICT = "1")
        expect_false(is_avail_eplus("25.1.0"))
        Sys.setenv(EPLUSR_STRICT = "YES")
        expect_false(is_avail_eplus("25.1.0"))

        # Cache (Tier 3) and explicit path (Tier 1) still work under strict mode
        Sys.setenv(EPLUSR_CACHE_DIR = cache_root)
        expect_true(is_avail_eplus("24.2.0"))
        expect_identical(eplus_config("24.2.0")$dir, normalizePath(cache_242))
        expect_identical(avail_eplus(), numeric_version("24.2.0"))

        suppressMessages(use_eplus(explicit_251))
        expect_identical(
            eplus_config("25.1.0")$dir,
            normalizePath(explicit_251)
        )
        expect_identical(avail_eplus(), numeric_version(c("24.2.0", "25.1.0")))

        # Non-truthy EPLUSR_STRICT restores default discovery
        Sys.setenv(EPLUSR_STRICT = "false")
        rm_global_cache("eplus", "25.1.0")
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(def_251))
    })
})

test_that("EPLUSR_EPLUS_VERSIONS enforces exact version allowlist across discovery functions", {
    skip_on_cran()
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

        # Disallowed versions fail with typed error even when installed, previously registered, or absent from ALL_EPLUS_VER
        expect_false(is_avail_eplus("25.1.0"))
        expect_false(is_avail_eplus("9.0.1"))
        expect_error(
            eplus_config("25.1.0"),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        expect_error(
            use_eplus("25.1.0"),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        expect_error(
            use_eplus(dir_251),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        expect_error(
            eplus_config("9.0.1"),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        expect_error(
            eplus_config("25.1.1"),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        expect_error(
            use_eplus("25.1.1"),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        expect_error(use_eplus("not-a-version"), "valid EnergyPlus version")

        # Malformed allowlist raises a clear typed error
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "24.2")
        expect_error(
            eplus_config("24.2.0"),
            class = "eplusr_error_invalid_eplus_versions"
        )
    })
})

test_that("EPLUSR_* discovery env vars propagate cleanly to callr child processes", {
    skip_on_cran()
    installed_path <- find.package(
        "eplusr",
        lib.loc = .libPaths(),
        quiet = TRUE
    )
    loaded_path <- normalizePath(
        getNamespaceInfo(asNamespace("eplusr"), "path"),
        mustWork = FALSE
    )
    if (
        !length(installed_path) ||
            !identical(
                loaded_path,
                normalizePath(installed_path[[1L]], mustWork = FALSE)
            )
    ) {
        skip("requires installed eplusr package")
    }

    with_clean_eplus_cache({
        base <- tempfile("eplus-callr-env-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        root_env <- file.path(base, "env")
        cache_root <- file.path(base, "cache")
        fake_home <- file.path(base, "home")
        env_242 <- fake_eplus_install(root_env, ver = "24.2.0")
        cache_251 <- fake_eplus_install(
            file.path(cache_root, "eplus"),
            ver = "25.1.0"
        )
        # Create an allowed default-only installation so the worker proves
        # EPLUSR_STRICT excludes Tier 4 independently of EPLUSR_EPLUS_VERSIONS.
        def_parent <- if (is_windows()) {
            fake_home
        } else if (is_macos()) {
            file.path(fake_home, "Applications")
        } else {
            file.path(fake_home, ".local")
        }
        def_name <- if (is_windows()) {
            "EnergyPlusV23-2-0"
        } else {
            "EnergyPlus-23-2-0"
        }
        def_232 <- fake_eplus_install(
            def_parent,
            ver = "23.2.0",
            name = def_name
        )

        Sys.setenv(
            EPLUSR_EPLUS_DIRS = root_env,
            EPLUSR_CACHE_DIR = cache_root,
            EPLUSR_STRICT = "true",
            EPLUSR_EPLUS_VERSIONS = "23.2.0,24.2.0,25.1.0"
        )

        home_env <- if (is_windows()) {
            c(LOCALAPPDATA = fake_home)
        } else {
            c(HOME = fake_home)
        }
        res <- withr::with_envvar(
            home_env,
            callr::r(
                function() {
                    err_cls <- tryCatch(
                        {
                            eplusr::eplus_config("26.2.0")
                            character()
                        },
                        error = function(e) class(e)
                    )
                    strict_avail <- as.character(eplusr::avail_eplus())
                    strict_232 <- eplusr::is_avail_eplus("23.2.0")
                    dir_242 <- eplusr::eplus_config("24.2.0")$dir
                    dir_251 <- eplusr::eplus_config("25.1.0")$dir
                    avail_262 <- eplusr::is_avail_eplus("26.2.0")

                    Sys.setenv(EPLUSR_STRICT = "false")
                    non_strict_dir_232 <- eplusr::eplus_config("23.2.0")$dir

                    list(
                        avail = strict_avail,
                        strict_232 = strict_232,
                        non_strict_dir_232 = non_strict_dir_232,
                        dir_242 = dir_242,
                        dir_251 = dir_251,
                        avail_262 = avail_262,
                        err_cls = err_cls
                    )
                }
            )
        )

        expect_identical(res$avail, c("24.2.0", "25.1.0"))
        expect_false(res$strict_232)
        expect_identical(res$non_strict_dir_232, normalizePath(def_232))
        expect_identical(res$dir_242, normalizePath(env_242))
        expect_identical(res$dir_251, normalizePath(cache_251))
        expect_false(res$avail_262)
        expect_true("eplusr_error_eplus_version_not_allowed" %in% res$err_cls)
    })
})

test_that("install_eplus() and download_eplus() validate allowlist and guard existing target directories before downloading", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-install-guard-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        root <- file.path(base, "portable-root")
        existing <- fake_eplus_install(root, ver = "25.1.0")
        marker <- file.path(existing, "marker.txt")
        writeLines("original marker", marker)

        root_def <- file.path(base, "default")
        def_242 <- fake_eplus_install(root_def, ver = "24.2.0")

        # Direct download_eplus() enforces EPLUSR_EPLUS_VERSIONS before evaluating dir or URL,
        # and resolves partial versions to the allowed patch.
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "25.1.0")
        expect_error(
            download_eplus("24.2.0", stop("destination reached")),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "9.0.1")
        dl_url <- NULL
        with_mocked_bindings(
            {
                download_eplus("9.0", base)
                expect_match(dl_url, "EnergyPlus-9\\.0\\.1-")
            },
            download_file = function(url, dest) {
                dl_url <<- url
                0L
            }
        )

        downloaded <- FALSE
        local_mocked_bindings(
            os_type = function() "macos",
            eplus_default_path = mock_eplus_default_path(root_def),
            download_eplus = function(ver, dir, portable = FALSE) {
                downloaded <<- TRUE
                abort("download_eplus should not be called")
            }
        )

        # Disallowed version fails before downloading or overwriting existing target
        Sys.setenv(EPLUSR_EPLUS_DIRS = root, EPLUSR_EPLUS_VERSIONS = "24.2.0")
        expect_error(
            install_eplus("25.1.0", dir = root, portable = TRUE, force = FALSE),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        expect_false(downloaded)
        expect_identical(readLines(marker), "original marker")

        # Strict mode hides default install from is_avail_eplus(), but force = FALSE still protects target dir
        Sys.unsetenv(c("EPLUSR_EPLUS_DIRS", "EPLUSR_EPLUS_VERSIONS"))
        Sys.setenv(EPLUSR_STRICT = "true")
        expect_false(is_avail_eplus("24.2.0"))
        expect_error(
            install_eplus("24.2.0", force = FALSE),
            "already installed"
        )
        expect_error(
            install_eplus("25.1.0", dir = root, portable = TRUE, force = FALSE),
            "already installed"
        )
        # Non-logical flags are rejected before destination guard and installer can diverge
        expect_error(
            install_eplus("25.1.0", dir = root, portable = 1L, force = FALSE),
            "logical flag"
        )
        expect_false(downloaded)
        expect_identical(readLines(marker), "original marker")
        expect_true(dir.exists(def_242))

        # Partial version under EPLUSR_EPLUS_VERSIONS selects the allowed patch consistently
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "9.0.1")
        dl_ver <- NULL
        inst_target <- NULL
        tarball <- file.path(base, "eplus.tar.gz")
        file.create(tarball)
        local_mocked_bindings(
            os_type = function() "linux",
            download_eplus = function(ver, dir, portable = FALSE) {
                dl_ver <<- as.character(ver)
                structure(0L, file = tarball)
            },
            install_eplus_portable = function(ver, file, dir) {
                inst_target <<- dir
                structure(0L, path = dir)
            },
            use_eplus = function(eplus) invisible(list(dir = eplus))
        )
        res_90 <- install_eplus(
            "9.0",
            dir = root,
            portable = TRUE,
            force = TRUE,
            dir_bin = base
        )
        expect_identical(dl_ver, "9.0.1")
        root_norm <- normalizePath(root, mustWork = TRUE)
        expect_identical(
            attr(res_90, "path"),
            file.path(root_norm, "EnergyPlus-9-0-1")
        )

        # S1: symlinked destination dir is passed directly to the installer without re-appending versioned folder
        if (!is_windows()) {
            Sys.unsetenv("EPLUSR_EPLUS_VERSIONS")
            store <- file.path(base, "store")
            custom_dest <- fake_eplus_install(
                store,
                ver = "25.1.0",
                name = "custom"
            )
            sym_root <- file.path(base, "sym-root")
            dir.create(sym_root, recursive = TRUE)
            expect_true(file.symlink(
                custom_dest,
                file.path(sym_root, "EnergyPlus-25-1-0")
            ))
            expect_error(
                install_eplus(
                    "25.1.0",
                    dir = sym_root,
                    portable = TRUE,
                    force = FALSE,
                    dir_bin = base
                ),
                "already installed"
            )
            res_sym <- install_eplus(
                "25.1.0",
                dir = sym_root,
                portable = TRUE,
                force = TRUE,
                dir_bin = base
            )
            expect_identical(
                inst_target,
                normalizePath(custom_dest, mustWork = TRUE)
            )
            expect_identical(
                attr(res_sym, "path"),
                normalizePath(custom_dest, mustWork = TRUE)
            )
            expect_false(dir.exists(file.path(store, "EnergyPlus-25-1-0")))
        }
    })
})

test_that("locate_eplus() and uninstall_eplus() evict stale or in-place upgraded installations", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-stale-ver-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        dir_auto <- fake_eplus_install(base, ver = "24.2.0", name = "current")
        cache_root <- file.path(base, "cache")
        dir_cache <- fake_eplus_install(
            file.path(cache_root, "eplus"),
            ver = "24.2.0"
        )
        dir_explicit <- fake_eplus_install(
            base,
            ver = "23.1.0",
            name = "explicit-23-1"
        )
        dir_deleted <- fake_eplus_install(
            base,
            ver = "22.2.0",
            name = "explicit-22-2"
        )

        Sys.setenv(
            EPLUSR_EPLUS_DIRS = dir_auto,
            EPLUSR_CACHE_DIR = cache_root,
            EPLUSR_STRICT = "true",
            EPLUSR_EPLUS_VERSIONS = "22.2.0,23.1.0,24.2.0"
        )
        suppressMessages(use_eplus(dir_explicit))
        suppressMessages(use_eplus(dir_deleted))
        expect_identical(
            avail_eplus(),
            numeric_version(c("22.2.0", "23.1.0", "24.2.0"))
        )
        expect_identical(eplus_config("24.2.0")$dir, normalizePath(dir_auto))

        # Replace dir_auto in-place with 25.1.0; uninstall_eplus() must refuse to
        # act on the stale 24.2.0 entry and evict it so avail_eplus() immediately
        # rediscovers the fallback Tier 3 cache installation.
        writeLines("!IDD_Version 25.1.0", file.path(dir_auto, "Energy+.idd"))
        uninstalled <- FALSE
        local_mocked_bindings(
            os_type = function() "macos",
            uninstall_eplus_macos = function(ver, dir) {
                uninstalled <<- TRUE
                0L
            }
        )
        expect_error(
            uninstall_eplus("24.2.0"),
            class = "eplusr_error_eplus_ver_mismatch"
        )
        expect_false(uninstalled)
        expect_identical(
            avail_eplus(),
            numeric_version(c("22.2.0", "23.1.0", "24.2.0"))
        )
        expect_identical(eplus_config("24.2.0")$dir, normalizePath(dir_cache))

        # Replace remaining dir_cache in-place and remove dir_deleted; locate_eplus()
        # evicts both stale entries while preserving the valid explicit entry.
        writeLines("!IDD_Version 25.1.0", file.path(dir_cache, "Energy+.idd"))
        unlink(dir_deleted, recursive = TRUE)
        expect_identical(locate_eplus(), numeric_version("23.1.0"))
        expect_false(is_avail_eplus("24.2.0"))
        expect_false(is_avail_eplus("22.2.0"))
        expect_identical(
            eplus_config("23.1.0")$dir,
            normalizePath(dir_explicit)
        )

        # P3: partial version uninstall_eplus("9.0") selects allowed 9.0.1 under EPLUSR_EPLUS_VERSIONS
        dir_901 <- fake_eplus_install(base, ver = "9.0.1")
        Sys.setenv(EPLUSR_EPLUS_DIRS = base, EPLUSR_EPLUS_VERSIONS = "9.0.1")
        uninstalled_ver <- NULL
        local_mocked_bindings(
            os_type = function() "macos",
            uninstall_eplus_macos = function(ver, dir) {
                uninstalled_ver <<- as.character(ver)
                0L
            }
        )
        expect_equal(ignore_attr = TRUE, uninstall_eplus("9.0"), 0L)
        expect_identical(uninstalled_ver, "9.0.1")
    })
})

test_that("relative discovery paths invalidate when working directory changes", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-rel-dirs-")
        proj_a <- file.path(base, "proj-a")
        proj_b <- file.path(base, "proj-b")
        dir_a <- fake_eplus_install(
            file.path(proj_a, "engines"),
            ver = "24.2.0"
        )
        dir_b <- fake_eplus_install(
            file.path(proj_b, "engines"),
            ver = "24.2.0"
        )
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        Sys.setenv(EPLUSR_EPLUS_DIRS = "engines", EPLUSR_STRICT = "true")

        withr::with_dir(proj_a, {
            expect_identical(eplus_config("24.2")$dir, normalizePath(dir_a))
        })
        withr::with_dir(proj_b, {
            expect_identical(eplus_config("24.2")$dir, normalizePath(dir_b))
        })
    })
})

test_that("eplus_config() and use_eplus() resolve highest available patch consistently for partial versions", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-partial-patch-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        root_env <- file.path(base, "env")
        root_opt <- file.path(base, "opt")
        dir.create(root_env, recursive = TRUE)
        opt_900 <- fake_eplus_install(root_opt, ver = "9.0.0")
        Sys.setenv(EPLUSR_EPLUS_DIRS = root_env, EPLUSR_STRICT = "true")
        options(eplusr.eplus_dirs = root_opt)

        # Full scan caches option 9.0.0; adding a higher-priority env 9.0.0 under an
        # unchanged root must agree between eplus_config() and use_eplus().
        expect_identical(avail_eplus(), numeric_version("9.0.0"))
        env_900 <- fake_eplus_install(root_env, ver = "9.0.0")
        expect_identical(eplus_config("9.0.0")$dir, normalizePath(env_900))
        expect_identical(
            suppressMessages(use_eplus("9.0.0"))$dir,
            normalizePath(env_900)
        )

        # Adding higher patch 9.0.1 is picked up by both eplus_config("9.0") and use_eplus("9.0")
        dir_901 <- fake_eplus_install(root_env, ver = "9.0.1")
        expect_identical(eplus_config("9.0")$dir, normalizePath(dir_901))
        expect_identical(
            suppressMessages(use_eplus("9.0"))$dir,
            normalizePath(dir_901)
        )

        # Removing cached 9.0.1's root Energy+.idd causes both to fall back to valid 9.0.0
        expect_identical(unlink(file.path(dir_901, "Energy+.idd")), 0L)
        expect_identical(eplus_config("9.0")$dir, normalizePath(env_900))
        expect_identical(
            suppressMessages(use_eplus("9.0"))$dir,
            normalizePath(env_900)
        )
    })
})

test_that("locate_eplus() drops unreachable automatic symlink registrations under strict mode while preserving explicit ones", {
    skip_on_cran()
    skip_on_os("windows")
    with_clean_eplus_cache({
        base <- tempfile("eplus-symlink-strict-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        env_root <- file.path(base, "env")
        dir.create(env_root, recursive = TRUE)
        target_251 <- fake_eplus_install(
            file.path(base, "external"),
            ver = "25.1.0"
        )
        link_251 <- file.path(env_root, "EnergyPlus-25-1-0")
        expect_true(file.symlink(target_251, link_251))
        dir_explicit <- fake_eplus_install(
            file.path(base, "explicit"),
            ver = "24.2.0",
            name = "custom-24-2"
        )

        Sys.setenv(EPLUSR_EPLUS_DIRS = env_root, EPLUSR_STRICT = "true")
        suppressMessages(use_eplus(dir_explicit))
        expect_identical(locate_eplus(), numeric_version(c("24.2.0", "25.1.0")))
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(target_251))

        # Removing the symlink leaves target_251 intact on disk, but it is no
        # longer reachable through EPLUSR_EPLUS_DIRS under strict mode.
        expect_identical(unlink(link_251), 0L)
        expect_identical(locate_eplus(), numeric_version("24.2.0"))
        expect_warning(
            cfg_251 <- eplus_config("25.1.0"),
            class = "eplusr_warning_miss_eplus_config"
        )
        expect_identical(cfg_251, list())
        expect_error(use_eplus("25.1.0"), class = "eplusr_error_locate_eplus")
        expect_identical(
            eplus_config("24.2.0")$dir,
            normalizePath(dir_explicit)
        )
    })
})

test_that("in-place upgraded cached installs are evicted across discovery and IDD lookups", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-inplace-allowlist-")
        old_idd_242 <- .globals$idd[["24.2.0"]]
        old_idd_900 <- .globals$idd[["9.0.0"]]
        old_idd_901 <- .globals$idd[["9.0.1"]]
        on.exit(
            {
                .globals$idd[["24.2.0"]] <- old_idd_242
                .globals$idd[["9.0.0"]] <- old_idd_900
                .globals$idd[["9.0.1"]] <- old_idd_901
                unlink(base, recursive = TRUE, expand = FALSE)
            },
            add = TRUE
        )

        dir_env <- fake_eplus_install(file.path(base, "env"), ver = "24.2.0")
        writeLines(idftext("idd", "24.2.0"), file.path(dir_env, "Energy+.idd"))
        dir.create(
            file.path(dir_env, "PreProcess", "IDFVersionUpdater"),
            recursive = TRUE
        )
        writeLines(
            idftext("idd", "9.0.0"),
            file.path(
                dir_env,
                "PreProcess",
                "IDFVersionUpdater",
                "V9-0-0-Energy+.idd"
            )
        )
        cache_root <- file.path(base, "cache")
        dir_cache <- fake_eplus_install(
            file.path(cache_root, "eplus"),
            ver = "24.2.0"
        )
        writeLines(
            idftext("idd", "24.2.0"),
            file.path(dir_cache, "Energy+.idd")
        )
        dir.create(
            file.path(dir_cache, "PreProcess", "IDFVersionUpdater"),
            recursive = TRUE
        )
        writeLines(
            idftext("idd", "9.0.0"),
            file.path(
                dir_cache,
                "PreProcess",
                "IDFVersionUpdater",
                "V9-0-0-Energy+.idd"
            )
        )
        rm_global_cache("idd", c("24.2.0", "9.0.0", "9.0.1"))

        Sys.setenv(
            EPLUSR_EPLUS_DIRS = file.path(base, "env"),
            EPLUSR_CACHE_DIR = cache_root,
            EPLUSR_STRICT = "true",
            EPLUSR_EPLUS_VERSIONS = "24.2.0"
        )
        expect_identical(avail_eplus(), numeric_version("24.2.0"))
        expect_identical(eplus_config("24.2.0")$dir, normalizePath(dir_env))

        # Replace dir_env in-place with disallowed 25.1.0; eplus_config() evicts it and falls back to cache
        writeLines(idftext("idd", "25.1.0"), file.path(dir_env, "Energy+.idd"))
        expect_identical(eplus_config("24.2.0")$dir, normalizePath(dir_cache))
        expect_identical(avail_eplus(), numeric_version("24.2.0"))

        # Replace the remaining cache install in-place while eplus_scanned is TRUE:
        # use_idd("9.0") must not fall back to the disallowed directory's updater IDD
        writeLines(
            idftext("idd", "25.1.0"),
            file.path(dir_cache, "Energy+.idd")
        )
        expect_error(
            with_silent(use_idd("9.0")),
            class = "eplusr_error_locate_idd"
        )
        expect_false(is_avail_eplus("24.2.0"))
        expect_error(
            with_silent(use_idd("24.2.0")),
            class = "eplusr_error_locate_idd"
        )
    })
})

test_that("locate_eplus(dirs = ...) selection persists across version lookups until rescan or config change", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-dirs-persist-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        root_dirs <- file.path(base, "dirs")
        root_env <- file.path(base, "env")
        dir_242 <- fake_eplus_install(root_dirs, ver = "24.2.0")
        env_242 <- fake_eplus_install(root_env, ver = "24.2.0")

        # Strict mode with installation only under locate_eplus(dirs = ...)
        Sys.setenv(EPLUSR_STRICT = "true")
        expect_identical(
            locate_eplus(dirs = root_dirs),
            numeric_version("24.2.0")
        )
        expect_identical(
            suppressMessages(use_eplus("24.2"))$dir,
            normalizePath(dir_242)
        )
        expect_identical(
            path_eplus("24.2", "Energy+.idd"),
            normalizePath(file.path(dir_242, "Energy+.idd"))
        )

        # Explicit rescan without dirs clears prior "dirs" selection
        expect_null(locate_eplus())
        expect_false(is_avail_eplus("24.2"))

        # With a competing lower-priority env dir, "dirs" selection wins until rescan or env change
        Sys.setenv(EPLUSR_EPLUS_DIRS = root_env)
        expect_identical(
            locate_eplus(dirs = root_dirs),
            numeric_version("24.2.0")
        )
        expect_identical(
            suppressMessages(use_eplus("24.2"))$dir,
            normalizePath(dir_242)
        )
        expect_identical(
            path_eplus("24.2", "Energy+.idd"),
            normalizePath(file.path(dir_242, "Energy+.idd"))
        )

        # Rescan without dirs falls back to Tier 2a env dir
        locate_eplus()
        expect_identical(eplus_config("24.2")$dir, normalizePath(env_242))
    })
})

test_that("install_eplus() appends versioned subdir for macOS portable custom dir", {
    skip_on_cran()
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

        res <- install_eplus(
            "26.2",
            dir = parent,
            portable = TRUE,
            force = TRUE
        )
        expected <- normalizePath(
            file.path(parent, "EnergyPlus-26-2-0"),
            mustWork = FALSE
        )
        expect_identical(attr(res, "path"), expected)
    })
})

test_that("install_eplus() preserves positional dir_bin and installs validated portable archives into cache", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-install-cache-")
        dir.create(base, recursive = TRUE)
        on.exit(unlink(base, recursive = TRUE, expand = FALSE), add = TRUE)

        # S1: positional 6th argument still forwards to Linux dir_bin (cache is after `...`)
        seen_dir_bin <- NULL
        bin_dir <- file.path(base, "custom-bin")
        tar_dummy <- file.path(base, "dummy.tar.gz")
        file.create(tar_dummy)
        with_mocked_bindings(
            suppressMessages(install_eplus(
                "25.1.0",
                TRUE,
                NULL,
                FALSE,
                FALSE,
                bin_dir
            )),
            os_type = function() "linux",
            download_eplus = function(ver, dir, portable = FALSE) {
                structure(0L, file = tar_dummy)
            },
            install_eplus_linux = function(
                ver,
                exec,
                local = FALSE,
                dir = NULL,
                dir_bin = NULL,
                portable = FALSE,
                target_dir = NULL
            ) {
                seen_dir_bin <<- dir_bin
                structure(0L, path = target_dir)
            },
            use_eplus = function(eplus) invisible(list(dir = eplus))
        )
        expect_identical(seen_dir_bin, bin_dir)

        # Cache argument guards and allowlist enforcement before downloading
        expect_error(install_eplus("25.1.0", cache = 1L), "logical flag")
        expect_error(
            install_eplus("25.1.0", dir = base, cache = TRUE),
            class = "eplusr_error_invalid_install_eplus"
        )
        expect_error(install_eplus("8.7.0", cache = TRUE), "v8.8 and above")
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "24.2.0")
        expect_error(
            install_eplus("25.1.0", cache = TRUE),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        Sys.unsetenv("EPLUSR_EPLUS_VERSIONS")

        # Build real portable tar.gz archives (valid 25.1.0, mismatched 24.2.0, valid 9.0.1, corrupt)
        make_tar <- function(ver, archive_name) {
            src_parent <- file.path(base, paste0("src-", archive_name))
            ep <- fake_eplus_install(src_parent, ver = ver)
            tar_path <- file.path(base, paste0(archive_name, ".tar.gz"))
            withr::with_dir(
                src_parent,
                utils::tar(tar_path, files = basename(ep), compression = "gzip")
            )
            tar_path
        }
        tar_251 <- make_tar("25.1.0", "ep251")
        tar_242 <- make_tar("24.2.0", "ep242")
        tar_901 <- make_tar("9.0.1", "ep901")
        # Incomplete archive (missing Energy+.idd and executable)
        inc_parent <- file.path(base, "src-incomplete")
        dir.create(file.path(inc_parent, "EnergyPlus-25-1-0"), recursive = TRUE)
        writeLines(
            "incomplete",
            file.path(inc_parent, "EnergyPlus-25-1-0", "README.txt")
        )
        tar_inc <- file.path(base, "incomplete.tar.gz")
        withr::with_dir(
            inc_parent,
            utils::tar(
                tar_inc,
                files = "EnergyPlus-25-1-0",
                compression = "gzip"
            )
        )
        tar_bad <- file.path(base, "corrupt.tar.gz")
        writeLines("not a valid archive", tar_bad)

        # Tier 2 install elsewhere must NOT block cache = TRUE or be clobbered
        other_root <- file.path(base, "other")
        other_251 <- fake_eplus_install(other_root, ver = "25.1.0")
        options(eplusr.eplus_dirs = other_root)
        expect_true(is_avail_eplus("25.1.0"))

        seen_portable <- FALSE
        active_tar <- tar_251
        local_mocked_bindings(
            download_eplus = function(ver, dir, portable = FALSE) {
                seen_portable <<- portable
                structure(0L, file = active_tar)
            }
        )

        # Real portable extraction into cache
        res <- suppressMessages(install_eplus("25.1.0", cache = TRUE))
        cached_251 <- normalizePath(
            file.path(eplus_cache("dir"), "EnergyPlus-25-1-0"),
            mustWork = TRUE
        )
        expect_true(seen_portable)
        expect_identical(as.integer(res), 0L)
        expect_identical(attr(res, "path"), cached_251)
        expect_true(is_eplus_path(cached_251))
        expect_identical(
            eplus_config("25.1.0")$dir,
            normalizePath(other_251, mustWork = TRUE)
        )

        # Clearing Tier 2 falls through to cached Tier 3
        options(eplusr.eplus_dirs = NULL)
        expect_identical(eplus_config("25.1.0")$dir, cached_251)

        # Re-caching without force = TRUE fails; failed reinstalls under force = TRUE preserve prior install
        keep_marker <- file.path(cached_251, "keep.txt")
        writeLines("existing", keep_marker)
        expect_error(install_eplus("25.1.0", cache = TRUE), "already cached")

        # P10 & P11: mismatched or incomplete archive rejected without destroying existing 25.1.0
        active_tar <- tar_242
        expect_error(
            suppressMessages(install_eplus(
                "25.1.0",
                cache = TRUE,
                force = TRUE
            )),
            class = "eplusr_error_eplus_ver_mismatch"
        )
        expect_identical(readLines(keep_marker), "existing")
        active_tar <- tar_inc
        expect_error(
            suppressMessages(install_eplus(
                "25.1.0",
                cache = TRUE,
                force = TRUE
            )),
            class = "eplusr_error_invalid_install_eplus"
        )
        expect_identical(readLines(keep_marker), "existing")

        # Non-directory file or non-empty non-EnergyPlus dir at target rejected under force = FALSE
        eplus_cache("clean", "25.1.0")
        target_251 <- normalizePath(
            file.path(eplus_cache("dir"), "EnergyPlus-25-1-0"),
            mustWork = FALSE
        )
        writeLines("file", target_251)
        expect_error(
            install_eplus("25.1.0", cache = TRUE, force = FALSE),
            class = "eplusr_error_invalid_install_eplus"
        )
        unlink(target_251, expand = FALSE)
        dir.create(target_251)
        writeLines("junk", file.path(target_251, "junk.txt"))
        expect_error(
            install_eplus("25.1.0", cache = TRUE, force = FALSE),
            "not empty"
        )
        if (!is_windows()) {
            on.exit(
                if (dir.exists(target_251)) Sys.chmod(target_251, "0755"),
                add = TRUE
            )
            Sys.chmod(target_251, "0111")
            if (!identical(unname(file.access(target_251, 4L)), 0L)) {
                expect_error(
                    install_eplus("25.1.0", cache = TRUE, force = FALSE),
                    class = "eplusr_error_invalid_install_eplus"
                )
            }
            Sys.chmod(target_251, "0755")
        }
        unlink(target_251, recursive = TRUE, expand = FALSE)
        active_tar <- tar_251
        suppressMessages(install_eplus("25.1.0", cache = TRUE))
        writeLines("existing", keep_marker)

        # P11: corrupt archive under force = TRUE preserves existing 25.1.0
        active_tar <- tar_bad
        expect_error(
            suppressWarnings(suppressMessages(install_eplus(
                "25.1.0",
                cache = TRUE,
                force = TRUE
            )))
        )
        expect_identical(readLines(keep_marker), "existing")

        # Damaged zip with a corrupt trailing entry aborts on unzip warning and preserves existing install
        zip_cmd <- Sys.getenv("R_ZIPCMD", "zip")
        if (nzchar(Sys.which(zip_cmd))) {
            zip_src <- file.path(base, "src-bad-zip")
            ep_zip <- fake_eplus_install(zip_src, ver = "25.1.0")
            writeLines(
                rep("EnergyPlus payload line", 200L),
                file.path(ep_zip, "z_payload.txt")
            )
            zip_bad <- file.path(base, "damaged.zip")
            zip_entries <- file.path(
                basename(ep_zip),
                c("Energy+.idd", eplus_exe_name(ep_zip), "z_payload.txt")
            )
            withr::with_dir(
                zip_src,
                utils::zip(zip_bad, files = zip_entries, flags = "-qX")
            )
            zb <- readBin(zip_bad, "raw", file.info(zip_bad)$size)
            zi <- as.integer(zb)
            zpos <- regexpr(
                "z_payload.txt",
                rawToChar(as.raw(ifelse(zi >= 32L & zi <= 126L, zi, 46L))),
                fixed = TRUE
            )[[1L]]
            zb[zpos + 16L] <- as.raw(bitwXor(as.integer(zb[zpos + 16L]), 0xffL))
            writeBin(zb, zip_bad)
            active_tar <- zip_bad
            expect_error(
                suppressMessages(install_eplus(
                    "25.1.0",
                    cache = TRUE,
                    force = TRUE
                )),
                "Failed to extract",
                class = "eplusr_error_invalid_install_eplus"
            )
            expect_identical(readLines(keep_marker), "existing")
        }

        # Valid force = TRUE replaces cleanly
        active_tar <- tar_251
        expect_identical(
            as.integer(suppressMessages(install_eplus(
                "25.1.0",
                cache = TRUE,
                force = TRUE
            ))),
            0L
        )
        expect_false(file.exists(keep_marker))

        # P6: symlink at target version dir pointing to empty external dir is caught under force = FALSE
        # and unlinked without touching external target under force = TRUE
        if (!is_windows()) {
            eplus_cache("clean", "25.1.0")
            ext_empty <- file.path(base, "ext-empty")
            dir.create(ext_empty)
            sym_target <- normalizePath(
                file.path(eplus_cache("dir"), "EnergyPlus-25-1-0"),
                mustWork = FALSE
            )
            expect_true(file.symlink(ext_empty, sym_target))

            expect_error(
                install_eplus("25.1.0", cache = TRUE, force = FALSE),
                "symbolic link"
            )
            expect_identical(
                list.files(ext_empty, all.files = TRUE, no.. = TRUE),
                character()
            )

            res_sym <- suppressMessages(install_eplus(
                "25.1.0",
                cache = TRUE,
                force = TRUE
            ))
            expect_identical(as.integer(res_sym), 0L)
            expect_identical(Sys.readlink(sym_target), "")
            expect_true(is_eplus_path(sym_target))
            expect_identical(
                list.files(ext_empty, all.files = TRUE, no.. = TRUE),
                character()
            )
        }

        # Partial version resolves to the allowed patch under EPLUSR_EPLUS_VERSIONS
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "9.0.1")
        active_tar <- tar_901
        res_90 <- suppressMessages(install_eplus("9.0", cache = TRUE))
        expect_identical(
            attr(res_90, "path"),
            normalizePath(
                file.path(eplus_cache("dir"), "EnergyPlus-9-0-1"),
                mustWork = TRUE
            )
        )
    })
})

test_that("macOS Qt installer locates executable in mounted DMG", {
    skip_on_cran()
    skip_on_os("windows")

    no_ext <- "EnergyPlus-9.4.0-998c4b761e-Darwin-macOS10.15-x86_64"

    # Inside mounted .app bundle
    mount_app <- tempfile()
    exec_dir <- file.path(
        mount_app,
        paste0(no_ext, ".app"),
        "Contents",
        "MacOS"
    )
    dir.create(exec_dir, recursive = TRUE)
    exec_app <- file.path(exec_dir, no_ext)
    file.create(exec_app)
    Sys.chmod(exec_app, "755")
    expect_identical(
        macos_qt_installer_exec(mount_app, no_ext),
        normalizePath(exec_app)
    )

    # At mounted volume root
    mount_root <- tempfile()
    dir.create(mount_root)
    exec_root <- file.path(mount_root, no_ext)
    file.create(exec_root)
    Sys.chmod(exec_root, "755")
    expect_identical(
        macos_qt_installer_exec(mount_root, no_ext),
        normalizePath(exec_root)
    )

    # Mounted DMG installation path
    inst <- file.path(tempdir(), paste0(no_ext, ".dmg"))
    used_exec <- NULL
    unmounted <- FALSE
    local_mocked_bindings(
        macos_mount_dmg = function(exec, no_ext) {
            res <- 0L
            attr(res, "mount_dir") <- mount_app
            res
        },
        macos_unmount_dmg = function(mount_dir) {
            unmounted <<- TRUE
            0L
        },
        macos_qt_installer_exec = function(mount_dir, no_ext) exec_app,
        install_eplus_qt = function(ver, exec, dir, local = FALSE) {
            used_exec <<- exec
            0L
        }
    )
    res <- install_eplus_macos("9.4", inst, local = TRUE)
    expect_identical(used_exec, exec_app)
    expect_true(unmounted)
    expect_identical(
        attr(res, "path"),
        normalizePath("~/Applications/EnergyPlus-9-4-0", mustWork = FALSE)
    )
})

test_that("uninstall_eplus() dispatches platform and portable uninstallers", {
    skip_on_cran()

    # Public delegation to platform uninstaller
    with_clean_eplus_cache({
        root <- tempfile()
        fake <- fake_eplus_install(root, ver = "23.1")
        dir.create(
            file.path(fake, "maintenancetool.app", "Contents", "MacOS"),
            recursive = TRUE
        )
        file.create(file.path(
            fake,
            "maintenancetool.app",
            "Contents",
            "MacOS",
            "maintenancetool"
        ))
        suppressMessages(use_eplus(fake))
        called <- NULL
        with_mocked_bindings(
            {
                expect_equal(ignore_attr = TRUE, uninstall_eplus("23.1"), 0L)
                expect_identical(called, "macos")
            },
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
    })

    # macOS with and without maintenance tool
    mac_qt <- tempfile()
    mt <- file.path(
        mac_qt,
        "maintenancetool.app",
        "Contents",
        "MacOS",
        "maintenancetool"
    )
    dir.create(dirname(mt), recursive = TRUE)
    file.create(mt)
    called <- NULL
    with_mocked_bindings(
        {
            expect_identical(uninstall_eplus_macos("9.4", mac_qt), 0L)
            expect_identical(called, list(ver = "9.4.0", dir = mac_qt))
        },
        os_type = function() "macos",
        uninstall_eplus_qt = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        }
    )

    mac_plain <- fake_eplus_install(tempfile(), ver = "9.4")
    with_mocked_bindings(
        {
            expect_identical(uninstall_eplus_macos("9.4", mac_plain), 0L)
            expect_false(dir.exists(mac_plain))
        },
        os_type = function() "macos",
        uninstall_eplus_qt = function(ver, dir) {
            abort("Qt uninstaller should not be used.")
        }
    )

    # Windows with and without maintenance tool
    win_qt <- tempfile()
    dir.create(win_qt)
    file.create(file.path(win_qt, "maintenancetool.exe"))
    called <- NULL
    with_mocked_bindings(
        {
            expect_identical(uninstall_eplus_win("23.1", win_qt), 0L)
            expect_identical(called, list(ver = "23.1.0", dir = win_qt))
        },
        os_type = function() "windows",
        uninstall_eplus_qt = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        },
        uninstall_eplus_portable = function(ver, dir) {
            abort("Portable uninstaller should not be used.")
        }
    )

    win_plain <- tempfile()
    dir.create(win_plain)
    called <- NULL
    with_mocked_bindings(
        {
            expect_identical(uninstall_eplus_win("23.1", win_plain), 0L)
            expect_identical(called, list(ver = "23.1.0", dir = win_plain))
        },
        os_type = function() "windows",
        uninstall_eplus_portable = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        }
    )

    # Linux without uninstall.sh
    lin_plain <- tempfile()
    dir.create(lin_plain)
    called <- NULL
    with_mocked_bindings(
        {
            expect_identical(uninstall_eplus_linux("23.1", lin_plain), 0L)
            expect_identical(called, list(ver = "23.1.0", dir = lin_plain))
        },
        uninstall_eplus_portable = function(ver, dir) {
            called <<- list(ver = as.character(ver), dir = dir)
            0L
        }
    )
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
        expect_equal(
            ignore_attr = TRUE,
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
