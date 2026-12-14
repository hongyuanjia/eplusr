test_that("install_eplus(cache = TRUE) installs uniform portable archive into cache and enforces guards", {
    with_clean_eplus_cache({
        base <- tempfile("eplus-install-cache-")
        dir.create(base, recursive = TRUE)
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        # Incompatible or invalid arguments
        expect_error(install_eplus("25.1.0", cache = 1L), "logical flag")
        expect_error(
            install_eplus("25.1.0", dir = base, cache = TRUE),
            class = "eplusr_error_invalid_install_eplus"
        )
        expect_error(
            install_eplus("8.7.0", cache = TRUE),
            "v8.8 and above"
        )

        # EPLUSR_EPLUS_VERSIONS allowlist is enforced before downloading
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "24.2.0")
        expect_error(
            install_eplus("25.1.0", cache = TRUE),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        Sys.unsetenv("EPLUSR_EPLUS_VERSIONS")

        # Existing non-cache install elsewhere must NOT block cache = TRUE
        other_root <- file.path(base, "other")
        other_251 <- fake_eplus_install(other_root, ver = "25.1.0")
        options(eplusr.eplus_dirs = other_root)
        expect_true(is_avail_eplus("25.1.0"))

        tarball <- file.path(base, "EnergyPlus-25.1.0.tar.gz")
        file.create(tarball)

        oses <- c("windows", "macos", "linux")
        seen_portable <- logical(length(oses))
        seen_targets <- character(length(oses))
        for (i in seq_along(oses)) {
            os <- oses[[i]]
            eplus_cache("clean")
            res <- with_mocked_bindings(
                suppressMessages(install_eplus("25.1.0", cache = TRUE)),
                os_type = function() os,
                download_eplus = function(ver, dir, portable = FALSE) {
                    seen_portable[[i]] <<- portable
                    res <- 0L
                    attr(res, "file") <- tarball
                    res
                },
                install_eplus_portable = function(ver, file, dir) {
                    seen_targets[[i]] <<- dir
                    fake_eplus_install(
                        dirname(dir),
                        ver = ver,
                        name = basename(dir)
                    )
                    res <- 0L
                    attr(res, "path") <- dir
                    res
                }
            )
            expected <- file.path(
                normalizePath(eplus_cache("dir"), mustWork = TRUE),
                "EnergyPlus-25-1-0"
            )
            expect_identical(as.integer(res), 0L)
            expect_identical(attr(res, "path"), expected)
            expect_true(is_eplus_path(expected))
            # Tier 2 options(eplusr.eplus_dirs) registration must not be clobbered by Tier 3 cache install
            expect_identical(
                eplus_config("25.1.0")$dir,
                normalizePath(other_251, mustWork = TRUE)
            )
        }
        expect_true(all(seen_portable))
        expect_true(all(basename(seen_targets) == "EnergyPlus-25-1-0"))

        # Clearing Tier 2 falls through cleanly to the cached Tier 3 installation
        options(eplusr.eplus_dirs = NULL)
        cached_251 <- file.path(
            normalizePath(eplus_cache("dir"), mustWork = TRUE),
            "EnergyPlus-25-1-0"
        )
        expect_identical(eplus_config("25.1.0")$dir, cached_251)

        # Re-caching without force = TRUE fails once cached; force = TRUE replaces stale files
        stale_file <- file.path(cached_251, "stale.txt")
        writeLines("old", stale_file)
        local_mocked_bindings(
            download_eplus = function(ver, dir, portable = FALSE) {
                res <- 0L
                attr(res, "file") <- tarball
                res
            },
            install_eplus_portable = function(ver, file, dir) {
                fake_eplus_install(
                    dirname(dir),
                    ver = ver,
                    name = basename(dir)
                )
                res <- 0L
                attr(res, "path") <- dir
                res
            }
        )
        expect_error(install_eplus("25.1.0", cache = TRUE), "already cached")
        expect_identical(
            as.integer(suppressMessages(install_eplus(
                "25.1.0",
                cache = TRUE,
                force = TRUE
            ))),
            0L
        )
        expect_false(file.exists(stale_file))

        # Partial version resolves to the allowed patch under EPLUSR_EPLUS_VERSIONS
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "9.0.1")
        res_90 <- suppressMessages(install_eplus("9.0", cache = TRUE))
        expect_identical(
            attr(res_90, "path"),
            file.path(
                normalizePath(eplus_cache("dir"), mustWork = TRUE),
                "EnergyPlus-9-0-1"
            )
        )
    })
})

test_that("eplus_cache() supports dir, sorted list, filtered/full clean, and symlink safety", {
    with_clean_eplus_cache({
        cache_dir <- eplus_cache("dir")
        expect_identical(
            cache_dir,
            file.path(Sys.getenv("EPLUSR_CACHE_DIR"), "eplus")
        )
        expect_false(dir.exists(cache_dir))

        # Empty cache returns 0-row typed data.table
        empty <- eplus_cache("list")
        expect_s3_class(empty, "data.table")
        expect_identical(nrow(empty), 0L)
        expect_identical(names(empty), c("version", "dir", "size_bytes"))
        expect_type(empty$version, "character")
        expect_type(empty$dir, "character")
        expect_type(empty$size_bytes, "double")

        # Populate multiple versions out of order
        d_251 <- normalizePath(
            fake_eplus_install(cache_dir, ver = "25.1.0"),
            mustWork = TRUE
        )
        d_960 <- normalizePath(
            fake_eplus_install(cache_dir, ver = "9.6.0"),
            mustWork = TRUE
        )
        d_242 <- normalizePath(
            fake_eplus_install(cache_dir, ver = "24.2.0"),
            mustWork = TRUE
        )

        listed <- eplus_cache("list")
        expect_identical(listed$version, c("9.6.0", "24.2.0", "25.1.0"))
        expect_identical(listed$dir, c(d_960, d_242, d_251))
        expect_true(all(listed$size_bytes > 0))
        expect_identical(eplus_cache("list", ver = "24.2.0")$version, "24.2.0")
        expect_error(
            eplus_cache("list", ver = list("24.2.0")),
            class = "eplusr_error_invalid_eplus_versions"
        )

        # Register 24.2.0 from cache and 25.1.0 from an unrelated explicit path
        expect_identical(eplus_config("24.2.0")$dir, d_242)
        other_251 <- fake_eplus_install(
            tempfile("explicit-251-"),
            ver = "25.1.0"
        )
        on.exit(unlink(dirname(other_251), recursive = TRUE), add = TRUE)
        suppressMessages(use_eplus(other_251))

        # Clean single version removes dir & matching .globals$eplus entry
        removed_one <- eplus_cache("clean", ver = "24.2.0")
        expect_identical(removed_one, d_242)
        expect_false(dir.exists(d_242))
        expect_null(.globals$eplus[["24.2.0"]])
        expect_identical(eplus_cache("list")$version, c("9.6.0", "25.1.0"))

        # Clean all remaining cached versions leaves unrelated explicit .globals$eplus intact
        removed_all <- eplus_cache("clean")
        expect_identical(removed_all, c(d_960, d_251))
        expect_identical(nrow(eplus_cache("list")), 0L)
        expect_identical(
            eplus_config("25.1.0")$dir,
            normalizePath(other_251, mustWork = TRUE)
        )

        # Symlinked cache entry: clean() unlinks only the symlink, preserving external target
        if (!is_windows()) {
            ext_root <- tempfile("eplus-ext-target-")
            on.exit(unlink(ext_root, recursive = TRUE), add = TRUE)
            ext_232 <- fake_eplus_install(ext_root, ver = "23.2.0")
            sym_232 <- file.path(
                normalizePath(cache_dir, mustWork = TRUE),
                "EnergyPlus-23-2-0"
            )
            expect_true(file.symlink(ext_232, sym_232))

            expect_identical(eplus_cache("list")$dir, sym_232)
            expect_identical(eplus_cache("clean", ver = "23.2.0"), sym_232)
            expect_false(file.exists(sym_232))
            expect_true(is.na(Sys.readlink(sym_232)))
            expect_true(is_eplus_path(ext_232))
        }
    })
})

test_that("sync_eplus() reads .eplus-version, checks consistency, resolves/installs, and sets strict env", {
    with_clean_eplus_cache({
        base <- tempfile("eplus-sync-")
        proj <- file.path(base, "project")
        dir.create(proj, recursive = TRUE)
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        # Flag validation and missing version sources
        expect_error(sync_eplus(proj, install = 1L), "logical flag")
        expect_error(sync_eplus(proj, strict = "yes"), "logical flag")
        expect_error(
            sync_eplus(proj, install = FALSE),
            class = "eplusr_error_missing_eplus_version"
        )

        # Write .eplus-version with blank lines, comments, and UTF-8 BOM
        ver_file <- file.path(proj, ".eplus-version")
        writeLines(
            c(
                "\ufeff# Project EnergyPlus allowlist",
                "",
                "25.1.0 # primary",
                "  24.2.0  "
            ),
            ver_file
        )

        # Mismatch between .eplus-version and ver
        expect_error(
            sync_eplus(proj, ver = "25.1.0", install = FALSE),
            class = "eplusr_error_eplus_version_mismatch"
        )

        # Non-exact version rejected
        expect_error(
            sync_eplus(path = NULL, ver = "25.1", install = FALSE),
            class = "eplusr_error_invalid_eplus_versions"
        )

        # Malformed version file rejected
        bad_file <- file.path(base, "bad.version")
        writeLines(c("# only comments", ""), bad_file)
        expect_error(
            sync_eplus(bad_file, install = FALSE),
            class = "eplusr_error_invalid_eplus_version_file"
        )

        # Place 24.2.0 in EPLUSR_EPLUS_DIRS; leave 25.1.0 missing
        env_root <- file.path(base, "env-dir")
        env_242 <- fake_eplus_install(env_root, ver = "24.2.0")
        Sys.setenv(EPLUSR_EPLUS_DIRS = env_root)

        # install = FALSE errors cleanly and leaves EPLUSR_STRICT unset
        expect_error(
            sync_eplus(proj, install = FALSE, strict = TRUE),
            class = "eplusr_error_sync_eplus_missing"
        )
        expect_identical(Sys.getenv("EPLUSR_STRICT", ""), "")
        expect_identical(Sys.getenv("EPLUSR_EPLUS_VERSIONS", ""), "")

        # install = TRUE installs missing 25.1.0 into cache and activates strict env vars
        installed_vers <- character()
        local_mocked_bindings(
            install_eplus = function(ver, cache = FALSE, ...) {
                expect_true(isTRUE(cache))
                check_eplus_ver_allowed(ver, strict = FALSE)
                installed_vers <<- c(installed_vers, as.character(ver))
                d <- fake_eplus_install(eplus_cache("dir"), ver = ver)
                res <- 0L
                attr(res, "path") <- normalizePath(d, mustWork = TRUE)
                res
            }
        )

        # Order-independent set equality when ver matches .eplus-version
        meta <- sync_eplus(
            proj,
            ver = c("24.2.0", "25.1.0"),
            install = TRUE,
            strict = TRUE
        )
        expect_s3_class(meta, "data.table")
        expect_identical(names(meta), c("version", "dir", "source"))
        expect_identical(meta$version, c("24.2.0", "25.1.0"))
        expect_identical(meta$source, c("env", "cache"))
        expect_identical(installed_vers, "25.1.0")
        expect_identical(
            meta$dir[[1L]],
            normalizePath(env_242, mustWork = TRUE)
        )
        expect_identical(
            meta$dir[[2L]],
            normalizePath(
                file.path(eplus_cache("dir"), "EnergyPlus-25-1-0"),
                mustWork = TRUE
            )
        )

        expect_identical(Sys.getenv("EPLUSR_STRICT"), "true")
        expect_identical(Sys.getenv("EPLUSR_EPLUS_VERSIONS"), "24.2.0,25.1.0")
        env_parts <- split_eplus_dirs(Sys.getenv("EPLUSR_EPLUS_DIRS"))
        expect_true(all(meta$dir %in% env_parts))
        expect_identical(eplus_config("24.2.0")$dir, meta$dir[[1L]])
        expect_identical(eplus_config("25.1.0")$dir, meta$dir[[2L]])
        expect_error(
            eplus_config("26.2.0"),
            class = "eplusr_error_eplus_version_not_allowed"
        )

        # strict = FALSE honors active EPLUSR_EPLUS_VERSIONS instead of superseding it
        expect_error(
            sync_eplus(
                path = NULL,
                ver = "26.2.0",
                install = TRUE,
                strict = FALSE
            ),
            class = "eplusr_error_eplus_version_not_allowed"
        )

        # strict = TRUE supersedes prior project's allowlist even when installing a new version
        ver_file2 <- file.path(base, "project2.version")
        writeLines("26.2.0", ver_file2)
        meta2 <- sync_eplus(ver_file2, install = TRUE, strict = TRUE)
        expect_identical(meta2$version, "26.2.0")
        expect_identical(meta2$source, "cache")
        expect_identical(Sys.getenv("EPLUSR_EPLUS_VERSIONS"), "26.2.0")

        # strict = FALSE does not set strict env vars when allowlist is unset
        Sys.unsetenv(c("EPLUSR_STRICT", "EPLUSR_EPLUS_VERSIONS"))
        meta3 <- sync_eplus(ver_file2, install = FALSE, strict = FALSE)
        expect_identical(meta3$version, "26.2.0")
        expect_identical(Sys.getenv("EPLUSR_STRICT", ""), "")
        expect_identical(Sys.getenv("EPLUSR_EPLUS_VERSIONS", ""), "")
    })
})

test_that("export_eplus() strips requested components, enforces allowlist & safety, and never mutates source", {
    with_clean_eplus_cache({
        base <- tempfile("eplus-export-")
        dir.create(base, recursive = TRUE)
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        # Build a realistic EnergyPlus installation tree with strippable components
        src <- fake_eplus_install(eplus_cache("dir"), ver = "25.1.0")
        writeLines("dylib", file.path(src, "libpython3.12.dylib"))
        writeLines("dll", file.path(src, "python312.dll"))
        subdirs <- c(
            "Documentation",
            "ExampleFiles",
            "WeatherData",
            "DataSets",
            "MacroDataSets",
            "EPLaunch.app",
            "VersionUpdater.app",
            "IDFVersionUpdater.app",
            file.path("PreProcess", "IDFVersionUpdater"),
            file.path("PreProcess", "EP-Launch-Lite.app"),
            file.path("PreProcess", "GrndTempCalc"),
            "maintenancetool.app",
            "python_standard_lib",
            "python_lib",
            "pyenergyplus"
        )
        for (sd in subdirs) {
            p <- file.path(src, sd)
            dir.create(p, recursive = TRUE)
            writeLines(sd, file.path(p, "marker.txt"))
        }
        writeLines("gui", file.path(src, "EP-Launch.exe"))
        writeLines("gui", file.path(src, "IDFEditor.exe"))
        src_files_before <- sort(list.files(
            src,
            all.files = TRUE,
            recursive = TRUE,
            no.. = TRUE
        ))

        # Flag, strip, and EPLUSR_EPLUS_VERSIONS validation
        expect_error(
            export_eplus("25.1.0", file.path(base, "bad-flag"), overwrite = 1L),
            "logical flag"
        )
        expect_error(export_eplus(
            src,
            file.path(base, "bad-strip"),
            strip = "unknown"
        ))
        expect_error(export_eplus(
            src,
            file.path(base, "bad-strip2"),
            strip = integer()
        ))
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "24.2.0")
        expect_error(
            export_eplus("25.1.0", file.path(base, "disallowed-ver")),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        expect_error(
            export_eplus(src, file.path(base, "disallowed-path")),
            class = "eplusr_error_eplus_version_not_allowed"
        )
        Sys.unsetenv("EPLUSR_EPLUS_VERSIONS")

        # 1. Default strip = c("docs", "examples", "weather", "datasets") using version lookup
        out_default <- file.path(base, "export-default")
        ret <- suppressMessages(export_eplus("25.1.0", out_default))
        expect_identical(ret, normalizePath(out_default, mustWork = TRUE))
        expect_true(is_eplus_path(out_default))
        expect_false(dir.exists(file.path(out_default, "Documentation")))
        expect_false(dir.exists(file.path(out_default, "ExampleFiles")))
        expect_false(dir.exists(file.path(out_default, "WeatherData")))
        expect_false(dir.exists(file.path(out_default, "DataSets")))
        expect_false(dir.exists(file.path(out_default, "MacroDataSets")))
        # Kept by default
        expect_true(dir.exists(file.path(out_default, "python_standard_lib")))
        expect_true(dir.exists(file.path(
            out_default,
            "PreProcess",
            "IDFVersionUpdater"
        )))
        expect_true(file.exists(file.path(out_default, "libpython3.12.dylib")))
        expect_true(file.exists(file.path(out_default, "python312.dll")))
        if (!is_windows()) {
            expect_identical(
                unname(file.access(file.path(out_default, "energyplus"), 1L)),
                0L
            )
        }

        # 2. Full strip including gui and python_stdlib preserves libpython*, python*.dll, and GrndTempCalc
        out_slim <- file.path(base, "export-slim")
        msgs <- testthat::capture_messages(
            export_eplus(
                src,
                out_slim,
                strip = c(
                    "docs",
                    "examples",
                    "weather",
                    "datasets",
                    "gui",
                    "python_stdlib"
                )
            )
        )
        expect_true(any(grepl("PythonPlugin", msgs, fixed = TRUE)))
        expect_true(is_eplus_path(out_slim))
        expect_true(file.exists(file.path(out_slim, "libpython3.12.dylib")))
        expect_true(file.exists(file.path(out_slim, "python312.dll")))
        expect_true(dir.exists(file.path(
            out_slim,
            "PreProcess",
            "GrndTempCalc"
        )))
        expect_false(dir.exists(file.path(
            out_slim,
            "PreProcess",
            "IDFVersionUpdater"
        )))
        expect_false(dir.exists(file.path(
            out_slim,
            "PreProcess",
            "EP-Launch-Lite.app"
        )))
        expect_false(file.exists(file.path(out_slim, "EP-Launch.exe")))
        expect_false(dir.exists(file.path(out_slim, "EPLaunch.app")))
        expect_false(file.exists(file.path(out_slim, "IDFEditor.exe")))
        expect_false(dir.exists(file.path(out_slim, "VersionUpdater.app")))
        expect_false(dir.exists(file.path(out_slim, "IDFVersionUpdater.app")))
        expect_false(dir.exists(file.path(out_slim, "maintenancetool.app")))
        expect_false(dir.exists(file.path(out_slim, "python_standard_lib")))
        expect_false(dir.exists(file.path(out_slim, "python_lib")))
        expect_false(dir.exists(file.path(out_slim, "pyenergyplus")))

        # 3. strip = NULL copies everything intact (empty existing dir allowed without overwrite = TRUE)
        out_full <- file.path(base, "export-full")
        dir.create(out_full)
        suppressMessages(export_eplus(
            src,
            out_full,
            strip = NULL,
            overwrite = FALSE
        ))
        expect_identical(
            sort(list.files(
                out_full,
                all.files = TRUE,
                recursive = TRUE,
                no.. = TRUE
            )),
            src_files_before
        )

        # 4. Non-empty target refused unless overwrite = TRUE
        expect_error(
            export_eplus(src, out_slim, overwrite = FALSE),
            class = "eplusr_error_export_dir_not_empty"
        )
        writeLines("stale", file.path(out_slim, "stale.txt"))
        suppressMessages(export_eplus(
            src,
            out_slim,
            strip = c("docs"),
            overwrite = TRUE
        ))
        expect_false(file.exists(file.path(out_slim, "stale.txt")))
        expect_true(dir.exists(file.path(out_slim, "ExampleFiles")))

        # 5. Overlapping source/target directories rejected without mutating source
        expect_error(
            export_eplus(src, src, overwrite = TRUE),
            class = "eplusr_error_invalid_export_dir"
        )
        expect_error(
            export_eplus(src, file.path(src, "nested-new"), overwrite = TRUE),
            class = "eplusr_error_invalid_export_dir"
        )
        expect_error(
            export_eplus(src, dirname(src), overwrite = TRUE),
            class = "eplusr_error_invalid_export_dir"
        )

        # 6. Symlink target: overwrite = TRUE replaces symlink without deleting external target
        if (!is_windows()) {
            ext_dir <- file.path(base, "external-dir")
            dir.create(ext_dir)
            keep_file <- file.path(ext_dir, "keep.txt")
            writeLines("precious", keep_file)
            sym_dest <- file.path(base, "sym-export")
            expect_true(file.symlink(ext_dir, sym_dest))

            expect_error(
                export_eplus(src, sym_dest, overwrite = FALSE),
                class = "eplusr_error_export_dir_not_empty"
            )
            suppressMessages(export_eplus(src, sym_dest, overwrite = TRUE))
            expect_identical(Sys.readlink(sym_dest), "")
            expect_true(is_eplus_path(sym_dest))
            expect_identical(readLines(keep_file), "precious")
        }

        # Source directory is completely unchanged
        expect_identical(
            sort(list.files(
                src,
                all.files = TRUE,
                recursive = TRUE,
                no.. = TRUE
            )),
            src_files_before
        )
    })
})
