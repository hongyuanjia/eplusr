test_that("eplus_cache() supports dir, sorted list, filtered/full clean, and symlink safety", {
    skip_on_cran()
    with_clean_eplus_cache({
        cache_dir <- eplus_cache("dir")
        expect_identical(
            cache_dir,
            eplus_cache__path_join(
                normalizePath(Sys.getenv("EPLUSR_CACHE_DIR"), mustWork = FALSE),
                "eplus"
            )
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
        expect_identical(eplus_cache("clean"), character())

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
        expect_identical(nrow(eplus_cache("list", ver = character())), 0L)
        expect_error(
            eplus_cache("list", ver = list("24.2.0")),
            class = "eplusr_error_invalid_eplus_versions"
        )
        expect_error(
            eplus_cache("list", ver = "not-a-ver"),
            class = "eplusr_error_invalid_eplus_versions"
        )

        # Register 24.2.0 from cache and 25.1.0 from an unrelated explicit path
        expect_identical(eplus_config("24.2.0")$dir, d_242)
        other_251 <- fake_eplus_install(
            tempfile("explicit-251-"),
            ver = "25.1.0"
        )
        on.exit(
            unlink(dirname(other_251), recursive = TRUE, expand = FALSE),
            add = TRUE
        )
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

        # P12 & P13: symlinked cache entry size accounting, explicit provenance
        # preservation on alias cleanup, and dangling symlink cleanup
        if (!is_windows()) {
            ext_root <- tempfile("eplus-ext-target-")
            on.exit(
                unlink(ext_root, recursive = TRUE, expand = FALSE),
                add = TRUE
            )
            ext_232 <- fake_eplus_install(ext_root, ver = "23.2.0")
            writeLines(strrep("x", 4096L), file.path(ext_232, "payload.bin"))
            cache_norm <- normalizePath(cache_dir, mustWork = TRUE)
            sym_232 <- file.path(cache_norm, "EnergyPlus-23-2-0")
            expect_true(file.symlink(ext_232, sym_232))

            # Dangling version-directory symlink is hidden from list() but removed by clean()
            dangling_222 <- file.path(cache_norm, "EnergyPlus-22-2-0")
            expect_true(file.symlink(
                file.path(ext_root, "missing-target"),
                dangling_222
            ))

            # Explicit registration of ext_232 survives cleaning the cache alias under strict mode
            Sys.setenv(EPLUSR_STRICT = "true")
            suppressMessages(use_eplus(ext_232))
            ls_sym <- eplus_cache("list")
            expect_identical(ls_sym$version, "23.2.0")
            expect_identical(ls_sym$dir, sym_232)
            expect_identical(ls_sym$size_bytes, 0)

            expect_identical(eplus_cache("clean", ver = "23.2.0"), sym_232)
            expect_false(eplus_cache__is_symlink(sym_232))
            expect_true(is_eplus_path(ext_232))
            expect_identical(
                eplus_config("23.2.0")$dir,
                normalizePath(ext_232, mustWork = TRUE)
            )

            # Non-explicit cache-discovered symlink & updater entry are evicted on clean()
            ext_231 <- fake_eplus_install(ext_root, ver = "23.1.0")
            sym_231 <- file.path(cache_norm, "EnergyPlus-23-1-0")
            expect_true(file.symlink(ext_231, sym_231))
            expect_identical(
                eplus_config("23.1.0")$dir,
                normalizePath(ext_231, mustWork = TRUE)
            )
            .globals$eplus_updater[["22.2.0"]] <- list(
                dir = dangling_222,
                source = "cache"
            )
            # Unrelated dangling symlink and plain file are ignored
            ignored_link <- file.path(cache_norm, "notes-link")
            expect_true(file.symlink(
                file.path(ext_root, "missing-notes"),
                ignored_link
            ))
            expect_identical(
                eplus_cache("clean"),
                c(dangling_222, sym_231)
            )
            expect_false(eplus_cache__is_symlink(dangling_222))
            expect_null(.globals$eplus[["23.1.0"]])
            expect_null(.globals$eplus_updater[["22.2.0"]])
            expect_identical(nrow(eplus_cache("list")), 0L)
            unlink(ignored_link, expand = FALSE)
            Sys.unsetenv("EPLUSR_STRICT")

            # Internal subdirs and symlinks inside a real cached dir: subdirs counted, symlinks skipped
            real_242 <- fake_eplus_install(cache_dir, ver = "24.2.0")
            dir.create(file.path(real_242, "sub"))
            dir.create(file.path(real_242, "empty-sub"))
            dir.create(file.path(real_242, "link-only"))
            writeLines("abc", file.path(real_242, "sub", "f.txt"))
            base_sz <- eplus_cache("list", ver = "24.2.0")$size_bytes
            expect_true(file.symlink(
                file.path(ext_232, "payload.bin"),
                file.path(real_242, "link-only", "ext-link.bin")
            ))
            expect_identical(
                eplus_cache("list", ver = "24.2.0")$size_bytes,
                base_sz
            )
        }
    })
})

test_that("sync_eplus() reads .eplus-version upward, validates executables, preserves discovery, and sets strict env", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-sync-")
        proj <- file.path(base, "project")
        sub_scripts <- file.path(proj, "scripts", "nested")
        dir.create(sub_scripts, recursive = TRUE)
        on.exit(unlink(base, recursive = TRUE, expand = FALSE), add = TRUE)

        # Flag validation and missing version sources
        expect_error(sync_eplus(proj, install = 1L), "logical flag")
        expect_error(sync_eplus(proj, strict = "yes"), "logical flag")
        expect_error(
            sync_eplus(file.path(base, "no-such-path"), install = FALSE),
            class = "eplusr_error_missing_eplus_version"
        )
        expect_error(
            sync_eplus(proj, install = FALSE),
            class = "eplusr_error_missing_eplus_version"
        )
        expect_error(
            sync_eplus(path = NULL, ver = NULL, install = FALSE),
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

        # P1: ancestor search from nested subdirectory detects parent .eplus-version
        expect_error(
            sync_eplus(sub_scripts, ver = "25.1.0", install = FALSE),
            class = "eplusr_error_eplus_version_mismatch"
        )

        # Non-exact version and malformed version files rejected
        expect_error(
            sync_eplus(path = NULL, ver = "25.1", install = FALSE),
            class = "eplusr_error_invalid_eplus_versions"
        )
        expect_error(
            sync_eplus(path = NULL, ver = character(), install = FALSE),
            class = "eplusr_error_invalid_eplus_versions"
        )
        bad_file <- file.path(base, "bad.version")
        writeLines(c("# only comments", ""), bad_file)
        expect_error(
            sync_eplus(bad_file, install = FALSE),
            class = "eplusr_error_invalid_eplus_version_file"
        )
        bad_line_file <- file.path(base, "bad-line.version")
        writeLines("25.1", bad_line_file)
        expect_error(
            sync_eplus(bad_line_file, install = FALSE),
            class = "eplusr_error_invalid_eplus_version_file"
        )

        # P8: candidate with 25.1.0 IDD and exe symlink to disallowed 24.2.0 is rejected
        if (!is_windows()) {
            bad_root <- file.path(base, "bad-exe")
            real_242 <- fake_eplus_install(
                file.path(base, "real-242"),
                ver = "24.2.0"
            )
            spoof_251 <- fake_eplus_install(bad_root, ver = "25.1.0")
            unlink(file.path(spoof_251, "energyplus"), expand = FALSE)
            expect_true(file.symlink(
                file.path(real_242, "energyplus"),
                file.path(spoof_251, "energyplus")
            ))
            Sys.setenv(EPLUSR_EPLUS_DIRS = bad_root)
            expect_error(
                sync_eplus(
                    path = NULL,
                    ver = "25.1.0",
                    install = FALSE,
                    strict = TRUE
                ),
                class = "eplusr_error_eplus_version_not_allowed"
            )
            expect_identical(Sys.getenv("EPLUSR_STRICT", ""), "")
            Sys.unsetenv("EPLUSR_EPLUS_DIRS")
        }

        # Place 24.2.0 in EPLUSR_EPLUS_DIRS; leave 25.1.0 missing
        env_root <- file.path(base, "env-dir")
        env_242 <- fake_eplus_install(env_root, ver = "24.2.0")
        Sys.setenv(EPLUSR_EPLUS_DIRS = env_root)

        # install = FALSE errors cleanly and leaves EPLUSR_STRICT unset
        expect_error(
            sync_eplus(sub_scripts, install = FALSE, strict = TRUE),
            class = "eplusr_error_sync_eplus_missing"
        )
        expect_identical(Sys.getenv("EPLUSR_STRICT", ""), "")
        expect_identical(Sys.getenv("EPLUSR_EPLUS_VERSIONS", ""), "")

        # install = TRUE installs missing 25.1.0 into cache and activates strict env vars
        installed_vers <- character()
        local_mocked_bindings(
            install_eplus = function(ver, ..., cache = FALSE) {
                expect_true(isTRUE(cache))
                check_eplus_ver_allowed(ver, strict = FALSE)
                installed_vers <<- c(installed_vers, as.character(ver))
                d <- fake_eplus_install(eplus_cache("dir"), ver = ver)
                res <- 0L
                attr(res, "path") <- normalizePath(d, mustWork = TRUE)
                res
            }
        )

        # Order-independent set equality when ver matches ancestor .eplus-version
        meta <- sync_eplus(
            sub_scripts,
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

        # P9: installing missing 23.2.0 does not discard a `dirs`-registered 25.1.0,
        # and failed install rolls back both env vars and .globals discovery state
        Sys.unsetenv(c("EPLUSR_EPLUS_VERSIONS", "EPLUSR_EPLUS_DIRS"))
        Sys.setenv(EPLUSR_STRICT = "true")
        eplus_cache("clean")
        dirs_root <- file.path(base, "dirs-only")
        dirs_251 <- fake_eplus_install(dirs_root, ver = "25.1.0")
        expect_identical(
            locate_eplus(dirs = dirs_root),
            numeric_version("25.1.0")
        )
        installed_vers <- character()

        with_mocked_bindings(
            expect_error(
                sync_eplus(
                    path = NULL,
                    ver = c("23.2.0", "25.1.0"),
                    install = TRUE,
                    strict = TRUE
                ),
                "boom"
            ),
            install_eplus = function(ver, ..., cache = FALSE) {
                sync_eplus_discovery_state()
                abort("boom")
            }
        )
        expect_identical(Sys.getenv("EPLUSR_EPLUS_VERSIONS", ""), "")
        expect_identical(
            eplus_config("25.1.0")$dir,
            normalizePath(dirs_251, mustWork = TRUE)
        )

        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "25.1.0")
        locate_eplus(dirs = dirs_root)
        installed_vers <- character()
        meta_p9 <- sync_eplus(
            path = NULL,
            ver = c("23.2.0", "25.1.0"),
            install = TRUE,
            strict = TRUE
        )
        expect_identical(installed_vers, "23.2.0")
        expect_identical(meta_p9$source, c("cache", "dirs"))
        expect_identical(
            meta_p9$dir[[2L]],
            normalizePath(dirs_251, mustWork = TRUE)
        )

        # strict = FALSE does not set strict env vars when allowlist is unset
        Sys.unsetenv(c("EPLUSR_STRICT", "EPLUSR_EPLUS_VERSIONS"))
        meta3 <- sync_eplus(
            path = NULL,
            ver = "23.2.0",
            install = FALSE,
            strict = FALSE
        )
        expect_identical(meta3$version, "23.2.0")
        expect_identical(Sys.getenv("EPLUSR_STRICT", ""), "")
        expect_identical(Sys.getenv("EPLUSR_EPLUS_VERSIONS", ""), "")
    })
})

test_that("export_eplus() strips requested components, enforces cache/symlink/glob/atomic safety, and never mutates source", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-export-")
        dir.create(base, recursive = TRUE)
        on.exit(unlink(base, recursive = TRUE, expand = FALSE), add = TRUE)

        # Build a realistic EnergyPlus installation tree with strippable components
        src <- fake_eplus_install(eplus_cache("dir"), ver = "25.1.0")
        cached_other <- fake_eplus_install(eplus_cache("dir"), ver = "24.2.0")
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
        if (!is_windows()) {
            # Legitimate internal file and directory symlinks inside src_dir must be accepted
            expect_true(file.symlink(
                "libpython3.12.dylib",
                file.path(src, "libpython.dylib")
            ))
            expect_true(file.symlink(
                "PreProcess",
                file.path(src, "PreProcessAlias")
            ))
        }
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
        expect_identical(
            testthat::capture_messages(
                ret <- with_silent(export_eplus("25.1.0", out_default))
            ),
            character()
        )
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

        # 2. Full strip (with_verbose works even when testthat.R sets verbose_info = FALSE);
        # P14: pyenergyplus/ is preserved when stripping python_stdlib
        out_slim <- file.path(base, "export-slim")
        msgs <- testthat::capture_messages(
            with_verbose(export_eplus(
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
            ))
        )
        expect_true(any(grepl("PythonPlugin", msgs, fixed = TRUE)))
        expect_true(is_eplus_path(out_slim))
        expect_true(file.exists(file.path(out_slim, "libpython3.12.dylib")))
        expect_true(file.exists(file.path(out_slim, "python312.dll")))
        expect_true(dir.exists(file.path(out_slim, "pyenergyplus")))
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

        # 3. strip = NULL copies everything intact (empty existing dir allowed without overwrite = TRUE)
        out_full <- file.path(base, "export-full")
        dir.create(out_full)
        with_silent(export_eplus(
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

        # Missing version raises miss_eplus_config
        Sys.setenv(EPLUSR_STRICT = "true")
        expect_error(
            export_eplus("26.2.0", file.path(base, "missing-ver")),
            class = "eplusr_error_miss_eplus_config"
        )
        Sys.unsetenv("EPLUSR_STRICT")

        # 4. Non-empty target refused unless overwrite = TRUE; regular file & root targets rejected
        file_dest <- file.path(base, "existing-file.txt")
        writeLines("file", file_dest)
        expect_error(
            export_eplus(src, file_dest, overwrite = TRUE),
            class = "eplusr_error_invalid_export_dir"
        )
        expect_error(
            export_eplus(src, "/", overwrite = TRUE),
            class = "eplusr_error_invalid_export_dir"
        )
        expect_error(
            export_eplus(src, out_slim, overwrite = FALSE),
            class = "eplusr_error_export_dir_not_empty"
        )
        writeLines("stale", file.path(out_slim, "stale.txt"))
        docs_msgs <- testthat::capture_messages(
            with_verbose(export_eplus(
                src,
                out_slim,
                strip = c("docs"),
                overwrite = TRUE
            ))
        )
        expect_true(any(grepl("stripped: 'docs'", docs_msgs, fixed = TRUE)))
        expect_false(file.exists(file.path(out_slim, "stale.txt")))
        expect_true(dir.exists(file.path(out_slim, "ExampleFiles")))

        # Relative target, nested missing parent, and existing-dir `..` traversal
        dir.create(file.path(base, "existing-sub"))
        withr::with_dir(base, {
            out_rel <- with_silent(export_eplus(
                src,
                file.path("new-parent", "rel-out"),
                strip = c("docs", "examples", "weather", "datasets")
            ))
            expect_true(is_eplus_path(out_rel))
        })
        out_dd <- with_silent(export_eplus(
            src,
            file.path(base, "existing-sub", "..", "via-dotdot")
        ))
        expect_true(is_eplus_path(out_dd))

        # 5. P3 & P4: overlapping source, global cache, and ambiguous `..` targets rejected
        ext_src <- fake_eplus_install(
            file.path(base, "ext-src"),
            ver = "23.2.0"
        )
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
        expect_error(
            export_eplus(ext_src, eplus_cache("dir"), overwrite = TRUE),
            class = "eplusr_error_invalid_export_dir"
        )
        expect_error(
            export_eplus(
                ext_src,
                file.path(eplus_cache("dir"), "custom"),
                overwrite = TRUE
            ),
            class = "eplusr_error_invalid_export_dir"
        )
        expect_error(
            export_eplus(
                ext_src,
                dirname(eplus_cache("dir")),
                overwrite = TRUE
            ),
            class = "eplusr_error_invalid_export_dir"
        )
        expect_true(is_eplus_path(cached_other))
        expect_error(
            export_eplus(
                ext_src,
                file.path(base, "missing", "..", "ext-src", "Documentation"),
                overwrite = TRUE
            ),
            class = "eplusr_error_invalid_export_dir"
        )

        # 6. P5: literal glob characters in target directory name never delete sibling
        sib_dir <- file.path(base, "run1")
        glob_dir <- file.path(base, "run[1]")
        dir.create(sib_dir)
        dir.create(glob_dir)
        writeLines("keep-sibling", file.path(sib_dir, "keep.txt"))
        writeLines("old-glob", file.path(glob_dir, "old.txt"))
        with_silent(export_eplus(ext_src, glob_dir, overwrite = TRUE))
        expect_true(is_eplus_path(glob_dir))
        expect_false(file.exists(file.path(glob_dir, "old.txt")))
        expect_identical(
            readLines(file.path(sib_dir, "keep.txt")),
            "keep-sibling"
        )

        # 7. P4, P7, P11: symlink safety (link/., inside-src link, escaping/broken source links, atomic rollback)
        if (!is_windows()) {
            ext_dir <- file.path(base, "external-dir")
            dir.create(ext_dir)
            keep_file <- file.path(ext_dir, "keep.txt")
            writeLines("precious", keep_file)

            # Destination symlink addressed via `link/.`
            sym_dest <- file.path(base, "sym-export")
            expect_true(file.symlink(ext_dir, sym_dest))
            expect_error(
                export_eplus(src, file.path(sym_dest, "."), overwrite = FALSE),
                class = "eplusr_error_export_dir_not_empty"
            )
            with_silent(export_eplus(
                src,
                file.path(sym_dest, "."),
                overwrite = TRUE
            ))
            expect_identical(Sys.readlink(sym_dest), "")
            expect_true(is_eplus_path(sym_dest))
            expect_identical(readLines(keep_file), "precious")

            # Destination symlink inside src pointing outside src must still be rejected
            ext_src_w <- file.path(ext_src, "WeatherData")
            expect_true(file.symlink(ext_dir, ext_src_w))
            expect_error(
                export_eplus(ext_src, ext_src_w, overwrite = TRUE),
                class = "eplusr_error_invalid_export_dir"
            )
            expect_error(
                export_eplus(
                    ext_src,
                    file.path(ext_src_w, "sub"),
                    overwrite = TRUE
                ),
                class = "eplusr_error_invalid_export_dir"
            )
            expect_true(eplus_cache__is_symlink(ext_src_w))

            # P7 & P11: escaping or broken source symlink rejected without destroying existing target
            writeLines("survive", file.path(out_slim, "survive.txt"))
            expect_error(
                export_eplus(ext_src, out_slim, strip = NULL, overwrite = TRUE),
                class = "eplusr_error_invalid_export_source"
            )
            expect_identical(
                readLines(file.path(out_slim, "survive.txt")),
                "survive"
            )
            unlink(ext_src_w, expand = FALSE)

            broken_link <- file.path(ext_src, "broken-link")
            expect_true(file.symlink(
                file.path(base, "does-not-exist"),
                broken_link
            ))
            expect_error(
                export_eplus(ext_src, out_slim, strip = NULL, overwrite = TRUE),
                class = "eplusr_error_invalid_export_source"
            )
            expect_identical(
                readLines(file.path(out_slim, "survive.txt")),
                "survive"
            )
            unlink(broken_link, expand = FALSE)

            # Unreadable (chmod 0111) dest or src directories must abort instead of looking empty
            unreadable_dest <- file.path(base, "unreadable-dest")
            dir.create(unreadable_dest)
            writeLines("hidden", file.path(unreadable_dest, "secret.txt"))
            on.exit(
                {
                    if (dir.exists(unreadable_dest)) {
                        Sys.chmod(unreadable_dest, "0755")
                    }
                    if (dir.exists(ext_src)) {
                        Sys.chmod(ext_src, "0755")
                    }
                },
                add = TRUE
            )
            Sys.chmod(unreadable_dest, "0111")
            if (!identical(unname(file.access(unreadable_dest, 4L)), 0L)) {
                expect_error(
                    export_eplus(ext_src, unreadable_dest, overwrite = FALSE),
                    class = "eplusr_error_invalid_export_dir"
                )
            }
            Sys.chmod(unreadable_dest, "0755")
            expect_identical(
                readLines(file.path(unreadable_dest, "secret.txt")),
                "hidden"
            )

            Sys.chmod(ext_src, "0111")
            if (!identical(unname(file.access(ext_src, 4L)), 0L)) {
                expect_error(
                    export_eplus(
                        ext_src,
                        file.path(base, "from-unreadable"),
                        overwrite = FALSE
                    ),
                    class = "eplusr_error_invalid_export_source"
                )
            }
            Sys.chmod(ext_src, "0755")
        }

        # P11: copy failure mid-export preserves existing target under overwrite = TRUE
        writeLines("intact", file.path(out_slim, "intact.txt"))
        with_mocked_bindings(
            expect_error(
                export_eplus(ext_src, out_slim, overwrite = TRUE),
                "Failed to copy"
            ),
            eplus_cache__copy_entry = function(from, dest_dir) {
                abort("Failed to copy")
            }
        )
        expect_identical(readLines(file.path(out_slim, "intact.txt")), "intact")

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
