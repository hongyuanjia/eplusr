# download_idd() {{{
test_that("download_idd() can download IDD from EnergyPlus repo", {
    expect_error(
        download_idd(1, tempdir()),
        class = "eplusr_error_invalid_eplus_ver"
    )

    skip_on_cran()
    skip_if_not_integration()

    # should download IDD v9.0.1 if input is 9, 9.0, 9.0.1
    expect_equal(
        read_idd(attr(download_idd("9.0", tempdir()), "file"))$version(),
        numeric_version("9.0.1")
    )
    expect_equal(
        read_idd(attr(download_idd("9.0.1", tempdir()), "file"))$version(),
        numeric_version("9.0.1")
    )
})
# }}}

# Network-backed IDD discovery is integration-only; local parsing remains in
# the default suite below.
test_that("use_idd() can download IDDs", {
    skip_on_cran()
    skip_if_not_integration()

    rm_global_cache("idd")
    expect_s3_class(use_idd("8.4", download = TRUE), "Idd")
    expect_s3_class(use_idd("latest", download = TRUE), "Idd")
})

# use_idd() {{{
test_that("can read IDD", {
    skip_on_cran()

    # remove all parsed IDD
    rm_global_cache("idd")

    expect_error(is_avail_idd("latest"))

    expect_equal(avail_idd(), NULL)

    # can stop if failed to read input file
    expect_error(use_idd(""), class = "eplusr_error_read_lines")

    # can use the IDD in EnergyPlus VersionUpdater folder
    expect_s3_class(idd <- use_idd("9.0"), "Idd")

    # can directly return if input is an Idd
    expect_s3_class(use_idd(idd), "Idd")

    # can directly return if parsed previously
    expect_s3_class(use_idd("9.0"), "Idd")

    # can rediscover an IDD in the EnergyPlus VersionUpdater folder
    rm_global_cache("idd")
    # NOTE: from EnergyPlus v23.1, the oldest IDD version shipped with
    # EnergyPlus is EnergyPlus v9.0
    expect_s3_class(use_idd("9.0"), "Idd")

    # can lazily discover EnergyPlus and use corresponding IDD
    rm_global_cache("eplus", avail_eplus())
    rm_global_cache("idd")
    expect_s3_class(use_idd(LATEST_EPLUS_VER), "Idd")
    expect_true(is_avail_eplus(LATEST_EPLUS_VER))

    # can stop if that EnergyPlus is not available and IDD is not found in any
    # existing VersionUpdater folder
    rm_global_cache("eplus", avail_eplus())
    rm_global_cache("idd")
    local({
        local_mocked_bindings(
            is_avail_eplus = function(ver) FALSE,
            find_idd_from_updater = function(ver) NULL
        )
        expect_error(
            use_idd(LATEST_EPLUS_VER),
            class = "eplusr_error_locate_idd"
        )
    })

    # can direct read if corresponding EnergyPlus is found
    use_eplus(LATEST_EPLUS_VER)
    expect_s3_class(use_idd(LATEST_EPLUS_VER), "Idd")

    # can use "latest" notation
    expect_s3_class(use_idd("latest"), "Idd")

    # helper functions
    expect_true(numeric_version(LATEST_EPLUS_VER) %in% avail_idd())
    expect_true(is_avail_idd(as.double(stri_sub(LATEST_EPLUS_VER, to = -3L))))
    expect_true(is_avail_idd(stri_sub(LATEST_EPLUS_VER, to = -3L)))
    expect_true(is_avail_idd(LATEST_EPLUS_VER))

    # can use custom IDD
    expect_silent(use_idd(idftext("idd", "9.9.9")))
    expect_true(is_avail_idd("9.9.9"))

    # recover EnergyPlus config
    locate_eplus()

    # can auto find suitable IDD
    expect_s3_class(get_idd_from_ver("9.0", NULL), "Idd")
    # can give warning if hard-coded IDD is used
    expect_warning(
        get_idd_from_ver(standardize_ver("8.5"), use_idd("9.0")),
        "mismatch"
    )
    expect_warning(get_idd_from_ver(NULL, use_idd("9.0")), "given IDD")
    # can stop if no available IDD parsed
    rm_global_cache("idd")
    rm_global_cache("eplus")
    # Real installations must not supply an IDD during this missing-IDD check.
    local({
        local_mocked_bindings(
            is_avail_eplus = function(ver) FALSE,
            find_idd_from_updater = function(ver) NULL
        )
        expect_error(
            get_idd_from_ver("9.0", NULL),
            class = "eplusr_error_locate_idd"
        )
        expect_error(
            get_idd_from_ver(NULL, NULL),
            class = "eplusr_error_no_avail_idd"
        )
    })

    locate_eplus()
    use_idd(LATEST_EPLUS_VER)
    expect_warning(get_idd_from_ver(NULL, NULL), "latest")
})
# }}}

# Legacy IDDs come from the EnergyPlus 22.2 VersionUpdater bundle, which is
# prepared only for integration jobs rather than the default R CMD check.
test_that("can parse legacy IDDs", {
    skip_on_cran()
    skip_if_not_integration()

    locate_eplus()
    expect_s3_class(use_idd("7.2"), "Idd")
    expect_s3_class(use_idd("8.0"), "Idd")
    expect_s3_class(use_idd("8.1"), "Idd")
    expect_s3_class(use_idd("8.2"), "Idd")
})

test_that("can fall back across installed IDD locations", {
    skip_on_cran()
    skip_if_not_integration()

    # Copy required IDD files from the real installation into a private fixture
    # so this test never mutates the shared host installation and works cold.
    real_cfg <- suppressWarnings(eplus_config(LATEST_EPLUS_VER))
    skip_if_not(
        length(real_cfg) > 0L,
        paste0("EnergyPlus v", LATEST_EPLUS_VER, " is not installed")
    )
    real_idd <- file.path(real_cfg$dir, "Energy+.idd")
    real_updater_dir <- file.path(
        real_cfg$dir,
        "PreProcess",
        "IDFVersionUpdater"
    )
    ver_latest <- numeric_version(LATEST_EPLUS_VER)
    latest_updater_name <- paste0(
        "V",
        ver_latest[, 1L],
        "-",
        ver_latest[, 2L],
        "-0-Energy+.idd"
    )
    real_latest_updater <- file.path(real_updater_dir, latest_updater_name)
    real_90_updater <- file.path(real_updater_dir, "V9-0-0-Energy+.idd")
    skip_if_not(
        file.exists(real_idd) &&
            file.exists(real_latest_updater) &&
            file.exists(real_90_updater),
        "required EnergyPlus IDD fixture files are missing"
    )

    with_clean_eplus_cache({
        old_idd <- .globals$idd
        base <- tempfile("eplusr-idd-fallback-")
        on.exit(
            {
                .globals$idd <- old_idd
                unlink(base, recursive = TRUE, expand = FALSE)
            },
            add = TRUE
        )

        priv_dir <- fake_eplus_install(base, ver = LATEST_EPLUS_VER)
        expect_true(file.copy(
            real_idd,
            file.path(priv_dir, "Energy+.idd"),
            overwrite = TRUE
        ))
        priv_updater_dir <- file.path(
            priv_dir,
            "PreProcess",
            "IDFVersionUpdater"
        )
        dir.create(priv_updater_dir, recursive = TRUE)
        expect_true(file.copy(
            real_latest_updater,
            file.path(priv_updater_dir, latest_updater_name)
        ))
        expect_true(file.copy(
            real_90_updater,
            file.path(priv_updater_dir, "V9-0-0-Energy+.idd")
        ))

        Sys.setenv(EPLUSR_EPLUS_DIRS = base, EPLUSR_STRICT = "true")
        suppressMessages(use_eplus(priv_dir))
        expect_false(.globals$eplus_scanned)
        rm_global_cache("idd")

        # (a) Fallback to IDFVersionUpdater on a cold cache when root Energy+.idd is deleted
        expect_identical(
            unlink(file.path(priv_dir, "Energy+.idd"), expand = FALSE),
            0L
        )
        idd_latest <- use_idd(LATEST_EPLUS_VER)
        expect_s3_class(idd_latest, "Idd")
        expect_identical(
            idd_latest$path(),
            normalizePath(file.path(priv_updater_dir, latest_updater_name))
        )

        # (b) Missing updater IDD raises locate_idd error and "auto" downloads it
        expect_true(file.copy(
            real_idd,
            file.path(priv_dir, "Energy+.idd"),
            overwrite = TRUE
        ))
        expect_identical(
            unlink(
                file.path(priv_updater_dir, "V9-0-0-Energy+.idd"),
                expand = FALSE
            ),
            0L
        )
        rm_global_cache("idd")
        expect_error(use_idd("9.0"), class = "eplusr_error_locate_idd")
        expect_s3_class(use_idd("9.0", "auto"), "Idd")
    })
})

test_that("cold-cache use_idd() falls back to IDFVersionUpdater with all EPLUSR_* unset while simulation still validates installation", {
    skip_on_cran()
    with_clean_eplus_cache({
        old_idd_251 <- .globals$idd[["25.1.0"]]
        old_idd_242 <- .globals$idd[["24.2.0"]]
        old_r_cache <- Sys.getenv("R_USER_CACHE_DIR", unset = NA_character_)
        base <- tempfile("eplusr-cold-updater-")
        on.exit(
            {
                .globals$idd[["25.1.0"]] <- old_idd_251
                .globals$idd[["24.2.0"]] <- old_idd_242
                if (is.na(old_r_cache)) {
                    Sys.unsetenv("R_USER_CACHE_DIR")
                } else {
                    Sys.setenv(R_USER_CACHE_DIR = old_r_cache)
                }
                unlink(base, recursive = TRUE, expand = FALSE)
            },
            add = TRUE
        )

        priv_dir <- fake_eplus_install(
            base,
            ver = "25.1.0",
            name = "explicit-25-1"
        )
        writeLines(idftext("idd", "25.1.0"), file.path(priv_dir, "Energy+.idd"))
        updater_dir <- file.path(priv_dir, "PreProcess", "IDFVersionUpdater")
        dir.create(updater_dir, recursive = TRUE)
        updater_idd_251 <- file.path(updater_dir, "V25-1-0-Energy+.idd")
        updater_idd_242 <- file.path(updater_dir, "V24-2-0-Energy+.idd")
        writeLines(idftext("idd", "25.1.0"), updater_idd_251)
        writeLines(idftext("idd", "24.2.0"), updater_idd_242)
        idf_path <- file.path(base, "model.idf")
        writeLines(c("Version, 25.1;", "Building, Test;"), idf_path)

        # Leave all EPLUSR_* environment variables unset and isolate default/cache roots
        Sys.unsetenv("EPLUSR_CACHE_DIR")
        Sys.setenv(R_USER_CACHE_DIR = file.path(base, "empty-cache"))
        local_mocked_bindings(
            eplus_default_path = mock_eplus_default_path(file.path(
                base,
                "empty-default"
            )),
            run_command = function(...) {
                abort("run_command should not be called")
            }
        )

        suppressMessages(use_eplus(priv_dir))
        expect_false(.globals$eplus_scanned)
        rm_global_cache("idd", c("25.1.0", "24.2.0"))

        # Removing root Energy+.idd on a cold cache must still find updater IDDs across repeated lookups
        expect_identical(
            unlink(file.path(priv_dir, "Energy+.idd"), expand = FALSE),
            0L
        )
        idd_251 <- with_silent(use_idd("25.1.0"))
        expect_s3_class(idd_251, "Idd")
        expect_identical(idd_251$path(), normalizePath(updater_idd_251))
        idd_242 <- with_silent(use_idd("24.2.0"))
        expect_s3_class(idd_242, "Idd")
        expect_identical(idd_242$path(), normalizePath(updater_idd_242))

        # Simulation dispatch must still reject the stripped installation
        expect_error(
            energyplus(
                model = idf_path,
                weather = NULL,
                output_dir = base,
                wait = FALSE,
                eplus = "25.1.0"
            ),
            class = "eplusr_error_locate_eplus"
        )
    })
})

# Idd class {{{
test_that("Idd class", {
    skip_on_cran()
    # can create an Idd object from string
    expect_silent(idd <- use_idd(idftext("idd", "9.9.9")))

    # can get Idd version
    expect_equal(idd$version(), as.numeric_version("9.9.9"))

    # can get Idd path
    expect_null(idd$path())

    # can get Idd build
    expect_equal(idd$build(), "7c3bbe4830")

    # can get all group names
    expect_equal(idd$group_name(), c("TestGroup1", "TestGroup2"))

    # can get group name of one class
    expect_equal(idd$from_group("TestSimple"), "TestGroup1")
    expect_equal(idd$from_group("testsimple"), "TestGroup1")

    # can return when multiple class names are given
    expect_equal(
        idd$from_group(c("TestSlash", "TestSimple")),
        c("TestGroup2", "TestGroup1")
    )

    # can stop when invalid class name is given
    expect_error(
        idd$from_group("WrongClass"),
        class = "eplusr_error_invalid_class_name"
    )

    # can return all class names
    expect_equal(idd$class_name(), c("TestSimple", "TestSlash"))

    # can group class names
    expect_equal(
        idd$class_name(by_group = TRUE),
        list(TestGroup1 = "TestSimple", TestGroup2 = "TestSlash")
    )

    # can return an index of a single group
    expect_equal(idd$group_index("TestGroup1"), 1)

    # can return multiple group indexes
    expect_equal(
        idd$group_index(c("TestGroup2", "TestGroup1", "TestGroup2")),
        c(2L, 1L, 2L)
    )

    # can stop when invalid group names are given
    expect_error(
        idd$group_index("WrongGroup"),
        class = "eplusr_error_invalid_group_name"
    )

    # can return an index of a single class
    expect_equal(idd$class_index("TestSlash"), 2L)
    expect_equal(idd$class_index("testslash"), 2L)

    # can return multiple class indexes
    expect_equal(
        idd$class_index(c("TestSlash", "TestSimple", "TestSimple")),
        c(2L, 1L, 1L)
    )

    # can group class index
    expect_equal(
        idd$class_index(by_group = TRUE),
        list(TestGroup1 = 1L, TestGroup2 = 2L)
    )

    # can stop when invalid class names are given
    expect_error(
        idd$class_index("WrongClass"),
        class = "eplusr_error_invalid_class_name"
    )

    expect_s3_class(idd$object_relation("TestSimple"), "IddRelation")
    expect_s3_class(idd$object_relation("TestSimple", "ref_to"), "IddRelation")
    expect_s3_class(idd$object_relation("TestSimple", "ref_by"), "IddRelation")

    # can return names of all required classes
    expect_equal(idd$required_class_name(), "TestSlash")

    # can return names of all unique-object classes
    expect_equal(idd$unique_class_name(), "TestSlash")

    # can return names of all extensible classes
    expect_equal(idd$extensible_class_name(), "TestSlash")

    # can return a single IddObject using class name
    expect_s3_class(idd$object("TestSimple"), "IddObject")
    expect_s3_class(idd$object("testsimple"), "IddObject")

    # can stop when invalid class names are given
    expect_error(
        idd$object("WrongClass"),
        class = "eplusr_error_invalid_class_name"
    )
    expect_s3_class(idd$object("TestSlash"), "IddObject")

    # can return when multiple class names are given
    expect_equal(
        idd$objects(c("TestSimple", "TestSlash")),
        list(
            TestSimple = idd$object("TestSimple"),
            TestSlash = idd$object("TestSlash")
        )
    )

    # can return all IddObjects in a group
    expect_type(idd$objects_in_group("TestGroup1"), "list")
    expect_equal(
        idd$objects_in_group("TestGroup1"),
        list(TestSimple = idd$object("TestSimple"))
    )

    # can stop when invalid group names are given
    expect_error(
        idd$objects_in_group("WrongGroup"),
        class = "eplusr_error_invalid_group_name"
    )

    # can stop when multiple group names are given
    expect_error(
        idd$objects_in_group(c("TestGroup1", "TestGroup2")),
        "Must have length 1"
    )
    expect_s3_class(idd$objects_in_group("TestGroup1")[[1L]], "IddObject")

    expect_type(idd$objects_in_relation("TestSimple", "ref_to"), "list")
    expect_equal(
        names(idd$objects_in_relation("TestSimple", "ref_to")),
        "TestSimple"
    )
    expect_type(idd$objects_in_relation("TestSimple", "ref_by"), "list")
    expect_equal(
        names(idd$objects_in_relation("TestSimple", "ref_by")),
        c("TestSimple", "TestSlash")
    )

    # can check if input is a valid group
    expect_false(idd$is_valid_group("WrongGroup"))
    expect_true(idd$is_valid_group("TestGroup1"))

    # can check if input is a valid class
    expect_false(idd$is_valid_class("WrongClass"))
    expect_true(idd$is_valid_class("TestSlash"))
    expect_true(idd$is_valid_class("testslash"))

    # can access classes case-insensitively
    expect_s3_class(idd$testslash, "IddObject")
    expect_s3_class(idd[["testslash"]], "IddObject")

    # can export IDD data in data.table format
    expect_equal(
        idd$to_table("TestSlash", all = TRUE),
        data.table(
            class = "TestSlash",
            index = 1:4,
            field = c(
                "Test Character Field 1",
                "Test Numeric Field 1",
                "Test Numeric Field 2",
                "Test Character Field 2"
            )
        )
    )
    expect_equal(
        idd$to_table("TestSlash"),
        data.table(
            class = "TestSlash",
            index = 1:3,
            field = c(
                "Test Character Field 1",
                "Test Numeric Field 1",
                "Test Numeric Field 2"
            )
        )
    )

    # can export IDD data in character format
    expect_equal(
        idd$to_string("TestSlash", all = TRUE),
        c(
            "TestSlash,",
            "    ,                        !- Test Character Field 1",
            "    ,                        !- Test Numeric Field 1 {m}",
            "    ,                        !- Test Numeric Field 2",
            "    ;                        !- Test Character Field 2"
        )
    )
    expect_equal(
        idd$to_string("TestSlash", all = TRUE, field = FALSE),
        c(
            "TestSlash,",
            "    ,",
            "    ,",
            "    ,",
            "    ;"
        )
    )

    # can print without error
    expect_output(idd$print())

    # private functions
    expect_equal(get_priv_env(idd)$idd_env(), get_priv_env(idd)$m_idd_env)

    # private functions
    expect_equal(get_priv_env(idd)$log_env(), get_priv_env(idd)$m_log)
})
# }}}

# Idd S3 methods {{{
test_that("Idd S3 methods", {
    skip_on_cran()
    expect_silent(idd <- use_idd(idftext("idd", "9.9.9")))
    expect_equal(idd$TestSlash, idd$object("TestSlash"))
    expect_equal(idd[["TestSlash"]], idd$object("TestSlash"))
    expect_null(idd$Missing)
    expect_null(idd[["Missing"]])
    expect_error(
        idd$Missing <- "a",
        "cannot add bindings to a locked environment"
    )
    expect_error(
        idd[["Missing"]] <- "a",
        "cannot add bindings to a locked environment"
    )

    expect_silent(idd <- use_idd(idftext("idd", "9.9.9")))
    expect_equal(idd$TestSlash, idd$object("TestSlash"))
    expect_equal(idd[["TestSlash"]], idd$object("TestSlash"))
    expect_null(idd$Missing)
    expect_null(idd[["Missing"]])

    expect_equal(capture.output(str(idd)), capture.output(print(idd)))
    expect_equal(
        format(idd),
        "<EnergyPlus IDD v9.9.9 (7c3bbe4830) with 2 classes>"
    )
    expect_equal(
        format(read_idd(
            "!IDD_Version 9.9.9\n\\group TestGroup\nTest,\nA1; \\note something"
        )),
        "<EnergyPlus IDD v9.9.9 with 1 class>"
    )

    # can check equality
    expect_false(idd == "a")
    expect_true(idd == idd)
    expect_true(idd != "a")
    expect_false(idd != idd)
})
# }}}

# Opt-in disk IDD cache {{{
test_that("opt-in disk IDD cache respects cache_idd option, invalidates cleanly, and falls back silently", {
    skip_on_cran()
    tmp_root <- tempfile("eplusr-idd-cache-test-")
    dir.create(tmp_root, recursive = TRUE)
    on.exit(unlink(tmp_root, recursive = TRUE), add = TRUE)

    cache_root <- file.path(tmp_root, "cache")
    env_cache_root <- file.path(tmp_root, "eplusr-cache")
    idd_path <- file.path(tmp_root, "custom.idd")
    writeLines(idftext("idd", "9.9.8"), idd_path)

    withr::local_envvar(c(
        R_USER_CACHE_DIR = cache_root,
        EPLUSR_CACHE_DIR = NA_character_
    ))
    on.exit(rm_global_cache("idd", "9.9.8"), add = TRUE)

    # 1. Default cache_idd = FALSE: zero files or directories created
    expect_false(eplusr_option("cache_idd"))
    rm_global_cache("idd", "9.9.8")
    idd_off <- with_silent(use_idd(idd_path))
    expect_s3_class(idd_off, "Idd")
    expect_false(dir.exists(cache_root))

    # 2. cache_idd = TRUE: writes compressed RDS on miss, hits cache on reload with truelength > 0
    with_option(list(cache_idd = TRUE, verbose_info = FALSE), {
        rm_global_cache("idd", "9.9.8")
        idd_fresh <- use_idd(idd_path)
        cache_files <- list.files(
            idd_cache_dir(),
            pattern = "\\.rds$",
            full.names = TRUE
        )
        expect_length(cache_files, 1L)

        # Verify cache hit skips parse_idd_file() completely
        rm_global_cache("idd", "9.9.8")
        idd_hit <- local({
            local_mocked_bindings(
                parse_idd_file = function(...) {
                    stop("parse_idd_file should not be called on cache hit")
                }
            )
            use_idd(idd_path)
        })
        expect_s3_class(idd_hit, "Idd")
        env_fresh <- get_priv_env(idd_fresh)$idd_env()
        env_hit <- get_priv_env(idd_hit)$idd_env()
        expect_equal(env_hit$group, env_fresh$group)
        expect_equal(env_hit$class, env_fresh$class)
        expect_equal(env_hit$field, env_fresh$field)
        expect_equal(env_hit$reference, env_fresh$reference)
        expect_gt(data.table::truelength(env_hit$group), 0L)
        expect_gt(data.table::truelength(env_hit$class), 0L)
        expect_gt(data.table::truelength(env_hit$field), 0L)
        expect_gt(data.table::truelength(env_hit$reference), 0L)

        # 3. EPLUSR_CACHE_DIR overrides R_USER_CACHE_DIR for IDD disk cache writes
        withr::with_envvar(c(EPLUSR_CACHE_DIR = env_cache_root), {
            rm_global_cache("idd", "9.9.8")
            expect_s3_class(use_idd(idd_path), "Idd")
            env_cache_files <- list.files(
                file.path(env_cache_root, "idd"),
                pattern = "\\.rds$",
                full.names = TRUE
            )
            expect_length(env_cache_files, 1L)
        })

        # 4. Invalidation on package version mismatch in cached payload
        payload <- readRDS(cache_files[[1L]])
        payload$meta$package_version <- "0.0.0-stale"
        saveRDS(payload, cache_files[[1L]])
        rm_global_cache("idd", "9.9.8")
        parsed_count <- 0L
        orig_parse <- parse_idd_file
        idd_ver_miss <- local({
            local_mocked_bindings(
                parse_idd_file = function(...) {
                    parsed_count <<- parsed_count + 1L
                    orig_parse(...)
                }
            )
            use_idd(idd_path)
        })
        expect_equal(parsed_count, 1L)
        expect_equal(idd_ver_miss$class_name(), idd_fresh$class_name())

        # 5. Invalidation when IDD file content/size/mtime changes
        writeLines(
            c(
                idftext("idd", "9.9.8"),
                "\nTestExtra,\n  A1; \\field Extra Field"
            ),
            idd_path
        )
        rm_global_cache("idd", "9.9.8")
        idd_mod <- use_idd(idd_path)
        expect_true("TestExtra" %in% idd_mod$class_name())

        # 6. Corrupted cache file falls back silently to fresh parse and heals cache
        writeBin(charToRaw("corrupted-not-an-rds-file"), cache_files[[1L]])
        rm_global_cache("idd", "9.9.8")
        expect_silent(idd_corr <- use_idd(idd_path))
        expect_true("TestExtra" %in% idd_corr$class_name())
        # Verify healed cache can be read back
        expect_true(is.list(readRDS(cache_files[[1L]])))

        # 7. Unwritable cache directory falls back silently without warning/error
        blocker <- file.path(tmp_root, "not_a_dir")
        writeLines("block", blocker)
        withr::with_envvar(
            c(R_USER_CACHE_DIR = blocker, EPLUSR_CACHE_DIR = NA_character_),
            {
                rm_global_cache("idd", "9.9.8")
                expect_silent(idd_unw <- use_idd(idd_path))
                expect_true("TestExtra" %in% idd_unw$class_name())
            }
        )
    })
})

test_that("use_idd() resolves partial EnergyPlus patches through synchronized discovery", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplusr-idd-allowlist-")
        old_idd <- list(
            `9.0.0` = .globals$idd[["9.0.0"]],
            `9.0.1` = .globals$idd[["9.0.1"]]
        )
        on.exit(
            {
                for (v in names(old_idd)) {
                    .globals$idd[[v]] <- old_idd[[v]]
                }
                unlink(base, recursive = TRUE, expand = FALSE)
            },
            add = TRUE
        )

        root_900 <- file.path(base, "r900")
        root_901 <- file.path(base, "r901")
        dir_900 <- fake_eplus_install(root_900, ver = "9.0.0")
        dir_901 <- fake_eplus_install(root_901, ver = "9.0.1")
        writeLines(idftext("idd", "9.0.0"), file.path(dir_900, "Energy+.idd"))
        writeLines(idftext("idd", "9.0.1"), file.path(dir_901, "Energy+.idd"))
        rm_global_cache("idd", c("9.0.0", "9.0.1"))

        # Switching discovery roots from 9.0.1 to 9.0.0 resolves 9.0.0 on the first call
        Sys.setenv(EPLUSR_EPLUS_DIRS = root_901, EPLUSR_STRICT = "true")
        expect_identical(as.character(eplus_config("9.0.1")$version), "9.0.1")
        Sys.setenv(EPLUSR_EPLUS_DIRS = root_900)
        idd_switched <- with_silent(use_idd("9.0"))
        expect_identical(idd_switched$version(), numeric_version("9.0.0"))

        # Allowlisted partial patch resolves without prior eplus_config()
        rm_global_cache("idd", c("9.0.0", "9.0.1"))
        rm_global_cache("eplus")
        Sys.setenv(
            EPLUSR_EPLUS_DIRS = root_900,
            EPLUSR_STRICT = "true",
            EPLUSR_EPLUS_VERSIONS = "9.0.0"
        )

        idd <- with_silent(use_idd("9.0"))
        expect_identical(idd$version(), numeric_version("9.0.0"))

        # With 9.0.0 already parsed and 9.0.1 installed/visible, use_idd("9.0")
        # resolves the newer 9.0.1 patch; standalone 9.0.0 still works under a
        # disjoint allowlist.
        Sys.unsetenv("EPLUSR_EPLUS_VERSIONS")
        Sys.setenv(EPLUSR_EPLUS_DIRS = root_901)
        idd_newer <- with_silent(use_idd("9.0"))
        expect_identical(idd_newer$version(), numeric_version("9.0.1"))

        rm_global_cache("idd", "9.0.1")
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "24.2.0")
        idd_standalone <- with_silent(use_idd("9.0"))
        expect_identical(idd_standalone$version(), numeric_version("9.0.0"))
    })
})
# }}}

# vim: set fdm=marker:
