test_that("run__output_profile() resolves presets, named vectors, aliases, and post-processor defaults", {
    # Named preset vectors resolve to their preset mode with expected defaults
    profiles <- c(full = "default", light = "minimal", thin = "bare")

    p_def <- run__output_profile(profiles["full"])
    expect_identical(p_def$mode, "default")
    expect_false(run__output_profile("default", readvars = FALSE)$readvars)

    p_min <- run__output_profile(profiles["light"])
    expect_identical(p_min$mode, "minimal")
    expect_identical(p_min$keep, c("sql", "err", "rdd", "mdd"))
    expect_true("Output EIO" %in% p_min$ep_fields)
    expect_false("eio" %in% p_min$file_keys)

    p_bare <- run__output_profile(profiles["thin"])
    expect_identical(p_bare$mode, "bare")
    expect_identical(p_bare$keep, c("sql", "err"))

    # Aliases and deduplication
    p_alias <- run__output_profile(c(
        "SQLite",
        "space_sizing",
        "plant_sizing",
        "plant_component_sizing",
        "sql"
    ))
    expect_identical(p_alias$keep, c("sql", "spsz", "psz"))
    expect_identical(p_alias$file_keys, c("sqlite", "spsz", "psz"))

    # Raw outputs (mtr, bnd) stay separate from post-processed outputs (meter, svg)
    p_mtr <- run__output_profile("mtr")
    expect_false(p_mtr$readvars)
    expect_identical(p_mtr$file_keys, "mtr")

    p_meter <- run__output_profile("meter")
    expect_true(p_meter$readvars)
    expect_identical(p_meter$file_keys, "meter")

    p_bnd <- run__output_profile("bnd")
    expect_false(p_bnd$hvac_diagram)
    expect_identical(p_bnd$file_keys, "bnd")

    p_svg <- run__output_profile("svg")
    expect_true(p_svg$hvac_diagram)
    expect_identical(p_svg$ep_fields, "Output BND")
    expect_identical(p_svg$file_keys, "svg")

    p_rva <- run__output_profile("rvaudit")
    expect_true(p_rva$readvars)
    expect_identical(p_rva$ep_fields, c("Output ESO", "Output MTR"))
    expect_identical(p_rva$file_keys, "rvaudit")

    # Explicit readvars = TRUE override keeps CSV outputs
    p_min_rv <- run__output_profile("minimal", readvars = TRUE)
    expect_true(p_min_rv$readvars)
    expect_true(all(c("variable", "meter") %in% p_min_rv$file_keys))

    # Every output key in get_eplus_output_name() must map to RUN__OUTPUT_SPECS
    expect_true(setequal(
        names(get_eplus_output_name("model", "C")),
        unique(unlist(lapply(RUN__OUTPUT_SPECS, "[[", "file_keys")))
    ))

    # Validation errors: one representative case per validation branch
    for (bad in list(
        character(),
        "",
        "tarcog",
        c("minimal", "eio")
    )) {
        expect_error(
            run__output_profile(bad),
            class = "eplusr_error_invalid_output_profile"
        )
    }
})

test_that("run__configure_idf_output() configures v9.4+ switches without mutating caller Idf", {
    skip_on_cran()

    idf <- empty_idf(LATEST_EPLUS_VER)

    # "minimal" adds SQLite, VariableDictionary, and OutputControl:Files (with Output EIO = Yes for InitializationSummary)
    idf_min <- run__configure_idf_output(idf, run__output_profile("minimal"))
    expect_false(idf$is_valid_class("OutputControl:Files"))
    expect_false(idf$is_valid_class("Output:SQLite"))
    expect_true(idf_min$is_valid_class("Output:SQLite"))
    expect_true(idf_min$is_valid_class("Output:VariableDictionary"))
    vals_min <- idf_min$object_unique("OutputControl:Files")$value(all = TRUE)
    yes_min <- c("Output SQLite", "Output EIO", "Output RDD", "Output MDD")
    expect_identical(unname(unlist(vals_min[yes_min])), rep("Yes", 4L))
    other_min <- setdiff(names(vals_min), yes_min)
    expect_true(all(unlist(vals_min[other_min]) == "No"))

    # "bare" turns off RDD and MDD while keeping Output SQLite and Output EIO enabled
    idf_bare <- run__configure_idf_output(idf_min, run__output_profile("bare"))
    vals_bare <- idf_bare$object_unique("OutputControl:Files")$value(all = TRUE)
    expect_identical(
        unname(unlist(vals_bare[c(
            "Output SQLite",
            "Output EIO",
            "Output RDD",
            "Output MDD"
        )])),
        c("Yes", "Yes", "No", "No")
    )

    # Custom profile without sql turns off Output SQLite and Output EIO
    idf_err <- run__configure_idf_output(idf_min, run__output_profile("err"))
    vals_err <- idf_err$object_unique("OutputControl:Files")$value(all = TRUE)
    expect_identical(
        unname(unlist(vals_err[c("Output SQLite", "Output EIO")])),
        c("No", "No")
    )

    # "default" leaves IDF untouched
    idf_def <- run__configure_idf_output(idf, run__output_profile("default"))
    expect_false(isTRUE(attr(idf_def, "output_modified")))
    expect_false(idf_def$is_valid_class("OutputControl:Files"))

    # < v9.4 never adds OutputControl:Files and aligns Output:SQLite / VariableDictionary
    idf_pre94 <- run__configure_idf_output(
        idf,
        run__output_profile("minimal"),
        eplus_ver = "9.3.0"
    )
    expect_false(idf_pre94$is_valid_class("OutputControl:Files"))
    expect_true(idf_pre94$is_valid_class("Output:SQLite"))
    expect_true(idf_pre94$is_valid_class("Output:VariableDictionary"))

    idf_nosql <- run__configure_idf_output(
        idf_pre94,
        run__output_profile(c("err", "eio")),
        eplus_ver = "9.3.0"
    )
    expect_false(idf_nosql$is_valid_class("Output:SQLite"))

    # < v9.4 parity for sqlite_err: keep/add Output:SQLite so Sqlite.err is emitted
    idf_sqlerr93 <- run__configure_idf_output(
        idf,
        run__output_profile("sqlite_err"),
        eplus_ver = "9.3.0"
    )
    expect_true(idf_sqlerr93$is_valid_class("Output:SQLite"))
})

test_that("run__apply_output_profile() resolves explicit IDD paths and aborts on missing inputs", {
    skip_on_cran()

    root <- tempfile("eplus-out-apply-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    prof_min <- run__output_profile("minimal")

    # Missing simulation IDF aborts clearly
    expect_error(
        run__apply_output_profile(list(
            output_profile = prof_min,
            cmd = list(idf = file.path(root, "missing.idf"))
        )),
        class = "eplusr_error_output_profile_apply"
    )

    idf_path <- file.path(root, "model.idf")
    empty_idf(LATEST_EPLUS_VER)$save(idf_path, overwrite = TRUE)

    # Unresolvable IDD aborts clearly
    expect_error(
        run__apply_output_profile(list(
            output_profile = prof_min,
            idd = NULL,
            eplus_ver = "99.9.9",
            cmd = list(idf = idf_path, energyplus = NULL)
        )),
        class = "eplusr_error_output_profile_apply"
    )

    # Explicit IDD file path is used when provided
    idd_path <- if (is_avail_eplus(LATEST_EPLUS_VER)) {
        path_eplus(LATEST_EPLUS_VER, "Energy+.idd")
    } else {
        use_idd(LATEST_EPLUS_VER)$path()
    }
    skip_if(
        is.null(idd_path) || !file.exists(idd_path),
        "No usable IDD file on disk."
    )
    pipe <- list(
        output_profile = prof_min,
        idd = idd_path,
        eplus_ver = "99.9.9",
        cmd = list(idf = idf_path, model = idf_path, energyplus = NULL)
    )
    expect_true(run__apply_output_profile(pipe))
    written <- with_silent(read_idf(idf_path, idd = idd_path))
    expect_true(written$is_valid_class("OutputControl:Files"))
})
