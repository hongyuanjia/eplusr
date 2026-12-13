test_that("run__output_profile() resolves presets, named vectors, aliases, and post-processor defaults", {
    # Named preset vectors must resolve to their preset mode rather than falling through to "bare"
    profiles <- c(full = "default", light = "minimal", thin = "bare")

    p_def <- run__output_profile(profiles["full"])
    expect_identical(p_def$mode, "default")
    expect_true(p_def$readvars)
    expect_true(p_def$hvac_diagram)
    expect_false(run__output_profile("default", readvars = FALSE)$readvars)

    p_min <- run__output_profile(profiles["light"])
    expect_identical(p_min$mode, "minimal")
    expect_identical(p_min$keep, c("sql", "err", "rdd", "mdd"))
    expect_false(p_min$readvars)
    expect_false(p_min$hvac_diagram)
    expect_true("Output EIO" %in% p_min$ep_fields)
    expect_false("eio" %in% p_min$file_keys)

    p_bare <- run__output_profile(profiles["thin"])
    expect_identical(p_bare$mode, "bare")
    expect_identical(p_bare$keep, c("sql", "err"))
    expect_true("Output EIO" %in% p_bare$ep_fields)
    expect_false("eio" %in% p_bare$file_keys)

    # Already-parsed profiles are returned directly without re-parsing
    expect_identical(run__output_profile(p_min), p_min)
    expect_identical(run__output_profile(p_min, readvars = FALSE), p_min)
    expect_true(run__output_profile(p_min, readvars = TRUE)$readvars)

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

    # Explicit readvars = TRUE override keeps CSV outputs
    p_min_rv <- run__output_profile("minimal", readvars = TRUE)
    expect_true(p_min_rv$readvars)
    expect_true(all(c("variable", "meter") %in% p_min_rv$file_keys))

    # Validation errors including unimplemented tarcog
    for (bad in list(
        character(),
        NA_character_,
        "",
        1L,
        "tarcog",
        "not_a_type",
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
})
