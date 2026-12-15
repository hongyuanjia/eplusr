test_that("Assertion functions", {
    expect_equal(convert_to_eplus_ver(8), numeric_version("8.0.0"))
    expect_equal(
        convert_to_eplus_ver(c("8", "9"), max = TRUE),
        numeric_version(c("8.0.0", "9.0.1"))
    )
    expect_equal(
        convert_to_eplus_ver(c("8", "9"), max = FALSE),
        list(numeric_version(c("8.0.0")), numeric_version(c("9.0.0", "9.0.1")))
    )

    expect_equal(convert_to_idd_ver("8"), numeric_version("8.0.0"))
    expect_equal(
        convert_to_idd_ver(c("8", "9"), max = TRUE),
        numeric_version(c("8.0.0", "9.0.1"))
    )
    expect_equal(
        convert_to_idd_ver(c("8", "9"), max = FALSE),
        list(numeric_version(c("8.0.0")), numeric_version(c("9.0.0", "9.0.1")))
    )

    expect_false(is_eplus_ver("a"))
    expect_true(is_eplus_ver("8"))
    expect_true(is_eplus_ver("8.5"))
    expect_true(is_eplus_ver("latest"))
    expect_false(is_eplus_ver("latest", strict = TRUE))
    expect_false(is_eplus_ver("8.8.8"))

    expect_false(is_idd_ver("a"))
    expect_true(is_idd_ver("8"))
    expect_true(is_idd_ver("8.5"))
    expect_true(is_idd_ver("latest"))
    expect_false(is_idd_ver("latest", strict = TRUE))
    expect_false(is_idd_ver("8.8.8"))

    expect_false(is_eplus_path(tempfile()))
    expect_true({
        file.create(file.path(tempdir(), "Energy+.idd"))
        file.create(file.path(tempdir(), "energyplus"))
        file.create(file.path(tempdir(), "energyplus.exe"))
        is_eplus_path(tempdir())
    })
    unlink(
        file.path(
            tempdir(),
            c("Energy+.idd", "energyplus", "energyplus.exe")
        ),
        expand = FALSE
    )

    expect_error(assert_same_len(1:5, 1))
    expect_equal(assert_same_len(1:5, 1:5), 1:5)

    expect_true(in_range(1, ranger(1, TRUE, 2, FALSE)))
    expect_false(in_range(1, ranger(1, FALSE, 2, FALSE)))
    expect_false(in_range(1, ranger(1, FALSE, 2, TRUE)))

    expect_true(has_names(c(a = 1), "a"))
    expect_false(has_names(c(a = 1), "b"))
    expect_true(has_names(c(a = 1, b = 2), "a"))
    expect_equal(has_names(c(a = 1, b = 2), c("b", "c")), c(TRUE, FALSE))

    expect_true(has_ext(tempfile(fileext = ".idf"), "idf"))
    expect_false(has_ext(tempfile(fileext = ".idf"), "epw"))

    expect_true(is_epwdate(epw_date(1)))
    expect_false(is_epwdate(epw_date(-1)))

    expect_type(is_windows(), "logical")
    expect_type(is_linux(), "logical")
    expect_type(is_macos(), "logical")

    skip_on_cran()
    expect_false(is_idd(1))
    expect_true(is_idd(use_idd(LATEST_EPLUS_VER, download = "auto")))

    expect_false(is_idf(1))
    expect_true(is_idf(read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))))

    expect_false(is_iddobject(1))
    expect_true(is_iddobject(use_idd(LATEST_EPLUS_VER)$Version))

    expect_false(is_idfobject(1))
    expect_true(is_idfobject(
        read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        ))$Version
    ))

    expect_false(is_epw(1))

    expect_true(is_rdd(structure(data.table(), class = "RddFile")))
    expect_true(is_mdd(structure(data.table(), class = "MddFile")))
})

test_that("parse_eplus_ver() parses, normalizes, and validates exact EnergyPlus versions", {
    # Valid character & numeric_version inputs: trimming, leading-zero
    # normalization, deduplication preserving first-seen order
    expect_identical(parse_eplus_ver("25.1.0"), "25.1.0")
    expect_identical(
        parse_eplus_ver(c(" 25.1.0 ", "24.2.0", "025.01.00")),
        c("25.1.0", "24.2.0")
    )
    expect_identical(
        parse_eplus_ver(numeric_version(c("24.2.0", "25.1.0", "24.2.0"))),
        c("24.2.0", "25.1.0")
    )

    # Unknown versions rejected unless registered in the current session
    expect_error(
        parse_eplus_ver("999.0.0"),
        class = "eplusr_error_invalid_eplus_versions"
    )
    with_clean_eplus_cache({
        custom_dir <- fake_eplus_install(
            tempfile("custom-eplus-"),
            ver = "99.1.0"
        )
        on.exit(
            unlink(dirname(custom_dir), recursive = TRUE, expand = FALSE),
            add = TRUE
        )
        suppressMessages(use_eplus(custom_dir))
        expect_identical(parse_eplus_ver("99.1.0"), "99.1.0")
        expect_true(is_eplus_ver("99.1.0", strict = TRUE, exact = TRUE))
    })

    # Rejections: one representative per distinct guard/branch
    expect_error(
        parse_eplus_ver("25.1"),
        class = "eplusr_error_invalid_eplus_versions"
    )
    expect_error(
        parse_eplus_ver("25.1.0.0"),
        class = "eplusr_error_invalid_eplus_versions"
    )
    expect_error(
        parse_eplus_ver("25.1-0"),
        class = "eplusr_error_invalid_eplus_versions"
    )
    expect_error(
        parse_eplus_ver("latest"),
        class = "eplusr_error_invalid_eplus_versions"
    )
    expect_no_warning(expect_error(
        parse_eplus_ver("2147483648.0.0"),
        class = "eplusr_error_invalid_eplus_versions"
    ))
    expect_error(
        parse_eplus_ver(25.1),
        class = "eplusr_error_invalid_eplus_versions"
    )
    expect_error(
        parse_eplus_ver(numeric_version("25.1")),
        class = "eplusr_error_invalid_eplus_versions"
    )
    expect_error(
        parse_eplus_ver(c("25.1.0", NA_character_)),
        class = "eplusr_error_invalid_eplus_versions"
    )
    expect_error(
        parse_eplus_ver(character()),
        class = "eplusr_error_invalid_eplus_versions"
    )
    expect_error(
        parse_eplus_ver(list("25.1.0")),
        class = "eplusr_error_invalid_eplus_versions"
    )
})

test_that("is_eplus_ver() supports exact = TRUE for strict three-segment checks", {
    expect_identical(
        is_eplus_ver(
            c(
                "25.1.0",
                "025.01.00",
                "25.1",
                "25.1.0.0",
                "25.1-0",
                " 25.1.0 ",
                "latest",
                "999.0.0",
                NA_character_
            ),
            exact = TRUE
        ),
        c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
    )
    expect_no_warning(expect_false(is_eplus_ver(
        "2147483648.0.0",
        exact = TRUE
    )))
    expect_identical(
        is_eplus_ver(numeric_version(c("25.1.0", "25.1")), exact = TRUE),
        c(TRUE, FALSE)
    )
    expect_identical(is_eplus_ver(c(8, 25.1), exact = TRUE), c(FALSE, FALSE))
    expect_false(is_eplus_ver(NA, exact = TRUE))
    expect_identical(is_eplus_ver(character(), exact = TRUE), logical())
    expect_identical(is_eplus_ver(NULL, exact = TRUE), logical())

    expect_error(is_eplus_ver("25.1.0", strict = "no"), "logical flag")
    expect_error(is_eplus_ver("25.1.0", exact = 1L), "logical flag")
})
