test_that("eplusr_option()", {
    expect_error(eplusr_option(validate = TRUE), "Must be a subset")
    expect_error(eplusr_option(validate_level = "wrong"), "Must be element")
    expect_error(eplusr_option(view_in_ip = 1), "Must be of type")

    expect_equal(
        eplusr_option(validate_level = custom_validate(required_object = TRUE)),
        list(validate_level = custom_validate(required_object = TRUE))
    )
    expect_equal(
        eplusr_option(validate_level = "final"),
        list(validate_level = "final")
    )
    expect_equal(eplusr_option(view_in_ip = FALSE), list(view_in_ip = FALSE))
    expect_equal(
        eplusr_option(save_format = "asis"),
        list(save_format = "asis")
    )
    expect_equal(eplusr_option(num_parallel = 8L), list(num_parallel = 8L))
    expect_equal(eplusr_option(verbose_info = TRUE), list(verbose_info = TRUE))
    expect_false(eplusr_option("cache_idd"))
    expect_error(eplusr_option(cache_idd = 1), "Must be of type")
    expect_equal(eplusr_option(cache_idd = TRUE), list(cache_idd = TRUE))
    expect_equal(eplusr_option(cache_idd = FALSE), list(cache_idd = FALSE))
    expect_warning(
        opt <- eplusr_option(autocomplete = FALSE),
        "deprecated.*0\\.20\\.0.*enabled all the time",
        class = "eplusr_warning_deprecated_option"
    )
    expect_equal(opt, list(autocomplete = TRUE))

    expect_equal(
        eplusr_option(),
        list(
            cache_idd = FALSE,
            num_parallel = 8L,
            save_format = "asis",
            validate_level = "final",
            verbose_info = TRUE,
            view_in_ip = FALSE
        )
    )

    expect_true(with_option(list(cache_idd = TRUE), eplusr_option("cache_idd")))
    expect_false(eplusr_option("cache_idd"))

    expect_false(with_option(
        list(verbose_info = FALSE),
        eplusr_option("verbose_info")
    ))
    expect_false(with_silent(eplusr_option("verbose_info")))
    expect_message(with_verbose(verbose_info("a")), "a")
    expect_equal(without_checking(eplusr_option("validate_level")), "none")
    expect_warning(
        res <- with_speed(eplusr_option("validate_level")),
        "deprecated.*0\\.20\\.0.*without_checking\\(\\)",
        class = "eplusr_warning_deprecated_fun"
    )
    expect_equal(res, "none")
})

# vim: set fdm=marker:
