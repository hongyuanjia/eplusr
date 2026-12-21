test_that("Utility functions", {
    expect_equal(NULL %||% 1, 1)
    expect_equal(1 %||% 2, 1)

    expect_equal(collapse_chr(1:3), "'1', '2' and '3'")
    expect_equal(collapse_chr(1:3, out = NULL), "1, 2 and 3")
    expect_equal(collapse_chr(1, out = NULL), "1")
    expect_equal(collapse_chr(1:3, or = NULL), "'1', '2', '3'")
    expect_equal(collapse_chr(1:3, or = TRUE), "'1', '2' or '3'")

    expect_equal(surround(1:3), c("'1'", "'2'", "'3'"))
    expect_equal(surround(1:3, out = NULL), as.character(1:3))

    expect_null(rpad(NULL))
    expect_equal(rpad(c(1, 10)), c("1 ", "10"))
    expect_equal(rpad(c(1, 10), width = 3), c("1  ", "10 "))

    expect_null(lpad(NULL))
    expect_equal(lpad(c(1, 10)), c(" 1", "10"))
    expect_equal(lpad(c(1, 10), width = 3), c("  1", " 10"))

    expect_equal(format_truncated_lines(letters[1:3], max = 3L), letters[1:3])
    expect_equal(
        format_truncated_lines(letters[1:4], max = 3L),
        c("a", "b", "c", "... and 1 more.")
    )
    expect_equal(
        format_truncated_lines(letters[1:4], max = 2L, more = "etc"),
        c("a", "b", "etc")
    )
    expect_equal(
        format_indexed_lines(c("case_a", "case_b"), max = 1L),
        c("[1]: case_a", "... and 1 more.")
    )

    expect_error(
        read_lines(NULL),
        "Failed to read input file",
        "eplusr_error_read_lines"
    )
    expect_equal(
        read_lines("a\n b \n c \n"),
        data.table(line = 1:3, string = c("a", "b", "c"))
    )

    f <- tempfile()
    expect_silent(write_lines(read_lines("a\nb"), f))
    expect_equal(read_lines(f), data.table(line = 1:2, string = c("a", "b")))
    expect_silent(write_lines(c("a", "b"), f))
    expect_equal(read_lines(f), data.table(line = 1:2, string = c("a", "b")))
    expect_silent(write_lines(c("c", "d"), f, append = TRUE))
    expect_equal(
        read_lines(f),
        data.table(line = 1:4, string = c("a", "b", "c", "d"))
    )
    expect_error(write_lines(1:3, f), "Must be of type 'character'")

    expect_equal(
        underscore_name(
            read_lines(test_path("file/latin1"), encoding = "Latin-1")$string
        )[1],
        "N13_field_Young_s_modulus"
    )

    expect_equal(standardize_ver("latest"), numeric_version(LATEST_EPLUS_VER))
    expect_equal(
        standardize_ver("latest", strict = TRUE),
        numeric_version(NA_character_, strict = FALSE)
    )
    expect_equal(
        standardize_ver(c(1, 1.1)),
        numeric_version(c("1.0.0", "1.1.0"))
    )
    expect_equal(
        standardize_ver(c(1, 1.1), complete = FALSE),
        numeric_version(c("1.0", "1.1"))
    )
    expect_equal(
        standardize_ver(c("1.0", "1.1.0.01")),
        numeric_version(c("1.0.0", "1.1.0"))
    )
    expect_equal(
        standardize_ver(c("1.0", "1.1.0.01"), complete = FALSE),
        numeric_version(c("1.0", "1.1.0"))
    )

    expect_error(match_minor_ver("1"), "numeric_version")
    expect_error(match_minor_ver(numeric_version(c("1", "2"))), "length 1")
    expect_equal(
        match_minor_ver(numeric_version("0.0"), NULL),
        numeric_version(NA_character_, strict = FALSE)
    )
    expect_equal(
        match_minor_ver(numeric_version("0.0"), ALL_IDD_VER),
        numeric_version(NA_character_, strict = FALSE)
    )
    expect_equal(
        match_minor_ver(numeric_version("9.1"), ALL_IDD_VER),
        numeric_version("9.1.0")
    )
    expect_equal(
        match_minor_ver(numeric_version("9.0"), ALL_IDD_VER),
        numeric_version("9.0.1")
    )
    expect_equal(
        match_minor_ver(
            numeric_version("9.0"),
            ALL_EPLUS_VER,
            max = FALSE,
            verbose = FALSE
        ),
        numeric_version(c("9.0.0", "9.0.1"))
    )
    expect_equal(
        match_minor_ver(numeric_version("9.0.1"), ALL_EPLUS_VER),
        numeric_version("9.0.1")
    )

    expect_equal(vec_depth(NULL), 0L)
    expect_equal(vec_depth(character()), 1L)
    expect_equal(vec_depth(list()), 1L)
    expect_equal(vec_depth(list(list())), 2L)
    expect_equal(vec_depth(list(list(NULL))), 2L)
    expect_equal(vec_depth(list(list(1))), 3L)
    expect_error(vec_depth(environment()), "must be a vector")

    expect_equal(vlapply(1:3, is.integer), rep(TRUE, 3L))
    expect_equal(
        vlapply(setNames(1:3, c("a", "b", "c")), is.integer),
        setNames(rep(TRUE, 3L), c("a", "b", "c"))
    )
    expect_equal(
        vlapply(setNames(1:3, c("a", "b", "c")), is.integer, use.names = FALSE),
        rep(TRUE, 3L)
    )

    expect_equal(viapply(1:3, length), rep(1L, 3L))
    expect_equal(
        viapply(setNames(1:3, c("a", "b", "c")), length),
        setNames(rep(1L, 3L), c("a", "b", "c"))
    )
    expect_equal(
        viapply(setNames(1:3, c("a", "b", "c")), length, use.names = FALSE),
        rep(1L, 3L)
    )

    expect_equal(vcapply(1:3, paste), as.character(1:3))
    expect_equal(
        vcapply(setNames(1:3, c("a", "b", "c")), paste),
        setNames(as.character(1:3), c("a", "b", "c"))
    )
    expect_equal(
        vcapply(setNames(1:3, c("a", "b", "c")), paste, use.names = FALSE),
        as.character(1:3)
    )

    expect_equal(apply2(1:3, 4:6, "+"), list(5L, 7L, 9L))
    expect_equal(apply2_int(1:3, 4:6, "+"), c(5L, 7L, 9L))
    expect_equal(apply2_lgl(1:3, 4:6, ">"), rep(FALSE, 3L))
    expect_equal(apply2_chr(1:3, 4:6, paste0), c("14", "25", "36"))

    expect_equal(underscore_name("Class Name"), "Class_Name")
    expect_equal(underscore_name("Class:Name"), "Class_Name")
    expect_equal(lower_name("Class:Name"), "class_name")
    expect_equal(lower_name("Class Name"), "class_name")

    expect_equal(
        make_filename(c("<a?:\\>", "<a?:\\>")),
        c("_a____", "_a_____1")
    )
    expect_equal(
        make_filename(c("<a?:\\>", "<a?:\\>"), unique = FALSE),
        c("_a____", "_a____")
    )

    expect_equal(names2(1:3), rep(NA_character_, 3))
    expect_equal(names2(c(a = 1, 2)), c("a", NA_character_))

    expect_message(inform("a"), "a")
    msg <- catch_cnd(inform("a", "b", class = "notice"))
    expect_equal(conditionMessage(msg), "ab")
    expect_s3_class(msg, "eplusr_message")
    expect_s3_class(msg, "eplusr_message_notice")
    expect_s3_class(msg, "message")

    expect_equal(each_length(list(1, 2:3)), c(1L, 2L))

    expect_equal(
        ranger()[],
        list(
            minimum = -Inf,
            lower_incbounds = FALSE,
            maximum = Inf,
            upper_incbounds = FALSE
        )
    )
    expect_equal(format(ranger()), "(-Inf, Inf)")
    expect_equal(
        ranger(1, TRUE)[],
        list(
            minimum = 1,
            lower_incbounds = TRUE,
            maximum = Inf,
            upper_incbounds = FALSE
        )
    )
    expect_equal(format(ranger(1, TRUE)), "[1, Inf)")

    expect_equal(fmt_dbl(1.111), "1.11")
    expect_equal(fmt_dbl(1.111, 1), "1.1")
    expect_equal(fmt_int(1), "1.0")
    expect_equal(fmt_int(1, 0), "1")

    expect_equal(wday(as.Date("2020-01-01")), 3L)
    expect_equal(
        as.character(wday(as.Date("2020-01-01"), label = TRUE)),
        "Wednesday"
    )

    expect_equal(match_in_vec("a", LETTERS), 1L)
    expect_equal(match_in_vec("a", LETTERS, "aa"), 1L)
    expect_equal(match_in_vec("a", LETTERS, "aa", label = TRUE), "A")
    expect_equal(match_in_vec("aa", LETTERS, "aa", label = TRUE), "A")

    expect_warning(warn("a"), "a", class = "eplusr_warning")

    cnd <- catch_cnd(warn("a {b}", class = "empty", value = 1L))
    expect_equal(conditionMessage(cnd), "a {b}")
    expect_equal(cnd$value, 1L)
    expect_s3_class(cnd, "eplusr_warning")
    expect_s3_class(cnd, "eplusr_warning_empty")
    expect_s3_class(cnd, "warning")

    expect_silent(
        withCallingHandlers(
            warn("a"),
            warning = function(w) invokeRestart("muffleWarning")
        )
    )

    cnd <- catch_cnd(abort("a {b}", class = "empty", value = 1L, call = NULL))
    expect_equal(conditionMessage(cnd), "a {b}")
    expect_equal(cnd$value, 1L)
    expect_s3_class(cnd, "eplusr_error")
    expect_s3_class(cnd, "eplusr_error_empty")
    expect_s3_class(cnd, "error")
})

test_that("add_joined_cols() edge cases and unique_key fast path", {
    skip_on_cran()
    base <- data.table(
        id = c(1L, 2L, 3L),
        sub = c("a", "b", "c"),
        val = c(10.5, 20.5, 30.5),
        lbl = c("x", "y", "z"),
        lst = list(1:2, 3:4, 5:6)
    )

    # single-key: missing keys, named on & cols, in-place mutation, unique_key = FALSE/TRUE
    dt1 <- data.table(k = c(3L, 99L, 1L, NA_integer_))
    res1 <- add_joined_cols(
        base,
        dt1,
        on = c(k = "id"),
        cols = c(v = "val", "lbl")
    )
    expect_identical(res1, dt1)
    expect_equal(dt1$v, c(30.5, NA_real_, 10.5, NA_real_))
    expect_equal(dt1$lbl, c("z", NA_character_, "x", NA_character_))

    dt2 <- data.table(k = c(3L, 99L, 1L, NA_integer_))
    res2 <- add_joined_cols(
        base,
        dt2,
        on = c(k = "id"),
        cols = c(v = "val", "lbl"),
        unique_key = TRUE
    )
    expect_identical(res2, dt2)
    expect_equal(dt2, dt1)

    # single list column with missing key and 0-row dt
    dt_lst <- data.table(id = c(2L, 99L))
    add_joined_cols(base, dt_lst, on = "id", cols = "lst", unique_key = TRUE)
    expect_equal(dt_lst$lst, list(3:4, NULL))

    dt_empty <- data.table(id = integer(0L))
    add_joined_cols(
        base,
        dt_empty,
        on = "id",
        cols = c("val", "lbl", "lst"),
        unique_key = TRUE
    )
    expect_equal(nrow(dt_empty), 0L)
    expect_type(dt_empty$val, "double")
    expect_type(dt_empty$lbl, "character")
    expect_type(dt_empty$lst, "list")

    # multi-key: partially named on & cols, missing keys, unique_key = FALSE/TRUE
    dt_m1 <- data.table(k1 = c(2L, 1L, 2L, 4L), sub = c("b", "a", "z", "b"))
    add_joined_cols(
        base,
        dt_m1,
        on = c(k1 = "id", "sub"),
        cols = c(v = "val", "lbl")
    )
    expect_equal(dt_m1$v, c(20.5, 10.5, NA_real_, NA_real_))
    expect_equal(dt_m1$lbl, c("y", "x", NA_character_, NA_character_))

    dt_m2 <- data.table(k1 = c(2L, 1L, 2L, 4L), sub = c("b", "a", "z", "b"))
    expect_no_warning(
        add_joined_cols(
            base,
            dt_m2,
            on = c(k1 = "id", "sub"),
            cols = c(v = "val", "lbl"),
            unique_key = TRUE
        )
    )
    expect_equal(dt_m2, dt_m1)

    # duplicate keys in base: non-matched duplicates keep exact fallback parity
    base_dup <- data.table(
        id = c(1L, 1L, 2L, 3L),
        sub = c("a", "a", "b", "c"),
        val = c(1, 2, 3, 4)
    )
    dt_dup1 <- data.table(id = c(2L, 99L, 3L))
    add_joined_cols(base_dup, dt_dup1, on = "id", cols = "val")
    expect_equal(dt_dup1$val, c(3, NA_real_, 4))

    dt_dup_m <- data.table(id = c(2L, 3L, 9L), sub = c("b", "c", "x"))
    add_joined_cols(base_dup, dt_dup_m, on = c("id", "sub"), cols = "val")
    expect_equal(dt_dup_m$val, c(3, 4, NA_real_))

    # duplicate keys with unique_key = TRUE takes first match via fmatch
    dt_first <- data.table(id = c(1L, 2L, 99L))
    add_joined_cols(
        base_dup,
        dt_first,
        on = "id",
        cols = "val",
        unique_key = TRUE
    )
    expect_equal(dt_first$val, c(1, 3, NA_real_))

    # does not attach secondary index onto base
    base_clean <- data.table(id = 1:5, val = letters[1:5])
    dt_clean <- data.table(id = c(5L, 2L))
    add_joined_cols(
        base_clean,
        dt_clean,
        on = "id",
        cols = "val",
        unique_key = TRUE
    )
    expect_null(attr(base_clean, "index"))
})

test_that("log_reorder() uses compact vectorized order state without data.table index", {
    skip_on_cran()
    log <- new.env(parent = emptyenv())
    log$order <- log_init_order(1:5)
    log_reorder(log, c(4L, 1L))
    expect_s3_class(log$order, "idf_order")
    expect_equal(log_order_dt(log)$object_rank, c(4L, 2L, 3L, 1L, 5L))

    # empty / unmatched id is a safe no-op
    log_reorder(log, integer(0L))
    expect_equal(log_order_dt(log)$object_rank, c(4L, 2L, 3L, 1L, 5L))
    log_reorder(log, 99L)
    expect_equal(log_order_dt(log)$object_rank, c(4L, 2L, 3L, 1L, 5L))
})

# vim: set fdm=marker:
