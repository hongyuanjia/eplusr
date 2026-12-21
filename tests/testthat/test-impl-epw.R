# Epw Header {{{
test_that("Epw Header", {
    skip_on_cran()
    # IDD
    expect_s3_class(idd <- get_epw_idd("before_2021"), "Idd")
    idd_env <- get_priv_env(idd)$idd_env()

    # PARSE {{{
    expect_error(
        parse_epw_header(idd_env, "Wrong\n"),
        class = "eplusr_error_parse_epw_header_name"
    )
    expect_error(
        parse_epw_header(idd_env, "LOCATION,;;\n"),
        class = "eplusr_error_parse_epw_header_line"
    )
    expect_error(
        parse_epw_header(idd_env, paste0("LOCATION", strrep(",", 11), "\n")),
        class = "eplusr_error_parse_epw_header_field"
    )

    # can stop if missing header
    expect_s3_class(
        err <- catch_cnd(parse_epw_header(idd_env, "LOCATION\n")),
        "eplusr_error_validity_check"
    )
    expect_equal(
        err$data$missing_object,
        c(
            "DESIGN CONDITIONS",
            "TYPICAL/EXTREME PERIODS",
            "GROUND TEMPERATURES",
            "HOLIDAYS/DAYLIGHT SAVINGS",
            "COMMENTS 1",
            "COMMENTS 2",
            "DATA PERIODS"
        )
    )

    # can stop if invalid type
    expect_s3_class(
        err <- catch_cnd(parse_epw_header(idd_env, "DESIGN CONDITIONS,a\n")),
        "eplusr_error_validity_check"
    )
    expect_equal(err$data$invalid_numeric$class_name, "DESIGN CONDITIONS")
    expect_equal(err$data$invalid_numeric$field_index, 1L)

    # can fill "0" for empty headers
    expect_type(
        type = "list",
        h <- parse_epw_header(
            idd_env,
            "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1,Allowed; comment
            COMMENTS 2
            DATA PERIODS,1,1, Data, Friday, 2016/01/01, 2016/12/31
            "
        )
    )
    expect_equal(h$value[object_id %in% c(2, 3, 4), value_num], rep(0, 3))
    expect_equal(
        h$value[object_id %in% c(6, 7), value_chr],
        c("Allowed; comment", NA_character_)
    )

    # can fix mismatched extensible group and value of number field
    suppressWarnings(expect_warning(
        {
            DC <- function(n = 1, m = n) {
                htg <- c("heating", 1:15)
                clg <- c("cooling", 1:32)
                ext <- c("extremes", 1:16)
                grp <- paste0(rep(c(htg, clg, ext), m), collapse = ",")
                paste(
                    "DESIGN CONDITIONS",
                    n,
                    "src",
                    "",
                    grp,
                    sep = ",",
                    collapse = ","
                )
            }

            h <- parse_epw_header(
                idd_env,
                paste0(
                    "
                LOCATION,city,state,country,type,wmo,1,2,3,4
                ",
                    DC(0, 1),
                    "
                TYPICAL/EXTREME PERIODS,0,period,typical,1/1,1/2
                GROUND TEMPERATURES,0,0.5,,,,",
                    paste0(1:12, collapse = ","),
                    "
                HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0,New year,1/1
                COMMENTS 1
                COMMENTS 2
                DATA PERIODS,1,1,Data,Friday,2016/01/01,2016/12/31,Data1,Friday,2017/01/01,2017/12/31
                "
                )
            )
        },
        "Number of Design Conditions"
    ))
    expect_equal(h$value[object_id == 2, value_num][1], 1L)
    expect_equal(h$value[object_id == 3, value_num][1], 1L)
    expect_equal(h$value[object_id == 4, value_num][1], 1L)
    expect_equal(h$value[object_id == 5, value_num][4], 1L)
    expect_equal(h$value[object_id == 8, value_num][1], 2L)

    # can stop if invalid EpwDate
    expect_error(
        parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS,1,period,typical,a,1/2
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,2016/01/01,2016/12/31
            "
            )
        ),
        class = "eplusr_error_parse_epw"
    )
    expect_error(
        parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS,1,period,typical,1/1,a
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,2016/01/01,2016/12/31
            "
            )
        ),
        class = "eplusr_error_parse_epw"
    )
    expect_error(
        parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,1/1,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,2016/01/01,2016/12/31
            "
            )
        ),
        class = "eplusr_error_parse_epw"
    )
    expect_error(
        parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,1,new year, 2020/01/01
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,2016/01/01,2016/12/31
            "
            )
        ),
        class = "eplusr_error_parse_epw"
    )
    expect_error(
        parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,7,Data,Friday,2016/01/01,2016/12/31
            "
            )
        ),
        class = "eplusr_error_parse_epw"
    )
    expect_error(
        parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,2,1,Data,Friday,2016/01/01,2016/1/31,Data,Friday,2016/2/01,2016/12/31
            "
            )
        ),
        class = "eplusr_error_parse_epw"
    )
    expect_error(
        parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,2nd Mon in December,2016/12/31
            "
            )
        ),
        class = "eplusr_error_parse_epw"
    )
    expect_error(
        parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,12/1,0
            "
            )
        ),
        class = "eplusr_error_parse_epw"
    )
    expect_warning(
        h <- parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,2016/01/01,12/31
            "
            )
        )
    )
    expect_equal(h$value[object_id == 8L, value_chr][6], "2016/12/31")
    expect_error(
        parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,2017/01/01,2/29
            "
            )
        ),
        class = "eplusr_error_parse_epw"
    )
    suppressWarnings(expect_warning(
        h <- parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,01/29,2016/3/21
            "
            )
        ),
        class = "eplusr_warning_parse_epw_header"
    ))
    expect_equal(h$value[object_id == 8L, value_chr][6], " 3/21")
    expect_warning(
        h <- parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,2015/01/29,2015/3/21
            "
            )
        )
    )
    expect_error(
        h <- parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,1/2,1/1
            "
            )
        ),
        class = "eplusr_error_parse_epw"
    )

    expect_error(
        suppressWarnings(
            h <- parse_epw_header(
                idd_env,
                paste0(
                    "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,no,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1,Data,Friday,2016/2/29,2016/3/1
            "
                )
            )
        ),
        class = "eplusr_error_parse_epw"
    )

    expect_error(
        parse_epw_header(
            idd_env,
            paste0(
                "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,yes,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,2,1,Data,Friday,2016/01/01,2016/1/31,Data1,Friday,2016/1/1,2016/12/31
            "
            )
        ),
        class = "eplusr_error_parse_epw"
    )
    # }}}

    # VALUE {{{
    idd <- get_epw_idd()
    idd_env <- get_priv_env(idd)$idd_env()
    idf_env <- parse_epw_header(
        idd_env,
        "
        LOCATION,city,state,country,type,wmo,1,2,3,4
        DESIGN CONDITIONS
        TYPICAL/EXTREME PERIODS
        GROUND TEMPERATURES
        HOLIDAYS/DAYLIGHT SAVINGS,no,0,0,0
        COMMENTS 1
        COMMENTS 2
        DATA PERIODS,1,1, Data, Friday, 01/01, 12/31
        "
    )
    # }}}

    # FORMAT {{{
    idd_env <- get_priv_env(idd)$idd_env()
    expect_type(
        type = "list",
        h <- parse_epw_header(
            idd_env,
            "
            LOCATION,city,state,country,type,wmo,1,2,3,4
            DESIGN CONDITIONS
            TYPICAL/EXTREME PERIODS
            GROUND TEMPERATURES
            HOLIDAYS/DAYLIGHT SAVINGS,no,0,0,0
            COMMENTS 1
            COMMENTS 2
            DATA PERIODS,1,1, Data, Friday, 01/01, 12/31
            "
        )
    )

    expect_equal(
        format_epw_header(idd_env, h),
        c(
            "LOCATION,city,state,country,type,wmo,1.00,2.00,3.0,4.0",
            "DESIGN CONDITIONS,0",
            "TYPICAL/EXTREME PERIODS,0",
            "GROUND TEMPERATURES,0",
            "HOLIDAYS/DAYLIGHT SAVINGS,No,0,0,0",
            "COMMENTS 1,",
            "COMMENTS 2,",
            "DATA PERIODS,1,1,Data,Friday, 1/ 1,12/31"
        )
    )

    expect_equal(
        format_epw_meta(idd_env, h),
        c(
            "[Location ]: city, state, country",
            "             {N 1\u00B00'}, {E 2\u00B00'}, {UTC+03:00}",
            "[Elevation]: 4m above see level",
            "[Data Src ]: type",
            "[WMO Stat ]: wmo",
            "[Leap Year]: No",
            "[Interval ]: 60 mins"
        )
    )
    # }}}
})
# }}}

# Epw Data {{{
test_that("Epw Data", {
    skip_on_cran()
    idd <- get_epw_idd()
    idd_env <- get_priv_env(idd)$idd_env()
    idf_env <- parse_epw_header(
        idd_env,
        "
        LOCATION,city,state,country,type,wmo,1,2,3,4
        DESIGN CONDITIONS
        TYPICAL/EXTREME PERIODS
        GROUND TEMPERATURES
        HOLIDAYS/DAYLIGHT SAVINGS,no,0,0,0
        COMMENTS 1
        COMMENTS 2
        DATA PERIODS,1,1, Data, Friday, 01/01, 12/31
        "
    )

    expect_error(
        parse_epw_data(idd_env, "\n\n\n\n\n\n\n\n,,,"),
        class = "eplusr_error_parse_epw_data_column"
    )

    hd <- "1\n2\n3\n4\n5\n6\n7\n8"
    dh <- paste0(rep("a", 35), collapse = ",")
    rw <- init_idf_value(idd_env, idf_env, "WEATHER DATA", property = "type")

    val <- paste0(
        copy(rw)[type == "integer", value_chr := "a"]$value_chr,
        collapse = ","
    )
    expect_error(
        parse_epw_data(idd_env, paste(hd, dh, val, sep = "\n")),
        class = "eplusr_error_parse_epw_data_type"
    )

    val <- paste0(
        copy(rw)[type == "real", value_chr := "a"]$value_chr,
        collapse = ","
    )
    expect_error(
        parse_epw_data(idd_env, paste(hd, dh, val, sep = "\n")),
        class = "eplusr_error_parse_epw_data_type"
    )

    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    expect_type(parsed <- parse_epw_file(path_epw), "list")
    expect_equal(names(parsed), c("header", "data", "matched"))
    expect_equal(ncol(parsed$data), 36L)
    expect_equal(parsed$matched, data.table(index = 1L, row = 1L, num = 8760L))

    # FORMAT
    expect_equal(find_nearst_wday_year(make_date(2019, 1, 14), 1, 2019), 2019)
    expect_equal(find_nearst_wday_year(make_date(2019, 1, 14), 2, 2019), 2014)
})
# }}}

# EpwDate Class {{{
test_that("EpwDate Class", {
    skip_on_cran()
    expect_equal(get_epw_wday(1), 1)
    expect_equal(get_epw_wday(1, label = TRUE), "Monday")
    expect_equal(get_epw_wday(1, label = TRUE, abbr = TRUE), "Mon")
    expect_equal(get_epw_wday("mon"), 1)
    expect_equal(get_epw_wday("mon", label = TRUE), "Monday")
    expect_equal(get_epw_wday("mon", label = TRUE, abbr = TRUE), "Mon")

    expect_error(epw_date(list()), "Missing method to convert")
    expect_equal(epw_date(""), init_epwdate_vctr(1))
    expect_equal(format(epw_date("")), NA_character_)
    expect_output(print(epw_date("")), "NA")

    expect_equal(epw_date(0L), init_epwdate_vctr(1, "0-01-01"))
    expect_equal(epw_date("0"), init_epwdate_vctr(1, "0-01-01"))

    expect_equal(epw_date(367), init_epwdate_vctr(1))
    expect_equal(format(epw_date(367)), NA_character_)
    expect_output(print(epw_date(367)), "NA")

    expect_equal(epw_date(366), init_epwdate_vctr(1, "4-12-31"))
    expect_equal(format(epw_date(366)), "366")
    expect_output(print(epw_date(366)), "366th day")

    expect_equal(epw_date(3), init_epwdate_vctr(1, "4-01-03"))
    expect_equal(format(epw_date(3)), "3")
    expect_output(print(epw_date(3)), "3rd day")

    expect_equal(epw_date("3.10"), init_epwdate_vctr(1, "8-03-10"))

    expect_equal(epw_date("01/03"), init_epwdate_vctr(1, "8-01-03"))
    expect_equal(format(epw_date("Apr-01")), " 4/ 1")
    expect_output(print(epw_date("Apr-01")), "Apr 01")

    expect_equal(epw_date("01-Apr"), init_epwdate_vctr(1, "8-04-01"))
    expect_equal(format(epw_date("01-Apr")), " 4/ 1")
    expect_output(print(epw_date("01-Apr")), "Apr 01")

    expect_equal(epw_date("2019-01-Apr"), init_epwdate_vctr(1))
    expect_equal(format(epw_date("2019-01-Apr")), NA_character_)
    expect_output(print(epw_date("2019-01-Apr")), "NA")

    expect_equal(epw_date("2019-Apr-01"), init_epwdate_vctr(1))
    expect_equal(format(epw_date("2019-Apr-01")), NA_character_)
    expect_output(print(epw_date("2019-Apr-01")), "NA")

    expect_equal(epw_date("4-01-2019"), init_epwdate_vctr(1, "2019-04-01"))
    expect_equal(format(epw_date("4-01-2019")), "2019/ 4/ 1")
    expect_output(print(epw_date("4-01-2019")), "2019-04-01")

    expect_equal(epw_date("last Mon in Jan"), init_epwdate_vctr(1, "16-01-25"))
    expect_equal(format(epw_date("last Mon in Jan")), "Last Monday in January")
    expect_output(print(epw_date("last Mon in Jan")), "Last Monday in January")

    expect_equal(epw_date("1st Mon in Jan"), init_epwdate_vctr(1, "12-01-02"))
    expect_equal(format(epw_date("1st Mon in Jan")), "1st Monday in January")
    expect_output(print(epw_date("1st Mon in Jan")), "1st Monday in January")

    expect_equal(
        format(epw_date(c("2nd Sunday in March", "1st Sunday in November"))),
        c("2nd Sunday in March", "1st Sunday in November")
    )

    expect_equal(epw_date("6 Mon in Jan"), init_epwdate_vctr(1))
    expect_equal(format(epw_date("6 Mon in Jan")), NA_character_)
    expect_output(print(epw_date("6 Mon in Jan")), "NA")

    expect_equal(c(epw_date("1/3"), epw_date("3")), epw_date(c("1/3", "3")))
    d <- epw_date(c("1/3", "4"))
    expect_equal(c(d[2], d[1], epw_date(1.1)), epw_date(c("4", "1/3", "1.1")))

    expect_true(is_EpwDate(epw_date("1")))
    expect_false(is_EpwDate(Sys.Date()))
    expect_equal(epw_date(1), as_EpwDate("1"))
    expect_true(is.na(epw_date("")))
    expect_false(is.na(epw_date(1)))
    expect_equal(length(epw_date(1:5)), 5L)
    expect_equal(epw_date(1:5)[2L], epw_date(2))
    expect_equal(epw_date(1:5)[[3L]], epw_date(3))
    expect_equal(
        {
            d <- epw_date(1:2)
            d[1] <- epw_date(3)
            d
        },
        epw_date(c(3, 2))
    )
    expect_equal(
        {
            d <- epw_date(1:2)
            d[[1]] <- epw_date(3)
            d
        },
        epw_date(c(3, 2))
    )
})
# }}}

# Mixed date formats must retain their original positions after numeric filtering.
test_that("mixed EPW dates retain decimal-tail and missing-value positions", {
    skip_on_cran()
    inputs <- list(
        c("4", "1/3", "1.1"),
        c("4", "1/3", "3.10"),
        c("1/3", "4", "3.10"),
        c("3.10", "4", "1/3"),
        c(NA_character_, "3.10", "4", "1/3"),
        character()
    )
    for (leapyear in c(TRUE, FALSE)) {
        for (input in inputs) {
            expected <- if (length(input)) {
                do.call(c, lapply(input, epw_date, leapyear = leapyear))
            } else {
                epw_date(input, leapyear = leapyear)
            }
            expect_silent(actual <- epw_date(input, leapyear = leapyear))
            expect_identical(actual, expected)
        }
    }
})

test_that("single-pass EPW parsing, type check, weather code dedup, and range accumulator parity", {
    skip_on_cran()
    idd <- get_epw_idd("before_2021")
    idd_env <- get_priv_env(idd)$idd_env()

    # get_epw_ver_specs() with pre-read header_lines does not mutate input
    hdr_before <- read_lines(
        paste(
            "LOCATION,city,state,country,type,wmo,1,2,3,4",
            paste(
                "DESIGN CONDITIONS,1,src,,Heating",
                paste(1:15, collapse = ","),
                "Cooling",
                paste(1:32, collapse = ","),
                sep = ","
            ),
            "TYPICAL/EXTREME PERIODS,0",
            "GROUND TEMPERATURES,0",
            "HOLIDAYS/DAYLIGHT SAVINGS,No,0,0,0",
            "COMMENTS 1,",
            "COMMENTS 2,",
            "DATA PERIODS,1,1,Data,Sunday,1/1,12/31",
            sep = "\n"
        ),
        nrows = 8L
    )
    hdr_snap <- copy(hdr_before)
    expect_identical(
        get_epw_ver_specs("", header_lines = hdr_before),
        "before_2021"
    )
    expect_identical(hdr_before, hdr_snap)

    hdr_after <- read_lines(
        paste(
            "LOCATION,city,state,country,type,wmo,1,2,3,4",
            paste(
                "DESIGN CONDITIONS,1,src,,Heating",
                paste(1:16, collapse = ","),
                "Cooling",
                paste(1:32, collapse = ","),
                sep = ","
            ),
            "TYPICAL/EXTREME PERIODS,0",
            "GROUND TEMPERATURES,0",
            "HOLIDAYS/DAYLIGHT SAVINGS,No,0,0,0",
            "COMMENTS 1,",
            "COMMENTS 2,",
            "DATA PERIODS,1,1,Data,Sunday,1/1,12/31",
            sep = "\n"
        ),
        nrows = 8L
    )
    expect_identical(
        get_epw_ver_specs("", header_lines = hdr_after),
        "after_2021"
    )

    # Missing DESIGN CONDITIONS header falls back safely to before_2021
    hdr_no_dc <- read_lines("LOCATION,city\nCOMMENTS 1", nrows = 8L)
    expect_identical(
        get_epw_ver_specs("", header_lines = hdr_no_dc),
        "before_2021"
    )

    # Single-pass fread rejects both too few and too many columns
    expect_error(
        parse_epw_data(
            idd_env,
            paste0(strrep("\n", 8L), paste(1:34, collapse = ","))
        ),
        class = "eplusr_error_parse_epw_data_column"
    )
    expect_error(
        parse_epw_data(
            idd_env,
            paste0(strrep("\n", 8L), paste(1:36, collapse = ","))
        ),
        class = "eplusr_error_parse_epw_data_column"
    )

    # Single-pass fread(header = FALSE) must not swallow a 1-row character body as headers
    hd8 <- paste(paste0("H", 1:8), collapse = "\n")
    expect_error(
        parse_epw_data(
            idd_env,
            paste(hd8, paste(rep("abc", 35L), collapse = ","), sep = "\n")
        ),
        class = "eplusr_error_parse_epw_data_type"
    )

    # Deduplicated present_weather_codes cleaning: quotes, wrong length, non-digits, single-unique dirty
    mk_row <- function(pwc) {
        vals <- c(
            "2020",
            "1",
            "1",
            "1",
            "0",
            "?9?9",
            "20.0",
            "10.0",
            "50",
            "101325",
            "0",
            "0",
            "300",
            "0",
            "0",
            "0",
            "0",
            "0",
            "0",
            "0",
            "180",
            "2.0",
            "5",
            "5",
            "10.0",
            "99999",
            "9",
            pwc,
            "0",
            "0.0",
            "0",
            "88",
            "0.0",
            "0.0",
            "0.0"
        )
        paste(vals, collapse = ",")
    }
    # Mixed dirty codes -> fmatch path
    d_mix <- parse_epw_data(
        idd_env,
        paste(
            hd8,
            mk_row("'000000001'"),
            mk_row("123"),
            mk_row("00A00000B"),
            mk_row("999999999"),
            sep = "\n"
        )
    )
    expect_identical(
        d_mix$present_weather_codes,
        c("000000001", "999999999", "009000009", "999999999")
    )
    # Single unique dirty code -> rep.int path
    d_one <- parse_epw_data(
        idd_env,
        paste(hd8, mk_row("'12345678X'"), mk_row("'12345678X'"), sep = "\n")
    )
    expect_identical(d_one$present_weather_codes, c("123456789", "123456789"))
    # All clean -> zero-copy path
    d_cln <- parse_epw_data(
        idd_env,
        paste(hd8, mk_row("999999999"), mk_row("999999999"), sep = "\n")
    )
    expect_identical(d_cln$present_weather_codes, c("999999999", "999999999"))

    # check_epw_data_type(): skips no-op copies when typeof matches and no attributes,
    # coerces integerish doubles, integer->double, and strips derived attributes
    dt_t <- copy(d_cln)
    addr_year <- data.table::address(dt_t$year)
    addr_dbt <- data.table::address(dt_t$dry_bulb_temperature)
    addr_pwc <- data.table::address(dt_t$present_weather_codes)
    dt_t <- check_epw_data_type(idd_env, dt_t)
    expect_identical(data.table::address(dt_t$year), addr_year)
    expect_identical(data.table::address(dt_t$dry_bulb_temperature), addr_dbt)
    expect_identical(data.table::address(dt_t$present_weather_codes), addr_pwc)

    # Coerces integerish double, integer->double, and strips custom attributes
    dt_t2 <- copy(d_cln)
    set(dt_t2, NULL, "year", as.double(dt_t2$year))
    set(
        dt_t2,
        NULL,
        "dry_bulb_temperature",
        as.integer(dt_t2$dry_bulb_temperature)
    )
    set(dt_t2, NULL, "data_source", structure(dt_t2$data_source, custom = 1L))
    set(dt_t2, NULL, "month", structure(dt_t2$month, custom = 1L))
    set(
        dt_t2,
        NULL,
        "dew_point_temperature",
        structure(dt_t2$dew_point_temperature, custom = 1L)
    )
    dt_t2 <- check_epw_data_type(idd_env, dt_t2)
    expect_type(dt_t2$year, "integer")
    expect_type(dt_t2$dry_bulb_temperature, "double")
    expect_null(attributes(dt_t2$data_source))
    expect_null(attributes(dt_t2$month))
    expect_null(attributes(dt_t2$dew_point_temperature))

    # check_epw_data_range() single boolean accumulator parity (merge=TRUE & FALSE, NA/NaN, 0 abnormal, empty)
    rng <- list(
        a = ranger(0, TRUE, 10, TRUE),
        b = ranger(0, TRUE, 10, FALSE),
        c = ranger(0, FALSE, 10, TRUE)
    )
    dt_r <- data.table(
        line = 101:105,
        a = c(0, 5, 11, NA_real_, 10),
        b = c(0, 10, 5, 5, 1),
        c = c(1, 2, 3, 4, 5)
    )
    res_m <- check_epw_data_range(dt_r, rng, merge = TRUE)
    expect_identical(as.integer(res_m), c(102L, 103L, 104L))
    expect_identical(attr(res_m, "variable"), c("a", "b"))

    res_u <- check_epw_data_range(dt_r, rng, merge = FALSE)
    expect_identical(res_u, list(a = c(3L, 4L), b = 2L, c = integer(0L)))

    # Zero abnormal rows
    dt_ok <- data.table(
        line = 1:3,
        a = c(0, 5, 10),
        b = c(0, 5, 9.9),
        c = c(0.1, 5, 10)
    )
    res_ok <- check_epw_data_range(dt_ok, rng, merge = TRUE)
    expect_identical(as.integer(res_ok), integer(0L))
    expect_identical(attr(res_ok, "variable"), character(0L))

    # Empty data & empty range
    res_empty <- check_epw_data_range(dt_ok[0L], rng, merge = TRUE)
    expect_identical(as.integer(res_empty), integer(0L))
    expect_identical(attr(res_empty, "variable"), character(0L))
})

# vim: set fdm=marker:
