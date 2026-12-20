eplusr_option(verbose_info = FALSE)

# IDD {{{
test_that("IDD", {
    expect_s3_class(
        idd <- EpwIdd$new(system.file("extdata/epw.idd", package = "eplusr")),
        "Idd"
    )
    expect_output(idd$print())
})
# }}}

# META {{{
test_that("Meta info", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    expect_s3_class(epw <- read_epw(path_epw), "Epw")

    expect_s3_class(epw <- Epw$new(path_epw), "Epw")

    # can update the path after saved
    expect_equal(epw$path(), normalizePath(path_epw))

    # can get definition
    expect_s3_class(epw$definition("LOCATION"), "IddObject")
})
# }}}

# HEADER {{{
test_that("Header getter and setter", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    expect_silent(epw <- Epw$new(path_epw))

    # $location() {{{
    expect_equal(
        epw$location(
            city = "Chongqing",
            state_province = "Chongqing",
            country = "China",
            data_source = "TMY",
            wmo_number = "724944",
            latitude = 20.0,
            longitude = -120.0,
            time_zone = 8L,
            elevation = 100
        ),
        list(
            city = "Chongqing",
            state_province = "Chongqing",
            country = "China",
            data_source = "TMY",
            wmo_number = "724944",
            latitude = 20.0,
            longitude = -120.0,
            time_zone = 8L,
            elevation = 100
        )
    )
    expect_equal(epw$location(city = "chongqing")$city, "chongqing")
    expect_error(epw$location(city = 1))
    # }}}

    # $design_condition() {{{
    expect_type(epw$design_condition(), "list")
    expect_equal(
        names(epw$design_condition()),
        c("source", "heating", "cooling", "extremes")
    )
    # }}}

    # $typical_extreme_period() {{{
    expect_s3_class(epw$typical_extreme_period(), "data.table")
    expect_equal(
        names(epw$typical_extreme_period()),
        c("index", "name", "type", "start_day", "end_day")
    )
    expect_equal(nrow(epw$typical_extreme_period()), 6L)
    # }}}

    # $ground_temperature {{{
    expect_s3_class(epw$ground_temperature(), "data.table")
    expect_equal(
        names(epw$ground_temperature()),
        c(
            "index",
            "depth",
            "soil_conductivity",
            "soil_density",
            "soil_specific_heat",
            "January",
            "February",
            "March",
            "April",
            "May",
            "June",
            "July",
            "August",
            "September",
            "October",
            "November",
            "December"
        )
    )
    expect_equal(nrow(epw$ground_temperature()), 3L)
    # }}}

    # $ground_temperature {{{
    expect_s3_class(epw$ground_temperature(), "data.table")
    expect_equal(
        names(epw$ground_temperature()),
        c(
            "index",
            "depth",
            "soil_conductivity",
            "soil_density",
            "soil_specific_heat",
            "January",
            "February",
            "March",
            "April",
            "May",
            "June",
            "July",
            "August",
            "September",
            "October",
            "November",
            "December"
        )
    )
    expect_equal(nrow(epw$ground_temperature()), 3L)
    # }}}

    # $holiday {{{
    expect_silent(epw <- Epw$new(path_epw))
    expect_type(epw$holiday(), "list")
    expect_equal(names(epw$holiday()), c("leapyear", "dst", "holiday"))

    # leapyear
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_equal(epw$holiday()$leapyear, FALSE)
    expect_error(epw$holiday(TRUE), class = "eplusr_error_epw_header")

    # change to leapyear
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_warning(d <- epw$data(1, start_year = 2016, align_wday = FALSE))
    feb29 <- d[month == 2 & day == 28][, day := 29L]
    d <- rbindlist(list(d, feb29))[order(month, day)]
    get_priv_env(epw)$idf_env()$value[
        object_id == 5,
        value_chr := {
            value_chr[1] <- "Yes"
            value_chr
        }
    ]
    epw$.__enclos_env__$private$m_data <- d
    expect_true(epw$holiday()$leapyear)
    expect_error(epw$holiday(FALSE))

    # dst
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_equal(epw$holiday(dst = c(1, 2))$dst, epw_date(1:2))
    expect_equal(
        epw$holiday(dst = c(as.Date("2008-01-01"), as.Date("2008-02-01")))$dst,
        epw_date(c("Jan 01", "Feb 01"))
    )

    # holiday
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_type(
        hol <- epw$holiday(holiday = list(name = "New Year", day = "Jan 01")),
        "list"
    )
    expect_equal(
        hol$holiday,
        data.table(index = 1L, name = "New Year", day = epw_date("1/1"))
    )

    # can restore the original data
    expect_error(epw$holiday(holiday = list(name = "New Year", day = "Jan 41")))
    expect_type(hol <- epw$holiday(), "list")
    expect_equal(
        hol$holiday,
        data.table(index = 1L, name = "New Year", day = epw_date("1/1"))
    )
    # }}}

    # $comment() {{{
    expect_type(epw$comment1(), "character")
    expect_equal(epw$comment1("comment1"), "comment1")
    expect_equal(epw$comment1(), "comment1")
    expect_type(epw$comment2(), "character")
    expect_equal(epw$comment2("comment2"), "comment2")
    expect_equal(epw$comment2(), "comment2")
    expect_null(epw$comment2(""))
    expect_null(epw$comment2())
    expect_null(epw$comment1(NULL))
    expect_null(epw$comment1())
    # }}}

    # $num_period {{{
    expect_equal(epw$num_period(), 1L)
    # }}}

    # $interval {{{
    expect_equal(epw$interval(), 1L)
    # }}}

    # $period {{{
    expect_s3_class(epw$period(), "data.table")
    expect_s3_class(epw$period(1), "data.table")
    expect_error(epw$period(2), class = "eplusr_error_epw_data_period_index")
    expect_equal(epw$period(1, name = "test")$name, "test")
    expect_error(
        epw$period(1, start_day_of_week = "test"),
        class = "eplusr_error_validity_check"
    )
    expect_equal(
        epw$period(1, start_day_of_week = 3)$start_day_of_week,
        "Wednesday"
    )
    expect_equal(
        epw$period(1, start_day_of_week = "Wed")$start_day_of_week,
        "Wednesday"
    )

    expect_error(epw$period(1, start_day_of_week = "NoDay"))
    expect_equal(epw$period(1)$start_day_of_week, "Wednesday")
    # }}}
})
# }}}

# CONSTANTS {{{
test_that("Constant data", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    expect_silent(epw <- Epw$new(path_epw))

    expect_type(epw$missing_code(), "list")
    expect_equal(length(epw$missing_code()), 29L)
    expect_type(epw$initial_missing_value(), "list")
    expect_equal(length(epw$initial_missing_value()), 14L)
    expect_type(epw$range_exist(), "list")
    expect_equal(length(epw$range_exist()), 28L)
    expect_type(epw$range_valid(), "list")
    expect_equal(length(epw$range_valid()), 28L)
    expect_type(epw$fill_action(), "list")
    expect_equal(names(epw$fill_action()), c("use_previous", "use_zero"))
})
# }}}

# SAVE {{{
test_that("$save() & $is_unsaved()", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_s3_class(d_ori <- epw$data(), "data.table")

    # $is_unsaved() {{{
    expect_false(epw$is_unsaved())
    # }}}

    # $save() {{{
    expect_error(epw$save(".idf"))
    unlink(file.path(tempdir(), "test_save.epw"), force = TRUE)
    expect_type(epw$save(file.path(tempdir(), "test_save.epw")), "character")
    expect_error(
        epw$save(file.path(tempdir(), "test_save.epw")),
        class = "eplusr_error"
    )
    expect_type(epw$save(overwrite = TRUE), "character")
    expect_s3_class(
        epw1 <- Epw$new(file.path(tempdir(), "test_save.epw")),
        "Epw"
    )
    expect_equal(epw1$data(), d_ori)
    # }}}
})
# }}}

# DATA GETTER {{{
test_that("Data Getter", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    expect_s3_class(epw <- Epw$new(path_epw), "Epw")

    # $data() {{{
    # can get weather data
    expect_error(epw$data(2), class = "eplusr_error_epw_data_period_index")
    expect_equal(ncol(epw$data()), 36L)
    expect_equal(nrow(epw$data()), 8760L)

    # can use the origial datetime
    expect_equal(year(epw$data(align_wday = FALSE)$datetime[8760]), 1998)

    # can change year in datetime column
    expect_equal(
        epw$data(start_year = 2018, tz = "GMT")$datetime,
        seq(
            as.POSIXct("2018-01-01 01:00:00", tz = "GMT"),
            as.POSIXct("2019-01-01 00:00:00", tz = "GMT"),
            by = "1 hour"
        )
    )
    # can change the year column
    expect_equal(
        epw$data(start_year = 2018, update = TRUE)$year,
        c(rep(2018L, times = 8759), 2019L)
    )

    # can detect if leap year mismatch found
    expect_warning(epw$data(start_year = 2016))
    expect_warning(epw$data(start_year = 2016, align_wday = FALSE))

    # can change the time zone of datetime column in the returned weather data
    expect_error(
        attr(epw$data(tz = "America/Chicago")$datetime, "tzone"),
        class = "eplusr_error_epw_data"
    )
    expect_equal(
        attr(epw$data(start_year = 2019, tz = "Etc/GMT+8")$datetime, "tzone"),
        "Etc/GMT+8"
    )

    # can detect if Feb 28 data is from a leap year. See #552
    get_priv_env(epw)$m_data[month == 2 & day == 28, year := 1988]
    get_priv_env(epw)$m_data[
        month == 2 & day == 28,
        datetime := lubridate::make_datetime(
            year,
            month,
            day,
            hour,
            minute
        )
    ]
    expect_equal(nrow(epw$data()), 8760)
    # }}}

    # $abnormal_data() {{{
    expect_equal(nrow(epw$abnormal_data()), 8760)
    expect_equal(nrow(epw$abnormal_data(type = "missing")), 8760)
    expect_equal(nrow(epw$abnormal_data(type = "out_of_range")), 0L)
    expect_true("line" %in% names(epw$abnormal_data()))
    expect_equal(ncol(epw$abnormal_data()), 37L)
    expect_equal(ncol(epw$abnormal_data(keep_all = FALSE)), 12L)
    expect_equal(nrow(epw$abnormal_data(cols = "albedo")), 2160L)
    expect_equal(ncol(epw$abnormal_data(cols = "albedo", keep_all = FALSE)), 8L)
    expect_equal(
        nrow(epw$abnormal_data(cols = "albedo", type = "out_of_range")),
        0L
    )
    # }}}

    # $redudant_data() {{{
    expect_equal(nrow(epw$redundant_data()), 0L)
    # }}}
})
# }}}

# DATA TAGGER {{{
test_that("Data Tagger", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    expect_s3_class(epw <- Epw$new(path_epw), "Epw")

    # $make_na() {{{
    expect_true({
        epw$make_na(missing = TRUE, out_of_range = TRUE)
        all(is.na(
            epw$abnormal_data(
                cols = "albedo",
                keep_all = FALSE,
                type = "missing"
            )$albedo
        ))
    })
    expect_message(
        with_verbose(epw$make_na(missing = TRUE, out_of_range = TRUE)),
        "already"
    )
    # }}}

    # $fill_abnormal() {{{
    expect_equal(
        {
            epw$fill_abnormal(
                missing = TRUE,
                out_of_range = TRUE,
                special = TRUE
            )
            epw$abnormal_data(
                cols = "albedo",
                keep_all = FALSE,
                type = "missing"
            )$albedo
        },
        rep(999, 2160)
    )
    expect_message(
        with_verbose(epw$fill_abnormal(missing = TRUE, out_of_range = TRUE)),
        "already"
    )
    # }}}

    # $add_unit() & $drop_unit() {{{
    expect_s3_class(class = "units", {
        epw$add_unit()
        rad <- epw$data()$direct_normal_radiation
    })
    expect_true(all(attr(rad, "units")$numerator %in% c("W", "h")))
    expect_equal(attr(rad, "units")$denominator, c("m", "m"))
    expect_message(with_verbose(epw$add_unit()), "already")

    expect_type(epw$drop_unit()$data()$dry_bulb_temperature, "double")
    expect_message(with_verbose(epw$drop_unit()), "already")
    # }}}

    # $purge() {{{
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_s3_class(epw$purge(), "Epw")
    epw$.__enclos_env__$private$m_data <- rbindlist(list(
        get_priv_env(epw)$m_data,
        epw$data()
    ))
    expect_message(with_verbose(epw$purge()))
    # }}}
})
# }}}

# DATA SETTER {{{
test_that("Data Setter", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    expect_s3_class(epw <- read_epw(path_epw), "Epw")

    # $set() {{{
    expect_s3_class(d <- epw$data(start_year = 2017), "data.table")
    expect_message(
        with_verbose(epw$set(d, realyear = TRUE)),
        "Data period #1 has been replaced with input data",
        class = "eplusr_message_epw_period"
    )
    expect_equal(
        epw$period(),
        data.table(
            index = 1L,
            name = "Data",
            start_day_of_week = "Sunday",
            start_day = epw_date("2017/1/1"),
            end_day = epw_date("2017/12/31")
        )
    )

    expect_warning(expect_warning(epw$set(
        d,
        realyear = TRUE,
        start_day_of_week = "Monday"
    )))
    expect_warning(epw$set(d, realyear = TRUE))
    expect_equal(epw$period()$start_day_of_week, "Sunday")

    expect_s3_class(epw$set(d[1:48]), "Epw")
    expect_equal(
        epw$period(),
        data.table(
            index = 1L,
            name = "Data",
            start_day_of_week = "Sunday",
            start_day = epw_date("1/1", F),
            end_day = epw_date("1/2", F)
        )
    )
    expect_equal(nrow(epw$data()), 48L)

    # can remove extra columns
    set(d, NULL, "extra_column", 1)
    expect_s3_class(epw$set(d), "Epw")
    expect_equal(ncol(epw$data()), 36)

    expect_error({
        epw <- read_epw(path_epw)
        suppressWarnings(d <- epw$data(start_year = 2020))
        epw$set(d, TRUE)
    })

    expect_error({
        epw <- read_epw(path_epw)
        suppressWarnings(d <- epw$data(start_year = 2020))
        d[100L, datetime := lubridate::as_datetime("2020-01-01 00:00:00")]
        epw$set(d)
    })
    # }}}

    # $add() {{{
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")

    expect_error(epw$add(epw$data()), class = "eplusr_error_parse_epw")

    # after 0L
    expect_message(
        with_verbose(epw$add(epw$data(start_year = 2017), realyear = TRUE)),
        "New data period has been added successfully",
        class = "eplusr_message_epw_period"
    )
    expect_equal(epw$period()$name, c("Data1", "Data"))
    expect_equal(
        lubridate::year(epw$data(1, align_wday = FALSE)$datetime[1]),
        2017
    )
    expect_equal(
        get_priv_env(epw)$m_log$matched,
        data.table(index = 1:2, row = c(1L, 8761L), num = rep(8760L, 2))
    )

    # after N
    expect_warning(d <- epw$data(start_year = 2014, align_wday = FALSE))
    expect_s3_class(epw$add(d, after = 10, realyear = TRUE), "Epw")
    expect_equal(epw$period()$name, c("Data1", "Data", "Data2"))
    expect_equal(
        lubridate::year(epw$data(3, align_wday = FALSE)$datetime[1]),
        2014
    )
    expect_equal(
        get_priv_env(epw)$m_log$matched,
        data.table(index = 1:3, row = c(1L, 8761L, 17521L), num = rep(8760L, 3))
    )

    # between
    expect_warning(d <- epw$data(1, start_year = 2013, align_wday = FALSE))
    expect_s3_class(epw$add(d, after = 2, realyear = TRUE), "Epw")
    expect_equal(
        lubridate::year(epw$data(3, align_wday = FALSE)$datetime[1]),
        2013
    )
    expect_equal(
        get_priv_env(epw)$m_log$matched,
        data.table(
            index = 1:4,
            row = c(1L, 8761L, 17521L, 26281L),
            num = rep(8760L, 4)
        )
    )

    # unit + no unit
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_s3_class(d <- epw$data(start_year = 2017), "data.table")
    expect_s3_class(epw$add_unit(), "Epw")
    expect_s3_class(epw$add(d, realyear = TRUE), "Epw")
    expect_warning(u <- attr(epw$data()$liquid_precip_rate, "units")$numerator)
    expect_equal(u, "h")

    # unit + unit
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_s3_class(epw$add_unit(), "Epw")
    expect_s3_class(d <- epw$data(start_year = 2017), "data.table")
    expect_s3_class(epw$add(d, realyear = TRUE), "Epw")
    expect_warning(u <- attr(epw$data()$liquid_precip_rate, "units")$numerator)
    expect_equal(u, "h")

    # no unit + unit
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_s3_class(epw$add_unit(), "Epw")
    expect_s3_class(d <- epw$data(start_year = 2017), "data.table")
    expect_s3_class(epw$drop_unit(), "Epw")
    expect_s3_class(epw$add(d, realyear = TRUE), "Epw")
    expect_warning(u <- epw$data()$liquid_precip_rate)
    expect_type(u, "double")

    # no na + na
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_s3_class(epw$make_na(TRUE, TRUE), "Epw")
    expect_s3_class(d <- epw$data(start_year = 2017), "data.table")
    expect_s3_class(epw$fill_abnormal(TRUE, TRUE), "Epw")
    expect_s3_class(epw$add(d, realyear = TRUE), "Epw")
    expect_true(all(
        !is.na(
            epw$abnormal_data(
                cols = "albedo",
                keep_all = FALSE,
                type = "missing"
            )$albedo
        )
    ))

    # na + no na
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_s3_class(d <- epw$data(start_year = 2017), "data.table")
    expect_s3_class(epw$make_na(TRUE, TRUE), "Epw")
    expect_s3_class(epw$add(d, realyear = TRUE), "Epw")
    expect_true(all(is.na(
        epw$abnormal_data(
            cols = "albedo",
            keep_all = FALSE,
            type = "missing"
        )$albedo
    )))

    # can remove extra columns
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")
    expect_s3_class(d <- epw$data(start_year = 2017), "data.table")
    set(d, NULL, "extra_column", 1)
    expect_s3_class(epw$add(d, realyear = TRUE), "Epw")
    expect_warning(d <- epw$data())
    expect_equal(ncol(d), 36)
    # }}}

    # $del() {{{
    expect_s3_class(epw <- Epw$new(path_epw), "Epw")

    expect_error(epw$del())
    expect_error(epw$del(1))

    expect_s3_class(
        epw$add(epw$data(start_year = 2017), realyear = TRUE),
        "Epw"
    )
    expect_message(
        expect_message(
            with_verbose(epw$del(1)),
            "Data period #1 'Data1' has been successfully deleted",
            class = "eplusr_message_verbose"
        ),
        "Data period #1 has been successfully deleted",
        class = "eplusr_message_epw_period"
    )
    # }}}
})
# }}}

# CLONE {{{
test_that("$clone()", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )
    expect_s3_class(epw1 <- Epw$new(path_epw), "Epw")

    epw2 <- epw1$clone()
    epw2$period(1, name = "Data2")
    expect_equal(epw1$period()$name, "Data")
    expect_equal(epw2$period()$name, "Data2")
})
# }}}

# PRINT {{{
test_that("$print()", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    expect_silent(epw <- Epw$new(path_epw))

    # $print() {{{
    expect_output(epw$print())
    # }}}
})
# }}}

# S3 FORMAT {{{
test_that("str.Epw & format.Epw", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    expect_silent(epw <- Epw$new(path_epw))
    expect_output(str(epw))
    expect_type(format(epw), "character")
})
# }}}

# S3 EQUALITY {{{
test_that("==.Epw & !=.Epw", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    expect_silent(epw <- Epw$new(path_epw))

    expect_true(epw == epw)
    expect_false(epw == Epw$new(path_epw))
    expect_false(epw == 1)
    expect_false(epw != epw)
    expect_true(epw != Epw$new(path_epw))
})
# }}}

# DOWNLOAD_WEATHER {{{
test_that("download_weather()", {
    skip_on_cran()

    skip_if_not_integration()
    # download weather
    expect_message({
        path_epw <- with_verbose(
            download_weather(
                "USA_CA_San.Francisco.Intl.AP.724940_TMY3",
                ask = FALSE,
                type = "epw",
                dir = tempdir(),
                max_match = 2
            )
        )
    })
    expect_message({
        path_epw <- with_verbose(
            download_weather(
                "Nanjing.*TMYx.2004-2018",
                "Nanjing",
                ask = FALSE,
                type = "epw",
                dir = tempdir(),
                max_match = 1
            )
        )
    })
})
# }}}

# A fresh weather dictionary must follow the non-cloneable Idd inheritance contract.
test_that("weather dictionaries instantiate without cloneability diagnostics", {
    expect_false(EpwIdd$cloneable)
    for (version in c("before_2021", "after_2021")) {
        expect_silent(
            idd <- EpwIdd$new(
                system.file("extdata/epw.idd", package = "eplusr"),
                version = version
            )
        )
        expect_s3_class(idd, "Idd")
        expect_null(idd$clone)
        expect_identical(idd$version_specs(), version)
    }
})

test_that("Epw$clone(deep = TRUE) CoW isolation on comment, period normalization, and num-field repair", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )
    e_orig <- read_epw(path_epw)
    orig_env <- get_priv_env(e_orig)$idf_env()

    e_cl <- e_orig$clone(deep = TRUE)
    cl_env <- get_priv_env(e_cl)$idf_env()

    # Tables are shared CoW right after deep clone
    expect_identical(
        data.table::address(cl_env$object),
        data.table::address(orig_env$object)
    )
    expect_identical(
        data.table::address(cl_env$value),
        data.table::address(orig_env$value)
    )
    expect_identical(
        data.table::address(cl_env$reference),
        data.table::address(orig_env$reference)
    )

    # No-op read via $period() preserves CoW sharing
    expect_s3_class(e_cl$period(), "data.table")
    expect_identical(
        data.table::address(cl_env$value),
        data.table::address(orig_env$value)
    )

    # $comment1() on clone detaches value only and isolates source
    orig_c1 <- e_orig$comment1()
    e_cl$comment1("clone comment 1")
    expect_false(identical(
        data.table::address(cl_env$value),
        data.table::address(orig_env$value)
    ))
    expect_identical(e_cl$comment1(), "clone comment 1")
    expect_identical(e_orig$comment1(), orig_c1)

    # Unpadded DATA PERIODS date ("1/1"): parse_epw_header_period() on clone
    # must detach value and never mutate source's shared value table
    e_unpad <- read_epw(path_epw)
    unpad_env <- get_priv_env(e_unpad)$idf_env()
    p_val <- get_idf_value(
        get_priv_env(e_unpad)$idd_env(),
        unpad_env,
        EPW_CLASS$period
    )
    start_vid <- p_val$value_id[p_val$field_index == 5L][[1L]]
    row_s <- idf_value_id_rows(unpad_env, start_vid)
    data.table::set(unpad_env$value, row_s, "value_chr", "1/1")
    idf_state_bump(unpad_env)

    e_unpad_cl <- e_unpad$clone(deep = TRUE)
    unpad_cl_env <- get_priv_env(e_unpad_cl)$idf_env()
    expect_identical(
        data.table::address(unpad_cl_env$value),
        data.table::address(unpad_env$value)
    )

    expect_s3_class(e_unpad_cl$period(), "data.table")
    expect_false(identical(
        data.table::address(unpad_cl_env$value),
        data.table::address(unpad_env$value)
    ))
    expect_identical(unpad_cl_env$value$value_chr[[row_s]], " 1/ 1")
    expect_identical(unpad_env$value$value_chr[[row_s]], "1/1")

    # update_epw_header_num_field() on clone detaches value without mutating source
    e_num <- read_epw(path_epw)
    num_env <- get_priv_env(e_num)$idf_env()
    num_idd <- get_priv_env(e_num)$idd_env()
    p_obj0 <- get_idf_object(num_idd, num_env, EPW_CLASS$period)
    p_dt0 <- get_idf_value(
        num_idd,
        num_env,
        EPW_CLASS$period,
        property = "extensible_group"
    )
    row_n <- idf_value_id_rows(num_env, p_dt0$value_id[[1L]])
    data.table::set(
        num_env$value,
        row_n,
        c("value_chr", "value_num"),
        list("99", 99)
    )
    idf_state_bump(num_env)

    num_cl <- e_num$clone(deep = TRUE)
    num_cl_env <- get_priv_env(num_cl)$idf_env()
    expect_identical(
        data.table::address(num_cl_env$value),
        data.table::address(num_env$value)
    )
    p_dt_cl <- get_idf_value(
        num_idd,
        num_cl_env,
        EPW_CLASS$period,
        property = "extensible_group"
    )
    expect_warning(
        update_epw_header_num_field(
            num_cl_env,
            p_obj0,
            p_dt_cl,
            i = 1L,
            strict = FALSE
        ),
        class = "eplusr_warning_parse_epw_header_num_field"
    )
    expect_false(identical(
        data.table::address(num_cl_env$value),
        data.table::address(num_env$value)
    ))
    expect_identical(num_cl_env$value$value_chr[[row_n]], "1")
    expect_identical(num_env$value$value_chr[[row_n]], "99")
})

test_that("EPW header cache invalidation, clone isolation (data + units + cache), and save parity", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )
    epw <- read_epw(path_epw)

    # Header cache is populated and returns isolated copies
    p1 <- epw$period()
    p1[, name := "TAMPERED"]
    expect_identical(epw$period()$name, "Data")

    h1 <- epw$holiday()
    expect_false(h1$leapyear)
    expect_identical(epw$num_period(), 1)
    expect_identical(epw$interval(), 1)

    # Mutating period/holiday invalidates cached metadata immediately
    epw$period(1L, name = "Renamed", start_day_of_week = "Monday")
    expect_identical(epw$period()$name, "Renamed")
    expect_identical(epw$period()$start_day_of_week, "Monday")

    epw$holiday(
        dst = c("3/10", "11/3"),
        holiday = list(name = "New Year", day = "1/1")
    )
    h2 <- epw$holiday()
    expect_identical(nrow(h2$holiday), 1L)
    h2$holiday[, name := "TAMPERED"]
    expect_identical(epw$holiday()$holiday$name, "New Year")

    # Deep clone isolates BOTH header cache AND m_data (units & make_na)
    epw_orig <- read_epw(path_epw)
    epw_clone <- epw_orig$clone(deep = TRUE)
    epw_clone$period(1L, name = "CloneData")
    epw_clone$add_unit()
    expect_identical(epw_orig$period()$name, "Data")
    expect_identical(epw_clone$period()$name, "CloneData")
    expect_false(inherits(epw_orig$data()$dry_bulb_temperature, "units"))
    expect_s3_class(epw_clone$data()$dry_bulb_temperature, "units")

    # Cached symbolic_units matches units::set_units(..., mode = "standard") identically
    epw_u1 <- read_epw(path_epw)
    epw_u2 <- read_epw(path_epw)
    epw_u1$add_unit()
    epw_u2$add_unit()
    expect_identical(epw_u1$data(), epw_u2$data())
    # Re-applying add_epw_data_unit on already-unitized data works cleanly
    d_u <- add_epw_data_unit(
        get_priv_env(epw_u1)$idd_env(),
        copy(get_priv_env(epw_u1)$m_data)
    )
    expect_identical(d_u, get_priv_env(epw_u1)$m_data)
    epw_u1$drop_unit()
    expect_false(inherits(epw_u1$data()$dry_bulb_temperature, "units"))

    # $abnormal_data() parity with single-accumulator range scan
    abn_all <- epw_orig$abnormal_data()
    abn_min <- epw_orig$abnormal_data(keep_all = FALSE)
    expect_identical(nrow(abn_all), 8760L)
    expect_identical(nrow(abn_min), 8760L)
    expect_identical(ncol(abn_min), 12L)

    # Leap-year Feb-28/29 #552 parity on $data(align_wday = TRUE)
    d_aligned <- epw_orig$data(align_wday = TRUE)
    expect_false(anyNA(d_aligned$datetime))
    expect_identical(nrow(d_aligned), 8760L)

    # $save() round-trip contract unchanged
    tmp_out <- tempfile(fileext = ".epw")
    on.exit(unlink(tmp_out), add = TRUE)
    expect_silent(epw_orig$save(tmp_out, overwrite = TRUE))
    epw_re <- read_epw(tmp_out)
    expect_identical(epw_re$period(), epw_orig$period())
    expect_identical(nrow(epw_re$data()), nrow(epw_orig$data()))
})

# WEATHER_DB OFFLOAD & CACHE {{{
describe("download_weather() weather station database offload and cache", {
    to_file_url <- function(path) {
        norm <- normalizePath(path, winslash = "/", mustWork = TRUE)
        paste0(if (startsWith(norm, "/")) "file://" else "file:///", norm)
    }

    make_weather_db <- function(titles, epw_urls) {
        n <- length(titles)
        data.table::data.table(
            title = titles,
            location = titles,
            state_province = rep("CA", n),
            country = rep("United States", n),
            wmo_number = rep("724940", n),
            source_type = rep("TMY3", n),
            longitude = rep(-122.4, n),
            latitude = rep(37.6, n),
            epw_url = epw_urls,
            ddy_url = epw_urls,
            stat_url = epw_urls,
            zip_url = epw_urls,
            provider = rep("EnergyPlus.net", n)
        )
    }

    sha256_of <- function(path) {
        if (
            exists("sha256sum", envir = asNamespace("tools"), inherits = FALSE)
        ) {
            unname(get("sha256sum", envir = asNamespace("tools"))(path))
        } else {
            unname(cli::hash_file_sha256(path))
        }
    }

    write_db <- function(path, db, sha = c("gnu", "hex", "none")) {
        sha <- match.arg(sha)
        saveRDS(db, path, compress = "xz", version = 2L)
        sha_path <- paste0(path, ".sha256")
        if (sha == "gnu") {
            writeLines(
                sprintf("%s  %s", sha256_of(path), basename(path)),
                sha_path
            )
        } else if (sha == "hex") {
            writeLines(toupper(sha256_of(path)), sha_path)
        } else {
            unlink(sha_path, force = TRUE, expand = FALSE)
        }
        invisible(sha_path)
    }

    test_that("WEATHER_DB is offloaded from sysdata.rda while OUTPUT_VARS and REPORTVAR_RULES remain", {
        ns <- asNamespace("eplusr")
        expect_false(exists("WEATHER_DB", envir = ns, inherits = FALSE))
        expect_true(exists("OUTPUT_VARS", envir = ns, inherits = FALSE))
        expect_true(exists("REPORTVAR_RULES", envir = ns, inherits = FALSE))
    })

    test_that("remote cache lifecycle, update = TRUE refresh, failure preservation, and self-heal", {
        work <- withr::local_tempdir()
        remote <- file.path(work, "remote")
        out <- file.path(work, "out")
        dir.create(remote, recursive = TRUE, showWarnings = FALSE)
        dir.create(out, recursive = TRUE, showWarnings = FALSE)

        epw_sf <- file.path(remote, "sf.epw")
        epw_tk <- file.path(remote, "tokyo.epw")
        writeLines("EPW-SF", epw_sf)
        writeLines("EPW-TK", epw_tk)

        rds <- file.path(remote, "weather_db.rds")
        db_v1 <- make_weather_db(
            "USA_CA_San.Francisco.Intl.AP.724940_TMY3",
            to_file_url(epw_sf)
        )
        sha <- write_db(rds, db_v1, "gnu")

        withr::local_envvar(R_USER_CACHE_DIR = file.path(work, "cache"))
        withr::local_options(eplusr.weather_db_url = to_file_url(rds))

        # Cold fetch + legacy 6-arg positional compatibility
        dl <- download_weather(
            "San.Francisco.*TMY3",
            "sf",
            out,
            "epw",
            FALSE,
            3
        )
        expect_identical(readLines(dl), "EPW-SF")
        cache_rds <- file.path(
            tools::R_user_dir("eplusr", "cache"),
            "weather_db.rds"
        )
        cache_sha <- paste0(cache_rds, ".sha256")
        expect_true(file.exists(cache_rds) && file.exists(cache_sha))

        # Offline reuse (update = FALSE) and failed refresh preserving existing cache
        missing_url <- paste0(to_file_url(remote), "/missing.rds")
        withr::with_options(list(eplusr.weather_db_url = missing_url), {
            expect_identical(
                readLines(download_weather(
                    "San.Francisco.*TMY3",
                    "sf2",
                    out,
                    "epw",
                    FALSE
                )),
                "EPW-SF"
            )
            err <- expect_error(
                download_weather(
                    "San.Francisco.*TMY3",
                    ask = FALSE,
                    update = TRUE
                ),
                class = "eplusr_error_weather_db_download"
            )
            expect_null(conditionCall(err))
        })

        # Remote checksum / schema failures on update = TRUE keep v1 cache intact
        bad_rds <- file.path(remote, "bad.rds")
        write_db(bad_rds, db_v1[0L], "gnu")
        withr::with_options(
            list(eplusr.weather_db_url = to_file_url(bad_rds)),
            {
                expect_error(
                    download_weather(
                        "San.Francisco.*TMY3",
                        ask = FALSE,
                        update = TRUE
                    ),
                    class = "eplusr_error_weather_db_invalid"
                )
            }
        )
        writeLines(strrep("0", 64L), paste0(bad_rds, ".sha256"))
        withr::with_options(
            list(eplusr.weather_db_url = to_file_url(bad_rds)),
            {
                expect_error(
                    download_weather(
                        "San.Francisco.*TMY3",
                        ask = FALSE,
                        update = TRUE
                    ),
                    class = "eplusr_error_weather_db_checksum"
                )
            }
        )
        expect_identical(
            readLines(download_weather(
                "San.Francisco.*TMY3",
                "sf3",
                out,
                "epw",
                FALSE
            )),
            "EPW-SF"
        )

        # v2 with plain 64-hex .sha256: cached stays v1, update = TRUE refreshes
        db_v2 <- make_weather_db(
            c(
                "USA_CA_San.Francisco.Intl.AP.724940_TMY3",
                "JPN_Tokyo.476620_TMY3"
            ),
            c(to_file_url(epw_sf), to_file_url(epw_tk))
        )
        write_db(rds, db_v2, "hex")
        expect_null(download_weather("JPN_Tokyo", ask = FALSE, update = FALSE))
        expect_identical(
            readLines(download_weather(
                "JPN_Tokyo",
                "tk",
                out,
                "epw",
                FALSE,
                update = TRUE
            )),
            "EPW-TK"
        )

        # Corrupt cached .sha256 warns and self-heals
        writeLines("corrupt", cache_sha)
        expect_warning(
            expect_null(download_weather("NO_MATCH", ask = FALSE)),
            class = "eplusr_warning_weather_db_cache_corrupt"
        )

        # Refresh from remote without .sha256 removes stale cached sidecar; corrupt RDS self-heals
        write_db(rds, db_v1, "none")
        expect_null(download_weather("JPN_Tokyo", ask = FALSE, update = TRUE))
        expect_false(file.exists(cache_sha))
        writeLines("corrupt-rds", cache_rds)
        expect_warning(
            expect_null(download_weather("NO_MATCH", ask = FALSE)),
            class = "eplusr_warning_weather_db_cache_corrupt"
        )
        expect_identical(nrow(readRDS(cache_rds)), 1L)
    })

    test_that("local path overrides and cold error paths", {
        work <- withr::local_tempdir()
        out <- file.path(work, "out")
        dir.create(out, recursive = TRUE, showWarnings = FALSE)
        epw <- file.path(work, "sample.epw")
        writeLines("EPW-LOCAL", epw)

        local_rds <- file.path(work, "local_weather_db.rds")
        db <- make_weather_db("CHN_Beijing.545110_CSWD", to_file_url(epw))
        local_sha <- write_db(local_rds, db, "hex")

        withr::local_envvar(R_USER_CACHE_DIR = file.path(work, "cache"))
        cache_rds <- file.path(
            tools::R_user_dir("eplusr", "cache"),
            "weather_db.rds"
        )

        # Local override (13-col DB + plain 64-hex .sha256) reads directly without touching cache
        withr::with_options(list(eplusr.weather_db_url = local_rds), {
            dl <- download_weather("Beijing.*CSWD", "bj", out, "epw", FALSE)
            expect_identical(readLines(dl), "EPW-LOCAL")
            expect_false(file.exists(cache_rds))

            writeLines("not-a-valid-sha256", local_sha)
            expect_error(
                download_weather("Beijing.*CSWD", ask = FALSE),
                class = "eplusr_error_weather_db_checksum"
            )
        })

        # Missing local path, directory path, invalid URL option, cold offline miss, invalid schema
        for (bad_path in c(file.path(work, "missing.rds"), work)) {
            withr::with_options(list(eplusr.weather_db_url = bad_path), {
                expect_error(
                    download_weather("Beijing", ask = FALSE),
                    class = "eplusr_error_weather_db_not_found"
                )
            })
        }
        withr::with_options(list(eplusr.weather_db_url = ""), {
            expect_error(
                download_weather("Beijing", ask = FALSE),
                class = "eplusr_error_weather_db_url"
            )
        })
        withr::with_options(
            list(
                eplusr.weather_db_url = paste0(
                    to_file_url(work),
                    "/offline_missing.rds"
                )
            ),
            {
                expect_error(
                    download_weather("Beijing", ask = FALSE),
                    regexp = "eplusr\\.weather_db_url",
                    class = "eplusr_error_weather_db_download"
                )
            }
        )
        bad_rds <- file.path(work, "bad_schema.rds")
        saveRDS(data.frame(title = "only_one_col"), bad_rds)
        withr::with_options(list(eplusr.weather_db_url = bad_rds), {
            expect_error(
                download_weather("only_one_col", ask = FALSE),
                class = "eplusr_error_weather_db_invalid"
            )
        })
        expect_false(file.exists(cache_rds))
    })
})
# }}}

# vim: set fdm=marker:
