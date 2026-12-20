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
        if (startsWith(norm, "/")) {
            paste0("file://", norm)
        } else {
            paste0("file:///", norm)
        }
    }

    make_weather_db <- function(
        titles,
        epw_urls,
        zip_urls = epw_urls,
        include_wmo_region = TRUE
    ) {
        n <- length(titles)
        dt <- data.table::data.table(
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
            zip_url = zip_urls,
            provider = rep("EnergyPlus.net", n)
        )
        if (include_wmo_region) {
            data.table::set(dt, NULL, "wmo_region", rep(4L, n))
        }
        dt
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

    test_that("WEATHER_DB is offloaded from sysdata.rda while OUTPUT_VARS and REPORTVAR_RULES remain", {
        ns <- asNamespace("eplusr")
        expect_false(exists("WEATHER_DB", envir = ns, inherits = FALSE))
        expect_true(exists("OUTPUT_VARS", envir = ns, inherits = FALSE))
        expect_true(exists("REPORTVAR_RULES", envir = ns, inherits = FALSE))
    })

    test_that("download_weather() caches remote weather_db.rds, verifies SHA-256, and refreshes on update = TRUE", {
        work_dir <- withr::local_tempdir()
        cache_root <- file.path(work_dir, "cache")
        remote_dir <- file.path(work_dir, "remote")
        out_dir <- file.path(work_dir, "out")
        dir.create(remote_dir, recursive = TRUE, showWarnings = FALSE)
        dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

        # Prepare dummy EPW files and version-1 weather DB with valid SHA-256 sidecar
        epw_sf <- file.path(remote_dir, "sf.epw")
        epw_tokyo <- file.path(remote_dir, "tokyo.epw")
        writeLines("EPW-SF-DATA", epw_sf)
        writeLines("EPW-TOKYO-DATA", epw_tokyo)

        rds_path <- file.path(remote_dir, "weather_db.rds")
        sha_path <- paste0(rds_path, ".sha256")
        db_v1 <- make_weather_db(
            "USA_CA_San.Francisco.Intl.AP.724940_TMY3",
            to_file_url(epw_sf)
        )
        saveRDS(db_v1, rds_path, compress = "xz", version = 2L)
        writeLines(sprintf("%s  weather_db.rds", sha256_of(rds_path)), sha_path)

        withr::local_envvar(R_USER_CACHE_DIR = cache_root)
        withr::local_options(eplusr.weather_db_url = to_file_url(rds_path))

        # Cold cache downloads index, caches RDS + SHA-256, and downloads weather file
        dl_sf <- download_weather(
            "San.Francisco.*TMY3",
            filename = "sf_local",
            dir = out_dir,
            type = "epw",
            ask = FALSE
        )
        expect_identical(readLines(dl_sf), "EPW-SF-DATA")

        # Legacy 6-argument positional call remains backward compatible
        dl_pos <- download_weather(
            "San.Francisco.*TMY3",
            "sf_pos",
            out_dir,
            "epw",
            FALSE,
            3
        )
        expect_identical(readLines(dl_pos), "EPW-SF-DATA")

        cache_rds <- file.path(
            tools::R_user_dir("eplusr", "cache"),
            "weather_db.rds"
        )
        cache_sha <- paste0(cache_rds, ".sha256")
        expect_true(file.exists(cache_rds))
        expect_true(file.exists(cache_sha))

        # Offline reuse: unreachable URL still succeeds from cache when update = FALSE
        missing_url <- paste0(
            to_file_url(remote_dir),
            "/does-not-exist-weather_db.rds"
        )
        withr::with_options(list(eplusr.weather_db_url = missing_url), {
            dl_cached <- download_weather(
                "San.Francisco.*TMY3",
                filename = "sf_cached",
                dir = out_dir,
                type = "epw",
                ask = FALSE,
                update = FALSE
            )
            expect_identical(readLines(dl_cached), "EPW-SF-DATA")

            # Explicit refresh failure leaves existing cache intact
            err_dl <- expect_error(
                download_weather(
                    "San.Francisco.*TMY3",
                    ask = FALSE,
                    update = TRUE
                ),
                class = "eplusr_error_weather_db_download"
            )
            expect_null(conditionCall(err_dl))
            expect_true(file.exists(cache_rds))
        })

        # Refresh failure on remote checksum or schema leaves existing v1 cache intact
        bad_schema_rds <- file.path(remote_dir, "bad_schema_weather_db.rds")
        bad_schema_sha <- paste0(bad_schema_rds, ".sha256")
        saveRDS(db_v1[0L], bad_schema_rds, compress = "xz", version = 2L)
        writeLines(
            sprintf("%s  bad_schema_weather_db.rds", sha256_of(bad_schema_rds)),
            bad_schema_sha
        )

        bad_sha_rds <- file.path(remote_dir, "bad_sha_weather_db.rds")
        bad_sha_file <- paste0(bad_sha_rds, ".sha256")
        saveRDS(db_v1, bad_sha_rds, compress = "xz", version = 2L)
        writeLines(strrep("0", 64L), bad_sha_file)

        withr::with_options(
            list(eplusr.weather_db_url = to_file_url(bad_sha_rds)),
            {
                expect_error(
                    download_weather(
                        "San.Francisco.*TMY3",
                        ask = FALSE,
                        update = TRUE
                    ),
                    class = "eplusr_error_weather_db_checksum"
                )
                dl_after_bad_sha <- download_weather(
                    "San.Francisco.*TMY3",
                    filename = "sf_after_bad_sha",
                    dir = out_dir,
                    type = "epw",
                    ask = FALSE,
                    update = FALSE
                )
                expect_identical(readLines(dl_after_bad_sha), "EPW-SF-DATA")
            }
        )

        withr::with_options(
            list(eplusr.weather_db_url = to_file_url(bad_schema_rds)),
            {
                expect_error(
                    download_weather(
                        "San.Francisco.*TMY3",
                        ask = FALSE,
                        update = TRUE
                    ),
                    class = "eplusr_error_weather_db_invalid"
                )
                dl_after_bad_schema <- download_weather(
                    "San.Francisco.*TMY3",
                    filename = "sf_after_bad_schema",
                    dir = out_dir,
                    type = "epw",
                    ask = FALSE,
                    update = FALSE
                )
                expect_identical(readLines(dl_after_bad_schema), "EPW-SF-DATA")
            }
        )

        # Publish version-2 index with plain 64-hex SHA-256 (no filename suffix);
        # update = FALSE stays cached, update = TRUE refreshes
        db_v2 <- make_weather_db(
            c(
                "USA_CA_San.Francisco.Intl.AP.724940_TMY3",
                "JPN_Tokyo.476620_TMY3"
            ),
            c(to_file_url(epw_sf), to_file_url(epw_tokyo))
        )
        saveRDS(db_v2, rds_path, compress = "xz", version = 2L)
        writeLines(toupper(sha256_of(rds_path)), sha_path)

        expect_null(download_weather("JPN_Tokyo", ask = FALSE, update = FALSE))

        dl_tokyo <- download_weather(
            "JPN_Tokyo",
            filename = "tokyo_local",
            dir = out_dir,
            type = "epw",
            ask = FALSE,
            update = TRUE
        )
        expect_identical(readLines(dl_tokyo), "EPW-TOKYO-DATA")
        expect_true(file.exists(cache_sha))

        # Refreshing from a remote source without a .sha256 removes the stale cached sidecar
        unlink(sha_path, force = TRUE, expand = FALSE)
        saveRDS(db_v1, rds_path, compress = "xz", version = 2L)
        expect_null(download_weather("JPN_Tokyo", ask = FALSE, update = TRUE))
        expect_false(file.exists(cache_sha))
        expect_silent(expect_null(download_weather(
            "JPN_Tokyo",
            ask = FALSE,
            update = FALSE
        )))
    })

    test_that("download_weather() supports local weather_db.rds path overrides and enforces SHA-256", {
        work_dir <- withr::local_tempdir()
        cache_root <- file.path(work_dir, "cache")
        out_dir <- file.path(work_dir, "out")
        dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

        epw_path <- file.path(work_dir, "sample.epw")
        writeLines("EPW-LOCAL-OVERRIDE", epw_path)
        epw_url <- to_file_url(epw_path)

        db <- make_weather_db("CHN_Beijing.545110_CSWD", epw_url)
        local_rds <- file.path(work_dir, "local_weather_db.rds")
        saveRDS(db, local_rds, compress = "xz", version = 2L)

        withr::local_envvar(R_USER_CACHE_DIR = cache_root)
        withr::local_options(eplusr.weather_db_url = local_rds)

        # Local file override works directly without populating remote cache
        dl <- download_weather(
            "Beijing.*CSWD",
            filename = "bj",
            dir = out_dir,
            type = "epw",
            ask = FALSE
        )
        expect_identical(readLines(dl), "EPW-LOCAL-OVERRIDE")
        expect_false(file.exists(file.path(
            tools::R_user_dir("eplusr", "cache"),
            "weather_db.rds"
        )))

        # Custom 13-column local weather_db.rds (without optional wmo_region) succeeds cleanly
        db_13 <- make_weather_db(
            "CHN_Beijing.545110_CSWD",
            epw_url,
            include_wmo_region = FALSE
        )
        local_rds_13 <- file.path(work_dir, "local_weather_db_13.rds")
        saveRDS(db_13, local_rds_13, compress = "xz", version = 2L)
        withr::with_options(list(eplusr.weather_db_url = local_rds_13), {
            dl_13 <- download_weather(
                "Beijing.*CSWD",
                filename = "bj_13",
                dir = out_dir,
                type = "epw",
                ask = FALSE
            )
            expect_identical(readLines(dl_13), "EPW-LOCAL-OVERRIDE")
        })

        # Companion plain 64-hex .sha256 verifies and reads directly without populating remote cache
        local_sha <- paste0(local_rds, ".sha256")
        writeLines(sha256_of(local_rds), local_sha)
        dl_plain_sha <- download_weather(
            "Beijing.*CSWD",
            filename = "bj_sha",
            dir = out_dir,
            type = "epw",
            ask = FALSE
        )
        expect_identical(readLines(dl_plain_sha), "EPW-LOCAL-OVERRIDE")
        expect_false(file.exists(file.path(
            tools::R_user_dir("eplusr", "cache"),
            "weather_db.rds"
        )))

        # Companion .sha256 mismatch aborts cleanly without leaking internal helper calls
        writeLines(
            paste0(strrep("0", 64L), "  local_weather_db.rds"),
            local_sha
        )
        err_sha <- expect_error(
            download_weather("Beijing.*CSWD", ask = FALSE),
            class = "eplusr_error_weather_db_checksum"
        )
        expect_null(conditionCall(err_sha))

        # Missing local override path or directory gives an actionable error
        withr::with_options(
            list(eplusr.weather_db_url = file.path(work_dir, "missing.rds")),
            {
                err_missing <- expect_error(
                    download_weather("Beijing.*CSWD", ask = FALSE),
                    class = "eplusr_error_weather_db_not_found"
                )
                expect_null(conditionCall(err_missing))
            }
        )
        withr::with_options(
            list(eplusr.weather_db_url = work_dir),
            {
                expect_error(
                    download_weather("Beijing.*CSWD", ask = FALSE),
                    class = "eplusr_error_weather_db_not_found"
                )
            }
        )
    })

    test_that("download_weather() handles checksum errors, missing sidecars, corrupt caches, and offline cold misses", {
        work_dir <- withr::local_tempdir()
        cache_root <- file.path(work_dir, "cache")
        remote_dir <- file.path(work_dir, "remote")
        dir.create(remote_dir, recursive = TRUE, showWarnings = FALSE)
        remote_base <- to_file_url(remote_dir)

        db <- make_weather_db(
            "USA_NY_New.York.725033_TMY3",
            "https://example.invalid/ny.epw"
        )

        rds_path <- file.path(remote_dir, "weather_db.rds")
        sha_path <- paste0(rds_path, ".sha256")
        rds_url <- paste0(remote_base, "/weather_db.rds")
        saveRDS(db, rds_path, compress = "xz", version = 2L)

        withr::local_envvar(R_USER_CACHE_DIR = cache_root)

        # Offline cold miss reports actionable error mentioning URL option and cache path
        withr::with_options(
            list(
                eplusr.weather_db_url = paste0(
                    remote_base,
                    "/offline_missing.rds"
                )
            ),
            {
                expect_error(
                    download_weather("New.York", ask = FALSE),
                    regexp = "eplusr\\.weather_db_url",
                    class = "eplusr_error_weather_db_download"
                )
            }
        )

        # Invalid eplusr.weather_db_url option value aborts cleanly
        withr::with_options(list(eplusr.weather_db_url = ""), {
            err_url <- expect_error(
                download_weather("New.York", ask = FALSE),
                class = "eplusr_error_weather_db_url"
            )
            expect_null(conditionCall(err_url))
        })

        # Remote mismatching SHA-256 aborts and does not poison the cache
        writeLines(paste0(strrep("f", 64L), "  weather_db.rds"), sha_path)
        cache_rds <- file.path(
            tools::R_user_dir("eplusr", "cache"),
            "weather_db.rds"
        )
        withr::with_options(list(eplusr.weather_db_url = rds_url), {
            expect_error(
                download_weather("New.York", ask = FALSE),
                class = "eplusr_error_weather_db_checksum"
            )
            expect_false(file.exists(cache_rds))

            # Malformed SHA-256 sidecar also aborts cleanly
            writeLines("not-a-valid-sha256", sha_path)
            expect_error(
                download_weather("New.York", ask = FALSE),
                class = "eplusr_error_weather_db_checksum"
            )
            expect_false(file.exists(cache_rds))

            # Mirror without .sha256 sidecar succeeds gracefully and caches weather_db.rds
            unlink(sha_path, force = TRUE, expand = FALSE)
            expect_null(download_weather("NO_MATCH_STATION", ask = FALSE))
            expect_true(file.exists(cache_rds))

            # Corrupted cached RDS warns and self-heals by re-downloading from source URL
            writeLines("corrupt-rds-bytes", cache_rds)
            expect_warning(
                expect_null(download_weather("NO_MATCH_STATION", ask = FALSE)),
                class = "eplusr_warning_weather_db_cache_corrupt"
            )
            expect_identical(nrow(readRDS(cache_rds)), 1L)

            # Corrupted cached .sha256 sidecar also warns and self-heals from valid remote source
            writeLines(
                sprintf("%s  weather_db.rds", sha256_of(rds_path)),
                sha_path
            )
            expect_null(download_weather(
                "NO_MATCH_STATION",
                ask = FALSE,
                update = TRUE
            ))
            cache_sha <- paste0(cache_rds, ".sha256")
            expect_true(file.exists(cache_sha))

            writeLines("corrupt-sha256", cache_sha)
            expect_warning(
                expect_null(download_weather("NO_MATCH_STATION", ask = FALSE)),
                class = "eplusr_warning_weather_db_cache_corrupt"
            )
            expect_silent(expect_null(download_weather(
                "NO_MATCH_STATION",
                ask = FALSE
            )))
        })

        # Invalid RDS schema aborts cleanly without leaking internal helper calls
        bad_rds <- file.path(work_dir, "bad_schema.rds")
        saveRDS(data.frame(title = "only_one_col"), bad_rds)
        withr::with_options(list(eplusr.weather_db_url = bad_rds), {
            err_invalid <- expect_error(
                download_weather("only_one_col", ask = FALSE),
                class = "eplusr_error_weather_db_invalid"
            )
            expect_null(conditionCall(err_invalid))
        })
    })
})
# }}}

# vim: set fdm=marker:
