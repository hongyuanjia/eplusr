test_that("DuckDB SQLite quoting, extension loading, and attach error handling", {
    skip_on_cran()

    expect_equal(.sql_sep(c("Annual", "O'Brien")), "'annual','o''brien'")
    expect_equal(
        .sql_sep(c("Annual", "O'Brien"), ignore_case = FALSE),
        "'Annual','O''Brien'"
    )
    expect_equal(
        .sql_make(c("Annual", "O'Brien"), sql_col = "report_name"),
        "lower(report_name) IN ('annual','o''brien')"
    )

    calls <- character()
    expect_true(with_mocked_bindings(
        install_duckdb_sqlite(),
        sql_exec = function(sql, conn) {
            calls <<- c(calls, sql)
            0
        },
        .package = "duckdb"
    ))
    expect_equal(calls, "INSTALL sqlite")

    expect_error(
        with_mocked_bindings(
            install_duckdb_sqlite(),
            sql_exec = function(sql, conn) {
                stop("offline install", call. = FALSE)
            },
            .package = "duckdb"
        ),
        "network, proxy, or offline",
        class = "eplusr_error_duckdb_sqlite_install"
    )

    path <- tempfile(fileext = ".sql")
    file.create(path)
    on.exit(unlink(path, expand = FALSE), add = TRUE)

    calls <- character()
    expect_error(
        with_mocked_bindings(
            conn_sql(path),
            sql_exec = function(sql, conn) {
                calls <<- c(calls, sql)
                stop("load failed", call. = FALSE)
            },
            .package = "duckdb"
        ),
        "install_duckdb_sqlite",
        class = "eplusr_error_duckdb_sqlite_extension"
    )
    expect_equal(calls, "LOAD sqlite")

    calls <- character()
    expect_error(
        with_mocked_bindings(
            conn_sql(path),
            sql_exec = function(sql, conn) {
                sql <- as.character(sql)
                calls <<- c(calls, sql)
                if (grepl("^ATTACH ", sql)) {
                    stop("attach failed", call. = FALSE)
                }
                0
            },
            .package = "duckdb"
        ),
        "Failed to attach EnergyPlus SQLite output",
        class = "eplusr_error_duckdb_sqlite_attach"
    )
    expect_equal(calls[[1L]], "LOAD sqlite")
    expect_match(
        calls[[2L]],
        "^ATTACH '.+' AS eplus_sql \\(TYPE sqlite, READ_ONLY\\)$"
    )

    calls <- character()
    con <- with_mocked_bindings(
        conn_sql(path),
        sql_exec = function(sql, conn) {
            calls <<- c(calls, as.character(sql))
            0
        },
        .package = "duckdb"
    )
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    expect_true(duckdb::dbIsValid(con))
    expect_equal(calls[[1L]], "LOAD sqlite")
    expect_equal(calls[[3L]], "USE eplus_sql")

    expect_error(
        with_mocked_bindings(
            read_sql_table(path, "Zones"),
            sql_exec = function(sql, conn) 0,
            sql_query = function(sql, conn) stop("query failed", call. = FALSE),
            .package = "duckdb"
        ),
        "query failed"
    )
})

test_that("Sql methods", {
    skip_on_cran()

    bundle <- latest_output_bundle()
    expect_s3_class(job <- bundle$job, "EplusJob")
    expect_silent(sql <- eplus_sql(job$locate_output(".sql")))

    expect_output(sql$print())
    expect_output(str(sql))
    expect_type(format(sql), "character")

    # path
    expect_equal(sql$path(), normalizePath(job$locate_output(".sql")))
    expect_equal(sql$path_idf(), normalizePath(job$locate_output(".idf")))

    # can get all table names
    expect_equal(length(sql$list_table()), 44L)

    # can read table
    expect_error(sql$read_table("a"), "no such table")
    expect_s3_class(sql$read_table("Zones"), "data.table")

    # can read report data dictionary
    expect_s3_class(sql$report_data_dict(), "data.table")

    # can read report data
    expect_equal(nrow(sql$report_data(sql$report_data_dict())), 3840L)
    expect_equal(nrow(sql$report_data()), 3840L)
    expect_equal(
        nrow(sql$report_data(
            name = sql$report_data_dict()[is.na(key_value), name]
        )),
        1344L
    )
    expect_equal(
        nrow(sql$report_data(
            "TRANSFORMER 1",
            "Transformer Load Loss Rate"
        )),
        192L
    )
    expect_equal(
        nrow(sql$report_data(
            "TRANSFORMER 1",
            "Transformer Load Loss Rate"
        )),
        192L
    )
    expect_equal(
        year(
            sql$report_data(
                "TRANSFORMER 1",
                "Transformer Load Loss Rate",
                year = 2010
            )$datetime
        ),
        rep(2010, 192)
    )
    expect_equal(
        lubridate::tz(sql$report_data(tz = "Asia/Shanghai")$datetime),
        "Asia/Shanghai"
    )
    expect_equal(sql$report_data(case = "test")$case, rep("test", 3840))
    expect_equal(
        names(sql$report_data(all = TRUE)),
        c(
            "case",
            "datetime",
            "month",
            "day",
            "hour",
            "minute",
            "dst",
            "interval",
            "simulation_days",
            "day_type",
            "environment_name",
            "environment_period_index",
            "is_meter",
            "type",
            "index_group",
            "timestep_type",
            "key_value",
            "name",
            "reporting_frequency",
            "schedule_name",
            "units",
            "value"
        )
    )
    expect_error(sql$report_data(period = seq(1, 5, 1)), class = "eplusr_error")
    expect_equal(
        nrow(sql$report_data(
            period = seq(
                lubridate::ymd("2019-01-14"),
                lubridate::ymd("2019-01-15"),
                "1 day"
            )
        )),
        1920
    )
    expect_equal(
        nrow(sql$report_data(
            period = seq(
                lubridate::ymd_hms("2019-01-14 0:0:0"),
                lubridate::ymd_hms("2019-01-15 0:0:0"),
                "15 min"
            )
        )),
        1900
    )
    expect_equal(nrow(sql$report_data(month = 1)), 1920)
    expect_equal(nrow(sql$report_data(month = 1, day = 14:15)), 1920)
    expect_equal(nrow(sql$report_data(month = 1, hour = 1)), 80)
    expect_equal(nrow(sql$report_data(minute = 0)), 960)
    expect_equal(nrow(sql$report_data(interval = 15)), 3840)
    expect_equal(nrow(sql$report_data(simulation_days = 1)), 3840)
    expect_error(sql$report_data(day_type = "what"))
    expect_equal(nrow(sql$report_data(day_type = "weekday")), 3840)
    expect_equal(nrow(sql$report_data(day_type = "weekend")), 0)
    expect_equal(nrow(sql$report_data(day_type = "customday")), 0)
    expect_equal(nrow(sql$report_data(day_type = "specialday")), 0)
    expect_equal(nrow(sql$report_data(day_type = "tuesday")), 3840)
    expect_equal(nrow(sql$report_data(day_type = "normalday")), 3840)
    expect_equal(nrow(sql$report_data(day_type = "designday")), 0)
    expect_equal(nrow(sql$report_data(environment_name = "WINTERDAY")), 1920)

    expect_equal(nrow(sql$tabular_data()), 12162L)
    expect_equal(
        nrow(sql$tabular_data(
            report_name = c(
                "AnnualBuildingUtilityPerformanceSummary",
                "Initialization Summary"
            )
        )),
        857L
    )
    expect_equal(
        nrow(sql$tabular_data(table_name = "Site and Source Energy")),
        12
    )
    expect_equal(nrow(sql$tabular_data(column_name = "Total Energy")), 4)
    expect_equal(nrow(sql$tabular_data(row_name = "Total Site Energy")), 3)
    # can convert to wide table
    expect_silent(
        tab <- sql$tabular_data(
            row_name = "Total Site Energy",
            wide = TRUE,
            case = NULL
        )
    )
    expect_equal(
        names(tab),
        "AnnualBuildingUtilityPerformanceSummary.Entire Facility.Site and Source Energy"
    )

    expect_equal(
        ignore_attr = TRUE,
        sql$tabular_data(table_name = "Site and Source Energy", wide = TRUE)[[
            1
        ]][,
            lapply(.SD, class)
        ],
        data.table(
            case = "character",
            report_name = "character",
            report_for = "character",
            table_name = "character",
            row_name = "character",
            `Total Energy [GJ]` = "numeric",
            `Energy Per Total Building Area [MJ/m2]` = "numeric",
            `Energy Per Conditioned Building Area [MJ/m2]` = "numeric"
        )
    )
    expect_equal(
        ignore_attr = TRUE,
        tab[[1L]][, lapply(.SD, class)],
        data.table(
            report_name = "character",
            report_for = "character",
            table_name = "character",
            row_name = "character",
            `Total Energy [GJ]` = "numeric",
            `Energy Per Total Building Area [MJ/m2]` = "numeric",
            `Energy Per Conditioned Building Area [MJ/m2]` = "numeric"
        )
    )

    # can get path
    if (!is_macos()) expect_equal(sql$path(), job$locate_output(".sql"))
})

test_that("Data extraction", {
    skip_on_cran()

    # can handle multiple time resolution
    bundle <- latest_output_bundle()
    example <- list(
        idf = tempfile(fileext = ".idf"),
        epw = tempfile(fileext = ".epw")
    )
    expect_true(file.copy(bundle$idf_path, example$idf))
    expect_true(file.copy(bundle$epw_path, example$epw))
    all_freq <- c(
        "Detailed",
        "Timestep",
        "Hourly",
        "Daily",
        "Monthly",
        "RunPeriod",
        "Environment",
        "Annual"
    )
    idf <- read_idf(example$idf)
    job <- bundle$job
    # remove original run periods
    idf$RunPeriod <- NULL
    # define new run periods
    idf$add(
        RunPeriod = list("Long", 1, 1, NULL, 12, 31),
        RunPeriod = list("Short", 7, 1, NULL, 8, 15)
    )

    # add new output variables to cover all possible report frequency
    idf$`Output:Variable` <- NULL
    idf$`Output:Meter:MeterFileOnly` <- NULL
    rdd <- job$read_rdd()[seq_along(all_freq)][,
        reporting_frequency := all_freq
    ]
    mdd <- job$read_mdd()[seq_along(all_freq)][,
        reporting_frequency := all_freq
    ]
    idf$load(rdd_to_load(rdd))
    idf$load(mdd_to_load(mdd))

    # save as temp file
    idf$save(tempfile(fileext = ".idf"))
    # run with weather file
    job <- idf$run(example$epw, echo = FALSE)

    res1 <- job$report_data(wide = TRUE)
    res2 <- job$report_data(all = TRUE, wide = TRUE)
    expect_equal(nrow(res1), nrow(res2))
    expect_silent(data_all <- job$report_data(all = TRUE))

    # EnergyPlus stores Detailed/Timestep using canonical SQLite names and
    # combines RunPeriod/Environment under the same Run Period frequency.
    dict <- job$report_data_dict()
    actual_freq <- dict[, .N, by = reporting_frequency]
    expected_freq <- data.table(
        reporting_frequency = c(
            "HVAC System Timestep",
            "Zone Timestep",
            "Hourly",
            "Daily",
            "Monthly",
            "Run Period",
            "Annual"
        ),
        N = c(2L, 2L, 2L, 2L, 2L, 4L, 2L)
    )
    expect_equal(
        setorder(actual_freq, reporting_frequency),
        setorder(expected_freq, reporting_frequency)
    )

    # Verify every real frequency in the single long and wide extraction from
    # the authoritative latest-version SQLite output.
    for (freq in expected_freq$reporting_frequency) {
        item <- dict[reporting_frequency == freq][1L]
        expect_true(freq %in% data_all$reporting_frequency)
        expect_true(any(stri_detect_fixed(names(res2), item$name)))
    }

    clean_wd(example$idf)
    unlink(c(example$idf, example$epw))
})

# Helper to build a lightweight EnergyPlus-schema SQLite fixture using DuckDB
make_test_eplus_sql <- function(
    path = tempfile(fileext = ".sql"),
    env_name = "RUN PERIOD 1",
    month = c(1L, 1L, 1L, 1L),
    day = c(1L, 1L, 1L, 1L),
    hour = c(1L, 2L, 3L, 4L),
    minute = c(0L, 0L, 0L, 0L),
    day_type = rep("Sunday", length(hour)),
    values = seq_len(length(hour)) * 10.0,
    tabular_rows = NULL
) {
    con <- duckdb::dbConnect(
        suppressMessages(duckdb::duckdb()),
        dbdir = ":memory:"
    )
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    duckdb::sql_exec("LOAD sqlite", conn = con)
    duckdb::sql_exec(
        paste0(
            "ATTACH ",
            duckdb::dbQuoteLiteral(con, path),
            " AS w (TYPE sqlite)"
        ),
        conn = con
    )
    on.exit(
        tryCatch(duckdb::sql_exec("DETACH w", conn = con), error = function(e) {
            NULL
        }),
        add = TRUE
    )

    duckdb::sql_exec(
        "CREATE TABLE w.EnvironmentPeriods (EnvironmentPeriodIndex INTEGER, SimulationIndex INTEGER, EnvironmentName VARCHAR, EnvironmentType INTEGER)",
        conn = con
    )
    duckdb::sql_exec(
        sprintf(
            "INSERT INTO w.EnvironmentPeriods VALUES (1, 1, '%s', 3)",
            gsub("'", "''", env_name, fixed = TRUE)
        ),
        conn = con
    )

    duckdb::sql_exec(
        "CREATE TABLE w.ReportDataDictionary (ReportDataDictionaryIndex INTEGER, IsMeter INTEGER, Type VARCHAR, IndexGroup VARCHAR, TimestepType VARCHAR, KeyValue VARCHAR, Name VARCHAR, ReportingFrequency VARCHAR, ScheduleName VARCHAR, Units VARCHAR)",
        conn = con
    )
    duckdb::sql_exec(
        paste(
            "INSERT INTO w.ReportDataDictionary VALUES",
            "(1, 1, 'Sum', 'Facility:Electricity', 'Zone', '', 'Electricity:Facility', 'Hourly', '', 'J'),",
            "(2, 0, 'Avg', 'Zone', 'Zone', 'Environment', 'Site Outdoor Air Drybulb Temperature', 'Hourly', '', 'C'),",
            "(3, 1, 'Sum', 'Facility:Gas', 'Zone', '', 'NaturalGas:Facility', 'Hourly', '', 'J')"
        ),
        conn = con
    )

    n_t <- length(hour)
    time_df <- data.frame(
        TimeIndex = seq_len(n_t),
        Year = rep(0L, n_t),
        Month = as.integer(month),
        Day = as.integer(day),
        Hour = as.integer(hour),
        Minute = as.integer(minute),
        Dst = rep(0L, n_t),
        Interval = rep(60L, n_t),
        IntervalType = rep(1L, n_t),
        SimulationDays = rep(1L, n_t),
        DayType = as.character(day_type),
        EnvironmentPeriodIndex = rep(1L, n_t),
        WarmupFlag = rep(0L, n_t),
        stringsAsFactors = FALSE
    )
    duckdb::duckdb_register(con, "tmp_time", time_df, overwrite = TRUE)
    duckdb::sql_exec(
        "CREATE TABLE w.Time AS SELECT * FROM tmp_time",
        conn = con
    )
    duckdb::duckdb_unregister(con, "tmp_time")

    rd_df <- data.frame(
        ReportDataIndex = seq_len(n_t * 3L),
        TimeIndex = rep(seq_len(n_t), times = 3L),
        ReportDataDictionaryIndex = rep(1:3, each = n_t),
        Value = c(values, values + 100, values + 200),
        stringsAsFactors = FALSE
    )
    duckdb::duckdb_register(con, "tmp_rd", rd_df, overwrite = TRUE)
    duckdb::sql_exec(
        "CREATE TABLE w.ReportData AS SELECT * FROM tmp_rd",
        conn = con
    )
    duckdb::duckdb_unregister(con, "tmp_rd")

    # TabularData + Strings
    if (is.null(tabular_rows)) {
        tabular_rows <- data.frame(
            report_name = c("ABUPS", "ABUPS"),
            report_for = c("Entire Facility", "Entire Facility"),
            table_name = c("End Uses", "End Uses"),
            column_name = c("Electricity", "Note"),
            row_name = c("Heating", "Heating"),
            units = c("GJ", ""),
            value = c("12.5", "ok"),
            stringsAsFactors = FALSE
        )
    }
    all_str <- unique(c(
        tabular_rows$report_name,
        tabular_rows$report_for,
        tabular_rows$table_name,
        tabular_rows$column_name,
        tabular_rows$row_name,
        tabular_rows$units
    ))
    str_df <- data.frame(
        StringIndex = seq_along(all_str),
        Value = all_str,
        stringsAsFactors = FALSE
    )
    td_df <- data.frame(
        TabularDataIndex = seq_len(nrow(tabular_rows)),
        ReportNameIndex = match(tabular_rows$report_name, all_str),
        ReportForStringIndex = match(tabular_rows$report_for, all_str),
        TableNameIndex = match(tabular_rows$table_name, all_str),
        ColumnNameIndex = match(tabular_rows$column_name, all_str),
        RowNameIndex = match(tabular_rows$row_name, all_str),
        UnitsIndex = match(tabular_rows$units, all_str),
        Value = as.character(tabular_rows$value),
        stringsAsFactors = FALSE
    )
    duckdb::duckdb_register(con, "tmp_str", str_df, overwrite = TRUE)
    duckdb::duckdb_register(con, "tmp_td", td_df, overwrite = TRUE)
    duckdb::sql_exec(
        "CREATE TABLE w.Strings AS SELECT * FROM tmp_str",
        conn = con
    )
    duckdb::sql_exec(
        "CREATE TABLE w.TabularData AS SELECT * FROM tmp_td",
        conn = con
    )
    duckdb::duckdb_unregister(con, "tmp_str")
    duckdb::duckdb_unregister(con, "tmp_td")

    path
}

test_that("Batch SQL helpers match single-case outputs identically on real EnergyPlus SQLite", {
    skip_on_cran()

    bundle <- latest_output_bundle()
    sql_path <- bundle$job$locate_output(".sql")
    sqls <- c(sql_path, sql_path)
    idx <- c(2L, 5L)
    cases <- c("case_b", "case_e")

    # report_data parity: long, all = TRUE, wide = TRUE
    rd_single_1 <- get_sql_report_data(
        sql_path,
        index = 2L,
        case = "case_b",
        tz = "UTC"
    )
    rd_single_2 <- get_sql_report_data(
        sql_path,
        index = 5L,
        case = "case_e",
        tz = "UTC"
    )
    rd_batch <- sql_batch_report_data(
        sqls,
        index = idx,
        case = cases,
        tz = "UTC"
    )
    expect_identical(rd_batch, rbindlist(list(rd_single_1, rd_single_2)))
    expect_identical(
        sql_batch_report_data(
            sqls[1L],
            index = idx[1L],
            case = cases[1L],
            tz = "UTC"
        ),
        rd_single_1
    )

    rd_all_single <- rbindlist(list(
        get_sql_report_data(
            sql_path,
            index = 2L,
            case = "case_b",
            all = TRUE,
            tz = "UTC"
        ),
        get_sql_report_data(
            sql_path,
            index = 5L,
            case = "case_e",
            all = TRUE,
            tz = "UTC"
        )
    ))
    rd_all_batch <- sql_batch_report_data(
        sqls,
        index = idx,
        case = cases,
        all = TRUE,
        tz = "UTC"
    )
    expect_identical(rd_all_batch, rd_all_single)

    rd_wide_single <- rbindlist(list(
        get_sql_report_data(
            sql_path,
            index = 2L,
            case = "case_b",
            wide = TRUE,
            tz = "UTC"
        ),
        get_sql_report_data(
            sql_path,
            index = 5L,
            case = "case_e",
            wide = TRUE,
            tz = "UTC"
        )
    ))
    rd_wide_batch <- sql_batch_report_data(
        sqls,
        index = idx,
        case = cases,
        wide = TRUE,
        tz = "UTC"
    )
    expect_identical(rd_wide_batch, rd_wide_single)

    # tabular_data parity: long and wide (including n_sql == 1L fast path)
    tab_long_1 <- get_sql_tabular_data(
        sql_path,
        index = 2L,
        case = "case_b",
        table_name = "Site and Source Energy"
    )
    tab_long_single <- rbindlist(list(
        tab_long_1,
        get_sql_tabular_data(
            sql_path,
            index = 5L,
            case = "case_e",
            table_name = "Site and Source Energy"
        )
    ))
    tab_long_batch <- sql_batch_tabular_data(
        sqls,
        index = idx,
        case = cases,
        table_name = "Site and Source Energy"
    )
    expect_equal(tab_long_batch, tab_long_single)
    expect_equal(
        sql_batch_tabular_data(
            sqls[1L],
            index = idx[1L],
            case = cases[1L],
            table_name = "Site and Source Energy"
        ),
        tab_long_1
    )

    tab_wide_single_1 <- get_sql_tabular_data(
        sql_path,
        index = 2L,
        case = "case_b",
        wide = TRUE,
        string_value = FALSE
    )
    tab_wide_single_2 <- get_sql_tabular_data(
        sql_path,
        index = 5L,
        case = "case_e",
        wide = TRUE,
        string_value = FALSE
    )
    tab_wide_batch <- sql_batch_tabular_data(
        sqls,
        index = idx,
        case = cases,
        wide = TRUE,
        string_value = FALSE
    )
    expect_equal(names(tab_wide_batch), names(tab_wide_single_1))
    for (nm in names(tab_wide_batch)) {
        expect_equal(
            tab_wide_batch[[nm]],
            rbindlist(
                list(tab_wide_single_1[[nm]], tab_wide_single_2[[nm]]),
                fill = TRUE
            )
        )
    }
})

test_that("TabularData uses adaptive integer-index decoding and integer predicate pushdown", {
    skip_on_cran()

    # Build a SQLite fixture with >70 distinct row names to exercise =, BETWEEN, IN, and SEMI JOIN pushdown
    n_rows <- 80L
    tab_rows <- data.frame(
        report_name = rep(c("ABUPS", "InitSummary"), each = n_rows / 2L),
        report_for = rep("Entire Facility", n_rows),
        table_name = rep(c("TblA", "TblB", "TblC", "TblD"), each = n_rows / 4L),
        column_name = rep(
            c("Energy", "SciVal", "SpaceUnit", "Label"),
            times = n_rows / 4L
        ),
        row_name = sprintf("Row_%03d", seq_len(n_rows)),
        units = rep(c("GJ", "", " ", ""), times = n_rows / 4L),
        value = rep(
            c("12.5", "1.25e-3", "  -4.2E+2", "alpha"),
            times = n_rows / 4L
        ),
        stringsAsFactors = FALSE
    )
    f1 <- make_test_eplus_sql(tabular_rows = tab_rows)
    f2 <- make_test_eplus_sql(tabular_rows = tab_rows)
    on.exit(unlink(c(f1, f2)), add = TRUE)

    capture_td <- function(expr) {
        queries <- character()
        registered <- character()
        unregistered <- character()
        orig_query <- duckdb::sql_query
        orig_reg <- duckdb::duckdb_register
        orig_unreg <- duckdb::duckdb_unregister

        res <- with_mocked_bindings(
            force(expr),
            sql_query = function(sql, conn) {
                queries <<- c(queries, as.character(sql))
                orig_query(sql, conn = conn)
            },
            duckdb_register = function(conn, name, df, ...) {
                registered <<- c(registered, name)
                orig_reg(conn, name, df, ...)
            },
            duckdb_unregister = function(conn, name, ...) {
                unregistered <<- c(unregistered, name)
                orig_unreg(conn, name, ...)
            },
            .package = "duckdb"
        )
        list(
            res = res,
            queries = queries,
            registered = registered,
            unregistered = unregistered
        )
    }

    # Unfiltered: reads Strings once + scans TabularData integers without any INNER JOIN Strings
    c_all <- capture_td(get_sql_tabular_data(f1, case = "c1"))
    expect_false(any(grepl("INNER JOIN Strings", c_all$queries, fixed = TRUE)))
    expect_equal(sum(grepl("FROM Strings\\b", c_all$queries)), 1L)
    expect_equal(sum(grepl("FROM TabularData\\b", c_all$queries)), 1L)
    expect_equal(nrow(c_all$res), n_rows)

    # Single string match -> integer equality (=)
    c_eq <- capture_td(get_sql_tabular_data(
        f1,
        table_name = "tbla",
        case = "c1"
    ))
    td_q_eq <- c_eq$queries[grepl("FROM TabularData\\b", c_eq$queries)]
    expect_length(td_q_eq, 1L)
    expect_match(td_q_eq, "td\\.TableNameIndex = [0-9]+")
    expect_length(c_eq$registered, 0L)
    expect_equal(nrow(c_eq$res), 20L)

    # Contiguous integer range -> BETWEEN
    c_btw <- capture_td(get_sql_tabular_data(
        f1,
        table_name = c("TblA", "TblB"),
        case = "c1"
    ))
    td_q_btw <- c_btw$queries[grepl("FROM TabularData\\b", c_btw$queries)]
    expect_length(td_q_btw, 1L)
    expect_match(td_q_btw, "td\\.TableNameIndex BETWEEN [0-9]+ AND [0-9]+")
    expect_equal(nrow(c_btw$res), 40L)

    # Small non-contiguous integer set -> IN (...)
    c_in <- capture_td(get_sql_tabular_data(
        f1,
        table_name = c("TblA", "TblD"),
        case = "c1"
    ))
    td_q_in <- c_in$queries[grepl("FROM TabularData\\b", c_in$queries)]
    expect_length(td_q_in, 1L)
    expect_match(td_q_in, "td\\.TableNameIndex IN \\([0-9]+,[0-9]+\\)")
    expect_equal(nrow(c_in$res), 40L)

    # Large non-contiguous integer set (>64) -> registered SEMI JOIN + BETWEEN, unregistered cleanly
    big_rows <- sprintf("Row_%03d", setdiff(seq_len(n_rows), c(5L, 25L, 55L)))
    c_semi <- capture_td(get_sql_tabular_data(
        f1,
        row_name = big_rows,
        case = "c1"
    ))
    td_q_semi <- c_semi$queries[grepl("FROM TabularData\\b", c_semi$queries)]
    expect_length(td_q_semi, 1L)
    expect_match(td_q_semi, "SEMI JOIN temp\\.main\\.__eplusr_td_row_name")
    expect_equal(c_semi$registered, "__eplusr_td_row_name")
    expect_equal(c_semi$unregistered, "__eplusr_td_row_name")
    expect_equal(nrow(c_semi$res), length(big_rows))

    # Empty filter match short-circuits without scanning TabularData
    c_miss <- capture_td(get_sql_tabular_data(
        f1,
        table_name = "DoesNotExist",
        case = "c1"
    ))
    expect_false(any(grepl("FROM TabularData\\b", c_miss$queries)))
    expect_equal(nrow(c_miss$res), 0L)
    expect_equal(
        names(c_miss$res),
        c(
            "case",
            "report_name",
            "report_for",
            "table_name",
            "column_name",
            "row_name",
            "units",
            "value"
        )
    )

    # Zero-length character filter also short-circuits cleanly for single and batch (long & wide)
    c_zero <- capture_td(sql_batch_tabular_data(
        c(f1, f2),
        index = 1:2,
        case = c("a", "b"),
        table_name = character(0L)
    ))
    expect_false(any(grepl("FROM TabularData\\b", c_zero$queries)))
    expect_equal(nrow(c_zero$res), 0L)
    expect_equal(
        names(c_zero$res),
        c(
            "index",
            "case",
            "report_name",
            "report_for",
            "table_name",
            "column_name",
            "row_name",
            "units",
            "value"
        )
    )
    expect_equal(
        sql_batch_tabular_data(
            c(f1, f2),
            index = 1:2,
            case = c("a", "b"),
            table_name = character(0L),
            wide = TRUE
        ),
        list()
    )
    expect_equal(
        nrow(sql_batch_tabular_data(
            f1,
            index = 1L,
            case = "a",
            table_name = "DoesNotExist",
            wide = FALSE
        )),
        0L
    )

    # Sparse / unsorted StringIndex & missing StringIndex preserve INNER JOIN semantics
    f_sparse <- tempfile(fileext = ".sql")
    on.exit(unlink(f_sparse), add = TRUE)
    con <- open_duckdb_sqlite_session()
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    duckdb::sql_exec(
        paste0(
            "ATTACH ",
            duckdb::dbQuoteLiteral(con, f_sparse),
            " AS sp (TYPE sqlite)"
        ),
        conn = con
    )
    duckdb::sql_exec(
        "CREATE TABLE sp.Strings (StringIndex INTEGER, Value VARCHAR)",
        conn = con
    )
    duckdb::sql_exec(
        "INSERT INTO sp.Strings VALUES (100, 'R1'), (50, 'F1'), (200, 'T1'), (10, 'Col1'), (300, 'Row1'), (5, 'GJ')",
        conn = con
    )
    duckdb::sql_exec(
        "CREATE TABLE sp.TabularData (TabularDataIndex INTEGER, ReportNameIndex INTEGER, ReportForStringIndex INTEGER, TableNameIndex INTEGER, ColumnNameIndex INTEGER, RowNameIndex INTEGER, UnitsIndex INTEGER, Value VARCHAR)",
        conn = con
    )
    duckdb::sql_exec(
        "INSERT INTO sp.TabularData VALUES (1, 100, 50, 200, 10, 300, 5, '99.5'), (2, 100, 50, 200, 9999, 300, 5, 'dropped')",
        conn = con
    )
    duckdb::sql_exec("DETACH sp", conn = con)

    sp_res <- get_sql_tabular_data(f_sparse, case = "sp")
    expect_equal(nrow(sp_res), 1L)
    expect_equal(sp_res$column_name, "Col1")
    expect_equal(sp_res$value, "99.5")
})

test_that("ReportDataDictionary pushdown, cached wide Date/Time reuse, and invalid-date parity", {
    skip_on_cran()

    # Fixture with meter having NULL KeyValue (like real EnergyPlus SQLite) and leap-day Feb 29
    make_custom_sql <- function(
        env_name = "RUN PERIOD 1",
        month = c(1L, 1L, 1L, 1L),
        day = c(1L, 1L, 1L, 1L),
        hour = 1:4,
        values = c(1, 2, 3, 4)
    ) {
        f <- make_test_eplus_sql(
            env_name = env_name,
            month = month,
            day = day,
            hour = hour,
            minute = rep(0L, length(hour)),
            day_type = rep("Sunday", length(hour)),
            values = values
        )
        # Set meter 1 KeyValue to SQL NULL to test IS NOT DISTINCT FROM parity
        con <- duckdb::dbConnect(
            suppressMessages(duckdb::duckdb()),
            dbdir = ":memory:"
        )
        on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
        duckdb::sql_exec("LOAD sqlite", conn = con)
        duckdb::sql_exec(
            paste0(
                "ATTACH ",
                duckdb::dbQuoteLiteral(con, f),
                " AS w (TYPE sqlite)"
            ),
            conn = con
        )
        on.exit(
            tryCatch(
                duckdb::sql_exec("DETACH w", conn = con),
                error = function(e) NULL
            ),
            add = TRUE
        )
        duckdb::sql_exec(
            "UPDATE w.ReportDataDictionary SET KeyValue = NULL WHERE ReportDataDictionaryIndex = 1",
            conn = con
        )
        f
    }

    f1 <- make_custom_sql(values = c(1, 2, 3, 4))
    f2 <- make_custom_sql(values = c(10, 20, 30, 40))
    f3 <- make_custom_sql(
        env_name = "RUN PERIOD ALT",
        values = c(100, 200, 300, 400)
    )
    f_leap1 <- make_custom_sql(
        month = c(2L, 2L),
        day = c(28L, 29L),
        hour = c(1L, 1L),
        values = c(5, 6)
    )
    f_leap2 <- make_custom_sql(
        month = c(2L, 2L),
        day = c(28L, 29L),
        hour = c(1L, 1L),
        values = c(7, 8)
    )
    on.exit(unlink(c(f1, f2, f3, f_leap1, f_leap2)), add = TRUE)

    # 1. Dict pushdown: lower(d.Name) IN (...) pushed to DuckDB; no full-dict lowercasing in R
    queries <- character()
    orig_query <- duckdb::sql_query
    rd_name <- with_mocked_bindings(
        sql_batch_report_data(
            c(f1, f2),
            index = 1:2,
            case = c("a", "b"),
            name = "Electricity:Facility"
        ),
        sql_query = function(sql, conn) {
            queries <<- c(queries, as.character(sql))
            orig_query(sql, conn = conn)
        },
        .package = "duckdb"
    )
    dict_qs <- queries[grepl("FROM ReportDataDictionary\\b", queries)]
    expect_length(dict_qs, 2L)
    expect_true(all(grepl(
        "lower\\(d\\.Name\\) IN \\('electricity:facility'\\)",
        dict_qs
    )))
    expect_equal(rd_name$value, c(1, 2, 3, 4, 10, 20, 30, 40))
    expect_true(all(is.na(rd_name$key_value)))

    # 2. kv_df with NA key_value matches SQL NULL meters identically to single-case
    dict_df <- get_sql_report_data_dict(f1)
    expect_true(is.na(dict_df$key_value[[1L]]))
    rd_kv_batch <- sql_batch_report_data(
        c(f1, f2),
        index = 1:2,
        case = c("a", "b"),
        key_value = dict_df
    )
    rd_kv_single <- rbindlist(list(
        get_sql_report_data(f1, index = 1L, case = "a", key_value = dict_df),
        get_sql_report_data(f2, index = 2L, case = "b", key_value = dict_df)
    ))
    expect_equal(rd_kv_batch, rd_kv_single)

    # 3. Cached wide Date/Time reuse: add_csv_time called ONCE across matching grids AND across differing env_names
    csv_calls <- 0L
    orig_add_csv <- add_csv_time
    w_same <- with_mocked_bindings(
        sql_batch_report_data(
            c(f1, f2, f3),
            index = 1:3,
            case = c("a", "b", "c"),
            name = "Electricity:Facility",
            wide = TRUE,
            all = TRUE
        ),
        add_csv_time = function(time) {
            csv_calls <<- csv_calls + 1L
            orig_add_csv(time)
        }
    )
    expect_equal(csv_calls, 1L)
    w_single <- rbindlist(list(
        get_sql_report_data(
            f1,
            index = 1L,
            case = "a",
            name = "Electricity:Facility",
            wide = TRUE,
            all = TRUE
        ),
        get_sql_report_data(
            f2,
            index = 2L,
            case = "b",
            name = "Electricity:Facility",
            wide = TRUE,
            all = TRUE
        ),
        get_sql_report_data(
            f3,
            index = 3L,
            case = "c",
            name = "Electricity:Facility",
            wide = TRUE,
            all = TRUE
        )
    ))
    expect_equal(w_same, w_single)
    expect_equal(unique(w_same[case == "a", environment_name]), "RUN PERIOD 1")
    expect_equal(
        unique(w_same[case == "c", environment_name]),
        "RUN PERIOD ALT"
    )

    # 4. Parity across tz, year, period, day_type, environment_name
    for (wide_flag in c(FALSE, TRUE)) {
        b_flt <- sql_batch_report_data(
            c(f1, f2),
            index = 1:2,
            case = c("a", "b"),
            name = "Site Outdoor Air Drybulb Temperature",
            year = 2021,
            tz = "Asia/Shanghai",
            period = as.Date("2021-01-01"),
            day_type = "Sunday",
            environment_name = "RUN PERIOD 1",
            all = TRUE,
            wide = wide_flag
        )
        s_flt <- rbindlist(list(
            get_sql_report_data(
                f1,
                index = 1L,
                case = "a",
                name = "Site Outdoor Air Drybulb Temperature",
                year = 2021,
                tz = "Asia/Shanghai",
                period = as.Date("2021-01-01"),
                day_type = "Sunday",
                environment_name = "RUN PERIOD 1",
                all = TRUE,
                wide = wide_flag
            ),
            get_sql_report_data(
                f2,
                index = 2L,
                case = "b",
                name = "Site Outdoor Air Drybulb Temperature",
                year = 2021,
                tz = "Asia/Shanghai",
                period = as.Date("2021-01-01"),
                day_type = "Sunday",
                environment_name = "RUN PERIOD 1",
                all = TRUE,
                wide = wide_flag
            )
        ))
        expect_equal(b_flt, s_flt)
    }

    # 5. Invalid-date warnings are emitted for every affected case (not suppressed by cache)
    warn_count <- 0L
    orig_dt_create <- stringi::stri_datetime_create
    w_inv <- with_mocked_bindings(
        withCallingHandlers(
            sql_batch_report_data(
                c(f_leap1, f_leap2),
                index = 1:2,
                case = c("l1", "l2"),
                name = "Electricity:Facility",
                year = 2019,
                wide = TRUE
            ),
            eplusr_warning_invalid_epw_date_introduced = function(w) {
                warn_count <<- warn_count + 1L
                invokeRestart("muffleWarning")
            }
        ),
        stri_datetime_create = function(
            year,
            month,
            day,
            hour,
            minute,
            ...,
            tz = "UTC"
        ) {
            res <- orig_dt_create(year, month, day, hour, minute, ..., tz = tz)
            res[month == 2L & day == 29L] <- as.POSIXct(
                NA_real_,
                origin = "1970-01-01",
                tz = tz
            )
            res
        },
        .package = "stringi"
    )
    expect_equal(warn_count, 2L)
    expect_equal(nrow(w_inv), 4L)
})

test_that("Adaptive multi-ATTACH dispatch, batch planning, and error cleanup work deterministically", {
    skip_on_cran()

    f1 <- make_test_eplus_sql(values = c(1, 2, 3, 4))
    f2 <- make_test_eplus_sql(values = c(5, 6, 7, 8))
    f3 <- make_test_eplus_sql(values = c(9, 10, 11, 12))
    f4 <- make_test_eplus_sql(values = c(13, 14, 15, 16))
    f5 <- make_test_eplus_sql(values = c(17, 18, 19, 20))
    on.exit(unlink(c(f1, f2, f3, f4, f5)), add = TRUE)
    files5 <- c(f1, f2, f3, f4, f5)

    # 1. Dispatch gating: num_parallel = 1L, n_sql < 4L, and tiny byte size stay sequential
    expect_false(sql_should_multi_attach(files5, threads = 1L))
    expect_false(sql_should_multi_attach(files5[1:3], threads = 4L))
    expect_false(sql_should_multi_attach(files5, threads = 4L, min_bytes = 1e9))
    expect_true(sql_should_multi_attach(files5, threads = 4L, min_bytes = 0))
    expect_true(sql_should_multi_attach(files5, threads = 4L))

    # 2. Batch planner caps file count and byte budget cleanly (including oversized single file)
    expect_equal(sql_plan_attach_batches(character()), list())
    expect_equal(
        sql_plan_attach_batches(
            rep("a", 7L),
            file_sizes = rep(10, 7L),
            max_files = 3L,
            max_bytes = 1000
        ),
        list(1:3, 4:6, 7L)
    )
    expect_equal(
        sql_plan_attach_batches(
            rep("a", 5L),
            file_sizes = c(200, 200, 200, 600, 100),
            max_files = 16L,
            max_bytes = 500
        ),
        list(1:2, 3L, 4L, 5L)
    )

    # 3. Tracing SQL statements confirms Tier 1 (num_parallel = 1L) vs Tier 2 (num_parallel = 4L)
    trace_exec <- function(expr) {
        exec_calls <- character()
        shutdown_count <- 0L
        orig_exec <- duckdb::sql_exec
        orig_disc <- duckdb::dbDisconnect
        res <- with_mocked_bindings(
            force(expr),
            sql_exec = function(sql, conn) {
                exec_calls <<- c(exec_calls, as.character(sql))
                orig_exec(sql, conn = conn)
            },
            dbDisconnect = function(conn, shutdown = FALSE, ...) {
                if (isTRUE(shutdown)) {
                    shutdown_count <<- shutdown_count + 1L
                }
                orig_disc(conn, shutdown = shutdown, ...)
            },
            .package = "duckdb"
        )
        list(res = res, exec = exec_calls, shutdowns = shutdown_count)
    }

    tr_tier1 <- trace_exec(with_option(
        list(num_parallel = 1L),
        sql_batch_report_data(files5, index = 1:5, case = paste0("c", 1:5))
    ))
    expect_equal(tr_tier1$shutdowns, 1L)
    expect_false(any(grepl("^SET threads", tr_tier1$exec)))
    expect_equal(sum(tr_tier1$exec == "DETACH eplus_sql"), 5L)

    tr_tier2 <- trace_exec(with_option(
        list(num_parallel = 4L),
        sql_batch_report_data(files5, index = 1:5, case = paste0("c", 1:5))
    ))
    expect_equal(tr_tier2$shutdowns, 1L)
    expect_true("SET threads = 4" %in% tr_tier2$exec)
    expect_true("SET preserve_insertion_order = false" %in% tr_tier2$exec)
    expect_equal(
        sum(grepl(
            "^ATTACH '.+' AS eplus_sql_[0-9]+ \\(TYPE sqlite, READ_ONLY\\)$",
            tr_tier2$exec
        )),
        5L
    )
    expect_equal(sum(grepl("^DETACH eplus_sql_[0-9]+$", tr_tier2$exec)), 5L)
    expect_equal(tr_tier2$res, tr_tier1$res)

    # 4. Mid-attach error deterministically detaches already-attached aliases
    exec_mid <- character()
    orig_exec <- duckdb::sql_exec
    con <- open_duckdb_sqlite_session()
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    expect_true(detach_duckdb_sqlite_batch(con, character()))
    expect_false(detach_duckdb_sqlite_batch(con, "nonexistent_alias_xyz"))

    attach_n <- 0L
    expect_error(
        with_mocked_bindings(
            attach_duckdb_sqlite_batch(con, files5[1:4]),
            sql_exec = function(sql, conn) {
                s <- as.character(sql)
                exec_mid <<- c(exec_mid, s)
                if (grepl("^ATTACH ", s)) {
                    attach_n <<- attach_n + 1L
                    if (attach_n == 3L) {
                        stop("boom on 3rd attach", call. = FALSE)
                    }
                }
                orig_exec(sql, conn = conn)
            },
            .package = "duckdb"
        ),
        "Failed to attach EnergyPlus SQLite output",
        class = "eplusr_error_duckdb_sqlite_attach"
    )
    expect_true("DETACH eplus_sql_2" %in% exec_mid)
    expect_true("DETACH eplus_sql_1" %in% exec_mid)

    # 5. Query error in Tier 2 detaches ALL attached aliases and shuts down DuckDB cleanly
    exec_err <- character()
    shut_err <- 0L
    orig_disc <- duckdb::dbDisconnect
    expect_error(
        with_option(
            list(num_parallel = 4L),
            with_mocked_bindings(
                sql_batch_read_table(files5, "NoSuchTableXYZ"),
                sql_exec = function(sql, conn) {
                    exec_err <<- c(exec_err, as.character(sql))
                    orig_exec(sql, conn = conn)
                },
                dbDisconnect = function(conn, shutdown = FALSE, ...) {
                    if (isTRUE(shutdown)) {
                        shut_err <<- shut_err + 1L
                    }
                    orig_disc(conn, shutdown = shutdown, ...)
                },
                .package = "duckdb"
            )
        ),
        "no such table: NoSuchTableXYZ",
        class = "eplusr_error_sql_table"
    )
    expect_equal(shut_err, 1L)
    expect_equal(sum(grepl("^DETACH eplus_sql_[0-9]+$", exec_err)), 5L)
})

test_that("Tier-2 multi-ATTACH matches Tier-1 sequential identically across report, tabular, and table reads", {
    skip_on_cran()

    # Build 5 rich SQLite fixtures:
    # - f1, f2, f3: identical schema/Time/Strings, SQL NULL meter KeyValue
    # - f4: differing EnvironmentName & differing Strings index mapping + missing StringIndex row
    # - f5: differing Time grid (July) + extra ReportDataDictionary variable + empty table check
    set_null_meter <- function(f) {
        con <- open_duckdb_sqlite_session()
        on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
        duckdb::sql_exec(
            paste0(
                "ATTACH ",
                duckdb::dbQuoteLiteral(con, f),
                " AS w (TYPE sqlite)"
            ),
            conn = con
        )
        on.exit(
            tryCatch(
                duckdb::sql_exec("DETACH w", conn = con),
                error = function(e) NULL
            ),
            add = TRUE
        )
        duckdb::sql_exec(
            "UPDATE w.ReportDataDictionary SET KeyValue = NULL WHERE ReportDataDictionaryIndex = 1",
            conn = con
        )
        f
    }

    tab_common <- data.frame(
        report_name = c("ABUPS", "ABUPS", "ABUPS", "Init", "Init"),
        report_for = c(
            "Entire Facility",
            "Entire Facility",
            "Entire Facility",
            "Entire Facility",
            "Entire Facility"
        ),
        table_name = c("End Uses", "End Uses", "End Uses", "Zones", "Zones"),
        column_name = c("Electricity", "Gas", "Note", "Area", "Type"),
        row_name = c("Heating", "Heating", "Heating", "Zone1", "Zone1"),
        units = c("GJ", "GJ", "", "m2", ""),
        value = c("12.5", "3.2", "ok", "100.0", "Conditioned"),
        stringsAsFactors = FALSE
    )
    tab_alt <- data.frame(
        report_name = c("Init", "ABUPS", "ABUPS"),
        report_for = c("Entire Facility", "Entire Facility", "Entire Facility"),
        table_name = c("Zones", "End Uses", "End Uses"),
        column_name = c("Area", "Electricity", "Note"),
        row_name = c("Zone2", "Heating", "Heating"),
        units = c("m2", "GJ", ""),
        value = c("250.5", "99.9", "alt"),
        stringsAsFactors = FALSE
    )

    f1 <- set_null_meter(make_test_eplus_sql(
        values = c(1, 2, 3, 4),
        tabular_rows = tab_common
    ))
    f2 <- set_null_meter(make_test_eplus_sql(
        values = c(10, 20, 30, 40),
        tabular_rows = tab_common
    ))
    f3 <- set_null_meter(make_test_eplus_sql(
        values = c(100, 200, 300, 400),
        tabular_rows = tab_common
    ))
    f4 <- set_null_meter(make_test_eplus_sql(
        env_name = "RUN PERIOD ALT",
        values = c(5, 6, 7, 8),
        tabular_rows = tab_alt
    ))
    f5 <- set_null_meter(make_test_eplus_sql(
        month = c(7L, 7L, 7L, 7L),
        day = c(15L, 15L, 15L, 15L),
        hour = c(10L, 11L, 12L, 13L),
        day_type = rep("Saturday", 4L),
        values = c(21, 22, 23, 24),
        tabular_rows = tab_alt
    ))
    # Also add an orphan StringIndex row to f4 to verify INNER JOIN parity in Tier 2
    {
        con <- open_duckdb_sqlite_session()
        duckdb::sql_exec(
            paste0(
                "ATTACH ",
                duckdb::dbQuoteLiteral(con, f4),
                " AS w (TYPE sqlite)"
            ),
            conn = con
        )
        duckdb::sql_exec(
            "INSERT INTO w.TabularData VALUES (99, 1, 1, 1, 99999, 1, 1, 'orphan')",
            conn = con
        )
        duckdb::sql_exec("DETACH w", conn = con)
        duckdb::dbDisconnect(con, shutdown = TRUE)
    }
    on.exit(unlink(c(f1, f2, f3, f4, f5)), add = TRUE)

    homog <- c(f1, f2, f3, f1, f2)
    homog_uniq <- c(
        f1,
        f2,
        f3,
        make_test_eplus_sql(
            values = c(50, 60, 70, 80),
            tabular_rows = tab_common
        )
    )
    set_null_meter(homog_uniq[[4L]])
    on.exit(unlink(homog_uniq[[4L]]), add = TRUE)
    hetero <- c(f1, f2, f3, f4, f5)
    dict_df <- get_sql_report_data_dict(f1)

    expect_tier_parity <- function(fun) {
        r1 <- with_option(list(num_parallel = 1L), fun())
        r2 <- with_option(list(num_parallel = 4L), fun())
        expect_equal(r2, r1)
        r2
    }

    # 1. list_table, read_table, report_data_dict parity (including duplicate path isolation)
    expect_tier_parity(function() sql_batch_list_table(hetero))
    expect_tier_parity(function() {
        sql_batch_read_table(hetero, "EnvironmentPeriods")
    })
    expect_tier_parity(function() sql_batch_report_data_dict(hetero))
    dup_tbls <- expect_tier_parity(function() {
        sql_batch_read_table(homog, "EnvironmentPeriods")
    })
    # Mutating one duplicate entry does not mutate the other copy
    data.table::set(dup_tbls[[1L]], 1L, "environment_name", "MUTATED")
    expect_false(identical(
        dup_tbls[[1L]]$environment_name,
        dup_tbls[[4L]]$environment_name
    ))

    # Heterogeneous table schema fallback in sql_batch_read_table (extra column in one SQLite file)
    f_extra_col <- tempfile(fileext = ".sql")
    file.copy(f1, f_extra_col)
    on.exit(unlink(f_extra_col), add = TRUE)
    {
        con <- open_duckdb_sqlite_session()
        duckdb::sql_exec(
            paste0(
                "ATTACH ",
                duckdb::dbQuoteLiteral(con, f_extra_col),
                " AS w (TYPE sqlite)"
            ),
            conn = con
        )
        duckdb::sql_exec(
            "ALTER TABLE w.EnvironmentPeriods ADD COLUMN ExtraCol INTEGER DEFAULT 7",
            conn = con
        )
        duckdb::sql_exec("DETACH w", conn = con)
        duckdb::dbDisconnect(con, shutdown = TRUE)
    }
    schema_files <- c(f1, f2, f3, f_extra_col)
    expect_tier_parity(function() {
        sql_batch_read_table(schema_files, "EnvironmentPeriods")
    })

    # 2. Homogeneous 1:1 batch (hits flat single-pass fast paths for long report_data and tabular_data)
    expect_tier_parity(function() {
        sql_batch_report_data(
            homog_uniq,
            index = 1:4,
            case = paste0("h", 1:4),
            all = FALSE,
            wide = FALSE
        )
    })
    expect_tier_parity(function() {
        sql_batch_report_data(
            homog_uniq,
            index = 1:4,
            case = paste0("h", 1:4),
            all = TRUE,
            wide = FALSE
        )
    })
    expect_tier_parity(function() {
        sql_batch_report_data(
            homog_uniq,
            index = 1:4,
            case = paste0("h", 1:4),
            all = FALSE,
            wide = TRUE
        )
    })
    expect_tier_parity(function() {
        sql_batch_report_data(
            homog_uniq,
            index = 1:4,
            case = paste0("h", 1:4),
            all = TRUE,
            wide = TRUE
        )
    })
    expect_tier_parity(function() {
        sql_batch_report_data(
            homog_uniq,
            index = 1:4,
            case = paste0("h", 1:4),
            key_value = dict_df,
            hour = c(1L, 3L)
        )
    })
    expect_tier_parity(function() {
        sql_batch_report_data(
            homog_uniq,
            index = 1:4,
            case = paste0("h", 1:4),
            name = "温度"
        )
    })
    expect_tier_parity(function() {
        sql_batch_report_data(
            homog_uniq,
            index = 1:4,
            case = paste0("h", 1:4),
            name = character()
        )
    })
    expect_tier_parity(function() {
        sql_batch_tabular_data(
            homog_uniq,
            index = 1:4,
            case = paste0("h", 1:4),
            wide = FALSE
        )
    })
    expect_tier_parity(function() {
        sql_batch_tabular_data(
            homog_uniq,
            index = 1:4,
            case = paste0("h", 1:4),
            wide = TRUE,
            string_value = FALSE
        )
    })
    expect_tier_parity(function() {
        sql_batch_tabular_data(
            homog_uniq,
            index = 1:4,
            case = paste0("h", 1:4),
            table_name = "End Uses",
            wide = TRUE
        )
    })
    expect_tier_parity(function() {
        sql_batch_tabular_data(
            homog_uniq,
            index = 1:4,
            case = paste0("h", 1:4),
            table_name = "NoSuchTable",
            wide = FALSE
        )
    })

    # 3. Heterogeneous & duplicate-path batches (differing Time, Strings, env_name, orphan StringIndex)
    expect_tier_parity(function() {
        sql_batch_report_data(
            hetero,
            index = 1:5,
            case = paste0("c", 1:5),
            all = FALSE,
            wide = FALSE
        )
    })
    expect_tier_parity(function() {
        sql_batch_report_data(
            hetero,
            index = 1:5,
            case = paste0("c", 1:5),
            all = TRUE,
            wide = FALSE
        )
    })
    expect_tier_parity(function() {
        sql_batch_report_data(
            hetero,
            index = 1:5,
            case = paste0("c", 1:5),
            all = FALSE,
            wide = TRUE
        )
    })
    expect_tier_parity(function() {
        sql_batch_report_data(
            hetero,
            index = 1:5,
            case = paste0("c", 1:5),
            all = TRUE,
            wide = TRUE
        )
    })
    expect_tier_parity(function() {
        sql_batch_report_data(
            hetero,
            index = 1:5,
            case = paste0("c", 1:5),
            key_value = dict_df,
            wide = TRUE
        )
    })
    expect_tier_parity(function() {
        sql_batch_report_data(
            homog,
            index = 1:5,
            case = paste0("d", 1:5),
            wide = FALSE
        )
    })
    expect_tier_parity(function() {
        sql_batch_tabular_data(
            hetero,
            index = 1:5,
            case = paste0("c", 1:5),
            wide = FALSE
        )
    })
    expect_tier_parity(function() {
        sql_batch_tabular_data(
            hetero,
            index = 1:5,
            case = paste0("c", 1:5),
            wide = TRUE,
            string_value = FALSE
        )
    })
    expect_tier_parity(function() {
        sql_batch_tabular_data(
            homog,
            index = 1:5,
            case = paste0("d", 1:5),
            wide = TRUE,
            string_value = FALSE
        )
    })

    # 4. Multi-batch chunking (5 files split into batches of 2 + 2 + 1) matches Tier 1 identically
    orig_plan <- sql_plan_attach_batches
    r_chunk_rd <- with_option(
        list(num_parallel = 4L),
        with_mocked_bindings(
            sql_batch_report_data(
                hetero,
                index = 1:5,
                case = paste0("c", 1:5),
                wide = TRUE,
                all = TRUE
            ),
            sql_plan_attach_batches = function(sqls, ...) {
                orig_plan(sqls, max_files = 2L)
            }
        )
    )
    expect_equal(
        r_chunk_rd,
        with_option(
            list(num_parallel = 1L),
            sql_batch_report_data(
                hetero,
                index = 1:5,
                case = paste0("c", 1:5),
                wide = TRUE,
                all = TRUE
            )
        )
    )
    r_chunk_td <- with_option(
        list(num_parallel = 4L),
        with_mocked_bindings(
            sql_batch_tabular_data(
                hetero,
                index = 1:5,
                case = paste0("c", 1:5),
                wide = TRUE
            ),
            sql_plan_attach_batches = function(sqls, ...) {
                orig_plan(sqls, max_files = 2L)
            }
        )
    )
    expect_equal(
        r_chunk_td,
        with_option(
            list(num_parallel = 1L),
            sql_batch_tabular_data(
                hetero,
                index = 1:5,
                case = paste0("c", 1:5),
                wide = TRUE
            )
        )
    )

    # 5. Invalid-datetime warnings fire for EVERY affected case in Tier 2 (both distinct and repeated files)
    f_leap <- make_test_eplus_sql(
        month = c(2L, 2L),
        day = c(28L, 29L),
        hour = c(1L, 1L),
        values = c(5, 6)
    )
    on.exit(unlink(f_leap), add = TRUE)
    warn_count <- 0L
    orig_dt_create <- stringi::stri_datetime_create
    with_option(
        list(num_parallel = 4L),
        with_mocked_bindings(
            withCallingHandlers(
                sql_batch_report_data(
                    rep(f_leap, 4L),
                    index = 1:4,
                    case = paste0("l", 1:4),
                    name = "Electricity:Facility",
                    year = 2019
                ),
                eplusr_warning_invalid_epw_date_introduced = function(w) {
                    warn_count <<- warn_count + 1L
                    invokeRestart("muffleWarning")
                }
            ),
            stri_datetime_create = function(
                year,
                month,
                day,
                hour,
                minute,
                ...,
                tz = "UTC"
            ) {
                res <- orig_dt_create(
                    year,
                    month,
                    day,
                    hour,
                    minute,
                    ...,
                    tz = tz
                )
                res[month == 2L & day == 29L] <- as.POSIXct(
                    NA_real_,
                    origin = "1970-01-01",
                    tz = tz
                )
                res
            },
            .package = "stringi"
        )
    )
    expect_equal(warn_count, 4L)
})

test_that("PR #681 review regressions: uncapped num_parallel threads, heterogeneous SQLite column types, and split-free multi-table wide tabular", {
    skip_on_cran()

    # 1. num_parallel = 12L passes SET threads = 12 without capping at 8
    files4 <- vapply(
        1:4,
        function(i) make_test_eplus_sql(values = c(i, i + 1, i + 2, i + 3)),
        character(1L)
    )
    on.exit(unlink(files4), add = TRUE)

    exec_calls <- character()
    orig_exec <- duckdb::sql_exec
    with_option(
        list(num_parallel = 12L),
        with_mocked_bindings(
            sql_batch_report_data(files4, index = 1:4, case = paste0("c", 1:4)),
            sql_exec = function(sql, conn) {
                exec_calls <<- c(exec_calls, as.character(sql))
                orig_exec(sql, conn = conn)
            },
            .package = "duckdb"
        )
    )
    expect_true("SET threads = 12" %in% exec_calls)

    # 2. Heterogeneous column types (INTEGER vs VARCHAR on same column name) preserve per-file types
    make_typed_sql <- function(val_type, val_sql) {
        f <- tempfile(fileext = ".sql")
        con <- open_duckdb_sqlite_session()
        on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
        duckdb::sql_exec(
            paste0(
                "ATTACH ",
                duckdb::dbQuoteLiteral(con, f),
                " AS w (TYPE sqlite)"
            ),
            conn = con
        )
        on.exit(
            tryCatch(
                duckdb::sql_exec("DETACH w", conn = con),
                error = function(e) NULL
            ),
            add = TRUE
        )
        duckdb::sql_exec(
            sprintf("CREATE TABLE w.CustomTbl (Id INTEGER, Val %s)", val_type),
            conn = con
        )
        duckdb::sql_exec(
            sprintf("INSERT INTO w.CustomTbl VALUES (1, %s)", val_sql),
            conn = con
        )
        f
    }
    ft1 <- make_typed_sql("INTEGER", "10")
    ft2 <- make_typed_sql("INTEGER", "20")
    ft3 <- make_typed_sql("INTEGER", "30")
    ft4 <- make_typed_sql("VARCHAR", "'alpha'")
    on.exit(unlink(c(ft1, ft2, ft3, ft4)), add = TRUE)

    typed_files <- c(ft1, ft2, ft3, ft4)
    res_t1 <- with_option(
        list(num_parallel = 1L),
        sql_batch_read_table(typed_files, "CustomTbl")
    )
    res_t2 <- with_option(
        list(num_parallel = 4L),
        sql_batch_read_table(typed_files, "CustomTbl")
    )
    expect_equal(res_t2, res_t1)
    expect_true(is.numeric(res_t2[[1L]]$val))
    expect_true(is.numeric(res_t2[[2L]]$val))
    expect_true(is.numeric(res_t2[[3L]]$val))
    expect_type(res_t2[[4L]]$val, "character")
    expect_equal(res_t2[[4L]]$val, "alpha")

    # 3. format_tabular_data_wide() avoids split() for multi-table inputs (!has_cid + dcast fallback via idx)
    dt_multi <- data.table::data.table(
        report_name = c("R1", "R1", "R2", "R2"),
        report_for = c("F1", "F1", "F1", "F1"),
        table_name = c("T_Fast", "T_Fast", "T_Reserved", "T_Reserved"),
        column_name = c("Val", "Note", "row_index", "Val"),
        units = c("GJ", "", "", "W"),
        row_name = c("Row1", "Row1", "RowA", "RowA"),
        value = c("12.5", "ok", "lbl", "55.0")
    )
    split_calls <- 0L
    orig_split <- base::split
    w_multi <- with_mocked_bindings(
        format_tabular_data_wide(
            data.table::copy(dt_multi),
            string_value = FALSE
        ),
        split = function(...) {
            split_calls <<- split_calls + 1L
            orig_split(...)
        },
        .package = "base"
    )
    expect_equal(split_calls, 0L)
    expect_equal(names(w_multi), c("R1.F1.T_Fast", "R2.F1.T_Reserved"))
    expect_equal(w_multi[["R1.F1.T_Fast"]][["Val [GJ]"]], 12.5)
    expect_equal(w_multi[["R1.F1.T_Fast"]]$Note, "ok")
    expect_equal(w_multi[["R2.F1.T_Reserved"]]$row_index, "lbl")
    expect_equal(w_multi[["R2.F1.T_Reserved"]][["Val [W]"]], 55.0)
})

# vim: set fdm=marker:
