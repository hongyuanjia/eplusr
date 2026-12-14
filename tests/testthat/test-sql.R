test_that("SQL literals are quoted for DuckDB", {
    expect_equal(.sql_sep(c("Annual", "O'Brien")), "'annual','o''brien'")
    expect_equal(.sql_sep(c("Annual", "O'Brien"), ignore_case = FALSE), "'Annual','O''Brien'")
    expect_equal(.sql_make(c("Annual", "O'Brien"), sql_col = "report_name"),
        "lower(report_name) IN ('annual','o''brien')"
    )
})

test_that("DuckDB SQLite extension is explicit", {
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
})

test_that("DuckDB SQLite extension install failure includes guidance", {
    expect_error(
        with_mocked_bindings(
            install_duckdb_sqlite(),
            sql_exec = function(sql, conn) stop("offline install", call. = FALSE),
            .package = "duckdb"
        ),
        "network, proxy, or offline",
        class = "eplusr_error_duckdb_sqlite_install"
    )
})

test_that("DuckDB SQLite load failure does not auto-install", {
    path <- tempfile(fileext = ".sql")
    file.create(path)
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
})

test_that("DuckDB SQLite attach failure reports attach context", {
    path <- tempfile(fileext = ".sql")
    file.create(path)
    calls <- character()

    expect_error(
        with_mocked_bindings(
            conn_sql(path),
            sql_exec = function(sql, conn) {
                sql <- as.character(sql)
                calls <<- c(calls, sql)
                if (grepl("^ATTACH ", sql)) stop("attach failed", call. = FALSE)
                0
            },
            .package = "duckdb"
        ),
        "Failed to attach EnergyPlus SQLite output",
        class = "eplusr_error_duckdb_sqlite_attach"
    )
    expect_equal(length(calls), 2L)
    expect_equal(calls[[1L]], "LOAD sqlite")
    expect_match(calls[[2L]], "^ATTACH '.+' AS eplus_sql \\(TYPE sqlite, READ_ONLY\\)$")
})

test_that("DuckDB SQLite connection attaches output database", {
    path <- tempfile(fileext = ".sql")
    file.create(path)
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
    expect_match(calls[[2L]], "^ATTACH '.+' AS eplus_sql \\(TYPE sqlite, READ_ONLY\\)$")
    expect_equal(calls[[3L]], "USE eplus_sql")
})

test_that("DuckDB SQL query failures are preserved", {
    path <- tempfile(fileext = ".sql")
    file.create(path)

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
    expect_equal(nrow(sql$report_data(name = sql$report_data_dict()[is.na(key_value), name])), 1344L)
    expect_equal(nrow(sql$report_data(
        "TRANSFORMER 1", "Transformer Load Loss Rate")),
        192L
    )
    expect_equal(nrow(sql$report_data(
        "TRANSFORMER 1", "Transformer Load Loss Rate")),
        192L
    )
    expect_equal(year(sql$report_data(
        "TRANSFORMER 1", "Transformer Load Loss Rate", year = 2010)$datetime),
        rep(2010, 192)
    )
    expect_equal(lubridate::tz(sql$report_data(tz = "Asia/Shanghai")$datetime),
        "Asia/Shanghai"
    )
    expect_equal(sql$report_data(case = "test")$case, rep("test", 3840))
    expect_equal(names(sql$report_data(all = TRUE)),
        c("case", "datetime", "month", "day", "hour", "minute", "dst", "interval",
          "simulation_days", "day_type", "environment_name",
          "environment_period_index", "is_meter", "type", "index_group",
          "timestep_type", "key_value", "name", "reporting_frequency",
          "schedule_name", "units", "value"
        )
    )
    expect_error(sql$report_data(period = seq(1, 5, 1)), class = "eplusr_error")
    expect_equal(nrow(sql$report_data(period = seq(
        lubridate::ymd("2019-01-14"), lubridate::ymd("2019-01-15"), "1 day")
    )), 1920)
    expect_equal(nrow(sql$report_data(period = seq(
        lubridate::ymd_hms("2019-01-14 0:0:0"), lubridate::ymd_hms("2019-01-15 0:0:0"), "15 min")
    )), 1900)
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
    expect_equal(nrow(sql$tabular_data(
        report_name = c(
            "AnnualBuildingUtilityPerformanceSummary",
            "Initialization Summary"
        ))),
        857L
    )
    expect_equal(nrow(sql$tabular_data(table_name = "Site and Source Energy")), 12)
    expect_equal(nrow(sql$tabular_data(column_name = "Total Energy")), 4)
    expect_equal(nrow(sql$tabular_data(row_name = "Total Site Energy")), 3)
    # can convert to wide table
    expect_silent(tab <- sql$tabular_data(row_name = "Total Site Energy", wide = TRUE, case = NULL))
    expect_equal(names(tab), "AnnualBuildingUtilityPerformanceSummary.Entire Facility.Site and Source Energy")

    expect_equal(
        ignore_attr = TRUE,
        sql$tabular_data(table_name = "Site and Source Energy", wide = TRUE)[[1]][
            , lapply(.SD, class)],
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
    all_freq <- c("Detailed", "Timestep", "Hourly", "Daily", "Monthly",
          "RunPeriod", "Environment", "Annual"
    )
    idf <- read_idf(example$idf)
    job <- bundle$job
    # remove original run periods
    idf$RunPeriod <- NULL
    # define new run periods
    idf$add(RunPeriod = list("Long", 1, 1, NULL, 12, 31), RunPeriod = list("Short", 7, 1, NULL, 8, 15))

    # add new output variables to cover all possible report frequency
    idf$`Output:Variable` <- NULL
    idf$`Output:Meter:MeterFileOnly` <- NULL
    rdd <- job$read_rdd()[seq_along(all_freq)][, reporting_frequency := all_freq]
    mdd <- job$read_mdd()[seq_along(all_freq)][, reporting_frequency := all_freq]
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
            "HVAC System Timestep", "Zone Timestep", "Hourly", "Daily",
            "Monthly", "Run Period", "Annual"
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
    con <- duckdb::dbConnect(suppressMessages(duckdb::duckdb()), dbdir = ":memory:")
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    duckdb::sql_exec("LOAD sqlite", conn = con)
    duckdb::sql_exec(
        paste0("ATTACH ", duckdb::dbQuoteLiteral(con, path), " AS w (TYPE sqlite)"),
        conn = con
    )
    on.exit(tryCatch(duckdb::sql_exec("DETACH w", conn = con), error = function(e) NULL), add = TRUE)

    duckdb::sql_exec(
        "CREATE TABLE w.EnvironmentPeriods (EnvironmentPeriodIndex INTEGER, SimulationIndex INTEGER, EnvironmentName VARCHAR, EnvironmentType INTEGER)",
        conn = con
    )
    duckdb::sql_exec(
        sprintf("INSERT INTO w.EnvironmentPeriods VALUES (1, 1, '%s', 3)", gsub("'", "''", env_name, fixed = TRUE)),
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
    duckdb::sql_exec("CREATE TABLE w.Time AS SELECT * FROM tmp_time", conn = con)
    duckdb::duckdb_unregister(con, "tmp_time")

    rd_df <- data.frame(
        ReportDataIndex = seq_len(n_t * 3L),
        TimeIndex = rep(seq_len(n_t), times = 3L),
        ReportDataDictionaryIndex = rep(1:3, each = n_t),
        Value = c(values, values + 100, values + 200),
        stringsAsFactors = FALSE
    )
    duckdb::duckdb_register(con, "tmp_rd", rd_df, overwrite = TRUE)
    duckdb::sql_exec("CREATE TABLE w.ReportData AS SELECT * FROM tmp_rd", conn = con)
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
        tabular_rows$report_name, tabular_rows$report_for, tabular_rows$table_name,
        tabular_rows$column_name, tabular_rows$row_name, tabular_rows$units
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
    duckdb::sql_exec("CREATE TABLE w.Strings AS SELECT * FROM tmp_str", conn = con)
    duckdb::sql_exec("CREATE TABLE w.TabularData AS SELECT * FROM tmp_td", conn = con)
    duckdb::duckdb_unregister(con, "tmp_str")
    duckdb::duckdb_unregister(con, "tmp_td")

    path
}

test_that("Single-case and batch SQL calls reuse a single DuckDB session and detach cleanly", {
    skip_on_cran()

    f1 <- make_test_eplus_sql(values = c(1, 2, 3, 4))
    f2 <- make_test_eplus_sql(values = c(10, 20, 30, 40))
    f3 <- make_test_eplus_sql(values = c(100, 200, 300, 400))
    on.exit(unlink(c(f1, f2, f3)), add = TRUE)

    trace_duckdb <- function(expr) {
        exec_calls <- character()
        connect_count <- 0L
        shutdown_count <- 0L
        orig_connect <- duckdb::dbConnect
        orig_disconnect <- duckdb::dbDisconnect
        orig_exec <- duckdb::sql_exec

        res <- with_mocked_bindings(
            force(expr),
            dbConnect = function(...) {
                connect_count <<- connect_count + 1L
                orig_connect(...)
            },
            dbDisconnect = function(conn, shutdown = FALSE, ...) {
                if (isTRUE(shutdown)) shutdown_count <<- shutdown_count + 1L
                orig_disconnect(conn, shutdown = shutdown, ...)
            },
            sql_exec = function(sql, conn) {
                exec_calls <<- c(exec_calls, as.character(sql))
                orig_exec(sql, conn = conn)
            },
            .package = "duckdb"
        )
        list(res = res, exec = exec_calls, connects = connect_count, shutdowns = shutdown_count)
    }

    # Single-case get_sql_report_data opens 1 DuckDB session instead of 4
    tr_single <- trace_duckdb(get_sql_report_data(f1, case = "c1"))
    expect_equal(tr_single$connects, 1L)
    expect_equal(tr_single$shutdowns, 1L)
    expect_equal(sum(tr_single$exec == "LOAD sqlite"), 1L)
    expect_equal(sum(grepl("^ATTACH '.+' AS eplus_sql \\(TYPE sqlite, READ_ONLY\\)$", tr_single$exec)), 1L)
    expect_equal(sum(tr_single$exec == "USE memory"), 1L)
    expect_equal(sum(tr_single$exec == "DETACH eplus_sql"), 1L)
    expect_equal(nrow(tr_single$res), 12L)

    # Batch list_table / read_table / report_data_dict / report_data / tabular_data
    tr_list <- trace_duckdb(sql_batch_list_table(c(f1, f2, f3)))
    expect_equal(tr_list$connects, 1L)
    expect_equal(tr_list$shutdowns, 1L)
    expect_equal(sum(tr_list$exec == "LOAD sqlite"), 1L)
    expect_equal(sum(grepl("^ATTACH ", tr_list$exec)), 3L)
    expect_equal(sum(tr_list$exec == "DETACH eplus_sql"), 3L)
    expect_equal(length(tr_list$res), 3L)

    tr_tbl <- trace_duckdb(sql_batch_read_table(c(f1, f2, f3), "EnvironmentPeriods"))
    expect_equal(tr_tbl$connects, 1L)
    expect_equal(tr_tbl$shutdowns, 1L)
    expect_equal(sum(tr_tbl$exec == "LOAD sqlite"), 1L)
    expect_equal(length(tr_tbl$res), 3L)
    expect_true(all(vapply(tr_tbl$res, inherits, logical(1), "data.table")))

    tr_dict <- trace_duckdb(sql_batch_report_data_dict(c(f1, f2, f3)))
    expect_equal(tr_dict$connects, 1L)
    expect_equal(tr_dict$shutdowns, 1L)
    expect_equal(sum(tr_dict$exec == "LOAD sqlite"), 1L)
    expect_equal(length(tr_dict$res), 3L)

    tr_rd <- trace_duckdb(sql_batch_report_data(
        c(f1, f2, f3),
        index = 1:3,
        case = c("a", "b", "c"),
        name = "Electricity:Facility"
    ))
    expect_equal(tr_rd$connects, 1L)
    expect_equal(tr_rd$shutdowns, 1L)
    expect_equal(sum(tr_rd$exec == "LOAD sqlite"), 1L)
    expect_equal(sum(grepl("^ATTACH ", tr_rd$exec)), 3L)
    expect_equal(sum(tr_rd$exec == "DETACH eplus_sql"), 3L)
    expect_equal(nrow(tr_rd$res), 12L)
    expect_equal(names(tr_rd$res)[1:2], c("index", "case"))
    expect_equal(tr_rd$res$value, c(1, 2, 3, 4, 10, 20, 30, 40, 100, 200, 300, 400))

    tr_tab <- trace_duckdb(sql_batch_tabular_data(
        c(f1, f2, f3),
        index = 1:3,
        case = c("a", "b", "c")
    ))
    expect_equal(tr_tab$connects, 1L)
    expect_equal(tr_tab$shutdowns, 1L)
    expect_equal(sum(tr_tab$exec == "LOAD sqlite"), 1L)
    expect_equal(sum(grepl("^ATTACH ", tr_tab$exec)), 3L)
    expect_equal(sum(tr_tab$exec == "DETACH eplus_sql"), 3L)
    expect_equal(nrow(tr_tab$res), 6L)
})

test_that("ReportData filter pushdown uses typed integer predicates and registered SEMI JOIN", {
    skip_on_cran()

    f1 <- make_test_eplus_sql(
        hour = 1:6,
        month = rep(1L, 6L),
        day = rep(1L, 6L),
        minute = rep(0L, 6L),
        day_type = rep("Sunday", 6L),
        values = as.double(1:6)
    )
    on.exit(unlink(f1), add = TRUE)

    capture_queries <- function(expr) {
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
        list(res = res, queries = queries, registered = registered, unregistered = unregistered)
    }

    # Single dict index + contiguous time range -> typed = and BETWEEN, zero IN ('...')
    c1 <- capture_queries(get_sql_report_data(f1, name = "Electricity:Facility", hour = 2:4))
    rd_q1 <- c1$queries[grepl("FROM ReportData\\b", c1$queries)]
    expect_length(rd_q1, 1L)
    expect_match(rd_q1, "rd\\.TimeIndex BETWEEN 2 AND 4")
    expect_match(rd_q1, "rd\\.ReportDataDictionaryIndex = 1")
    expect_false(grepl("IN \\(", rd_q1))
    expect_length(c1$registered, 0L)
    expect_equal(c1$res$value, c(2, 3, 4))

    # Non-contiguous time indices + non-contiguous dict indices -> SEMI JOIN + unregistered cleanly
    c2 <- capture_queries(get_sql_report_data(
        f1,
        name = c("Electricity:Facility", "NaturalGas:Facility"),
        hour = c(1L, 3L, 6L)
    ))
    rd_q2 <- c2$queries[grepl("FROM ReportData\\b", c2$queries)]
    expect_length(rd_q2, 1L)
    expect_match(rd_q2, "SEMI JOIN temp\\.main\\.__eplusr_time_idx")
    expect_match(rd_q2, "SEMI JOIN temp\\.main\\.__eplusr_dict_idx")
    expect_false(grepl("IN \\(", rd_q2))
    expect_setequal(c2$registered, c("__eplusr_time_idx", "__eplusr_dict_idx"))
    expect_setequal(c2$unregistered, c("__eplusr_time_idx", "__eplusr_dict_idx"))
    expect_equal(nrow(c2$res), 6L)
    expect_equal(c2$res$value, c(1, 3, 6, 201, 203, 206))

    # Empty match avoids scanning ReportData at all
    c3 <- capture_queries(get_sql_report_data(f1, name = "NonExistentVar"))
    expect_false(any(grepl("FROM ReportData\\b", c3$queries)))
    expect_equal(nrow(c3$res), 0L)
    expect_equal(names(c3$res), c("case", "datetime", "key_value", "name", "units", "value"))
})

test_that("Cross-case Time grid memoization reuses datetimes for identical grids and separates differing grids", {
    skip_on_cran()

    # Identical Time grids across 3 cases
    f1 <- make_test_eplus_sql(values = c(1, 2, 3, 4))
    f2 <- make_test_eplus_sql(values = c(5, 6, 7, 8))
    f3 <- make_test_eplus_sql(values = c(9, 10, 11, 12))
    # Same calendar grid, different environment_name (hits Level-2 datetime cache)
    f4 <- make_test_eplus_sql(env_name = "RUN PERIOD ALT", values = c(13, 14, 15, 16))
    # Different Time grid (month 7 instead of month 1, different hours)
    f5 <- make_test_eplus_sql(
        month = c(7L, 7L, 7L, 7L),
        day = c(15L, 15L, 15L, 15L),
        hour = c(10L, 11L, 12L, 13L),
        day_type = rep("Saturday", 4L),
        values = c(21, 22, 23, 24)
    )
    on.exit(unlink(c(f1, f2, f3, f4, f5)), add = TRUE)

    count_dt_create <- function(expr) {
        n_calls <- 0L
        orig <- stringi::stri_datetime_create
        res <- with_mocked_bindings(
            force(expr),
            stri_datetime_create = function(...) {
                n_calls <<- n_calls + 1L
                orig(...)
            },
            .package = "stringi"
        )
        list(res = res, n_calls = n_calls)
    }

    # 3 identical grids -> stri_datetime_create called ONCE
    r_same <- count_dt_create(sql_batch_report_data(
        c(f1, f2, f3),
        index = 1:3,
        case = c("c1", "c2", "c3"),
        name = "Electricity:Facility"
    ))
    expect_equal(r_same$n_calls, 1L)
    expect_equal(nrow(r_same$res), 12L)
    expect_equal(
        r_same$res[case == "c1", datetime],
        r_same$res[case == "c3", datetime]
    )

    # Identical calendar grid with different environment_name -> still 1 stri_datetime_create call,
    # while environment_name is preserved accurately per case
    r_env <- count_dt_create(sql_batch_report_data(
        c(f1, f4),
        index = 1:2,
        case = c("c1", "c4"),
        name = "Electricity:Facility",
        all = TRUE
    ))
    expect_equal(r_env$n_calls, 1L)
    expect_equal(unique(r_env$res[case == "c1", environment_name]), "RUN PERIOD 1")
    expect_equal(unique(r_env$res[case == "c4", environment_name]), "RUN PERIOD ALT")

    # Differing Time grids -> 2 stri_datetime_create calls and distinct accurate datetimes
    r_diff <- count_dt_create(sql_batch_report_data(
        c(f1, f5),
        index = 1:2,
        case = c("jan", "jul"),
        name = "Electricity:Facility",
        all = TRUE
    ))
    expect_equal(r_diff$n_calls, 2L)
    expect_equal(unique(lubridate::month(r_diff$res[case == "jan", datetime])), 1L)
    expect_equal(unique(lubridate::month(r_diff$res[case == "jul", datetime])), 7L)
    expect_equal(lubridate::hour(r_diff$res[case == "jul", datetime]), 10:13)

    # Wide report_data across identical grids also reuses cached grid without mutating cache
    r_wide <- count_dt_create(sql_batch_report_data(
        c(f1, f2),
        index = 1:2,
        case = c("c1", "c2"),
        name = "Electricity:Facility",
        wide = TRUE,
        all = TRUE
    ))
    expect_equal(r_wide$n_calls, 1L)
    expect_equal(nrow(r_wide$res), 8L)
    expect_equal(names(r_wide$res)[1:2], c("index", "case"))
})

test_that("Batch tabular_data pivots once with uniform types, ordering, and row-name isolation", {
    skip_on_cran()

    # Case 1 has placeholder "-" in ValueCol (unitless) and empty row_name fill
    t1 <- data.frame(
        report_name = rep("ABUPS", 6L),
        report_for = rep("Entire Facility", 6L),
        table_name = rep("Summary", 6L),
        column_name = c("ValueCol", "ValueCol", "LabelCol", "LabelCol", "Energy", "Energy"),
        row_name = c("GroupA", "", "GroupA", "", "GroupA", ""),
        units = c("", "", "", "", "GJ", "GJ"),
        value = c("-", "-", "Alpha", "Beta", "10.0", "20.0"),
        stringsAsFactors = FALSE
    )
    # Case 2 has numeric values in ValueCol and starts with empty row_name (must NOT inherit Case 1's "GroupA")
    t2 <- data.frame(
        report_name = rep("ABUPS", 6L),
        report_for = rep("Entire Facility", 6L),
        table_name = rep("Summary", 6L),
        column_name = c("ValueCol", "ValueCol", "LabelCol", "LabelCol", "Energy", "Energy"),
        row_name = c("", "GroupB", "", "GroupB", "", "GroupB"),
        units = c("", "", "", "", "GJ", "GJ"),
        value = c("42.5", "100", "Gamma", "Delta", "-", "35.5"),
        stringsAsFactors = FALSE
    )

    f1 <- make_test_eplus_sql(tabular_rows = t1)
    f2 <- make_test_eplus_sql(tabular_rows = t2)
    on.exit(unlink(c(f1, f2)), add = TRUE)

    # wide = FALSE
    long_dt <- sql_batch_tabular_data(
        c(f2, f1),
        index = c(2L, 1L),
        case = c("second", "first"),
        wide = FALSE
    )
    expect_equal(names(long_dt), c(
        "index", "case", "report_name", "report_for", "table_name",
        "column_name", "row_name", "units", "value"
    ))
    expect_equal(nrow(long_dt), 12L)
    expect_equal(unique(long_dt$case), c("second", "first"))

    # wide = TRUE, string_value = FALSE -> uniform numeric column even when case 1 has only "-"
    wide_res <- sql_batch_tabular_data(
        c(f2, f1),
        index = c(2L, 1L),
        case = c("second", "first"),
        wide = TRUE,
        string_value = FALSE
    )
    expect_equal(names(wide_res), "ABUPS.Entire Facility.Summary")
    tbl <- wide_res[[1L]]
    expect_equal(names(tbl), c(
        "index", "case", "report_name", "report_for", "table_name",
        "row_name", "ValueCol", "LabelCol", "Energy [GJ]"
    ))
    # Preserves input ordering: case 2 ("second") before case 1 ("first")
    expect_equal(tbl$index, c(2L, 2L, 1L, 1L))
    expect_equal(tbl$case, c("second", "second", "first", "first"))
    # Uniform numeric types across cases
    expect_type(tbl$ValueCol, "double")
    expect_type(tbl$`Energy [GJ]`, "double")
    expect_type(tbl$LabelCol, "character")
    expect_equal(tbl$ValueCol, c(42.5, 100, NA_real_, NA_real_))
    expect_equal(tbl$`Energy [GJ]`, c(NA_real_, 35.5, 10.0, 20.0))
    # Downward fill isolated per case: Case 2 row 1 stays "", Case 1 row 2 fills to "GroupA"
    expect_equal(tbl$row_name, c("", "GroupB", "GroupA", "GroupA"))

    # Duplicate case indices (e.g. which = c(1, 1)) do not collide in dcast
    dup_res <- sql_batch_tabular_data(
        c(f1, f1),
        index = c(1L, 1L),
        case = c("first", "first"),
        wide = TRUE,
        string_value = FALSE
    )
    expect_equal(nrow(dup_res[[1L]]), 4L)
    expect_equal(dup_res[[1L]]$`Energy [GJ]`, c(10.0, 20.0, 10.0, 20.0))

    # Empty matches
    expect_equal(
        sql_batch_tabular_data(c(f1, f2), index = 1:2, case = c("a", "b"), table_name = "Missing", wide = TRUE),
        list()
    )
    empty_long <- sql_batch_tabular_data(c(f1, f2), index = 1:2, case = c("a", "b"), table_name = "Missing", wide = FALSE)
    expect_equal(nrow(empty_long), 0L)
    expect_equal(names(empty_long), c(
        "index", "case", "report_name", "report_for", "table_name",
        "column_name", "row_name", "units", "value"
    ))
})

test_that("Batch SQL error paths cleanly detach attached file and shut down DuckDB", {
    skip_on_cran()

    f1 <- make_test_eplus_sql()
    f2 <- make_test_eplus_sql()
    on.exit(unlink(c(f1, f2)), add = TRUE)

    exec_calls <- character()
    shutdown_count <- 0L
    orig_exec <- duckdb::sql_exec
    orig_disconnect <- duckdb::dbDisconnect

    expect_error(
        with_mocked_bindings(
            sql_batch_read_table(c(f1, f2), "NoSuchTableXYZ"),
            sql_exec = function(sql, conn) {
                exec_calls <<- c(exec_calls, as.character(sql))
                orig_exec(sql, conn = conn)
            },
            dbDisconnect = function(conn, shutdown = FALSE, ...) {
                if (isTRUE(shutdown)) shutdown_count <<- shutdown_count + 1L
                orig_disconnect(conn, shutdown = shutdown, ...)
            },
            .package = "duckdb"
        ),
        "no such table: NoSuchTableXYZ",
        class = "eplusr_error_sql_table"
    )

    expect_equal(shutdown_count, 1L)
    expect_equal(sum(exec_calls == "USE memory"), 1L)
    expect_equal(sum(exec_calls == "DETACH eplus_sql"), 1L)
})

test_that("Batch SQL helpers match single-case outputs identically on real EnergyPlus SQLite", {
    skip_on_cran()

    bundle <- latest_output_bundle()
    sql_path <- bundle$job$locate_output(".sql")
    sqls <- c(sql_path, sql_path)
    idx <- c(2L, 5L)
    cases <- c("case_b", "case_e")

    # report_data parity: long, all = TRUE, wide = TRUE
    rd_single_1 <- get_sql_report_data(sql_path, index = 2L, case = "case_b", tz = "UTC")
    rd_single_2 <- get_sql_report_data(sql_path, index = 5L, case = "case_e", tz = "UTC")
    rd_batch <- sql_batch_report_data(sqls, index = idx, case = cases, tz = "UTC")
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
        get_sql_report_data(sql_path, index = 2L, case = "case_b", all = TRUE, tz = "UTC"),
        get_sql_report_data(sql_path, index = 5L, case = "case_e", all = TRUE, tz = "UTC")
    ))
    rd_all_batch <- sql_batch_report_data(sqls, index = idx, case = cases, all = TRUE, tz = "UTC")
    expect_identical(rd_all_batch, rd_all_single)

    rd_wide_single <- rbindlist(list(
        get_sql_report_data(sql_path, index = 2L, case = "case_b", wide = TRUE, tz = "UTC"),
        get_sql_report_data(sql_path, index = 5L, case = "case_e", wide = TRUE, tz = "UTC")
    ))
    rd_wide_batch <- sql_batch_report_data(sqls, index = idx, case = cases, wide = TRUE, tz = "UTC")
    expect_identical(rd_wide_batch, rd_wide_single)

    # tabular_data parity: long and wide (including n_sql == 1L fast path)
    tab_long_1 <- get_sql_tabular_data(sql_path, index = 2L, case = "case_b", table_name = "Site and Source Energy")
    tab_long_single <- rbindlist(list(
        tab_long_1,
        get_sql_tabular_data(sql_path, index = 5L, case = "case_e", table_name = "Site and Source Energy")
    ))
    tab_long_batch <- sql_batch_tabular_data(sqls, index = idx, case = cases, table_name = "Site and Source Energy")
    expect_equal(tab_long_batch, tab_long_single)
    expect_equal(
        sql_batch_tabular_data(sqls[1L], index = idx[1L], case = cases[1L], table_name = "Site and Source Energy"),
        tab_long_1
    )

    tab_wide_single_1 <- get_sql_tabular_data(sql_path, index = 2L, case = "case_b", wide = TRUE, string_value = FALSE)
    tab_wide_single_2 <- get_sql_tabular_data(sql_path, index = 5L, case = "case_e", wide = TRUE, string_value = FALSE)
    tab_wide_batch <- sql_batch_tabular_data(sqls, index = idx, case = cases, wide = TRUE, string_value = FALSE)
    expect_equal(names(tab_wide_batch), names(tab_wide_single_1))
    for (nm in names(tab_wide_batch)) {
        expect_equal(
            tab_wide_batch[[nm]],
            rbindlist(list(tab_wide_single_1[[nm]], tab_wide_single_2[[nm]]), fill = TRUE)
        )
    }
})

test_that("SQL batch edge cases: NA integer filter, NA row_name fill, detach return, UTC default", {
    skip_on_cran()
    # 1. is_contiguous_int() and query_report_data_con() tolerate NA_integer_ without invalid SQL
    expect_false(is_contiguous_int(c(1L, NA_integer_)))
    expect_true(is_contiguous_int(integer()))
    expect_true(is_contiguous_int(5L))
    expect_true(is_contiguous_int(c(2L, 3L, 4L)))
    expect_false(is_contiguous_int(c(1L, 3L)))

    con <- open_duckdb_sqlite_session()
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    # Detaching when nothing is attached returns FALSE (not masked as TRUE)
    expect_false(detach_duckdb_sqlite(con))

    duckdb::sql_exec(
        "CREATE TABLE ReportData (TimeIndex INTEGER, ReportDataDictionaryIndex INTEGER, Value DOUBLE);
         INSERT INTO ReportData VALUES (1, 1, 10.0), (2, 1, 20.0), (3, 2, 30.0), (4, 3, 40.0);",
        conn = con
    )
    expect_equal(nrow(query_report_data_con(con, time_idx = NA_integer_, dict_idx = 1L)), 0L)
    expect_equal(nrow(query_report_data_con(con, time_idx = integer(), dict_idx = 1L)), 0L)
    expect_equal(nrow(query_report_data_con(con)), 4L)
    expect_equal(
        query_report_data_con(con, time_idx = c(1L, NA_integer_), dict_idx = c(1L, NA_integer_))$value,
        10.0
    )
    # Contiguous BETWEEN and non-contiguous SEMI JOIN pushdown branches
    expect_equal(query_report_data_con(con, time_idx = 1:2, dict_idx = 1L)$value, c(10.0, 20.0))
    expect_equal(sort(query_report_data_con(con, time_idx = c(1L, 4L), dict_idx = c(1L, 3L))$value), c(10.0, 40.0))

    # 2. format_tabular_data_wide() fills NA row_name downwards (TRA = "replace_fill") and handles empty / string_value
    expect_equal(format_tabular_data_wide(data.table::data.table()), list())
    dt_tab <- data.table::data.table(
        index = c(1L, 1L, 1L),
        case = c("c1", "c1", "c1"),
        report_name = "R1", report_for = "F1", table_name = "T1",
        column_name = "Val", units = "kWh",
        row_name = c("Total", NA_character_, ""),
        value = c("1", "2", "3")
    )
    wide_res <- format_tabular_data_wide(data.table::copy(dt_tab), string_value = FALSE)
    expect_equal(wide_res[[1L]]$row_name, c("Total", "Total", "Total"))
    expect_type(wide_res[[1L]][["Val [kWh]"]], "double")

    wide_str <- format_tabular_data_wide(data.table::copy(dt_tab), string_value = TRUE)
    expect_type(wide_str[[1L]][["Val [kWh]"]], "character")

    # 3. Empty sqls and single-file sql_batch_* branches
    expect_equal(sql_batch_list_table(character()), list())
    expect_equal(sql_batch_read_table(character(), "Time"), list())
    expect_equal(nrow(sql_batch_report_data(character())), 0L)
    expect_equal(nrow(sql_batch_tabular_data(character(), wide = FALSE)), 0L)
    expect_equal(sql_batch_tabular_data(character(), wide = TRUE), list())

    # 4. Default tz of sql_batch_report_data() matches get_sql_report_data() ("UTC")
    expect_identical(formals(sql_batch_report_data)$tz, "UTC")
})

test_that("TabularData uses adaptive integer-index decoding and integer predicate pushdown", {
    skip_on_cran()

    # Build a SQLite fixture with >70 distinct row names to exercise =, BETWEEN, IN, and SEMI JOIN pushdown
    n_rows <- 80L
    tab_rows <- data.frame(
        report_name = rep(c("ABUPS", "InitSummary"), each = n_rows / 2L),
        report_for = rep("Entire Facility", n_rows),
        table_name = rep(c("TblA", "TblB", "TblC", "TblD"), each = n_rows / 4L),
        column_name = rep(c("Energy", "SciVal", "SpaceUnit", "Label"), times = n_rows / 4L),
        row_name = sprintf("Row_%03d", seq_len(n_rows)),
        units = rep(c("GJ", "", " ", ""), times = n_rows / 4L),
        value = rep(c("12.5", "1.25e-3", "  -4.2E+2", "alpha"), times = n_rows / 4L),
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
        list(res = res, queries = queries, registered = registered, unregistered = unregistered)
    }

    # Unfiltered: reads Strings once + scans TabularData integers without any INNER JOIN Strings
    c_all <- capture_td(get_sql_tabular_data(f1, case = "c1"))
    expect_false(any(grepl("INNER JOIN Strings", c_all$queries, fixed = TRUE)))
    expect_equal(sum(grepl("FROM Strings\\b", c_all$queries)), 1L)
    expect_equal(sum(grepl("FROM TabularData\\b", c_all$queries)), 1L)
    expect_equal(nrow(c_all$res), n_rows)

    # Single string match -> integer equality (=)
    c_eq <- capture_td(get_sql_tabular_data(f1, table_name = "tbla", case = "c1"))
    td_q_eq <- c_eq$queries[grepl("FROM TabularData\\b", c_eq$queries)]
    expect_length(td_q_eq, 1L)
    expect_match(td_q_eq, "td\\.TableNameIndex = [0-9]+")
    expect_length(c_eq$registered, 0L)
    expect_equal(nrow(c_eq$res), 20L)

    # Contiguous integer range -> BETWEEN
    c_btw <- capture_td(get_sql_tabular_data(f1, table_name = c("TblA", "TblB"), case = "c1"))
    td_q_btw <- c_btw$queries[grepl("FROM TabularData\\b", c_btw$queries)]
    expect_length(td_q_btw, 1L)
    expect_match(td_q_btw, "td\\.TableNameIndex BETWEEN [0-9]+ AND [0-9]+")
    expect_equal(nrow(c_btw$res), 40L)

    # Small non-contiguous integer set -> IN (...)
    c_in <- capture_td(get_sql_tabular_data(f1, table_name = c("TblA", "TblD"), case = "c1"))
    td_q_in <- c_in$queries[grepl("FROM TabularData\\b", c_in$queries)]
    expect_length(td_q_in, 1L)
    expect_match(td_q_in, "td\\.TableNameIndex IN \\([0-9]+,[0-9]+\\)")
    expect_equal(nrow(c_in$res), 40L)

    # Large non-contiguous integer set (>64) -> registered SEMI JOIN + BETWEEN, unregistered cleanly
    big_rows <- sprintf("Row_%03d", setdiff(seq_len(n_rows), c(5L, 25L, 55L)))
    c_semi <- capture_td(get_sql_tabular_data(f1, row_name = big_rows, case = "c1"))
    td_q_semi <- c_semi$queries[grepl("FROM TabularData\\b", c_semi$queries)]
    expect_length(td_q_semi, 1L)
    expect_match(td_q_semi, "SEMI JOIN temp\\.main\\.__eplusr_td_row_name")
    expect_equal(c_semi$registered, "__eplusr_td_row_name")
    expect_equal(c_semi$unregistered, "__eplusr_td_row_name")
    expect_equal(nrow(c_semi$res), length(big_rows))

    # Empty filter match short-circuits without scanning TabularData
    c_miss <- capture_td(get_sql_tabular_data(f1, table_name = "DoesNotExist", case = "c1"))
    expect_false(any(grepl("FROM TabularData\\b", c_miss$queries)))
    expect_equal(nrow(c_miss$res), 0L)
    expect_equal(names(c_miss$res), c(
        "case", "report_name", "report_for", "table_name",
        "column_name", "row_name", "units", "value"
    ))

    # Zero-length character filter also short-circuits cleanly for single and batch (long & wide)
    c_zero <- capture_td(sql_batch_tabular_data(c(f1, f2), index = 1:2, case = c("a", "b"), table_name = character(0L)))
    expect_false(any(grepl("FROM TabularData\\b", c_zero$queries)))
    expect_equal(nrow(c_zero$res), 0L)
    expect_equal(names(c_zero$res), c(
        "index", "case", "report_name", "report_for", "table_name",
        "column_name", "row_name", "units", "value"
    ))
    expect_equal(
        sql_batch_tabular_data(c(f1, f2), index = 1:2, case = c("a", "b"), table_name = character(0L), wide = TRUE),
        list()
    )
    expect_equal(
        nrow(sql_batch_tabular_data(f1, index = 1L, case = "a", table_name = "DoesNotExist", wide = FALSE)),
        0L
    )

    # Sparse / unsorted StringIndex & missing StringIndex preserve INNER JOIN semantics
    f_sparse <- tempfile(fileext = ".sql")
    on.exit(unlink(f_sparse), add = TRUE)
    con <- open_duckdb_sqlite_session()
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    duckdb::sql_exec(paste0("ATTACH ", duckdb::dbQuoteLiteral(con, f_sparse), " AS sp (TYPE sqlite)"), conn = con)
    duckdb::sql_exec("CREATE TABLE sp.Strings (StringIndex INTEGER, Value VARCHAR)", conn = con)
    duckdb::sql_exec("INSERT INTO sp.Strings VALUES (100, 'R1'), (50, 'F1'), (200, 'T1'), (10, 'Col1'), (300, 'Row1'), (5, 'GJ')", conn = con)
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

test_that("format_tabular_data_wide deduplicates regex inference and handles scientific notation, units, empty rows, and reserved names", {
    skip_on_cran()

    # Multi-case table with scientific notation, space-unit, missing-unit, empty/dash rows, and repeated labels
    base_tab <- data.frame(
        report_name = rep("ABUPS", 12L),
        report_for = rep("Entire Facility", 12L),
        table_name = rep("EdgeTbl", 12L),
        column_name = rep(c("SciCol", "SpaceCol", "TextCol", "UnitCol"), each = 3L),
        row_name = rep(c("R1", "", "-"), times = 4L),
        units = rep(c("", " ", "", "kWh"), each = 3L),
        value = c(
            "-", "  -3.5e-2", "-",
            "1.2E+3", "42.", "-",
            "ZoneA", "ZoneB", "-",
            "10.5", "20.5", "-"
        ),
        stringsAsFactors = FALSE
    )
    f1 <- make_test_eplus_sql(tabular_rows = base_tab)
    on.exit(unlink(f1), add = TRUE)

    # Count regex calls across 10 cases -> must stay bounded by unique column values, not 10x rows
    regex_elems <- 0L
    orig_regex <- stringi::stri_detect_regex
    w10 <- with_mocked_bindings(
        sql_batch_tabular_data(
            rep(f1, 10L),
            index = seq_len(10L),
            case = sprintf("c%02d", seq_len(10L)),
            wide = TRUE,
            string_value = FALSE
        ),
        stri_detect_regex = function(str, pattern, ...) {
            regex_elems <<- regex_elems + length(str)
            orig_regex(str, pattern, ...)
        },
        .package = "stringi"
    )
    # 10 cases * 9 unitless/space-unit rows = 90 rows; deduplicated regex checks far fewer
    expect_lt(regex_elems, 15L)

    tbl <- w10[["ABUPS.Entire Facility.EdgeTbl"]]
    expect_equal(nrow(tbl), 20L) # dash-dash rows dropped (2 rows per case * 10)
    expect_equal(names(tbl), c(
        "index", "case", "report_name", "report_for", "table_name", "row_name",
        "SciCol", "SpaceCol [ ]", "TextCol", "UnitCol [kWh]"
    ))
    expect_type(tbl$SciCol, "double")
    expect_type(tbl[["SpaceCol [ ]"]], "double")
    expect_type(tbl$TextCol, "character")
    expect_type(tbl[["UnitCol [kWh]"]], "double")
    expect_equal(tbl$SciCol[1:2], c(NA_real_, -0.035))
    expect_equal(tbl[["SpaceCol [ ]"]][1:2], c(1200, 42))
    expect_equal(tbl$row_name[1:2], c("R1", "R1"))

    # Single-case vs batch parity (wide = TRUE, string_value = FALSE and TRUE)
    w1 <- get_sql_tabular_data(f1, index = 1L, case = "c01", wide = TRUE, string_value = FALSE)
    expect_equal(tbl[index == 1L], w1[[1L]], ignore_attr = "sorted")
    wb1 <- sql_batch_tabular_data(f1, index = 1L, case = "c01", wide = TRUE, string_value = FALSE)
    expect_null(attr(wb1[[1L]], "sorted", exact = TRUE))
    expect_equal(tbl[index == 1L], wb1[[1L]])

    w1_str <- get_sql_tabular_data(f1, index = 1L, case = "c01", wide = TRUE, string_value = TRUE)
    expect_type(w1_str[[1L]]$SciCol, "character")

    # Reserved column name ("row_index") triggers dcast fallback cleanly without overwriting ID column
    dt_res <- data.table::data.table(
        case = c("c1", "c1"),
        report_name = "R", report_for = "F", table_name = "T",
        column_name = c("row_index", "Val"),
        row_name = c("A", "A"),
        units = c("", "GJ"),
        value = c("lbl", "5.5")
    )
    w_res <- format_tabular_data_wide(dt_res, string_value = FALSE)
    expect_equal(nrow(w_res[[1L]]), 1L)
    expect_equal(w_res[[1L]]$row_index, "lbl")
    expect_equal(w_res[[1L]][["Val [GJ]"]], 5.5)
})

test_that("ReportDataDictionary pushdown, cached wide Date/Time reuse, and invalid-date parity", {
    skip_on_cran()

    # Fixture with meter having NULL KeyValue (like real EnergyPlus SQLite) and leap-day Feb 29
    make_custom_sql <- function(env_name = "RUN PERIOD 1", month = c(1L, 1L, 1L, 1L),
                                day = c(1L, 1L, 1L, 1L), hour = 1:4, values = c(1, 2, 3, 4)) {
        f <- make_test_eplus_sql(
            env_name = env_name, month = month, day = day, hour = hour,
            minute = rep(0L, length(hour)), day_type = rep("Sunday", length(hour)),
            values = values
        )
        # Set meter 1 KeyValue to SQL NULL to test IS NOT DISTINCT FROM parity
        con <- duckdb::dbConnect(suppressMessages(duckdb::duckdb()), dbdir = ":memory:")
        on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
        duckdb::sql_exec("LOAD sqlite", conn = con)
        duckdb::sql_exec(paste0("ATTACH ", duckdb::dbQuoteLiteral(con, f), " AS w (TYPE sqlite)"), conn = con)
        on.exit(tryCatch(duckdb::sql_exec("DETACH w", conn = con), error = function(e) NULL), add = TRUE)
        duckdb::sql_exec("UPDATE w.ReportDataDictionary SET KeyValue = NULL WHERE ReportDataDictionaryIndex = 1", conn = con)
        f
    }

    f1 <- make_custom_sql(values = c(1, 2, 3, 4))
    f2 <- make_custom_sql(values = c(10, 20, 30, 40))
    f3 <- make_custom_sql(env_name = "RUN PERIOD ALT", values = c(100, 200, 300, 400))
    f_leap1 <- make_custom_sql(month = c(2L, 2L), day = c(28L, 29L), hour = c(1L, 1L), values = c(5, 6))
    f_leap2 <- make_custom_sql(month = c(2L, 2L), day = c(28L, 29L), hour = c(1L, 1L), values = c(7, 8))
    on.exit(unlink(c(f1, f2, f3, f_leap1, f_leap2)), add = TRUE)

    # 1. Dict pushdown: lower(d.Name) IN (...) pushed to DuckDB; no full-dict lowercasing in R
    queries <- character()
    orig_query <- duckdb::sql_query
    rd_name <- with_mocked_bindings(
        sql_batch_report_data(
            c(f1, f2), index = 1:2, case = c("a", "b"),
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
    expect_true(all(grepl("lower\\(d\\.Name\\) IN \\('electricity:facility'\\)", dict_qs)))
    expect_equal(rd_name$value, c(1, 2, 3, 4, 10, 20, 30, 40))
    expect_true(all(is.na(rd_name$key_value)))

    # 2. kv_df with NA key_value matches SQL NULL meters identically to single-case
    dict_df <- get_sql_report_data_dict(f1)
    expect_true(is.na(dict_df$key_value[[1L]]))
    rd_kv_batch <- sql_batch_report_data(c(f1, f2), index = 1:2, case = c("a", "b"), key_value = dict_df)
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
            c(f1, f2, f3), index = 1:3, case = c("a", "b", "c"),
            name = "Electricity:Facility", wide = TRUE, all = TRUE
        ),
        add_csv_time = function(time) {
            csv_calls <<- csv_calls + 1L
            orig_add_csv(time)
        }
    )
    expect_equal(csv_calls, 1L)
    w_single <- rbindlist(list(
        get_sql_report_data(f1, index = 1L, case = "a", name = "Electricity:Facility", wide = TRUE, all = TRUE),
        get_sql_report_data(f2, index = 2L, case = "b", name = "Electricity:Facility", wide = TRUE, all = TRUE),
        get_sql_report_data(f3, index = 3L, case = "c", name = "Electricity:Facility", wide = TRUE, all = TRUE)
    ))
    expect_equal(w_same, w_single)
    expect_equal(unique(w_same[case == "a", environment_name]), "RUN PERIOD 1")
    expect_equal(unique(w_same[case == "c", environment_name]), "RUN PERIOD ALT")

    # 4. Parity across tz, year, period, day_type, environment_name
    for (wide_flag in c(FALSE, TRUE)) {
        b_flt <- sql_batch_report_data(
            c(f1, f2), index = 1:2, case = c("a", "b"),
            name = "Site Outdoor Air Drybulb Temperature",
            year = 2021, tz = "Asia/Shanghai",
            period = as.Date("2021-01-01"), day_type = "Sunday",
            environment_name = "RUN PERIOD 1",
            all = TRUE, wide = wide_flag
        )
        s_flt <- rbindlist(list(
            get_sql_report_data(
                f1, index = 1L, case = "a",
                name = "Site Outdoor Air Drybulb Temperature",
                year = 2021, tz = "Asia/Shanghai",
                period = as.Date("2021-01-01"), day_type = "Sunday",
                environment_name = "RUN PERIOD 1",
                all = TRUE, wide = wide_flag
            ),
            get_sql_report_data(
                f2, index = 2L, case = "b",
                name = "Site Outdoor Air Drybulb Temperature",
                year = 2021, tz = "Asia/Shanghai",
                period = as.Date("2021-01-01"), day_type = "Sunday",
                environment_name = "RUN PERIOD 1",
                all = TRUE, wide = wide_flag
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
                c(f_leap1, f_leap2), index = 1:2, case = c("l1", "l2"),
                name = "Electricity:Facility", year = 2019, wide = TRUE
            ),
            eplusr_warning_invalid_epw_date_introduced = function(w) {
                warn_count <<- warn_count + 1L
                invokeRestart("muffleWarning")
            }
        ),
        stri_datetime_create = function(year, month, day, hour, minute, ..., tz = "UTC") {
            res <- orig_dt_create(year, month, day, hour, minute, ..., tz = tz)
            res[month == 2L & day == 29L] <- as.POSIXct(NA_real_, origin = "1970-01-01", tz = tz)
            res
        },
        .package = "stringi"
    )
    expect_equal(warn_count, 2L)
    expect_equal(nrow(w_inv), 4L)
})

test_that("decode_tabular_string_col and wide_tabular_data handle NA indices, NA row_name sort, unit collisions, and direct calls", {
    skip_on_cran()

    # 1. NA_integer_ in col_idx never matches NA_integer_ in str_dict$idx (SQL INNER JOIN semantics)
    str_dict <- list(
        n = 2L,
        idx = c(1L, NA_integer_),
        val = c("A", "NA_VAL"),
        dense = FALSE,
        lut = NULL,
        has_lut = NULL,
        max_idx = 1L
    )
    dec <- decode_tabular_string_col(c(1L, NA_integer_), str_dict)
    expect_equal(dec$valid, c(TRUE, FALSE))
    expect_equal(dec$val[[1L]], "A")
    expect_true(is.na(dec$val[[2L]]))

    # 2. Unit-appending collision ("A [kWh]" + "" vs "A" + "kWh") falls back safely to dcast
    dt_coll <- data.table::data.table(
        report_name = "R1", report_for = "F1", table_name = "T1",
        column_name = c("A [kWh]", "A"),
        units = c("", "kWh"),
        row_name = c("Row1", "Row1"),
        value = c("10", "20")
    )
    expect_warning(
        w_coll <- format_tabular_data_wide(data.table::copy(dt_coll), string_value = TRUE),
        "fun\\.aggregate"
    )
    expect_equal(length(w_coll), 1L)
    expect_true("A [kWh]" %in% names(w_coll[[1L]]))

    # 3. NA row_name sorts first (matching dcast.data.table)
    dt_na_rn <- data.table::data.table(
        report_name = "R1", report_for = "F1", table_name = "T1",
        column_name = c("Val", "Val"),
        units = c("", ""),
        row_name = c("RowB", NA_character_),
        value = c("2", "1")
    )
    dt_na_rn[, row_index := c(1L, 1L)]
    dt_na_rn[, is_num := TRUE]
    w_na <- wide_tabular_data(data.table::copy(dt_na_rn), string_value = FALSE)
    expect_true(is.na(w_na$row_name[[1L]]))
    expect_equal(w_na$row_name[[2L]], "RowB")

    # 4. Direct wide_tabular_data() call with has_cid = FALSE and non-NULL case_index/case_name does not fail
    dt_direct <- data.table::data.table(
        report_name = "R1", report_for = "F1", table_name = "T1",
        column_name = "Val", row_name = "Row1", row_index = 1L,
        value = "42", is_num = TRUE
    )
    w_dir <- wide_tabular_data(dt_direct, string_value = FALSE, case_index = 1L, case_name = "c1")
    expect_equal(w_dir$Val, 42)
    expect_false("index" %in% names(w_dir))
    expect_false("case" %in% names(w_dir))
})

test_that("SQL tabular/report-dict/time helpers cover empty, sparse, >64, non-ASCII, and fallback edge cases", {
    skip_on_cran()

    # 1. Empty Strings table and empty TabularData table
    f_empty <- tempfile(fileext = ".sql")
    on.exit(unlink(f_empty), add = TRUE)
    con <- open_duckdb_sqlite_session()
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    duckdb::sql_exec(paste0("ATTACH ", duckdb::dbQuoteLiteral(con, f_empty), " AS em (TYPE sqlite)"), conn = con)
    duckdb::sql_exec("CREATE TABLE em.Strings (StringIndex INTEGER, Value VARCHAR)", conn = con)
    duckdb::sql_exec(
        "CREATE TABLE em.TabularData (TabularDataIndex INTEGER, ReportNameIndex INTEGER, ReportForStringIndex INTEGER, TableNameIndex INTEGER, ColumnNameIndex INTEGER, RowNameIndex INTEGER, UnitsIndex INTEGER, Value VARCHAR)",
        conn = con
    )
    duckdb::sql_exec("DETACH em", conn = con)
    expect_equal(nrow(get_sql_tabular_data(f_empty, case = "e")), 0L)

    # Non-empty Strings with empty TabularData + unsorted contiguous StringIndex (dense = TRUE)
    f_nodata <- tempfile(fileext = ".sql")
    on.exit(unlink(f_nodata), add = TRUE)
    duckdb::sql_exec(paste0("ATTACH ", duckdb::dbQuoteLiteral(con, f_nodata), " AS nd (TYPE sqlite)"), conn = con)
    duckdb::sql_exec("CREATE TABLE nd.Strings (StringIndex INTEGER, Value VARCHAR)", conn = con)
    duckdb::sql_exec("INSERT INTO nd.Strings VALUES (2, 'B'), (1, 'A')", conn = con)
    duckdb::sql_exec(
        "CREATE TABLE nd.TabularData (TabularDataIndex INTEGER, ReportNameIndex INTEGER, ReportForStringIndex INTEGER, TableNameIndex INTEGER, ColumnNameIndex INTEGER, RowNameIndex INTEGER, UnitsIndex INTEGER, Value VARCHAR)",
        conn = con
    )
    duckdb::sql_exec("DETACH nd", conn = con)
    expect_equal(nrow(get_sql_tabular_data(f_nodata, case = "nd")), 0L)

    # 2. decode_tabular_string_col() empty input & sparse has_lut (all-valid and partial-invalid)
    expect_equal(decode_tabular_string_col(integer(), list(lut = NULL)), list(val = character(), valid = NULL))
    sparse_dict <- list(
        n = 2L, idx = c(1L, 3L), val = c("A", "C"),
        dense = FALSE, lut = c("A", NA_character_, "C"),
        has_lut = c(TRUE, FALSE, TRUE), max_idx = 3L
    )
    dec_ok <- decode_tabular_string_col(c(1L, 3L), sparse_dict)
    expect_identical(dec_ok$val, c("A", "C"))
    expect_null(dec_ok$valid)
    dec_part <- decode_tabular_string_col(c(1L, 2L, 3L), sparse_dict)
    expect_identical(dec_part$valid, c(TRUE, FALSE, TRUE))
    expect_false(duckdb_build_int_filter(con, "td", "Col", NA_integer_, "__r", "j")$ok)

    # 3. format_tabular_data_wide(): all-empty rows -> list(); >256 unit rows deduplicated; has_cid fast & dcast fallback
    dt_all_drop <- data.table::data.table(
        report_name = "R", report_for = "F", table_name = "T",
        column_name = "C", units = "", row_name = c("", "-"), value = c("", "-")
    )
    expect_equal(format_tabular_data_wide(dt_all_drop), list())

    n_big <- 270L
    dt_big_units <- data.table::data.table(
        .eplusr_case_id = rep(1L, n_big),
        index = rep(1L, n_big),
        case = rep("c1", n_big),
        report_name = "R", report_for = "F", table_name = "T",
        column_name = rep(c("ColA", "ColB"), each = n_big / 2L),
        units = rep(c("kWh", "W"), each = n_big / 2L),
        row_name = rep(sprintf("Row_%03d", seq_len(n_big / 2L)), times = 2L),
        value = as.character(seq_len(n_big))
    )
    w_big <- format_tabular_data_wide(dt_big_units, string_value = FALSE)
    expect_equal(nrow(w_big[[1L]]), n_big / 2L)
    expect_true(all(c("index", "case", "ColA [kWh]", "ColB [W]") %in% names(w_big[[1L]])))

    # has_cid = TRUE with reserved column name exercises dcast fallback with case_index/case_name
    dt_cid_fb <- data.table::data.table(
        .eplusr_case_id = c(1L, 1L, 2L, 2L),
        report_name = "R", report_for = "F", table_name = "T",
        column_name = c("row_index", "Val", "row_index", "Val"),
        row_name = c("A", "A", "A", "A"),
        row_index = c(1L, 1L, 1L, 1L),
        value = c("x1", "10", "x2", "20"),
        is_num = c(FALSE, TRUE, FALSE, TRUE)
    )
    w_cid_fb <- wide_tabular_data(
        dt_cid_fb, string_value = FALSE,
        case_index = c(1L, 2L), case_name = c("c1", "c2")
    )
    expect_equal(w_cid_fb$case, c("c1", "c2"))
    expect_equal(w_cid_fb$Val, c(10, 20))

    # 4. query_report_data_dict_con(): empty filters in all 3 modes, non-ASCII fallback, and >64 SEMI JOIN
    f_rd <- make_test_eplus_sql(values = c(1, 2, 3, 4))
    on.exit(unlink(f_rd), add = TRUE)
    expect_equal(nrow(get_sql_report_data(f_rd, key_value = character(), all = TRUE, wide = FALSE)), 0L)
    expect_equal(nrow(get_sql_report_data(f_rd, key_value = character(), wide = TRUE)), 0L)
    expect_equal(nrow(get_sql_report_data(f_rd, name = character(), all = FALSE, wide = FALSE)), 0L)
    expect_equal(nrow(get_sql_report_data(f_rd, name = "温度")), 0L)
    big_names <- c("Electricity:Facility", sprintf("Var_%03d", seq_len(70L)))
    expect_equal(nrow(get_sql_report_data(f_rd, name = big_names)), 4L)

    # 5. add_csv_time() NA fallbacks and Daily/Monthly/RunPeriod branches
    dt_tm <- data.table::data.table(
        interval_type = c(0L, 1L, 2L, 2L, 3L, 4L),
        month = c(NA_integer_, 1L, 2L, NA_integer_, 3L, 1L),
        day = c(1L, 2L, 3L, 4L, 1L, 1L),
        hour = c(1L, 2L, 0L, 0L, 0L, 0L),
        minute = c(0L, 0L, 0L, 0L, 0L, 0L),
        simulation_days = c(1L, 1L, 1L, 1L, 1L, 365L)
    )
    out_tm <- add_csv_time(dt_tm)
    expect_equal(out_tm[["Date/Time"]][c(2L, 3L, 5L, 6L)], c("01/02  02:00:00", "02/03", "March", "simdays=365"))
    expect_equal(nrow(add_csv_time(dt_tm[0L])), 0L)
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
        sql_plan_attach_batches(rep("a", 7L), file_sizes = rep(10, 7L), max_files = 3L, max_bytes = 1000),
        list(1:3, 4:6, 7L)
    )
    expect_equal(
        sql_plan_attach_batches(rep("a", 5L), file_sizes = c(200, 200, 200, 600, 100), max_files = 16L, max_bytes = 500),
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
                if (isTRUE(shutdown)) shutdown_count <<- shutdown_count + 1L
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
    expect_equal(sum(grepl("^ATTACH '.+' AS eplus_sql_[0-9]+ \\(TYPE sqlite, READ_ONLY\\)$", tr_tier2$exec)), 5L)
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
                    if (attach_n == 3L) stop("boom on 3rd attach", call. = FALSE)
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
                    if (isTRUE(shutdown)) shut_err <<- shut_err + 1L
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
        duckdb::sql_exec(paste0("ATTACH ", duckdb::dbQuoteLiteral(con, f), " AS w (TYPE sqlite)"), conn = con)
        on.exit(tryCatch(duckdb::sql_exec("DETACH w", conn = con), error = function(e) NULL), add = TRUE)
        duckdb::sql_exec("UPDATE w.ReportDataDictionary SET KeyValue = NULL WHERE ReportDataDictionaryIndex = 1", conn = con)
        f
    }

    tab_common <- data.frame(
        report_name = c("ABUPS", "ABUPS", "ABUPS", "Init", "Init"),
        report_for = c("Entire Facility", "Entire Facility", "Entire Facility", "Entire Facility", "Entire Facility"),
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

    f1 <- set_null_meter(make_test_eplus_sql(values = c(1, 2, 3, 4), tabular_rows = tab_common))
    f2 <- set_null_meter(make_test_eplus_sql(values = c(10, 20, 30, 40), tabular_rows = tab_common))
    f3 <- set_null_meter(make_test_eplus_sql(values = c(100, 200, 300, 400), tabular_rows = tab_common))
    f4 <- set_null_meter(make_test_eplus_sql(env_name = "RUN PERIOD ALT", values = c(5, 6, 7, 8), tabular_rows = tab_alt))
    f5 <- set_null_meter(make_test_eplus_sql(
        month = c(7L, 7L, 7L, 7L), day = c(15L, 15L, 15L, 15L), hour = c(10L, 11L, 12L, 13L),
        day_type = rep("Saturday", 4L), values = c(21, 22, 23, 24), tabular_rows = tab_alt
    ))
    # Also add an orphan StringIndex row to f4 to verify INNER JOIN parity in Tier 2
    {
        con <- open_duckdb_sqlite_session()
        duckdb::sql_exec(paste0("ATTACH ", duckdb::dbQuoteLiteral(con, f4), " AS w (TYPE sqlite)"), conn = con)
        duckdb::sql_exec("INSERT INTO w.TabularData VALUES (99, 1, 1, 1, 99999, 1, 1, 'orphan')", conn = con)
        duckdb::sql_exec("DETACH w", conn = con)
        duckdb::dbDisconnect(con, shutdown = TRUE)
    }
    on.exit(unlink(c(f1, f2, f3, f4, f5)), add = TRUE)

    homog <- c(f1, f2, f3, f1, f2)
    homog_uniq <- c(f1, f2, f3, make_test_eplus_sql(values = c(50, 60, 70, 80), tabular_rows = tab_common))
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
    expect_tier_parity(function() sql_batch_read_table(hetero, "EnvironmentPeriods"))
    expect_tier_parity(function() sql_batch_report_data_dict(hetero))
    dup_tbls <- expect_tier_parity(function() sql_batch_read_table(homog, "EnvironmentPeriods"))
    # Mutating one duplicate entry does not mutate the other copy
    data.table::set(dup_tbls[[1L]], 1L, "environment_name", "MUTATED")
    expect_false(identical(dup_tbls[[1L]]$environment_name, dup_tbls[[4L]]$environment_name))

    # Heterogeneous table schema fallback in sql_batch_read_table (extra column in one SQLite file)
    f_extra_col <- tempfile(fileext = ".sql")
    file.copy(f1, f_extra_col)
    on.exit(unlink(f_extra_col), add = TRUE)
    {
        con <- open_duckdb_sqlite_session()
        duckdb::sql_exec(paste0("ATTACH ", duckdb::dbQuoteLiteral(con, f_extra_col), " AS w (TYPE sqlite)"), conn = con)
        duckdb::sql_exec("ALTER TABLE w.EnvironmentPeriods ADD COLUMN ExtraCol INTEGER DEFAULT 7", conn = con)
        duckdb::sql_exec("DETACH w", conn = con)
        duckdb::dbDisconnect(con, shutdown = TRUE)
    }
    schema_files <- c(f1, f2, f3, f_extra_col)
    expect_tier_parity(function() sql_batch_read_table(schema_files, "EnvironmentPeriods"))

    # 2. Homogeneous 1:1 batch (hits flat single-pass fast paths for long report_data and tabular_data)
    expect_tier_parity(function() sql_batch_report_data(homog_uniq, index = 1:4, case = paste0("h", 1:4), all = FALSE, wide = FALSE))
    expect_tier_parity(function() sql_batch_report_data(homog_uniq, index = 1:4, case = paste0("h", 1:4), all = TRUE, wide = FALSE))
    expect_tier_parity(function() sql_batch_report_data(homog_uniq, index = 1:4, case = paste0("h", 1:4), all = FALSE, wide = TRUE))
    expect_tier_parity(function() sql_batch_report_data(homog_uniq, index = 1:4, case = paste0("h", 1:4), all = TRUE, wide = TRUE))
    expect_tier_parity(function() sql_batch_report_data(homog_uniq, index = 1:4, case = paste0("h", 1:4), key_value = dict_df, hour = c(1L, 3L)))
    expect_tier_parity(function() sql_batch_report_data(homog_uniq, index = 1:4, case = paste0("h", 1:4), name = "温度"))
    expect_tier_parity(function() sql_batch_report_data(homog_uniq, index = 1:4, case = paste0("h", 1:4), name = character()))
    expect_tier_parity(function() sql_batch_tabular_data(homog_uniq, index = 1:4, case = paste0("h", 1:4), wide = FALSE))
    expect_tier_parity(function() sql_batch_tabular_data(homog_uniq, index = 1:4, case = paste0("h", 1:4), wide = TRUE, string_value = FALSE))
    expect_tier_parity(function() sql_batch_tabular_data(homog_uniq, index = 1:4, case = paste0("h", 1:4), table_name = "End Uses", wide = TRUE))
    expect_tier_parity(function() sql_batch_tabular_data(homog_uniq, index = 1:4, case = paste0("h", 1:4), table_name = "NoSuchTable", wide = FALSE))

    # 3. Heterogeneous & duplicate-path batches (differing Time, Strings, env_name, orphan StringIndex)
    expect_tier_parity(function() sql_batch_report_data(hetero, index = 1:5, case = paste0("c", 1:5), all = FALSE, wide = FALSE))
    expect_tier_parity(function() sql_batch_report_data(hetero, index = 1:5, case = paste0("c", 1:5), all = TRUE, wide = FALSE))
    expect_tier_parity(function() sql_batch_report_data(hetero, index = 1:5, case = paste0("c", 1:5), all = FALSE, wide = TRUE))
    expect_tier_parity(function() sql_batch_report_data(hetero, index = 1:5, case = paste0("c", 1:5), all = TRUE, wide = TRUE))
    expect_tier_parity(function() sql_batch_report_data(hetero, index = 1:5, case = paste0("c", 1:5), key_value = dict_df, wide = TRUE))
    expect_tier_parity(function() sql_batch_report_data(homog, index = 1:5, case = paste0("d", 1:5), wide = FALSE))
    expect_tier_parity(function() sql_batch_tabular_data(hetero, index = 1:5, case = paste0("c", 1:5), wide = FALSE))
    expect_tier_parity(function() sql_batch_tabular_data(hetero, index = 1:5, case = paste0("c", 1:5), wide = TRUE, string_value = FALSE))
    expect_tier_parity(function() sql_batch_tabular_data(homog, index = 1:5, case = paste0("d", 1:5), wide = TRUE, string_value = FALSE))

    # 4. Multi-batch chunking (5 files split into batches of 2 + 2 + 1) matches Tier 1 identically
    orig_plan <- sql_plan_attach_batches
    r_chunk_rd <- with_option(
        list(num_parallel = 4L),
        with_mocked_bindings(
            sql_batch_report_data(hetero, index = 1:5, case = paste0("c", 1:5), wide = TRUE, all = TRUE),
            sql_plan_attach_batches = function(sqls, ...) orig_plan(sqls, max_files = 2L)
        )
    )
    expect_equal(
        r_chunk_rd,
        with_option(list(num_parallel = 1L), sql_batch_report_data(hetero, index = 1:5, case = paste0("c", 1:5), wide = TRUE, all = TRUE))
    )
    r_chunk_td <- with_option(
        list(num_parallel = 4L),
        with_mocked_bindings(
            sql_batch_tabular_data(hetero, index = 1:5, case = paste0("c", 1:5), wide = TRUE),
            sql_plan_attach_batches = function(sqls, ...) orig_plan(sqls, max_files = 2L)
        )
    )
    expect_equal(
        r_chunk_td,
        with_option(list(num_parallel = 1L), sql_batch_tabular_data(hetero, index = 1:5, case = paste0("c", 1:5), wide = TRUE))
    )

    # 5. Invalid-datetime warnings fire for EVERY affected case in Tier 2 (both distinct and repeated files)
    f_leap <- make_test_eplus_sql(month = c(2L, 2L), day = c(28L, 29L), hour = c(1L, 1L), values = c(5, 6))
    on.exit(unlink(f_leap), add = TRUE)
    warn_count <- 0L
    orig_dt_create <- stringi::stri_datetime_create
    with_option(
        list(num_parallel = 4L),
        with_mocked_bindings(
            withCallingHandlers(
                sql_batch_report_data(
                    rep(f_leap, 4L), index = 1:4, case = paste0("l", 1:4),
                    name = "Electricity:Facility", year = 2019
                ),
                eplusr_warning_invalid_epw_date_introduced = function(w) {
                    warn_count <<- warn_count + 1L
                    invokeRestart("muffleWarning")
                }
            ),
            stri_datetime_create = function(year, month, day, hour, minute, ..., tz = "UTC") {
                res <- orig_dt_create(year, month, day, hour, minute, ..., tz = tz)
                res[month == 2L & day == 29L] <- as.POSIXct(NA_real_, origin = "1970-01-01", tz = tz)
                res
            },
            .package = "stringi"
        )
    )
    expect_equal(warn_count, 4L)
})

test_that("finalize_report_data_wide uses direct dense integer-grid scatter and falls back safely on duplicates", {
    skip_on_cran()

    # Build a SQLite fixture with mixed frequencies, shuffled ReportData rows, and duplicate-cell cases
    f_unique <- make_test_eplus_sql(hour = 1:4, values = c(10, 20, 30, 40))
    on.exit(unlink(f_unique), add = TRUE)

    # 1. Unique grid skips dcast.data.table completely and matches exact expected layout
    dcast_calls <- 0L
    orig_dcast <- dcast.data.table
    res_wide <- with_mocked_bindings(
        get_sql_report_data(f_unique, case = "u1", wide = TRUE, all = TRUE),
        dcast.data.table = function(...) {
            dcast_calls <<- dcast_calls + 1L
            orig_dcast(...)
        }
    )
    expect_equal(dcast_calls, 0L)
    expect_null(attr(res_wide, "sorted", exact = TRUE))
    expect_equal(nrow(res_wide), 4L)
    expect_equal(res_wide[["Electricity:Facility [J](Hourly)"]], c(10, 20, 30, 40))
    expect_equal(res_wide[["Environment:Site Outdoor Air Drybulb Temperature [C](Hourly)"]], c(110, 120, 130, 140))

    # 2. Direct finalize_report_data_wide() tests: shuffled rows, sparse subset, non-dense indices, and duplicate fallback
    con <- open_duckdb_sqlite_session()
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    with_duckdb_sqlite_file(con, f_unique, function(con) {
        filters <- prepare_report_data_filters()
        dict <- query_report_data_dict_con(con, filters, all = FALSE, wide = TRUE)
        env <- read_sql_table_con(con, "EnvironmentPeriods")
        time <- read_sql_table_con(con, "Time")
        tg <- resolve_sql_time_grid(env, time, filters, wide = TRUE)

        # Shuffled + sparse (missing time 2 for dict 2, missing dict 3 completely)
        rd_sparse <- data.table::data.table(
            time_index = c(4L, 1L, 3L, 1L, 4L),
            report_data_dictionary_index = c(1L, 1L, 2L, 2L, 2L),
            value = c(40, 10, 130, 110, 140)
        )
        dcast_calls <<- 0L
        w_sp <- with_mocked_bindings(
            finalize_report_data_wide(data.table::copy(rd_sparse), dict, tg$wide_bundle, all = FALSE),
            dcast.data.table = function(...) {
                dcast_calls <<- dcast_calls + 1L
                orig_dcast(...)
            }
        )
        expect_equal(dcast_calls, 0L)
        expect_equal(nrow(w_sp), 3L)
        expect_equal(w_sp[["Electricity:Facility [J](Hourly)"]], c(10, NA_real_, 40))
        expect_equal(w_sp[["Environment:Site Outdoor Air Drybulb Temperature [C](Hourly)"]], c(110, 130, 140))

        # Duplicate (time, dict) cells -> falls back cleanly to dcast.data.table with exact legacy warning & counts
        rd_dup <- data.table::data.table(
            time_index = c(1L, 1L, 2L),
            report_data_dictionary_index = c(1L, 1L, 1L),
            value = c(10, 15, 20)
        )
        dcast_calls <<- 0L
        expect_warning(
            w_dup <- with_mocked_bindings(
                finalize_report_data_wide(data.table::copy(rd_dup), dict, tg$wide_bundle, all = FALSE),
                dcast.data.table = function(...) {
                    dcast_calls <<- dcast_calls + 1L
                    orig_dcast(...)
                }
            ),
            "fun\\.aggregate"
        )
        expect_equal(dcast_calls, 1L)
        expect_equal(w_dup[["Electricity:Facility [J](Hourly)"]], c(2L, 1L))

        # len_tp == n_t but duplicate + missing slot -> also detects duplicate and falls back
        rd_dup_same_len <- data.table::data.table(
            time_index = c(1L, 1L, 2L, 2L),
            report_data_dictionary_index = c(1L, 1L, 2L, 1L),
            value = c(10, 15, 120, 20)
        )
        expect_warning(
            w_dup2 <- finalize_report_data_wide(data.table::copy(rd_dup_same_len), dict, tg$wide_bundle, all = FALSE),
            "fun\\.aggregate"
        )
        expect_equal(w_dup2[["Electricity:Facility [J](Hourly)"]], c(2L, 1L))
        expect_equal(w_dup2[["Environment:Site Outdoor Air Drybulb Temperature [C](Hourly)"]], c(0L, 1L))

        # Empty data returns 0-row data.table with exact columns
        w_empty <- finalize_report_data_wide(
            data.table::data.table(time_index = integer(), report_data_dictionary_index = integer(), value = numeric()),
            dict, tg$wide_bundle, all = TRUE
        )
        expect_equal(nrow(w_empty), 0L)
        expect_equal(names(w_empty), c(
            "environment_period_index", "environment_name", "simulation_days",
            "datetime", "month", "day", "hour", "minute", "day_type", "Date/Time"
        ))

        # Unsorted 1..n time_index and dict_index never trigger dense positional indexing
        expect_true(is_seq_one_to_n(1:4))
        expect_false(is_seq_one_to_n(c(1L, 3L, 2L, 4L)))
        expect_false(is_seq_one_to_n(c(1L, 100L, 3L)))
        expect_false(is_seq_one_to_n(c(1L, NA_integer_, 3L)))
        expect_false(is_seq_one_to_n(integer()))
        expect_false(is_seq_one_to_n(c(1, 2, 3)))

        time_unsorted <- data.table::copy(tg$time)[c(1L, 3L, 2L, 4L)]
        dict_unsorted <- data.table::copy(dict)[c(1L, 3L, 2L)]
        wb_unsorted <- build_wide_sql_time(time_unsorted)
        expect_false(wb_unsorted$dense_time_idx)

        rd_uns <- data.table::data.table(
            time_index = rep(1:4, times = 3L),
            report_data_dictionary_index = rep(1:3, each = 4L),
            value = c(10, 20, 30, 40, 110, 120, 130, 140, 210, 220, 230, 240)
        )
        long_uns <- finalize_report_data(data.table::copy(rd_uns), time = time_unsorted, dict = dict_unsorted, all = FALSE, wide = FALSE)
        long_ref <- finalize_report_data(data.table::copy(rd_uns), time = tg$time, dict = dict, all = FALSE, wide = FALSE)
        expect_equal(long_uns, long_ref)

        wide_uns <- finalize_report_data_wide(data.table::copy(rd_uns), dict = dict_unsorted, wide_bundle = wb_unsorted, all = TRUE)
        wide_ref <- finalize_report_data_wide(data.table::copy(rd_uns), dict = dict, wide_bundle = tg$wide_bundle, all = TRUE)
        expect_equal(wide_uns, wide_ref)
    })
})

test_that("PR #681 review regressions: uncapped num_parallel threads, heterogeneous SQLite column types, and split-free multi-table wide tabular", {
    skip_on_cran()

    # 1. num_parallel = 12L passes SET threads = 12 without capping at 8
    files4 <- vapply(1:4, function(i) make_test_eplus_sql(values = c(i, i + 1, i + 2, i + 3)), character(1L))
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
        duckdb::sql_exec(paste0("ATTACH ", duckdb::dbQuoteLiteral(con, f), " AS w (TYPE sqlite)"), conn = con)
        on.exit(tryCatch(duckdb::sql_exec("DETACH w", conn = con), error = function(e) NULL), add = TRUE)
        duckdb::sql_exec(sprintf("CREATE TABLE w.CustomTbl (Id INTEGER, Val %s)", val_type), conn = con)
        duckdb::sql_exec(sprintf("INSERT INTO w.CustomTbl VALUES (1, %s)", val_sql), conn = con)
        f
    }
    ft1 <- make_typed_sql("INTEGER", "10")
    ft2 <- make_typed_sql("INTEGER", "20")
    ft3 <- make_typed_sql("INTEGER", "30")
    ft4 <- make_typed_sql("VARCHAR", "'alpha'")
    on.exit(unlink(c(ft1, ft2, ft3, ft4)), add = TRUE)

    typed_files <- c(ft1, ft2, ft3, ft4)
    res_t1 <- with_option(list(num_parallel = 1L), sql_batch_read_table(typed_files, "CustomTbl"))
    res_t2 <- with_option(list(num_parallel = 4L), sql_batch_read_table(typed_files, "CustomTbl"))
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
        format_tabular_data_wide(data.table::copy(dt_multi), string_value = FALSE),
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
