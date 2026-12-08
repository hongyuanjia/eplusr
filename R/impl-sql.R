#' @importFrom duckdb duckdb sql_exec
#' @importFrom data.table setDT setcolorder setorder
#' @importFrom lubridate year force_tz
NULL

# RPFREQ {{{
RPFREQ <- c(
    "Each Call" = -1L,
    "TimeStep"  =  0L,
    "Hourly"    =  1L,
    "Daily"     =  2L,
    "Monthly"   =  3L,
    "RunPeriod" =  4L,
    "Annual"    =  5L
)
# }}}
# open_duckdb_sqlite_session {{{
open_duckdb_sqlite_session <- function() {
    con <- duckdb::dbConnect(suppressMessages(duckdb::duckdb()), dbdir = ":memory:")
    ok <- FALSE
    on.exit(if (!ok) duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)

    load_duckdb_sqlite(con)

    ok <- TRUE
    con
}
# }}}
# with_duckdb_sqlite_session {{{
with_duckdb_sqlite_session <- function(fun) {
    con <- open_duckdb_sqlite_session()
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    fun(con)
}
# }}}
# with_duckdb_sqlite_file {{{
with_duckdb_sqlite_file <- function(con, sql, fun) {
    attach_duckdb_sqlite(con, sql)
    on.exit(detach_duckdb_sqlite(con), add = TRUE)
    fun(con)
}
# }}}
# conn_sql {{{
conn_sql <- function(sql) {
    con <- open_duckdb_sqlite_session()
    ok <- FALSE
    on.exit(if (!ok) duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)

    attach_duckdb_sqlite(con, sql)

    ok <- TRUE
    con
}
# }}}
# install_sqlite_extension {{{
install_sqlite_extension <- function() {
    con <- duckdb::dbConnect(suppressMessages(duckdb::duckdb()), dbdir = ":memory:")
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)

    tryCatch(
        duckdb::sql_exec("INSTALL sqlite", conn = con),
        error = function(e) {
            abort(c(
                "Failed to install DuckDB SQLite extension. ",
                "Check your network, proxy, or offline extension configuration and try again. ",
                "Original DuckDB error: ", conditionMessage(e)
            ), "duckdb_sqlite_install", parent = e)
        }
    )

    invisible(TRUE)
}
# }}}
# load_duckdb_sqlite {{{
load_duckdb_sqlite <- function(con) {
    tryCatch(
        duckdb::sql_exec("LOAD sqlite", conn = con),
        error = function(e) {
            abort(c(
                "DuckDB SQLite extension is not installed or cannot be loaded. ",
                "Run 'install_duckdb_sqlite()' once and retry. ",
                "Original DuckDB error: ", conditionMessage(e)
            ), "duckdb_sqlite_extension", parent = e)
        }
    )

    invisible(TRUE)
}
# }}}
# attach_duckdb_sqlite {{{
attach_duckdb_sqlite <- function(con, sql) {
    path <- duckdb::dbQuoteLiteral(con, normalizePath(sql, mustWork = TRUE))
    attached <- FALSE

    tryCatch(
        {
            duckdb::sql_exec(paste0("ATTACH ", path, " AS eplus_sql (TYPE sqlite, READ_ONLY)"), conn = con)
            attached <- TRUE
            duckdb::sql_exec("USE eplus_sql", conn = con)
        },
        error = function(e) {
            if (attached) {
                tryCatch(duckdb::sql_exec("DETACH eplus_sql", conn = con), error = function(e2) NULL)
            }
            abort(c(
                "Failed to attach EnergyPlus SQLite output using DuckDB. ",
                "Original DuckDB error: ", conditionMessage(e)
            ), "duckdb_sqlite_attach", parent = e)
        }
    )

    invisible(TRUE)
}
# }}}
# detach_duckdb_sqlite {{{
detach_duckdb_sqlite <- function(con) {
    tryCatch(
        {
            duckdb::sql_exec("USE memory", conn = con)
            duckdb::sql_exec("DETACH eplus_sql", conn = con)
            invisible(TRUE)
        },
        error = function(e) invisible(FALSE)
    )
}
# }}}
# read_sql_table_con {{{
read_sql_table_con <- function(con, table) {
    query <- paste0("SELECT * FROM ", duckdb::dbQuoteIdentifier(con, table))
    res <- tryCatch(
        duckdb::sql_query(query, conn = con),
        error = function(e) {
            if (grepl("Table with name .* does not exist", conditionMessage(e))) {
                abort(paste0("no such table: ", table), "sql_table", parent = e)
            }
            stop(e)
        }
    )
    tidy_sql_name(setDT(res))[]
}
# }}}
# get_sql_query_con {{{
get_sql_query_con <- function(con, query) {
    res <- duckdb::sql_query(query, conn = con)
    if (is.data.frame(res)) setDT(res)
    res
}
# }}}
# list_sql_table_con {{{
list_sql_table_con <- function(con) {
    duckdb::dbListTables(con)
}
# }}}
# read_sql_table {{{
read_sql_table <- function(sql, table) {
    with_duckdb_sqlite_session(function(con) {
        with_duckdb_sqlite_file(con, sql, function(con) {
            read_sql_table_con(con, table)
        })
    })
}
# }}}
# get_sql_query {{{
get_sql_query <- function(sql, query) {
    with_duckdb_sqlite_session(function(con) {
        with_duckdb_sqlite_file(con, sql, function(con) {
            get_sql_query_con(con, query)
        })
    })
}
# }}}
# get_sql_tabular_data_query {{{
#' @importFrom checkmate assert_character
get_sql_tabular_data_query <- function(report_name = NULL, report_for = NULL,
                                        table_name = NULL, column_name = NULL,
                                        row_name = NULL) {
    # basic view {{{
    view <-
        "
        SELECT td.TabularDataIndex As tabular_data_index,
               reportn.Value As report_name,
               fs.Value As report_for,
               tn.Value As table_name,
               cn.Value As column_name,
               rn.Value As row_name,
               u.Value As units,
               td.Value As value

        FROM TabularData As td

        INNER JOIN Strings As reportn
        ON reportn.StringIndex = td.ReportNameIndex

        INNER JOIN Strings As fs
        ON fs.StringIndex = td.ReportForStringIndex

        INNER JOIN Strings As tn
        ON tn.StringIndex = td.TableNameIndex

        INNER JOIN Strings As rn
        ON rn.StringIndex = td.RowNameIndex

        INNER JOIN Strings As cn
        ON cn.StringIndex = td.ColumnNameIndex

        INNER JOIN Strings As u
        ON u.StringIndex = td.UnitsIndex
        "
    # }}}

    assert_character(report_name, any.missing = FALSE, null.ok = TRUE)
    assert_character(report_for, any.missing = FALSE, null.ok = TRUE)
    assert_character(table_name, any.missing = FALSE, null.ok = TRUE)
    assert_character(column_name, any.missing = FALSE, null.ok = TRUE)
    assert_character(row_name, any.missing = FALSE, null.ok = TRUE)
    q <- NULL %and%
        .sql_make(report_name) %and%
        .sql_make(report_for) %and%
        .sql_make(table_name) %and%
        .sql_make(column_name) %and%
        .sql_make(row_name)

    if (is.null(q)) return(view)

    paste0("SELECT * FROM (", view, ") WHERE ", q)
}
# }}}
# list_sql_table {{{
list_sql_table <- function(sql) {
    with_duckdb_sqlite_session(function(con) {
        with_duckdb_sqlite_file(con, sql, list_sql_table_con)
    })
}
# }}}
# get_sql_report_data_dict {{{
get_sql_report_data_dict <- function(sql) {
    read_sql_table(sql, "ReportDataDictionary")
}
# }}}
# sql_batch_list_table {{{
sql_batch_list_table <- function(sqls) {
    res <- stats::setNames(vector("list", length(sqls)), names(sqls))
    if (!length(sqls)) return(res)

    with_duckdb_sqlite_session(function(con) {
        for (i in seq_along(sqls)) {
            res[[i]] <- with_duckdb_sqlite_file(con, sqls[[i]], list_sql_table_con)
        }
        res
    })
}
# }}}
# sql_batch_read_table {{{
sql_batch_read_table <- function(sqls, table) {
    res <- stats::setNames(vector("list", length(sqls)), names(sqls))
    if (!length(sqls)) return(res)

    with_duckdb_sqlite_session(function(con) {
        for (i in seq_along(sqls)) {
            res[[i]] <- with_duckdb_sqlite_file(con, sqls[[i]], function(con) {
                read_sql_table_con(con, table)
            })
        }
        res
    })
}
# }}}
# sql_batch_report_data_dict {{{
sql_batch_report_data_dict <- function(sqls) {
    sql_batch_read_table(sqls, "ReportDataDictionary")
}
# }}}
# sql_batch_report_data {{{
sql_batch_report_data <- function(sqls, index = NULL, case = NULL, key_value = NULL,
                                   name = NULL, year = NULL, tz = "UTC", all = FALSE, wide = FALSE,
                                   period = NULL, month = NULL, day = NULL, hour = NULL, minute = NULL,
                                   interval = NULL, simulation_days = NULL, day_type = NULL,
                                   environment_name = NULL) {
    if (!is.null(case)) {
        assert_same_len(sqls, case)
        case <- as.character(case)
    }
    if (!is.null(index)) {
        index <- assert_integerish(index, any.missing = FALSE, coerce = TRUE)
        assert_same_len(sqls, index)
    }

    filters <- prepare_report_data_filters(
        key_value = key_value, name = name, year = year, tz = tz,
        period = period, month = month, day = day, hour = hour, minute = minute,
        interval = interval, simulation_days = simulation_days,
        day_type = day_type, environment_name = environment_name
    )

    n_sql <- length(sqls)
    if (!n_sql) return(data.table())

    time_cache <- new_sql_time_cache()

    res_list <- with_duckdb_sqlite_session(function(con) {
        out <- vector("list", n_sql)
        for (i in seq_len(n_sql)) {
            out[[i]] <- with_duckdb_sqlite_file(con, sqls[[i]], function(con) {
                read_report_data_con(
                    con,
                    filters = filters,
                    all = all,
                    wide = wide,
                    time_cache = time_cache
                )
            })
        }
        out
    })

    if (n_sql == 1L) {
        res <- res_list[[1L]]
        if (!is.null(case)) {
            set(res, NULL, "case", case[[1L]])
            setcolorder(res, "case")
        }
        if (!is.null(index)) {
            set(res, NULL, "index", index[[1L]])
            setcolorder(res, "index")
        }
        return(res[])
    }

    res <- rbindlist(res_list, idcol = ".eplusr_case_id", fill = TRUE)
    cid <- res$.eplusr_case_id
    if (!is.null(case)) set(res, NULL, "case", case[cid])
    if (!is.null(index)) set(res, NULL, "index", index[cid])
    set(res, NULL, ".eplusr_case_id", NULL)

    lead_cols <- c("index"[!is.null(index)], "case"[!is.null(case)])
    if (length(lead_cols)) setcolorder(res, lead_cols)

    res[]
}
# }}}
# sql_batch_tabular_data {{{
sql_batch_tabular_data <- function(sqls, index = NULL, case = NULL,
                                    report_name = NULL, report_for = NULL,
                                    table_name = NULL, column_name = NULL,
                                    row_name = NULL, wide = FALSE,
                                    string_value = !wide) {
    assert_flag(wide)
    assert_flag(string_value)

    if (!is.null(case)) {
        assert_same_len(sqls, case)
        case <- as.character(case)
    }
    if (!is.null(index)) {
        index <- assert_integerish(index, any.missing = FALSE, coerce = TRUE)
        assert_same_len(sqls, index)
    }

    q <- get_sql_tabular_data_query(report_name, report_for, table_name, column_name, row_name)

    n_sql <- length(sqls)
    if (!n_sql) return(if (wide) list() else data.table())

    res_list <- with_duckdb_sqlite_session(function(con) {
        out <- vector("list", n_sql)
        for (i in seq_len(n_sql)) {
            out[[i]] <- with_duckdb_sqlite_file(con, sqls[[i]], function(con) {
                get_sql_query_con(con, q)
            })
        }
        out
    })

    dt <- rbindlist(res_list, idcol = ".eplusr_case_id", fill = TRUE)
    if (has_names(dt, "tabular_data_index")) set(dt, NULL, "tabular_data_index", NULL)

    cid <- dt$.eplusr_case_id
    if (!is.null(case)) set(dt, NULL, "case", case[cid])
    if (!is.null(index)) set(dt, NULL, "index", index[cid])

    lead_cols <- c("index"[!is.null(index)], "case"[!is.null(case)])
    if (!wide) {
        set(dt, NULL, ".eplusr_case_id", NULL)
        if (length(lead_cols)) setcolorder(dt, lead_cols)
        return(dt[])
    }

    if (length(lead_cols)) setcolorder(dt, c(".eplusr_case_id", lead_cols))
    format_tabular_data_wide(dt, string_value = string_value)
}
# }}}
# get_sql_report_data {{{
#' @importFrom checkmate assert_scalar
get_sql_report_data <- function(sql, key_value = NULL, name = NULL, year = NULL,
                                 tz = "UTC", case = "auto", all = FALSE, wide = FALSE,
                                 period = NULL, month = NULL, day = NULL, hour = NULL, minute = NULL,
                                 interval = NULL, simulation_days = NULL, day_type = NULL,
                                 environment_name = NULL, index = NULL) {
    if (!is.null(case)) {
        assert_scalar(case)
        case <- as.character(case)
    }
    if (!is.null(index)) {
        index <- assert_int(index, coerce = TRUE)
    }

    filters <- prepare_report_data_filters(
        key_value = key_value, name = name, year = year, tz = tz,
        period = period, month = month, day = day, hour = hour, minute = minute,
        interval = interval, simulation_days = simulation_days,
        day_type = day_type, environment_name = environment_name
    )

    res <- with_duckdb_sqlite_session(function(con) {
        with_duckdb_sqlite_file(con, sql, function(con) {
            read_report_data_con(con, filters = filters, all = all, wide = wide)
        })
    })

    if (!is.null(case)) {
        set(res, NULL, "case", case)
        setcolorder(res, "case")
    }
    if (!is.null(index)) {
        set(res, NULL, "index", index)
        setcolorder(res, "index")
    }

    res
}
# }}}
# get_sql_tabular_data {{{
#' @importFrom checkmate assert_scalar
get_sql_tabular_data <- function(sql, report_name = NULL, report_for = NULL,
                                  table_name = NULL, column_name = NULL, row_name = NULL,
                                  case = "auto", wide = FALSE, string_value = !wide, index = NULL) {
    assert_flag(wide)
    assert_flag(string_value)

    if (!is.null(case)) {
        assert_scalar(case)
        case <- as.character(case)
    }
    if (!is.null(index)) {
        index <- assert_int(index, coerce = TRUE)
    }

    q <- get_sql_tabular_data_query(report_name, report_for, table_name, column_name, row_name)
    dt <- with_duckdb_sqlite_session(function(con) {
        with_duckdb_sqlite_file(con, sql, function(con) {
            get_sql_query_con(con, q)
        })
    })
    if (has_names(dt, "tabular_data_index")) set(dt, NULL, "tabular_data_index", NULL)

    if (!is.null(case)) {
        set(dt, NULL, "case", case)
        setcolorder(dt, "case")
    }
    if (!is.null(index)) {
        set(dt, NULL, "index", index)
        setcolorder(dt, "index")
    }

    if (!wide) return(dt[])

    format_tabular_data_wide(dt, string_value = string_value)
}
# }}}
# format_tabular_data_wide {{{
format_tabular_data_wide <- function(dt, string_value = FALSE) {
    if (!nrow(dt)) return(list())

    if (!string_value) {
        is_num <- rep.int(TRUE, nrow(dt))
        i <- dt$units %iin% c("", " ")
        if (length(i)) is_num[i] <- FALSE
        # https://stackoverflow.com/questions/638565/parsing-scientific-notation-sensibly
        i_nonnum <- collapse::whichv(is_num, FALSE)
        if (length(i_nonnum)) {
            m <- stri_detect_regex(
                dt$value[i_nonnum],
                "^\\s*-?\\d+(?:\\.\\d*)?(?:[eE][+\\-]?\\d+)?$"
            )
            m[is.na(m)] <- FALSE
            g <- collapse::GRP(
                list(
                    dt$report_name[i_nonnum],
                    dt$report_for[i_nonnum],
                    dt$table_name[i_nonnum],
                    dt$column_name[i_nonnum]
                ),
                sort = FALSE, return.groups = FALSE
            )
            is_num[i_nonnum] <- as.logical(
                collapse::fmax(as.integer(m), g = g, na.rm = FALSE, TRA = "replace_fill")
            )
        }
        set(dt, NULL, "is_num", is_num)
    }

    grp_prefix <- if (has_names(dt, ".eplusr_case_id")) {
        ".eplusr_case_id"
    } else {
        c("index"[has_names(dt, "index")], "case"[has_names(dt, "case")])
    }

    # add row index
    row_by <- c(grp_prefix, "report_name", "report_for", "table_name", "column_name")
    set(dt, NULL, "row_index", data.table::rowidv(dt, cols = row_by))

    # remove empty rows
    rn <- dt$row_name
    val <- dt$value
    keep <- !((rn == "" & val == "") | (rn == "-" & val == "-"))
    keep[is.na(keep)] <- TRUE
    if (!all(keep)) {
        dt <- collapse::ss(dt, collapse::whichv(keep, TRUE))
    }

    if (!nrow(dt)) return(list())

    # fill downwards row names
    rn <- dt$row_name
    non_empty <- !is.na(rn) & nzchar(rn)
    if (!all(non_empty)) {
        run_id <- cumsum(non_empty)
        fill_cols <- c(
            lapply(grp_prefix, function(col) .subset2(dt, col)),
            list(dt$report_name, dt$report_for, dt$table_name, dt$column_name, run_id)
        )
        g <- collapse::GRP(fill_cols, sort = FALSE, return.groups = FALSE)
        set(dt, NULL, "row_name", collapse::ffirst(rn, g = g, na.rm = FALSE, TRA = "replace_fill"))
    }

    # combine column names and units
    i <- collapse::whichv(dt$units, "", invert = TRUE)
    if (length(i)) set(dt, i, "column_name", paste0(dt$column_name[i], " [", dt$units[i], "]"))

    l <- split(dt, by = c("report_name", "report_for", "table_name"))
    lapply(l, wide_tabular_data, string_value = string_value)
}
# }}}
# subset_sql_time {{{
subset_sql_time <- function(time, year = NULL, tz = "UTC", period = NULL,
                             month = NULL, day = NULL, hour = NULL, minute = NULL,
                             interval = NULL, simulation_days = NULL, day_type = NULL,
                             environment_name = NULL, datetime = TRUE,
                             dt_cache = NULL, period_dt = NULL, day_type_vals = NULL) {
    setnames(time, toupper(names(time)))

    subset_time <- FALSE

    # store day of week for the first simulation day
    if (datetime && is.null(year)) {
        # get wday of first normal simulation day per environment
        # here should exclude special days including SummerDesignDay,
        # WinterDesignDay, Holiday, CustomDay1 and CustomDay2
        # see #450
        #
        # note that it is possible that there is only one day in a run period
        # and that day is Holiday/CustomDay1/CustomDay2
        # there is no way to get the day of the week of start day directly from
        # the SQL
        # in this case, still return the first day and the nearest year will be
        # used
        w <- time[!is.na(DAY_TYPE) &
            !DAY_TYPE %chin% c("WinterDesignDay", "SummerDesignDay"),
            {
                if (all(unique(DAY_TYPE) %chin% c("Holiday", "CustomDay1", "CustomDay2"))) {
                    .SD[1L]
                } else {
                    .SD[which(!DAY_TYPE %chin% c("Holiday", "CustomDay1", "CustomDay2"))[1L]]
                }
            },
            .SDcols = c("MONTH", "DAY", "DAY_TYPE", "SIMULATION_DAYS"),
            by = "ENVIRONMENT_PERIOD_INDEX"
        ]
    }
    if (!is.null(month)) {
        subset_time <- TRUE
        assert_integerish(month, lower = 1L, upper = 12L, any.missing = FALSE)
        time <- time[time$MONTH %iin% month]
    }
    if (!is.null(day)) {
        subset_time <- TRUE
        assert_integerish(day, lower = 1L, upper = 31L, any.missing = FALSE)
        time <- time[time$DAY %iin% day]
    }
    if (!is.null(hour)) {
        subset_time <- TRUE
        assert_integerish(hour, lower = 0L, upper = 24L, any.missing = FALSE)
        time <- time[time$HOUR %iin% hour]
    }
    if (!is.null(minute)) {
        subset_time <- TRUE
        assert_integerish(minute, lower = 0L, upper = 60L, any.missing = FALSE)
        time <- time[time$MINUTE %iin% minute]
    }
    if (!is.null(interval)) {
        subset_time <- TRUE
        assert_integerish(interval, lower = 1L, upper = 527040, any.missing = FALSE)
        time <- time[time$INTERVAL %iin% interval]
    }
    if (!is.null(simulation_days)) {
        subset_time <- TRUE
        assert_integerish(simulation_days, lower = 1L, upper = 366, any.missing = FALSE)
        time <- time[time$SIMULATION_DAYS %iin% simulation_days]
    }
    if (!is.null(period_dt) || !is.null(period)) {
        subset_time <- TRUE
        if (is.null(period_dt)) {
            if (!any(c("Date", "POSIXt") %in% class(period)))
                abort("'period' should be a Date or DateTime vector.")
            p <- unique(period)
            if (inherits(period, "Date")) {
                period_dt <- data.table(
                    MONTH = lubridate::month(p),
                    DAY = lubridate::mday(p)
                )
            } else {
                period_dt <- data.table(
                    MONTH = lubridate::month(p),
                    DAY = lubridate::mday(p),
                    HOUR = lubridate::hour(p),
                    MINUTE = lubridate::minute(p)
                )
            }
        }
        time <- time[period_dt, on = names(period_dt), nomatch = NULL]
    }
    if (!is.null(day_type_vals) || !is.null(day_type)) {
        subset_time <- TRUE
        if (is.null(day_type_vals)) day_type_vals <- match_daytype(day_type)
        time <- time[time$DAY_TYPE %iin% day_type_vals]
    }

    setnames(time, tolower(names(time)))

    if (datetime) time <- create_sql_datetime(time, w, year, tz, dt_cache = dt_cache)

    setorderv(time, "time_index")
    setattr(time, "filtered", subset_time)

    time
}
# }}}
# subset_sql_report_data_dict {{{
subset_sql_report_data_dict <- function(dict, key_value = NULL, name = NULL,
                                         kv_df = NULL, key_value_lower = NULL, name_lower = NULL) {
    # ignore case
    set(dict, NULL, c("key_value_lower", "name_lower"),
        list(stri_trans_tolower(dict$key_value), stri_trans_tolower(dict$name))
    )

    subset_rpvar <- FALSE
    if (!is.null(kv_df)) {
        subset_rpvar <- TRUE
        dict <- dict[kv_df, on = c("key_value_lower", "name_lower"), nomatch = NULL]
    } else if (!is.null(key_value_lower)) {
        subset_rpvar <- TRUE
        KEY_VALUE <- key_value_lower
        dict <- dict[dict$key_value_lower %iin% KEY_VALUE]
    } else if (!is.null(key_value)) {
        subset_rpvar <- TRUE

        if (!is.data.frame(key_value)) {
            assert_character(key_value, any.missing = FALSE)
            KEY_VALUE <- unique(stri_trans_tolower(key_value))
            dict <- dict[dict$key_value_lower %iin% KEY_VALUE]
        } else {
            if (!is.null(name)) {
                warn("'name' will be ignored when 'key_value' is a data.frame.")
                name <- NULL
            }
            assert_names(names(key_value), must.include = c("key_value", "name"))

            kv <- unique(data.table(
                key_value_lower = stri_trans_tolower(key_value[["key_value"]]),
                name_lower = stri_trans_tolower(key_value[["name"]])
            ))
            dict <- dict[kv, on = c("key_value_lower", "name_lower"), nomatch = NULL]
        }
    }

    if (!is.null(name_lower)) {
        subset_rpvar <- TRUE
        NAME <- name_lower
        dict <- dict[dict$name_lower %iin% NAME]
    } else if (!is.null(name)) {
        subset_rpvar <- TRUE
        assert_character(name, any.missing = FALSE)
        NAME <- unique(stri_trans_tolower(name))
        dict <- dict[dict$name_lower %iin% NAME]
    }

    set(dict, NULL, c("key_value_lower", "name_lower"), NULL)
    setorderv(dict, "report_data_dictionary_index")
    setattr(dict, "filtered", subset_rpvar)

    dict
}
# }}}
# subset_sql_environment_periods {{{
subset_sql_environment_periods <- function(env, environment_name = NULL, environment_name_upper = NULL) {
    if (is.null(environment_name_upper)) {
        if (is.null(environment_name)) return(setattr(env, "filtered", FALSE))
        assert_character(environment_name, any.missing = FALSE)
        environment_name_upper <- unique(stri_trans_toupper(environment_name))
    }

    setattr(env[J(environment_name_upper), on = "environment_name", nomatch = NULL],
        "filtered", TRUE
    )
}
# }}}
# create_sql_datetime {{{
create_sql_datetime <- function(time, first_day = NULL, year = NULL, tz = "UTC", dt_cache = NULL) {
    # get input year
    if (!is.null(year)) {
        year <- assert_count(year, positive = TRUE, coerce = TRUE)
        set(time, NULL, "year", year)
    } else {
        # use the nearest year as EnergyPlus
        # see EnergyPlus/WeatherManager/findYearForWeekday
        nearest_year <- 2017L

        if ("year" %in% names(time)) {
            i <- collapse::whichv(time$year, 0L)
            if (length(i)) set(time, i, "year", NA_integer_)
        }

        setnames(first_day, tolower(names(first_day)))

        # in case there is no valid day type
        if (!nrow(first_day)) {
            # directly assign current year
            set(time, NULL, "year", nearest_year)
        } else {
            set(first_day, NULL, "date", lubridate::make_date(nearest_year, first_day$month, first_day$day))
            set(first_day, NULL, "dt", get_epw_wday(first_day$day_type))

            # check leap year
            leap <- any(time$day[collapse::whichv(time$month, 2L)] == 29L, na.rm = TRUE)

            if (any(!is.na(first_day$dt))) {
                for (i in which(!is.na(first_day$dt))) {
                    set(first_day, i, "year", find_nearst_wday_year(first_day$date[i], first_day$dt[i], nearest_year, leap))
                }
            }

            # make sure all environments have a year value
            first_day[is.na(dt), year := lubridate::year(Sys.Date())]

            time[first_day, on = "environment_period_index", year := i.year]
        }

        # for SummerDesignDay and WinterDesignDay, directly use current year
        i <- time$day_type %iin% c("WinterDesignDay", "SummerDesignDay")
        if (length(i)) set(time, i, "year", nearest_year)
    }

    yr <- as.integer(time$year)
    mo <- time$month
    dy <- time$day
    hr <- time$hour
    mi <- time$minute

    dt_vec <- NULL
    cache_key <- NULL
    if (!is.null(dt_cache)) {
        n <- length(yr)
        cache_key <- if (n > 0L) {
            mid <- (n + 1L) %/% 2L
            paste(
                n, tz,
                yr[[1L]], yr[[mid]], yr[[n]],
                mo[[1L]], mo[[mid]], mo[[n]],
                dy[[1L]], dy[[mid]], dy[[n]],
                hr[[1L]], hr[[mid]], hr[[n]],
                mi[[1L]], mi[[mid]], mi[[n]],
                sep = "|"
            )
        } else {
            paste("0", tz, sep = "|")
        }
        entries <- dt_cache[[cache_key]]
        if (!is.null(entries)) {
            for (entry in entries) {
                if (identical(entry$yr, yr) &&
                    identical(entry$mo, mo) &&
                    identical(entry$dy, dy) &&
                    identical(entry$hr, hr) &&
                    identical(entry$mi, mi)) {
                    dt_vec <- entry$datetime
                    break
                }
            }
        }
    }

    has_invalid_dt <- FALSE
    if (is.null(dt_vec)) {
        # see https://github.com/tidyverse/lubridate/issues/1098
        dt_vec <- stringi::stri_datetime_create(yr, mo, dy, hr, mi, tz = tz, lenient = TRUE)
        set(time, NULL, "datetime", dt_vec)

        # warning if any invalid datetime found
        # month, day, hour, minute, day_type may be NA if reporting frequency is
        # Monthly or RunPeriod
        norm_time <- na.omit(time, cols = c("month", "day", "hour", "minute", "day_type"))
        if (anyNA(norm_time$datetime)) {
            has_invalid_dt <- TRUE
            mes <- norm_time[is.na(datetime), paste0(
                "Original: ", month, "-", day, " ", hour, ":", minute, " --> New year: ", year
            )]
            warn(paste0("Invalid date introduced with input start year:\n",
                    paste0(mes, collapse = "\n")
                ),
                "invalid_epw_date_introduced"
            )
        }

        if (!is.null(dt_cache) && !has_invalid_dt) {
            entry <- list(yr = yr, mo = mo, dy = dy, hr = hr, mi = mi, datetime = dt_vec)
            dt_cache[[cache_key]] <- c(dt_cache[[cache_key]], list(entry))
        }
    } else {
        set(time, NULL, "datetime", dt_vec)
    }

    set(time, NULL, "year", NULL)
    setattr(time, "has_invalid_dt", has_invalid_dt)

    time
}
# }}}
# complete_sql_time {{{
complete_sql_time <- function(time) {
    if (!nrow(time)) return(time)

    # for annual
    cols <- c("datetime", "month", "day", "hour", "minute", "dst", "simulation_days", "day_type")
    cols <- cols[has_names(time, cols)]

    update_cols <- function(dt, type, cols) {
        if (!any(i <- dt$interval_type == type)) return(dt)

        env <- call("%in%", as.name("environment_period_index"), unique(dt$environment_period_index[i]))
        ind <- call("!", call("is.na", as.name(cols[1L])))
        int <- call("=", as.name("interval_type"), min(dt$interval_type))
        expr <- call("&", call("&", env, ind), int)

        by <- "environment_period_index"
        if (type == RPFREQ["Monthly"]) by <- c(by, "month")
        last_day <- dt[eval(expr), .SD[.N], .SDcols = cols, by = by]
        set(last_day, NULL, "interval_type", type)

        expr <- as.call(c(list(as.name(":=")), stats::setNames(lapply(paste0("i.", cols), as.name), cols)))

        dt[last_day, on = c(by, "interval_type"), eval(expr)]

        dt
    }

    update_cols(time, RPFREQ["Monthly"], c("dst", "day_type"))
    update_cols(time, RPFREQ["RunPeriod"], cols)
    update_cols(time, RPFREQ["Annual"], cols)

    time
}
# }}}
# wide_tabular_data {{{
wide_tabular_data <- function(dt, string_value = TRUE) {
    # retain original column order
    cols <- unique(dt$column_name)

    # get numeric columns
    cols_num <- if (!string_value) unique(dt$column_name[dt$is_num]) else character()

    # format table
    fml <- "report_name + report_for + table_name + row_index + row_name ~ column_name"
    if (has_names(dt, "case")) {
        fml <- paste("case", fml, sep = " + ")
    }
    if (has_names(dt, "index")) {
        fml <- paste("index", fml, sep = " + ")
    }
    has_cid <- has_names(dt, ".eplusr_case_id")
    if (has_cid) {
        fml <- paste(".eplusr_case_id", fml, sep = " + ")
    }
    dt <- data.table::dcast.data.table(dt, stats::as.formula(fml), value.var = "value")

    # clean
    set(dt, NULL, "row_index", NULL)
    if (has_cid) set(dt, NULL, ".eplusr_case_id", NULL)

    # column order
    setcolorder(dt, c(setdiff(names(dt), cols), cols))

    # coerce type
    if (!string_value && length(cols_num)) {
        as_numeric <- function(x) suppressWarnings(as.numeric(x))
        dt[, c(cols_num) := lapply(.SD, as_numeric), .SDcols = cols_num]
    }

    dt[]
}
# }}}
# tidy_sql_name {{{
tidy_sql_name <- function(x) {
    setnames(x, stri_sub(gsub("([A-Z])", "_\\L\\1", names(x), perl = TRUE), 2L))
}
# }}}
# new_sql_time_cache {{{
new_sql_time_cache <- function() {
    cache <- new.env(parent = emptyenv())
    cache$grid <- new.env(parent = emptyenv())
    cache$dt <- new.env(parent = emptyenv())
    cache
}
# }}}
# sql_dt_cols_identical {{{
sql_dt_cols_identical <- function(cols_list, dt) {
    if (length(cols_list) != ncol(dt)) return(FALSE)
    if (!identical(names(cols_list), names(dt))) return(FALSE)
    for (j in seq_along(cols_list)) {
        if (!identical(cols_list[[j]], .subset2(dt, j))) return(FALSE)
    }
    TRUE
}
# }}}
# sql_time_grid_key {{{
sql_time_grid_key <- function(time, env) {
    nt <- nrow(time)
    ne <- nrow(env)
    if (nt > 0L) {
        mid <- (nt + 1L) %/% 2L
        t_sig <- paste(
            nt,
            time$time_index[[1L]], time$time_index[[mid]], time$time_index[[nt]],
            time$environment_period_index[[1L]], time$environment_period_index[[nt]],
            time$month[[1L]], time$month[[nt]],
            time$day[[1L]], time$day[[nt]],
            time$hour[[1L]], time$hour[[nt]],
            time$minute[[1L]], time$minute[[nt]],
            time$interval_type[[1L]], time$interval_type[[nt]],
            sep = "|"
        )
    } else {
        t_sig <- "0"
    }
    if (ne > 0L) {
        e_sig <- paste(ne, env$environment_period_index[[1L]], env$environment_name[[1L]], env$environment_name[[ne]], sep = "|")
    } else {
        e_sig <- "0"
    }
    paste(t_sig, e_sig, sep = "::")
}
# }}}
# prepare_report_data_filters {{{
prepare_report_data_filters <- function(key_value = NULL, name = NULL,
                                         year = NULL, tz = "UTC", period = NULL,
                                         month = NULL, day = NULL, hour = NULL, minute = NULL,
                                         interval = NULL, simulation_days = NULL, day_type = NULL,
                                         environment_name = NULL) {
    kv_df <- NULL
    key_value_lower <- NULL
    name_lower <- NULL

    if (!is.null(key_value)) {
        if (!is.data.frame(key_value)) {
            assert_character(key_value, any.missing = FALSE)
            key_value_lower <- unique(stri_trans_tolower(key_value))
        } else {
            if (!is.null(name)) {
                warn("'name' will be ignored when 'key_value' is a data.frame.")
                name <- NULL
            }
            assert_names(names(key_value), must.include = c("key_value", "name"))
            kv_df <- unique(data.table(
                key_value_lower = stri_trans_tolower(key_value[["key_value"]]),
                name_lower = stri_trans_tolower(key_value[["name"]])
            ))
        }
    }

    if (!is.null(name)) {
        assert_character(name, any.missing = FALSE)
        name_lower <- unique(stri_trans_tolower(name))
    }

    environment_name_upper <- NULL
    if (!is.null(environment_name)) {
        assert_character(environment_name, any.missing = FALSE)
        environment_name_upper <- unique(stri_trans_toupper(environment_name))
    }

    if (!is.null(year)) {
        year <- assert_count(year, positive = TRUE, coerce = TRUE)
    }
    if (!is.null(month)) assert_integerish(month, lower = 1L, upper = 12L, any.missing = FALSE)
    if (!is.null(day)) assert_integerish(day, lower = 1L, upper = 31L, any.missing = FALSE)
    if (!is.null(hour)) assert_integerish(hour, lower = 0L, upper = 24L, any.missing = FALSE)
    if (!is.null(minute)) assert_integerish(minute, lower = 0L, upper = 60L, any.missing = FALSE)
    if (!is.null(interval)) assert_integerish(interval, lower = 1L, upper = 527040, any.missing = FALSE)
    if (!is.null(simulation_days)) assert_integerish(simulation_days, lower = 1L, upper = 366, any.missing = FALSE)

    period_dt <- NULL
    if (!is.null(period)) {
        if (!any(c("Date", "POSIXt") %in% class(period))) {
            abort("'period' should be a Date or DateTime vector.")
        }
        p <- unique(period)
        if (inherits(period, "Date")) {
            period_dt <- data.table(
                MONTH = lubridate::month(p),
                DAY = lubridate::mday(p)
            )
        } else {
            period_dt <- data.table(
                MONTH = lubridate::month(p),
                DAY = lubridate::mday(p),
                HOUR = lubridate::hour(p),
                MINUTE = lubridate::minute(p)
            )
        }
    }

    day_type_vals <- NULL
    if (!is.null(day_type)) {
        day_type_vals <- match_daytype(day_type)
    }

    list(
        kv_df = kv_df,
        key_value_lower = key_value_lower,
        name_lower = name_lower,
        environment_name_upper = environment_name_upper,
        year = year,
        tz = tz,
        period_dt = period_dt,
        month = month,
        day = day,
        hour = hour,
        minute = minute,
        interval = interval,
        simulation_days = simulation_days,
        day_type_vals = day_type_vals
    )
}
# }}}
# is_contiguous_int {{{
is_contiguous_int <- function(x) {
    n <- length(x)
    if (n <= 1L) return(TRUE)
    if (is.na(x[[1L]]) || is.na(x[[n]])) return(FALSE)
    (as.double(x[[n]]) - as.double(x[[1L]])) == (as.double(n) - 1.0)
}
# }}}
# query_report_data_con {{{
query_report_data_con <- function(con, time_idx = NULL, dict_idx = NULL) {
    empty_res <- function() {
        data.table(
            time_index = integer(),
            report_data_dictionary_index = integer(),
            value = numeric()
        )
    }
    if ((!is.null(time_idx) && !length(time_idx)) ||
        (!is.null(dict_idx) && !length(dict_idx))) {
        return(empty_res())
    }

    if (is.null(time_idx) && is.null(dict_idx)) {
        return(tidy_sql_name(get_sql_query_con(
            con,
            "SELECT TimeIndex, ReportDataDictionaryIndex, Value FROM ReportData"
        )))
    }

    joins <- character()
    wheres <- character()
    registered <- character()
    on.exit(
        for (nm in registered) {
            tryCatch(duckdb::duckdb_unregister(con, nm), error = function(e) NULL)
        },
        add = TRUE
    )

    add_filter <- function(col, vals, reg_name, alias) {
        vals <- collapse::funique(as.integer(vals), sort = TRUE)
        if (anyNA(vals)) vals <- vals[!is.na(vals)]
        n <- length(vals)
        if (!n) return(FALSE)
        if (n == 1L) {
            wheres <<- c(wheres, sprintf("rd.%s = %d", col, vals[[1L]]))
        } else if (is_contiguous_int(vals)) {
            wheres <<- c(wheres, sprintf("rd.%s BETWEEN %d AND %d", col, vals[[1L]], vals[[n]]))
        } else {
            df <- structure(
                list(vals),
                names = col,
                class = "data.frame",
                row.names = c(NA_integer_, -n)
            )
            duckdb::duckdb_register(con, reg_name, df, overwrite = TRUE)
            registered <<- c(registered, reg_name)
            joins <<- c(joins, sprintf("SEMI JOIN temp.main.%s AS %s ON rd.%s = %s.%s", reg_name, alias, col, alias, col))
            wheres <<- c(wheres, sprintf("rd.%s BETWEEN %d AND %d", col, vals[[1L]], vals[[n]]))
        }
        TRUE
    }

    if (!is.null(time_idx) && !add_filter("TimeIndex", time_idx, "__eplusr_time_idx", "tf")) {
        return(empty_res())
    }
    if (!is.null(dict_idx) && !add_filter("ReportDataDictionaryIndex", dict_idx, "__eplusr_dict_idx", "df")) {
        return(empty_res())
    }

    sql_q <- paste(
        "SELECT rd.TimeIndex, rd.ReportDataDictionaryIndex, rd.Value FROM ReportData AS rd",
        if (length(joins)) paste(joins, collapse = " "),
        if (length(wheres)) paste("WHERE", paste(wheres, collapse = " AND "))
    )

    tidy_sql_name(get_sql_query_con(con, sql_q))
}
# }}}
# read_report_data_con {{{
read_report_data_con <- function(con, env = NULL, dict = NULL, time = NULL,
                                  filters = NULL,
                                  # dict
                                  key_value = NULL, name = NULL,
                                  # time
                                  year = NULL, tz = "UTC", period = NULL,
                                  month = NULL, day = NULL, hour = NULL, minute = NULL,
                                  interval = NULL, simulation_days = NULL, day_type = NULL,
                                  # run period
                                  environment_name = NULL,
                                  all = FALSE, wide = FALSE,
                                  time_cache = NULL) {
    if (is.null(filters)) {
        filters <- prepare_report_data_filters(
            key_value = key_value, name = name, year = year, tz = tz,
            period = period, month = month, day = day, hour = hour, minute = minute,
            interval = interval, simulation_days = simulation_days,
            day_type = day_type, environment_name = environment_name
        )
    }

    if (is.null(dict)) dict <- read_sql_table_con(con, "ReportDataDictionary")
    if (is.null(env)) env <- read_sql_table_con(con, "EnvironmentPeriods")
    if (is.null(time)) time <- read_sql_table_con(con, "Time")

    dict <- subset_sql_report_data_dict(
        dict,
        kv_df = filters$kv_df,
        key_value_lower = filters$key_value_lower,
        name_lower = filters$name_lower
    )

    grid_hit <- NULL
    grid_key <- NULL
    raw_time_cols <- NULL
    raw_env_cols <- NULL

    if (!is.null(time_cache)) {
        grid_key <- sql_time_grid_key(time, env)
        entries <- time_cache$grid[[grid_key]]
        if (!is.null(entries)) {
            for (entry in entries) {
                if (sql_dt_cols_identical(entry$raw_time_cols, time) &&
                    sql_dt_cols_identical(entry$raw_env_cols, env)) {
                    grid_hit <- entry
                    break
                }
            }
        }
        if (is.null(grid_hit)) {
            raw_time_cols <- unclass(copy(time))
            raw_env_cols <- unclass(copy(env))
        }
    }

    if (!is.null(grid_hit)) {
        time <- if (wide) copy(grid_hit$time) else grid_hit$time
        subset_time <- grid_hit$subset_time
    } else {
        # See https://github.com/NREL/EnergyPlus/issues/8268
        # If `Do HVAC Sizing Simulation for Sizing Periods` is set to `Yes` in
        # `SimulationControl`, extra run periods will be added for winter design day
        # and summer design day. The problem is that the Time table has correctly
        # reflected this by adding new time for those added run periods, but
        # EnvironmentPeriods table did not have entries for those periods.
        ind_time_env <- unique(time$environment_period_index)
        # NOTE: This has been fixed in EnergyPlus v9.5 and above
        # nocov start
        if (length(extra_env <- setdiff(ind_time_env, env$environment_period_index))) {
            # append rows for environment period table
            time_env <- time[J(ind_time_env), on = "environment_period_index", mult = "first",
                .SD, .SDcols = c("day_type", "environment_period_index")]
            setorderv(time_env, c("environment_period_index", "day_type"))
            env <- env[time_env, on = "environment_period_index"]
            setnafill(env, "locf", cols = "simulation_index")
            env[J(c("SummerDesignDay", "WinterDesignDay")), on = "day_type", by = "day_type",
                environment_name := {
                    # construct environment name
                    n_pass <- .N - 1L
                    # It is possible that 'Run Simulation for Sizing Periods' is set to
                    # 'No' but 'Do HVAC Sizing Simulation for Sizing Periods' is set to
                    # 'Yes'. In this case, no DDY name is in the 'EnvironmentPeriods'
                    # table.
                    if (!n_pass) {
                        environment_name <- paste(.BY$day_type, "HVAC Sizing Pass 1")
                    } else {
                        suffix <- paste("HVAC Sizing Pass", seq_len(n_pass))
                        environment_name[is.na(environment_name)] <- paste(environment_name[1L], suffix)
                    }
                    environment_name
                }
            ]
        }
        # nocov end

        env <- subset_sql_environment_periods(env, environment_name_upper = filters$environment_name_upper)
        time <- time[env, on = "environment_period_index", nomatch = NULL]
        time <- complete_sql_time(time)
        time <- subset_sql_time(
            time,
            year = filters$year, tz = filters$tz,
            period_dt = filters$period_dt,
            month = filters$month, day = filters$day, hour = filters$hour, minute = filters$minute,
            interval = filters$interval, simulation_days = filters$simulation_days,
            day_type_vals = filters$day_type_vals,
            dt_cache = if (!is.null(time_cache)) time_cache$dt else NULL
        )
        subset_time <- isTRUE(attr(time, "filtered")) || isTRUE(attr(env, "filtered"))

        if (!is.null(time_cache) && !isTRUE(attr(time, "has_invalid_dt"))) {
            entry <- list(
                raw_time_cols = raw_time_cols,
                raw_env_cols = raw_env_cols,
                time = if (wide) copy(time) else time,
                subset_time = subset_time
            )
            time_cache$grid[[grid_key]] <- c(time_cache$grid[[grid_key]], list(entry))
        }
    }

    subset_var <- isTRUE(attr(dict, "filtered"))

    data <- query_report_data_con(
        con,
        time_idx = if (subset_time) time$time_index else NULL,
        dict_idx = if (subset_var) dict$report_data_dictionary_index else NULL
    )

    if (wide) {
        # generate Date/Time column
        if (nrow(time)) set(time, NULL, "interval_type", min(time$interval_type))

        time <- add_csv_time(time)

        setorderv(data, "time_index")

        if (!nrow(data)) {
            data <- data.table(time_index = integer(), report_data_dictionary_index = integer())
        } else {
            # it is possible that same datetime has different time indices
            add_joined_cols(time, data, "time_index", c("environment_period_index", "datetime"), unique_key = TRUE)
            time <- unique(time, by = c("environment_period_index", "datetime"))

            data <- dcast.data.table(data, environment_period_index + datetime ~ report_data_dictionary_index, value.var = "value")
            # restore time index
            data[time, on = c("environment_period_index", "datetime"), time_index := i.time_index]
            set(data, NULL, c("environment_period_index", "datetime"), NULL)
        }

        # add long output name
        if (!nrow(data)) {
            set(data, NULL, "report_data_dictionary_index", NULL)
        } else {
            dict <- add_csv_variable(dict)
            cols <- setdiff(names(data), "time_index")
            setnames(data, cols, dict$Variable[collapse::fmatch(as.integer(cols), dict$report_data_dictionary_index)])
        }

        if (!all) {
            cols <- "Date/Time"
        } else {
            cols <- c("environment_period_index", "environment_name", "simulation_days",
                "datetime", "month", "day", "hour", "minute", "day_type", "Date/Time")
        }

        add_joined_cols(time, data, "time_index", cols, unique_key = TRUE)
        setcolorder(data, cols)
        set(data, NULL, "time_index", NULL)
    } else {
        if (has_names(data, "report_data_index")) {
            set(data, NULL, "report_data_index", NULL)
        }

        if (!all) {
            cols_time <- "datetime"
            cols_dict <- c("key_value", "name", "units")
        } else {
            cols_time <- c("datetime", "month", "day", "hour", "minute", "dst",
                "interval", "simulation_days", "day_type", "environment_name",
                "environment_period_index")
            cols_dict <- c("is_meter", "type", "index_group", "timestep_type",
                "key_value", "name", "reporting_frequency", "schedule_name",
                "units")
        }

        add_joined_cols(time, data, "time_index", cols_time, unique_key = TRUE)
        add_joined_cols(dict, data, "report_data_dictionary_index", cols_dict, unique_key = TRUE)

        setorderv(data, c("report_data_dictionary_index", "time_index"))
        set(data, NULL, c("report_data_dictionary_index", "time_index"), NULL)
        setcolorder(data, c(cols_time, cols_dict))
    }

    data
}
# }}}
# read_report_data_sql {{{
read_report_data_sql <- function(sql, env, dict, time,
                                  # dict
                                  key_value = NULL, name = NULL,
                                  # time
                                  year = NULL, tz = "UTC", period = NULL,
                                  month = NULL, day = NULL, hour = NULL, minute = NULL,
                                  interval = NULL, simulation_days = NULL, day_type = NULL,
                                  # run period
                                  environment_name = NULL,
                                  all = FALSE, wide = FALSE) {
    if (inherits(sql, "duckdb_connection")) {
        return(read_report_data_con(
            sql, env = env, dict = dict, time = time,
            key_value = key_value, name = name,
            year = year, tz = tz, period = period,
            month = month, day = day, hour = hour, minute = minute,
            interval = interval, simulation_days = simulation_days,
            day_type = day_type, environment_name = environment_name,
            all = all, wide = wide
        ))
    }

    with_duckdb_sqlite_session(function(con) {
        with_duckdb_sqlite_file(con, sql, function(con) {
            read_report_data_con(
                con, env = env, dict = dict, time = time,
                key_value = key_value, name = name,
                year = year, tz = tz, period = period,
                month = month, day = day, hour = hour, minute = minute,
                interval = interval, simulation_days = simulation_days,
                day_type = day_type, environment_name = environment_name,
                all = all, wide = wide
            )
        })
    })
}
# }}}
# get_sql_reporting_freq {{{
get_sql_reporting_freq <- function(freq) {
    freq[freq == "HVAC System Timestep"] <- "Each Call"
    freq[freq == "Zone Timestep"] <- "TimeStep"
    freq[freq == "Run Period"] <- "RunPeriod"

    RPFREQ[freq]
}
# }}}
# add_csv_variable {{{
add_csv_variable <- function(dict) {
    # change detailed level frequency to "Each Call"
    v <- dict$reporting_frequency
    i <- collapse::whichv(v, "HVAC System Timestep")
    if (length(i)) v[i] <- "Each Call"
    i <- collapse::whichv(v, "Zone Timestep")
    if (length(i)) v[i] <- "TimeStep"
    i <- collapse::whichv(v, "Run Period")
    if (length(i)) v[i] <- "RunPeriod"
    # combine key_value, name, and unit
    v <- paste0(dict$name, " [", dict$units, "](", v, ")")
    i <- collapse::whichv(dict$is_meter, 1L, invert = TRUE)
    if (length(i)) v[i] <- paste0(dict$key_value[i], ":", v[i])
    i <- intersect(collapse::whichv(dict$is_meter, 1L), collapse::whichv(dict$key_value, "Cumulative "))
    if (length(i)) v[i] <- paste0(dict$key_value[i], v[i])
    set(dict, NULL, "Variable", v)

    dict
}
# }}}
# add_csv_time {{{
add_csv_time <- function(time) {
    if (!nrow(time)) {
        set(time, NULL, "Date/Time", character())
        return(time)
    }

    dt_str <- rep(NA_character_, nrow(time))

    i <- time$interval_type %iin% RPFREQ[c("Each Call", "TimeStep", "Hourly")]
    if (length(i)) {
        dt_str[i] <- paste0(
            stringi::stri_pad(time$month[i], 2, pad = "0"), "/",
            stringi::stri_pad(time$day[i], 2, pad = "0"), "  ",
            stringi::stri_pad(time$hour[i], 2, pad = "0"), ":",
            stringi::stri_pad(time$minute[i], 2, pad = "0"), ":00"
        )
    }

    i <- collapse::whichv(time$interval_type, RPFREQ[["Daily"]])
    if (length(i)) {
        dt_str[i] <- paste0(
            stringi::stri_pad(time$month[i], 2, pad = "0"), "/",
            stringi::stri_pad(time$day[i], 2, pad = "0")
        )
    }

    i <- collapse::whichv(time$interval_type, RPFREQ[["Monthly"]])
    if (length(i)) dt_str[i] <- base::month.name[time$month[i]]

    i <- time$interval_type %iin% RPFREQ[c("RunPeriod", "Annual")]
    if (length(i)) dt_str[i] <- paste0("simdays=", time$simulation_days[i])

    set(time, NULL, "Date/Time", dt_str)
    time
}
# }}}

# helper {{{
.sql_sep <- function(x, ignore_case = TRUE) {
    if (is.character(x)) {
        if (ignore_case) x <- stri_trans_tolower(x)
        paste(paste0("'", gsub("'", "''", x, fixed = TRUE), "'"), sep = ",", collapse = ",")
    } else {
        paste(x, sep = ",", collapse = ",")
    }
}
.sql_make <- function(arg, assertion = NULL, sql_col = NULL, ignore_case = TRUE, env = parent.frame()) {
    a <- substitute(assertion, env)
    if (is.null(arg)) return(NULL)
    eval(a)
    if (is.null(sql_col)) {
        sql_col <- deparse(substitute(arg))
    }
    if (is.character(arg) && ignore_case) {
        paste0("lower(", sql_col, ") IN (", .sql_sep(unique(arg), TRUE), ")")
    } else {
        paste0(sql_col, " IN (", .sql_sep(unique(arg), FALSE), ")")
    }
}
`%and%` <- function(x, y) {
    if (is.null(y)) return(x)
    if (is.null(x)) return(y)
    paste0("(", x, ") AND (", y, ")")
}
# }}}

# vim: set fdm=marker:
