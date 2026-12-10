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
# empty_tabular_data_dt {{{
empty_tabular_data_dt <- function() {
    data.table(
        report_name = character(),
        report_for = character(),
        table_name = character(),
        column_name = character(),
        row_name = character(),
        units = character(),
        value = character()
    )
}
# }}}
# prepare_tabular_data_filters {{{
#' @importFrom checkmate assert_character
prepare_tabular_data_filters <- function(report_name = NULL, report_for = NULL,
                                          table_name = NULL, column_name = NULL,
                                          row_name = NULL) {
    assert_character(report_name, any.missing = FALSE, null.ok = TRUE)
    assert_character(report_for, any.missing = FALSE, null.ok = TRUE)
    assert_character(table_name, any.missing = FALSE, null.ok = TRUE)
    assert_character(column_name, any.missing = FALSE, null.ok = TRUE)
    assert_character(row_name, any.missing = FALSE, null.ok = TRUE)

    norm <- function(x) {
        if (is.null(x)) return(NULL)
        collapse::funique(stri_trans_tolower(x))
    }

    list(
        report_name = norm(report_name),
        report_for = norm(report_for),
        table_name = norm(table_name),
        column_name = norm(column_name),
        row_name = norm(row_name)
    )
}
# }}}
# read_tabular_strings_con {{{
read_tabular_strings_con <- function(con) {
    str_df <- duckdb::sql_query("SELECT StringIndex, Value FROM Strings", conn = con)
    n <- nrow(str_df)
    if (!n) {
        return(list(
            n = 0L,
            idx = integer(),
            val = character(),
            dense = FALSE,
            lut = NULL,
            has_lut = NULL,
            max_idx = 0L
        ))
    }

    idx <- as.integer(str_df$StringIndex)
    val <- str_df$Value
    if (!is.character(val)) val <- as.character(val)

    dense <- FALSE
    lut <- NULL
    has_lut <- NULL
    max_idx <- 0L

    if (!anyNA(idx)) {
        min_i <- collapse::fmin(idx, na.rm = FALSE)
        max_i <- collapse::fmax(idx, na.rm = FALSE)
        if (min_i >= 1L && max_i <= max(n * 2L, 65536L)) {
            max_idx <- max_i
            if (max_i == n && identical(idx, seq_len(n))) {
                dense <- TRUE
                lut <- val
            } else {
                lut <- rep.int(NA_character_, max_i)
                lut[idx] <- val
                if (max_i == n && !collapse::any_duplicated(idx)) {
                    dense <- TRUE
                } else {
                    has_lut <- rep.int(FALSE, max_i)
                    has_lut[idx] <- TRUE
                }
            }
        }
    }

    list(
        n = n,
        idx = idx,
        val = val,
        dense = dense,
        lut = lut,
        has_lut = has_lut,
        max_idx = max_idx
    )
}
# }}}
# decode_tabular_string_col {{{
decode_tabular_string_col <- function(col_idx, str_dict) {
    if (!is.integer(col_idx)) col_idx <- as.integer(col_idx)
    if (!length(col_idx)) return(list(val = character(), valid = NULL))

    lut <- str_dict$lut
    if (!is.null(lut) && !anyNA(col_idx)) {
        min_i <- collapse::fmin(col_idx, na.rm = FALSE)
        max_i <- collapse::fmax(col_idx, na.rm = FALSE)
        if (min_i >= 1L && max_i <= str_dict$max_idx) {
            if (str_dict$dense) {
                return(list(val = lut[col_idx], valid = NULL))
            }
            ok <- str_dict$has_lut[col_idx]
            if (all(ok)) {
                return(list(val = lut[col_idx], valid = NULL))
            }
            return(list(val = lut[col_idx], valid = ok))
        }
    }

    pos <- collapse::fmatch(col_idx, str_dict$idx, nomatch = NA_integer_)
    if (anyNA(col_idx)) pos[is.na(col_idx)] <- NA_integer_
    valid <- if (anyNA(pos)) !is.na(pos) else NULL
    list(val = str_dict$val[pos], valid = valid)
}
# }}}
# duckdb_unregister_all {{{
duckdb_unregister_all <- function(con, names) {
    for (nm in names) {
        tryCatch(duckdb::duckdb_unregister(con, nm), error = function(e) NULL)
    }
    invisible(NULL)
}
# }}}
# duckdb_build_int_filter {{{
duckdb_build_int_filter <- function(con, tbl_alias, col, vals, reg_name, join_alias, allow_in = TRUE) {
    vals <- collapse::funique(as.integer(vals), sort = TRUE)
    if (anyNA(vals)) vals <- vals[!is.na(vals)]
    n <- length(vals)
    if (!n) return(list(ok = FALSE, where = character(), join = character(), reg = character()))
    if (n == 1L) {
        return(list(
            ok = TRUE,
            where = sprintf("%s.%s = %d", tbl_alias, col, vals[[1L]]),
            join = character(),
            reg = character()
        ))
    }
    if (is_contiguous_int(vals)) {
        return(list(
            ok = TRUE,
            where = sprintf("%s.%s BETWEEN %d AND %d", tbl_alias, col, vals[[1L]], vals[[n]]),
            join = character(),
            reg = character()
        ))
    }
    if (allow_in && n <= 64L) {
        return(list(
            ok = TRUE,
            where = sprintf("%s.%s IN (%s)", tbl_alias, col, paste(vals, collapse = ",")),
            join = character(),
            reg = character()
        ))
    }
    df <- structure(
        list(vals),
        names = col,
        class = "data.frame",
        row.names = c(NA_integer_, -n)
    )
    duckdb::duckdb_register(con, reg_name, df, overwrite = TRUE)
    list(
        ok = TRUE,
        where = sprintf("%s.%s BETWEEN %d AND %d", tbl_alias, col, vals[[1L]], vals[[n]]),
        join = sprintf("SEMI JOIN temp.main.%s AS %s ON %s.%s = %s.%s", reg_name, join_alias, tbl_alias, col, join_alias, col),
        reg = reg_name
    )
}
# }}}
# read_tabular_data_con {{{
read_tabular_data_con <- function(con, filters = NULL) {
    str_dict <- read_tabular_strings_con(con)
    if (!str_dict$n) return(empty_tabular_data_dt())

    filter_map <- c(
        report_name = "ReportNameIndex",
        report_for  = "ReportForStringIndex",
        table_name  = "TableNameIndex",
        column_name = "ColumnNameIndex",
        row_name    = "RowNameIndex"
    )

    joins <- character()
    wheres <- character()
    registered <- character()
    on.exit(duckdb_unregister_all(con, registered), add = TRUE)

    if (!is.null(filters)) {
        active <- names(filter_map)[!vapply(filters[names(filter_map)], is.null, logical(1L))]
        if (length(active)) {
            if (any(lengths(filters[active]) == 0L)) {
                return(empty_tabular_data_dt())
            }
            str_lower <- stri_trans_tolower(str_dict$val)
            for (k in seq_along(active)) {
                fname <- active[[k]]
                pos <- str_lower %iin% filters[[fname]]
                if (!length(pos)) return(empty_tabular_data_dt())

                flt <- duckdb_build_int_filter(
                    con, "td", filter_map[[fname]], str_dict$idx[pos],
                    reg_name = paste0("__eplusr_td_", fname),
                    join_alias = paste0("tf", k),
                    allow_in = TRUE
                )
                if (!flt$ok) return(empty_tabular_data_dt())
                if (length(flt$reg)) registered <- c(registered, flt$reg)
                if (length(flt$join)) joins <- c(joins, flt$join)
                if (length(flt$where)) wheres <- c(wheres, flt$where)
            }
        }
    }

    sql_q <- paste(
        "SELECT td.ReportNameIndex, td.ReportForStringIndex, td.TableNameIndex,",
        "td.ColumnNameIndex, td.RowNameIndex, td.UnitsIndex, td.Value",
        "FROM TabularData AS td",
        if (length(joins)) paste(joins, collapse = " "),
        if (length(wheres)) paste("WHERE", paste(wheres, collapse = " AND ")),
        "ORDER BY td.TabularDataIndex"
    )

    raw <- duckdb::sql_query(sql_q, conn = con)
    if (!nrow(raw)) return(empty_tabular_data_dt())

    c_rn <- decode_tabular_string_col(raw$ReportNameIndex, str_dict)
    c_rf <- decode_tabular_string_col(raw$ReportForStringIndex, str_dict)
    c_tn <- decode_tabular_string_col(raw$TableNameIndex, str_dict)
    c_cn <- decode_tabular_string_col(raw$ColumnNameIndex, str_dict)
    c_rw <- decode_tabular_string_col(raw$RowNameIndex, str_dict)
    c_un <- decode_tabular_string_col(raw$UnitsIndex, str_dict)
    val <- raw$Value
    if (!is.character(val)) val <- as.character(val)

    dt <- data.table(
        report_name = c_rn$val,
        report_for = c_rf$val,
        table_name = c_tn$val,
        column_name = c_cn$val,
        row_name = c_rw$val,
        units = c_un$val,
        value = val
    )

    valids <- list(c_rn$valid, c_rf$valid, c_tn$valid, c_cn$valid, c_rw$valid, c_un$valid)
    valids <- valids[!vapply(valids, is.null, logical(1L))]
    if (length(valids)) {
        keep <- Reduce(`&`, valids)
        dt <- collapse::ss(dt, collapse::whichv(keep, TRUE), check = FALSE)
    }

    dt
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

    filters <- prepare_tabular_data_filters(report_name, report_for, table_name, column_name, row_name)

    n_sql <- length(sqls)
    if (!n_sql) return(if (wide) list() else data.table())

    res_list <- with_duckdb_sqlite_session(function(con) {
        out <- vector("list", n_sql)
        for (i in seq_len(n_sql)) {
            out[[i]] <- with_duckdb_sqlite_file(con, sqls[[i]], function(con) {
                read_tabular_data_con(con, filters = filters)
            })
        }
        out
    })

    if (n_sql == 1L) {
        out <- finalize_single_tabular_data(
            res_list[[1L]],
            index = if (!is.null(index)) index[[1L]] else NULL,
            case = if (!is.null(case)) case[[1L]] else NULL,
            wide = wide,
            string_value = string_value
        )
        if (wide) {
            for (tbl in out) setattr(tbl, "sorted", NULL)
        }
        return(out)
    }

    dt <- rbindlist(res_list, idcol = ".eplusr_case_id", fill = FALSE)

    if (!wide) {
        cid <- dt$.eplusr_case_id
        if (!is.null(case)) set(dt, NULL, "case", case[cid])
        if (!is.null(index)) set(dt, NULL, "index", index[cid])
        set(dt, NULL, ".eplusr_case_id", NULL)
        lead_cols <- c("index"[!is.null(index)], "case"[!is.null(case)])
        if (length(lead_cols)) setcolorder(dt, lead_cols)
        return(dt[])
    }

    format_tabular_data_wide(
        dt,
        string_value = string_value,
        case_index = index,
        case_name = case
    )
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
# finalize_single_tabular_data {{{
finalize_single_tabular_data <- function(dt, index = NULL, case = NULL, wide = FALSE, string_value = !wide) {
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

    filters <- prepare_tabular_data_filters(report_name, report_for, table_name, column_name, row_name)
    dt <- with_duckdb_sqlite_session(function(con) {
        with_duckdb_sqlite_file(con, sql, function(con) {
            read_tabular_data_con(con, filters = filters)
        })
    })

    finalize_single_tabular_data(dt, index = index, case = case, wide = wide, string_value = string_value)
}
# }}}
# format_tabular_data_wide {{{
format_tabular_data_wide <- function(dt, string_value = FALSE,
                                      case_index = NULL, case_name = NULL) {
    if (!nrow(dt)) return(list())

    if (!string_value) {
        is_num <- rep.int(TRUE, nrow(dt))
        i <- dt$units %iin% c("", " ")
        if (length(i)) is_num[i] <- FALSE
        # https://stackoverflow.com/questions/638565/parsing-scientific-notation-sensibly
        i_nonnum <- collapse::whichv(is_num, FALSE)
        if (length(i_nonnum)) {
            num_re <- "^\\s*-?\\d+(?:\\.\\d*)?(?:[eE][+\\-]?\\d+)?$"
            vals <- dt$value[i_nonnum]
            g <- collapse::GRP(
                list(
                    dt$report_name[i_nonnum],
                    dt$report_for[i_nonnum],
                    dt$table_name[i_nonnum],
                    dt$column_name[i_nonnum]
                ),
                sort = FALSE, return.groups = FALSE
            )
            g_id <- g$group.id
            first_v <- collapse::ffirst(vals, g = g, na.rm = TRUE)
            grp_num <- stri_detect_regex(first_v, num_re)
            grp_num[is.na(grp_num)] <- FALSE

            rem <- collapse::whichv(grp_num[g_id], FALSE)
            if (length(rem)) {
                rem_vals <- vals[rem]
                u_vals <- collapse::funique(rem_vals)
                u_match <- stri_detect_regex(u_vals, num_re)
                u_match[is.na(u_match)] <- FALSE
                if (any(u_match)) {
                    hit <- rem_vals %iin% u_vals[collapse::whichv(u_match, TRUE)]
                    if (length(hit)) grp_num[g_id[rem[hit]]] <- TRUE
                }
            }
            is_num[i_nonnum] <- grp_num[g_id]
        }
        set(dt, NULL, "is_num", is_num)
    }

    has_cid <- has_names(dt, ".eplusr_case_id")
    grp_prefix <- if (has_cid) {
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
    i_empty <- collapse::whichv(rn, "")
    i_dash <- collapse::whichv(rn, "-")
    drop_idx <- c(
        if (length(i_empty)) i_empty[collapse::whichv(val[i_empty], "")],
        if (length(i_dash)) i_dash[collapse::whichv(val[i_dash], "-")]
    )
    if (length(drop_idx)) {
        keep <- rep.int(TRUE, nrow(dt))
        keep[drop_idx] <- FALSE
        dt <- collapse::ss(dt, collapse::whichv(keep, TRUE), check = FALSE)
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

    # combine column names and units (deduplicated across repeated rows/cases)
    i <- collapse::whichv(dt$units, "", invert = TRUE)
    if (length(i)) {
        cn_i <- dt$column_name[i]
        un_i <- dt$units[i]
        if (length(i) > 256L) {
            gu <- collapse::GRP(list(cn_i, un_i), sort = FALSE, return.groups = FALSE)
            u_cn <- collapse::ffirst(cn_i, g = gu, na.rm = FALSE)
            u_un <- collapse::ffirst(un_i, g = gu, na.rm = FALSE)
            u_lbl <- paste0(u_cn, " [", u_un, "]")
            set(dt, i, "column_name", u_lbl[gu$group.id])
        } else {
            set(dt, i, "column_name", paste0(cn_i, " [", un_i, "]"))
        }
    }

    l <- split(dt, by = c("report_name", "report_for", "table_name"))
    lapply(
        l,
        wide_tabular_data,
        string_value = string_value,
        case_index = case_index,
        case_name = case_name
    )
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
    subset_rpvar <- FALSE
    has_kv_filter <- !is.null(kv_df) || !is.null(key_value_lower) || !is.null(key_value)
    has_name_filter <- !is.null(name_lower) || !is.null(name) || !is.null(kv_df) ||
        (!is.null(key_value) && is.data.frame(key_value))

    if (!has_kv_filter && !has_name_filter) {
        setorderv(dict, "report_data_dictionary_index")
        setattr(dict, "filtered", FALSE)
        return(dict)
    }

    added_cols <- character()
    if (has_kv_filter) {
        set(dict, NULL, "key_value_lower", stri_trans_tolower(dict$key_value))
        added_cols <- c(added_cols, "key_value_lower")
    }
    if (has_name_filter) {
        set(dict, NULL, "name_lower", stri_trans_tolower(dict$name))
        added_cols <- c(added_cols, "name_lower")
    }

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

    if (length(added_cols)) set(dict, NULL, added_cols, NULL)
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
wide_tabular_data <- function(dt, string_value = TRUE,
                               case_index = NULL, case_name = NULL) {
    # retain original column order
    cols <- collapse::funique(dt$column_name)

    # get numeric columns
    cols_num <- if (!string_value) {
        collapse::funique(dt$column_name[collapse::whichv(dt$is_num, TRUE)])
    } else {
        character()
    }

    has_cid <- has_names(dt, ".eplusr_case_id")
    has_idx_col <- has_names(dt, "index")
    has_case_col <- has_names(dt, "case")
    has_index <- if (has_cid) (!is.null(case_index) || has_idx_col) else has_idx_col
    has_case <- if (has_cid) (!is.null(case_name) || has_case_col) else has_case_col

    reserved <- c(
        ".eplusr_case_id", "index", "case",
        "report_name", "report_for", "table_name",
        "row_index", "row_name"
    )
    can_fast_pivot <- !anyNA(cols) && all(nzchar(cols)) && !any(cols %chin% reserved) && !anyNA(dt$row_name)
    if (can_fast_pivot) {
        dup_keys <- if (has_cid) {
            list(dt$.eplusr_case_id, dt$row_index, dt$row_name, dt$column_name)
        } else {
            c(
                if (has_idx_col) list(dt$index),
                if (has_case_col) list(dt$case),
                list(dt$row_index, dt$row_name, dt$column_name)
            )
        }
        if (collapse::any_duplicated(dup_keys)) can_fast_pivot <- FALSE
    }

    if (can_fast_pivot) {
        rn <- dt$report_name[[1L]]
        rf <- dt$report_for[[1L]]
        tn <- dt$table_name[[1L]]

        if (has_cid) {
            ids <- c(".eplusr_case_id", "row_index", "row_name")
            need_idx <- is.null(case_index) && has_idx_col
            need_case <- is.null(case_name) && has_case_col
            if (need_idx || need_case) {
                cid_pos <- collapse::fmatch(seq_len(collapse::fmax(dt$.eplusr_case_id)), dt$.eplusr_case_id)
                if (need_idx) case_index <- dt$index[cid_pos]
                if (need_case) case_name <- dt$case[cid_pos]
            }
        } else {
            lead_id <- c("index"[has_idx_col], "case"[has_case_col])
            ids <- c(lead_id, "row_index", "row_name")
        }

        w <- collapse::pivot(
            dt,
            ids = ids,
            values = "value",
            names = "column_name",
            how = "wider",
            sort = TRUE
        )
        setDT(w)
        n_w <- nrow(w)

        if (has_cid) {
            cid <- w$.eplusr_case_id
            if (has_index) set(w, NULL, "index", case_index[cid])
            if (has_case) set(w, NULL, "case", case_name[cid])
            set(w, NULL, ".eplusr_case_id", NULL)
        }
        set(w, NULL, "row_index", NULL)
        set(
            w, NULL,
            c("report_name", "report_for", "table_name"),
            list(rep.int(rn, n_w), rep.int(rf, n_w), rep.int(tn, n_w))
        )

        lead <- c("index"[has_index], "case"[has_case], "report_name", "report_for", "table_name", "row_name")
        setcolorder(w, c(lead, cols))
        if (!has_cid) {
            setattr(w, "sorted", c("index"[has_index], "case"[has_case], "report_name", "report_for", "table_name"))
        }
        dt <- w
    } else {
        if (has_cid) {
            cid <- dt$.eplusr_case_id
            if (!is.null(case_name) && !has_case_col) set(dt, NULL, "case", case_name[cid])
            if (!is.null(case_index) && !has_idx_col) set(dt, NULL, "index", case_index[cid])
        }
        fml <- "report_name + report_for + table_name + row_index + row_name ~ column_name"
        if (has_case) {
            fml <- paste("case", fml, sep = " + ")
        }
        if (has_index) {
            fml <- paste("index", fml, sep = " + ")
        }
        if (has_cid) {
            fml <- paste(".eplusr_case_id", fml, sep = " + ")
        }
        dt <- data.table::dcast.data.table(dt, stats::as.formula(fml), value.var = "value")

        # clean
        set(dt, NULL, "row_index", NULL)
        if (has_cid) set(dt, NULL, ".eplusr_case_id", NULL)

        # column order
        setcolorder(dt, c(setdiff(names(dt), cols), cols))
    }

    # coerce type
    if (!string_value && length(cols_num)) {
        for (col in cols_num) {
            set(dt, NULL, col, suppressWarnings(as.numeric(.subset2(dt, col))))
        }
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
    on.exit(duckdb_unregister_all(con, registered), add = TRUE)

    add_filter <- function(col, vals, reg_name, alias) {
        flt <- duckdb_build_int_filter(con, "rd", col, vals, reg_name, alias, allow_in = FALSE)
        if (!flt$ok) return(FALSE)
        if (length(flt$reg)) registered <<- c(registered, flt$reg)
        if (length(flt$join)) joins <<- c(joins, flt$join)
        if (length(flt$where)) wheres <<- c(wheres, flt$where)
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
# query_report_data_dict_con {{{
query_report_data_dict_con <- function(con, filters, all = FALSE, wide = FALSE) {
    if (all && !wide) {
        sel_cols <- "d.*"
        empty_dict <- function() {
            data.table(
                report_data_dictionary_index = integer(),
                is_meter = integer(),
                type = character(),
                index_group = character(),
                timestep_type = character(),
                key_value = character(),
                name = character(),
                reporting_frequency = character(),
                schedule_name = character(),
                units = character()
            )
        }
    } else if (wide) {
        sel_cols <- "d.ReportDataDictionaryIndex, d.IsMeter, d.KeyValue, d.Name, d.ReportingFrequency, d.Units"
        empty_dict <- function() {
            data.table(
                report_data_dictionary_index = integer(),
                is_meter = integer(),
                key_value = character(),
                name = character(),
                reporting_frequency = character(),
                units = character()
            )
        }
    } else {
        sel_cols <- "d.ReportDataDictionaryIndex, d.KeyValue, d.Name, d.Units"
        empty_dict <- function() {
            data.table(
                report_data_dictionary_index = integer(),
                key_value = character(),
                name = character(),
                units = character()
            )
        }
    }

    has_kv_df <- !is.null(filters$kv_df)
    has_kv <- !is.null(filters$key_value_lower)
    has_nm <- !is.null(filters$name_lower)

    if (!has_kv_df && !has_kv && !has_nm) {
        q <- paste0("SELECT ", sel_cols, " FROM ReportDataDictionary AS d ORDER BY d.ReportDataDictionaryIndex")
        dict <- tidy_sql_name(get_sql_query_con(con, q))
        setattr(dict, "filtered", FALSE)
        return(dict)
    }

    if ((has_kv_df && !nrow(filters$kv_df)) ||
        (has_kv && !length(filters$key_value_lower)) ||
        (has_nm && !length(filters$name_lower))) {
        dict <- empty_dict()
        setattr(dict, "filtered", TRUE)
        return(dict)
    }

    is_ascii_chr <- function(x) {
        x <- x[!is.na(x)]
        !length(x) || all(stringi::stri_enc_isascii(x))
    }

    can_push <- TRUE
    if (has_kv_df) {
        can_push <- is_ascii_chr(filters$kv_df$key_value_lower) && is_ascii_chr(filters$kv_df$name_lower)
    } else {
        if (has_kv) can_push <- can_push && is_ascii_chr(filters$key_value_lower)
        if (has_nm) can_push <- can_push && is_ascii_chr(filters$name_lower)
    }

    if (!can_push) {
        q <- paste0("SELECT ", sel_cols, " FROM ReportDataDictionary AS d")
        dict <- tidy_sql_name(get_sql_query_con(con, q))
        return(subset_sql_report_data_dict(
            dict,
            kv_df = filters$kv_df,
            key_value_lower = filters$key_value_lower,
            name_lower = filters$name_lower
        ))
    }

    joins <- character()
    wheres <- character()
    registered <- character()
    on.exit(duckdb_unregister_all(con, registered), add = TRUE)

    if (has_kv_df) {
        reg_name <- "__eplusr_dict_kv"
        kv_reg <- structure(
            list(
                key_value_lower = filters$kv_df$key_value_lower,
                name_lower = filters$kv_df$name_lower
            ),
            class = "data.frame",
            row.names = c(NA_integer_, -nrow(filters$kv_df))
        )
        duckdb::duckdb_register(con, reg_name, kv_reg, overwrite = TRUE)
        registered <- c(registered, reg_name)
        joins <- c(
            joins,
            paste0(
                "SEMI JOIN temp.main.", reg_name, " AS kv",
                " ON lower(d.KeyValue) IS NOT DISTINCT FROM kv.key_value_lower",
                " AND lower(d.Name) IS NOT DISTINCT FROM kv.name_lower"
            )
        )
    } else {
        add_chr_filter <- function(sql_col, vals, reg_name, alias) {
            if (length(vals) <= 64L) {
                wheres <<- c(wheres, paste0("lower(d.", sql_col, ") IN (", .sql_sep(vals, ignore_case = FALSE), ")"))
            } else {
                df <- structure(
                    list(val = vals),
                    class = "data.frame",
                    row.names = c(NA_integer_, -length(vals))
                )
                duckdb::duckdb_register(con, reg_name, df, overwrite = TRUE)
                registered <<- c(registered, reg_name)
                joins <<- c(
                    joins,
                    sprintf("SEMI JOIN temp.main.%s AS %s ON lower(d.%s) = %s.val", reg_name, alias, sql_col, alias)
                )
            }
        }
        if (has_kv) add_chr_filter("KeyValue", filters$key_value_lower, "__eplusr_dict_kv_vec", "kvf")
        if (has_nm) add_chr_filter("Name", filters$name_lower, "__eplusr_dict_nm_vec", "nmf")
    }

    sql_q <- paste(
        paste0("SELECT ", sel_cols, " FROM ReportDataDictionary AS d"),
        if (length(joins)) paste(joins, collapse = " "),
        if (length(wheres)) paste("WHERE", paste(wheres, collapse = " AND ")),
        "ORDER BY d.ReportDataDictionaryIndex"
    )

    dict <- tidy_sql_name(get_sql_query_con(con, sql_q))
    setattr(dict, "filtered", TRUE)
    dict
}
# }}}
# build_wide_sql_time {{{
build_wide_sql_time <- function(time, dt_cache = NULL) {
    wt <- copy(time)
    if (nrow(wt)) set(wt, NULL, "interval_type", collapse::fmin(wt$interval_type, na.rm = FALSE))

    dt_str <- NULL
    csv_key <- NULL
    if (!is.null(dt_cache) && nrow(wt)) {
        it_val <- wt$interval_type[[1L]]
        n <- nrow(wt)
        mid <- (n + 1L) %/% 2L
        csv_key <- paste(
            "csv", n, it_val,
            wt$month[[1L]], wt$month[[mid]], wt$month[[n]],
            wt$day[[1L]], wt$day[[mid]], wt$day[[n]],
            wt$hour[[1L]], wt$hour[[mid]], wt$hour[[n]],
            wt$minute[[1L]], wt$minute[[mid]], wt$minute[[n]],
            wt$simulation_days[[1L]], wt$simulation_days[[mid]], wt$simulation_days[[n]],
            sep = "|"
        )
        entries <- dt_cache[[csv_key]]
        if (!is.null(entries)) {
            for (entry in entries) {
                if (identical(entry$it_val, it_val) &&
                    identical(entry$mo, wt$month) &&
                    identical(entry$dy, wt$day) &&
                    identical(entry$hr, wt$hour) &&
                    identical(entry$mi, wt$minute) &&
                    identical(entry$sd, wt$simulation_days)) {
                    dt_str <- entry$dt_str
                    break
                }
            }
        }
    }

    if (is.null(dt_str)) {
        wt <- add_csv_time(wt)
        if (!is.null(dt_cache) && nrow(wt)) {
            entry <- list(
                it_val = wt$interval_type[[1L]],
                mo = wt$month,
                dy = wt$day,
                hr = wt$hour,
                mi = wt$minute,
                sd = wt$simulation_days,
                dt_str = wt[["Date/Time"]]
            )
            dt_cache[[csv_key]] <- c(dt_cache[[csv_key]], list(entry))
        }
    } else {
        set(wt, NULL, "Date/Time", dt_str)
    }

    wt_uniq <- if (nrow(wt) && collapse::any_duplicated(list(wt$environment_period_index, wt$datetime))) {
        unique(wt, by = c("environment_period_index", "datetime"))
    } else {
        wt
    }

    list(time = wt, time_uniq = wt_uniq)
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

    if (is.null(dict)) {
        dict <- query_report_data_dict_con(con, filters = filters, all = all, wide = wide)
    } else {
        dict <- subset_sql_report_data_dict(
            dict,
            kv_df = filters$kv_df,
            key_value_lower = filters$key_value_lower,
            name_lower = filters$name_lower
        )
    }
    if (is.null(env)) env <- read_sql_table_con(con, "EnvironmentPeriods")
    if (is.null(time)) time <- read_sql_table_con(con, "Time")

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
            raw_time_cols <- as.list(time)
            raw_env_cols <- as.list(env)
        }
    }

    wide_bundle <- NULL
    if (!is.null(grid_hit)) {
        time <- grid_hit$time
        subset_time <- grid_hit$subset_time
        if (wide) {
            wide_bundle <- grid_hit$wide_bundle
            if (is.null(wide_bundle)) {
                wide_bundle <- build_wide_sql_time(time, dt_cache = time_cache$dt)
                grid_hit$wide_bundle <- wide_bundle
            }
        }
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

        if (wide) {
            wide_bundle <- build_wide_sql_time(
                time,
                dt_cache = if (!is.null(time_cache)) time_cache$dt else NULL
            )
        }

        if (!is.null(time_cache) && !isTRUE(attr(time, "has_invalid_dt"))) {
            entry <- new.env(parent = emptyenv())
            entry$raw_time_cols <- raw_time_cols
            entry$raw_env_cols <- raw_env_cols
            entry$time <- time
            entry$subset_time <- subset_time
            entry$wide_bundle <- wide_bundle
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
        wide_time <- wide_bundle$time
        wide_time_uniq <- wide_bundle$time_uniq

        setorderv(data, "time_index")

        if (!nrow(data)) {
            data <- data.table(time_index = integer(), report_data_dictionary_index = integer())
        } else {
            # it is possible that same datetime has different time indices
            add_joined_cols(wide_time, data, "time_index", c("environment_period_index", "datetime"), unique_key = TRUE)

            data <- dcast.data.table(data, environment_period_index + datetime ~ report_data_dictionary_index, value.var = "value")
            # restore time index
            add_joined_cols(wide_time_uniq, data, c("environment_period_index", "datetime"), "time_index", unique_key = TRUE)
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

        add_joined_cols(wide_time_uniq, data, "time_index", cols, unique_key = TRUE)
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
        mo <- time$month[i]
        dy <- time$day[i]
        hr <- time$hour[i]
        mi <- time$minute[i]
        if (!anyNA(mo) && !anyNA(dy) && !anyNA(hr) && !anyNA(mi)) {
            dt_str[i] <- sprintf("%02d/%02d  %02d:%02d:00", mo, dy, hr, mi)
        } else {
            dt_str[i] <- paste0(
                stringi::stri_pad(mo, 2, pad = "0"), "/",
                stringi::stri_pad(dy, 2, pad = "0"), "  ",
                stringi::stri_pad(hr, 2, pad = "0"), ":",
                stringi::stri_pad(mi, 2, pad = "0"), ":00"
            )
        }
    }

    i <- collapse::whichv(time$interval_type, RPFREQ[["Daily"]])
    if (length(i)) {
        mo <- time$month[i]
        dy <- time$day[i]
        if (!anyNA(mo) && !anyNA(dy)) {
            dt_str[i] <- sprintf("%02d/%02d", mo, dy)
        } else {
            dt_str[i] <- paste0(
                stringi::stri_pad(mo, 2, pad = "0"), "/",
                stringi::stri_pad(dy, 2, pad = "0")
            )
        }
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
# }}}

# vim: set fdm=marker:
