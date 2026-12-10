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
# sql_batch_threads {{{
sql_batch_threads <- function() {
    n <- eplusr_option("num_parallel")
    if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1L) 1L else as.integer(n)
}
# }}}
# sql_should_multi_attach {{{
sql_should_multi_attach <- function(sqls, threads = sql_batch_threads(),
                                     min_files = 4L, min_bytes = 65536) {
    if (threads <= 1L || length(sqls) < min_files) return(FALSE)
    if (min_bytes <= 0) return(TRUE)
    sz <- file.size(sqls)
    sz[is.na(sz)] <- 0
    sum(sz) >= min_bytes
}
# }}}
# sql_plan_attach_batches {{{
sql_plan_attach_batches <- function(sqls, file_sizes = NULL,
                                     max_files = 16L, max_bytes = 256 * 1024^2) {
    n <- length(sqls)
    if (!n) return(list())
    if (is.null(file_sizes)) {
        file_sizes <- file.size(sqls)
        file_sizes[is.na(file_sizes)] <- 0
    }
    max_files <- max(1L, as.integer(max_files))

    batches <- list()
    cur_start <- 1L
    cur_bytes <- 0
    cur_len <- 0L
    for (i in seq_len(n)) {
        sz <- file_sizes[[i]]
        if (cur_len > 0L && (cur_len >= max_files || (cur_bytes + sz) > max_bytes)) {
            batches[[length(batches) + 1L]] <- seq.int(cur_start, i - 1L)
            cur_start <- i
            cur_bytes <- sz
            cur_len <- 1L
        } else {
            cur_bytes <- cur_bytes + sz
            cur_len <- cur_len + 1L
        }
    }
    batches[[length(batches) + 1L]] <- seq.int(cur_start, n)
    batches
}
# }}}
# open_duckdb_sqlite_session {{{
open_duckdb_sqlite_session <- function(threads = NULL, preserve_insertion_order = TRUE) {
    con <- duckdb::dbConnect(suppressMessages(duckdb::duckdb()), dbdir = ":memory:")
    ok <- FALSE
    on.exit(if (!ok) duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)

    load_duckdb_sqlite(con)
    if (!is.null(threads) && threads > 1L) {
        duckdb::sql_exec(sprintf("SET threads = %d", as.integer(threads)), conn = con)
    }
    if (isFALSE(preserve_insertion_order)) {
        duckdb::sql_exec("SET preserve_insertion_order = false", conn = con)
    }

    ok <- TRUE
    con
}
# }}}
# with_duckdb_sqlite_session {{{
with_duckdb_sqlite_session <- function(fun, threads = NULL, preserve_insertion_order = TRUE) {
    con <- open_duckdb_sqlite_session(
        threads = threads,
        preserve_insertion_order = preserve_insertion_order
    )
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
# attach_duckdb_sqlite_batch {{{
attach_duckdb_sqlite_batch <- function(con, sqls) {
    norm_paths <- normalizePath(sqls, mustWork = TRUE)
    uniq_paths <- collapse::funique(norm_paths)
    path_idx <- collapse::fmatch(norm_paths, uniq_paths)
    uniq_aliases <- paste0("eplus_sql_", seq_along(uniq_paths))
    attached <- character()

    tryCatch(
        {
            for (k in seq_along(uniq_paths)) {
                alias <- uniq_aliases[[k]]
                path_q <- duckdb::dbQuoteLiteral(con, uniq_paths[[k]])
                duckdb::sql_exec(
                    paste0("ATTACH ", path_q, " AS ", alias, " (TYPE sqlite, READ_ONLY)"),
                    conn = con
                )
                attached <- c(attached, alias)
            }
        },
        error = function(e) {
            detach_duckdb_sqlite_batch(con, attached)
            abort(c(
                "Failed to attach EnergyPlus SQLite output using DuckDB. ",
                "Original DuckDB error: ", conditionMessage(e)
            ), "duckdb_sqlite_attach", parent = e)
        }
    )

    list(
        aliases = uniq_aliases[path_idx],
        uniq_aliases = uniq_aliases,
        path_idx = path_idx
    )
}
# }}}
# detach_duckdb_sqlite_batch {{{
detach_duckdb_sqlite_batch <- function(con, aliases) {
    if (!length(aliases)) return(invisible(TRUE))
    tryCatch(duckdb::sql_exec("USE memory", conn = con), error = function(e) NULL)
    ok <- TRUE
    for (alias in rev(aliases)) {
        res <- tryCatch(
            {
                duckdb::sql_exec(paste0("DETACH ", alias), conn = con)
                TRUE
            },
            error = function(e) FALSE
        )
        if (!res) ok <- FALSE
    }
    invisible(ok)
}
# }}}
# with_duckdb_sqlite_batch {{{
with_duckdb_sqlite_batch <- function(con, sqls, fun) {
    batch <- attach_duckdb_sqlite_batch(con, sqls)
    on.exit(detach_duckdb_sqlite_batch(con, batch$uniq_aliases), add = TRUE)
    fun(con, batch)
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
# split_batch_dt_by_uid {{{
split_batch_dt_by_uid <- function(raw, m) {
    setDT(raw)
    uid <- raw[["__eplusr_uid__"]]
    set(raw, NULL, "__eplusr_uid__", NULL)
    tidy_sql_name(raw)

    if (!nrow(raw)) {
        return(lapply(seq_len(m), function(k) copy(raw)))
    }
    if (m == 1L) return(list(raw))

    out <- vector("list", m)
    g <- collapse::GRP(uid, sort = FALSE, return.groups = TRUE, return.order = FALSE)
    idx_list <- collapse::gsplit(NULL, g)
    grp_ids <- if (is.list(g$groups)) g$groups[[1L]] else g$groups
    for (k in seq_along(grp_ids)) {
        out[[grp_ids[[k]]]] <- collapse::ss(raw, idx_list[[k]], check = FALSE)
    }
    for (u in seq_len(m)) {
        if (is.null(out[[u]])) out[[u]] <- raw[0L]
    }
    out
}
# }}}
# read_sql_table_con {{{
read_sql_table_con <- function(con, table, db_alias = NULL) {
    q_tbl <- duckdb::dbQuoteIdentifier(con, table)
    target <- if (is.null(db_alias)) q_tbl else paste0(db_alias, ".", q_tbl)
    query <- paste0("SELECT * FROM ", target)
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
# read_sql_table_batch_con {{{
read_sql_table_batch_con <- function(con, batch, table) {
    aliases <- batch$uniq_aliases
    m <- length(aliases)
    q_tbl <- duckdb::dbQuoteIdentifier(con, table)
    branches <- sprintf("SELECT %d AS __eplusr_uid__, * FROM %s.%s", seq_len(m), aliases, q_tbl)
    sql_q <- paste(branches, collapse = " UNION ALL ")

    raw <- tryCatch(
        duckdb::sql_query(sql_q, conn = con),
        error = function(e) {
            if (grepl("Table with name .* does not exist", conditionMessage(e))) {
                abort(paste0("no such table: ", table), "sql_table", parent = e)
            }
            # Fallback for heterogeneous column schemas across attached SQLite versions
            return(structure(list(err = e), class = "eplusr_union_fallback"))
        }
    )

    if (inherits(raw, "eplusr_union_fallback")) {
        return(lapply(aliases, function(a) read_sql_table_con(con, table, db_alias = a)))
    }

    split_batch_dt_by_uid(raw, m)
}
# }}}
# list_sql_table_batch_con {{{
list_sql_table_batch_con <- function(con, batch) {
    aliases <- batch$uniq_aliases
    m <- length(aliases)
    in_list <- paste(sprintf("'%s'", aliases), collapse = ",")
    sql_q <- paste0(
        "SELECT database_name, name FROM (",
        "SELECT database_name, table_name AS name FROM duckdb_tables() WHERE database_name IN (", in_list, ") AND NOT internal ",
        "UNION ALL ",
        "SELECT database_name, view_name AS name FROM duckdb_views() WHERE database_name IN (", in_list, ") AND NOT internal",
        ") ORDER BY name"
    )
    raw <- duckdb::sql_query(sql_q, conn = con)
    out <- replicate(m, character(0L), simplify = FALSE)
    if (nrow(raw)) {
        g <- collapse::GRP(raw$database_name, sort = FALSE, return.groups = TRUE, return.order = FALSE)
        idx_list <- collapse::gsplit(NULL, g)
        grp_nms <- if (is.list(g$groups)) g$groups[[1L]] else g$groups
        pos <- collapse::fmatch(grp_nms, aliases)
        for (k in seq_along(pos)) {
            if (!is.na(pos[[k]])) out[[pos[[k]]]] <- raw$name[idx_list[[k]]]
        }
    }
    out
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
# build_tabular_string_dict {{{
build_tabular_string_dict <- function(idx, val) {
    n <- length(idx)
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

    if (!is.integer(idx)) idx <- as.integer(idx)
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
# read_tabular_strings_con {{{
read_tabular_strings_con <- function(con) {
    str_df <- duckdb::sql_query("SELECT StringIndex, Value FROM Strings", conn = con)
    build_tabular_string_dict(str_df$StringIndex, str_df$Value)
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
# decode_tabular_rows {{{
decode_tabular_rows <- function(raw, str_dict, row_idx = NULL) {
    if (is.null(row_idx)) {
        if (!nrow(raw)) return(empty_tabular_data_dt())
        c_rn <- decode_tabular_string_col(raw$ReportNameIndex, str_dict)
        c_rf <- decode_tabular_string_col(raw$ReportForStringIndex, str_dict)
        c_tn <- decode_tabular_string_col(raw$TableNameIndex, str_dict)
        c_cn <- decode_tabular_string_col(raw$ColumnNameIndex, str_dict)
        c_rw <- decode_tabular_string_col(raw$RowNameIndex, str_dict)
        c_un <- decode_tabular_string_col(raw$UnitsIndex, str_dict)
        val <- raw$Value
    } else {
        if (!length(row_idx)) return(empty_tabular_data_dt())
        c_rn <- decode_tabular_string_col(raw$ReportNameIndex[row_idx], str_dict)
        c_rf <- decode_tabular_string_col(raw$ReportForStringIndex[row_idx], str_dict)
        c_tn <- decode_tabular_string_col(raw$TableNameIndex[row_idx], str_dict)
        c_cn <- decode_tabular_string_col(raw$ColumnNameIndex[row_idx], str_dict)
        c_rw <- decode_tabular_string_col(raw$RowNameIndex[row_idx], str_dict)
        c_un <- decode_tabular_string_col(raw$UnitsIndex[row_idx], str_dict)
        val <- raw$Value[row_idx]
    }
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
# build_tabular_filter_clauses {{{
build_tabular_filter_clauses <- function(con, str_dict, filters, reg_prefix = "__eplusr_td_") {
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

    if (!is.null(filters)) {
        active <- names(filter_map)[!vapply(filters[names(filter_map)], is.null, logical(1L))]
        if (length(active)) {
            if (any(lengths(filters[active]) == 0L)) {
                return(list(ok = FALSE, joins = joins, wheres = wheres, registered = registered))
            }
            str_lower <- stri_trans_tolower(str_dict$val)
            for (k in seq_along(active)) {
                fname <- active[[k]]
                pos <- str_lower %iin% filters[[fname]]
                if (!length(pos)) {
                    return(list(ok = FALSE, joins = joins, wheres = wheres, registered = registered))
                }

                flt <- duckdb_build_int_filter(
                    con, "td", filter_map[[fname]], str_dict$idx[pos],
                    reg_name = paste0(reg_prefix, fname),
                    join_alias = paste0("tf", k),
                    allow_in = TRUE
                )
                if (!flt$ok) {
                    return(list(ok = FALSE, joins = joins, wheres = wheres, registered = registered))
                }
                if (length(flt$reg)) registered <- c(registered, flt$reg)
                if (length(flt$join)) joins <- c(joins, flt$join)
                if (length(flt$where)) wheres <- c(wheres, flt$where)
            }
        }
    }

    list(ok = TRUE, joins = joins, wheres = wheres, registered = registered)
}
# }}}
# read_tabular_data_con {{{
read_tabular_data_con <- function(con, filters = NULL) {
    str_dict <- read_tabular_strings_con(con)
    if (!str_dict$n) return(empty_tabular_data_dt())

    registered <- character()
    on.exit(duckdb_unregister_all(con, registered), add = TRUE)

    fc <- build_tabular_filter_clauses(con, str_dict, filters, reg_prefix = "__eplusr_td_")
    if (length(fc$registered)) registered <- c(registered, fc$registered)
    if (!fc$ok) return(empty_tabular_data_dt())

    sql_q <- paste(
        "SELECT td.ReportNameIndex, td.ReportForStringIndex, td.TableNameIndex,",
        "td.ColumnNameIndex, td.RowNameIndex, td.UnitsIndex, td.Value",
        "FROM TabularData AS td",
        if (length(fc$joins)) paste(fc$joins, collapse = " "),
        if (length(fc$wheres)) paste("WHERE", paste(fc$wheres, collapse = " AND ")),
        "ORDER BY td.TabularDataIndex"
    )

    raw <- duckdb::sql_query(sql_q, conn = con)
    decode_tabular_rows(raw, str_dict)
}
# }}}
# read_tabular_data_batch_con {{{
read_tabular_data_batch_con <- function(con, batch, filters = NULL, case_ids = NULL) {
    aliases <- batch$uniq_aliases
    m <- length(aliases)
    n_batch <- length(batch$path_idx)

    str_q <- paste(
        sprintf("SELECT %d AS __eplusr_uid__, StringIndex, Value FROM %s.Strings", seq_len(m), aliases),
        collapse = " UNION ALL "
    )
    raw_str <- duckdb::sql_query(str_q, conn = con)

    str_dicts <- vector("list", m)
    if (nrow(raw_str)) {
        build_sorted_sd <- function(si, sv) {
            if (length(si) > 1L && !anyNA(si) && is.unsorted(si)) {
                o <- collapse::radixorder(si)
                si <- si[o]
                sv <- sv[o]
            }
            build_tabular_string_dict(si, sv)
        }
        if (m == 1L) {
            str_dicts[[1L]] <- build_sorted_sd(raw_str$StringIndex, raw_str$Value)
        } else {
            g_s <- collapse::GRP(raw_str[["__eplusr_uid__"]], sort = FALSE, return.groups = TRUE, return.order = FALSE)
            idx_s <- collapse::gsplit(NULL, g_s)
            grp_s <- if (is.list(g_s$groups)) g_s$groups[[1L]] else g_s$groups
            for (k in seq_along(grp_s)) {
                ri <- idx_s[[k]]
                str_dicts[[grp_s[[k]]]] <- build_sorted_sd(raw_str$StringIndex[ri], raw_str$Value[ri])
            }
        }
    }
    empty_sd <- build_tabular_string_dict(integer(), character())
    for (u in seq_len(m)) {
        if (is.null(str_dicts[[u]])) str_dicts[[u]] <- empty_sd
    }

    registered <- character()
    on.exit(duckdb_unregister_all(con, registered), add = TRUE)

    branches <- character()
    prev_sd <- NULL
    prev_fc <- NULL
    all_same_sd <- TRUE
    sd1 <- str_dicts[[1L]]

    for (u in seq_len(m)) {
        sd <- str_dicts[[u]]
        if (u > 1L && all_same_sd && (!identical(sd$idx, sd1$idx) || !identical(sd$val, sd1$val))) {
            all_same_sd <- FALSE
        }
        if (!sd$n) next

        if (!is.null(prev_sd) && !length(prev_fc$registered) &&
            identical(sd$idx, prev_sd$idx) && identical(sd$val, prev_sd$val)) {
            fc <- prev_fc
        } else {
            fc <- build_tabular_filter_clauses(con, sd, filters, reg_prefix = sprintf("__eplusr_td_%d_", u))
            if (length(fc$registered)) registered <- c(registered, fc$registered)
            prev_sd <- sd
            prev_fc <- fc
        }
        if (!fc$ok) next

        branches <- c(branches, paste(
            sprintf(
                "SELECT %d AS __eplusr_uid__, td.TabularDataIndex, td.ReportNameIndex, td.ReportForStringIndex, td.TableNameIndex, td.ColumnNameIndex, td.RowNameIndex, td.UnitsIndex, td.Value FROM %s.TabularData AS td",
                u, aliases[[u]]
            ),
            if (length(fc$joins)) paste(fc$joins, collapse = " "),
            if (length(fc$wheres)) paste("WHERE", paste(fc$wheres, collapse = " AND "))
        ))
    }

    empty_with_cid <- function() {
        dt <- empty_tabular_data_dt()
        set(dt, NULL, ".eplusr_case_id", integer())
        setcolorder(dt, ".eplusr_case_id")
        dt
    }

    if (!length(branches)) return(empty_with_cid())

    raw_td <- duckdb::sql_query(paste(branches, collapse = " UNION ALL "), conn = con)
    if (!nrow(raw_td)) return(empty_with_cid())

    # Flat single-pass fast path: all unique files share identical Strings and 1:1 batch mapping
    no_dup_paths <- identical(batch$path_idx, seq_len(m)) && n_batch == m
    if (all_same_sd && no_dup_paths) {
        uid <- raw_td[["__eplusr_uid__"]]
        tdi <- raw_td$TabularDataIndex
        # Preserve exact (case, TabularDataIndex) order
        ord <- NULL
        if (length(uid) > 1L) {
            if (is.unsorted(uid)) {
                ord <- collapse::radixorderv(list(uid, tdi))
            } else {
                # Within each contiguous uid block check if TabularDataIndex is unsorted
                n_r <- length(uid)
                same_u <- uid[-1L] == uid[-n_r]
                if (any(same_u & (tdi[-1L] < tdi[-n_r]))) {
                    ord <- collapse::radixorderv(list(uid, tdi))
                }
            }
        }
        if (!is.null(ord)) uid <- uid[ord]

        c_rn <- decode_tabular_string_col(if (is.null(ord)) raw_td$ReportNameIndex else raw_td$ReportNameIndex[ord], sd1)
        c_rf <- decode_tabular_string_col(if (is.null(ord)) raw_td$ReportForStringIndex else raw_td$ReportForStringIndex[ord], sd1)
        c_tn <- decode_tabular_string_col(if (is.null(ord)) raw_td$TableNameIndex else raw_td$TableNameIndex[ord], sd1)
        c_cn <- decode_tabular_string_col(if (is.null(ord)) raw_td$ColumnNameIndex else raw_td$ColumnNameIndex[ord], sd1)
        c_rw <- decode_tabular_string_col(if (is.null(ord)) raw_td$RowNameIndex else raw_td$RowNameIndex[ord], sd1)
        c_un <- decode_tabular_string_col(if (is.null(ord)) raw_td$UnitsIndex else raw_td$UnitsIndex[ord], sd1)
        val <- if (is.null(ord)) raw_td$Value else raw_td$Value[ord]
        if (!is.character(val)) val <- as.character(val)

        dt <- data.table(
            .eplusr_case_id = if (is.null(case_ids)) uid else case_ids[uid],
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
        return(dt)
    }

    uniq_res <- replicate(m, empty_tabular_data_dt(), simplify = FALSE)
    if (m == 1L) {
        tdi <- raw_td$TabularDataIndex
        ord <- if (length(tdi) > 1L && is.unsorted(tdi)) collapse::radixorder(tdi) else NULL
        uniq_res[[1L]] <- decode_tabular_rows(raw_td, str_dicts[[1L]], row_idx = ord)
    } else {
        g_td <- collapse::GRP(raw_td[["__eplusr_uid__"]], sort = FALSE, return.groups = TRUE, return.order = FALSE)
        idx_td <- collapse::gsplit(NULL, g_td)
        grp_td <- if (is.list(g_td$groups)) g_td$groups[[1L]] else g_td$groups
        for (k in seq_along(grp_td)) {
            u <- grp_td[[k]]
            ri <- idx_td[[k]]
            tdi <- raw_td$TabularDataIndex[ri]
            if (length(tdi) > 1L && is.unsorted(tdi)) ri <- ri[collapse::radixorder(tdi)]
            uniq_res[[u]] <- decode_tabular_rows(raw_td, str_dicts[[u]], row_idx = ri)
        }
    }

    dt <- rbindlist(uniq_res[batch$path_idx], idcol = ".eplusr_local_id", fill = FALSE)
    cid <- if (is.null(case_ids)) dt$.eplusr_local_id else case_ids[dt$.eplusr_local_id]
    set(dt, NULL, ".eplusr_case_id", cid)
    set(dt, NULL, ".eplusr_local_id", NULL)
    setcolorder(dt, ".eplusr_case_id")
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

    threads <- sql_batch_threads()
    if (!sql_should_multi_attach(sqls, threads = threads)) {
        return(with_duckdb_sqlite_session(function(con) {
            for (i in seq_along(sqls)) {
                res[[i]] <- with_duckdb_sqlite_file(con, sqls[[i]], list_sql_table_con)
            }
            res
        }))
    }

    batches <- sql_plan_attach_batches(sqls)
    batch_threads <- min(threads, 8L)
    with_duckdb_sqlite_session(function(con) {
        for (b in batches) {
            res[b] <- with_duckdb_sqlite_batch(con, sqls[b], function(con, batch) {
                uniq_res <- list_sql_table_batch_con(con, batch)
                uniq_res[batch$path_idx]
            })
        }
        res
    }, threads = batch_threads)
}
# }}}
# sql_batch_read_table {{{
sql_batch_read_table <- function(sqls, table) {
    res <- stats::setNames(vector("list", length(sqls)), names(sqls))
    if (!length(sqls)) return(res)

    threads <- sql_batch_threads()
    if (!sql_should_multi_attach(sqls, threads = threads)) {
        return(with_duckdb_sqlite_session(function(con) {
            for (i in seq_along(sqls)) {
                res[[i]] <- with_duckdb_sqlite_file(con, sqls[[i]], function(con) {
                    read_sql_table_con(con, table)
                })
            }
            res
        }))
    }

    batches <- sql_plan_attach_batches(sqls)
    batch_threads <- min(threads, 8L)
    with_duckdb_sqlite_session(function(con) {
        for (b in batches) {
            res[b] <- with_duckdb_sqlite_batch(con, sqls[b], function(con, batch) {
                uniq_res <- read_sql_table_batch_con(con, batch, table)
                pidx <- batch$path_idx
                seen <- logical(length(uniq_res))
                out_b <- vector("list", length(pidx))
                for (j in seq_along(pidx)) {
                    u <- pidx[[j]]
                    if (seen[[u]]) {
                        out_b[[j]] <- copy(uniq_res[[u]])
                    } else {
                        seen[[u]] <- TRUE
                        out_b[[j]] <- uniq_res[[u]]
                    }
                }
                out_b
            })
        }
        res
    }, threads = batch_threads)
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
    threads <- sql_batch_threads()

    if (!sql_should_multi_attach(sqls, threads = threads)) {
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
    } else {
        batches <- sql_plan_attach_batches(sqls)
        batch_threads <- min(threads, 8L)
        batch_res <- with_duckdb_sqlite_session(function(con) {
            out <- vector("list", length(batches))
            for (bi in seq_along(batches)) {
                b <- batches[[bi]]
                out[[bi]] <- with_duckdb_sqlite_batch(con, sqls[b], function(con, batch) {
                    read_report_data_batch_con(
                        con,
                        batch = batch,
                        filters = filters,
                        all = all,
                        wide = wide,
                        time_cache = time_cache,
                        case_ids = b
                    )
                })
            }
            out
        }, threads = batch_threads, preserve_insertion_order = FALSE)

        res <- if (length(batch_res) == 1L) {
            batch_res[[1L]]
        } else {
            rbindlist(batch_res, fill = TRUE)
        }
    }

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

    threads <- sql_batch_threads()
    if (!sql_should_multi_attach(sqls, threads = threads)) {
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
    } else {
        batches <- sql_plan_attach_batches(sqls)
        batch_threads <- min(threads, 8L)
        batch_res <- with_duckdb_sqlite_session(function(con) {
            out <- vector("list", length(batches))
            for (bi in seq_along(batches)) {
                b <- batches[[bi]]
                out[[bi]] <- with_duckdb_sqlite_batch(con, sqls[b], function(con, batch) {
                    read_tabular_data_batch_con(con, batch = batch, filters = filters, case_ids = b)
                })
            }
            out
        }, threads = batch_threads, preserve_insertion_order = TRUE)

        dt <- if (length(batch_res) == 1L) {
            batch_res[[1L]]
        } else {
            rbindlist(batch_res, fill = FALSE)
        }
    }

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

    g_tbl <- collapse::GRP(
        list(dt$report_name, dt$report_for, dt$table_name),
        sort = FALSE, return.groups = TRUE, return.order = FALSE
    )
    grps <- g_tbl$groups
    tbl_names <- paste(grps[[1L]], grps[[2L]], grps[[3L]], sep = ".")
    n_tbl <- g_tbl$N.groups

    if (n_tbl == 1L) {
        out <- list(wide_tabular_data(
            dt,
            string_value = string_value,
            case_index = case_index,
            case_name = case_name,
            rn = grps[[1L]][[1L]],
            rf = grps[[2L]][[1L]],
            tn = grps[[3L]][[1L]]
        ))
        return(setattr(out, "names", tbl_names))
    }

    idx_list <- collapse::gsplit(NULL, g_tbl)
    out <- vector("list", n_tbl)
    for (k in seq_len(n_tbl)) {
        out[[k]] <- wide_tabular_data(
            dt,
            string_value = string_value,
            case_index = case_index,
            case_name = case_name,
            idx = idx_list[[k]],
            rn = grps[[1L]][[k]],
            rf = grps[[2L]][[k]],
            tn = grps[[3L]][[k]]
        )
    }
    setattr(out, "names", tbl_names)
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
                               case_index = NULL, case_name = NULL,
                               idx = NULL, rn = NULL, rf = NULL, tn = NULL) {
    col_nm <- if (is.null(idx)) dt$column_name else dt$column_name[idx]
    row_nm <- if (is.null(idx)) dt$row_name else dt$row_name[idx]

    # retain original column order
    cols <- collapse::funique(col_nm)

    # get numeric columns
    cols_num <- if (!string_value) {
        is_num_v <- if (is.null(idx)) dt$is_num else dt$is_num[idx]
        collapse::funique(col_nm[collapse::whichv(is_num_v, TRUE)])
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
    can_fast_pivot <- !anyNA(cols) && all(nzchar(cols)) && !any(cols %chin% reserved) && !anyNA(row_nm)
    row_idx <- NULL
    cid_v <- NULL
    idx_v <- NULL
    case_v <- NULL
    if (can_fast_pivot) {
        row_idx <- if (is.null(idx)) dt$row_index else dt$row_index[idx]
        if (has_cid) {
            cid_v <- if (is.null(idx)) dt$.eplusr_case_id else dt$.eplusr_case_id[idx]
            dup_keys <- list(cid_v, row_idx, row_nm, col_nm)
        } else {
            if (has_idx_col) idx_v <- if (is.null(idx)) dt$index else dt$index[idx]
            if (has_case_col) case_v <- if (is.null(idx)) dt$case else dt$case[idx]
            dup_keys <- c(
                if (has_idx_col) list(idx_v),
                if (has_case_col) list(case_v),
                list(row_idx, row_nm, col_nm)
            )
        }
        if (collapse::any_duplicated(dup_keys)) can_fast_pivot <- FALSE
    }

    if (can_fast_pivot) {
        if (is.null(rn)) rn <- if (is.null(idx)) dt$report_name[[1L]] else dt$report_name[[idx[[1L]]]]
        if (is.null(rf)) rf <- if (is.null(idx)) dt$report_for[[1L]] else dt$report_for[[idx[[1L]]]]
        if (is.null(tn)) tn <- if (is.null(idx)) dt$table_name[[1L]] else dt$table_name[[idx[[1L]]]]

        if (has_cid) {
            ids <- c(".eplusr_case_id", "row_index", "row_name")
            need_idx <- is.null(case_index) && has_idx_col
            need_case <- is.null(case_name) && has_case_col
            if (need_idx || need_case) {
                cid_pos <- collapse::fmatch(seq_len(collapse::fmax(cid_v)), cid_v)
                if (need_idx) {
                    case_index <- if (is.null(idx)) dt$index[cid_pos] else dt$index[idx[cid_pos]]
                }
                if (need_case) {
                    case_name <- if (is.null(idx)) dt$case[cid_pos] else dt$case[idx[cid_pos]]
                }
            }
            piv_cols <- list(
                .eplusr_case_id = cid_v,
                row_index = row_idx,
                row_name = row_nm,
                column_name = col_nm,
                value = if (is.null(idx)) dt$value else dt$value[idx]
            )
        } else {
            lead_id <- c("index"[has_idx_col], "case"[has_case_col])
            ids <- c(lead_id, "row_index", "row_name")
            piv_cols <- c(
                if (has_idx_col) list(index = idx_v),
                if (has_case_col) list(case = case_v),
                list(
                    row_index = row_idx,
                    row_name = row_nm,
                    column_name = col_nm,
                    value = if (is.null(idx)) dt$value else dt$value[idx]
                )
            )
        }

        piv_df <- structure(
            piv_cols,
            class = "data.frame",
            row.names = c(NA_integer_, -length(col_nm))
        )

        w <- collapse::pivot(
            piv_df,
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
        sub_dt <- if (is.null(idx)) dt else collapse::ss(dt, idx, check = FALSE)
        if (has_cid) {
            cid <- sub_dt$.eplusr_case_id
            if (!is.null(case_name) && !has_case_col) set(sub_dt, NULL, "case", case_name[cid])
            if (!is.null(case_index) && !has_idx_col) set(sub_dt, NULL, "index", case_index[cid])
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
        dt <- data.table::dcast.data.table(sub_dt, stats::as.formula(fml), value.var = "value")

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
# report_data_dict_spec {{{
report_data_dict_spec <- function(all = FALSE, wide = FALSE) {
    if (all && !wide) {
        list(
            sel_cols = "d.*",
            empty_dict = function() {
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
        )
    } else if (wide) {
        list(
            sel_cols = "d.ReportDataDictionaryIndex, d.IsMeter, d.KeyValue, d.Name, d.ReportingFrequency, d.Units",
            empty_dict = function() {
                data.table(
                    report_data_dictionary_index = integer(),
                    is_meter = integer(),
                    key_value = character(),
                    name = character(),
                    reporting_frequency = character(),
                    units = character()
                )
            }
        )
    } else {
        list(
            sel_cols = "d.ReportDataDictionaryIndex, d.KeyValue, d.Name, d.Units",
            empty_dict = function() {
                data.table(
                    report_data_dictionary_index = integer(),
                    key_value = character(),
                    name = character(),
                    units = character()
                )
            }
        )
    }
}
# }}}
# build_report_data_dict_clauses {{{
build_report_data_dict_clauses <- function(con, filters) {
    has_kv_df <- !is.null(filters$kv_df)
    has_kv <- !is.null(filters$key_value_lower)
    has_nm <- !is.null(filters$name_lower)

    if (!has_kv_df && !has_kv && !has_nm) {
        return(list(mode = "all", joins = character(), wheres = character(), registered = character()))
    }

    if ((has_kv_df && !nrow(filters$kv_df)) ||
        (has_kv && !length(filters$key_value_lower)) ||
        (has_nm && !length(filters$name_lower))) {
        return(list(mode = "empty", joins = character(), wheres = character(), registered = character()))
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
        return(list(mode = "r_filter", joins = character(), wheres = character(), registered = character()))
    }

    joins <- character()
    wheres <- character()
    registered <- character()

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

    list(mode = "push", joins = joins, wheres = wheres, registered = registered)
}
# }}}
# query_report_data_dict_con {{{
query_report_data_dict_con <- function(con, filters, all = FALSE, wide = FALSE) {
    spec <- report_data_dict_spec(all = all, wide = wide)
    sel_cols <- spec$sel_cols

    registered <- character()
    on.exit(duckdb_unregister_all(con, registered), add = TRUE)

    dc <- build_report_data_dict_clauses(con, filters)
    if (length(dc$registered)) registered <- c(registered, dc$registered)

    if (identical(dc$mode, "all")) {
        q <- paste0("SELECT ", sel_cols, " FROM ReportDataDictionary AS d ORDER BY d.ReportDataDictionaryIndex")
        dict <- tidy_sql_name(get_sql_query_con(con, q))
        setattr(dict, "filtered", FALSE)
        return(dict)
    }

    if (identical(dc$mode, "empty")) {
        dict <- spec$empty_dict()
        setattr(dict, "filtered", TRUE)
        return(dict)
    }

    if (identical(dc$mode, "r_filter")) {
        q <- paste0("SELECT ", sel_cols, " FROM ReportDataDictionary AS d")
        dict <- tidy_sql_name(get_sql_query_con(con, q))
        return(subset_sql_report_data_dict(
            dict,
            kv_df = filters$kv_df,
            key_value_lower = filters$key_value_lower,
            name_lower = filters$name_lower
        ))
    }

    sql_q <- paste(
        paste0("SELECT ", sel_cols, " FROM ReportDataDictionary AS d"),
        if (length(dc$joins)) paste(dc$joins, collapse = " "),
        if (length(dc$wheres)) paste("WHERE", paste(dc$wheres, collapse = " AND ")),
        "ORDER BY d.ReportDataDictionaryIndex"
    )

    dict <- tidy_sql_name(get_sql_query_con(con, sql_q))
    setattr(dict, "filtered", TRUE)
    dict
}
# }}}
# query_report_data_dict_batch_con {{{
query_report_data_dict_batch_con <- function(con, batch, filters, all = FALSE, wide = FALSE) {
    spec <- report_data_dict_spec(all = all, wide = wide)
    sel_cols <- spec$sel_cols
    aliases <- batch$uniq_aliases
    m <- length(aliases)

    registered <- character()
    on.exit(duckdb_unregister_all(con, registered), add = TRUE)

    dc <- build_report_data_dict_clauses(con, filters)
    if (length(dc$registered)) registered <- c(registered, dc$registered)

    if (identical(dc$mode, "empty")) {
        return(lapply(seq_len(m), function(k) {
            d <- spec$empty_dict()
            setattr(d, "filtered", TRUE)
            d
        }))
    }

    join_sql <- if (length(dc$joins)) paste(dc$joins, collapse = " ") else ""
    where_sql <- if (length(dc$wheres)) paste("WHERE", paste(dc$wheres, collapse = " AND ")) else ""

    if (length(dc$joins)) {
        # Apply registered SEMI JOIN once outside UNION ALL to avoid DuckDB CSE
        # collapsing distinct attached SQLite tables that join the same temp table.
        inner_q <- paste(
            sprintf("SELECT %d AS __eplusr_uid__, %s FROM %s.ReportDataDictionary AS d", seq_len(m), sel_cols, aliases),
            collapse = " UNION ALL "
        )
        sql_q <- paste("SELECT d.* FROM (", inner_q, ") AS d", join_sql, where_sql)
    } else {
        branches <- paste(
            sprintf("SELECT %d AS __eplusr_uid__, %s FROM %s.ReportDataDictionary AS d", seq_len(m), sel_cols, aliases),
            where_sql
        )
        sql_q <- paste(branches, collapse = " UNION ALL ")
    }
    raw <- duckdb::sql_query(sql_q, conn = con)
    dicts <- split_batch_dt_by_uid(raw, m)

    if (identical(dc$mode, "r_filter")) {
        for (u in seq_len(m)) {
            dicts[[u]] <- subset_sql_report_data_dict(
                dicts[[u]],
                kv_df = filters$kv_df,
                key_value_lower = filters$key_value_lower,
                name_lower = filters$name_lower
            )
        }
        return(dicts)
    }

    filtered_flag <- !identical(dc$mode, "all")
    for (u in seq_len(m)) {
        d <- dicts[[u]]
        if (nrow(d) > 1L && is.unsorted(d$report_data_dictionary_index)) {
            setorderv(d, "report_data_dictionary_index")
        }
        setattr(d, "filtered", filtered_flag)
    }
    dicts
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

    n_wt <- nrow(wt)
    if (!n_wt) {
        return(list(
            time = wt,
            time_uniq = wt,
            time_uniq_sorted = wt,
            time_to_row = integer(),
            dense_time_idx = FALSE
        ))
    }

    has_dup <- collapse::any_duplicated(list(wt$environment_period_index, wt$datetime))
    wt_uniq <- if (has_dup) {
        unique(wt, by = c("environment_period_index", "datetime"))
    } else {
        wt
    }

    ord <- collapse::radixorderv(
        list(wt_uniq$environment_period_index, wt_uniq$datetime),
        na.last = FALSE
    )
    is_sorted <- isTRUE(attr(ord, "sorted"))
    wt_uniq_sorted <- if (is_sorted) wt_uniq else collapse::ss(wt_uniq, ord, check = FALSE)

    if (!has_dup && is_sorted) {
        time_to_row <- seq_len(n_wt)
    } else if (!has_dup) {
        time_to_row <- integer(n_wt)
        time_to_row[ord] <- seq_len(n_wt)
    } else {
        time_to_row <- collapse::fmatch(
            list(wt$environment_period_index, wt$datetime),
            list(wt_uniq_sorted$environment_period_index, wt_uniq_sorted$datetime),
            overid = 2L
        )
    }

    ti <- wt$time_index
    dense_time_idx <- !anyNA(ti) && ti[[1L]] == 1L && ti[[n_wt]] == n_wt &&
        !collapse::any_duplicated(ti)

    list(
        time = wt,
        time_uniq = wt_uniq,
        time_uniq_sorted = wt_uniq_sorted,
        time_to_row = time_to_row,
        dense_time_idx = dense_time_idx
    )
}
# }}}
# resolve_sql_time_grid {{{
resolve_sql_time_grid <- function(env, time, filters, wide = FALSE, time_cache = NULL) {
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
        return(list(
            time = time,
            subset_time = subset_time,
            wide_bundle = wide_bundle,
            has_invalid_dt = FALSE
        ))
    }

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
    has_invalid_dt <- isTRUE(attr(time, "has_invalid_dt"))

    if (wide) {
        wide_bundle <- build_wide_sql_time(
            time,
            dt_cache = if (!is.null(time_cache)) time_cache$dt else NULL
        )
    }

    if (!is.null(time_cache) && !has_invalid_dt) {
        entry <- new.env(parent = emptyenv())
        entry$raw_time_cols <- raw_time_cols
        entry$raw_env_cols <- raw_env_cols
        entry$time <- time
        entry$subset_time <- subset_time
        entry$wide_bundle <- wide_bundle
        time_cache$grid[[grid_key]] <- c(time_cache$grid[[grid_key]], list(entry))
    }

    list(
        time = time,
        subset_time = subset_time,
        wide_bundle = wide_bundle,
        has_invalid_dt = has_invalid_dt
    )
}
# }}}
# finalize_report_data_wide {{{
finalize_report_data_wide <- function(data, dict, wide_bundle, all = FALSE) {
    wide_time <- wide_bundle$time
    wide_time_uniq <- wide_bundle$time_uniq

    time_cols <- if (!all) {
        "Date/Time"
    } else {
        c("environment_period_index", "environment_name", "simulation_days",
            "datetime", "month", "day", "hour", "minute", "day_type", "Date/Time")
    }

    n_rows <- nrow(data)
    if (!n_rows) {
        return(collapse::ss(wide_time_uniq, integer(0L), time_cols, check = FALSE))
    }

    wt_sorted <- wide_bundle$time_uniq_sorted
    n_wt <- nrow(wide_time)
    n_t_all <- nrow(wt_sorted)
    n_d_all <- nrow(dict)

    can_grid <- n_wt > 0L && n_t_all > 0L && n_d_all > 0L
    if (can_grid) {
        ti <- data$time_index
        if (!is.integer(ti)) ti <- as.integer(ti)
        if (wide_bundle$dense_time_idx && !anyNA(ti) &&
            collapse::fmin(ti, na.rm = FALSE) >= 1L &&
            collapse::fmax(ti, na.rm = FALSE) <= n_wt) {
            wt_idx <- ti
        } else {
            wt_idx <- collapse::fmatch(ti, wide_time$time_index, nomatch = NA_integer_)
            if (anyNA(ti)) wt_idx[is.na(ti)] <- NA_integer_
        }
        if (anyNA(wt_idx)) can_grid <- FALSE
    }

    if (can_grid) {
        di <- data$report_data_dictionary_index
        if (!is.integer(di)) di <- as.integer(di)
        d_idx_all <- dict$report_data_dictionary_index
        dense_d <- !anyNA(d_idx_all) && d_idx_all[[1L]] == 1L && d_idx_all[[n_d_all]] == n_d_all &&
            !collapse::any_duplicated(d_idx_all)
        if (dense_d && !anyNA(di) &&
            collapse::fmin(di, na.rm = FALSE) >= 1L &&
            collapse::fmax(di, na.rm = FALSE) <= n_d_all) {
            d_pos <- di
        } else {
            d_pos <- collapse::fmatch(di, d_idx_all, nomatch = NA_integer_)
            if (anyNA(di)) d_pos[is.na(di)] <- NA_integer_
        }
        if (anyNA(d_pos)) can_grid <- FALSE
    }

    if (can_grid) {
        t_pos <- wide_bundle$time_to_row[wt_idx]

        t_seen <- logical(n_t_all)
        t_seen[t_pos] <- TRUE
        t_keep <- collapse::whichv(t_seen, TRUE)
        n_t <- length(t_keep)
        if (n_t < n_t_all) {
            t_map <- integer(n_t_all)
            t_map[t_keep] <- seq_len(n_t)
            t_pos <- t_map[t_pos]
        }

        d_seen <- logical(n_d_all)
        d_seen[d_pos] <- TRUE
        d_keep <- collapse::whichv(d_seen, TRUE)
        n_d <- length(d_keep)
        if (n_d < n_d_all) {
            d_map <- integer(n_d_all)
            d_map[d_keep] <- seq_len(n_d)
            d_pos <- d_map[d_pos]
        }

        vals <- data$value
        na_val <- if (is.double(vals)) NA_real_ else vals[NA_integer_]
        if (n_d == 1L) {
            t_list <- list(t_pos)
            v_list <- list(vals)
        } else {
            g_d <- collapse::GRP(d_pos, sort = TRUE, return.groups = FALSE, return.order = FALSE)
            t_list <- collapse::gsplit(t_pos, g_d)
            v_list <- collapse::gsplit(vals, g_d)
        }

        cols_out <- vector("list", n_d)
        seq_t <- seq_len(n_t)
        has_dup_cell <- FALSE
        for (j in seq_len(n_d)) {
            tp <- t_list[[j]]
            len_tp <- length(tp)
            if (len_tp > n_t) {
                has_dup_cell <- TRUE
                break
            }
            if (len_tp == n_t && identical(tp, seq_t)) {
                cols_out[[j]] <- v_list[[j]]
            } else {
                if (len_tp == n_t) {
                    col_seen <- logical(n_t)
                    col_seen[tp] <- TRUE
                    if (!all(col_seen)) {
                        has_dup_cell <- TRUE
                        break
                    }
                } else if (collapse::any_duplicated(tp)) {
                    has_dup_cell <- TRUE
                    break
                }
                col_v <- rep.int(na_val, n_t)
                col_v[tp] <- v_list[[j]]
                cols_out[[j]] <- col_v
            }
        }

        if (!has_dup_cell) {
            lead_list <- if (n_t == n_t_all) {
                lapply(time_cols, function(col) .subset2(wt_sorted, col))
            } else {
                lapply(time_cols, function(col) .subset2(wt_sorted, col)[t_keep])
            }
            names(lead_list) <- time_cols

            dict_sub <- add_csv_variable(collapse::ss(dict, d_keep, check = FALSE))
            names(cols_out) <- dict_sub$Variable

            return(data.table::setDT(c(lead_list, cols_out)))
        }
    }

    # Safe fallback to legacy dcast.data.table on duplicate (time, variable) cells or unmapped keys
    setorderv(data, "time_index")
    add_joined_cols(wide_time, data, "time_index", c("environment_period_index", "datetime"), unique_key = TRUE)

    data <- dcast.data.table(data, environment_period_index + datetime ~ report_data_dictionary_index, value.var = "value")
    add_joined_cols(wide_time_uniq, data, c("environment_period_index", "datetime"), "time_index", unique_key = TRUE)
    set(data, NULL, c("environment_period_index", "datetime"), NULL)

    dict_csv <- add_csv_variable(copy(dict))
    cols <- setdiff(names(data), "time_index")
    setnames(data, cols, dict_csv$Variable[collapse::fmatch(as.integer(cols), dict_csv$report_data_dictionary_index)])

    add_joined_cols(wide_time_uniq, data, "time_index", time_cols, unique_key = TRUE)
    setcolorder(data, time_cols)
    set(data, NULL, "time_index", NULL)
    data
}
# }}}
# finalize_report_data {{{
finalize_report_data <- function(data, time, dict, wide_bundle = NULL, all = FALSE, wide = FALSE) {
    if (wide) {
        return(finalize_report_data_wide(data, dict = dict, wide_bundle = wide_bundle, all = all))
    }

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

    if (nrow(data) > 1L) {
        setorderv(data, c("report_data_dictionary_index", "time_index"))
    }

    # Fast direct index lookup when time_index / dict_index are dense 1..N
    map_int_key <- function(keys, ref) {
        n_k <- length(keys)
        n_r <- length(ref)
        if (!n_k) return(integer())
        if (n_r > 0L && !anyNA(ref) && ref[[1L]] == 1L && ref[[n_r]] == n_r &&
            !collapse::any_duplicated(ref) && !anyNA(keys)) {
            if (collapse::fmin(keys, na.rm = FALSE) >= 1L &&
                collapse::fmax(keys, na.rm = FALSE) <= n_r) {
                return(keys)
            }
        }
        collapse::fmatch(keys, ref)
    }

    t_idx <- map_int_key(data$time_index, time$time_index)
    d_idx <- map_int_key(data$report_data_dictionary_index, dict$report_data_dictionary_index)

    out_cols <- c(
        lapply(cols_time, function(col) .subset2(time, col)[t_idx]),
        lapply(cols_dict, function(col) .subset2(dict, col)[d_idx]),
        list(data$value)
    )
    names(out_cols) <- c(cols_time, cols_dict, "value")
    data.table::setDT(out_cols)
}
# }}}
# read_report_data_batch_con {{{
read_report_data_batch_con <- function(con, batch, filters, all = FALSE, wide = FALSE,
                                        time_cache = NULL, case_ids = NULL) {
    aliases <- batch$uniq_aliases
    m <- length(aliases)
    n_batch <- length(batch$path_idx)

    dicts <- query_report_data_dict_batch_con(con, batch, filters = filters, all = all, wide = wide)
    envs <- read_sql_table_batch_con(con, batch, "EnvironmentPeriods")
    times <- read_sql_table_batch_con(con, batch, "Time")

    for (u in seq_len(m)) {
        if (nrow(envs[[u]]) > 1L && is.unsorted(envs[[u]]$environment_period_index)) {
            setorderv(envs[[u]], "environment_period_index")
        }
        if (nrow(times[[u]]) > 1L && is.unsorted(times[[u]]$time_index)) {
            setorderv(times[[u]], "time_index")
        }
    }

    tgrids <- vector("list", m)
    for (u in seq_len(m)) {
        tgrids[[u]] <- resolve_sql_time_grid(
            env = envs[[u]],
            time = times[[u]],
            filters = filters,
            wide = wide,
            time_cache = time_cache
        )
    }

    # Ensure invalid-datetime warnings fire for every affected case even when
    # duplicate file paths are deduplicated within a batch.
    seen_u <- logical(m)
    for (j in seq_along(batch$path_idx)) {
        u <- batch$path_idx[[j]]
        if (seen_u[[u]] && isTRUE(tgrids[[u]]$has_invalid_dt)) {
            resolve_sql_time_grid(
                env = copy(envs[[u]]),
                time = copy(times[[u]]),
                filters = filters,
                wide = FALSE,
                time_cache = NULL
            )
        }
        seen_u[[u]] <- TRUE
    }

    rd_reg <- character()
    on.exit(duckdb_unregister_all(con, rd_reg), add = TRUE)

    branches <- character()
    last_time_idx <- NULL
    last_time_flt <- NULL
    last_dict_idx <- NULL
    last_dict_flt <- NULL

    for (u in seq_len(m)) {
        dict_u <- dicts[[u]]
        tg_u <- tgrids[[u]]
        time_u <- tg_u$time
        subset_time_u <- tg_u$subset_time
        subset_var_u <- isTRUE(attr(dict_u, "filtered"))

        if ((subset_time_u && !nrow(time_u)) || (subset_var_u && !nrow(dict_u))) next

        joins <- character()
        wheres <- character()
        ok <- TRUE

        if (subset_time_u) {
            t_idx <- time_u$time_index
            if (!is.null(last_time_idx) && !length(last_time_flt$reg) && identical(t_idx, last_time_idx)) {
                flt <- last_time_flt
            } else {
                flt <- duckdb_build_int_filter(
                    con, "rd", "TimeIndex", t_idx,
                    reg_name = sprintf("__eplusr_time_idx_%d", u),
                    join_alias = "tf",
                    allow_in = FALSE
                )
                if (length(flt$reg)) rd_reg <- c(rd_reg, flt$reg)
                last_time_idx <- t_idx
                last_time_flt <- flt
            }
            if (!flt$ok) {
                ok <- FALSE
            } else {
                if (length(flt$join)) joins <- c(joins, flt$join)
                if (length(flt$where)) wheres <- c(wheres, flt$where)
            }
        }

        if (ok && subset_var_u) {
            d_idx <- dict_u$report_data_dictionary_index
            if (!is.null(last_dict_idx) && !length(last_dict_flt$reg) && identical(d_idx, last_dict_idx)) {
                flt <- last_dict_flt
            } else {
                flt <- duckdb_build_int_filter(
                    con, "rd", "ReportDataDictionaryIndex", d_idx,
                    reg_name = sprintf("__eplusr_dict_idx_%d", u),
                    join_alias = "df",
                    allow_in = FALSE
                )
                if (length(flt$reg)) rd_reg <- c(rd_reg, flt$reg)
                last_dict_idx <- d_idx
                last_dict_flt <- flt
            }
            if (!flt$ok) {
                ok <- FALSE
            } else {
                if (length(flt$join)) joins <- c(joins, flt$join)
                if (length(flt$where)) wheres <- c(wheres, flt$where)
            }
        }

        if (!ok) next

        branches <- c(branches, paste(
            sprintf("SELECT %d AS __eplusr_uid__, rd.TimeIndex, rd.ReportDataDictionaryIndex, rd.Value FROM %s.ReportData AS rd", u, aliases[[u]]),
            if (length(joins)) paste(joins, collapse = " "),
            if (length(wheres)) paste("WHERE", paste(wheres, collapse = " AND "))
        ))
    }

    empty_rd <- function() {
        data.table(
            time_index = integer(),
            report_data_dictionary_index = integer(),
            value = numeric()
        )
    }

    raw_rd <- NULL
    if (length(branches)) {
        raw_rd <- duckdb::sql_query(paste(branches, collapse = " UNION ALL "), conn = con)
    }

    # Flat single-pass fast path for long format when all unique files in batch share
    # identical time & dict tables and 1:1 batch mapping (eliminates split + rbindlist copies).
    no_dup_paths <- identical(batch$path_idx, seq_len(m)) && n_batch == m
    if (!wide && no_dup_paths && !is.null(raw_rd) && nrow(raw_rd)) {
        time1 <- tgrids[[1L]]$time
        dict1 <- dicts[[1L]]
        same_meta <- TRUE
        if (m > 1L) {
            dict1_cols <- as.list(dict1)
            for (u in 2L:m) {
                if (!identical(tgrids[[u]]$time, time1) ||
                    !sql_dt_cols_identical(dict1_cols, dicts[[u]])) {
                    same_meta <- FALSE
                    break
                }
            }
        }
        if (same_meta) {
            setDT(raw_rd)
            if (nrow(raw_rd) > 1L) {
                setorderv(raw_rd, c("__eplusr_uid__", "ReportDataDictionaryIndex", "TimeIndex"))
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

            map_int_key <- function(keys, ref) {
                n_r <- length(ref)
                if (n_r > 0L && !anyNA(ref) && ref[[1L]] == 1L && ref[[n_r]] == n_r &&
                    !collapse::any_duplicated(ref) && !anyNA(keys)) {
                    if (collapse::fmin(keys, na.rm = FALSE) >= 1L &&
                        collapse::fmax(keys, na.rm = FALSE) <= n_r) {
                        return(keys)
                    }
                }
                collapse::fmatch(keys, ref)
            }

            t_idx <- map_int_key(raw_rd$TimeIndex, time1$time_index)
            d_idx <- map_int_key(raw_rd$ReportDataDictionaryIndex, dict1$report_data_dictionary_index)
            uid <- raw_rd[["__eplusr_uid__"]]

            out_cols <- c(
                list(if (is.null(case_ids)) uid else case_ids[uid]),
                lapply(cols_time, function(col) .subset2(time1, col)[t_idx]),
                lapply(cols_dict, function(col) .subset2(dict1, col)[d_idx]),
                list(raw_rd$Value)
            )
            names(out_cols) <- c(".eplusr_case_id", cols_time, cols_dict, "value")
            return(data.table::setDT(out_cols))
        }
    }

    rd_per_u <- vector("list", m)
    if (!is.null(raw_rd) && nrow(raw_rd)) {
        if (m == 1L) {
            setDT(raw_rd)
            set(raw_rd, NULL, "__eplusr_uid__", NULL)
            tidy_sql_name(raw_rd)
            rd_per_u[[1L]] <- raw_rd
        } else {
            rd_per_u <- split_batch_dt_by_uid(raw_rd, m)
        }
    }

    uniq_res <- vector("list", m)
    for (u in seq_len(m)) {
        data_u <- if (is.null(rd_per_u[[u]])) empty_rd() else rd_per_u[[u]]
        uniq_res[[u]] <- finalize_report_data(
            data_u,
            time = tgrids[[u]]$time,
            dict = dicts[[u]],
            wide_bundle = tgrids[[u]]$wide_bundle,
            all = all,
            wide = wide
        )
    }

    res <- rbindlist(uniq_res[batch$path_idx], idcol = ".eplusr_local_id", fill = TRUE)
    cid <- if (is.null(case_ids)) res$.eplusr_local_id else case_ids[res$.eplusr_local_id]
    set(res, NULL, ".eplusr_case_id", cid)
    set(res, NULL, ".eplusr_local_id", NULL)
    setcolorder(res, ".eplusr_case_id")
    res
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

    tg <- resolve_sql_time_grid(
        env = env,
        time = time,
        filters = filters,
        wide = wide,
        time_cache = time_cache
    )
    time <- tg$time
    subset_time <- tg$subset_time
    wide_bundle <- tg$wide_bundle
    subset_var <- isTRUE(attr(dict, "filtered"))

    data <- query_report_data_con(
        con,
        time_idx = if (subset_time) time$time_index else NULL,
        dict_idx = if (subset_var) dict$report_data_dictionary_index else NULL
    )

    finalize_report_data(
        data,
        time = time,
        dict = dict,
        wide_bundle = wide_bundle,
        all = all,
        wide = wide
    )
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
