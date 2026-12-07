#' @importFrom cli cat_bullet cat_line cat_rule rule symbol
#' @importFrom checkmate assert_names check_integerish
#' @importFrom checkmate assert_character assert_integerish check_character
#' @importFrom data.table copy data.table dcast rbindlist
#' @importFrom data.table setattr setcolorder setnames setorder setorderv
#' @importFrom stringi stri_locate_first_regex stri_replace_first_regex "stri_sub<-"
#' @importFrom stringi stri_subset_regex stri_match_first_regex stri_rand_strings
#' @include parse.R
NULL

# COMMON
# recognize_input {{{
recognize_input <- function(input, type = "class", underscore = FALSE, lower = FALSE) {
    if (underscore && lower) stop("underscore and lower cannot all be TRUE.")
    input <- assert_valid_type(input, name = type)

    # store the original input
    ori <- input

    if (is.integer(input)) {
        col_on <- paste0(type, "_id")
        col_key <- paste0(type, " index")
    } else {
        if (type == "class") {
            input <- lower_name(input)
            col_on <- "class_name_us"
        } else if (underscore) {
            input <- underscore_name(input)
            col_on <- paste0(type, "_name_us")
            # always trans to lower case for field names
            if (type == "field") {
                input <- stri_trans_tolower(input)
            }
        } else if (lower) {
            input <- stri_trans_tolower(input)
            col_on <- paste0(type, "_name_lower")
        } else {
            col_on <- paste0(type, "_name")
        }
        col_key <- paste0(type, " name")
    }

    dt_in <- data.table(input = input, rleid = seq_along(input), original = ori)
    setnames(dt_in, "input", col_on)

    # make sure the first column is the column used for joinning
    setcolorder(dt_in, c(col_on, setdiff(names(dt_in), col_on)))

    dt_in
}
# }}}
# join_from_input {{{
join_from_input <- function(dt, input, check = "group_id", allow.cartesian = TRUE) {
    col_on <- names(input)[[1L]]

    res <- dt[input, on = col_on, allow.cartesian = allow.cartesian]

    if (length(check)) check_bad_key(res, check, col_on)

    if (has_names(res, "original")) on.exit(set(res, NULL, "original", NULL), add = TRUE)

    setcolorder(res, "rleid")
    res
}
# }}}
# check_bad_key {{{
check_bad_key <- function(res, col_check, col_on, context = NULL) {
    if (anyNA(res[[col_check]])) {
        if (has_names(res, "original")) {
            invld_cls <- res[is.na(get(col_check))][["original"]]
        } else {
            invld_cls <- res[is.na(get(col_check))][[col_on]]
        }
        if (stri_endswith_fixed(col_on, "id")) {
            if (stri_startswith_fixed(col_on, "object")) {
                col_key <- "ID"
            } else {
                col_key <- "index"
            }
        } else {
            col_key <- "name"
        }
        col_key <- paste(stri_replace_first_regex(col_on, "_.*", ""), col_key)
        if (length(context) > 1L) {
            if (length(context) != length(invld_cls)) {
                stop("Internal error: The length of context should be 1 or equal to the length of invalid keys")
            }
            context <- context[[1L]]
        }
        abort_bad_key(col_key, invld_cls, context = context)
    }
    res
}
# }}}
# add_joined_cols {{{
add_joined_cols <- function(base, dt, on, cols, unique_key = FALSE) {
    on_nm <- names(on)
    on_dt <- if (is.null(on_nm)) on else ifelse(nzchar(on_nm), on_nm, unname(on))
    col_nm <- names(cols)
    nm <- if (is.null(col_nm)) cols else ifelse(nzchar(col_nm), col_nm, unname(cols))
    on <- unname(on)
    cols <- unname(cols)

    if (length(on) == 1L) {
        base_key <- .subset2(base, on)
        if (isTRUE(unique_key) || !collapse::any_duplicated(base_key)) {
            idx <- collapse::fmatch(.subset2(dt, on_dt), base_key)
            val <- if (length(cols) == 1L) {
                v <- .subset2(base, cols)[idx]
                if (is.list(v)) list(v) else v
            } else {
                lapply(cols, function(col) .subset2(base, col)[idx])
            }
            set(dt, NULL, nm, val)
            return(dt)
        }
        set(dt, NULL, nm, base[J(.subset2(dt, on_dt)), on = on, .SD, .SDcols = cols])
        return(dt)
    }

    base_keys <- lapply(on, function(col) .subset2(base, col))
    if (isTRUE(unique_key) || !collapse::any_duplicated(base_keys)) {
        dt_keys <- lapply(on_dt, function(col) .subset2(dt, col))
        idx <- collapse::fmatch(dt_keys, base_keys)
        val <- if (length(cols) == 1L) {
            v <- .subset2(base, cols)[idx]
            if (is.list(v)) list(v) else v
        } else {
            lapply(cols, function(col) .subset2(base, col)[idx])
        }
        set(dt, NULL, nm, val)
        return(dt)
    }

    on_join <- stats::setNames(on_dt, on)
    set(dt, NULL, nm, base[fast_subset(dt, on_dt), on = on_join, .SD, .SDcols = cols])
    dt
}
# }}}
# del_redundant_cols {{{
del_redundant_cols <- function(base, dt, col_on = names(dt)[[1L]]) {
    col_del <- setdiff(intersect(names(dt), names(base)), col_on)
    if (length(col_del)) set(dt, NULL, col_del, NULL)
    dt
}
# }}}
# keep_same_cols {{{
keep_same_cols <- function(base, dt) {
    col_del <- setdiff(names(dt), intersect(names(dt), names(base)))
    if (length(col_del)) set(dt, NULL, col_del, NULL)
    setcolorder(dt, names(base))
    dt
}
# }}}

# LOG
# log_ensure_order_rank {{{
log_ensure_order_rank <- function(log) {
    if (is.null(log$order)) return(invisible(log))

    if (!has_names(log$order, "object_rank")) {
        set(log$order, NULL, "object_rank", seq_len(nrow(log$order)))
    }

    invisible(log)
}
# }}}
# log_new_uuid {{{
log_new_uuid <- function(log) {
    log$uuid <- unique_id()
}
# }}}
# log_new_order {{{
log_new_order <- function(log, id) {
    log_ensure_order_rank(log)

    rank <- if (nrow(log$order)) max(log$order$object_rank) else 0L
    log$order <- append_dt(log$order, data.table(
        object_id = id, object_order = 1L, object_rank = rank + seq_along(id)
    ), "object_id")
}
# }}}
# log_add_order {{{
log_add_order <- function(log, id) {
    log_ensure_order_rank(log)
    if (!length(id) || is.null(log$order) || !nrow(log$order)) return(invisible(log$order))
    ord <- log$order
    if (length(id) == 1L) {
        m <- collapse::whichv(ord$object_id, id)
        if (length(m)) set(ord, m, "object_order", ord$object_order[m] + 1L)
        return(invisible(ord))
    }
    if (!collapse::any_duplicated(id)) {
        m <- collapse::fmatch(id, ord$object_id)
        ok <- m[collapse::whichNA(m, invert = TRUE)]
        if (length(ok)) set(ord, ok, "object_order", ord$object_order[ok] + 1L)
        return(invisible(ord))
    }
    log$order[J(id), on = "object_id", object_order := object_order + 1L]
}
# }}}
# log_del_order {{{
log_del_order <- function(log, id) {
    log_ensure_order_rank(log)
    if (!length(id) || is.null(log$order) || !nrow(log$order)) return(log$order)
    drop <- log$order$object_id %iin% id
    if (length(drop)) log$order <- log$order[-drop]
    log$order
}
# }}}
# log_reorder {{{
log_reorder <- function(log, id) {
    log_ensure_order_rank(log)
    if (!length(id) || is.null(log$order) || !nrow(log$order)) return(invisible(log$order))

    ord <- log$order
    m <- collapse::fmatch(id, ord$object_id)
    ok <- collapse::whichNA(m, invert = TRUE)
    if (!length(ok)) return(invisible(ord))

    rows <- m[ok]
    set(ord, rows, "object_rank", sort(ord$object_rank[rows]))
    invisible(ord)
}
# }}}
# log_unsaved {{{
log_unsaved <- function(log, which = NULL) {
    if (is.null(which)) {
        which <- seq_along(log$unsaved)
    } else {
        assert_integerish(which, lower = 1L, upper = length(log$unsaved))
    }
    log$unsaved[which] <- TRUE
}
# }}}
# log_saved {{{
log_saved <- function(log, which = NULL) {
    if (is.null(which)) {
        which <- seq_along(log$unsaved)
    } else {
        assert_integerish(which, lower = 1L, upper = length(log$unsaved))
    }
    log$unsaved[which] <- FALSE
}
# }}}

# UTILITIES
# in_final_mode {{{
in_final_mode <- function() {
    eplusr_option("validate_level") == "final"
}
# }}}
# in_ip_mode {{{
in_ip_mode <- function() {
    eplusr_option("view_in_ip")
}
# }}}
# in_verbose {{{
in_verbose <- function() {
    eplusr_option("verbose_info")
}
# }}}
# verbose_info {{{
verbose_info <- function(..., class = NULL) {
    if (!eplusr_option("verbose_info")) return(invisible(NULL))

    msg <- paste0(..., collapse = "")
    cli::cli_inform("{msg}",
        class = condition_classes("message", class, "eplusr_message_verbose"),
        .envir = environment()
    )
}
# }}}
# fast_subset {{{
# very odd way to subset columns but is way faster
# ref: https://github.com/Rdatatable/data.table/issues/3477
fast_subset <- function(dt, cols) {
    setDT(unclass(dt)[cols])
}
# }}}

# abort_bad_key {{{
abort_bad_key <- function(key, value, context = NULL) {
    mes <- paste0("Invalid ", key, " found: ", collapse_chr(value))
    if (!is.null(context)) mes <- paste(mes, context)
    abort(mes, value = value, class = paste0("invalid_", gsub(" ", "_", tolower(key))))
}
# }}}
# abort_bad_field {{{
abort_bad_field <- function(key, dt, ...) {
    h <- paste0("Invalid field ", key, " found:\n")

    mes <- switch(key,
        index = errormsg_field_index(dt),
        name = errormsg_field_name(dt)
    )

    abort(paste0(h, mes, ...), class = paste0("invalid_field_", key), data = dt)
}
# }}}
# errormsg_info {{{
errormsg_info <- function(dt) {
    if (!has_names(dt, "rleid")) add_rleid(dt)
    dt[, `:=`(info = paste0(" #", lpad(rleid), "| Class ", surround(class_name)))]
}
# }}}
# errormsg_field_index {{{
errormsg_field_index <- function(dt) {
    dt <- dt[field_index < min_fields | field_index > num_fields,
        list(field_index = collapse_chr(field_index)),
        by = list(rleid, class_name, min_fields, num_fields)
    ]

    dt <- errormsg_info(dt)

    dt[, msg := paste0(info, ": ", rpad(field_index), ".")]

    dt[min_fields == 0L, msg := paste0(msg,
        " Field index should be no more than ", num_fields, ".")]
    dt[min_fields >  0L & min_fields < num_fields, msg := paste0(msg,
        " Field index should be no less than ", min_fields,
        " and no more than ", num_fields, ".")]
    dt[min_fields >  0L & min_fields == num_fields, msg := paste0(msg,
        " Field index should be equal to ", min_fields, ".")]

    paste0(dt$msg, collapse = "\n")
}
# }}}
# errormsg_field_name {{{
errormsg_field_name <- function(dt) {
    dt <- dt[, list(field_name = collapse_chr(field_name)),
        by = list(rleid, class_name)
    ]

    dt <- errormsg_info(dt)

    dt[, msg := paste0(info, ": ", rpad(field_name), ".")]
    paste0(dt$msg, collapse = "\n")
}
# }}}

# new_id {{{
new_id <- function(dt, name, num) {
    assert_names(names(dt), must.include = name)
    max(dt[[name]], na.rm = TRUE) + seq_len(num)
}
# }}}
# add_rleid {{{
add_rleid <- function(dt, prefix = NULL) {
    if (!is.null(prefix)) prefix <- paste0(prefix, "_")
    set(dt, NULL, paste0(prefix, "rleid"), seq_len(nrow(dt)))
}
# }}}
# append_dt {{{
append_dt <- function(dt, new_dt, base_col = NULL) {
    assert_names(names(new_dt), must.include = names(dt))

    if (!nrow(new_dt)) return(dt)

    cols <- names(dt)
    if (is.null(base_col)) {
        rbindlist(list(dt, fast_subset(new_dt, cols)))
    } else if (length(base_col) == 1L && is.null(names(base_col))) {
        if (!nrow(dt)) return(rbindlist(list(dt, fast_subset(new_dt, cols))))
        drop <- dt[[base_col]] %iin% new_dt[[base_col]]
        if (!length(drop)) {
            rbindlist(list(dt, fast_subset(new_dt, cols)))
        } else if (length(drop) == nrow(dt)) {
            rbindlist(list(dt[0L], fast_subset(new_dt, cols)))
        } else {
            rbindlist(list(dt[-drop], fast_subset(new_dt, cols)))
        }
    } else {
        rbindlist(list(dt[!new_dt, on = base_col], fast_subset(new_dt, cols)))
    }
}
# }}}
# unique_id {{{
unique_id <- function() {
    paste0("id-", stri_rand_strings(1, 10L), "-", as.integer(Sys.time()))
}
# }}}

# assert_valid_type {{{
assert_valid_type <- function(x, name = NULL, len = NULL, null.ok = FALSE, lower = 1L, type = c("both", "id", "name")) {
    if (is.null(name)) name <- checkmate::vname(x)
    type <- match.arg(type)

    if (type == "name") {
        x <- assert_character(x, any.missing = FALSE, len = len, null.ok = null.ok, .var.name = name)
    } else if (type == "id") {
        x <- assert_integerish(x, any.missing = FALSE, len = len, null.ok = null.ok, lower = lower, coerce = TRUE, .var.name = name)
    } else {
        assert(
            check_character(x, any.missing = FALSE, len = len, null.ok = null.ok),
            check_integerish(x, any.missing = FALSE, len = len, null.ok = null.ok, lower = lower),
            .var.name = name
        )
        if (is.numeric(x)) storage.mode(x) <- "integer"
    }
    x
}
# }}}
# assert_valid {{{
assert_valid <- function(validity, action = NULL, epw = FALSE) {
    if (count_check_error(validity)) {
        m <- paste0(format_validity(validity, epw = epw), collapse = "\n")
        if (is.null(action)) {
            abort(m, class = "validity_check", data = validity)
        } else {
            t <- paste("Failed to", action , if (epw) "header." else "object(s).")
            abort(paste0(t, "\n\n", m), class = "validity_check", data = validity)
        }
    }

    TRUE
}
# }}}

# vim: set fdm=marker:
