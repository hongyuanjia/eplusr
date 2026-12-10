#' @importFrom cli cat_bullet cat_line cat_rule rule symbol
#' @importFrom checkmate assert_count assert_names assert_integerish
#' @importFrom checkmate test_integerish assert_integer assert_character
#' @importFrom data.table copy data.table dcast rbindlist
#' @importFrom data.table setattr setcolorder setnames setorder setorderv
#' @importFrom stringi stri_locate_first_regex stri_replace_first_regex "stri_sub<-"
#' @importFrom stringi stri_subset_regex stri_match_first_regex stri_rand_strings
#' @include impl.R
NULL

# GROUP
# get_idd_group_index {{{
get_idd_group_index <- function(idd_env, group = NULL) {
    if (is.null(group)) return(idd_env$group$group_id)

    assert_character(group, any.missing = FALSE)

    idx <- collapse::fmatch(group, idd_env$group$group_name)
    if (anyNA(idx)) abort_bad_key("group name", group)
    idd_env$group$group_id[idx]
}
# }}}
# get_idd_group_name {{{
get_idd_group_name <- function(idd_env, group = NULL) {
    if (is.null(group)) return(idd_env$group$group_name)

    assert_integerish(group, lower = 1L, any.missing = FALSE)

    idx <- collapse::fmatch(as.integer(group), idd_env$group$group_id)
    if (anyNA(idx)) abort_bad_key("group index", group)
    idd_env$group$group_name[idx]
}
# }}}

# CLASS
# normalize_idd_class_name_us {{{
normalize_idd_class_name_us <- function(idd_env) {
    cls <- idd_env$class
    if (!all(c("class_name", "class_name_us") %chin% names(cls))) {
        return(invisible(idd_env))
    }

    n_cls <- nrow(cls)
    if (identical(attr(cls, "class_name_us_ready", exact = TRUE), n_cls)) {
        return(invisible(idd_env))
    }

    key <- lower_name(cls$class_name)
    if (!identical(cls$class_name_us, key)) {
        set(cls, NULL, "class_name_us", key)
    }
    setattr(cls, "class_name_us_ready", n_cls)

    invisible(idd_env)
}
# }}}
# invalidate_idd_cache {{{
invalidate_idd_cache <- function(idd_env) {
    if (is.environment(idd_env) && exists(".idd_cache", envir = idd_env, inherits = FALSE)) {
        rm(".idd_cache", envir = idd_env)
    }
    invisible(idd_env)
}
# }}}
# get_idd_cache {{{
get_idd_cache <- function(idd_env) {
    cls <- idd_env$class
    fld <- idd_env$field
    n_cls <- nrow(cls)
    n_fld <- nrow(fld)
    last_fid <- if (n_fld) fld$field_id[[n_fld]] else 0L
    sum_nf <- if (n_cls) collapse::fsum(cls$num_fields, na.rm = FALSE) else 0L

    if (is.environment(idd_env)) {
        cache <- get0(".idd_cache", envir = idd_env, inherits = FALSE)
        if (!is.null(cache) &&
            identical(cache$n_class, n_cls) &&
            identical(cache$n_field, n_fld) &&
            identical(cache$last_fid, last_fid) &&
            identical(cache$sum_nf, sum_nf)) {
            return(cache)
        }
    }

    normalize_idd_class_name_us(idd_env)

    class_id_seq <- identical(cls$class_id, seq_len(n_cls))
    field_id_seq <- identical(fld$field_id, seq_len(n_fld))
    num_flds <- cls$num_fields
    ends <- cumsum(num_flds)
    starts <- ends - num_flds

    can_index_field <- FALSE
    ord_rows <- NULL
    if (class_id_seq && !is.na(sum_nf) && n_fld == sum_nf && (!n_cls || collapse::fmin(num_flds, na.rm = FALSE) > 0L)) {
        exp_cid <- rep.int(seq_len(n_cls), num_flds)
        exp_fidx <- sequence(num_flds)
        if (identical(fld$class_id, exp_cid) && identical(fld$field_index, exp_fidx)) {
            can_index_field <- TRUE
        } else {
            ord_rows <- collapse::radixorder(fld$class_id, fld$field_index)
            if (length(ord_rows) == n_fld &&
                identical(fld$class_id[ord_rows], exp_cid) &&
                identical(fld$field_index[ord_rows], exp_fidx)) {
                can_index_field <- TRUE
            } else {
                ord_rows <- NULL
            }
        }
    }

    cache <- list(
        n_class = n_cls,
        n_field = n_fld,
        last_fid = last_fid,
        sum_nf = sum_nf,
        class_id_seq = class_id_seq,
        field_id_seq = field_id_seq,
        can_index_field = can_index_field,
        field_offset = starts,
        field_end = ends,
        ord_rows = ord_rows,
        class_name_lower = stri_trans_tolower(cls$class_name)
    )
    if (is.environment(idd_env)) idd_env$.idd_cache <- cache
    cache
}
# }}}
# idd_field_rows {{{
idd_field_rows <- function(cache, cls_id, fld_idx) {
    pos <- cache$field_offset[cls_id] + fld_idx
    if (is.null(cache$ord_rows)) pos else cache$ord_rows[pos]
}
# }}}
# idd_field_rows_by_pos {{{
idd_field_rows_by_pos <- function(idd_env, cls_id, fld_idx, cache = NULL) {
    n <- length(cls_id)
    if (!n) return(integer(0L))
    if (is.null(cache)) cache <- get_idd_cache(idd_env)
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field
    fld_idx <- as.integer(fld_idx)

    if (cache$can_index_field) {
        crows <- idd_class_id_rows(cache, cls_dt, cls_id)
        max_f <- .subset2(cls_dt, "num_fields")[crows]
        ok <- !is.na(crows) & !is.na(fld_idx) & fld_idx >= 1L & fld_idx <= max_f
        out <- rep.int(NA_integer_, n)
        if (any(ok)) out[ok] <- idd_field_rows(cache, cls_id[ok], fld_idx[ok])
        return(out)
    }

    collapse::fmatch(
        list(cls_id, fld_idx),
        list(.subset2(fld_dt, "class_id"), .subset2(fld_dt, "field_index")),
        overid = 2L
    )
}
# }}}
# expand_idd_field_rows {{{
expand_idd_field_rows <- function(cache, cls_ids, counts) {
    out_fidx <- sequence(counts)
    list(
        field_index = out_fidx,
        fld_rows = idd_field_rows(cache, rep.int(cls_ids, counts), out_fidx),
        slot_offset = cumsum(counts) - counts
    )
}
# }}}
# idd_seq_rows {{{
idd_seq_rows <- function(ids, n_max) {
    n <- length(ids)
    if (!n) return(integer(0L))
    if (n == 1L) {
        id <- ids[[1L]]
        return(if (!is.na(id) && id >= 1L && id <= n_max) id else NA_integer_)
    }
    rng <- collapse::frange(ids, na.rm = FALSE)
    if (!anyNA(rng) && rng[[1L]] >= 1L && rng[[2L]] <= n_max) return(ids)
    out <- ids
    bad <- is.na(out) | out < 1L | out > n_max
    if (any(bad)) out[bad] <- NA_integer_
    out
}
# }}}
# idd_field_id_rows {{{
idd_field_id_rows <- function(cache, fld_dt, fid) {
    if (cache$field_id_seq) idd_seq_rows(fid, cache$n_field) else collapse::fmatch(fid, fld_dt$field_id)
}
# }}}
# idd_class_id_rows {{{
idd_class_id_rows <- function(cache, cls_dt, cid) {
    if (cache$class_id_seq) idd_seq_rows(cid, cache$n_class) else collapse::fmatch(cid, cls_dt$class_id)
}
# }}}
# idd_group_name_by_id {{{
idd_group_name_by_id <- function(idd_env, gid) {
    n <- length(gid)
    if (!n) return(character(0L))
    grp <- idd_env$group
    gids <- .subset2(grp, "group_id")
    n_g <- nrow(grp)
    if (n == 1L) {
        g1 <- gid[[1L]]
        grp_row <- if (!is.na(g1) && g1 >= 1L && g1 <= n_g && identical(gids[[g1]], g1)) {
            g1
        } else {
            collapse::fmatch(g1, gids)
        }
        return(if (is.na(grp_row)) NA_character_ else .subset2(grp, "group_name")[[grp_row]])
    }
    .subset2(grp, "group_name")[collapse::fmatch(gid, gids)]
}
# }}}
# idd_class_field_names {{{
idd_class_field_names <- function(idd_env, class_id, cache = NULL) {
    if (is.null(cache)) cache <- get_idd_cache(idd_env)
    fld_dt <- idd_env$field
    if (cache$can_index_field && !is.na(class_id) && class_id >= 1L && class_id <= cache$n_class) {
        s0 <- cache$field_offset[[class_id]]
        e0 <- cache$field_end[[class_id]]
        if (e0 <= s0) return(character(0L))
        rows <- seq.int(s0 + 1L, e0)
        if (!is.null(cache$ord_rows)) rows <- cache$ord_rows[rows]
        return(.subset2(fld_dt, "field_name")[rows])
    }
    rows <- collapse::whichv(.subset2(fld_dt, "class_id"), class_id)
    if (!length(rows)) return(character(0L))
    .subset2(fld_dt, "field_name")[rows]
}
# }}}
# grp_group_values {{{
grp_group_values <- function(g) {
    grps <- g$groups
    if (is.list(grps)) .subset2(grps, 1L) else grps
}
# }}}
# match_idd_class_idx {{{
match_idd_class_idx <- function(idd_env, cls_vals, cache = NULL) {
    if (is.null(cache)) cache <- get_idd_cache(idd_env)
    cls_dt <- idd_env$class
    if (is.integer(cls_vals)) {
        if (cache$class_id_seq) {
            bad <- is.na(cls_vals) | cls_vals < 1L | cls_vals > cache$n_class
            if (any(bad)) NA_integer_ else cls_vals
        } else {
            collapse::fmatch(cls_vals, cls_dt$class_id)
        }
    } else {
        u_nm <- collapse::funique(cls_vals)
        u_pos <- collapse::fmatch(lower_name(u_nm), cls_dt$class_name_us)
        if (anyNA(u_pos)) NA_integer_ else {
            if (length(u_nm) == 1L) rep.int(u_pos, length(cls_vals)) else u_pos[collapse::fmatch(cls_vals, u_nm)]
        }
    }
}
# }}}
# match_idd_class {{{
match_idd_class <- function(idd_env, cls_id, cls_nm, cache = NULL) {
    if (is.null(cache)) cache <- get_idd_cache(idd_env)
    cls_dt <- idd_env$class
    has_nm <- collapse::whichNA(cls_nm, invert = TRUE)
    if (length(has_nm)) {
        raw_nm <- cls_nm[has_nm]
        m <- match_idd_class_idx(idd_env, raw_nm, cache = cache)
        if (anyNA(m)) {
            matched <- get_idd_class(idd_env, raw_nm, underscore = TRUE)
            cls_id[has_nm] <- matched$class_id
            cls_nm[has_nm] <- matched$class_name
        } else {
            cls_id[has_nm] <- cls_dt$class_id[m]
            cls_nm[has_nm] <- cls_dt$class_name[m]
        }
    }

    if (length(has_nm) < length(cls_id)) {
        idx_i <- if (!length(has_nm)) seq_along(cls_id) else collapse::whichNA(cls_nm)
        ids <- cls_id[idx_i]
        m <- match_idd_class_idx(idd_env, ids, cache = cache)
        if (anyNA(m)) {
            matched <- get_idd_class(idd_env, ids, underscore = TRUE)
            cls_nm[idx_i] <- matched$class_name
        } else {
            cls_nm[idx_i] <- cls_dt$class_name[m]
        }
    }

    list(class_id = cls_id, class_name = cls_nm)
}
# }}}
# match_idd_field_rows {{{
match_idd_field_rows <- function(idd_env, cls_ids, fld_nms, underscore = TRUE, cache = NULL) {
    if (is.null(cache)) cache <- get_idd_cache(idd_env)
    if (!cache$can_index_field) return(NULL)

    n <- length(fld_nms)
    if (!n) return(integer(0L))

    fld_dt <- idd_env$field
    col_src <- if (underscore) fld_dt$field_name_us else fld_dt$field_name
    ord_rows <- cache$ord_rows

    if (collapse::allv(cls_ids, cls_ids[[1L]])) {
        cid <- cls_ids[[1L]]
        s0 <- cache$field_offset[[cid]]
        e0 <- cache$field_end[[cid]]
        if (e0 <= s0) return(NULL)
        slice_rows <- seq_len(e0 - s0) + s0
        if (!is.null(ord_rows)) slice_rows <- ord_rows[slice_rows]

        u_fnm <- collapse::funique(fld_nms)
        u_key <- if (underscore) lower_name(u_fnm) else u_fnm
        u_pos <- collapse::fmatch(u_key, col_src[slice_rows])
        if (anyNA(u_pos)) return(NULL)

        m <- if (length(u_fnm) == 1L) rep.int(u_pos, n) else u_pos[collapse::fmatch(fld_nms, u_fnm)]
        return(slice_rows[m])
    }

    out_rows <- integer(n)
    g <- collapse::GRP(cls_ids, sort = FALSE, return.groups = TRUE, return.order = FALSE)
    u_cls <- grp_group_values(g)
    row_groups <- collapse::gsplit(seq_len(n), g)

    for (gi in seq_along(u_cls)) {
        cid <- u_cls[[gi]]
        rows <- row_groups[[gi]]
        sub_nms <- fld_nms[rows]
        u_fnm <- collapse::funique(sub_nms)
        u_key <- if (underscore) lower_name(u_fnm) else u_fnm

        s0 <- cache$field_offset[[cid]]
        e0 <- cache$field_end[[cid]]
        if (e0 <= s0) return(NULL)
        slice_rows <- seq_len(e0 - s0) + s0
        if (!is.null(ord_rows)) slice_rows <- ord_rows[slice_rows]

        u_pos <- collapse::fmatch(u_key, col_src[slice_rows])
        if (anyNA(u_pos)) return(NULL)

        m <- if (length(u_fnm) == 1L) rep.int(u_pos, length(rows)) else u_pos[collapse::fmatch(sub_nms, u_fnm)]
        out_rows[rows] <- slice_rows[m]
    }

    out_rows
}
# }}}
# calc_idd_acceptable_num_vec {{{
calc_idd_acceptable_num_vec <- function(nf, mf, lr, ne, fe, input_num, all = FALSE) {
    inp <- as.integer(input_num)
    if (all) {
        lt <- collapse::whichv(inp < nf, TRUE)
        if (length(lt)) inp[lt] <- nf[lt]
    }

    last_ext <- integer(length(inp))
    ext_idx <- collapse::whichv(ne > 0L & inp > fe, TRUE)
    if (length(ext_idx)) {
        last_ext[ext_idx] <- as.integer(
            ceiling((inp[ext_idx] - fe[ext_idx] + 1L) / ne[ext_idx]) * ne[ext_idx] + fe[ext_idx] - 1L
        )
    }

    over <- collapse::whichv(inp > nf, TRUE)
    acc <- pmax.int(inp, mf, lr, last_ext)
    if (length(over)) {
        acc[over] <- pmax.int(nf[over], mf[over], lr[over], last_ext[over])
    }
    # Non-extensible classes cannot exceed their total field count (e.g. E+ v9.2
    # IDD classes where \min-fields > num_fields with num_extensible == 0)
    cap <- collapse::whichv(ne <= 0L & acc > nf, TRUE)
    if (length(cap)) acc[cap] <- nf[cap]
    as.integer(acc)
}
# }}}
# calc_idd_acceptable_num {{{
calc_idd_acceptable_num <- function(cls_dt, cls_ids, input_num, all = FALSE) {
    calc_idd_acceptable_num_vec(
        cls_dt$num_fields[cls_ids],
        cls_dt$min_fields[cls_ids],
        cls_dt$last_required[cls_ids],
        cls_dt$num_extensible[cls_ids],
        cls_dt$first_extensible[cls_ids],
        input_num,
        all = all
    )
}
# }}}
# expand_idd_fields {{{
expand_idd_fields <- function(idd_env, cls_ids, max_fidx, all = FALSE, cache = NULL) {
    if (is.null(cache)) cache <- get_idd_cache(idd_env)
    if (!cache$can_index_field) {
        # Graceful fallback for non-standard idd_env (e.g. non-sequential class_id)
        fld_out <- get_idd_field(idd_env, class = cls_ids, field = max_fidx, all = all, complete = TRUE)
        g_out <- collapse::GRP(fld_out$rleid, sort = FALSE, return.groups = FALSE, return.order = FALSE)
        acc_num <- g_out$group.sizes
        fld_rows <- collapse::fmatch(fld_out$field_id, idd_env$field$field_id)
        return(list(
            acc_num = acc_num,
            field_index = fld_out$field_index,
            fld_rows = fld_rows,
            slot_offset = cumsum(acc_num) - acc_num
        ))
    }

    cls_dt <- idd_env$class
    acc_num <- calc_idd_acceptable_num(cls_dt, cls_ids, max_fidx, all = all)
    bad <- collapse::whichv(max_fidx > acc_num, TRUE)
    if (length(bad)) {
        # Delegate to get_idd_field for exact abort_bad_field("index", ...) formatting
        get_idd_field(idd_env, cls_ids[bad], max_fidx[bad], all = all, complete = TRUE)
    }

    nf <- cls_dt$num_fields[cls_ids]
    over <- collapse::whichv(acc_num > nf, TRUE)
    if (length(over)) {
        over_cls <- cls_ids[over]
        over_ne <- cls_dt$num_extensible[over_cls]
        if (any(over_ne <= 0L)) {
            get_idd_field(idd_env, over_cls, max_fidx[over], all = all, complete = TRUE)
        }
        over_num <- as.integer(ceiling((acc_num[over] - nf[over]) / over_ne))
        g_ext <- collapse::GRP(over_cls, sort = FALSE, return.groups = TRUE, return.order = FALSE)
        add_num <- collapse::fmax(over_num, g_ext, use.g.names = FALSE, na.rm = FALSE)
        idd_env <- add_idd_extensible_group(idd_env, grp_group_values(g_ext), add_num)
        cache <- get_idd_cache(idd_env)
    }

    exp <- expand_idd_field_rows(cache, cls_ids, acc_num)
    list(
        acc_num = acc_num,
        field_index = exp$field_index,
        fld_rows = exp$fld_rows,
        slot_offset = exp$slot_offset
    )
}
# }}}
# get_idd_class {{{
#' Get class data
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param class An integer vector of valid class indexes or a character vector
#'        of valid class names. If `NULL`, all classes are returned.
#' @param property A character vector of column names in class table to return.
#'        If `NULL`, only class index columns are returned, plus column `rleid`.
#' @param underscore If `TRUE`, input class name will be converted into
#'        underscore style name first and column `class_name_us` will be used
#'        for matching.
#'
#' @return A data.table containing specified columns.
#' @keywords internal
#' @export
get_idd_class <- function(idd_env, class = NULL, property = NULL, underscore = FALSE) {
    normalize_idd_class_name_us(idd_env)

    cols <- setdiff(CLASS_COLS$index, "class_name_us")

    if (is.null(class)) {
        # very odd way to subset columns but is way faster that others
        # ref: https://github.com/Rdatatable/data.table/issues/3477
        if (is.null(property)) return(fast_subset(idd_env$class, cols))

        if ("group_name" %chin% property) {
            property <- setdiff(property, "group_name")
            add_group <- TRUE
        } else {
            add_group <- FALSE
        }

        # very odd way to subset columns but is way faster
        # ref: https://github.com/Rdatatable/data.table/issues/3477
        res <- fast_subset(idd_env$class, unique(c(cols, property)))

        if (add_group) {
            set(res, NULL, "group_name", idd_env$group$group_name[collapse::fmatch(res$group_id, idd_env$group$group_id)])
        }

        return(res)
    }

    cls_dt <- idd_env$class
    cls_in_val <- assert_valid_type(class, name = "class")
    m <- match_idd_class_idx(idd_env, cls_in_val)

    if (anyNA(m)) {
        cls_in <- recognize_input(class, "class", underscore)
        res <- join_from_input(cls_dt, cls_in, "group_id")
        if (!is.null(property) && "group_name" %chin% property) {
            set(res, NULL, "group_name", idd_env$group$group_name[collapse::fmatch(res$group_id, idd_env$group$group_id)])
        }
        return(fast_subset(res, c("rleid", unique(c(cols, property)))))
    }

    add_group <- !is.null(property) && "group_name" %chin% property
    want_cols <- unique(c(cols, setdiff(property, "group_name")))
    out <- vector("list", length(want_cols) + 1L)
    out[[1L]] <- seq_along(m)
    for (k in seq_along(want_cols)) {
        out[[k + 1L]] <- .subset2(cls_dt, want_cols[[k]])[m]
    }
    setattr(out, "names", c("rleid", want_cols))
    setDT(out)

    if (add_group) {
        set(out, NULL, "group_name", idd_env$group$group_name[collapse::fmatch(out$group_id, idd_env$group$group_id)])
        setcolorder(out, c("rleid", unique(c(cols, property))))
    }

    out
}
# }}}
# get_idd_class_field_num {{{
# Get the acceptable field number
# Acceptable number is determined in ways below:
#   * If input number is NULL:
#       - For class with no required fields and no minimum field number
#         requirement, the acceptable field number is the total existing
#         field number in that class.
#       - For class with required fields and minimum field number
#         requirement, the acceptable number is the bigger one between
#         required field number and minimum field number.
#   * If input number is smaller than the total existing field number:
#       - The acceptable field number is the maximum among the field
#         index of the last field in the last extensible group (if
#         applicable), the field index of the last required field and
#         minimum field number required.
#   * If input number is larger than the total existing field number:
#       - The acceptable field number will be the field index of the last
#         field in the last extensible group.
get_idd_class_field_num <- function(dt_class, num = NULL) {
    assert_integer(num, lower = 1L, any.missing = FALSE, null.ok = TRUE)

    # directly return num of fields in class
    assert_names(names(dt_class), must.include = c("num_fields", "min_fields", "last_required", "num_extensible", "first_extensible"))

    if (!nrow(dt_class)) {
        set(dt_class, NULL, "input_num", integer(0L))
        set(dt_class, NULL, "acceptable_num", integer(0L))
        return(dt_class)
    }

    if (is.null(num)) {
        inp <- rep.int(0L, nrow(dt_class))
    } else {
        assert_same_len(dt_class, num)
        inp <- as.integer(num)
    }
    set(dt_class, NULL, "input_num", inp)

    acc <- calc_idd_acceptable_num_vec(
        dt_class$num_fields,
        dt_class$min_fields,
        dt_class$last_required,
        dt_class$num_extensible,
        dt_class$first_extensible,
        inp,
        all = FALSE
    )

    set(dt_class, NULL, "acceptable_num", acc)
    dt_class
}
# }}}
# get_idd_class_unique {{{
get_idd_class_unique <- function(idd_env) {
    collapse::ss(idd_env$class, collapse::whichv(idd_env$class$unique_object, TRUE), check = FALSE)
}
# }}}
# get_class_component_name {{{
get_class_component_name <- function(class) {
    nm <- stri_extract_first_regex(class, "^.+?(?=:)")
    nm[is.na(nm)] <- class[is.na(nm)]
    nm
}
# }}}

# FIELD
# get_idd_field {{{
#' Get field data
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param class An integer vector of valid class indexes or a character vector
#'        of valid class names.
#' @param field An integer vector of valid field indexes or a character
#'        vector of valid field names (can be in in underscore style).  `class`
#'        and `field` should have the same length.
#' @param property A character vector of column names in field table to return.
#' @param underscore If `TRUE`, input class name and field names will be
#'        converted into underscore style name first and column `class_name_us`
#'        and `field_name_us` will be used for matching.
#' @param no_ext If `TRUE`, no new extensible groups will be added even if there
#'        are no matched input found and an error will be issued right away.
#' @param complete If `TRUE`, at least fields till the current whole extensible
#'        group will be returned. A new column named "matched_rleid" will be
#'        created (when `property` is NULL) indicating if given field has been
#'        matched or not.
#'
#' @return A data.table containing specified columns.
#' @keywords internal
#' @export
get_idd_field <- function(idd_env, class, field = NULL, property = NULL, all = FALSE,
                           underscore = TRUE, no_ext = FALSE, complete = FALSE) {
    keep_cols <- intersect(names(idd_env$field), c("field_id", "class_id", "field_index", "field_name", property))
    if (is.null(field)) {
        res <- get_idd_field_in_class(idd_env, class, all, underscore, keep_cols = keep_cols)
    } else {
        res <- get_idd_field_from_which(idd_env, class, field, underscore, no_ext, complete, all, keep_cols = keep_cols)
    }

    cols <- c("rleid", "class_id", "class_name", "field_id", "field_index", "field_name", "field_in")
    if (length(col_del <- setdiff(names(res), c(cols, property)))) {
        set(res, NULL, col_del, NULL)
    }

    res
}
# }}}
# get_idd_field_in_class {{{
get_idd_field_in_class <- function(idd_env, class, all = FALSE, underscore = TRUE, keep_cols = NULL) {
    prop <- if (!all) c("num_fields", "min_fields", "last_required") else NULL
    cls <- get_idd_class(idd_env, class, prop, underscore)
    set(cls, NULL, "group_id", NULL)

    cache <- get_idd_cache(idd_env)
    if (cache$can_index_field) {
        cid <- cls$class_id
        if (all) {
            counts <- idd_env$class$num_fields[cid]
        } else {
            min_required <- pmax.int(cls$min_fields, cls$last_required)
            z <- collapse::whichv(min_required, 0L)
            if (length(z)) min_required[z] <- cls$num_fields[z]
            counts <- pmin.int(min_required, cls$num_fields)
        }
        exp <- expand_idd_field_rows(cache, cid, counts)
        sel_cols <- if (is.null(keep_cols)) names(idd_env$field) else keep_cols
        fld <- collapse::ss(idd_env$field, exp$fld_rows, sel_cols, check = FALSE)
        if (has_names(cls, "rleid")) {
            set(fld, NULL, c("rleid", "class_name"), list(rep.int(cls$rleid, counts), rep.int(cls$class_name, counts)))
        } else {
            set(fld, NULL, "class_name", rep.int(cls$class_name, counts))
        }
        return(fld)
    }

    if (all) {
        idd_env$field[cls, on = "class_id", allow.cartesian = TRUE]
    } else {
        set(cls, NULL, "min_required", pmax(cls$min_fields, cls$last_required))
        cls[min_required == 0L, min_required := num_fields]
        set(cls, NULL, c("num_fields", "min_fields", "last_required"), NULL)
        fld <- idd_env$field[cls, on = c("class_id", "field_index<=min_required"), allow.cartesian = TRUE]
        set(fld, NULL, "field_index", rowidv(fld, c("rleid", "class_id")))
        fld
    }
}
# }}}
# get_idd_field_from_which {{{
get_idd_field_from_which <- function(idd_env, class, field, underscore = TRUE,
                                      no_ext = FALSE, complete = FALSE, all = FALSE,
                                      keep_cols = NULL) {
    assert_valid_type(field, "Field Index|Name")

    # class properties used for min required field num calculation
    col_prop <- c("num_fields", "min_fields", "last_required", "num_extensible",
        "first_extensible", "num_extensible_group"
    )
    dt_in <- get_idd_class(idd_env, class, col_prop, underscore)
    set(dt_in, NULL, "group_id", NULL)

    # make sure number of rows of dt_in and the length of input field is the same
    if (nrow(dt_in) == 1L) dt_in <- dt_in[rep(1L, length(field))]

    # join_field {{{
    join_field <- function(idd_env, dt_in, field_index) {
        cache <- get_idd_cache(idd_env)
        acc_num <- as.integer(dt_in$field_index)
        orig_fidx <- as.integer(field_index)
        dup_rleid <- collapse::any_duplicated(dt_in$rleid)
        if (cache$can_index_field &&
            (!length(acc_num) || all(!is.na(acc_num) & acc_num >= 1L & acc_num <= idd_env$class$num_fields[dt_in$class_id])) &&
            (!dup_rleid || !collapse::any_duplicated(list(dt_in$rleid, dt_in$class_id, orig_fidx)))) {
            exp <- expand_idd_field_rows(cache, dt_in$class_id, acc_num)
            sel_cols <- if (is.null(keep_cols)) names(idd_env$field) else keep_cols
            fld <- collapse::ss(idd_env$field, exp$fld_rows, sel_cols, check = FALSE)
            n_tot <- length(exp$fld_rows)
            fld_rleid <- rep.int(dt_in$rleid, acc_num)
            fld_cls_nm <- rep.int(dt_in$class_name, acc_num)
            if (!dup_rleid) {
                fld_in <- rep.int(dt_in$field_in[NA_integer_], n_tot)
                if (length(acc_num)) {
                    ok <- collapse::whichv(!is.na(orig_fidx) & orig_fidx >= 1L & orig_fidx <= acc_num, TRUE)
                    if (length(ok)) fld_in[exp$slot_offset[ok] + orig_fidx[ok]] <- dt_in$field_in[ok]
                }
                set(fld, NULL, c("rleid", "class_name", "field_in"), list(fld_rleid, fld_cls_nm, fld_in))
            } else {
                fld_cid <- rep.int(dt_in$class_id, acc_num)
                fld_fidx <- rowidv(list(fld_rleid, fld_cid, rep.int(acc_num, acc_num)))
                m <- collapse::fmatch(
                    list(fld_rleid, fld_cid, fld_fidx),
                    list(dt_in$rleid, dt_in$class_id, orig_fidx),
                    overid = 2L
                )
                fld_in <- dt_in$field_in[m]
                set(fld, NULL, c("rleid", "class_name", "field_index", "field_in"),
                    list(fld_rleid, fld_cls_nm, fld_fidx, fld_in)
                )
            }
            return(fld)
        }

        fld <- idd_env$field[
            dt_in[, .SD, .SDcols = c("rleid", "class_id", "class_name", "field_index")],
            on = c("class_id", "field_index<=field_index"), allow.cartesian = TRUE
        ]

        # recalculate field index
        set(fld, NULL, "field_index", rowidv(fld, c("rleid", "class_id", "field_index")))
        # add field in
        ## reset input field index in order to find right place to insert
        ## field input column
        set(dt_in, NULL, "field_index", field_index)
        set(fld, NULL, "field_in", dt_in[fld, on = c("rleid", "class_id", "field_index"), field_in])
    }
    # }}}

    assert_same_len(dt_in, field, "class and field")

    if (test_integerish(field, lower = 1L, any.missing = FALSE)) {
        # from field index {{{
        field <- as.integer(field)
        set(dt_in, NULL, c("field_index", "field_in"), list(field, field))

        # return all fields
        if (all) {
            lt <- collapse::whichv(dt_in$field_index < dt_in$num_fields, TRUE)
            if (length(lt)) set(dt_in, lt, "field_index", dt_in$num_fields[lt])
        }

        # get acceptable field number for each input
        dt_in <- get_idd_class_field_num(dt_in, dt_in$field_index)

        # check invalid field index
        bad <- collapse::whichv(dt_in$field_in > dt_in$acceptable_num, TRUE)
        if (length(bad)) {
            invld_idx <- collapse::ss(dt_in, bad, check = FALSE)
            abort_bad_field("index", invld_idx)
        }

        # handle extensible fields
        over <- collapse::whichv(dt_in$field_index > dt_in$num_fields, TRUE)
        if (length(over)) {
            set(dt_in, NULL, "num", 0L)
            # calculate num of groups needed to be added
            set(dt_in, over, "num", as.integer(ceiling((dt_in$field_index[over] - dt_in$num_fields[over]) / dt_in$num_extensible[over])))

            # stop if adding new extensible groups is not allowed
            if (no_ext) {
                abort_bad_field("index", collapse::ss(dt_in, over, check = FALSE))
            }

            # add extensible groups
            idd_env <- add_idd_extensible_group(idd_env, dt_in)
        }

        # remove unuseful columns
        set(dt_in, NULL,
            setdiff(
                names(dt_in),
                c("rleid", "class_id", "class_name", "field_index", "field_in",
                  "acceptable_num"
                )
            ),
            NULL
        )

        # only return specified fields
        if (!all && !complete) {
            cache <- get_idd_cache(idd_env)
            if (cache$can_index_field) {
                fld_rows <- idd_field_rows(cache, dt_in$class_id, dt_in$field_index)
                sel_cols <- if (is.null(keep_cols)) names(idd_env$field) else keep_cols
                fld <- collapse::ss(idd_env$field, fld_rows, sel_cols, check = FALSE)
                set(fld, NULL, c("rleid", "class_name", "field_in"), list(dt_in$rleid, dt_in$class_name, dt_in$field_in))
            } else {
                fld <- idd_env$field[dt_in, on = c("class_id", "field_index"), allow.cartesian = TRUE]
                set(fld, NULL, "acceptable_num", NULL)
            }
        } else {
            set(dt_in, NULL, "field_index", dt_in$acceptable_num)

            fld <- join_field(idd_env, dt_in, dt_in$field_in)
        }
        # }}}
    } else {
        # from field name {{{
        # clean up dt for error message printing
        clean_errnm_dt <- function(dt, extensible = FALSE) {
            errnm <- dt[, list(rleid, field_rleid, class_id, class_name, field_name = field_in)]
            if (nrow(errnm)) {
                set(errnm, NULL, "extensible_field", extensible)
            } else {
                set(errnm, NULL, "extensible_field", logical(0L))
            }
            errnm
        }

        # fast indexed lookup when all field names match existing IDD fields
        fld_rows <- match_idd_field_rows(idd_env, dt_in$class_id, field, underscore = underscore)
        if (!is.null(fld_rows)) {
            if (!all && !complete) {
                sel_cols <- if (is.null(keep_cols)) names(idd_env$field) else keep_cols
                fld <- collapse::ss(idd_env$field, fld_rows, sel_cols, check = FALSE)
                set(fld, NULL, c("rleid", "class_name", "field_in"), list(dt_in$rleid, dt_in$class_name, field))
            } else {
                fld_dt <- idd_env$field
                fld_idx <- fld_dt$field_index[fld_rows]
                set(dt_in, NULL, "field_in", field)
                if (all) {
                    lt <- collapse::whichv(fld_idx < dt_in$num_fields, TRUE)
                    inp_idx <- fld_idx
                    if (length(lt)) inp_idx[lt] <- dt_in$num_fields[lt]
                } else {
                    inp_idx <- fld_idx
                }
                dt_in <- get_idd_class_field_num(dt_in, inp_idx)
                set(dt_in, NULL, "field_index", dt_in$acceptable_num)
                fld <- join_field(idd_env, dt_in, fld_idx)
            }
            return(fld)
        }

        # add helper columns
        add_rleid(dt_in, "field")
        # for error printing
        set(dt_in, NULL, "field_in", field)
        if (underscore) {
            col_on <- "field_name_us"
            set(dt_in, NULL, "field_name_us", stri_trans_tolower(underscore_name(field)))
        } else {
            col_on <- "field_name"
            set(dt_in, NULL, "field_name", field)
        }

        # join
        dt_join <- idd_env$field[dt_in, on = c("class_id", col_on), allow.cartesian = TRUE]

        # if all matched
        if (!anyNA(dt_join$field_id)) {
            if (!all && !complete) {
                set(dt_join, NULL, c(col_prop, "field_rleid"), NULL)
                fld <- dt_join
            } else {
                # restore field index in order to insert field name input at the
                # right place (copy to avoid in-place mutation by := below)
                fld_idx <- copy(dt_join$field_index)

                # return all fields
                if (all) dt_join[field_index < num_fields, field_index := num_fields]

                dt_join <- get_idd_class_field_num(dt_join, dt_join$field_index)

                set(dt_join, NULL, "field_index", dt_join$acceptable_num)

                fld <- join_field(idd_env, dt_join, fld_idx)
            }
        } else {
            # get no matched
            dt_nom <- dt_join[is.na(field_id)]

            # invalid field names for non-extensible classes
            non_ext_idx <- collapse::whichv(dt_nom$num_extensible, 0L)
            if (length(non_ext_idx)) {
                invld_non_ext <- collapse::ss(dt_nom, non_ext_idx, check = FALSE)
                abort_bad_field("name", clean_errnm_dt(invld_non_ext))
            }

            # if all names not found are in extensible class
            if (no_ext) {
                abort_bad_field("name", clean_errnm_dt(dt_nom))
            }

            # get number of field names to check per class
            dt_ext <- dt_nom[, list(
                class_name = class_name[[1L]],
                num_fields = num_fields[[1L]],
                min_fields = min_fields[[1L]],
                last_required = last_required[[1L]],
                num_extensible = num_extensible[[1L]],
                first_extensible = first_extensible[[1L]],
                num_extensible_group = num_extensible_group[[1L]],
                num = .N),
                by = class_id
            ]
            # get extensible number to add per class
            dt_ext[, `:=`(num = as.integer(ceiling(num / num_extensible)))]

            # try to match names in newly added extensible groups
            idd_env <- add_idd_extensible_group(idd_env, dt_ext)
            dt_ext_join <- idd_env$field[dt_nom[, .SD, .SDcols = names(dt_in)], on = c("class_id", col_on)]

            # check invalid extensible field names
            if (anyNA(dt_ext_join$field_id)) {
                invld_nm <- clean_errnm_dt(dt_ext_join[is.na(field_id)], TRUE)
                dt_ext[, `:=`(
                    num_fields = num_fields + num * num_extensible,
                    num_extensible_group = num_extensible_group + num
                    )]
                idd_env <- del_idd_extensible_group(idd_env, dt_ext)
                abort_bad_field("name",
                    add_class_property(idd_env, invld_nm, c("min_fields", "num_fields")),
                    "\n\nNOTE: For extensible fields, new one will be added only ",
                    "when all previous extensible groups exist."
                )
            }

            # if all matched
            if (!all && !complete) {
                # {{{
                set(dt_ext_join, NULL, col_prop, NULL)
                set(dt_join, NULL, col_prop, NULL)
                fld <- append_dt(dt_join[!is.na(field_id)], dt_ext_join)
                setorderv(fld, "field_rleid")
                set(fld, NULL, "field_rleid", NULL)
                # }}}
            } else {
                # {{{
                # combine index data of non-extensible and extensible groups
                dt_in <- append_dt(dt_join[!is.na(field_id)], dt_ext_join)

                fld_idx <- copy(dt_in$field_index)

                # return all fields
                if (all) dt_in[field_index < num_fields, field_index := num_fields]

                # get acceptable field number for each input
                dt_in <- get_idd_class_field_num(dt_in, dt_in$field_index)

                set(dt_in, NULL, "field_index", dt_in$acceptable_num)

                fld <- join_field(idd_env, dt_in, fld_idx)
                # }}}
            }
        }
        # }}}
    }

    fld
}
# }}}

# REFERENCES
# get_recursive_relation {{{
get_recursive_relation <- function(all_ref, init_ref, init_dep, max_dep,
                                    col_ref, col_rev, include = NULL,
                                    both = FALSE, match_all = FALSE) {
    if (both) {
        if (substring(col_ref, 1, 3) == "src") {
            col_fld <- "src_field_id"
            col_val <- "src_value_id"
        } else {
            col_fld <- "field_id"
            col_val <- "value_id"
        }
        if (!col_val %chin% names(init_ref)) col_val <- col_fld

        # this assume that one class-name-reference is always followed by one
        # field value reference
        redundant <- init_ref[, by = c(col_rev, col_fld), {
            # for field-reference only
            if (!IDDFIELD_SOURCE$class %in% src_enum) {
                id <- integer()
            } else {
                id <- setdiff(
                    get(col_val)[src_enum == IDDFIELD_SOURCE$class],
                    get(col_val)[src_enum == IDDFIELD_SOURCE$field]
                )
            }
            list(id)
        }]
        setnames(redundant, c(col_rev, col_fld, col_val))
        set(redundant, NULL, "src_enum", IDDFIELD_SOURCE$class)

        if (nrow(redundant)) init_ref <- init_ref[!redundant, on = c(col_rev, col_val, "src_enum")]
    }

    # parent class or object
    parent <- init_ref[[col_rev]]

    # store classes or objects needed to be removed later
    del <- list()

    # log depth
    dep <- init_dep

    layers <- list(init_ref)
    cur_ref <- init_ref
    while (dep < max_dep && nrow(cur_ref)) {
        # skip if specified classes/objects are matched
        if (!match_all && !is.null(include)) {
            skip <- unique(cur_ref[J(include), on = col_ref, col_rev, with = FALSE][[1L]])
            if (length(skip)) {
                cur_ref <- cur_ref[!J(skip), on = col_rev]

                # should also remove all unmatched in the init match
                if (dep == 0L) {
                    ref0 <- layers[[1L]]
                    exclu <- ref0[J(unique(skip)), on = col_rev][!J(include), on = col_ref]
                    layers[[1L]] <- ref0[!exclu, on = c(col_rev, col_ref)]
                }
            }
        }
        # if all are matched, stop
        if (!nrow(cur_ref)) break

        # get current indirectly ref
        new_ref <- all_ref[J(unique(cur_ref[[col_ref]])), on = col_rev, nomatch = 0L]

        if (both) {
            # this assume that one class-name-reference is always followed by one
            # field value reference
            redundant <- new_ref[, by = c(col_rev, col_fld), {
                # for field-reference only
                if (!IDDFIELD_SOURCE$class %in% src_enum) {
                    id <- integer()
                } else {
                    id <- setdiff(
                        get(col_val)[src_enum == IDDFIELD_SOURCE$class],
                        get(col_val)[src_enum == IDDFIELD_SOURCE$field]
                    )
                }
                list(id)
            }]
            setnames(redundant, c(col_rev, col_fld, col_val))
            set(redundant, NULL, "src_enum", IDDFIELD_SOURCE$class)

            if (nrow(redundant)) new_ref <- new_ref[!redundant, on = c(col_rev, col_val, "src_enum")]
        }

        # get classes that do not going any deeper
        # those classes should be removed
        if (!is.null(include)) {
            del[[length(del) + 1L]] <- setattr(setdiff(cur_ref[[col_ref]], c(include, new_ref[[col_rev]])), "dep", dep)
        }

        cur_ref <- new_ref

        # add depth
        dep <- dep + 1L
        # set depth value
        if (nrow(cur_ref)) {
            set(cur_ref, NULL, "dep", dep)
            layers[[length(layers) + 1L]] <- cur_ref
        } else {
            set(cur_ref, NULL, "dep", integer(0L))
        }

        # remove self reference
        cur_ref <- cur_ref[!J(parent), on = col_ref]
    }

    # should search backwards to only include paths related to specified
    # classes/objects
    if (!is.null(include) && (length(layers) > 1L || nrow(layers[[1L]]))) {
        return(del_recursive_relation(layers, del, include, col_ref, col_rev))
    }

    if (length(layers) == 1L) layers[[1L]] else rbindlist(layers)
}
# }}}
# del_recursive_relation {{{
del_recursive_relation <- function(ref, target, keep, col_ref, col_rev) {
    # accept either a pre-split list of depth layers or a data.table
    if (inherits(ref, "data.table")) {
        if (!nrow(ref)) return(ref)
        ref <- split(ref, by = "dep")
    } else {
        keep_l <- vapply(ref, nrow, integer(1L)) > 0L
        if (!all(keep_l)) {
            if (!any(keep_l)) return(ref[[1L]])
            ref <- ref[keep_l]
        }
    }

    n_dep <- length(ref)
    last_ref <- ref[[n_dep]]
    last_col_ref <- .subset2(last_ref, col_ref)
    last_col_rev <- .subset2(last_ref, col_rev)

    # get class/object indices needed to be removed in former level
    in_keep <- if (length(keep)) last_col_ref %iin% keep else integer(0L)
    not_found <- if (length(in_keep) < nrow(last_ref)) {
        miss_i <- if (length(in_keep)) seq_len(nrow(last_ref))[-in_keep] else seq_len(nrow(last_ref))
        collapse::funique(last_col_rev[miss_i])
    } else {
        integer(0L)
    }

    # only keep specified classes/objects for current level (preserving J(keep) order)
    ref[[n_dep]] <- idf_table_slice_by(last_ref, col_ref, as.integer(keep), drop_nomatch = TRUE)
    # NOTE: should include classes/objects that contain valid ref
    if (length(not_found) && nrow(ref[[n_dep]])) {
        not_found <- setdiff(not_found, .subset2(ref[[n_dep]], col_rev))
    }

    if (n_dep > 1L) {
        for (i in seq.int(n_dep - 1L, 1L, by = -1L)) {
            # include specified classes/objects to be removed
            if (length(target) >= i && length(target[[i]])) {
                not_found <- c(not_found, target[[i]])
            }
            if (length(not_found)) {
                ri <- ref[[i]]
                hit <- .subset2(ri, col_ref) %iin% not_found
                if (length(hit)) {
                    next_not_found <- collapse::funique(.subset2(ri, col_rev)[hit])
                    keep_i <- if (length(hit) < nrow(ri)) seq_len(nrow(ri))[-hit] else integer(0L)
                    ref[[i]] <- collapse::ss(ri, keep_i, check = FALSE)
                } else {
                    next_not_found <- integer(0L)
                }
            } else {
                next_not_found <- integer(0L)
            }
            not_found <- next_not_found
        }
    }

    if (n_dep == 1L) ref[[1L]] else rbindlist(ref)
}
# }}}
# combine_input_and_relation {{{
combine_input_and_relation <- function(input, ref, type, direction) {
    if (type == "idd") {
        col_main <- "class_id"
        col_sub <- "field_id"
    } else if (type == "idf") {
        col_main <- "object_id"
        col_sub <- "value_id"
    }

    if (direction == "ref_by") {
        col_main <- paste0("src_", col_main)
        col_sub <- paste0("src_", col_sub)
        setnames(input, c(col_sub, col_main))
    }

    if (!nrow(ref) || max(ref$dep) == 0L) {
        set(ref, NULL, col_main, NULL)
        ref <- ref[input, on = col_sub]
        set(ref, NULL, "dep", 0L)
    } else {
        ref0 <- ref[J(0L), on = "dep"]
        set(ref0, NULL, col_main, NULL)
        ref0 <- ref0[input, on = col_sub]
        set(ref0, NULL, "dep", 0L)
        ref <- append_dt(ref0, ref[!J(0L), on = "dep"])
    }

    ref
}
# }}}

# get_idd_relation {{{
#' Get field relation data
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param class_id An integer vector of valid class indexes. Should be `NULL` if
#'        `field_id` is given.
#' @param field_id An integer vector of valid field id. Should be `NULL` if
#'        `class_id` is given.
#' @param direction The relation direction to extract. Should be one of
#'        `"ref_to"` or `"ref_by"`.
#' @param depth If > 0, the relation is searched recursively. If `NULL`,
#'        all possible recursive relations are returned. Default: `0`.
#' @param name If `TRUE`, additional formatting columns are added and an
#'        `IddRelation` object is returned. Default: `FALSE`.
#' @param class,group A character vector of group names used for searching
#'        relations. Default: `NULL`.
#' @param class_ref Specify how to handle class-name-references. There are 3
#'        options in total, i.e. `"none"`, `"both"` and `"all"`, with `"both"`
#'        being the default.
#'     * `"none"`: just ignore class-name-references.
#'     * `"both"`: only include class-name-references if this object
#'       also reference field values of the same one. This is the default
#'       option.
#'     * `"all"`: include all class-name-references. This is the most aggressive
#'       option.
#' @param match_all If `TRUE`, relation search will continue even though one
#'        relation has been found. If `FALSE`, searching is stopped whenever one
#'        relation is found in specified classes/groups. Default: `FALSE`.
#'
#' @return A data.table.
#'
#' @keywords internal
#' @export
get_idd_relation <- function(idd_env, class_id = NULL, field_id = NULL,
                             direction = c("ref_to", "ref_by"), depth = 0L, name = FALSE,
                             class = NULL, group = NULL, keep_all = FALSE,
                             class_ref = c("both", "none", "all"), match_all = FALSE) {
    assert_count(depth, null.ok = TRUE)
    if (is.null(depth)) depth <- Inf
    direction <- match.arg(direction)
    class_ref <- match.arg(class_ref)

    # get class reference
    if (is.null(field_id)) {
        if (is.null(class_id)) {
            id <- idd_env$class$class_id
        } else {
            id <- get_idd_class(idd_env, class_id)$class_id
        }
        col_on <- "class_id"
    } else {
        # if no class is given, assume field are valid field ids
        if (is.null(class_id)) {
            id <- field_id
        } else {
            abort("Should not specify both class id and field id at the same time",
                "idd_relation"
            )
        }
        col_on <- "field_id"
    }

    if (keep_all) {
        # make sure all input IDs appear in the result
        cache <- get_idd_cache(idd_env)
        if (col_on == "field_id") {
            id_int <- as.integer(id)
            fld_rows <- if (cache$field_id_seq && (!length(id_int) || all(!is.na(id_int) & id_int >= 1L & id_int <= cache$n_field))) {
                id_int
            } else {
                collapse::fmatch(id_int, idd_env$field$field_id)
            }
            fld <- data.table(field_id = id_int, class_id = idd_env$field$class_id[fld_rows])
        } else if (cache$can_index_field) {
            id_int <- as.integer(id)
            if (!length(id_int) || all(!is.na(id_int) & id_int >= 1L & id_int <= cache$n_class)) {
                counts <- idd_env$class$num_fields[id_int]
                exp <- expand_idd_field_rows(cache, id_int, counts)
                fld <- collapse::ss(idd_env$field, exp$fld_rows, c("field_id", "class_id"), check = FALSE)
            } else {
                fld <- idd_env$field[J(id), on = col_on, .SD, .SDcols = c("field_id", "class_id")]
            }
        } else {
            fld <- idd_env$field[J(id), on = col_on, .SD, .SDcols = c("field_id", "class_id")]
        }
    }

    if (direction == "ref_by") col_on <- paste0("src_", col_on)

    all_ref <- idd_env$reference

    if (class_ref == "none") {
        both <- FALSE
        all_ref <- all_ref[!J(IDDFIELD_SOURCE$class), on = "src_enum"]
    } else if (class_ref == "all") {
        both <- FALSE
    } else if (class_ref == "both") {
        both <- TRUE
    }

    # init depth
    dep <- 0L

    # get first directly ref
    cur_ref <- all_ref[J(id), on = col_on, nomatch = 0L]
    set(cur_ref, NULL, "dep", if (nrow(cur_ref)) dep else integer())

    if (direction == "ref_to") {
        col_ref <- "src_class_id"
        col_rev <- "class_id"
    } else if (direction == "ref_by") {
        col_ref <- "class_id"
        col_rev <- "src_class_id"
    }

    # restrict searching reference ranges
    # NOTE: should do this depending on depth value
    # This makes it possible to find recursive relations, e.g. how is the
    # AirLoopHVAC related to Schedule:Compact?
    cls_id <- NULL
    if (!is.null(group)) {
        grp_id <- get_idd_group_index(idd_env, group)
        cls_id <- idd_env$class$class_id[idd_env$class$group_id %iin% grp_id]
    }
    if (!is.null(class)) {
        cls_id <- c(cls_id, get_idd_class(idd_env, class)$class_id)
    }
    if (depth == 0L && !is.null(cls_id)) {
        cur_ref <- cur_ref[J(cls_id), on = col_ref, nomatch = 0L]
    }

    # no matched found for specified classes or groups
    if (!is.null(cls_id) && !length(cls_id)) all_ref <- all_ref[0L]

    # get recursive relation
    ref <- get_recursive_relation(all_ref, cur_ref, dep, depth, col_ref,
        col_rev, cls_id, both = both, match_all = match_all)

    # keep all input
    if (keep_all) ref <- combine_input_and_relation(fld, ref, "idd", direction)

    if (!name) return(ref)

    ref <- add_idd_relation_format_cols(idd_env, ref)

    cls <- switch(direction, ref_by = "IddRelationBy", ref_to = "IddRelationTo")
    setattr(ref, "class", c(cls, class(ref)))
    ref
}
# }}}
# add_idd_relation_format_cols {{{
add_idd_relation_format_cols <- function(idd_env, ref) {
    # add all necessary columns for printing
    ref <- add_class_name(idd_env, ref)
    ref <- add_class_property(idd_env, ref, c(src_class_name = "class_name"), id_col = "src_class_id")
    ref <- add_field_property(idd_env, ref, c("field_index", "field_name"))
    ref <- add_field_property(idd_env, ref, c(src_field_index = "field_index", src_field_name = "field_name"), id_col = "src_field_id")

    setcolorder(ref,
        c("class_id", "class_name", "field_id", "field_index", "field_name",
          "src_class_id", "src_class_name", "src_field_id", "src_field_index", "src_field_name",
          "src_enum", "dep"
        )
    )

    ref
}
# }}}

# PROPERTY COLUMNS
# add_class_id {{{
add_class_id <- function(idd_env, dt) {
    set(dt, NULL, "class_id", idd_env$class$class_id[collapse::fmatch(dt$class_name, idd_env$class$class_name)])
}
# }}}
# set_idd_seq_props {{{
set_idd_seq_props <- function(src_dt, dt, id_col, n_max, property) {
    if (!has_names(dt, id_col)) return(FALSE)
    ids <- dt[[id_col]]
    if (!is.integer(ids)) return(FALSE)
    if (length(ids)) {
        r <- collapse::frange(ids, na.rm = TRUE)
        if (!is.na(r[[1L]]) && (r[[1L]] < 1L || r[[2L]] > n_max)) return(FALSE)
    }
    out_nms <- names(property)
    if (is.null(out_nms)) {
        out_nms <- property
    } else {
        emp <- collapse::whichv(stri_isempty(out_nms), TRUE)
        if (length(emp)) out_nms[emp] <- property[emp]
    }
    set(dt, NULL, out_nms, lapply(property, function(p) src_dt[[p]][ids]))
    TRUE
}
# }}}
# add_class_name {{{
add_class_name <- function(idd_env, dt) {
    cache <- get_idd_cache(idd_env)
    if (cache$class_id_seq && set_idd_seq_props(idd_env$class, dt, "class_id", cache$n_class, "class_name")) {
        return(dt)
    }
    add_joined_cols(idd_env$class, dt, "class_id", "class_name", unique_key = TRUE)
}
# }}}
# add_class_property {{{
add_class_property <- function(idd_env, dt, property, id_col = "class_id") {
    add_group <- FALSE
    if ("group_name" %chin% property) {
        if ("group_id" %chin% property) {
            add_id <- FALSE
            property <- property[property != "group_name"]
        } else {
            property <- c(property[property != "group_name"], "group_id")
            add_id <- TRUE
        }
        add_group <- TRUE
    }

    cache <- get_idd_cache(idd_env)
    if (!cache$class_id_seq || !set_idd_seq_props(idd_env$class, dt, id_col, cache$n_class, property)) {
        on <- if (identical(id_col, "class_id")) "class_id" else stats::setNames("class_id", id_col)
        add_joined_cols(idd_env$class, dt, on, property, unique_key = TRUE)
    }

    if (add_group) {
        set(dt, NULL, "group_name", idd_env$group$group_name[collapse::fmatch(dt$group_id, idd_env$group$group_id)])
        if (add_id) set(dt, NULL, "group_id", NULL)
    }

    dt
}
# }}}
# add_field_property {{{
add_field_property <- function(idd_env, dt, property, id_col = "field_id") {
    cache <- get_idd_cache(idd_env)
    if (cache$field_id_seq && set_idd_seq_props(idd_env$field, dt, id_col, cache$n_field, property)) {
        return(dt)
    }
    on <- if (identical(id_col, "field_id")) "field_id" else stats::setNames("field_id", id_col)
    add_joined_cols(idd_env$field, dt, on, property, unique_key = TRUE)
}
# }}}

# UNIT CONVERSION
# field_default_to_unit {{{
field_default_to_unit <- function(idd_env, dt_field, from, to) {
    if (has_names(dt_field, "value_id")) {
        value_id <- dt_field$value_id
    } else {
        value_id <- NULL
    }
    if (has_names(dt_field, "value_chr")) {
        setnames(dt_field, c("value_chr", "value_num"), paste0(c("value_chr", "value_num"), "-backup"))
    }
    set(dt_field, NULL, "value_id", seq_along(dt_field$field_id))

    cols_add <- NULL
    if (!has_names(dt_field, "default_chr")) cols_add <- "default_chr"
    if (!has_names(dt_field, "default_num")) cols_add <- c(cols_add, "default_num")
    if (!is.null(cols_add)) add_field_property(idd_env, dt_field, cols_add)

    setnames(dt_field, c("default_chr", "default_num"), c("value_chr", "value_num"))

    dt_field <- convert_value_unit(idd_env, dt_field, from, to)

    set(dt_field, NULL, "value_id", value_id)
    setnames(dt_field, c("value_chr", "value_num"), c("default_chr", "default_num"))

    if (has_names(dt_field, "value_chr-backup")) {
        setnames(dt_field, paste0(c("value_chr", "value_num"), "-backup"), c("value_chr", "value_num"))
    }

    dt_field
}
# }}}

# EXTENSIBLE GROUP
# add_idd_extensible_group {{{
add_idd_extensible_group <- function(idd_env, class, num = NULL, strict = FALSE) {
    dt_cls <- get_input_class_data(idd_env, class, num)

    # stop if non-extensible class found
    if (strict && nrow(dt_cls[num_extensible == 0L])) {
        abort(paste0("Non-extensible class found: ",
            collapse_chr(dt_cls[num_extensible == 0L, unique(class_name)])
        ), "non_extensible_class")
    }

    ext <- dt_cls[num_extensible > 0L & num > 0L]

    if (!nrow(ext)) return(idd_env)

    # get unique class data
    ext <- ext[,
        list(
            num = max(num),
            extensible_group = num_extensible_group[[1L]],
            num_extensible = num_extensible[[1L]],
            last_required = last_required[[1L]]
        ),
        by = class_id
    ]

    # get the last extensible group
    ext_fld <- idd_env$field[ext, on = c("class_id", "extensible_group")]
    set(ext_fld, NULL, "num", NULL)

    ext_fld[, `:=`(
        field_anid_an = stri_sub(field_anid, to = 1L),
        field_anid_id = as.integer(stri_sub(field_anid, from = 2L))
    )]

    # count field A and N per extensible group per class
    fld_an <- ext_fld[, list(field_anid_num = length(field_anid)),
        by = list(class_id, field_anid_an)]
    ext_fld <- fld_an[ext_fld, on = list(class_id, field_anid_an)]

    # extract field name
    ext_fld[, `:=`(field_name_id = as.integer(stri_extract_first_regex(field_name, "(?<=(#|A|N| ))\\d+")))]

    # count distinct field name patterns per extensible group per class
    ext_fld[, c("field_name_noid", "field_name_id") := (
        {
            nm <- field_name
            l <- stri_locate_first_regex(field_name,  "(?<=(#|A|N| ))\\d+")
            stri_sub(nm, l[,1L], l[,2L]) <- ""
            nm_id <- as.integer(stri_sub(field_name, l[,1L], l[,2L]))
            list(nm, nm_id)
        }
    )]
    fld_nm <- ext_fld[, list(field_name_num = length(field_name)),
        by = list(class_id, field_name_noid)]
    ext_fld <- fld_nm[ext_fld, on = list(class_id, field_name_noid)]

    setorderv(ext, "class_id")
    setorderv(ext_fld, c("class_id", "field_id"))

    # split by class
    lst_ext_fld <- split(ext_fld, by = "class_id")

    # combine
    rep_dt <- function(dt, time) rbindlist(lapply(seq_len(time), function(x) dt))
    new_ext <- rbindlist(apply2(lst_ext_fld, ext$num, rep_dt))

    # get extensible group index
    idx <- ext[, list(group = rep(seq_len(num), each = num_extensible)),
        by = list(class_id, extensible_group, num_extensible)
    ]
    idx[, `:=`(index = group * num_extensible, extensible_group = group + extensible_group), by = "class_id"]

    # fix properties
    set(new_ext, NULL, "field_index", new_ext$field_index + idx$index)
    set(new_ext, NULL, "field_anid",
        paste0(new_ext$field_anid_an,
            new_ext$field_anid_num * idx$group + new_ext$field_anid_id
        )
    )
    set(new_ext, NULL, "field_name",
        stri_replace_first_regex(new_ext$field_name,
            "(?<=(#|A|N| ))\\d+", new_ext$field_name_num * idx$group + new_ext$field_name_id
        )
    )
    set(new_ext, NULL, "extensible_group", idx$extensible_group)
    set(new_ext, NULL, "field_name_us", stri_trans_tolower(underscore_name(new_ext$field_name)))
    new_ext[field_index > last_required, `:=`(required_field = FALSE)]

    # get new field id
    new_fld_id <- new_id(idd_env$field, "field_id", nrow(new_ext))

    # assign new field id
    set(new_ext, NULL, "new_fld_id", new_fld_id)

    # get field reference data
    ref <- idd_env$reference[new_ext[, list(field_id, new_fld_id)], on = "field_id"][
        , `:=`(field_id = new_fld_id)][!is.na(src_field_id)]
    src <- idd_env$reference[new_ext[, list(src_field_id = field_id, new_fld_id)], on = "src_field_id"][
        , `:=`(src_field_id = new_fld_id)][!is.na(field_id)]
    new_ref <- rbindlist(list(ref, src))

    # combine into the main field table and name table
    idd_env$field <- append_dt(idd_env$field, new_ext[, field_id := new_fld_id])
    idd_env$reference <- append_dt(idd_env$reference, new_ref)

    # update class data
    idd_env$class <- copy(idd_env$class)[ext, on = "class_id",
        c("num_fields", "num_extensible_group") := {
            num_fields = num_fields + ext$num * ext$num_extensible
            num_extensible_group = num_extensible_group + ext$num
            list(num_fields, num_extensible_group)
        }
    ]
    invalidate_idd_cache(idd_env)

    idd_env
}
# }}}
# del_idd_extensible_group {{{
del_idd_extensible_group <- function(idd_env, class, num = NULL, strict = FALSE) {
    dt_cls <- get_input_class_data(idd_env, class, num)

    # stop if non-extensible class found
    if (strict && nrow(dt_cls[num_extensible == 0L])) {
        abort(paste0("Non-extensible class found: ",
            collapse_chr(dt_cls[num_extensible == 0L, unique(class_name)])
        ), "non_extensible_class")
    }

    ext <- dt_cls[num_extensible > 0L & num > 0L]

    if (!nrow(ext)) return(idd_env)

    # get unique class data
    ext <- ext[,
        list(
            left_group = num_extensible_group[1L] - max(num),
            left_fields = num_fields[1L] - max(num) * num_extensible[1L],
            last_required = last_required[1L]
        ),
        by = list(class_id, class_name)
    ]

    # stop if number of left fields is less that minimum required
    if (nrow(ext[left_fields < last_required])) {
        less <- ext[left_fields < last_required][left_fields < 0L, `:=`(left_fields = 0L)]
        less <- errormsg_info(less)
        mes <- less[, paste0(info, ": ", left_fields, " left with ", last_required, " required.")]
        mes <- paste0("Failed to delete extensible groups. Number of field(s) left less than required:\n", mes)
        abort(mes, data = less)
    }

    # get field id to delete
    fld_id_del <- idd_env$field[ext, on = list(class_id, extensible_group > left_group), list(field_id)]

    idd_env$field <- idd_env$field[!fld_id_del, on = "field_id"]

    idd_env$reference <- idd_env$reference[
        !fld_id_del, on = "field_id"][
        !fld_id_del, on = c(src_field_id = "field_id")
    ]

    idd_env$class <- copy(idd_env$class)[ext, on = "class_id", `:=`(
        num_extensible_group = ext$left_group,
        num_fields = ext$left_fields
    )]
    invalidate_idd_cache(idd_env)

    idd_env
}
# }}}
# get_input_class_data {{{
get_input_class_data <- function(idd_env, class, num = NULL) {
    if (is.data.frame(class)) {
        dt_cls <- class
        assert_names(names(dt_cls),
            must.include = c("min_fields", "num_fields", "num_extensible", "last_required", "num_extensible_group")
        )

        if (is.null(num)) {
            assert_names(names(dt_cls), must.include = "num")
            set(dt_cls, NULL, "num", as.integer(dt_cls$num))
        } else {
            num <- assert_integerish(num, lower = 1L, any.missing = FALSE, coerce = TRUE)
            set(dt_cls, NULL, "num", num)
        }

    } else {
        # get class data
        dt_cls <- get_idd_class(idd_env, class,
            c(
                "min_fields", "last_required", "num_fields",
                "num_extensible", "num_extensible_group"
            )
        )

        num <- assert_integerish(num, lower = 1L, any.missing = FALSE, coerce = TRUE)
        assert_same_len(class, num)
        set(dt_cls, NULL, "num", num)
    }
}
# }}}

# TABLE
# get_idd_table {{{
get_idd_table <- function(idd_env, class, all = FALSE) {
    assert_valid_type(class, "Class Index|Name")
    fld <- get_idd_field(idd_env, class, all = all)[
        , .SD, .SDcols = c("class_name", "field_index", "field_name")
    ]

    setnames(fld, c("class_name", "field_index", "field_name"), c("class", "index", "field"))

    fld
}
# }}}

# STRING
# get_idd_string {{{
get_idd_string <- function(idd_env, class, leading = 4L, sep_at = 29L, sep_each = 0L, all = FALSE, field = TRUE) {
    assert_valid_type(class, "Class Index|Name")
    assert_count(sep_each)

    fld <- get_idd_field(idd_env, class, property = c("units", "ip_units"), all = all)

    # add fake value in order to correctly format
    set(fld, NULL, "value_chr", NA_character_)
    set(fld, NULL, "field", format_field(fld, leading = leading, sep_at = sep_at, field = field))

    sep <- rep("", sep_each)
    out <- fld[, list(out = list(c(paste0(class_name[[1L]], ","), field, sep))), by = "class_id"]

    unlist(out$out, use.names = FALSE)
}
# }}}

# vim: set fdm=marker:
