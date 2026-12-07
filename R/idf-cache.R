#' @include impl-idf.R
NULL

# invalidate_idf_cache {{{
invalidate_idf_cache <- function(idf_env) {
    if (is.environment(idf_env) && exists(".idf_cache", envir = idf_env, inherits = FALSE)) {
        rm(".idf_cache", envir = idf_env)
    }
    invisible(idf_env)
}
# }}}
# idf_coerce_ids {{{
idf_coerce_ids <- function(ids) {
    if (is.integer(ids)) return(ids)
    if (!length(ids)) return(integer(0L))
    if (!is.numeric(ids)) {
        return(rep.int(NA_integer_, length(ids)))
    }
    out <- suppressWarnings(as.integer(ids))
    bad <- !is.na(ids) & (is.na(out) | out != ids)
    if (any(bad)) out[bad] <- NA_integer_
    out
}
# }}}
# idf_parse_nomatch {{{
idf_parse_nomatch <- function(nomatch) {
    if (is.null(nomatch) || identical(nomatch, 0L) || identical(nomatch, 0)) {
        return(TRUE)
    }
    if (length(nomatch) == 1L && is.na(nomatch)) {
        return(FALSE)
    }
    abort("'nomatch' must be NULL, 0L, or NA.")
}
# }}}
# idf_parse_order {{{
idf_parse_order <- function(order) {
    if (length(order) > 1L) return("input")
    if (identical(order, "input") || identical(order, "table")) return(order)
    match.arg(order, c("input", "table"))
}
# }}}
# idf_lookup_index {{{
idf_lookup_index <- function(ids_int, is_seq, n_seq, dense_map, max_dense, fallback_vec) {
    n <- length(ids_int)
    if (!n) return(integer(0L))

    if (n == 1L) {
        id <- ids_int[[1L]]
        if (is.na(id)) return(NA_integer_)
        if (is_seq) {
            return(if (id >= 1L && id <= n_seq) id else NA_integer_)
        }
        if (!is.null(dense_map)) {
            return(if (id >= 1L && id <= max_dense) dense_map[[id]] else NA_integer_)
        }
        return(collapse::fmatch(id, fallback_vec))
    }

    if (is_seq) {
        rng <- collapse::frange(ids_int, na.rm = FALSE)
        if (!anyNA(rng) && rng[[1L]] >= 1L && rng[[2L]] <= n_seq) {
            return(ids_int)
        }
        out <- ids_int
        bad <- is.na(out) | out < 1L | out > n_seq
        if (any(bad)) out[bad] <- NA_integer_
        return(out)
    }

    if (!is.null(dense_map)) {
        rng <- collapse::frange(ids_int, na.rm = FALSE)
        if (!anyNA(rng) && rng[[1L]] >= 1L && rng[[2L]] <= max_dense) {
            return(dense_map[ids_int])
        }
        out <- rep.int(NA_integer_, n)
        ok <- which(!is.na(ids_int) & ids_int >= 1L & ids_int <= max_dense)
        if (length(ok)) out[ok] <- dense_map[ids_int[ok]]
        return(out)
    }

    collapse::fmatch(ids_int, fallback_vec)
}
# }}}
# get_idf_cache {{{
get_idf_cache <- function(idf_env) {
    obj <- idf_env$object
    val <- idf_env$value
    n_obj <- nrow(obj)
    n_val <- nrow(val)

    obj_ids <- .subset2(obj, "object_id")
    val_ids <- .subset2(val, "value_id")
    val_oids <- .subset2(val, "object_id")

    if (is.environment(idf_env)) {
        cache <- get0(".idf_cache", envir = idf_env, inherits = FALSE)
        if (!is.null(cache) &&
            identical(cache$n_obj, n_obj) &&
            identical(cache$n_val, n_val) &&
            identical(obj_ids, cache$obj_ids_snap) &&
            identical(val_oids, cache$val_oids_snap) &&
            identical(val_ids, cache$val_ids_snap)) {
            return(cache)
        }
    }

    # Build O(1) lookup index over idf_env$object$object_id
    obj_id_seq <- (n_obj == 0L) || identical(obj_ids, seq_len(n_obj))
    oid_to_row <- NULL
    max_oid <- if (obj_id_seq) n_obj else 0L

    if (!obj_id_seq && n_obj > 0L && is.integer(obj_ids) && !anyNA(obj_ids)) {
        dense_cap <- max(65536, 4 * n_obj)
        if (!is.unsorted(obj_ids, strictly = TRUE)) {
            min_o <- obj_ids[[1L]]
            max_o <- obj_ids[[n_obj]]
            if (min_o >= 1L && max_o <= dense_cap) {
                oid_to_row <- rep.int(NA_integer_, max_o)
                oid_to_row[obj_ids] <- seq_len(n_obj)
                max_oid <- max_o
            }
        } else if (!collapse::any_duplicated(obj_ids)) {
            rng_o <- collapse::frange(obj_ids, na.rm = FALSE)
            if (rng_o[[1L]] >= 1L && rng_o[[2L]] <= dense_cap) {
                oid_to_row <- rep.int(NA_integer_, rng_o[[2L]])
                oid_to_row[obj_ids] <- seq_len(n_obj)
                max_oid <- rng_o[[2L]]
            }
        }
    }

    # Check if idf_env$value$value_id is 1..n_val
    val_vid_seq <- (n_val == 0L) || (is.integer(val_ids) && identical(val_ids, seq_len(n_val)))

    # Build O(1) (starts, ends, sizes, ids) slice index over idf_env$value$object_id
    # when value is sorted non-decreasing by object_id
    val_sorted <- (n_val == 0L) || (is.integer(val_oids) && !anyNA(val_oids) && !is.unsorted(val_oids))
    val_starts <- integer(0L)
    val_ends <- integer(0L)
    val_sizes <- integer(0L)
    val_grp_ids <- integer(0L)
    n_val_grp <- 0L
    val_id_seq <- TRUE
    val_oid_to_grp <- NULL
    max_val_oid <- 0L

    if (val_sorted && n_val > 0L) {
        g <- collapse::GRP(val_oids, sort = FALSE, return.groups = TRUE, return.order = FALSE)
        val_grp_ids <- grp_group_values(g)
        val_starts <- g$group.starts
        val_sizes <- g$group.sizes
        val_ends <- val_starts + val_sizes - 1L
        n_val_grp <- g$N.groups
        val_id_seq <- identical(val_grp_ids, seq_len(n_val_grp))
        if (val_id_seq) {
            max_val_oid <- n_val_grp
        } else if (n_val_grp > 0L && val_grp_ids[[1L]] >= 1L &&
                   val_grp_ids[[n_val_grp]] <= max(65536, 4 * n_val_grp)) {
            max_val_oid <- val_grp_ids[[n_val_grp]]
            val_oid_to_grp <- rep.int(NA_integer_, max_val_oid)
            val_oid_to_grp[val_grp_ids] <- seq_len(n_val_grp)
        }
    } else if (!val_sorted) {
        val_id_seq <- FALSE
    }

    cache <- list(
        n_obj = n_obj,
        n_val = n_val,
        obj_ids_snap = copy(obj_ids),
        val_ids_snap = copy(val_ids),
        val_oids_snap = copy(val_oids),
        obj_id_seq = obj_id_seq,
        oid_to_row = oid_to_row,
        max_oid = max_oid,
        val_vid_seq = val_vid_seq,
        val_sorted = val_sorted,
        val_starts = val_starts,
        val_ends = val_ends,
        val_sizes = val_sizes,
        val_ids = val_grp_ids,
        n_val_grp = n_val_grp,
        val_id_seq = val_id_seq,
        val_oid_to_grp = val_oid_to_grp,
        max_val_oid = max_val_oid
    )
    if (is.environment(idf_env)) idf_env$.idf_cache <- cache
    cache
}
# }}}
# idf_object_rows {{{
idf_object_rows <- function(idf_env, ids, order = c("input", "table"), cache = NULL) {
    order <- idf_parse_order(order)
    n <- length(ids)
    if (!n) return(integer(0L))
    if (is.null(cache)) cache <- get_idf_cache(idf_env)
    if (!cache$n_obj) {
        return(if (identical(order, "table")) integer(0L) else rep.int(NA_integer_, n))
    }

    ids_int <- idf_coerce_ids(ids)
    rows <- idf_lookup_index(
        ids_int, cache$obj_id_seq, cache$n_obj,
        cache$oid_to_row, cache$max_oid, .subset2(idf_env$object, "object_id")
    )

    if (identical(order, "table")) {
        if (anyNA(rows)) rows <- rows[!is.na(rows)]
        if (length(rows) > 1L) rows <- sort.int(collapse::funique(rows))
    }
    rows
}
# }}}
# idf_value_id_rows {{{
idf_value_id_rows <- function(idf_env, vids, cache = NULL) {
    n <- length(vids)
    if (!n) return(integer(0L))
    if (is.null(cache)) cache <- get_idf_cache(idf_env)
    if (!cache$n_val) return(rep.int(NA_integer_, n))

    vids_int <- idf_coerce_ids(vids)
    idf_lookup_index(
        vids_int, cache$val_vid_seq, cache$n_val,
        NULL, 0L, .subset2(idf_env$value, "value_id")
    )
}
# }}}
# idf_val_grp_idx {{{
idf_val_grp_idx <- function(cache, ids_int) {
    n <- length(ids_int)
    if (!n || !cache$n_val_grp) return(rep.int(NA_integer_, n))
    idf_lookup_index(
        ids_int, cache$val_id_seq, cache$n_val_grp,
        cache$val_oid_to_grp, cache$max_val_oid, cache$val_ids
    )
}
# }}}
# idf_value_counts {{{
idf_value_counts <- function(idf_env, ids, nomatch = 0L, cache = NULL) {
    n <- length(ids)
    if (!n) return(integer(0L))
    if (is.null(cache)) cache <- get_idf_cache(idf_env)
    if (!cache$n_val) return(rep.int(as.integer(nomatch), n))

    ids_int <- idf_coerce_ids(ids)
    if (cache$val_sorted) {
        gi <- idf_val_grp_idx(cache, ids_int)
        counts <- rep.int(as.integer(nomatch), n)
        ok <- !is.na(gi)
        if (any(ok)) counts[ok] <- cache$val_sizes[gi[ok]]
        return(counts)
    }

    v_oids <- .subset2(idf_env$value, "object_id")
    g <- collapse::GRP(v_oids, sort = FALSE, return.groups = TRUE, return.order = FALSE)
    m <- collapse::fmatch(ids_int, grp_group_values(g))
    counts <- g$group.sizes[m]
    if (anyNA(counts)) counts[is.na(counts)] <- as.integer(nomatch)
    counts
}
# }}}
# idf_unsorted_match_rows {{{
idf_unsorted_match_rows <- function(col, ids_int) {
    hit <- if (length(col)) col %iin% ids_int else integer(0L)
    if (!length(hit)) return(NULL)
    g <- collapse::GRP(col[hit], sort = FALSE, return.groups = TRUE, return.order = FALSE)
    list(
        g = g,
        grp_rows = collapse::gsplit(hit, g),
        m = collapse::fmatch(ids_int, grp_group_values(g))
    )
}
# }}}
# idf_slice_rows_na_pad {{{
idf_slice_rows_na_pad <- function(dt, col_name, ids_int, match_idx, sizes_ok, matched_rows) {
    n <- length(ids_int)
    na_mask <- is.na(match_idx)
    if (!any(na_mask)) {
        return(collapse::ss(dt, matched_rows, check = FALSE))
    }

    ok <- !na_mask
    sizes <- rep.int(1L, n)
    if (any(ok)) sizes[ok] <- sizes_ok
    ends_out <- cumsum(sizes)
    starts_out <- ends_out - sizes + 1L
    row_idx <- rep.int(NA_integer_, ends_out[[n]])
    if (any(ok)) {
        row_idx[sequence(sizes[ok], from = starts_out[ok])] <- matched_rows
    }
    out <- collapse::ss(dt, row_idx, check = TRUE)
    set(out, starts_out[na_mask], col_name, ids_int[na_mask])
    out
}
# }}}
# idf_table_slice_by {{{
idf_table_slice_by <- function(dt, col_name, ids_int, drop_nomatch = TRUE, order = c("input", "table")) {
    order <- idf_parse_order(order)
    n <- length(ids_int)
    if (!n) return(collapse::ss(dt, integer(0L), check = FALSE))

    col <- .subset2(dt, col_name)
    if (identical(order, "table")) {
        hit <- if (nrow(dt)) col %iin% ids_int else integer(0L)
        if (drop_nomatch) return(collapse::ss(dt, hit, check = FALSE))
        u_ids <- collapse::funique(ids_int)
        miss <- u_ids[collapse::whichNA(collapse::fmatch(u_ids, col[hit]))]
        if (!length(miss)) return(collapse::ss(dt, hit, check = FALSE))
        row_idx <- c(hit, rep.int(NA_integer_, length(miss)))
        out <- collapse::ss(dt, row_idx, check = TRUE)
        set(out, seq.int(length(hit) + 1L, length(row_idx)), col_name, miss)
        return(out)
    }

    if (n == 1L) {
        id <- ids_int[[1L]]
        rows <- collapse::whichv(col, id)
        if (length(rows)) return(collapse::ss(dt, rows, check = FALSE))
        if (drop_nomatch) return(collapse::ss(dt, integer(0L), check = FALSE))
        out <- collapse::ss(dt, NA_integer_, check = TRUE)
        set(out, 1L, col_name, id)
        return(out)
    }

    matched <- idf_unsorted_match_rows(col, ids_int)
    if (is.null(matched)) {
        if (drop_nomatch) return(collapse::ss(dt, integer(0L), check = FALSE))
        out <- collapse::ss(dt, rep.int(NA_integer_, n), check = TRUE)
        set(out, NULL, col_name, ids_int)
        return(out)
    }

    m <- matched$m
    grp_rows <- matched$grp_rows
    if (drop_nomatch) {
        if (anyNA(m)) m <- m[!is.na(m)]
        if (!length(m)) return(collapse::ss(dt, integer(0L), check = FALSE))
        return(collapse::ss(dt, unlist(grp_rows[m], use.names = FALSE), check = FALSE))
    }

    ok <- !is.na(m)
    m_ok <- m[ok]
    idf_slice_rows_na_pad(
        dt, col_name, ids_int, m,
        if (length(m_ok)) matched$g$group.sizes[m_ok] else integer(0L),
        if (length(m_ok)) unlist(grp_rows[m_ok], use.names = FALSE) else integer(0L)
    )
}
# }}}
# idf_value_rows {{{
idf_value_rows <- function(idf_env, ids, order = c("input", "table"), cache = NULL) {
    order <- idf_parse_order(order)
    n <- length(ids)
    if (!n) return(integer(0L))
    if (is.null(cache)) cache <- get_idf_cache(idf_env)
    if (!cache$n_val) return(integer(0L))

    ids_int <- idf_coerce_ids(ids)

    if (cache$val_sorted) {
        gi <- idf_val_grp_idx(cache, ids_int)
        if (n == 1L) {
            if (is.na(gi)) return(integer(0L))
            return(seq.int(cache$val_starts[[gi]], cache$val_ends[[gi]]))
        }
        if (anyNA(gi)) gi <- gi[!is.na(gi)]
        if (!length(gi)) return(integer(0L))
        if (identical(order, "table") && length(gi) > 1L) {
            gi <- sort.int(collapse::funique(gi))
        }
        return(sequence(cache$val_sizes[gi], from = cache$val_starts[gi]))
    }

    val_oids <- .subset2(idf_env$value, "object_id")
    if (n == 1L) return(collapse::whichv(val_oids, ids_int[[1L]]))
    if (identical(order, "table")) return(val_oids %iin% ids_int)

    matched <- idf_unsorted_match_rows(val_oids, ids_int)
    if (is.null(matched)) return(integer(0L))
    m <- matched$m
    if (anyNA(m)) m <- m[!is.na(m)]
    if (!length(m)) return(integer(0L))
    unlist(matched$grp_rows[m], use.names = FALSE)
}
# }}}
# idf_value_slice {{{
idf_value_slice <- function(idf_env, ids, nomatch = NULL, order = c("input", "table"), cache = NULL) {
    order <- idf_parse_order(order)
    drop_nomatch <- idf_parse_nomatch(nomatch)
    val <- idf_env$value
    n <- length(ids)
    if (!n) return(collapse::ss(val, integer(0L), check = FALSE))

    if (is.null(cache)) cache <- get_idf_cache(idf_env)

    if (drop_nomatch) {
        rows <- idf_value_rows(idf_env, ids, order = order, cache = cache)
        return(collapse::ss(val, rows, check = FALSE))
    }

    ids_int <- idf_coerce_ids(ids)
    if (!cache$val_sorted) {
        return(idf_table_slice_by(val, "object_id", ids_int, drop_nomatch = FALSE, order = order))
    }

    gi <- idf_val_grp_idx(cache, ids_int)
    if (identical(order, "table")) {
        na_mask <- is.na(gi)
        gi_ok <- gi[!na_mask]
        if (length(gi_ok) > 1L) gi_ok <- sort.int(collapse::funique(gi_ok))
        hit_rows <- if (length(gi_ok)) {
            sequence(cache$val_sizes[gi_ok], from = cache$val_starts[gi_ok])
        } else {
            integer(0L)
        }
        if (!any(na_mask)) return(collapse::ss(val, hit_rows, check = FALSE))
        miss <- collapse::funique(ids_int[na_mask])
        row_idx <- c(hit_rows, rep.int(NA_integer_, length(miss)))
        out <- collapse::ss(val, row_idx, check = TRUE)
        set(out, seq.int(length(hit_rows) + 1L, length(row_idx)), "object_id", miss)
        return(out)
    }

    if (n == 1L) {
        if (is.na(gi)) {
            out <- collapse::ss(val, NA_integer_, check = TRUE)
            set(out, 1L, "object_id", ids_int[[1L]])
            return(out)
        }
        return(collapse::ss(val, seq.int(cache$val_starts[[gi]], cache$val_ends[[gi]]), check = FALSE))
    }

    ok <- !is.na(gi)
    gi_ok <- gi[ok]
    idf_slice_rows_na_pad(
        val, "object_id", ids_int, gi,
        if (length(gi_ok)) cache$val_sizes[gi_ok] else integer(0L),
        if (length(gi_ok)) sequence(cache$val_sizes[gi_ok], from = cache$val_starts[gi_ok]) else integer(0L)
    )
}
# }}}
# idf_ref_slice {{{
idf_ref_slice <- function(idf_env, ids, by = c("object_id", "src_object_id", "value_id", "src_value_id"),
                          nomatch = 0L, order = c("input", "table")) {
    by <- match.arg(by)
    order <- idf_parse_order(order)
    drop_nomatch <- idf_parse_nomatch(nomatch)
    ref <- idf_env$reference
    if (!length(ids)) return(collapse::ss(ref, integer(0L), check = FALSE))
    ids_int <- idf_coerce_ids(ids)
    idf_table_slice_by(ref, by, ids_int, drop_nomatch = drop_nomatch, order = order)
}
# }}}

# vim: set fdm=marker:
