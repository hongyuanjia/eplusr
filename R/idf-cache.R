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
# get_idf_cache {{{
get_idf_cache <- function(idf_env) {
    obj <- idf_env$object
    val <- idf_env$value
    n_obj <- nrow(obj)
    n_val <- nrow(val)

    obj_ids <- .subset2(obj, "object_id")
    val_ids <- .subset2(val, "value_id")
    val_oids <- .subset2(val, "object_id")

    first_oid <- if (n_obj) obj_ids[[1L]] else 0L
    mid_oid <- if (n_obj) obj_ids[[(n_obj + 1L) %/% 2L]] else 0L
    last_oid <- if (n_obj) obj_ids[[n_obj]] else 0L
    first_vid <- if (n_val) val_ids[[1L]] else 0L
    mid_vid <- if (n_val) val_ids[[(n_val + 1L) %/% 2L]] else 0L
    last_vid <- if (n_val) val_ids[[n_val]] else 0L
    first_val_oid <- if (n_val) val_oids[[1L]] else 0L
    mid_val_oid <- if (n_val) val_oids[[(n_val + 1L) %/% 2L]] else 0L
    last_val_oid <- if (n_val) val_oids[[n_val]] else 0L

    if (is.environment(idf_env)) {
        cache <- get0(".idf_cache", envir = idf_env, inherits = FALSE)
        if (!is.null(cache) &&
            identical(cache$n_obj, n_obj) &&
            identical(cache$n_val, n_val) &&
            identical(cache$first_oid, first_oid) &&
            identical(cache$mid_oid, mid_oid) &&
            identical(cache$last_oid, last_oid) &&
            identical(cache$first_vid, first_vid) &&
            identical(cache$mid_vid, mid_vid) &&
            identical(cache$last_vid, last_vid) &&
            identical(cache$first_val_oid, first_val_oid) &&
            identical(cache$mid_val_oid, mid_val_oid) &&
            identical(cache$last_val_oid, last_val_oid)) {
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
        first_oid = first_oid,
        mid_oid = mid_oid,
        last_oid = last_oid,
        first_vid = first_vid,
        mid_vid = mid_vid,
        last_vid = last_vid,
        first_val_oid = first_val_oid,
        mid_val_oid = mid_val_oid,
        last_val_oid = last_val_oid,
        obj_id_seq = obj_id_seq,
        oid_to_row = oid_to_row,
        max_oid = max_oid,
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
idf_object_rows <- function(idf_env, ids, cache = NULL) {
    n <- length(ids)
    if (!n) return(integer(0L))
    if (is.null(cache)) cache <- get_idf_cache(idf_env)
    if (!cache$n_obj) return(rep.int(NA_integer_, n))

    if (n == 1L) {
        id <- ids[[1L]]
        if (is.na(id)) return(NA_integer_)
        if (!is.integer(id)) {
            if (!is.numeric(id)) return(NA_integer_)
            id_int <- suppressWarnings(as.integer(id))
            if (is.na(id_int) || id_int != id) return(NA_integer_)
            id <- id_int
        }
        if (cache$obj_id_seq) {
            return(if (id >= 1L && id <= cache$n_obj) id else NA_integer_)
        }
        if (!is.null(cache$oid_to_row)) {
            return(if (id >= 1L && id <= cache$max_oid) cache$oid_to_row[[id]] else NA_integer_)
        }
        return(collapse::fmatch(id, .subset2(idf_env$object, "object_id")))
    }

    ids_int <- idf_coerce_ids(ids)
    if (cache$obj_id_seq) {
        rng <- collapse::frange(ids_int, na.rm = FALSE)
        if (!anyNA(rng) && rng[[1L]] >= 1L && rng[[2L]] <= cache$n_obj) {
            return(ids_int)
        }
        out <- ids_int
        bad <- is.na(out) | out < 1L | out > cache$n_obj
        out[bad] <- NA_integer_
        return(out)
    }

    if (!is.null(cache$oid_to_row)) {
        rng <- collapse::frange(ids_int, na.rm = FALSE)
        if (!anyNA(rng) && rng[[1L]] >= 1L && rng[[2L]] <= cache$max_oid) {
            return(cache$oid_to_row[ids_int])
        }
        out <- rep.int(NA_integer_, n)
        ok <- which(!is.na(ids_int) & ids_int >= 1L & ids_int <= cache$max_oid)
        if (length(ok)) out[ok] <- cache$oid_to_row[ids_int[ok]]
        return(out)
    }

    collapse::fmatch(ids_int, .subset2(idf_env$object, "object_id"))
}
# }}}
# idf_val_grp_idx {{{
idf_val_grp_idx <- function(cache, ids_int) {
    n <- length(ids_int)
    if (!n || !cache$n_val_grp) return(rep.int(NA_integer_, n))

    if (n == 1L) {
        id <- ids_int[[1L]]
        if (is.na(id)) return(NA_integer_)
        if (cache$val_id_seq) {
            return(if (id >= 1L && id <= cache$n_val_grp) id else NA_integer_)
        }
        if (!is.null(cache$val_oid_to_grp)) {
            return(if (id >= 1L && id <= cache$max_val_oid) cache$val_oid_to_grp[[id]] else NA_integer_)
        }
        return(collapse::fmatch(id, cache$val_ids))
    }

    if (cache$val_id_seq) {
        rng <- collapse::frange(ids_int, na.rm = FALSE)
        if (!anyNA(rng) && rng[[1L]] >= 1L && rng[[2L]] <= cache$n_val_grp) {
            return(ids_int)
        }
        out <- ids_int
        bad <- is.na(out) | out < 1L | out > cache$n_val_grp
        out[bad] <- NA_integer_
        return(out)
    }

    if (!is.null(cache$val_oid_to_grp)) {
        rng <- collapse::frange(ids_int, na.rm = FALSE)
        if (!anyNA(rng) && rng[[1L]] >= 1L && rng[[2L]] <= cache$max_val_oid) {
            return(cache$val_oid_to_grp[ids_int])
        }
        out <- rep.int(NA_integer_, n)
        ok <- which(!is.na(ids_int) & ids_int >= 1L & ids_int <= cache$max_val_oid)
        if (length(ok)) out[ok] <- cache$val_oid_to_grp[ids_int[ok]]
        return(out)
    }

    collapse::fmatch(ids_int, cache$val_ids)
}
# }}}
# idf_table_slice_by {{{
idf_table_slice_by <- function(dt, col_name, ids_int, drop_nomatch = TRUE) {
    n <- length(ids_int)
    if (!n) return(collapse::ss(dt, integer(0L), check = FALSE))

    col <- .subset2(dt, col_name)
    if (n == 1L) {
        id <- ids_int[[1L]]
        rows <- collapse::whichv(col, id)
        if (length(rows)) return(collapse::ss(dt, rows, check = FALSE))
        if (drop_nomatch) return(collapse::ss(dt, integer(0L), check = FALSE))
        out <- collapse::ss(dt, NA_integer_, check = TRUE)
        set(out, 1L, col_name, id)
        return(out)
    }

    hit <- if (nrow(dt)) col %iin% ids_int else integer(0L)

    if (!length(hit)) {
        if (drop_nomatch) return(collapse::ss(dt, integer(0L), check = FALSE))
        out <- collapse::ss(dt, rep.int(NA_integer_, n), check = TRUE)
        set(out, NULL, col_name, ids_int)
        return(out)
    }

    g <- collapse::GRP(col[hit], sort = FALSE, return.groups = TRUE, return.order = FALSE)
    grp_rows <- collapse::gsplit(hit, g)
    m <- collapse::fmatch(ids_int, grp_group_values(g))

    if (drop_nomatch) {
        if (anyNA(m)) m <- m[!is.na(m)]
        if (!length(m)) return(collapse::ss(dt, integer(0L), check = FALSE))
        row_idx <- unlist(grp_rows[m], use.names = FALSE)
        return(collapse::ss(dt, row_idx, check = FALSE))
    }

    na_mask <- is.na(m)
    if (!any(na_mask)) {
        row_idx <- unlist(grp_rows[m], use.names = FALSE)
        return(collapse::ss(dt, row_idx, check = FALSE))
    }

    ok <- !na_mask
    sizes <- rep.int(1L, n)
    if (any(ok)) sizes[ok] <- g$group.sizes[m[ok]]
    ends_out <- cumsum(sizes)
    starts_out <- ends_out - sizes + 1L
    row_idx <- rep.int(NA_integer_, ends_out[[n]])
    if (any(ok)) {
        row_idx[sequence(sizes[ok], from = starts_out[ok])] <- unlist(grp_rows[m[ok]], use.names = FALSE)
    }
    out <- collapse::ss(dt, row_idx, check = TRUE)
    set(out, starts_out[na_mask], col_name, ids_int[na_mask])
    out
}
# }}}
# idf_value_rows {{{
idf_value_rows <- function(idf_env, ids, cache = NULL) {
    n <- length(ids)
    if (!n) return(integer(0L))
    if (is.null(cache)) cache <- get_idf_cache(idf_env)
    if (!cache$n_val) return(integer(0L))

    ids_int <- idf_coerce_ids(ids)

    if (cache$val_sorted) {
        if (n == 1L) {
            gi <- idf_val_grp_idx(cache, ids_int)
            if (is.na(gi)) return(integer(0L))
            return(seq.int(cache$val_starts[[gi]], cache$val_ends[[gi]]))
        }
        gi <- idf_val_grp_idx(cache, ids_int)
        if (anyNA(gi)) gi <- gi[!is.na(gi)]
        if (!length(gi)) return(integer(0L))
        return(sequence(cache$val_sizes[gi], from = cache$val_starts[gi]))
    }

    val_oids <- .subset2(idf_env$value, "object_id")
    if (n == 1L) {
        return(collapse::whichv(val_oids, ids_int[[1L]]))
    }

    hit <- val_oids %iin% ids_int
    if (!length(hit)) return(integer(0L))

    g <- collapse::GRP(val_oids[hit], sort = FALSE, return.groups = TRUE, return.order = FALSE)
    grp_rows <- collapse::gsplit(hit, g)
    m <- collapse::fmatch(ids_int, grp_group_values(g))
    if (anyNA(m)) m <- m[!is.na(m)]
    if (!length(m)) return(integer(0L))
    unlist(grp_rows[m], use.names = FALSE)
}
# }}}
# idf_value_slice {{{
idf_value_slice <- function(idf_env, ids, nomatch = NULL, cache = NULL) {
    drop_nomatch <- idf_parse_nomatch(nomatch)
    val <- idf_env$value
    n <- length(ids)
    if (!n) return(collapse::ss(val, integer(0L), check = FALSE))

    if (is.null(cache)) cache <- get_idf_cache(idf_env)

    if (drop_nomatch) {
        rows <- idf_value_rows(idf_env, ids, cache = cache)
        return(collapse::ss(val, rows, check = FALSE))
    }

    ids_int <- idf_coerce_ids(ids)
    if (!cache$val_sorted) {
        return(idf_table_slice_by(val, "object_id", ids_int, drop_nomatch = FALSE))
    }

    gi <- idf_val_grp_idx(cache, ids_int)
    if (n == 1L) {
        if (is.na(gi)) {
            out <- collapse::ss(val, NA_integer_, check = TRUE)
            set(out, 1L, "object_id", ids_int[[1L]])
            return(out)
        }
        return(collapse::ss(val, seq.int(cache$val_starts[[gi]], cache$val_ends[[gi]]), check = FALSE))
    }

    na_mask <- is.na(gi)
    if (!any(na_mask)) {
        row_idx <- sequence(cache$val_sizes[gi], from = cache$val_starts[gi])
        return(collapse::ss(val, row_idx, check = FALSE))
    }

    ok <- !na_mask
    sizes <- rep.int(1L, n)
    if (any(ok)) sizes[ok] <- cache$val_sizes[gi[ok]]
    ends_out <- cumsum(sizes)
    starts_out <- ends_out - sizes + 1L
    row_idx <- rep.int(NA_integer_, ends_out[[n]])
    if (any(ok)) {
        row_idx[sequence(sizes[ok], from = starts_out[ok])] <-
            sequence(sizes[ok], from = cache$val_starts[gi[ok]])
    }
    out <- collapse::ss(val, row_idx, check = TRUE)
    set(out, starts_out[na_mask], "object_id", ids_int[na_mask])
    out
}
# }}}
# idf_ref_slice {{{
idf_ref_slice <- function(idf_env, ids, by = c("object_id", "src_object_id", "value_id", "src_value_id"),
                          nomatch = 0L, cache = NULL) {
    by <- match.arg(by)
    drop_nomatch <- idf_parse_nomatch(nomatch)
    ref <- idf_env$reference
    if (!length(ids)) return(collapse::ss(ref, integer(0L), check = FALSE))
    ids_int <- idf_coerce_ids(ids)
    idf_table_slice_by(ref, by, ids_int, drop_nomatch = drop_nomatch)
}
# }}}

# vim: set fdm=marker:
