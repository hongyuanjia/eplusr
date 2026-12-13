#' @include impl-idf.R
NULL

# IDF STATE-STORE
# idf_table_address {{{
idf_table_address <- function(dt) {
    if (is.null(dt)) "" else data.table::address(dt)
}
# }}}
# idf_state_get {{{
idf_state_get <- function(idf_env) {
    if (!is.environment(idf_env)) return(NULL)
    st <- get0(".idf_state", envir = idf_env, inherits = FALSE)
    if (is.environment(st) && isTRUE(st$managed)) st else NULL
}
# }}}
# idf_state_init {{{
idf_state_init <- function(idf_env, log = NULL) {
    if (!is.environment(idf_env)) return(invisible(idf_env))
    st <- new.env(hash = FALSE, parent = emptyenv())
    st$managed <- TRUE
    st$generation <- 1L
    st$shared_obj <- FALSE
    st$shared_val <- FALSE
    st$shared_ref <- FALSE
    st$cache_shared <- FALSE
    st$obj_name_shared <- FALSE
    st$cow_share_seq <- 0L
    st$batch_depth <- 0L
    st$batch_dirty <- FALSE
    st$batch_structural <- FALSE
    st$batch_name_changed <- FALSE
    st$batch_dirty_oids <- integer(0L)
    st$last_full_inval_gen <- 1L
    st$dirty_log_gen <- integer(0L)
    st$dirty_log_oids <- list()
    st$log <- if (is.environment(log)) log else NULL
    st$obj_addr <- idf_table_address(idf_env$object)
    st$val_addr <- idf_table_address(idf_env$value)
    st$ref_addr <- idf_table_address(idf_env$reference)
    idf_env$.idf_state <- st
    invisible(idf_env)
}
# }}}
# idf_cache_shallow_clone {{{
idf_cache_shallow_clone <- function(cache) {
    out <- new.env(hash = TRUE, parent = emptyenv(), size = 32L)
    for (nm in ls(cache, all.names = TRUE)) {
        assign(nm, get(nm, envir = cache, inherits = FALSE), envir = out)
    }
    out
}
# }}}
# idf_cache_clone_obj_name_env {{{
idf_cache_clone_obj_name_env <- function(src_nm) {
    if (is.null(src_nm)) return(NULL)
    lst <- as.list.environment(src_nm, all.names = TRUE)
    if (length(lst)) {
        list2env(lst, hash = TRUE, parent = emptyenv())
    } else {
        new.env(hash = TRUE, parent = emptyenv(), size = 1L)
    }
}
# }}}
# idf_cache_clone_for_write {{{
idf_cache_clone_for_write <- function(idf_env, st, cache, clone_names = FALSE) {
    if (isTRUE(st$cache_shared)) {
        cache <- idf_cache_shallow_clone(cache)
        if (isTRUE(clone_names)) {
            cache$obj_name_env <- idf_cache_clone_obj_name_env(cache$obj_name_env)
            st$obj_name_shared <- FALSE
        } else {
            st$obj_name_shared <- !is.null(cache$obj_name_env)
        }
        idf_env$.idf_cache <- cache
        st$cache_shared <- FALSE
    } else if (isTRUE(clone_names) && isTRUE(st$obj_name_shared)) {
        cache$obj_name_env <- idf_cache_clone_obj_name_env(cache$obj_name_env)
        st$obj_name_shared <- FALSE
    }
    cache
}
# }}}
# idf_cache_recount_obj_names {{{
idf_cache_recount_obj_names <- function(idf_env, env, recount) {
    if (!length(recount)) return(invisible(env))
    recount <- collapse::funique(recount)
    obj_nms <- .subset2(idf_env$object, "object_name_lower")
    for (nm in recount) {
        rem <- collapse::whichv(obj_nms, nm)
        n_rem <- length(rem)
        if (n_rem == 0L) {
            if (exists(nm, envir = env, inherits = FALSE)) rm(list = nm, envir = env)
        } else if (n_rem == 1L) {
            assign(nm, rem[[1L]], envir = env)
        } else {
            assign(nm, -1L, envir = env)
        }
    }
    invisible(env)
}
# }}}
# idf_cache_add_obj_names {{{
idf_cache_add_obj_names <- function(env, obj_rows, new_names) {
    n <- length(obj_rows)
    if (!n) return(invisible(env))
    for (k in seq_len(n)) {
        nm <- new_names[[k]]
        if (!is.na(nm) && nzchar(nm)) {
            if (exists(nm, envir = env, inherits = FALSE)) {
                assign(nm, -1L, envir = env)
            } else {
                assign(nm, obj_rows[[k]], envir = env)
            }
        }
    }
    invisible(env)
}
# }}}
# idf_cache_del_obj_names {{{
idf_cache_del_obj_names <- function(idf_env, env, del_names) {
    n <- length(del_names)
    if (!n) return(invisible(env))
    recount <- character(0L)
    for (k in seq_len(n)) {
        nm <- del_names[[k]]
        if (!is.na(nm) && nzchar(nm)) {
            cur <- get0(nm, envir = env, inherits = FALSE, ifnotfound = 0L)
            if (cur > 0L) {
                rm(list = nm, envir = env)
            } else if (cur == -1L) {
                recount <- c(recount, nm)
            }
        }
    }
    idf_cache_recount_obj_names(idf_env, env, recount)
}
# }}}
# idf_cache_rename_obj_names {{{
idf_cache_rename_obj_names <- function(idf_env, env, obj_rows, old_names, new_names) {
    n <- length(obj_rows)
    if (!n) return(invisible(env))
    recount <- character(0L)
    for (k in seq_len(n)) {
        old_nm <- old_names[[k]]
        new_nm <- new_names[[k]]
        if (identical(old_nm, new_nm)) next
        if (!is.na(old_nm) && nzchar(old_nm)) {
            cur <- get0(old_nm, envir = env, inherits = FALSE, ifnotfound = 0L)
            if (cur == obj_rows[[k]]) {
                rm(list = old_nm, envir = env)
            } else if (cur == -1L) {
                recount <- c(recount, old_nm)
            }
        }
    }
    for (k in seq_len(n)) {
        old_nm <- old_names[[k]]
        new_nm <- new_names[[k]]
        if (identical(old_nm, new_nm)) next
        if (!is.na(new_nm) && nzchar(new_nm)) {
            if (exists(new_nm, envir = env, inherits = FALSE)) {
                assign(new_nm, -1L, envir = env)
            } else {
                assign(new_nm, obj_rows[[k]], envir = env)
            }
        }
    }
    idf_cache_recount_obj_names(idf_env, env, recount)
}
# }}}
# idf_state_record_dirty {{{
idf_state_record_dirty <- function(st, structural = TRUE, name_changed = structural, dirty_oids = NULL) {
    if (isTRUE(structural) || isTRUE(name_changed) || is.null(dirty_oids)) {
        st$last_full_inval_gen <- st$generation
        st$dirty_log_gen <- integer(0L)
        st$dirty_log_oids <- list()
        return(invisible(st))
    }
    if (length(dirty_oids)) {
        n_log <- length(st$dirty_log_gen)
        if (n_log >= 256L) {
            st$last_full_inval_gen <- st$generation
            st$dirty_log_gen <- integer(0L)
            st$dirty_log_oids <- list()
        } else {
            st$dirty_log_gen <- c(st$dirty_log_gen, st$generation)
            st$dirty_log_oids[[n_log + 1L]] <- as.integer(dirty_oids)
        }
    }
    invisible(st)
}
# }}}
# idf_state_apply_log {{{
idf_state_apply_log <- function(log, action, modified = NULL) {
    if (!is.environment(log) || identical(action, "none")) return(invisible(log))
    if (identical(action, "add")) {
        if (length(modified)) log_new_order(log, modified)
    } else if (identical(action, "modify")) {
        if (length(modified)) log_add_order(log, modified)
    } else if (identical(action, "del")) {
        if (length(modified)) log_del_order(log, modified)
    } else if (identical(action, "reorder")) {
        if (length(modified)) log_reorder(log, modified)
    }
    log_unsaved(log)
    log_new_uuid(log)
    invisible(log)
}
# }}}
# idf_ref_index_append_sorted {{{
idf_ref_index_append_sorted <- function(r_idx, add_ids, n_ref_old, n_ref_new, cur_ref) {
    if (!is.integer(add_ids) || anyNA(add_ids) || is.unsorted(add_ids) ||
        (r_idx$n_grp > 0L && add_ids[[1L]] <= r_idx$grp_ids[[r_idx$n_grp]])) {
        return(NULL)
    }
    g_r <- collapse::GRP(add_ids, sort = FALSE, return.groups = TRUE, return.order = FALSE)
    ng <- grp_group_values(g_r)
    ns <- n_ref_old + g_r$group.starts
    nz <- g_r$group.sizes
    ne <- ns + nz - 1L
    n_og <- r_idx$n_grp
    n_ng <- n_og + g_r$N.groups
    r_idx$n_ref <- n_ref_new
    r_idx$ref_addr <- cur_ref
    r_idx$starts <- c(r_idx$starts, ns)
    r_idx$ends <- c(r_idx$ends, ne)
    r_idx$sizes <- c(r_idx$sizes, nz)
    r_idx$grp_ids <- c(r_idx$grp_ids, ng)
    r_idx$n_grp <- n_ng
    if (!is.null(r_idx$id_to_grp)) {
        max_r <- ng[[length(ng)]]
        dense_cap <- max(65536, 4 * n_ng)
        if (ng[[1L]] >= 1L && max_r <= dense_cap) {
            rmap <- r_idx$id_to_grp
            if (max_r > length(rmap)) {
                new_len <- min(as.integer(dense_cap), max(max_r, length(rmap) * 2L))
                rmap <- c(rmap, rep.int(NA_integer_, new_len - length(rmap)))
            }
            rmap[ng] <- seq.int(n_og + 1L, n_ng)
            r_idx$id_to_grp <- rmap
            if (max_r > r_idx$max_id) r_idx$max_id <- max_r
        } else {
            r_idx$id_to_grp <- NULL
            r_idx$max_id <- 0L
        }
    }
    r_idx
}
# }}}
# idf_cache_apply_delta {{{
idf_cache_apply_delta <- function(idf_env, st, cache_delta, cur_obj, cur_val, cur_ref,
                                  obj_changed, val_changed, ref_changed, update_gen = TRUE,
                                  prev_ref = NULL) {
    cache <- get0(".idf_cache", envir = idf_env, inherits = FALSE)
    if (is.null(cache) || !isTRUE(cache$managed)) return(FALSE)

    op <- cache_delta$op
    obj <- idf_env$object
    val <- idf_env$value
    ref <- idf_env$reference
    n_obj_new <- nrow(obj)
    n_val_new <- nrow(val)
    n_obj_old <- cache$n_obj
    n_val_old <- cache$n_val

    if (identical(op, "rename") || identical(op, "patch")) {
        if (!identical(n_obj_old, n_obj_new) || !identical(n_val_old, n_val_new)) {
            return(FALSE)
        }
        has_nm_delta <- !is.null(cache_delta$obj_rows) && !is.null(cache_delta$old_names) && !is.null(cache_delta$new_names)
        cache <- idf_cache_clone_for_write(idf_env, st, cache, clone_names = has_nm_delta)
        if (isTRUE(update_gen)) cache$generation <- st$generation
        cache$obj_addr <- cur_obj
        cache$val_addr <- cur_val
        if (has_nm_delta) {
            if (!is.null(cache$obj_name_env)) {
                idf_cache_rename_obj_names(idf_env, cache$obj_name_env,
                    cache_delta$obj_rows, cache_delta$old_names, cache_delta$new_names)
            }
        } else if (isTRUE(cache_delta$clear_obj_name)) {
            cache$obj_name_env <- NULL
            st$obj_name_shared <- FALSE
        }
        if (ref_changed) {
            cache$ref_by_oid <- NULL
            cache$ref_by_src_oid <- NULL
        }
        return(TRUE)
    }

    if (identical(op, "append")) {
        n_add_obj <- n_obj_new - n_obj_old
        n_add_val <- n_val_new - n_val_old
        if (n_add_obj < 0L || n_add_val < 0L) return(FALSE)

        cache <- idf_cache_clone_for_write(idf_env, st, cache, clone_names = (n_add_obj > 0L))

        if (n_add_obj > 0L) {
            add_rows <- seq.int(n_obj_old + 1L, n_obj_new)
            add_oids <- .subset2(obj, "object_id")[add_rows]
            if (!is.integer(add_oids) || anyNA(add_oids)) return(FALSE)

            if (isTRUE(cache$obj_id_seq)) {
                if (identical(add_oids, add_rows)) {
                    cache$max_oid <- n_obj_new
                } else {
                    # Transition from sequential to dense map if feasible
                    max_o <- collapse::fmax(add_oids, na.rm = FALSE)
                    min_o <- collapse::fmin(add_oids, na.rm = FALSE)
                    dense_cap <- max(65536, 4 * n_obj_new)
                    if (min_o >= 1L && max_o <= dense_cap && !collapse::any_duplicated(add_oids) &&
                        (n_obj_old == 0L || min_o > n_obj_old)) {
                        cap <- min(as.integer(dense_cap), max(max_o, n_obj_new * 2L))
                        oid_map <- rep.int(NA_integer_, cap)
                        if (n_obj_old > 0L) oid_map[seq_len(n_obj_old)] <- seq_len(n_obj_old)
                        oid_map[add_oids] <- add_rows
                        cache$obj_id_seq <- FALSE
                        cache$oid_to_row <- oid_map
                        cache$max_oid <- max(n_obj_old, max_o)
                    } else {
                        return(FALSE)
                    }
                }
            } else if (!is.null(cache$oid_to_row)) {
                rng_o <- collapse::frange(add_oids, na.rm = FALSE)
                min_o <- rng_o[[1L]]
                max_o <- rng_o[[2L]]
                dense_cap <- max(65536, 4 * n_obj_new)
                if (min_o >= 1L && max_o <= dense_cap && !collapse::any_duplicated(add_oids)) {
                    oid_map <- cache$oid_to_row
                    cur_len <- length(oid_map)
                    if (max_o > cur_len) {
                        new_len <- min(as.integer(dense_cap), max(max_o, cur_len * 2L))
                        oid_map <- c(oid_map, rep.int(NA_integer_, new_len - cur_len))
                    }
                    oid_map[add_oids] <- add_rows
                    cache$oid_to_row <- oid_map
                    if (max_o > cache$max_oid) cache$max_oid <- max_o
                } else {
                    cache$oid_to_row <- NULL
                    cache$max_oid <- 0L
                }
            }

            if (!is.null(cache$obj_name_env)) {
                idf_cache_add_obj_names(cache$obj_name_env, add_rows,
                    .subset2(obj, "object_name_lower")[add_rows])
            }
        }

        if (n_add_val > 0L) {
            add_vrows <- seq.int(n_val_old + 1L, n_val_new)
            add_vids <- .subset2(val, "value_id")[add_vrows]
            add_voids <- .subset2(val, "object_id")[add_vrows]
            if (isTRUE(cache$val_vid_seq)) {
                cache$val_vid_seq <- is.integer(add_vids) && identical(add_vids, add_vrows)
            }
            if (isTRUE(cache$val_sorted)) {
                if (is.integer(add_voids) && !anyNA(add_voids) && !is.unsorted(add_voids) &&
                    (cache$n_val_grp == 0L || add_voids[[1L]] > cache$val_ids[[cache$n_val_grp]])) {
                    g_new <- collapse::GRP(add_voids, sort = FALSE, return.groups = TRUE, return.order = FALSE)
                    new_gids <- grp_group_values(g_new)
                    new_starts <- n_val_old + g_new$group.starts
                    new_sizes <- g_new$group.sizes
                    new_ends <- new_starts + new_sizes - 1L
                    n_old_grp <- cache$n_val_grp
                    n_add_grp <- g_new$N.groups
                    n_new_grp <- n_old_grp + n_add_grp

                    cache$val_starts <- c(cache$val_starts, new_starts)
                    cache$val_ends <- c(cache$val_ends, new_ends)
                    cache$val_sizes <- c(cache$val_sizes, new_sizes)
                    cache$val_ids <- c(cache$val_ids, new_gids)
                    cache$n_val_grp <- n_new_grp

                    if (isTRUE(cache$val_id_seq)) {
                        if (identical(new_gids, seq.int(n_old_grp + 1L, length.out = n_add_grp))) {
                            cache$max_val_oid <- n_new_grp
                        } else {
                            max_vo <- new_gids[[n_add_grp]]
                            dense_cap <- max(65536, 4 * n_new_grp)
                            if (new_gids[[1L]] >= 1L && max_vo <= dense_cap) {
                                cap <- min(as.integer(dense_cap), max(max_vo, n_new_grp * 2L))
                                vmap <- rep.int(NA_integer_, cap)
                                if (n_old_grp > 0L) vmap[seq_len(n_old_grp)] <- seq_len(n_old_grp)
                                vmap[new_gids] <- seq.int(n_old_grp + 1L, n_new_grp)
                                cache$val_id_seq <- FALSE
                                cache$val_oid_to_grp <- vmap
                                cache$max_val_oid <- max_vo
                            } else {
                                cache$val_id_seq <- FALSE
                                cache$val_oid_to_grp <- NULL
                                cache$max_val_oid <- 0L
                            }
                        }
                    } else if (!is.null(cache$val_oid_to_grp)) {
                        max_vo <- new_gids[[n_add_grp]]
                        dense_cap <- max(65536, 4 * n_new_grp)
                        if (new_gids[[1L]] >= 1L && max_vo <= dense_cap) {
                            vmap <- cache$val_oid_to_grp
                            cur_len <- length(vmap)
                            if (max_vo > cur_len) {
                                new_len <- min(as.integer(dense_cap), max(max_vo, cur_len * 2L))
                                vmap <- c(vmap, rep.int(NA_integer_, new_len - cur_len))
                            }
                            vmap[new_gids] <- seq.int(n_old_grp + 1L, n_new_grp)
                            cache$val_oid_to_grp <- vmap
                            if (max_vo > cache$max_val_oid) cache$max_val_oid <- max_vo
                        } else {
                            cache$val_oid_to_grp <- NULL
                            cache$max_val_oid <- 0L
                        }
                    }
                } else {
                    return(FALSE)
                }
            }
        }

        if (ref_changed) {
            r_oid <- cache$ref_by_oid
            if (isTRUE(cache_delta$ref_appended) && !is.null(r_oid) && isTRUE(r_oid$is_sorted) &&
                isTRUE(r_oid$managed) && is.null(r_oid$extra_rows) &&
                (is.null(prev_ref) || identical(r_oid$ref_addr, prev_ref)) &&
                nrow(ref) > r_oid$n_ref) {
                n_ref_old <- r_oid$n_ref
                n_ref_new <- nrow(ref)
                add_roids <- .subset2(ref, "object_id")[seq.int(n_ref_old + 1L, n_ref_new)]
                cache$ref_by_oid <- idf_ref_index_append_sorted(r_oid, add_roids, n_ref_old, n_ref_new, cur_ref)
            } else {
                cache$ref_by_oid <- NULL
            }

            # Conservative incremental maintenance of ref_by_src_oid on pure reference appends
            # (CoW-safe: cache was already cloned via idf_cache_clone_for_write and r_src is a value list)
            r_src <- cache$ref_by_src_oid
            if (isTRUE(cache_delta$ref_appended) && !is.null(r_src) && isTRUE(r_src$managed) &&
                (is.null(prev_ref) || identical(r_src$ref_addr, prev_ref)) &&
                nrow(ref) > r_src$n_ref) {
                n_ref_old <- r_src$n_ref
                n_ref_new <- nrow(ref)
                add_rrows <- seq.int(n_ref_old + 1L, n_ref_new)
                add_sids <- .subset2(ref, "src_object_id")[add_rrows]
                if (is.integer(add_sids)) {
                    r_sorted <- if (isTRUE(r_src$is_sorted) && is.null(r_src$extra_rows)) {
                        idf_ref_index_append_sorted(r_src, add_sids, n_ref_old, n_ref_new, cur_ref)
                    } else {
                        NULL
                    }
                    if (!is.null(r_sorted)) {
                        cache$ref_by_src_oid <- r_sorted
                    } else {
                        new_extra_ids <- if (is.null(r_src$extra_ids)) add_sids else c(r_src$extra_ids, add_sids)
                        new_extra_rows <- if (is.null(r_src$extra_rows)) add_rrows else c(r_src$extra_rows, add_rrows)
                        max_extra <- max(256L, as.integer(n_ref_new %/% 16L))
                        if (length(new_extra_rows) <= max_extra) {
                            r_src$n_ref <- n_ref_new
                            r_src$ref_addr <- cur_ref
                            r_src$extra_ids <- new_extra_ids
                            r_src$extra_rows <- new_extra_rows
                            cache$ref_by_src_oid <- r_src
                        } else {
                            cache$ref_by_src_oid <- NULL
                        }
                    }
                } else {
                    cache$ref_by_src_oid <- NULL
                }
            } else {
                cache$ref_by_src_oid <- NULL
            }
        }

        cache$n_obj <- n_obj_new
        cache$n_val <- n_val_new
        cache$obj_addr <- cur_obj
        cache$val_addr <- cur_val
        if (isTRUE(update_gen)) cache$generation <- st$generation
        return(TRUE)
    }

    if (identical(op, "delete")) {
        drop_obj <- cache_delta$drop_obj
        del_oids <- cache_delta$del_oids
        drop_val <- cache_delta$drop_val
        if (n_obj_new != n_obj_old - length(drop_obj) || n_val_new != n_val_old - length(drop_val)) {
            return(FALSE)
        }

        is_tail_obj <- length(drop_obj) > 0L && drop_obj[[1L]] == n_obj_new + 1L
        cache <- idf_cache_clone_for_write(idf_env, st, cache, clone_names = is_tail_obj)

        if (length(drop_obj)) {
            if (n_obj_new == 0L) {
                cache$obj_id_seq <- TRUE
                cache$oid_to_row <- NULL
                cache$max_oid <- 0L
                if (!is.null(cache$obj_name_env)) {
                    cache$obj_name_env <- new.env(hash = TRUE, parent = emptyenv(), size = 1L)
                    st$obj_name_shared <- FALSE
                }
            } else if (isTRUE(cache$obj_id_seq) && is_tail_obj) {
                cache$max_oid <- n_obj_new
            } else {
                cache$obj_id_seq <- FALSE
                if (is_tail_obj && !is.null(cache$oid_to_row)) {
                    oid_map <- cache$oid_to_row
                    ok_d <- del_oids[!is.na(del_oids) & del_oids >= 1L & del_oids <= length(oid_map)]
                    if (length(ok_d)) oid_map[ok_d] <- NA_integer_
                    cache$oid_to_row <- oid_map
                } else {
                    surv_oids <- .subset2(obj, "object_id")
                    rng_o <- collapse::frange(surv_oids, na.rm = FALSE)
                    dense_cap <- max(65536, 4 * n_obj_new)
                    if (!anyNA(rng_o) && rng_o[[1L]] >= 1L && rng_o[[2L]] <= dense_cap) {
                        max_o <- rng_o[[2L]]
                        oid_map <- rep.int(NA_integer_, max_o)
                        oid_map[surv_oids] <- seq_len(n_obj_new)
                        cache$oid_to_row <- oid_map
                        cache$max_oid <- max_o
                    } else {
                        cache$oid_to_row <- NULL
                        cache$max_oid <- 0L
                    }
                }
            }

            if (n_obj_new > 0L && !is.null(cache$obj_name_env)) {
                if (is_tail_obj && !is.null(cache_delta$del_names)) {
                    idf_cache_del_obj_names(idf_env, cache$obj_name_env, cache_delta$del_names)
                } else {
                    cache$obj_name_env <- NULL
                    st$obj_name_shared <- FALSE
                }
            }
        }

        if (length(drop_val)) {
            is_tail_val <- drop_val[[1L]] == n_val_new + 1L
            if (isTRUE(cache$val_vid_seq)) {
                cache$val_vid_seq <- (n_val_new == 0L) || is_tail_val
            }
            if (isTRUE(cache$val_sorted)) {
                if (n_val_new == 0L) {
                    cache$val_starts <- integer(0L)
                    cache$val_ends <- integer(0L)
                    cache$val_sizes <- integer(0L)
                    cache$val_ids <- integer(0L)
                    cache$n_val_grp <- 0L
                    cache$val_id_seq <- TRUE
                    cache$val_oid_to_grp <- NULL
                    cache$max_val_oid <- 0L
                } else {
                    gi <- idf_val_grp_idx(cache, del_oids)
                    gi <- gi[collapse::whichNA(gi, invert = TRUE)]
                    if (length(gi)) {
                        if (length(gi) > 1L) gi <- collapse::funique(gi)
                        n_old_grp <- cache$n_val_grp
                        is_tail_grp <- (collapse::fmin(gi, na.rm = FALSE) == n_old_grp - length(gi) + 1L)
                        cache$val_sizes <- cache$val_sizes[-gi]
                        cache$val_ids <- cache$val_ids[-gi]
                        n_new_grp <- length(cache$val_ids)
                        cache$n_val_grp <- n_new_grp

                        if (is_tail_grp) {
                            cache$val_starts <- cache$val_starts[-gi]
                            cache$val_ends <- cache$val_ends[-gi]
                            if (isTRUE(cache$val_id_seq)) {
                                cache$max_val_oid <- n_new_grp
                            } else if (!is.null(cache$val_oid_to_grp)) {
                                vmap <- cache$val_oid_to_grp
                                ok_d <- del_oids[!is.na(del_oids) & del_oids >= 1L & del_oids <= length(vmap)]
                                if (length(ok_d)) vmap[ok_d] <- NA_integer_
                                cache$val_oid_to_grp <- vmap
                            }
                        } else {
                            cache$val_ends <- cumsum(cache$val_sizes)
                            cache$val_starts <- cache$val_ends - cache$val_sizes + 1L
                            cache$val_id_seq <- FALSE
                            max_vo <- cache$val_ids[[n_new_grp]]
                            dense_cap <- max(65536, 4 * n_new_grp)
                            if (cache$val_ids[[1L]] >= 1L && max_vo <= dense_cap) {
                                vmap <- rep.int(NA_integer_, max_vo)
                                vmap[cache$val_ids] <- seq_len(n_new_grp)
                                cache$val_oid_to_grp <- vmap
                                cache$max_val_oid <- max_vo
                            } else {
                                cache$val_oid_to_grp <- NULL
                                cache$max_val_oid <- 0L
                            }
                        }
                    }
                }
            }
        }

        if (ref_changed) {
            r_oid <- cache$ref_by_oid
            drop_ref <- cache_delta$drop_ref
            if (length(drop_ref) && !is.null(r_oid) && isTRUE(r_oid$is_sorted) &&
                isTRUE(r_oid$managed) && nrow(ref) == r_oid$n_ref - length(drop_ref)) {
                if (nrow(ref) == 0L) {
                    r_oid$n_ref <- 0L
                    r_oid$ref_addr <- cur_ref
                    r_oid$starts <- integer(0L)
                    r_oid$ends <- integer(0L)
                    r_oid$sizes <- integer(0L)
                    r_oid$grp_ids <- integer(0L)
                    r_oid$n_grp <- 0L
                    r_oid$id_to_grp <- NULL
                    r_oid$max_id <- 0L
                    cache$ref_by_oid <- r_oid
                } else {
                    gi <- idf_ref_grp_idx(r_oid, del_oids)
                    gi <- gi[collapse::whichNA(gi, invert = TRUE)]
                    if (length(gi)) {
                        if (length(gi) > 1L) gi <- collapse::funique(gi)
                        is_tail_rg <- (collapse::fmin(gi, na.rm = FALSE) == r_oid$n_grp - length(gi) + 1L)
                        r_oid$sizes <- r_oid$sizes[-gi]
                        r_oid$grp_ids <- r_oid$grp_ids[-gi]
                        r_oid$n_grp <- length(r_oid$grp_ids)
                        r_oid$n_ref <- nrow(ref)
                        r_oid$ref_addr <- cur_ref
                        if (is_tail_rg) {
                            r_oid$starts <- r_oid$starts[-gi]
                            r_oid$ends <- r_oid$ends[-gi]
                            if (!is.null(r_oid$id_to_grp)) {
                                rmap <- r_oid$id_to_grp
                                ok_d <- del_oids[!is.na(del_oids) & del_oids >= 1L & del_oids <= length(rmap)]
                                if (length(ok_d)) rmap[ok_d] <- NA_integer_
                                r_oid$id_to_grp <- rmap
                            }
                        } else {
                            r_oid$ends <- cumsum(r_oid$sizes)
                            r_oid$starts <- r_oid$ends - r_oid$sizes + 1L
                            max_r <- r_oid$grp_ids[[r_oid$n_grp]]
                            dense_cap <- max(65536, 4 * r_oid$n_grp)
                            if (r_oid$grp_ids[[1L]] >= 1L && max_r <= dense_cap) {
                                rmap <- rep.int(NA_integer_, max_r)
                                rmap[r_oid$grp_ids] <- seq_len(r_oid$n_grp)
                                r_oid$id_to_grp <- rmap
                                r_oid$max_id <- max_r
                            } else {
                                r_oid$id_to_grp <- NULL
                                r_oid$max_id <- 0L
                            }
                        }
                        cache$ref_by_oid <- r_oid
                    } else {
                        cache$ref_by_oid <- NULL
                    }
                }
            } else {
                cache$ref_by_oid <- NULL
            }
            cache$ref_by_src_oid <- NULL
        }

        cache$n_obj <- n_obj_new
        cache$n_val <- n_val_new
        cache$obj_addr <- cur_obj
        cache$val_addr <- cur_val
        if (isTRUE(update_gen)) cache$generation <- st$generation
        return(TRUE)
    }

    FALSE
}
# }}}
# idf_state_sync_cache {{{
idf_state_sync_cache <- function(idf_env, st, structural = TRUE, invalidate_cache = TRUE,
                                 update_gen = TRUE, clear_obj_name = FALSE, cache_delta = NULL) {
    prev_ref <- st$ref_addr
    cur_obj <- idf_table_address(idf_env$object)
    cur_val <- idf_table_address(idf_env$value)
    cur_ref <- idf_table_address(idf_env$reference)
    obj_changed <- !identical(cur_obj, st$obj_addr)
    val_changed <- !identical(cur_val, st$val_addr)
    ref_changed <- !identical(cur_ref, prev_ref)
    if (obj_changed) {
        st$obj_addr <- cur_obj
        st$shared_obj <- FALSE
    }
    if (val_changed) {
        st$val_addr <- cur_val
        st$shared_val <- FALSE
    }
    if (ref_changed) {
        st$ref_addr <- cur_ref
        st$shared_ref <- FALSE
    }

    if (!is.null(cache_delta)) {
        ok <- idf_cache_apply_delta(
            idf_env, st, cache_delta, cur_obj, cur_val, cur_ref,
            obj_changed, val_changed, ref_changed, update_gen = update_gen,
            prev_ref = prev_ref
        )
        if (ok) return(invisible(idf_env))
    }

    if (isFALSE(structural)) {
        cache <- get0(".idf_cache", envir = idf_env, inherits = FALSE)
        if (!is.null(cache) && isTRUE(cache$managed) &&
            identical(cache$n_obj, nrow(idf_env$object)) &&
            identical(cache$n_val, nrow(idf_env$value))) {
            cache <- idf_cache_clone_for_write(idf_env, st, cache, clone_names = FALSE)
            if (isTRUE(update_gen)) cache$generation <- st$generation
            cache$obj_addr <- cur_obj
            cache$val_addr <- cur_val
            if (isTRUE(clear_obj_name)) {
                cache$obj_name_env <- NULL
                st$obj_name_shared <- FALSE
            }
            if (ref_changed) {
                cache$ref_by_oid <- NULL
                cache$ref_by_src_oid <- NULL
            }
        } else {
            invalidate_idf_cache(idf_env)
        }
        return(invisible(idf_env))
    }
    if (isTRUE(invalidate_cache)) invalidate_idf_cache(idf_env)
    invisible(idf_env)
}
# }}}
# idf_state_bump {{{
idf_state_bump <- function(idf_env, invalidate_cache = TRUE, structural = TRUE,
                           clear_obj_name = FALSE, name_changed = structural,
                           dirty_oids = NULL, cache_delta = NULL) {
    st <- idf_state_get(idf_env)
    if (!is.null(st)) {
        st$generation <- st$generation + 1L
        idf_state_record_dirty(st, structural = structural, name_changed = name_changed, dirty_oids = dirty_oids)
        return(idf_state_sync_cache(
            idf_env, st, structural = structural, invalidate_cache = invalidate_cache,
            update_gen = TRUE, clear_obj_name = clear_obj_name, cache_delta = cache_delta
        ))
    }
    if (isTRUE(invalidate_cache)) invalidate_idf_cache(idf_env)
    invisible(idf_env)
}
# }}}
# idf_state_detach {{{
idf_state_detach <- function(idf_env, tables = c("object", "value", "reference"),
                             bump = FALSE, invalidate_cache = bump,
                             preserve_cache = FALSE, preserve_obj_name = FALSE) {
    st <- idf_state_get(idf_env)
    if (is.null(st)) return(invisible(idf_env))

    detached_obj <- FALSE
    detached_val <- FALSE
    detached_ref <- FALSE
    if ("object" %chin% tables && isTRUE(st$shared_obj)) {
        idf_env$object <- copy(idf_env$object)
        st$shared_obj <- FALSE
        st$obj_addr <- idf_table_address(idf_env$object)
        detached_obj <- TRUE
    }
    if ("value" %chin% tables && isTRUE(st$shared_val)) {
        idf_env$value <- copy(idf_env$value)
        st$shared_val <- FALSE
        st$val_addr <- idf_table_address(idf_env$value)
        detached_val <- TRUE
    }
    if ("reference" %chin% tables && isTRUE(st$shared_ref)) {
        idf_env$reference <- copy(idf_env$reference)
        st$shared_ref <- FALSE
        st$ref_addr <- idf_table_address(idf_env$reference)
        detached_ref <- TRUE
    }
    detached <- detached_obj || detached_val || detached_ref

    if (isTRUE(preserve_cache)) {
        cache <- get0(".idf_cache", envir = idf_env, inherits = FALSE)
        if (!is.null(cache) && isTRUE(cache$managed) &&
            identical(cache$n_obj, nrow(idf_env$object)) &&
            identical(cache$n_val, nrow(idf_env$value))) {
            need_clone <- isTRUE(st$cache_shared) &&
                (detached || ("object" %chin% tables && !isTRUE(preserve_obj_name)) || "reference" %chin% tables)
            if (need_clone) {
                cache <- idf_cache_clone_for_write(idf_env, st, cache, clone_names = FALSE)
            }
            if (detached_obj) cache$obj_addr <- st$obj_addr
            if (detached_val) cache$val_addr <- st$val_addr
            if ("object" %chin% tables && !isTRUE(preserve_obj_name)) {
                cache$obj_name_env <- NULL
                st$obj_name_shared <- FALSE
            }
            if ("reference" %chin% tables) {
                cache$ref_by_oid <- NULL
                cache$ref_by_src_oid <- NULL
            }
        } else if (detached) {
            invalidate_idf_cache(idf_env)
        }
        if (isTRUE(bump)) {
            idf_state_bump(idf_env, invalidate_cache = FALSE, structural = FALSE)
        }
        return(invisible(idf_env))
    }

    if (isTRUE(bump)) {
        idf_state_bump(idf_env, invalidate_cache = isTRUE(invalidate_cache) || detached)
    } else if (detached) {
        invalidate_idf_cache(idf_env)
    }
    invisible(idf_env)
}
# }}}
# idf_state_clone_cow {{{
idf_state_clone_cow <- function(src_env) {
    if (!is.environment(src_env)) return(src_env)
    src_st <- idf_state_get(src_env)
    if (is.null(src_st)) {
        idf_state_init(src_env)
        src_st <- idf_state_get(src_env)
    }

    obj_addr <- idf_table_address(src_env$object)
    val_addr <- idf_table_address(src_env$value)
    ref_addr <- idf_table_address(src_env$reference)
    has_cache <- exists(".idf_cache", envir = src_env, inherits = FALSE)

    src_st$shared_obj <- TRUE
    src_st$shared_val <- TRUE
    src_st$shared_ref <- TRUE
    if (has_cache) {
        src_st$cache_shared <- TRUE
        src_st$obj_name_shared <- TRUE
    }
    src_st$cow_share_seq <- (src_st$cow_share_seq %||% 0L) + 1L
    src_st$obj_addr <- obj_addr
    src_st$val_addr <- val_addr
    src_st$ref_addr <- ref_addr

    dst_env <- new.env(parent = emptyenv())
    dst_env$object <- src_env$object
    dst_env$value <- src_env$value
    dst_env$reference <- src_env$reference
    if (exists("macro", envir = src_env, inherits = FALSE)) {
        dst_env$macro <- src_env$macro
    }
    if (exists("macro_base_dir", envir = src_env, inherits = FALSE)) {
        dst_env$macro_base_dir <- src_env$macro_base_dir
    }

    dst_st <- new.env(hash = FALSE, parent = emptyenv())
    dst_st$managed <- TRUE
    dst_st$generation <- src_st$generation
    dst_st$shared_obj <- TRUE
    dst_st$shared_val <- TRUE
    dst_st$shared_ref <- TRUE
    dst_st$cache_shared <- has_cache
    dst_st$obj_name_shared <- has_cache
    dst_st$cow_share_seq <- 0L
    dst_st$batch_depth <- 0L
    dst_st$batch_dirty <- FALSE
    dst_st$batch_structural <- FALSE
    dst_st$batch_name_changed <- FALSE
    dst_st$batch_dirty_oids <- integer(0L)
    dst_st$last_full_inval_gen <- src_st$last_full_inval_gen %||% src_st$generation
    dst_st$dirty_log_gen <- src_st$dirty_log_gen %||% integer(0L)
    dst_st$dirty_log_oids <- src_st$dirty_log_oids %||% list()
    dst_st$log <- NULL
    dst_st$obj_addr <- obj_addr
    dst_st$val_addr <- val_addr
    dst_st$ref_addr <- ref_addr
    dst_env$.idf_state <- dst_st

    if (has_cache) {
        dst_env$.idf_cache <- get(".idf_cache", envir = src_env, inherits = FALSE)
    }

    dst_env
}
# }}}
# idf_state_commit {{{
idf_state_commit <- function(idf_env, object = NULL, value = NULL, reference = NULL,
                             log = NULL, action = c("none", "add", "modify", "del", "reorder"),
                             modified = NULL,
                             invalidate_cache = TRUE, structural = TRUE,
                             name_changed = structural, dirty_oids = NULL,
                             cache_delta = NULL, clear_obj_name = FALSE) {
    if (!is.null(object)) idf_env$object <- object
    if (!is.null(value)) idf_env$value <- value
    if (!is.null(reference)) idf_env$reference <- reference
    st <- idf_state_get(idf_env)
    action <- match.arg(action)

    if (!identical(action, "none")) {
        target_log <- if (is.environment(log)) log else if (!is.null(st)) st$log else NULL
        if (is.environment(target_log)) {
            idf_state_apply_log(target_log, action, modified)
        }
    }

    if (!is.null(st) && isTRUE(st$batch_depth > 0L)) {
        if (exists(".idf_validate_cache", envir = idf_env, inherits = FALSE)) {
            rm(".idf_validate_cache", envir = idf_env)
        }
        idf_state_sync_cache(
            idf_env, st, structural = structural, invalidate_cache = invalidate_cache,
            update_gen = FALSE, clear_obj_name = clear_obj_name, cache_delta = cache_delta
        )
        st$batch_dirty <- TRUE
        if (isTRUE(structural)) st$batch_structural <- TRUE
        if (isTRUE(name_changed)) st$batch_name_changed <- TRUE
        if (is.null(dirty_oids)) {
            st$batch_dirty_oids <- NULL
        } else if (!is.null(st$batch_dirty_oids) && length(dirty_oids)) {
            st$batch_dirty_oids <- c(st$batch_dirty_oids, as.integer(dirty_oids))
        }
        return(invisible(idf_env))
    }

    idf_state_bump(
        idf_env, invalidate_cache = invalidate_cache, structural = structural,
        clear_obj_name = clear_obj_name, name_changed = name_changed,
        dirty_oids = dirty_oids, cache_delta = cache_delta
    )
    invisible(idf_env)
}
# }}}
# idf_commit_result {{{
idf_commit_result <- function(idf_env, log = NULL, lst,
                              action = c("modify", "add", "del", "reorder", "none"),
                              order_ids = NULL) {
    action <- match.arg(action)
    mod_ids <- if (!is.null(order_ids)) order_ids else lst$modified
    meta <- attr(lst, "state_meta", exact = TRUE)
    structural <- if (!is.null(meta) && !is.null(meta$structural)) meta$structural else TRUE
    name_changed <- if (!is.null(meta) && !is.null(meta$name_changed)) meta$name_changed else structural
    dirty_oids <- if (!is.null(meta)) meta$dirty_oids else NULL
    cache_delta <- if (!is.null(meta)) meta$cache_delta else NULL
    clear_obj_name <- if (!is.null(meta)) isTRUE(meta$clear_obj_name) else FALSE
    idf_state_commit(
        idf_env,
        object = lst$object, value = lst$value, reference = lst$reference,
        log = log, action = action, modified = mod_ids,
        structural = structural, name_changed = name_changed,
        dirty_oids = dirty_oids, cache_delta = cache_delta,
        clear_obj_name = clear_obj_name
    )
}
# }}}
# with_idf_batch {{{
with_idf_batch <- function(idf_env, log = NULL, expr) {
    st <- idf_state_get(idf_env)
    log_snap <- if (is.environment(log)) as.list(log, all.names = TRUE) else NULL
    snap_uuid <- if (!is.null(log_snap)) log_snap$uuid else NULL

    if (is.null(st)) {
        snap_obj <- if (is.environment(idf_env)) copy(idf_env$object) else NULL
        snap_val <- if (is.environment(idf_env)) copy(idf_env$value) else NULL
        snap_ref <- if (is.environment(idf_env)) copy(idf_env$reference) else NULL
        ok <- FALSE
        on.exit({
            if (!ok) {
                if (is.environment(idf_env)) {
                    idf_env$object <- snap_obj
                    idf_env$value <- snap_val
                    idf_env$reference <- snap_ref
                    invalidate_idf_cache(idf_env)
                }
                if (!is.null(log_snap)) {
                    for (nm in names(log_snap)) assign(nm, log_snap[[nm]], envir = log)
                }
            }
        }, add = TRUE)
        res <- force(expr)
        ok <- TRUE
        return(res)
    }

    prev_depth <- st$batch_depth %||% 0L
    prev_dirty <- isTRUE(st$batch_dirty)
    prev_struct <- isTRUE(st$batch_structural)
    prev_nm_chg <- isTRUE(st$batch_name_changed)
    prev_batch_oids <- st$batch_dirty_oids
    prev_shared_obj <- isTRUE(st$shared_obj)
    prev_shared_val <- isTRUE(st$shared_val)
    prev_shared_ref <- isTRUE(st$shared_ref)
    prev_cache_shared <- isTRUE(st$cache_shared)
    prev_obj_name_shared <- isTRUE(st$obj_name_shared)
    prev_gen <- st$generation
    prev_last_full <- st$last_full_inval_gen
    prev_dlog_gen <- st$dirty_log_gen
    prev_dlog_oids <- st$dirty_log_oids

    snap_env <- idf_state_clone_cow(idf_env)
    snap_share_seq <- st$cow_share_seq
    snap_obj_addr <- st$obj_addr
    snap_val_addr <- st$val_addr
    snap_ref_addr <- st$ref_addr
    snap_has_cache <- exists(".idf_cache", envir = snap_env, inherits = FALSE)
    snap_cache <- if (snap_has_cache) get(".idf_cache", envir = snap_env, inherits = FALSE) else NULL

    st$batch_depth <- prev_depth + 1L
    if (prev_depth == 0L) {
        st$batch_dirty <- FALSE
        st$batch_structural <- FALSE
        st$batch_name_changed <- FALSE
        st$batch_dirty_oids <- integer(0L)
    }

    ok <- FALSE
    on.exit({
        if (!ok) {
            idf_env$object <- snap_env$object
            idf_env$value <- snap_env$value
            idf_env$reference <- snap_env$reference
            st$generation <- prev_gen
            st$last_full_inval_gen <- prev_last_full
            st$dirty_log_gen <- prev_dlog_gen
            st$dirty_log_oids <- prev_dlog_oids
            st$obj_addr <- snap_obj_addr
            st$val_addr <- snap_val_addr
            st$ref_addr <- snap_ref_addr
            st$shared_obj <- prev_shared_obj
            st$shared_val <- prev_shared_val
            st$shared_ref <- prev_shared_ref
            st$cache_shared <- prev_cache_shared
            st$obj_name_shared <- prev_obj_name_shared
            st$batch_depth <- prev_depth
            st$batch_dirty <- prev_dirty
            st$batch_structural <- prev_struct
            st$batch_name_changed <- prev_nm_chg
            st$batch_dirty_oids <- prev_batch_oids
            if (snap_has_cache) {
                idf_env$.idf_cache <- snap_cache
            } else if (exists(".idf_cache", envir = idf_env, inherits = FALSE)) {
                rm(".idf_cache", envir = idf_env)
            }
            if (exists(".idf_validate_cache", envir = idf_env, inherits = FALSE)) {
                rm(".idf_validate_cache", envir = idf_env)
            }
            if (!is.null(log_snap)) {
                for (nm in names(log_snap)) assign(nm, log_snap[[nm]], envir = log)
            }
        } else {
            st$batch_depth <- prev_depth
            # Release temporary snapshot sharing flags ONLY if no mid-batch clone occurred
            if (identical(st$cow_share_seq, snap_share_seq)) {
                if (identical(idf_table_address(idf_env$object), snap_obj_addr)) st$shared_obj <- prev_shared_obj
                if (identical(idf_table_address(idf_env$value), snap_val_addr)) st$shared_val <- prev_shared_val
                if (identical(idf_table_address(idf_env$reference), snap_ref_addr)) st$shared_ref <- prev_shared_ref
                if (snap_has_cache && exists(".idf_cache", envir = idf_env, inherits = FALSE)) {
                    cur_cache <- get(".idf_cache", envir = idf_env, inherits = FALSE)
                    if (identical(cur_cache, snap_cache)) {
                        st$cache_shared <- prev_cache_shared
                    }
                    if (!is.null(cur_cache$obj_name_env) && identical(cur_cache$obj_name_env, snap_cache$obj_name_env)) {
                        st$obj_name_shared <- prev_obj_name_shared
                    }
                }
            }
            if (prev_depth == 0L && isTRUE(st$batch_dirty)) {
                was_struct <- isTRUE(st$batch_structural)
                was_nm <- isTRUE(st$batch_name_changed)
                batch_oids <- st$batch_dirty_oids
                st$batch_dirty <- FALSE
                st$batch_structural <- FALSE
                st$batch_name_changed <- FALSE
                st$batch_dirty_oids <- integer(0L)
                # Preserve incrementally updated cache if already synchronized with current tables
                cache <- get0(".idf_cache", envir = idf_env, inherits = FALSE)
                cache_synced <- !is.null(cache) && isTRUE(cache$managed) &&
                    identical(cache$n_obj, nrow(idf_env$object)) &&
                    identical(cache$n_val, nrow(idf_env$value)) &&
                    identical(cache$obj_addr, idf_table_address(idf_env$object)) &&
                    identical(cache$val_addr, idf_table_address(idf_env$value))
                st$generation <- st$generation + 1L
                idf_state_record_dirty(st, structural = was_struct, name_changed = was_nm, dirty_oids = batch_oids)
                if (cache_synced) {
                    cache <- idf_cache_clone_for_write(idf_env, st, cache, clone_names = FALSE)
                    cache$generation <- st$generation
                } else {
                    idf_state_sync_cache(idf_env, st, structural = was_struct,
                        invalidate_cache = was_struct, update_gen = TRUE)
                }
                if (!is.null(log) && identical(log$uuid, snap_uuid)) {
                    log_unsaved(log)
                    log_new_uuid(log)
                }
            }
        }
    }, add = TRUE)

    res <- force(expr)
    ok <- TRUE
    res
}
# }}}

# invalidate_idf_cache {{{
invalidate_idf_cache <- function(idf_env) {
    if (is.environment(idf_env) && exists(".idf_cache", envir = idf_env, inherits = FALSE)) {
        rm(".idf_cache", envir = idf_env)
    }
    st <- idf_state_get(idf_env)
    if (!is.null(st)) {
        st$cache_shared <- FALSE
        st$obj_name_shared <- FALSE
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
    if (is_seq) return(idd_seq_rows(ids_int, n_seq))

    if (n == 1L) {
        id <- ids_int[[1L]]
        if (is.na(id)) return(NA_integer_)
        if (!is.null(dense_map)) {
            return(if (id >= 1L && id <= max_dense) dense_map[[id]] else NA_integer_)
        }
        return(collapse::fmatch(id, fallback_vec))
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

    st <- idf_state_get(idf_env)
    managed <- !is.null(st)

    if (managed) {
        obj_addr <- idf_table_address(obj)
        val_addr <- idf_table_address(val)
        cache <- get0(".idf_cache", envir = idf_env, inherits = FALSE)
        if (!is.null(cache) &&
            isTRUE(cache$managed) &&
            identical(cache$generation, st$generation) &&
            identical(cache$n_obj, n_obj) &&
            identical(cache$n_val, n_val) &&
            identical(cache$obj_addr, obj_addr) &&
            identical(cache$val_addr, val_addr)) {
            return(cache)
        }
        obj_ids <- .subset2(obj, "object_id")
        val_ids <- .subset2(val, "value_id")
        val_oids <- .subset2(val, "object_id")
    } else {
        obj_ids <- .subset2(obj, "object_id")
        val_ids <- .subset2(val, "value_id")
        val_oids <- .subset2(val, "object_id")
        if (is.environment(idf_env)) {
            cache <- get0(".idf_cache", envir = idf_env, inherits = FALSE)
            if (!is.null(cache) &&
                !isTRUE(cache$managed) &&
                identical(cache$n_obj, n_obj) &&
                identical(cache$n_val, n_val) &&
                identical(obj_ids, cache$obj_ids_snap) &&
                identical(val_oids, cache$val_oids_snap) &&
                identical(val_ids, cache$val_ids_snap)) {
                return(cache)
            }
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

    cache <- new.env(hash = TRUE, parent = emptyenv(), size = 32L)
    cache$managed <- managed
    cache$n_obj <- n_obj
    cache$n_val <- n_val
    if (managed) {
        cache$generation <- st$generation
        cache$obj_addr <- obj_addr
        cache$val_addr <- val_addr
    } else {
        cache$obj_ids_snap <- copy(obj_ids)
        cache$val_ids_snap <- copy(val_ids)
        cache$val_oids_snap <- copy(val_oids)
    }
    cache$obj_id_seq <- obj_id_seq
    cache$oid_to_row <- oid_to_row
    cache$max_oid <- max_oid
    cache$val_vid_seq <- val_vid_seq
    cache$val_sorted <- val_sorted
    cache$val_starts <- val_starts
    cache$val_ends <- val_ends
    cache$val_sizes <- val_sizes
    cache$val_ids <- val_grp_ids
    cache$n_val_grp <- n_val_grp
    cache$val_id_seq <- val_id_seq
    cache$val_oid_to_grp <- val_oid_to_grp
    cache$max_val_oid <- max_val_oid
    cache$ref_by_oid <- NULL
    cache$ref_by_src_oid <- NULL
    cache$obj_name_env <- NULL

    if (is.environment(idf_env)) {
        idf_env$.idf_cache <- cache
        if (managed) st$cache_shared <- FALSE
    }
    cache
}
# }}}
# idf_object_name_rows {{{
get_idf_obj_name_index <- function(idf_env, cache = NULL) {
    if (is.null(cache)) cache <- get_idf_cache(idf_env)
    if (isTRUE(cache$managed) && !is.null(cache$obj_name_env)) {
        return(cache$obj_name_env)
    }
    nms <- .subset2(idf_env$object, "object_name_lower")
    ok <- collapse::whichNA(nms, invert = TRUE)
    if (length(ok)) {
        nms_ok <- nms[ok]
        nz <- nzchar(nms_ok)
        if (!all(nz)) {
            ok <- ok[nz]
            nms_ok <- nms_ok[nz]
        }
    } else {
        nms_ok <- character(0L)
    }
    if (!length(ok)) {
        env <- new.env(hash = TRUE, parent = emptyenv(), size = 1L)
    } else {
        dup <- duplicated(nms_ok)
        if (any(dup)) {
            dup_nms <- collapse::funique(nms_ok[dup])
            first_ok <- !dup
            u_nms <- nms_ok[first_ok]
            vals <- as.list(ok[first_ok])
            vals[collapse::fmatch(dup_nms, u_nms)] <- list(-1L)
            names(vals) <- u_nms
            env <- list2env(vals, hash = TRUE, parent = emptyenv())
        } else {
            vals <- as.list(ok)
            names(vals) <- nms_ok
            env <- list2env(vals, hash = TRUE, parent = emptyenv())
        }
    }
    if (isTRUE(cache$managed) && is.environment(cache)) {
        cache$obj_name_env <- env
    }
    env
}

idf_object_name_rows <- function(idf_env, names_lower, cache = NULL) {
    n <- length(names_lower)
    if (!n) return(integer(0L))
    if (is.null(cache)) cache <- get_idf_cache(idf_env)
    if (!isTRUE(cache$managed)) {
        idf_nms <- .subset2(idf_env$object, "object_name_lower")
        m <- collapse::fmatch(names_lower, idf_nms)
        if (!anyNA(m) && !collapse::any_duplicated(idf_nms[collapse::whichNA(idf_nms, invert = TRUE)])) {
            return(m)
        }
        return(rep.int(NA_integer_, n))
    }
    env <- get_idf_obj_name_index(idf_env, cache = cache)
    if (n == 1L) {
        nm <- names_lower[[1L]]
        if (is.na(nm) || !nzchar(nm)) return(NA_integer_)
        r <- get0(nm, envir = env, inherits = FALSE, ifnotfound = NA_integer_)
        return(if (is.na(r) || r < 1L) NA_integer_ else r)
    }
    res <- rep.int(NA_integer_, n)
    ok <- !is.na(names_lower) & nzchar(names_lower)
    if (!any(ok)) return(res)
    got <- mget(names_lower[ok], envir = env, inherits = FALSE, ifnotfound = NA_integer_)
    r <- unlist(got, use.names = FALSE)
    r[!is.na(r) & r < 1L] <- NA_integer_
    res[ok] <- r
    res
}
# }}}
# build_idf_ref_index {{{
build_idf_ref_index <- function(ref, by, managed = FALSE) {
    n_ref <- nrow(ref)
    ref_addr <- idf_table_address(ref)
    col <- .subset2(ref, by)

    if (!n_ref) {
        return(list(
            managed = managed,
            n_ref = 0L,
            ref_addr = ref_addr,
            col_snap = if (managed) NULL else copy(col),
            is_sorted = TRUE,
            starts = integer(0L),
            ends = integer(0L),
            sizes = integer(0L),
            rows = NULL,
            grp_ids = integer(0L),
            n_grp = 0L,
            id_to_grp = NULL,
            max_id = 0L,
            na_gi = 0L,
            extra_ids = NULL,
            extra_rows = NULL
        ))
    }

    is_sorted <- is.integer(col) && !anyNA(col) && !is.unsorted(col)
    na_gi <- 0L
    rows <- NULL

    if (is_sorted) {
        g <- collapse::GRP(col, sort = FALSE, return.groups = TRUE, return.order = FALSE)
        grp_ids <- grp_group_values(g)
        starts <- g$group.starts
        sizes <- g$group.sizes
        ends <- starts + sizes - 1L
        n_grp <- g$N.groups
    } else {
        has_na <- anyNA(col)
        na_rows <- if (has_na) collapse::whichNA(col) else integer(0L)
        non_na <- if (length(na_rows)) seq_len(n_ref)[-na_rows] else seq_len(n_ref)
        col_ok <- if (length(na_rows)) col[non_na] else col

        if (length(col_ok)) {
            g <- collapse::GRP(col_ok, sort = FALSE, return.groups = TRUE, return.order = FALSE)
            grp_ids <- grp_group_values(g)
            sizes <- g$group.sizes
            ends <- cumsum(sizes)
            starts <- ends - sizes + 1L
            n_grp <- g$N.groups
            ord <- collapse::radixorder(g$group.id)
            rows <- if (length(na_rows)) non_na[ord] else ord
        } else {
            grp_ids <- integer(0L)
            starts <- integer(0L)
            ends <- integer(0L)
            sizes <- integer(0L)
            n_grp <- 0L
            rows <- integer(0L)
        }

        if (length(na_rows)) {
            n_ok <- length(rows)
            na_gi <- n_grp + 1L
            starts <- c(starts, n_ok + 1L)
            ends <- c(ends, n_ok + length(na_rows))
            sizes <- c(sizes, length(na_rows))
            rows <- c(rows, na_rows)
        }
    }

    id_to_grp <- NULL
    max_id <- 0L
    if (n_grp > 0L && is.integer(grp_ids)) {
        rng <- collapse::frange(grp_ids, na.rm = FALSE)
        dense_cap <- max(65536, 4 * n_grp)
        if (!anyNA(rng) && rng[[1L]] >= 1L && rng[[2L]] <= dense_cap) {
            max_id <- rng[[2L]]
            id_to_grp <- rep.int(NA_integer_, max_id)
            id_to_grp[grp_ids] <- seq_len(n_grp)
        }
    }

    list(
        managed = managed,
        n_ref = n_ref,
        ref_addr = ref_addr,
        col_snap = if (managed) NULL else copy(col),
        is_sorted = is_sorted,
        starts = starts,
        ends = ends,
        sizes = sizes,
        rows = rows,
        grp_ids = grp_ids,
        n_grp = n_grp,
        id_to_grp = id_to_grp,
        max_id = max_id,
        na_gi = na_gi,
        extra_ids = NULL,
        extra_rows = NULL
    )
}
# }}}
# get_idf_ref_index {{{
get_idf_ref_index <- function(idf_env, by = c("object_id", "src_object_id"), cache = NULL) {
    by <- match.arg(by)
    ref <- idf_env$reference
    n_ref <- nrow(ref)
    if (is.null(cache)) cache <- get_idf_cache(idf_env)

    slot <- if (identical(by, "object_id")) "ref_by_oid" else "ref_by_src_oid"
    idx <- cache[[slot]]
    managed <- isTRUE(cache$managed)

    if (!is.null(idx) && identical(idx$n_ref, n_ref)) {
        if (managed) {
            if (isTRUE(idx$managed) && identical(idx$ref_addr, idf_table_address(ref))) {
                return(idx)
            }
        } else {
            if (!isTRUE(idx$managed) && identical(.subset2(ref, by), idx$col_snap)) {
                return(idx)
            }
        }
    }

    idx <- build_idf_ref_index(ref, by, managed = managed)
    if (is.environment(cache)) cache[[slot]] <- idx
    idx
}
# }}}
# idf_ref_grp_idx {{{
idf_ref_grp_idx <- function(idx, ids_int) {
    n <- length(ids_int)
    if (!n) return(integer(0L))
    if (!idx$n_grp && !idx$na_gi) return(rep.int(NA_integer_, n))

    gi <- if (idx$n_grp) {
        idf_lookup_index(ids_int, FALSE, 0L, idx$id_to_grp, idx$max_id, idx$grp_ids)
    } else {
        rep.int(NA_integer_, n)
    }

    if (idx$na_gi > 0L && anyNA(ids_int)) {
        gi[collapse::whichNA(ids_int)] <- idx$na_gi
    }
    gi
}
# }}}
# idf_ref_group_rows {{{
idf_ref_group_rows <- function(idx, gi) {
    if (is.na(gi)) return(integer(0L))
    pos <- seq.int(idx$starts[[gi]], idx$ends[[gi]])
    if (idx$is_sorted) pos else idx$rows[pos]
}
# }}}
# idf_ref_has_id {{{
idf_ref_has_id <- function(idx, ids_int) {
    n <- length(ids_int)
    if (!n) return(logical(0L))
    has <- !is.na(idf_ref_grp_idx(idx, ids_int))
    ex_ids <- idx$extra_ids
    if (!is.null(ex_ids) && length(ex_ids) && !all(has)) {
        miss <- which(!has)
        m_ids <- ids_int[miss]
        in_ex <- !is.na(collapse::fmatch(m_ids, ex_ids))
        if (anyNA(ex_ids) && anyNA(m_ids)) in_ex[is.na(m_ids)] <- TRUE
        has[miss[in_ex]] <- TRUE
    }
    has
}
# }}}
# idf_ref_extra_hits {{{
idf_ref_extra_hits <- function(idx, ids_int) {
    ex_ids <- idx$extra_ids
    if (is.null(ex_ids) || !length(ex_ids)) return(integer(0L))
    ex_ids %iin% ids_int
}
# }}}
# idf_ref_input_merge_extra {{{
idf_ref_input_merge_extra <- function(idx, ids_int, gi, ex_hit) {
    n <- length(ids_int)
    h_ids <- idx$extra_ids[ex_hit]
    h_rows <- idx$extra_rows[ex_hit]

    # Split extra rows by extra id (separating NA explicitly for deterministic matching)
    na_mask_h <- is.na(h_ids)
    ex_na_rows <- if (any(na_mask_h)) h_rows[na_mask_h] else integer(0L)
    ok_h <- if (any(na_mask_h)) !na_mask_h else NULL
    h_ids_ok <- if (!is.null(ok_h)) h_ids[ok_h] else h_ids
    h_rows_ok <- if (!is.null(ok_h)) h_rows[ok_h] else h_rows

    if (length(h_ids_ok)) {
        g_ex <- collapse::GRP(h_ids_ok, sort = FALSE, return.groups = TRUE, return.order = FALSE)
        ex_grps <- collapse::gsplit(h_rows_ok, g_ex)
        m_ex <- collapse::fmatch(ids_int, grp_group_values(g_ex))
    } else {
        ex_grps <- list()
        m_ex <- rep.int(NA_integer_, n)
    }

    out_l <- vector("list", n)
    sz <- integer(n)

    for (k in seq_len(n)) {
        b_k <- idf_ref_group_rows(idx, gi[[k]])
        e_k <- if (is.na(ids_int[[k]])) {
            ex_na_rows
        } else {
            mk <- m_ex[[k]]
            if (is.na(mk)) integer(0L) else ex_grps[[mk]]
        }
        comb <- if (length(b_k) && length(e_k)) c(b_k, e_k) else if (length(b_k)) b_k else e_k
        sz[[k]] <- length(comb)
        out_l[[k]] <- comb
    }
    list(rows = unlist(out_l, use.names = FALSE), sizes = sz)
}
# }}}
# idf_ref_rows {{{
idf_ref_rows <- function(idf_env, ids, by = c("object_id", "src_object_id"),
                         order = c("input", "table"), cache = NULL) {
    by <- match.arg(by)
    order <- idf_parse_order(order)
    n <- length(ids)
    if (!n) return(integer(0L))

    ref <- idf_env$reference
    if (!nrow(ref)) return(integer(0L))

    ids_int <- idf_coerce_ids(ids)
    idx <- get_idf_ref_index(idf_env, by = by, cache = cache)
    ex_hit <- if (!is.null(idx$extra_rows)) idf_ref_extra_hits(idx, ids_int) else integer(0L)

    if (n == 1L) {
        gi <- idf_ref_grp_idx(idx, ids_int)
        base_r <- idf_ref_group_rows(idx, gi)
        if (!length(ex_hit)) return(base_r)
        return(c(base_r, idx$extra_rows[ex_hit]))
    }

    gi <- idf_ref_grp_idx(idx, ids_int)

    if (identical(order, "table")) {
        gi_ok <- if (anyNA(gi)) gi[!is.na(gi)] else gi
        base_r <- if (length(gi_ok)) {
            if (length(gi_ok) > 1L) gi_ok <- collapse::funique(gi_ok)
            if (idx$is_sorted && length(gi_ok) > 1L) gi_ok <- sort.int(gi_ok)
            pos <- sequence(idx$sizes[gi_ok], from = idx$starts[gi_ok])
            if (idx$is_sorted) {
                pos
            } else {
                r <- idx$rows[pos]
                if (length(r) > 1L) sort.int(r) else r
            }
        } else {
            integer(0L)
        }
        if (!length(ex_hit)) return(base_r)
        return(c(base_r, idx$extra_rows[ex_hit]))
    }

    if (length(ex_hit)) {
        return(idf_ref_input_merge_extra(idx, ids_int, gi, ex_hit)$rows)
    }

    if (anyNA(gi)) gi <- gi[!is.na(gi)]
    if (!length(gi)) return(integer(0L))

    pos <- sequence(idx$sizes[gi], from = idx$starts[gi])
    if (idx$is_sorted) pos else idx$rows[pos]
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
# idf_slice_table_order_na {{{
idf_slice_table_order_na <- function(dt, col_name, hit_rows, miss_ids) {
    if (!length(miss_ids)) return(collapse::ss(dt, hit_rows, check = FALSE))
    row_idx <- c(hit_rows, rep.int(NA_integer_, length(miss_ids)))
    out <- collapse::ss(dt, row_idx, check = TRUE)
    set(out, seq.int(length(hit_rows) + 1L, length(row_idx)), col_name, miss_ids)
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
        return(idf_slice_table_order_na(dt, col_name, hit, miss))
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
        miss <- if (any(na_mask)) collapse::funique(ids_int[na_mask]) else integer(0L)
        return(idf_slice_table_order_na(val, "object_id", hit_rows, miss))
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
                          nomatch = 0L, order = c("input", "table"), cache = NULL) {
    by <- match.arg(by)
    order <- idf_parse_order(order)
    drop_nomatch <- idf_parse_nomatch(nomatch)
    ref <- idf_env$reference
    n <- length(ids)
    if (!n) return(collapse::ss(ref, integer(0L), check = FALSE))
    ids_int <- idf_coerce_ids(ids)

    if (!identical(by, "object_id") && !identical(by, "src_object_id")) {
        return(idf_table_slice_by(ref, by, ids_int, drop_nomatch = drop_nomatch, order = order))
    }

    if (drop_nomatch) {
        rows <- idf_ref_rows(idf_env, ids_int, by = by, order = order, cache = cache)
        return(collapse::ss(ref, rows, check = FALSE))
    }

    idx <- get_idf_ref_index(idf_env, by = by, cache = cache)
    gi <- idf_ref_grp_idx(idx, ids_int)
    ex_hit <- if (!is.null(idx$extra_rows)) idf_ref_extra_hits(idx, ids_int) else integer(0L)

    if (identical(order, "table")) {
        na_mask <- is.na(gi)
        gi_ok <- gi[!na_mask]
        if (length(gi_ok) > 1L) gi_ok <- collapse::funique(gi_ok)
        if (idx$is_sorted && length(gi_ok) > 1L) gi_ok <- sort.int(gi_ok)
        hit_rows <- if (length(gi_ok)) {
            pos <- sequence(idx$sizes[gi_ok], from = idx$starts[gi_ok])
            if (idx$is_sorted) {
                pos
            } else {
                r <- idx$rows[pos]
                if (length(r) > 1L) sort.int(r) else r
            }
        } else {
            integer(0L)
        }
        if (length(ex_hit)) {
            hit_rows <- c(hit_rows, idx$extra_rows[ex_hit])
            if (any(na_mask)) {
                ex_matched_ids <- idx$extra_ids[ex_hit]
                still_miss <- is.na(collapse::fmatch(ids_int[na_mask], ex_matched_ids))
                if (anyNA(ex_matched_ids)) still_miss[is.na(ids_int[na_mask])] <- FALSE
                miss <- collapse::funique(ids_int[na_mask][still_miss])
            } else {
                miss <- integer(0L)
            }
        } else {
            miss <- if (any(na_mask)) collapse::funique(ids_int[na_mask]) else integer(0L)
        }
        return(idf_slice_table_order_na(ref, by, hit_rows, miss))
    }

    if (n == 1L) {
        base_r <- idf_ref_group_rows(idx, gi)
        rows <- if (length(ex_hit)) c(base_r, idx$extra_rows[ex_hit]) else base_r
        if (!length(rows)) {
            out <- collapse::ss(ref, NA_integer_, check = TRUE)
            set(out, 1L, by, ids_int[[1L]])
            return(out)
        }
        return(collapse::ss(ref, rows, check = FALSE))
    }

    if (length(ex_hit)) {
        merged <- idf_ref_input_merge_extra(idx, ids_int, gi, ex_hit)
        sz <- merged$sizes
        has_m <- sz > 0L
        match_flag <- rep.int(NA_integer_, n)
        if (any(has_m)) match_flag[has_m] <- 1L
        return(idf_slice_rows_na_pad(
            ref, by, ids_int, match_flag,
            if (any(has_m)) sz[has_m] else integer(0L),
            merged$rows
        ))
    }

    ok <- !is.na(gi)
    gi_ok <- gi[ok]
    matched_rows <- if (length(gi_ok)) {
        pos <- sequence(idx$sizes[gi_ok], from = idx$starts[gi_ok])
        if (idx$is_sorted) pos else idx$rows[pos]
    } else {
        integer(0L)
    }
    idf_slice_rows_na_pad(
        ref, by, ids_int, gi,
        if (length(gi_ok)) idx$sizes[gi_ok] else integer(0L),
        matched_rows
    )
}
# }}}

# vim: set fdm=marker:
