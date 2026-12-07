#' @include format.R impl-idf.R
NULL

IDF_EXTERNAL_DEP_CLASSES <- c(
    "Schedule:File:Shading",
    "Schedule:File",
    "Construction:WindowDataFile",
    "ExternalInterface:FunctionalMockupUnitImport",
    "ExternalInterface:FunctionalMockupUnitImport:From:Variable",
    "ExternalInterface:FunctionalMockupUnitImport:To:Schedule",
    "ExternalInterface:FunctionalMockupUnitImport:To:Actuator",
    "ExternalInterface:FunctionalMockupUnitImport:To:Variable",
    "Table:IndependentVariable",
    "Table:Lookup"
)

# idf_has_external_dep_class {{{
idf_has_external_dep_class <- function(idd_env, idf_env) {
    if (!nrow(idf_env$object)) return(FALSE)
    cls_dt <- idd_env$class
    dep_ids <- cls_dt$class_id[cls_dt$class_name %chin% IDF_EXTERNAL_DEP_CLASSES]
    if (!length(dep_ids)) return(FALSE)
    any(idf_env$object$class_id %in% dep_ids)
}
# }}}

# prepare_idf_save_path {{{
prepare_idf_save_path <- function(path, overwrite = FALSE) {
    assert_string(path)
    if (!has_ext(path, "idf")) {
        abort("'path' should have the extension of 'idf'", "idf_save_ext")
    }

    if (file.exists(path)) {
        if (!overwrite) {
            abort("Target IDF file already exists. Please set 'overwrite' to TRUE if you want to replace it.", "idf_save_exist")
        } else {
            verbose_info("Replace the existing IDF located at ", normalizePath(path), ".")
        }
    } else {
        d <- dirname(path)
        if (!dir.exists(d)) {
            tryCatch(dir.create(d, recursive = TRUE),
                warning = function(w) stop("Failed to create directory ", surround(d))
            )
        }
    }

    normalizePath(path, mustWork = FALSE)
}
# }}}

# assemble_idf_blocks {{{
# Assemble pre-formatted per-object text blocks into a flat character vector
# ready for write_lines(), preserving save_format ("sorted", "new_top", "new_bot")
# and header/EOL rules byte-for-byte.
assemble_idf_blocks <- function(
    obj_blocks, obj_ids, obj_class_ids, dt_order,
    fmt_cache, idd_env,
    save_format = c("sorted", "new_top", "new_bot"),
    header = TRUE, view_in_ip = FALSE,
    eol = if (.Platform$OS.type == "windows") "\r\n" else "\n"
) {
    save_format <- match.arg(save_format)
    hdr_block <- if (header) {
        paste0(
            c(format_header(save_format = save_format, view_in_ip = view_in_ip), ""),
            collapse = eol
        )
    } else {
        NULL
    }

    m <- length(obj_blocks)
    if (!m) {
        return(hdr_block %||% character())
    }

    p <- resolve_idf_object_order(obj_ids, obj_class_ids, dt_order = dt_order, save_format = save_format)
    blk_ord <- obj_blocks[p]
    cls_ord <- obj_class_ids[p]

    if (save_format == "sorted") {
        is_new_cls <- c(TRUE, cls_ord[-1L] != cls_ord[-m])
        ci <- which(is_new_cls)
        n_cls <- length(ci)
        crows <- idd_class_id_rows(fmt_cache$cache, idd_env$class, cls_ord[ci])
        chdrs <- paste0(eol, fmt_cache$class_header[crows], eol)
        if (!header) {
            chdrs[[1L]] <- paste0(fmt_cache$class_header[crows[[1L]]], eol)
        }

        n_top <- if (header) 1L else 0L
        out <- character(n_top + m + n_cls)
        if (header) out[[1L]] <- hdr_block

        # Each class boundary shifts subsequent object positions by +1
        hdr_pos <- n_top + ci + seq.int(0L, n_cls - 1L)
        cls_run <- cumsum(is_new_cls)
        obj_pos <- n_top + seq_len(m) + cls_run

        out[hdr_pos] <- chdrs
        out[obj_pos] <- blk_ord
        out
    } else if (header) {
        c(hdr_block, blk_ord)
    } else {
        blk_ord
    }
}
# }}}

# idf_format_template {{{
# Build a reusable Seed-Delta formatting template from a seed Idf object.
# Caches per-object formatted text blocks once so subsequent saves of modified
# clones or parameter patches only reformat changed/added objects.
idf_format_template <- function(
    idf, format = eplusr_option("save_format"),
    leading = 4L, sep_at = 29L, field = TRUE, comment = TRUE, header = TRUE
) {
    if (!is_idf(idf)) abort("'idf' must be an Idf object.", "idf_format_template")

    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()
    dt_order <- copy(priv$m_log$order)

    target_format <- if (identical(format, "asis")) {
        priv$m_log$save_format
    } else {
        match.arg(format, c("sorted", "new_top", "new_bot"))
    }

    eol <- if (.Platform$OS.type == "windows") "\r\n" else "\n"
    fmt_cache <- get_idd_format_cache(idd_env, in_ip = FALSE)

    # Convert value table temporarily if session is currently in IP mode so
    # cached blocks always match save_idf()'s SI disk representation.
    dt_val <- idf_env$value
    if (isTRUE(eplusr_option("view_in_ip"))) {
        dt_val <- convert_value_unit(idd_env, copy(dt_val), "ip", "si")
    }

    blk <- format_idf_object_blocks(
        idd_env, idf_env$object, dt_val,
        comment = comment, leading = leading, sep_at = sep_at,
        field = field, in_ip = FALSE, eol = eol, fmt_cache = fmt_cache
    )

    m_ord <- collapse::fmatch(blk$object_id, dt_order$object_id)
    seed_order_val <- dt_order$object_order[m_ord]
    seed_order_all_zero <- length(seed_order_val) == 0L || all(!is.na(seed_order_val) & seed_order_val == 0L)
    seed_max_rank <- if (nrow(dt_order)) max(dt_order$object_rank) else 0L

    ref_dt <- idf_env$reference
    has_ref <- nrow(ref_dt) > 0L && any(!is.na(ref_dt$src_object_id))
    seed_ref_src_oids <- if (has_ref) ref_dt$src_object_id[!is.na(ref_dt$src_object_id)] else integer()
    seed_ref_oids <- if (has_ref) ref_dt$object_id[!is.na(ref_dt$src_object_id)] else integer()

    default_blocks <- assemble_idf_blocks(
        blk$blocks, blk$object_id, blk$class_id, dt_order,
        fmt_cache = fmt_cache, idd_env = idd_env,
        save_format = target_format, header = header, view_in_ip = FALSE, eol = eol
    )

    list(
        lineage_id = unique_id(),
        seed_uuid = priv$m_log$uuid,
        seed_version = idf$version(),
        seed_path = priv$m_path,
        seed_view_in_ip = priv$m_log$view_in_ip,
        seed_save_format = priv$m_log$save_format,
        seed_has_external = idf_has_external_dep_class(idd_env, idf_env),
        seed_order = dt_order,
        seed_order_val = seed_order_val,
        seed_order_all_zero = seed_order_all_zero,
        seed_max_rank = seed_max_rank,
        seed_ref_src_oids = seed_ref_src_oids,
        seed_ref_oids = seed_ref_oids,
        obj_ids = blk$object_id,
        obj_class_ids = blk$class_id,
        obj_blocks = blk$blocks,
        default_format = target_format,
        default_blocks = default_blocks,
        eol = eol,
        leading = leading,
        sep_at = sep_at,
        field = field,
        comment = comment,
        header = header,
        idd_env = idd_env
    )
}
# }}}

# stamp_idf_lineage {{{
# Mark a cloned seed Idf with the template's lineage token before passing it to
# a user measure. Survives deep_clone(), but is absent on any externally created
# or read_idf()-loaded Idf.
stamp_idf_lineage <- function(idf, template) {
    priv <- get_priv_env(idf)
    # Use a non-dot key so as.list.environment() in idf_deep_clone() preserves it
    priv$m_log$seed_lineage <- template$lineage_id
    invisible(idf)
}
# }}}

# save_idf_from_template {{{
# Save an Idf using a pre-built Seed-Delta template with 3-branch routing:
#   1. Unchanged descendant (no-op / baseline case): write cached seed blocks directly.
#   2. Mutated descendant: reformat only changed/added objects via m_log$order
#      and splice with untouched seed blocks in exact target save_format order.
#   3. Foreign Idf (e.g. read_idf(other)) or global state change (IP/SI,
#      external deps, m_path): fall back transparently to fast idf$save().
save_idf_from_template <- function(
    idf, template, path,
    format = eplusr_option("save_format"),
    overwrite = FALSE, copy_external = FALSE
) {
    if (!is_idf(idf)) abort("'idf' must be an Idf object.", "idf_format_template")

    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()

    target_format <- if (identical(format, "asis")) {
        priv$m_log$save_format
    } else {
        match.arg(format, c("sorted", "new_top", "new_bot"))
    }

    can_use_template <- !is.null(template) &&
        identical(priv$m_log$seed_lineage, template$lineage_id) &&
        identical(idf$version(), template$seed_version) &&
        !isTRUE(template$seed_view_in_ip) &&
        !isTRUE(priv$m_log$view_in_ip) &&
        !isTRUE(eplusr_option("view_in_ip")) &&
        !isTRUE(copy_external) &&
        !isTRUE(template$seed_has_external) &&
        identical(priv$m_path, template$seed_path) &&
        !idf_has_external_dep_class(idd_env, idf_env)

    # Branch 3: foreign Idf or global state change -> fast general idf$save()
    if (!can_use_template) {
        return(idf$save(path = path, format = format, overwrite = overwrite, copy_external = copy_external))
    }

    # Branch 1: unchanged descendant (no-op / baseline case)
    if (identical(priv$m_log$uuid, template$seed_uuid)) {
        out_path <- prepare_idf_save_path(path, overwrite = overwrite)
        if (identical(target_format, template$default_format)) {
            blocks <- template$default_blocks
        } else {
            fmt_cache <- get_idd_format_cache(idd_env, in_ip = FALSE)
            blocks <- assemble_idf_blocks(
                template$obj_blocks, template$obj_ids, template$obj_class_ids,
                priv$m_log$order, fmt_cache = fmt_cache, idd_env = idd_env,
                save_format = target_format, header = template$header,
                view_in_ip = FALSE, eol = template$eol
            )
        }
        write_lines(blocks, out_path)
        priv$log_saved()
        priv$m_path <- out_path
        return(invisible(out_path))
    }

    # Branch 2: mutated descendant -> splice dirty/added objects using m_log$order
    res_order <- priv$m_log$order
    if (is.null(res_order) || nrow(res_order) != nrow(idf_env$object)) {
        return(idf$save(path = path, format = format, overwrite = overwrite, copy_external = copy_external))
    }

    # Guard against unlikely delete+re-add ID collision on non-zero baseline seeds
    if (!isTRUE(template$seed_order_all_zero)) {
        return(idf$save(path = path, format = format, overwrite = overwrite, copy_external = copy_external))
    }

    out_path <- prepare_idf_save_path(path, overwrite = overwrite)
    fmt_cache <- get_idd_format_cache(idd_env, in_ip = FALSE)

    res_ids <- res_order$object_id
    m_seed <- collapse::fmatch(res_ids, template$obj_ids)
    is_dirty <- is.na(m_seed) |
        (res_order$object_order != template$seed_order_val[m_seed]) |
        (res_order$object_rank > template$seed_max_rank)

    # Operations like idf$unique() delete duplicate objects and rewrite
    # referencing objects' values without bumping their object_order. Mark any
    # objects that referenced a deleted seed object as dirty so they are
    # reformatted cleanly while keeping their exact object_order.
    if (length(template$seed_ref_src_oids) && length(template$obj_ids)) {
        del_ids <- template$obj_ids[is.na(collapse::fmatch(template$obj_ids, res_ids))]
        if (length(del_ids)) {
            hit_ref <- template$seed_ref_src_oids %iin% del_ids
            if (length(hit_ref)) {
                ref_dirty <- collapse::funique(template$seed_ref_oids[hit_ref])
                m_rd <- collapse::fmatch(ref_dirty, res_ids)
                ok_rd <- m_rd[!is.na(m_rd)]
                if (length(ok_rd)) is_dirty[ok_rd] <- TRUE
            }
        }
    }

    m_res <- length(res_ids)
    blocks <- character(m_res)
    cls_ids <- integer(m_res)

    clean_idx <- which(!is_dirty)
    if (length(clean_idx)) {
        seed_pos <- m_seed[clean_idx]
        blocks[clean_idx] <- template$obj_blocks[seed_pos]
        cls_ids[clean_idx] <- template$obj_class_ids[seed_pos]
    }

    dirty_idx <- which(is_dirty)
    if (length(dirty_idx)) {
        dirty_ids <- res_ids[dirty_idx]
        idf_cache <- get_idf_cache(idf_env)
        obj_rows <- idf_object_rows(idf_env, dirty_ids, cache = idf_cache)
        if (anyNA(obj_rows)) obj_rows <- obj_rows[!is.na(obj_rows)]
        sub_obj <- collapse::ss(idf_env$object, obj_rows, check = FALSE)
        sub_val <- idf_value_slice(idf_env, dirty_ids, nomatch = 0L, cache = idf_cache)
        dirty_blk <- format_idf_object_blocks(
            idd_env, sub_obj, sub_val,
            comment = template$comment, leading = template$leading,
            sep_at = template$sep_at, field = template$field,
            in_ip = FALSE, eol = template$eol, fmt_cache = fmt_cache
        )
        m_dirty <- collapse::fmatch(dirty_ids, dirty_blk$object_id)
        ok <- !is.na(m_dirty)
        if (any(ok)) {
            blocks[dirty_idx[ok]] <- dirty_blk$blocks[m_dirty[ok]]
            cls_ids[dirty_idx[ok]] <- dirty_blk$class_id[m_dirty[ok]]
        }
        # Drop any degenerate 0-value objects to match format_idf_lines()
        if (!all(ok)) {
            keep <- rep.int(TRUE, m_res)
            keep[dirty_idx[!ok]] <- FALSE
            blocks <- blocks[keep]
            cls_ids <- cls_ids[keep]
            res_ids <- res_ids[keep]
        }
    }

    out_blocks <- assemble_idf_blocks(
        blocks, res_ids, cls_ids, res_order,
        fmt_cache = fmt_cache, idd_env = idd_env,
        save_format = target_format, header = template$header,
        view_in_ip = FALSE, eol = template$eol
    )
    write_lines(out_blocks, out_path)
    priv$log_saved()
    priv$m_path <- out_path
    invisible(out_path)
}
# }}}

# save_idf_patch_from_template {{{
# Directly apply a parameter value patch table (object_id, field_index,
# value_chr, value_num) onto a seed template without cloning the full Idf,
# reformatting only the touched objects and preserving save_format byte-for-byte.
save_idf_patch_from_template <- function(
    template, seed_idf, dt_patch, path,
    format = eplusr_option("save_format"),
    overwrite = FALSE
) {
    if (!is_idf(seed_idf)) abort("'seed_idf' must be an Idf object.", "idf_format_template")

    priv <- get_priv_env(seed_idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()

    target_format <- if (identical(format, "asis")) {
        template$seed_save_format
    } else {
        match.arg(format, c("sorted", "new_top", "new_bot"))
    }

    fallback_patch_save <- function() {
        cl <- seed_idf$clone(deep = TRUE)
        if (nrow(dt_patch)) {
            cls_col <- if (has_names(dt_patch, "class_name")) {
                dt_patch$class_name
            } else {
                m_o <- idf_object_rows(idf_env, dt_patch$object_id)
                cids <- idf_env$object$class_id[m_o]
                crows <- idd_class_id_rows(get_idd_cache(idd_env), idd_env$class, cids)
                idd_env$class$class_name[crows]
            }
            dt_upd <- data.table(
                id = dt_patch$object_id,
                class = cls_col,
                index = dt_patch$field_index,
                value = dt_patch$value_chr
            )
            cl$update(dt_upd)
        }
        cl$save(path = path, format = format, overwrite = overwrite, copy_external = FALSE)
    }

    # Fall back cleanly when session/seed is in IP mode or seed has external deps
    if (is.null(template) || isTRUE(template$seed_view_in_ip) ||
        isTRUE(eplusr_option("view_in_ip")) || isTRUE(template$seed_has_external)) {
        return(fallback_patch_save())
    }

    if (!nrow(dt_patch)) {
        out_path <- prepare_idf_save_path(path, overwrite = overwrite)
        if (identical(target_format, template$default_format)) {
            write_lines(template$default_blocks, out_path)
        } else {
            fmt_cache <- get_idd_format_cache(idd_env, in_ip = FALSE)
            out_blocks <- assemble_idf_blocks(
                template$obj_blocks, template$obj_ids, template$obj_class_ids,
                template$seed_order, fmt_cache = fmt_cache, idd_env = idd_env,
                save_format = target_format, header = template$header,
                view_in_ip = FALSE, eol = template$eol
            )
            write_lines(out_blocks, out_path)
        }
        return(invisible(out_path))
    }

    # Fall back for NA patches (trailing empty field trimming), missing
    # value_num column, or duplicate (object_id, field_index) entries
    patch_oid <- dt_patch$object_id
    patch_fidx <- dt_patch$field_index
    patch_key <- paste0(patch_oid, ":", patch_fidx)
    if (!has_names(dt_patch, "value_num") || anyNA(dt_patch$value_chr) ||
        collapse::any_duplicated(patch_key)) {
        return(fallback_patch_save())
    }

    fmt_cache <- get_idd_format_cache(idd_env, in_ip = FALSE)
    cache <- fmt_cache$cache
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field

    dirty_ids <- collapse::funique(patch_oid)
    idf_cache <- get_idf_cache(idf_env)
    obj_rows <- idf_object_rows(idf_env, dirty_ids, cache = idf_cache)
    if (anyNA(obj_rows)) {
        return(fallback_patch_save())
    }
    sub_obj <- collapse::ss(idf_env$object, obj_rows, check = FALSE)
    sub_val <- idf_value_slice(idf_env, dirty_ids, nomatch = 0L, cache = idf_cache)

    # Ensure every patched field_index exists in sub_val (expanding intermediate
    # non-extensible optional fields with IDD defaults; fall back for extensible
    # fields or out-of-bounds indices so idf$update() handles group padding)
    sub_frows <- idd_field_id_rows(cache, fld_dt, sub_val$field_id)
    sub_fidx <- fld_dt$field_index[sub_frows]

    sub_key <- paste0(sub_val$object_id, ":", sub_fidx)
    m_row <- collapse::fmatch(patch_key, sub_key)

    if (anyNA(m_row)) {
        miss_oids <- collapse::funique(patch_oid[is.na(m_row)])
        extra_list <- vector("list", length(miss_oids))
        for (k in seq_along(miss_oids)) {
            oid_k <- miss_oids[[k]]
            cid_k <- sub_obj$class_id[collapse::whichv(sub_obj$object_id, oid_k)[[1L]]]
            crow_k <- idd_class_id_rows(cache, cls_dt, cid_k)
            num_fld_k <- cls_dt$num_fields[[crow_k]]
            num_ext_k <- cls_dt$num_extensible[[crow_k]]
            first_ext_k <- cls_dt$first_extensible[[crow_k]]
            max_need <- max(patch_fidx[collapse::whichv(patch_oid, oid_k)])

            if (is.na(max_need) || max_need < 1L || max_need > num_fld_k ||
                (num_ext_k > 0L && max_need >= first_ext_k)) {
                return(fallback_patch_save())
            }

            cur_fidx <- sub_fidx[collapse::whichv(sub_val$object_id, oid_k)]
            need_fidx <- setdiff(seq_len(max_need), cur_fidx)
            if (length(need_fidx)) {
                frows_new <- if (cache$can_index_field) {
                    idd_field_rows(cache, cid_k, need_fidx)
                } else {
                    m_f <- which(fld_dt$class_id == cid_k & fld_dt$field_index %in% need_fidx)
                    m_f[collapse::fmatch(need_fidx, fld_dt$field_index[m_f])]
                }
                if (length(frows_new) != length(need_fidx) || anyNA(frows_new)) {
                    return(fallback_patch_save())
                }
                extra_list[[k]] <- data.table(
                    value_id = rep.int(NA_integer_, length(need_fidx)),
                    value_chr = fld_dt$default_chr[frows_new],
                    value_num = fld_dt$default_num[frows_new],
                    object_id = rep.int(oid_k, length(need_fidx)),
                    field_id = fld_dt$field_id[frows_new]
                )
            }
        }
        extra_dt <- rbindlist(extra_list, use.names = TRUE)
        if (nrow(extra_dt)) {
            sub_val <- rbindlist(list(sub_val, extra_dt), use.names = TRUE)
            sub_frows <- idd_field_id_rows(cache, fld_dt, sub_val$field_id)
            sub_fidx <- fld_dt$field_index[sub_frows]
            sub_key <- paste0(sub_val$object_id, ":", sub_fidx)
            m_row <- collapse::fmatch(patch_key, sub_key)
        }
    }

    if (anyNA(m_row)) {
        return(fallback_patch_save())
    }

    # Fall back if any patched field is a Name field or referenced source value
    # (which requires updating referencing objects' value_chr as well)
    patched_frows <- sub_frows[m_row]
    if (any(fld_dt$is_name[patched_frows])) {
        return(fallback_patch_save())
    }
    patched_vids <- sub_val$value_id[m_row]
    if (nrow(idf_env$reference) && any(!is.na(patched_vids)) &&
        length(idf_env$reference$src_value_id %iin% patched_vids[!is.na(patched_vids)])) {
        return(fallback_patch_save())
    }

    out_path <- prepare_idf_save_path(path, overwrite = overwrite)

    set(sub_val, m_row, "value_chr", dt_patch$value_chr)
    set(sub_val, m_row, "value_num", dt_patch$value_num)

    dirty_blk <- format_idf_object_blocks(
        idd_env, sub_obj, sub_val,
        comment = template$comment, leading = template$leading,
        sep_at = template$sep_at, field = template$field,
        in_ip = FALSE, eol = template$eol, fmt_cache = fmt_cache
    )

    obj_blocks <- template$obj_blocks
    m_tpl <- collapse::fmatch(dirty_blk$object_id, template$obj_ids)
    obj_blocks[m_tpl] <- dirty_blk$blocks

    # Bump object_order by +1L for patched objects and any referencing objects
    # (matching set_idf_object() -> log_add_order(c(changed, updated)) in idf$update())
    dt_order <- copy(template$seed_order)
    ref_dt <- idf_env$reference
    ref_oids <- if (nrow(ref_dt)) {
        idx_ref <- ref_dt$src_object_id %iin% dirty_ids
        if (length(idx_ref)) collapse::funique(ref_dt$object_id[idx_ref]) else integer()
    } else {
        integer()
    }
    bump_ids <- collapse::funique(c(dirty_ids, ref_oids))
    m_ord <- collapse::fmatch(bump_ids, dt_order$object_id)
    ok_ord <- m_ord[!is.na(m_ord)]
    if (length(ok_ord)) {
        set(dt_order, ok_ord, "object_order", dt_order$object_order[ok_ord] + 1L)
    }

    out_blocks <- assemble_idf_blocks(
        obj_blocks, template$obj_ids, template$obj_class_ids, dt_order,
        fmt_cache = fmt_cache, idd_env = idd_env,
        save_format = target_format, header = template$header,
        view_in_ip = FALSE, eol = template$eol
    )
    write_lines(out_blocks, out_path)
    invisible(out_path)
}
# }}}
