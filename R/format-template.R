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
    "Table:Lookup",
    "PythonPlugin:Instance"
)

IDF_EXTERNAL_DEP_FIELDS <- c(
    "File Name",
    "File Name",
    "File Name",
    "FMU File Name",
    "FMU File Name",
    "FMU File Name",
    "FMU File Name",
    "FMU File Name",
    "External File Name",
    "External File Name",
    "Python Module Name"
)

IDF_EXTERNAL_DEP_WATCH_CLASSES <- c(
    IDF_EXTERNAL_DEP_CLASSES,
    "PythonPlugin:SearchPaths"
)

# idf_get_macro_lines {{{
idf_get_macro_lines <- function(idf_env) {
    if (is.environment(idf_env)) {
        if (exists("macro", envir = idf_env, inherits = FALSE)) {
            get("macro", envir = idf_env, inherits = FALSE)
        } else {
            NULL
        }
    } else {
        attr(idf_env, "macro") %||% idf_env[["macro"]]
    }
}
# }}}

# idf_has_macro_include {{{
idf_has_macro_include <- function(idf_env) {
    macros <- idf_get_macro_lines(idf_env)
    !is.null(macros) && length(macros) > 0L &&
        any(stri_detect_regex(macros, "^##include(?:silent)?(?:[ \\t]|$)", case_insensitive = TRUE))
}
# }}}

# idf_external_dep_class_ids {{{
idf_external_dep_class_ids <- function(idd_env) {
    cls_dt <- idd_env$class
    cls_dt$class_id[cls_dt$class_name %chin% IDF_EXTERNAL_DEP_CLASSES]
}
# }}}

# idf_external_dep_watch_class_ids {{{
idf_external_dep_watch_class_ids <- function(idd_env) {
    cls_dt <- idd_env$class
    cls_dt$class_id[cls_dt$class_name %chin% IDF_EXTERNAL_DEP_WATCH_CLASSES]
}
# }}}

# idf_has_external_dep_class {{{
idf_has_external_dep_class <- function(idd_env, idf_env) {
    if (idf_has_macro_include(idf_env)) return(TRUE)
    if (!nrow(idf_env$object)) return(FALSE)
    dep_ids <- idf_external_dep_class_ids(idd_env)
    if (!length(dep_ids)) return(FALSE)
    length(idf_env$object$class_id %iin% dep_ids) > 0L
}
# }}}

# idf_has_external_dep {{{
# Fast zero-I/O check whether any external-dependency class object actually has
# a non-NA external file path value or EPMacro ##include directive.
idf_has_external_dep <- function(idd_env, idf_env) {
    if (idf_has_macro_include(idf_env)) return(TRUE)
    if (!nrow(idf_env$object)) return(FALSE)
    cls_dt <- idd_env$class
    m_cls <- collapse::fmatch(IDF_EXTERNAL_DEP_CLASSES, cls_dt$class_name)
    ok_cls <- !is.na(m_cls)
    if (!any(ok_cls)) return(FALSE)

    dep_cids <- cls_dt$class_id[m_cls[ok_cls]]
    obj_cids <- idf_env$object$class_id
    hit_obj <- obj_cids %iin% dep_cids
    if (!length(hit_obj)) return(FALSE)

    dep_fnames <- IDF_EXTERNAL_DEP_FIELDS[ok_cls]
    present_cids <- collapse::funique(obj_cids[hit_obj])
    m_p <- collapse::fmatch(present_cids, dep_cids)
    frows <- match_idd_field_rows(idd_env, present_cids, dep_fnames[m_p], underscore = FALSE)
    if (is.null(frows)) {
        fld_dt <- idd_env$field
        frows <- collapse::fmatch(
            list(present_cids, dep_fnames[m_p]),
            list(fld_dt$class_id, fld_dt$field_name),
            overid = 2L
        )
    }
    frows <- frows[!is.na(frows)]
    if (!length(frows)) return(FALSE)

    dep_fids <- idd_env$field$field_id[frows]
    sub_val <- idf_value_slice(idf_env, idf_env$object$object_id[hit_obj], nomatch = 0L)
    if (!nrow(sub_val)) return(FALSE)
    hit_val <- sub_val$field_id %iin% dep_fids
    if (!length(hit_val)) return(FALSE)
    any(!is.na(sub_val$value_chr[hit_val]))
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

# assemble_idf_blocks_with_slots {{{
# Assemble pre-formatted per-object text blocks into a flat character vector
# ready for write_lines() AND return obj_slot (mapping each input object index
# to its exact slot in the output vector), preserving save_format ("sorted",
# "new_top", "new_bot") and header/EOL rules byte-for-byte.
assemble_idf_blocks_with_slots <- function(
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
        return(list(blocks = hdr_block %||% character(), obj_slot = integer()))
    }

    p <- resolve_idf_object_order(obj_ids, obj_class_ids, dt_order = dt_order, save_format = save_format)
    blk_ord <- obj_blocks[p]
    cls_ord <- obj_class_ids[p]
    n_top <- if (header) 1L else 0L

    if (save_format == "sorted") {
        is_new_cls <- c(TRUE, cls_ord[-1L] != cls_ord[-m])
        ci <- which(is_new_cls)
        n_cls <- length(ci)
        crows <- idd_class_id_rows(fmt_cache$cache, idd_env$class, cls_ord[ci])
        chdrs <- paste0(eol, fmt_cache$class_header[crows], eol)
        if (!header) {
            chdrs[[1L]] <- paste0(fmt_cache$class_header[crows[[1L]]], eol)
        }

        out <- character(n_top + m + n_cls)
        if (header) out[[1L]] <- hdr_block

        # Each class boundary shifts subsequent object positions by +1
        hdr_pos <- n_top + ci + seq.int(0L, n_cls - 1L)
        cls_run <- cumsum(is_new_cls)
        obj_pos <- n_top + seq_len(m) + cls_run

        out[hdr_pos] <- chdrs
        out[obj_pos] <- blk_ord

        obj_slot <- integer(m)
        obj_slot[p] <- obj_pos
        list(blocks = out, obj_slot = obj_slot)
    } else {
        out <- if (header) c(hdr_block, blk_ord) else blk_ord
        obj_slot <- integer(m)
        obj_slot[p] <- n_top + seq_len(m)
        list(blocks = out, obj_slot = obj_slot)
    }
}
# }}}

# assemble_idf_blocks {{{
assemble_idf_blocks <- function(
    obj_blocks, obj_ids, obj_class_ids, dt_order,
    fmt_cache, idd_env,
    save_format = c("sorted", "new_top", "new_bot"),
    header = TRUE, view_in_ip = FALSE,
    eol = if (.Platform$OS.type == "windows") "\r\n" else "\n"
) {
    assemble_idf_blocks_with_slots(
        obj_blocks = obj_blocks, obj_ids = obj_ids, obj_class_ids = obj_class_ids,
        dt_order = dt_order, fmt_cache = fmt_cache, idd_env = idd_env,
        save_format = save_format, header = header, view_in_ip = view_in_ip, eol = eol
    )$blocks
}
# }}}

# idf_template_layout {{{
idf_template_layout <- function(template, save_format, idd_env, fmt_cache = NULL) {
    layouts <- template$layouts
    if (is.environment(layouts)) {
        lay <- get0(save_format, envir = layouts, inherits = FALSE)
        if (!is.null(lay)) return(lay)
    }
    if (is.null(fmt_cache)) fmt_cache <- get_idd_format_cache(idd_env, in_ip = FALSE)
    lay <- assemble_idf_blocks_with_slots(
        template$obj_blocks, template$obj_ids, template$obj_class_ids,
        template$seed_order, fmt_cache = fmt_cache, idd_env = idd_env,
        save_format = save_format, header = template$header,
        view_in_ip = FALSE, eol = template$eol
    )
    if (is.environment(layouts)) layouts[[save_format]] <- lay
    lay
}
# }}}

# splice_idf_template_blocks {{{
# Splice reformatted dirty object blocks directly into pre-ordered template
# slots in O(dirty) without re-sorting the full model.
splice_idf_template_blocks <- function(layout, dirty_slots, dirty_blocks,
                                       target_format, header = TRUE,
                                       dirty_orders = NULL) {
    if (!length(dirty_slots)) return(layout$blocks)

    if (target_format == "sorted") {
        out <- layout$blocks
        out[dirty_slots] <- dirty_blocks
        return(out)
    }

    if (length(dirty_slots) > 1L) {
        o <- if (is.null(dirty_orders)) {
            collapse::radixorder(dirty_slots)
        } else if (target_format == "new_top") {
            collapse::radixorder(-dirty_orders, dirty_slots)
        } else {
            collapse::radixorder(dirty_orders, dirty_slots)
        }
        dirty_blocks <- dirty_blocks[o]
    }

    if (target_format == "new_top") {
        if (header) {
            c(layout$blocks[[1L]], dirty_blocks, layout$blocks[-c(1L, dirty_slots)])
        } else {
            c(dirty_blocks, layout$blocks[-dirty_slots])
        }
    } else {
        c(layout$blocks[-dirty_slots], dirty_blocks)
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
    ord <- as_idf_order(priv$m_log$order)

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

    seed_order_all_zero <- is.null(ord) || !length(ord$order_ids) || all(ord$order_val == 0L)
    seed_max_rank <- if (is.null(ord)) 0L else ord$max_rank

    ref_dt <- idf_env$reference
    has_ref <- nrow(ref_dt) > 0L && any(!is.na(ref_dt$src_object_id))
    seed_ref_src_oids <- if (has_ref) ref_dt$src_object_id[!is.na(ref_dt$src_object_id)] else integer()
    seed_ref_oids <- if (has_ref) ref_dt$object_id[!is.na(ref_dt$src_object_id)] else integer()

    ext_class_ids <- idf_external_dep_class_ids(idd_env)
    ext_watch_class_ids <- idf_external_dep_watch_class_ids(idd_env)
    seed_has_ext_class <- idf_has_macro_include(idf_env) ||
        (length(ext_class_ids) > 0L && length(idf_env$object$class_id %iin% ext_class_ids) > 0L)
    if (seed_has_ext_class) {
        base_dir <- if (!is.null(priv$m_path) && dir.exists(dirname(priv$m_path))) dirname(priv$m_path) else NULL
        ext_deps <- get_idf_external_deps(idd_env, idf_env, base_dir)
        seed_has_external <- nrow(ext_deps) > 0L
        seed_ext_needs_resolve <- if (seed_has_external) {
            any(!ext_deps$exist) || any(ext_deps$value_chr != ext_deps$path)
        } else {
            FALSE
        }
    } else {
        seed_has_external <- FALSE
        seed_ext_needs_resolve <- FALSE
    }

    init_layout <- assemble_idf_blocks_with_slots(
        blk$blocks, blk$object_id, blk$class_id, ord,
        fmt_cache = fmt_cache, idd_env = idd_env,
        save_format = target_format, header = header, view_in_ip = FALSE, eol = eol
    )
    layouts <- new.env(hash = FALSE, parent = emptyenv())
    layouts[[target_format]] <- init_layout

    list(
        lineage_id = unique_id(),
        seed_uuid = priv$m_log$uuid,
        seed_version = idf$version(),
        seed_path = priv$m_path,
        seed_view_in_ip = priv$m_log$view_in_ip,
        seed_save_format = priv$m_log$save_format,
        ext_watch_class_ids = ext_watch_class_ids,
        seed_has_ext_class = seed_has_ext_class,
        seed_has_external = seed_has_external,
        seed_ext_needs_resolve = seed_ext_needs_resolve,
        seed_order = ord,
        seed_order_all_zero = seed_order_all_zero,
        seed_max_rank = seed_max_rank,
        seed_ref_src_oids = seed_ref_src_oids,
        seed_ref_oids = seed_ref_oids,
        obj_ids = blk$object_id,
        obj_class_ids = blk$class_id,
        obj_blocks = blk$blocks,
        default_format = target_format,
        default_blocks = init_layout$blocks,
        layouts = layouts,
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

    ext_ok <- if (isTRUE(copy_external)) {
        !isTRUE(template$seed_has_external)
    } else {
        !isTRUE(template$seed_ext_needs_resolve)
    }

    can_use_template <- !is.null(template) &&
        identical(priv$m_log$seed_lineage, template$lineage_id) &&
        identical(idf$version(), template$seed_version) &&
        !isTRUE(template$seed_view_in_ip) &&
        !isTRUE(priv$m_log$view_in_ip) &&
        !isTRUE(eplusr_option("view_in_ip")) &&
        ext_ok &&
        identical(priv$m_path, template$seed_path)

    # Branch 3: foreign Idf or global state change -> fast general idf$save()
    if (!can_use_template) {
        return(idf$save(path = path, format = format, overwrite = overwrite, copy_external = copy_external))
    }

    # Branch 1: unchanged descendant (no-op / baseline case)
    if (identical(priv$m_log$uuid, template$seed_uuid)) {
        out_path <- prepare_idf_save_path(path, overwrite = overwrite)
        layout <- idf_template_layout(template, target_format, idd_env)
        write_lines(layout$blocks, out_path)
        priv$log_saved()
        priv$m_path <- out_path
        return(invisible(out_path))
    }

    # Branch 2: mutated descendant -> splice dirty/added objects using compact m_log$order
    res_order <- as_idf_order(priv$m_log$order)
    if (is.null(res_order) || length(res_order$object_id) != nrow(idf_env$object)) {
        return(idf$save(path = path, format = format, overwrite = overwrite, copy_external = copy_external))
    }

    # Guard against unlikely delete+re-add ID collision on non-zero baseline seeds
    if (!isTRUE(template$seed_order_all_zero)) {
        return(idf$save(path = path, format = format, overwrite = overwrite, copy_external = copy_external))
    }

    res_ids <- res_order$object_id
    m_seed <- collapse::fmatch(res_ids, template$obj_ids)
    is_dirty <- is.na(m_seed)
    if (length(res_order$order_ids)) {
        nz_ids <- res_order$order_ids[res_order$order_val != 0L]
        if (length(nz_ids)) {
            m_nz <- idf_order_lookup_pos(res_order, nz_ids)
            ok_nz <- m_nz[collapse::whichNA(m_nz, invert = TRUE)]
            if (length(ok_nz)) is_dirty[ok_nz] <- TRUE
        }
    }
    if (!is.null(res_order$object_rank)) {
        hi_rk <- collapse::whichv(res_order$object_rank > template$seed_max_rank, TRUE)
        if (length(hi_rk)) is_dirty[hi_rk] <- TRUE
    } else if (length(res_ids) > template$seed_max_rank) {
        is_dirty[seq.int(template$seed_max_rank + 1L, length(res_ids))] <- TRUE
    }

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

    dirty_idx <- which(is_dirty)
    sub_obj <- NULL
    idf_cache <- NULL
    if (length(dirty_idx)) {
        dirty_ids <- res_ids[dirty_idx]
        idf_cache <- get_idf_cache(idf_env)
        obj_rows <- idf_object_rows(idf_env, dirty_ids, cache = idf_cache)
        if (anyNA(obj_rows)) obj_rows <- obj_rows[!is.na(obj_rows)]
        sub_obj <- collapse::ss(idf_env$object, obj_rows, check = FALSE)

        # If any external-dependency object was added or modified, delegate to
        # idf$save() so relative path resolution, broken-link warnings, and
        # copy_external behave identically.
        if (length(template$ext_watch_class_ids) &&
            length(sub_obj$class_id %iin% template$ext_watch_class_ids)) {
            return(idf$save(path = path, format = format, overwrite = overwrite, copy_external = copy_external))
        }
    }

    out_path <- prepare_idf_save_path(path, overwrite = overwrite)
    fmt_cache <- get_idd_format_cache(idd_env, in_ip = FALSE)

    dirty_blk <- NULL
    m_dirty <- integer()
    ok_dirty <- logical()
    if (length(dirty_idx)) {
        dirty_ids <- res_ids[dirty_idx]
        sub_val <- idf_value_slice(idf_env, dirty_ids, nomatch = 0L, cache = idf_cache)
        dirty_blk <- format_idf_object_blocks(
            idd_env, sub_obj, sub_val,
            comment = template$comment, leading = template$leading,
            sep_at = template$sep_at, field = template$field,
            in_ip = FALSE, eol = template$eol, fmt_cache = fmt_cache
        )
        m_dirty <- collapse::fmatch(dirty_ids, dirty_blk$object_id)
        ok_dirty <- !is.na(m_dirty)
    }

    # Fast O(dirty) pre-ordered slot splicing when object set and ranks are unchanged
    same_order <- identical(res_ids, template$seed_order$object_id) &&
        identical(res_order$object_rank, template$seed_order$object_rank) &&
        length(res_ids) == length(template$obj_ids) &&
        !anyNA(m_seed) &&
        all(ok_dirty)

    if (same_order && (!length(dirty_idx) ||
        identical(dirty_blk$class_id[m_dirty], template$obj_class_ids[m_seed[dirty_idx]]))) {
        layout <- idf_template_layout(template, target_format, idd_env, fmt_cache)
        if (!length(dirty_idx)) {
            out_blocks <- layout$blocks
        } else if (target_format == "sorted") {
            d_slot <- layout$obj_slot[m_seed[dirty_idx]]
            out_blocks <- splice_idf_template_blocks(
                layout, d_slot, dirty_blk$blocks[m_dirty],
                target_format = "sorted", header = template$header
            )
        } else {
            dirty_ids <- res_ids[dirty_idx]
            m_ord <- collapse::fmatch(dirty_ids, res_order$order_ids)
            d_ord <- ifelse(is.na(m_ord), 0L, res_order$order_val[m_ord])
            if (all(d_ord > 0L)) {
                d_slot <- layout$obj_slot[m_seed[dirty_idx]]
                out_blocks <- splice_idf_template_blocks(
                    layout, d_slot, dirty_blk$blocks[m_dirty],
                    target_format = target_format, header = template$header,
                    dirty_orders = d_ord
                )
            } else {
                same_order <- FALSE
            }
        }
    } else {
        same_order <- FALSE
    }

    if (!same_order) {
        m_res <- length(res_ids)
        blocks <- character(m_res)
        cls_ids <- integer(m_res)

        clean_idx <- which(!is_dirty)
        if (length(clean_idx)) {
            seed_pos <- m_seed[clean_idx]
            blocks[clean_idx] <- template$obj_blocks[seed_pos]
            cls_ids[clean_idx] <- template$obj_class_ids[seed_pos]
        }

        if (length(dirty_idx)) {
            if (any(ok_dirty)) {
                blocks[dirty_idx[ok_dirty]] <- dirty_blk$blocks[m_dirty[ok_dirty]]
                cls_ids[dirty_idx[ok_dirty]] <- dirty_blk$class_id[m_dirty[ok_dirty]]
            }
            # Drop any degenerate 0-value objects to match format_idf_lines()
            if (!all(ok_dirty)) {
                keep <- rep.int(TRUE, m_res)
                keep[dirty_idx[!ok_dirty]] <- FALSE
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
    }

    write_lines(out_blocks, out_path)
    priv$log_saved()
    priv$m_path <- out_path
    invisible(out_path)
}
# }}}

# plan_idf_direct_patch {{{
# Authoritative eligibility check and pre-expanded object/value patch plan shared
# by ParametricJob$param() and save_idf_patch_from_template(). Supports both
# materialized fields and unmaterialized non-extensible optional fields (padded
# with IDD defaults); rejects NA resets, Name/referenced source fields, Version
# edits, duplicate keys, IP mode, external dependencies, and extensible expansion.
plan_idf_direct_patch <- function(idd_env, idf_env, dt_patch, template, check_case = FALSE) {
    if (is.null(template) || isTRUE(template$seed_view_in_ip) ||
        isTRUE(eplusr_option("view_in_ip")) || isTRUE(template$seed_ext_needs_resolve)) {
        return(list(eligible = FALSE))
    }

    if (!nrow(dt_patch)) {
        return(list(eligible = TRUE, empty = TRUE))
    }

    if (!isTRUE(check_case) && !has_names(dt_patch, "value_num")) {
        return(list(eligible = FALSE))
    }

    # NA values require trailing empty field trimming via idf$update()
    if (anyNA(dt_patch$value_chr)) {
        return(list(eligible = FALSE))
    }

    # Modifying Version object must hit set_idf_object()'s prohibition check
    if (has_names(dt_patch, "class_name") && collapse::anyv(dt_patch$class_name, "Version")) {
        return(list(eligible = FALSE))
    }

    patch_oid <- dt_patch$object_id
    patch_fidx <- dt_patch$field_index

    if (isTRUE(check_case)) {
        dup_key <- paste(dt_patch$case_index, patch_oid, patch_fidx, sep = ":")
        if (collapse::any_duplicated(dup_key)) return(list(eligible = FALSE))
        pair_key <- paste0(patch_oid, ":", patch_fidx)
        u_pos <- collapse::whichv(duplicated(pair_key), FALSE)
        u_oid <- patch_oid[u_pos]
        u_fidx <- patch_fidx[u_pos]
        u_key <- pair_key[u_pos]
    } else {
        u_key <- paste0(patch_oid, ":", patch_fidx)
        if (collapse::any_duplicated(u_key)) return(list(eligible = FALSE))
        u_oid <- patch_oid
        u_fidx <- patch_fidx
    }

    dirty_ids <- collapse::funique(u_oid)
    idf_cache <- get_idf_cache(idf_env)
    obj_rows <- idf_object_rows(idf_env, dirty_ids, cache = idf_cache)
    if (anyNA(obj_rows)) {
        return(list(eligible = FALSE))
    }
    sub_obj <- collapse::ss(idf_env$object, obj_rows, check = FALSE)
    if (collapse::anyv(sub_obj$class_id, 1L)) {
        return(list(eligible = FALSE))
    }
    if (length(template$ext_watch_class_ids) &&
        length(sub_obj$class_id %iin% template$ext_watch_class_ids)) {
        return(list(eligible = FALSE))
    }

    fmt_cache <- get_idd_format_cache(idd_env, in_ip = FALSE)
    cache <- fmt_cache$cache
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field

    sub_val <- idf_value_slice(idf_env, dirty_ids, nomatch = 0L, cache = idf_cache)
    sub_frows <- idd_field_id_rows(cache, fld_dt, sub_val$field_id)
    sub_fidx <- fld_dt$field_index[sub_frows]
    sub_key <- paste0(sub_val$object_id, ":", sub_fidx)
    m_u <- collapse::fmatch(u_key, sub_key)

    pad_val <- NULL
    if (anyNA(m_u)) {
        miss_oids <- collapse::funique(u_oid[is.na(m_u)])
        extra_list <- vector("list", length(miss_oids))
        pad_list <- vector("list", length(miss_oids))

        for (k in seq_along(miss_oids)) {
            oid_k <- miss_oids[[k]]
            o_pos <- collapse::whichv(sub_obj$object_id, oid_k)[[1L]]
            cid_k <- sub_obj$class_id[[o_pos]]
            crow_k <- idd_class_id_rows(cache, cls_dt, cid_k)
            num_fld_k <- cls_dt$num_fields[[crow_k]]
            num_ext_k <- cls_dt$num_extensible[[crow_k]]
            first_ext_k <- cls_dt$first_extensible[[crow_k]]
            tgt_fidx <- u_fidx[collapse::whichv(u_oid, oid_k)]
            max_need <- max(tgt_fidx)

            if (is.na(max_need) || max_need < 1L || max_need > num_fld_k ||
                (num_ext_k > 0L && max_need >= first_ext_k)) {
                return(list(eligible = FALSE))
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
                    return(list(eligible = FALSE))
                }
                def_chr <- fld_dt$default_chr[frows_new]
                def_num <- fld_dt$default_num[frows_new]
                fid_new <- fld_dt$field_id[frows_new]
                extra_list[[k]] <- data.table(
                    value_id = rep.int(NA_integer_, length(need_fidx)),
                    value_chr = def_chr,
                    value_num = def_num,
                    object_id = rep.int(oid_k, length(need_fidx)),
                    field_id = fid_new
                )

                # Intermediate padded fields (not themselves patched) need validation in $param()
                inter <- is.na(collapse::fmatch(need_fidx, tgt_fidx))
                if (isTRUE(check_case) && any(inter)) {
                    i_pos <- collapse::whichv(inter, TRUE)
                    n_i <- length(i_pos)
                    pad_list[[k]] <- data.table(
                        class_id = rep.int(cid_k, n_i),
                        class_name = rep.int(cls_dt$class_name[[crow_k]], n_i),
                        object_id = rep.int(oid_k, n_i),
                        object_name = rep.int(sub_obj$object_name[[o_pos]], n_i),
                        field_id = fid_new[i_pos],
                        field_index = need_fidx[i_pos],
                        field_name = fld_dt$field_name[frows_new[i_pos]],
                        value_chr = def_chr[i_pos],
                        value_num = def_num[i_pos]
                    )
                }
            }
        }

        extra_dt <- rbindlist(extra_list, use.names = TRUE)
        if (nrow(extra_dt)) {
            sub_val <- rbindlist(list(sub_val, extra_dt), use.names = TRUE)
            sub_frows <- idd_field_id_rows(cache, fld_dt, sub_val$field_id)
            sub_fidx <- fld_dt$field_index[sub_frows]
            sub_key <- paste0(sub_val$object_id, ":", sub_fidx)
            m_u <- collapse::fmatch(u_key, sub_key)
        }
        if (isTRUE(check_case)) {
            pad_dt <- rbindlist(pad_list, use.names = TRUE)
            if (nrow(pad_dt)) pad_val <- pad_dt
        }
    }

    if (anyNA(m_u)) {
        return(list(eligible = FALSE))
    }

    # Reject Name fields, newly materialized source fields, or existing referenced source values
    patched_frows <- sub_frows[m_u]
    if (any(fld_dt$is_name[patched_frows])) {
        return(list(eligible = FALSE))
    }
    patched_vids <- sub_val$value_id[m_u]
    is_new_p <- is.na(patched_vids)
    if (any(is_new_p) && any(fld_dt$src_enum[patched_frows[is_new_p]] > 0L)) {
        return(list(eligible = FALSE))
    }
    if (nrow(idf_env$reference)) {
        exist_vids <- patched_vids[!is_new_p]
        if (length(exist_vids)) {
            cand_ref <- idf_ref_slice(idf_env, dirty_ids, by = "src_object_id", nomatch = 0L, cache = idf_cache)
            if (nrow(cand_ref) && length(cand_ref$src_value_id %iin% exist_vids)) {
                return(list(eligible = FALSE))
            }
        }
    }

    m_tpl <- collapse::fmatch(sub_obj$object_id, template$obj_ids)
    if (anyNA(m_tpl)) {
        return(list(eligible = FALSE))
    }

    list(
        eligible = TRUE,
        empty = FALSE,
        dirty_ids = dirty_ids,
        sub_obj = sub_obj,
        sub_val_base = sub_val,
        sub_frows = sub_frows,
        sub_key = sub_key,
        pad_val = pad_val,
        m_row = if (isTRUE(check_case)) NULL else m_u,
        m_tpl = m_tpl,
        fmt_cache = fmt_cache
    )
}
# }}}

# save_idf_patch_from_template {{{
# Directly apply a parameter value patch table (object_id, field_index,
# value_chr, value_num) onto a seed template without cloning the full Idf,
# reformatting only the touched objects and preserving save_format byte-for-byte.
save_idf_patch_from_template <- function(
    template, seed_idf, dt_patch, path,
    format = eplusr_option("save_format"),
    overwrite = FALSE,
    plan = NULL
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

    owns_plan <- is.null(plan)
    if (owns_plan) {
        plan <- plan_idf_direct_patch(idd_env, idf_env, dt_patch, template, check_case = FALSE)
    }
    if (!isTRUE(plan$eligible)) {
        return(fallback_patch_save())
    }

    if (isTRUE(plan$empty) || !nrow(dt_patch)) {
        out_path <- prepare_idf_save_path(path, overwrite = overwrite)
        layout <- idf_template_layout(template, target_format, idd_env)
        write_lines(layout$blocks, out_path)
        return(invisible(out_path))
    }

    sub_obj <- plan$sub_obj
    sub_val <- if (owns_plan) plan$sub_val_base else copy(plan$sub_val_base)
    m_row <- if (!is.null(plan$m_row)) {
        plan$m_row
    } else {
        collapse::fmatch(paste0(dt_patch$object_id, ":", dt_patch$field_index), plan$sub_key)
    }
    if (anyNA(m_row)) {
        return(fallback_patch_save())
    }

    out_path <- prepare_idf_save_path(path, overwrite = overwrite)

    set(sub_val, m_row, "value_chr", dt_patch$value_chr)
    set(sub_val, m_row, "value_num", dt_patch$value_num)

    fmt_cache <- plan$fmt_cache
    dirty_blk <- format_idf_object_blocks(
        idd_env, sub_obj, sub_val,
        comment = template$comment, leading = template$leading,
        sep_at = template$sep_at, field = template$field,
        in_ip = FALSE, eol = template$eol, fmt_cache = fmt_cache
    )

    m_tpl <- if (!is.null(plan$m_tpl) && identical(dirty_blk$object_id, sub_obj$object_id)) {
        plan$m_tpl
    } else {
        collapse::fmatch(dirty_blk$object_id, template$obj_ids)
    }

    if (target_format == "sorted" || isTRUE(template$seed_order_all_zero)) {
        layout <- idf_template_layout(template, target_format, idd_env, fmt_cache)
        d_slot <- layout$obj_slot[m_tpl]
        out_blocks <- splice_idf_template_blocks(
            layout, d_slot, dirty_blk$blocks,
            target_format = target_format, header = template$header
        )
    } else {
        obj_blocks <- template$obj_blocks
        obj_blocks[m_tpl] <- dirty_blk$blocks

        # Bump object_order by +1L for truly patched objects only
        patch_order <- idf_order_add(as_idf_order(template$seed_order), plan$dirty_ids)

        out_blocks <- assemble_idf_blocks(
            obj_blocks, template$obj_ids, template$obj_class_ids, patch_order,
            fmt_cache = fmt_cache, idd_env = idd_env,
            save_format = target_format, header = template$header,
            view_in_ip = FALSE, eol = template$eol
        )
    }
    write_lines(out_blocks, out_path)
    invisible(out_path)
}
# }}}
