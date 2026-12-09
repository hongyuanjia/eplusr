#' @importFrom cli cat_bullet cat_line cat_rule symbol
#' @importFrom data.table copy data.table setattr
#' @include idd.R
#' @include idf.R
NULL

# empty_validity {{{
# An empty IDF Validity report
empty_validity <- function() {
    validity <- vector("list", 13L)

    chks <- c("missing_object", "duplicate_object", "conflict_name",
        "incomplete_extensible", "missing_value", "invalid_autosize",
        "invalid_autocalculate", "invalid_character", "invalid_numeric",
        "invalid_integer", "invalid_choice", "invalid_range",
        "invalid_reference"
    )

    setattr(validity, "names", chks)

    validity$missing_object <- character()

    empty_check <- data.table(
        object_id = integer(0),
        object_name = character(0),
        class_id = integer(0),
        class_name = character(0),
        field_id = integer(0),
        field_index = integer(0),
        field_name = character(0),
        units = character(0),
        ip_units = character(0),
        type_enum = integer(0),
        value_id = character(0),
        value_chr = character(0),
        value_num = character(0)
    )

    for (chk in setdiff(chks, "missing_object")) {
        validity[[chk]] <- empty_check
    }

    setattr(validity, "class", c("IdfValidity", "list"))

    validity
}
# }}}
# val_active_rows {{{
val_active_rows <- function(env_in) {
    if (!is.null(env_in$active)) return(env_in$active)
    seq_len(nrow(env_in$value))
}
# }}}
# exclude_active_rows {{{
exclude_active_rows <- function(env_in, rel_drop) {
    if (!length(rel_drop)) return(invisible(env_in))
    if (isTRUE(env_in$use_active)) {
        act <- val_active_rows(env_in)
        env_in$active <- act[-rel_drop]
    } else {
        v <- env_in$value
        keep <- seq_len(nrow(v))[-rel_drop]
        env_in$value <- collapse::ss(v, keep, check = FALSE)
    }
    invisible(env_in)
}
# }}}
# val_f_rows {{{
val_f_rows <- function(idd_env, env_in, rows = NULL) {
    if (!is.null(env_in$f_rows)) {
        return(if (is.null(rows)) env_in$f_rows else env_in$f_rows[rows])
    }
    idd_cache <- env_in$idd_cache %||% get_idd_cache(idd_env)
    fids <- .subset2(env_in$value, "field_id")
    if (!is.null(rows)) fids <- fids[rows]
    idd_field_id_rows(idd_cache, idd_env$field, fids)
}
# }}}
# val_obj_rows {{{
val_obj_rows <- function(idf_env, env_in, oids) {
    if (isTRUE(env_in$check_whole) && !is.null(env_in$idf_cache)) {
        return(idf_object_rows(idf_env, oids, cache = env_in$idf_cache))
    }
    collapse::fmatch(oids, .subset2(env_in$object, "object_id"))
}
# }}}
# val_col {{{
val_col <- function(idd_env, idf_env, env_in, col, rows = NULL) {
    v <- env_in$value
    if (has_names(v, col)) {
        x <- .subset2(v, col)
        return(if (is.null(rows)) x else x[rows])
    }

    if (identical(col, "type_enum")) {
        te <- env_in$type_enum
        if (is.null(te)) {
            te <- .subset2(idd_env$field, "type_enum")[val_f_rows(idd_env, env_in)]
            env_in$type_enum <- te
        }
        return(if (is.null(rows)) te else te[rows])
    }

    if (identical(col, "class_id")) {
        oids <- .subset2(v, "object_id")
        if (!is.null(rows)) oids <- oids[rows]
        return(.subset2(env_in$object, "class_id")[val_obj_rows(idf_env, env_in, oids)])
    }

    if (identical(col, "object_name")) {
        oids <- .subset2(v, "object_id")
        if (!is.null(rows)) oids <- oids[rows]
        return(.subset2(env_in$object, "object_name")[val_obj_rows(idf_env, env_in, oids)])
    }

    if (identical(col, "class_name")) {
        cids <- val_col(idd_env, idf_env, env_in, "class_id", rows)
        idd_cache <- env_in$idd_cache %||% get_idd_cache(idd_env)
        return(.subset2(idd_env$class, "class_name")[idd_class_id_rows(idd_cache, idd_env$class, cids)])
    }

    .subset2(idd_env$field, col)[val_f_rows(idd_env, env_in, rows)]
}
# }}}
# val_lower {{{
val_lower <- function(env_in, rows) {
    v <- env_in$value
    if (has_names(v, "value_lower")) {
        return(.subset2(v, "value_lower")[rows])
    }
    vl <- env_in$value_lower
    if (is.null(vl)) {
        act <- val_active_rows(env_in)
        vl <- rep.int(NA_character_, nrow(v))
        n_act <- length(act)
        if (n_act) {
            vc_act <- .subset2(v, "value_chr")[act]
            if (n_act >= 512L) {
                g <- collapse::GRP(vc_act, sort = FALSE, return.groups = TRUE, return.order = FALSE)
                vl[act] <- stri_trans_tolower(grp_group_values(g))[g$group.id]
            } else {
                vl[act] <- stri_trans_tolower(vc_act)
            }
        }
        env_in$value_lower <- vl
    }
    vl[rows]
}
# }}}
# build_validity_dt {{{
build_validity_dt <- function(object_id, object_name, class_id, class_name,
                              field_id, field_index, field_name, units,
                              ip_units, type_enum, value_id, value_chr, value_num) {
    res <- list(
        object_id = object_id,
        object_name = object_name,
        class_id = class_id,
        class_name = class_name,
        field_id = field_id,
        field_index = field_index,
        field_name = field_name,
        units = units,
        ip_units = ip_units,
        type_enum = type_enum,
        value_id = value_id,
        value_chr = value_chr,
        value_num = value_num
    )
    setDT(res)
    res
}
# }}}
# extract_validity_dt {{{
extract_validity_dt <- function(idd_env, idf_env, env_in, rows) {
    if (!length(rows)) return(empty_validity()[["missing_value"]])

    v <- env_in$value
    oids <- .subset2(v, "object_id")[rows]
    fids <- .subset2(v, "field_id")[rows]

    obj <- env_in$object
    obj_rows <- val_obj_rows(idf_env, env_in, oids)
    obj_nm <- .subset2(obj, "object_name")[obj_rows]
    cids <- if (has_names(v, "class_id")) {
        .subset2(v, "class_id")[rows]
    } else {
        .subset2(obj, "class_id")[obj_rows]
    }

    idd_cache <- env_in$idd_cache %||% get_idd_cache(idd_env)
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field

    cnm <- if (has_names(v, "class_name")) {
        .subset2(v, "class_name")[rows]
    } else {
        .subset2(cls_dt, "class_name")[idd_class_id_rows(idd_cache, cls_dt, cids)]
    }

    f_rows <- val_f_rows(idd_env, env_in, rows)
    fidx <- if (has_names(v, "field_index")) .subset2(v, "field_index")[rows] else .subset2(fld_dt, "field_index")[f_rows]
    fnm <- if (has_names(v, "field_name")) .subset2(v, "field_name")[rows] else .subset2(fld_dt, "field_name")[f_rows]
    u <- if (has_names(v, "units")) .subset2(v, "units")[rows] else .subset2(fld_dt, "units")[f_rows]
    ipu <- if (has_names(v, "ip_units")) .subset2(v, "ip_units")[rows] else .subset2(fld_dt, "ip_units")[f_rows]
    te <- if (has_names(v, "type_enum")) .subset2(v, "type_enum")[rows] else .subset2(fld_dt, "type_enum")[f_rows]

    build_validity_dt(
        object_id = oids,
        object_name = obj_nm,
        class_id = cids,
        class_name = cnm,
        field_id = fids,
        field_index = fidx,
        field_name = fnm,
        units = u,
        ip_units = ipu,
        type_enum = te,
        value_id = .subset2(v, "value_id")[rows],
        value_chr = .subset2(v, "value_chr")[rows],
        value_num = .subset2(v, "value_num")[rows]
    )
}
# }}}
# add_validity_rows {{{
add_validity_rows <- function(idd_env, idf_env, env_in, rows, type) {
    env_in[["validity"]][[type]] <- extract_validity_dt(idd_env, idf_env, env_in, rows)
    env_in[["validity"]][[type]]
}
# }}}
# add_validity {{{
# Add a single check result into IdfValidity
# @param env_in An environment that contains IdfValidity in `validity` element
#               and input value data in `value` element.
# @param check A data.table that contains objects invalid value data that can
#        be used to extract full info from IDF value table.
# @param type A valid IdfValidity type name.
# @param on Passed to match value rows against `check`.
# @return The populated validity data.table for `type`.
add_validity <- function(idd_env, idf_env, env_in, check, type, on) {
    if (!nrow(check)) {
        env_in[["validity"]][[type]] <- empty_validity()[[type]]
        return(env_in[["validity"]][[type]])
    }

    v <- env_in$value
    if (identical(on, "value_id")) {
        rows <- collapse::fmatch(.subset2(check, "value_id"), .subset2(v, "value_id"))
        rows <- rows[collapse::whichNA(rows, invert = TRUE)]
    } else if (identical(on, "class_id")) {
        cids <- .subset2(check, "class_id")
        v_cid <- val_col(idd_env, idf_env, env_in, "class_id")
        rows <- unlist(lapply(cids, function(cid) collapse::whichv(v_cid, cid)), use.names = FALSE)
    } else if (length(on) == 1L) {
        rows <- .subset2(v, on) %iin% .subset2(check, on)
    } else {
        v_key <- lapply(on, function(col) .subset2(v, col))
        c_key <- lapply(on, function(col) .subset2(check, col))
        rows <- collapse::whichNA(collapse::fmatch(v_key, c_key, overid = 2L), invert = TRUE)
    }

    add_validity_rows(idd_env, idf_env, env_in, rows, type)
}
# }}}
# exclude_invalid {{{
# Exclude invalid value data from input
# @param env_in An environment that contains input value data in `value` element.
# @param invalid A data.table that contains objects invalid value data that can
#        be used to extract full info from IDF value table.
# @param on Column name(s) used to exclude invalid value data.
# @return NULL (invisibly updated value table).
exclude_invalid <- function(env_in, invalid, on) {
    if (!nrow(invalid)) return(invisible(env_in[["value"]]))

    v <- env_in[["value"]]
    if (length(on) == 1L) {
        drop <- .subset2(v, on) %iin% .subset2(invalid, on)
    } else {
        v_key <- lapply(on, function(col) .subset2(v, col))
        i_key <- lapply(on, function(col) .subset2(invalid, col))
        drop <- collapse::whichNA(collapse::fmatch(v_key, i_key, overid = 2L), invert = TRUE)
    }

    if (length(drop)) {
        if (isTRUE(env_in$use_active)) {
            act <- val_active_rows(env_in)
            drop_rel <- act %iin% drop
            if (length(drop_rel)) env_in$active <- act[-drop_rel]
        } else {
            keep <- seq_len(nrow(v))[-drop]
            env_in[["value"]] <- collapse::ss(v, keep, check = FALSE)
        }
    }
    invisible(env_in[["value"]])
}
# }}}

#' Customize validation components
#'
#' `custom_validate()` makes it easy to customize what validation components
#' should be included during IDF object modifications using `$dup()`, `$add()`,
#' `$set()` and other methods in [Idf] class.
#'
#' There are 10 different validation check components in total. Three predefined
#' validation level are included, i.e. `"none"`, `"draft"` and `"final"`. To get
#' what validation components those levels contain, see [level_checks()].
#'
#' @param required_object Check if required objects are missing in current
#' model. Default: `FALSE`.
#' @param unique_object Check if there are multiple objects in one unique-object
#' class. Default: `FALSE`.
#' @param unique_name Check if all objects in every class have unique names.
#' Default: `FALSE`.
#' @param extensible Check if all fields in an extensible group have values.
#' Default: `FALSE`.
#' @param required_field Check if all required fields have values. Default:
#' `FALSE`.
#' @param auto_field Check if all fields with value `"Autosize"` and
#' `"Autocalculate"` are valid or not. Default: `FALSE`.
#' @param type Check if all fields have values with valid types, i.e.
#' character, numeric and integer fields should be filled with corresponding
#' type of values, and character fields should not contain IDF delimiters `,` or
#' `;`. Default: `FALSE`.
#' @param choice Check if all choice fields have valid choice values. Default:
#' `FALSE`.
#' @param range Check if all numeric fields have values within defined ranges.
#' Default: `FALSE`.
#' @param reference Check if all fields whose values refer to other fields are
#' valid. Default: `FALSE`.
#'
#' @return A named list with 10 elements.
#' @export
#' @examples
#' custom_validate(unique_object = TRUE)
#'
#' # only check unique name during validation
#' eplusr_option(validate_level = custom_validate(unique_name = TRUE))
#' @importFrom checkmate assert_flag
# custom_validate {{{
custom_validate <- function(
    required_object = FALSE, unique_object = FALSE, unique_name = FALSE,
    extensible = FALSE, required_field = FALSE, auto_field = FALSE,
    type = FALSE, choice = FALSE, range = FALSE, reference = FALSE
)
{
    assert_flag(required_object)
    assert_flag(unique_object)
    assert_flag(unique_name)
    assert_flag(extensible)
    assert_flag(required_field)
    assert_flag(auto_field)
    assert_flag(type)
    assert_flag(choice)
    assert_flag(range)
    assert_flag(reference)

    list(
        required_object = required_object,
        unique_object = unique_object,
        unique_name = unique_name,
        extensible = extensible,
        required_field = required_field,
        auto_field = auto_field,
        type = type,
        choice = choice,
        range = range,
        reference = reference
    )
}
# }}}

#' Show components of validation strictness level
#'
#' `level_checks()` takes input of a built in validation level or a custom
#' validation level and returns a list with all validation components that level
#' contains.
#'
#' @param level Should be one of `"none"`, `"draft"`, `"final"` or an output of
#' [custom_validate()].
#' @return A named list with 10 elements, e.g. `required_object`,
#' `unique_object`, `unique_name`, `extensible`, `required_field`, `auto_field`,
#' `type`, `choice`, `range` and `reference`. For the meaning of each validation
#' component, see[custom_validate()].
#' @export
#' @examples
#' level_checks("draft")
#' level_checks("final")
#' level_checks(custom_validate(auto_field = TRUE))
#' level_checks(eplusr_option("validate_level"))
#' @export
#' @importFrom checkmate test_string assert_choice test_list
# level_checks {{{
level_checks <- function(level = eplusr_option("validate_level")) {
    if (is.character(level) && length(level) == 1L && !is.na(level)) {
        if (identical(level, "final")) {
            return(list(
                required_object = TRUE, unique_object = TRUE, unique_name = TRUE,
                extensible = TRUE, required_field = TRUE, auto_field = TRUE,
                type = TRUE, choice = TRUE, range = TRUE, reference = TRUE
            ))
        }
        if (identical(level, "draft")) {
            return(list(
                required_object = FALSE, unique_object = FALSE, unique_name = TRUE,
                extensible = FALSE, required_field = FALSE, auto_field = TRUE,
                type = TRUE, choice = TRUE, range = TRUE, reference = FALSE
            ))
        }
        if (identical(level, "none")) {
            return(list(
                required_object = FALSE, unique_object = FALSE, unique_name = FALSE,
                extensible = FALSE, required_field = FALSE, auto_field = FALSE,
                type = FALSE, choice = FALSE, range = FALSE, reference = FALSE
            ))
        }
        assert_choice(level, c("none", "draft", "final"))
    } else if (test_list(level)) {
        assert_names(names(level), permutation.of = names(custom_validate()))
        custom_validate(
            required_object = level$required_object,
            unique_object = level$unique_object,
            unique_name = level$unique_name,
            extensible = level$extensible,
            required_field = level$required_field,
            auto_field = level$auto_field,
            type = level$type,
            choice = level$choice,
            range = level$range,
            reference = level$reference
        )
    } else {
        abort("'level' must be a string or a list")
    }
}
# }}}
# copy_idf_validity {{{
copy_idf_validity <- function(validity) {
    out <- lapply(validity, copy)
    setattr(out, "class", class(validity))
    out
}
# }}}
# validate_level_key {{{
validate_level_key <- function(required_object, unique_object, unique_name,
                               extensible, required_field, auto_field,
                               type, choice, range, reference) {
    paste0(
        if (isTRUE(required_object)) "1" else "0",
        if (isTRUE(unique_object)) "1" else "0",
        if (isTRUE(unique_name)) "1" else "0",
        if (isTRUE(extensible)) "1" else "0",
        if (isTRUE(required_field)) "1" else "0",
        if (isTRUE(auto_field)) "1" else "0",
        if (isTRUE(type)) "1" else "0",
        if (isTRUE(choice)) "1" else "0",
        if (isTRUE(range)) "1" else "0",
        if (isTRUE(reference)) "1" else "0"
    )
}
# }}}
# get_idd_choice_lower {{{
get_idd_choice_lower <- function(idd_env, cache = NULL) {
    if (is.null(cache)) cache <- get_idd_cache(idd_env)
    cho_lwr <- cache$choice_lower
    if (!is.null(cho_lwr)) return(cho_lwr)

    fld <- idd_env$field
    cho <- .subset2(fld, "choice")
    n <- length(cho)
    cho_lwr <- vector("list", n)
    is_cho <- collapse::whichv(.subset2(fld, "type_enum"), IDDFIELD_TYPE$choice)
    if (length(is_cho)) {
        sub_cho <- cho[is_cho]
        lens <- lengths(sub_cho)
        non_empty <- collapse::whichv(lens > 0L, TRUE)
        if (length(non_empty)) {
            flat <- unlist(sub_cho[non_empty], use.names = FALSE)
            flat_lwr <- stri_trans_tolower(flat)
            grp <- rep.int(seq_along(non_empty), lens[non_empty])
            cho_lwr[is_cho[non_empty]] <- split(flat_lwr, grp)
        }
        zero_len <- collapse::whichv(lens, 0L)
        if (length(zero_len)) {
            for (k in is_cho[zero_len]) cho_lwr[[k]] <- character(0L)
        }
    }

    cache$choice_lower <- cho_lwr
    if (is.environment(idd_env)) idd_env$.idd_cache <- cache
    cho_lwr
}
# }}}
# idf_validate_cache_base_match {{{
idf_validate_cache_base_match <- function(cache, idd_env, idf_env) {
    if (!is.environment(cache)) return(FALSE)
    identical(cache$n_obj, nrow(idf_env$object)) &&
        identical(cache$n_val, nrow(idf_env$value)) &&
        identical(cache$idd_n_cls, nrow(idd_env$class)) &&
        identical(cache$idd_n_fld, nrow(idd_env$field)) &&
        identical(cache$idd_cls_addr, idf_table_address(idd_env$class)) &&
        identical(cache$idd_fld_addr, idf_table_address(idd_env$field))
}
# }}}
# idf_validate_prune_dirty_log {{{
idf_validate_prune_dirty_log <- function(st, cache) {
    if (!length(st$dirty_log_gen)) return(invisible(NULL))
    keys <- ls(cache$entries, all.names = TRUE)
    if (!length(keys)) return(invisible(NULL))
    min_gen <- min(vapply(keys, function(k) {
        e <- get(k, envir = cache$entries, inherits = FALSE)
        e$generation %||% 0L
    }, integer(1L)))
    keep <- collapse::whichv(st$dirty_log_gen > min_gen, TRUE)
    if (length(keep) < length(st$dirty_log_gen)) {
        st$dirty_log_gen <- st$dirty_log_gen[keep]
        st$dirty_log_oids <- st$dirty_log_oids[keep]
    }
    invisible(NULL)
}
# }}}
# validate_subset_whole {{{
validate_subset_whole <- function(idd_env, idf_env, target_oids, idd_cache, idf_cache,
                                  extensible = FALSE, required_field = FALSE, auto_field = FALSE,
                                  type = FALSE, choice = FALSE, range = FALSE, reference = FALSE) {
    need_lower <- isTRUE(auto_field) || isTRUE(type) || isTRUE(choice) || isTRUE(range) || isTRUE(reference)
    need_val_checks <- isTRUE(extensible) || isTRUE(required_field) || need_lower
    if (!need_val_checks || !length(target_oids)) return(empty_validity())

    obj_rows <- idf_object_rows(idf_env, target_oids, order = "table", cache = idf_cache)
    if (!length(obj_rows)) return(empty_validity())
    dt_object <- collapse::ss(idf_env$object, obj_rows, check = FALSE)
    dt_value <- idf_value_slice(idf_env, target_oids, nomatch = 0L, order = "table", cache = idf_cache)

    env_in <- new.env(parent = emptyenv(), size = 12L)
    env_in$check_whole <- FALSE
    env_in$use_idf_ref <- TRUE
    env_in$object <- dt_object
    env_in$value <- dt_value
    env_in$validity <- empty_validity()
    env_in$idd_cache <- idd_cache
    env_in$idf_cache <- idf_cache
    env_in$use_active <- TRUE
    env_in$active <- NULL
    env_in$dirty_idx <- NULL
    if (nrow(dt_value)) {
        env_in$f_rows <- idd_field_id_rows(idd_cache, idd_env$field, .subset2(dt_value, "field_id"))
    }

    if (isTRUE(extensible)) check_incomplete_extensible(idd_env, idf_env, env_in)
    if (isTRUE(required_field)) check_missing_value(idd_env, idf_env, env_in)
    if (need_lower) exclude_empty_field(idd_env, idf_env, env_in)
    if (isTRUE(auto_field)) {
        check_invalid_autosize(idd_env, idf_env, env_in)
        check_invalid_autocalculate(idd_env, idf_env, env_in)
    }
    if (isTRUE(type) || isTRUE(choice) || isTRUE(range) || isTRUE(reference)) {
        exclude_auto_field(idd_env, idf_env, env_in)
    }
    if (isTRUE(type)) {
        check_invalid_character(idd_env, idf_env, env_in)
        check_invalid_numeric(idd_env, idf_env, env_in)
        check_invalid_integer(idd_env, idf_env, env_in)
    }
    if (isTRUE(choice)) check_invalid_choice(idd_env, idf_env, env_in)
    if (isTRUE(range)) check_invalid_range(idd_env, idf_env, env_in)
    if (isTRUE(reference)) check_invalid_reference(idd_env, idf_env, env_in)

    env_in$validity
}
# }}}
# splice_idf_validity {{{
VAL_ROW_CHECKS <- c(
    "incomplete_extensible", "missing_value", "invalid_autosize",
    "invalid_autocalculate", "invalid_character", "invalid_numeric",
    "invalid_integer", "invalid_choice", "invalid_range", "invalid_reference"
)

splice_idf_validity <- function(old_val, sub_val, target_oids, idf_env, idf_cache) {
    out <- old_val
    for (chk in VAL_ROW_CHECKS) {
        old_dt <- old_val[[chk]]
        new_dt <- sub_val[[chk]]
        n_old <- nrow(old_dt)
        n_new <- nrow(new_dt)

        if (n_old) {
            drop <- .subset2(old_dt, "object_id") %iin% target_oids
            if (length(drop)) {
                if (length(drop) == n_old) {
                    old_dt <- NULL
                    n_old <- 0L
                } else {
                    old_dt <- collapse::ss(old_dt, seq_len(n_old)[-drop], check = FALSE)
                    n_old <- nrow(old_dt)
                }
            }
        }

        if (!n_old && !n_new) {
            out[[chk]] <- if (is.null(old_dt)) empty_validity()[[chk]] else old_dt
        } else if (!n_old) {
            out[[chk]] <- new_dt
        } else if (!n_new) {
            out[[chk]] <- old_dt
        } else {
            comb <- rbindlist(list(old_dt, new_dt))
            if (identical(chk, "incomplete_extensible")) {
                vids <- .subset2(comb, "value_id")
                if (anyNA(vids) || is.unsorted(vids)) {
                    comb <- collapse::ss(comb, collapse::radixorder(vids), check = FALSE)
                }
            } else {
                vpos <- idf_value_id_rows(idf_env, .subset2(comb, "value_id"), cache = idf_cache)
                if (is.unsorted(vpos)) {
                    comb <- collapse::ss(comb, collapse::radixorder(vpos), check = FALSE)
                }
            }
            out[[chk]] <- comb
        }
    }
    out
}
# }}}
# idf_validate_cache_get {{{
idf_validate_cache_get <- function(idd_env, idf_env, level_key,
                                   extensible = FALSE, required_field = FALSE, auto_field = FALSE,
                                   type = FALSE, choice = FALSE, range = FALSE, reference = FALSE) {
    st <- idf_state_get(idf_env)
    if (is.null(st)) return(NULL)
    cache <- get0(".idf_validate_cache", envir = idf_env, inherits = FALSE)
    if (!idf_validate_cache_base_match(cache, idd_env, idf_env)) return(NULL)

    entry <- get0(level_key, envir = cache$entries, inherits = FALSE)
    if (is.null(entry)) return(NULL)

    cur_obj <- idf_table_address(idf_env$object)
    cur_val <- idf_table_address(idf_env$value)
    cur_ref <- idf_table_address(idf_env$reference)
    cur_n_ref <- nrow(idf_env$reference)

    # Exact cache hit
    if (identical(entry$generation, st$generation) &&
        identical(entry$obj_addr, cur_obj) &&
        identical(entry$val_addr, cur_val) &&
        identical(entry$ref_addr, cur_ref) &&
        identical(entry$n_ref, cur_n_ref)) {
        return(copy_idf_validity(entry$validity))
    }

    # Conservative incremental validation when only non-structural, non-name edits occurred
    entry_gen <- entry$generation
    if (is.null(entry_gen) || entry_gen >= st$generation) return(NULL)
    last_full <- st$last_full_inval_gen %||% st$generation
    if (last_full > entry_gen) return(NULL)

    d_idx <- if (length(st$dirty_log_gen)) collapse::whichv(st$dirty_log_gen > entry_gen, TRUE) else integer(0L)
    dirty_oids <- if (length(d_idx)) {
        collapse::funique(unlist(st$dirty_log_oids[d_idx], use.names = FALSE))
    } else {
        integer(0L)
    }

    # Comment-only or reorder-only edits: validity is unchanged
    if (!length(dirty_oids)) {
        entry$generation <- st$generation
        entry$obj_addr <- cur_obj
        entry$val_addr <- cur_val
        entry$ref_addr <- cur_ref
        entry$n_ref <- cur_n_ref
        assign(level_key, entry, envir = cache$entries)
        cache$generation <- st$generation
        idf_validate_prune_dirty_log(st, cache)
        return(copy_idf_validity(entry$validity))
    }

    n_obj <- nrow(idf_env$object)
    if (length(dirty_oids) > max(256L, n_obj %/% 4L)) return(NULL)

    idf_cache <- get_idf_cache(idf_env)
    r_out <- idf_ref_slice(idf_env, dirty_oids, by = "object_id", nomatch = 0L, cache = idf_cache)
    r_in <- idf_ref_slice(idf_env, dirty_oids, by = "src_object_id", nomatch = 0L, cache = idf_cache)
    nbr_out <- if (nrow(r_out)) .subset2(r_out, "src_object_id") else integer(0L)
    nbr_in <- if (nrow(r_in)) .subset2(r_in, "object_id") else integer(0L)
    target_oids <- c(dirty_oids, nbr_out, nbr_in)
    if (anyNA(target_oids)) target_oids <- target_oids[!is.na(target_oids)]
    if (length(target_oids) > 1L) target_oids <- sort.int(collapse::funique(target_oids))

    orows <- idf_object_rows(idf_env, target_oids, cache = idf_cache)
    if (anyNA(orows)) target_oids <- target_oids[!is.na(orows)]
    if (!length(target_oids) || length(target_oids) > max(512L, n_obj %/% 3L)) return(NULL)

    # Fall back to full validation if an already-duplicated unique object or
    # already-conflicting named object is edited (their cached rows contain field values)
    old_val <- entry$validity
    if (nrow(old_val$duplicate_object) && length(.subset2(old_val$duplicate_object, "object_id") %iin% target_oids)) {
        return(NULL)
    }
    if (nrow(old_val$conflict_name) && length(.subset2(old_val$conflict_name, "object_id") %iin% target_oids)) {
        return(NULL)
    }

    idd_cache <- get_idd_cache(idd_env)
    sub_val <- validate_subset_whole(
        idd_env, idf_env, target_oids, idd_cache, idf_cache,
        extensible = extensible, required_field = required_field,
        auto_field = auto_field, type = type, choice = choice,
        range = range, reference = reference
    )

    updated_val <- splice_idf_validity(old_val, sub_val, target_oids, idf_env, idf_cache)
    entry$validity <- updated_val
    entry$generation <- st$generation
    entry$obj_addr <- cur_obj
    entry$val_addr <- cur_val
    entry$ref_addr <- cur_ref
    entry$n_ref <- cur_n_ref
    assign(level_key, entry, envir = cache$entries)
    cache$generation <- st$generation
    idf_validate_prune_dirty_log(st, cache)

    copy_idf_validity(updated_val)
}
# }}}
# idf_validate_cache_set {{{
idf_validate_cache_set <- function(idd_env, idf_env, level_key, validity) {
    st <- idf_state_get(idf_env)
    if (is.null(st)) return(invisible(NULL))
    cache <- get0(".idf_validate_cache", envir = idf_env, inherits = FALSE)
    if (!idf_validate_cache_base_match(cache, idd_env, idf_env)) {
        cache <- new.env(hash = FALSE, parent = emptyenv())
        cache$n_obj <- nrow(idf_env$object)
        cache$n_val <- nrow(idf_env$value)
        cache$idd_n_cls <- nrow(idd_env$class)
        cache$idd_n_fld <- nrow(idd_env$field)
        cache$idd_cls_addr <- idf_table_address(idd_env$class)
        cache$idd_fld_addr <- idf_table_address(idd_env$field)
        cache$entries <- new.env(hash = FALSE, parent = emptyenv())
        idf_env$.idf_validate_cache <- cache
    }
    entry <- list(
        validity = validity,
        generation = st$generation,
        obj_addr = idf_table_address(idf_env$object),
        val_addr = idf_table_address(idf_env$value),
        ref_addr = idf_table_address(idf_env$reference),
        n_ref = nrow(idf_env$reference)
    )
    assign(level_key, entry, envir = cache$entries)
    cache$generation <- st$generation
    idf_validate_prune_dirty_log(st, cache)
    invisible(NULL)
}
# }}}
# validate_on_level {{{
# Validate input IDF data on different level
# @param idd_env An environment that contains IDD data
# @param idf_env An environment that contains IDF data
# @param dt_object A data.table that contains object data to validate
# @param dt_value A data.table that contains value data to validate
# @param level Strictness level to validate. Should be one of `"none"`,
#        `"draft"` and `"final"`.
# @param dirty_idx Optional integer row indices into `dt_value` indicating
#        edited or added value rows during partial validation.
# @return An IdfValidity object.
validate_on_level <- function(idd_env, idf_env, dt_object = NULL, dt_value = NULL,
                              level, dirty_idx = NULL) {

    level <- level_checks(level)

    validate_objects(idd_env, idf_env, dt_object, dt_value,
        required_object = level$required_object,
        unique_object = level$unique_object,
        unique_name = level$unique_name,
        extensible = level$extensible,
        required_field = level$required_field,
        auto_field = level$auto_field,
        type = level$type,
        choice = level$choice,
        range = level$range,
        reference = level$reference,
        dirty_idx = dirty_idx
    )
}
# }}}
# validate_objects {{{
#' Validate input IDF data in terms of various aspects
#' @param idd_env An environment that contains IDD data
#' @param idf_env An environment that contains IDF data
#' @param dt_object A data.table that contains object data to validate. If
#'        `NULL`, the object data from `idf_env` will be used, which means to
#'        validate the whole IDF.
#' @param dt_value A data.table that contains value data to validate. If
#'        `NULL`, the value data from `idf_env` will be used, which means to
#'        validate the whole IDF.
#' @param required_object Whether to check if required objects are missing. This
#'        will only be applied when checking the whole IDF.
#' @param unique_object Whether to check if there are multiple instances of
#'        unique object.
#' @param unique_name Whether to check if there are objects having the same name
#'        in same class.
#' @param extensible Whether to check if there are incomplete extensible.
#' @param required_field Whether to check if there are missing value for
#'        required fields.
#' @param auto_field Whether to check if there are non-autosizable or
#'        non-autocalculatable fields that are assigned "autosize" or
#'        "autocalculate".
#' @param type Whether to check if there are input values whose type are not
#'        consistent with definitions in IDD.
#' @param choice Whether to check if there are invalid choice values.
#' @param range Whether to check if there are numeric values that are out of
#'        ranges specified in IDD.
#' @param reference Whether to check if there are values that have invalid
#'        references.
#' @param dirty_idx Optional integer row indices into `dt_value` that were
#'        edited or added during partial validation. When `NULL`, all rows in
#'        `dt_value` are validated.
#' @return An IdfValidity object.
#' @keywords internal
#' @export
validate_objects <- function
(
    idd_env, idf_env, dt_object = NULL, dt_value = NULL,
    required_object = FALSE, unique_object = FALSE, unique_name = FALSE,
    extensible = FALSE, required_field = FALSE, auto_field = FALSE,
    type = FALSE, choice = FALSE, range = FALSE, reference = FALSE,
    dirty_idx = NULL
)
{
    # if object and value dt are not provided, validate the whole IDF without
    # adding or removing any columns on idf_env$object / idf_env$value
    check_whole <- is.null(dt_object) && is.null(dt_value)
    use_cache <- check_whole && !is.null(idf_state_get(idf_env))
    level_key <- if (use_cache) {
        validate_level_key(
            required_object, unique_object, unique_name, extensible,
            required_field, auto_field, type, choice, range, reference
        )
    }

    if (use_cache) {
        cached <- idf_validate_cache_get(
            idd_env, idf_env, level_key,
            extensible = extensible, required_field = required_field,
            auto_field = auto_field, type = type, choice = choice,
            range = range, reference = reference
        )
        if (!is.null(cached)) return(cached)
    }

    if (!isTRUE(required_object) && !isTRUE(unique_object) && !isTRUE(unique_name) &&
        !isTRUE(extensible) && !isTRUE(required_field) && !isTRUE(auto_field) &&
        !isTRUE(type) && !isTRUE(choice) && !isTRUE(range) && !isTRUE(reference)) {
        validity <- empty_validity()
        if (use_cache) {
            idf_validate_cache_set(idd_env, idf_env, level_key, validity)
            return(copy_idf_validity(validity))
        }
        return(validity)
    }

    if (check_whole) {
        dt_object <- idf_env$object
        dt_value <- idf_env$value
    }

    need_lower <- isTRUE(auto_field) || isTRUE(type) || isTRUE(choice) || isTRUE(range) || isTRUE(reference)
    need_val_checks <- isTRUE(extensible) || isTRUE(required_field) || need_lower

    idd_cache <- get_idd_cache(idd_env)
    idf_cache <- get_idf_cache(idf_env)

    # put all input into an environment; idf_env tables remain strictly read-only
    env_in <- new.env(parent = emptyenv(), size = 12L)
    env_in$check_whole <- check_whole
    env_in$object <- dt_object
    env_in$value <- dt_value
    env_in$validity <- empty_validity()
    env_in$idd_cache <- idd_cache
    env_in$idf_cache <- idf_cache
    env_in$use_active <- TRUE
    env_in$active <- NULL
    env_in$dirty_idx <- NULL
    if (!check_whole && !is.null(dirty_idx)) {
        dirty_idx <- as.integer(dirty_idx)
        n_val <- nrow(dt_value)
        if (length(dirty_idx)) {
            rng <- collapse::frange(dirty_idx, na.rm = FALSE)
            if (anyNA(rng) || rng[[1L]] < 1L || rng[[2L]] > n_val) {
                dirty_idx <- dirty_idx[!is.na(dirty_idx) & dirty_idx >= 1L & dirty_idx <= n_val]
            }
            if (length(dirty_idx) > 1L && is.unsorted(dirty_idx, strictly = TRUE)) {
                dirty_idx <- sort.int(collapse::funique(dirty_idx))
            }
        }
        env_in$dirty_idx <- dirty_idx
        env_in$active <- dirty_idx
    }
    if (need_val_checks && nrow(dt_value)) {
        env_in$f_rows <- idd_field_id_rows(idd_cache, idd_env$field, .subset2(dt_value, "field_id"))
    }

    if (isTRUE(required_object) && check_whole) check_missing_object(idd_env, idf_env, env_in)
    if (isTRUE(unique_object)) check_duplicate_object(idd_env, idf_env, env_in)
    if (isTRUE(unique_name)) {
        run_conflict_name <- TRUE
        if (!is.null(env_in$dirty_idx)) {
            d_idx <- env_in$dirty_idx
            run_conflict_name <- length(d_idx) > 0L &&
                collapse::anyv(val_col(idd_env, idf_env, env_in, "is_name", d_idx), TRUE)
            if (!run_conflict_name && nrow(dt_object) > 0L) {
                in_oids <- .subset2(dt_object, "object_id")
                obj_rows <- idf_object_rows(idf_env, in_oids, cache = idf_cache)
                if (anyNA(obj_rows)) {
                    run_conflict_name <- any(!is.na(.subset2(dt_object, "object_name_lower")[collapse::whichNA(obj_rows)]))
                }
                if (!run_conflict_name) {
                    ok <- if (anyNA(obj_rows)) collapse::whichNA(obj_rows, invert = TRUE) else seq_along(obj_rows)
                    if (length(ok)) {
                        run_conflict_name <- !identical(
                            .subset2(idf_env$object, "object_name_lower")[obj_rows[ok]],
                            .subset2(dt_object, "object_name_lower")[ok]
                        )
                    }
                }
            }
        }
        if (run_conflict_name) check_conflict_name(idd_env, idf_env, env_in)
    }
    if (isTRUE(extensible)) check_incomplete_extensible(idd_env, idf_env, env_in)
    if (isTRUE(required_field)) check_missing_value(idd_env, idf_env, env_in)

    # exclude unrequired empty fields
    if (need_lower) {
        exclude_empty_field(idd_env, idf_env, env_in)
    }

    if (isTRUE(auto_field)) {
        check_invalid_autosize(idd_env, idf_env, env_in)
        check_invalid_autocalculate(idd_env, idf_env, env_in)
    }

    # exclude autosize and autocalculate fields when checking types, ranges and
    # references
    if (isTRUE(type) || isTRUE(choice) || isTRUE(range) || isTRUE(reference)) {
        exclude_auto_field(idd_env, idf_env, env_in)
    }

    if (isTRUE(type)) {
        check_invalid_character(idd_env, idf_env, env_in)
        check_invalid_numeric(idd_env, idf_env, env_in)
        check_invalid_integer(idd_env, idf_env, env_in)
    }

    if (isTRUE(choice)) check_invalid_choice(idd_env, idf_env, env_in)
    if (isTRUE(range)) check_invalid_range(idd_env, idf_env, env_in)
    if (isTRUE(reference)) check_invalid_reference(idd_env, idf_env, env_in)

    validity <- env_in$validity
    if (!is.null(env_in$ref_delta)) {
        setattr(validity, "ref_delta", env_in$ref_delta)
    }
    if (use_cache) {
        idf_validate_cache_set(idd_env, idf_env, level_key, validity)
        return(copy_idf_validity(validity))
    }
    validity
}
# }}}

# check_missing_object: check missing required objects {{{
check_missing_object <- function(idd_env, idf_env, env_in) {
    cls_dt <- idd_env$class
    req_rows <- collapse::whichv(.subset2(cls_dt, "required_object"), TRUE)
    if (!length(req_rows)) {
        env_in$validity$missing_object <- character(0L)
        return(env_in)
    }
    req_cids <- .subset2(cls_dt, "class_id")[req_rows]
    present <- collapse::funique(env_in$object$class_id)
    miss_rel <- collapse::whichNA(collapse::fmatch(req_cids, present))
    env_in$validity$missing_object <- .subset2(cls_dt, "class_name")[req_rows[miss_rel]]
    env_in
}
# }}}
# check_duplicate_object: check duplicated unique objects {{{
check_duplicate_object <- function(idd_env, idf_env, env_in) {
    cids <- .subset2(env_in$object, "class_id")
    if (length(cids) <= 1L) return(env_in)
    cache <- env_in$idd_cache %||% get_idd_cache(idd_env)
    is_uni <- .subset2(idd_env$class, "unique_object")[idd_class_id_rows(cache, idd_env$class, cids)]
    w_uni <- collapse::whichv(is_uni, TRUE)
    if (length(w_uni) <= 1L || !collapse::any_duplicated(cids[w_uni])) return(env_in)

    uni_cids <- cids[w_uni]
    g <- collapse::GRP(uni_cids, sort = TRUE, return.groups = TRUE, return.order = FALSE)
    dup_g <- collapse::whichv(g$group.sizes > 1L, TRUE)
    dup_cids <- grp_group_values(g)[dup_g]

    v <- env_in$value
    if (has_names(v, "class_id")) {
        v_cid <- .subset2(v, "class_id")
        rows <- unlist(lapply(dup_cids, function(cid) collapse::whichv(v_cid, cid)), use.names = FALSE)
    } else if (isTRUE(env_in$check_whole)) {
        obj_ids <- .subset2(env_in$object, "object_id")
        rows <- unlist(
            lapply(dup_cids, function(cid) {
                oids <- obj_ids[w_uni[collapse::whichv(uni_cids, cid)]]
                idf_value_rows(idf_env, oids, order = "table", cache = env_in$idf_cache)
            }),
            use.names = FALSE
        )
    } else {
        v_cid <- val_col(idd_env, idf_env, env_in, "class_id")
        rows <- unlist(lapply(dup_cids, function(cid) collapse::whichv(v_cid, cid)), use.names = FALSE)
    }

    add_validity_rows(idd_env, idf_env, env_in, rows, "duplicate_object")
    env_in
}
# }}}
# check_conflict_name: objects in the same class have exact the same name {{{
check_conflict_name <- function(idd_env, idf_env, env_in) {
    # Fast O(n) conflict check via collapse hash before allocating data.tables
    in_obj <- env_in$object
    if (isTRUE(env_in$check_whole)) {
        w_nm <- collapse::whichNA(.subset2(in_obj, "object_name_lower"), invert = TRUE)
        if (length(w_nm) <= 1L) return(env_in)
        all_cid <- .subset2(in_obj, "class_id")[w_nm]
        all_nm <- .subset2(in_obj, "object_name_lower")[w_nm]
        if (!collapse::any_duplicated(list(all_cid, all_nm))) return(env_in)
        all_oid <- .subset2(in_obj, "object_id")[w_nm]
    } else {
        in_cids <- collapse::funique(.subset2(in_obj, "class_id"))
        idf_obj <- idf_env$object
        ex_idx <- if (!nrow(idf_obj)) {
            integer(0L)
        } else if (length(in_cids) == 1L) {
            collapse::whichv(.subset2(idf_obj, "class_id"), in_cids)
        } else {
            .subset2(idf_obj, "class_id") %iin% in_cids
        }
        if (length(ex_idx)) {
            ex_drop <- .subset2(idf_obj, "object_id")[ex_idx] %iin% .subset2(in_obj, "object_id")
            if (length(ex_drop)) ex_idx <- ex_idx[-ex_drop]
        }

        ex_keep <- if (length(ex_idx)) {
            ex_idx[collapse::whichNA(.subset2(idf_obj, "object_name_lower")[ex_idx], invert = TRUE)]
        } else {
            integer(0L)
        }
        in_keep <- collapse::whichNA(.subset2(in_obj, "object_name_lower"), invert = TRUE)

        all_cid <- c(.subset2(idf_obj, "class_id")[ex_keep], .subset2(in_obj, "class_id")[in_keep])
        all_nm <- c(.subset2(idf_obj, "object_name_lower")[ex_keep], .subset2(in_obj, "object_name_lower")[in_keep])
        if (length(all_cid) <= 1L || !collapse::any_duplicated(list(all_cid, all_nm))) {
            return(env_in)
        }
        all_oid <- c(.subset2(idf_obj, "object_id")[ex_keep], .subset2(in_obj, "object_id")[in_keep])
    }

    g <- collapse::GRP(list(all_cid, all_nm), sort = FALSE, return.groups = FALSE, return.order = FALSE)
    dup_g <- collapse::whichv(g$group.sizes > 1L, TRUE)
    if (!length(dup_g)) return(env_in)

    conf_id <- unlist(collapse::gsplit(all_oid, g)[dup_g], use.names = FALSE)

    if (isTRUE(env_in$check_whole)) {
        rows <- if (!is.null(env_in$idf_cache)) {
            idf_value_rows(idf_env, conf_id, cache = env_in$idf_cache)
        } else {
            idf_value_rows(env_in, conf_id)
        }
        if (length(rows)) {
            fidx <- val_col(idd_env, idf_env, env_in, "field_index", rows)
            rows <- rows[collapse::whichv(fidx <= 3L, TRUE)]
        }
        add_validity_rows(idd_env, idf_env, env_in, rows, "conflict_name")
    } else {
        idd_cache <- env_in$idd_cache %||% get_idd_cache(idd_env)
        idf_cache <- env_in$idf_cache %||% get_idf_cache(idf_env)
        cls_dt <- idd_env$class
        fld_dt <- idd_env$field

        # conflicted objects in original IDF (read-only via idf_value_rows)
        old_rows <- idf_value_rows(idf_env, conf_id, cache = idf_cache)
        if (length(old_rows)) {
            old_val <- idf_env$value
            old_fids <- .subset2(old_val, "field_id")[old_rows]
            old_frows <- idd_field_id_rows(idd_cache, fld_dt, old_fids)
            keep_old <- collapse::whichv(.subset2(fld_dt, "field_index")[old_frows] <= 3L, TRUE)
            if (length(keep_old)) {
                old_rows <- old_rows[keep_old]
                old_fids <- old_fids[keep_old]
                old_frows <- old_frows[keep_old]
                old_oids <- .subset2(old_val, "object_id")[old_rows]
                old_orows <- idf_object_rows(idf_env, old_oids, cache = idf_cache)
                old_cids <- .subset2(idf_env$object, "class_id")[old_orows]
                old_dt <- build_validity_dt(
                    object_id = old_oids,
                    object_name = .subset2(idf_env$object, "object_name")[old_orows],
                    class_id = old_cids,
                    class_name = .subset2(cls_dt, "class_name")[idd_class_id_rows(idd_cache, cls_dt, old_cids)],
                    field_id = old_fids,
                    field_index = .subset2(fld_dt, "field_index")[old_frows],
                    field_name = .subset2(fld_dt, "field_name")[old_frows],
                    units = .subset2(fld_dt, "units")[old_frows],
                    ip_units = .subset2(fld_dt, "ip_units")[old_frows],
                    type_enum = .subset2(fld_dt, "type_enum")[old_frows],
                    value_id = .subset2(old_val, "value_id")[old_rows],
                    value_chr = .subset2(old_val, "value_chr")[old_rows],
                    value_num = .subset2(old_val, "value_num")[old_rows]
                )
            } else {
                old_dt <- empty_validity()[["conflict_name"]]
            }
        } else {
            old_dt <- empty_validity()[["conflict_name"]]
        }

        # conflicted objects in new/modified input
        new_rows <- idf_value_rows(env_in, conf_id)
        if (length(new_rows)) {
            new_fidx <- val_col(idd_env, idf_env, env_in, "field_index", new_rows)
            new_rows <- new_rows[collapse::whichv(new_fidx <= 3L, TRUE)]
        }
        new_dt <- extract_validity_dt(idd_env, idf_env, env_in, new_rows)

        env_in$validity$conflict_name <- rbindlist(list(new_dt, old_dt))
    }

    env_in
}
# }}}
# check_incomplete_extensible: incomplete extensible group {{{
check_incomplete_extensible <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    dirty_idx <- env_in$dirty_idx

    if (!is.null(dirty_idx)) {
        if (!length(dirty_idx)) return(env_in)
        d_ext_grp <- val_col(idd_env, idf_env, env_in, "extensible_group", dirty_idx)
        w_d_ext <- collapse::whichv(d_ext_grp > 0L, TRUE)
        if (!length(w_d_ext)) return(env_in)

        all_oids <- .subset2(v, "object_id")
        d_oids <- collapse::funique(all_oids[dirty_idx[w_d_ext]])
        active <- if (length(d_oids) == 1L) {
            collapse::whichv(all_oids, d_oids)
        } else {
            all_oids %iin% d_oids
        }
    } else {
        active <- val_active_rows(env_in)
    }
    if (!length(active)) return(env_in)

    ext_grp <- val_col(idd_env, idf_env, env_in, "extensible_group", active)
    w_rel <- collapse::whichv(ext_grp > 0L, TRUE)
    # Fast early exit: if no extensible fields or no NAs among extensible fields,
    # no extensible group can be incomplete
    if (!length(w_rel)) return(env_in)

    w_ext <- active[w_rel]
    vc_ext <- .subset2(v, "value_chr")[w_ext]
    na_rel <- collapse::whichNA(vc_ext)
    if (!length(na_rel)) return(env_in)

    # Only inspect objects that actually contain at least one NA in an extensible field
    oids_ext <- .subset2(v, "object_id")[w_ext]
    na_oids <- collapse::funique(oids_ext[na_rel])
    sub_rel <- if (length(na_oids) == 1L) {
        collapse::whichv(oids_ext, na_oids)
    } else {
        oids_ext %iin% na_oids
    }

    sub_vc <- vc_ext[sub_rel]
    non_na_sub <- collapse::whichNA(sub_vc, invert = TRUE)
    # If all extensible fields of every NA-containing object are NA,
    # no extensible group is active (required first-group fields are handled by check_missing_value)
    if (!length(non_na_sub)) return(env_in)

    sub_oids <- oids_ext[sub_rel]
    sub_egrp <- ext_grp[w_rel[sub_rel]]

    # For each object with at least one non-NA extensible field, find its highest
    # active extensible group. Any NA in an extensible group <= max_grp belongs to
    # an active/earlier group (trailing all-NA groups > max_grp are allowed).
    g <- collapse::GRP(sub_oids[non_na_sub], sort = FALSE, return.groups = TRUE, return.order = FALSE)
    max_grp <- collapse::fmax(sub_egrp[non_na_sub], g = g, use.g.names = FALSE, na.rm = FALSE)

    na_row_oids <- oids_ext[na_rel]
    na_row_egrp <- ext_grp[w_rel[na_rel]]
    m <- collapse::fmatch(na_row_oids, grp_group_values(g))
    cand_sub <- collapse::whichv(!is.na(m) & na_row_egrp <= max_grp[m], TRUE)
    if (!length(cand_sub)) return(env_in)

    w_cand <- w_ext[na_rel[cand_sub]]

    # Required flags are cleared from expanded fields after the class-level
    # last required field. Map every candidate slot back to the first extensible
    # group so active groups retain the template's actual required-field pattern.
    cache <- env_in$idd_cache %||% get_idd_cache(idd_env)
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field
    cand_cids <- val_col(idd_env, idf_env, env_in, "class_id", w_cand)
    cand_fidx <- val_col(idd_env, idf_env, env_in, "field_index", w_cand)

    if (cache$can_index_field) {
        fe <- .subset2(cls_dt, "first_extensible")[cand_cids]
        ne <- .subset2(cls_dt, "num_extensible")[cand_cids]
        tmpl_fidx <- fe + (cand_fidx - fe) %% ne
        tmpl_rows <- idd_field_rows(cache, cand_cids, tmpl_fidx)
        tmpl_req <- .subset2(fld_dt, "required_field")[tmpl_rows]
    } else {
        cls_rows <- idd_class_id_rows(cache, cls_dt, cand_cids)
        fe <- .subset2(cls_dt, "first_extensible")[cls_rows]
        ne <- .subset2(cls_dt, "num_extensible")[cls_rows]
        tmpl_fidx <- fe + (cand_fidx - fe) %% ne
        w_t1 <- collapse::whichv(.subset2(fld_dt, "extensible_group"), 1L)
        t_cid <- .subset2(fld_dt, "class_id")[w_t1]
        t_fidx <- .subset2(fld_dt, "field_index")[w_t1]
        t_m <- collapse::fmatch(list(cand_cids, tmpl_fidx), list(t_cid, t_fidx), overid = 2L)
        tmpl_req <- .subset2(fld_dt, "required_field")[w_t1[t_m]]
    }

    bad_sub <- collapse::whichv(tmpl_req, TRUE)
    if (!length(bad_sub)) return(env_in)

    bad_rows <- w_cand[bad_sub]
    if (length(bad_rows) > 1L) {
        bad_vids <- .subset2(v, "value_id")[bad_rows]
        if (anyNA(bad_vids) || is.unsorted(bad_vids)) {
            bad_rows <- bad_rows[collapse::radixorder(bad_vids)]
        }
    }

    add_validity_rows(idd_env, idf_env, env_in, bad_rows, "incomplete_extensible")
    env_in
}
# }}}
# check_missing_value: missing required fields {{{
check_missing_value <- function(idd_env, idf_env, env_in) {
    active <- val_active_rows(env_in)
    if (!length(active)) return(env_in)

    vc <- .subset2(env_in$value, "value_chr")[active]
    na_rel <- collapse::whichNA(vc)
    if (!length(na_rel)) return(env_in)

    na_rows <- active[na_rel]
    req <- val_col(idd_env, idf_env, env_in, "required_field", na_rows)
    bad_sub <- collapse::whichv(req, TRUE)
    if (!length(bad_sub)) return(env_in)

    add_validity_rows(idd_env, idf_env, env_in, na_rows[bad_sub], "missing_value")
    exclude_active_rows(env_in, na_rel[bad_sub])
    env_in
}
# }}}
# check_invalid_autosize: invalid autosize fields {{{
check_invalid_autosize <- function(idd_env, idf_env, env_in) {
    active <- val_active_rows(env_in)
    if (!length(active)) return(env_in)

    vl <- val_lower(env_in, active)
    w_rel <- collapse::whichv(vl, "autosize")
    if (!length(w_rel)) return(env_in)

    w <- active[w_rel]
    bad_sub <- collapse::whichv(val_col(idd_env, idf_env, env_in, "autosizable", w), FALSE)
    if (!length(bad_sub)) return(env_in)

    add_validity_rows(idd_env, idf_env, env_in, w[bad_sub], "invalid_autosize")
    exclude_active_rows(env_in, w_rel[bad_sub])
    env_in
}
# }}}
# check_invalid_autocalculate: invalid autocalculate fields {{{
check_invalid_autocalculate <- function(idd_env, idf_env, env_in) {
    active <- val_active_rows(env_in)
    if (!length(active)) return(env_in)

    vl <- val_lower(env_in, active)
    w_rel <- collapse::whichv(vl, "autocalculate")
    if (!length(w_rel)) return(env_in)

    w <- active[w_rel]
    bad_sub <- collapse::whichv(val_col(idd_env, idf_env, env_in, "autocalculatable", w), FALSE)
    if (!length(bad_sub)) return(env_in)

    add_validity_rows(idd_env, idf_env, env_in, w[bad_sub], "invalid_autocalculate")
    exclude_active_rows(env_in, w_rel[bad_sub])
    env_in
}
# }}}
# check_invalid_character: invalid character fields {{{
check_invalid_character <- function(idd_env, idf_env, env_in) {
    active <- val_active_rows(env_in)
    if (!length(active)) return(env_in)

    te <- val_col(idd_env, idf_env, env_in, "type_enum", active)
    i_chr_rel <- collapse::whichv(te > IDDFIELD_TYPE$real, TRUE)
    if (!length(i_chr_rel)) return(env_in)

    v <- env_in$value
    i_chr <- active[i_chr_rel]
    bad_num <- !is.na(.subset2(v, "value_num")[i_chr])
    check_idf_delimiter <- !collapse::anyv(.subset2(idd_env$class, "class_name"), "WEATHER DATA")
    if (check_idf_delimiter) {
        vc <- .subset2(v, "value_chr")[i_chr]
        bad_delim <- !is.na(vc) & (stri_detect_fixed(vc, ",") | stri_detect_fixed(vc, ";"))
        bad_sub <- collapse::whichv(bad_num | bad_delim, TRUE)
    } else {
        bad_sub <- collapse::whichv(bad_num, TRUE)
    }
    if (!length(bad_sub)) return(env_in)

    add_validity_rows(idd_env, idf_env, env_in, i_chr[bad_sub], "invalid_character")
    exclude_active_rows(env_in, i_chr_rel[bad_sub])
    env_in
}
# }}}
# check_invalid_numeric: invalid numeric fields {{{
check_invalid_numeric <- function(idd_env, idf_env, env_in) {
    active <- val_active_rows(env_in)
    if (!length(active)) return(env_in)

    te <- val_col(idd_env, idf_env, env_in, "type_enum", active)
    vnum <- .subset2(env_in$value, "value_num")[active]
    bad_rel <- collapse::whichv(te <= IDDFIELD_TYPE$real & is.na(vnum), TRUE)
    if (!length(bad_rel)) return(env_in)

    add_validity_rows(idd_env, idf_env, env_in, active[bad_rel], "invalid_numeric")
    exclude_active_rows(env_in, bad_rel)
    env_in
}
# }}}
# check_invalid_integer: invalid integer fields {{{
check_invalid_integer <- function(idd_env, idf_env, env_in) {
    active <- val_active_rows(env_in)
    if (!length(active)) return(env_in)

    te <- val_col(idd_env, idf_env, env_in, "type_enum", active)
    i_int_rel <- collapse::whichv(te, IDDFIELD_TYPE$integer)
    if (!length(i_int_rel)) return(env_in)

    num <- .subset2(env_in$value, "value_num")[active[i_int_rel]]
    bad_sub <- collapse::whichv(is.na(num) | num != trunc(num), TRUE)
    if (!length(bad_sub)) return(env_in)

    add_validity_rows(idd_env, idf_env, env_in, active[i_int_rel[bad_sub]], "invalid_integer")
    exclude_active_rows(env_in, i_int_rel[bad_sub])
    env_in
}
# }}}
# check_invalid_choice: invalid choice fields {{{
check_invalid_choice <- function(idd_env, idf_env, env_in) {
    active <- val_active_rows(env_in)
    if (!length(active)) return(env_in)

    te <- val_col(idd_env, idf_env, env_in, "type_enum", active)
    i_cho_rel <- collapse::whichv(te, IDDFIELD_TYPE$choice)
    if (!length(i_cho_rel)) return(env_in)

    v <- env_in$value
    i_cho <- active[i_cho_rel]
    vl <- val_lower(env_in, i_cho)

    # have to handle class "Schedule:Week:Compact" separately
    swc_pos <- collapse::fmatch("Schedule:Week:Compact", .subset2(idd_env$class, "class_name"))
    if (!is.na(swc_pos)) {
        swc_cid <- .subset2(idd_env$class, "class_id")[[swc_pos]]
        if (collapse::anyv(.subset2(env_in$object, "class_id"), swc_cid)) {
            cids_cho <- val_col(idd_env, idf_env, env_in, "class_id", i_cho)
            w_swc <- collapse::whichv(cids_cho, swc_cid)
            if (length(w_swc)) vl[w_swc] <- gsub("^for\\s*[:]{0,1}\\s*", "", vl[w_swc])
        }
    }

    # Use pre-cached lowercase IDD choices so choices are never re-lowercased
    fids <- .subset2(v, "field_id")[i_cho]
    has_cho_col <- has_names(v, "choice")
    if (has_cho_col) {
        fld_cho <- .subset2(v, "choice")
        f_rows_cho <- i_cho
        cho_is_lwr <- FALSE
    } else {
        fld_cho <- get_idd_choice_lower(idd_env, env_in$idd_cache)
        f_rows_cho <- val_f_rows(idd_env, env_in, i_cho)
        cho_is_lwr <- TRUE
    }

    g <- collapse::GRP(fids, sort = FALSE, return.groups = FALSE, return.order = FALSE)
    bad_sub <- integer(0L)
    if (g$N.groups == 1L) {
        cho_lwr <- fld_cho[[f_rows_cho[[1L]]]]
        if (!cho_is_lwr) cho_lwr <- stri_trans_tolower(cho_lwr)
        ok <- vl %chin% cho_lwr
        if (!all(ok)) bad_sub <- collapse::whichv(ok, FALSE)
    } else {
        grp_rows <- collapse::gsplit(seq_along(i_cho), g)
        bad_parts <- vector("list", g$N.groups)
        for (gi in seq_len(g$N.groups)) {
            rows <- grp_rows[[gi]]
            cho_lwr <- fld_cho[[f_rows_cho[[rows[[1L]]]]]]
            if (!cho_is_lwr) cho_lwr <- stri_trans_tolower(cho_lwr)
            ok <- vl[rows] %chin% cho_lwr
            if (!all(ok)) bad_parts[[gi]] <- rows[collapse::whichv(ok, FALSE)]
        }
        bad_sub <- sort.int(unlist(bad_parts, use.names = FALSE))
    }

    if (!length(bad_sub)) return(env_in)

    add_validity_rows(idd_env, idf_env, env_in, i_cho[bad_sub], "invalid_choice")
    exclude_active_rows(env_in, i_cho_rel[bad_sub])
    env_in
}
# }}}
# check_invalid_range: invalid range fields {{{
check_invalid_range <- function(idd_env, idf_env, env_in) {
    active <- val_active_rows(env_in)
    if (!length(active)) return(env_in)

    te <- val_col(idd_env, idf_env, env_in, "type_enum", active)
    i_num_rel <- collapse::whichv(te <= IDDFIELD_TYPE$real, TRUE)
    if (!length(i_num_rel)) return(env_in)

    i_num <- active[i_num_rel]
    has_r <- val_col(idd_env, idf_env, env_in, "has_range", i_num)
    r_sub <- collapse::whichv(has_r, TRUE)
    if (!length(r_sub)) return(env_in)

    i_rng_rel <- i_num_rel[r_sub]
    i_rng <- i_num[r_sub]

    num <- .subset2(env_in$value, "value_num")[i_rng]
    lo <- val_col(idd_env, idf_env, env_in, "minimum", i_rng)
    hi <- val_col(idd_env, idf_env, env_in, "maximum", i_rng)
    lo_inc <- val_col(idd_env, idf_env, env_in, "lower_incbounds", i_rng)
    hi_inc <- val_col(idd_env, idf_env, env_in, "upper_incbounds", i_rng)

    bad_lo <- !is.na(lo) & ((lo_inc & num < lo) | (!lo_inc & num <= lo))
    bad_hi <- !is.na(hi) & ((hi_inc & num > hi) | (!hi_inc & num >= hi))
    bad_sub <- collapse::whichv(bad_lo | bad_hi, TRUE)
    if (!length(bad_sub)) return(env_in)

    add_validity_rows(idd_env, idf_env, env_in, i_rng[bad_sub], "invalid_range")
    exclude_active_rows(env_in, i_rng_rel[bad_sub])
    env_in
}
# }}}
# find_invalid_ref_sub_idx {{{
find_invalid_ref_sub_idx <- function(val_vid, ref_tbl) {
    if (!nrow(ref_tbl)) return(seq_along(val_vid))
    ref_vid <- .subset2(ref_tbl, "value_id")
    ref_src <- .subset2(ref_tbl, "src_value_id")
    m <- collapse::fmatch(val_vid, ref_vid)
    if (!anyNA(ref_src)) return(collapse::whichNA(m))
    na_ref_vids <- ref_vid[collapse::whichNA(ref_src)]
    collapse::whichv(is.na(m) | (val_vid %in% na_ref_vids), TRUE)
}
# }}}
# check_invalid_reference: invalid reference fields {{{
check_invalid_reference <- function(idd_env, idf_env, env_in) {
    active <- val_active_rows(env_in)
    if (!length(active)) return(env_in)

    te <- val_col(idd_env, idf_env, env_in, "type_enum", active)
    i_ref_rel <- collapse::whichv(te, IDDFIELD_TYPE$object_list)
    if (!length(i_ref_rel)) return(env_in)

    v <- env_in$value
    i_ref <- active[i_ref_rel]
    val_vid <- .subset2(v, "value_id")[i_ref]

    if (isTRUE(env_in$check_whole) || isTRUE(env_in$use_idf_ref)) {
        bad_sub <- find_invalid_ref_sub_idx(val_vid, idf_env$reference)
        if (!length(bad_sub)) return(env_in)

        add_validity_rows(idd_env, idf_env, env_in, i_ref[bad_sub], "invalid_reference")
        exclude_active_rows(env_in, i_ref_rel[bad_sub])
        return(env_in)
    }

    val <- list(
        object_id = .subset2(v, "object_id")[i_ref],
        value_id = val_vid,
        value_chr = .subset2(v, "value_chr")[i_ref],
        field_id = .subset2(v, "field_id")[i_ref],
        type_enum = rep.int(IDDFIELD_TYPE$object_list, length(i_ref))
    )
    setDT(val)

    dt_val_cur <- if (isTRUE(env_in$use_active) && length(active) < nrow(v)) {
        collapse::ss(v, active, check = FALSE)
    } else {
        v
    }
    if (!has_names(dt_val_cur, "class_id")) {
        dt_val_cur <- copy(dt_val_cur)
        set(dt_val_cur, NULL, "class_id", val_col(idd_env, idf_env, env_in, "class_id", active))
    }

    ref_map <- get_idf_value_reference_map(idd_env, idf_env, dt_val_cur, value = val,
        replace_vid = TRUE, all = TRUE)

    bad_sub <- find_invalid_ref_sub_idx(val_vid, ref_map)

    if (!length(bad_sub)) {
        # expose pure reference delta without mutating idf_env$reference
        env_in$ref_delta <- ref_map
        return(env_in)
    }

    add_validity_rows(idd_env, idf_env, env_in, i_ref[bad_sub], "invalid_reference")
    exclude_active_rows(env_in, i_ref_rel[bad_sub])
    env_in
}
# }}}

# exclude_empty_field: exclude non-required empty fields {{{
exclude_empty_field <- function(idd_env, idf_env, env_in) {
    active <- val_active_rows(env_in)
    if (!length(active)) return(env_in)
    vc <- .subset2(env_in$value, "value_chr")[active]
    if (anyNA(vc)) {
        keep_rel <- collapse::whichNA(vc, invert = TRUE)
        if (isTRUE(env_in$use_active)) {
            env_in$active <- active[keep_rel]
        } else {
            env_in$value <- collapse::ss(env_in$value, keep_rel, check = FALSE)
        }
    }
    env_in
}
# }}}
# exclude_auto_field: exclude valid autosize and autocalculate fields {{{
exclude_auto_field <- function(idd_env, idf_env, env_in) {
    active <- val_active_rows(env_in)
    if (!length(active)) return(env_in)

    vl <- val_lower(env_in, active)
    w_as <- collapse::whichv(vl, "autosize")
    w_ac <- collapse::whichv(vl, "autocalculate")
    if (!length(w_as) && !length(w_ac)) return(env_in)

    drop_rel <- integer(0L)
    if (length(w_as)) {
        ok_as <- collapse::whichv(val_col(idd_env, idf_env, env_in, "autosizable", active[w_as]), TRUE)
        if (length(ok_as)) drop_rel <- w_as[ok_as]
    }
    if (length(w_ac)) {
        ok_ac <- collapse::whichv(val_col(idd_env, idf_env, env_in, "autocalculatable", active[w_ac]), TRUE)
        if (length(ok_ac)) drop_rel <- c(drop_rel, w_ac[ok_ac])
    }
    if (length(drop_rel)) exclude_active_rows(env_in, drop_rel)
    env_in
}
# }}}

# count_check_type_error {{{
# Count total error in a single validity type
count_check_type_error <- function(validity, type) {
    if (identical(type, "missing_object"))
        return(length(validity[[type]]))

    if (identical(type, "duplicate_object") || identical(type, "conflict_name"))
        return(length(unique(validity[[type]]$object_id)))

    if (identical(type, "incomplete_extensible"))
        return(validity[[type]][is.na(value_chr), .N])

    nrow(validity[[type]])
}
# }}}
# count_check_error {{{
# Count total error in validity
count_check_error <- function(validity) {
    sum(vapply(names(validity), count_check_type_error, integer(1L), validity = validity, USE.NAMES = FALSE))

}
# }}}
# format_validity: print all validity results {{{
format_validity <- function(validity, epw = FALSE) {
    error_num_per <- vapply(names(validity), count_check_type_error,
        integer(1L), validity = validity)

    error_num <- sum(error_num_per)
    error_type <- names(which(error_num_per > 0L))

    if (error_num == 0L) {
        return(paste0(" ", cli::symbol$tick, " ", "No error found."))
    }

    header <- c(
        paste0(" ", cli::symbol$cross, " [", error_num, "] ",
            "Errors found during validation."),
        cli::rule(line = 2, width = cli::console_width() - 2L)
    )

    detail <- mapply(format_single_validity, type = error_type,
        MoreArgs = list(single_validity = validity[error_type], epw = epw),
        SIMPLIFY = FALSE, USE.NAMES = FALSE
    )

    c(header, unlist(detail, FALSE, FALSE))
}
# }}}
# format_single_validity: print a single validity result {{{
format_single_validity <- function(single_validity, type, epw = FALSE) {
    error_num <- count_check_type_error(single_validity, type)

    obj <- if (epw) "Header" else "Object"

    title <- switch(type,
        missing_object = paste("Missing Required", obj),
        duplicate_object = paste("Duplicated Unique", obj),
        conflict_name = paste("Conflicted", obj, "Names"),
        incomplete_extensible = "Incomplete Extensible Group",
        missing_value = "Missing Required Field",
        invalid_autosize = "Invalid Autosize Field",
        invalid_autocalculate = "Invalid Autocalculate Field",
        invalid_numeric = "Invalid Number",
        invalid_character = "Invalid Character",
        invalid_integer = "Invalid Integer",
        invalid_choice = "Invalid Choice",
        invalid_range = "Range Exceeding",
        invalid_reference = "Invalid Reference",
        stringi::stri_trans_totitle(stri_replace_all_fixed(type, "_", " "))
    )

    bullet <- switch(type,
        missing_object = paste(obj, "below are required but not exist:"),
        duplicate_object = paste(obj, "should be unique but have multiple instances:"),
        conflict_name = paste(obj, "below have the same name:"),
        incomplete_extensible = "Fields in each extensible group cannot contain any empty:",
        missing_value = "Fields below are required but values are not given:",
        invalid_autosize = "Fields below cannot be `autosize`:",
        invalid_autocalculate = "Fields below cannot be `autocalculate`:",
        invalid_numeric = "Fields below should be numbers but are not:",
        invalid_character = "Character fields below should not be numeric inputs or contain IDF delimiters `,` or `;`:",
        invalid_integer = "Fields below are not or cannot be coerced into integers:",
        invalid_choice = "Fields below are not one of prescribed choices:",
        invalid_range = "Fields below exceed prescribed ranges:",
        invalid_reference = "Fields below are not one of valid references:",
        "Fields below are not valid:"
    )

    if (!is.null(attr(single_validity[[type]], "bullet"))) {
        bullet <- attr(single_validity[[type]], "bullet")
    }

    out <- c("",
        cli::rule(paste0("[", error_num, "] ", title), width = cli::console_width() - 2L),
        paste0("   ", bullet),
        ""
    )

    if (type == "missing_object") {
        return(c(out, paste0("   * ", surround(single_validity[[type]]))))
    }

    fmt <- unlist(
        format_objects(single_validity[[type]],
            c("class", "object", "value"), brief = FALSE)$out,
        use.names = FALSE
    )

    # change class to header
    if (epw) fmt <- stri_replace_all_fixed(fmt, "Class: <", "Header: <")

    c(out, paste0("    ", fmt))
}
# }}}

#' @export
# print.IdfValidity {{{
print.IdfValidity <- function(x, ...) {
    cli::cat_line(format_validity(x))
    invisible(x)
}
# }}}
#' @export
# print.EpwValidity {{{
print.EpwValidity <- function(x, ...) {
    cli::cat_line(format_validity(x, epw = TRUE))
    invisible(x)
}
# }}}

# vim: set fdm=marker:
