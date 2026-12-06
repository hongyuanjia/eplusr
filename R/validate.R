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
# add_validity {{{
# Add a single check result into IdfValidity
# @param env_in An environment that contains IdfValidity in `validity` element
#               and input value data in `value` element.
# @param check A data.table that contains objects invalid value data that can
#        be used to extract full info from IDF value table.
# @param type A valid IdfValidity type name.
# @param on Passed to `[.data.table` in order to extract value data.
# @return NULL
add_validity <- function(idd_env, idf_env, env_in, check, type, on) {
    env_in[["validity"]][[type]] <- env_in$object[, .SD, .SDcols = c("object_id", "object_name")][
        env_in$value, on = "object_id"][check, on = on][,
        .SD, .SDcols = names(env_in[["validity"]][[type]])]
    env_in[["validity"]][[type]]
}
# }}}
# exclude_invalid {{{
# Exclude invalid value data from input
# @param env_in An environment that contains input value data in `value` element.
# @param invalid A data.table that contains objects invalid value data that can
#        be used to extract full info from IDF value table.
# @param on Passed to `[.data.table` in order to exclude invalid value data.
# @return NULL
exclude_invalid <- function(env_in, invalid, on) {
    env_in[["value"]] <- env_in[["value"]][!invalid, on = on]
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
    if (test_string(level)) {
        level <- assert_choice(level, c("none", "draft", "final"))
        if (level == "none") {
            custom_validate()
        } else if (level == "draft") {
            custom_validate(
                auto_field = TRUE, type = TRUE, unique_name = TRUE, choice = TRUE,
                range = TRUE
            )
        } else if (level == "final"){
            custom_validate(
                required_object = TRUE, unique_object = TRUE, unique_name = TRUE,
                extensible = TRUE, required_field = TRUE, auto_field = TRUE,
                type = TRUE, choice = TRUE, range = TRUE, reference = TRUE
            )
        }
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
# validate_on_level {{{
# Validate input IDF data on different level
# @param idd_env An environment that contains IDD data
# @param idf_env An environment that contains IDF data
# @param dt_object A data.table that contains object data to validate
# @param dt_value A data.table that contains value data to validate
# @param level Strictness level to validate. Should be one of `"none"`,
#        `"draft"` and `"final"`.
# @return An IdfValidity object.
validate_on_level <- function(idd_env, idf_env, dt_object = NULL, dt_value = NULL, level) {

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
        reference = level$reference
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
#' @return An IdfValidity object.
#' @keywords internal
#' @export
validate_objects <- function
(
    idd_env, idf_env, dt_object = NULL, dt_value = NULL,
    required_object = FALSE, unique_object = FALSE, unique_name = FALSE,
    extensible = FALSE, required_field = FALSE, auto_field = FALSE,
    type = FALSE, choice = FALSE, range = FALSE, reference = FALSE
)
{

    # if object and value dt are not provided, then this means to validate the
    # whole IDF
    if (is.null(dt_object) && is.null(dt_value)) {
        dt_object <- idf_env$object
        # add class name
        dt_object <- add_class_name(idd_env, dt_object)
        on.exit(set(dt_object, NULL, "class_name", NULL), add = TRUE)

        dt_value <- idf_env$value
        # add class id and name
        add_joined_cols(dt_object, dt_value, "object_id", c("class_id", "class_name", "object_name"))
        # add field index
        add_joined_cols(idd_env$field, dt_value, "field_id", c("field_index", "field_name", "type_enum", "ip_units", "units"))
        on.exit(
            set(dt_value, NULL,
                c("class_id", "class_name", "object_name", "field_name",
                  "field_index", "type_enum", "units", "ip_units"),
            NULL),
            add = TRUE
        )

        check_whole <- TRUE
    } else {
        check_whole <- FALSE
    }

    # add field attributes used for validating {{{
    # add field index
    cols_add <- c("type_enum", "ip_units", "units")
    if (isTRUE(extensible)) cols_add <- c(cols_add, "extensible_group")
    if (isTRUE(required_field)) cols_add <- c(cols_add, "required_field")
    if (isTRUE(auto_field)) cols_add <- c(cols_add, "autosizable", "autocalculatable")
    if (isTRUE(choice)) cols_add <- c(cols_add, "choice")
    if (isTRUE(range)) cols_add <- c(cols_add, "has_range", "maximum", "minimum", "lower_incbounds", "upper_incbounds")
    # to exclude empty fields
    if (isTRUE(auto_field) || isTRUE(type) || isTRUE(choice) || isTRUE(range) || isTRUE(reference)) {
        cols_add <- c(cols_add, "required_field")
    }
    # to exclude auto fields
    if (isTRUE(type) || isTRUE(choice) || isTRUE(range) || isTRUE(reference)) {
        cols_add <- c(cols_add, "autosizable", "autocalculatable", "type_enum")
    }
    # to check reference
    if (isTRUE(reference)) cols_add <- c(cols_add, "src_enum")

    cols_add <- setdiff(cols_add, names(dt_value))
    if (length(cols_add)) {
        dt_value <- add_field_property(idd_env, dt_value, cols_add)
        on.exit(set(dt_value, NULL, cols_add, NULL), add = TRUE)
    }
    # }}}

    # add lower-case value only when checks need it
    need_lower <- isTRUE(auto_field) || isTRUE(type) || isTRUE(choice) || isTRUE(range) || isTRUE(reference)
    if (need_lower) {
        set(dt_value, NULL, "value_lower", stri_trans_tolower(dt_value$value_chr))
        on.exit(set(dt_value, NULL, "value_lower", NULL), add = TRUE)
    }

    # put all input into an environment
    env_in <- new.env(parent = emptyenv(), size = 4L)
    env_in$check_whole <- check_whole
    env_in$object <- dt_object
    env_in$value <- dt_value
    env_in$validity <- empty_validity()

    if (isTRUE(required_object) && check_whole) check_missing_object(idd_env, idf_env, env_in)
    if (isTRUE(unique_object)) check_duplicate_object(idd_env, idf_env, env_in)
    if (isTRUE(unique_name)) check_conflict_name(idd_env, idf_env, env_in)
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

    env_in$validity
}
# }}}

# check_missing_object: check missing required objects {{{
check_missing_object <- function(idd_env, idf_env, env_in) {
    required <- idd_env$class[required_object == TRUE, class_id]
    miss <- required[!required %in% unique(env_in$object$class_id)]
    env_in$validity$missing_object <- idd_env$class[J(miss), on = "class_id", class_name]
    env_in
}
# }}}
# check_duplicate_object: check duplicated unique objects {{{
check_duplicate_object <- function(idd_env, idf_env, env_in) {
    cids <- env_in$object$class_id
    if (length(cids) <= 1L) return(env_in)
    cache <- get_idd_cache(idd_env)
    is_uni <- idd_env$class$unique_object[idd_class_id_rows(cache, idd_env$class, cids)]
    w_uni <- collapse::whichv(is_uni, TRUE)
    if (length(w_uni) <= 1L || !collapse::any_duplicated(cids[w_uni])) return(env_in)

    uni_cids <- cids[w_uni]
    g <- collapse::GRP(uni_cids, sort = TRUE, return.groups = TRUE, return.order = FALSE)
    dup_g <- collapse::whichv(g$group.sizes > 1L, TRUE)
    dup_uni <- data.table(class_id = grp_group_values(g)[dup_g], num = g$group.sizes[dup_g])
    add_validity(idd_env, idf_env, env_in, dup_uni, "duplicate_object", "class_id")
    env_in
}
# }}}
# check_conflict_name: objects in the same class have exact the same name {{{
check_conflict_name <- function(idd_env, idf_env, env_in) {
    # Fast O(n) conflict check via collapse hash before allocating data.tables
    in_obj <- env_in$object
    if (env_in$check_whole) {
        w_nm <- collapse::whichNA(in_obj$object_name_lower, invert = TRUE)
        if (length(w_nm) <= 1L ||
            !collapse::any_duplicated(list(in_obj$class_id[w_nm], in_obj$object_name_lower[w_nm]))) {
            return(env_in)
        }
        obj <- in_obj[w_nm]
    } else {
        in_cids <- collapse::funique(in_obj$class_id)
        idf_obj <- idf_env$object
        ex_idx <- if (!nrow(idf_obj)) {
            integer(0L)
        } else if (length(in_cids) == 1L) {
            collapse::whichv(idf_obj$class_id, in_cids)
        } else {
            idf_obj$class_id %iin% in_cids
        }
        if (length(ex_idx)) {
            ex_drop <- idf_obj$object_id[ex_idx] %iin% in_obj$object_id
            if (length(ex_drop)) ex_idx <- ex_idx[-ex_drop]
        }

        ex_keep <- if (length(ex_idx)) {
            ex_idx[collapse::whichNA(idf_obj$object_name_lower[ex_idx], invert = TRUE)]
        } else {
            integer(0L)
        }
        in_keep <- collapse::whichNA(in_obj$object_name_lower, invert = TRUE)

        all_cid <- c(idf_obj$class_id[ex_keep], in_obj$class_id[in_keep])
        all_nm <- c(idf_obj$object_name_lower[ex_keep], in_obj$object_name_lower[in_keep])
        if (length(all_cid) <= 1L || !collapse::any_duplicated(list(all_cid, all_nm))) {
            return(env_in)
        }

        obj <- list(
            object_id = c(idf_obj$object_id[ex_keep], in_obj$object_id[in_keep]),
            object_name = c(idf_obj$object_name[ex_keep], in_obj$object_name[in_keep]),
            object_name_lower = all_nm,
            class_id = all_cid
        )
        setDT(obj)
    }

    conf_id <- obj[, list(num = .N, id_list = list(object_id)),
        by = c("class_id", "object_name_lower")][num > 1L, unlist(id_list, use.names = FALSE)]

    if (is.null(conf_id)) return(env_in)

    # get object name in order to correctly print error messages
    obj <- obj[J(conf_id), on = "object_id", .SD, .SDcols = c("object_id", "object_name")]

    if (env_in$check_whole) {
        env_in$validity$conflict_name <- env_in$value[J(obj$object_id), on = "object_id",
            nomatch = 0L,  .SD, .SDcols = names(env_in$validity$conflict_name)][
            field_index <= 3L]
    } else {
        # conflicted objects in orginal IDF
        old <- idf_env$value[J(obj$object_id), on = "object_id", nomatch = 0L]

        # add necessary columns
        # add class id and name
        add_joined_cols(idf_env$object, old, "object_id", c("class_id", "object_name"))
        # add class name
        add_joined_cols(idd_env$class, old, "class_id", c("class_name"))
        # add field index
        add_joined_cols(idd_env$field, old, "field_id", c("field_index", "field_name", "type_enum", "ip_units", "units"))

        old <- old[field_index <= 3L]

        new <- env_in$value[field_index <= 3L][J(obj$object_id), on = "object_id", nomatch = 0L]
        add_joined_cols(env_in$object, new, "object_id", "object_name")

        env_in$validity$conflict_name <- rbindlist(list(
            new[, .SD, .SDcols = names(env_in$validity$conflict_name)],
            old[, .SD, .SDcols = names(env_in$validity$conflict_name)]
        ))
    }

    env_in
}
# }}}
# check_incomplete_extensible: incomplete extensible group {{{
check_incomplete_extensible <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    w_ext <- collapse::whichv(v$extensible_group > 0L, TRUE)
    # Fast early exit: if no extensible fields or no NAs among extensible fields,
    # no extensible group can be incomplete
    if (!length(w_ext) || !anyNA(v$value_chr[w_ext])) return(env_in)

    # Only inspect objects that actually contain at least one NA in an extensible field
    na_oids <- collapse::funique(v$object_id[w_ext[collapse::whichNA(v$value_chr[w_ext])]])
    w_sub <- w_ext[v$object_id[w_ext] %iin% na_oids]

    ext <- list(
        object_id = v$object_id[w_sub],
        class_id = v$class_id[w_sub],
        field_index = v$field_index[w_sub],
        field_id = v$field_id[w_sub],
        extensible_group = v$extensible_group[w_sub],
        value_id = v$value_id[w_sub],
        value_chr = v$value_chr[w_sub]
    )
    setDT(ext)

    # Required flags are cleared from expanded fields after the class-level
    # last required field. Map every slot back to the first extensible group so
    # active groups retain the template's actual required-field pattern.
    cache <- get_idd_cache(idd_env)
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field
    if (cache$can_index_field) {
        fe <- cls_dt$first_extensible[ext$class_id]
        ne <- cls_dt$num_extensible[ext$class_id]
        tmpl_fidx <- fe + (ext$field_index - fe) %% ne
        tmpl_rows <- idd_field_rows(cache, ext$class_id, tmpl_fidx)
        set(ext, NULL, "template_required", fld_dt$required_field[tmpl_rows])
    } else {
        ext[cls_dt, on = "class_id", `:=`(
            first_extensible = i.first_extensible,
            num_extensible = i.num_extensible
        )]
        ext[, template_field_index :=
            first_extensible + (field_index - first_extensible) %% num_extensible]
        template <- fld_dt[extensible_group == 1L,
            list(class_id, template_field_index = field_index,
                 template_required = required_field)]
        ext[template, on = c("class_id", "template_field_index"),
            template_required := i.template_required]
    }

    # check incomplete extensible fields
    # check if fields in an extensible group have any NA or are all NAs
    empty_info <- ext[order(object_id, -extensible_group, -field_index),
        list(has_any_na = any(is.na(value_chr)), is_all_na = all(is.na(value_chr))),
        by = list(object_id, extensible_group)]
    # if fields in one extensible group only have some NAs or do not have any
    # NA, then extensible groups below that group cannot have any NA
    empty_info[empty_info[is_all_na == FALSE, .I[1L], by = list(object_id)]$V1, can_be_na := is_all_na]
    empty_info[can_be_na == FALSE | is.na(can_be_na), can_be_na := can_be_na[1L],
        by = list(cumsum(!is.na(can_be_na)), object_id)]
    empty_info[is.na(can_be_na), can_be_na := TRUE]
    incomplete_group <- empty_info[
        has_any_na == TRUE & can_be_na == FALSE,
        list(object_id, extensible_group)
    ]

    # Optional template fields can stay empty regardless of their defaults.
    incomplete <- ext[incomplete_group, on = c("object_id", "extensible_group")][
        is.na(value_chr) & template_required == TRUE,
        list(value_id)
    ]
    setorderv(incomplete, names(incomplete))

    if (nrow(incomplete)) {
        add_validity(idd_env, idf_env, env_in, incomplete,
            "incomplete_extensible", "value_id")
    }

    env_in
}
# }}}
# check_missing_value: missing required fields {{{
check_missing_value <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    bad <- collapse::whichv(v$required_field & is.na(v$value_chr), TRUE)
    if (!length(bad)) return(env_in)

    missing_value <- v[bad]
    add_validity(idd_env, idf_env, env_in, missing_value, "missing_value", "value_id")
    exclude_invalid(env_in, missing_value, on = "value_id")
    env_in
}
# }}}
# check_invalid_autosize: invalid autosize fields {{{
check_invalid_autosize <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    w <- collapse::whichv(v$value_lower, "autosize")
    if (!length(w)) return(env_in)
    bad <- w[collapse::whichv(v$autosizable[w], FALSE)]
    if (!length(bad)) return(env_in)

    invalid_autosize <- v[bad]
    add_validity(idd_env, idf_env, env_in, invalid_autosize, "invalid_autosize", "value_id")
    exclude_invalid(env_in, invalid_autosize, "value_id")
    env_in
}
# }}}
# check_invalid_autocalculate: invalid autocalculate fields {{{
check_invalid_autocalculate <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    w <- collapse::whichv(v$value_lower, "autocalculate")
    if (!length(w)) return(env_in)
    bad <- w[collapse::whichv(v$autocalculatable[w], FALSE)]
    if (!length(bad)) return(env_in)

    invalid_autocalculate <- v[bad]
    add_validity(idd_env, idf_env, env_in, invalid_autocalculate, "invalid_autocalculate", "value_id")
    exclude_invalid(env_in, invalid_autocalculate, "value_id")
    env_in
}
# }}}
# check_invalid_character: invalid character fields {{{
check_invalid_character <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    i_chr <- collapse::whichv(v$type_enum > IDDFIELD_TYPE$real, TRUE)
    if (!length(i_chr)) return(env_in)

    bad_num <- !is.na(v$value_num[i_chr])
    check_idf_delimiter <- !collapse::anyv(idd_env$class$class_name, "WEATHER DATA")
    if (check_idf_delimiter) {
        vc <- v$value_chr[i_chr]
        bad_delim <- !is.na(vc) & (stri_detect_fixed(vc, ",") | stri_detect_fixed(vc, ";"))
        bad <- i_chr[collapse::whichv(bad_num | bad_delim, TRUE)]
    } else {
        bad <- i_chr[collapse::whichv(bad_num, TRUE)]
    }
    if (!length(bad)) return(env_in)

    invalid_character <- v[bad]
    add_validity(idd_env, idf_env, env_in, invalid_character, "invalid_character", "value_id")
    exclude_invalid(env_in, invalid_character, "value_id")
    env_in
}
# }}}
# check_invalid_numeric: invalid numeric fields {{{
check_invalid_numeric <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    bad <- collapse::whichv(v$type_enum <= IDDFIELD_TYPE$real & is.na(v$value_num), TRUE)
    if (!length(bad)) return(env_in)

    invalid_numeric <- v[bad]
    add_validity(idd_env, idf_env, env_in, invalid_numeric, "invalid_numeric", "value_id")
    exclude_invalid(env_in, invalid_numeric, "value_id")
    env_in
}
# }}}
# check_invalid_integer: invalid integer fields {{{
check_invalid_integer <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    i_int <- collapse::whichv(v$type_enum, IDDFIELD_TYPE$integer)
    if (!length(i_int)) return(env_in)
    num <- v$value_num[i_int]
    bad <- i_int[collapse::whichv(is.na(num) | num != trunc(num), TRUE)]
    if (!length(bad)) return(env_in)

    invalid_integer <- v[bad]
    add_validity(idd_env, idf_env, env_in, invalid_integer, "invalid_integer", "value_id")
    exclude_invalid(env_in, invalid_integer, "value_id")
    env_in
}
# }}}
# check_invalid_choice: invalid choice fields {{{
check_invalid_choice <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    i_cho <- collapse::whichv(v$type_enum, IDDFIELD_TYPE$choice)
    if (!length(i_cho)) return(env_in)

    vl <- v$value_lower[i_cho]
    # have to handle class "Schedule:Week:Compact" separately
    if (collapse::anyv(v$class_name[i_cho], "Schedule:Week:Compact")) {
        w_swc <- collapse::whichv(v$class_name[i_cho], "Schedule:Week:Compact")
        vl[w_swc] <- gsub("^for\\s*[:]{0,1}\\s*", "", vl[w_swc])
    }

    # Deduplicate by field_id so each IDD field's choice vector is lowercased once
    fids <- v$field_id[i_cho]
    g <- collapse::GRP(fids, sort = FALSE, return.groups = FALSE, return.order = FALSE)
    bad_rel <- integer(0L)
    if (g$N.groups == 1L) {
        cho_lwr <- stri_trans_tolower(v$choice[[i_cho[[1L]]]])
        ok <- vl %chin% cho_lwr
        if (!all(ok)) bad_rel <- collapse::whichv(ok, FALSE)
    } else {
        grp_rows <- collapse::gsplit(seq_along(i_cho), g)
        bad_parts <- vector("list", g$N.groups)
        for (gi in seq_len(g$N.groups)) {
            rows <- grp_rows[[gi]]
            cho_lwr <- stri_trans_tolower(v$choice[[i_cho[[rows[[1L]]]]]])
            ok <- vl[rows] %chin% cho_lwr
            if (!all(ok)) bad_parts[[gi]] <- rows[collapse::whichv(ok, FALSE)]
        }
        bad_rel <- sort.int(unlist(bad_parts, use.names = FALSE))
    }

    if (!length(bad_rel)) return(env_in)

    invalid_choice <- v[i_cho[bad_rel]]
    add_validity(idd_env, idf_env, env_in, invalid_choice, "invalid_choice", "value_id")
    exclude_invalid(env_in, invalid_choice, "value_id")
    env_in
}
# }}}
# check_invalid_range: invalid range fields {{{
check_invalid_range <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    i_rng <- collapse::whichv(v$type_enum <= IDDFIELD_TYPE$real & v$has_range, TRUE)
    if (!length(i_rng)) return(env_in)

    num <- v$value_num[i_rng]
    lo <- v$minimum[i_rng]
    hi <- v$maximum[i_rng]
    lo_inc <- v$lower_incbounds[i_rng]
    hi_inc <- v$upper_incbounds[i_rng]

    bad_lo <- !is.na(lo) & ((lo_inc & num < lo) | (!lo_inc & num <= lo))
    bad_hi <- !is.na(hi) & ((hi_inc & num > hi) | (!hi_inc & num >= hi))
    bad <- collapse::whichv(bad_lo | bad_hi, TRUE)
    if (!length(bad)) return(env_in)

    invalid_range <- v[i_rng[bad]]
    add_validity(idd_env, idf_env, env_in, invalid_range, "invalid_range", "value_id")
    exclude_invalid(env_in, invalid_range, "value_id")
    env_in
}
# }}}
# check_invalid_reference: invalid reference fields {{{
check_invalid_reference <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    i_ref <- collapse::whichv(v$type_enum, IDDFIELD_TYPE$object_list)
    if (!length(i_ref)) return(env_in)

    val <- list(
        object_id = v$object_id[i_ref],
        value_id = v$value_id[i_ref],
        value_chr = v$value_chr[i_ref],
        field_id = v$field_id[i_ref],
        type_enum = rep.int(IDDFIELD_TYPE$object_list, length(i_ref))
    )
    setDT(val)

    if (env_in$check_whole) {
        ref_map <- idf_env$reference[J(val$value_id), on = "value_id"]
    } else {
        ref_map <- get_idf_value_reference_map(idd_env, idf_env, env_in$value, value = val,
            replace_vid = TRUE, all = TRUE)
    }

    if (!anyNA(ref_map$src_value_id) && nrow(ref_map) >= nrow(val)) {
        # All input references matched at least one valid source
        if (!env_in$check_whole) {
            idf_env$reference <- append_dt(idf_env$reference, ref_map, "value_id")
        }
        return(env_in)
    }

    invalid_ref <- ref_map[val, on = "value_id"][J(NA_integer_), on = "src_value_id", nomatch = 0L]

    if (!nrow(invalid_ref)) {
        # if check new objects, update reference map
        if (!env_in$check_whole) {
            idf_env$reference <- append_dt(idf_env$reference, ref_map, "value_id")
        }
        return(env_in)
    }

    # use input object ID instead of IDs the reference map
    set(invalid_ref, NULL, "object_id", NULL)
    setnames(invalid_ref, "i.object_id", "object_id")

    add_validity(idd_env, idf_env, env_in, invalid_ref, "invalid_reference", "value_id")
    exclude_invalid(env_in, invalid_ref, "value_id")
    env_in
}
# }}}

# exclude_empty_field: exclude non-required empty fields {{{
exclude_empty_field <- function(idd_env, idf_env, env_in) {
    if (anyNA(env_in$value$value_chr)) {
        env_in$value <- env_in$value[collapse::whichNA(env_in$value$value_chr, invert = TRUE)]
    }
    env_in
}
# }}}
# exclude_auto_field: exclude valid autosize and autocalculate fields {{{
exclude_auto_field <- function(idd_env, idf_env, env_in) {
    v <- env_in$value
    vl <- v$value_lower
    has_as <- collapse::anyv(vl, "autosize")
    has_ac <- collapse::anyv(vl, "autocalculate")
    if (!has_as && !has_ac) return(env_in)

    drop <- logical(nrow(v))
    if (has_as) drop <- drop | (vl == "autosize" & v$autosizable)
    if (has_ac) drop <- drop | (vl == "autocalculate" & v$autocalculatable)
    keep <- collapse::whichv(drop, FALSE)
    if (length(keep) < nrow(v)) env_in$value <- v[keep]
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
