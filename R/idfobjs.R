#' @importFrom R6 R6Class
#' @include impl-idf.R idfobj.R
NULL

#' A Collection of EnergyPlus Objects
#'
#' `IdfObjects` is a lazy collection view for multiple [IdfObject]s in the same
#' parent [Idf]. It stores object IDs and the parent `Idf`, and only creates
#' individual [IdfObject] instances when requested.
#'
#' @details
#' `IdfObjects` supports standard extraction and inspection operations:
#'
#' * `length(x)` returns the number of objects in the collection.
#' * `names(x)` returns the current object names in collection order.
#' * `x[[i]]` and `x$object(i)` materialize a single [IdfObject] by integer
#'   position or object name.
#' * `x$name` materializes a single [IdfObject] by object name when `name` is
#'   not an `IdfObjects` method.
#' * `x[i]` and `x$slice(i)` return a new lazy `IdfObjects` subset without
#'   materializing individual [IdfObject] instances.
#' * `as.list(x)` and `x$objects()` materialize the collection as a named list
#'   of [IdfObject]s. Because `as.list()` is implemented, `lapply()`, `sapply()`,
#'   and `vapply()` also work directly on `IdfObjects`.
#'
#' @docType class
#' @name IdfObjects
#' @seealso [Idf] class and [IdfObject] class
#' @author Hongyuan Jia
NULL

#' @export
# IdfObjects {{{
IdfObjects <- R6::R6Class(classname = "IdfObjects",
    public = list(
        # INITIALIZE {{{
        #' @description
        #' Create an `IdfObjects` object.
        #'
        #' @details
        #' It is not recommended to directly use `$new()` to create an
        #' `IdfObjects` object. Use [Idf] methods such as
        #' \href{../../eplusr/html/Idf.html#method-objects}{\code{Idf$objects()}},
        #' \href{../../eplusr/html/Idf.html#method-objects_in_class}{\code{Idf$objects_in_class()}},
        #' and equivalent helpers instead.
        #'
        #' @param object An integer vector of object IDs.
        #' @param class An integer vector of class indexes. If `NULL`, class
        #'        indexes are inferred from `object`.
        #' @param parent An [Idf] object.
        #'
        #' @return An `IdfObjects` object.
        initialize = function(object, class = NULL, parent) {
            if (missing(parent) || !is_idf(parent)) {
                abort(paste("IdfObjects can only be created based on a parent Idf object.",
                    "Please give 'parent', which should be an Idf object.")
                )
            }

            if (!is.integer(object) || anyNA(object) || (length(object) && collapse::fmin(object) < 1L)) {
                object <- checkmate::assert_integerish(object, lower = 1L,
                    any.missing = FALSE, coerce = TRUE)
            }
            if (!is.null(names(object))) object <- unname(object)

            if (is.null(class)) {
                if (length(object)) {
                    obj <- get_idf_object(get_priv_env(parent)$idd_env(),
                        get_priv_env(parent)$idf_env(), object = object)
                    m <- collapse::fmatch(object, obj$object_id)
                    class <- obj$class_id[m]
                } else {
                    class <- integer()
                }
            } else if (!is.integer(class) || length(class) != length(object) ||
                       anyNA(class) || (length(class) && collapse::fmin(class) < 1L)) {
                class <- checkmate::assert_integerish(class, lower = 1L,
                    any.missing = FALSE, len = length(object), coerce = TRUE)
            }
            if (!is.null(names(class))) class <- unname(class)

            private$m_parent <- parent
            private$m_object_id <- object
            private$m_class_id <- class
        },
        # }}}

        # version {{{
        #' @description
        #' Get the version of the parent [Idf].
        #'
        #' @return A [base::numeric_version()] object.
        version = function()
            idfobjects_version(self, private),
        # }}}

        # parent {{{
        #' @description
        #' Get the parent [Idf].
        #'
        #' @return An [Idf] object.
        parent = function()
            idfobjects_parent(self, private),
        # }}}

        # length {{{
        #' @description
        #' Get the number of objects in the collection.
        #'
        #' @return A single integer.
        length = function()
            idfobjects_length(self, private),
        # }}}

        # id {{{
        #' @description
        #' Get object IDs.
        #'
        #' @return An integer vector.
        id = function()
            idfobjects_object_id(self, private),
        # }}}

        # object_id {{{
        #' @description
        #' Get object IDs.
        #'
        #' @return An integer vector.
        object_id = function()
            idfobjects_object_id(self, private),
        # }}}

        # name {{{
        #' @description
        #' Get object names.
        #'
        #' @return A character vector.
        name = function()
            idfobjects_object_name(self, private),
        # }}}

        # object_name {{{
        #' @description
        #' Get object names.
        #'
        #' @return A character vector.
        object_name = function()
            idfobjects_object_name(self, private),
        # }}}

        # class_name {{{
        #' @description
        #' Get class names.
        #'
        #' @return A character vector.
        class_name = function()
            idfobjects_class_name(self, private),
        # }}}

        # group_name {{{
        #' @description
        #' Get group names.
        #'
        #' @return A character vector.
        group_name = function()
            idfobjects_group_name(self, private),
        # }}}

        # object {{{
        #' @description
        #' Extract one [IdfObject] from the collection.
        #'
        #' @param which A single integer position or object name.
        #'
        #' @return An [IdfObject] object.
        object = function(which)
            idfobjects_object(self, private, which),
        # }}}

        # objects {{{
        #' @description
        #' Materialize the collection as a list of [IdfObject] objects.
        #'
        #' @param which Optional integer positions, logical indexes, or object
        #'        names used to subset before materializing. Default: `NULL`.
        #'
        #' @return A named list of [IdfObject] objects.
        objects = function(which = NULL)
            idfobjects_objects(self, private, which),
        # }}}

        # slice {{{
        #' @description
        #' Extract a subset as another `IdfObjects` collection.
        #'
        #' @param which Integer positions, logical indexes, or object names.
        #'
        #' @return An `IdfObjects` object.
        slice = function(which)
            idfobjects_slice(self, private, which),
        # }}}

        # value {{{
        #' @description
        #' Get field values for all objects in the collection.
        #'
        #' @details
        #' `$value()` reads field values for all objects in the collection in a
        #' single indexed lookup without materializing individual [IdfObject]
        #' instances.
        #'
        #' @param which An integer vector of field indexes or a character vector
        #'        of field names. If `NULL`, all existing fields of each object
        #'        are returned. Default: `NULL`.
        #' @param all If `TRUE`, values of all possible fields in each object's
        #'        class are returned. Default: `FALSE`.
        #' @param simplify If `TRUE`, field values are returned as character
        #'        vectors. When `which` specifies a single field and `all` is
        #'        `FALSE`, a named character vector with one entry per object is
        #'        returned; otherwise a named list of character vectors is
        #'        returned. Default: `FALSE`.
        #' @param unit If `TRUE`, numeric field values are assigned with units
        #'        using [units::set_units()] if applicable. Default: `FALSE`.
        #'
        #' @return A named list (keyed by object name) of named field-value
        #' lists, or a named character vector / list of character vectors when
        #' `simplify` is `TRUE`.
        value = function(which = NULL, all = FALSE, simplify = FALSE, unit = FALSE)
            idfobjects_value(self, private, which, all, simplify, unit),
        # }}}

        # set {{{
        #' @description
        #' Modify field values for all objects in the collection in one batch.
        #'
        #' @details
        #' `$set()` modifies all objects in the collection in a single validated
        #' commit. Each field value can be:
        #'
        #' * A scalar value (broadcast to all objects in the collection).
        #' * An atomic vector or list with length equal to `length(self)` (one
        #'   value per object in collection order).
        #' * `NULL` to clear the field (or reset it to default when `.default`
        #'   is `TRUE`).
        #' * A one-sided formula or updater function (e.g., `~ . * 0.5` or
        #'   `function(x) x * 0.5`) evaluated against each object's current
        #'   field value.
        #' * `.comment` as `NULL`, a character vector broadcast to all objects,
        #'   or a list of length `length(self)` for per-object comments.
        #'
        #' For collections spanning multiple classes, every specified field must
        #' exist in all classes represented in the collection; otherwise an
        #' error is raised.
        #'
        #' @param ... Field value specifications in `field = value` format or a
        #'        single list.
        #' @param .default If `TRUE`, default values are used for cleared/blank
        #'        fields if applicable. Default: `TRUE`.
        #' @param .empty If `TRUE`, trailing empty fields are kept. Default:
        #'        `FALSE`.
        #'
        #' @return The modified `IdfObjects` object itself (for chaining).
        set = function(..., .default = TRUE, .empty = FALSE)
            idfobjects_set(self, private, ..., .default = .default, .empty = .empty),
        # }}}

        # dup {{{
        #' @description
        #' Duplicate all objects in the collection.
        #'
        #' @param name Optional character vector of new names with length equal
        #'        to `length(self)` (`NA_character_` entries are auto-named). If
        #'        `NULL`, names are automatically generated. Default: `NULL`.
        #'
        #' @return A new `IdfObjects` collection containing the duplicated
        #' objects.
        dup = function(name = NULL)
            idfobjects_dup(self, private, name),
        # }}}

        # rename {{{
        #' @description
        #' Rename all objects in the collection.
        #'
        #' @param name A character vector of new names with length equal to
        #'        `length(self)`, or a function taking current object names and
        #'        returning a character vector of new names.
        #'
        #' @return The `IdfObjects` object itself (for chaining).
        rename = function(name)
            idfobjects_rename(self, private, name),
        # }}}

        # del {{{
        #' @description
        #' Delete all objects in the collection from the parent [Idf].
        #'
        #' @param .ref_by If `TRUE`, objects referring to the deleted objects
        #'        are also deleted. Default: `FALSE`.
        #' @param .ref_to If `TRUE`, objects referred to by the deleted objects
        #'        are also deleted if not referenced elsewhere. Default: `FALSE`.
        #' @param .recursive If `TRUE`, `.ref_by` and `.ref_to` are applied
        #'        recursively. Default: `FALSE`.
        #' @param .force If `TRUE`, delete even if referenced by other objects
        #'        or required/unique. Default: `FALSE`.
        #'
        #' @return The `IdfObjects` object itself, invisibly.
        del = function(.ref_by = FALSE, .ref_to = FALSE, .recursive = FALSE, .force = FALSE)
            idfobjects_del(self, private, .ref_by = .ref_by, .ref_to = .ref_to,
                .recursive = .recursive, .force = .force),
        # }}}

        # validate {{{
        #' @description
        #' Validate all objects in the collection.
        #'
        #' @param level One of `"none"`, `"draft"`, `"final"` or a list
        #'        generated using [level_checks()]. Default:
        #'        `eplusr_option("validate_level")`.
        #'
        #' @return An `IdfValidity` object.
        validate = function(level = eplusr_option("validate_level"))
            idfobjects_validate(self, private, level),
        # }}}

        # is_valid {{{
        #' @description
        #' Check if there are no validation errors in the collection.
        #'
        #' @param level One of `"none"`, `"draft"`, `"final"` or a list
        #'        generated using [level_checks()]. Default:
        #'        `eplusr_option("validate_level")`.
        #'
        #' @return A single logical value of `TRUE` or `FALSE`.
        is_valid = function(level = eplusr_option("validate_level"))
            idfobjects_is_valid(self, private, level),
        # }}}

        # to_table {{{
        #' @description
        #' Format the collection as a data.frame.
        #'
        #' @param string_value If `TRUE`, all field values are returned as
        #'        character. If `FALSE`, `value` column in returned
        #'        [data.table][data.table::data.table()] is a list column with
        #'        each value stored as corresponding type. Note that if the
        #'        value of numeric field is set to `"Autosize"` or
        #'        `"Autocalculate"`, it is left as it is, leaving the returned
        #'        type being a string instead of a number. Default: `TRUE`.
        #' @param unit Only applicable when `string_value` is `FALSE`. If
        #'        `TRUE`, values of numeric fields are assigned with units using
        #'        [units::set_units()] if applicable. This requires the suggested
        #'        package `units`. Default: `TRUE`.
        #' @param wide Only applicable if target objects belong to a same class.
        #'        If `TRUE`, a wide table will be returned, i.e. first three
        #'        columns are always `id`, `name` and `class`, and then every
        #'        field in a separate column. Default: `FALSE`.
        #' @param align If `TRUE`, all objects in the same class will have the
        #'        same field number. Default: `FALSE`.
        #' @param all If `TRUE`, all available fields defined in IDD for the
        #'        class that objects belong to will be returned. Default:
        #'        `FALSE`.
        #' @param group_ext Should be one of `"none"`, `"group"` or `"index"`.
        #'        If not `"none"`, `value` column in returned
        #'        [data.table][data.table::data.table()] will be converted into a list.
        #'        If `"group"`, values from extensible fields will be grouped by the
        #'        extensible group they belong to. If `"index"`, values from
        #'        extensible fields will be grouped by the extensible field
        #'        indice they belong to. Default: `"none"`.
        #' @param force Only applicable when `wide` is `TRUE`. If `TRUE`,
        #'        objects from different classes will be coerced into one wide
        #'        table instead of throwing an error. Default: `FALSE`.
        #'
        #' @return A [data.table][data.table::data.table()].
        to_table = function(string_value = TRUE, unit = TRUE, wide = FALSE,
                            align = FALSE, all = FALSE,
                            group_ext = c("none", "group", "index"),
                            force = FALSE)
            idfobjects_to_table(self, private, string_value, unit, wide,
                align, all, match.arg(group_ext), force),
        # }}}

        # to_string {{{
        #' @description
        #' Format the collection as IDF strings.
        #'
        #' @param comment If `FALSE`, all comments will not be included.
        #'        Default: `TRUE`.
        #' @param header If `TRUE`, the IDF header will be included. Default:
        #'        `FALSE`.
        #' @param format Specific format used when formatting. For details,
        #'        see \href{../../eplusr/html/Idf.html#method-save}{\code{Idf$save()}}.
        #' @param leading Leading spaces added to each field. Default: `4L`.
        #' @param sep_at The character width to separate value string and field
        #'        string. Default: `29L`, the same as IDF Editor.
        #' @param field If `FALSE`, field names will not be included as
        #'        comments. Default: `TRUE`.
        #'
        #' @return A character vector.
        to_string = function(comment = TRUE, header = FALSE,
                             format = eplusr_option("save_format"),
                             leading = 4L, sep_at = 29L, field = TRUE)
            idfobjects_to_string(self, private, comment, header, format,
                leading, sep_at, field),
        # }}}

        # print {{{
        #' @description
        #' Print the collection.
        #'
        #' @param zoom Control how detailed the collection should be printed.
        #'        Should be one of `"object"` and `"field"`. Default:
        #'        `"object"`.
        #' @param order If `TRUE`, objects are printed in collection order. If
        #'        `FALSE`, objects are grouped and ordered by class. Default:
        #'        `TRUE`.
        #' @param n Maximum number of objects to print. `NULL` prints all
        #'        objects. Default: `NULL`.
        #'
        #' @return The `IdfObjects` object itself, invisibly.
        print = function(zoom = c("object", "field"), order = TRUE, n = NULL)
            idfobjects_print(self, private, match.arg(zoom), order, n)
        # }}}
    ),

    private = list(
        # PRIVATE FIELDS {{{
        m_parent = NULL,
        m_object_id = integer(),
        m_class_id = integer(),
        m_last_lookup = NULL,
        # }}}

        # PRIVATE FUNCTIONS {{{
        idf_env = function() get_priv_env(private$m_parent)$idf_env(),
        idd_env = function() get_priv_env(private$m_parent)$idd_env(),
        log_env = function() get_priv_env(private$m_parent)$m_log
        # }}}
    )
)
# }}}

# idfobjects_version {{{
idfobjects_version <- function(self, private) {
    private$m_parent$version()
}
# }}}
# idfobjects_parent {{{
idfobjects_parent <- function(self, private) {
    private$m_parent
}
# }}}
# idfobjects_length {{{
idfobjects_length <- function(self, private) {
    length(private$m_object_id)
}
# }}}
# idfobjects_object_id {{{
idfobjects_object_id <- function(self, private) {
    private$m_object_id
}
# }}}
# idfobjects_object_name {{{
idfobjects_object_name <- function(self, private) {
    ids <- private$m_object_id
    if (!length(ids)) return(character())
    idf_env <- private$idf_env()
    m <- idf_object_rows(idf_env, ids)
    .subset2(idf_env$object, "object_name")[m]
}
# }}}
# idfobjects_class_name {{{
idfobjects_class_name <- function(self, private) {
    cls_ids <- private$m_class_id
    if (!length(cls_ids)) return(character())
    idd_env <- private$idd_env()
    cls <- idd_env$class
    m <- idd_class_id_rows(get_idd_cache(idd_env), cls, cls_ids)
    .subset2(cls, "class_name")[m]
}
# }}}
# idfobjects_group_name {{{
idfobjects_group_name <- function(self, private) {
    cls_ids <- private$m_class_id
    if (!length(cls_ids)) return(character())
    idd_env <- private$idd_env()
    cls <- idd_env$class
    m_cls <- idd_class_id_rows(get_idd_cache(idd_env), cls, cls_ids)
    idd_group_name_by_id(idd_env, .subset2(cls, "group_id")[m_cls])
}
# }}}
# idfobjects_match_single_name {{{
idfobjects_match_single_name <- function(self, private, name) {
    if (is.na(name) || !nzchar(name)) return(NA_integer_)
    ids <- private$m_object_id
    if (!length(ids)) return(NA_integer_)

    idf_env <- private$idf_env()
    idf_cache <- get_idf_cache(idf_env)
    if (isTRUE(idf_cache$managed)) {
        env <- get_idf_obj_name_index(idf_env, cache = idf_cache)
        nm_lwr <- stri_trans_tolower(name)
        r <- get0(nm_lwr, envir = env, inherits = FALSE, ifnotfound = 0L)
        if (r == 0L) return(NA_integer_)
        if (r > 0L) {
            if (!identical(.subset2(idf_env$object, "object_name")[[r]], name)) {
                return(NA_integer_)
            }
            oid <- .subset2(idf_env$object, "object_id")[[r]]
            pos <- collapse::whichv(ids, oid)
            return(if (length(pos)) pos[[1L]] else NA_integer_)
        }
    }

    chmatch(name, idfobjects_object_name(self, private))
}
# }}}
# idfobjects_match_index {{{
idfobjects_match_index <- function(self, private, which, single = FALSE, allow_null = FALSE) {
    if (missing(which)) {
        if (single) abort("'which' must identify exactly one object.")
        if (allow_null) return(seq_along(private$m_object_id))
        abort("'which' must be integer, logical, or character.")
    }
    if (is.null(which)) {
        if (single) abort("'which' must identify exactly one object.")
        if (allow_null) return(seq_along(private$m_object_id))
        return(integer())
    }

    n <- length(private$m_object_id)
    if (is.character(which)) {
        if (anyNA(which)) abort("Invalid object name: contains missing values.")
        if (length(which) == 1L) {
            pos <- idfobjects_match_single_name(self, private, which[[1L]])
            if (is.na(pos)) abort(paste0("Unknown object name: ", surround(which[[1L]]), "."))
        } else {
            nm <- idfobjects_object_name(self, private)
            pos <- chmatch(which, nm)
            if (anyNA(pos)) abort(paste0("Unknown object name: ", surround(which[is.na(pos)][[1L]]), "."))
        }
    } else if (is.logical(which)) {
        if (anyNA(which)) abort("Invalid object index.")
        if (length(which) != 1L && length(which) != n) {
            abort(paste0("Logical index must have length 1 or ", n, ", not ", length(which), "."))
        }
        pos <- seq_len(n)[which]
    } else if (is.numeric(which)) {
        which <- checkmate::assert_integerish(which, any.missing = FALSE, coerce = TRUE)
        if (single && (length(which) != 1L || which < 1L || which > n)) {
            abort("Invalid object index.")
        }
        if (length(which) && any(which > n | which < -n)) {
            abort("Invalid object index.")
        }
        pos <- seq_len(n)[which]
        if (anyNA(pos)) abort("Invalid object index.")
    } else {
        abort("'which' must be integer, logical, or character.")
    }

    if (single && length(pos) != 1L) abort("'which' must identify exactly one object.")
    pos
}
# }}}
# idfobjects_assert_alive {{{
idfobjects_assert_alive <- function(private, ids) {
    if (!length(ids)) return(invisible())
    m <- idf_object_rows(private$idf_env(), ids)
    if (anyNA(m)) {
        dead <- ids[is.na(m)]
        abort(paste0("Invalid object ID found (object may have been deleted from parent Idf): ",
            collapse_chr(dead), "."), "invalid_object_id")
    }
    invisible(m)
}
# }}}
# idfobjects_object {{{
idfobjects_object <- function(self, private, which) {
    if (missing(which)) abort("'which' must identify exactly one object.")
    pos <- idfobjects_match_index(self, private, which, single = TRUE)
    id <- private$m_object_id[[pos]]
    idfobjects_assert_alive(private, id)
    new_idf_objects(private$m_parent, id, private$m_class_id[[pos]])[[1L]]
}
# }}}
# idfobjects_objects {{{
idfobjects_objects <- function(self, private, which = NULL) {
    pos <- idfobjects_match_index(self, private, which, allow_null = TRUE)
    if (!length(pos)) {
        res <- list()
        setattr(res, "names", character())
        return(res)
    }
    ids <- private$m_object_id[pos]
    m <- idfobjects_assert_alive(private, ids)
    res <- new_idf_objects(private$m_parent, ids, private$m_class_id[pos])
    setattr(res, "names", private$idf_env()$object$object_name[m])
    res
}
# }}}
# idfobjects_slice {{{
idfobjects_slice <- function(self, private, which) {
    if (missing(which)) abort("'which' must be integer, logical, or character.")
    pos <- idfobjects_match_index(self, private, which)
    IdfObjects$new(private$m_object_id[pos], private$m_class_id[pos], private$m_parent)
}
# }}}
# idfobjects_value {{{
idfobjects_value <- function(self, private, which = NULL, all = FALSE, simplify = FALSE, unit = FALSE) {
    ids <- private$m_object_id
    n_obj <- length(ids)
    if (!n_obj) {
        if (isTRUE(simplify) && !is.null(which) && length(which) == 1L && !isTRUE(all)) {
            return(stats::setNames(character(0L), character(0L)))
        }
        return(stats::setNames(list(), character(0L)))
    }

    m_obj <- idfobjects_assert_alive(private, ids)
    idd_env <- private$idd_env()
    idf_env <- private$idf_env()
    idf_cache <- get_idf_cache(idf_env)
    idd_cache <- get_idd_cache(idd_env)
    idf_obj <- idf_env$object
    idf_val <- idf_env$value
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field

    obj_names <- .subset2(idf_obj, "object_name")[m_obj]
    obj_cids <- .subset2(idf_obj, "class_id")[m_obj]

    if (!is.null(which)) {
        if (!length(which)) {
            empty_el <- if (isTRUE(simplify)) character(0L) else stats::setNames(list(), character(0L))
            return(stats::setNames(rep(list(empty_el), n_obj), obj_names))
        }
        if (anyNA(which)) abort("'which' must not contain missing values.")

        n_w <- length(which)
        u_cids <- collapse::funique(obj_cids)
        n_ucls <- length(u_cids)
        u_crows <- idd_class_id_rows(idd_cache, cls_dt, u_cids)
        u_num_flds <- .subset2(cls_dt, "num_fields")[u_crows]
        u_cnms <- .subset2(cls_dt, "class_name")[u_crows]
        u_num_ext <- .subset2(cls_dt, "num_extensible")[u_crows]

        # Resolve target field indexes once per unique class (expanding extensible groups if needed)
        cls_fidx <- matrix(NA_integer_, nrow = n_ucls, ncol = n_w)
        if (is.numeric(which)) {
            w_int <- checkmate::assert_integerish(which, lower = 1L, any.missing = FALSE, coerce = TRUE)
            for (ci in seq_len(n_ucls)) {
                cid <- u_cids[[ci]]
                nf <- u_num_flds[[ci]]
                if (any(w_int > nf)) {
                    if (u_num_ext[[ci]] > 0L) {
                        get_idd_field(idd_env, cid, w_int, underscore = TRUE)
                        idd_cache <- get_idd_cache(idd_env)
                        fld_dt <- idd_env$field
                        cls_dt <- idd_env$class
                        u_crows <- idd_class_id_rows(idd_cache, cls_dt, u_cids)
                        u_num_flds <- .subset2(cls_dt, "num_fields")[u_crows]
                    } else {
                        bad_dt <- data.table(
                            rleid = ci, class_name = u_cnms[[ci]],
                            min_fields = 0L, num_fields = nf,
                            field_index = w_int[w_int > nf]
                        )
                        abort_bad_field("index", bad_dt)
                    }
                }
                cls_fidx[ci, ] <- w_int
            }
        } else if (is.character(which)) {
            for (ci in seq_len(n_ucls)) {
                cid <- u_cids[[ci]]
                fr <- match_idd_field_rows(idd_env, rep.int(cid, n_w), which,
                    underscore = TRUE, cache = idd_cache)
                if (is.null(fr)) {
                    if (u_num_ext[[ci]] > 0L) {
                        fld_exp <- get_idd_field(idd_env, cid, which, underscore = TRUE)
                        idd_cache <- get_idd_cache(idd_env)
                        fld_dt <- idd_env$field
                        cls_dt <- idd_env$class
                        u_crows <- idd_class_id_rows(idd_cache, cls_dt, u_cids)
                        u_num_flds <- .subset2(cls_dt, "num_fields")[u_crows]
                        cls_fidx[ci, ] <- .subset2(fld_exp, "field_index")
                    } else {
                        bad_nms <- character(0L)
                        for (k_nm in which) {
                            if (is.null(match_idd_field_rows(idd_env, cid, k_nm, underscore = TRUE, cache = idd_cache))) {
                                bad_nms <- c(bad_nms, k_nm)
                            }
                        }
                        bad_dt <- data.table(rleid = ci, class_name = u_cnms[[ci]], field_name = bad_nms)
                        abort_bad_field("name", bad_dt)
                    }
                } else {
                    cls_fidx[ci, ] <- .subset2(fld_dt, "field_index")[fr]
                }
            }
        } else {
            abort("'which' must be an integer vector of field indexes or a character vector of field names.")
        }

        # Map resolved field indexes to current idd_env$field rows (after any extensible expansion)
        cls_frows <- matrix(NA_integer_, nrow = n_ucls, ncol = n_w)
        for (ci in seq_len(n_ucls)) {
            cls_frows[ci, ] <- idd_field_rows(idd_cache, u_cids[[ci]], cls_fidx[ci, ])
        }

        # Single indexed slice for all objects
        val_rows <- idf_value_rows(idf_env, ids, cache = idf_cache)
        counts <- idf_value_counts(idf_env, ids, nomatch = 0L, cache = idf_cache)
        ends <- cumsum(counts)
        starts <- ends - counts + 1L

        v_fid_all <- .subset2(idf_val, "field_id")[val_rows]
        v_chr_all <- .subset2(idf_val, "value_chr")[val_rows]
        v_num_all <- .subset2(idf_val, "value_num")[val_rows]
        fld_fids <- .subset2(fld_dt, "field_id")
        fld_fidx <- .subset2(fld_dt, "field_index")

        obj_cls_pos <- if (n_ucls == 1L) rep.int(1L, n_obj) else collapse::fmatch(obj_cids, u_cids)
        total_out <- n_obj * n_w
        flat_frows <- integer(total_out)
        flat_chr <- rep.int(NA_character_, total_out)
        flat_num <- rep.int(NA_real_, total_out)

        # Fast path when all objects share a single class and values are dense 1..k
        if (n_ucls == 1L) {
            t_frows <- cls_frows[1L, ]
            t_fids <- fld_fids[t_frows]
            t_fidx <- fld_fidx[t_frows]
            flat_frows <- rep.int(t_frows, n_obj)
            for (k in seq_len(n_obj)) {
                cnt <- counts[[k]]
                if (!cnt) next
                s <- starts[[k]]
                e <- ends[[k]]
                seg_fids <- v_fid_all[s:e]
                m <- collapse::fmatch(t_fids, seg_fids)
                ok <- collapse::whichNA(m, invert = TRUE)
                if (length(ok)) {
                    off <- (k - 1L) * n_w
                    src_i <- s - 1L + m[ok]
                    flat_chr[off + ok] <- v_chr_all[src_i]
                    flat_num[off + ok] <- v_num_all[src_i]
                }
            }
        } else {
            for (k in seq_len(n_obj)) {
                t_frows <- cls_frows[obj_cls_pos[[k]], ]
                off <- (k - 1L) * n_w
                rng <- seq.int(off + 1L, off + n_w)
                flat_frows[rng] <- t_frows
                cnt <- counts[[k]]
                if (!cnt) next
                s <- starts[[k]]
                e <- ends[[k]]
                m <- collapse::fmatch(fld_fids[t_frows], v_fid_all[s:e])
                ok <- collapse::whichNA(m, invert = TRUE)
                if (length(ok)) {
                    src_i <- s - 1L + m[ok]
                    flat_chr[off + ok] <- v_chr_all[src_i]
                    flat_num[off + ok] <- v_num_all[src_i]
                }
            }
        }

        if (isTRUE(simplify)) {
            if (n_w == 1L && !isTRUE(all)) {
                return(stats::setNames(flat_chr, obj_names))
            }
            grp <- rep(seq_len(n_obj), each = n_w)
            res <- split(flat_chr, grp)
            setattr(res, "names", obj_names)
            return(res)
        }

        val_lst <- list(
            field_name = .subset2(fld_dt, "field_name")[flat_frows],
            value_chr = flat_chr,
            value_num = flat_num,
            type_enum = .subset2(fld_dt, "type_enum")[flat_frows]
        )
        if (isTRUE(unit)) {
            val_lst$units <- .subset2(fld_dt, "units")[flat_frows]
            val_lst$ip_units <- .subset2(fld_dt, "ip_units")[flat_frows]
        }
        flat_vals <- get_value_list(val_lst, unit = unit)
        res <- vector("list", n_obj)
        for (k in seq_len(n_obj)) {
            off <- (k - 1L) * n_w
            res[[k]] <- flat_vals[seq.int(off + 1L, off + n_w)]
        }
        setattr(res, "names", obj_names)
        return(res)
    }

    # which is NULL: return all existing (or all IDD) fields per object in one indexed slice
    val_rows <- idf_value_rows(idf_env, ids, cache = idf_cache)
    counts <- idf_value_counts(idf_env, ids, nomatch = 0L, cache = idf_cache)

    if (!isTRUE(all)) {
        flat_frows <- idd_field_id_rows(idd_cache, fld_dt, .subset2(idf_val, "field_id")[val_rows])
        flat_chr <- .subset2(idf_val, "value_chr")[val_rows]
        flat_num <- .subset2(idf_val, "value_num")[val_rows]
        out_counts <- counts
    } else {
        exp_fld <- expand_idd_fields(idd_env, obj_cids, counts, all = TRUE, cache = idd_cache)
        idd_cache <- get_idd_cache(idd_env)
        fld_dt <- idd_env$field
        out_counts <- exp_fld$acc_num
        slot_offset <- exp_fld$slot_offset
        flat_frows <- exp_fld$fld_rows
        total_n <- length(flat_frows)
        flat_chr <- rep.int(NA_character_, total_n)
        flat_num <- rep.int(NA_real_, total_n)
        if (length(val_rows)) {
            v_obj_idx <- rep.int(seq_len(n_obj), counts)
            v_frows <- idd_field_id_rows(idd_cache, fld_dt, .subset2(idf_val, "field_id")[val_rows])
            v_fidx <- .subset2(fld_dt, "field_index")[v_frows]
            keep <- collapse::whichv(v_fidx <= out_counts[v_obj_idx], TRUE)
            if (length(keep)) {
                pos <- slot_offset[v_obj_idx[keep]] + v_fidx[keep]
                flat_chr[pos] <- .subset2(idf_val, "value_chr")[val_rows[keep]]
                flat_num[pos] <- .subset2(idf_val, "value_num")[val_rows[keep]]
            }
        }
    }

    ends <- cumsum(out_counts)
    starts <- ends - out_counts + 1L

    if (isTRUE(simplify)) {
        res <- vector("list", n_obj)
        for (k in seq_len(n_obj)) {
            res[[k]] <- if (out_counts[[k]]) flat_chr[seq.int(starts[[k]], ends[[k]])] else character(0L)
        }
        setattr(res, "names", obj_names)
        return(res)
    }

    val_lst <- list(
        field_name = .subset2(fld_dt, "field_name")[flat_frows],
        value_chr = flat_chr,
        value_num = flat_num,
        type_enum = .subset2(fld_dt, "type_enum")[flat_frows]
    )
    if (isTRUE(unit)) {
        val_lst$units <- .subset2(fld_dt, "units")[flat_frows]
        val_lst$ip_units <- .subset2(fld_dt, "ip_units")[flat_frows]
    }
    flat_vals <- get_value_list(val_lst, unit = unit)
    res <- vector("list", n_obj)
    for (k in seq_len(n_obj)) {
        res[[k]] <- if (out_counts[[k]]) flat_vals[seq.int(starts[[k]], ends[[k]])] else stats::setNames(list(), character(0L))
    }
    setattr(res, "names", obj_names)
    res
}
# }}}
# idfobjects_set {{{
idfobjects_set <- function(self, private, ..., .default = TRUE, .empty = FALSE) {
    ids <- private$m_object_id
    if (!length(ids)) return(self)

    idfobjects_assert_alive(private, ids)

    lst <- list(...)
    if (length(lst) == 1L && is.list(lst[[1L]]) && !is.object(lst[[1L]]) && is.null(names(lst))) {
        lst <- lst[[1L]]
    }

    parent_priv <- get_priv_env(private$m_parent)
    res <- patch_idf_objects(
        parent_priv$idd_env(), parent_priv$idf_env(), ids, lst,
        .default = .default, .empty = .empty,
        allow_vector = TRUE, allow_comment = TRUE,
        strict_fallback = FALSE
    )

    if (length(res$modified)) {
        parent_priv$commit_idf_env(res, action = "modify")
    }

    self
}
# }}}
# idfobjects_dup {{{
idfobjects_dup <- function(self, private, name = NULL) {
    ids <- private$m_object_id
    if (!length(ids)) {
        return(IdfObjects$new(integer(), integer(), private$m_parent))
    }

    idfobjects_assert_alive(private, ids)
    if (!is.null(name)) {
        checkmate::assert_character(name, len = length(ids))
        new_nm <- stri_trim_both(name)
    } else {
        new_nm <- rep.int(NA_character_, length(ids))
    }

    parent_priv <- get_priv_env(private$m_parent)
    idd_env <- parent_priv$idd_env()
    idf_env <- parent_priv$idf_env()

    dt_obj <- get_idf_object(idd_env, idf_env, object = ids)
    set(dt_obj, NULL, "new_object_name", new_nm)

    dup <- dup_idf_object(idd_env, idf_env, dt_obj)
    parent_priv$commit_idf_env(dup, action = "add")

    idf_return_matched(private$m_parent, parent_priv, dup$modified)
}
# }}}
# idfobjects_rename {{{
idfobjects_rename <- function(self, private, name) {
    ids <- private$m_object_id
    if (!length(ids)) {
        if (!missing(name) && !is.function(name)) {
            checkmate::assert_character(name, len = 0L)
        }
        return(self)
    }

    idfobjects_assert_alive(private, ids)
    if (is.function(name)) {
        name <- name(idfobjects_object_name(self, private))
    }
    checkmate::assert_character(name, len = length(ids), any.missing = FALSE)

    parent_priv <- get_priv_env(private$m_parent)
    idd_env <- parent_priv$idd_env()
    idf_env <- parent_priv$idf_env()

    dt_obj <- get_idf_object(idd_env, idf_env, object = ids)
    set(dt_obj, NULL, "new_object_name", stri_trim_both(name))

    ren <- rename_idf_object(idd_env, idf_env, dt_obj)
    parent_priv$commit_idf_env(ren, action = "modify")

    self
}
# }}}
# idfobjects_del {{{
idfobjects_del <- function(self, private, .ref_by = FALSE, .ref_to = FALSE,
                           .recursive = FALSE, .force = FALSE) {
    ids <- private$m_object_id
    if (!length(ids)) return(invisible(self))

    idfobjects_assert_alive(private, ids)

    parent_priv <- get_priv_env(private$m_parent)
    idd_env <- parent_priv$idd_env()
    idf_env <- parent_priv$idf_env()

    dt_obj <- get_idf_object(idd_env, idf_env, object = ids)
    del <- del_idf_object(idd_env, idf_env, dt_obj,
        ref_to = .ref_to, ref_by = .ref_by, recursive = .recursive, force = .force)
    parent_priv$commit_idf_env(del, action = "del")

    invisible(self)
}
# }}}
# idfobjects_validate {{{
idfobjects_validate <- function(self, private, level = eplusr_option("validate_level")) {
    level <- level_checks(level)
    if (!length(private$m_object_id)) return(empty_validity())
    ids <- collapse::funique(private$m_object_id)
    obj <- get_idf_object(private$idd_env(), private$idf_env(), object = ids)
    val <- get_idf_value(private$idd_env(), private$idf_env(), object = ids)
    validate_on_level(private$idd_env(), private$idf_env(), obj, val, level)
}
# }}}
# idfobjects_is_valid {{{
idfobjects_is_valid <- function(self, private, level = eplusr_option("validate_level")) {
    count_check_error(idfobjects_validate(self, private, level)) == 0L
}
# }}}
# idfobjects_to_table {{{
idfobjects_to_table <- function(self, private, string_value = TRUE, unit = TRUE,
                                wide = FALSE, align = FALSE, all = FALSE,
                                group_ext = c("none", "group", "index"),
                                force = FALSE) {
    group_ext <- match.arg(group_ext)
    if (!length(private$m_object_id)) {
        if (wide) {
            return(data.table(id = integer(), name = character(), class = character()))
        }
        return(data.table(
            id = integer(), name = character(), class = character(),
            index = integer(), field = character(),
            value = if (string_value && group_ext == "none") character() else list()
        ))
    }
    get_idf_table(private$idd_env(), private$idf_env(), object = private$m_object_id,
        string_value = string_value, unit = unit, wide = wide, align = align,
        all = all, group_ext = group_ext, force = force)
}
# }}}
# idfobjects_to_string {{{
idfobjects_to_string <- function(self, private, comment = TRUE, header = FALSE,
                                 format = eplusr_option("save_format"),
                                 leading = 4L, sep_at = 29L, field = TRUE) {
    if (!length(private$m_object_id)) return(character())
    if (format == "asis") format <- private$log_env()$save_format
    get_idf_string(private$idd_env(), private$idf_env(), private$log_env()$order,
        object = private$m_object_id, comment = comment, header = header,
        format = format, leading = leading, sep_at = sep_at, field = field)
}
# }}}
# idfobjects_print {{{
idfobjects_print <- function(self, private, zoom = c("object", "field"),
                             order = TRUE, n = NULL) {
    zoom <- match.arg(zoom)
    checkmate::assert_flag(order)
    checkmate::assert_count(n, null.ok = TRUE)

    total <- length(private$m_object_id)
    target_id <- private$m_object_id
    if (!is.null(n) && n < total) target_id <- target_id[seq_len(n)]

    cli::cat_rule("EnergyPlus IDF Objects", line = 1)
    cli::cat_line(cli::ansi_strtrim(c(
        paste0(" ", cli::symbol$bullet, " Version: ", surround(private$m_parent$version())),
        paste0(" ", cli::symbol$bullet, " Objects: ", total)
    )))
    if (!length(target_id)) {
        if (!is.null(n) && n < total) {
            cli::cat_line()
            cli::cat_line(sprintf("... %i more object(s) not shown.", total - n))
        }
        return(invisible(self))
    }

    idd_env <- private$idd_env()
    idf_env <- private$idf_env()
    uniq_id <- collapse::funique(target_id)
    out <- character()

    if (zoom == "object") {
        brief <- FALSE
        nest <- !order
        component <- c("class", "object")

        obj_tbl <- idf_env$object
        m <- idf_object_rows(idf_env, uniq_id)
        m <- m[!is.na(m)]
        if (length(m)) {
            dt <- data.table(
                class_id = obj_tbl$class_id[m],
                object_id = obj_tbl$object_id[m],
                object_name = obj_tbl$object_name[m]
            )
            add_class_name(idd_env, dt)
            out <- unlist(format_objects(dt, component, brief = brief, nest = nest,
                order = nest)$out, use.names = FALSE)
        }
    } else {
        brief <- FALSE
        nest <- !order
        component <- c("class", "object", "value")

        idf_cache <- get_idf_cache(idf_env)
        dt <- idf_value_slice(idf_env, uniq_id, nomatch = 0L, cache = idf_cache)
        if (nrow(dt)) {
            obj_tbl <- idf_env$object
            m_obj <- idf_object_rows(idf_env, dt$object_id, cache = idf_cache)
            set(dt, NULL, "class_id", obj_tbl$class_id[m_obj])
            set(dt, NULL, "object_name", obj_tbl$object_name[m_obj])
            add_class_name(idd_env, dt)
            add_field_property(idd_env, dt, c("field_index", "field_name", "units", "ip_units", "type_enum"))
            out <- unlist(format_objects(dt, component, brief = brief, nest = nest,
                order = nest)$out, use.names = FALSE)
        }
    }

    if (length(out)) out <- out[-length(out)]
    if (length(out)) {
        cli::cat_line()
        cli::cat_line(cli::ansi_strtrim(out))
    }

    if (!is.null(n) && n < total) {
        cli::cat_line()
        cli::cat_line(sprintf("... %i more object(s) not shown.", total - n))
    }

    invisible(self)
}
# }}}

#' @export
# length.IdfObjects {{{
length.IdfObjects <- function(x) {
    .subset2(x, "length")()
}
# }}}

#' @export
# names.IdfObjects {{{
names.IdfObjects <- function(x) {
    .subset2(x, "object_name")()
}
# }}}

#' @export
# as.list.IdfObjects {{{
as.list.IdfObjects <- function(x, ...) {
    .subset2(x, "objects")()
}
# }}}

#' @export
# [.IdfObjects {{{
`[.IdfObjects` <- function(x, i, j, ...) {
    if (!missing(j)) stop("incorrect number of dimensions")
    if (missing(i)) return(.subset2(x, "slice")(seq_len(.subset2(x, "length")())))
    .subset2(x, "slice")(i)
}
# }}}

#' @export
# .DollarNames.IdfObjects {{{
.DollarNames.IdfObjects <- function(x, pattern = "") {
    nm <- .subset2(x, "object_name")()
    nm <- nm[!is.na(nm)]
    grep(pattern, unique(c(nm, ls(x))), value = TRUE)
}
# }}}

#' @export
# $.IdfObjects {{{
`$.IdfObjects` <- function(x, name) {
    if (!nzchar(name)) return(NULL)
    if (name %chin% ls(x, all.names = TRUE)) return(NextMethod())

    self <- get_self_env(x)
    private <- get_priv_env(x)

    pos <- idfobjects_match_single_name(self, private, name)
    if (is.na(pos)) return(NULL)

    id <- private$m_object_id[[pos]]
    idfobjects_assert_alive(private, id)
    private$m_last_lookup <- list(key = name, id = id)
    new_idf_objects(private$m_parent, id, private$m_class_id[[pos]])[[1L]]
}
# }}}

#' @export
# [[.IdfObjects {{{
`[[.IdfObjects` <- function(x, i) {
    if (length(i) != 1L) return(NextMethod())

    if (is.character(i)) {
        if (is.na(i) || !nzchar(i)) return(NULL)
        if (i %chin% ls(x, all.names = TRUE)) return(NextMethod())
        self <- get_self_env(x)
        private <- get_priv_env(x)
        pos <- idfobjects_match_single_name(self, private, i)
        if (is.na(pos)) return(NULL)
        id <- private$m_object_id[[pos]]
        idfobjects_assert_alive(private, id)
        private$m_last_lookup <- list(key = i, id = id)
        return(new_idf_objects(private$m_parent, id, private$m_class_id[[pos]])[[1L]])
    }

    if (is.numeric(i)) {
        return(idfobjects_object(get_self_env(x), get_priv_env(x), i))
    }

    NextMethod()
}
# }}}

#' @export
# $<-.IdfObjects {{{
`$<-.IdfObjects` <- function(x, name, value) {
    if (nzchar(name) && name %chin% ls(x, all.names = TRUE)) return(NextMethod())

    self <- get_self_env(x)
    private <- get_priv_env(x)

    pos <- if (nzchar(name)) idfobjects_match_single_name(self, private, name) else NA_integer_
    if (is_idfobject(value)) {
        val_priv <- get_priv_env(value)
        if (!is.na(pos)) {
            if (identical(private$m_object_id[[pos]], val_priv$m_object_id) &&
                identical(private$m_parent, val_priv$m_parent)) {
                return(invisible(x))
            }
        } else if (!is.null(private$m_last_lookup) &&
                   identical(private$m_last_lookup$key, name) &&
                   identical(private$m_last_lookup$id, val_priv$m_object_id) &&
                   identical(private$m_parent, val_priv$m_parent)) {
            private$m_last_lookup <- NULL
            return(invisible(x))
        }
    }

    abort("Cannot modify an IdfObjects collection in place.")
}
# }}}

#' @export
# [[<-.IdfObjects {{{
`[[<-.IdfObjects` <- function(x, i, value) {
    if (length(i) != 1L) abort("Cannot modify an IdfObjects collection in place.")

    if (is.character(i) && !is.na(i) && nzchar(i) && i %chin% ls(x, all.names = TRUE)) {
        return(NextMethod())
    }

    self <- get_self_env(x)
    private <- get_priv_env(x)

    pos <- NA_integer_
    if (is.character(i) && !is.na(i) && nzchar(i)) {
        pos <- idfobjects_match_single_name(self, private, i)
    } else if (is.numeric(i) && checkmate::test_count(i, positive = TRUE)) {
        ii <- as.integer(i)
        if (ii <= length(private$m_object_id)) pos <- ii
    }

    if (is_idfobject(value)) {
        val_priv <- get_priv_env(value)
        if (!is.na(pos)) {
            if (identical(private$m_object_id[[pos]], val_priv$m_object_id) &&
                identical(private$m_parent, val_priv$m_parent)) {
                return(invisible(x))
            }
        } else if (is.character(i) && !is.na(i) && nzchar(i) &&
                   !is.null(private$m_last_lookup) &&
                   identical(private$m_last_lookup$key, i) &&
                   identical(private$m_last_lookup$id, val_priv$m_object_id) &&
                   identical(private$m_parent, val_priv$m_parent)) {
            private$m_last_lookup <- NULL
            return(invisible(x))
        }
    }

    abort("Cannot modify an IdfObjects collection in place.")
}
# }}}

#' @export
# ==.IdfObjects {{{
`==.IdfObjects` <- function(e1, e2) {
    if (!is_idfobjects(e1) || !is_idfobjects(e2)) return(FALSE)
    p1 <- get_priv_env(e1)
    p2 <- get_priv_env(e2)
    identical(get_priv_env(p1$m_parent)$uuid(), get_priv_env(p2$m_parent)$uuid()) &&
        identical(p1$m_object_id, p2$m_object_id)
}
# }}}

#' @export
# !=.IdfObjects {{{
`!=.IdfObjects` <- function(e1, e2) {
    Negate(`==.IdfObjects`)(e1, e2)
}
# }}}

#' Format an IdfObjects Collection
#'
#' Format an [IdfObjects] collection into a single string in the same way as in
#' IDF Editor.
#'
#' @param x An [IdfObjects] object.
#' @param comment If `FALSE`, all comments will not be included. Default: `TRUE`.
#' @param header If `TRUE`, the IDF header will be included. Default: `FALSE`.
#' @param format Specific format used when formatting. For details, see
#'        \href{../../eplusr/html/Idf.html#method-save}{\code{Idf$save()}}.
#'        Default: `eplusr_option("save_format")`.
#' @param leading Leading spaces added to each field. Default: `4L`.
#' @param sep_at The character width to separate value string and field string.
#'        Default: `29L`, the same as IDF Editor.
#' @param field If `FALSE`, field names will not be included as comments.
#'        Default: `TRUE`.
#' @param ... Further arguments passed to or from other methods.
#' @return A single-length character vector.
#' @examples
#' \dontrun{
#' idf <- read_idf(system.file("extdata/1ZoneUncontrolled.idf", package = "eplusr"),
#'     idd = use_idd("8.8", download = "auto"))
#'
#' cat(format(idf$Material, leading = 0, sep_at = 10))
#' }
#' @export
#' @author Hongyuan Jia
# format.IdfObjects {{{
format.IdfObjects <- function(x, comment = TRUE, header = FALSE,
                              format = eplusr_option("save_format"),
                              leading = 4L, sep_at = 29L, field = TRUE, ...) {
    paste0(x$to_string(comment = comment, header = header, format = format,
        leading = leading, sep_at = sep_at, field = field), collapse = "\n")
}
# }}}

#' Coerce an IdfObjects Collection into a Character Vector
#'
#' Coerce an [IdfObjects] collection into a character vector in the same way as
#' in IDF Editor.
#'
#' @inheritParams format.IdfObjects
#' @return A character vector.
#' @examples
#' \dontrun{
#' idf <- read_idf(system.file("extdata/1ZoneUncontrolled.idf", package = "eplusr"),
#'     idd = use_idd("8.8", download = "auto"))
#'
#' as.character(idf$Material, leading = 0, sep_at = 10)
#' }
#' @export
#' @author Hongyuan Jia
# as.character.IdfObjects {{{
as.character.IdfObjects <- function(x, comment = TRUE, header = FALSE,
                                    format = eplusr_option("save_format"),
                                    leading = 4L, sep_at = 29L, field = TRUE, ...) {
    x$to_string(comment = comment, header = header, format = format,
        leading = leading, sep_at = sep_at, field = field)
}
# }}}

#' @export
# str.IdfObjects {{{
str.IdfObjects <- function(object, zoom = c("object", "field"), order = TRUE,
                           n = NULL, ...) {
    object$print(zoom = match.arg(zoom), order = order, n = n)
}
# }}}

#' @export
# print.IdfObjects {{{
print.IdfObjects <- function(x, zoom = c("object", "field"), order = TRUE,
                             n = NULL, ...) {
    x$print(zoom = match.arg(zoom), order = order, n = n)
}
# }}}

# vim: set fdm=marker:
