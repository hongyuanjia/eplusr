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
    cache <- get_idd_cache(idd_env)
    cls <- idd_env$class
    m <- idd_class_id_rows(cache, cls, cls_ids)
    if (cache$class_id_seq) {
        bad <- is.na(m) | m < 1L | m > cache$n_class
        if (any(bad)) m[bad] <- NA_integer_
    }
    .subset2(cls, "class_name")[m]
}
# }}}
# idfobjects_group_name {{{
idfobjects_group_name <- function(self, private) {
    cls_ids <- private$m_class_id
    if (!length(cls_ids)) return(character())
    idd_env <- private$idd_env()
    cache <- get_idd_cache(idd_env)
    cls <- idd_env$class
    m_cls <- idd_class_id_rows(cache, cls, cls_ids)
    if (cache$class_id_seq) {
        bad <- is.na(m_cls) | m_cls < 1L | m_cls > cache$n_class
        if (any(bad)) m_cls[bad] <- NA_integer_
    }
    grp_ids <- .subset2(cls, "group_id")[m_cls]
    m_grp <- collapse::fmatch(grp_ids, .subset2(idd_env$group, "group_id"))
    .subset2(idd_env$group, "group_name")[m_grp]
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
        nm <- idfobjects_object_name(self, private)
        pos <- chmatch(which, nm)
        if (anyNA(pos)) abort(paste0("Unknown object name: ", surround(which[is.na(pos)][[1L]]), "."))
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

    nm <- idfobjects_object_name(self, private)
    pos <- chmatch(name, nm)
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
        nm <- idfobjects_object_name(self, private)
        pos <- chmatch(i, nm)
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

    pos <- if (nzchar(name)) chmatch(name, idfobjects_object_name(self, private)) else NA_integer_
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
        pos <- chmatch(i, idfobjects_object_name(self, private))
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
