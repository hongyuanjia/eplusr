#' @importFrom cli cat_bullet cat_line cat_rule rule symbol
#' @importFrom checkmate assert assert_names assert_string assert_data_frame
#' @importFrom checkmate assert_count assert_character assert_subset
#' @importFrom checkmate test_integerish check_integerish test_character
#' @importFrom checkmate qassert qassertr qtestr
#' @importFrom collapse "%iin%"
#' @importFrom data.table copy data.table dcast rbindlist transpose
#' @importFrom data.table setattr setcolorder setnames setorder setorderv
#' @importFrom stringi stri_locate_first_regex stri_replace_first_regex "stri_sub<-"
#' @importFrom stringi stri_subset_regex stri_match_first_regex stri_rand_strings
#' @include impl-idd.R
NULL

# OBJECT
# idf_match_object_by_key {{{
idf_match_object_by_key <- function(
    obj_dt,
    col_vec,
    key_dt,
    key_col,
    err_col = key_col
) {
    keys <- .subset2(key_dt, key_col)
    matched <- if (nrow(obj_dt) && length(keys)) {
        idf_unsorted_match_rows(col_vec, keys)
    } else {
        NULL
    }
    if (is.null(matched)) {
        check_bad_key(
            set(copy(key_dt), NULL, "check", NA_integer_),
            "check",
            err_col
        )
    }
    m <- matched$m
    if (anyNA(m)) {
        check_bad_key(set(copy(key_dt), NULL, "check", m), "check", err_col)
    }
    counts <- matched$g$group.sizes[m]
    rows <- unlist(matched$grp_rows[m], use.names = FALSE)
    list(obj = collapse::ss(obj_dt, rows, check = FALSE), counts = counts)
}
# }}}
# get_idf_object {{{
#' Get object data
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param class An integer vector of valid class indexes or a character vector
#'        of valid class names. Default: `NULL`.
#' @param object An integer vector of valid object IDs or a character vector
#'        of valid object names. Default: `NULL`.
#' @param property A character vector of column names in class table to return.
#' @param underscore If `TRUE`, input class name will be converted into
#'        underscore style name first and column `class_name_us` will be used
#'        for matching. Default: `FALSE`.
#' @param ignore_case If `TRUE`, input object name will be converted into lower
#'        case and column `object_name_lower` will be used for matching.
#'        converted into underscore style name first and column `class_name_us`
#'        and `field_name_us` will be used for matching. Default: `FALSE`.
#'
#' @return A data.table.
#'
#' @keywords internal
#' @export
get_idf_object <- function(
    idd_env,
    idf_env,
    class = NULL,
    object = NULL,
    property = NULL,
    underscore = FALSE,
    ignore_case = FALSE
) {
    normalize_idd_class_name_us(idd_env)

    # if no object is specified
    if (is.null(object)) {
        # if no class is specified
        if (is.null(class)) {
            obj <- add_class_name(idd_env, copy(idf_env$object))
            if (!is.null(property)) {
                obj <- add_class_property(idd_env, obj, property)
            }
            # add rleid
            add_rleid(obj)
            # if class is specified
        } else {
            cls_in <- recognize_input(class, "class", underscore)
            col_on <- names(cls_in)[[1L]]
            col_key <- col_on
            if (col_on == "class_id") {
                cls_in <- add_class_name(idd_env, cls_in)
            } else {
                cls_res <- get_idd_class(
                    idd_env,
                    class,
                    underscore = underscore
                )
                cls_in <- data.table(
                    class_id = cls_res$class_id,
                    rleid = cls_res$rleid,
                    class_name = cls_res$class_name,
                    original = cls_in$original
                )
            }

            obj_dt <- idf_env$object
            matched <- idf_match_object_by_key(
                obj_dt,
                .subset2(obj_dt, "class_id"),
                cls_in,
                "class_id",
                col_key
            )
            obj <- matched$obj
            counts <- matched$counts
            set(
                obj,
                NULL,
                c("rleid", "class_name"),
                list(
                    rep.int(.subset2(cls_in, "rleid"), counts),
                    rep.int(.subset2(cls_in, "class_name"), counts)
                )
            )

            if (!is.null(property)) {
                obj <- add_class_property(idd_env, obj, property)
            }
        }
        # if object is specified
    } else {
        obj_in <- recognize_input(object, "object", lower = ignore_case)
        obj_in <- del_redundant_cols(idf_env$object, obj_in)
        col_on <- names(obj_in)[[1L]]
        obj_dt <- idf_env$object

        # if no class is specified
        if (is.null(class)) {
            if (col_on == "object_id") {
                rows <- idf_object_rows(idf_env, .subset2(obj_in, "object_id"))
                if (anyNA(rows)) {
                    check_bad_key(
                        set(copy(obj_in), NULL, "check", rows),
                        "check",
                        col_on
                    )
                }
                obj <- collapse::ss(obj_dt, rows, check = FALSE)
                set(obj, NULL, "rleid", .subset2(obj_in, "rleid"))
            } else {
                matched <- idf_match_object_by_key(
                    obj_dt,
                    .subset2(obj_dt, col_on),
                    obj_in,
                    col_on
                )
                obj <- matched$obj
                set(
                    obj,
                    NULL,
                    "rleid",
                    rep.int(.subset2(obj_in, "rleid"), matched$counts)
                )
            }
            obj <- add_class_name(idd_env, obj)
            # add property if necessary
            if (!is.null(property)) {
                obj <- add_class_property(idd_env, obj, property)
            }
            # if class is specified
        } else {
            set(obj_in, NULL, "original", NULL)
            cls_in <- get_idd_class(
                idd_env,
                class,
                property = property,
                underscore = underscore
            )
            drop_cls <- if ("group_id" %chin% property) {
                "rleid"
            } else {
                c("group_id", "rleid")
            }
            set(cls_in, NULL, intersect(names(cls_in), drop_cls), NULL)

            # if only one class is specified, recycle
            if (nrow(cls_in) == 1L) {
                cls_in <- collapse::ss(
                    cls_in,
                    rep.int(1L, nrow(obj_in)),
                    check = FALSE
                )
            }
            assert_same_len(cls_in, obj_in, .var.name = "class and object")

            extra_cols <- setdiff(names(cls_in), "class_id")
            if (col_on == "object_id") {
                rows <- idf_object_rows(idf_env, .subset2(obj_in, "object_id"))
                bad <- is.na(rows) |
                    (.subset2(obj_dt, "class_id")[rows] !=
                        .subset2(cls_in, "class_id"))
                if (any(bad)) {
                    chk <- copy(obj_in)
                    set(chk, NULL, "ind", ifelse(bad, NA_integer_, 0L))
                    check_bad_key(
                        chk,
                        "ind",
                        col_on,
                        sprintf("in Class '%s'", .subset2(cls_in, "class_name"))
                    )
                }
                obj <- collapse::ss(obj_dt, rows, check = FALSE)
                set(obj, NULL, "rleid", .subset2(obj_in, "rleid"))
                if (length(extra_cols)) {
                    set(
                        obj,
                        NULL,
                        extra_cols,
                        lapply(extra_cols, function(col) .subset2(cls_in, col))
                    )
                }
            } else {
                cls_ids <- .subset2(cls_in, "class_id")
                hit <- if (nrow(obj_dt) && length(cls_ids)) {
                    .subset2(obj_dt, "class_id") %iin% cls_ids
                } else {
                    integer(0L)
                }
                if (!length(hit)) {
                    chk <- copy(obj_in)
                    set(chk, NULL, "ind", NA_integer_)
                    check_bad_key(
                        chk,
                        "ind",
                        col_on,
                        sprintf("in Class '%s'", .subset2(cls_in, "class_name"))
                    )
                }
                g <- collapse::GRP(
                    list(
                        .subset2(obj_dt, "class_id")[hit],
                        .subset2(obj_dt, col_on)[hit]
                    ),
                    sort = FALSE,
                    return.groups = TRUE,
                    return.order = FALSE
                )
                grp_rows <- collapse::gsplit(hit, g)
                m <- collapse::fmatch(
                    list(cls_ids, .subset2(obj_in, col_on)),
                    g$groups,
                    overid = 2L
                )
                if (anyNA(m)) {
                    chk <- copy(obj_in)
                    set(chk, NULL, "ind", m)
                    check_bad_key(
                        chk,
                        "ind",
                        col_on,
                        sprintf("in Class '%s'", .subset2(cls_in, "class_name"))
                    )
                }
                counts <- g$group.sizes[m]
                rows <- unlist(grp_rows[m], use.names = FALSE)
                obj <- collapse::ss(obj_dt, rows, check = FALSE)
                set(
                    obj,
                    NULL,
                    "rleid",
                    rep.int(.subset2(obj_in, "rleid"), counts)
                )
                if (length(extra_cols)) {
                    set(
                        obj,
                        NULL,
                        extra_cols,
                        lapply(extra_cols, function(col) {
                            rep.int(.subset2(cls_in, col), counts)
                        })
                    )
                }
            }
        }

        # stop if there are objects that have the same name {{{
        if (!test_same_len(obj, object)) {
            g_rl <- collapse::GRP(
                .subset2(obj, "rleid"),
                sort = FALSE,
                return.groups = TRUE,
                return.order = FALSE
            )
            mult_rleid <- grp_group_values(g_rl)[g_rl$group.sizes > 1L]
            mult <- collapse::ss(
                obj,
                .subset2(obj, "rleid") %iin% mult_rleid,
                check = FALSE
            )

            set(
                mult,
                NULL,
                "object",
                get_object_info(
                    mult,
                    c("id", "class"),
                    numbered = FALSE,
                    prefix = ""
                )
            )

            m <- mult[,
                list(
                    m = paste(
                        "Name",
                        surround(object_name[1L]),
                        "matches",
                        collapse_chr(object, NULL)
                    )
                ),
                by = c("rleid", "object_name_lower")
            ][, m := paste0(" #", rpad(rleid), "| ", m)]$m

            abort(
                paste0(
                    "Input object name matched multiple results. Please use object ID instead:\n",
                    paste0(m, collapse = "\n")
                ),
                "multi_match_by_name"
            )
        }
        # }}}
    }

    setcolorder(
        obj,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "object_name_lower",
            "comment"
        )
    )
    obj
}
# }}}
# add_idf_object_rank {{{
add_idf_object_rank <- function(dt_object, dt_order = NULL) {
    obj_ids <- .subset2(dt_object, "object_id")
    if (is.null(dt_order)) {
        set(dt_object, NULL, "object_rank", obj_ids)
        return(dt_object)
    }

    if (inherits(dt_order, "idf_order")) {
        if (is.null(dt_order$object_rank) && isTRUE(dt_order$id_seq)) {
            set(dt_object, NULL, "object_rank", obj_ids)
            return(dt_object)
        }
        pos <- idf_order_lookup_pos(dt_order, obj_ids)
        rank <- if (is.null(dt_order$object_rank)) {
            pos
        } else {
            dt_order$object_rank[pos]
        }
        na_idx <- collapse::whichNA(rank)
        if (length(na_idx)) {
            rank[na_idx] <- obj_ids[na_idx]
        }
        set(dt_object, NULL, "object_rank", rank)
        return(dt_object)
    }

    ord_rank <- if (has_names(dt_order, "object_rank")) {
        .subset2(dt_order, "object_rank")
    } else {
        seq_len(nrow(dt_order))
    }

    m <- collapse::fmatch(obj_ids, .subset2(dt_order, "object_id"))
    rank <- ord_rank[m]
    na_idx <- collapse::whichNA(rank)
    if (length(na_idx)) {
        rank[na_idx] <- obj_ids[na_idx]
    }
    set(dt_object, NULL, "object_rank", rank)
    dt_object
}
# }}}
# get_idf_object_id {{{
get_idf_object_id <- function(
    idd_env,
    idf_env,
    class = NULL,
    simplify = FALSE,
    dt_order = NULL
) {
    obj <- get_idf_object(idd_env, idf_env, class)

    add_idf_object_rank(obj, dt_order)
    if (is.null(class)) {
        if (simplify) {
            setorderv(obj, c("object_rank", "object_id"))
        } else {
            setorderv(obj, c("class_id", "object_rank", "object_id"))
        }
    } else {
        setorderv(obj, c("rleid", "object_rank", "object_id"))
    }

    if (simplify) {
        return(obj$object_id)
    }

    obj <- add_class_name(idd_env, obj)

    if (is.null(class)) {
        col_by <- "class_id"
        nm <- unique(obj$class_name)
    } else {
        col_by <- "rleid"
        nm <- unique(obj[, .SD, .SDcols = c("rleid", "class_name")])$class_name
    }

    res <- lapply(split(obj, by = col_by, keep.by = FALSE), `[[`, "object_id")
    setattr(res, "names", nm)
    res
}
# }}}
# get_idf_object_name {{{
get_idf_object_name <- function(
    idd_env,
    idf_env,
    class = NULL,
    simplify = FALSE,
    lower = FALSE,
    dt_order = NULL
) {
    obj <- get_idf_object(idd_env, idf_env, class)
    col <- if (lower) "object_name_lower" else "object_name"

    add_idf_object_rank(obj, dt_order)
    if (is.null(class)) {
        if (simplify) {
            setorderv(obj, c("object_rank", "object_id"))
        } else {
            setorderv(obj, c("class_id", "object_rank", "object_id"))
        }
    } else {
        setorderv(obj, c("rleid", "object_rank", "object_id"))
    }

    if (simplify) {
        return(obj[[col]])
    }

    obj <- add_class_name(idd_env, obj)

    if (is.null(class)) {
        col_by <- "class_id"
        nm <- unique(obj$class_name)
    } else {
        col_by <- "rleid"
        nm <- unique(obj[, .SD, .SDcols = c("rleid", "class_name")])$class_name
    }

    res <- lapply(split(obj, by = col_by, keep.by = FALSE), `[[`, col)
    setattr(res, "names", nm)
    res
}
# }}}
# get_idf_object_num {{{
get_idf_object_num <- function(idd_env, idf_env, class = NULL) {
    if (is.null(class)) {
        return(nrow(idf_env$object))
    }

    cls_ids <- get_idd_class(idd_env, class)$class_id
    obj_cids <- .subset2(idf_env$object, "class_id")
    if (!length(obj_cids)) {
        return(integer(length(cls_ids)))
    }
    g <- collapse::GRP(
        obj_cids,
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    m <- collapse::fmatch(cls_ids, grp_group_values(g))
    out <- g$group.sizes[m]
    out[is.na(out)] <- 0L
    out
}
# }}}
# get_object_info {{{
#' Format object information string
#'
#' @param dt_object A [data.table::data.table()] of object data
#' @param component A character vector specifying what information to be
#'        formatted. Should be a subset of `"id"`, `"name"` and `"class"`.
#'        Defaults are all of them.
#' @param by_class If `TRUE`, multiple objects in the same class will be
#'        concatenated. Default: `FALSE`.
#' @param numbered If `TRUE`, a index number will be prepended. If `rleid`
#'        column exists in `dt_object`, its values will be used as the index
#'        numbers.
#' @param collapse A single string used to collapse the results into a single
#'        string. Default: `NULL`.
#' @param prefix A character vector used to add at the beginning of object
#'        information. Default: `NULL`.
#' @param name_prefix If `TRUE`, Default: `TRUE`.
#'
#' @return A character vector of the same length as the row number of input
#' `dt_object` if `collapse` is `NULL`. Otherwise a single string.
#'
#' @keywords internal
#' @export
get_object_info <- function(
    dt_object,
    component = c("id", "name", "class"),
    by_class = FALSE,
    numbered = TRUE,
    collapse = NULL,
    prefix = NULL,
    name_prefix = TRUE
) {
    assert_subset(component, c("id", "name", "class"))

    if (is.null(prefix)) {
        key_obj <- "Object"
        key_cls <- "Class"
    } else {
        key_obj <- "object"
        key_cls <- "class"
    }

    order_id <- match("id", component, nomatch = 0L)
    order_nm <- match("name", component, nomatch = 0L)
    order_cls <- match("class", component, nomatch = 0L)

    mes <- NULL
    # if ID is required
    if (order_id != 0L) {
        mes_id <- dt_object[,
            ifelse(
                object_id < 0L,
                paste0("Input #", lpad(-object_id, "0")),
                paste0("ID [", lpad(object_id, "0"), "]")
            )
        ]
        mes <- mes_id
    }

    # if name is required
    if (order_nm != 0L) {
        mes_nm <- dt_object[, {
            if (name_prefix) {
                mes <- paste0("name ", surround(object_name))
            } else {
                mes <- surround(object_name)
            }
            mes[is.na(object_name)] <- ""
            mes
        }]
        # if name comes after ID
        if (order_nm > order_id) {
            # if ID is not required
            if (order_id == 0L) {
                mes <- mes_nm
                # if ID is required
            } else {
                # surround name with parenthesis
                mes_nm[!stri_isempty(mes_nm)] <- paste0(
                    " (",
                    mes_nm[!stri_isempty(mes_nm)],
                    ")"
                )
                mes <- paste0(mes, mes_nm)
            }
            # if name comes before ID
        } else {
            # surround ID with parenthesis
            mes <- paste0(mes_nm, "(", mes, ")")
        }
    }

    # If class is required
    if (order_cls != 0L) {
        # If none of ID or name is required
        if (is.null(mes)) {
            mes <- dt_object[, paste(key_cls, surround(class_name))]
        } else {
            set(dt_object, NULL, "mes_object", mes)
            if (by_class) {
                mes <- dt_object[,
                    {
                        paste0(
                            key_obj,
                            " ",
                            collapse_chr(mes_object, NULL),
                            " in class ",
                            surround(class_name[1L])
                        )
                    },
                    by = class_name
                ]$V1
            } else {
                mes <- dt_object[, {
                    paste0(
                        key_obj,
                        " ",
                        mes_object,
                        " in class ",
                        surround(class_name)
                    )
                }]
            }
            set(dt_object, NULL, "mes_object", NULL)
        }
    } else {
        if (!is.null(mes)) {
            mes <- paste0(key_obj, " ", mes)
        }
    }

    mes <- paste0(prefix, mes)

    if (numbered) {
        if (has_names(dt_object, "rleid")) {
            if (by_class) {
                num <- paste0(
                    " #",
                    lpad(dt_object[, unique(rleid), by = class_name]$V1, "0"),
                    "| "
                )
            } else {
                num <- paste0(" #", lpad(dt_object$rleid, "0"), "| ")
            }
        } else {
            num <- paste0(" #", lpad(seq_along(mes), "0"), "| ")
        }
        mes <- paste0(num, mes)
    }

    paste0(mes, collapse = collapse)
}
# }}}
# init_idf_object {{{
#' Initialize object data
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param class An integer vector of valid class indexes or a character vector
#'        of valid class names. Default: `NULL`.
#' @param property A character vector of column names in class table to return.
#' @param underscore If `TRUE`, input class name will be converted into
#'        underscore style name first and column `class_name_us` will be used
#'        for matching. Default: `FALSE`.
#' @param id If `TRUE`, new object IDs will be added in column `object_id` based
#'        on current existing objects found in `idf_env`. Default: `TRUE`.
#' @param name If `TRUE`, column `object_name` and `object_name_lower` will be
#'        filled using [make_idf_object_name()]. Default: `TRUE`.
#'
#' @return A [data.table::data.table()]
#'
#' @keywords internal
#' @export
init_idf_object <- function(
    idd_env,
    idf_env,
    class,
    property = NULL,
    underscore = FALSE,
    id = TRUE,
    name = TRUE
) {
    obj <- get_idd_class(
        idd_env,
        class,
        underscore = underscore,
        property = property
    )
    set(
        obj,
        NULL,
        c("object_name", "object_name_lower", "comment"),
        list(NA_character_, NA_character_, list())
    )

    id <- if (id) {
        if (NROW(idf_env$object)) {
            obj$rleid + max(idf_env$object$object_id)
        } else {
            obj$rleid
        }
    } else {
        NA_integer_
    }

    set(obj, NULL, "object_id", id)

    if (name) {
        obj <- make_idf_object_name(
            idd_env,
            idf_env,
            obj,
            use_old = FALSE,
            keep_na = FALSE,
            include_ori = TRUE
        )
        set(obj, NULL, c("object_name", "object_name_lower"), NULL)
        setnames(
            obj,
            c("new_object_name", "new_object_name_lower"),
            c("object_name", "object_name_lower")
        )
    }

    setcolorder(
        obj,
        c(
            setdiff(
                names(obj),
                c("object_id", "object_name", "object_name_lower", "comment")
            ),
            c("object_id", "object_name", "object_name_lower", "comment")
        )
    )
}
# }}}
# make_idf_object_name {{{
#' Initialize object data
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param dt_object A [data.table::data.table()] containing object data.
#' @param use_old If `TRUE`, new object names are based on the original object
#'        names in column `object_name`. If `FALSE`, new object names are
#'        created based on the class name it belongs to. Default: `TRUE`.
#' @param prefix_col An character vector of column names in input `dt_object`
#'        whose values will be combined together as the prefix of the new object
#'        names. Default: `NULL`.
#' @param prefix_sep A single string specifying the separation character among
#'        prefix columns. Default: `NULL`.
#' @param keep_na If `TRUE`, new object names will be `NA` if the original
#'        object names in column `object_name` are `NA`s. Default: `TRUE`.
#' @param include_ori If `TRUE`, make sure new object names are not the same as
#'        the original object names in the `object_name` column. Default: `FALSE`.
#'
#' @return A [data.table::data.table()]
#'
#' @keywords internal
#' @export
make_idf_object_name <- function(
    idd_env,
    idf_env,
    dt_object,
    use_old = TRUE,
    prefix_col = NULL,
    prefix_sep = " ",
    keep_na = TRUE,
    include_ori = FALSE
) {
    add_hasname <- FALSE
    if (!has_names(dt_object, "has_name")) {
        add_class_property(idd_env, dt_object, "has_name")
        add_hasname <- TRUE
    }

    if (!has_names(dt_object, "new_object_name")) {
        set(dt_object, NULL, "new_object_name", NA_character_)
    }

    if (!has_names(dt_object, "new_object_name_lower")) {
        set(
            dt_object,
            NULL,
            "new_object_name_lower",
            stri_trans_tolower(dt_object[["new_object_name"]])
        )
    }

    # sep objects with/without name attr
    can_nm <- dt_object$has_name
    dt_obj_nm <- dt_object[which(can_nm)]
    dt_obj_no <- dt_object[which(!can_nm)]

    # stop if trying to assign names to objects that do not have name attribute
    if (any(!is.na(dt_obj_no$new_object_name))) {
        invld <- dt_obj_no[!is.na(new_object_name)]
        abort(
            paste0(
                "Object in class that does not have name attribute cannot be renamed. Invalid input:\n",
                get_object_info(invld, numbered = TRUE, collapse = "\n")
            ),
            "cannot_name"
        )
    }

    # check duplications in new names
    if (nrow(dt_obj_nm) > 1L) {
        ok_nm <- collapse::whichNA(
            .subset2(dt_obj_nm, "new_object_name_lower"),
            invert = TRUE
        )
        if (
            length(ok_nm) > 1L &&
                collapse::any_duplicated(list(
                    .subset2(dt_obj_nm, "class_id")[ok_nm],
                    .subset2(dt_obj_nm, "new_object_name_lower")[ok_nm]
                ))
        ) {
            dt_non_na <- collapse::ss(dt_obj_nm, ok_nm, check = FALSE)
            invld <- duplicated(
                dt_non_na,
                by = c("class_id", "new_object_name_lower")
            )
            abort(
                paste0(
                    "Input new object names cannot contain duplications. Duplicated names:\n",
                    paste0(
                        dt_non_na[
                            invld,
                            sprintf(
                                " #%s| '%s'",
                                lpad(rleid, "0"),
                                new_object_name
                            )
                        ],
                        collapse = "\n"
                    )
                ),
                "duplicated_name"
            )
        }
    }

    idf_obj <- idf_env$object
    idf_cache <- get_idf_cache(idf_env)

    # auto-generate object names if necessary
    autoname <- is.na(.subset2(dt_obj_nm, "new_object_name"))
    dt_obj_nm_auto <- dt_obj_nm[which(autoname)]
    dt_obj_nm_input <- dt_obj_nm[which(!autoname)]

    # check if input new names are the same as existing ones via O(1) obj_name_env
    if (nrow(dt_obj_nm_input) && nrow(idf_obj)) {
        in_nms <- .subset2(dt_obj_nm_input, "new_object_name_lower")
        in_cids <- .subset2(dt_obj_nm_input, "class_id")
        obj_cids <- .subset2(idf_obj, "class_id")
        obj_nms_lwr <- .subset2(idf_obj, "object_name_lower")
        env <- get_idf_obj_name_index(idf_env, cache = idf_cache)

        hit_in <- integer(0L)
        hit_row <- integer(0L)
        n_in <- length(in_nms)
        if (n_in == 1L) {
            nm1 <- in_nms[[1L]]
            if (!is.na(nm1) && nzchar(nm1)) {
                r <- get0(nm1, envir = env, inherits = FALSE, ifnotfound = 0L)
                if (r > 0L) {
                    if (obj_cids[[r]] == in_cids[[1L]]) {
                        hit_in <- 1L
                        hit_row <- r
                    }
                } else if (r == -1L) {
                    cand <- collapse::whichv(obj_nms_lwr, nm1)
                    cand <- cand[collapse::whichv(
                        obj_cids[cand],
                        in_cids[[1L]]
                    )]
                    if (length(cand)) {
                        hit_in <- rep.int(1L, length(cand))
                        hit_row <- cand
                    }
                }
            }
        } else {
            ok_in <- which(!is.na(in_nms) & nzchar(in_nms))
            if (length(ok_in)) {
                got <- unlist(
                    mget(
                        in_nms[ok_in],
                        envir = env,
                        inherits = FALSE,
                        ifnotfound = 0L
                    ),
                    use.names = FALSE
                )
                w_pos <- collapse::whichv(got > 0L, TRUE)
                if (length(w_pos)) {
                    ii <- ok_in[w_pos]
                    rr <- got[w_pos]
                    same_c <- collapse::whichv(
                        obj_cids[rr] == in_cids[ii],
                        TRUE
                    )
                    if (length(same_c)) {
                        hit_in <- ii[same_c]
                        hit_row <- rr[same_c]
                    }
                }
                w_dup <- collapse::whichv(got, -1L)
                if (length(w_dup)) {
                    for (k in w_dup) {
                        ii <- ok_in[[k]]
                        cand <- collapse::whichv(obj_nms_lwr, in_nms[[ii]])
                        cand <- cand[collapse::whichv(
                            obj_cids[cand],
                            in_cids[[ii]]
                        )]
                        if (length(cand)) {
                            hit_in <- c(hit_in, rep.int(ii, length(cand)))
                            hit_row <- c(hit_row, cand)
                        }
                    }
                }
            }
        }

        if (length(hit_in)) {
            if (length(hit_in) > 1L) {
                ord <- collapse::radixorder(hit_in)
                hit_in <- hit_in[ord]
                hit_row <- hit_row[ord]
            }
            invld <- data.table(
                rleid = .subset2(dt_obj_nm_input, "rleid")[hit_in],
                class_id = obj_cids[hit_row],
                class_name = .subset2(dt_obj_nm_input, "class_name")[hit_in],
                object_id = .subset2(idf_obj, "object_id")[hit_row],
                object_name = .subset2(idf_obj, "object_name")[hit_row],
                new_object_name = .subset2(dt_obj_nm_input, "new_object_name")[
                    hit_in
                ]
            )
            obj <- get_object_info(invld, numbered = FALSE)
            abort(
                paste0(
                    "Input new object names cannot be the same as existing object. Conflicting object names:\n",
                    paste0(
                        sprintf(
                            " #%s| '%s' --> %s",
                            lpad(invld$rleid),
                            invld$new_object_name,
                            obj
                        ),
                        collapse = "\n"
                    )
                ),
                "conflict_name"
            )
        }
    }

    # auto generate names and append integer suffix for auto-names if necessary
    if (nrow(dt_obj_nm_auto)) {
        # extract component names from class names
        if (!use_old) {
            set(
                dt_obj_nm_auto,
                NULL,
                "new_object_name",
                get_class_component_name(dt_obj_nm_auto$class_name)
            )

            if (!is.null(prefix_col)) {
                dt_obj_nm_auto[,
                    new_object_name := do.call(paste, c(.SD, sep = prefix_sep)),
                    .SDcols = c(prefix_col, "new_object_name")
                ]
            }
            # use the original object name if possible
        } else {
            dt_obj_nm_auto[,
                "new_object_name" := {
                    # fill missing object name with extracted component name
                    # from class name
                    if (!keep_na) {
                        object_name[is.na(
                            object_name
                        )] <- get_class_component_name(class_name[is.na(
                            object_name
                        )])
                    }
                    object_name
                }
            ]

            if (!is.null(prefix_col)) {
                if (keep_na) {
                    dt_obj_nm_auto[
                        !J(NA_character_),
                        on = "object_name",
                        new_object_name := do.call(
                            paste,
                            c(.SD, sep = prefix_sep)
                        ),
                        .SDcols = c(prefix_col, "new_object_name")
                    ]
                } else {
                    dt_obj_nm_auto[,
                        new_object_name := do.call(
                            paste,
                            c(.SD, sep = prefix_sep)
                        ),
                        .SDcols = c(prefix_col, "new_object_name")
                    ]
                }
            }
        }

        set(
            dt_obj_nm_auto,
            NULL,
            "new_object_name_lower",
            stri_trans_tolower(dt_obj_nm_auto$new_object_name)
        )

        # get all names in existing objects for target classes without full-table forderv
        u_cids <- collapse::funique(.subset2(dt_obj_nm_auto, "class_id"))
        obj_cids <- .subset2(idf_obj, "class_id")
        hit_c <- if (!nrow(idf_obj)) {
            integer(0L)
        } else if (length(u_cids) == 1L) {
            collapse::whichv(obj_cids, u_cids)
        } else {
            obj_cids %iin% u_cids
        }
        if (length(hit_c)) {
            nm_ok <- collapse::whichNA(
                .subset2(idf_obj, "object_name")[hit_c],
                invert = TRUE
            )
            hit_c <- hit_c[nm_ok]
        }
        if (length(hit_c)) {
            c_sub <- obj_cids[hit_c]
            n_sub <- .subset2(idf_obj, "object_name_lower")[hit_c]
            g_c <- collapse::GRP(
                c_sub,
                sort = FALSE,
                return.groups = TRUE,
                return.order = FALSE
            )
            dt_nm <- data.table(
                class_id = grp_group_values(g_c),
                all_name_lower = collapse::gsplit(n_sub, g_c)
            )
        } else {
            dt_nm <- data.table(class_id = integer(0L), all_name_lower = list())
        }

        if (nrow(dt_obj_nm_input)) {
            # NOTE:
            # (a) When include_ori is FALSE, old object name should be excluded while
            #     the new names should be included
            # (b) Otherwise, both old object names and new names should be
            #     considered

            # user specified new names and original names
            inclu <- dt_obj_nm_input[
                J(u_cids),
                on = "class_id",
                nomatch = 0L,
                .SD,
                .SDcols = c(
                    "class_id",
                    "object_name_lower",
                    "new_object_name_lower"
                )
            ]

            if (nrow(inclu) && nrow(dt_nm)) {
                if (include_ori) {
                    dt_nm[
                        inclu,
                        on = "class_id",
                        by = .EACHI,
                        all_name_lower := {
                            list(list(c(
                                all_name_lower[[1L]],
                                i.new_object_name_lower
                            )))
                        }
                    ]
                } else {
                    dt_nm[
                        inclu,
                        on = "class_id",
                        by = .EACHI,
                        all_name_lower := {
                            list(list(c(
                                setdiff(
                                    all_name_lower[[1L]],
                                    i.object_name_lower
                                ),
                                i.new_object_name_lower
                            )))
                        }
                    ]
                }
            }
        }

        add_joined_cols(dt_nm, dt_obj_nm_auto, "class_id", "all_name_lower")

        dt_obj_nm_auto[
            !J(NA_character_),
            on = "new_object_name",
            by = c("class_id", "new_object_name_lower"),
            c("new_object_name", "new_object_name_lower") := {
                # check if trying to duplicate same object several times
                time <- seq_len(.N)

                # get the duplicated times before
                if (is.null(all_name_lower[[1L]])) {
                    num <- 0L
                } else {
                    all_v <- all_name_lower[[1L]]
                    new_v <- new_object_name_lower[[1L]]
                    same <- sum(all_v == new_v)
                    if (!stri_detect_regex(new_v, "[\\[\\](){}.*+?^$|\\\\]")) {
                        pref <- paste0(new_v, " ")
                        cand <- all_v[startsWith(all_v, pref)]
                        if (length(cand)) {
                            tail_str <- substr(
                                cand,
                                nchar(pref) + 1L,
                                nchar(cand)
                            )
                            ok_dig <- stri_detect_regex(tail_str, "^\\d+$")
                            max_n <- if (any(ok_dig)) {
                                max(as.integer(tail_str[ok_dig]))
                            } else {
                                0L
                            }
                        } else {
                            max_n <- 0L
                        }
                        num <- max_n + same
                    } else {
                        m_num <- stri_match_first_regex(
                            all_v,
                            paste0("^", new_v, " (\\d+)$")
                        )[, 2L]
                        m_num[is.na(m_num)] <- "0"
                        num <- max(as.integer(m_num)) + same
                    }
                }

                n <- time + num - 1L
                if (.N == 1L && n == 0L) {
                    list(new_object_name, new_object_name_lower)
                } else {
                    suffix <- character(.N)
                    suffix[n > 0L] <- paste("", n[n > 0L])
                    list(
                        paste0(new_object_name, suffix),
                        paste0(new_object_name_lower, suffix)
                    )
                }
            }
        ]

        set(dt_obj_nm_auto, NULL, "all_name_lower", NULL)
    }

    dt <- rbindlist(
        list(dt_obj_no, dt_obj_nm_input, dt_obj_nm_auto),
        use.names = TRUE
    )
    setorderv(dt, "rleid")
    if (add_hasname) {
        set(dt, NULL, "has_name", NULL)
    }
    setcolorder(
        dt,
        setdiff(names(dt), c("new_object_name", "new_object_name_lower"))
    )
}
# }}}
# get_idf_object_multi_scope {{{
get_idf_object_multi_scope <- function(
    idd_env,
    idf_env,
    object = NULL,
    class = NULL,
    group = NULL
) {
    obj <- data.table()

    if (is.null(object) && is.null(class) && is.null(group)) {
        return(setcolorder(
            get_idf_object(idd_env, idf_env),
            c(
                "rleid",
                "class_id",
                "class_name",
                "object_id",
                "object_name",
                "object_name_lower",
                "comment"
            )
        ))
    }

    if (!is.null(object)) {
        obj <- get_idf_object(
            idd_env,
            idf_env,
            object = object,
            ignore_case = TRUE
        )
    }
    if (!is.null(class)) {
        obj <- rbindlist(
            list(obj, get_idf_object(idd_env, idf_env, class)),
            use.names = TRUE
        )
    }
    if (!is.null(group)) {
        assert_valid_type(group, "Group Name", type = "name")
        grp_in <- recognize_input(group, "group")
        idd_cache <- get_idd_cache(idd_env)
        cls_dt <- idd_env$class
        grp_dt <- idd_env$group
        obj_dt <- idf_env$object

        cls_rows <- idd_class_id_rows(
            idd_cache,
            cls_dt,
            .subset2(obj_dt, "class_id")
        )
        grp_ids <- .subset2(cls_dt, "group_id")[cls_rows]
        grp_rows <- collapse::fmatch(grp_ids, .subset2(grp_dt, "group_id"))
        obj_grp_nm <- .subset2(grp_dt, "group_name")[grp_rows]

        matched <- idf_match_object_by_key(
            obj_dt,
            obj_grp_nm,
            grp_in,
            "group_name"
        )
        obj_grp <- matched$obj
        set(
            obj_grp,
            NULL,
            "rleid",
            rep.int(.subset2(grp_in, "rleid"), matched$counts)
        )
        add_class_name(idd_env, obj_grp)

        obj <- rbindlist(list(obj, obj_grp), use.names = TRUE)
    }

    obj <- unique(obj, by = "object_id")

    # reset rleid
    add_rleid(obj)

    setcolorder(
        obj,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "object_name_lower",
            "comment"
        )
    )

    obj
}
# }}}

# VALUE
# get_idf_value {{{
#' Get value data
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param class An integer vector of valid class indexes or a character vector
#'        of valid class names. Default: `NULL`.
#' @param object An integer vector of valid object IDs or a character vector
#'        of valid object names. Default: `NULL`.
#' @param field An integer vector of valid field indexes or a character
#'        vector of valid field names (can be in in underscore style). `class`
#'        and `field` should have the same length.
#' @param property A character vector of column names in field table to return.
#' @param underscore If `TRUE`, input class name will be converted into
#'        underscore style name first and column `class_name_us` will be used
#'        for matching. Default: `FALSE`.
#' @param ignore_case If `TRUE`, input object name will be converted into lower
#'        case and column `object_name_lower` will be used for matching.
#'        converted into underscore style name first and column `class_name_us`
#'        and `field_name_us` will be used for matching. Default: `FALSE`.
#' @param align If `TRUE`, all objects in the same class will have the same
#'        field number. The number of fields is the same as the object that have
#'        the most fields among objects specified.  Default: `FALSE`.
#' @param complete If `TRUE`, at least fields till the current whole extensible
#'        group will be returned. A new column named "matched_rleid" will be
#'        created (when `property` is NULL) indicating if given field has been
#'        matched or not.
#' @param all If `TRUE`, all available fields defined in IDD for the class that
#'        objects belong to will be returned. Default: `FALSE`.
#'
#' @return A data.table containing specified columns.
#' @keywords internal
#' @export
get_idf_value <- function(
    idd_env,
    idf_env,
    class = NULL,
    object = NULL,
    field = NULL,
    property = NULL,
    underscore = FALSE,
    ignore_case = FALSE,
    align = FALSE,
    complete = FALSE,
    all = FALSE
) {
    obj <- get_idf_object(
        idd_env,
        idf_env,
        class,
        object,
        NULL,
        underscore,
        ignore_case
    )
    set(obj, NULL, c("object_name_lower", "comment"), NULL)

    idf_cache <- get_idf_cache(idf_env)
    idd_cache <- get_idd_cache(idd_env)
    n_obj <- nrow(obj)

    # if field is not specified
    if (is.null(field)) {
        obj_ids <- .subset2(obj, "object_id")
        val <- idf_value_slice(
            idf_env,
            obj_ids,
            nomatch = NA,
            cache = idf_cache
        )

        # Compute exact row count emitted per obj row
        counts <- idf_value_counts(
            idf_env,
            obj_ids,
            nomatch = 1L,
            cache = idf_cache
        )

        # if just want to get the value, no special treatment is required
        if (!(all || complete || align)) {
            set(
                val,
                NULL,
                c("rleid", "class_id", "class_name", "object_name"),
                list(
                    rep.int(.subset2(obj, "rleid"), counts),
                    rep.int(.subset2(obj, "class_id"), counts),
                    rep.int(.subset2(obj, "class_name"), counts),
                    rep.int(.subset2(obj, "object_name"), counts)
                )
            )
            add_field_property(
                idd_env,
                val,
                c("field_index", "field_name", property)
            )
            setcolorder(
                val,
                c(
                    "rleid",
                    "class_id",
                    "class_name",
                    "object_id",
                    "object_name",
                    "field_id",
                    "field_index",
                    "field_name",
                    "value_id",
                    "value_chr",
                    "value_num"
                )
            )
            return(val)
        }

        num <- counts
        if (align && n_obj > 1L) {
            num <- collapse::fmax(
                counts,
                .subset2(obj, "class_id"),
                TRA = "fill",
                na.rm = FALSE
            )
        }

        # O(1) indexed field expansion + integer slot alignment path
        fld_dt <- idd_env$field
        cls_dt <- idd_env$class
        can_fast_prop <- is.null(property) || all(property %chin% names(fld_dt))
        if (n_obj > 0L && idd_cache$can_index_field && can_fast_prop) {
            obj_cids <- .subset2(obj, "class_id")
            target_num <- NULL
            target_frows <- NULL
            slot_offset <- NULL

            if (all || complete) {
                exp_res <- expand_idd_fields(
                    idd_env,
                    obj_cids,
                    num,
                    all = all,
                    cache = idd_cache
                )
                idd_cache <- get_idd_cache(idd_env)
                fld_dt <- idd_env$field
                target_num <- exp_res$acc_num
                target_frows <- exp_res$fld_rows
                slot_offset <- exp_res$slot_offset
            } else if (all(num <= .subset2(cls_dt, "num_fields")[obj_cids])) {
                target_num <- num
                slot_offset <- cumsum(target_num) - target_num
                target_frows <- idd_field_rows(
                    idd_cache,
                    rep.int(obj_cids, target_num),
                    sequence(target_num)
                )
            }

            if (!is.null(target_num)) {
                val_fids <- .subset2(val, "field_id")
                val_vids <- .subset2(val, "value_id")
                v_frows <- idd_field_id_rows(idd_cache, fld_dt, val_fids)
                v_fidx <- .subset2(fld_dt, "field_index")[v_frows]

                # Zero-copy shortcut when val already matches expanded layout 1-to-1
                if (
                    identical(counts, target_num) &&
                        !anyNA(val_vids) &&
                        identical(v_fidx, sequence(target_num))
                ) {
                    set(
                        val,
                        NULL,
                        c("rleid", "class_id", "class_name", "object_name"),
                        list(
                            rep.int(.subset2(obj, "rleid"), counts),
                            rep.int(obj_cids, counts),
                            rep.int(.subset2(obj, "class_name"), counts),
                            rep.int(.subset2(obj, "object_name"), counts)
                        )
                    )
                    add_field_property(
                        idd_env,
                        val,
                        c("field_index", "field_name", property)
                    )
                    setcolorder(
                        val,
                        c(
                            "rleid",
                            "class_id",
                            "class_name",
                            "object_id",
                            "object_name",
                            "field_id",
                            "field_index",
                            "field_name",
                            "value_id",
                            "value_chr",
                            "value_num"
                        )
                    )
                    return(val)
                }

                # Integer slot placement (replaces 3-key data.table join)
                val_obj_idx <- rep.int(seq_len(n_obj), counts)
                ok_v <- !is.na(val_vids) &
                    !is.na(v_fidx) &
                    v_fidx >= 1L &
                    v_fidx <= target_num[val_obj_idx]
                pos_v <- if (any(ok_v)) {
                    slot_offset[val_obj_idx[ok_v]] + v_fidx[ok_v]
                } else {
                    integer(0L)
                }
                if (!collapse::any_duplicated(pos_v)) {
                    total_n <- length(target_frows)
                    out_vid <- rep.int(NA_integer_, total_n)
                    out_chr <- rep.int(NA_character_, total_n)
                    out_num <- rep.int(NA_real_, total_n)
                    if (length(pos_v)) {
                        out_vid[pos_v] <- val_vids[ok_v]
                        out_chr[pos_v] <- .subset2(val, "value_chr")[ok_v]
                        out_num[pos_v] <- .subset2(val, "value_num")[ok_v]
                    }
                    na_pos <- collapse::whichNA(out_vid)
                    if (length(na_pos)) {
                        out_vid[na_pos] <- -seq_along(na_pos)
                    }

                    out_list <- list(
                        rleid = rep.int(.subset2(obj, "rleid"), target_num),
                        class_id = rep.int(obj_cids, target_num),
                        class_name = rep.int(
                            .subset2(obj, "class_name"),
                            target_num
                        ),
                        object_id = rep.int(obj_ids, target_num),
                        object_name = rep.int(
                            .subset2(obj, "object_name"),
                            target_num
                        ),
                        field_id = .subset2(fld_dt, "field_id")[target_frows],
                        field_index = .subset2(fld_dt, "field_index")[
                            target_frows
                        ],
                        field_name = .subset2(fld_dt, "field_name")[
                            target_frows
                        ],
                        value_id = out_vid,
                        value_chr = out_chr,
                        value_num = out_num
                    )
                    if (!is.null(property)) {
                        extra_prop <- setdiff(property, names(out_list))
                        for (p in extra_prop) {
                            out_list[[p]] <- .subset2(fld_dt, p)[target_frows]
                        }
                    }
                    return(setDT(out_list))
                }
            }
        }

        # Fallback for non-canonical IDD tables or duplicate field_id rows
        set(val, NULL, "rleid", rep.int(.subset2(obj, "rleid"), counts))
        set(obj, NULL, "class_name", NULL)
        set(obj, NULL, "num", num)
        if (align && !(all || complete)) {
            obj <- obj[,
                {
                    num <- seq.int(num)
                    list(
                        rleid = rep(rleid, length(num)),
                        object_name = rep(object_name, length(num)),
                        num = num
                    )
                },
                by = c("class_id", "object_id")
            ]
        }
        # if field is specified
    } else {
        if (is.null(class) && is.null(object)) {
            abort(
                "When 'field' is specified, either 'class' or 'object' should also be specified",
                "missing_class_or_object"
            )
        }

        # as class name already exist in fld
        set(obj, NULL, "class_name", NULL)

        # if class or object is a scalar, then this means that field should be
        # applied to every target object
        if (length(class) == 1L || length(object) == 1L) {
            n_fld_in <- length(field)
            obj <- data.table(
                class_id = rep(.subset2(obj, "class_id"), each = n_fld_in),
                object_id = rep(.subset2(obj, "object_id"), each = n_fld_in),
                rleid = rep(.subset2(obj, "rleid"), each = n_fld_in),
                object_name = rep(
                    .subset2(obj, "object_name"),
                    each = n_fld_in
                ),
                num = rep.int(field, n_obj)
            )
        } else {
            if (!test_same_len(class, field) && !test_same_len(object, field)) {
                abort(
                    "'field' should have same length as 'class' or 'object'",
                    "invalid_field_length"
                )
            }
            set(obj, NULL, "num", field[.subset2(obj, "rleid")])
        }
    }

    fld <- get_idd_field(
        idd_env,
        .subset2(obj, "class_id"),
        .subset2(obj, "num"),
        property = property,
        all = all,
        complete = complete
    )
    set(fld, NULL, "field_in", NULL)

    # get the actual field number per input class
    g_fld <- collapse::GRP(
        .subset2(fld, "rleid"),
        sort = FALSE,
        return.groups = FALSE,
        return.order = FALSE
    )
    num_fld <- g_fld$group.sizes
    max_fld <- collapse::fmax(
        .subset2(fld, "field_index"),
        g_fld,
        use.g.names = FALSE,
        na.rm = FALSE
    )
    set(obj, NULL, "num_fld", num_fld)
    set(obj, NULL, "max_fld", max_fld)

    # correct rleid and add object id and name in fld
    set(
        fld,
        NULL,
        c("object_id", "object_name"),
        list(
            rep.int(.subset2(obj, "object_id"), num_fld),
            rep.int(.subset2(obj, "object_name"), num_fld)
        )
    )

    # merge value and field
    if (is.null(field)) {
        set(fld, NULL, "rleid", .subset2(obj, "rleid")[.subset2(fld, "rleid")])
        val <- val[fld, on = c("rleid", "object_id", "field_id")]
    } else {
        # if special treatment is required, use the max field number
        if (align) {
            nom <- NA
            set(fld, NULL, "rleid", rep.int(.subset2(obj, "rleid"), num_fld))
        } else if (all || complete) {
            nom <- NA
            id <- obj[, .I[which.max(max_fld)], by = c("rleid", "object_id")]$V1
            fld <- collapse::ss(
                fld,
                .subset2(fld, "rleid") %iin% id,
                check = FALSE
            )
            set(
                fld,
                NULL,
                "rleid",
                rep.int(.subset2(obj, "rleid")[id], num_fld[id])
            )
        } else {
            nom <- 0L
            set(fld, NULL, "rleid", rep.int(.subset2(obj, "rleid"), num_fld))
        }

        u_oids <- collapse::funique(.subset2(fld, "object_id"))
        sub_val <- idf_value_slice(
            idf_env,
            u_oids,
            nomatch = 0L,
            cache = idf_cache
        )
        sub_keys <- list(
            .subset2(sub_val, "object_id"),
            .subset2(sub_val, "field_id")
        )
        if (!collapse::any_duplicated(sub_keys)) {
            m_val <- collapse::fmatch(
                list(.subset2(fld, "object_id"), .subset2(fld, "field_id")),
                sub_keys,
                overid = 2L
            )
            if (identical(nom, 0L)) {
                keep <- collapse::whichNA(m_val, invert = TRUE)
                val <- collapse::ss(fld, keep, check = FALSE)
                m_k <- m_val[keep]
                set(
                    val,
                    NULL,
                    c("value_id", "value_chr", "value_num"),
                    list(
                        .subset2(sub_val, "value_id")[m_k],
                        .subset2(sub_val, "value_chr")[m_k],
                        .subset2(sub_val, "value_num")[m_k]
                    )
                )
            } else {
                val <- fld
                set(
                    val,
                    NULL,
                    c("value_id", "value_chr", "value_num"),
                    list(
                        .subset2(sub_val, "value_id")[m_val],
                        .subset2(sub_val, "value_chr")[m_val],
                        .subset2(sub_val, "value_num")[m_val]
                    )
                )
            }
        } else {
            val <- sub_val[fld, on = c("object_id", "field_id"), nomatch = nom]
        }
    }

    na_vid <- collapse::whichNA(.subset2(val, "value_id"))
    if (length(na_vid)) {
        set(val, na_vid, "value_id", -seq_along(na_vid))
    }
    setcolorder(
        val,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "field_id",
            "field_index",
            "field_name",
            "value_id",
            "value_chr",
            "value_num"
        )
    )

    val
}
# }}}
# init_idf_value {{{
#' Initialize value data
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param class An integer vector of valid class indexes or a character vector
#'        of valid class names. Default: `NULL`.
#' @param field An integer vector of valid field indexes or a character
#'        vector of valid field names (can be in in underscore style). `class`
#'        and `field` should have the same length.
#' @param property A character vector of column names in field table to return.
#' @param underscore If `TRUE`, input class name will be converted into
#'        underscore style name first and column `class_name_us` will be used
#'        for matching. Default: `FALSE`.
#' @param complete If `TRUE`, at least fields till the current whole extensible
#'        group will be returned. A new column named "matched_rleid" will be
#'        created (when `property` is NULL) indicating if given field has been
#'        matched or not. Default: `FALSE`.
#' @param all If `TRUE`, all available fields defined in IDD for the class that
#'        objects belong to will be returned. Default: `FALSE`.
#' @param default If `TRUE`, column `value_chr` and `value_num` will be filled
#'        with default values. Default: `TRUE`.
#' @param id If `TRUE`, new value id will be added in column `value_id` based
#'        on current existing value ids found in `idf_env`. Default: `TRUE`.
#'
#' @note 'object_id' and 'object_name' are added as all `NA`s.
#'
#' @return A data.table containing specified columns.
#' @keywords internal
#' @export
init_idf_value <- function(
    idd_env,
    idf_env,
    class,
    field = NULL,
    property = NULL,
    underscore = FALSE,
    complete = FALSE,
    all = FALSE,
    default = TRUE,
    id = TRUE
) {
    prop <- c("type_enum", "units", "ip_units", "default_chr", "default_num")
    # get empty object
    val <- get_idd_field(
        idd_env,
        class,
        field,
        underscore = underscore,
        complete = complete,
        all = all,
        property = unique(c(prop, property))
    )

    # get default value
    set(val, NULL, "defaulted", TRUE)
    val <- assign_idf_value_default(idd_env, idf_env, val)
    set(val, NULL, "defaulted", NULL)

    # clean
    if (!is.null(property)) {
        prop <- setdiff(prop, property)
    }
    if (length(prop)) {
        set(val, NULL, prop, NULL)
    }

    id <- if (id) {
        if (NROW(idf_env$value)) {
            seq_len(nrow(val)) + max(idf_env$value$value_id)
        } else {
            seq_len(nrow(val))
        }
    } else {
        NA_integer_
    }
    set(val, NULL, "value_id", id)

    set(
        val,
        NULL,
        c("object_id", "object_name"),
        list(NA_integer_, NA_character_)
    )

    setcolorder(
        val,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "field_id",
            "field_index",
            "field_name",
            "value_id",
            "value_chr",
            "value_num"
        )
    )
}
# }}}
# standardize_idf_value {{{
#' Standardize Value Data
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param dt_value An data.table of object field values.
#' @param type A character vector to specify what type of values to be
#'        standardized. Should be a subset of `c("choice", "reference")`.
#'        Default: `c("choice", "reference")`.
#' @param keep If `TRUE`, the original value will be kept even if it is invalid.
#'        If `FALSE`, invalid values will be converted into NAs. Default: `TRUE`.
#'
#' @return A data.table
#' @keywords internal
#' @export
standardize_idf_value <- function(
    idd_env,
    idf_env,
    dt_value,
    type = c("choice", "reference"),
    keep = TRUE
) {
    type <- assert_subset(type, c("choice", "reference"), empty.ok = FALSE)

    prop <- "type_enum"
    if ("choice" %chin% type) {
        prop <- c(prop, "choice")
    }

    if (any(miss <- !prop %chin% names(dt_value))) {
        add_field_property(idd_env, dt_value, prop[miss])
    } else {
        prop <- NULL
    }

    if (
        "choice" %chin%
            type &&
            any(i <- dt_value$type_enum == IDDFIELD_TYPE$choice)
    ) {
        dt_value[
            i,
            value_chr := {
                i <- apply2_int(
                    stri_trans_tolower(value_chr),
                    lapply(choice, stri_trans_tolower),
                    chmatch
                )
                value_chr[!is.na(i)] <- apply2_chr(
                    choice[!is.na(i)],
                    i[!is.na(i)],
                    .subset2
                )
                if (!keep) {
                    value_chr[is.na(i)] <- NA_character_
                }
                value_chr
            }
        ]
    }

    if (
        "reference" %chin%
            type &&
            any(i <- dt_value$type_enum == IDDFIELD_TYPE$object_list) &&
            nrow(idf_env$reference)
    ) {
        ref <- idf_env$reference[
            J(dt_value$value_id[i]),
            on = "value_id",
            nomatch = NULL
        ]
        ref[
            idf_env$value,
            on = c("src_value_id" = "value_id"),
            `:=`(src_value_chr = i.value_chr, src_value_num = i.value_num)
        ]
        if (keep) {
            dt_value[
                ref[!J(NA_character_), on = "src_value_chr"],
                on = "value_id",
                `:=`(value_chr = i.src_value_chr, value_num = i.src_value_num)
            ]
        } else {
            dt_value[
                ref,
                on = "value_id",
                `:=`(value_chr = i.src_value_chr, value_num = i.src_value_num)
            ]
        }
    }

    if (!is.null(prop)) {
        set(dt_value, NULL, prop, NULL)
    }

    dt_value
}
# }}}

# DOTS EXPANSION
# expand_idf_dots_name {{{
#' Parse object ID or name specifications given in list format
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#'
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#'
#' @param ... Lists of object ID or name pair, e.g. `c(Name1, Name2)`, `c(ID1,
#'        ID2)`, `NewName = OldName` and `NewName = ID`. `NewName` is optional.
#'
#' @param .keep_name If `TRUE`, input new names will be kept in a column named
#'        `new_object_name`, otherwise they will be dropped. Default: `TRUE`.
#'
#' @param .property A character vector of column names in class table to return.
#'        Default: `NULL`.
#'
#' @return A [data.table::data.table()] containing extracted object data.
#'
#' @keywords internal
#' @export
expand_idf_dots_name <- function(
    idd_env,
    idf_env,
    ...,
    .keep_name = TRUE,
    .property = NULL
) {
    l <- list(...)

    # see https://github.com/mllg/checkmate/issues/146
    # For list, only NULL is treated as "missing" value
    assert_list(
        l,
        c("character", "integerish"),
        any.missing = FALSE,
        all.missing = FALSE,
        .var.name = "Input",
        min.len = 1L
    )
    qassertr(l, "V", "Input")

    is_nm <- vlapply(l, is.character, use.names = FALSE)
    rleid <- seq_along(l)
    # object name
    l_nm <- l[is_nm]
    rleid_nm <- rleid[is_nm]
    # object ID
    l_id <- l[!is_nm]
    rleid_id <- rleid[!is_nm]

    if (!length(l_nm)) {
        obj_nm <- data.table()
    } else {
        # in order to keep input order
        rleid_nm <- rep(rleid_nm, each_length(l_nm))

        if (.keep_name) {
            l_nm <- unlist(l_nm, FALSE, TRUE)
            nm_nm <- names2(l_nm)
        } else {
            l_nm <- unlist(l_nm, FALSE, FALSE)
        }

        obj_nm <- get_idf_object(
            idd_env,
            idf_env,
            object = l_nm,
            ignore_case = TRUE,
            property = .property
        )
        setnames(obj_nm, "rleid", "object_rleid")

        if (.keep_name) {
            set(obj_nm, NULL, "new_object_name", stri_trim_both(nm_nm))
        }
    }

    if (!length(l_id)) {
        obj_id <- data.table()
    } else {
        # in order to keep input order
        rleid_id <- rep(rleid_id, each_length(l_id))

        if (.keep_name) {
            l_id <- unlist(l_id, FALSE, TRUE)
            nm_id <- names2(l_id)
        } else {
            l_id <- unlist(l_id, FALSE, FALSE)
        }
        storage.mode(l_id) <- "integer"

        obj_id <- get_idf_object(
            idd_env,
            idf_env,
            object = l_id,
            property = .property
        )
        setnames(obj_id, "rleid", "object_rleid")

        if (.keep_name) {
            set(obj_id, NULL, "new_object_name", stri_trim_both(nm_id))
        }
    }

    # remain the input order
    obj <- rbindlist(list(obj_id, obj_nm))
    set(obj, NULL, "input_rleid", list(c(rleid_id, rleid_nm)))
    setorderv(obj, "input_rleid")
    set(obj, NULL, "rleid", rleid(obj$input_rleid, obj$object_rleid))
    set(obj, NULL, c("input_rleid", "object_rleid"), NULL)
    setcolorder(obj, "rleid")
    if (!is.null(.property)) {
        setcolorder(obj, setdiff(names(obj), .property))
    }
    obj
}
# }}}
# parse_dots_value {{{
is_idf_value_updater <- function(x) {
    inherits(x, "formula") || is.function(x)
}

get_idf_value_updater <- function(x) {
    if (
        !inherits(x, "formula") &&
            !is.function(x) &&
            is.list(x) &&
            length(x) == 1L
    ) {
        x[[1L]]
    } else {
        x
    }
}

flatten_idf_value_updaters <- function(x) {
    out <- list()
    add <- function(x) {
        if (is.null(x) || is_idf_value_updater(x)) {
            out[[length(out) + 1L]] <<- x
        } else if (is.list(x)) {
            lapply(x, add)
        } else {
            out[[length(out) + 1L]] <<- x
        }
        invisible(NULL)
    }

    add(x)
    out
}

assert_idf_value_update_function <- function(fun) {
    fml <- formals(fun)
    if (is.null(fml)) {
        return(invisible())
    }

    nm <- names(fml)
    if (!length(fml) || nm[[1L]] == "...") {
        abort(
            "Function field updates must have a first argument for the current field value.",
            "dots_update"
        )
    }

    extra <- seq_along(fml)[-1L]
    extra <- extra[nm[extra] != "..."]
    if (!length(extra)) {
        return(invisible())
    }

    required <- nm[extra][vlapply(fml[extra], identical, quote(expr = ))]
    if (length(required)) {
        abort(
            paste0(
                "Only the first argument is supplied to function field updates. ",
                "Arguments without defaults are not allowed: ",
                paste0(surround(required), collapse = ", "),
                "."
            ),
            "dots_update"
        )
    }

    invisible()
}

context_idf_value_update <- function(dt_value) {
    paste0(
        "object ID ",
        dt_value$object_id[[1L]],
        ", field '",
        dt_value$field_name[[1L]],
        "'"
    )
}

eval_idf_value_update <- function(updater, old, dt_value) {
    ctx <- context_idf_value_update(dt_value)

    if (inherits(updater, "formula")) {
        if (length(updater) != 2L) {
            abort(
                paste0(
                    "Formula field updates must be one-sided formulas. Invalid update for ",
                    ctx,
                    "."
                ),
                "dots_update"
            )
        }

        env <- environment(updater)
        mask <- new.env(parent = env)
        assign(".", old, envir = mask)
        return(tryCatch(eval(updater[[2L]], mask), error = function(e) {
            abort(
                paste0(
                    "Failed to evaluate formula field update for ",
                    ctx,
                    ": ",
                    conditionMessage(e)
                ),
                "dots_update"
            )
        }))
    }

    assert_idf_value_update_function(updater)
    tryCatch(updater(old), error = function(e) {
        abort(
            paste0(
                "Failed to evaluate function field update for ",
                ctx,
                ": ",
                conditionMessage(e)
            ),
            "dots_update"
        )
    })
}

as_idf_value_update <- function(value, n, dt_value) {
    ctx <- context_idf_value_update(dt_value)

    if (is.null(value)) {
        abort(
            paste0(
                "Function field updates cannot return NULL. Invalid update for ",
                ctx,
                "."
            ),
            "dots_update"
        )
    }

    if (
        !is.null(dim(value)) ||
            is.object(value) ||
            !(is.character(value) || is.integer(value) || is.double(value))
    ) {
        abort(
            paste0(
                "Function field updates must return a character, integer, or double vector. ",
                "Invalid update for ",
                ctx,
                "."
            ),
            "dots_update"
        )
    }

    if (!length(value)) {
        abort(
            paste0(
                "Function field updates must return a non-empty vector. Invalid update for ",
                ctx,
                "."
            ),
            "dots_update"
        )
    }

    if (length(value) == 1L) {
        value <- rep(value, n)
    } else if (length(value) != n) {
        abort(
            paste0(
                "Function field update result length must be 1 or ",
                n,
                ". Invalid update for ",
                ctx,
                " returned length ",
                length(value),
                "."
            ),
            "dots_pair_length"
        )
    }

    value_chr <- stri_trim_both(as.character(value))
    value_chr[stri_isempty(value_chr)] <- NA_character_

    value_num <- rep(NA_real_, length(value))
    if (is.integer(value) || is.double(value)) {
        value_num <- as.double(value)
    }

    list(value_chr = value_chr, value_num = value_num)
}

is_yes_no_choice <- function(choice) {
    if (is.null(choice)) {
        return(FALSE)
    }
    choice <- stri_trans_tolower(choice)
    "yes" %chin% choice && "no" %chin% choice
}

logical_choice_to_chr <- function(choice, value) {
    choice <- unlist(choice, use.names = FALSE)
    choice[[chmatch(
        if (isTRUE(value)) "yes" else "no",
        stri_trans_tolower(choice)
    )]]
}

standardize_idf_logical_choice <- function(idd_env, dt_value) {
    if (!has_names(dt_value, "value_lgl")) {
        return(dt_value)
    }

    i <- which(!is.na(dt_value$value_lgl))

    prop <- setdiff(c("type_enum", "choice"), names(dt_value))
    if (length(prop)) {
        add_field_property(idd_env, dt_value, prop)
    }

    is_choice <- rep(FALSE, nrow(dt_value))
    if (length(i)) {
        is_choice[i] <- dt_value[i, {
            ok <- type_enum == IDDFIELD_TYPE$choice &
                vlapply(choice, is_yes_no_choice)
            ok[is.na(ok)] <- FALSE
            ok
        }]
    }

    if (length(bad <- i[!is_choice[i]])) {
        msg <- dt_value[
            bad,
            paste0(
                " #",
                lpad(rleid, "0"),
                "| Class '",
                class_name,
                "', Field '",
                field_name,
                "'"
            )
        ]
        abort(
            paste0(
                "Logical field values can only be used for choice fields whose ",
                "valid choices include 'Yes' and 'No'. Invalid input:\n",
                paste0(msg, collapse = "\n")
            ),
            "dots_logical_choice"
        )
    }

    dt_value[
        i,
        `:=`(
            value_chr = apply2_chr(choice, value_lgl, logical_choice_to_chr),
            value_num = NA_real_
        )
    ]

    if (length(prop)) {
        set(dt_value, NULL, prop, NULL)
    }
    set(dt_value, NULL, "value_lgl", NULL)

    dt_value
}

apply_idf_value_updates <- function(
    idd_env,
    idf_env,
    dt_value,
    default = FALSE,
    cache = NULL
) {
    if (!has_names(dt_value, "value_update")) {
        return(dt_value)
    }

    upd_col <- dt_value$value_update
    cand <- collapse::whichv(lengths(upd_col, use.names = FALSE) > 0L, TRUE)
    if (!length(cand)) {
        set(dt_value, NULL, "value_update", NULL)
        return(dt_value)
    }

    cand_updates <- lapply(upd_col[cand], get_idf_value_updater)
    is_upd <- vlapply(cand_updates, is_idf_value_updater, use.names = FALSE)
    if (!any(is_upd)) {
        set(dt_value, NULL, "value_update", NULL)
        return(dt_value)
    }

    keep_u <- collapse::whichv(is_upd, TRUE)
    rows <- cand[keep_u]
    row_updates <- cand_updates[keep_u]

    if (has_names(dt_value, "type_enum")) {
        row_type <- dt_value$type_enum[rows]
    } else {
        if (is.null(cache)) {
            cache <- get_idd_cache(idd_env)
        }
        fld_dt <- idd_env$field
        row_type <- fld_dt$type_enum[idd_field_id_rows(
            cache,
            fld_dt,
            dt_value$field_id[rows]
        )]
    }

    old_m <- idf_value_id_rows(idf_env, dt_value$value_id[rows])
    old_chr <- idf_env$value$value_chr[old_m]
    old_num <- idf_env$value$value_num[old_m]

    g_upd <- collapse::GRP(
        list(dt_value$rleid[rows], dt_value$field_id[rows]),
        sort = FALSE,
        return.groups = FALSE,
        return.order = FALSE
    )
    grp_idx_list <- if (g_upd$N.groups == 1L) {
        list(seq_along(rows))
    } else {
        collapse::gsplit(seq_along(rows), g_upd)
    }

    for (loc in grp_idx_list) {
        loc1 <- loc[[1L]]
        i <- rows[loc]
        i1 <- i[[1L]]
        updater <- row_updates[[loc1]]
        old_value <- if (row_type[[loc1]] <= IDDFIELD_TYPE$real) {
            old_num[loc]
        } else {
            old_chr[loc]
        }

        ctx_dt <- list(
            object_id = dt_value$object_id[[i1]],
            field_name = dt_value$field_name[[i1]]
        )
        value <- eval_idf_value_update(updater, old_value, ctx_dt)
        value <- as_idf_value_update(value, length(i), ctx_dt)

        set(dt_value, i, "value_chr", value$value_chr)
        set(dt_value, i, "value_num", value$value_num)
    }

    set(dt_value, NULL, "value_update", NULL)

    if (default) {
        track_dirty <- has_names(dt_value, ".is_dirty")
        was_na <- if (track_dirty) is.na(dt_value$value_chr) else NULL
        dt_value <- assign_idf_value_default(idd_env, idf_env, dt_value)
        if (track_dirty && length(was_na)) {
            filled <- collapse::whichv(
                was_na & !is.na(dt_value$value_chr),
                TRUE
            )
            if (length(filled)) set(dt_value, filled, ".is_dirty", TRUE)
        }
    }

    dt_value
}

# IDF slot & object helpers for expand_idf_dots_value {{{
fetch_idf_value_slots <- function(
    idd_env,
    idf_env,
    dt_obj,
    max_fidx,
    rows = NULL,
    all = FALSE,
    as_list = FALSE,
    cache = NULL
) {
    rleid <- if (is.null(rows)) dt_obj$rleid else dt_obj$rleid[rows]
    cls_id <- if (is.null(rows)) dt_obj$class_id else dt_obj$class_id[rows]
    cls_nm <- if (is.null(rows)) dt_obj$class_name else dt_obj$class_name[rows]
    obj_id <- if (is.null(rows)) dt_obj$object_id else dt_obj$object_id[rows]
    obj_nm <- if (is.null(rows)) {
        dt_obj$object_name
    } else {
        dt_obj$object_name[rows]
    }

    exp_fld <- expand_idd_fields(
        idd_env,
        cls_id,
        max_fidx,
        all = all,
        cache = cache
    )
    cache <- get_idd_cache(idd_env)
    fld_dt <- idd_env$field
    idf_val <- idf_env$value

    acc_num <- exp_fld$acc_num
    slot_offset <- exp_fld$slot_offset
    out_fidx <- exp_fld$field_index
    fld_rows <- exp_fld$fld_rows
    n_out <- length(out_fidx)

    out_vid <- rep.int(NA_integer_, n_out)
    out_vchr <- rep.int(NA_character_, n_out)
    out_vnum <- rep.int(NA_real_, n_out)

    if (nrow(idf_val) && length(obj_id)) {
        idf_cache <- get_idf_cache(idf_env)
        if (length(obj_id) == 1L) {
            v_mask <- idf_value_rows(
                idf_env,
                obj_id,
                order = "table",
                cache = idf_cache
            )
            if (length(v_mask)) {
                sub_fid <- idf_val$field_id[v_mask]
                sub_fidx <- fld_dt$field_index[idd_field_id_rows(
                    cache,
                    fld_dt,
                    sub_fid
                )]
                keep <- collapse::whichv(sub_fidx <= acc_num, TRUE)
                if (length(keep)) {
                    vk <- v_mask[keep]
                    slot <- sub_fidx[keep]
                    out_vid[slot] <- idf_val$value_id[vk]
                    out_vchr[slot] <- idf_val$value_chr[vk]
                    out_vnum[slot] <- idf_val$value_num[vk]
                }
            }
        } else {
            g <- collapse::GRP(
                obj_id,
                sort = FALSE,
                return.groups = TRUE,
                return.order = FALSE
            )
            u_oids <- grp_group_values(g)
            v_mask <- idf_value_rows(
                idf_env,
                u_oids,
                order = "table",
                cache = idf_cache
            )
            if (length(v_mask)) {
                sub_oid <- idf_val$object_id[v_mask]
                sub_fid <- idf_val$field_id[v_mask]
                sub_fidx <- fld_dt$field_index[idd_field_id_rows(
                    cache,
                    fld_dt,
                    sub_fid
                )]
                sub_vid <- idf_val$value_id[v_mask]
                sub_vchr <- idf_val$value_chr[v_mask]
                sub_vnum <- idf_val$value_num[v_mask]
                u_pos <- collapse::fmatch(sub_oid, u_oids)

                if (g$N.groups == length(obj_id)) {
                    exp_r <- seq_along(u_pos)
                    oid_pos <- u_pos
                } else {
                    ord <- collapse::radixorder(g$group.id)
                    gsz <- g$group.sizes
                    grp_off <- cumsum(gsz) - gsz
                    rep_n <- gsz[u_pos]
                    exp_r <- rep.int(seq_along(u_pos), rep_n)
                    oid_pos <- ord[
                        rep.int(grp_off[u_pos], rep_n) + sequence(rep_n)
                    ]
                }

                fidx_exp <- sub_fidx[exp_r]
                keep <- collapse::whichv(fidx_exp <= acc_num[oid_pos], TRUE)
                if (length(keep)) {
                    r_k <- exp_r[keep]
                    p_k <- oid_pos[keep]
                    slot <- slot_offset[p_k] + fidx_exp[keep]
                    out_vid[slot] <- sub_vid[r_k]
                    out_vchr[slot] <- sub_vchr[r_k]
                    out_vnum[slot] <- sub_vnum[r_k]
                }
            }
        }
    }

    na_vid <- collapse::whichNA(out_vid)
    if (length(na_vid)) {
        out_vid[na_vid] <- -na_vid
    }

    if (as_list) {
        out_vchr <- as.list(out_vchr)
        out_vnum <- as.list(out_vnum)
    }

    out_obj_pos <- rep.int(seq_along(obj_id), acc_num)
    out_val <- list(
        rleid = rleid[out_obj_pos],
        class_id = cls_id[out_obj_pos],
        class_name = cls_nm[out_obj_pos],
        object_id = obj_id[out_obj_pos],
        object_name = obj_nm[out_obj_pos],
        field_id = fld_dt$field_id[fld_rows],
        field_index = out_fidx,
        field_name = fld_dt$field_name[fld_rows],
        value_id = out_vid,
        value_chr = out_vchr,
        value_num = out_vnum
    )
    setDT(out_val)

    list(dt = out_val, slot_offset = slot_offset, acc_num = acc_num)
}

pad_empty_pair_values <- function(dt_in, i, .pair) {
    if (.pair && (lo <- length(.subset2(dt_in$name, i))) > 1L) {
        set(dt_in, i, "value_chr", list(rep.int(NA_character_, lo)))
        set(dt_in, i, "value_num", list(rep.int(NA_real_, lo)))
        set(dt_in, i, "value_lgl", list(rep.int(NA, lo)))
    }
    invisible(dt_in)
}

match_rep_idd_field <- function(
    idd_env,
    dt_val,
    rle = dt_val$rleid,
    each_rle = dt_val$each_rleid,
    cache = NULL
) {
    g_val <- collapse::GRP(
        rle,
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    min_er <- collapse::fmin(
        each_rle,
        g_val,
        use.g.names = FALSE,
        na.rm = FALSE
    )
    n_er <- collapse::fndistinct(
        each_rle,
        g_val,
        use.g.names = FALSE,
        na.rm = FALSE
    )
    rep_rows <- collapse::whichv(each_rle == min_er[g_val$group.id], TRUE)
    dt_sgl <- match_idd_field(idd_env, dt_val[rep_rows], cache = cache)
    if (g_val$N.groups == 1L) {
        exp_idx <- rep.int(seq_len(nrow(dt_sgl)), n_er[[1L]])
    } else {
        g_sgl <- collapse::GRP(
            rle[rep_rows],
            sort = FALSE,
            return.groups = TRUE,
            return.order = FALSE
        )
        sgl_starts <- g_sgl$group.starts
        sgl_sizes <- g_sgl$group.sizes
        n_rep_vec <- n_er[collapse::fmatch(
            grp_group_values(g_sgl),
            grp_group_values(g_val)
        )]
        exp_idx <- unlist(
            lapply(seq_along(sgl_starts), function(k) {
                rep.int(
                    seq.int(sgl_starts[[k]], length.out = sgl_sizes[[k]]),
                    n_rep_vec[[k]]
                )
            }),
            use.names = FALSE
        )
    }
    list(
        field_id = dt_sgl$field_id[exp_idx],
        field_index = dt_sgl$field_index[exp_idx],
        field_name = dt_sgl$field_name[exp_idx]
    )
}

match_idf_value_id <- function(idf_env, dt, cache = NULL) {
    n <- nrow(dt)
    if (!n) {
        return(integer(0L))
    }
    idf_val <- idf_env$value
    if (!nrow(idf_val)) {
        return(rep.int(NA_integer_, n))
    }
    if (is.null(cache)) {
        cache <- get_idf_cache(idf_env)
    }
    u_oids <- collapse::funique(dt$object_id)
    v_rows <- idf_value_rows(idf_env, u_oids, order = "table", cache = cache)
    if (!length(v_rows)) {
        return(rep.int(NA_integer_, n))
    }
    sub_oid <- idf_val$object_id[v_rows]
    sub_fid <- idf_val$field_id[v_rows]
    sub_vid <- idf_val$value_id[v_rows]
    max_fid <- max(c(sub_fid, dt$field_id), na.rm = TRUE)
    max_oid <- max(c(sub_oid, dt$object_id), na.rm = TRUE)
    scale <- as.double(max_fid) + 1.0
    if (
        is.finite(max_fid) &&
            is.finite(max_oid) &&
            max_fid >= 0 &&
            max_oid >= 0 &&
            as.double(max_oid) * scale + max_fid < 9e15
    ) {
        m <- collapse::fmatch(
            as.double(dt$object_id) * scale + dt$field_id,
            as.double(sub_oid) * scale + sub_fid
        )
    } else {
        m <- collapse::fmatch(
            paste0(dt$object_id, "\r", dt$field_id),
            paste0(sub_oid, "\r", sub_fid)
        )
    }
    sub_vid[m]
}

resolve_idf_object_ids <- function(
    idd_env,
    idf_env,
    obj,
    rows = NULL,
    cache = NULL
) {
    idf_obj <- idf_env$object
    if (is.null(cache)) {
        cache <- get_idd_cache(idd_env)
    }
    ids <- if (is.null(rows)) obj$object_id else obj$object_id[rows]
    m_id <- idf_object_rows(idf_env, ids)
    if (!anyNA(m_id) && cache$class_id_seq) {
        cid <- idf_obj$class_id[m_id]
        set(
            obj,
            rows,
            c("class_id", "class_name", "object_name", "object_name_lower"),
            list(
                cid,
                idd_env$class$class_name[cid],
                idf_obj$object_name[m_id],
                idf_obj$object_name_lower[m_id]
            )
        )
    } else {
        set(
            obj,
            rows,
            c("class_id", "class_name", "object_name", "object_name_lower"),
            fast_subset(
                get_idf_object(idd_env, idf_env, object = ids),
                c("class_id", "class_name", "object_name", "object_name_lower")
            )
        )
    }
    invisible(obj)
}

lookup_idd_field_by_index <- function(idd_env, cache, cid, fidx) {
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field
    if (
        cache$can_index_field &&
            all(fidx >= 1L & fidx <= cls_dt$num_fields[cid])
    ) {
        rows <- idd_field_rows(cache, cid, fidx)
        list(
            field_id = fld_dt$field_id[rows],
            field_name = fld_dt$field_name[rows],
            refreshed = FALSE
        )
    } else {
        res <- get_idd_field(idd_env, cid, fidx)
        list(
            field_id = res$field_id,
            field_name = res$field_name,
            refreshed = TRUE
        )
    }
}
# }}}

#' @inherit expand_idf_dots_value
#' @param .fun_update If `TRUE`, allow one-sided formulas and functions as
#'        field values for paired object inputs. Default: `FALSE`.
#' @keywords internal
#' @export
parse_dots_value <- function(
    ...,
    .scalar = TRUE,
    .pair = FALSE,
    .ref_assign = TRUE,
    .unique = FALSE,
    .empty = FALSE,
    .env = parent.frame(),
    .fun_update = FALSE
) {
    l <- eval(substitute(alist(...)))
    rules <- if (.scalar) "V1" else "V"

    assert_list(
        l,
        any.missing = FALSE,
        all.missing = FALSE,
        .var.name = "Input",
        min.len = 1L
    )

    name <- names2(l)
    n_l <- length(l)
    chunks_val <- vector("list", n_l)
    chunks_nm <- vector("list", n_l)
    is_evaluated <- logical(n_l)

    for (i in seq_len(n_l)) {
        li <- l[[i]]
        if (!is.symbol(li)) {
            # Evaluate plain list() / .() calls eagerly so flat fast-path can handle them
            if (
                is.call(li) &&
                    (identical(li[[1L]], as.name("list")) ||
                        identical(li[[1L]], as.name(".")))
            ) {
                if (identical(li[[1L]], as.name("."))) {
                    li[[1L]] <- as.name("list")
                }
                if (!is.na(name[[i]])) {
                    chunks_val[[i]] <- list(eval(li, .env))
                    chunks_nm[[i]] <- name[[i]]
                    is_evaluated[[i]] <- TRUE
                    next
                }
            }
            chunks_val[[i]] <- list(li)
            chunks_nm[[i]] <- name[[i]]
            next
        }

        val <- eval(li, .env)

        # in case 'x <- quote(cls := list()); parse_dots_value(x)'
        if (is.call(val)) {
            chunks_val[[i]] <- list(val)
            chunks_nm[[i]] <- name[[i]]
            next
        }

        # only one level:
        # 'x <- list(Name = "name"); parse_dots_value(obj = x)'
        if (qtestr(val, rules, depth = 1L)) {
            if (is.na(name[[i]])) {
                abort(
                    "Assertion on 'Input' failed: Must be named.",
                    "dots_no_name"
                )
            }

            chunks_val[[i]] <- list(val)
            chunks_nm[[i]] <- name[[i]]
            is_evaluated[[i]] <- TRUE
            # in case 'x <- list(Name = list()); parse_dots_value(x)'
        } else {
            assert_list(
                val,
                "list",
                .var.name = "Input",
                names = if (.unique) "unique" else "named"
            )

            chunks_val[[i]] <- val
            chunks_nm[[i]] <- names2(val)
            is_evaluated[[i]] <- TRUE
        }
    }

    if (n_l == 1L && is_evaluated[[1L]]) {
        ll <- chunks_val[[1L]]
        nm <- chunks_nm[[1L]]
        all_eval <- TRUE
    } else {
        ll <- unlist(chunks_val, recursive = FALSE, use.names = FALSE)
        nm <- unlist(chunks_nm, use.names = FALSE)
        all_eval <- all(is_evaluated)
    }

    # Fast flat path for evaluated plain lists of scalar field values,
    # optionally including .comment and/or empty list() objects
    # (covers bulk Idf$add(), Idf$set(), and single-object Class = list(...) calls)
    n_in <- length(ll)
    if (all_eval && n_in > 0L && (.scalar || .pair) && !anyNA(nm)) {
        lens_per_obj <- lengths(ll, use.names = FALSE)
        if (
            (.empty || all(lens_per_obj > 0L)) &&
                collapse::allv(
                    collapse::vtypes(ll, use.names = FALSE),
                    "list"
                ) &&
                !any(vlapply(ll, is.object, use.names = FALSE))
        ) {
            fnm_list <- lapply(ll, names)
            has_fnm <- !vlapply(fnm_list, is.null, use.names = FALSE)
            flat_vals <- unlist(ll, recursive = FALSE, use.names = FALSE)
            n_flat <- length(flat_vals)

            if (n_flat == 0L) {
                all_fnm <- character(0L)
                vt <- character(0L)
                valid_types <- TRUE
            } else {
                if (all(has_fnm)) {
                    all_fnm <- unlist(fnm_list, use.names = FALSE)
                } else if (!any(has_fnm)) {
                    all_fnm <- rep.int(NA_character_, n_flat)
                } else {
                    fnm_list[!has_fnm] <- lapply(
                        lens_per_obj[!has_fnm],
                        function(k) rep.int(NA_character_, k)
                    )
                    all_fnm <- unlist(fnm_list, use.names = FALSE)
                }

                if (any(has_fnm)) {
                    emp_fn <- collapse::whichv(
                        !is.na(all_fnm) & stri_isempty(all_fnm),
                        TRUE
                    )
                    if (length(emp_fn)) all_fnm[emp_fn] <- NA_character_
                }

                vt <- collapse::vtypes(flat_vals, use.names = FALSE)
                is_null <- vt == "NULL"
                is_chr <- vt == "character"
                is_int <- vt == "integer"
                is_dbl <- vt == "double"
                is_lgl <- vt == "logical"
                valid_types <- all(
                    is_null | is_chr | is_int | is_dbl | is_lgl
                ) &&
                    !any(vlapply(flat_vals, is.object, use.names = FALSE))
            }

            if (valid_types) {
                rle_obj <- seq_len(n_in)
                rle_flat <- rep.int(rle_obj, lens_per_obj)

                # Validate unique non-empty field names per object in ONE C hash pass
                has_dup_fnm <- FALSE
                if (n_flat > 1L && any(has_fnm)) {
                    non_emp <- collapse::whichNA(all_fnm, invert = TRUE)
                    if (length(non_emp) > 1L) {
                        has_dup_fnm <- if (n_in == 1L) {
                            collapse::any_duplicated(all_fnm[non_emp])
                        } else {
                            collapse::any_duplicated(list(
                                rle_flat[non_emp],
                                all_fnm[non_emp]
                            ))
                        }
                    }
                }

                if (!has_dup_fnm) {
                    comment_col <- vector("list", n_in)
                    eff_lens <- lens_per_obj

                    if (n_flat > 0L && any(has_fnm)) {
                        w_cmt <- collapse::whichv(all_fnm, ".comment")
                        if (length(w_cmt)) {
                            cmt_obj <- rle_flat[w_cmt]
                            comment_col[cmt_obj] <- flat_vals[w_cmt]
                            eff_lens[cmt_obj] <- eff_lens[cmt_obj] - 1L
                            keep <- rep.int(TRUE, n_flat)
                            keep[w_cmt] <- FALSE
                            flat_vals <- flat_vals[keep]
                            all_fnm <- all_fnm[keep]
                            rle_flat <- rle_flat[keep]
                            is_null <- is_null[keep]
                            is_chr <- is_chr[keep]
                            is_int <- is_int[keep]
                            is_dbl <- is_dbl[keep]
                            is_lgl <- is_lgl[keep]
                        }
                    }

                    n_val <- length(flat_vals)
                    val_lens <- if (n_val) {
                        lengths(flat_vals, use.names = FALSE)
                    } else {
                        integer(0L)
                    }
                    is_empty_obj <- eff_lens == 0L

                    if (
                        (!n_val || all(is_null | val_lens == 1L)) &&
                            (.empty || !any(is_empty_obj))
                    ) {
                        # When .empty = FALSE, reject any object whose fields are all NULL (delegate to general path)
                        has_all_null <- !.empty &&
                            n_val > 0L &&
                            any(is_null) &&
                            any(
                                collapse::fsum(
                                    !is_null,
                                    rle_flat,
                                    use.g.names = FALSE,
                                    na.rm = FALSE
                                ) ==
                                    0L
                            )

                        if (!has_all_null) {
                            # Validate no NAs in atomic values
                            v_chr <- rep.int(NA_character_, n_val)
                            v_num <- rep.int(NA_real_, n_val)
                            ok_vals <- TRUE
                            has_lgl <- FALSE

                            if (n_val > 0L) {
                                w_chr <- collapse::whichv(is_chr, TRUE)
                                if (length(w_chr)) {
                                    ch <- unlist(
                                        flat_vals[w_chr],
                                        use.names = FALSE
                                    )
                                    if (anyNA(ch)) {
                                        ok_vals <- FALSE
                                    } else {
                                        ch <- stri_trim_both(ch)
                                        emp_ch <- collapse::whichv(
                                            stri_isempty(ch),
                                            TRUE
                                        )
                                        if (length(emp_ch)) {
                                            ch[emp_ch] <- NA_character_
                                        }
                                        v_chr[w_chr] <- ch
                                    }
                                }

                                w_int <- collapse::whichv(is_int, TRUE)
                                if (ok_vals && length(w_int)) {
                                    iv <- unlist(
                                        flat_vals[w_int],
                                        use.names = FALSE
                                    )
                                    if (anyNA(iv)) {
                                        ok_vals <- FALSE
                                    } else {
                                        v_chr[w_int] <- as.character(iv)
                                        v_num[w_int] <- as.double(iv)
                                    }
                                }

                                w_dbl <- collapse::whichv(is_dbl, TRUE)
                                if (ok_vals && length(w_dbl)) {
                                    dv <- unlist(
                                        flat_vals[w_dbl],
                                        use.names = FALSE
                                    )
                                    if (anyNA(dv)) {
                                        ok_vals <- FALSE
                                    } else {
                                        v_num[w_dbl] <- dv
                                        v_chr[w_dbl] <- as.character(dv)
                                    }
                                }

                                w_lgl <- collapse::whichv(is_lgl, TRUE)
                                has_lgl <- length(w_lgl) > 0L
                                if (ok_vals && has_lgl) {
                                    lv <- unlist(
                                        flat_vals[w_lgl],
                                        use.names = FALSE
                                    )
                                    if (anyNA(lv)) {
                                        ok_vals <- FALSE
                                    } else {
                                        v_lgl <- rep.int(NA, n_val)
                                        v_lgl[w_lgl] <- lv
                                        v_chr[w_lgl] <- as.character(lv)
                                    }
                                }
                            }

                            if (ok_vals) {
                                # Parse object LHS names / ..ID once vectorially
                                obj_id <- rep.int(NA_integer_, n_in)
                                obj_nm <- nm
                                has_dd <- collapse::whichv(
                                    startsWith(nm, ".."),
                                    TRUE
                                )
                                if (length(has_dd)) {
                                    is_id <- stri_detect_regex(
                                        nm[has_dd],
                                        "^\\.\\.\\d+$"
                                    )
                                    if (any(is_id)) {
                                        wid <- has_dd[is_id]
                                        id_int <- stri_sub(nm[wid], 3L)
                                        storage.mode(id_int) <- "integer"
                                        obj_id[wid] <- id_int
                                        obj_nm[wid] <- NA_character_
                                    }
                                }

                                if (.unique) {
                                    nid <- obj_id[collapse::whichNA(
                                        obj_id,
                                        invert = TRUE
                                    )]
                                    if (
                                        length(nid) > 1L &&
                                            collapse::any_duplicated(nid)
                                    ) {
                                        assert_integer(
                                            nid,
                                            unique = TRUE,
                                            .var.name = "Input ID"
                                        )
                                    }
                                    nnm <- obj_nm[collapse::whichNA(
                                        obj_nm,
                                        invert = TRUE
                                    )]
                                    if (
                                        length(nnm) > 1L &&
                                            collapse::any_duplicated(nnm)
                                    ) {
                                        assert_character(
                                            nnm,
                                            unique = TRUE,
                                            .var.name = "Input Name"
                                        )
                                    }
                                }

                                # Parse field_index (..N) once vectorially
                                val_fidx <- rep.int(NA_integer_, n_val)
                                if (n_val > 0L && any(has_fnm)) {
                                    dd_fn <- collapse::whichv(
                                        !is.na(all_fnm) &
                                            startsWith(all_fnm, ".."),
                                        TRUE
                                    )
                                    if (length(dd_fn)) {
                                        is_fi <- stri_detect_regex(
                                            all_fnm[dd_fn],
                                            "^\\.\\.\\d+$"
                                        )
                                        if (any(is_fi)) {
                                            wi <- dd_fn[is_fi]
                                            fi_int <- stri_sub(all_fnm[wi], 3L)
                                            storage.mode(fi_int) <- "integer"
                                            val_fidx[wi] <- fi_int
                                            all_fnm[wi] <- NA_character_
                                        }
                                    }
                                }

                                # Insert 1 placeholder row per empty object to match general-path contract
                                if (any(is_empty_obj)) {
                                    out_lens <- eff_lens
                                    w_emp <- collapse::whichv(
                                        is_empty_obj,
                                        TRUE
                                    )
                                    out_lens[w_emp] <- 1L
                                    n_tot <- sum(out_lens)
                                    rle_val <- rep.int(rle_obj, out_lens)
                                    emp_slot <- (cumsum(out_lens) -
                                        out_lens +
                                        1L)[w_emp]
                                    non_emp_slot <- rep.int(TRUE, n_tot)
                                    non_emp_slot[emp_slot] <- FALSE
                                    ns <- collapse::whichv(non_emp_slot, TRUE)

                                    out_fidx <- rep.int(NA_integer_, n_tot)
                                    out_fnm <- rep.int(NA_character_, n_tot)
                                    out_vchr <- rep.int(NA_character_, n_tot)
                                    out_vnum <- rep.int(NA_real_, n_tot)
                                    if (n_val > 0L) {
                                        out_fidx[ns] <- val_fidx
                                        out_fnm[ns] <- all_fnm
                                        out_vchr[ns] <- v_chr
                                        out_vnum[ns] <- v_num
                                    }
                                    if (has_lgl) {
                                        out_vlgl <- rep.int(NA, n_tot)
                                        if (n_val > 0L) out_vlgl[ns] <- v_lgl
                                    }
                                } else {
                                    out_lens <- eff_lens
                                    n_tot <- n_val
                                    rle_val <- rle_flat
                                    out_fidx <- val_fidx
                                    out_fnm <- all_fnm
                                    out_vchr <- v_chr
                                    out_vnum <- v_num
                                    if (has_lgl) out_vlgl <- v_lgl
                                }

                                obj <- list(
                                    rleid = rle_obj,
                                    each_rleid = rep.int(1L, n_in),
                                    id = obj_id,
                                    name = obj_nm,
                                    comment = comment_col,
                                    is_ref = rep.int(FALSE, n_in),
                                    lhs_sgl = rep.int(FALSE, n_in),
                                    rhs_sgl = rep.int(TRUE, n_in),
                                    is_empty = is_empty_obj
                                )
                                val <- list(
                                    rleid = rle_val,
                                    each_rleid = rep.int(1L, n_tot),
                                    id = rep.int(obj_id, out_lens),
                                    name = rep.int(obj_nm, out_lens),
                                    field_index = out_fidx,
                                    field_name = out_fnm,
                                    value_chr = out_vchr,
                                    value_num = out_vnum
                                )
                                if (has_lgl) {
                                    val$value_lgl <- out_vlgl
                                }
                                setDT(obj)
                                setDT(val)
                                return(list(object = obj, value = val))
                            }
                        }
                    }
                }
            }
        }
    }

    dt_in <- data.table(
        rleid = seq_along(ll),
        id = list(NA_integer_),
        name = as.list(nm),
        comment = list(),
        field_index = list(NA_integer_),
        field_name = list(NA_character_),
        value_chr = list(NA_character_),
        value_num = list(NA_real_),
        value_lgl = list(NA),
        is_empty = FALSE,
        is_ref = FALSE,
        lhs_sgl = FALSE,
        rhs_sgl = TRUE,
        is_id = FALSE
    )

    i <- 1L
    for (i in dt_in$rleid) {
        li <- ll[[i]]
        # symbol has already evaluated in previous step
        if (!is.call(li)) {
            evaluated <- TRUE
            # stop if not named
            if (is.na(dt_in$name[[i]])) {
                abort(
                    "Assertion on 'Input' failed: Must be named.",
                    "dots_no_name"
                )
            }
            val <- li

            # for '..ID = list()'
            name <- nm[[i]]
            if (
                startsWith(name, "..") &&
                    stri_detect_regex(name, "^\\.\\.\\d+$")
            ) {
                id <- stri_sub(name, 3L)
                storage.mode(id) <- "integer"
                set(dt_in, i, "id", list(id))
                set(dt_in, i, "name", list(NA_character_))
            }
            # if `-`, `{`, `(` and other special function calls, len will be 2
        } else {
            evaluated <- FALSE

            # for .()
            if (li[[1L]] == ".") {
                li[[1L]] <- as.name("list")
            }

            if (li[[1L]] == ":=") {
                if (!.ref_assign) {
                    abort(
                        "Assertion on 'Input' failed: ':=' is not allowed in this context",
                        "dots_ref"
                    )
                }
                # for 'ClassName := list()'
                if (length(li[[2L]]) == 1L) {
                    set(dt_in, i, "name", list(as.character(li[[2L]])))
                    # indicate that LHS is a single name
                    set(dt_in, i, "lhs_sgl", TRUE)
                    # for 'c(Obj, Obj) := list()'
                } else if (as.character(li[[2L]][[1L]]) %chin% c("c", ".")) {
                    li[[2L]][[1L]] <- as.name("c")
                    name <- eval(li[[2L]], .env)
                    name <- assert_valid_type(name, "ID | Name | Index")
                    if (is.character(name)) {
                        set(dt_in, i, "name", list(name))
                        set(
                            dt_in,
                            i,
                            "id",
                            list(rep(NA_integer_, length(name)))
                        )
                    } else {
                        set(dt_in, i, "id", list(name))
                        set(
                            dt_in,
                            i,
                            "name",
                            list(rep(NA_character_, length(name)))
                        )
                    }
                    # for '..(Cls) := list()'
                } else if (as.character(li[[2L]][[1L]]) == "..") {
                    li[[2L]][[1L]] <- as.name("c")
                    name <- eval(li[[2L]], .env)
                    name <- assert_valid_type(
                        name,
                        "Name",
                        len = 1L,
                        type = "name"
                    )
                    set(dt_in, i, "name", list(name))
                    # indicate that LHS is a single name
                    set(dt_in, i, "lhs_sgl", TRUE)
                } else {
                    abort(
                        "Assertion on 'Input' failed: LHS of ':=' must start with '.()', 'c()', or '..()'",
                        "dots_ref_lhs"
                    )
                }

                set(dt_in, i, "is_ref", TRUE)

                li <- li[[3L]]

                # for .()
                if (!is.symbol(li) && li[[1L]] == ".") {
                    li[[1L]] <- as.name("list")
                }
            } else {
                # 'Name = list()', '..ID = list()'
                # stop if not named
                if (is.na(nm[[i]])) {
                    abort(
                        "Assertion on 'Input' failed: Must be named.",
                        "dots_no_name"
                    )
                }

                # for '..ID = list()'
                name <- nm[[i]]
                if (
                    startsWith(name, "..") &&
                        stri_detect_regex(name, "^\\.\\.\\d+$")
                ) {
                    id <- stri_sub(name, 3L)
                    storage.mode(id) <- "integer"
                    set(dt_in, i, "id", list(id))
                    set(dt_in, i, "name", list(NA_character_))
                    # for 'Name = list()'
                } else {
                    set(dt_in, i, "name", list(name))
                }
            }
        }

        if (!evaluated) {
            val <- eval(li, .env)
        }
        type <- c("character", "integer", "double", "logical", "null")
        if (.fun_update) {
            type <- c(type, "formula", "function")
        }
        assert_list(val, type, .var.name = "Input", all.missing = .empty)

        # check if empty list: 'list()'
        if (identical(val, list())) {
            set(dt_in, i, "is_empty", TRUE)
            pad_empty_pair_values(dt_in, i, .pair)
            next
        }

        fld_nm <- names(val)
        if (is.null(fld_nm)) {
            fld_nm <- character(length(val))
        } else {
            assert_character(
                fld_nm[!stri_isempty(fld_nm)],
                unique = TRUE,
                .var.name = "Field Name"
            )
        }

        # handle '.comment'
        iscmt <- collapse::whichv(fld_nm, ".comment")
        if (length(iscmt)) {
            set(dt_in, i, "comment", list(val[iscmt]))

            val <- val[-iscmt]
            fld_nm <- fld_nm[-iscmt]

            # check if .comment only
            if (identical(unname(val), list())) {
                set(dt_in, i, "is_empty", TRUE)
                pad_empty_pair_values(dt_in, i, .pair)
                next
            }
        }

        fld_idx <- rep.int(NA_integer_, length(fld_nm))

        # check if ".." notation
        isidx <- startsWith(fld_nm, "..") &
            stri_detect_regex(fld_nm, "^\\.\\.\\d+$")
        if (any(isidx)) {
            fld_idx[isidx] <- {
                id <- stri_sub(fld_nm[isidx], 3L)
                storage.mode(id) <- "integer"
                id
            }
            fld_nm[isidx] <- NA_character_
        }
        fld_nm[stri_isempty(fld_nm)] <- NA_character_

        set(dt_in, i, "field_name", list(fld_nm))
        set(dt_in, i, "field_index", list(fld_idx))

        # check if NULL
        isnull <- vlapply(val, is.null, use.names = FALSE)
        isupdate <- vlapply(val, is_idf_value_updater, use.names = FALSE)

        if (any(isupdate)) {
            if (.scalar || !.pair) {
                abort(
                    "Functional field updates are only supported for paired field value inputs.",
                    "dots_update"
                )
            }
            if (!has_names(dt_in, "value_update")) {
                set(
                    dt_in,
                    NULL,
                    "value_update",
                    rep(list(list(NULL)), nrow(dt_in))
                )
            }
        }

        # make sure no NA and scalar if necessary
        qassertr(val[!isnull & !isupdate], rules, .var.name = "Field Value")

        # separate character and numeric value
        if (.scalar) {
            val[isnull] <- list(NA_character_)
            isnum <- vlapply(val, is.numeric, use.names = FALSE)
            islgl <- vlapply(val, is.logical, use.names = FALSE)

            val_chr <- stri_trim_both(unlist(val, FALSE, FALSE))
            val_chr[stri_isempty(val_chr)] <- NA_character_
            val_num <- rep.int(NA_real_, length(val_chr))
            val_num[isnum] <- unlist(val[isnum], FALSE, FALSE)
            val_lgl <- rep.int(NA, length(val_chr))
            val_lgl[islgl] <- unlist(val[islgl], FALSE, FALSE)

            set(dt_in, i, "value_chr", val_chr)
            set(dt_in, i, "value_num", val_num)
            set(dt_in, i, "value_lgl", val_lgl)
        } else if (!.pair) {
            val[isnull] <- list(NA_character_)
            isnum <- vlapply(val, is.numeric, use.names = FALSE)
            islgl <- vlapply(val, is.logical, use.names = FALSE)

            len <- lengths(val, use.names = FALSE)

            # indicate if vector value input
            if (any(len > 1L)) {
                set(dt_in, i, "rhs_sgl", FALSE)
            }

            val_chr <- lapply(val, function(x) {
                x <- stri_trim_both(x)
                x[stri_isempty(x)] <- NA_character_
                x
            })
            val_num <- lapply(len, function(n) rep.int(NA_real_, n))
            val_num[isnum] <- lapply(val[isnum], as.double)
            val_lgl <- lapply(len, function(n) rep.int(NA, n))
            val_lgl[islgl] <- lapply(val[islgl], as.logical)

            set(dt_in, i, "value_chr", list(list(val_chr)))
            set(dt_in, i, "value_num", list(list(val_num)))
            set(dt_in, i, "value_lgl", list(list(val_lgl)))

            # make sure id/name are paired with field values
        } else {
            len_obj <- length(.subset2(dt_in$name, i))
            len_val <- lengths(val, use.names = FALSE)
            len_val[isupdate] <- 1L
            len <- max(len_obj, len_val)

            # indicate if vector value input
            if (any(len_val > 1L)) {
                set(dt_in, i, "rhs_sgl", FALSE)
            }

            # check the length of objects
            if (len_obj != len) {
                if (len_obj != 1L) {
                    abort(
                        paste0(
                            "Assertion on 'Field Value' failed, element ",
                            i,
                            " at position ",
                            which(len_val > 1L & len_obj != len)[[1L]],
                            ": ",
                            "Length of field value {",
                            len_val[len_val > 1L & len_obj != len_val][[1L]],
                            "} ",
                            "must be the same as the ",
                            "length of ID/Name {",
                            len_obj,
                            "}."
                        ),
                        "dots_pair_length"
                    )
                    # 'Object = list(Fld = c(Val1, Val2))'
                } else if (!.subset2(dt_in$is_ref, i)) {
                    abort(
                        paste0(
                            "Assertion on 'Field Value' failed, element ",
                            i,
                            " at position ",
                            which(len_val > 1L)[[1L]],
                            ". ",
                            "Must be of length == 1, but has length ",
                            len_val[len_val > 1L][[1L]],
                            "."
                        ),
                        "dots_pair_length"
                    )
                }
                set(dt_in, i, "id", list(rep.int(dt_in$id[[i]], len)))
                set(dt_in, i, "name", list(rep.int(dt_in$name[[i]], len)))
            }

            # Fill flat row-major vectors directly (avoiding 3x data.table::transpose!)
            n_fld_i <- length(val)
            mat_chr <- rep.int(NA_character_, n_fld_i * len)
            mat_num <- rep.int(NA_real_, n_fld_i * len)
            mat_lgl <- rep.int(NA, n_fld_i * len)
            for (k in seq_len(n_fld_i)) {
                v <- val[[k]]
                lv <- len_val[[k]]
                pos_k <- seq.int(k, by = n_fld_i, length.out = len)
                if (isupdate[[k]] || is.null(v)) {
                    next
                } else if (lv == 1L) {
                    if (is.character(v)) {
                        v <- stri_trim_both(v)
                        if (stri_isempty(v)) {
                            v <- NA_character_
                        }
                        mat_chr[pos_k] <- v
                    } else if (is.logical(v)) {
                        mat_chr[pos_k] <- as.character(v)
                        mat_lgl[pos_k] <- v
                    } else {
                        mat_chr[pos_k] <- as.character(v)
                        mat_num[pos_k] <- as.double(v)
                    }
                } else if (lv == len) {
                    if (is.character(v)) {
                        v <- stri_trim_both(v)
                        v[stri_isempty(v)] <- NA_character_
                        mat_chr[pos_k] <- v
                    } else if (is.logical(v)) {
                        mat_chr[pos_k] <- as.character(v)
                        mat_lgl[pos_k] <- v
                    } else {
                        mat_chr[pos_k] <- as.character(v)
                        mat_num[pos_k] <- as.double(v)
                    }
                } else {
                    abort(
                        paste0(
                            "Assertion on 'Field Value' failed, element ",
                            i,
                            " at position ",
                            which(len_val == lv)[1L],
                            ": ",
                            "Length of field value {",
                            lv,
                            "} ",
                            "must be the same as the ",
                            "length of ID/Name {",
                            len,
                            "}."
                        ),
                        "dots_pair_length"
                    )
                }
            }

            set(dt_in, i, "value_chr", list(mat_chr))
            set(dt_in, i, "value_num", list(mat_num))
            set(dt_in, i, "value_lgl", list(mat_lgl))

            if (has_names(dt_in, "value_update")) {
                upd_lst <- lapply(seq_len(n_fld_i), function(k) {
                    if (isupdate[[k]]) {
                        rep(list(val[[k]]), len)
                    } else {
                        rep(list(NULL), len)
                    }
                })
                if (n_fld_i == 1L) {
                    set(dt_in, i, "value_update", list(list(upd_lst[[1L]])))
                } else {
                    set(
                        dt_in,
                        i,
                        "value_update",
                        list(list(transpose(upd_lst)))
                    )
                }
            }
        }
    }

    # make sure id/name is unique
    if (.unique) {
        id <- viapply(dt_in$id, .subset2, 1L, use.names = FALSE)
        assert_integer(id[!is.na(id)], unique = TRUE, .var.name = "Input ID")

        nm <- vcapply(dt_in$name, .subset2, 1L, use.names = FALSE)
        assert_character(
            nm[!is.na(nm)],
            unique = TRUE,
            .var.name = "Input Name"
        )
    }

    len_obj <- lengths(dt_in$id, use.names = FALSE)
    len_fld <- lengths(dt_in$field_index, use.names = FALSE)

    obj <- list(
        rleid = rep.int(dt_in$rleid, len_obj),
        each_rleid = sequence(len_obj),
        id = unlist(dt_in$id, FALSE, FALSE),
        name = unlist(dt_in$name, FALSE, FALSE),
        comment = rep(dt_in$comment, len_obj),
        is_ref = rep.int(dt_in$is_ref, len_obj),
        lhs_sgl = rep.int(dt_in$lhs_sgl, len_obj),
        rhs_sgl = rep.int(dt_in$rhs_sgl, len_obj),
        is_empty = rep.int(dt_in$is_empty, len_obj)
    )
    setDT(obj)

    fld_rep_per_obj <- rep.int(len_fld, len_obj)
    rleid_val <- rep.int(dt_in$rleid, len_obj * len_fld)
    each_rleid <- rep.int(sequence(len_obj), fld_rep_per_obj)
    id_val <- rep.int(obj$id, fld_rep_per_obj)
    nm_val <- rep.int(obj$name, fld_rep_per_obj)
    fidx_val <- unlist(rep(dt_in$field_index, len_obj), FALSE, FALSE)
    fnm_val <- unlist(rep(dt_in$field_name, len_obj), FALSE, FALSE)

    if (.scalar) {
        val <- list(
            rleid = rleid_val,
            each_rleid = each_rleid,
            id = id_val,
            name = nm_val,
            field_index = fidx_val,
            field_name = fnm_val,
            value_chr = unlist(rep(dt_in$value_chr, len_obj), FALSE, FALSE),
            value_num = unlist(rep(dt_in$value_num, len_obj), FALSE, FALSE),
            value_lgl = unlist(rep(dt_in$value_lgl, len_obj), FALSE, FALSE)
        )
    } else if (!.pair) {
        # Should treat one-row input specially. Otherwise, vector field value input
        # will be unlisted
        if (length(len_fld) == 1L && len_fld == 1L) {
            val <- list(
                rleid = rleid_val,
                each_rleid = each_rleid,
                id = id_val,
                name = nm_val,
                field_index = fidx_val,
                field_name = fnm_val,
                value_chr = rep(unlist(dt_in$value_chr, FALSE, FALSE), len_obj),
                value_num = rep(unlist(dt_in$value_num, FALSE, FALSE), len_obj),
                value_lgl = rep(unlist(dt_in$value_lgl, FALSE, FALSE), len_obj)
            )
        } else {
            val <- list(
                rleid = rleid_val,
                each_rleid = each_rleid,
                id = id_val,
                name = nm_val,
                field_index = fidx_val,
                field_name = fnm_val,
                value_chr = unlist(rep(dt_in$value_chr, len_obj), FALSE, FALSE),
                value_num = unlist(rep(dt_in$value_num, len_obj), FALSE, FALSE),
                value_lgl = unlist(rep(dt_in$value_lgl, len_obj), FALSE, FALSE)
            )
        }
    } else {
        val <- list(
            rleid = rleid_val,
            each_rleid = each_rleid,
            id = id_val,
            name = nm_val,
            field_index = fidx_val,
            field_name = fnm_val,
            value_chr = unlist(dt_in$value_chr, FALSE, FALSE),
            value_num = unlist(dt_in$value_num, FALSE, FALSE),
            value_lgl = unlist(dt_in$value_lgl, FALSE, FALSE)
        )
    }
    setDT(val)

    if (has_names(dt_in, "value_update")) {
        value_update <- unlist(
            lapply(seq_len(nrow(dt_in)), function(i) {
                upd <- dt_in$value_update[[i]]
                flat <- flatten_idf_value_updaters(upd)
                if (
                    is.null(upd) ||
                        !any(vlapply(
                            flat,
                            is_idf_value_updater,
                            use.names = FALSE
                        ))
                ) {
                    rep(list(NULL), len_obj[[i]] * len_fld[[i]])
                } else {
                    flat
                }
            }),
            recursive = FALSE,
            use.names = FALSE
        )

        if (length(value_update) != nrow(val)) {
            abort(
                "Internal error when parsing functional field updates.",
                "dots_update"
            )
        }

        set(val, NULL, "value_update", lapply(value_update, list))
    }

    if (
        has_names(val, "value_lgl") &&
            collapse::allNA(unlist(
                val$value_lgl,
                recursive = TRUE,
                use.names = FALSE
            ))
    ) {
        set(val, NULL, "value_lgl", NULL)
    }

    list(object = obj, value = val)
}
# }}}
# expand_idf_dots_value {{{
#' Parse object field values given in list format
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#'
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#'
#' @param ... Lists of object definitions. Each list should be named
#'        with a valid class/object id/name. ID should be denoted in style
#'        `..ID`. There is a special element `.comment` in each list, which will
#'        be used as new comments of the object. If `.ref_assign` is `TRUE`,
#'        `:=` can be used to group ids/names:
#'
#' * When `.type` equals `"class"`, LHS multiple class indices/names should be
#'   wrapped by `.()`, `c()`.
#' * When `.type` equals `"object"`, LHS multiple object ids/names should be
#'   wrapped by `.()` or `c()`. LHS **SINGLE** class name should be
#'   wrapped by `..()`.
#'
#' @param .type Should be either `"class"` or `"object"`. If `"class"`,
#'        id/name of each input will be treated as class index/name. If `"object"`,
#'        id/name of each input will be treated as object id/name.
#'
#' @param .complete If `TRUE`, make sure the returned field number meets the
#'        `\min-fields` requirement. Default: `TRUE`
#'
#' @param .all If `TRUE`, make sure the all possible fields are returned.
#'        Default: `FALSE`.
#'
#' @param .scalar If `TRUE`, make sure the value of each field in the object is a
#'        scalar value. If `FALSE`, `value_chr` and `value_num` column will be
#'        list type. Default: `TRUE`.
#'
#' @param .pair Only works when `.scalar` is `FALSE`. If `.pair` is `TRUE`,
#'        vector field values will be paired to each id/name on the LHS. In this
#'        case, `value_chr` and `value_num` will be character type and double
#'        type, respectively. When there is only one id/name on the LHS, it will
#'        be replicated to match the length of the value vector. Default: `FALSE`.
#'
#' @param .ref_assign If `TRUE`, allow using `:=` to gather multiple
#'        classes/objects on the LHS when defining the objects. Default: `TRUE`.
#'
#' @param .unique If `TRUE`, make sure there are no duplicated classes/objects in
#'        the input. Default: `FALSE`.
#'
#' @param .empty If `TRUE`, allow using an empty list, i.e. `list()` to define an
#'        object with all default values. Default: `TRUE`.
#'
#' @param .default If `TRUE`, all empty fields will be filled with default
#'        values if possible. Default: `TRUE`.
#'
#' @param .env An environment specifying the environment to evaluate the `...`.
#'        Default: [parent.frame()].
#'
#' @return A named list of 2 element `object` and `value` which is a
#' [data.table::data.table()] with object data and value data respectively.
#'
#' @keywords internal
#' @export
expand_idf_dots_value <- function(
    idd_env,
    idf_env,
    ...,
    .type = "class",
    .complete = TRUE,
    .all = FALSE,
    .scalar = TRUE,
    .pair = FALSE,
    .ref_assign = TRUE,
    .unique = TRUE,
    .empty = TRUE,
    .default = TRUE,
    .env = parent.frame()
) {
    .type <- match.arg(.type, c("class", "object"))

    l <- parse_dots_value(
        ...,
        .scalar = .scalar,
        .pair = .pair,
        .ref_assign = .ref_assign,
        .unique = .unique,
        .empty = .empty,
        .env = .env,
        .fun_update = .type == "object"
    )

    # indicate if single field value
    .sgl <- .scalar || (!.scalar && .pair)

    obj <- l$object
    val <- l$value

    # add new objects in specified classes {{{
    if (.type == "class") {
        idd_cache <- get_idd_cache(idd_env)

        # update rleid
        has_rep_er <- !collapse::allv(obj$each_rleid, 1L)
        if (has_rep_er) {
            raw_val_rleid <- val$rleid
            raw_val_each_rleid <- val$each_rleid
            set(obj, NULL, "rleid", rleid(obj$rleid, obj$each_rleid))
            set(val, NULL, "rleid", rleid(val$rleid, val$each_rleid))
        }
        set(obj, NULL, "each_rleid", NULL)
        set(val, NULL, "each_rleid", NULL)

        setnames(obj, c("id", "name"), c("class_id", "class_name"))
        setnames(val, c("id", "name"), c("class_id", "class_name"))

        # verify class index and name
        rc <- match_idd_class(
            idd_env,
            obj$class_id,
            obj$class_name,
            cache = idd_cache
        )
        set(obj, NULL, "class_id", rc$class_id)
        set(obj, NULL, "class_name", rc$class_name)

        # if unique, should compare after class name has been matched
        if (.unique && collapse::any_duplicated(obj$class_id)) {
            dup_i <- collapse::whichv(duplicated(obj$class_id), TRUE)[[1L]]
            abort(
                paste0(
                    "Assertion on 'Input' failed: Must have unique class names, but element ",
                    dup_i,
                    " {",
                    obj$class_name[[dup_i]],
                    "} is duplicated."
                ),
                "dots_dup_name"
            )
        }

        # obj$rleid is 1..nrow(obj), so propagate class_id/class_name by direct index
        set(val, NULL, "class_id", obj$class_id[val$rleid])
        set(val, NULL, "class_name", obj$class_name[val$rleid])

        # handle empty objects
        val_emp <- NULL
        if (.empty && length(i <- collapse::whichv(obj$is_empty, TRUE))) {
            val_emp <- init_idf_value(
                idd_env,
                idf_env,
                obj$class_name[i],
                underscore = TRUE,
                complete = .complete,
                all = .all,
                default = .default,
                id = FALSE
            )
            # keep original rleid
            add_joined_cols(
                data.table(rleid = i, object_rleid = seq_along(i)),
                val_emp,
                c(rleid = "object_rleid"),
                "rleid"
            )
            val <- val[!J(i), on = "rleid"]
            has_rep_er <- FALSE
            idd_cache <- get_idd_cache(idd_env)
        }

        if (nrow(val)) {
            can_rep_match <- FALSE
            if (has_rep_er) {
                if (collapse::allv(val$class_id, val$class_id[[1L]])) {
                    can_rep_match <- TRUE
                } else {
                    g_raw <- collapse::GRP(
                        raw_val_rleid,
                        sort = FALSE,
                        return.groups = FALSE,
                        return.order = FALSE
                    )
                    can_rep_match <- all(
                        collapse::fmin(
                            val$class_id,
                            g_raw,
                            use.g.names = FALSE,
                            na.rm = FALSE
                        ) ==
                            collapse::fmax(
                                val$class_id,
                                g_raw,
                                use.g.names = FALSE,
                                na.rm = FALSE
                            )
                    )
                }
            }
            if (can_rep_match) {
                matched_flds <- match_rep_idd_field(
                    idd_env,
                    val,
                    rle = raw_val_rleid,
                    each_rle = raw_val_each_rleid,
                    cache = idd_cache
                )
                set(
                    val,
                    NULL,
                    c("field_id", "field_index", "field_name"),
                    matched_flds
                )
            } else {
                val <- match_idd_field(idd_env, val, cache = idd_cache)
            }
            idd_cache <- get_idd_cache(idd_env)

            # complete fields if necessary {{{
            if (.all || .complete) {
                g_rle <- collapse::GRP(
                    val$rleid,
                    sort = FALSE,
                    return.groups = TRUE,
                    return.order = FALSE
                )
                rle_u <- grp_group_values(g_rle)
                cls_u <- obj$class_id[rle_u]
                max_fi <- collapse::fmax(
                    val$field_index,
                    g_rle,
                    use.g.names = FALSE,
                    na.rm = FALSE
                )

                exp_fld <- expand_idd_fields(
                    idd_env,
                    cls_u,
                    max_fi,
                    all = .all,
                    cache = idd_cache
                )
                fld_dt <- idd_env$field
                acc_num <- exp_fld$acc_num
                out_fidx <- exp_fld$field_index
                fld_rows <- exp_fld$fld_rows
                n_out <- length(out_fidx)

                pos <- exp_fld$slot_offset[g_rle$group.id] + val$field_index
                if (.sgl) {
                    out_vchr <- rep.int(NA_character_, n_out)
                    out_vnum <- rep.int(NA_real_, n_out)
                    out_vchr[pos] <- val$value_chr
                    out_vnum[pos] <- val$value_num
                } else {
                    out_vchr <- vector("list", n_out)
                    out_vnum <- vector("list", n_out)
                    out_vchr[pos] <- val$value_chr
                    out_vnum[pos] <- val$value_num
                }

                has_lgl <- has_names(val, "value_lgl")
                out_list <- list(
                    rleid = rep.int(rle_u, acc_num),
                    class_id = rep.int(cls_u, acc_num),
                    class_name = rep.int(obj$class_name[rle_u], acc_num),
                    object_id = rep.int(NA_integer_, n_out),
                    object_name = rep.int(NA_character_, n_out),
                    field_id = fld_dt$field_id[fld_rows],
                    field_index = out_fidx,
                    field_name = fld_dt$field_name[fld_rows],
                    value_id = rep.int(NA_integer_, n_out),
                    value_chr = out_vchr,
                    value_num = out_vnum
                )
                if (has_lgl) {
                    out_vlgl <- if (.sgl) {
                        rep.int(NA, n_out)
                    } else {
                        vector("list", n_out)
                    }
                    out_vlgl[pos] <- val$value_lgl
                    out_list$value_lgl <- out_vlgl
                }
                val <- out_list
                setDT(val)
            } else {
                # complete id column
                set(
                    val,
                    NULL,
                    c("object_id", "object_name", "value_id"),
                    list(NA_integer_, NA_character_, NA_integer_)
                )
            }
            # }}}

            # assign default value if necessary
            # only possible for scalar field value
            if (.default && .sgl) {
                val <- assign_idf_value_default(idd_env, idf_env, val)
            }
        }

        # combine
        if (!is.null(val_emp) && nrow(val_emp)) {
            if (nrow(val)) {
                val <- rbindlist(
                    list(val, val_emp),
                    use.names = TRUE,
                    fill = TRUE
                )
                # keep input order
                setorderv(val, "rleid")
            } else {
                val <- val_emp
            }
        }

        # complete object table
        set(obj, NULL, c("is_ref", "lhs_sgl", "rhs_sgl", "is_empty"), NULL)
        set(
            obj,
            NULL,
            c("object_id", "object_name", "object_name_lower"),
            list(NA_integer_, NA_character_, NA_character_)
        )

        # keep column order
        setcolorder(
            obj,
            c(
                "rleid",
                "class_id",
                "class_name",
                "object_id",
                "object_name",
                "object_name_lower",
                "comment"
            )
        )
        setcolorder(
            val,
            c(
                "rleid",
                "class_id",
                "class_name",
                "object_id",
                "object_name",
                "field_id",
                "field_index",
                "field_name",
                "value_id",
                "value_chr",
                "value_num"
            )
        )
        # }}}
        # modify existing objects {{{
    } else if (.type == "object") {
        idd_cache <- get_idd_cache(idd_env)

        # separate class input and object input
        # for class input {{{
        if (!(.ref_assign && any(obj$lhs_sgl))) {
            cls_obj <- NULL
            cls_val <- NULL
            obj_val <- val
        } else {
            # separate class input and object input
            w_cls <- collapse::whichv(obj$lhs_sgl, TRUE)
            if (length(w_cls) == nrow(obj)) {
                cls <- obj
                obj <- obj[0L]
            } else {
                cls <- obj[w_cls]
                obj <- obj[-w_cls]
            }

            # match class name
            g_cls <- collapse::GRP(
                cls$rleid,
                sort = FALSE,
                return.groups = TRUE,
                return.order = FALSE
            )
            cf <- g_cls$group.starts
            cls_in_rleid <- grp_group_values(g_cls)
            cls_in_nm <- cls$name[cf]
            cls_in_emp <- cls$is_empty[cf]
            cls_in_rhs_sgl <- cls$rhs_sgl[cf]
            cls_in_num <- g_cls$group.sizes

            idf_obj <- idf_env$object
            cls_dt <- idd_env$class
            m_cls <- match_idd_class_idx(idd_env, cls_in_nm, cache = idd_cache)
            fast_cls_obj <- FALSE
            if (!anyNA(m_cls) && idd_cache$class_id_seq && nrow(idf_obj)) {
                cids <- cls_dt$class_id[m_cls]
                if (length(cids) == 1L) {
                    obj_rows <- collapse::whichv(idf_obj$class_id, cids)
                    if (length(obj_rows)) {
                        n_o <- length(obj_rows)
                        cls_obj <- list(
                            rleid = rep.int(cls_in_rleid, n_o),
                            class_id = rep.int(cids, n_o),
                            class_name = rep.int(
                                cls_dt$class_name[[m_cls]],
                                n_o
                            ),
                            object_id = idf_obj$object_id[obj_rows],
                            object_name = idf_obj$object_name[obj_rows],
                            object_name_lower = idf_obj$object_name_lower[
                                obj_rows
                            ],
                            comment = idf_obj$comment[obj_rows]
                        )
                        setDT(cls_obj)
                        cls_in_cid <- cids
                        cls_in_cname <- cls_dt$class_name[[m_cls]]
                        cls_in_obj_num <- n_o
                        fast_cls_obj <- TRUE
                    }
                } else {
                    obj_rows_list <- lapply(cids, function(cid) {
                        collapse::whichv(idf_obj$class_id, cid)
                    })
                    obj_counts <- lengths(obj_rows_list, use.names = FALSE)
                    if (all(obj_counts > 0L)) {
                        all_rows <- unlist(obj_rows_list, use.names = FALSE)
                        cls_obj <- list(
                            rleid = rep.int(cls_in_rleid, obj_counts),
                            class_id = rep.int(cids, obj_counts),
                            class_name = rep.int(
                                cls_dt$class_name[m_cls],
                                obj_counts
                            ),
                            object_id = idf_obj$object_id[all_rows],
                            object_name = idf_obj$object_name[all_rows],
                            object_name_lower = idf_obj$object_name_lower[
                                all_rows
                            ],
                            comment = idf_obj$comment[all_rows]
                        )
                        setDT(cls_obj)
                        cls_in_cid <- cids
                        cls_in_cname <- cls_dt$class_name[m_cls]
                        cls_in_obj_num <- obj_counts
                        fast_cls_obj <- TRUE
                    }
                }
            }

            cls_in <- list(
                rleid = cls_in_rleid,
                class_name = cls_in_nm,
                is_empty = cls_in_emp,
                rhs_sgl = cls_in_rhs_sgl,
                num = cls_in_num
            )
            setDT(cls_in)

            if (fast_cls_obj) {
                set(
                    cls_in,
                    NULL,
                    c("class_id", "class_name", "obj_num"),
                    list(cls_in_cid, cls_in_cname, cls_in_obj_num)
                )
            } else {
                add_rleid(cls_in, "class")
                cls_obj <- get_idf_object(
                    idd_env,
                    idf_env,
                    cls_in$class_name,
                    underscore = TRUE
                )
                add_joined_cols(
                    cls_in,
                    cls_obj,
                    c("rleid" = "class_rleid"),
                    "rleid"
                )
                if ("class_name_us" %chin% names(cls_obj)) {
                    set(cls_obj, NULL, "class_name_us", NULL)
                }

                # update class id and class name
                g_co <- collapse::GRP(
                    cls_obj$rleid,
                    sort = FALSE,
                    return.groups = TRUE,
                    return.order = FALSE
                )
                co_first <- g_co$group.starts
                add_joined_cols(
                    data.table(
                        rleid = grp_group_values(g_co),
                        class_id = cls_obj$class_id[co_first],
                        class_name = cls_obj$class_name[co_first],
                        num = g_co$group.sizes
                    ),
                    cls_in,
                    "rleid",
                    c(
                        "class_id" = "class_id",
                        "class_name" = "class_name",
                        "obj_num" = "num"
                    )
                )
            }

            # when paired, if multiple field values, the length of field value
            # vector should be the same as number of objects in that class
            if (
                !.scalar &&
                    .pair &&
                    length(
                        inv_i <- collapse::whichv(
                            cls_in$num > 1L & cls_in$num != cls_in$obj_num,
                            TRUE
                        )
                    )
            ) {
                i1 <- inv_i[[1L]]
                abort(
                    paste0(
                        "Assertion on 'Field Value' failed on element ",
                        cls_in$rleid[[i1]],
                        ". When LHS of ':=' is a class name, ",
                        "the length of each field value vector {",
                        cls_in$num[[i1]],
                        "} must be the same as number of objects in that class {",
                        cls_in$obj_num[[i1]],
                        "}. "
                    ),
                    "dots_pair_length"
                )
            }

            # separate class value input and object value input
            if (!nrow(obj)) {
                cls_val <- val
                obj_val <- val[0L]
            } else {
                is_cv <- val$rleid %iin% cls_in$rleid
                cls_val <- val[is_cv]
                obj_val <- val[-is_cv]
            }

            # extract values for empty input
            # empty here means to extract all objects in that class
            cls_obj_emp <- NULL
            cls_val_emp <- NULL
            if (.empty && any(cls_in$is_empty)) {
                emp_rles <- cls_in$rleid[cls_in$is_empty]
                is_co_emp <- cls_obj$rleid %iin% emp_rles
                cls_obj_emp <- cls_obj[is_co_emp]
                cls_obj <- cls_obj[-is_co_emp]

                cls_val_emp <- get_idf_value(
                    idd_env,
                    idf_env,
                    cls_in$class_id[cls_in$is_empty],
                    complete = .complete,
                    all = .all
                )
                set(
                    cls_val_emp,
                    NULL,
                    "rleid",
                    rep(emp_rles, table(cls_val_emp$rleid))
                )

                # assign default value if necessary
                if (.sgl) {
                    if (.default) {
                        cls_val_emp <- assign_idf_value_default(
                            idd_env,
                            idf_env,
                            cls_val_emp
                        )
                    }
                } else {
                    set(
                        cls_val_emp,
                        NULL,
                        c("value_chr", "value_num"),
                        list(
                            as.list(cls_val_emp$value_chr),
                            as.list(cls_val_emp$value_num)
                        )
                    )
                }
                set(cls_val_emp, NULL, ".is_dirty", TRUE)

                # exclude empty value input
                is_cv_emp <- cls_val$rleid %iin% emp_rles
                if (length(is_cv_emp)) cls_val <- cls_val[-is_cv_emp]
            }

            if (!nrow(cls_val)) {
                cls_obj <- NULL
                cls_val <- NULL
            } else {
                # update id and name column
                ci_pos <- collapse::fmatch(cls_val$rleid, cls_in$rleid)
                set(
                    cls_val,
                    NULL,
                    c("class_id", "class_name"),
                    list(cls_in$class_id[ci_pos], cls_in$class_name[ci_pos])
                )

                # match field id (only on 1 representative each_rleid per rleid)
                if (collapse::allv(cls_val$each_rleid, 1L)) {
                    cls_val <- match_idd_field(
                        idd_env,
                        cls_val,
                        cache = idd_cache
                    )
                    set(cls_val, NULL, "each_rleid", NULL)
                } else {
                    matched_flds <- match_rep_idd_field(
                        idd_env,
                        cls_val,
                        cache = idd_cache
                    )
                    set(cls_val, NULL, "each_rleid", NULL)
                    set(
                        cls_val,
                        NULL,
                        c("field_id", "field_index", "field_name"),
                        matched_flds
                    )
                }
                idd_cache <- get_idd_cache(idd_env)

                # assign default value if necessary
                if (.default && .sgl) {
                    cls_val <- assign_idf_value_default(
                        idd_env,
                        idf_env,
                        cls_val
                    )
                }

                # complete fields if necessary
                if (.all || .complete) {
                    cv_g <- collapse::GRP(
                        cls_val$rleid,
                        sort = FALSE,
                        return.groups = TRUE,
                        return.order = FALSE
                    )
                    cv_grps <- grp_group_values(cv_g)
                    max_fi_by_rle <- collapse::fmax(
                        cls_val$field_index,
                        cv_g,
                        use.g.names = FALSE,
                        na.rm = FALSE
                    )
                    co_max_fi <- if (cv_g$N.groups == 1L) {
                        rep.int(max_fi_by_rle[[1L]], nrow(cls_obj))
                    } else {
                        max_fi_by_rle[collapse::fmatch(cls_obj$rleid, cv_grps)]
                    }

                    slots_res <- fetch_idf_value_slots(
                        idd_env,
                        idf_env,
                        cls_obj,
                        max_fidx = co_max_fi,
                        all = .all,
                        as_list = !.sgl,
                        cache = idd_cache
                    )
                    cls_val_out <- slots_res$dt
                    set(
                        cls_val_out,
                        NULL,
                        ".is_dirty",
                        cls_val_out$value_id < 0L
                    )
                    slot_off <- slots_res$slot_offset
                    has_lgl <- has_names(cls_val, "value_lgl")
                    has_upd <- has_names(cls_val, "value_update")
                    if (has_lgl) {
                        if (.sgl) {
                            set(cls_val_out, NULL, "value_lgl", NA)
                        } else {
                            set(
                                cls_val_out,
                                NULL,
                                "value_lgl",
                                list(vector("list", nrow(cls_val_out)))
                            )
                        }
                    }
                    if (has_upd) {
                        set(
                            cls_val_out,
                            NULL,
                            "value_update",
                            list(vector("list", nrow(cls_val_out)))
                        )
                    }

                    if (cv_g$N.groups == 1L) {
                        in_ci <- collapse::fmatch(cv_grps[[1L]], cls_in$rleid)
                        is_broadcast <- !.sgl || cls_in$rhs_sgl[[in_ci]]
                        n_o <- nrow(cls_obj)
                        if (is_broadcast) {
                            for (r_i in seq_len(nrow(cls_val))) {
                                sl <- slot_off + cls_val$field_index[[r_i]]
                                if (.sgl) {
                                    set(
                                        cls_val_out,
                                        sl,
                                        "value_chr",
                                        cls_val$value_chr[[r_i]]
                                    )
                                    set(
                                        cls_val_out,
                                        sl,
                                        "value_num",
                                        cls_val$value_num[[r_i]]
                                    )
                                    if (has_lgl) {
                                        set(
                                            cls_val_out,
                                            sl,
                                            "value_lgl",
                                            cls_val$value_lgl[[r_i]]
                                        )
                                    }
                                } else {
                                    set(
                                        cls_val_out,
                                        sl,
                                        "value_chr",
                                        list(rep(cls_val$value_chr[r_i], n_o))
                                    )
                                    set(
                                        cls_val_out,
                                        sl,
                                        "value_num",
                                        list(rep(cls_val$value_num[r_i], n_o))
                                    )
                                    if (has_lgl) {
                                        set(
                                            cls_val_out,
                                            sl,
                                            "value_lgl",
                                            list(rep(
                                                cls_val$value_lgl[r_i],
                                                n_o
                                            ))
                                        )
                                    }
                                }
                                if (has_upd) {
                                    set(
                                        cls_val_out,
                                        sl,
                                        "value_update",
                                        list(rep(
                                            cls_val$value_update[r_i],
                                            n_o
                                        ))
                                    )
                                }
                                set(cls_val_out, sl, ".is_dirty", TRUE)
                            }
                        } else {
                            n_f <- nrow(cls_val) %/% n_o
                            obj_rep <- rep(seq_len(n_o), each = n_f)
                            sl <- slot_off[obj_rep] + cls_val$field_index
                            set(cls_val_out, sl, "value_chr", cls_val$value_chr)
                            set(cls_val_out, sl, "value_num", cls_val$value_num)
                            if (has_lgl) {
                                set(
                                    cls_val_out,
                                    sl,
                                    "value_lgl",
                                    cls_val$value_lgl
                                )
                            }
                            if (has_upd) {
                                set(
                                    cls_val_out,
                                    sl,
                                    "value_update",
                                    list(cls_val$value_update)
                                )
                            }
                            set(cls_val_out, sl, ".is_dirty", TRUE)
                        }
                    } else {
                        # Map each cls_in rleid -> its object positions in cls_obj
                        g_cor <- collapse::GRP(
                            cls_obj$rleid,
                            sort = FALSE,
                            return.groups = TRUE,
                            return.order = FALSE
                        )
                        cor_grps <- grp_group_values(g_cor)
                        cor_ord <- collapse::radixorder(g_cor$group.id)
                        cor_off <- cumsum(g_cor$group.sizes) - g_cor$group.sizes

                        cv_ord <- collapse::radixorder(cv_g$group.id)
                        cv_off <- cumsum(cv_g$group.sizes) - cv_g$group.sizes

                        for (k in seq_len(cv_g$N.groups)) {
                            r_id <- cv_grps[[k]]
                            in_ci <- collapse::fmatch(r_id, cls_in$rleid)
                            is_broadcast <- !.sgl || cls_in$rhs_sgl[[in_ci]]

                            co_g_idx <- collapse::fmatch(r_id, cor_grps)
                            obj_positions <- cor_ord[seq.int(
                                cor_off[[co_g_idx]] + 1L,
                                length.out = g_cor$group.sizes[[co_g_idx]]
                            )]
                            n_o <- length(obj_positions)

                            cv_rows <- cv_ord[seq.int(
                                cv_off[[k]] + 1L,
                                length.out = cv_g$group.sizes[[k]]
                            )]
                            if (is_broadcast) {
                                for (r_i in cv_rows) {
                                    sl <- slot_off[obj_positions] +
                                        cls_val$field_index[[r_i]]
                                    if (.sgl) {
                                        set(
                                            cls_val_out,
                                            sl,
                                            "value_chr",
                                            cls_val$value_chr[[r_i]]
                                        )
                                        set(
                                            cls_val_out,
                                            sl,
                                            "value_num",
                                            cls_val$value_num[[r_i]]
                                        )
                                        if (has_lgl) {
                                            set(
                                                cls_val_out,
                                                sl,
                                                "value_lgl",
                                                cls_val$value_lgl[[r_i]]
                                            )
                                        }
                                    } else {
                                        set(
                                            cls_val_out,
                                            sl,
                                            "value_chr",
                                            list(rep(
                                                cls_val$value_chr[r_i],
                                                n_o
                                            ))
                                        )
                                        set(
                                            cls_val_out,
                                            sl,
                                            "value_num",
                                            list(rep(
                                                cls_val$value_num[r_i],
                                                n_o
                                            ))
                                        )
                                        if (has_lgl) {
                                            set(
                                                cls_val_out,
                                                sl,
                                                "value_lgl",
                                                list(rep(
                                                    cls_val$value_lgl[r_i],
                                                    n_o
                                                ))
                                            )
                                        }
                                    }
                                    if (has_upd) {
                                        set(
                                            cls_val_out,
                                            sl,
                                            "value_update",
                                            list(rep(
                                                cls_val$value_update[r_i],
                                                n_o
                                            ))
                                        )
                                    }
                                    set(cls_val_out, sl, ".is_dirty", TRUE)
                                }
                            } else {
                                n_f <- length(cv_rows) %/% n_o
                                obj_rep <- rep(obj_positions, each = n_f)
                                sl <- slot_off[obj_rep] +
                                    cls_val$field_index[cv_rows]
                                set(
                                    cls_val_out,
                                    sl,
                                    "value_chr",
                                    cls_val$value_chr[cv_rows]
                                )
                                set(
                                    cls_val_out,
                                    sl,
                                    "value_num",
                                    cls_val$value_num[cv_rows]
                                )
                                if (has_lgl) {
                                    set(
                                        cls_val_out,
                                        sl,
                                        "value_lgl",
                                        cls_val$value_lgl[cv_rows]
                                    )
                                }
                                if (has_upd) {
                                    set(
                                        cls_val_out,
                                        sl,
                                        "value_update",
                                        list(cls_val$value_update[cv_rows])
                                    )
                                }
                                set(cls_val_out, sl, ".is_dirty", TRUE)
                            }
                        }
                    }

                    cls_val <- cls_val_out
                } else {
                    # non-completing path: return only explicitly modified fields
                    add_joined_cols(cls_in, cls_val, "rleid", "obj_num")

                    obj_id <- unlist(
                        apply2(
                            split(cls_obj$object_id, cls_obj$rleid),
                            cls_val[,
                                by = "rleid",
                                data.table::uniqueN(field_id)
                            ]$V1,
                            rep
                        ),
                        FALSE,
                        FALSE
                    )

                    add_joined_cols(cls_in, cls_val, "rleid", "rhs_sgl")
                    keep_cols <- setdiff(
                        names(cls_val),
                        c("obj_num", "rhs_sgl")
                    )

                    if (!.sgl) {
                        rep_idx <- rep.int(
                            seq_len(nrow(cls_val)),
                            cls_val$obj_num
                        )
                        cls_val <- cls_val[rep_idx, .SD, .SDcols = keep_cols]
                    } else {
                        i_true <- collapse::whichv(cls_val$rhs_sgl, TRUE)
                        i_false <- collapse::whichv(cls_val$rhs_sgl, FALSE)
                        parts <- list()
                        if (length(i_true)) {
                            parts[[length(parts) + 1L]] <- cls_val[
                                rep.int(i_true, cls_val$obj_num[i_true]),
                                .SD,
                                .SDcols = keep_cols
                            ]
                        }
                        if (length(i_false)) {
                            parts[[length(parts) + 1L]] <- cls_val[
                                i_false,
                                .SD,
                                .SDcols = keep_cols
                            ]
                        }
                        cls_val <- rbindlist(parts)
                    }

                    setnames(
                        cls_val,
                        c("id", "name"),
                        c("object_id", "object_name")
                    )
                    setorderv(cls_val, c("rleid", "field_id"))
                    set(cls_val, NULL, "object_id", obj_id)
                    add_joined_cols(
                        idf_env$object,
                        cls_val,
                        "object_id",
                        "object_name"
                    )
                    set(
                        cls_val,
                        NULL,
                        "value_id",
                        match_idf_value_id(idf_env, cls_val)
                    )
                    set(cls_val, NULL, ".is_dirty", TRUE)
                    setorderv(cls_val, c("rleid", "object_id", "field_id"))
                }
            }

            # combine empty
            if (!is.null(cls_obj_emp) && nrow(cls_obj_emp)) {
                cls_obj <- if (!is.null(cls_obj) && nrow(cls_obj)) {
                    rbindlist(list(cls_obj_emp, cls_obj), use.names = TRUE)
                } else {
                    cls_obj_emp
                }
                cls_val <- if (!is.null(cls_val) && nrow(cls_val)) {
                    rbindlist(
                        list(cls_val_emp, cls_val),
                        use.names = TRUE,
                        fill = TRUE
                    )
                } else {
                    cls_val_emp
                }
            }
        }
        # }}}

        # for object input {{{
        if (!nrow(obj)) {
            obj <- NULL
            obj_val <- NULL
        } else {
            # columns not used
            set(obj, NULL, c("is_ref", "lhs_sgl", "rhs_sgl"), NULL)

            # add a new unique rleid
            if (!collapse::allv(obj$each_rleid, 1L)) {
                set(obj, NULL, "each_rleid", rleid(obj$rleid, obj$each_rleid))
                set(
                    obj_val,
                    NULL,
                    "each_rleid",
                    rleid(obj_val$rleid, obj_val$each_rleid)
                )
            } else {
                set(obj, NULL, "each_rleid", obj$rleid)
                set(obj_val, NULL, "each_rleid", obj_val$rleid)
            }

            setnames(obj, c("id", "name"), c("object_id", "object_name"))
            setnames(obj_val, c("id", "name"), c("object_id", "object_name"))

            # verify object id and name
            i_nm <- collapse::whichNA(obj$object_name, invert = TRUE)
            if (!length(i_nm)) {
                resolve_idf_object_ids(idd_env, idf_env, obj, cache = idd_cache)
            } else {
                idf_obj <- idf_env$object
                nm_lower <- stri_trans_tolower(obj$object_name[i_nm])
                m_nm <- idf_object_name_rows(idf_env, nm_lower)
                if (!anyNA(m_nm) && idd_cache$class_id_seq) {
                    cid <- idf_obj$class_id[m_nm]
                    set(
                        obj,
                        i_nm,
                        c(
                            "class_id",
                            "class_name",
                            "object_id",
                            "object_name",
                            "object_name_lower"
                        ),
                        list(
                            cid,
                            idd_env$class$class_name[cid],
                            idf_obj$object_id[m_nm],
                            idf_obj$object_name[m_nm],
                            idf_obj$object_name_lower[m_nm]
                        )
                    )
                } else {
                    set(
                        obj,
                        i_nm,
                        c(
                            "class_id",
                            "class_name",
                            "object_id",
                            "object_name",
                            "object_name_lower"
                        ),
                        fast_subset(
                            get_idf_object(
                                idd_env,
                                idf_env,
                                object = obj$object_name[i_nm],
                                ignore_case = TRUE
                            ),
                            c(
                                "class_id",
                                "class_name",
                                "object_id",
                                "object_name",
                                "object_name_lower"
                            )
                        )
                    )
                }

                if (length(i_nm) < nrow(obj)) {
                    resolve_idf_object_ids(
                        idd_env,
                        idf_env,
                        obj,
                        setdiff(seq_len(nrow(obj)), i_nm),
                        cache = idd_cache
                    )
                }
            }

            # stop if trying to modifying same object multiple times
            all_oids <- if (!is.null(cls_obj) && nrow(cls_obj)) {
                c(cls_obj$object_id, obj$object_id)
            } else {
                obj$object_id
            }
            if (
                .unique &&
                    length(all_oids) > 1L &&
                    collapse::any_duplicated(all_oids)
            ) {
                invld_dt <- if (!is.null(cls_obj) && nrow(cls_obj)) {
                    rbindlist(
                        list(
                            cls_obj[, list(rleid, object_id)],
                            obj[, list(rleid, object_id)]
                        ),
                        use.names = TRUE
                    )
                } else {
                    obj[, list(rleid, object_id)]
                }
                invld <- setorderv(invld_dt, "rleid")[duplicated(object_id)][1L]
                abort(
                    paste0(
                        "Assertion on 'Object ID' failed: Contains duplicated values, position ",
                        invld$rleid,
                        " {ID: ",
                        invld$object_id,
                        "}."
                    ),
                    "dots_dup_name"
                )
            }

            # extract values for empty input
            # empty here means to extract all objects in that class
            obj_emp <- NULL
            val_emp <- NULL
            if (.empty && any(obj$is_empty)) {
                emp_rles <- obj$rleid[obj$is_empty]
                is_o_emp <- obj$rleid %iin% emp_rles
                obj_emp <- obj[is_o_emp]
                obj <- obj[-is_o_emp]

                set(obj_emp, NULL, c("is_empty", "each_rleid"), NULL)

                val_emp <- get_idf_value(
                    idd_env,
                    idf_env,
                    object = obj_emp$object_id,
                    complete = .complete,
                    all = .all
                )
                set(
                    val_emp,
                    NULL,
                    "rleid",
                    rep(obj_emp$rleid, table(val_emp$rleid))
                )

                # assign default value if necessary
                if (.sgl) {
                    if (.default) {
                        val_emp <- assign_idf_value_default(
                            idd_env,
                            idf_env,
                            val_emp
                        )
                    }
                } else {
                    set(
                        val_emp,
                        NULL,
                        c("value_chr", "value_num"),
                        list(
                            as.list(val_emp$value_chr),
                            as.list(val_emp$value_num)
                        )
                    )
                }
                set(val_emp, NULL, ".is_dirty", TRUE)

                # exclude empty value input
                obj_val <- obj_val[rleid %in% obj$rleid]
            }

            if (!nrow(obj_val)) {
                obj <- NULL
                obj_val <- NULL
            } else {
                set(obj, NULL, "is_empty", NULL)

                # Propagate object metadata to obj_val
                er_pos <- collapse::fmatch(obj_val$each_rleid, obj$each_rleid)
                set(
                    obj_val,
                    NULL,
                    c("object_id", "object_name", "class_id", "class_name"),
                    list(
                        obj$object_id[er_pos],
                        obj$object_name[er_pos],
                        obj$class_id[er_pos],
                        obj$class_name[er_pos]
                    )
                )
                obj_each_rleid <- obj$each_rleid
                # after this, each_rleid is not needed in obj
                set(obj, NULL, "each_rleid", NULL)

                # match field id
                can_rep_obj <- !identical(obj_val$rleid, obj_val$each_rleid)
                if (
                    can_rep_obj &&
                        !collapse::allv(
                            obj_val$class_id,
                            obj_val$class_id[[1L]]
                        )
                ) {
                    g_or <- collapse::GRP(
                        obj_val$rleid,
                        sort = FALSE,
                        return.groups = FALSE,
                        return.order = FALSE
                    )
                    can_rep_obj <- all(
                        collapse::fmin(
                            obj_val$class_id,
                            g_or,
                            use.g.names = FALSE,
                            na.rm = FALSE
                        ) ==
                            collapse::fmax(
                                obj_val$class_id,
                                g_or,
                                use.g.names = FALSE,
                                na.rm = FALSE
                            )
                    )
                }
                if (!can_rep_obj) {
                    obj_val <- match_idd_field(
                        idd_env,
                        obj_val,
                        rle = obj_val$each_rleid,
                        cache = idd_cache
                    )
                } else {
                    matched_flds <- match_rep_idd_field(
                        idd_env,
                        obj_val,
                        cache = idd_cache
                    )
                    set(
                        obj_val,
                        NULL,
                        c("field_id", "field_index", "field_name"),
                        matched_flds
                    )
                }
                idd_cache <- get_idd_cache(idd_env)

                # assign default value if necessary
                if (.default && .sgl) {
                    obj_val <- assign_idf_value_default(
                        idd_env,
                        idf_env,
                        obj_val
                    )
                }

                # complete fields if necessary
                if (.all || .complete) {
                    g_er <- collapse::GRP(
                        obj_val$each_rleid,
                        sort = FALSE,
                        return.groups = TRUE,
                        return.order = FALSE
                    )
                    er_u <- grp_group_values(g_er)
                    obj_pos_u <- if (identical(er_u, obj_each_rleid)) {
                        seq_along(er_u)
                    } else {
                        collapse::fmatch(er_u, obj_each_rleid)
                    }
                    max_fi <- collapse::fmax(
                        obj_val$field_index,
                        g_er,
                        use.g.names = FALSE,
                        na.rm = FALSE
                    )

                    slots_res <- fetch_idf_value_slots(
                        idd_env,
                        idf_env,
                        obj,
                        max_fidx = max_fi,
                        rows = if (identical(obj_pos_u, seq_len(nrow(obj)))) {
                            NULL
                        } else {
                            obj_pos_u
                        },
                        all = .all,
                        as_list = !.sgl,
                        cache = idd_cache
                    )
                    obj_val_out <- slots_res$dt
                    set(
                        obj_val_out,
                        NULL,
                        ".is_dirty",
                        obj_val_out$value_id < 0L
                    )
                    in_slots <- slots_res$slot_offset[g_er$group.id] +
                        obj_val$field_index
                    if (.sgl) {
                        set(
                            obj_val_out,
                            in_slots,
                            "value_chr",
                            obj_val$value_chr
                        )
                        set(
                            obj_val_out,
                            in_slots,
                            "value_num",
                            obj_val$value_num
                        )
                    } else {
                        set(
                            obj_val_out,
                            in_slots,
                            "value_chr",
                            list(obj_val$value_chr)
                        )
                        set(
                            obj_val_out,
                            in_slots,
                            "value_num",
                            list(obj_val$value_num)
                        )
                    }
                    set(obj_val_out, in_slots, ".is_dirty", TRUE)
                    if (has_names(obj_val, "value_lgl")) {
                        if (.sgl) {
                            set(obj_val_out, NULL, "value_lgl", NA)
                            set(
                                obj_val_out,
                                in_slots,
                                "value_lgl",
                                obj_val$value_lgl
                            )
                        } else {
                            set(
                                obj_val_out,
                                NULL,
                                "value_lgl",
                                list(vector("list", nrow(obj_val_out)))
                            )
                            set(
                                obj_val_out,
                                in_slots,
                                "value_lgl",
                                list(obj_val$value_lgl)
                            )
                        }
                    }
                    if (has_names(obj_val, "value_update")) {
                        set(
                            obj_val_out,
                            NULL,
                            "value_update",
                            list(vector("list", nrow(obj_val_out)))
                        )
                        set(
                            obj_val_out,
                            in_slots,
                            "value_update",
                            list(obj_val$value_update)
                        )
                    }
                    if (is.unsorted(er_u)) {
                        set(
                            obj_val_out,
                            NULL,
                            "each_rleid",
                            rep.int(er_u, slots_res$acc_num)
                        )
                        setorderv(obj_val_out, "each_rleid")
                        set(obj_val_out, NULL, "each_rleid", NULL)
                    }
                    obj_val <- obj_val_out
                } else {
                    # add value_id
                    set(
                        obj_val,
                        NULL,
                        "value_id",
                        match_idf_value_id(idf_env, obj_val)
                    )
                    set(obj_val, NULL, ".is_dirty", TRUE)
                    setorderv(obj_val, "each_rleid")
                    set(obj_val, NULL, "each_rleid", NULL)
                }
            }

            # combine empty
            if (!is.null(obj_emp) && nrow(obj_emp)) {
                obj <- if (!is.null(obj) && nrow(obj)) {
                    rbindlist(list(obj_emp, obj), use.names = TRUE)
                } else {
                    obj_emp
                }
                obj_val <- if (!is.null(obj_val) && nrow(obj_val)) {
                    rbindlist(
                        list(val_emp, obj_val),
                        use.names = TRUE,
                        fill = TRUE
                    )
                } else {
                    val_emp
                }
            }
        }
        # }}}

        # combine all
        has_cls <- !is.null(cls_obj) && nrow(cls_obj)
        has_obj <- !is.null(obj) && nrow(obj)
        if (has_cls && has_obj) {
            obj <- rbindlist(list(cls_obj, obj), use.names = TRUE)
            val <- rbindlist(
                list(cls_val, obj_val),
                use.names = TRUE,
                fill = TRUE
            )
            setorderv(obj, "rleid")
            setorderv(val, "rleid")
        } else if (has_cls) {
            obj <- cls_obj
            val <- cls_val
            if (is.unsorted(obj$rleid)) {
                setorderv(obj, "rleid")
            }
            if (is.unsorted(val$rleid)) setorderv(val, "rleid")
        } else if (has_obj) {
            val <- obj_val
            if (is.unsorted(obj$rleid)) {
                setorderv(obj, "rleid")
            }
            if (is.unsorted(val$rleid)) setorderv(val, "rleid")
        } else {
            obj <- data.table()
            val <- data.table()
        }
        val <- apply_idf_value_updates(
            idd_env,
            idf_env,
            val,
            default = .default && .sgl,
            cache = idd_cache
        )

        dirty_idx <- if (has_names(val, ".is_dirty")) {
            d <- collapse::whichv(.subset2(val, ".is_dirty"), TRUE)
            set(val, NULL, ".is_dirty", NULL)
            d
        } else {
            NULL
        }

        # keep column order
        setcolorder(
            obj,
            c(
                "rleid",
                "class_id",
                "class_name",
                "object_id",
                "object_name",
                "object_name_lower",
                "comment"
            )
        )
        setcolorder(
            val,
            c(
                "rleid",
                "class_id",
                "class_name",
                "object_id",
                "object_name",
                "field_id",
                "field_index",
                "field_name",
                "value_id",
                "value_chr",
                "value_num"
            )
        )
        if (!is.null(dirty_idx) && isTRUE(.sgl)) {
            setattr(val, "dirty_idx", dirty_idx)
        }
    }
    # }}}

    list(object = obj, value = val)
}
# }}}
# expand_idf_dots_drop {{{
parse_dots_drop_field <- function(x, .env = parent.frame()) {
    if (is.symbol(x) || is.call(x)) {
        x <- eval(x, .env)
    }
    if (is.list(x) && !is.data.frame(x)) {
        x <- unlist(x, use.names = FALSE)
    }
    assert_valid_type(x, "Field Index|Name")
}

parse_dots_drop_selector <- function(name) {
    if (stri_detect_regex(name, "^\\.\\.\\d+$")) {
        id <- stri_sub(name, 3L)
        storage.mode(id) <- "integer"
        id
    } else {
        name
    }
}

parse_dots_drop <- function(..., .env = parent.frame()) {
    l <- eval(substitute(alist(...)))
    assert_list(
        l,
        any.missing = FALSE,
        all.missing = FALSE,
        .var.name = "Input",
        min.len = 1L
    )

    specs <- list()
    add_spec <- function(scope, selector, field) {
        specs[[length(specs) + 1L]] <<- data.table(
            scope = scope,
            selector = list(selector),
            field = list(field)
        )
    }
    add_named_list <- function(x) {
        nm <- names2(x, default = "")
        assert_character(
            nm[!stri_isempty(nm)],
            any.missing = FALSE,
            unique = TRUE,
            .var.name = "Object Name"
        )
        if (any(stri_isempty(nm))) {
            abort(
                "Assertion on 'Input' failed: All field drop list elements must be named.",
                "drop_no_name"
            )
        }
        for (i in seq_along(x)) {
            add_spec(
                "object",
                parse_dots_drop_selector(nm[[i]]),
                parse_dots_drop_field(x[[i]], .env)
            )
        }
    }

    nm <- names2(l)
    for (i in seq_along(l)) {
        li <- l[[i]]

        if (is.symbol(li) && is.na(nm[[i]])) {
            add_named_list(eval(li, .env))
            next
        }

        if (!is.symbol(li) && is.call(li) && li[[1L]] == ":=") {
            lhs <- li[[2L]]
            rhs <- parse_dots_drop_field(li[[3L]], .env)

            if (length(lhs) == 1L) {
                add_spec(
                    "class",
                    assert_valid_type(
                        as.character(lhs),
                        "Class Name",
                        type = "name"
                    ),
                    rhs
                )
            } else if (
                is.call(lhs) && as.character(lhs[[1L]]) %chin% c("c", ".")
            ) {
                lhs[[1L]] <- as.name("c")
                add_spec(
                    "object",
                    assert_valid_type(eval(lhs, .env), "Object ID|Name"),
                    rhs
                )
            } else if (is.call(lhs) && as.character(lhs[[1L]]) == "..") {
                lhs[[1L]] <- as.name("c")
                add_spec(
                    "class",
                    assert_valid_type(
                        eval(lhs, .env),
                        "Class Name",
                        type = "name"
                    ),
                    rhs
                )
            } else {
                abort(
                    "Assertion on 'Input' failed: LHS of ':=' must start with '.()', 'c()', or '..()'",
                    "drop_ref_lhs"
                )
            }
            next
        }

        if (is.na(nm[[i]])) {
            add_named_list(eval(li, .env))
        } else {
            add_spec(
                "object",
                parse_dots_drop_selector(nm[[i]]),
                parse_dots_drop_field(li, .env)
            )
        }
    }

    rbindlist(specs, use.names = TRUE)[, rleid := .I][]
}

expand_idf_dots_drop <- function(idd_env, idf_env, ..., .env = parent.frame()) {
    spec <- parse_dots_drop(..., .env = .env)

    objects <- vector("list", nrow(spec))
    fields <- vector("list", nrow(spec))
    for (i in seq_len(nrow(spec))) {
        selector <- spec$selector[[i]]
        field <- spec$field[[i]]

        if (spec$scope[[i]] == "class") {
            obj <- get_idf_object(
                idd_env,
                idf_env,
                class = selector,
                underscore = TRUE
            )
        } else {
            obj <- get_idf_object(
                idd_env,
                idf_env,
                object = selector,
                ignore_case = TRUE
            )
        }
        objects[[i]] <- obj
        field_len <- length(field)
        if (is.numeric(field)) {
            fields[[i]] <- data.table(
                object_id = rep(obj$object_id, each = field_len),
                field_index = rep(as.integer(field), times = nrow(obj)),
                field_name = NA_character_
            )
        } else {
            fields[[i]] <- data.table(
                object_id = rep(obj$object_id, each = field_len),
                field_index = NA_integer_,
                field_name = rep(field, times = nrow(obj))
            )
        }
    }

    obj <- rbindlist(objects, use.names = TRUE)
    obj <- obj[!duplicated(object_id)]
    set(obj, NULL, "rleid", seq_len(nrow(obj)))

    field <- unique(
        rbindlist(fields, use.names = TRUE),
        by = c("object_id", "field_index", "field_name")
    )
    field <- obj[,
        .SD,
        .SDcols = c("rleid", "class_id", "class_name", "object_id")
    ][
        field,
        on = "object_id"
    ]
    set(field, NULL, "drop_id", seq_len(nrow(field)))

    resolve_field <- function(dt, by_index = TRUE) {
        if (!nrow(dt)) {
            return(data.table())
        }

        fld <- get_idd_field(
            idd_env,
            dt$class_id,
            if (by_index) dt$field_index else dt$field_name,
            property = "extensible_group",
            no_ext = TRUE
        )
        input_rleid <- fld$rleid
        set(fld, NULL, "drop_id", dt$drop_id[input_rleid])
        set(fld, NULL, "rleid", dt$rleid[input_rleid])
        set(fld, NULL, "object_id", dt$object_id[input_rleid])
        fld
    }

    field <- rbindlist(
        list(
            resolve_field(field[!is.na(field_index)], TRUE),
            resolve_field(field[!is.na(field_name)], FALSE)
        ),
        use.names = TRUE
    )
    setorderv(field, "drop_id")
    field <- idf_env$value[field, on = c("object_id", "field_id")]

    if (nrow(missing <- field[J(NA_integer_), on = "value_id", nomatch = 0L])) {
        abort(
            paste0(
                "Cannot drop fields that are not present in target objects:\n",
                paste0(
                    " #",
                    rpad(missing$rleid),
                    "| Object ID ",
                    missing$object_id,
                    ", Field ",
                    surround(missing$field_name),
                    collapse = "\n"
                )
            ),
            "drop_missing_field"
        )
    }

    setcolorder(
        field,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "field_id",
            "field_index",
            "field_name",
            "value_id",
            "value_chr",
            "value_num",
            "extensible_group"
        )
    )

    list(object = obj, field = field)
}
# }}}
# match_idd_field {{{
match_idd_field <- function(
    idd_env,
    dt_field,
    rle = dt_field$rleid,
    cache = NULL
) {
    if (is.null(cache)) {
        cache <- get_idd_cache(idd_env)
    }
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field
    n <- nrow(dt_field)

    fnm <- dt_field$field_name
    fidx <- dt_field$field_index
    cid <- dt_field$class_id
    fid <- if (has_names(dt_field, "field_id")) {
        dt_field$field_id
    } else {
        rep.int(NA_integer_, n)
    }

    # need to verify field name
    i <- collapse::whichNA(fnm, invert = TRUE)
    # need to verify field index
    j <- collapse::whichNA(fidx, invert = TRUE)

    # verify field name
    if (length(i)) {
        rows_i <- match_idd_field_rows(
            idd_env,
            cid[i],
            fnm[i],
            underscore = TRUE,
            cache = cache
        )
        if (!is.null(rows_i)) {
            fid[i] <- fld_dt$field_id[rows_i]
            fidx[i] <- fld_dt$field_index[rows_i]
            fnm[i] <- fld_dt$field_name[rows_i]
        } else {
            res_i <- get_idd_field(idd_env, cid[i], fnm[i], underscore = TRUE)
            fid[i] <- res_i$field_id
            fidx[i] <- res_i$field_index
            fnm[i] <- res_i$field_name
            # Refresh cache in case extensible groups were added
            cache <- get_idd_cache(idd_env)
            cls_dt <- idd_env$class
            fld_dt <- idd_env$field
        }
    }

    # verify field index
    if (length(j)) {
        res_j <- lookup_idd_field_by_index(idd_env, cache, cid[j], fidx[j])
        fid[j] <- res_j$field_id
        fnm[j] <- res_j$field_name
        if (res_j$refreshed) {
            cache <- get_idd_cache(idd_env)
            cls_dt <- idd_env$class
            fld_dt <- idd_env$field
        }
    }

    # need to fill field index
    k <- collapse::whichNA(fidx)

    # Check duplicate (rle, field_index) among matched fields in ONE C hash pass
    check_dup_fields <- function(rle_v, fidx_v, fnm_v) {
        if (!length(fidx_v)) {
            return(invisible(NULL))
        }
        max_fi <- as.double(max(fidx_v)) + 1.0
        if (!collapse::any_duplicated(as.double(rle_v) * max_fi + fidx_v)) {
            return(invisible(NULL))
        }
        # Exact original per-rleid error message formatting
        tmp <- data.table(
            grp = rle,
            rleid = dt_field$rleid,
            field_index = fidx,
            field_name = fnm
        )
        tmp[, by = "grp", {
            matched <- !is.na(field_index)
            if (anyDuplicated(field_index[matched])) {
                wh <- which(duplicated(field_index[matched]))
                idx <- field_index[matched][wh]
                nm <- field_name[matched][wh]
                abort(
                    paste0(
                        "Assertion on 'Field Index & Name' failed, element ",
                        rleid[[1L]],
                        ": ",
                        "Field index must not match an input field name: ",
                        paste0(
                            sprintf("{%i --> %s} at position %i", idx, nm, wh),
                            collapse = "\n"
                        )
                    ),
                    "dots_multi_match"
                )
            }
        }]
    }

    if (!length(k)) {
        check_dup_fields(rle, fidx, fnm)
    } else if (length(k) == n) {
        # All positional: 1 C call!
        fidx <- data.table::rowid(rle)
    } else {
        matched <- !is.na(fidx)
        m_pos <- collapse::whichv(matched, TRUE)
        check_dup_fields(rle[m_pos], fidx[m_pos], fnm[m_pos])

        g <- collapse::GRP(
            rle,
            sort = FALSE,
            return.groups = FALSE,
            return.order = FALSE
        )
        n_m <- collapse::fsum(matched, g, use.g.names = FALSE, na.rm = FALSE)
        max_m <- collapse::fmax(fidx, g, use.g.names = FALSE, na.rm = TRUE)
        grp_sizes <- g$group.sizes
        is_contig <- is.na(max_m) | (max_m == n_m)
        rle_sorted <- !is.unsorted(rle)

        if (all(is_contig) && rle_sorted) {
            # Every group's matched fields form a contiguous 1..n_m prefix
            unm_counts <- grp_sizes - n_m
            fidx[k] <- rep.int(n_m, unm_counts) + sequence(unm_counts)
        } else {
            # Vectorized O(n) exact equivalent of per-rleid setdiff(seq_len(.N), field_index[m])
            g_id <- g$group.id
            grp_off <- cumsum(grp_sizes) - grp_sizes
            in_rng <- fidx[m_pos] <= grp_sizes[g_id[m_pos]]
            used <- logical(n)
            if (any(in_rng)) {
                mr <- m_pos[collapse::whichv(in_rng, TRUE)]
                used[grp_off[g_id[mr]] + fidx[mr]] <- TRUE
            }
            avail_pos <- collapse::whichv(used, FALSE)
            avail_fidx <- sequence(grp_sizes)[avail_pos]

            unm_counts <- grp_sizes - n_m
            if (length(avail_pos) == length(k)) {
                fill_vals <- avail_fidx
            } else {
                in_rng_all <- logical(n)
                if (any(in_rng)) {
                    in_rng_all[mr] <- TRUE
                }
                avail_cnt <- grp_sizes -
                    collapse::fsum(
                        in_rng_all,
                        g,
                        use.g.names = FALSE,
                        na.rm = FALSE
                    )
                avail_off <- cumsum(avail_cnt) - avail_cnt
                fill_vals <- avail_fidx[
                    rep.int(avail_off, unm_counts) + sequence(unm_counts)
                ]
            }

            if (rle_sorted) {
                fidx[k] <- fill_vals
            } else {
                fidx[k[collapse::radixorder(g_id[k])]] <- fill_vals
            }
        }
    }

    if (length(k)) {
        res_k <- lookup_idd_field_by_index(idd_env, cache, cid[k], fidx[k])
        fid[k] <- res_k$field_id
        fnm[k] <- res_k$field_name
    }

    set(dt_field, NULL, "field_id", fid)
    set(dt_field, NULL, "field_index", fidx)
    set(dt_field, NULL, "field_name", fnm)

    dt_field
}
# }}}
# expand_idf_dots_object {{{
#' Parse object values given in a list of Idf, IdfObject, or IdfObjects format
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#'
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#'
#' @param ... Lists of [Idf]s, [IdfObject]s, or [IdfObjects].
#'
#' @param .unique If `TRUE`, make sure there are no duplicated objects in the
#'        input. If `FALSE`, duplicates are kept. If `NULL`, duplicates are
#'        removed. Default: `TRUE`.
#'
#' @param .complete If `TRUE`, make sure the returned field number meets the
#'        `\min-fields` requirement. Default: `TRUE`
#'
#' @param .all If `TRUE`, make sure the all possible fields are returned.
#'        Default: `FALSE`.
#'
#' @param .strict If `TRUE`, make sure all input objects come from the same
#'        version as that from `idf_env`. Default: `TRUE`.
#'
#' @return A named list of 3 [data.table::data.table()]: `meta`, `object` and
#' `value`.
#'
#' @keywords internal
#' @export
expand_idf_dots_object <- function(
    idd_env,
    idf_env,
    ...,
    .unique = TRUE,
    .strict = TRUE,
    .complete = TRUE,
    .all = FALSE
) {
    l <- list(...)

    # stop if empty input
    if (!length(l)) {
        abort(
            "Assertion on 'Input' failed: Contains only missing values.",
            "dots_empty"
        )
    }

    # extract Idf meta
    extract_idf <- function(x) {
        list(
            version = get_priv_env(x)$m_version,
            uuid = get_priv_env(x)$uuid(),
            object_id = NA_integer_,
            idd_env = list(get_priv_env(x)$idd_env()),
            idf_env = list(get_priv_env(x)$idf_env())
        )
    }
    # extract IdfObject meta
    extract_idfobj <- function(x) {
        list(
            version = get_priv_env(get_priv_env(x)$m_parent)$m_version,
            uuid = get_priv_env(get_priv_env(x)$m_parent)$uuid(),
            object_id = get_priv_env(x)$m_object_id,
            idd_env = list(get_priv_env(x)$idd_env()),
            idf_env = list(get_priv_env(x)$idf_env())
        )
    }
    # extract IdfObjects meta without materializing individual IdfObjects
    extract_idfobjects <- function(x) {
        priv <- get_priv_env(x)
        ids <- priv$m_object_id
        n <- length(ids)
        if (!n) {
            return(list())
        }
        parent <- get_priv_env(priv$m_parent)
        ver <- parent$m_version
        uid <- parent$uuid()
        idd <- priv$idd_env()
        idf <- priv$idf_env()
        list(list(
            version = rep(ver, n),
            uuid = rep(uid, n),
            object_id = ids,
            idd_env = rep(list(idd), n),
            idf_env = rep(list(idf), n)
        ))
    }
    extract_data <- function(x) {
        if (is_idf(x)) {
            list(extract_idf(x))
        } else if (is_idfobject(x)) {
            list(extract_idfobj(x))
        } else if (is_idfobjects(x)) {
            extract_idfobjects(x)
        }
    }

    len <- rep(1L, length(l))
    is_nest <- logical(length(l))
    d <- lapply(seq_along(l), function(i) {
        ll <- .subset2(l, i)
        if (is_idf(ll)) {
            extract_idf(ll)
        } else if (is_idfobject(ll)) {
            extract_idfobj(ll)
        } else if (is_idfobjects(ll)) {
            d <- extract_idfobjects(ll)
            if (!length(d)) {
                abort(
                    paste0(
                        "Assertion on 'Input' failed, element ",
                        i,
                        ": ",
                        "'IdfObjects' must not be empty."
                    ),
                    "dots_format"
                )
            }
            len[[i]] <<- length(get_priv_env(ll)$m_object_id)
            is_nest[[i]] <<- TRUE
            d
        } else {
            if (
                !test_list(
                    ll,
                    c("Idf", "IdfObject", "IdfObjects"),
                    any.missing = FALSE,
                    all.missing = FALSE
                )
            ) {
                abort(
                    paste0(
                        "Assertion on 'Input' failed, element ",
                        i,
                        ": ",
                        "Must be an 'Idf', 'IdfObject', or 'IdfObjects', or a list of them."
                    ),
                    "dots_format"
                )
            }
            d <- unlist(lapply(ll, extract_data), recursive = FALSE)
            if (!length(d)) {
                abort(
                    paste0(
                        "Assertion on 'Input' failed, element ",
                        i,
                        ": ",
                        "Input list must contain at least one object."
                    ),
                    "dots_format"
                )
            }
            # update actual object number
            len[[i]] <<- sum(viapply(d, function(el) length(el$object_id)))
            is_nest[[i]] <<- TRUE
            d
        }
    })

    # store all meta data in a table
    meta <- c()
    for (i in seq_along(d)) {
        if (is_nest[[i]]) meta <- c(meta, d[[i]]) else meta <- c(meta, d[i])
    }
    meta <- rbindlist(meta)
    set(meta, NULL, "rleid", rep(seq_along(d), len))
    add_rleid(meta, "object")

    if (.strict) {
        # get current version
        ver <- standardize_ver(
            get_idf_value(idd_env, idf_env, "Version")$value_chr
        )
        same_ver <- Reduce(c, meta$version)[, c(1:2)] == ver[, c(1:2)]
        if (!any(same_ver)) {
            abort(
                paste0(
                    "Assertion on 'Input' failed, element ",
                    meta$rleid[!same_ver][1L],
                    ": ",
                    "Must have a version of ",
                    surround(ver[, c(1:2)]),
                    "."
                ),
                "dots_format"
            )
        }
    }

    # stop if duplicates
    has_dup <- FALSE
    if (anyDuplicated(meta, by = c("uuid", "object_id"))) {
        has_dup <- TRUE
        if (is.null(.unique)) {
            meta <- unique(meta, by = c("uuid", "object_id"))
        } else if (isTRUE(.unique)) {
            i <- meta[duplicated(meta, by = c("uuid", "object_id")), rleid[1L]]
            abort(
                paste0(
                    "Assertion on 'Input' failed, element ",
                    i,
                    ": Input must be all unique."
                ),
                "dots_format"
            )
        }
    }

    # hand Idf and IdfObject differently
    set(meta, NULL, "type_rleid", meta$object_id)
    meta[
        J(NA_integer_),
        on = "type_rleid",
        type_rleid := -seq_len(.N),
        by = "uuid"
    ]

    obj_val <- meta[, by = c("uuid", "type_rleid"), {
        # Idf object
        if (type_rleid[[1L]] < 0L) {
            obj_per <- get_idf_object(idd_env[[1L]], idf_env[[1L]])
            val_per <- get_idf_value(
                idd_env[[1L]],
                idf_env[[1L]],
                complete = .complete,
                all = .all
            )

            set(obj_per, NULL, "rleid", object_rleid)
            set(val_per, NULL, "rleid", object_rleid)
        } else {
            obj_per <- get_idf_object(
                idd_env[[1L]],
                idf_env[[1L]],
                object = object_id
            )
            val_per <- get_idf_value(
                idd_env[[1L]],
                idf_env[[1L]],
                object = object_id,
                complete = .complete,
                all = .all
            )

            set(obj_per, NULL, "rleid", rep(object_rleid, table(obj_per$rleid)))
            set(val_per, NULL, "rleid", rep(object_rleid, table(val_per$rleid)))
        }

        list(object = list(obj_per), value = list(val_per))
    }]

    obj <- rbindlist(obj_val$object, use.names = TRUE)
    val <- rbindlist(obj_val$value, use.names = TRUE)

    # clean
    set(meta, NULL, c("rleid", "type_rleid"), NULL)
    setnames(meta, "object_rleid", "rleid")

    # keep column order
    setcolorder(
        meta,
        c("rleid", "version", "uuid", "object_id", "idd_env", "idf_env")
    )
    setcolorder(
        obj,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "object_name_lower",
            "comment"
        )
    )
    setcolorder(
        val,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "field_id",
            "field_index",
            "field_name",
            "value_id",
            "value_chr",
            "value_num"
        )
    )

    list(meta = meta, object = obj, value = val)
}
# }}}
# expand_idf_dots_literal {{{
#' Parse object values given in literal character vectors or data.frames
#'
#' @details
#' For object definitions in character vector format, they follow the
#' same rules as a normal IDF file:
#'
#' * Each object starts with a class name and a comma (`,`);
#' * Separates each values with a comma (`,`);
#' * Ends an object with a semicolon (`;`) for the last value.
#'
#' Each character vector can contain:
#'
#' * One single object, e.g. `c("Building,", "MyBuilding;")`, or "Building, MyBuilding;".
#' * Multiple objects, e.g. `c("Building, MyBuilding;", "SimulationControl, Yes")`.
#'
#' You can also provide an option header to indicate if input objects are
#' presented in IP units, using `!-Option ViewInIPunits`. If this header does
#' not exist, then all values are treated as in SI units.
#'
#' For object definitions in data.frame format, a valid definition requires at
#' least three columns described below. Note that column order does not matter.
#'
#' * `class`:Character type. Valid class names in the underlying
#'   [Idd] object.
#' * `index`:Integer type. Valid field indices for each class.
#' * `value`:Character type or list type. Value for each field
#'   to be added.
#'   - If character type, each value should be given as a string even if the
#'     corresponding field is a numeric type.
#'   - If list type, each value should have the right type as the corresponding
#'     field definition.
#' * `id`: **Optional** when `.exact` is `FALSE`. Integer type.
#'   If input data.frame includes multiple object definitions in a same class,
#'   values in `id` column will be used to distinguish each definition. If `id`
#'   column does not exists, it assumes that each definition is separated by
#'   `class` column and will issue an error if there is any duplication in the
#'   `index` column.
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#'
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#'
#' @param ... Character vectors or data.frames.
#'
#' @param .default If `TRUE`, all empty fields will be filled with default
#'        values if possible. Default: `TRUE`.
#'
#' @param .exact If `TRUE`, all inputs should match existing objects in the
#'        [Idf]. In this case, `id` column is require for data.frame input.
#'        Default: `FALSE`.
#'
#' @return A named list of 2 element `object` and `value` which is a
#' [data.table::data.table()] with object data and value data respectively.
#'
#' @note
#' Objects from character vectors will always be at the top of each table.
#'
#' @keywords internal
#' @export
expand_idf_dots_literal <- function(
    idd_env,
    idf_env,
    ...,
    .default = TRUE,
    .exact = FALSE
) {
    l <- list(...)

    assert_list(
        l,
        c("character", "data.frame"),
        .var.name = "Input",
        min.len = 1L
    )

    is_chr <- vlapply(l, is.character)

    # character input {{{
    if (!any(is_chr)) {
        obj_chr <- data.table()
        val_chr <- data.table()
    } else {
        # parse {{{
        chr <- l[is_chr]
        qassertr(chr, "S", .var.name = "Character Input")

        # get total line number
        ln_chr <- vector("list", length(chr))
        for (i in seq_along(chr)) {
            if (i == 1L) {
                ln_chr[[i]] <- seq_along(chr[[i]]) +
                    stri_count_fixed(chr[[i]], "\n")
            } else {
                ln_chr[[i]] <- seq_along(chr[[i]]) +
                    stri_count_fixed(chr[[i]], "\n") +
                    max(ln_chr[[i - 1L]])
            }
        }

        chr <- unlist(chr, FALSE, FALSE)
        # auto append a new line. See #510
        chr_one <- paste0(chr, "\n", collapse = "\n")

        # indicate whether trying to add different Version object
        same_ver <- TRUE

        # parse as an IDF file
        ver <- standardize_ver(
            get_idf_value(idd_env, idf_env, "Version")$value_chr
        )
        parsed <- withCallingHandlers(
            parse_idf_file(chr_one, idd = ver, ref = FALSE),

            eplusr_warning_use_hard_coded_idd = function(w) {
                invokeRestart("muffleWarning")
            },
            eplusr_warning_use_mismatch_idd = function(w) {
                same_ver <<- FALSE
                invokeRestart("muffleWarning")
            },

            # modify messages if any error occurs
            eplusr_error_parse_idf = function(e) {
                data <- e$data

                # get the input number
                rle <- rep(seq_along(ln_chr), each_length(ln_chr))
                rle <- rle[unlist(ln_chr, FALSE, FALSE) %in% data$line]

                set(
                    data,
                    NULL,
                    "msg_each",
                    paste0("[Character Input #", rle, "] ")
                )

                # get line number in each object
                title <- switch(
                    class(e)[[1L]],
                    eplusr_error_parse_idf_ver = "Invalid IDF version found",
                    eplusr_error_parse_idf_line = "Invalid line found",
                    eplusr_error_parse_idf_object = "Incomplete object",
                    eplusr_error_parse_idf_class = "Invalid class name",
                    eplusr_error_parse_idf_field = "Invalid field number"
                )

                parse_error(
                    "idf",
                    title,
                    data,
                    subtype = gsub(
                        "eplusr_error_parse_idf_",
                        "",
                        class(e)[[1L]],
                        fixed = TRUE
                    )
                )
            }
        )

        if (!same_ver) {
            # locate the Version line
            data <- read_lines(chr)
            set(
                data,
                NULL,
                "rleid",
                rep(seq_along(ln_chr), each_length(ln_chr))
            )
            data <- data[J(c(attr(get_idf_ver(data), "line"))), on = "line"]
            set(
                data,
                NULL,
                "msg_each",
                paste0("[Character Input #", data$rleid, "] ")
            )
            parse_error(
                "idf",
                "Adding a different Version object is prohibited",
                data,
                subtype = "ver"
            )
        }

        # remove inserted version object
        id <- parsed$object[J(1L), on = "class_id", object_id]
        obj_chr <- parsed$object[!J(id), on = "object_id"]
        val_chr <- parsed$value[!J(id), on = "object_id"]

        # after parsing all input character as a whole, there is no way to know
        # how many objects are extracted from each input
        # object ID should be sufficent for distinguishing all objects
        # add rleid for latter error printing
        set(obj_chr, NULL, "rleid", obj_chr$object_id)
        set(val_chr, NULL, "rleid", val_chr$object_id)
        set(val_chr, NULL, "value_lgl", NA)
        # }}}
        # match {{{
        add_class_name(idd_env, obj_chr)
        add_joined_cols(
            obj_chr,
            val_chr,
            "object_id",
            c("class_id", "class_name")
        )
        add_field_property(idd_env, val_chr, c("field_index", "field_name"))

        if (.exact) {
            # if all class are valid, each object in class that has name attribute
            # should has a valid name
            if (anyNA(obj_chr$object_name)) {
                cls <- obj_chr[
                    J(NA_character_),
                    on = "object_name",
                    paste0("'", class_name, "'", collapse = "\n")
                ]
                abort(
                    paste0(
                        "Assertion on 'Character Input' failed: Must be objects with names, ",
                        "but specified class with no name attribute {",
                        cls,
                        "}."
                    ),
                    "dots_format"
                )
            }

            # verify object name
            obj_chr_match <- tryCatch(
                get_idf_object(
                    idd_env,
                    idf_env,
                    obj_chr$class_id,
                    obj_chr$object_name_lower,
                    "has_name",
                    ignore_case = TRUE
                ),
                eplusr_error_invalid_object_name = function(e) {
                    nm <- obj_chr[
                        J(e$value),
                        on = "object_name_lower",
                        paste0(
                            "'",
                            object_name[1],
                            "' (Class '",
                            class_name[1],
                            "')"
                        )
                    ]
                    abort(
                        paste0(
                            "Assertion on 'Character Input' failed: ",
                            "Must be valid object names in current IDF, but unable to match name ",
                            nm,
                            "."
                        ),
                        "dots_format"
                    )
                }
            )

            # update object id
            setnames(obj_chr, "object_id", "input_object_id")
            set(obj_chr, NULL, "object_id", obj_chr_match$object_id)
            add_joined_cols(
                obj_chr,
                val_chr,
                c("object_id" = "input_object_id"),
                "object_id"
            )
            set(obj_chr, NULL, "input_object_id", NULL)

            # update value id
            set(val_chr, NULL, "value_id", match_idf_value_id(idf_env, val_chr))
            val_chr[J(NA_integer_), on = "value_id", value_id := -.I]
            set(val_chr, NULL, ".is_dirty", TRUE)
        }
        # }}}

        # set rleid to negative in order to distinguish from data.frame input
        set(obj_chr, NULL, "rleid", -obj_chr$rleid)
        set(val_chr, NULL, "rleid", -val_chr$rleid)

        if (!.exact) {
            set(
                obj_chr,
                NULL,
                c("object_id", "object_name", "object_name_lower"),
                list(NA_integer_, NA_character_, NA_character_)
            )
            set(
                val_chr,
                NULL,
                c("value_id", "object_id", "object_name"),
                list(NA_integer_, NA_integer_, NA_character_)
            )
        } else {
            val_chr[
                obj_chr,
                on = c("rleid", "object_id"),
                object_name := i.object_name
            ]
        }
    }
    # }}}
    # data.frame input {{{
    if (all(is_chr)) {
        obj_dt <- data.table()
        val_dt <- data.table()
    } else {
        # parse {{{
        # check types
        if (.exact) {
            n_col <- 4L
            nm_col <- c("id", "class", "index", "value")
        } else {
            n_col <- 3L
            nm_col <- c("class", "index", "value")
        }

        df <- l[!is_chr]
        dt <- lapply(seq_along(df), function(i) {
            dt <- as.data.table(.subset2(df, i))
            assert_names(
                names(dt),
                must.include = nm_col,
                .var.name = paste0("DataFrame Input #", i)
            )

            # check types
            qassert(
                .subset2(dt, "class"),
                "S",
                paste0("class column in DataFrame Input #", i)
            )
            qassert(
                .subset2(dt, "index"),
                "I",
                paste0("index column in DataFrame Input #", i)
            )
            if (has_names(dt, "id")) {
                qassert(
                    .subset2(dt, "id"),
                    "I",
                    paste0("id column in DataFrame Input #", i)
                )
                if (anyDuplicated(dt, by = c("id", "class", "index"))) {
                    abort(
                        paste0(
                            "Assertion on 'DataFrame Input #",
                            i,
                            "' failed: ",
                            "Must no duplicates among value combinations of column 'id', 'class' and 'index'"
                        ),
                        "dots_format"
                    )
                }
            } else {
                if (anyDuplicated(dt, by = c("class", "index"))) {
                    abort(
                        paste0(
                            "Assertion on 'DataFrame Input #",
                            i,
                            "' failed: ",
                            "Must no duplicates among value combinations of column 'class' and 'index'"
                        ),
                        "dots_format"
                    )
                }
                set(dt, NULL, "id", NA_integer_)
            }

            # if value is character, trim spaces and convert them into NAs
            if (is.character(value <- .subset2(dt, "value"))) {
                # indicates it's a character vector
                type <- 1L

                value_chr <- stri_trim_both(.subset2(dt, "value"))
                value_chr[stri_isempty(value_chr)] <- NA_character_
                value_num <- suppressWarnings(as.double(value_chr))
                value_lgl <- rep(NA, length(value_chr))
                # if value is a list, each element should be a single character or a
                # number.
            } else {
                # indicates it's a list
                type <- 2L

                if (!is.list(value)) {
                    value <- as.list(value)
                }

                # check if NULL
                isnull <- vlapply(value, is.null)

                # make sure no NA and scalar
                qassertr(
                    value[!isnull],
                    "V1",
                    paste0("value column in DataFrame Input #", i)
                )

                # change NULL to NA
                value[isnull] <- NA_character_

                # change empty strings to NA
                value_chr <- stri_trim_both(unlist(value, FALSE, FALSE))
                value_chr[stri_isempty(value_chr)] <- NA_character_

                isnum <- vlapply(value, is.numeric)
                value_num <- rep(NA_real_, length(value))
                value_num[isnum] <- unlist(value[isnum], FALSE, FALSE)

                islgl <- vlapply(value, is.logical)
                value_lgl <- rep(NA, length(value))
                value_lgl[islgl] <- unlist(value[islgl], FALSE, FALSE)
            }

            set(
                dt,
                NULL,
                c("rleid", "value_type", "value_chr", "value_num", "value_lgl"),
                list(i, type, value_chr, value_num, value_lgl)
            )
            set(dt, NULL, "value", NULL)

            if (
                length(
                    extra_cols <- setdiff(
                        names(dt),
                        c(
                            "id",
                            "class",
                            "index",
                            "rleid",
                            "value_type",
                            "value_chr",
                            "value_num",
                            "value_lgl"
                        )
                    )
                )
            ) {
                set(dt, NULL, extra_cols, NULL)
            }

            dt
        })

        dt <- rbindlist(dt, use.names = TRUE)
        # }}}
        # match {{{
        # rename
        setnames(
            dt,
            c("id", "class", "index"),
            c("object_id", "class_name", "field_index")
        )
        dt[, by = c("rleid", "object_id"), id := .GRP]
        setorderv(dt, "id")
        set(dt, NULL, "id", NULL)

        # in this case, object_rleid is the unique identifier
        set(
            dt,
            NULL,
            "object_rleid",
            rleid(dt$rleid, dt$class_name, dt$object_id)
        )

        # extract object table
        obj_dt <- dt[,
            by = c("object_rleid"),
            list(
                rleid = rleid[[1L]],
                object_id = object_id[[1L]],
                class_name = class_name[[1L]],
                num = max(field_index),
                value_type = value_type[[1L]]
            )
        ]

        # extract all necessary fields
        if (!.exact) {
            val_dt <- tryCatch(
                get_idd_field(
                    idd_env,
                    obj_dt$class_name,
                    obj_dt$num,
                    complete = TRUE,
                    property = "type_enum"
                ),
                eplusr_error_invalid_class_name = function(e) {
                    invld <- obj_dt[
                        J(e$value[[1L]]),
                        on = "class_name",
                        mult = "first"
                    ]
                    abort(
                        paste0(
                            "Assertion on 'class column in DataFrame Input #",
                            invld$rleid,
                            "' failed: ",
                            "Must contain valid class names, but invalid one found {'",
                            invld$class_name,
                            "'}."
                        ),
                        "dots_format"
                    )
                },
                eplusr_error_invalid_field_index = function(e) {
                    invld <- obj_dt[
                        J(e$data$class_name[1L], e$data$field_in[1L]),
                        on = c("class_name", "num"),
                        mult = "first"
                    ]
                    abort(
                        paste0(
                            "Assertion on 'index column in DataFrame Input #",
                            invld$rleid,
                            "' failed: ",
                            "Must contain valid field indices, but invalid one found {'",
                            invld$num,
                            "' (Class: '",
                            invld$class_name,
                            "')}. ",
                            stri_replace_first_regex(
                                errormsg_field_index(e$data[1L]),
                                ".*\\. ",
                                ""
                            )
                        ),
                        "dots_format"
                    )
                }
            )
            set(val_dt, NULL, "field_in", NULL)
            set(val_dt, NULL, "value_id", NA_integer_)
        } else {
            val_dt <- tryCatch(
                get_idf_value(
                    idd_env,
                    idf_env,
                    obj_dt$class_name,
                    obj_dt$object_id,
                    obj_dt$num,
                    property = "type_enum",
                    complete = TRUE
                ),
                eplusr_error_invalid_class_name = function(e) {
                    invld <- obj_dt[
                        J(e$value[[1L]]),
                        on = "class_name",
                        mult = "first"
                    ]
                    abort(
                        paste0(
                            "Assertion on 'class column in DataFrame Input #",
                            invld$rleid,
                            "' failed: ",
                            "Must contain valid class names, but invalid one found {'",
                            invld$class_name,
                            "'}."
                        ),
                        "dots_format"
                    )
                },
                eplusr_error_invalid_object_id = function(e) {
                    invld <- obj_dt[
                        J(e$value[[1L]]),
                        on = "object_id",
                        mult = "first"
                    ]
                    abort(
                        paste0(
                            "Assertion on 'id column in DataFrame Input #",
                            invld$rleid,
                            "' failed: ",
                            "Must contain valid object IDs, but invalid one found {'",
                            invld$object_id,
                            "' (Class: '",
                            invld$class_name,
                            "')}."
                        ),
                        "dots_format"
                    )
                },
                eplusr_error_invalid_field_index = function(e) {
                    invld <- obj_dt[
                        J(e$data$class_name[1L], e$data$field_in[1L]),
                        on = c("class_name", "num"),
                        mult = "first"
                    ]
                    abort(
                        paste0(
                            "Assertion on 'index column in DataFrame Input #",
                            invld$rleid,
                            "' failed: ",
                            "Must contain valid field indices, but invalid one found {'",
                            invld$num,
                            "' (Class: '",
                            invld$class_name,
                            "')}. ",
                            stri_replace_first_regex(
                                errormsg_field_index(e$data[1L]),
                                ".*\\. ",
                                ""
                            )
                        ),
                        "dots_format"
                    )
                }
            )
        }

        # update class id
        obj_dt[val_dt, on = c("object_rleid" = "rleid"), class_id := i.class_id]

        # assign input value
        if (.exact) {
            set(
                val_dt,
                NULL,
                ".is_dirty",
                is.na(val_dt$value_id) | val_dt$value_id < 0L
            )
            val_dt[
                dt,
                on = c(rleid = "object_rleid", "field_index"),
                `:=`(
                    value_chr = i.value_chr,
                    value_num = i.value_num,
                    value_lgl = i.value_lgl,
                    .is_dirty = TRUE
                )
            ]
        } else {
            val_dt[
                dt,
                on = c(rleid = "object_rleid", "field_index"),
                `:=`(
                    value_chr = i.value_chr,
                    value_num = i.value_num,
                    value_lgl = i.value_lgl
                )
            ]
        }
        # update rleid related
        val_dt[
            obj_dt,
            on = c("rleid" = "object_rleid"),
            `:=`(
                rleid = i.rleid,
                object_rleid = i.object_rleid,
                value_type = i.value_type
            )
        ]
        set(obj_dt, NULL, c("num", "value_type"), NULL)
        # if value column is a character vector, need to reset values since
        # all of them are coerced regardless of field types
        val_dt[
            value_type == 1L & type_enum > IDDFIELD_TYPE$real,
            value_num := NA_real_
        ]

        # add comment column
        if (.exact) {
            add_joined_cols(
                idf_env$object,
                obj_dt,
                "object_id",
                c("object_name", "object_name_lower", "comment")
            )
        } else {
            set(obj_dt, NULL, "comment", list(list(NULL)))
        }

        # clean
        # at this point, rleid is not useful
        set(obj_dt, NULL, "rleid", obj_dt$object_rleid)
        set(obj_dt, NULL, "object_rleid", NULL)
        set(val_dt, NULL, "rleid", val_dt$object_rleid)
        set(val_dt, NULL, c("type_enum", "value_type", "object_rleid"), NULL)
        if (!.exact) {
            set(
                obj_dt,
                NULL,
                c("object_id", "object_name", "object_name_lower"),
                list(NA_integer_, NA_character_, NA_character_)
            )
            set(
                val_dt,
                NULL,
                c("object_id", "object_name"),
                list(NA_integer_, NA_character_)
            )
        }
        # }}}
    }
    # }}}

    obj <- rbindlist(list(obj_chr, obj_dt), use.names = TRUE)
    val <- rbindlist(list(val_chr, val_dt), use.names = TRUE)

    # reset rleid
    set(obj, NULL, "rleid", rleid(obj$rleid))
    set(val, NULL, "rleid", rleid(val$rleid))

    # assign default value if necessary
    if (.default) {
        track_dirty <- .exact && has_names(val, ".is_dirty")
        was_na <- if (track_dirty) is.na(val$value_chr) else NULL
        val <- assign_idf_value_default(idd_env, idf_env, val)
        if (track_dirty && length(was_na)) {
            filled <- collapse::whichv(was_na & !is.na(val$value_chr), TRUE)
            if (length(filled)) set(val, filled, ".is_dirty", TRUE)
        }
    }

    if (has_names(val, "value_lgl") && all(is.na(val$value_lgl))) {
        set(val, NULL, "value_lgl", NULL)
    }

    dirty_idx <- if (.exact && has_names(val, ".is_dirty")) {
        d <- collapse::whichv(.subset2(val, ".is_dirty"), TRUE)
        set(val, NULL, ".is_dirty", NULL)
        d
    } else {
        NULL
    }

    # keep column order
    setcolorder(
        obj,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "object_name_lower",
            "comment"
        )
    )
    setcolorder(
        val,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "field_id",
            "field_index",
            "field_name",
            "value_id",
            "value_chr",
            "value_num"
        )
    )
    if (!is.null(dirty_idx)) {
        setattr(val, "dirty_idx", dirty_idx)
    }

    list(object = obj, value = val)
}
# }}}
# expand_idf_regex {{{
#' Parse regular expression of object field values
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#'
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#'
#' @param pattern A single string of regular expression used to match field
#'        values
#'
#' @param class A character vector specifying the target class names
#'
#' @param ignore.case,perl,fixed,useBytes All of them are
#'        directly passed to [base::grepl][base::grep()] and
#'        [base::gsub][base::grep()] with the same default values.
#'
#' @return A named list of 2 [data.table::data.table()]: `object` and `value`.
#'
#' @keywords internal
#' @export
expand_idf_regex <- function(
    idd_env,
    idf_env,
    pattern,
    replacement = NULL,
    class = NULL,
    ignore.case = FALSE,
    perl = FALSE,
    fixed = FALSE,
    useBytes = FALSE
) {
    assert_string(pattern)

    if (!is.null(class) && anyDuplicated(class)) {
        abort("Class should not contain any duplication.")
    }

    idf_cache <- get_idf_cache(idf_env)
    obj_dt <- idf_env$object
    val_dt <- idf_env$value

    if (is.null(class)) {
        v_chr <- .subset2(val_dt, "value_chr")
        hit_rows <- if (length(v_chr)) {
            collapse::whichv(
                grepl(
                    pattern,
                    v_chr,
                    ignore.case = ignore.case,
                    perl = perl,
                    fixed = fixed,
                    useBytes = useBytes
                ),
                TRUE
            )
        } else {
            integer(0L)
        }
        if (length(hit_rows)) {
            raw_oids <- collapse::funique(.subset2(val_dt, "object_id")[
                hit_rows
            ])
            obj_rows <- idf_object_rows(
                idf_env,
                raw_oids,
                order = "table",
                cache = idf_cache
            )
            matched_oids <- .subset2(obj_dt, "object_id")[obj_rows]
        } else {
            matched_oids <- integer(0L)
        }
    } else {
        # validate class argument identically to get_idf_value() (must exist in current IDF)
        cls_ids <- .subset2(get_idd_class(idd_env, class), "class_id")
        obj_cids <- .subset2(obj_dt, "class_id")
        if (anyNA(collapse::fmatch(cls_ids, obj_cids))) {
            get_idf_object(idd_env, idf_env, class = class)
        }
        cand_obj_rows <- if (length(cls_ids) == 1L) {
            collapse::whichv(obj_cids, cls_ids)
        } else {
            unlist(
                lapply(cls_ids, function(cid) collapse::whichv(obj_cids, cid)),
                use.names = FALSE
            )
        }
        if (length(cand_obj_rows)) {
            cand_oids <- .subset2(obj_dt, "object_id")[cand_obj_rows]
            cand_vrows <- idf_value_rows(
                idf_env,
                cand_oids,
                order = "input",
                cache = idf_cache
            )
            if (length(cand_vrows)) {
                hit_rel <- collapse::whichv(
                    grepl(
                        pattern,
                        .subset2(val_dt, "value_chr")[cand_vrows],
                        ignore.case = ignore.case,
                        perl = perl,
                        fixed = fixed,
                        useBytes = useBytes
                    ),
                    TRUE
                )
                matched_oids <- if (length(hit_rel)) {
                    collapse::funique(.subset2(val_dt, "object_id")[cand_vrows[
                        hit_rel
                    ]])
                } else {
                    integer(0L)
                }
            } else {
                matched_oids <- integer(0L)
            }
        } else {
            matched_oids <- integer(0L)
        }
    }

    if (!length(matched_oids)) {
        obj <- get_idf_object(idd_env, idf_env, 1L)[0L]
        val <- get_idf_value(idd_env, idf_env, 1L, property = "type_enum")[0L]
        set(val, NULL, "matched", logical(0L))
    } else {
        obj <- get_idf_object(idd_env, idf_env, object = matched_oids)
        val <- get_idf_value(
            idd_env,
            idf_env,
            object = matched_oids,
            property = "type_enum"
        )
        set(
            val,
            NULL,
            "matched",
            grepl(
                pattern,
                .subset2(val, "value_chr"),
                ignore.case = ignore.case,
                perl = perl,
                fixed = fixed,
                useBytes = useBytes
            )
        )
        set(val, NULL, "rleid", rleid(.subset2(val, "object_id")))
    }

    dirty_idx <- NULL
    if (!is.null(replacement)) {
        assert_string(replacement)
        dirty_idx <- collapse::whichv(.subset2(val, "matched"), TRUE)
        if (length(dirty_idx)) {
            new_chr <- gsub(
                pattern,
                replacement,
                val$value_chr[dirty_idx],
                ignore.case = ignore.case,
                perl = perl,
                fixed = fixed,
                useBytes = useBytes
            )
            new_num <- suppressWarnings(as.double(new_chr))
            non_num <- collapse::whichv(
                val$type_enum[dirty_idx] > IDDFIELD_TYPE$real,
                TRUE
            )
            if (length(non_num)) {
                new_num[non_num] <- NA_real_
            }
            set(
                val,
                dirty_idx,
                c("value_chr", "value_num"),
                list(new_chr, new_num)
            )
        }
    }

    # keep column order
    setcolorder(
        obj,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "object_name_lower",
            "comment"
        )
    )
    setcolorder(
        val,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "field_id",
            "field_index",
            "field_name",
            "value_id",
            "value_chr",
            "value_num"
        )
    )
    if (!is.null(dirty_idx)) {
        setattr(val, "dirty_idx", dirty_idx)
    }

    list(object = obj, value = val)
}
# }}}

# OBJECT MUNIPULATION
# dup_idf_object {{{
#' Duplicate existing objects
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param dt_object A [data.table::data.table()] that contains object data.
#' @param level Validate level. Default: `eplusr_option("validate_level")`.
#'
#' @return The modified [Idf] data in a named list of 4 elements, i.e. `object`,
#' `value`, `reference`, and `modified`. First 3 elements are
#' [data.table::data.table()]s containing the actual updated [Idf] data while
#' `modified` is an integer vector containing IDs of objects that have been
#' added, deleted, directly changed, or indirectly updated due to references.
#'
#' @keywords internal
#' @export
dup_idf_object <- function(
    idd_env,
    idf_env,
    dt_object,
    level = eplusr_option("validate_level")
) {
    chk <- level_checks(level)
    # transform input names to lower case
    set(
        dt_object,
        NULL,
        "new_object_name_lower",
        stri_trans_tolower(dt_object$new_object_name)
    )

    # stop if try to dup version
    if (any(invld <- dt_object$class_name == "Version")) {
        abort(
            paste0(
                "Duplicating 'Version' object is prohibited.\n",
                paste0(
                    dt_object[
                        invld,
                        sprintf(
                            " #%s| Object ID [%i] --> Class 'Version'",
                            lpad(rleid, "0"),
                            object_id
                        )
                    ],
                    collapse = "\n"
                )
            ),
            "dup_version"
        )
    }
    # stop if trying to duplicate unique object
    if (
        chk$unique_object &&
            nrow(
                invld <- dt_object[
                    J(get_idd_class_unique(idd_env)$class_id),
                    on = "class_id",
                    nomatch = 0L
                ]
            )
    ) {
        abort(
            paste0(
                "Existing unique object cannot be duplicated. Invalid input:\n",
                get_object_info(invld, numbered = TRUE, collapse = "\n")
            ),
            "dup_unique"
        )
    }

    add_class_property(idd_env, dt_object, "has_name")
    obj <- make_idf_object_name(
        idd_env,
        idf_env,
        dt_object,
        use_old = TRUE,
        include_ori = TRUE,
        keep_na = FALSE
    )

    # update object name
    set(obj, NULL, c("object_name", "object_name_lower"), NULL)
    setnames(
        obj,
        c("new_object_name", "new_object_name_lower"),
        c("object_name", "object_name_lower")
    )

    # get new object ID
    id_obj <- new_id(idf_env$object, "object_id", nrow(obj))

    # logging
    if (
        in_verbose() &&
            any(auto <- dt_object$has_name & is.na(dt_object$new_object_name))
    ) {
        auto <- set(copy(obj), NULL, "object_id", id_obj)[auto]
        id <- get_object_info(auto, c("id", "class"))
        name <- get_object_info(
            auto,
            "name",
            prefix = " --> New ",
            numbered = FALSE
        )
        verbose_info(
            "New names of duplicated objects not given are automatically generated:\n",
            paste0(id, name, collapse = "\n")
        )
    }

    # assign new rleid
    obj <- add_rleid(obj)

    # extract value table
    val <- get_idf_value(
        idd_env,
        idf_env,
        object = obj$object_id,
        property = "is_name"
    )
    # assign new object id
    obj <- assign_new_id(idf_env, obj, "object")
    add_joined_cols(obj, val, "rleid", "object_id")

    # assign new object name
    val[obj, on = "object_id", object_name := i.object_name]
    val[
        obj[J(TRUE), on = "has_name", nomatch = NULL],
        on = c("object_id", is_name = "has_name"),
        value_chr := i.object_name
    ]

    # assign new value id
    set(val, NULL, "new_value_id", new_id(idf_env$value, "value_id", nrow(val)))

    # value reference
    # extract value reference
    # directly copy old field references excepting the name field
    dt_id <- fast_subset(val, c("object_id", "value_id", "new_value_id"))
    ref_dt <- idf_ref_slice(
        idf_env,
        collapse::funique(dt_object$object_id),
        by = "object_id",
        nomatch = 0L
    )
    dt_vids <- .subset2(dt_id, "value_id")
    matched_r <- if (nrow(ref_dt) && length(dt_vids)) {
        idf_unsorted_match_rows(.subset2(ref_dt, "value_id"), dt_vids)
    } else {
        NULL
    }
    if (!is.null(matched_r)) {
        m_r <- matched_r$m
        ok_r <- collapse::whichNA(m_r, invert = TRUE)
        if (length(ok_r)) {
            m_ok <- m_r[ok_r]
            cnt_r <- matched_r$g$group.sizes[m_ok]
            ref <- collapse::ss(
                ref_dt,
                unlist(matched_r$grp_rows[m_ok], use.names = FALSE),
                check = FALSE
            )
            set(
                ref,
                NULL,
                c("object_id", "value_id"),
                list(
                    rep.int(.subset2(dt_id, "object_id")[ok_r], cnt_r),
                    rep.int(.subset2(dt_id, "new_value_id")[ok_r], cnt_r)
                )
            )
        } else {
            ref <- collapse::ss(ref_dt, integer(0L), check = FALSE)
        }
    } else {
        ref <- collapse::ss(ref_dt, integer(0L), check = FALSE)
    }
    setcolorder(ref, names(idf_env$reference))

    # remove original ids
    set(val, NULL, "value_id", NULL)
    setnames(val, "new_value_id", "value_id")

    # NOTE: For original objects whose fields are referred by others, just keep
    # the original relation and no new relation needs to be created as one value
    # can only refer to one other value. However, it is possible that new input
    # object names can be referred by other existing objects
    add_field_property(idd_env, val, "src_enum")
    has_src <- FALSE
    if (nrow(src_val <- val[src_enum > IDDFIELD_SOURCE$none])) {
        src <- get_value_reference_map(
            idd_env,
            src_val,
            idf_env$value,
            all = FALSE
        )
        ok_src <- collapse::whichNA(.subset2(src, "value_id"), invert = TRUE)
        if (length(ok_src) < nrow(src)) {
            src <- collapse::ss(src, ok_src, check = FALSE)
        }
        if (nrow(src)) {
            has_src <- TRUE
            ref <- rbindlist(list(ref, src))
        }
    }

    res <- list(
        object = append_dt(idf_env$object, obj),
        value = append_dt(idf_env$value, val),
        reference = if (nrow(ref)) {
            append_dt(idf_env$reference, ref)
        } else {
            idf_env$reference
        },
        modified = obj$object_id
    )
    setattr(
        res,
        "state_meta",
        list(
            structural = TRUE,
            name_changed = TRUE,
            cache_delta = list(
                op = "append",
                ref_appended = nrow(ref) > 0L && !has_src
            )
        )
    )
    res
}
# }}}
# add_idf_object {{{
#' Add new objects
#'
#' @inherit dup_idf_object
#' @param dt_value A [data.table::data.table()] that contains value data.
#' @param default If `TRUE`, default values are used for those blank
#'        fields if possible. If `FALSE`, empty fields are kept blank.
#'        Default: `TRUE`.
#' @param unique If `TRUE`, there are same objects in current [Idf] as input,
#'        duplications in input are removed. Default: `FALSE`.
#' @param empty If `TRUE`, trailing empty fields are kept. Default: `FALSE`.
#' @param level Validate level. Default: `eplusr_option("validate_level")`.
#'
#' @keywords internal
#' @export
add_idf_object <- function(
    idd_env,
    idf_env,
    dt_object,
    dt_value,
    default = TRUE,
    unique = FALSE,
    empty = FALSE,
    level = eplusr_option("validate_level")
) {
    chk <- level_checks(level)
    cache <- get_idd_cache(idd_env)
    # stop if try to add version
    if (collapse::anyv(dt_object$class_name, "Version")) {
        invld <- collapse::whichv(dt_object$class_name, "Version")
        abort(
            paste0(
                "Adding 'Version' object is prohibited. Invalid input:\n",
                paste0(
                    sprintf(
                        " #%s| Class 'Version'",
                        lpad(dt_object$rleid[invld], "0")
                    ),
                    collapse = "\n"
                )
            ),
            "add_version"
        )
    }
    # stop if trying to add another unique object
    if (chk$unique_object) {
        is_uni <- idd_env$class$unique_object[idd_class_id_rows(
            cache,
            idd_env$class,
            dt_object$class_id
        )]
        w_uni <- collapse::whichv(is_uni, TRUE)
        if (length(w_uni)) {
            uni <- dt_object[w_uni]
            # try to add multi objects in unique classes
            if (collapse::any_duplicated(uni$class_id)) {
                abort(
                    paste0(
                        "Unique object can only be added only once. Invalid input:\n",
                        paste0(
                            uni[
                                duplicated(class_id),
                                sprintf(
                                    " #%s| Class '%s'",
                                    lpad(rleid, "0"),
                                    class_name
                                )
                            ],
                            collapse = "\n"
                        )
                    ),
                    "add_unique"
                )
            }

            if (length(idf_env$object$class_id %iin% uni$class_id)) {
                invld <- idf_env$object[
                    fast_subset(uni, c("rleid", "class_id", "class_name")),
                    on = "class_id",
                    nomatch = 0L
                ]
                abort(
                    paste0(
                        "Adding new object in existing unique-object class is prohibited. Invalid input:\n",
                        get_object_info(
                            invld[, object_id := -rleid],
                            numbered = TRUE,
                            collapse = "\n"
                        )
                    ),
                    "add_unique"
                )
            }
        }
    }

    # assign object id
    dt_object <- assign_new_id(idf_env, dt_object, "object")
    obj_pos <- if (identical(dt_object$rleid, seq_len(nrow(dt_object)))) {
        dt_value$rleid
    } else {
        collapse::fmatch(dt_value$rleid, dt_object$rleid)
    }
    set(dt_value, NULL, "object_id", dt_object$object_id[obj_pos])

    # assign value id
    dt_value <- assign_new_id(idf_env, dt_value, "value")

    dt_value <- standardize_idf_logical_choice(idd_env, dt_value)

    # update object name
    is_nm <- if (has_names(dt_value, "is_name")) {
        dt_value$is_name
    } else {
        idd_env$field$is_name[idd_field_id_rows(
            cache,
            idd_env$field,
            dt_value$field_id
        )]
    }
    w_nm <- collapse::whichv(is_nm, TRUE)
    if (length(w_nm)) {
        set(dt_object, obj_pos[w_nm], "object_name", dt_value$value_chr[w_nm])
    }
    set(
        dt_object,
        NULL,
        "object_name_lower",
        stri_trans_tolower(dt_object$object_name)
    )
    if (has_names(dt_value, "is_name")) {
        set(dt_value, NULL, "is_name", NULL)
    }
    set(dt_value, NULL, "object_name", dt_object$object_name[obj_pos])

    # assign default values
    if (default) {
        dt_value <- assign_idf_value_default(idd_env, idf_env, dt_value)
    }

    # delete empty fields
    if (!empty) {
        dt_value <- remove_empty_fields(idd_env, idf_env, dt_value)
    }

    # remove duplications
    if (unique) {
        l <- remove_duplicated_objects(idd_env, idf_env, dt_object, dt_value)
        dt_object <- l$object
        dt_value <- l$value
    }
    # if all inputs are duplications
    if (!nrow(dt_object)) {
        if (unique) {
            verbose_info("After removing duplications, nothing to add.")
        }
        return(list(
            object = idf_env$object,
            value = idf_env$value,
            reference = idf_env$reference,
            modified = integer()
        ))
    }

    # validate {{{
    # skip unique object checking
    chk$unique_object <- FALSE

    # temporarily change object id for error printing
    id_obj <- dt_object$object_id
    id_val <- dt_value$object_id
    set(dt_object, NULL, "object_id", -dt_object$rleid)
    set(dt_value, NULL, "object_id", -dt_value$rleid)

    # validate
    validity <- validate_on_level(
        idd_env,
        idf_env,
        dt_object,
        dt_value,
        level = chk
    )
    assert_valid(validity, "add")

    set(dt_object, NULL, "object_id", id_obj)
    set(dt_value, NULL, "object_id", id_val)
    # }}}

    # add reference {{{
    # Consume pure ref_delta returned by check_invalid_reference() without mutating idf_env$reference
    if (chk$reference) {
        ref_delta <- attr(validity, "ref_delta", exact = TRUE)
        if (is.null(ref_delta) || !nrow(ref_delta)) {
            ref <- idf_env$reference[0L]
        } else {
            ref <- copy(ref_delta)
            rle_seq <- identical(dt_object$rleid, seq_len(nrow(dt_object)))
            i <- collapse::whichv(ref$object_id < 0L, TRUE)
            if (length(i)) {
                rle <- -ref$object_id[i]
                pos <- if (rle_seq) {
                    rle
                } else {
                    collapse::fmatch(rle, dt_object$rleid)
                }
                set(ref, i, "object_id", dt_object$object_id[pos])
            }
            j <- collapse::whichv(ref$src_object_id < 0L, TRUE)
            if (length(j)) {
                rle <- -ref$src_object_id[j]
                pos <- if (rle_seq) {
                    rle
                } else {
                    collapse::fmatch(rle, dt_object$rleid)
                }
                set(ref, j, "src_object_id", dt_object$object_id[pos])
            }
        }
        # manually check new reference
    } else {
        ref <- get_idf_value_reference_map(
            idd_env,
            idf_env,
            dt_value,
            dt_value,
            replace_vid = FALSE,
            all = TRUE
        )
    }

    # here should only find if any values in the original IDF reference input
    # values. references among input values have been handled previously
    src <- get_value_reference_map(
        idd_env,
        dt_value,
        idf_env$value,
        all = FALSE,
        src_object = dt_object
    )
    has_src <- nrow(src) > 0L
    if (has_src) {
        ref <- if (nrow(ref)) unique(rbindlist(list(ref, src))) else unique(src)
    }
    # }}}

    ref_out <- if (!nrow(ref)) {
        idf_env$reference
    } else if (!has_src) {
        append_dt(idf_env$reference, ref)
    } else {
        append_dt(idf_env$reference, ref, "value_id")
    }

    res <- list(
        object = append_dt(idf_env$object, dt_object),
        value = append_dt(idf_env$value, dt_value),
        reference = ref_out,
        modified = dt_object$object_id
    )
    setattr(
        res,
        "state_meta",
        list(
            structural = TRUE,
            name_changed = TRUE,
            cache_delta = list(
                op = "append",
                ref_appended = nrow(ref) > 0L && !has_src
            )
        )
    )
    res
}
# }}}
# set_idf_object {{{
#' Modifying existing objects
#'
#' @inherit add_idf_object
#'
#' @keywords internal
#' @export
set_idf_object <- function(
    idd_env,
    idf_env,
    dt_object,
    dt_value,
    empty = FALSE,
    level = eplusr_option("validate_level"),
    replace = FALSE
) {
    chk <- level_checks(level)
    cache <- get_idd_cache(idd_env)
    idf_cache <- get_idf_cache(idf_env)
    # stop if try to modify version
    if (collapse::anyv(dt_object$class_name, "Version")) {
        invld <- collapse::whichv(dt_object$class_name, "Version")
        abort(
            paste0(
                "Modifying 'Version' object is prohibited. Invalid input:\n",
                paste0(
                    sprintf(
                        " #%s| Class 'Version'",
                        lpad(dt_object$rleid[invld], "0")
                    ),
                    collapse = "\n"
                )
            ),
            "set_version"
        )
    }
    # stop if modifying same object multiple times
    if (
        length(dt_object$object_id) > 1L &&
            collapse::any_duplicated(dt_object$object_id)
    ) {
        abort(
            paste0(
                "Cannot modify same object multiple times. Invalid input:\n",
                get_object_info(
                    dt_object[duplicated(object_id)],
                    collapse = "\n"
                )
            ),
            "set_same"
        )
    }

    dirty_idx <- if (isTRUE(replace)) {
        NULL
    } else {
        attr(dt_value, "dirty_idx", exact = TRUE)
    }
    if (!is.null(dirty_idx)) {
        dirty_idx <- as.integer(dirty_idx)
        if (length(dirty_idx)) {
            dirty_idx <- dirty_idx[
                !is.na(dirty_idx) &
                    dirty_idx >= 1L &
                    dirty_idx <= nrow(dt_value)
            ]
        }
    }

    # add new value id in case there are new fields added
    w_neg <- collapse::whichv(dt_value$value_id < 0L, TRUE)
    if (length(w_neg)) {
        set(
            dt_value,
            w_neg,
            "value_id",
            new_id(idf_env$value, "value_id", length(w_neg))
        )
        if (!is.null(dirty_idx)) {
            dirty_idx <- sort.int(collapse::funique(c(dirty_idx, w_neg)))
        }
    }

    if (!is.null(dirty_idx) && has_names(dt_value, "value_lgl")) {
        w_lgl <- collapse::whichNA(dt_value$value_lgl, invert = TRUE)
        if (length(w_lgl)) {
            dirty_idx <- sort.int(collapse::funique(c(dirty_idx, w_lgl)))
        }
    }

    dt_value <- standardize_idf_logical_choice(idd_env, dt_value)

    # update object name
    obj_pos <- collapse::fmatch(dt_value$object_id, dt_object$object_id)
    is_nm <- if (has_names(dt_value, "is_name")) {
        dt_value$is_name
    } else {
        idd_env$field$is_name[idd_field_id_rows(
            cache,
            idd_env$field,
            dt_value$field_id
        )]
    }
    w_nm <- collapse::whichv(is_nm, TRUE)
    if (length(w_nm)) {
        set(dt_object, obj_pos[w_nm], "object_name", dt_value$value_chr[w_nm])
    }
    set(
        dt_object,
        NULL,
        "object_name_lower",
        stri_trans_tolower(dt_object$object_name)
    )
    if (has_names(dt_value, "is_name")) {
        set(dt_value, NULL, "is_name", NULL)
    }
    set(dt_value, NULL, "object_name", dt_object$object_name[obj_pos])

    # delete empty fields
    id_del <- integer()
    if (!empty && nrow(dt_value)) {
        dt_chk <- dt_value
        u_oids <- collapse::funique(dt_value$object_id)
        u_obj_pos <- collapse::fmatch(u_oids, dt_object$object_id)
        idf_val <- idf_env$value

        # append fields before checking. See #310
        fld_dt <- idd_env$field
        if (length(u_oids) == 1L) {
            exist_n <- idf_value_counts(
                idf_env,
                u_oids,
                nomatch = 0L,
                cache = idf_cache
            )
            in_n <- nrow(dt_value)
            if (exist_n > in_n) {
                m_val <- idf_value_rows(
                    idf_env,
                    u_oids,
                    order = "table",
                    cache = idf_cache
                )
                sub_fid <- idf_val$field_id[m_val]
                sub_frows <- idd_field_id_rows(cache, fld_dt, sub_fid)
                sub_fidx <- fld_dt$field_index[sub_frows]
                k_app <- collapse::whichv(sub_fidx > in_n, TRUE)
                if (length(k_app)) {
                    vk <- m_val[k_app]
                    fk <- sub_frows[k_app]
                    nk <- length(k_app)
                    p1 <- u_obj_pos[[1L]]
                    val_append <- list(
                        rleid = rep.int(dt_object$rleid[[p1]], nk),
                        class_id = rep.int(dt_object$class_id[[p1]], nk),
                        class_name = rep.int(dt_object$class_name[[p1]], nk),
                        object_id = rep.int(u_oids, nk),
                        object_name = rep.int(dt_object$object_name[[p1]], nk),
                        field_id = sub_fid[k_app],
                        field_index = sub_fidx[k_app],
                        field_name = fld_dt$field_name[fk],
                        value_id = idf_val$value_id[vk],
                        value_chr = idf_val$value_chr[vk],
                        value_num = idf_val$value_num[vk]
                    )
                    dt_chk <- rbindlist(list(dt_value, val_append), fill = TRUE)
                }
            }
        } else {
            exist_n <- idf_value_counts(
                idf_env,
                u_oids,
                nomatch = 0L,
                cache = idf_cache
            )
            g_in <- collapse::GRP(
                dt_value$object_id,
                sort = FALSE,
                return.groups = TRUE,
                return.order = FALSE
            )
            in_n <- integer(length(u_oids))
            in_n[collapse::fmatch(
                grp_group_values(g_in),
                u_oids
            )] <- g_in$group.sizes

            if (any(exist_n > in_n)) {
                need_oids <- u_oids[exist_n > in_n]
                m_val <- idf_value_rows(
                    idf_env,
                    need_oids,
                    order = "table",
                    cache = idf_cache
                )
                if (length(m_val)) {
                    sub_oid <- idf_val$object_id[m_val]
                    sub_pos <- collapse::fmatch(sub_oid, u_oids)
                    sub_fid <- idf_val$field_id[m_val]
                    sub_frows <- idd_field_id_rows(cache, fld_dt, sub_fid)
                    sub_fidx <- fld_dt$field_index[sub_frows]
                    k_app <- collapse::whichv(sub_fidx > in_n[sub_pos], TRUE)
                    if (length(k_app)) {
                        vk <- m_val[k_app]
                        pk <- u_obj_pos[sub_pos[k_app]]
                        fk <- sub_frows[k_app]
                        val_append <- list(
                            rleid = dt_object$rleid[pk],
                            class_id = dt_object$class_id[pk],
                            class_name = dt_object$class_name[pk],
                            object_id = sub_oid[k_app],
                            object_name = dt_object$object_name[pk],
                            field_id = sub_fid[k_app],
                            field_index = sub_fidx[k_app],
                            field_name = fld_dt$field_name[fk],
                            value_id = idf_val$value_id[vk],
                            value_chr = idf_val$value_chr[vk],
                            value_num = idf_val$value_num[vk]
                        )
                        dt_chk <- rbindlist(
                            list(dt_value, val_append),
                            fill = TRUE
                        )
                    }
                }
            }
        }

        id_all <- dt_chk$value_id
        dt_value <- remove_empty_fields(idd_env, idf_env, dt_chk)
        if (nrow(dt_value) < length(id_all)) {
            id_del <- setdiff(id_all, dt_value$value_id)
            dirty_idx <- NULL
        }
    }

    # validate
    validity <- validate_on_level(
        idd_env,
        idf_env,
        dt_object,
        dt_value,
        level = chk,
        dirty_idx = dirty_idx
    )
    assert_valid(validity, "set")

    fld_dt <- idd_env$field
    check_rows <- if (is.null(dirty_idx)) seq_len(nrow(dt_value)) else dirty_idx

    # remove existing references whose object_list fields have been set to empty. see #355
    na_vids <- integer(0L)
    if (length(check_rows)) {
        na_pos <- collapse::whichNA(dt_value$value_chr[check_rows])
        if (length(na_pos)) {
            na_rows <- check_rows[na_pos]
            na_te <- if (has_names(dt_value, "type_enum")) {
                dt_value$type_enum[na_rows]
            } else {
                fld_dt$type_enum[idd_field_id_rows(
                    cache,
                    fld_dt,
                    dt_value$field_id[na_rows]
                )]
            }
            na_obj <- collapse::whichv(na_te == IDDFIELD_TYPE$object_list, TRUE)
            if (length(na_obj)) na_vids <- dt_value$value_id[na_rows[na_obj]]
        }
    }

    all_ref <- idf_env$reference
    ref_filtered <- FALSE
    if (length(na_vids) && nrow(all_ref)) {
        cand_r <- idf_ref_rows(
            idf_env,
            dt_object$object_id,
            by = "object_id",
            order = "table",
            cache = idf_cache
        )
        drop_r <- if (length(cand_r)) {
            cand_r[all_ref$value_id[cand_r] %iin% na_vids]
        } else {
            integer(0L)
        }
        if (length(drop_r)) {
            all_ref <- all_ref[-drop_r]
            ref_filtered <- TRUE
        }
    }

    # extract reference {{{
    # Consume pure ref_delta returned by check_invalid_reference() without mutating idf_env$reference
    if (chk$reference) {
        ref_out <- attr(validity, "ref_delta", exact = TRUE)
        # manually check new reference on dirty rows
    } else if (length(check_rows)) {
        val_for_ref <- if (is.null(dirty_idx)) {
            dt_value
        } else {
            collapse::ss(dt_value, check_rows, check = FALSE)
        }
        ref_out <- get_idf_value_reference_map(
            idd_env,
            idf_env,
            dt_value,
            val_for_ref,
            replace_vid = TRUE,
            all = TRUE
        )
    } else {
        ref_out <- NULL
    }
    has_ref_out <- !is.null(ref_out) && nrow(ref_out) > 0L

    # Only scan reverse references and incoming cascades when replace = TRUE or a dirty
    # src_enum > 0L field is new or actually changed value
    if (isTRUE(replace)) {
        src <- get_value_reference_map(
            idd_env,
            dt_value,
            idf_env$value,
            all = FALSE,
            src_object = dt_object
        )
        src_oids_cascade <- dt_object$object_id
    } else {
        changed_src_rows <- integer(0L)
        if (length(check_rows)) {
            chk_se <- if (has_names(dt_value, "src_enum")) {
                dt_value$src_enum[check_rows]
            } else {
                fld_dt$src_enum[idd_field_id_rows(
                    cache,
                    fld_dt,
                    dt_value$field_id[check_rows]
                )]
            }
            w_src <- collapse::whichv(chk_se > 0L, TRUE)
            if (length(w_src)) {
                cand_src <- check_rows[w_src]
                m_sv <- idf_value_id_rows(
                    idf_env,
                    dt_value$value_id[cand_src],
                    cache = idf_cache
                )
                is_new_sv <- is.na(m_sv)
                if (all(is_new_sv)) {
                    changed_src_rows <- cand_src
                } else {
                    exist_idx <- collapse::whichv(is_new_sv, FALSE)
                    rows_sv <- m_sv[exist_idx]
                    c_exist <- cand_src[exist_idx]
                    old_c <- .subset2(idf_env$value, "value_chr")[rows_sv]
                    new_c <- dt_value$value_chr[c_exist]
                    old_n <- .subset2(idf_env$value, "value_num")[rows_sv]
                    new_n <- dt_value$value_num[c_exist]
                    same_c <- (is.na(old_c) & is.na(new_c)) |
                        (!is.na(old_c) & !is.na(new_c) & old_c == new_c)
                    same_n <- (is.na(old_n) & is.na(new_n)) |
                        (!is.na(old_n) & !is.na(new_n) & old_n == new_n)
                    chg_e <- collapse::whichv(same_c & same_n, FALSE)
                    new_idx <- collapse::whichv(is_new_sv, TRUE)
                    changed_src_rows <- if (length(new_idx) && length(chg_e)) {
                        c(cand_src[new_idx], c_exist[chg_e])
                    } else if (length(new_idx)) {
                        cand_src[new_idx]
                    } else if (length(chg_e)) {
                        c_exist[chg_e]
                    } else {
                        integer(0L)
                    }
                }
            }
        }

        if (length(changed_src_rows)) {
            src_dt <- if (length(changed_src_rows) == nrow(dt_value)) {
                dt_value
            } else {
                collapse::ss(dt_value, changed_src_rows, check = FALSE)
            }
            src <- get_value_reference_map(
                idd_env,
                src_dt,
                idf_env$value,
                all = FALSE,
                src_object = dt_object
            )
            src_oids_cascade <- collapse::funique(dt_value$object_id[
                changed_src_rows
            ])
        } else {
            src <- NULL
            src_oids_cascade <- integer(0L)
        }
    }
    has_src_ref <- !is.null(src) && nrow(src) > 0L

    ref_commit <- if (has_ref_out && has_src_ref) {
        unique(rbindlist(list(ref_out, src)))
    } else if (has_ref_out) {
        ref_out
    } else if (has_src_ref) {
        unique(src)
    } else {
        NULL
    }

    # Compute cascaded value updates on external referencing objects only when source values changed
    casc_vid <- integer(0L)
    casc_rows <- integer(0L)
    casc_chr <- character(0L)
    casc_num <- numeric(0L)
    upd <- integer(0L)
    old_ref_in_oids <- integer(0L)

    if (length(src_oids_cascade)) {
        # Existing incoming references to modified source objects (O(1) via lazy ref_by_src_oid)
        ref_in_old <- idf_ref_slice(
            idf_env,
            src_oids_cascade,
            by = "src_object_id",
            nomatch = 0L,
            cache = idf_cache
        )
        if (nrow(ref_in_old)) {
            old_ref_in_oids <- collapse::funique(.subset2(
                ref_in_old,
                "object_id"
            ))
            excl_vids <- c(na_vids, id_del, if (has_ref_out) ref_out$value_id)
            drop_in <- integer(0L)
            if (length(excl_vids)) {
                drop_in <- ref_in_old$value_id %iin% excl_vids
            }
            if (length(id_del)) {
                drop_s <- ref_in_old$src_value_id %iin% id_del
                if (length(drop_s)) {
                    drop_in <- if (length(drop_in)) {
                        collapse::funique(c(drop_in, drop_s))
                    } else {
                        drop_s
                    }
                }
            }
            if (length(drop_in)) {
                ref_in_old <- collapse::ss(
                    ref_in_old,
                    seq_len(nrow(ref_in_old))[-drop_in],
                    check = FALSE
                )
            }
        }

        ref_cascade <- if (nrow(ref_in_old) && has_src_ref) {
            unique(rbindlist(list(ref_in_old, src)))
        } else if (nrow(ref_in_old)) {
            ref_in_old
        } else if (has_src_ref) {
            src
        } else {
            NULL
        }

        if (!is.null(ref_cascade) && nrow(ref_cascade)) {
            m_src <- collapse::fmatch(
                ref_cascade$src_value_id,
                dt_value$value_id
            )
            has_src <- collapse::whichNA(m_src, invert = TRUE)
            if (length(has_src)) {
                # Exclude rows whose target value_id is itself in dt_value (dt_value takes precedence)
                tgt_vids_all <- ref_cascade$value_id[has_src]
                ext_mask <- is.na(collapse::fmatch(
                    tgt_vids_all,
                    dt_value$value_id
                ))
                has_src <- has_src[ext_mask]
            }
            if (length(has_src)) {
                ref_chr <- dt_value$value_chr[m_src[has_src]]
                ref_num <- dt_value$value_num[m_src[has_src]]
                cls_ref <- collapse::whichv(
                    ref_cascade$src_enum[has_src] == IDDFIELD_SOURCE$class,
                    TRUE
                )
                if (length(cls_ref)) {
                    m_co <- collapse::fmatch(
                        ref_cascade$src_object_id[has_src[cls_ref]],
                        dt_object$object_id
                    )
                    ref_chr[cls_ref] <- dt_object$class_name[m_co]
                }
                ok_ref <- collapse::whichNA(ref_chr, invert = TRUE)
                if (length(ok_ref)) {
                    hs_ok <- has_src[ok_ref]
                    cand_vids <- ref_cascade$value_id[hs_ok]
                    m_tgt <- idf_value_id_rows(
                        idf_env,
                        cand_vids,
                        cache = idf_cache
                    )
                    ok_tgt <- collapse::whichNA(m_tgt, invert = TRUE)
                    if (length(ok_tgt)) {
                        rows_t <- m_tgt[ok_tgt]
                        new_chr <- ref_chr[ok_ref[ok_tgt]]
                        new_num <- ref_num[ok_ref[ok_tgt]]
                        old_chr <- .subset2(idf_env$value, "value_chr")[rows_t]
                        old_num <- .subset2(idf_env$value, "value_num")[rows_t]
                        same_chr <- (is.na(old_chr) & is.na(new_chr)) |
                            (!is.na(old_chr) &
                                !is.na(new_chr) &
                                old_chr == new_chr)
                        same_num <- (is.na(old_num) & is.na(new_num)) |
                            (!is.na(old_num) &
                                !is.na(new_num) &
                                old_num == new_num)
                        chg <- collapse::whichv(same_chr & same_num, FALSE)
                        if (length(chg)) {
                            casc_rows <- rows_t[chg]
                            casc_vid <- cand_vids[ok_tgt[chg]]
                            casc_chr <- new_chr[chg]
                            casc_num <- new_num[chg]
                            u_oids <- collapse::funique(ref_cascade$object_id[hs_ok[ok_tgt[
                                chg
                            ]]])
                            upd <- u_oids[is.na(collapse::fmatch(
                                u_oids,
                                dt_object$object_id
                            ))]
                        }
                    }
                }
            }
        }
    }
    # }}}

    apply_ref_delta <- function(base_ref, delta_ref, was_filtered) {
        if (is.null(delta_ref) || !nrow(delta_ref)) {
            return(base_ref)
        }
        vids <- collapse::funique(delta_ref$value_id)
        exist_sub <- if (!was_filtered && nrow(base_ref)) {
            sub <- idf_ref_slice(
                idf_env,
                collapse::funique(delta_ref$object_id),
                by = "object_id",
                nomatch = 0L,
                cache = idf_cache
            )
            if (nrow(sub)) {
                hit <- sub$value_id %iin% vids
                if (length(hit) < nrow(sub)) {
                    collapse::ss(sub, hit, check = FALSE)
                } else {
                    sub
                }
            } else {
                sub
            }
        } else if (nrow(base_ref)) {
            hit <- base_ref$value_id %iin% vids
            collapse::ss(base_ref, hit, check = FALSE)
        } else {
            base_ref[0L]
        }

        if (nrow(exist_sub) == nrow(delta_ref)) {
            same_ref <- if (nrow(delta_ref) == 1L) {
                identical(exist_sub$object_id, delta_ref$object_id) &&
                    identical(exist_sub$value_id, delta_ref$value_id) &&
                    identical(
                        exist_sub$src_object_id,
                        delta_ref$src_object_id
                    ) &&
                    identical(exist_sub$src_value_id, delta_ref$src_value_id) &&
                    identical(exist_sub$src_enum, delta_ref$src_enum)
            } else {
                o1 <- collapse::radixorder(
                    exist_sub$value_id,
                    exist_sub$src_value_id,
                    exist_sub$src_object_id,
                    exist_sub$src_enum
                )
                o2 <- collapse::radixorder(
                    delta_ref$value_id,
                    delta_ref$src_value_id,
                    delta_ref$src_object_id,
                    delta_ref$src_enum
                )
                identical(exist_sub$object_id[o1], delta_ref$object_id[o2]) &&
                    identical(exist_sub$value_id[o1], delta_ref$value_id[o2]) &&
                    identical(
                        exist_sub$src_object_id[o1],
                        delta_ref$src_object_id[o2]
                    ) &&
                    identical(
                        exist_sub$src_value_id[o1],
                        delta_ref$src_value_id[o2]
                    ) &&
                    identical(exist_sub$src_enum[o1], delta_ref$src_enum[o2])
            }
            if (same_ref) return(base_ref)
        }
        append_dt(base_ref, delta_ref, "value_id")
    }

    # Fast in-place path when all modified object_id/value_id already exist
    # with unchanged structural keys (class_id, object_id, field_id)
    if (!length(id_del) && !replace) {
        m_v <- idf_value_id_rows(idf_env, dt_value$value_id, cache = idf_cache)
        m_o <- idf_object_rows(idf_env, dt_object$object_id, cache = idf_cache)
        if (
            !anyNA(m_v) &&
                !anyNA(m_o) &&
                identical(idf_env$object$class_id[m_o], dt_object$class_id) &&
                identical(idf_env$value$object_id[m_v], dt_value$object_id) &&
                identical(idf_env$value$field_id[m_v], dt_value$field_id)
        ) {
            old_nm_lwr <- idf_env$object$object_name_lower[m_o]
            name_changed <- !identical(old_nm_lwr, dt_object$object_name_lower)
            obj_same <- !name_changed &&
                identical(
                    idf_env$object$object_name[m_o],
                    dt_object$object_name
                ) &&
                identical(idf_env$object$comment[m_o], dt_object$comment)
            write_v <- if (is.null(dirty_idx)) m_v else m_v[dirty_idx]
            write_chr <- if (is.null(dirty_idx)) {
                dt_value$value_chr
            } else {
                dt_value$value_chr[dirty_idx]
            }
            write_num <- if (is.null(dirty_idx)) {
                dt_value$value_num
            } else {
                dt_value$value_num[dirty_idx]
            }
            ref_out_tbl <- apply_ref_delta(all_ref, ref_commit, ref_filtered)

            st <- idf_state_get(idf_env)
            if (!is.null(st)) {
                detach_tbls <- character(0L)
                if (!obj_same) {
                    detach_tbls <- "object"
                }
                if (length(write_v) || length(casc_rows)) {
                    detach_tbls <- c(detach_tbls, "value")
                }
                if (length(detach_tbls)) {
                    idf_state_detach(
                        idf_env,
                        detach_tbls,
                        preserve_cache = TRUE,
                        preserve_obj_name = TRUE
                    )
                }
                if (!obj_same) {
                    set(
                        idf_env$object,
                        m_o,
                        c("object_name", "object_name_lower", "comment"),
                        list(
                            dt_object$object_name,
                            dt_object$object_name_lower,
                            dt_object$comment
                        )
                    )
                }
                if (length(casc_rows)) {
                    set(
                        idf_env$value,
                        casc_rows,
                        c("value_chr", "value_num"),
                        list(casc_chr, casc_num)
                    )
                }
                if (length(write_v)) {
                    set(
                        idf_env$value,
                        write_v,
                        c("value_chr", "value_num"),
                        list(write_chr, write_num)
                    )
                }
                dirty_oids <- c(dt_object$object_id, upd, old_ref_in_oids)
                if (length(dirty_oids) > 1L) {
                    dirty_oids <- collapse::funique(dirty_oids)
                }
                c_delta <- if (name_changed) {
                    list(
                        op = "patch",
                        obj_rows = m_o,
                        old_names = old_nm_lwr,
                        new_names = dt_object$object_name_lower
                    )
                } else {
                    list(op = "patch", clear_obj_name = FALSE)
                }
                res <- list(
                    object = idf_env$object,
                    value = idf_env$value,
                    reference = ref_out_tbl,
                    modified = c(dt_object$object_id, upd)
                )
                setattr(
                    res,
                    "state_meta",
                    list(
                        structural = FALSE,
                        name_changed = name_changed ||
                            length(src_oids_cascade) > 0L,
                        dirty_oids = dirty_oids,
                        cache_delta = c_delta
                    )
                )
                return(res)
            }

            obj_out <- if (obj_same) {
                idf_env$object
            } else {
                o <- copy(idf_env$object)
                set(
                    o,
                    m_o,
                    c("object_name", "object_name_lower", "comment"),
                    list(
                        dt_object$object_name,
                        dt_object$object_name_lower,
                        dt_object$comment
                    )
                )
                if (is.unsorted(o$object_id)) {
                    setorderv(o, "object_id")
                }
                o
            }
            val_out <- copy(idf_env$value)
            if (length(casc_rows)) {
                set(
                    val_out,
                    casc_rows,
                    c("value_chr", "value_num"),
                    list(casc_chr, casc_num)
                )
            }
            if (length(write_v)) {
                set(
                    val_out,
                    write_v,
                    c("value_chr", "value_num"),
                    list(write_chr, write_num)
                )
            }
            if (nrow(val_out) > 1L) {
                max_fid <- as.double(max(val_out$field_id)) + 1.0
                if (
                    is.unsorted(
                        as.double(val_out$object_id) *
                            max_fid +
                            val_out$field_id
                    )
                ) {
                    setorderv(val_out, c("object_id", "field_id"))
                }
            }
            return(list(
                object = obj_out,
                value = val_out,
                reference = ref_out_tbl,
                modified = c(dt_object$object_id, upd)
            ))
        }
    }

    if (length(id_del)) {
        if (replace) {
            drop_v <- idf_env$value$object_id %iin% id_del
            value <- append_dt(
                if (length(drop_v)) idf_env$value[-drop_v] else idf_env$value,
                dt_value,
                "object_id"
            )
        } else {
            drop_v <- idf_env$value$value_id %iin% id_del
            value <- append_dt(
                if (length(drop_v)) idf_env$value[-drop_v] else idf_env$value,
                dt_value,
                "value_id"
            )
        }

        # remove existing references whose fields have been set to empty. see #355
        if (nrow(all_ref)) {
            dr1 <- all_ref$value_id %iin% id_del
            dr2 <- all_ref$src_value_id %iin% id_del
            dr <- if (length(dr1) && length(dr2)) {
                collapse::funique(c(dr1, dr2))
            } else if (length(dr1)) {
                dr1
            } else {
                dr2
            }
            if (length(dr)) {
                all_ref <- all_ref[-dr]
                ref_filtered <- TRUE
            }
        }
        if (!is.null(ref_commit) && nrow(ref_commit)) {
            dr1 <- ref_commit$value_id %iin% id_del
            dr2 <- ref_commit$src_value_id %iin% id_del
            dr <- if (length(dr1) && length(dr2)) {
                collapse::funique(c(dr1, dr2))
            } else if (length(dr1)) {
                dr1
            } else {
                dr2
            }
            if (length(dr)) ref_commit <- ref_commit[-dr]
        }
    } else {
        if (replace) {
            value <- append_dt(idf_env$value, dt_value, "object_id")
        } else {
            value <- append_dt(idf_env$value, dt_value, "value_id")
        }
    }

    if (length(casc_vid)) {
        m_c <- collapse::fmatch(casc_vid, value$value_id)
        ok_c <- collapse::whichNA(m_c, invert = TRUE)
        if (length(ok_c)) {
            set(
                value,
                m_c[ok_c],
                c("value_chr", "value_num"),
                list(casc_chr[ok_c], casc_num[ok_c])
            )
        }
    }

    order_idf_data(list(
        object = append_dt(idf_env$object, dt_object, "object_id"),
        value = value,
        reference = apply_ref_delta(all_ref, ref_commit, ref_filtered),
        modified = c(dt_object$object_id, upd)
    ))
}
# }}}
# patch_idf_fields_core {{{
patch_idf_fields_core <- function(
    idd_env,
    idf_env,
    object_ids,
    p_obj_idx,
    p_fidx,
    p_vchr,
    p_vnum,
    p_vlgl = NULL,
    updaters = NULL,
    comments = NULL,
    has_comment = FALSE,
    clear_comment = FALSE,
    default = TRUE,
    empty = FALSE,
    level = eplusr_option("validate_level"),
    default_all_blank = FALSE
) {
    m <- length(object_ids)
    if (!m) {
        return(list(
            object = idf_env$object,
            value = idf_env$value,
            reference = idf_env$reference,
            modified = integer(0L)
        ))
    }

    idf_cache <- get_idf_cache(idf_env)
    idd_cache <- get_idd_cache(idd_env)
    obj_rows <- idf_object_rows(idf_env, object_ids, cache = idf_cache)
    if (anyNA(obj_rows)) {
        abort_bad_key("object ID", object_ids[is.na(obj_rows)])
    }
    if (m > 1L && collapse::any_duplicated(object_ids)) {
        dup_ids <- object_ids[duplicated(object_ids)]
        dup_obj <- get_idf_object(idd_env, idf_env, object = dup_ids)
        abort(
            paste0(
                "Cannot modify same object multiple times. Invalid input:\n",
                get_object_info(dup_obj, collapse = "\n")
            ),
            "set_same"
        )
    }

    idf_obj <- idf_env$object
    idf_val <- idf_env$value
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field

    obj_cids <- .subset2(idf_obj, "class_id")[obj_rows]
    obj_crows <- idd_class_id_rows(idd_cache, cls_dt, obj_cids)
    obj_cnms <- .subset2(cls_dt, "class_name")[obj_crows]

    if (collapse::anyv(obj_cnms, "Version")) {
        invld <- collapse::whichv(obj_cnms, "Version")
        abort(
            paste0(
                "Modifying 'Version' object is prohibited. Invalid input:\n",
                paste0(
                    sprintf(" #%s| Class 'Version'", lpad(invld, "0")),
                    collapse = "\n"
                )
            ),
            "set_version"
        )
    }

    obj_nms <- .subset2(idf_obj, "object_name")[obj_rows]
    obj_nms_lwr <- .subset2(idf_obj, "object_name_lower")[obj_rows]
    obj_cmts <- if (isTRUE(has_comment)) {
        comments
    } else if (isTRUE(clear_comment)) {
        rep(list(NULL), m)
    } else {
        .subset2(idf_obj, "comment")[obj_rows]
    }

    # Single indexed slice for all existing values of target objects
    exist_rows <- idf_value_rows(idf_env, object_ids, cache = idf_cache)
    exist_counts <- idf_value_counts(
        idf_env,
        object_ids,
        nomatch = 0L,
        cache = idf_cache
    )
    n_exist <- length(exist_rows)
    if (n_exist) {
        exist_obj_idx <- rep.int(seq_len(m), exist_counts)
        exist_fids <- .subset2(idf_val, "field_id")[exist_rows]
        exist_fidx <- .subset2(fld_dt, "field_index")[idd_field_id_rows(
            idd_cache,
            fld_dt,
            exist_fids
        )]
        if (m == 1L) {
            max_exist <- collapse::fmax(exist_fidx, na.rm = FALSE)
        } else {
            g_ex <- collapse::GRP(
                exist_obj_idx,
                sort = FALSE,
                return.groups = TRUE,
                return.order = FALSE
            )
            max_exist <- integer(m)
            max_exist[grp_group_values(g_ex)] <- collapse::fmax(
                exist_fidx,
                g = g_ex,
                use.g.names = FALSE,
                na.rm = FALSE
            )
        }
    } else {
        exist_obj_idx <- integer(0L)
        exist_fidx <- integer(0L)
        max_exist <- integer(m)
    }

    n_patch <- length(p_obj_idx)
    max_need <- max_exist
    if (n_patch) {
        if (m == 1L) {
            pm <- collapse::fmax(p_fidx, na.rm = FALSE)
            if (pm > max_need[[1L]]) max_need[[1L]] <- pm
        } else {
            g_p <- collapse::GRP(
                p_obj_idx,
                sort = FALSE,
                return.groups = TRUE,
                return.order = FALSE
            )
            pm_idx <- grp_group_values(g_p)
            pm_val <- collapse::fmax(
                p_fidx,
                g = g_p,
                use.g.names = FALSE,
                na.rm = FALSE
            )
            max_need[pm_idx] <- pmax(max_need[pm_idx], pm_val)
        }
    }

    exp_fld <- expand_idd_fields(
        idd_env,
        obj_cids,
        max_need,
        all = FALSE,
        cache = idd_cache
    )
    idd_cache <- get_idd_cache(idd_env)
    fld_dt <- idd_env$field
    acc_num <- exp_fld$acc_num
    slot_offset <- exp_fld$slot_offset
    slot_frows <- exp_fld$fld_rows
    total_n <- length(slot_frows)

    out_vid <- rep.int(NA_integer_, total_n)
    out_vchr <- rep.int(NA_character_, total_n)
    out_vnum <- rep.int(NA_real_, total_n)

    if (n_exist) {
        keep <- collapse::whichv(exist_fidx <= acc_num[exist_obj_idx], TRUE)
        if (length(keep)) {
            vk <- exist_rows[keep]
            e_pos <- slot_offset[exist_obj_idx[keep]] + exist_fidx[keep]
            out_vid[e_pos] <- .subset2(idf_val, "value_id")[vk]
            out_vchr[e_pos] <- .subset2(idf_val, "value_chr")[vk]
            out_vnum[e_pos] <- .subset2(idf_val, "value_num")[vk]
        }
    }
    na_vid <- collapse::whichNA(out_vid)
    if (length(na_vid)) {
        out_vid[na_vid] <- -seq_along(na_vid)
    }

    patch_pos <- integer(0L)
    if (n_patch) {
        patch_pos <- slot_offset[p_obj_idx] + p_fidx
        p_frows <- slot_frows[patch_pos]

        # Evaluate formula / function updaters against current slot values
        if (!is.null(updaters) && length(updaters$groups)) {
            te_all <- .subset2(fld_dt, "type_enum")
            fnm_all <- .subset2(fld_dt, "field_name")
            for (u_i in seq_along(updaters$groups)) {
                idx_in <- updaters$groups[[u_i]]
                n_u <- length(idx_in)
                pos_k <- patch_pos[idx_in]
                fr_k <- p_frows[idx_in]
                te_k <- te_all[fr_k]
                if (all(te_k <= IDDFIELD_TYPE$real)) {
                    old_val <- out_vnum[pos_k]
                } else if (all(te_k > IDDFIELD_TYPE$real)) {
                    old_val <- out_vchr[pos_k]
                } else {
                    old_val <- out_vchr[pos_k]
                }
                ctx_dt <- list(
                    object_id = object_ids[p_obj_idx[idx_in]],
                    field_name = fnm_all[fr_k]
                )
                res_u <- eval_idf_value_update(
                    updaters$funs[[u_i]],
                    old_val,
                    ctx_dt
                )
                res_u <- as_idf_value_update(res_u, n_u, ctx_dt)
                p_vchr[idx_in] <- res_u$value_chr
                p_vnum[idx_in] <- res_u$value_num
                if (!is.null(res_u$value_lgl) && any(!is.na(res_u$value_lgl))) {
                    if (is.null(p_vlgl)) {
                        p_vlgl <- rep.int(NA, n_patch)
                    }
                    p_vlgl[idx_in] <- res_u$value_lgl
                }
            }
        }

        if (isTRUE(default) && !isTRUE(default_all_blank)) {
            is_blank <- is.na(p_vchr)
            if (!is.null(p_vlgl)) {
                is_blank <- is_blank & is.na(p_vlgl)
            }
            w_def <- collapse::whichv(is_blank, TRUE)
            if (length(w_def)) {
                d_frows <- p_frows[w_def]
                if (!in_ip_mode()) {
                    p_vchr[w_def] <- .subset2(fld_dt, "default_chr")[d_frows]
                    p_vnum[w_def] <- .subset2(fld_dt, "default_num")[d_frows]
                } else {
                    d_dt <- data.table(
                        field_id = .subset2(fld_dt, "field_id")[d_frows],
                        default_chr = .subset2(fld_dt, "default_chr")[d_frows],
                        default_num = .subset2(fld_dt, "default_num")[d_frows],
                        units = .subset2(fld_dt, "units")[d_frows],
                        ip_units = .subset2(fld_dt, "ip_units")[d_frows],
                        type_enum = .subset2(fld_dt, "type_enum")[d_frows]
                    )
                    d_dt <- field_default_to_unit(idd_env, d_dt, "si", "ip")
                    p_vchr[w_def] <- d_dt$default_chr
                    p_vnum[w_def] <- d_dt$default_num
                }
            }
        }

        if (!is.null(p_vlgl)) {
            w_lgl <- collapse::whichNA(p_vlgl, invert = TRUE)
            if (length(w_lgl)) {
                l_frows <- p_frows[w_lgl]
                l_o <- p_obj_idx[w_lgl]
                l_dt <- data.table(
                    rleid = l_o,
                    class_id = obj_cids[l_o],
                    class_name = obj_cnms[l_o],
                    field_id = .subset2(fld_dt, "field_id")[l_frows],
                    field_name = .subset2(fld_dt, "field_name")[l_frows],
                    value_chr = p_vchr[w_lgl],
                    value_num = p_vnum[w_lgl],
                    value_lgl = p_vlgl[w_lgl]
                )
                l_dt <- standardize_idf_logical_choice(idd_env, l_dt)
                p_vchr[w_lgl] <- l_dt$value_chr
                p_vnum[w_lgl] <- l_dt$value_num
            }
        }

        out_vchr[patch_pos] <- p_vchr
        out_vnum[patch_pos] <- p_vnum
    }

    dt_object <- list(
        rleid = seq_len(m),
        class_id = obj_cids,
        class_name = obj_cnms,
        object_id = as.integer(object_ids),
        object_name = obj_nms,
        object_name_lower = obj_nms_lwr,
        comment = obj_cmts
    )
    setDT(dt_object)

    dt_value <- list(
        rleid = rep.int(seq_len(m), acc_num),
        class_id = rep.int(obj_cids, acc_num),
        class_name = rep.int(obj_cnms, acc_num),
        object_id = rep.int(as.integer(object_ids), acc_num),
        object_name = rep.int(obj_nms, acc_num),
        field_id = .subset2(fld_dt, "field_id")[slot_frows],
        field_index = exp_fld$field_index,
        field_name = .subset2(fld_dt, "field_name")[slot_frows],
        value_id = out_vid,
        value_chr = out_vchr,
        value_num = out_vnum
    )
    setDT(dt_value)

    filled_def <- integer(0L)
    if (isTRUE(default) && nrow(dt_value)) {
        if (isTRUE(default_all_blank)) {
            was_na <- is.na(.subset2(dt_value, "value_chr"))
            if (any(was_na)) {
                dt_value <- assign_idf_value_default(idd_env, idf_env, dt_value)
                filled_def <- collapse::whichv(
                    was_na & !is.na(.subset2(dt_value, "value_chr")),
                    TRUE
                )
            }
        } else if (is.integer(default_all_blank) && length(default_all_blank)) {
            sub_i <- which(
                (.subset2(dt_value, "rleid") %in% default_all_blank) &
                    is.na(.subset2(dt_value, "value_chr"))
            )
            if (length(sub_i)) {
                sub_dt <- assign_idf_value_default(
                    idd_env,
                    idf_env,
                    collapse::ss(dt_value, sub_i, check = FALSE)
                )
                filled_sub <- !is.na(.subset2(sub_dt, "value_chr"))
                if (any(filled_sub)) {
                    filled_def <- sub_i[filled_sub]
                    set(
                        dt_value,
                        filled_def,
                        c("value_chr", "value_num"),
                        list(
                            .subset2(sub_dt, "value_chr")[filled_sub],
                            .subset2(sub_dt, "value_num")[filled_sub]
                        )
                    )
                }
            }
        }
    }

    dirty_idx <- c(na_vid, patch_pos, filled_def)
    if (length(dirty_idx) > 1L) {
        dirty_idx <- sort.int(collapse::funique(dirty_idx))
    }
    setattr(dt_value, "dirty_idx", dirty_idx)

    set_idf_object(
        idd_env,
        idf_env,
        dt_object,
        dt_value,
        empty = empty,
        level = level
    )
}
# }}}
# resolve_patch_specs {{{
resolve_patch_specs <- function(
    idd_env,
    obj_cids,
    fields,
    field_indices = NULL,
    allow_vector = FALSE,
    allow_list = allow_vector,
    allow_comment = TRUE,
    strict_fallback = FALSE,
    obj_offset = 0L,
    patch_offset = 0L
) {
    m <- length(obj_cids)
    if (!is.list(fields) || is.object(fields)) {
        if (strict_fallback) {
            return(NULL)
        }
        abort(
            "Field specifications must be provided as named/unnamed field values or a single list."
        )
    }

    n_raw <- length(fields)
    if (!n_raw) {
        if (strict_fallback) {
            return(NULL)
        }
        return(list(
            p_obj_idx = integer(0L),
            p_fidx = integer(0L),
            p_vchr = character(0L),
            p_vnum = numeric(0L),
            p_vlgl = NULL,
            upd_groups = list(),
            upd_funs = list(),
            comments = NULL,
            has_comment = FALSE,
            n_val = 0L
        ))
    }

    fnms <- names(fields)
    has_names_in <- !is.null(fnms)
    has_comment <- FALSE
    comments <- NULL
    if (has_names_in) {
        non_emp <- nzchar(fnms)
        if (sum(non_emp) > 1L && collapse::any_duplicated(fnms[non_emp])) {
            if (strict_fallback) {
                return(NULL)
            }
            dup_nm <- fnms[non_emp][duplicated(fnms[non_emp])][[1L]]
            abort(
                paste0("Duplicated field name found: ", surround(dup_nm), "."),
                "dots_dup_name"
            )
        }
        w_cmt <- collapse::whichv(fnms, ".comment")
        if (length(w_cmt)) {
            if (!isTRUE(allow_comment)) {
                if (strict_fallback) {
                    return(NULL)
                }
                abort("'.comment' is not allowed here.")
            }
            cmt_val <- fields[[w_cmt]]
            if (is.null(cmt_val)) {
                comments <- rep(list(NULL), m)
            } else if (
                is.character(cmt_val) &&
                    !anyNA(cmt_val) &&
                    (!strict_fallback || length(cmt_val) > 0L)
            ) {
                comments <- rep(list(cmt_val), m)
            } else if (
                isTRUE(allow_list) &&
                    is.list(cmt_val) &&
                    !is.object(cmt_val) &&
                    length(cmt_val) == m
            ) {
                for (ci in seq_len(m)) {
                    cv <- cmt_val[[ci]]
                    if (!is.null(cv) && (!is.character(cv) || anyNA(cv))) {
                        abort(
                            "Each element of '.comment' list must be NULL or a character vector without NAs."
                        )
                    }
                }
                comments <- cmt_val
            } else {
                if (strict_fallback) {
                    return(NULL)
                }
                abort(
                    "'.comment' must be NULL, a character vector without NAs, or a list matching the number of objects."
                )
            }
            has_comment <- TRUE
            fields <- fields[-w_cmt]
            fnms <- fnms[-w_cmt]
            has_names_in <- length(fnms) > 0L && any(nzchar(fnms))
        }
    }

    n_val <- length(fields)
    if (!n_val) {
        if (!has_comment && strict_fallback) {
            return(NULL)
        }
        return(list(
            p_obj_idx = integer(0L),
            p_fidx = integer(0L),
            p_vchr = character(0L),
            p_vnum = numeric(0L),
            p_vlgl = NULL,
            upd_groups = list(),
            upd_funs = list(),
            comments = comments,
            has_comment = has_comment,
            n_val = 0L
        ))
    }

    idd_cache <- get_idd_cache(idd_env)
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field

    # Resolve field indices once per unique class in obj_cids
    u_cids <- collapse::funique(obj_cids)
    n_ucls <- length(u_cids)
    u_crows <- idd_class_id_rows(idd_cache, cls_dt, u_cids)
    u_num_flds <- .subset2(cls_dt, "num_fields")[u_crows]
    u_cnms <- .subset2(cls_dt, "class_name")[u_crows]
    u_num_ext <- .subset2(cls_dt, "num_extensible")[u_crows]

    refresh_idd_views <- function() {
        idd_cache <<- get_idd_cache(idd_env)
        fld_dt <<- idd_env$field
        cls_dt <<- idd_env$class
        u_crows <<- idd_class_id_rows(idd_cache, cls_dt, u_cids)
        u_num_flds <<- .subset2(cls_dt, "num_fields")[u_crows]
    }

    resolve_ext_fields <- function(cid, fspec) {
        if (strict_fallback) {
            fld_exp <- tryCatch(
                get_idd_field(idd_env, cid, fspec, underscore = TRUE),
                error = function(e) NULL
            )
            if (is.null(fld_exp)) {
                return(NULL)
            }
            refresh_idd_views()
            return(.subset2(fld_exp, "field_index"))
        }
        fld_exp <- get_idd_field(idd_env, cid, fspec, underscore = TRUE)
        refresh_idd_views()
        .subset2(fld_exp, "field_index")
    }

    # Matrix [n_ucls x n_val] of resolved field_index
    cls_fidx <- matrix(NA_integer_, nrow = n_ucls, ncol = n_val)

    if (
        !is.null(field_indices) &&
            n_ucls == 1L &&
            length(field_indices) == n_val &&
            all(
                !is.na(field_indices) &
                    field_indices >= 1L &
                    field_indices <= u_num_flds[[1L]]
            )
    ) {
        cls_fidx[1L, ] <- as.integer(field_indices)
    } else if (!has_names_in) {
        for (ci in seq_len(n_ucls)) {
            if (n_val > u_num_flds[[ci]]) {
                if (u_num_ext[[ci]] > 0L) {
                    if (
                        is.null(resolve_ext_fields(
                            u_cids[[ci]],
                            seq_len(n_val)
                        ))
                    ) {
                        return(NULL)
                    }
                } else {
                    if (strict_fallback) {
                        return(NULL)
                    }
                    bad_dt <- data.table(
                        rleid = ci,
                        class_name = u_cnms[[ci]],
                        min_fields = 0L,
                        num_fields = u_num_flds[[ci]],
                        field_index = seq.int(u_num_flds[[ci]] + 1L, n_val)
                    )
                    abort_bad_field("index", bad_dt)
                }
            }
            cls_fidx[ci, ] <- seq_len(n_val)
        }
    } else {
        is_named <- nzchar(fnms)
        has_pos <- !all(is_named)
        named_pos <- which(is_named)
        named_str <- fnms[named_pos]
        is_dot_idx <- stri_detect_regex(named_str, "^\\.\\.\\d+$")
        di <- named_pos[is_dot_idx]
        ni <- named_pos[!is_dot_idx]
        idx_vals <- if (length(di)) {
            suppressWarnings(as.integer(stri_sub(named_str[is_dot_idx], 3L)))
        } else {
            integer(0L)
        }
        nm_strs <- if (length(ni)) named_str[!is_dot_idx] else character(0L)
        pos_k <- if (has_pos) which(!is_named) else integer(0L)

        for (ci in seq_len(n_ucls)) {
            cid <- u_cids[[ci]]
            nf <- u_num_flds[[ci]]
            fi_row <- rep.int(NA_integer_, n_val)
            if (length(di)) {
                if (anyNA(idx_vals) || any(idx_vals < 1L | idx_vals > nf)) {
                    if (
                        !anyNA(idx_vals) &&
                            all(idx_vals >= 1L) &&
                            u_num_ext[[ci]] > 0L
                    ) {
                        if (is.null(resolve_ext_fields(cid, idx_vals))) {
                            return(NULL)
                        }
                        nf <- u_num_flds[[ci]]
                    } else {
                        if (strict_fallback) {
                            return(NULL)
                        }
                        bad_i <- idx_vals[
                            is.na(idx_vals) | idx_vals < 1L | idx_vals > nf
                        ]
                        bad_dt <- data.table(
                            rleid = ci,
                            class_name = u_cnms[[ci]],
                            min_fields = 0L,
                            num_fields = nf,
                            field_index = bad_i
                        )
                        abort_bad_field("index", bad_dt)
                    }
                }
                fi_row[di] <- idx_vals
            }
            if (length(ni)) {
                rows_n <- match_idd_field_rows(
                    idd_env,
                    rep.int(cid, length(ni)),
                    nm_strs,
                    underscore = TRUE,
                    cache = idd_cache
                )
                if (is.null(rows_n)) {
                    if (u_num_ext[[ci]] > 0L) {
                        ext_fi <- resolve_ext_fields(cid, nm_strs)
                        if (is.null(ext_fi)) {
                            return(NULL)
                        }
                        nf <- u_num_flds[[ci]]
                        fi_row[ni] <- ext_fi
                    } else {
                        if (strict_fallback) {
                            return(NULL)
                        }
                        bad_nms <- character(0L)
                        for (k_nm in nm_strs) {
                            if (
                                is.null(match_idd_field_rows(
                                    idd_env,
                                    cid,
                                    k_nm,
                                    underscore = TRUE,
                                    cache = idd_cache
                                ))
                            ) {
                                bad_nms <- c(bad_nms, k_nm)
                            }
                        }
                        bad_dt <- data.table(
                            rleid = ci,
                            class_name = u_cnms[[ci]],
                            field_name = bad_nms
                        )
                        abort_bad_field("name", bad_dt)
                    }
                } else {
                    fi_row[ni] <- .subset2(fld_dt, "field_index")[rows_n]
                }
            }
            if (has_pos) {
                used <- fi_row[!is.na(fi_row)]
                if (length(used) > 1L && collapse::any_duplicated(used)) {
                    if (strict_fallback) {
                        return(NULL)
                    }
                    abort(
                        "Duplicated field specifications found.",
                        "dots_dup_name"
                    )
                }
                need <- length(pos_k)
                cand <- seq_len(need + length(used))
                if (length(used)) {
                    cand <- cand[is.na(collapse::fmatch(cand, used))]
                }
                pos_fidx <- cand[seq_len(need)]
                if (max(pos_fidx) > nf) {
                    if (u_num_ext[[ci]] > 0L) {
                        if (is.null(resolve_ext_fields(cid, pos_fidx))) {
                            return(NULL)
                        }
                        nf <- u_num_flds[[ci]]
                    } else {
                        if (strict_fallback) {
                            return(NULL)
                        }
                        bad_dt <- data.table(
                            rleid = ci,
                            class_name = u_cnms[[ci]],
                            min_fields = 0L,
                            num_fields = nf,
                            field_index = pos_fidx[pos_fidx > nf]
                        )
                        abort_bad_field("index", bad_dt)
                    }
                }
                fi_row[pos_k] <- pos_fidx
            } else if (n_val > 1L && collapse::any_duplicated(fi_row)) {
                if (strict_fallback) {
                    return(NULL)
                }
                abort("Duplicated field specifications found.", "dots_dup_name")
            }
            cls_fidx[ci, ] <- fi_row
        }
    }

    # Build flat patch arrays of length (m * n_val), ordered by field j then object 1..m
    n_patch <- m * n_val
    p_obj_idx <- rep.int(seq.int(obj_offset + 1L, length.out = m), n_val)
    if (n_ucls == 1L) {
        p_fidx <- rep(cls_fidx[1L, ], each = m)
    } else {
        obj_cls_pos <- collapse::fmatch(obj_cids, u_cids)
        p_fidx <- as.integer(cls_fidx[obj_cls_pos, , drop = FALSE])
    }

    p_vchr <- rep.int(NA_character_, n_patch)
    p_vnum <- rep.int(NA_real_, n_patch)
    p_vlgl <- NULL
    upd_groups <- list()
    upd_funs <- list()

    for (j in seq_len(n_val)) {
        v <- fields[[j]]
        off <- (j - 1L) * m
        rng <- seq.int(off + 1L, off + m)
        fld_lbl <- if (has_names_in && nzchar(fnms[[j]])) {
            fnms[[j]]
        } else {
            paste0("#", j)
        }

        if (is.null(v)) {
            next
        } else if (is_idf_value_updater(v)) {
            upd_groups[[length(upd_groups) + 1L]] <- patch_offset + rng
            upd_funs[[length(upd_funs) + 1L]] <- v
        } else if (
            !is.object(v) &&
                (is.double(v) ||
                    is.integer(v) ||
                    is.character(v) ||
                    is.logical(v))
        ) {
            lv <- length(v)
            if (lv == 1L) {
                if (is.na(v)) {
                    if (strict_fallback) {
                        return(NULL)
                    }
                    abort(sprintf(
                        "Field '%s' value cannot be NA. Use NULL to clear a field.",
                        fld_lbl
                    ))
                }
            } else if (isTRUE(allow_vector) && lv == m) {
                if (anyNA(v)) {
                    if (strict_fallback) {
                        return(NULL)
                    }
                    abort(sprintf(
                        "Field '%s' vector cannot contain NA. Use a list with NULL elements to clear specific fields.",
                        fld_lbl
                    ))
                }
            } else {
                if (strict_fallback) {
                    return(NULL)
                }
                abort(sprintf(
                    "Field '%s' value must have length 1%s, not %i.",
                    fld_lbl,
                    if (isTRUE(allow_vector)) paste0(" or ", m) else "",
                    lv
                ))
            }
            if (is.double(v) || is.integer(v)) {
                p_vnum[rng] <- as.double(v)
                p_vchr[rng] <- as.character(v)
            } else if (is.character(v)) {
                ch <- stri_trim_both(v)
                if (lv == 1L) {
                    if (nzchar(ch)) p_vchr[rng] <- ch
                } else {
                    ch[!nzchar(ch)] <- NA_character_
                    p_vchr[rng] <- ch
                }
            } else {
                if (is.null(p_vlgl)) {
                    p_vlgl <- rep.int(NA, n_patch)
                }
                p_vlgl[rng] <- v
            }
        } else if (
            isTRUE(allow_list) && is.list(v) && !is.object(v) && length(v) == m
        ) {
            for (k in seq_len(m)) {
                vk <- v[[k]]
                pk <- off + k
                if (is.null(vk)) {
                    next
                } else if (is_idf_value_updater(vk)) {
                    upd_groups[[length(upd_groups) + 1L]] <- patch_offset + pk
                    upd_funs[[length(upd_funs) + 1L]] <- vk
                } else if (
                    is.double(vk) &&
                        !is.object(vk) &&
                        length(vk) == 1L &&
                        !is.na(vk)
                ) {
                    p_vnum[[pk]] <- vk
                    p_vchr[[pk]] <- as.character(vk)
                } else if (
                    is.integer(vk) &&
                        !is.object(vk) &&
                        length(vk) == 1L &&
                        !is.na(vk)
                ) {
                    p_vnum[[pk]] <- as.double(vk)
                    p_vchr[[pk]] <- as.character(vk)
                } else if (
                    is.character(vk) &&
                        !is.object(vk) &&
                        length(vk) == 1L &&
                        !is.na(vk)
                ) {
                    ch <- stri_trim_both(vk)
                    if (nzchar(ch)) p_vchr[[pk]] <- ch
                } else if (
                    is.logical(vk) &&
                        !is.object(vk) &&
                        length(vk) == 1L &&
                        !is.na(vk)
                ) {
                    if (is.null(p_vlgl)) {
                        p_vlgl <- rep.int(NA, n_patch)
                    }
                    p_vlgl[[pk]] <- vk
                } else {
                    if (strict_fallback) {
                        return(NULL)
                    }
                    abort(sprintf(
                        "Invalid element %i in list value for field '%s'.",
                        k,
                        fld_lbl
                    ))
                }
            }
        } else {
            if (strict_fallback) {
                return(NULL)
            }
            abort(sprintf("Invalid value for field '%s'.", fld_lbl))
        }
    }

    list(
        p_obj_idx = p_obj_idx,
        p_fidx = p_fidx,
        p_vchr = p_vchr,
        p_vnum = p_vnum,
        p_vlgl = p_vlgl,
        upd_groups = upd_groups,
        upd_funs = upd_funs,
        comments = comments,
        has_comment = has_comment,
        n_val = n_val
    )
}
# }}}
# patch_idf_objects {{{
patch_idf_objects <- function(
    idd_env,
    idf_env,
    object_ids,
    fields,
    .default = TRUE,
    .empty = FALSE,
    field_indices = NULL,
    allow_vector = FALSE,
    allow_list = allow_vector,
    allow_comment = TRUE,
    clear_comment = FALSE,
    default_empty_objects = FALSE,
    strict_fallback = FALSE,
    level = eplusr_option("validate_level")
) {
    m <- length(object_ids)
    if (!m) {
        return(list(
            object = idf_env$object,
            value = idf_env$value,
            reference = idf_env$reference,
            modified = integer(0L)
        ))
    }

    if (!is.list(fields) || is.object(fields)) {
        if (strict_fallback) {
            return(NULL)
        }
        abort(
            "Field specifications must be provided as named/unnamed field values or a single list."
        )
    }

    idf_cache <- get_idf_cache(idf_env)
    idd_cache <- get_idd_cache(idd_env)
    if (!idd_cache$class_id_seq || !idd_cache$can_index_field) {
        if (strict_fallback) return(NULL)
    }

    obj_rows <- idf_object_rows(idf_env, object_ids, cache = idf_cache)
    if (anyNA(obj_rows)) {
        if (strict_fallback) {
            return(NULL)
        }
        abort_bad_key("object ID", object_ids[is.na(obj_rows)])
    }
    if (m > 1L && collapse::any_duplicated(object_ids)) {
        if (strict_fallback) {
            return(NULL)
        }
        dup_ids <- object_ids[duplicated(object_ids)]
        dup_obj <- get_idf_object(idd_env, idf_env, object = dup_ids)
        abort(
            paste0(
                "Cannot modify same object multiple times. Invalid input:\n",
                get_object_info(dup_obj, collapse = "\n")
            ),
            "set_same"
        )
    }

    idf_obj <- idf_env$object
    cls_dt <- idd_env$class
    obj_cids <- .subset2(idf_obj, "class_id")[obj_rows]
    obj_crows <- idd_class_id_rows(idd_cache, cls_dt, obj_cids)
    obj_cnms <- .subset2(cls_dt, "class_name")[obj_crows]

    if (collapse::anyv(obj_cnms, "Version")) {
        invld <- collapse::whichv(obj_cnms, "Version")
        abort(
            paste0(
                "Modifying 'Version' object is prohibited. Invalid input:\n",
                paste0(
                    sprintf(" #%s| Class 'Version'", lpad(invld, "0")),
                    collapse = "\n"
                )
            ),
            "set_version"
        )
    }

    spec <- resolve_patch_specs(
        idd_env,
        obj_cids,
        fields,
        field_indices = field_indices,
        allow_vector = allow_vector,
        allow_list = allow_list,
        allow_comment = allow_comment,
        strict_fallback = strict_fallback
    )
    if (is.null(spec)) {
        return(NULL)
    }

    if (!spec$n_val && !spec$has_comment && !isTRUE(default_empty_objects)) {
        return(list(
            object = idf_env$object,
            value = idf_env$value,
            reference = idf_env$reference,
            modified = integer(0L)
        ))
    }

    updaters_arg <- if (length(spec$upd_groups)) {
        list(groups = spec$upd_groups, funs = spec$upd_funs)
    } else {
        NULL
    }

    patch_idf_fields_core(
        idd_env,
        idf_env,
        object_ids,
        p_obj_idx = spec$p_obj_idx,
        p_fidx = spec$p_fidx,
        p_vchr = spec$p_vchr,
        p_vnum = spec$p_vnum,
        p_vlgl = spec$p_vlgl,
        updaters = updaters_arg,
        comments = spec$comments,
        has_comment = spec$has_comment,
        clear_comment = clear_comment,
        default = .default,
        empty = .empty,
        level = level,
        default_all_blank = isTRUE(default_empty_objects) && !spec$n_val
    )
}
# }}}
# patch_idf_update_df {{{
patch_idf_update_df <- function(
    idd_env,
    idf_env,
    df_list,
    .default = TRUE,
    .empty = FALSE,
    level = eplusr_option("validate_level")
) {
    idd_cache <- get_idd_cache(idd_env)
    idf_cache <- get_idf_cache(idf_env)
    if (!idd_cache$class_id_seq || !idd_cache$can_index_field) {
        return(NULL)
    }

    n_df <- length(df_list)
    nm_col <- c("id", "class", "index", "value")

    parsed_parts <- vector("list", n_df)
    for (i in seq_len(n_df)) {
        d <- .subset2(df_list, i)
        assert_names(
            names(d),
            must.include = nm_col,
            .var.name = paste0("DataFrame Input #", i)
        )

        c_col <- .subset2(d, "class")
        idx_col <- .subset2(d, "index")
        id_col <- .subset2(d, "id")
        v_col <- .subset2(d, "value")

        qassert(c_col, "S", paste0("class column in DataFrame Input #", i))
        qassert(idx_col, "I", paste0("index column in DataFrame Input #", i))
        qassert(id_col, "I", paste0("id column in DataFrame Input #", i))

        id_int <- as.integer(id_col)
        idx_int <- as.integer(idx_col)

        if (
            length(id_int) > 1L &&
                collapse::any_duplicated(list(id_int, c_col, idx_int))
        ) {
            abort(
                paste0(
                    "Assertion on 'DataFrame Input #",
                    i,
                    "' failed: ",
                    "Must no duplicates among value combinations of column 'id', 'class' and 'index'"
                ),
                "dots_format"
            )
        }

        if (is.character(v_col)) {
            v_type <- 1L
            v_chr <- stri_trim_both(v_col)
            emp <- collapse::whichv(stri_isempty(v_chr), TRUE)
            if (length(emp)) {
                v_chr[emp] <- NA_character_
            }
            v_num <- suppressWarnings(as.double(v_chr))
            v_lgl <- NULL
        } else {
            v_type <- 2L
            if (!is.list(v_col)) {
                v_col <- as.list(v_col)
            }
            isnull <- vlapply(v_col, is.null)
            qassertr(
                v_col[!isnull],
                "V1",
                paste0("value column in DataFrame Input #", i)
            )
            if (any(isnull)) {
                v_col[isnull] <- NA_character_
            }
            v_chr <- stri_trim_both(unlist(v_col, FALSE, FALSE))
            emp <- collapse::whichv(stri_isempty(v_chr), TRUE)
            if (length(emp)) {
                v_chr[emp] <- NA_character_
            }
            isnum <- vlapply(v_col, is.numeric)
            v_num <- rep.int(NA_real_, length(v_col))
            if (any(isnum)) {
                v_num[isnum] <- unlist(v_col[isnum], FALSE, FALSE)
            }
            islgl <- vlapply(v_col, is.logical)
            v_lgl <- if (any(islgl)) {
                vl <- rep.int(NA, length(v_col))
                vl[islgl] <- unlist(v_col[islgl], FALSE, FALSE)
                vl
            } else {
                NULL
            }
        }

        parsed_parts[[i]] <- list(
            rleid = rep.int(i, length(id_int)),
            object_id = id_int,
            class_name = c_col,
            field_index = idx_int,
            value_type = rep.int(v_type, length(id_int)),
            value_chr = v_chr,
            value_num = v_num,
            value_lgl = v_lgl
        )
    }

    if (n_df == 1L) {
        p <- parsed_parts[[1L]]
        in_rleid <- p$rleid
        in_oid <- p$object_id
        in_cnm <- p$class_name
        in_fidx <- p$field_index
        in_vtype <- p$value_type
        in_vchr <- p$value_chr
        in_vnum <- p$value_num
        in_vlgl <- p$value_lgl
    } else {
        in_rleid <- unlist(
            lapply(parsed_parts, `[[`, "rleid"),
            use.names = FALSE
        )
        in_oid <- unlist(
            lapply(parsed_parts, `[[`, "object_id"),
            use.names = FALSE
        )
        in_cnm <- unlist(
            lapply(parsed_parts, `[[`, "class_name"),
            use.names = FALSE
        )
        in_fidx <- unlist(
            lapply(parsed_parts, `[[`, "field_index"),
            use.names = FALSE
        )
        in_vtype <- unlist(
            lapply(parsed_parts, `[[`, "value_type"),
            use.names = FALSE
        )
        in_vchr <- unlist(
            lapply(parsed_parts, `[[`, "value_chr"),
            use.names = FALSE
        )
        in_vnum <- unlist(
            lapply(parsed_parts, `[[`, "value_num"),
            use.names = FALSE
        )
        has_any_lgl <- any(vlapply(parsed_parts, function(x) {
            !is.null(x$value_lgl)
        }))
        in_vlgl <- if (has_any_lgl) {
            unlist(
                lapply(parsed_parts, function(x) {
                    if (is.null(x$value_lgl)) {
                        rep.int(NA, length(x$object_id))
                    } else {
                        x$value_lgl
                    }
                }),
                use.names = FALSE
            )
        } else {
            NULL
        }
    }

    if (!length(in_oid)) {
        return(NULL)
    }

    # Group by (rleid, object_id) preserving first-appearance order (exact parity with expand_idf_dots_literal)
    g_obj <- collapse::GRP(
        list(in_rleid, in_oid),
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    starts <- g_obj$group.starts
    m <- g_obj$N.groups
    u_rleid <- in_rleid[starts]
    u_oid <- in_oid[starts]
    u_cnm <- in_cnm[starts]

    # Check if any object appears across multiple classes within same group -> fallback
    if (length(in_oid) > m) {
        if (!all(in_cnm == u_cnm[g_obj$group.id])) return(NULL)
    }

    # Verify all class names against IDD (fast exact match, then case/underscore fallback)
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field
    u_cid <- collapse::fmatch(u_cnm, .subset2(cls_dt, "class_name"))
    if (anyNA(u_cid)) {
        normalize_idd_class_name_us(idd_env)
        u_cid <- chmatch(lower_name(u_cnm), .subset2(cls_dt, "class_name_us"))
    }
    if (anyNA(u_cid)) {
        bad <- collapse::whichNA(u_cid)[[1L]]
        abort(
            paste0(
                "Assertion on 'class column in DataFrame Input #",
                u_rleid[[bad]],
                "' failed: ",
                "Must contain valid class names, but invalid one found {'",
                u_cnm[[bad]],
                "'}."
            ),
            "dots_format"
        )
    }

    # Verify all object IDs exist and match their declared class
    obj_rows <- idf_object_rows(idf_env, u_oid, cache = idf_cache)
    if (anyNA(obj_rows)) {
        bad <- collapse::whichNA(obj_rows)[[1L]]
        abort(
            paste0(
                "Assertion on 'id column in DataFrame Input #",
                u_rleid[[bad]],
                "' failed: ",
                "Must contain valid object IDs, but invalid one found {'",
                u_oid[[bad]],
                "' (Class: '",
                u_cnm[[bad]],
                "')}."
            ),
            "dots_format"
        )
    }
    actual_cid <- .subset2(idf_env$object, "class_id")[obj_rows]
    if (!identical(actual_cid, u_cid)) {
        bad <- collapse::whichv(actual_cid != u_cid, TRUE)[[1L]]
        abort(
            paste0(
                "Assertion on 'id column in DataFrame Input #",
                u_rleid[[bad]],
                "' failed: ",
                "Must contain valid object IDs, but invalid one found {'",
                u_oid[[bad]],
                "' (Class: '",
                u_cnm[[bad]],
                "')}."
            ),
            "dots_format"
        )
    }

    # Verify field indices are >= 1 and within IDD num_fields (or extensible)
    if (collapse::fmin(in_fidx, na.rm = FALSE) < 1L) {
        bad_r <- collapse::whichv(in_fidx < 1L, TRUE)[[1L]]
        gi <- g_obj$group.id[[bad_r]]
        nf <- .subset2(cls_dt, "num_fields")[[u_cid[[gi]]]]
        bad_dt <- data.table(
            rleid = 1L,
            class_name = u_cnm[[gi]],
            min_fields = 0L,
            num_fields = nf,
            field_index = in_fidx[[bad_r]]
        )
        abort(
            paste0(
                "Assertion on 'index column in DataFrame Input #",
                u_rleid[[gi]],
                "' failed: ",
                "Must contain valid field indices, but invalid one found {'",
                in_fidx[[bad_r]],
                "' (Class: '",
                u_cnm[[gi]],
                "')}. ",
                stri_replace_first_regex(
                    errormsg_field_index(bad_dt),
                    ".*\\. ",
                    ""
                )
            ),
            "dots_format"
        )
    }

    max_fi <- collapse::fmax(
        in_fidx,
        g = g_obj,
        use.g.names = FALSE,
        na.rm = FALSE
    )
    u_nf <- .subset2(cls_dt, "num_fields")[u_cid]
    u_ext <- .subset2(cls_dt, "num_extensible")[u_cid]
    over <- collapse::whichv(max_fi > u_nf, TRUE)
    if (length(over)) {
        non_ext <- over[collapse::whichv(u_ext[over] == 0L, TRUE)]
        if (length(non_ext)) {
            bi <- non_ext[[1L]]
            bad_dt <- data.table(
                rleid = 1L,
                class_name = u_cnm[[bi]],
                min_fields = 0L,
                num_fields = u_nf[[bi]],
                field_index = max_fi[[bi]]
            )
            abort(
                paste0(
                    "Assertion on 'index column in DataFrame Input #",
                    u_rleid[[bi]],
                    "' failed: ",
                    "Must contain valid field indices, but invalid one found {'",
                    max_fi[[bi]],
                    "' (Class: '",
                    u_cnm[[bi]],
                    "')}. ",
                    stri_replace_first_regex(
                        errormsg_field_index(bad_dt),
                        ".*\\. ",
                        ""
                    )
                ),
                "dots_format"
            )
        }
        # Expand IDD extensible fields if needed
        expand_idd_fields(
            idd_env,
            u_cid[over],
            max_fi[over],
            all = FALSE,
            cache = idd_cache
        )
        idd_cache <- get_idd_cache(idd_env)
        fld_dt <- idd_env$field
    }

    # For character value columns (value_type == 1L), clear coerced value_num on non-numeric fields
    w_chr_type <- collapse::whichv(in_vtype, 1L)
    if (length(w_chr_type)) {
        in_cid_row <- u_cid[g_obj$group.id[w_chr_type]]
        frows_chr <- idd_field_rows(idd_cache, in_cid_row, in_fidx[w_chr_type])
        te_chr <- .subset2(fld_dt, "type_enum")[frows_chr]
        non_num <- collapse::whichv(te_chr > IDDFIELD_TYPE$real, TRUE)
        if (length(non_num)) in_vnum[w_chr_type[non_num]] <- NA_real_
    }

    res <- patch_idf_fields_core(
        idd_env,
        idf_env,
        u_oid,
        p_obj_idx = g_obj$group.id,
        p_fidx = in_fidx,
        p_vchr = in_vchr,
        p_vnum = in_vnum,
        p_vlgl = in_vlgl,
        default = .default,
        empty = .empty,
        level = level,
        default_all_blank = TRUE
    )
    list(res = res, object_id = u_oid)
}
# }}}
# idf_set_fast {{{
idf_set_fast <- function(
    idd_env,
    idf_env,
    dots_expr,
    .default = TRUE,
    .empty = FALSE,
    .env = parent.frame(),
    level = eplusr_option("validate_level")
) {
    n_dots <- length(dots_expr)
    if (!n_dots) {
        return(NULL)
    }

    idd_cache <- get_idd_cache(idd_env)
    idf_cache <- get_idf_cache(idf_env)
    if (!idd_cache$class_id_seq || !idd_cache$can_index_field) {
        return(NULL)
    }

    dot_nms <- names(dots_expr)
    has_dot_nms <- !is.null(dot_nms)
    idf_obj <- idf_env$object
    idf_cids <- .subset2(idf_obj, "class_id")
    idf_oids <- .subset2(idf_obj, "object_id")

    # Resolve target object IDs and RHS expressions for every entry up front
    # Supports any combination of Class := list(...) broadcasts and named objects (name / ..id)
    oids_l <- vector("list", n_dots)
    cids_l <- vector("list", n_dots)
    rhs_exprs <- vector("list", n_dots)
    allow_vec <- logical(n_dots)
    cls_us_ready <- FALSE

    for (k in seq_len(n_dots)) {
        ex <- dots_expr[[k]]
        nm <- if (has_dot_nms) dot_nms[[k]] else ""
        is_named <- nzchar(nm)
        is_assign <- is.call(ex) && identical(ex[[1L]], as.name(":="))

        if (!is_named) {
            if (!is_assign || length(ex) != 3L) {
                return(NULL)
            }
            lhs <- ex[[2L]]
            if (is.symbol(lhs)) {
                lhs_str <- as.character(lhs)
            } else if (is.character(lhs) && length(lhs) == 1L && !is.na(lhs)) {
                lhs_str <- lhs
            } else {
                return(NULL)
            }
            if (stri_detect_regex(lhs_str, "^\\.\\.\\d+$")) {
                return(NULL)
            }
            if (!cls_us_ready) {
                normalize_idd_class_name_us(idd_env)
                cls_us_ready <- TRUE
            }
            cid <- chmatch(
                lower_name(lhs_str),
                .subset2(idd_env$class, "class_name_us")
            )
            if (is.na(cid)) {
                return(NULL)
            }
            hit <- collapse::whichv(idf_cids, cid)
            if (!length(hit)) {
                return(NULL)
            }

            oids_l[[k]] <- idf_oids[hit]
            cids_l[[k]] <- rep.int(cid, length(hit))
            rhs_exprs[[k]] <- ex[[3L]]
            allow_vec[[k]] <- TRUE
        } else {
            if (is_assign) {
                return(NULL)
            }
            if (stri_detect_regex(nm, "^\\.\\.\\d+$")) {
                id <- suppressWarnings(as.integer(stri_sub(nm, 3L)))
                r <- if (is.na(id)) {
                    NA_integer_
                } else {
                    idf_object_rows(idf_env, id, cache = idf_cache)
                }
                if (is.na(r)) {
                    return(NULL)
                }
                oids_l[[k]] <- id
                cids_l[[k]] <- idf_cids[[r]]
            } else {
                r <- idf_object_name_rows(
                    idf_env,
                    stri_trans_tolower(nm),
                    cache = idf_cache
                )
                if (is.na(r)) {
                    return(NULL)
                }
                oids_l[[k]] <- idf_oids[[r]]
                cids_l[[k]] <- idf_cids[[r]]
            }
            rhs_exprs[[k]] <- ex
            allow_vec[[k]] <- FALSE
        }
    }

    all_oids <- if (n_dots == 1L) {
        oids_l[[1L]]
    } else {
        unlist(oids_l, use.names = FALSE)
    }
    total_m <- length(all_oids)
    if (total_m > 1L && collapse::any_duplicated(all_oids)) {
        return(NULL)
    }

    # Single-entry fast path: delegate directly to patch_idf_objects()
    if (n_dots == 1L) {
        rhs_expr <- rhs_exprs[[1L]]
        if (is.call(rhs_expr) && identical(rhs_expr[[1L]], as.name("."))) {
            rhs_expr[[1L]] <- as.name("list")
        }
        rhs_val <- eval(rhs_expr, envir = .env)
        res <- patch_idf_objects(
            idd_env,
            idf_env,
            all_oids,
            rhs_val,
            .default = .default,
            .empty = .empty,
            allow_vector = allow_vec[[1L]],
            allow_list = FALSE,
            allow_comment = TRUE,
            clear_comment = TRUE,
            default_empty_objects = TRUE,
            strict_fallback = TRUE,
            level = level
        )
        if (is.null(res)) {
            return(NULL)
        }
        return(list(res = res, object_id = all_oids))
    }

    # Multi-entry path: resolve each spec through resolve_patch_specs() and run one batch patch
    obj_cmts <- rep(list(NULL), total_m)
    p_obj_idx_l <- vector("list", n_dots)
    p_fidx_l <- vector("list", n_dots)
    p_vchr_l <- vector("list", n_dots)
    p_vnum_l <- vector("list", n_dots)
    p_vlgl_l <- vector("list", n_dots)
    has_any_lgl <- FALSE
    upd_groups <- list()
    upd_funs <- list()
    emp_obj_l <- list()
    obj_off <- 0L
    patch_off <- 0L

    for (k in seq_len(n_dots)) {
        ex_k <- rhs_exprs[[k]]
        if (is.call(ex_k) && identical(ex_k[[1L]], as.name("."))) {
            ex_k[[1L]] <- as.name("list")
        }
        flds <- eval(ex_k, envir = .env)
        m_k <- length(oids_l[[k]])

        spec <- resolve_patch_specs(
            idd_env,
            cids_l[[k]],
            flds,
            allow_vector = allow_vec[[k]],
            allow_list = FALSE,
            allow_comment = TRUE,
            strict_fallback = TRUE,
            obj_offset = obj_off,
            patch_offset = patch_off
        )
        if (is.null(spec)) {
            return(NULL)
        }

        if (spec$has_comment) {
            obj_cmts[seq.int(obj_off + 1L, length.out = m_k)] <- spec$comments
        }
        if (spec$n_val > 0L) {
            n_pk <- length(spec$p_obj_idx)
            p_obj_idx_l[[k]] <- spec$p_obj_idx
            p_fidx_l[[k]] <- spec$p_fidx
            p_vchr_l[[k]] <- spec$p_vchr
            p_vnum_l[[k]] <- spec$p_vnum
            if (!is.null(spec$p_vlgl)) {
                p_vlgl_l[[k]] <- spec$p_vlgl
                has_any_lgl <- TRUE
            } else {
                p_vlgl_l[[k]] <- rep.int(NA, n_pk)
            }
            if (length(spec$upd_groups)) {
                upd_groups <- c(upd_groups, spec$upd_groups)
                upd_funs <- c(upd_funs, spec$upd_funs)
            }
            patch_off <- patch_off + n_pk
        } else if (isTRUE(.default)) {
            emp_obj_l[[length(emp_obj_l) + 1L]] <- seq.int(
                obj_off + 1L,
                length.out = m_k
            )
        }
        obj_off <- obj_off + m_k
    }

    res <- patch_idf_fields_core(
        idd_env,
        idf_env,
        all_oids,
        p_obj_idx = if (patch_off) {
            unlist(p_obj_idx_l, use.names = FALSE)
        } else {
            integer(0L)
        },
        p_fidx = if (patch_off) {
            unlist(p_fidx_l, use.names = FALSE)
        } else {
            integer(0L)
        },
        p_vchr = if (patch_off) {
            unlist(p_vchr_l, use.names = FALSE)
        } else {
            character(0L)
        },
        p_vnum = if (patch_off) {
            unlist(p_vnum_l, use.names = FALSE)
        } else {
            numeric(0L)
        },
        p_vlgl = if (patch_off && has_any_lgl) {
            unlist(p_vlgl_l, use.names = FALSE)
        } else {
            NULL
        },
        updaters = if (length(upd_groups)) {
            list(groups = upd_groups, funs = upd_funs)
        } else {
            NULL
        },
        comments = obj_cmts,
        has_comment = TRUE,
        clear_comment = TRUE,
        default = .default,
        empty = .empty,
        level = level,
        default_all_blank = if (length(emp_obj_l)) {
            unlist(emp_obj_l, use.names = FALSE)
        } else {
            FALSE
        }
    )
    list(res = res, object_id = all_oids)
}
# }}}
# drop_idf_fields {{{
numbered_field_prefix <- function(field_name) {
    prefix <- stri_match_first_regex(field_name, "^(.*?)[[:space:]]+\\d+$")[,
        2L
    ]
    prefix[stri_isempty(prefix)] <- NA_character_
    prefix
}

drop_idf_fields <- function(
    idd_env,
    idf_env,
    dt_object,
    dt_field,
    empty = FALSE,
    level = eplusr_option("validate_level")
) {
    if (!nrow(dt_field)) {
        abort("No fields to drop are specified.", "drop_no_field")
    }

    dt_field <- unique(dt_field, by = c("object_id", "field_id"))

    if (!has_names(dt_field, "extensible_group")) {
        add_field_property(idd_env, dt_field, "extensible_group")
    }
    if (!has_names(dt_field, "num_extensible")) {
        add_class_property(idd_env, dt_field, "num_extensible")
    }

    set(dt_field, NULL, "fixed_prefix", NA_character_)
    dt_field[
        J(0L),
        on = "extensible_group",
        fixed_prefix := numbered_field_prefix(field_name)
    ]

    if (nrow(invld <- dt_field[extensible_group == 0L & is.na(fixed_prefix)])) {
        abort(
            paste0(
                "Only extensible fields or numbered repeated fields can be dropped. Invalid input:\n",
                paste0(
                    " #",
                    rpad(invld$rleid),
                    "| Object ID ",
                    invld$object_id,
                    ", Field ",
                    surround(invld$field_name),
                    collapse = "\n"
                )
            ),
            "drop_non_extensible"
        )
    }

    invld <- dt_field[
        extensible_group > 0L,
        .N,
        by = c("rleid", "object_id", "extensible_group", "num_extensible")
    ][
        N != num_extensible
    ]
    if (nrow(invld)) {
        invld <- dt_field[
            invld,
            on = c("rleid", "object_id", "extensible_group", "num_extensible")
        ]
        abort(
            paste0(
                "Fields in an extensible group must be dropped together. Invalid input:\n",
                paste0(
                    " #",
                    rpad(invld$rleid),
                    "| Object ID ",
                    invld$object_id,
                    ", Field ",
                    surround(invld$field_name),
                    collapse = "\n"
                )
            ),
            "drop_incomplete_extensible"
        )
    }

    val <- get_idf_value(idd_env, idf_env, object = dt_object$object_id)
    add_field_property(idd_env, val, "extensible_group")
    set(val, NULL, "fixed_prefix", numbered_field_prefix(val$field_name))
    set(val, NULL, "field_drop", FALSE)
    val[
        dt_field,
        on = c("object_id", "field_id"),
        `:=`(field_drop = TRUE, fixed_prefix = i.fixed_prefix)
    ]
    setorderv(val, c("rleid", "field_index"))

    v_chr <- .subset2(val, "value_chr")
    v_num <- .subset2(val, "value_num")
    v_ext <- .subset2(val, "extensible_group")
    v_drop <- .subset2(val, "field_drop")
    v_pref <- .subset2(val, "fixed_prefix")
    dirty_mask <- logical(nrow(val))

    g_oid <- collapse::GRP(
        .subset2(val, "object_id"),
        sort = FALSE,
        return.groups = FALSE,
        return.order = FALSE
    )
    grp_rows <- if (g_oid$N.groups == 1L) {
        list(seq_len(nrow(val)))
    } else {
        collapse::gsplit(seq_len(nrow(val)), g_oid)
    }

    for (rows_o in grp_rows) {
        ext_rel <- collapse::whichv(v_ext[rows_o] > 0L, TRUE)
        if (length(ext_rel)) {
            ext <- rows_o[ext_rel]
            if (any(v_drop[ext])) {
                keep <- ext[!v_drop[ext]]
                keep_chr <- v_chr[keep]
                keep_num <- v_num[keep]

                v_chr[ext] <- NA_character_
                v_num[ext] <- NA_real_
                if (length(keep)) {
                    dest <- ext[seq_along(keep)]
                    v_chr[dest] <- keep_chr
                    v_num[dest] <- keep_num
                }
                dirty_mask[ext] <- TRUE
            }
        }

        drop_non_ext <- rows_o[collapse::whichv(
            v_drop[rows_o] & v_ext[rows_o] == 0L,
            TRUE
        )]
        if (length(drop_non_ext)) {
            prefixes <- collapse::funique(v_pref[drop_non_ext])
            pref_o <- v_pref[rows_o]
            for (prefix in prefixes) {
                grp_rel <- collapse::whichv(pref_o, prefix)
                grp <- rows_o[grp_rel]
                keep <- grp[!v_drop[grp]]
                keep_chr <- v_chr[keep]
                keep_num <- v_num[keep]

                v_chr[grp] <- NA_character_
                v_num[grp] <- NA_real_
                if (length(keep)) {
                    dest <- grp[seq_along(keep)]
                    v_chr[dest] <- keep_chr
                    v_num[dest] <- keep_num
                }
                dirty_mask[grp] <- TRUE
            }
        }
    }

    set(val, NULL, c("value_chr", "value_num"), list(v_chr, v_num))
    set(val, NULL, c("field_drop", "extensible_group", "fixed_prefix"), NULL)
    setattr(val, "dirty_idx", collapse::whichv(dirty_mask, TRUE))

    set_idf_object(
        idd_env,
        idf_env,
        dt_object,
        val,
        empty = empty,
        level = level,
        replace = FALSE
    )
}
# }}}
# del_idf_object {{{
#' Delete existing objects
#'
#' @inherit add_idf_object
#' @param ref_by If `TRUE`, objects whose fields refer to input objects
#'        will also be deleted. Default: `FALSE`.
#' @param ref_to If `TRUE`, objects whose fields are referred by input
#'        objects will also be deleted. Default: `FALSE`.
#' @param recursive If `TRUE`, relation searching is performed
#'        recursively, in case that objects whose fields refer to target
#'        object are also referred by another object, and also objects
#'        whose fields are referred by target object are also referred
#'        by another object. Default: `FALSE`.
#' @param force If `TRUE`, objects are deleted even if they are
#'        referred by other objects.
#'
#' @keywords internal
#' @export
del_idf_object <- function(
    idd_env,
    idf_env,
    dt_object,
    ref_to = FALSE,
    ref_by = FALSE,
    recursive = FALSE,
    force = FALSE,
    level = eplusr_option("validate_level")
) {
    chk <- level_checks(level)

    # stop if try to delete version
    if (any(invld <- dt_object$class_name == "Version")) {
        abort(
            paste0(
                "Deleting 'Version' object is prohibited.\n",
                paste0(
                    dt_object[
                        invld,
                        sprintf(
                            " #%s| Object ID [%i] --> Class 'Version'",
                            lpad(rleid, "0"),
                            object_id
                        )
                    ],
                    collapse = "\n"
                )
            ),
            "del_version"
        )
    }
    if (!force) {
        # stop attempting to delete required objects
        if (
            chk$required_object &&
                any(
                    invld <- dt_object$class_id %in%
                        idd_env$class[required_object == TRUE, class_id]
                )
        ) {
            abort(
                paste0(
                    "Deleting a required object is prohibited. Invalid input:\n",
                    get_object_info(
                        dt_object[invld],
                        numbered = TRUE,
                        collapse = "\n"
                    )
                ),
                "del_required"
            )
        }
        # stop if trying to delete unique object
        if (
            chk$unique_object &&
                nrow(
                    invld <- dt_object[
                        J(get_idd_class_unique(idd_env)$class_id),
                        on = "class_id",
                        nomatch = 0L
                    ]
                )
        ) {
            abort(
                paste0(
                    "Existing unique object cannot be deleted. Invalid input:\n",
                    get_object_info(invld, numbered = TRUE, collapse = "\n")
                ),
                "del_unique"
            )
        }
    }
    # stop if modifying same object multiple times
    if (anyDuplicated(dt_object$object_id)) {
        abort(
            paste0(
                "Cannot delete same object multiple times. Invalid input:\n",
                get_object_info(
                    dt_object[duplicated(object_id)],
                    collapse = "\n"
                )
            ),
            "del_same"
        )
    }

    # get objects to be deleted
    id_del <- dt_object$object_id

    # always check if target objects are referred by others
    dir <- if (ref_to) "all" else "ref_by"

    depth <- if (recursive) NULL else 0L
    rel <- get_idfobj_relation(
        idd_env,
        idf_env,
        id_del,
        direction = dir,
        depth = depth,
        name = in_verbose(),
        class_ref = "both"
    )

    if (in_verbose()) {
        msg <- paste0(
            "Deleting object(s) [ID: ",
            paste(id_del, sep = ", ", collapse = ", "),
            "]"
        )
    }

    id_ref_by <- c()

    # ref by {{{
    # exclude invalid reference
    if (nrow(rel$ref_by)) {
        rel$ref_by <- rel$ref_by[!J(NA_integer_), on = "object_id"]

        # stop if objects are referred {{{
        # should be able to delete targets objects in at least one condition:
        # 1. current validate level does not includ reference checking
        # 2. want to delete both targets and referees
        # 3. `force` is TRUE
        if (chk$reference && !ref_by && !force && nrow(rel$ref_by)) {
            rel$ref_by <- rel$ref_by[!J(id_del), on = "object_id"]

            if (!in_verbose()) {
                rel$ref_by <- add_idf_relation_format_cols(
                    idd_env,
                    idf_env,
                    rel$ref_by
                )
            }

            if (nrow(rel$ref_by)) {
                abort(
                    paste0(
                        "Cannot delete object(s) that are referred by others:\n",
                        "\n",
                        paste0(
                            "  ",
                            unlist(
                                format_idf_relation(rel$ref_by, "ref_by")$fmt,
                                use.names = FALSE
                            ),
                            collapse = "\n"
                        )
                    ),
                    "del_referenced"
                )
            }
        }
        # }}}

        if (ref_by && nrow(rel$ref_by)) {
            # check if objects that refer to targets are also referred by other
            # objects
            id_ref_by <- setdiff(unique(rel$ref_by$object_id), id_del)
            idx_src <- get_idf_ref_index(idf_env, "src_object_id")
            id_src <- id_ref_by[idf_ref_has_id(idx_src, id_ref_by)]
            if (!force && length(id_src)) {
                id_ref_by <- setdiff(id_ref_by, id_src)
                if (in_verbose()) {
                    if (length(id_ref_by)) {
                        msg <- c(
                            msg,
                            paste0(
                                "Including object(s) [ID:",
                                paste(id_ref_by, collapse = ", "),
                                "] that refer to it, ",
                                "skipping object(s) [ID: ",
                                paste0(id_src, collapse = ","),
                                "] that is referred by other objects."
                            )
                        )
                    } else {
                        msg <- c(
                            msg,
                            paste0(
                                "Skipping object(s) [ID: ",
                                paste0(id_src, collapse = ","),
                                "] that is referred by other objects."
                            )
                        )
                    }
                }
            } else {
                if (in_verbose()) {
                    msg <- c(
                        msg,
                        paste0(
                            "Including object(s) [ID:",
                            paste(id_ref_by, collapse = ", "),
                            "] that refer to it."
                        )
                    )
                }
            }
        }
    }
    # }}}

    # if ref_to is TRUE and rel$ref_to has contents
    # ref to {{{
    if (NROW(rel$ref_to)) {
        # exclude invalid reference
        rel$ref_to <- rel$ref_to[!J(NA_integer_), on = "src_object_id"]

        id_ref_to <- setdiff(unique(rel$ref_to$src_object_id), id_del)

        # check if objects that target refers to are also referred by other
        # objects
        src_cand <- idf_ref_slice(
            idf_env,
            unique(rel$ref_to$src_object_id),
            by = "src_object_id",
            nomatch = 0L
        )
        if (nrow(src_cand)) {
            keep_other <- is.na(collapse::fmatch(src_cand$object_id, id_del))
            id_src <- setdiff(
                unique(src_cand$src_object_id[keep_other]),
                id_del
            )
        } else {
            id_src <- integer()
        }
        if (!force && length(id_src)) {
            id_ref_to <- setdiff(id_ref_to, id_src)
            if (in_verbose()) {
                if (length(id_ref_to)) {
                    msg <- c(
                        msg,
                        paste0(
                            "Including object(s) [ID:",
                            paste(id_ref_to, collapse = ", "),
                            "] that is referred by it, ",
                            "skipping object(s) [ID: ",
                            paste0(id_src, collapse = ","),
                            "] that is also referred by other objects."
                        )
                    )
                } else {
                    msg <- c(
                        msg,
                        paste0(
                            "Skipping object(s) [ID: ",
                            paste0(id_src, collapse = ","),
                            "] that is also referred by other objects."
                        )
                    )
                }
            }
        } else {
            if (in_verbose()) {
                msg <- c(
                    msg,
                    paste0(
                        "Including object(s) [ID:",
                        paste(id_ref_by, collapse = ", "),
                        "] that is referred by it."
                    )
                )
            }
        }
    }
    # }}}

    if (
        in_verbose() &&
            ((ref_to && NROW(rel$ref_to)) ||
                (ref_by && NROW(rel$ref_by)) ||
                (force && (NROW(rel$ref_to) || NROW(rel$ref_by))))
    ) {
        msg <- paste0(
            c(msg, "", "Object relation is shown below:", ""),
            collapse = "\n"
        )
        msg_rel <- paste0(
            " ",
            capture.output(print.IdfRelation(rel)),
            collapse = "\n"
        )
        verbose_info(paste0(msg, msg_rel, collapse = "\n"))
    }

    id_del <- if (NROW(rel$ref_to)) {
        c(id_del, id_ref_by, id_ref_to)
    } else {
        c(id_del, id_ref_by)
    }

    idf_cache <- get_idf_cache(idf_env)
    drop_obj <- idf_object_rows(
        idf_env,
        id_del,
        order = "table",
        cache = idf_cache
    )
    del_names <- if (length(drop_obj)) {
        .subset2(idf_env$object, "object_name_lower")[drop_obj]
    } else {
        character(0L)
    }
    obj_out <- if (length(drop_obj)) {
        collapse::ss(
            idf_env$object,
            seq_len(nrow(idf_env$object))[-drop_obj],
            check = FALSE
        )
    } else {
        idf_env$object
    }
    drop_val <- idf_value_rows(
        idf_env,
        id_del,
        order = "table",
        cache = idf_cache
    )
    val_out <- if (length(drop_val)) {
        collapse::ss(
            idf_env$value,
            seq_len(nrow(idf_env$value))[-drop_val],
            check = FALSE
        )
    } else {
        idf_env$value
    }

    drop_ref <- idf_ref_rows(
        idf_env,
        id_del,
        by = "object_id",
        order = "table",
        cache = idf_cache
    )
    src_ref <- idf_ref_rows(
        idf_env,
        id_del,
        by = "src_object_id",
        order = "table",
        cache = idf_cache
    )
    if (length(drop_ref)) {
        ref_out <- collapse::ss(
            idf_env$reference,
            seq_len(nrow(idf_env$reference))[-drop_ref],
            check = FALSE
        )
        if (length(src_ref)) {
            src_keep <- src_ref[is.na(collapse::fmatch(src_ref, drop_ref))]
            if (length(src_keep)) {
                new_pos <- src_keep - findInterval(src_keep, drop_ref)
                set(
                    ref_out,
                    new_pos,
                    c("src_object_id", "src_value_id"),
                    list(NA_integer_, NA_integer_)
                )
            }
        }
    } else if (length(src_ref)) {
        ref_out <- copy(idf_env$reference)
        set(
            ref_out,
            src_ref,
            c("src_object_id", "src_value_id"),
            list(NA_integer_, NA_integer_)
        )
    } else {
        ref_out <- idf_env$reference
    }

    res <- list(
        object = obj_out,
        value = val_out,
        reference = ref_out,
        modified = id_del
    )
    setattr(
        res,
        "state_meta",
        list(
            structural = TRUE,
            name_changed = TRUE,
            cache_delta = list(
                op = "delete",
                drop_obj = drop_obj,
                del_oids = id_del,
                del_names = del_names,
                drop_val = drop_val,
                drop_ref = drop_ref
            )
        )
    )
    res
}
# }}}
# purge_idf_object {{{
#' Purge not-used resource objects
#'
#' @inherit add_idf_object
#'
#' @keywords internal
#' @export
purge_idf_object <- function(idd_env, idf_env, dt_object) {
    # exclude objects that cannot be resources
    src <- dt_object[
        J(unique(idd_env$reference$src_class_id)),
        on = "class_id",
        nomatch = 0L
    ]

    if (in_verbose()) {
        norm <- dt_object[!J(src$class_id), on = "class_id"]
        if (nrow(norm)) {
            verbose_info(
                "Non-resource objects are ignored:\n",
                get_object_info(norm, collapse = "\n")
            )
        }
    }

    if (!nrow(src)) {
        verbose_info("None of specified object(s) can be purged. Skip.")
        return(list(
            object = idf_env$object,
            value = idf_env$value,
            reference = idf_env$reference,
            modified = integer()
        ))
    }

    # get references
    ref <- get_idf_relation(
        idd_env,
        idf_env,
        src$object_id,
        depth = 0L,
        direction = "ref_by",
        class_ref = "both"
    )

    # get objects that can be removed directly
    id_del <- setdiff(src$object_id, ref$src_object_id)

    # take into account references inside inputs, i.e. an resource object can
    # be purged if all objects referencing it can be purged and have already
    # been captured in 'id_del'
    id_rec <- setdiff(
        # resources that are used by objects to be purged
        ref[J(id_del), on = "object_id", nomatch = 0L, src_object_id],
        # resources that are not used by objects to be purged
        ref[!J(id_del), on = "object_id", src_object_id]
    )

    # should do above step again to catch the deepest resources
    id_del <- c(id_del, id_rec)
    id_rec <- setdiff(
        # resources that are used by objects to be purged
        ref[J(id_del), on = "object_id", nomatch = 0L, src_object_id],
        # resources that are not used by objects to be purged
        ref[!J(id_del), on = "object_id", src_object_id]
    )

    id <- unique(c(id_del, id_rec))

    if (!length(id)) {
        verbose_info("None of specified object(s) can be purged. Skip.")
        obj <- idf_env$object
        val <- idf_env$value
        ref <- idf_env$reference
    } else {
        verbose_info(
            "Object(s) below have been purged:\n",
            get_object_info(
                add_rleid(dt_object[J(id), on = "object_id"]),
                collapse = "\n"
            )
        )

        # delete rows in object/value/reference tables without attaching indices
        idf_cache <- get_idf_cache(idf_env)
        drop_obj <- idf_object_rows(
            idf_env,
            id,
            order = "table",
            cache = idf_cache
        )
        del_names <- if (length(drop_obj)) {
            .subset2(idf_env$object, "object_name_lower")[drop_obj]
        } else {
            character(0L)
        }
        obj <- if (length(drop_obj)) {
            collapse::ss(
                idf_env$object,
                seq_len(nrow(idf_env$object))[-drop_obj],
                check = FALSE
            )
        } else {
            idf_env$object
        }
        drop_val <- idf_value_rows(
            idf_env,
            id,
            order = "table",
            cache = idf_cache
        )
        val <- if (length(drop_val)) {
            collapse::ss(
                idf_env$value,
                seq_len(nrow(idf_env$value))[-drop_val],
                check = FALSE
            )
        } else {
            idf_env$value
        }
        drop_ref <- idf_ref_rows(
            idf_env,
            id,
            by = "object_id",
            order = "table",
            cache = idf_cache
        )
        ref <- if (length(drop_ref)) {
            collapse::ss(
                idf_env$reference,
                seq_len(nrow(idf_env$reference))[-drop_ref],
                check = FALSE
            )
        } else {
            idf_env$reference
        }

        res <- list(object = obj, value = val, reference = ref, modified = id)
        setattr(
            res,
            "state_meta",
            list(
                structural = TRUE,
                name_changed = TRUE,
                cache_delta = list(
                    op = "delete",
                    drop_obj = drop_obj,
                    del_oids = id,
                    del_names = del_names,
                    drop_val = drop_val,
                    drop_ref = drop_ref
                )
            )
        )
        return(res)
    }

    list(object = obj, value = val, reference = ref, modified = id)
}
# }}}
# idf_find_duplicate_objects {{{
# Shared (class_id, non_na_count) canonical tuple-hashing duplicate detector
# powering both duplicated_idf_object() and remove_duplicated_objects().
# Objects are ordered by (class_id, object_id) ascending so the lowest object_id
# in each duplicate group is kept (matching dcast() precedence).
idf_find_duplicate_objects <- function(
    all_oids,
    all_cids,
    v_oid,
    v_fidx,
    v_chr,
    positive_only = FALSE
) {
    n_all <- length(all_oids)
    if (n_all < 2L) {
        return(list(dup_oid = integer(0L), keep_oid = integer(0L)))
    }

    ord_o <- collapse::radixorder(all_cids, all_oids)
    all_oids <- all_oids[ord_o]
    all_cids <- all_cids[ord_o]

    # Two objects in the same class have identical dcast() rows iff their
    # sets of non-NA (field_index, tolower(value_chr)) pairs are identical.
    non_na <- collapse::whichNA(v_chr, invert = TRUE)
    if (length(non_na)) {
        v_oid_nn <- v_oid[non_na]
        v_fidx_nn <- v_fidx[non_na]
        v_chr_nn <- v_chr[non_na]
        oid_pos <- collapse::fmatch(v_oid_nn, all_oids)
        n_non_na <- tabulate(oid_pos, nbins = n_all)
    } else {
        v_fidx_nn <- integer(0L)
        v_chr_nn <- character(0L)
        oid_pos <- integer(0L)
        n_non_na <- integer(n_all)
    }

    # Pre-filter 1: (class_id, non-NA field count) buckets of size >= 2
    g_bkt <- collapse::GRP(
        list(all_cids, n_non_na),
        sort = FALSE,
        return.groups = FALSE
    )
    cand_bkt <- collapse::whichv(g_bkt$group.sizes > 1L, TRUE)
    if (!length(cand_bkt)) {
        return(list(dup_oid = integer(0L), keep_oid = integer(0L)))
    }

    bkt_id <- g_bkt$group.id
    in_cand_o <- bkt_id %iin% cand_bkt
    if (positive_only) {
        pos_bkts <- collapse::funique(bkt_id[in_cand_o[
            all_oids[in_cand_o] > 0L
        ]])
        if (!length(pos_bkts)) {
            return(list(dup_oid = integer(0L), keep_oid = integer(0L)))
        }
        cand_o <- bkt_id %iin% pos_bkts
    } else {
        cand_o <- in_cand_o
    }

    cand_oids <- all_oids[cand_o]
    cand_cids <- all_cids[cand_o]
    cand_cnts <- n_non_na[cand_o]

    # Build collision-free canonical tuple signature per candidate object
    sigs <- rep.int("", length(cand_o))
    has_vals <- cand_cnts > 0L
    if (any(has_vals)) {
        cand_o_val <- cand_o[has_vals]
        v_keep <- oid_pos %iin% cand_o_val
        if (length(v_keep)) {
            ko <- oid_pos[v_keep]
            kf <- v_fidx_nn[v_keep]
            kv_raw <- v_chr_nn[v_keep]

            # Pre-filter 2: refine candidates by minimum non-NA (field_index, tolower(value_chr))
            # so unique-named non-resource objects skip lowercasing & joining all remaining fields.
            g_pre <- collapse::GRP(ko, sort = FALSE, return.groups = FALSE)
            min_f <- collapse::fmin(kf, g_pre, TRA = "fill", na.rm = FALSE)
            w_min <- collapse::whichv(kf == min_f, TRUE)
            ko_m <- ko[w_min]
            if (length(ko_m) > g_pre$N.groups) {
                keep_m <- !collapse::fduplicated(ko_m)
                w_min <- w_min[keep_m]
                ko_m <- ko_m[keep_m]
            }
            m_pos <- collapse::fmatch(ko_m, cand_o)
            first_f <- rep.int(NA_integer_, length(cand_o))
            first_v <- rep.int(NA_character_, length(cand_o))
            first_f[m_pos] <- kf[w_min]
            first_v[m_pos] <- stri_trans_tolower(kv_raw[w_min])

            g_bkt2 <- collapse::GRP(
                list(cand_cids, cand_cnts, first_f, first_v),
                sort = FALSE,
                return.groups = FALSE
            )
            cand_bkt2 <- collapse::whichv(g_bkt2$group.sizes > 1L, TRUE)
            if (!length(cand_bkt2)) {
                return(list(dup_oid = integer(0L), keep_oid = integer(0L)))
            }
            sub_i <- g_bkt2$group.id %iin% cand_bkt2
            cand_o <- cand_o[sub_i]
            cand_oids <- cand_oids[sub_i]
            cand_cids <- cand_cids[sub_i]
            cand_cnts <- cand_cnts[sub_i]
            sigs <- rep.int("", length(cand_o))

            has_vals2 <- cand_cnts > 0L
            if (any(has_vals2)) {
                v_keep2 <- ko %iin% cand_o[has_vals2]
                if (length(v_keep2)) {
                    ko <- ko[v_keep2]
                    kf <- kf[v_keep2]
                    kv <- stri_trans_tolower(kv_raw[v_keep2])
                    ord_v <- collapse::radixorder(ko, kf)
                    ko <- ko[ord_v]
                    kf <- kf[ord_v]
                    kv <- kv[ord_v]

                    # Length-prefixed tuple prevents any delimiter collision
                    tok <- stringi::stri_join(
                        kf,
                        "\x1f",
                        stringi::stri_numbytes(kv),
                        ":",
                        kv
                    )
                    g_ko <- collapse::GRP(ko, sort = FALSE)
                    tok_grp <- collapse::gsplit(tok, g_ko)
                    sig_vals <- stringi::stri_join_list(tok_grp, sep = "\x1e")
                    m_sig <- collapse::fmatch(grp_group_values(g_ko), cand_o)
                    sigs[m_sig] <- sig_vals
                }
            }
        }
    }

    g_sig <- collapse::GRP(
        list(cand_cids, cand_cnts, sigs),
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    gid <- g_sig$group.id
    starts <- g_sig$group.starts
    first_pos <- starts[gid]
    is_dup <- seq_along(cand_oids) != first_pos
    if (positive_only) {
        is_dup <- is_dup & (cand_oids > 0L)
    }
    w_dup <- collapse::whichv(is_dup, TRUE)
    if (!length(w_dup)) {
        return(list(dup_oid = integer(0L), keep_oid = integer(0L)))
    }

    list(dup_oid = cand_oids[w_dup], keep_oid = cand_oids[first_pos[w_dup]])
}
# }}}
# duplicated_idf_object {{{
#' Determine duplicate objects
#'
#' @inherit add_idf_object
#'
#' @return A same [data.table::data.table()] as input `dt_object` (updated by
#' reference) with appended integer column `unique_object_id` indicating the
#' object is a duplicated one of that object.
#'
#' @keywords internal
#' @export
duplicated_idf_object <- function(idd_env, idf_env, dt_object) {
    n_obj <- nrow(dt_object)
    if (!n_obj) {
        set(dt_object, NULL, "unique_object_id", integer(0L))
        return(dt_object)
    }

    set(dt_object, NULL, "unique_object_id", NA_integer_)
    if (n_obj < 2L) {
        return(dt_object)
    }

    obj_ids <- .subset2(dt_object, "object_id")
    cls_ids <- .subset2(dt_object, "class_id")
    if (collapse::any_duplicated(obj_ids)) {
        keep_u <- !collapse::fduplicated(obj_ids)
        u_oids <- obj_ids[keep_u]
        u_cids <- cls_ids[keep_u]
    } else {
        u_oids <- obj_ids
        u_cids <- cls_ids
    }

    idd_cache <- get_idd_cache(idd_env)
    # Zero-copy read when checking the full model's object table
    if (
        length(u_oids) == nrow(idf_env$object) &&
            identical(u_oids, .subset2(idf_env$object, "object_id"))
    ) {
        val_sub <- idf_env$value
    } else {
        idf_cache <- get_idf_cache(idf_env)
        val_sub <- idf_value_slice(
            idf_env,
            u_oids,
            nomatch = 0L,
            cache = idf_cache
        )
    }

    if (nrow(val_sub)) {
        fld_dt <- idd_env$field
        v_oid <- .subset2(val_sub, "object_id")
        v_chr <- .subset2(val_sub, "value_chr")
        frows <- idd_field_id_rows(
            idd_cache,
            fld_dt,
            .subset2(val_sub, "field_id")
        )
        v_fidx <- .subset2(fld_dt, "field_index")[frows]
        v_src_enum <- .subset2(fld_dt, "src_enum")[frows]

        # Exclude field 1 (Name) for resource classes so objects differing only in name match
        w_rsrc <- collapse::whichv(
            v_fidx == 1L & v_src_enum > IDDFIELD_SOURCE$none,
            TRUE
        )
        if (length(w_rsrc)) {
            keep_v <- seq_along(v_oid)[-w_rsrc]
            v_oid <- v_oid[keep_v]
            v_fidx <- v_fidx[keep_v]
            v_chr <- v_chr[keep_v]
        }
    } else {
        v_oid <- integer(0L)
        v_fidx <- integer(0L)
        v_chr <- character(0L)
    }

    dup_res <- idf_find_duplicate_objects(
        u_oids,
        u_cids,
        v_oid,
        v_fidx,
        v_chr,
        positive_only = FALSE
    )
    if (length(dup_res$dup_oid)) {
        m_dup <- collapse::fmatch(obj_ids, dup_res$dup_oid)
        hit <- collapse::whichNA(m_dup, invert = TRUE)
        if (length(hit)) {
            set(
                dt_object,
                hit,
                "unique_object_id",
                dup_res$keep_oid[m_dup[hit]]
            )
        }
    }

    dt_object
}
# }}}
# unique_idf_object {{{
#' Remove duplicate objects
#'
#' @inherit add_idf_object
#'
#' @keywords internal
#' @export
unique_idf_object <- function(idd_env, idf_env, dt_object) {
    dup <- duplicated_idf_object(idd_env, idf_env, dt_object)

    if (checkmate::allMissing(dup$unique_object_id)) {
        verbose_info("None duplicated objects found. Skip.")
        return(list(
            object = idf_env$object,
            value = idf_env$value,
            reference = idf_env$reference,
            modified = integer()
        ))
    }

    obj <- dup[!J(NA_integer_), on = "unique_object_id"]
    idf_cache <- get_idf_cache(idf_env)

    # remove reference rows of duplicated objects
    drop_ref <- idf_ref_rows(
        idf_env,
        obj$object_id,
        by = "object_id",
        order = "table",
        cache = idf_cache
    )
    ref <- if (length(drop_ref)) {
        collapse::ss(
            idf_env$reference,
            seq_len(nrow(idf_env$reference))[-drop_ref],
            check = FALSE
        )
    } else {
        copy(idf_env$reference)
    }

    # get referenced field index of object to be deleted
    src <- ref[J(obj$object_id), on = "src_object_id", nomatch = NULL]

    if (in_verbose()) {
        setnames(
            obj,
            c("object_id", "object_name", "unique_object_id"),
            c("removed_object_id", "removed_object_name", "object_id")
        )
        obj[dup, on = "object_id", `:=`(object_name = i.object_name)]
        set(
            obj,
            NULL,
            "unique",
            get_object_info(obj, numbered = FALSE, prefix = "")
        )

        setnames(
            obj,
            c(
                "removed_object_id",
                "removed_object_name",
                "object_id",
                "object_name"
            ),
            c(
                "object_id",
                "object_name",
                "unique_object_id",
                "unique_object_name"
            )
        )

        obj[, rleid := seq_len(.N), by = c("class_id", "unique_object_id")]
        obj[,
            by = c("class_id", "unique_object_id"),
            removed := get_object_info(.SD, c("id", "name"), numbered = TRUE)
        ]

        msg <- obj[,
            by = c("class_id", "unique_object_id"),
            list(list(
                sprintf(
                    "Duplications for %s have been removed:\n %s",
                    unique[[1L]],
                    paste0(removed, collapse = "\n ")
                )
            ))
        ]$V1
        verbose_info(paste0(unlist(msg), collapse = "\n\n"))
    }

    src[
        idf_env$value,
        on = c("src_object_id" = "object_id", "src_value_id" = "value_id"),
        `:=`(src_field_id = i.field_id)
    ]

    # get unique object data
    src[
        obj,
        on = c("src_object_id" = "object_id"),
        unique_object_id := i.unique_object_id
    ]
    src[
        idf_env$value,
        on = c("unique_object_id" = "object_id", "src_field_id" = "field_id"),
        `:=`(
            src_value_id = i.value_id,
            src_value_chr = i.value_chr,
            src_value_num = i.value_num
        )
    ]

    # remove duplicate objects from object & value tables without mutating idf_env
    drop_obj <- idf_object_rows(
        idf_env,
        obj$object_id,
        order = "table",
        cache = idf_cache
    )
    del_names <- if (length(drop_obj)) {
        .subset2(idf_env$object, "object_name_lower")[drop_obj]
    } else {
        character(0L)
    }
    obj_out <- if (length(drop_obj)) {
        collapse::ss(
            idf_env$object,
            seq_len(nrow(idf_env$object))[-drop_obj],
            check = FALSE
        )
    } else {
        idf_env$object
    }
    drop_val <- idf_value_rows(
        idf_env,
        obj$object_id,
        order = "table",
        cache = idf_cache
    )
    val_out <- if (length(drop_val)) {
        collapse::ss(
            idf_env$value,
            seq_len(nrow(idf_env$value))[-drop_val],
            check = FALSE
        )
    } else {
        copy(idf_env$value)
    }

    # update referenced value on the newly allocated val_out and track truly modified surviving objects
    upd <- integer(0L)
    if (nrow(src)) {
        m_v <- collapse::fmatch(src$value_id, val_out$value_id)
        ok_v <- collapse::whichNA(m_v, invert = TRUE)
        if (length(ok_v)) {
            rows_v <- m_v[ok_v]
            new_chr <- src$src_value_chr[ok_v]
            new_num <- src$src_value_num[ok_v]
            old_chr <- .subset2(val_out, "value_chr")[rows_v]
            old_num <- .subset2(val_out, "value_num")[rows_v]
            same_chr <- (is.na(old_chr) & is.na(new_chr)) |
                (!is.na(old_chr) & !is.na(new_chr) & old_chr == new_chr)
            same_num <- (is.na(old_num) & is.na(new_num)) |
                (!is.na(old_num) & !is.na(new_num) & old_num == new_num)
            chg <- collapse::whichv(same_chr & same_num, FALSE)
            if (length(chg)) {
                set(
                    val_out,
                    rows_v[chg],
                    c("value_chr", "value_num"),
                    list(new_chr[chg], new_num[chg])
                )
                u_oids <- collapse::funique(src$object_id[ok_v[chg]])
                upd <- u_oids[is.na(collapse::fmatch(u_oids, obj$object_id))]
            }
        }
        # update reference dict
        ref[
            src,
            on = c("object_id", "value_id"),
            `:=`(
                src_object_id = i.unique_object_id,
                src_value_id = i.src_value_id
            )
        ]
    }

    res <- list(
        object = obj_out,
        value = val_out,
        reference = ref,
        modified = c(obj$object_id, upd)
    )
    setattr(
        res,
        "state_meta",
        list(
            structural = TRUE,
            name_changed = TRUE,
            cache_delta = list(
                op = "delete",
                drop_obj = drop_obj,
                del_oids = obj$object_id,
                del_names = del_names,
                drop_val = drop_val,
                drop_ref = drop_ref
            )
        )
    )
    res
}
# }}}
# rename_idf_object {{{
#' Rename existing objects
#'
#' @inherit add_idf_object
#'
#' @keywords internal
#' @export
rename_idf_object <- function(
    idd_env,
    idf_env,
    dt_object,
    level = eplusr_option("validate_level")
) {
    chk <- level_checks(level)
    # stop if modifying same object multiple times
    if (anyDuplicated(dt_object$object_id)) {
        abort(
            paste0(
                "Cannot modify same object multiple times. Invalid input:\n",
                get_object_info(
                    dt_object[duplicated(object_id)],
                    collapse = "\n"
                )
            ),
            "rename_same"
        )
    }
    # stop if no new name is provided when renaming
    if (!has_names(dt_object, "new_object_name")) {
        abort(
            paste0(
                "Please give new object names. Invalid input:\n",
                get_object_info(dt_object, collapse = "\n")
            ),
            "rename_no_new_name"
        )
    }
    if (anyNA(dt_object$new_object_name)) {
        abort(
            paste0(
                "Please give new object names. Invalid input:\n",
                get_object_info(
                    dt_object[is.na(new_object_name)],
                    collapse = "\n"
                )
            ),
            "rename_no_new_name"
        )
    }

    obj <- make_idf_object_name(idd_env, idf_env, dt_object)
    set(obj, NULL, c("object_name", "object_name_lower"), NULL)
    setnames(
        obj,
        c("new_object_name", "new_object_name_lower"),
        c("object_name", "object_name_lower")
    )

    # extract name-field value rows directly via indexed caches
    idf_cache <- get_idf_cache(idf_env)
    idd_cache <- get_idd_cache(idd_env)
    fld_dt <- idd_env$field
    v_rows_all <- idf_value_rows(idf_env, obj$object_id, cache = idf_cache)
    val_dt_src <- idf_env$value
    nm_vrows <- integer(0L)
    if (length(v_rows_all)) {
        f_rows_all <- idd_field_id_rows(
            idd_cache,
            fld_dt,
            .subset2(val_dt_src, "field_id")[v_rows_all]
        )
        w_nm <- collapse::whichv(.subset2(fld_dt, "is_name")[f_rows_all], TRUE)
        if (length(w_nm)) nm_vrows <- v_rows_all[w_nm]
    }
    nm_oids <- .subset2(val_dt_src, "object_id")[nm_vrows]
    nm_vids <- .subset2(val_dt_src, "value_id")[nm_vrows]
    nm_fids <- .subset2(val_dt_src, "field_id")[nm_vrows]
    nm_vnum <- .subset2(val_dt_src, "value_num")[nm_vrows]
    m_nm_obj <- collapse::fmatch(nm_oids, obj$object_id)
    nm_vchr <- obj$object_name[m_nm_obj]

    # validate
    # There are some special fields that could both reference to other objects
    # and be referenced by other objects.
    # For instance, `1: Zone Name` in `AirflowNetwork:MultiZone:Zone`. It
    # references to values from `Zone` names and also can be referenced by
    # `3: Zone Name` in `AirflowNetwork:IntraZone:Node`.
    # In this case, if these fields are names, it is also needed to check if new
    # names are valid.
    ref_to <- idf_ref_slice(
        idf_env,
        obj$object_id,
        by = "object_id",
        nomatch = 0L,
        cache = idf_cache
    )
    if (nrow(ref_to)) {
        keep_to <- (ref_to$value_id %in% nm_vids) &
            (ref_to$src_enum == IDDFIELD_SOURCE$field)
        ref_to <- collapse::ss(
            ref_to,
            collapse::whichv(keep_to, TRUE),
            check = FALSE
        )
    }
    ref_delta <- NULL
    if (nrow(ref_to) && chk$reference) {
        f_nm <- idd_field_id_rows(idd_cache, fld_dt, nm_fids)
        val <- data.table(
            rleid = obj$rleid[m_nm_obj],
            class_id = obj$class_id[m_nm_obj],
            class_name = obj$class_name[m_nm_obj],
            object_id = nm_oids,
            object_name = nm_vchr,
            field_id = nm_fids,
            field_index = .subset2(fld_dt, "field_index")[f_nm],
            field_name = .subset2(fld_dt, "field_name")[f_nm],
            value_id = nm_vids,
            value_chr = nm_vchr,
            value_num = nm_vnum
        )
        validity <- validate_on_level(idd_env, idf_env, obj, val, level = chk)
        assert_valid(validity, "rename")
        ref_delta <- attr(validity, "ref_delta", exact = TRUE)
    }

    # value reference
    # extract value reference and update other objects using its name
    # only consider value reference
    ref_by <- idf_ref_slice(
        idf_env,
        obj$object_id,
        by = "src_object_id",
        nomatch = 0L,
        cache = idf_cache
    )
    if (nrow(ref_by)) {
        keep_by <- (ref_by$src_value_id %in% nm_vids) &
            (ref_by$src_enum == IDDFIELD_SOURCE$field)
        ref_by <- collapse::ss(
            ref_by,
            collapse::whichv(keep_by, TRUE),
            check = FALSE
        )
    }

    # Detach CoW-shared object and value tables before mutating in place
    idf_state_detach(
        idf_env,
        c("object", "value"),
        preserve_cache = TRUE,
        preserve_obj_name = TRUE
    )
    idf_cache <- get_idf_cache(idf_env)

    # update values in main table and track truly modified referencing objects
    upd <- integer(0L)
    if (nrow(ref_by)) {
        m_src <- collapse::fmatch(ref_by$src_value_id, nm_vids)
        new_chr <- nm_vchr[m_src]
        m_tgt <- idf_value_id_rows(idf_env, ref_by$value_id, cache = idf_cache)
        ok_tgt <- collapse::whichNA(m_tgt, invert = TRUE)
        if (length(ok_tgt)) {
            rows_t <- m_tgt[ok_tgt]
            nc <- new_chr[ok_tgt]
            old_chr <- .subset2(idf_env$value, "value_chr")[rows_t]
            same_chr <- (is.na(old_chr) & is.na(nc)) |
                (!is.na(old_chr) & !is.na(nc) & old_chr == nc)
            chg <- collapse::whichv(same_chr, FALSE)
            if (length(chg)) {
                set(idf_env$value, rows_t[chg], "value_chr", nc[chg])
                u_oids <- collapse::funique(ref_by$object_id[ok_tgt[chg]])
                upd <- u_oids[is.na(collapse::fmatch(u_oids, obj$object_id))]
            }
        }
    }

    m_obj <- idf_object_rows(idf_env, obj$object_id, cache = idf_cache)
    ok_obj <- collapse::whichNA(m_obj, invert = TRUE)
    old_nm_lwr <- character(0L)
    if (length(ok_obj)) {
        old_nm_lwr <- .subset2(idf_env$object, "object_name_lower")[m_obj[
            ok_obj
        ]]
        set(
            idf_env$object,
            m_obj[ok_obj],
            c("object_name", "object_name_lower"),
            list(obj$object_name[ok_obj], obj$object_name_lower[ok_obj])
        )
    }
    if (length(nm_vrows)) {
        set(
            idf_env$value,
            nm_vrows,
            c("value_chr", "value_num"),
            list(nm_vchr, nm_vnum)
        )
    }

    ref_out <- if (!is.null(ref_delta) && nrow(ref_delta)) {
        append_dt(idf_env$reference, ref_delta, "value_id")
    } else {
        idf_env$reference
    }

    res <- list(
        object = idf_env$object,
        value = idf_env$value,
        reference = ref_out,
        modified = c(obj$object_id, upd)
    )
    setattr(
        res,
        "state_meta",
        list(
            structural = FALSE,
            name_changed = TRUE,
            cache_delta = list(
                op = "rename",
                obj_rows = m_obj[ok_obj],
                old_names = old_nm_lwr,
                new_names = obj$object_name_lower[ok_obj]
            )
        )
    )
    res
}
# }}}

# remove_empty_fields {{{
#' Remove trailing empty object fields
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param dt_value A [data.table::data.table()] that contains value data.
#'
#' @return A [data.table::data.table()]
#'
#' @keywords internal
#' @export
remove_empty_fields <- function(idd_env, idf_env, dt_value) {
    cache <- get_idd_cache(idd_env)
    fld_dt <- idd_env$field
    cls_dt <- idd_env$class

    req <- if (has_names(dt_value, "required_field")) {
        dt_value$required_field
    } else {
        fld_dt$required_field[idd_field_id_rows(
            cache,
            fld_dt,
            dt_value$field_id
        )]
    }
    mf <- if (has_names(dt_value, "min_fields")) {
        dt_value$min_fields
    } else {
        cls_dt$min_fields[idd_class_id_rows(cache, cls_dt, dt_value$class_id)]
    }

    if (
        !collapse::anyv(
            !req & is.na(dt_value$value_chr) & mf < dt_value$field_index,
            TRUE
        )
    ) {
        return(dt_value)
    }

    if (!has_names(dt_value, "required_field")) {
        set(dt_value, NULL, "required_field", req)
        on.exit(set(dt_value, NULL, "required_field", NULL), add = TRUE)
    }
    if (!has_names(dt_value, "min_fields")) {
        set(dt_value, NULL, "min_fields", mf)
        on.exit(set(dt_value, NULL, "min_fields", NULL), add = TRUE)
    }

    # fields that can be deleted:
    # 1. not required
    # 2. do not have value
    # 3. field index should be consecutive from the end
    # 4. should be a whole extensible group
    dt_value[, rev_field_rleid := rev(field_index), by = "object_id"]
    on.exit(set(dt_value, NULL, "rev_field_rleid", NULL), add = TRUE)

    if (!has_names(dt_value, "extensible_group")) {
        add_field_property(idd_env, dt_value, "extensible_group")
        on.exit(set(dt_value, NULL, "extensible_group", NULL), add = TRUE)
    }
    if (!has_names(dt_value, "num_extensible")) {
        add_class_property(idd_env, dt_value, "num_extensible")
        on.exit(set(dt_value, NULL, "num_extensible", NULL), add = TRUE)
    }

    id_del <- dt_value[
        required_field == FALSE & is.na(value_chr) & field_index > min_fields,
        {
            # skip if no field found or field index not consecutive
            if (
                !.N ||
                    !length(
                        idx <- rev_field_rleid[
                            rev_field_rleid == rev(seq_len(.N))
                        ]
                    )
            ) {
                list(value_id = NA_integer_)
                # all are non-extensible fields
            } else if (num_extensible[[1L]] == 0L) {
                list(value_id = rev(value_id)[idx])
                # handle extensible fields
            } else {
                # get extensible group numbers
                ext_num <- length(idx) %/% num_extensible[[1L]]

                # skip if not contain even one whole group
                if (!ext_num) {
                    list(value_id = NA_integer_)
                } else {
                    # extensible field index
                    idx_ext <- seq_len(ext_num * num_extensible[[1L]])

                    # if all rest are non-extensible fields, save to remove them
                    # all
                    if (
                        length(idx[-idx_ext]) &&
                            rev(extensible_group)[idx[-idx_ext]][1L] == 0L
                    ) {
                        list(value_id = rev(value_id)[idx])
                    } else {
                        list(value_id = rev(value_id)[idx_ext])
                    }
                }
            }
        },
        by = c("object_id")
    ]

    if (any(!is.na(id_del$value_id))) {
        dt_value <- dt_value[!id_del, on = "value_id"]
    }

    dt_value
}
# }}}
# remove_duplicated_objects {{{
#' Remove duplicated objects in inputs
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param dt_object A [data.table::data.table()] that contains object data.
#' @param dt_value A [data.table::data.table()] that contains value data.
#'
#' @return The modified input data in a named list of 2
#' [data.table::data.table()]s, i.e. `object` and `value`.
#'
#' @keywords internal
#' @export
remove_duplicated_objects <- function(idd_env, idf_env, dt_object, dt_value) {
    if (!nrow(dt_object)) {
        return(list(object = dt_object, value = dt_value))
    }

    # Collect existing IDF objects in the same classes using negative object_id
    # so existing objects always precede positive input object_ids when sorted.
    cls_ids <- collapse::funique(.subset2(dt_object, "class_id"))
    obj_dt <- idf_env$object
    hit_obj <- if (nrow(obj_dt) && length(cls_ids)) {
        .subset2(obj_dt, "class_id") %iin% cls_ids
    } else {
        integer(0L)
    }

    in_oids <- .subset2(dt_object, "object_id")
    in_cids <- .subset2(dt_object, "class_id")
    if (length(hit_obj)) {
        idf_cache <- get_idf_cache(idf_env)
        ex_oids_pos <- .subset2(obj_dt, "object_id")[hit_obj]
        ex_cids <- .subset2(obj_dt, "class_id")[hit_obj]
        all_oids <- c(-ex_oids_pos, in_oids)
        all_cids <- c(ex_cids, in_cids)
    } else {
        idf_cache <- NULL
        ex_oids_pos <- integer(0L)
        all_oids <- in_oids
        all_cids <- in_cids
    }

    # Extract existing & input value vectors for same-class objects
    in_v_oid <- .subset2(dt_value, "object_id")
    in_v_fidx <- .subset2(dt_value, "field_index")
    in_v_chr <- .subset2(dt_value, "value_chr")

    if (length(ex_oids_pos)) {
        val_sub <- idf_value_slice(
            idf_env,
            ex_oids_pos,
            nomatch = 0L,
            cache = idf_cache
        )
        if (nrow(val_sub)) {
            idd_cache <- get_idd_cache(idd_env)
            fld_dt <- idd_env$field
            frows <- idd_field_id_rows(
                idd_cache,
                fld_dt,
                .subset2(val_sub, "field_id")
            )
            v_oid <- c(-.subset2(val_sub, "object_id"), in_v_oid)
            v_fidx <- c(.subset2(fld_dt, "field_index")[frows], in_v_fidx)
            v_chr <- c(.subset2(val_sub, "value_chr"), in_v_chr)
        } else {
            v_oid <- in_v_oid
            v_fidx <- in_v_fidx
            v_chr <- in_v_chr
        }
    } else {
        v_oid <- in_v_oid
        v_fidx <- in_v_fidx
        v_chr <- in_v_chr
    }

    id_dup <- idf_find_duplicate_objects(
        all_oids,
        all_cids,
        v_oid,
        v_fidx,
        v_chr,
        positive_only = TRUE
    )$dup_oid

    if (length(id_dup)) {
        # give info
        verbose_info("Duplicated objects in input, or objects in input that are the same in current IDF have been removed:\n", {
            del <- dt_object[J(id_dup), on = "object_id"]
            setorderv(del, "rleid")
            get_object_info(
                del,
                c("name", "class"),
                collapse = "\n",
                name_prefix = FALSE
            )
        })

        dt_object <- dt_object[!J(id_dup), on = "object_id"]
        dt_value <- dt_value[!J(id_dup), on = "object_id"]
    }

    list(object = dt_object, value = dt_value)
}
# }}}

# REFERENCES
# get_idf_relation {{{
#' Extract object and value reference relations
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param object_id An integer vector of valid object IDs. If `NULL`, all object
#'        IDs in current IDF will be used.
#' @param value_id An integer vector of valid value IDs. If `NULL`, all value
#'        IDs in current IDF will be used.
#' @param direction Reference relation direction. Should be one of `"ref_to"`
#'        and `"ref_by"`. Default: `"ref_to"`.
#' @param depth Recursive reference relation depth. `NULL` means infinite.
#'        Default: `0L`.
#' @param name If `TRUE`, all class, object, field value ID and name columns
#'        will be added and a `IdfRelationTo` or `IdfRelationBy` object is
#'        returned with customized printing method. Default: `FALSE`.
#' @param object An integer vector of valid object IDs or a character vector
#'        of valid object names to specify the targeting relation objects.
#'        Default: `NULL`.
#' @param class An integer vector of valid class indexes or a character vector
#'        of valid class names to specify the targeting relation classes.
#'        Default: `NULL`.
#' @param group A character vector of valid group names to specify the targeting
#'        relation groups. Default: `NULL`.
#' @param keep_all If `TRUE`, all input ID are kept. Otherwise, only input IDs
#'        that have relations are kept. Default: `FALSE`.
#' @param class_ref Specify how to handle class-name-references. There are 3
#'        options in total, i.e. `"none"`, `"both"` and `"all"`, with `"both"`
#'        being the default.
#'     * `"none"`: just ignore class-name-references.
#'     * `"both"`: only include class-name-references if this object also
#'       reference field values of the same one. This is the default option.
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
get_idf_relation <- function(
    idd_env,
    idf_env,
    object_id = NULL,
    value_id = NULL,
    direction = c("ref_to", "ref_by"),
    depth = 0L,
    name = FALSE,
    object = NULL,
    class = NULL,
    group = NULL,
    keep_all = FALSE,
    class_ref = c("both", "none", "all"),
    match_all = FALSE
) {
    assert_count(depth, null.ok = TRUE)
    if (is.null(depth)) {
        depth <- Inf
    }
    direction <- match.arg(direction)
    class_ref <- match.arg(class_ref)

    idf_cache <- get_idf_cache(idf_env)

    # if no value id is given
    if (is.null(value_id)) {
        # if no object id is given
        if (is.null(object_id)) {
            # use all objects in current IDF
            id <- .subset2(idf_env$object, "object_id")
        } else {
            # use specified object IDs
            id <- object_id
        }
        col_on <- "object_id"
        # if value ids are given
    } else {
        # if no object id is given
        if (is.null(object_id)) {
            # use specified value id
            id <- value_id
            # if object IDs are given
        } else {
            # make sure object IDs and value ids have the same length
            assert_same_len(object_id, value_id)
            obj_id <- object_id
            val_id <- value_id

            # find value ids without mutating idf_env$value index
            sub_val <- idf_value_slice(
                idf_env,
                collapse::funique(obj_id),
                nomatch = 0L,
                cache = idf_cache
            )
            id <- sub_val[
                J(obj_id, val_id),
                on = c("object_id", "value_id"),
                value_id
            ]
        }
        col_on <- "value_id"
    }

    if (keep_all) {
        # make sure all input IDs appear in the result without mutating idf_env$value index
        if (col_on == "object_id") {
            v_sub <- idf_value_slice(
                idf_env,
                id,
                nomatch = NA,
                cache = idf_cache
            )
            val <- data.table(
                value_id = .subset2(v_sub, "value_id"),
                object_id = .subset2(v_sub, "object_id")
            )
        } else {
            m_v <- idf_value_id_rows(idf_env, id, cache = idf_cache)
            val <- data.table(
                value_id = as.integer(id),
                object_id = .subset2(idf_env$value, "object_id")[m_v]
            )
        }
    }

    if (direction == "ref_by") {
        col_on <- paste0("src_", col_on)
    }

    # init depth
    dep <- 0L

    # get first directly ref (strictly read-only on idf_env$reference)
    cur_ref <- idf_ref_slice(
        idf_env,
        id,
        by = col_on,
        nomatch = 0L,
        cache = idf_cache
    )
    if (identical(class_ref, "none") && nrow(cur_ref)) {
        keep_cr <- collapse::whichv(
            .subset2(cur_ref, "src_enum"),
            IDDFIELD_SOURCE$class,
            invert = TRUE
        )
        if (length(keep_cr) < nrow(cur_ref)) {
            cur_ref <- collapse::ss(cur_ref, keep_cr, check = FALSE)
        }
    }
    set(cur_ref, NULL, "dep", if (nrow(cur_ref)) dep else integer())

    if (direction == "ref_to") {
        col_ref <- "src_object_id"
        col_rev <- "object_id"
    } else if (direction == "ref_by") {
        col_ref <- "object_id"
        col_rev <- "src_object_id"
    }

    # restrict searching reference ranges
    # NOTE: should do this depending on depth value
    # This makes it possible to find recursive relations, e.g. how is the
    # one AirLoopHVAC related to an Schedule:Compact object?
    cls_id <- NULL
    if (!is.null(group)) {
        grp_id <- get_idd_group_index(idd_env, group)
        cls_id <- idd_env$class$class_id[idd_env$class$group_id %iin% grp_id]
    }
    if (!is.null(class)) {
        cls_id <- unique(c(cls_id, get_idd_class(idd_env, class)$class_id))
    }
    obj_id <- NULL
    if (!is.null(cls_id)) {
        obj_id <- .subset2(idf_env$object, "object_id")[
            .subset2(idf_env$object, "class_id") %iin% cls_id
        ]
    }
    if (!is.null(object)) {
        obj_id <- unique(c(
            obj_id,
            get_idf_object(idd_env, idf_env, object = object)$object_id
        ))
    }
    if (depth == 0L && !is.null(obj_id)) {
        cur_ref <- idf_table_slice_by(
            cur_ref,
            col_ref,
            as.integer(obj_id),
            drop_nomatch = TRUE
        )
    }

    ref <- idf_recursive_relation(
        idf_env,
        cur_ref,
        dep,
        depth,
        col_ref,
        col_rev,
        obj_id,
        class_ref = class_ref,
        match_all = match_all,
        cache = idf_cache
    )

    # keep all input
    if (keep_all) {
        ref <- combine_input_and_relation(val, ref, "idf", direction)
    }

    setcolorder(
        ref,
        c(
            "object_id",
            "value_id",
            "src_object_id",
            "src_value_id",
            "src_enum",
            "dep"
        )
    )

    if (!name) {
        return(ref)
    }

    ref <- add_idf_relation_format_cols(idd_env, idf_env, ref)

    cls <- switch(direction, ref_by = "IdfRelationBy", ref_to = "IdfRelationTo")
    setattr(ref, "class", c(cls, class(ref)))
    ref
}
# }}}
# idf_filter_both_class_ref {{{
idf_filter_both_class_ref <- function(
    dt,
    idf_env,
    col_rev,
    col_val,
    cache = NULL
) {
    if (!nrow(dt)) {
        return(dt)
    }
    src_enm <- .subset2(dt, "src_enum")
    if (!collapse::anyv(src_enm, IDDFIELD_SOURCE$class)) {
        return(dt)
    }

    cls_i <- collapse::whichv(src_enm, IDDFIELD_SOURCE$class)
    fld_i <- collapse::whichv(src_enm, IDDFIELD_SOURCE$field)
    if (!length(fld_i)) {
        return(collapse::ss(
            dt,
            collapse::whichv(src_enm, IDDFIELD_SOURCE$class, invert = TRUE),
            check = FALSE
        ))
    }

    rev_v <- .subset2(dt, col_rev)
    val_v <- .subset2(dt, col_val)
    v_rows <- idf_value_id_rows(idf_env, val_v, cache = cache)
    fld_v <- .subset2(idf_env$value, "field_id")[v_rows]

    m <- collapse::fmatch(
        list(rev_v[cls_i], fld_v[cls_i], val_v[cls_i]),
        list(rev_v[fld_i], fld_v[fld_i], val_v[fld_i]),
        overid = 2L
    )
    drop_i <- cls_i[collapse::whichNA(m)]
    if (length(drop_i)) {
        keep <- rep.int(TRUE, nrow(dt))
        keep[drop_i] <- FALSE
        return(collapse::ss(dt, collapse::whichv(keep, TRUE), check = FALSE))
    }
    dt
}
# }}}
# idf_recursive_relation {{{
idf_recursive_relation <- function(
    idf_env,
    init_ref,
    init_dep,
    max_dep,
    col_ref,
    col_rev,
    include = NULL,
    class_ref = c("both", "none", "all"),
    match_all = FALSE,
    cache = NULL
) {
    class_ref <- match.arg(class_ref)
    both <- identical(class_ref, "both")
    col_val <- if (substring(col_ref, 1L, 3L) == "src") {
        "src_value_id"
    } else {
        "value_id"
    }

    if (both) {
        init_ref <- idf_filter_both_class_ref(
            init_ref,
            idf_env,
            col_rev,
            col_val,
            cache = cache
        )
    }

    parent <- .subset2(init_ref, col_rev)
    del <- list()
    dep <- init_dep

    layers <- list(init_ref)
    cur_ref <- init_ref
    has_any_ref <- nrow(idf_env$reference) > 0L &&
        (is.null(include) || length(include) > 0L)

    while (dep < max_dep && nrow(cur_ref)) {
        if (!match_all && !is.null(include)) {
            hit_inc <- .subset2(cur_ref, col_ref) %iin% include
            skip <- if (length(hit_inc)) {
                collapse::funique(.subset2(cur_ref, col_rev)[hit_inc])
            } else {
                integer(0L)
            }
            if (length(skip)) {
                drop_cur <- .subset2(cur_ref, col_rev) %iin% skip
                if (length(drop_cur)) {
                    keep_c <- rep.int(TRUE, nrow(cur_ref))
                    keep_c[drop_cur] <- FALSE
                    cur_ref <- collapse::ss(
                        cur_ref,
                        collapse::whichv(keep_c, TRUE),
                        check = FALSE
                    )
                }

                if (dep == 0L) {
                    ref0 <- layers[[1L]]
                    ref_in_skip <- .subset2(ref0, col_rev) %iin% skip
                    if (length(ref_in_skip)) {
                        ref_in_inc <- .subset2(ref0, col_ref)[ref_in_skip] %iin%
                            include
                        drop_ref <- if (length(ref_in_inc)) {
                            ref_in_skip[-ref_in_inc]
                        } else {
                            ref_in_skip
                        }
                        if (length(drop_ref)) {
                            keep_r <- rep.int(TRUE, nrow(ref0))
                            keep_r[drop_ref] <- FALSE
                            layers[[1L]] <- collapse::ss(
                                ref0,
                                collapse::whichv(keep_r, TRUE),
                                check = FALSE
                            )
                        }
                    }
                }
            }
        }
        if (!nrow(cur_ref)) {
            break
        }

        if (has_any_ref) {
            next_ids <- collapse::funique(.subset2(cur_ref, col_ref))
            new_ref <- idf_ref_slice(
                idf_env,
                next_ids,
                by = col_rev,
                nomatch = 0L,
                cache = cache
            )
            if (identical(class_ref, "none") && nrow(new_ref)) {
                keep_nr <- collapse::whichv(
                    .subset2(new_ref, "src_enum"),
                    IDDFIELD_SOURCE$class,
                    invert = TRUE
                )
                if (length(keep_nr) < nrow(new_ref)) {
                    new_ref <- collapse::ss(new_ref, keep_nr, check = FALSE)
                }
            } else if (both) {
                new_ref <- idf_filter_both_class_ref(
                    new_ref,
                    idf_env,
                    col_rev,
                    col_val,
                    cache = cache
                )
            }
        } else {
            new_ref <- collapse::ss(
                idf_env$reference,
                integer(0L),
                check = FALSE
            )
        }

        if (!is.null(include)) {
            del[[length(del) + 1L]] <- setattr(
                setdiff(
                    .subset2(cur_ref, col_ref),
                    c(include, .subset2(new_ref, col_rev))
                ),
                "dep",
                dep
            )
        }

        cur_ref <- new_ref
        dep <- dep + 1L
        if (nrow(cur_ref)) {
            set(cur_ref, NULL, "dep", dep)
            layers[[length(layers) + 1L]] <- cur_ref
        } else {
            set(cur_ref, NULL, "dep", integer(0L))
        }

        if (nrow(cur_ref) && length(parent)) {
            drop_self <- .subset2(cur_ref, col_ref) %iin% parent
            if (length(drop_self)) {
                keep_s <- rep.int(TRUE, nrow(cur_ref))
                keep_s[drop_self] <- FALSE
                cur_ref <- collapse::ss(
                    cur_ref,
                    collapse::whichv(keep_s, TRUE),
                    check = FALSE
                )
            }
        }
    }

    if (!is.null(include)) {
        if (length(layers) == 1L && !nrow(layers[[1L]])) {
            return(layers[[1L]])
        }
        return(del_recursive_relation(layers, del, include, col_ref, col_rev))
    }

    if (length(layers) == 1L) layers[[1L]] else rbindlist(layers)
}
# }}}
# add_idf_relation_format_cols {{{
add_idf_relation_format_cols <- function(idd_env, idf_env, ref) {
    idf_cache <- get_idf_cache(idf_env)
    idd_cache <- get_idd_cache(idd_env)
    obj_dt <- idf_env$object
    val_dt <- idf_env$value
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field

    n_ref <- nrow(ref)
    oids <- .subset2(ref, "object_id")
    src_oids <- .subset2(ref, "src_object_id")
    vids <- .subset2(ref, "value_id")
    src_vids <- .subset2(ref, "src_value_id")

    m_obj <- idf_object_rows(idf_env, oids, cache = idf_cache)
    m_src_obj <- idf_object_rows(idf_env, src_oids, cache = idf_cache)

    # Batch value_id & src_value_id lookup into a single pass
    if (n_ref) {
        m_all_val <- idf_value_id_rows(
            idf_env,
            c(vids, src_vids),
            cache = idf_cache
        )
        m_val <- m_all_val[seq_len(n_ref)]
        m_src_val <- m_all_val[seq.int(n_ref + 1L, 2L * n_ref)]
    } else {
        m_val <- integer(0L)
        m_src_val <- integer(0L)
    }

    cid <- .subset2(obj_dt, "class_id")[m_obj]
    src_cid <- .subset2(obj_dt, "class_id")[m_src_obj]
    fid <- .subset2(val_dt, "field_id")[m_val]
    src_fid <- .subset2(val_dt, "field_id")[m_src_val]

    c_rows <- idd_class_id_rows(idd_cache, cls_dt, cid)
    src_c_rows <- idd_class_id_rows(idd_cache, cls_dt, src_cid)
    f_rows <- idd_field_id_rows(idd_cache, fld_dt, fid)
    src_f_rows <- idd_field_id_rows(idd_cache, fld_dt, src_fid)

    set(
        ref,
        NULL,
        c(
            "class_id",
            "class_name",
            "object_name",
            "field_id",
            "field_index",
            "field_name",
            "value_chr",
            "value_num",
            "type_enum",
            "src_class_id",
            "src_class_name",
            "src_object_name",
            "src_field_id",
            "src_field_index",
            "src_field_name",
            "src_value_chr",
            "src_value_num",
            "src_type_enum"
        ),
        list(
            cid,
            .subset2(cls_dt, "class_name")[c_rows],
            .subset2(obj_dt, "object_name")[m_obj],
            fid,
            .subset2(fld_dt, "field_index")[f_rows],
            .subset2(fld_dt, "field_name")[f_rows],
            .subset2(val_dt, "value_chr")[m_val],
            .subset2(val_dt, "value_num")[m_val],
            .subset2(fld_dt, "type_enum")[f_rows],
            src_cid,
            .subset2(cls_dt, "class_name")[src_c_rows],
            .subset2(obj_dt, "object_name")[m_src_obj],
            src_fid,
            .subset2(fld_dt, "field_index")[src_f_rows],
            .subset2(fld_dt, "field_name")[src_f_rows],
            .subset2(val_dt, "value_chr")[m_src_val],
            .subset2(val_dt, "value_num")[m_src_val],
            .subset2(fld_dt, "type_enum")[src_f_rows]
        )
    )

    setcolorder(
        ref,
        c(
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "field_id",
            "field_index",
            "field_name",
            "value_id",
            "value_chr",
            "value_num",
            "type_enum",
            "src_class_id",
            "src_class_name",
            "src_object_id",
            "src_object_name",
            "src_field_id",
            "src_field_index",
            "src_field_name",
            "src_value_id",
            "src_value_chr",
            "src_value_num",
            "src_type_enum",
            "src_enum",
            "dep"
        )
    )

    ref
}
# }}}

# NODES
# get_idd_node_class_ids {{{
get_idd_node_class_ids <- function(idd_env, cache = get_idd_cache(idd_env)) {
    nc <- cache$node_class_ids
    if (!is.null(nc)) {
        return(nc)
    }
    fld_dt <- idd_env$field
    idx <- collapse::whichv(.subset2(fld_dt, "type_enum"), IDDFIELD_TYPE$node)
    nc <- if (length(idx)) {
        collapse::funique(.subset2(fld_dt, "class_id")[idx])
    } else {
        integer(0L)
    }
    cache$node_class_ids <- nc
    if (is.environment(idd_env)) {
        idd_env$.idd_cache <- cache
    }
    nc
}
# }}}
# get_idf_node_relation {{{
#' Extract node relations
#'
#' @inheritParams get_idf_relation
#'
#' @return A data.table.
#'
#' @keywords internal
#' @export
get_idf_node_relation <- function(
    idd_env,
    idf_env,
    object_id = NULL,
    value_id = NULL,
    object = NULL,
    class = NULL,
    group = NULL,
    name = FALSE,
    keep_all = FALSE,
    depth = 0L
) {
    assert(
        check_integerish(object_id, any.missing = FALSE, null.ok = TRUE),
        check_integerish(value_id, any.missing = FALSE, null.ok = TRUE)
    )
    assert_count(depth, null.ok = TRUE)
    if (is.null(depth)) {
        depth <- Inf
    }

    idf_cache <- get_idf_cache(idf_env)
    idd_cache <- get_idd_cache(idd_env)
    obj_dt <- idf_env$object
    val_dt <- idf_env$value
    fld_dt <- idd_env$field

    # resolve start point before scanning node values
    if (is.null(value_id)) {
        if (is.null(object_id)) {
            abort(
                "A start point is needed for searching for node relation. Either 'object_id' or 'value_id' should not be NULL."
            )
        } else {
            id <- object_id
        }
        col_on <- "object_id"
    } else {
        if (is.null(object_id)) {
            id <- value_id
        } else {
            assert_same_len(object_id, value_id)
            obj_id <- object_id
            val_id <- value_id

            sub_val <- idf_value_slice(
                idf_env,
                collapse::funique(obj_id),
                nomatch = 0L,
                cache = idf_cache
            )
            id <- sub_val[
                J(obj_id, val_id),
                on = c("object_id", "value_id"),
                value_id
            ]
        }
        col_on <- "value_id"
    }

    # O(1) short-circuit when none of the queried start objects/values belong
    # to a node-bearing class (avoids scanning all 84k+ rows of idf_env$value)
    node_cids <- get_idd_node_class_ids(idd_env, cache = idd_cache)
    has_node_candidate <- FALSE
    if (length(node_cids) && length(id)) {
        if (col_on == "object_id") {
            o_rows <- idf_object_rows(idf_env, id, cache = idf_cache)
            ok_o <- collapse::whichNA(o_rows, invert = TRUE)
            if (length(ok_o)) {
                has_node_candidate <- length(
                    .subset2(obj_dt, "class_id")[o_rows[ok_o]] %iin% node_cids
                ) >
                    0L
            }
        } else {
            v_rows <- idf_value_id_rows(idf_env, id, cache = idf_cache)
            ok_v <- collapse::whichNA(v_rows, invert = TRUE)
            if (length(ok_v)) {
                f_r <- idd_field_id_rows(
                    idd_cache,
                    fld_dt,
                    .subset2(val_dt, "field_id")[v_rows[ok_v]]
                )
                has_node_candidate <- any(
                    .subset2(fld_dt, "type_enum")[f_r] == IDDFIELD_TYPE$node &
                        !is.na(.subset2(val_dt, "value_chr")[v_rows[ok_v]])
                )
            }
        }
    }

    if (keep_all) {
        if (col_on == "object_id") {
            v_sub <- idf_value_slice(
                idf_env,
                id,
                nomatch = NA,
                cache = idf_cache
            )
            val <- data.table(
                value_id = .subset2(v_sub, "value_id"),
                object_id = .subset2(v_sub, "object_id")
            )
        } else {
            m_v <- idf_value_id_rows(idf_env, id)
            val <- data.table(
                value_id = as.integer(id),
                object_id = .subset2(val_dt, "object_id")[m_v]
            )
        }
    }

    if (!has_node_candidate) {
        # validate optional target filters so invalid args still error identically
        if (!is.null(group)) {
            get_idd_group_index(idd_env, group)
        }
        if (!is.null(class)) {
            get_idd_class(idd_env, class)
        }
        if (!is.null(object)) {
            get_idf_object(idd_env, idf_env, object = object)
        }

        ref <- data.table(
            object_id = integer(),
            value_id = integer(),
            src_object_id = integer(),
            src_value_id = integer(),
            src_enum = integer(),
            dep = integer()
        )
        setcolorder(ref, names(idf_env$reference))
        if (keep_all) {
            ref <- combine_input_and_relation(val, ref, "idf", "ref_by")
        }
        if (!name) {
            return(ref)
        }
        ref <- add_idf_relation_format_cols(idd_env, idf_env, ref)
        setattr(ref, "class", c("IdfRelationNode", class(ref)))
        return(ref)
    }

    # extract node data strictly from objects in node-bearing classes (read-only)
    node_obj_rows <- .subset2(obj_dt, "class_id") %iin% node_cids
    if (length(node_obj_rows)) {
        node_oids <- .subset2(obj_dt, "object_id")[node_obj_rows]
        node_vrows <- idf_value_rows(
            idf_env,
            node_oids,
            order = "table",
            cache = idf_cache
        )
        if (length(node_vrows)) {
            f_rows <- idd_field_id_rows(
                idd_cache,
                fld_dt,
                .subset2(val_dt, "field_id")[node_vrows]
            )
            is_node <- .subset2(fld_dt, "type_enum")[f_rows] ==
                IDDFIELD_TYPE$node
            v_chr_sub <- .subset2(val_dt, "value_chr")[node_vrows]
            keep_rel <- collapse::whichv(is_node & !is.na(v_chr_sub), TRUE)
            node_rows <- node_vrows[keep_rel]
            all_nodes <- data.table(
                object_id = .subset2(val_dt, "object_id")[node_rows],
                value_id = .subset2(val_dt, "value_id")[node_rows],
                value_chr = stri_trans_tolower(v_chr_sub[keep_rel])
            )
        } else {
            all_nodes <- data.table(
                object_id = integer(),
                value_id = integer(),
                value_chr = character()
            )
        }
    } else {
        all_nodes <- data.table(
            object_id = integer(),
            value_id = integer(),
            value_chr = character()
        )
    }

    # init depth
    dep <- 0L

    cur_nodes <- all_nodes[J(id), on = col_on, nomatch = NULL]
    setnames(
        cur_nodes,
        c("object_id", "value_id"),
        c("src_object_id", "src_value_id")
    )
    # excluding already matched nodes
    all_nodes <- all_nodes[!J(cur_nodes$src_value_id), on = "value_id"]
    cur_nodes <- all_nodes[cur_nodes, on = "value_chr"]
    set(cur_nodes, NULL, "dep", dep)

    col_ref <- "object_id"
    col_rev <- "src_object_id"

    # restrict searching reference ranges
    # NOTE: should do this depending on depth value
    # This makes it possible to find recursive relations, e.g. how is the
    # one AirLoopHVAC related to an Schedule:Compact object?
    cls_id <- NULL
    if (!is.null(group)) {
        grp_id <- get_idd_group_index(idd_env, group)
        cls_id <- idd_env$class$class_id[idd_env$class$group_id %iin% grp_id]
    }
    if (!is.null(class)) {
        cls_id <- unique(c(cls_id, get_idd_class(idd_env, class)$class_id))
    }
    obj_id <- NULL
    if (!is.null(cls_id)) {
        obj_id <- .subset2(idf_env$object, "object_id")[
            .subset2(idf_env$object, "class_id") %iin% cls_id
        ]
    }
    if (!is.null(object)) {
        obj_id <- unique(c(
            obj_id,
            get_idf_object(idd_env, idf_env, object = object)$object_id
        ))
    }
    if (depth == 0L && !is.null(obj_id)) {
        cur_nodes <- cur_nodes[J(obj_id), on = col_ref, nomatch = 0L]
    }

    # no matched objects found for specified classes or groups
    if (!is.null(obj_id) && !length(obj_id)) {
        all_nodes <- all_nodes[0L]
        cur_nodes <- cur_nodes[0L]
    }

    # store classes or objects needed to be removed later
    del <- list()

    # parent class or object
    parent <- cur_nodes[[col_rev]]

    layers <- list(cur_nodes)
    # for node should reduce one level
    while (dep < (depth - 1L) && nrow(cur_nodes)) {
        # skip if specified classes/objects are matched
        if (length(obj_id)) {
            skip <- cur_nodes[
                J(obj_id),
                on = col_ref,
                .SD,
                .SDcols = col_rev,
                nomatch = 0L
            ][[1L]]
            if (length(skip)) {
                cur_nodes <- cur_nodes[!J(skip), on = col_rev]
            }
        }
        # if all are matched, stop
        if (!nrow(cur_nodes)) {
            break
        }

        # excluding already matched values
        all_nodes <- all_nodes[!J(cur_nodes$value_id), on = "value_id"]
        # match new nodes
        new_nodes <- all_nodes[
            J(unique(cur_nodes$object_id)),
            on = col_ref,
            nomatch = NULL
        ]
        # excluding already matched objects
        all_nodes <- all_nodes[!J(new_nodes$value_id), on = "value_id"]
        setnames(
            new_nodes,
            c("object_id", "value_id"),
            c("src_object_id", "src_value_id")
        )
        new_nodes <- all_nodes[new_nodes, on = "value_chr", nomatch = NULL]

        # get objects that do not going any deeper
        # those objects should be removed
        if (length(obj_id)) {
            del[[length(del) + 1L]] <- setattr(
                setdiff(cur_nodes[[col_ref]], c(obj_id, new_nodes[[col_rev]])),
                "dep",
                dep
            )
        }

        cur_nodes <- new_nodes

        # add depth
        dep <- dep + 1L
        # set depth value
        if (nrow(cur_nodes)) {
            set(cur_nodes, NULL, "dep", dep)
            layers[[length(layers) + 1L]] <- cur_nodes
        } else {
            set(cur_nodes, NULL, "dep", integer(0L))
        }

        # remove self reference
        cur_nodes <- cur_nodes[!J(parent), on = col_ref]
    }

    # should search backwards to only include paths related to specified
    # classes/objects
    if (length(obj_id) && (length(layers) > 1L || nrow(layers[[1L]]))) {
        ref <- del_recursive_relation(
            layers,
            del,
            obj_id,
            "object_id",
            "src_object_id"
        )
    } else {
        ref <- if (length(layers) == 1L) layers[[1L]] else rbindlist(layers)
    }

    set(ref, NULL, "value_chr", NULL)
    set(ref, NULL, "src_enum", IDDFIELD_SOURCE$field)
    setcolorder(ref, names(idf_env$reference))

    # keep all input
    if (keep_all) {
        ref <- combine_input_and_relation(val, ref, "idf", "ref_by")
    }

    if (!name) {
        return(ref)
    }

    ref <- add_idf_relation_format_cols(idd_env, idf_env, ref)
    setattr(ref, "class", c("IdfRelationNode", class(ref)))
    ref
}
# }}}

# IDF Editor Integration
# read_idfeditor_copy {{{
#' Parse objects from IDF Editor
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param version The version of IDF file open by IDF Editor, e.g. `"8.6"`,
#'        `"8.8.0"`. If `NULL`, assume that the file has the same
#'        version as current `Idf` object. Default: `NULL`.
#' @param in_ip Set to `TRUE` if the IDF file is open with `Inch-Pound`
#'        view option toggled. Numeric values will automatically
#'        converted to SI units if necessary. Default: `FALSE`.
#'
#' @note
#' References in the input is not parsed and `reference` in the returned list is
#' always a zero-row table.
#'
#' @return The copied object data from IDF Editor in a named list of 3
#' [data.table::data.table()]s, i.e. `object`, `value` and `reference`.
#'
#' @keywords internal
#' @export
read_idfeditor_copy <- function(
    idd_env,
    idf_env,
    version = NULL,
    in_ip = FALSE
) {
    # nocov start
    if (!is_windows()) {
        abort(
            "Currently 'read_idfeditor_copy()' can only work on Windows platform."
        )
    }

    text <- readLines("clipboard", warn = FALSE)

    if (length(text) != 1L || !stringi::stri_startswith_fixed(text, "IDF,")) {
        abort("Failed to find contents copied from IDF Editor.")
    }
    text <- stringi::stri_replace_all_regex(
        stri_sub(text, 5L),
        "([,;])",
        "$1\n"
    )

    if (isTRUE(in_ip)) {
        text <- paste0("!-Option SortedOrder ViewInIPunits\n", text)
    }

    if (is.null(version)) {
        version <- get_idf_value(idd_env, idf_env, "Version")$value_chr
    }

    # ignore the warning of using given IDD
    parsed <- withCallingHandlers(
        parse_idf_file(text, idd = version, ref = FALSE),
        eplusr_warning = function(w) invokeRestart("muffleWarning")
    )

    # add class name
    add_class_name(idd_env, parsed$object)
    # add class id and field index
    add_joined_cols(
        parsed$object,
        parsed$value,
        "object_id",
        c("class_id", "class_name")
    )
    add_field_property(idd_env, parsed$value, c("field_index", "field_name"))

    # remove version object
    obj_ver <- parsed$object[class_name == "Version", object_id]
    parsed$object <- parsed$object[!J(obj_ver), on = "object_id"]
    parsed$value <- parsed$value[!J(obj_ver), on = "object_id"]

    # add rleid for validation and message printing
    add_rleid(parsed$object)
    add_joined_cols(
        parsed$object,
        parsed$value,
        "object_id",
        c("rleid", "object_name")
    )

    # remove empty fields
    parsed$value <- remove_empty_fields(idd_env, idf_env, parsed$value)

    setcolorder(
        parsed$object,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "object_name_lower",
            "comment"
        )
    )
    setcolorder(
        parsed$value,
        c(
            "rleid",
            "class_id",
            "class_name",
            "object_id",
            "object_name",
            "field_id",
            "field_index",
            "field_name",
            "value_id",
            "value_chr"
        )
    )

    parsed
} # nocov end
# }}}

# TABLE
# get_idf_table {{{
#' Extract value data in a data.table
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param class An integer vector of valid class indexes or a character vector
#'        of valid class names. Default: `NULL`.
#' @param object An integer vector of valid object IDs or a character vector
#'        of valid object names. Default: `NULL`.
#' @param string_value If `TRUE`, all field values are returned as
#'        character. If `FALSE`, `value` column in returned
#'        [data.table][data.table::data.table()] is a list column with
#'        each value stored as corresponding type. Note that if the
#'        value of numeric field is set to `"Autosize"` or
#'        `"Autocalculate"`, it is left as it is, leaving the returned
#'        type being a string instead of a number. Default: `TRUE`.
#' @param unit Only applicable when `string_value` is `FALSE`. If
#'        `TRUE`, values of numeric fields are assigned with units using
#'        [units::set_units()] if applicable. This requires the suggested package
#'        `units`. Default: `FALSE`.
#' @param wide Only applicable if target objects belong to a same class.
#'        If `TRUE`, a wide table will be returned, i.e. first three
#'        columns are always `id`, `name` and `class`, and then every
#'        field in a separate column. Note that this requires all
#'        objects specified must from the same class.
#'        Default: `FALSE`.
#' @param align If `TRUE`, all objects in the same class will have the
#'        same field number. The number of fields is the same as the
#'        object that have the most fields among objects specified.
#'        Default: `FALSE`.
#' @param all If `TRUE`, all available fields defined in IDD for the
#'        class that objects belong to will be returned. Default:
#'        `FALSE`.
#' @param group_ext Should be one of `"none"`, `"group"` or `"index"`.
#'        If not `"none"`, `value` column in returned
#'        [data.table::data.table()] will be converted into a list.
#'        If `"group"`, values from extensible fields will be grouped by the
#'        extensible group they belong to. For example, coordinate
#'        values of each vertex in class `BuildingSurface:Detailed` will
#'        be put into a list. If `"index"`, values from extensible fields
#'        will be grouped by the extensible field indice they belong to.
#'        For example, coordinate values of all x coordinates will be
#'        put into a list. If `"none"`, nothing special will be done.
#'        Default: `"none"`.
#' @param force If `TRUE`, `wide` can be `TRUE` even though there are
#'        multiple classes in input. This can result in a data.table
#'        with lots of columns. But may be useful when you know that
#'        target classes have the exact same fields, e.g.
#'        `Ceiling:Adiabatic` and `Floor:Adiabatic`. Default: `FALSE`.
#' @param init If `TRUE`, a table for new object input will be returned
#'        with all values filled with defaults. In this case, `object`
#'        input will be ignored. The `id` column will be filled with
#'        possible new object IDs. Default: `FALSE`.
#'
#' @return A [data.table][data.table::data.table()] with 6 columns (if
#' `wide` is `FALSE`) or at least 5 columns (if `wide` is `TRUE`).
#'
#' When `wide` is `FALSE`, the 5 columns are:
#'
#' * `id`: Integer type. Object IDs.
#' * `name`: Character type. Object names.
#' * `class`: Character type. Current class name.
#' * `index`: Integer type. Field indexes.
#' * `field`: Character type. Field names.
#' * `value`: Character type if `string_value` is `TRUE` or list type if
#'   `string_value` is `FALSE` or `group_ext` is not `"none"`. Field values.
#'
#' @keywords internal
#' @export
get_idf_table <- function(
    idd_env,
    idf_env,
    class = NULL,
    object = NULL,
    string_value = TRUE,
    unit = FALSE,
    wide = FALSE,
    align = FALSE,
    all = FALSE,
    group_ext = c("none", "group", "index"),
    force = FALSE,
    init = FALSE,
    dt_order = NULL
) {
    group_ext <- match.arg(group_ext)

    req_prop <- character(0L)
    if (!string_value) {
        req_prop <- c("units", "ip_units", "type_enum")
    }
    if (group_ext != "none") {
        req_prop <- c(req_prop, "extensible_group")
    }
    prop_arg <- if (length(req_prop)) req_prop else NULL

    cols <- c(
        "object_id",
        "object_name",
        "class_name",
        "field_index",
        "field_name",
        req_prop,
        "value_chr",
        if (!string_value) "value_num"
    )

    if (init) {
        if (!is.null(object)) {
            warn("'object' is ignored when 'init' is set to 'TRUE'.")
        }

        val <- init_idf_value(
            idd_env,
            idf_env,
            class,
            complete = TRUE,
            all = all,
            id = TRUE,
            property = prop_arg
        )

        # assign new object id
        set(val, NULL, "object_id", val$rleid + max(idf_env$object$object_id))
    } else {
        val <- get_idf_value(
            idd_env,
            idf_env,
            class = class,
            object = object,
            property = prop_arg,
            align = align,
            complete = TRUE,
            all = all,
            ignore_case = TRUE
        )
        drop_cols <- setdiff(names(val), c("rleid", cols))
        if (length(drop_cols)) {
            set(val, NULL, drop_cols, NULL)
        }

        if (is.null(object) && !is.null(dt_order) && nrow(val)) {
            add_idf_object_rank(val, dt_order)
            if (is.null(class)) {
                setorderv(val, c("object_rank", "object_id", "field_index"))
            } else {
                setorderv(
                    val,
                    c("rleid", "object_rank", "object_id", "field_index")
                )
            }
            set(val, NULL, "rleid", rleid(.subset2(val, "object_id")))
            set(val, NULL, "object_rank", NULL)
        }
    }

    if (wide && length(cls <- unique(val$class_name)) != 1L && !force) {
        if (length(cls) <= 5L) {
            cls <- collapse_chr(cls)
        } else {
            cls <- paste0(c(surround(cls[1:5]), "..."), collapse = ", ")
        }
        abort(paste0(
            "Target objects should belong to a same class when 'wide' is TRUE. ",
            "Multiple classes found: ",
            cls,
            "."
        ))
    }

    setnames(
        val,
        c(
            "object_id",
            "object_name",
            "class_name",
            "field_index",
            "field_name"
        ),
        c("id", "name", "class", "index", "field")
    )

    if (string_value) {
        del_sv <- intersect(
            c("units", "ip_units", "type_enum", "value_num"),
            names(val)
        )
        if (length(del_sv)) {
            set(val, NULL, del_sv, NULL)
        }
        setnames(val, "value_chr", "value")

        if (wide && group_ext == "none") {
            if (!nrow(val)) {
                return(data.table(
                    id = integer(),
                    name = character(),
                    class = character()
                ))
            }

            g_row <- collapse::GRP(
                list(.subset2(val, "rleid"), .subset2(val, "id")),
                sort = TRUE,
                return.groups = TRUE
            )
            n_rows <- g_row$N.groups
            row_starts <- g_row$group.starts
            row_idx <- g_row$group.id

            col_names <- collapse::funique(.subset2(val, "field"))
            n_cols <- length(col_names)
            col_id <- collapse::fmatch(.subset2(val, "field"), col_names)

            if (!collapse::any_duplicated(list(row_idx, col_id))) {
                v_val <- .subset2(val, "value")
                g_col <- collapse::GRP(
                    col_id,
                    sort = TRUE,
                    return.groups = FALSE
                )
                col_groups <- collapse::gsplit(seq_len(nrow(val)), g_col)

                res_list <- vector("list", 3L + n_cols)
                res_list[[1L]] <- .subset2(val, "id")[row_starts]
                res_list[[2L]] <- .subset2(val, "name")[row_starts]
                res_list[[3L]] <- .subset2(val, "class")[row_starts]

                for (j in seq_len(n_cols)) {
                    idx <- col_groups[[j]]
                    out_col <- rep.int(NA_character_, n_rows)
                    out_col[row_idx[idx]] <- v_val[idx]
                    res_list[[3L + j]] <- out_col
                }

                setattr(res_list, "names", c("id", "name", "class", col_names))
                setDT(res_list)
                return(res_list[])
            }
        }
    } else if (wide && group_ext == "none") {
        # Direct column-typed wide pivot avoiding 84k-element list-column intermediates
        if (!nrow(val)) {
            return(data.table(
                id = integer(),
                name = character(),
                class = character()
            ))
        }

        g_row <- collapse::GRP(
            list(.subset2(val, "rleid"), .subset2(val, "id")),
            sort = TRUE,
            return.groups = TRUE
        )
        n_rows <- g_row$N.groups
        row_starts <- g_row$group.starts
        row_idx <- g_row$group.id

        col_names <- collapse::funique(.subset2(val, "field"))
        n_cols <- length(col_names)
        col_id <- collapse::fmatch(.subset2(val, "field"), col_names)

        if (!collapse::any_duplicated(list(row_idx, col_id))) {
            v_chr <- .subset2(val, "value_chr")
            v_num <- .subset2(val, "value_num")
            t_enum <- .subset2(val, "type_enum")

            is_num_type <- t_enum <= IDDFIELD_TYPE$real
            is_auto <- logical(length(v_chr))
            num_type_idx <- collapse::whichv(is_num_type, TRUE)
            if (length(num_type_idx)) {
                vc_num <- v_chr[num_type_idx]
                non_na_c <- collapse::whichNA(vc_num, invert = TRUE)
                if (length(non_na_c)) {
                    low_c <- stri_trans_tolower(vc_num[non_na_c])
                    auto_hit <- low_c %chin% c("autosize", "autocalculate")
                    if (any(auto_hit)) {
                        is_auto[num_type_idx[non_na_c[auto_hit]]] <- TRUE
                    }
                }
            }
            is_num_val <- is_num_type & !is_auto

            # Preserve exact integer truncation warning semantics & field ordering
            int_rows <- collapse::whichv(
                is_num_val & (t_enum == IDDFIELD_TYPE$integer) & !is.na(v_num),
                TRUE
            )
            if (length(int_rows)) {
                int_coerced <- as.integer(v_num[int_rows])
                trunc_rel <- collapse::whichv(
                    int_coerced != v_num[int_rows],
                    TRUE
                )
                if (length(trunc_rel)) {
                    trunc_rows <- int_rows[trunc_rel]
                    warn(
                        paste0(
                            "Truncated error introduced when converting value of field ",
                            collapse_chr(.subset2(val, "field")[trunc_rows]),
                            " to integer. This often indicates that integer fields have ",
                            "decimal numbers. Please see '$validate()' for details."
                        ),
                        "warning_value_int_trunc"
                    )
                }
            }

            u_vec <- NULL
            u_prefix <- NULL
            u_std_tbl <- NULL
            u_in_tbl <- NULL
            if (unit) {
                if (in_ip_mode()) {
                    u_prefix <- "ip"
                    u_vec <- .subset2(val, "ip_units")
                } else {
                    u_prefix <- "si"
                    u_vec <- .subset2(val, "units")
                }
                if (any(!is.na(u_vec) & is_num_val)) {
                    check_units("return values with units")
                    u_in_tbl <- .subset2(
                        FIELD_UNIT_TABLE,
                        paste0(u_prefix, "_name")
                    )
                    u_std_tbl <- .subset2(
                        FIELD_UNIT_TABLE,
                        paste0(u_prefix, "_standard_name")
                    )
                } else {
                    u_vec <- NULL
                }
            }

            g_col <- collapse::GRP(col_id, sort = TRUE, return.groups = FALSE)
            col_groups <- collapse::gsplit(seq_len(nrow(val)), g_col)

            res_list <- vector("list", 3L + n_cols)
            res_list[[1L]] <- .subset2(val, "id")[row_starts]
            res_list[[2L]] <- .subset2(val, "name")[row_starts]
            res_list[[3L]] <- .subset2(val, "class")[row_starts]

            for (j in seq_len(n_cols)) {
                idx <- col_groups[[j]]
                r_pos <- row_idx[idx]
                nv_j <- is_num_val[idx]
                all_num <- all(nv_j)
                any_num <- if (all_num) TRUE else any(nv_j)

                if (!any_num) {
                    out_col <- rep.int(NA_character_, n_rows)
                    out_col[r_pos] <- v_chr[idx]
                } else if (all_num) {
                    te_j <- t_enum[idx]
                    if (all(te_j == IDDFIELD_TYPE$integer)) {
                        out_col <- rep.int(NA_integer_, n_rows)
                        out_col[r_pos] <- as.integer(v_num[idx])
                    } else {
                        out_col <- rep.int(NA_real_, n_rows)
                        v_j <- v_num[idx]
                        is_int_j <- collapse::whichv(
                            te_j == IDDFIELD_TYPE$integer,
                            TRUE
                        )
                        if (length(is_int_j)) {
                            v_j[is_int_j] <- as.double(as.integer(v_j[
                                is_int_j
                            ]))
                        }
                        out_col[r_pos] <- v_j
                    }
                } else {
                    # Mixed character + numeric column (e.g. Autosize + numbers, or force = TRUE)
                    out_col <- rep.int(NA_character_, n_rows)
                    vals_chr <- v_chr[idx]
                    num_rel <- collapse::whichv(nv_j, TRUE)
                    te_n <- t_enum[idx[num_rel]]
                    vn_n <- v_num[idx[num_rel]]
                    is_int_n <- te_n == IDDFIELD_TYPE$integer
                    if (any(is_int_n)) {
                        vals_chr[num_rel[
                            is_int_n
                        ]] <- as.character(as.integer(vn_n[is_int_n]))
                    }
                    if (any(!is_int_n)) {
                        vals_chr[num_rel[!is_int_n]] <- as.character(vn_n[
                            !is_int_n
                        ])
                    }
                    out_col[r_pos] <- vals_chr
                }

                if (!is.null(u_vec)) {
                    r1 <- collapse::whichv(r_pos, 1L)
                    if (length(r1)) {
                        i1 <- idx[r1[1L]]
                        if (is_num_val[i1] && !is.na(u_vec[i1])) {
                            u_std <- u_std_tbl[collapse::fmatch(
                                u_vec[i1],
                                u_in_tbl
                            )]
                            if (is.numeric(out_col)) {
                                out_col <- units::set_units(
                                    out_col,
                                    u_std,
                                    mode = "standard"
                                )
                            } else {
                                u_attr <- attr(
                                    units::set_units(
                                        1,
                                        u_std,
                                        mode = "standard"
                                    ),
                                    "units"
                                )
                                setattr(
                                    setattr(out_col, "units", u_attr),
                                    "class",
                                    "units"
                                )
                            }
                        }
                    }
                }

                res_list[[3L + j]] <- out_col
            }

            setattr(res_list, "names", c("id", "name", "class", col_names))
            setDT(res_list)
            return(res_list[])
        }

        # Fallback if duplicate (rleid, field) keys occur
        lst <- get_value_list(val, unit = unit)
        if (nrow(val) == 1L) {
            set(val, NULL, "value", list(lst))
        } else {
            set(val, NULL, "value", lst)
        }
    } else {
        lst <- get_value_list(val, unit = unit)
        if (nrow(val) == 1L) {
            set(val, NULL, "value", list(lst))
        } else {
            set(val, NULL, "value", lst)
        }
    }

    if (group_ext != "none") {
        non_ext <- val[extensible_group == 0L][, `:=`(value = as.list(value))]

        if (group_ext == "group") {
            ext_dt <- val[extensible_group > 0L]
            if (nrow(ext_dt)) {
                g_obj_ext <- collapse::GRP(
                    list(
                        .subset2(ext_dt, "rleid"),
                        .subset2(ext_dt, "id"),
                        .subset2(ext_dt, "extensible_group")
                    ),
                    sort = FALSE,
                    return.groups = TRUE,
                    return.order = FALSE
                )
                starts_e <- g_obj_ext$group.starts
                sizes_e <- g_obj_ext$group.sizes
                out_cls <- .subset2(ext_dt, "class")[starts_e]
                out_ext <- .subset2(ext_dt, "extensible_group")[starts_e]

                # Cache abbreviate(field, 10) per unique (class, extensible_group, group_size)
                g_lbl <- collapse::GRP(
                    list(out_cls, out_ext, sizes_e),
                    sort = FALSE,
                    return.groups = TRUE,
                    return.order = FALSE
                )
                rep_g <- g_lbl$group.starts
                ext_fld <- .subset2(ext_dt, "field")
                if (!is.unsorted(g_obj_ext$group.id)) {
                    lbls <- vapply(
                        rep_g,
                        function(rg) {
                            paste(
                                abbreviate(
                                    ext_fld[seq.int(
                                        starts_e[[rg]],
                                        length.out = sizes_e[[rg]]
                                    )],
                                    10L
                                ),
                                collapse = "|"
                            )
                        },
                        character(1L),
                        USE.NAMES = FALSE
                    )
                } else {
                    fld_grps <- collapse::gsplit(ext_fld, g_obj_ext)
                    lbls <- vapply(
                        rep_g,
                        function(rg) {
                            paste(
                                abbreviate(fld_grps[[rg]], 10L),
                                collapse = "|"
                            )
                        },
                        character(1L),
                        USE.NAMES = FALSE
                    )
                }

                ext <- list(
                    rleid = .subset2(ext_dt, "rleid")[starts_e],
                    id = .subset2(ext_dt, "id")[starts_e],
                    name = .subset2(ext_dt, "name")[starts_e],
                    class = out_cls,
                    extensible_group = out_ext,
                    index = rep.int(NA_integer_, g_obj_ext$N.groups),
                    field = lbls[g_lbl$group.id],
                    value = collapse::gsplit(
                        .subset2(ext_dt, "value"),
                        g_obj_ext
                    )
                )
                setDT(ext)
            } else {
                ext <- data.table(
                    rleid = integer(),
                    id = integer(),
                    name = character(),
                    class = character(),
                    extensible_group = integer(),
                    index = integer(),
                    field = character(),
                    value = list()
                )
            }
        } else if (group_ext == "index") {
            fun <- if (string_value) {
                function(x) unlist(x, FALSE, FALSE)
            } else {
                function(x) do.call(c, x)
            }
            ext <- val[extensible_group > 0L][,
                extensible_group := data.table::rowid(
                    rleid,
                    id,
                    extensible_group
                )
            ][,
                list(
                    index = NA_integer_,
                    field = field[1L],
                    value = list(fun(value))
                ),
                by = c("rleid", "id", "name", "class", "extensible_group")
            ][,
                `:=`(
                    field = stri_replace_first_regex(
                        field,
                        "(?<=(#|A|N| ))\\d+ ",
                        ""
                    )
                )
            ]
        }

        val <- rbindlist(list(non_ext[, .SD, .SDcols = names(ext)], ext))
        setorderv(val, c("rleid", "id"))
        set(val, NULL, "index", rowidv(val, c("rleid", "id")))

        # store extensible names
        cols_ext <- unique(ext$field)
    }

    if (!wide) {
        keep_cols <- c("id", "name", "class", "index", "field", "value")
        drop_cols <- setdiff(names(val), keep_cols)
        if (length(drop_cols)) {
            set(val, NULL, drop_cols, NULL)
        }
        setcolorder(val, keep_cols)
        return(val[])
    }

    if (string_value) {
        res <- setcolorder(
            dcast(val, rleid + id + name + class ~ field, value.var = "value"),
            c("id", "name", "class", unique(val$field))
        )
        set(res, NULL, "rleid", NULL)[]
    } else {
        val <- setcolorder(
            dcast(
                val,
                rleid + id + name + class ~ field,
                value.var = "value",
                fill = NA
            ),
            c("id", "name", "class", unique(val$field))
        )
        set(val, NULL, "rleid", NULL)

        cols <- setdiff(names(val), c("id", "name", "class"))
        if (group_ext == "none") {
            cols_ext <- character()
        }
        if (!unit) {
            val[,
                c(setdiff(cols, cols_ext)) := lapply(
                    .SD,
                    unlist,
                    recursive = FALSE,
                    use.names = FALSE
                ),
                .SDcols = setdiff(cols, cols_ext)
            ]
        } else {
            # get unit attributes
            unit <- val[,
                lapply(.SD, function(x) list(attr(x[[1]], "units"))),
                .SDcols = cols
            ]

            val[,
                c(setdiff(cols, cols_ext)) := lapply(
                    .SD,
                    unlist,
                    recursive = FALSE,
                    use.names = FALSE
                ),
                .SDcols = setdiff(cols, cols_ext)
            ]

            # only need to handle non-extensible groups
            for (nm in setdiff(names(unit), cols_ext)) {
                if (!is.null(unit[[nm]][[1L]])) {
                    set(
                        val,
                        NULL,
                        nm,
                        setattr(
                            setattr(val[[nm]], "units", unit[[nm]][[1L]]),
                            "class",
                            "units"
                        )
                    )
                }
            }
        }
        val[]
    }
}
# }}}

#' Format Long Table to Standard Input for `Idf$load()` Method
#'
#' `dt_to_load()` takes a [data.table][data.table::data.table()], usually
#' created from [`Idf$to_table()`][Idf] or [`IdfObject$to_table()`][IdfObject]
#' with `wide` being `TRUE`, and format it into a
#' [data.table][data.table::data.table()] in acceptable format for `$load()`
#' method in [Idf] class.
#'
#' @param dt A data.table created using `Idf$to_table()` and
#'        `IdfObject$to_table()`. `dt` should at least contain column `id`
#'        (indicator used to distinguish object definitions), `class` (class
#'        names). If a `name` column exists, it will be preserved.
#' @param string_value If `TRUE`, all value will be coerced into character and
#'        the `value` column of returned [datat.table][data.table::data.table()]
#'        will be character type. If `FALSE`, the original value will be
#'        preserved and the `value` column of returned
#'        [data.table][data.table::data.table()] will be list type.
#'
#' @return
#' A [data.table][data.table::data.table()] with 5 or 6 columns:
#'
#' * `id`: Integer type. Used to distinguish each object definition.
#' * `name`: Character type. Only exists when input `dt` has a `name` column.
#' * `class`: Character type.
#' * `index`: Integer type. Field indices.
#' * `field`: Character type. Field names.
#' * `value`: Character or list type. The value of each field to be added.
#'
#' @examples
#' \dontrun{
#' # read an example distributed with eplusr
#' path_idf <- system.file("extdata/1ZoneUncontrolled.idf", package = "eplusr")
#' idf <- read_idf(path_idf)
#'
#' # extract all material object data and return it as a wide table
#' dt <- idf$to_table(class = "Material", wide = TRUE)
#'
#' dt_to_load(dt)
#' }
#'
#' @export
# dt_to_load {{{
dt_to_load <- function(dt, string_value = TRUE) {
    assert_data_frame(dt)
    assert_names(names(dt), must.include = c("id", "class"))
    assert_flag(string_value)
    has_nm <- has_names(dt, "name")

    dt <- copy(dt)[, rleid := .I]
    id_cols <- if (has_names(dt, "name")) {
        c("rleid", "id", "name", "class")
    } else {
        c("rleid", "id", "class")
    }
    val_cols <- setdiff(names(dt), id_cols)

    if (string_value && length(val_cols)) {
        dt[, c(val_cols) := lapply(.SD, as.character), .SDcols = val_cols]
    } else if (!string_value && length(val_cols)) {
        dt[, c(val_cols) := lapply(.SD, as.list), .SDcols = val_cols]
    }

    dt <- melt.data.table(
        dt,
        id.vars = id_cols,
        variable.name = "field",
        variable.factor = FALSE
    )

    setorderv(dt, "rleid")
    dt[, index := seq.int(.N), by = "rleid"]
    set(dt, NULL, "rleid", NULL)
    setcolorder(dt, c(setdiff(id_cols, "rleid"), "index"))[]
}
# }}}

# STRING
# get_idf_string {{{
get_idf_string <- function(
    idd_env,
    idf_env,
    dt_order = NULL,
    class = NULL,
    object = NULL,
    in_ip = FALSE,
    comment = TRUE,
    header = TRUE,
    format = c("sorted", "new_top", "new_bot"),
    leading = 4L,
    sep_at = 29L,
    flat = TRUE,
    field = TRUE
) {
    format <- match.arg(format)

    # IP - SI conversion
    from <- if (eplusr_option("view_in_ip")) "ip" else "si"
    to <- if (in_ip) "ip" else "si"
    temp_ip <- FALSE
    if (from != to) {
        if (in_ip) {
            temp_ip <- TRUE
        }

        value <- idf_env$value
        idf_env$value <- convert_value_unit(
            idd_env,
            copy(idf_env$value),
            from,
            to
        )
        on.exit(idf_env$value <- value, add = TRUE)
    }

    if (flat) {
        if (any(!is.null(class), !is.null(object))) {
            obj <- get_idf_object(
                idd_env,
                idf_env,
                class,
                object,
                ignore_case = TRUE
            )
            idf_cache <- get_idf_cache(idf_env)
            dt_val <- idf_value_slice(
                idf_env,
                obj$object_id,
                nomatch = NA,
                cache = idf_cache
            )
            obj_rows <- idf_object_rows(
                idf_env,
                obj$object_id,
                cache = idf_cache
            )
            dt_obj <- collapse::ss(
                idf_env$object,
                obj_rows,
                check = anyNA(obj_rows)
            )
        } else {
            dt_val <- idf_env$value
            dt_obj <- idf_env$object
        }

        return(format_idf_lines(
            idd_env,
            dt_obj,
            dt_val,
            dt_order,
            header = header,
            comment = comment,
            save_format = format,
            leading = leading,
            sep_at = sep_at,
            field = field,
            in_ip = temp_ip
        ))
    }

    if (any(!is.null(class), !is.null(object))) {
        obj <- get_idf_object(
            idd_env,
            idf_env,
            class,
            object,
            ignore_case = TRUE
        )
        idf_cache <- get_idf_cache(idf_env)
        fmt <- with_nocolor(with_format_cols(
            idd_env,
            idf_env,
            with_option(
                list(view_in_ip = temp_ip),
                format_idf(
                    idf_value_slice(
                        idf_env,
                        obj$object_id,
                        nomatch = NA,
                        cache = idf_cache
                    ),
                    {
                        obj_rows <- idf_object_rows(
                            idf_env,
                            obj$object_id,
                            cache = idf_cache
                        )
                        collapse::ss(
                            idf_env$object,
                            obj_rows,
                            check = anyNA(obj_rows)
                        )
                    },
                    dt_order,
                    header = header,
                    comment = comment,
                    save_format = format,
                    leading = leading,
                    sep_at = sep_at,
                    field = field
                )
            )
        ))
    } else {
        fmt <- with_nocolor(with_format_cols(
            idd_env,
            idf_env,
            with_option(
                list(view_in_ip = temp_ip),
                format_idf(
                    idf_env$value,
                    idf_env$object,
                    dt_order,
                    header = header,
                    comment = comment,
                    save_format = format,
                    leading = leading,
                    sep_at = sep_at,
                    field = field
                )
            )
        ))
    }

    fmt
}
# }}}

# SAVE
# save_idf {{{
save_idf <- function(
    idd_env,
    idf_env,
    dt_order = NULL,
    path,
    in_ip = FALSE,
    format = c("sorted", "new_top", "new_bot"),
    overwrite = FALSE,
    copy_external = TRUE,
    oldpath = path
) {
    format <- match.arg(format)

    path <- prepare_idf_save_path(path, overwrite = overwrite)

    modified <- resolve_idf_external_link(
        idd_env,
        idf_env,
        oldpath,
        path,
        copy_external
    )

    str <- get_idf_string(
        idd_env,
        idf_env,
        dt_order,
        comment = TRUE,
        header = TRUE,
        format = format
    )

    write_lines(str, path)

    setattr(path, "path_updated", modified)
}
# }}}

# get_python_plugin_search_dirs {{{
# Resolve ordered local directories for PythonPlugin:Instance modules from
# PythonPlugin:SearchPaths (reverse explicit order) and the IDF directory.
get_python_plugin_search_dirs <- function(idd_env, idf_env, base_dir = NULL) {
    add_input <- TRUE
    extra_dirs <- character()

    cid_row <- collapse::fmatch(
        "PythonPlugin:SearchPaths",
        idd_env$class$class_name
    )
    if (!is.na(cid_row)) {
        cid <- idd_env$class$class_id[[cid_row]]
        if (length(collapse::whichv(idf_env$object$class_id, cid))) {
            first_ext <- idd_env$class$first_extensible[[cid_row]]
            if (is.na(first_ext) || first_ext <= 0L) {
                first_ext <- 5L
            }
            sp_val <- get_idf_value(
                idd_env,
                idf_env,
                class = "PythonPlugin:SearchPaths",
                all = FALSE
            )
            if (nrow(sp_val)) {
                inp_rows <- collapse::whichv(sp_val$field_index, 3L)
                if (length(inp_rows)) {
                    inp_vals <- trimws(sp_val$value_chr[inp_rows])
                    add_input <- any(
                        is.na(inp_vals) |
                            !nzchar(inp_vals) |
                            tolower(inp_vals) != "no"
                    )
                }
                p_rows <- collapse::whichv(
                    sp_val$field_index >= first_ext,
                    TRUE
                )
                if (length(p_rows)) {
                    ps <- trimws(sp_val$value_chr[p_rows])
                    extra_dirs <- ps[!is.na(ps) & nzchar(ps)]
                }
            }
        }
    }

    # EnergyPlus inserts each explicit search path at sys.path[0], so later entries win.
    dirs <- character(length(extra_dirs) + 1L)
    n_dirs <- 0L
    for (d in rev(extra_dirs)) {
        d_exp <- path.expand(d)
        n_dirs <- n_dirs + 1L
        dirs[[n_dirs]] <- if (is_abs_path(d_exp) || is.null(base_dir)) {
            d_exp
        } else {
            file.path(base_dir, d_exp)
        }
    }
    if (add_input && !is.null(base_dir)) {
        n_dirs <- n_dirs + 1L
        dirs[[n_dirs]] <- base_dir
    }
    if (n_dirs == 0L) {
        return(character())
    }
    dirs <- normalizePath(dirs[seq_len(n_dirs)], mustWork = FALSE)
    unique(dirs[nzchar(dirs) & dir.exists(dirs)])
}
# }}}
# resolve_python_plugin_module {{{
# Resolve a PythonPlugin:Instance module name to a local .py file across
# search_dirs; return NA_character_ if no local file matches (stdlib guard).
resolve_python_plugin_module <- function(mod, search_dirs) {
    if (is.na(mod) || !nzchar(mod <- trimws(mod)) || !length(search_dirs)) {
        return(NA_character_)
    }

    mod_rel <- gsub(
        ".",
        "/",
        sub("\\.py$", "", mod, ignore.case = TRUE),
        fixed = TRUE
    )
    for (d in search_dirs) {
        full <- file.path(d, paste0(mod_rel, ".py"))
        if (utils::file_test("-f", full)) {
            return(normalizePath(full, mustWork = TRUE))
        }
    }
    NA_character_
}
# }}}
# get_idf_external_deps {{{
get_idf_external_deps <- function(idd_env, idf_env, base_dir = NULL) {
    if (!idf_has_external_dep_class(idd_env, idf_env)) {
        return(data.table())
    }

    idd_cache <- get_idd_cache(idd_env)
    cls_dt <- idd_env$class
    obj_cls_nm <- .subset2(cls_dt, "class_name")[
        idd_class_id_rows(
            idd_cache,
            cls_dt,
            .subset2(idf_env$object, "class_id")
        )
    ]

    # get full path of the base directory
    if (!is.null(base_dir)) {
        base_dir <- normalizePath(base_dir, mustWork = TRUE)

        # restore current working directory
        ori <- getwd()
        on.exit(setwd(ori), add = TRUE)
        setwd(base_dir)
    }

    parts <- list()

    # Standard file-path external dependency classes
    is_py_cls <- IDF_EXTERNAL_DEP_CLASSES == "PythonPlugin:Instance"
    file_cls <- IDF_EXTERNAL_DEP_CLASSES[!is_py_cls]
    file_fld <- IDF_EXTERNAL_DEP_FIELDS[!is_py_cls]
    hit_file <- file_cls %chin% obj_cls_nm
    if (any(hit_file)) {
        val_file <- get_idf_value(
            idd_env,
            idf_env,
            class = file_cls[hit_file],
            field = file_fld[hit_file],
            property = c("units", "ip_units", "type_enum")
        )[!J(NA_character_), on = "value_chr"] # remove empty fields. See #366

        if (nrow(val_file)) {
            paths_f <- normalizePath(val_file$value_chr, mustWork = FALSE)
            set(val_file, NULL, "path", paths_f)
            set(val_file, NULL, "exist", file.exists(paths_f))
            parts[[length(parts) + 1L]] <- val_file
        }
    }

    # PythonPlugin:Instance modules resolved to local .py files
    if ("PythonPlugin:Instance" %chin% obj_cls_nm) {
        val_py <- get_idf_value(
            idd_env,
            idf_env,
            class = "PythonPlugin:Instance",
            field = "Python Module Name",
            property = c("units", "ip_units", "type_enum")
        )[!J(NA_character_), on = "value_chr"]

        if (nrow(val_py)) {
            search_dirs <- get_python_plugin_search_dirs(
                idd_env,
                idf_env,
                base_dir
            )
            py_paths <- vcapply(
                val_py$value_chr,
                resolve_python_plugin_module,
                search_dirs = search_dirs,
                use.names = FALSE
            )
            found <- collapse::whichNA(py_paths, invert = TRUE)
            if (length(found)) {
                val_py <- collapse::ss(val_py, found, check = FALSE)
                set(val_py, NULL, "path", py_paths[found])
                set(val_py, NULL, "exist", rep.int(TRUE, length(found)))
                parts[[length(parts) + 1L]] <- val_py
            }
        }
    }

    if (!length(parts)) {
        return(data.table())
    }
    val <- if (length(parts) == 1L) {
        parts[[1L]]
    } else {
        rbindlist(parts, use.names = TRUE, fill = TRUE)
    }

    if (!any(val$exist)) {
        return(val)
    }

    # HANDLE FMU
    # It is possible that the FMU file list other file dependencies in the
    # resources directory. If this is the case, also copy them
    fmus <- unique(val$path[which(val$exist & file_ext(val$path) == "fmu")])
    if (!length(fmus)) {
        return(val)
    }

    extra <- list()

    for (fmu in fmus) {
        # check if there are any resources directory
        files <- setDT(utils::unzip(fmu, list = TRUE))
        resrc <- files[
            grepl("resources/.+", Name),
            gsub("resources/", "", Name, fixed = TRUE)
        ]
        resrc <- normalizePath(resrc, mustWork = FALSE)

        if (length(resrc) && length(xmls <- resrc[file_ext(resrc) == "xml"])) {
            extra[[fmu]] <- c(
                xmls,
                unlist(lapply(xmls, extract_schema_path_from_xml))
            )
        }
    }

    if (length(extra)) {
        setattr(val, "extra", extra)
    }

    val
}
extract_schema_path_from_xml <- function(xml) {
    l <- read_lines(xml)
    loc_schema <- l[
        stri_detect_fixed(string, "xsi:noNamespaceSchemaLocation="),
        string
    ]
    loc_schema <- stri_match_first_regex(
        loc_schema,
        "xsi:noNamespaceSchemaLocation=\"(.+?)\""
    )[, 2L]

    file_schema <- normalizePath(
        file.path(dirname(xml), loc_schema),
        mustWork = FALSE
    )
    file_schema[file.exists(file_schema)]
}
# }}}
# resolve_idf_external_link {{{
#  auto change full file path in `Schedule:File` and other classes to relative
#  path and copy those files into the same directory of the model
resolve_idf_external_link <- function(idd_env, idf_env, old, new, copy = TRUE) {
    val <- get_idf_external_deps(
        idd_env,
        idf_env,
        if (missing(old)) NULL else dirname(old)
    )

    if (!nrow(val)) {
        return(FALSE)
    }

    # get full path of old and new
    new_dir <- normalizePath(dirname(new), mustWork = FALSE)

    # stop if old file does not exist
    if (any(!val$exist)) {
        m <- paste0(
            "  ",
            unlist(
                format_objects(
                    val,
                    c("class", "object", "value"),
                    brief = FALSE
                )$out
            ),
            collapse = "\n"
        )

        warn(
            paste0("Broken external file link found in IDF:\n\n", m),
            "warning_broken_file_link"
        )
    }

    # check if old dir and new dir is the same
    set(
        val,
        NULL,
        "same_dir",
        normalizePath(dirname(val$path), mustWork = FALSE) == new_dir
    )

    # extra external files for obFMU
    extra <- attr(val, "extra")

    # track basenames already residing directly in new_dir so copied files
    # cannot overwrite an existing in-dir dependency with the same basename
    in_dir_bnames <- tolower(basename(unique(val$path[
        val$exist & val$same_dir
    ])))
    # find files to copy
    val <- val[exist == TRUE & same_dir == FALSE]

    if (!nrow(val)) {
        return(FALSE)
    }

    is_py <- val$class_name == "PythonPlugin:Instance"
    new_vals <- val$value_chr

    # change all paths to full paths (keep PythonPlugin module names intact)
    if (!copy) {
        if (any(!is_py)) {
            std_idx <- collapse::whichv(is_py, FALSE)
            new_vals[std_idx] <- val$path[std_idx]
        }
        # copy external files and change values to relative paths (keep PythonPlugin module names intact)
    } else {
        py_paths <- unique(val$path[is_py])
        py_bnames <- tolower(basename(py_paths))

        # Map each unique standard external file to a collision-free relative
        # destination under new_dir so distinct files sharing a basename (e.g.
        # a/sched.csv and b/sched.csv) never overwrite each other.
        std_idx <- collapse::whichv(is_py, FALSE)
        std_src <- character()
        std_dest <- character()
        if (length(std_idx)) {
            std_paths_all <- val$path[std_idx]
            std_norm_all <- normalizePath(
                std_paths_all,
                winslash = "/",
                mustWork = FALSE
            )
            if (is_windows()) {
                std_norm_all <- tolower(std_norm_all)
            }
            u_pos <- which(!duplicated(std_norm_all))
            std_src <- std_paths_all[u_pos]
            std_norm_u <- std_norm_all[u_pos]

            bnames <- basename(std_src)
            bkeys <- tolower(bnames)
            dup_key <- duplicated(bkeys) |
                duplicated(bkeys, fromLast = TRUE) |
                (bkeys %chin% in_dir_bnames) |
                (bkeys %chin% py_bnames)

            rel_dest <- bnames
            if (any(dup_key)) {
                coll_idx <- which(dup_key)
                base_used <- c(bkeys[!dup_key], in_dir_bnames, py_bnames)
                used_keys <- character(length(base_used) + length(coll_idx))
                n_used <- length(base_used)
                if (n_used) {
                    used_keys[seq_len(n_used)] <- base_used
                }
                for (ci in coll_idx) {
                    bn <- bnames[[ci]]
                    stem <- tools::file_path_sans_ext(bn)
                    ext <- tools::file_ext(bn)
                    suf <- if (nzchar(ext)) paste0(".", ext) else ""
                    k_sub <- 1L
                    cand <- paste0(stem, "_", k_sub, suf)
                    while (tolower(cand) %chin% used_keys[seq_len(n_used)]) {
                        k_sub <- k_sub + 1L
                        cand <- paste0(stem, "_", k_sub, suf)
                    }
                    rel_dest[[ci]] <- cand
                    n_used <- n_used + 1L
                    used_keys[[n_used]] <- tolower(cand)
                }
            }
            std_dest <- normalizePath(
                file.path(new_dir, rel_dest),
                mustWork = FALSE
            )

            m_std <- collapse::fmatch(std_norm_all, std_norm_u)
            new_vals[std_idx] <- rel_dest[m_std]
        }

        extra_src <- unique(unlist(extra, FALSE, FALSE))
        other_src <- unique(c(py_paths, extra_src))
        other_dest <- if (length(other_src)) {
            normalizePath(
                file.path(new_dir, basename(other_src)),
                mustWork = FALSE
            )
        } else {
            character()
        }

        copy_src <- c(std_src, other_src)
        copy_dest <- c(std_dest, other_dest)
        if (length(copy_src)) {
            # Skip self-copy when a dependency already resides at its destination
            src_cmp <- normalizePath(copy_src, winslash = "/", mustWork = FALSE)
            dest_cmp <- normalizePath(
                copy_dest,
                winslash = "/",
                mustWork = FALSE
            )
            if (is_windows()) {
                src_cmp <- tolower(src_cmp)
                dest_cmp <- tolower(dest_cmp)
            }
            need_copy <- which(src_cmp != dest_cmp)
            if (length(need_copy)) {
                c_src <- copy_src[need_copy]
                c_dest <- copy_dest[need_copy]
                run__assert_safe_copy(c_src, c_dest, "external resource")
                c_dirs <- unique(dirname(c_dest))
                miss_d <- c_dirs[!dir.exists(c_dirs)]
                for (d in miss_d) {
                    dir.create(d, recursive = TRUE, showWarnings = FALSE)
                }
                flag <- file.copy(
                    c_src,
                    c_dest,
                    copy.date = TRUE,
                    overwrite = TRUE
                )
                if (any(!flag)) {
                    invld <- val[J(c_src[!flag]), on = "path"]
                    m <- paste0(
                        "  ",
                        unlist(
                            format_objects(
                                invld,
                                c("class", "object", "value"),
                                brief = FALSE
                            )$out
                        ),
                        collapse = "\n"
                    )

                    abort(paste0(
                        "Failed to copy external file into the output directory ",
                        surround(new_dir),
                        ":\n",
                        m,
                        collapse = "\n"
                    ))
                }
            }
        }
    }
    set(val, NULL, "new_value", new_vals)

    # update object value table
    if (all(val$value_chr == val$new_value)) {
        FALSE
    } else {
        idf_state_detach(idf_env, "value", preserve_cache = TRUE)
        m_v <- idf_value_id_rows(idf_env, val$value_id)
        ok_v <- collapse::whichNA(m_v, invert = TRUE)
        if (length(ok_v)) {
            set(idf_env$value, m_v[ok_v], "value_chr", val$new_value[ok_v])
        }
        idf_state_commit(
            idf_env,
            structural = FALSE,
            name_changed = FALSE,
            dirty_oids = collapse::funique(val$object_id)
        )
        TRUE
    }
}
# }}}

# MISC
# assign_new_id {{{
assign_new_id <- function(
    idf_env,
    dt,
    type = c("object", "value"),
    keep = FALSE
) {
    type <- match.arg(type)
    col <- paste0(type, "_id")
    if (!keep) {
        set(dt, NULL, col, new_id(idf_env[[type]], col, nrow(dt)))
    } else {
        dt[is.na(get(col)), `:=`(value_id = new_id(idf_env[[type]], col, .N))]
    }
}
# }}}
# assign_idf_value_default {{{
#' Assign default field values
#'
#' @param idd_env An environment or list contains IDD tables including class,
#'        field, and reference.
#' @param idf_env An environment or list contains IDF tables including object,
#'        value, and reference.
#' @param dt_value A [data.table::data.table()] that contains object value data.
#'
#' @return The updated version of [data.table::data.table()].
#'
#' @keywords internal
#' @export
assign_idf_value_default <- function(idd_env, idf_env, dt_value) {
    if (!has_names(dt_value, "value_chr")) {
        set(dt_value, NULL, "value_chr", NA_character_)
    }
    if (!has_names(dt_value, "value_num")) {
        set(dt_value, NULL, "value_num", NA_real_)
    }

    idx <- if (has_names(dt_value, "defaulted")) {
        collapse::whichv(dt_value$defaulted, TRUE)
    } else {
        collapse::whichNA(dt_value$value_chr)
    }
    if (!length(idx)) {
        return(dt_value)
    }

    if (
        !in_ip_mode() &&
            !has_names(dt_value, "default_chr") &&
            !has_names(dt_value, "default_num")
    ) {
        cache <- get_idd_cache(idd_env)
        fld_dt <- idd_env$field
        fld_rows <- idd_field_id_rows(cache, fld_dt, dt_value$field_id[idx])
        set(dt_value, idx, "value_chr", fld_dt$default_chr[fld_rows])
        set(dt_value, idx, "value_num", fld_dt$default_num[fld_rows])
        return(dt_value)
    }

    cols_add <- setdiff(c("default_chr", "default_num"), names(dt_value))
    if (length(cols_add)) {
        add_field_property(idd_env, dt_value, cols_add)
    }
    if (in_ip_mode()) {
        dt_value <- field_default_to_unit(idd_env, dt_value, "si", "ip")
    }
    set(dt_value, idx, "value_chr", dt_value$default_chr[idx])
    set(dt_value, idx, "value_num", dt_value$default_num[idx])
    if (length(cols_add)) {
        set(dt_value, NULL, cols_add, NULL)
    }

    dt_value
}
# }}}
# order_idf_data {{{
order_idf_data <- function(lst) {
    setorderv(lst$object, "object_id")
    setorderv(lst$value, c("object_id", "field_id"))

    lst
}
# }}}
# add_idf_format_cols {{{
add_idf_format_cols <- function(idd_env, idf_env) {
    idf_state_detach(idf_env, "value")
    # add class_id, class_name and field_index columns
    add_joined_cols(
        idf_env$object,
        idf_env$value,
        "object_id",
        "class_id",
        unique_key = TRUE
    )
    add_class_name(idd_env, idf_env$value)
    add_field_property(
        idd_env,
        idf_env$value,
        c("field_index", "units", "ip_units", "field_name")
    )

    idf_env
}
# }}}
# del_idf_format_cols {{{
del_idf_format_cols <- function(idd_env, idf_env) {
    # del class_id, class_name and field_index columns
    set(
        idf_env$value,
        NULL,
        c(
            "class_id",
            "class_name",
            "field_index",
            "field_name",
            "units",
            "ip_units"
        ),
        NULL
    )

    idf_env
}
# }}}
# with_format_cols {{{
with_format_cols <- function(idd_env, idf_env, ...) {
    add_idf_format_cols(idd_env, idf_env)
    on.exit(del_idf_format_cols(idd_env, idf_env), add = TRUE)
    force(...)
}
# }}}

# vim: set fdm=marker:
