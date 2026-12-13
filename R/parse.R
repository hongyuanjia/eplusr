#' @importFrom cli rule
#' @importFrom checkmate assert_data_table assert_names
#' @importFrom data.table ":=" "%chin%"
#' @importFrom data.table between chmatch data.table dcast.data.table last
#' @importFrom data.table rbindlist rowidv rleid set setattr setcolorder
#' @importFrom data.table setnames setorder setindexv setnafill
#' @importFrom stringi stri_count_charclass stri_count_fixed stri_detect_fixed
#' @importFrom stringi stri_endswith_fixed stri_extract_first_regex stri_isempty
#' @importFrom stringi stri_length stri_locate_first_fixed stri_replace_all_fixed
#' @importFrom stringi stri_startswith_charclass stri_startswith_fixed
#' @importFrom stringi stri_split_charclass stri_split_fixed stri_sub stri_subset_fixed
#' @importFrom stringi stri_trans_tolower stri_trans_toupper stri_trim_both
#' @importFrom stringi stri_trim_left stri_trim_right stri_locate_first_charclass
#' @include impl.R
NULL

# IDD_SLASHKEY {{{
# nocov start
IDD_SLASHKEY <- list(
    class = list(
        flat = c("unique-object", "required-object", "min-fields", "format",
            "extensible"),
        nest = c("memo")
    ),

    field = list(
        flat = c("field", "required-field", "units", "ip-units",
            "unitsbasedonfield", "minimum", "minimum>", "maximum", "maximum<",
            "default", "autosizable", "autocalculatable", "type",
            "external-list", "begin-extensible",
            # EPW specific
            "missing", "exist-minimum", "exist-minimum>", "exist-maximum", "exist-maximum<"
        ),
        nest = c("note", "key", "object-list", "reference", "reference-class-name")
    ),

    type = list(
        lgl = c("unique-object", "required-object", "required-field",
            "unitsbasedonfield", "autosizable", "autocalculatable",
            "begin-extensible", "deprecated", "obsolete", "retaincase"),
        int = c("min-fields", "extensible"),
        dbl = c("minimum", "minimum>", "maximum", "maximum<",
            # EPW specific
            "exist-minimum", "exist-minimum>", "exist-maximum", "exist-maximum<"
        ),
        chr = c("group", "format", "field", "units", "ip-units", "default", "type",
            "external-list", "missing"),
        lst = c("memo", "reference-class-name", "note", "key", "object-list",
            "reference")
    )
)
# nocov end
# }}}

# IDDFIELD_TYPE {{{
# nocov start
IDDFIELD_TYPE <- list(
    integer = 1L, real = 2L, choice = 3L, alpha = 4L,
    object_list = 5L, node = 6L, external_list = 7L
)
# nocov end
# }}}

# IDDFIELD_SOURCE {{{
# nocov start
IDDFIELD_SOURCE <- list(none = 0L, class = 1L, field = 2L, mixed = 3L)
# nocov end
# }}}

# CLASS_COLS {{{
# nocov start
# names of class columns, mainly used for cleaning unuseful columns
CLASS_COLS <- list(
    index = c("class_id", "class_name", "class_name_us", "group_id"),
    property = c("format", "min_fields", "num_fields", "last_required",
        "unique_object", "required_object", "has_name", "memo",
        "num_extensible", "first_extensible", "num_extensible_group"
    )
)
# nocov end
# }}}

# FIELD_COLS {{{
# nocov start
# names of field columns
FIELD_COLS <- list(
    index = c("field_id", "class_id", "field_index", "field_name", "field_name_us"),
    property = c("field_anid", "units", "ip_units", "is_name",
        "required_field", "extensible_group",
        "type_enum", "src_enum", "type",
        "autosizable", "autocalculatable",
        "has_range", "maximum", "minimum", "lower_incbounds", "upper_incbounds",
        "default_chr", "default_num", "choice", "note",
        # EPW specific
        "missing_chr", "missing_num",
        "has_exist", "exist_maximum", "exist_minimum", "exist_lower_incbounds", "exist_upper_incbounds"
    )
)
# nocov end
# }}}

# parse_idd_file {{{
parse_idd_file <- function(path, epw = FALSE, encoding = "unknown") {
    # read idd string, get idd version and build
    idd_dt <- read_lines(path, encoding = encoding)

    idd_version <- get_idd_ver(idd_dt)
    idd_build <- get_idd_build(idd_dt)

    # delete all comment and blank lines
    idd_dt <- clean_idd_lines(idd_dt)

    # type enum
    type_enum <- list(unknown = 0L, slash = 1L, group = 2L, class = 3L, field = 4L, field_last = 5L)

    # idd_dt[slash_key == "exist-minimum>"]
    # separate lines into bodies, slash keys and slash values
    idd_dt <- sep_idd_lines(idd_dt)

    # mark line types
    idd_dt <- mark_idd_lines(idd_dt, type_enum)

    # group table
    dt <- sep_group_table(idd_dt, type_enum)
    dt_group <- dt$group
    idd_dt <- dt$left

    # class table
    dt <- sep_class_table(idd_dt, type_enum)
    dt_class <- dt$class
    idd_dt <- dt$left

    # field table
    dt_field <- get_field_table(idd_dt, type_enum)

    # dcast class and field tables
    # NOTE: "*_id" column should always put first
    dt_class <- dcast_slash(dt_class, "class_id",
        IDD_SLASHKEY$class, c("group_id", "class_name")
    )
    dt_field <- dcast_slash(dt_field, c("field_id", "field_anid"),
        IDD_SLASHKEY$field, c("class_id")
    )

    # complete property columns
    dt_field <- complete_property(dt_field, "field", dt_class, epw = epw)
    dt_class <- complete_property(dt_class, "class", dt_field, epw = epw)

    # ConnectorList references are missing until v9.1
    # See https://github.com/NREL/EnergyPlus/issues/7172
    if (idd_version < "9.1") {
        id_conlst <- dt_class$class_id[collapse::fmatch("ConnectorList", dt_class$class_name)]
        if (!is.na(id_conlst)) {
            idx_conlst <- collapse::whichv(dt_field$class_id == id_conlst & (dt_field$field_index == 3L | dt_field$field_index == 5L), TRUE)
            if (length(idx_conlst)) {
                dt_field[idx_conlst, `:=`(object_list = list("plantconnectors"))]
            }
        }

        id_con <- dt_class$class_id[collapse::fmatch(c("Connector:Mixer", "Connector:Splitter"), dt_class$class_name)]
        id_con <- id_con[!is.na(id_con)]
        if (length(id_con)) {
            idx_con <- collapse::whichv(dt_field$class_id %in% id_con & dt_field$field_index == 1L, TRUE)
            if (length(idx_con)) {
                dt_field[idx_con, `:=`(reference = list("plantconnectors"))]
            }
        }
    }
    # Object-list property missing in HeatPump:PlantLoop:EIR:Cooling A9 since
    # v9.3
    # See https://github.com/NREL/EnergyPlus/issues/7837
    if (idd_version >= "9.3") {
        id_clg <- dt_class$class_id[collapse::fmatch("HeatPump:PlantLoop:EIR:Cooling", dt_class$class_name)]
        if (!is.na(id_clg)) {
            idx_clg <- collapse::whichv(dt_field$class_id == id_clg & dt_field$field_index == 7L, TRUE)
            if (length(idx_clg)) {
                dt_field[idx_clg, `:=`(
                    object_list = list("plhpheatingnames"),
                    is_name = FALSE, reference = list(NULL)
                )]
            }
        }
    }

    # extract field reference map
    dt <- parse_field_reference_table(dt_field)
    dt_field <- dt$left
    dt_reference <- dt$reference

    list(version = idd_version, build = idd_build, group = dt_group,
        class = dt_class, field = dt_field,
        reference = dt_reference
    )
}
# }}}

# parse_idf_file {{{
parse_idf_file <- function(path, idd = NULL, ref = TRUE, encoding = "unknown") {
    # read IDF string and get version first to get corresponding IDD
    idf_dt <- read_lines(path, encoding = encoding)
    # delete blank lines
    keep_non_empty <- collapse::whichv(stri_isempty(idf_dt$string), FALSE)
    if (length(keep_non_empty) < nrow(idf_dt)) {
        idf_dt <- collapse::ss(idf_dt, keep_non_empty, check = FALSE)
    }

    idf_ver <- get_idf_ver(idf_dt)

    # Inline model text has no file extension and must not enter OS path-length checks.
    is_ddy <- is.character(path) && length(path) == 1L &&
        !stri_detect_regex(path, "[\r\n]") && has_ext(path, "ddy")
    if (is_ddy) {
        idd <- withCallingHandlers(get_idd_from_ver(idf_ver, idd),
            eplusr_warning = function(w) invokeRestart("muffleWarning")
        )
    } else {
        idd <- get_idd_from_ver(idf_ver, idd)
    }

    # get idd version and table
    idd_ver <- get_priv_env(idd)$m_version
    idd_env <- get_priv_env(idd)$m_idd_env

    # insert version line if necessary
    if (is.null(idf_ver)) idf_dt <- insert_version(idf_dt, idd_ver)

    # type enum
    type_enum <- list(unknown = 0L, special = 1L, macro = 2L, comment = 3L,
        object = 4L, object_value = 5L, value = 6L, value_last = 7L
    )

    # separate lines into bodies, and comments
    idf_dt <- sep_idf_lines(idf_dt, type_enum)

    # mark line types
    idf_dt <- mark_idf_lines(idf_dt, type_enum)
    m_rows <- collapse::whichv(idf_dt$type, type_enum$macro)
    macro_lines <- if (length(m_rows)) idf_dt$string[m_rows] else NULL

    # header options
    dt <- sep_header_options(idf_dt, type_enum)
    options <- dt$options
    idf_dt <- dt$left

    # object table
    dt <- sep_object_table(idf_dt, type_enum, idd_env)
    dt_object <- dt$object
    idf_dt <- dt$left

    # value table
    dt_value <- get_value_table(idf_dt, idd_env)

    # combine
    list_idf <- list(options = options, object = dt_object, value = dt_value)

    # update object name
    dt_object <- update_object_name(dt_object, dt_value)

    # IP - SI conversion
    from <- if(options$view_in_ip) "ip" else "si"
    to <- if(.options$view_in_ip) "ip" else "si"
    dt_value <- convert_value_unit(idd_env, dt_value, from, to)

    # value reference map
    if (ref) {
        dt_reference <- get_value_reference_map(idd_env, dt_value, dt_value)
    } else {
        dt_reference <- data.table(
                object_id = integer(0L),     value_id = integer(0L),
            src_object_id = integer(0L), src_value_id = integer(0L),
            src_enum = integer(0L)
        )
    }

    # remove unuseful columns
    set(dt_value, NULL, setdiff(names(dt_value),
        c("value_id", "value_chr", "value_num", "object_id", "field_id")), NULL
    )

    # column order
    setcolorder(dt_object, c("object_id", "object_name", "object_name_lower", "comment", "class_id"))
    setcolorder(dt_value, c("value_id", "value_chr", "value_num", "object_id", "field_id"))

    res <- list(version = idd_ver, options = options,
        object = dt_object, value = dt_value, reference = dt_reference
    )
    if (!is.null(macro_lines)) setattr(res, "macro", macro_lines)
    res
}
# }}}

# get_idd_ver {{{
get_idd_ver <- function(idd_dt) {
    ver_line <- idd_dt$string[[1L]]

    if (!stri_startswith_fixed(ver_line, "!IDD_Version")) {
        parse_error("idd", "No IDD version on 1st line", idd_dt[1L])
    } else {
        ver <- standardize_ver(stri_sub(ver_line, 14L))

        if (is.na(ver)) parse_error("idd", "Invalid IDD version on 1st line", idd_dt[1L])

        ver
    }
}
# }}}

# get_idd_build {{{
get_idd_build <- function(idd_dt) {
    build_line <- idd_dt$string[[2L]]

    if (!stri_startswith_fixed(build_line, "!IDD_BUILD")) {
        NA_character_
    } else {
        stri_sub(build_line, 12L)
    }
}
# }}}

# get_idf_ver {{{
get_idf_ver <- function(idf_dt) {
    is_ver <- stri_startswith_fixed(idf_dt$string, "Version",
        opts_fixed = stringi::stri_opts_fixed(case_insensitive = TRUE)
    )

    ver_line_spe <- idf_dt[is_ver]
    ver_line_nor <- idf_dt[which(is_ver) + 1L]

    reg_ver <- "(\\d+\\.\\d+(?:\\.\\d+)*)"
    set(ver_line_spe, NULL, "version",
        stri_match_first_regex(
            ver_line_spe$string, paste0("Version\\s*,\\s*", reg_ver, "\\s*;(?:\\s*!.*)*$"),
            opts_regex = stringi::stri_opts_regex(case_insensitive = TRUE)
        )[, 2L]
    )
    set(ver_line_nor, NULL, "version", stri_match_first_regex(ver_line_nor$string, paste0("^", reg_ver, "\\s*;"))[, 2L])
    ver_line <- rbindlist(list(ver_line_spe, ver_line_nor), use.names = FALSE)[!is.na(version)]

    if (!nrow(ver_line)) {
        NULL
    } else if (nrow(ver_line) == 1L) {
        ver <- standardize_ver(ver_line$version, complete = FALSE)
        if (is.na(ver)) parse_error("idf", "Invalid IDF version found", ver_line, subtype = "ver")
        attr(ver, "line") <- ver_line$line
        ver
    } else {
        parse_error("idf", "Multiple IDF versions found", ver_line, subtype = "ver")
    }
}
# }}}

# clean_idd_lines {{{
clean_idd_lines <- function(dt) {
    # trucate to characters left of ! in order to handle cases when there are
    # inline comments starting with "!", e.g.
    # "GrouhdHeatTransfer:Basement:EquivSlab,  ! Supplies ..."
    excl_loc <- stri_locate_first_fixed(dt[["string"]], "!")[, 1L]
    i <- which(!is.na(excl_loc))
    if (length(i)) set(dt, i, "string", stri_trim_right(stri_sub(dt[["string"]][i], to = excl_loc[i] - 1L)))

    # remove empty lines
    i <- which(!stri_isempty(dt[["string"]]))
    if (length(i)) dt <- dt[i]

    dt
}
# }}}

# sep_idd_lines {{{
sep_idd_lines <- function(dt, col = "string") {
    s <- dt$string
    n <- length(s)
    body <- s
    slash_key <- rep.int(NA_character_, n)
    slash_value <- rep.int(NA_character_, n)

    slash_loc <- stri_locate_first_fixed(s, "\\")[, 1L]
    has_sl <- collapse::whichNA(slash_loc, invert = TRUE)

    if (length(has_sl)) {
        s_sl <- s[has_sl]
        sl <- slash_loc[has_sl]

        # Most IDD lines start with "\" (sl == 1L) -> empty body without stri_sub
        at1 <- collapse::whichv(sl, 1L)
        if (length(at1)) body[has_sl[at1]] <- ""
        gt1 <- collapse::whichv(sl > 1L, TRUE)
        if (length(gt1)) {
            body[has_sl[gt1]] <- stri_trim_right(stri_sub(s_sl[gt1], to = sl[gt1] - 1L))
        }

        # remove slash and delete extra leading whitespace only where present,
        # like "\ group Hybrid Model"
        slash <- stri_sub(s_sl, sl + 1L)
        has_lws <- collapse::whichv(stri_startswith_charclass(slash, "\\p{WHITE_SPACE}"), TRUE)
        if (length(has_lws)) slash[has_lws] <- stri_trim_left(slash[has_lws])

        space_loc <- stri_locate_first_charclass(slash, "[\\:\\ ]")[, 1L]
        na_sp <- collapse::whichNA(space_loc)
        if (length(na_sp)) space_loc[na_sp] <- 0L

        # deduplicate unique slash keys (~30 unique across ~100k lines) before
        # lowercasing and classification
        sk_raw <- stri_sub(slash, to = space_loc - 1L)
        g_sk <- collapse::GRP(sk_raw, sort = FALSE, return.groups = TRUE, return.order = FALSE)
        u_sk_raw <- grp_group_values(g_sk)
        kid <- g_sk$group.id
        u_sk <- stri_trans_tolower(u_sk_raw)
        sk <- u_sk[kid]

        u_is_lgl <- u_sk %chin% IDD_SLASHKEY$type$lgl
        u_is_num <- u_sk %chin% c(IDD_SLASHKEY$type$int, IDD_SLASHKEY$type$dbl)
        u_is_ref <- u_sk %chin% c("reference", "reference-class-name", "object-list")
        u_is_rsrc <- u_sk %chin% c("reference-class-name", "reference")
        u_is_ol <- u_sk == "object-list"
        u_is_valid <- u_sk %chin% unlist(IDD_SLASHKEY$type, use.names = FALSE)
        u_is_fmt <- u_sk == "format"
        u_is_typ <- u_sk == "type"
        u_is_ext <- u_sk == "external-list"

        # a) logical slash keys always take "TRUE"; extract slash_value only for
        # non-logical keys and trim leading whitespace only where present
        sv <- rep.int("TRUE", length(has_sl))
        non_lgl <- collapse::whichv(u_is_lgl[kid], FALSE)
        if (length(non_lgl)) {
            sv_nl <- stri_sub(slash[non_lgl], space_loc[non_lgl] + 1L)
            has_sv_ws <- collapse::whichv(stri_startswith_charclass(sv_nl, "\\p{WHITE_SPACE}"), TRUE)
            if (length(has_sv_ws)) sv_nl[has_sv_ws] <- stri_trim_left(sv_nl[has_sv_ws])
            sv[non_lgl] <- sv_nl
        }

        # b) for numeric value slash with comments, e.g. "\extensible:<#> -some comments"
        if (any(u_is_num)) {
            num_idx <- collapse::whichv(u_is_num[kid], TRUE)
            nv <- sv[num_idx]
            u_nv <- collapse::funique(nv)
            u_nv_ext <- stri_extract_first_regex(
                u_nv, "[-+]?([0-9]*\\.?[0-9]+(?:[eE][-+]?[0-9]+)?|Inf)"
            )
            sv[num_idx] <- u_nv_ext[collapse::fmatch(nv, u_nv)]
        }

        # change all values of reference, object-list and reference-class-name to lower case
        if (any(u_is_ref)) {
            ref_idx <- collapse::whichv(u_is_ref[kid], TRUE)
            rv <- sv[ref_idx]
            u_rv <- collapse::funique(rv)
            u_rv_lwr <- stri_trans_tolower(u_rv)
            sv[ref_idx] <- u_rv_lwr[collapse::fmatch(rv, u_rv)]
        }

        # check for mismatched object-list and reference
        if (any(u_is_ol)) {
            r_src <- if (any(u_is_rsrc)) collapse::whichv(u_is_rsrc[kid], TRUE) else integer(0L)
            refs <- if (length(r_src)) collapse::funique(sv[r_src]) else character(0L)
            ol_idx <- collapse::whichv(u_is_ol[kid], TRUE)
            bad_ol <- ol_idx[!sv[ol_idx] %chin% refs]
            if (length(bad_ol)) {
                parse_error("idd", "Invalid \\object-list value", collapse::ss(dt, has_sl[bad_ol], check = FALSE),
                    post = "Neither paired \\reference nor \\reference-class-name exist for \\object-list above."
                )
            }
        }

        # check invalid slash keys
        if (any(!u_is_valid)) {
            bad_k <- collapse::whichv(u_is_valid[kid], FALSE)
            parse_error("idd", "Invalid slash key", collapse::ss(dt, has_sl[bad_k], check = FALSE))
        }

        # check invalid \format value (deduplicate unique values before lowercasing)
        if (any(u_is_fmt)) {
            fmt_idx <- collapse::whichv(u_is_fmt[kid], TRUE)
            fv <- sv[fmt_idx]
            u_fv <- collapse::funique(fv)
            bad_u <- !stri_trans_tolower(u_fv) %chin%
                c("singleline", "vertices", "compactschedule", "fluidproperty", "viewfactor", "spectral")
            if (any(bad_u)) {
                bad_fmt <- fmt_idx[fv %chin% u_fv[bad_u]]
                parse_error("idd", "Invalid format value", collapse::ss(dt, has_sl[bad_fmt], check = FALSE))
            }
        }

        # check invalid \type value (deduplicate unique values before lowercasing)
        if (any(u_is_typ)) {
            typ_idx <- collapse::whichv(u_is_typ[kid], TRUE)
            tv <- sv[typ_idx]
            u_tv <- collapse::funique(tv)
            bad_u <- !stri_trans_tolower(u_tv) %chin%
                c("integer", "real", "alpha", "choice", "object-list", "external-list", "node")
            if (any(bad_u)) {
                bad_typ <- typ_idx[tv %chin% u_tv[bad_u]]
                parse_error("idd", "Invalid type value", collapse::ss(dt, has_sl[bad_typ], check = FALSE))
            }
        }

        # check invalid \external-list value (deduplicate unique values before lowercasing)
        if (any(u_is_ext)) {
            ext_idx <- collapse::whichv(u_is_ext[kid], TRUE)
            ev <- sv[ext_idx]
            u_ev <- collapse::funique(ev)
            bad_u <- !stri_trans_tolower(u_ev) %chin%
                c("autorddvariable", "autorddmeter", "autorddvariablemeter")
            if (any(bad_u)) {
                bad_ext <- ext_idx[ev %chin% u_ev[bad_u]]
                parse_error("idd", "Invalid external list value", collapse::ss(dt, has_sl[bad_ext], check = FALSE))
            }
        }

        slash_key[has_sl] <- sk
        slash_value[has_sl] <- sv
    }

    set(dt, NULL, "body", body)
    set(dt, NULL, "slash_key", slash_key)
    set(dt, NULL, "slash_value", slash_value)
    dt
}
# }}}

# mark_idd_lines {{{
mark_idd_lines <- function(dt, type_enum) {
    body <- dt$body
    sk <- dt$slash_key
    n <- length(body)
    type <- rep.int(type_enum$unknown, n)

    # mark slash lines
    is_empty <- stri_isempty(body)
    type[is_empty] <- type_enum$slash

    # mark group
    grp_idx <- collapse::whichv(sk, "group")
    if (length(grp_idx)) type[grp_idx] <- type_enum$group

    # mark class, field, field_last only on lines with non-empty body
    non_empty <- collapse::whichv(is_empty, FALSE)
    if (length(non_empty)) {
        b_ne <- body[non_empty]
        t_ne <- type[non_empty]

        # Deduplicate unique non-empty body strings and pre-filter before complex regex
        g_b <- collapse::GRP(b_ne, sort = FALSE, return.groups = TRUE, return.order = FALSE)
        u_b <- grp_group_values(g_b)
        bid <- g_b$group.id

        u_comma <- stri_endswith_fixed(u_b, ",")
        u_semi <- stri_endswith_fixed(u_b, ";")

        u_type <- rep.int(type_enum$unknown, length(u_b))
        if (any(u_comma)) u_type[u_comma] <- type_enum$class

        # Left branch "^([AN]\\d+\\s*,\\s*)+" requires starting with [AN] and containing ",";
        # right branch "(([AN]\\d+\\s*,\\s*)*[AN]\\d+\\s*;)$" requires ending with ";".
        cand <- collapse::whichv(
            u_semi | (stri_startswith_charclass(u_b, "[AN]") & stri_detect_fixed(u_b, ",")),
            TRUE
        )
        if (length(cand)) {
            hit <- cand[stri_detect_regex(
                u_b[cand], "^([AN]\\d+\\s*,\\s*)+|(([AN]\\d+\\s*,\\s*)*[AN]\\d+\\s*;)$"
            )]
            if (length(hit)) {
                u_type[hit] <- type_enum$field
                fl_hit <- hit[u_semi[hit]]
                if (length(fl_hit)) u_type[fl_hit] <- type_enum$field_last
            }
        }

        is_grp_ne <- t_ne == type_enum$group
        t_ne <- u_type[bid]
        if (any(is_grp_ne)) {
            keep_grp <- is_grp_ne & t_ne == type_enum$unknown
            if (any(keep_grp)) t_ne[keep_grp] <- type_enum$group
        }

        type[non_empty] <- t_ne

        # ignore section if exists, e.g. "Simulation Data;"
        is_semi <- u_semi[bid]
        drop_sub <- collapse::whichv(is_semi & t_ne == type_enum$unknown, TRUE)
        if (length(drop_sub)) {
            keep <- seq_len(n)[-non_empty[drop_sub]]
            dt <- collapse::ss(dt, keep, check = FALSE)
            type <- type[keep]
        }
    }

    # if there are still unknown lines, throw an error
    unk <- collapse::whichv(type, type_enum$unknown)
    if (length(unk)) {
        parse_error("idd", "Invalid line", collapse::ss(dt, unk, check = FALSE))
    }

    set(dt, NULL, "type", type)
    dt
}
# }}}

# sep_group_table {{{
sep_group_table <- function(dt, type_enum) {
    type <- dt$type
    n <- length(type)
    is_group <- collapse::whichv(type, type_enum$group)

    if (!length(is_group)) {
        parse_warn("idd", "Missing group name", num = 1L,
            post = "No '\\group' key found. All classes will be assgined to a group named 'Default Group'."
        )
        set(dt, NULL, "group_id", rep.int(1L, n))
        dt_group <- data.table(group_id = 1L, group_name = "Default Group")
        return(list(left = dt, group = dt_group))
    }

    dt_group <- data.table(
        group_id = seq_along(is_group),
        group_name = dt$slash_value[is_group]
    )

    first_grp_line <- dt$line[[is_group[[1L]]]]
    pre_rows <- collapse::whichv(dt$line < first_grp_line, TRUE)
    has_pre <- length(pre_rows) > 0L

    if (has_pre) {
        invld_grp <- collapse::ss(dt, pre_rows, check = FALSE)
        parse_warn("idd", "Missing group name",
            invld_grp, sum(type[pre_rows] == type_enum$class),
            post = "Those classes will be assgined to a group named 'Default Group'."
        )
        dt_group <- data.table(
            group_id = seq_len(nrow(dt_group) + 1L),
            group_name = c("Default Group", dt_group$group_name)
        )
    }

    # fill group_id downwards via monotonic cumsum
    gid <- cumsum(type == type_enum$group) + if (has_pre) 1L else 0L

    # remove group lines
    keep <- collapse::whichv(type, type_enum$group, invert = TRUE)
    dt <- collapse::ss(dt, keep, check = FALSE)
    set(dt, NULL, "group_id", gid[keep])

    list(left = dt, group = dt_group)
}
# }}}

# sep_class_table {{{
sep_class_table <- function(dt, type_enum) {
    n <- nrow(dt)
    type <- dt$type
    body <- dt$body
    sk <- dt$slash_key

    cls_rows <- collapse::whichv(type, type_enum$class)
    n_cls <- length(cls_rows)
    cls_names <- stri_trim_right(stri_sub(body[cls_rows], to = -2L))

    # check duplicated class names
    if (collapse::any_duplicated(cls_names)) {
        dup_nm <- collapse::funique(cls_names[duplicated(cls_names)])
        dup_n <- sum(duplicated(cls_names))
        invld_rows <- cls_rows[cls_names %chin% dup_nm]
        parse_error("idd", "Duplicated class names found", collapse::ss(dt, invld_rows, check = FALSE), dup_n)
    }

    # fill class_id downwards via monotonic cumsum
    cid <- cumsum(type == type_enum$class)

    # check missing class name before first class
    if (n && cid[[1L]] == 0L) {
        na_rows <- collapse::whichv(cid, 0L)
        invld_cls <- collapse::ss(dt, na_rows, check = FALSE)
        parse_error("idd", "Missing class name", invld_cls, sum(type[na_rows] == type_enum$field_last))
    }

    # check missing class name (multiple field_last in one class) & incomplete class
    fld_rows <- collapse::whichv(type == type_enum$field | type == type_enum$field_last, TRUE)
    nf <- length(fld_rows)
    f_cid <- cid[fld_rows]
    is_last_f <- if (nf == 0L) logical(0L) else if (nf == 1L) TRUE else c(f_cid[-1L] != f_cid[-nf], TRUE)
    last_fld_rows <- fld_rows[is_last_f]
    not_last_fld_rows <- fld_rows[!is_last_f]

    bad_mis <- not_last_fld_rows[type[not_last_fld_rows] == type_enum$field_last]
    if (length(bad_mis)) {
        mis_cids <- collapse::funique(cid[bad_mis])
        invld_cls <- collapse::ss(dt, cid %iin% mis_cids, check = FALSE)
        set(invld_cls, NULL, "class_id", cid[cid %iin% mis_cids])
        invld_cls[, `:=`(line_s = line)]
        invld_cls <- invld_cls[
            invld_cls[, list(line_s = line[1L] + 1L), by = class_id],
            on = list(class_id, line_s > line_s)
        ]
        n_err <- if (invld_cls[.N, type] == type_enum$field_last) {
            invld_cls[type == type_enum$field_last, .N]
        } else {
            invld_cls[type == type_enum$field_last, .N] + 1L
        }
        parse_error("idd", "Missing class name", invld_cls, n_err)
    }

    bad_inc <- last_fld_rows[type[last_fld_rows] == type_enum$field]
    if (length(bad_inc)) {
        inc_cids <- cid[bad_inc]
        parse_error("idd", "Incomplete class", collapse::ss(dt, cid %iin% inc_cids, check = FALSE), length(inc_cids))
    }

    # after checking possible errors, normalize field_last to field
    if (length(last_fld_rows)) type[last_fld_rows] <- type_enum$field

    # locate first field row per class_id
    first_fld_by_cid <- rep.int(n + 1L, n_cls)
    if (nf) {
        is_first_f <- if (nf == 1L) TRUE else c(TRUE, f_cid[-1L] != f_cid[-nf])
        first_fld_by_cid[f_cid[is_first_f]] <- fld_rows[is_first_f]
    }

    row_seq <- seq_len(n)
    is_left <- row_seq >= first_fld_by_cid[cid]

    # extract class slash rows (before first field row, with non-NA slash_key)
    cls_sl_rows <- collapse::whichv(!is_left & !is.na(sk), TRUE)
    cls_sl_cid <- cid[cls_sl_rows]

    # manually add "\format standard" for classes with no class slash lines
    no_sl_cid <- collapse::whichv(cls_rows == (first_fld_by_cid - 1L) & is.na(sk[cls_rows]), TRUE)

    if (length(no_sl_cid)) {
        all_cid <- c(cls_sl_cid, no_sl_cid)
        all_gid <- c(dt$group_id[cls_sl_rows], dt$group_id[cls_rows[no_sl_cid]])
        all_cnm <- c(cls_names[cls_sl_cid], cls_names[no_sl_cid])
        all_sk <- c(sk[cls_sl_rows], rep.int("format", length(no_sl_cid)))
        all_sv <- c(dt$slash_value[cls_sl_rows], rep.int("standard", length(no_sl_cid)))
        ord <- collapse::radixorder(all_cid)
        dt_class <- list(
            class_id = all_cid[ord],
            slash_key = all_sk[ord],
            slash_value = all_sv[ord],
            group_id = all_gid[ord],
            class_name = all_cnm[ord]
        )
    } else {
        dt_class <- list(
            class_id = cls_sl_cid,
            slash_key = sk[cls_sl_rows],
            slash_value = dt$slash_value[cls_sl_rows],
            group_id = dt$group_id[cls_sl_rows],
            class_name = cls_names[cls_sl_cid]
        )
    }
    setDT(dt_class)

    left_rows <- collapse::whichv(is_left, TRUE)
    dt_left <- list(
        body = body[left_rows],
        slash_key = sk[left_rows],
        slash_value = dt$slash_value[left_rows],
        type = type[left_rows],
        class_id = cid[left_rows]
    )
    setDT(dt_left)

    list(left = dt_left, class = dt_class)
}
# }}}

# get_field_table {{{
get_field_table <- function(dt, type_enum) {
    n <- nrow(dt)
    type <- dt$type
    body <- dt$body

    fld_idx <- collapse::whichv(type, type_enum$field)
    fc <- stri_count_charclass(body[fld_idx], "[,;]")

    con_sub <- collapse::whichv(fc > 1L, TRUE)
    sgl_sub <- collapse::whichv(fc == 1L, TRUE)

    if (!length(con_sub)) {
        field_anid <- rep.int(NA_character_, n)
        if (length(sgl_sub)) {
            sgl_rows <- fld_idx[sgl_sub]
            s_sgl <- body[sgl_rows]
            u_sgl <- collapse::funique(s_sgl)
            u_anid <- stri_trans_toupper(stri_trim_right(stri_sub(u_sgl, to = -2L)))
            field_anid[sgl_rows] <- u_anid[collapse::fmatch(s_sgl, u_sgl)]
        }
        cid <- dt$class_id
        sk <- dt$slash_key
        sv <- dt$slash_value
    } else {
        con_rows <- fld_idx[con_sub]
        s_con <- stri_split_charclass(body[con_rows], "[,;]", omit_empty = TRUE)
        l_con <- lengths(s_con)

        counts <- rep.int(1L, n)
        counts[con_rows] <- l_con
        ends <- cumsum(counts)
        starts <- ends - counts + 1L
        n_tot <- ends[[n]]

        field_anid <- rep.int(NA_character_, n_tot)
        if (length(sgl_sub)) {
            sgl_rows <- fld_idx[sgl_sub]
            s_sgl <- body[sgl_rows]
            u_sgl <- collapse::funique(s_sgl)
            u_anid <- stri_trans_toupper(stri_trim_right(stri_sub(u_sgl, to = -2L)))
            field_anid[starts[sgl_rows]] <- u_anid[collapse::fmatch(s_sgl, u_sgl)]
        }
        con_pos <- sequence(l_con, from = starts[con_rows])
        field_anid[con_pos] <- stri_trans_toupper(stri_trim_both(unlist(s_con, use.names = FALSE)))

        cid <- rep.int(dt$class_id, counts)
        sk <- rep.int(dt$slash_key, counts)
        sv <- rep.int(dt$slash_value, counts)
    }

    # fill field_id and field_anid downwards via monotonic cumsum (replaces roll = TRUE join)
    has_anid <- !is.na(field_anid)
    field_id <- cumsum(has_anid)
    anid_vals <- field_anid[has_anid]
    field_anid <- anid_vals[field_id]

    dt_field <- list(
        field_id = field_id,
        field_anid = field_anid,
        class_id = cid,
        slash_key = sk,
        slash_value = sv
    )
    setDT(dt_field)
    dt_field
}
# }}}

# dcast_slash {{{
dcast_slash <- function(dt, id, keys, keep = NULL) {
    if (!is.null(keep)) assert_names(names(dt), must.include = keep)

    id_col <- id[[1L]]
    id_vec <- dt[[id_col]]
    n <- length(id_vec)
    if (!n) return(dt[0L, .SD, .SDcols = c(id, keep)])

    sk <- dt$slash_key
    sv <- dt$slash_value
    valid_keys <- c(keys$flat, keys$nest)
    hit <- collapse::whichv(sk %chin% valid_keys, TRUE)

    is_mono <- !is.unsorted(id_vec)
    first_pos <- if (is_mono) {
        if (n == 1L) 1L else collapse::whichv(c(TRUE, id_vec[-1L] != id_vec[-n]), TRUE)
    } else {
        collapse::whichv(duplicated(id_vec), FALSE)
    }
    u_ids <- id_vec[first_pos]
    M <- length(u_ids)

    base_cols <- c(id, keep)
    out <- vector("list", length(base_cols))
    names(out) <- base_cols
    for (col_nm in base_cols) {
        out[[col_nm]] <- dt[[col_nm]][first_pos]
    }

    if (!length(hit)) {
        setDT(out)
        return(out)
    }

    row_idx <- if (identical(u_ids, seq_len(M))) id_vec else collapse::fmatch(id_vec, u_ids)

    g_sk <- collapse::GRP(sk[hit], sort = FALSE, return.groups = TRUE, return.order = FALSE)
    u_sk <- grp_group_values(g_sk)
    sk_groups <- collapse::gsplit(hit, g_sk)

    for (gi in seq_along(u_sk)) {
        k <- u_sk[[gi]]
        r <- sk_groups[[gi]]
        ri <- row_idx[r]
        nr <- length(ri)

        if (k %chin% keys$flat) {
            if (nr > 1L) {
                kf <- if (is_mono) c(TRUE, ri[-1L] != ri[-nr]) else !duplicated(ri)
                if (!all(kf)) {
                    ri <- ri[kf]
                    r <- r[kf]
                }
            }
            col <- rep.int(NA_character_, M)
            col[ri] <- sv[r]
            out[[k]] <- col
        } else {
            col <- vector("list", M)
            vals <- sv[r]
            has_dup <- if (nr <= 1L) FALSE else if (is_mono) any(ri[-1L] == ri[-nr]) else collapse::any_duplicated(ri)
            if (!has_dup) {
                col[ri] <- as.list(vals)
            } else {
                g_k <- collapse::GRP(ri, sort = FALSE, return.groups = TRUE, return.order = FALSE)
                col[grp_group_values(g_k)] <- collapse::gsplit(vals, g_k)
            }
            out[[k]] <- col
        }
    }

    setDT(out)
    out
}
# }}}

# complete_property {{{
complete_property <- function(dt, type, ref, epw = FALSE) {
    type <- match.arg(type, c("class", "field"))
    keys <- switch(type, class = IDD_SLASHKEY$class, field = IDD_SLASHKEY$field)
    n <- nrow(dt)

    # convert existing property column types cleanly in one pass
    cur_nms <- names(dt)
    for (key in intersect(cur_nms, IDD_SLASHKEY$type$lgl)) {
        col <- dt[[key]]
        if (!is.logical(col)) {
            v <- !is.na(col) & col == "TRUE"
            set(dt, NULL, key, v)
        }
    }
    for (key in intersect(cur_nms, IDD_SLASHKEY$type$int)) {
        col <- dt[[key]]
        if (!is.integer(col)) set(dt, NULL, key, as.integer(col))
    }
    for (key in intersect(cur_nms, IDD_SLASHKEY$type$dbl)) {
        col <- dt[[key]]
        if (!is.double(col)) set(dt, NULL, key, as.double(col))
    }

    # add missing property columns with exact pre-sized typed vectors
    cols <- unlist(keys, use.names = FALSE)
    if (!epw) cols <- setdiff(cols, c("missing", "exist-minimum", "exist-minimum>", "exist-maximum", "exist-maximum<"))
    miss_cols <- setdiff(cols, cur_nms)
    for (key in miss_cols) {
        init_v <- if (key %chin% IDD_SLASHKEY$type$lgl) {
            rep.int(FALSE, n)
        } else if (key %chin% IDD_SLASHKEY$type$int) {
            rep.int(NA_integer_, n)
        } else if (key %chin% IDD_SLASHKEY$type$dbl) {
            rep.int(NA_real_, n)
        } else if (key %chin% IDD_SLASHKEY$type$lst) {
            if (n == 1L) list(list(NULL)) else vector("list", n)
        } else {
            rep.int(NA_character_, n)
        }
        set(dt, NULL, key, init_v)
    }

    dt <- switch(type,
        class = parse_class_property(dt, ref),
        field = parse_field_property(dt, ref, epw = epw)
    )

    dt
}
# }}}

# parse_class_property {{{
parse_class_property <- function(dt, ref) {
    # rename column names to lower case
    setnames(dt, stri_replace_all_fixed(names(dt), "-", "_"))

    n_cls <- nrow(dt)

    na_fmt <- collapse::whichNA(dt$format)
    if (length(na_fmt)) set(dt, na_fmt, "format", "standard")
    na_mf <- collapse::whichNA(dt$min_fields)
    if (length(na_mf)) set(dt, na_mf, "min_fields", 0L)
    na_ext <- collapse::whichNA(dt$extensible)
    if (length(na_ext)) set(dt, na_ext, "extensible", 0L)

    setnames(dt, "extensible", "num_extensible")

    ref_cid <- ref$class_id
    cid_seq <- identical(dt$class_id, seq_len(n_cls))
    if (cid_seq) {
        num_fields <- tabulate(ref_cid, nbins = n_cls)

        has_name <- logical(n_cls)
        nm_idx <- collapse::whichv(ref$is_name, TRUE)
        if (length(nm_idx)) has_name[ref_cid[nm_idx]] <- TRUE

        last_required <- integer(n_cls)
        req_idx <- collapse::whichv(ref$required_field, TRUE)
        if (length(req_idx)) last_required[ref_cid[req_idx]] <- ref$field_index[req_idx]

        first_extensible <- integer(n_cls)
        ext1_idx <- collapse::whichv(ref$extensible_group, 1L)
        if (length(ext1_idx)) {
            r_ext1 <- rev(ext1_idx)
            first_extensible[ref_cid[r_ext1]] <- ref$field_index[r_ext1]
        }
    } else {
        num_fields <- ref[, .N, by = class_id]$N
        has_name <- ref[, any(is_name), by = class_id]$V1
        last_required <- ref[required_field == TRUE, field_index[.N], by = list(class_id)][
            J(dt$class_id), on = "class_id"][is.na(V1), `:=`(V1 = 0L)]$V1
        first_extensible <- ref[extensible_group == 1L, field_index[1L], by = list(class_id)][
            J(dt$class_id), on = "class_id"][is.na(V1), `:=`(V1 = 0L)]$V1
    }

    set(dt, NULL, "num_fields", num_fields)
    set(dt, NULL, "has_name", has_name)
    set(dt, NULL, "last_required", last_required)
    set(dt, NULL, "first_extensible", first_extensible)

    num_ext_grp <- integer(n_cls)
    has_ext <- collapse::whichv(dt$num_extensible > 0L, TRUE)
    if (length(has_ext)) {
        num_ext_grp[has_ext] <- (num_fields[has_ext] - first_extensible[has_ext] + 1L) %/% dt$num_extensible[has_ext]
    }
    set(dt, NULL, "num_extensible_group", num_ext_grp)

    # add normalized class names
    set(dt, NULL, "class_name_us", lower_name(dt$class_name))

    # only keep useful columns
    ignore <- setdiff(names(dt), unlist(CLASS_COLS, use.names = FALSE))
    if (length(ignore) > 0L) set(dt, NULL, ignore, NULL)
    setcolorder(dt, unlist(CLASS_COLS, use.names = FALSE))
    if (!is.unsorted(dt$class_id)) setattr(dt, "sorted", "class_id")

    dt
}
# }}}

# parse_field_property {{{
parse_field_property <- function(dt, ref, epw = FALSE) {
    # rename column names to lower case
    setnames(dt, stri_replace_all_fixed(names(dt), "-", "_"))

    # complete types on NA rows only
    na_t <- collapse::whichNA(dt$type)
    if (length(na_t)) {
        anid_na <- dt$field_anid[na_t]
        is_a <- stri_startswith_fixed(anid_na, "A")
        is_n <- stri_startswith_fixed(anid_na, "N")
        if (any(is_a)) set(dt, na_t[is_a], "type", "alpha")
        if (any(is_n)) set(dt, na_t[is_n], "type", "real")
    }

    # add field index
    cid <- dt$class_id
    if (!is.unsorted(cid) && nrow(dt) > 0L) {
        n_f <- length(cid)
        starts <- collapse::whichv(c(TRUE, cid[-1L] != cid[-n_f]), TRUE)
        lens <- c(starts[-1L] - starts[-length(starts)], n_f - starts[[length(starts)]] + 1L)
        set(dt, NULL, "field_index", sequence(lens))
    } else {
        set(dt, NULL, "field_index", rowidv(dt, "class_id"))
    }

    # transform all type values to lower-case and map to integer enum over unique values
    tp <- dt[["type"]]
    u_tp <- collapse::funique(tp)
    u_tp_lwr <- stri_trans_tolower(u_tp)
    tp_m <- collapse::fmatch(tp, u_tp)
    set(dt, NULL, "type", u_tp_lwr[tp_m])

    t <- stri_replace_all_fixed(names(IDDFIELD_TYPE), "_", "-")
    u_tenum <- as.integer(chmatch(u_tp_lwr, t))
    set(dt, NULL, "type_enum", u_tenum[tp_m])

    # rename column `key` to `choice`
    setnames(dt, "key", "choice")

    # add extensible indicator
    dt <- parse_field_property_extensible_group(dt, ref)

    # parse field name
    dt <- parse_field_property_name(dt)

    # parse field range
    dt <- parse_field_property_range(dt)

    # parse field default
    dt <- parse_field_property_default(dt)

    # EPW specific
    if (epw) {
        # parse EPW missing field
        dt <- parse_field_property_missing(dt)
        # parse EPW range of existing field
        dt <- parse_field_property_exist(dt)
    }

    # add lower underscore name over deduplicated unique field names
    fn <- dt$field_name
    u_fn <- collapse::funique(fn)
    u_fn_us <- stri_trans_tolower(underscore_name(u_fn))
    set(dt, NULL, "field_name_us", u_fn_us[collapse::fmatch(fn, u_fn)])

    col_ref <- c("reference", "reference_class_name", "object_list")

    # only keep useful columns
    ignore <- setdiff(names(dt), c(unlist(FIELD_COLS, use.names = FALSE), col_ref))
    if (length(ignore) > 0L) set(dt, NULL, ignore, NULL)
    setcolorder(dt, intersect(unlist(FIELD_COLS, use.names = FALSE), names(dt)))

    dt
}
# }}}

# parse_field_property_extensible_group {{{
parse_field_property_extensible_group <- function(dt, ref) {
    n_f <- nrow(dt)
    be_rows <- collapse::whichv(dt$begin_extensible, TRUE)

    # handle the case when there is no extensible fields
    if (!has_names(ref, "extensible") || !length(be_rows)) {
        set(dt, NULL, "extensible_group", integer(n_f))
        return(dt)
    }

    be_cid <- dt$class_id[be_rows]
    be_fidx <- dt$field_index[be_rows]
    # keep first begin_extensible per class_id
    if (length(be_cid) > 1L) {
        first_be <- !duplicated(be_cid)
        be_cid <- be_cid[first_be]
        be_fidx <- be_fidx[first_be]
    }

    m_ref <- collapse::fmatch(be_cid, ref$class_id)
    num_ext <- as.integer(ref$extensible[m_ref])
    ok <- collapse::whichNA(num_ext, invert = TRUE)
    if (!length(ok)) {
        set(dt, NULL, "extensible_group", integer(n_f))
        return(dt)
    }

    be_cid <- be_cid[ok]
    be_fidx <- be_fidx[ok]
    num_ext <- num_ext[ok]

    # compute class field starts/counts directly from monotonic dt$class_id
    cid <- dt$class_id
    ext_grp <- integer(n_f)
    if (!is.unsorted(cid)) {
        max_cid <- max(cid)
        nf_by_cid <- tabulate(cid, nbins = max_cid)
        starts_by_cid <- cumsum(nf_by_cid) - nf_by_cid
        num_fields <- nf_by_cid[be_cid]
        num_group <- as.integer((num_fields - be_fidx + 1L) / num_ext)
        has_g <- collapse::whichv(num_group > 0L, TRUE)
        for (k in has_g) {
            ck <- be_cid[[k]]
            fk <- be_fidx[[k]]
            nk <- num_ext[[k]]
            gk <- num_group[[k]]
            s0 <- starts_by_cid[[ck]] + fk
            ext_grp[s0:(s0 + gk * nk - 1L)] <- rep(seq_len(gk), each = nk)
        }
    } else {
        ext <- data.table(class_id = be_cid, first_extensible = be_fidx, num_extensible = num_ext)
        set(ext, NULL, "num_fields", dt[ext, on = "class_id", .N, by = class_id]$N)
        ext[, `:=`(num_group = as.integer((num_fields - first_extensible + 1L) / num_extensible))]
        ext[, `:=`(extensible_group = list(
                c(rep(0L, first_extensible - 1L), rep(seq_len(num_group), each = num_extensible))
            )), by = class_id]
        ext <- ext[, {
            n <- num_group * num_extensible + (first_extensible - 1L)
            list(class_id = rep(class_id, n), field_index = sequence(n), extensible_group = unlist(extensible_group))
        }]
        m_dt <- collapse::fmatch(list(ext$class_id, ext$field_index), list(dt$class_id, dt$field_index), overid = 2L)
        ok_m <- collapse::whichNA(m_dt, invert = TRUE)
        if (length(ok_m)) ext_grp[m_dt[ok_m]] <- ext$extensible_group[ok_m]
    }

    set(dt, NULL, "extensible_group", ext_grp)
    dt
}
# }}}

# parse_field_property_name {{{
parse_field_property_name <- function(dt) {
    # name fields:
    # a) fields with name equal to "Name" with type being "alpha" or "node"
    # b) fields can be referenced and do not reference others
    is_name <- (!is.na(dt$field) & dt$field == "Name" & dt$type %chin% c("alpha", "node")) |
        (lengths(dt$reference) > 0L & lengths(dt$object_list) == 0L)
    set(dt, NULL, "is_name", is_name)

    # fill missing ip units via direct fmatch (no full-table join/copy)
    u_first <- !duplicated(FIELD_UNIT_TABLE$si_name)
    si_names <- FIELD_UNIT_TABLE$si_name[u_first]
    ip_names <- FIELD_UNIT_TABLE$ip_name[u_first]

    na_ip <- collapse::whichNA(dt$ip_units)
    if (length(na_ip)) {
        u_sub <- dt$units[na_ip]
        has_u <- collapse::whichNA(u_sub, invert = TRUE)
        if (length(has_u)) {
            m_u <- collapse::fmatch(u_sub[has_u], si_names)
            hit_u <- collapse::whichNA(m_u, invert = TRUE)
            if (length(hit_u)) {
                set(dt, na_ip[has_u[hit_u]], "ip_units", ip_names[m_u[hit_u]])
            }
        }
    }

    # add field names
    setnames(dt, "field", "field_name")
    na_fn <- collapse::whichNA(dt$field_name)
    if (length(na_fn)) set(dt, na_fn, "field_name", dt$field_anid[na_fn])

    dt
}
# }}}

# parse_field_property_default {{{
parse_field_property_default <- function(dt) {
    n <- nrow(dt)
    def_num <- rep.int(NA_real_, n)
    idx <- collapse::whichv(dt$type_enum <= IDDFIELD_TYPE$real & !is.na(dt$default), TRUE)
    if (length(idx)) def_num[idx] <- suppressWarnings(as.double(dt$default[idx]))
    set(dt, NULL, "default_num", def_num)
    set(dt, NULL, "default_chr", dt$default)
    dt
}
# }}}

# parse_field_property_missing {{{
parse_field_property_missing <- function(dt) {
    n <- nrow(dt)
    mis_num <- rep.int(NA_real_, n)
    idx <- collapse::whichv(dt$type_enum <= IDDFIELD_TYPE$real & !is.na(dt$missing), TRUE)
    if (length(idx)) mis_num[idx] <- suppressWarnings(as.double(dt$missing[idx]))
    set(dt, NULL, "missing_num", mis_num)
    set(dt, NULL, "missing_chr", dt$missing)
    dt
}
# }}}

# parse_field_property_range {{{
parse_field_property_range <- function(dt) {
    n <- nrow(dt)
    has_range <- logical(n)
    lower_inc <- logical(n)
    upper_inc <- logical(n)

    min_v <- dt$minimum
    max_v <- dt$maximum
    min_u <- dt[["minimum>"]]
    max_l <- dt[["maximum<"]]

    i_min <- collapse::whichNA(min_v, invert = TRUE)
    if (length(i_min)) {
        has_range[i_min] <- TRUE
        lower_inc[i_min] <- TRUE
    }
    i_max <- collapse::whichNA(max_v, invert = TRUE)
    if (length(i_max)) {
        has_range[i_max] <- TRUE
        upper_inc[i_max] <- TRUE
    }
    i_min_u <- collapse::whichNA(min_u, invert = TRUE)
    if (length(i_min_u)) {
        has_range[i_min_u] <- TRUE
        min_v[i_min_u] <- min_u[i_min_u]
    }
    i_max_l <- collapse::whichNA(max_l, invert = TRUE)
    if (length(i_max_l)) {
        has_range[i_max_l] <- TRUE
        max_v[i_max_l] <- max_l[i_max_l]
    }

    set(dt, NULL, "has_range", has_range)
    set(dt, NULL, "lower_incbounds", lower_inc)
    set(dt, NULL, "upper_incbounds", upper_inc)
    set(dt, NULL, "minimum", min_v)
    set(dt, NULL, "maximum", max_v)
    set(dt, NULL, c("minimum>", "maximum<"), NULL)
    dt
}
# }}}

# parse_field_property_exist {{{
parse_field_property_exist <- function(dt) {
    n <- nrow(dt)
    has_exist <- logical(n)
    lower_inc <- logical(n)
    upper_inc <- logical(n)

    emin <- dt$exist_minimum
    emax <- dt$exist_maximum
    emin_u <- dt[["exist_minimum>"]]
    emax_l <- dt[["exist_maximum<"]]

    i_min <- collapse::whichNA(emin, invert = TRUE)
    if (length(i_min)) { has_exist[i_min] <- TRUE; lower_inc[i_min] <- TRUE }
    i_max <- collapse::whichNA(emax, invert = TRUE)
    if (length(i_max)) { has_exist[i_max] <- TRUE; upper_inc[i_max] <- TRUE }
    i_min_u <- collapse::whichNA(emin_u, invert = TRUE)
    if (length(i_min_u)) { has_exist[i_min_u] <- TRUE; emin[i_min_u] <- emin_u[i_min_u]; lower_inc[i_min_u] <- FALSE }
    i_max_l <- collapse::whichNA(emax_l, invert = TRUE)
    if (length(i_max_l)) { has_exist[i_max_l] <- TRUE; emax[i_max_l] <- emax_l[i_max_l]; upper_inc[i_max_l] <- FALSE }

    # by default use minimum and missing code as the lower and upper bound
    i_def_min <- collapse::whichv(!is.na(dt$minimum) & is.na(emin), TRUE)
    if (length(i_def_min)) {
        has_exist[i_def_min] <- TRUE
        emin[i_def_min] <- dt$minimum[i_def_min]
        lower_inc[i_def_min] <- dt$lower_incbounds[i_def_min]
    }
    i_def_max <- collapse::whichv(!is.na(dt$missing_num) & is.na(emax), TRUE)
    if (length(i_def_max)) {
        has_exist[i_def_max] <- TRUE
        emax[i_def_max] <- dt$missing_num[i_def_max]
        upper_inc[i_def_max] <- FALSE
    }

    set(dt, NULL, "has_exist", has_exist)
    set(dt, NULL, "exist_lower_incbounds", lower_inc)
    set(dt, NULL, "exist_upper_incbounds", upper_inc)
    set(dt, NULL, "exist_minimum", emin)
    set(dt, NULL, "exist_maximum", emax)
    set(dt, NULL, c("exist_minimum>", "exist_maximum<"), NULL)
    dt
}
# }}}

# parse_field_reference_table {{{
parse_field_reference_table <- function(dt) {
    n <- nrow(dt)
    src_enum <- rep.int(IDDFIELD_SOURCE$none, n)

    # for \object-list
    l_ol <- lengths(dt$object_list)
    w_ol <- collapse::whichv(l_ol > 0L, TRUE)
    if (length(w_ol)) {
        # fix errors when object-list fields have type "alpha"
        set(dt, w_ol, "type", "object-list")
        set(dt, w_ol, "type_enum", IDDFIELD_TYPE$object_list)
        obj_fld <- list(
            class_id = rep.int(dt$class_id[w_ol], l_ol[w_ol]),
            field_id = rep.int(dt$field_id[w_ol], l_ol[w_ol]),
            object_list = unlist(dt$object_list[w_ol], use.names = FALSE)
        )
        setDT(obj_fld)
    } else {
        obj_fld <- data.table(class_id = integer(0L), field_id = integer(0L), object_list = character(0L))
    }

    # for \reference-class-name
    l_rc <- lengths(dt$reference_class_name)
    w_rc <- collapse::whichv(l_rc > 0L, TRUE)
    if (length(w_rc)) {
        src_enum[w_rc] <- IDDFIELD_SOURCE$class
        rc_vals <- unlist(dt$reference_class_name[w_rc], use.names = FALSE)
        ref_cls <- list(
            reference = rc_vals,
            src_field_id = rep.int(dt$field_id[w_rc], l_rc[w_rc]),
            src_class_id = rep.int(dt$class_id[w_rc], l_rc[w_rc]),
            src_enum = rep.int(IDDFIELD_SOURCE$class, length(rc_vals))
        )
        setDT(ref_cls)
    } else {
        ref_cls <- data.table(reference = character(0L), src_field_id = integer(0L),
            src_class_id = integer(0L), src_enum = integer(0L))
    }

    # for \reference
    l_rf <- lengths(dt$reference)
    w_rf <- collapse::whichv(l_rf > 0L, TRUE)
    if (length(w_rf)) {
        is_mx <- src_enum[w_rf] == IDDFIELD_SOURCE$class
        src_enum[w_rf] <- IDDFIELD_SOURCE$field
        if (any(is_mx)) src_enum[w_rf[is_mx]] <- IDDFIELD_SOURCE$mixed
        rf_vals <- unlist(dt$reference[w_rf], use.names = FALSE)
        ref_fld <- list(
            reference = rf_vals,
            src_field_id = rep.int(dt$field_id[w_rf], l_rf[w_rf]),
            src_class_id = rep.int(dt$class_id[w_rf], l_rf[w_rf]),
            src_enum = rep.int(IDDFIELD_SOURCE$field, length(rf_vals))
        )
        setDT(ref_fld)
    } else {
        ref_fld <- data.table(reference = character(0L), src_field_id = integer(0L),
            src_class_id = integer(0L), src_enum = integer(0L))
    }

    set(dt, NULL, "src_enum", src_enum)

    # handle the case when there is neither \reference nor \reference-class-name
    if (!nrow(ref_fld) && !nrow(ref_cls)) {
        return(list(
            left = dt,
            reference = data.table(
                class_id = integer(0L), field_id = integer(0L),
                src_class_id = integer(0L), src_field_id = integer(0L),
                src_enum = integer(0L)
            )
        ))
    }

    # combine \reference and \reference-class-name
    refs <- rbindlist(list(ref_fld, ref_cls), fill = TRUE)

    # combine object list and reference
    if (!nrow(obj_fld)) {
        obj_ref <- data.table(
            class_id = integer(0L), field_id = integer(0L),
            src_class_id = integer(0L), src_field_id = integer(0L),
            src_enum = integer(0L)
        )
    } else {
        g_ref <- collapse::GRP(refs$reference, sort = FALSE, return.groups = TRUE, return.order = FALSE)
        ref_keys <- grp_group_values(g_ref)
        ref_idx_list <- collapse::gsplit(seq_len(nrow(refs)), g_ref)
        m_ol <- collapse::fmatch(obj_fld$object_list, ref_keys)
        if (!anyNA(m_ol)) {
            lens <- lengths(ref_idx_list)[m_ol]
            r_idx <- unlist(ref_idx_list[m_ol], use.names = FALSE)
            obj_ref <- list(
                class_id = rep.int(obj_fld$class_id, lens),
                field_id = rep.int(obj_fld$field_id, lens),
                src_class_id = refs$src_class_id[r_idx],
                src_field_id = refs$src_field_id[r_idx],
                src_enum = refs$src_enum[r_idx]
            )
            setDT(obj_ref)
        } else {
            obj_ref <- refs[obj_fld, on = list(reference = object_list), allow.cartesian = TRUE]
            set(obj_ref, NULL, "reference", NULL)
            setcolorder(obj_ref, c("class_id", "field_id", "src_class_id", "src_field_id", "src_enum"))
        }
    }

    # remove unuseful columns
    set(dt, NULL, c("object_list", "reference", "reference_class_name"), NULL)

    list(left = dt, reference = obj_ref)
}
# }}}

# sep_idf_lines {{{
sep_idf_lines <- function(dt, type_enum) {
    s <- dt$string
    n <- length(s)
    body <- s
    comment <- rep.int("", n)

    if (n) {
        excl_loc <- stri_locate_first_fixed(s, "!")[, 1L]
        has_excl <- collapse::whichNA(excl_loc, invert = TRUE)
        if (length(has_excl)) {
            el <- excl_loc[has_excl]

            # Inline comments (el > 1L): strip comment to form body; inline
            # comment text is unused by header/object/value parsing.
            gt1 <- collapse::whichv(el > 1L, TRUE)
            if (length(gt1)) {
                idx_gt1 <- has_excl[gt1]
                body[idx_gt1] <- stri_trim_right(stri_sub(s[idx_gt1], to = el[gt1] - 1L))
            }

            # Full-line comments / special header comments (el == 1L)
            at1 <- collapse::whichv(el, 1L)
            if (length(at1)) {
                idx_at1 <- has_excl[at1]
                s_at1 <- s[idx_at1]
                body[idx_at1] <- ""
                cmt_at1 <- stri_sub(s_at1, 2L)
                # Scan "!-" only on comment lines (lines starting with "!")
                has_spcl <- collapse::whichv(stri_detect_fixed(s_at1, "!-"), TRUE)
                if (length(has_spcl)) {
                    cmt_at1[has_spcl] <- stri_trim_left(stri_sub(cmt_at1[has_spcl], 2L))
                }
                comment[idx_at1] <- cmt_at1
            }
        }
    }

    set(dt, NULL, "body", body)
    set(dt, NULL, "comment", comment)
    dt
}
# }}}

# mark_idf_lines {{{
mark_idf_lines <- function(dt, type_enum) {
    s <- dt$string
    body <- dt$body
    comment <- dt$comment
    n <- length(s)
    type <- rep.int(type_enum$unknown, n)

    if (n) {
        # macro line
        l_m <- collapse::whichv(stri_startswith_fixed(s, "#"), TRUE)
        if (length(l_m)) {
            macro <- stri_trans_tolower(
                stringi::stri_split_regex(s[l_m], "[ \\t]+", n = 2L, omit_empty = TRUE, simplify = TRUE)[, 1L]
            )
            is_m <- macro %chin% MACRO_DICT
            if (any(is_m)) {
                m_rows <- l_m[is_m]
                type[m_rows] <- type_enum$macro
                body[m_rows] <- ""
                comment[m_rows] <- s[m_rows]
                set(dt, NULL, "body", body)
                set(dt, NULL, "comment", comment)

                parse_warn("idf", "Marco lines found", collapse::ss(dt, m_rows, check = FALSE),
                    post = paste0(
                        "Currently, IMF is not fully supported. All ",
                        "EpMacro lines will be treated as normal comments of ",
                        "the nearest downwards object."
                    )
                )
            }
        }

        # normal and special comments ("!-" is a subset of "!")
        c_rows <- collapse::whichv(stri_startswith_fixed(s, "!"), TRUE)
        if (length(c_rows)) {
            type[c_rows] <- type_enum$comment
            sp_sub <- collapse::whichv(stri_startswith_fixed(s[c_rows], "!-"), TRUE)
            if (length(sp_sub)) type[c_rows[sp_sub]] <- type_enum$special
        }

        # mark values and last value in object on remaining non-comment/macro lines
        u_rows <- collapse::whichv(type, type_enum$unknown)
        if (length(u_rows)) {
            b_u <- body[u_rows]
            is_v <- stri_endswith_fixed(b_u, ",")
            is_l <- stri_endswith_fixed(b_u, ";")
            if (any(is_v)) type[u_rows[is_v]] <- type_enum$value
            if (any(is_l)) type[u_rows[is_l]] <- type_enum$value_last

            bad_sub <- collapse::whichv(is_v | is_l, FALSE)
            if (length(bad_sub)) {
                set(dt, NULL, "type", type)
                parse_error("idf", "Invalid line found", collapse::ss(dt, u_rows[bad_sub], check = FALSE), subtype = "line")
            }
        }
    }

    set(dt, NULL, "type", type)
    dt
}
# }}}

# sep_header_options {{{
sep_header_options <- function(dt, type_enum) {
    opt <- list(idf_editor = FALSE, special_format = FALSE, view_in_ip = FALSE,
        save_format = "sorted")

    sp_rows <- collapse::whichv(dt$type, type_enum$special)
    if (!length(sp_rows)) {
        return(list(left = dt, options = opt))
    }

    cmts <- dt$comment[sp_rows]
    keep <- collapse::whichv(dt$type, type_enum$special, invert = TRUE)
    dt <- collapse::ss(dt, keep, check = FALSE)

    res <- list(left = dt, options = opt)

    s <- stri_split_fixed(cmts, " ", n = 2L, simplify = TRUE)
    headers <- stri_trans_tolower(s[, 1L])
    values <- stri_trans_tolower(s[, 2L])

    # all available options
    opts <- list(
        generator = c(idf_editor = "idfeditor"),
        option = c(
            special_format = "usespecialformat",
            view_in_ip = "viewinipunits",
            sorted = "sortedorder",
            new_top = "originalordertop",
            new_bot = "originalorderbottom"
        )
    )

    valid_hdr <- collapse::whichv(headers %chin% names(opts), TRUE)
    if (!length(valid_hdr)) return(res)

    out <- unlist(lapply(valid_hdr, function(k) {
        opt_map <- opts[[headers[[k]]]]
        vals <- stri_split_fixed(values[[k]], " ", omit_empty = TRUE)[[1L]]
        names(opt_map)[opt_map %chin% vals]
    }), use.names = FALSE)

    if (!length(out)) return(res)

    save_format <- c("sorted", "new_top", "new_bot")
    for (lgl in setdiff(out, save_format)) res$options[[lgl]] <- TRUE
    sf <- save_format[save_format %chin% out][1L]
    if (!is.na(sf)) res$options$save_format <- sf

    res
}
# }}}

# sep_object_table {{{
sep_object_table <- function(dt, type_enum, idd) {
    n <- nrow(dt)
    type <- dt$type
    body <- dt$body
    comment <- dt$comment

    # monotonic cumsum object framing (replaces roll = -Inf join)
    is_last <- type == type_enum$value_last
    last_idx <- collapse::whichv(is_last, TRUE)
    n_obj <- length(last_idx)

    if (n_obj) {
        object_id <- cumsum(is_last) + 1L - is_last
        last_pos <- last_idx[[n_obj]]
        if (last_pos < n) {
            tail_rows <- seq.int(last_pos + 1L, n)
            object_id[tail_rows] <- NA_integer_
        } else {
            tail_rows <- integer(0L)
        }
    } else {
        object_id <- rep.int(NA_integer_, n)
        tail_rows <- seq_len(n)
    }

    # check incomplete object
    if (length(tail_rows) && any(type[tail_rows] >= type_enum$value)) {
        parse_error("idf", "Incomplete object", collapse::ss(dt, tail_rows, check = FALSE), 1L, subtype = "object")
    }

    if (n_obj) {
        val_rows <- collapse::whichv(type >= type_enum$value, TRUE)
        v_oid <- object_id[val_rows]
        n_vr <- length(val_rows)
        is_first <- if (n_vr == 1L) TRUE else c(TRUE, v_oid[-1L] != v_oid[-n_vr])
        obj_first_row <- val_rows[is_first]

        b_cls <- body[obj_first_row]
        loc_c <- stri_locate_first_fixed(b_cls, ",")[, 1L]
        # in case there are invalid class names ending with semicolon
        loc_c[is.na(loc_c)] <- 0L
        len_b <- stri_length(b_cls)
        cls_nm_lwr <- stri_trim_right(stri_trans_tolower(stri_sub(b_cls, to = loc_c - 1L)))

        iv <- collapse::whichv(loc_c < len_b, TRUE)
        if (length(iv)) {
            body[obj_first_row[iv]] <- stri_trim_left(stri_sub(b_cls[iv], loc_c[iv] + 1L))
            type[obj_first_row[iv]] <- type_enum$object_value
        }
        oc <- collapse::whichv(loc_c == len_b, TRUE)
        if (length(oc)) {
            type[obj_first_row[oc]] <- type_enum$object
        }

        # non-mutating class lookup against cached lowercase names
        cls_dt <- idd$class
        cache <- get_idd_cache(idd)
        u_nm <- collapse::funique(cls_nm_lwr)
        u_m <- collapse::fmatch(u_nm, cache$class_name_lower)
        m <- if (length(u_nm) == 1L) rep.int(u_m, n_obj) else u_m[collapse::fmatch(cls_nm_lwr, u_nm)]
        obj_class_id <- cls_dt$class_id[m]
        obj_class_name <- cls_dt$class_name[m]

        # check for multiple Version
        ver_oid <- collapse::whichv(obj_class_name, "Version")
        if (length(ver_oid) > 1L) {
            err_rows <- object_id %iin% ver_oid
            parse_error("idf", "Multiple IDF versions found", collapse::ss(dt, err_rows, check = FALSE), length(ver_oid), subtype = "ver")
        }

        # check invalid class name
        invld_oid <- collapse::whichNA(obj_class_id)
        if (length(invld_oid)) {
            parse_error("idf", "Invalid class name", collapse::ss(dt, obj_first_row[invld_oid], check = FALSE), subtype = "class")
        }
    } else {
        obj_class_id <- integer(0L)
    }

    # aggregate object comments in one vectorized collapse::rsplit() pass
    obj_comments <- vector("list", n_obj)
    if (n_obj) {
        cmt_rows <- collapse::whichv(type, type_enum$comment)
        if (length(cmt_rows)) {
            if (length(tail_rows)) cmt_rows <- cmt_rows[cmt_rows <= last_pos]
            if (length(cmt_rows)) {
                cmt_oids <- object_id[cmt_rows]
                u_cmt_oids <- collapse::funique(cmt_oids)
                obj_comments[u_cmt_oids] <- collapse::rsplit(comment[cmt_rows], cmt_oids, use.names = FALSE)
            }
        }
    }

    dt_object <- list(
        object_id = seq_len(n_obj),
        class_id = obj_class_id,
        comment = obj_comments
    )
    setDT(dt_object)

    # direct obj_class_id[object_id] indexing for value-bearing rows
    keep_val <- collapse::whichv(type > type_enum$object, TRUE)
    val_oid <- object_id[keep_val]
    dt_left <- list(
        line = dt$line[keep_val],
        string = dt$string[keep_val],
        body = body[keep_val],
        object_id = val_oid,
        class_id = obj_class_id[val_oid]
    )
    setDT(dt_left)

    list(left = dt_left, object = dt_object)
}
# }}}

# get_value_table {{{
get_value_table <- function(dt, idd, escape = FALSE) {
    n_vl <- nrow(dt)
    if (!n_vl) {
        return(data.table(
            value_id = integer(0L), value_chr = character(0L), value_num = numeric(0L),
            object_id = integer(0L), field_id = integer(0L), is_name = logical(0L),
            type_enum = integer(0L), src_enum = integer(0L), class_name = character(0L),
            units = character(0L), ip_units = character(0L)
        ))
    }

    body <- dt$body

    # in case there are multiple semicolons in one line
    if (!escape) {
        n_semi <- stri_count_fixed(body, ";")
        bad_semi <- collapse::whichv(n_semi > 1L, TRUE)
        if (length(bad_semi)) {
            parse_error("idf", "Invalid line found", collapse::ss(dt, bad_semi, check = FALSE), subtype = "line")
        }
    }

    # count value number per line
    v_cnt <- stri_count_fixed(body, ",") + as.integer(stri_endswith_fixed(body, ";"))

    # offset-aligned value extraction (no sgl/con split, rbindlist, or re-sorting)
    con_idx <- collapse::whichv(v_cnt > 1L, TRUE)
    if (!length(con_idx)) {
        value_chr <- stri_trim_right(stri_sub(body, to = -2L))
        v_oid <- dt$object_id
        v_cid <- dt$class_id
        counts <- NULL
    } else {
        s_con <- stri_split_charclass(body[con_idx], "[,;]", n = v_cnt[con_idx], omit_empty = NA, tokens_only = TRUE)
        l_con <- lengths(s_con)
        counts <- rep.int(1L, n_vl)
        counts[con_idx] <- l_con
        ends <- cumsum(counts)
        starts <- ends - counts + 1L
        n_tot <- ends[[n_vl]]

        value_chr <- character(n_tot)
        sgl_idx <- collapse::whichv(v_cnt < 2L, TRUE)
        if (length(sgl_idx)) {
            value_chr[starts[sgl_idx]] <- stri_trim_right(stri_sub(body[sgl_idx], to = -2L))
        }
        con_pos <- sequence(l_con, from = starts[con_idx])
        value_chr[con_pos] <- stri_trim_both(unlist(s_con, use.names = FALSE))

        v_oid <- rep.int(dt$object_id, counts)
        v_cid <- rep.int(dt$class_id, counts)
    }

    # replace empty value with NA
    emp <- collapse::whichv(stri_isempty(value_chr), TRUE)
    if (length(emp)) value_chr[emp] <- NA_character_

    # compute per-object field count directly from monotonic object_id
    n_obs <- length(v_oid)
    is_new_o <- if (n_obs == 1L) TRUE else c(TRUE, v_oid[-1L] != v_oid[-n_obs])
    o_starts <- collapse::whichv(is_new_o, TRUE)
    n_obj <- length(o_starts)
    obs_cnt <- c(o_starts[-1L] - o_starts[-n_obj], n_obs - o_starts[[n_obj]] + 1L)
    max_oid <- v_oid[o_starts]
    max_cid <- v_cid[o_starts]

    # only use the max field index to speed up
    fld <- tryCatch(
        get_idd_field(idd, max_cid, obs_cnt,
            c("type_enum", "src_enum", "is_name", "units", "ip_units"),
            complete = TRUE
        ),
        eplusr_error_invalid_field_index = function(e) e
    )

    # issue parse error if invalid field number found
    if (inherits(fld, "eplusr_error_invalid_field_index")) {
        invld <- set(fld$data, NULL, "field_index", NULL)
        dt_max <- data.table(object_id = max_oid, class_id = max_cid, field_index = obs_cnt)
        obj <- dt_max[invld, on = c("class_id", field_index = "field_in")]$object_id

        v_line <- if (is.null(counts)) dt$line else rep.int(dt$line, counts)
        v_str <- if (is.null(counts)) dt$string else rep.int(dt$string, counts)
        dt_err <- data.table(
            line = v_line, string = v_str, object_id = v_oid,
            class_id = v_cid, field_index = sequence(obs_cnt)
        )
        msg <- gsub(" *#\\d+\\|", "-->", gsub("index", "number", fld$message))
        parse_error("idf", "Invalid field number", dt_err[J(obj), on = "object_id"], post = msg, subtype = "field")
    }

    # offset-aligned value assembly (replaces 84k-row two-column join)
    n_fld <- nrow(fld)
    out_oid <- max_oid[fld$rleid]
    if (n_fld == n_obs) {
        out_vid <- seq_len(n_obs)
        out_chr <- value_chr
    } else {
        acc_cnt <- tabulate(fld$rleid, nbins = n_obj)
        fld_starts <- cumsum(acc_cnt) - acc_cnt
        obs_pos <- sequence(obs_cnt, from = fld_starts + 1L)

        out_chr <- rep.int(NA_character_, n_fld)
        out_chr[obs_pos] <- value_chr

        out_vid <- integer(n_fld)
        out_vid[obs_pos] <- seq_len(n_obs)
        pad_pos <- collapse::whichv(out_vid, 0L)
        if (length(pad_pos)) {
            out_vid[pad_pos] <- seq.int(n_obs + 1L, length.out = length(pad_pos))
        }
    }

    # numeric conversion on numeric non-NA fields only
    out_num <- rep.int(NA_real_, n_fld)
    num_idx <- collapse::whichv(fld$type_enum <= IDDFIELD_TYPE$real & !is.na(out_chr), TRUE)
    if (length(num_idx)) {
        v_num <- suppressWarnings(as.numeric(out_chr[num_idx]))
        out_num[num_idx] <- v_num
        ok_num <- collapse::whichNA(v_num, invert = TRUE)
        if (length(ok_num)) {
            out_chr[num_idx[ok_num]] <- as.character(v_num[ok_num])
        }
    }

    res <- list(
        value_id = out_vid,
        value_chr = out_chr,
        value_num = out_num,
        object_id = out_oid,
        field_id = fld$field_id,
        is_name = fld$is_name,
        type_enum = fld$type_enum,
        src_enum = fld$src_enum,
        class_name = fld$class_name,
        units = fld$units,
        ip_units = fld$ip_units
    )
    setDT(res)
    res
}
# }}}

# update_object_name {{{
update_object_name <- function(dt_object, dt_value) {
    if (!nrow(dt_value)) return(dt_object)
    nm_rows <- collapse::whichv(dt_value$is_name, TRUE)
    if (!length(nm_rows)) {
        if (!has_names(dt_object, "object_name")) {
            return(set(dt_object, NULL, c("object_name", "object_name_lower"), NA_character_))
        } else {
            return(dt_object)
        }
    }
    nm_oid <- dt_value$object_id[nm_rows]
    nm_chr <- dt_value$value_chr[nm_rows]
    nm_lwr <- stri_trans_tolower(nm_chr)
    if (!has_names(dt_object, "object_name")) {
        set(dt_object, NULL, "object_name", NA_character_)
        set(dt_object, NULL, "object_name_lower", NA_character_)
    }
    m <- if (identical(dt_object$object_id, seq_len(nrow(dt_object)))) {
        nm_oid
    } else {
        collapse::fmatch(nm_oid, dt_object$object_id)
    }
    ok <- collapse::whichNA(m, invert = TRUE)
    if (length(ok)) {
        set(dt_object, m[ok], "object_name", nm_chr[ok])
        set(dt_object, m[ok], "object_name_lower", nm_lwr[ok])
    }
    dt_object
}
# }}}

# convert_value_unit {{{
convert_value_unit <- function(idd_env, dt_value, from, to, type = "value") {
    from <- match.arg(from, c("si", "ip"))
    to <- match.arg(to, c("si", "ip"))

    if (identical(from, to)) return(dt_value)

    if (!has_names(dt_value, "units")) {
        add_field_property(idd_env, dt_value, "units")
        on.exit(set(dt_value, NULL, "units", NULL), add = TRUE)
    }
    if (!has_names(dt_value, "ip_units")) {
        add_field_property(idd_env, dt_value, "ip_units")
        on.exit(set(dt_value, NULL, "ip_units", NULL), add = TRUE)
    }
    val <- dt_value[!is.na(value_num) & !is.na(units), list(value_id, value_num, units, ip_units)]

    if (!nrow(val)) return(dt_value)

    check_units("convert values between SI and IP units")

    val <- FIELD_UNIT_TABLE[val, on = c(si_name = "units", ip_name = "ip_units")]
    set(val, NULL, c("si_name", "ip_name"), NULL)
    setnames(val, c("si_standard_name", "ip_standard_name"), c("si", "ip"))

    val[, c("value_num") :=
        {
            s <- units::set_units(value_num, get(from)[1L], mode = "standard")
            s <- units::set_units(s, get(to)[1L], mode = "standard")
            units::drop_units(s)
        },
        by = list(si, ip)
    ]

    dt_value[val, on = "value_id", `:=`(value_num = i.value_num, value_chr = as.character(i.value_num))]

    dt_value
}
# }}}

# get_value_reference_map {{{
get_value_reference_map <- function(idd_env, src, value, all = TRUE, src_object = NULL) {
    empty <- data.table(
            object_id = integer(0L),     value_id = integer(0L),
        src_object_id = integer(0L), src_value_id = integer(0L),
        src_enum = integer(0L)
    )
    if (!nrow(value)) return(empty)

    cache <- get_idd_cache(idd_env)
    fld_dt <- idd_env$field
    idd_ref <- idd_env$reference

    get_src_enum <- function(dt, idx) {
        if (has_names(dt, "src_enum")) {
            dt$src_enum[idx]
        } else {
            fld_dt$src_enum[idd_field_id_rows(cache, fld_dt, dt$field_id[idx])]
        }
    }
    get_src_cname <- function(dt, idx) {
        if (has_names(dt, "class_name")) {
            dt$class_name[idx]
        } else if (has_names(dt, "class_id")) {
            idd_env$class$class_name[idd_class_id_rows(cache, idd_env$class, dt$class_id[idx])]
        } else if (!is.null(src_object)) {
            m <- collapse::fmatch(dt$object_id[idx], src_object$object_id)
            idd_env$class$class_name[idd_class_id_rows(cache, idd_env$class, src_object$class_id[m])]
        } else {
            abort("Internal error: 'src' must have 'class_name' or 'class_id' for class-based references.")
        }
    }

    if (!all && nrow(src) < nrow(value)) {
        if (!nrow(src)) return(empty)
        s_non_na <- collapse::whichNA(src$value_chr, invert = TRUE)
        if (!length(s_non_na)) return(empty)
        s_se <- get_src_enum(src, s_non_na)
        s_keep <- collapse::whichv(s_se > 0L, TRUE)
        if (!length(s_keep)) return(empty)
        s_idx <- s_non_na[s_keep]
        s_se <- s_se[s_keep]

        u_sfid <- collapse::funique(src$field_id[s_idx])
        r_idx <- idd_ref$src_field_id %iin% u_sfid
        if (!length(r_idx)) return(empty)

        u_tgt_fid <- collapse::funique(idd_ref$field_id[r_idx])
        v_cand <- value$field_id %iin% u_tgt_fid
        if (!length(v_cand)) return(empty)
        v_non_na <- collapse::whichNA(value$value_chr[v_cand], invert = TRUE)
        if (!length(v_non_na)) return(empty)
        v_cand <- v_cand[v_non_na]

        v_te <- if (has_names(value, "type_enum")) {
            value$type_enum[v_cand]
        } else {
            fld_dt$type_enum[idd_field_id_rows(cache, fld_dt, value$field_id[v_cand])]
        }
        v_keep <- collapse::whichv(v_te == IDDFIELD_TYPE$object_list, TRUE)
        if (!length(v_keep)) return(empty)
        v_idx <- v_cand[v_keep]

        u_vfid <- collapse::funique(value$field_id[v_idx])
        r_idx <- r_idx[idd_ref$field_id[r_idx] %iin% u_vfid]
        if (!length(r_idx)) return(empty)

        u_sfid2 <- collapse::funique(idd_ref$src_field_id[r_idx])
        s_keep2 <- src$field_id[s_idx] %iin% u_sfid2
        if (!length(s_keep2)) return(empty)
        s_idx <- s_idx[s_keep2]
        s_se <- s_se[s_keep2]
    } else {
        v_non_na <- collapse::whichNA(value$value_chr, invert = TRUE)
        if (!length(v_non_na)) return(empty)
        v_te <- if (has_names(value, "type_enum")) {
            value$type_enum[v_non_na]
        } else {
            fld_dt$type_enum[idd_field_id_rows(cache, fld_dt, value$field_id[v_non_na])]
        }
        v_keep <- collapse::whichv(v_te == IDDFIELD_TYPE$object_list, TRUE)
        if (!length(v_keep)) return(empty)
        v_idx <- v_non_na[v_keep]

        u_vfid <- collapse::funique(value$field_id[v_idx])
        r_idx <- idd_ref$field_id %iin% u_vfid

        na_res <- function() {
            if (!all) return(empty)
            res <- list(
                object_id = value$object_id[v_idx],
                value_id = value$value_id[v_idx],
                src_object_id = rep.int(NA_integer_, length(v_idx)),
                src_value_id = rep.int(NA_integer_, length(v_idx)),
                src_enum = rep.int(NA_integer_, length(v_idx))
            )
            setDT(res)
            res
        }

        if (!length(r_idx) || !nrow(src)) return(na_res())

        u_sfid <- collapse::funique(idd_ref$src_field_id[r_idx])
        s_cand <- src$field_id %iin% u_sfid
        if (!length(s_cand)) return(na_res())
        s_non_na <- collapse::whichNA(src$value_chr[s_cand], invert = TRUE)
        if (!length(s_non_na)) return(na_res())
        s_cand <- s_cand[s_non_na]

        s_se <- get_src_enum(src, s_cand)
        s_keep <- collapse::whichv(s_se > 0L, TRUE)
        if (!length(s_keep)) return(na_res())
        s_idx <- s_cand[s_keep]
        s_se <- s_se[s_keep]
    }

    val_ref_chr <- stri_trans_tolower(value$value_chr[v_idx])

    w_fld <- collapse::whichv(s_se, IDDFIELD_SOURCE$field)
    w_cls <- collapse::whichv(s_se, IDDFIELD_SOURCE$class)
    w_mix <- collapse::whichv(s_se, IDDFIELD_SOURCE$mixed)

    src_oid <- integer(0L)
    src_fid <- integer(0L)
    src_vid <- integer(0L)
    src_chr <- character(0L)
    src_enm <- integer(0L)

    if (length(w_cls)) {
        idx_c <- s_idx[w_cls]
        src_oid <- src$object_id[idx_c]
        src_fid <- src$field_id[idx_c]
        src_vid <- src$value_id[idx_c]
        src_chr <- get_src_cname(src, idx_c)
        src_enm <- rep.int(IDDFIELD_SOURCE$class, length(idx_c))
    }
    if (length(w_fld)) {
        idx_f <- s_idx[w_fld]
        src_oid <- c(src_oid, src$object_id[idx_f])
        src_fid <- c(src_fid, src$field_id[idx_f])
        src_vid <- c(src_vid, src$value_id[idx_f])
        src_chr <- c(src_chr, src$value_chr[idx_f])
        src_enm <- c(src_enm, rep.int(IDDFIELD_SOURCE$field, length(idx_f)))
    }
    if (length(w_mix)) {
        idx_m <- s_idx[w_mix]
        nm_m <- length(idx_m)
        oid_m <- src$object_id[idx_m]
        fid_m <- src$field_id[idx_m]
        vid_m <- src$value_id[idx_m]
        src_oid <- c(src_oid, oid_m, oid_m)
        src_fid <- c(src_fid, fid_m, fid_m)
        src_vid <- c(src_vid, vid_m, vid_m)
        src_chr <- c(src_chr, src$value_chr[idx_m], get_src_cname(src, idx_m))
        src_enm <- c(src_enm, rep.int(IDDFIELD_SOURCE$field, nm_m), rep.int(IDDFIELD_SOURCE$class, nm_m))
    }

    src_chr_lwr <- stri_trans_tolower(src_chr)

    # Fast C string-hash pre-filter: skip data.table joins completely if no strings match
    keep_v <- val_ref_chr %iin% src_chr_lwr
    if (!length(keep_v)) {
        if (!all) return(empty)
        res <- list(
            object_id = value$object_id[v_idx],
            value_id = value$value_id[v_idx],
            src_object_id = rep.int(NA_integer_, length(v_idx)),
            src_value_id = rep.int(NA_integer_, length(v_idx)),
            src_enum = rep.int(NA_integer_, length(v_idx))
        )
        setDT(res)
        return(res)
    }

    keep_s <- src_chr_lwr %iin% val_ref_chr[keep_v]
    v_idx_m <- v_idx[keep_v]

    val_ref <- list(
        object_id = value$object_id[v_idx_m],
        value_id = value$value_id[v_idx_m],
        value_chr = val_ref_chr[keep_v],
        field_id = value$field_id[v_idx_m]
    )
    setDT(val_ref)

    ref_sub <- list(
        field_id = idd_ref$field_id[r_idx],
        src_field_id = idd_ref$src_field_id[r_idx],
        src_enum = idd_ref$src_enum[r_idx]
    )
    setDT(ref_sub)

    val_ref_map <- ref_sub[val_ref, on = "field_id", allow.cartesian = TRUE, nomatch = NULL]

    val_src <- list(
        src_object_id = src_oid[keep_s],
        src_field_id = src_fid[keep_s],
        src_value_id = src_vid[keep_s],
        src_value_chr = src_chr_lwr[keep_s],
        src_enum = src_enm[keep_s]
    )
    setDT(val_src)

    ref <- val_ref_map[val_src, on = c(value_chr = "src_value_chr", "src_enum", "src_field_id"),
        allow.cartesian = TRUE, nomatch = NULL,
        list(object_id, value_id, src_object_id, src_value_id, src_enum)]

    if (!all) return(ref)

    all_vids <- value$value_id[v_idx]
    all_oids <- value$object_id[v_idx]
    if (collapse::any_duplicated(all_vids)) {
        return(ref[J(all_oids, all_vids), on = c("object_id", "value_id")])
    }

    matched_vids <- collapse::funique(ref$value_id)
    if (length(matched_vids) < length(all_vids)) {
        miss <- collapse::whichv(is.na(collapse::fmatch(all_vids, matched_vids)), TRUE)
        if (length(miss)) {
            ref <- rbindlist(list(
                ref,
                list(
                    object_id = all_oids[miss],
                    value_id = all_vids[miss],
                    src_object_id = rep.int(NA_integer_, length(miss)),
                    src_value_id = rep.int(NA_integer_, length(miss)),
                    src_enum = rep.int(NA_integer_, length(miss))
                )
            ))
        }
    }

    # Preserve input value row order (matching ref[J(val_ref$object_id, val_ref$value_id)])
    if (nrow(ref) > 1L) {
        pos <- collapse::fmatch(ref$value_id, all_vids)
        if (is.unsorted(pos)) ref <- ref[collapse::radixorder(pos)]
    }
    ref
}

# Selective reference map for delta dt_value against (idf_env$value + dt_value)
# without mutating or copying the full idf_env$value table
get_idf_value_reference_map <- function(idd_env, idf_env, dt_value, value = dt_value,
                                        replace_vid = FALSE, all = TRUE) {
    empty <- data.table(
            object_id = integer(0L),     value_id = integer(0L),
        src_object_id = integer(0L), src_value_id = integer(0L),
        src_enum = integer(0L)
    )
    if (!nrow(value)) return(empty)

    cache <- get_idd_cache(idd_env)
    fld_dt <- idd_env$field
    v_non_na <- collapse::whichNA(value$value_chr, invert = TRUE)
    if (!length(v_non_na)) return(empty)
    v_te <- if (has_names(value, "type_enum")) {
        value$type_enum[v_non_na]
    } else {
        fld_dt$type_enum[idd_field_id_rows(cache, fld_dt, value$field_id[v_non_na])]
    }
    v_keep <- collapse::whichv(v_te == IDDFIELD_TYPE$object_list, TRUE)
    if (!length(v_keep)) return(empty)
    v_idx <- v_non_na[v_keep]

    idd_ref <- idd_env$reference
    u_vfid <- collapse::funique(value$field_id[v_idx])
    r_idx <- idd_ref$field_id %iin% u_vfid
    if (!length(r_idx)) {
        if (!all) return(empty)
        res <- list(
            object_id = value$object_id[v_idx],
            value_id = value$value_id[v_idx],
            src_object_id = rep.int(NA_integer_, length(v_idx)),
            src_value_id = rep.int(NA_integer_, length(v_idx)),
            src_enum = rep.int(NA_integer_, length(v_idx))
        )
        setDT(res)
        return(res)
    }

    u_sfid <- collapse::funique(idd_ref$src_field_id[r_idx])

    # Extract only candidate source rows from idf_env$value and dt_value
    idf_val <- idf_env$value
    s1 <- if (nrow(idf_val)) idf_val$field_id %iin% u_sfid else integer(0L)
    if (length(s1) && replace_vid && nrow(dt_value)) {
        drop1 <- idf_val$value_id[s1] %iin% dt_value$value_id
        if (length(drop1)) s1 <- s1[-drop1]
    }
    s2 <- if (nrow(dt_value)) dt_value$field_id %iin% u_sfid else integer(0L)

    if (!length(s1) && !length(s2)) {
        return(get_value_reference_map(idd_env, dt_value[0L], value[v_idx], all = all))
    }

    parts <- list()
    if (length(s1)) {
        oid1 <- idf_val$object_id[s1]
        se1 <- fld_dt$src_enum[idd_field_id_rows(cache, fld_dt, idf_val$field_id[s1])]
        cnm1 <- rep.int(NA_character_, length(s1))
        need_c <- collapse::whichv(se1 == IDDFIELD_SOURCE$class | se1 == IDDFIELD_SOURCE$mixed, TRUE)
        if (length(need_c)) {
            m1 <- collapse::fmatch(oid1[need_c], idf_env$object$object_id)
            cnm1[need_c] <- idd_env$class$class_name[idd_class_id_rows(cache, idd_env$class, idf_env$object$class_id[m1])]
        }
        parts[[length(parts) + 1L]] <- list(
            object_id = oid1,
            field_id = idf_val$field_id[s1],
            value_id = idf_val$value_id[s1],
            value_chr = idf_val$value_chr[s1],
            src_enum = se1,
            class_name = cnm1
        )
    }
    if (length(s2)) {
        oid2 <- dt_value$object_id[s2]
        se2 <- if (has_names(dt_value, "src_enum")) {
            dt_value$src_enum[s2]
        } else {
            fld_dt$src_enum[idd_field_id_rows(cache, fld_dt, dt_value$field_id[s2])]
        }
        cnm2 <- rep.int(NA_character_, length(s2))
        need_c2 <- collapse::whichv(se2 == IDDFIELD_SOURCE$class | se2 == IDDFIELD_SOURCE$mixed, TRUE)
        if (length(need_c2)) {
            if (has_names(dt_value, "class_name")) {
                cnm2[need_c2] <- dt_value$class_name[s2[need_c2]]
            } else {
                cids2 <- if (has_names(dt_value, "class_id")) {
                    dt_value$class_id[s2[need_c2]]
                } else {
                    idf_env$object$class_id[collapse::fmatch(oid2[need_c2], idf_env$object$object_id)]
                }
                cnm2[need_c2] <- idd_env$class$class_name[idd_class_id_rows(cache, idd_env$class, cids2)]
            }
        }
        parts[[length(parts) + 1L]] <- list(
            object_id = oid2,
            field_id = dt_value$field_id[s2],
            value_id = dt_value$value_id[s2],
            value_chr = dt_value$value_chr[s2],
            src_enum = se2,
            class_name = cnm2
        )
    }

    src_sub <- if (length(parts) == 1L) {
        p <- parts[[1L]]
        setDT(p)
        p
    } else {
        rbindlist(parts)
    }

    val_sub <- if (length(v_idx) == nrow(value)) value else value[v_idx]
    get_value_reference_map(idd_env, src_sub, val_sub, all = all)
}
# }}}

# parse_issue {{{
parse_warn <- function(type = c("idf", "idd", "err", "epw"), title, data = NULL,
                        num = NULL, prefix = NULL, suffix = NULL, post = NULL,
                        stop = TRUE, subtype = NULL, loc_name = "Line") {
    parse_issue(type, title, data, num, prefix, suffix, post, stop = FALSE, subtype, loc_name)
}
parse_error <- function(type = c("idf", "idd", "err", "epw"), title, data = NULL,
                         num = NULL, prefix = NULL, suffix = NULL, post = NULL,
                         stop = TRUE, subtype = NULL, loc_name = "Line") {
    parse_issue(type, title, data, num, prefix, suffix, post, stop = TRUE, subtype, loc_name)
}
parse_issue <- function(type = c("idf", "idd", "err", "epw"), title, data = NULL,
                         num = NULL, prefix = NULL, suffix = NULL, post = NULL,
                         stop = TRUE, subtype = NULL, loc_name = "Line") {

    start_rule <- cli::rule(line = 2L)

    mes <- NULL
    if (is.data.frame(data)) {
        if (is.null(num)) {
            num <- nrow(data)
        }
        assert_names(names(data), must.include = c("line", "string"))
        mes <- paste0(data$msg_each, loc_name, " ", lpad(data$line), ": ", data$string)
        if (!is.null(prefix)) mes <- paste0(prefix, mes)
        if (!is.null(suffix)) mes <- paste0(mes, suffix)

        # only show the first 15 message
        if (length(mes) > 10L) {
            mes <- c(mes[1L:10L], "...[truncated. First 10 are shown.]")
        }

        mes <- cli::ansi_strtrim(mes)
    }

    if (stop) {
        err_title <- paste0("[ Error Type ]: ", title)
        err_num  <- paste0("[Total Number]: ", num)
    } else {
        err_title <- paste0("[Warning Type]: ", title)
        err_num  <- paste0("[Total Number]: ", num)
    }

    if (!is.null(mes)) {
        mes_rule <- cli::rule("Location", line = 1L)
        mes_line <- paste(mes, sep = "\n", collapse = "\n")
    } else {
        mes_rule <- NULL
        mes_line <- NULL
    }
    end_rule <- cli::rule(line = 2L)

    if (!is.null(post)) {
        # only show the first 10
        if (length(post) > 10L) {
            post <- c(post[1L:10L], "...[truncated. First 10 are shown.]")
        }
        post <- c(cli::rule("Detail", line = 1L), post)
    }

    all_mes <- paste0(c(start_rule, err_title, err_num, mes_rule, mes_line, post, end_rule),
        collapse = "\n")

    type <- match.arg(type)
    key <- if(stop) "ERROR" else "WARNING"
    all_mes <- paste0(paste0(toupper(type)," PARSING ", key, ".\n"), all_mes)

    type <- paste0("parse_", type)
    subtype <- if (!is.null(subtype)) paste0(type, "_", subtype)

    if (stop) {
        abort(all_mes, c(subtype, type), data = data)
    } else {
        warn(all_mes, c(subtype, type), data = data)
    }
}
# }}}

# insert_version {{{
insert_version <- function(x, ver) {
    if (is.character(x)) {
        paste0(x, "Version, ", standardize_ver(ver)[, 1L:2L], ";")
    } else if (inherits(x, "data.table") && all(has_names(x, c("line", "string")))) {
        n <- if (!nrow(x)) 0L else max(x$line)
        append_dt(x, data.table(line = n + 1L, string = paste0("Version, ", standardize_ver(ver)[, 1L:2L], ";")))
    } else {
        x
    }
}
# }}}

# vim: set fdm=marker:
