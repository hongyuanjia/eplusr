get_first_vertex_field_index <- function(ver) {
    c(
        "Zone" = 3L,

        # NOTE: handle 'Space' class added in EnergyPlus v9.6
        "BuildingSurface:Detailed" = if (ver < "9.6") 11L else 12L,
        "Wall:Detailed" = if (ver < "9.6") 10L else 11L,
        "RoofCeiling:Detailed" = if (ver < "9.6") 10L else 11L,
        "Floor:Detailed" = if (ver < "9.6") 10L else 11L,

        # NOTE: 7th 'Shading Control Name' field has been removed in EnergyPlus v9.0
        "FenestrationSurface:Detailed" = if (ver < "9.0") 11L else 10L,

        "Shading:Site:Detailed" = 4L,
        "Shading:Building:Detailed" = 4L,
        "Shading:Zone:Detailed" = 5L
    )
}

# geom_resolve_objects {{{
geom_resolve_objects <- function(
    idd_env,
    idf_env,
    class_names,
    obj_ids = NULL
) {
    obj_dt <- idf_env$object
    cls_dt <- idd_env$class
    idd_cache <- get_idd_cache(idd_env)
    if (!is.null(obj_ids)) {
        u_oid <- collapse::funique(as.integer(obj_ids))
        o_rows <- idf_object_rows(idf_env, u_oid, order = "input")
        o_rows <- o_rows[collapse::whichNA(o_rows, invert = TRUE)]
    } else {
        u_cls <- collapse::funique(class_names)
        m_c <- collapse::fmatch(u_cls, .subset2(cls_dt, "class_name"))
        cids <- .subset2(cls_dt, "class_id")[m_c[collapse::whichNA(
            m_c,
            invert = TRUE
        )]]
        o_rows <- if (length(cids)) {
            .subset2(obj_dt, "class_id") %iin% cids
        } else {
            integer(0L)
        }
    }
    if (!length(o_rows)) {
        return(list(
            object_id = integer(0L),
            object_name = character(0L),
            class_id = integer(0L),
            class_name = character(0L)
        ))
    }
    o_ids <- .subset2(obj_dt, "object_id")[o_rows]
    o_cids <- .subset2(obj_dt, "class_id")[o_rows]
    o_nms <- .subset2(obj_dt, "object_name")[o_rows]
    o_cnms <- .subset2(cls_dt, "class_name")[idd_class_id_rows(
        idd_cache,
        cls_dt,
        o_cids
    )]
    list(
        object_id = o_ids,
        object_name = o_nms,
        class_id = o_cids,
        class_name = o_cnms
    )
}
# }}}
# standardize_geom_value {{{
standardize_geom_value <- function(idd_env, idf_env, dt_value, keep = FALSE) {
    n <- nrow(dt_value)
    if (!n) {
        return(dt_value)
    }

    idd_cache <- get_idd_cache(idd_env)
    fld_dt <- idd_env$field
    fids <- .subset2(dt_value, "field_id")
    fld_rows <- idd_field_id_rows(idd_cache, fld_dt, fids)
    type_enum <- .subset2(fld_dt, "type_enum")[fld_rows]

    # Choice standardization grouped by unique field_id (avoids per-row choice lowercasing)
    i_ch <- collapse::whichv(type_enum, IDDFIELD_TYPE$choice)
    if (length(i_ch)) {
        ch_fids <- fids[i_ch]
        ch_vals <- .subset2(dt_value, "value_chr")[i_ch]
        g_fid <- collapse::GRP(
            ch_fids,
            sort = FALSE,
            return.groups = TRUE,
            return.order = FALSE
        )
        u_fids <- grp_group_values(g_fid)
        fid_grps <- collapse::gsplit(seq_along(i_ch), g_fid)
        choices_col <- .subset2(fld_dt, "choice")
        u_frows <- idd_field_id_rows(idd_cache, fld_dt, u_fids)
        for (k in seq_along(u_fids)) {
            pos <- fid_grps[[k]]
            ch <- choices_col[[u_frows[[k]]]]
            ch_lwr <- stri_trans_tolower(ch)
            sub_v <- ch_vals[pos]
            u_v <- collapse::funique(sub_v)
            m <- chmatch(stri_trans_tolower(u_v), ch_lwr)
            u_out <- if (keep) ifelse(is.na(m), u_v, ch[m]) else ch[m]
            ch_vals[pos] <- u_out[collapse::fmatch(sub_v, u_v)]
        }
        set(dt_value, i_ch, "value_chr", ch_vals)
    }

    # Reference standardization via cached ref_by_oid and O(1) idf_value_id_rows
    i_ref <- collapse::whichv(type_enum, IDDFIELD_TYPE$object_list)
    if (length(i_ref) && nrow(idf_env$reference)) {
        ref_oids <- collapse::funique(.subset2(dt_value, "object_id")[i_ref])
        r_rows <- idf_ref_rows(idf_env, ref_oids, by = "object_id")
        if (length(r_rows)) {
            ref_dt <- idf_env$reference
            r_vid <- .subset2(ref_dt, "value_id")[r_rows]
            r_svid <- .subset2(ref_dt, "src_value_id")[r_rows]
            if (collapse::any_duplicated(r_vid)) {
                keep_r <- !duplicated(r_vid, fromLast = TRUE)
                r_vid <- r_vid[keep_r]
                r_svid <- r_svid[keep_r]
            }
            m <- collapse::fmatch(.subset2(dt_value, "value_id")[i_ref], r_vid)
            ok <- collapse::whichNA(m, invert = TRUE)
            if (length(ok)) {
                src_rows <- idf_value_id_rows(idf_env, r_svid[m[ok]])
                val_dt <- idf_env$value
                src_chr <- .subset2(val_dt, "value_chr")[src_rows]
                src_num <- .subset2(val_dt, "value_num")[src_rows]
                if (keep) {
                    has_chr <- collapse::whichNA(src_chr, invert = TRUE)
                    if (length(has_chr)) {
                        set(
                            dt_value,
                            i_ref[ok[has_chr]],
                            c("value_chr", "value_num"),
                            list(src_chr[has_chr], src_num[has_chr])
                        )
                    }
                } else {
                    set(
                        dt_value,
                        i_ref[ok],
                        c("value_chr", "value_num"),
                        list(src_chr, src_num)
                    )
                }
            }
        }
    }

    dt_value
}
# }}}
# geom_pivot_meta_chr {{{
geom_pivot_meta_chr <- function(
    meta,
    extra_id_cols = "class_name",
    required_fields = NULL
) {
    oids <- .subset2(meta, "object_id")
    n <- length(oids)
    g_oid <- collapse::GRP(
        oids,
        sort = TRUE,
        return.groups = TRUE,
        return.order = FALSE
    )
    u_oid <- grp_group_values(g_oid)
    M <- length(u_oid)
    oid_gid <- g_oid$group.id
    first_pos <- g_oid$group.starts

    fnames <- .subset2(meta, "field_name")
    g_fn <- collapse::GRP(
        fnames,
        sort = TRUE,
        return.groups = TRUE,
        return.order = FALSE
    )
    u_fn <- grp_group_values(g_fn)
    fn_groups <- collapse::gsplit(seq_len(n), g_fn)

    all_fn <- if (is.null(required_fields)) {
        u_fn
    } else {
        sort(collapse::funique(c(u_fn, required_fields)))
    }
    vchr <- .subset2(meta, "value_chr")

    out <- vector("list", 1L + length(extra_id_cols) + length(all_fn))
    names(out) <- c("object_id", extra_id_cols, all_fn)
    out[["object_id"]] <- u_oid
    for (ic in extra_id_cols) {
        out[[ic]] <- .subset2(meta, ic)[first_pos]
    }
    for (fn_nm in all_fn) {
        out[[fn_nm]] <- rep.int(NA_character_, M)
    }
    for (k in seq_along(u_fn)) {
        idx <- fn_groups[[k]]
        out[[u_fn[[k]]]][oid_gid[idx]] <- vchr[idx]
    }
    setDT(out)
    out
}
# }}}

# get_geom_class {{{
get_geom_class <- function(idf, object = NULL) {
    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()

    # Find geometry and daylighting classes directly from idd_env$class + idf_env$object
    # without scanning all classes across the entire IDF.
    grp_dt <- idd_env$group
    cls_dt <- idd_env$class
    obj_cids <- collapse::funique(.subset2(idf_env$object, "class_id"))
    gids <- .subset2(grp_dt, "group_id")[collapse::fmatch(
        c("Thermal Zones and Surfaces", "Daylighting"),
        .subset2(grp_dt, "group_name")
    )]
    gids <- gids[collapse::whichNA(gids, invert = TRUE)]

    cls_names <- character(0L)
    if (length(gids) && length(obj_cids)) {
        c_gid <- .subset2(cls_dt, "group_id")
        c_cid <- .subset2(cls_dt, "class_id")
        c_nm <- .subset2(cls_dt, "class_name")
        in_obj <- c_cid %iin% obj_cids
        if (length(in_obj)) {
            for (g in gids) {
                sub_i <- in_obj[collapse::whichv(c_gid[in_obj], g)]
                if (length(sub_i)) cls_names <- c(cls_names, c_nm[sub_i])
            }
        }
    }

    if (!length(cls_names)) {
        cls <- data.table(
            category = character(0L),
            class = character(0L),
            type = character(0L),
            subtype = character(0L),
            misc = character(0L)
        )
    } else {
        parts <- stri_split_fixed(cls_names, ":", n = 3L, simplify = TRUE)
        tp <- parts[, 1L]
        subtp <- parts[, 2L]
        msc <- parts[, 3L]
        catg <- rep.int(NA_character_, length(cls_names))
        i <- tp %iin%
            c(
                "BuildingSurface",
                "Wall",
                "RoofCeiling",
                "Floor",
                "Roof",
                "Ceiling"
            )
        if (length(i)) {
            catg[i] <- "Surface"
        }
        i <- tp %iin% c("FenestrationSurface", "Window", "Door", "GlazedDoor")
        if (length(i)) {
            catg[i] <- "SubSurface"
        }
        i <- collapse::whichv(tp, "RoofCeiling")
        if (length(i)) {
            subtp[i] <- "Roof"
        }
        i <- collapse::whichv(tp, "Shading")
        if (length(i)) {
            catg[i] <- "Shading"
        }
        i <- collapse::whichv(tp, "Daylighting")
        if (length(i)) {
            catg[i] <- "Daylighting"
        }
        keep <- collapse::whichNA(catg, invert = TRUE)
        cls <- data.table(
            category = catg[keep],
            class = cls_names[keep],
            type = tp[keep],
            subtype = subtp[keep],
            misc = msc[keep]
        )
    }

    if (is.null(object)) {
        return(cls)
    }

    obj <- get_idf_object(
        idd_env,
        idf_env,
        object = object,
        ignore_case = TRUE
    )[, list(class = class_name, id = object_id, name = object_name)]

    cls[obj, on = "class", nomatch = NULL]
}
# }}}

# get_global_geom_rules {{{
get_global_geom_rules <- function(idf) {
    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()
    ggr_cid <- .subset2(idd_env$class, "class_id")[collapse::fmatch(
        "GlobalGeometryRules",
        .subset2(idd_env$class, "class_name")
    )]
    has_ggr <- !is.na(ggr_cid) &&
        any(.subset2(idf_env$object, "class_id") == ggr_cid)

    if (!has_ggr) {
        warn(
            "No 'GlobalGeometryRules' object found in current IDF. Assuming all defaults.",
            "geom_no_global_geom_rules"
        )
        rules <- list(
            starting_vertex_position = "upperleftcorner",
            vertex_entry_direction = "counterclockwise",
            coordinate_system = "relative",
            daylighting_reference_point_coordinate_system = "relative",
            rectangular_surface_coordinate_system = "relative"
        )
    } else {
        rules <- get_idf_value(
            idd_env,
            idf_env,
            "GlobalGeometryRules",
            all = TRUE,
            property = "choice"
        )
        # assign default value for missing fields
        if (any(rules$value_id < 0L)) {
            rules <- assign_idf_value_default(
                idd_env,
                idf_env,
                rules[value_id < 0L, defaulted := TRUE]
            )
            set(rules, NULL, "defaulted", NULL)
        }

        choices <- rules$choice
        rules <- setattr(as.list(rules$value_chr), "names", rules$field_name)

        for (i in seq_along(rules)) {
            if (is.na(rules[[i]])) {
                warn(
                    sprintf(
                        "Empty '%s' found in 'GlobalGeometryRules'. Assuming '%s'.",
                        names(rules[i]),
                        choices[[i]][[1L]]
                    ),
                    "geom_invalid_ggr"
                )
                rules[[i]] <- stri_trans_tolower(choices[[i]][[1L]])
            } else {
                val_lwr <- stri_trans_tolower(rules[[i]])
                if (val_lwr == "absolute") {
                    rules[[i]] <- "world"
                    val_lwr <- "world"
                }

                if (!val_lwr %chin% stri_trans_tolower(choices[[i]])) {
                    warn(
                        sprintf(
                            "Invalid '%s' found ('%s') in 'GlobalGeometryRules'. Assuming '%s'.",
                            names(rules[i]),
                            rules[[i]],
                            choices[[i]][[1L]]
                        ),
                        "geom_invalid_ggr"
                    )
                    rules[[i]] <- stri_trans_tolower(choices[[i]][[1L]])
                } else {
                    rules[[i]] <- val_lwr
                }
            }
        }

        setattr(rules, "names", lower_name(names(rules)))
    }

    rules
}
# }}}

# get_building_transformation {{{
get_building_transformation <- function(idf) {
    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()
    bldg_cid <- .subset2(idd_env$class, "class_id")[collapse::fmatch(
        "Building",
        .subset2(idd_env$class, "class_name")
    )]
    obj_rows <- if (is.na(bldg_cid)) {
        integer(0L)
    } else {
        collapse::whichv(.subset2(idf_env$object, "class_id"), bldg_cid)
    }

    if (!length(obj_rows)) {
        warn(
            "Could not find 'Building' object, assuming 0 rotation",
            "geom_no_building"
        )

        list(id = NA_integer_, name = NA_character_, north_axis = 0.0)
    } else {
        # NOTE: Always check 'Building' class when adding compatibility for new
        # EnergyPlus versions
        r1 <- obj_rows[[1L]]
        id <- .subset2(idf_env$object, "object_id")[[r1]]
        name <- .subset2(idf_env$object, "object_name")[[r1]]
        v_rows <- idf_value_rows(idf_env, id, order = "table")
        north_axis <- NA_real_
        if (length(v_rows)) {
            idd_cache <- get_idd_cache(idd_env)
            fld_dt <- idd_env$field
            v_fids <- .subset2(idf_env$value, "field_id")[v_rows]
            v_fidx <- .subset2(fld_dt, "field_index")[idd_field_id_rows(
                idd_cache,
                fld_dt,
                v_fids
            )]
            i2 <- collapse::whichv(v_fidx, 2L)
            if (length(i2)) {
                north_axis <- .subset2(idf_env$value, "value_num")[[v_rows[[i2[[
                    1L
                ]]]]]]
            }
        }

        if (is.na(north_axis)) {
            warn("North Axis unknown. Using 0.", "geom_unknown_north_axis")
            north_axis <- 0.0
        }

        list(id = id, name = name, north_axis = north_axis)
    }
}
# }}}

# get_zone_transformation {{{
get_zone_transformation <- function(idf) {
    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()
    z_cid <- .subset2(idd_env$class, "class_id")[collapse::fmatch(
        "Zone",
        .subset2(idd_env$class, "class_name")
    )]
    obj_rows <- if (is.na(z_cid)) {
        integer(0L)
    } else {
        collapse::whichv(.subset2(idf_env$object, "class_id"), z_cid)
    }

    if (!length(obj_rows)) {
        zone <- data.table(
            id = integer(),
            name = character(),
            x = double(),
            y = double(),
            z = double(),
            dir_relative_north = double()
        )
    } else {
        z_ids <- .subset2(idf_env$object, "object_id")[obj_rows]
        if (length(z_ids) > 1L && !is.null(priv$m_log$order)) {
            ord_dt <- data.table(object_id = z_ids)
            add_idf_object_rank(ord_dt, priv$m_log$order)
            rnk <- .subset2(ord_dt, "object_rank")
            if (is.unsorted(rnk)) {
                ord <- collapse::radixorder(rnk, z_ids)
                obj_rows <- obj_rows[ord]
                z_ids <- z_ids[ord]
            }
        }
        z_nms <- .subset2(idf_env$object, "object_name")[obj_rows]
        n_z <- length(z_ids)

        idd_cache <- get_idd_cache(idd_env)
        fld_dt <- idd_env$field
        z_frows <- if (idd_cache$can_index_field) {
            seq.int(
                idd_cache$field_offset[[z_cid]] + 1L,
                idd_cache$field_end[[z_cid]]
            )
        } else {
            collapse::whichv(.subset2(fld_dt, "class_id"), z_cid)
        }
        z_fnms <- .subset2(fld_dt, "field_name")[z_frows]
        z_fids_all <- .subset2(fld_dt, "field_id")[z_frows]
        req_fnms <- c(
            "X Origin",
            "Y Origin",
            "Z Origin",
            "Direction of Relative North"
        )
        req_fids <- z_fids_all[collapse::fmatch(req_fnms, z_fnms)]

        x_v <- rep.int(NA_real_, n_z)
        y_v <- rep.int(NA_real_, n_z)
        z_v <- rep.int(NA_real_, n_z)
        dir_v <- rep.int(NA_real_, n_z)

        v_rows <- idf_value_rows(idf_env, z_ids, order = "table")
        if (length(v_rows)) {
            val_dt <- idf_env$value
            v_fids <- .subset2(val_dt, "field_id")[v_rows]
            sub_k <- v_fids %iin% req_fids
            if (length(sub_k)) {
                vr <- v_rows[sub_k]
                vf <- v_fids[sub_k]
                vo <- .subset2(val_dt, "object_id")[vr]
                vn <- .subset2(val_dt, "value_num")[vr]
                m_z <- collapse::fmatch(vo, z_ids)
                ix <- collapse::whichv(vf, req_fids[[1L]])
                if (length(ix)) {
                    x_v[m_z[ix]] <- vn[ix]
                }
                iy <- collapse::whichv(vf, req_fids[[2L]])
                if (length(iy)) {
                    y_v[m_z[iy]] <- vn[iy]
                }
                iz <- collapse::whichv(vf, req_fids[[3L]])
                if (length(iz)) {
                    z_v[m_z[iz]] <- vn[iz]
                }
                id_n <- collapse::whichv(vf, req_fids[[4L]])
                if (length(id_n)) dir_v[m_z[id_n]] <- vn[id_n]
            }
        }

        zone <- data.table(
            id = z_ids,
            name = z_nms,
            x = x_v,
            y = y_v,
            z = z_v,
            dir_relative_north = dir_v
        )
        if (anyNA(x_v) || anyNA(y_v) || anyNA(z_v)) {
            mis_i <- collapse::whichv(
                is.na(x_v) | is.na(y_v) | is.na(z_v),
                TRUE
            )
            warn(
                paste0(
                    "Zone below has unknown origin. (0, 0, 0) will be used:\n",
                    collapse_chr(z_nms[mis_i])
                ),
                "geom_no_zone_origin"
            )
            i <- collapse::whichNA(zone$x)
            if (length(i)) {
                set(zone, i, "x", 0.0)
            }
            i <- collapse::whichNA(zone$y)
            if (length(i)) {
                set(zone, i, "y", 0.0)
            }
            i <- collapse::whichNA(zone$z)
            if (length(i)) set(zone, i, "z", 0.0)
        }

        if (anyNA(dir_v)) {
            warn(
                paste0(
                    "Zone below has unknown direction of relative North. 0 will be used:\n",
                    collapse_chr(z_nms[collapse::whichNA(dir_v)])
                ),
                "geom_no_zone_north"
            )

            i <- collapse::whichNA(zone$dir_relative_north)
            if (length(i)) set(zone, i, "dir_relative_north", 0.0)
        }
    }
    zone
}
# }}}

get_spaces <- function(idf) {
    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()
    sp_cid <- .subset2(idd_env$class, "class_id")[collapse::fmatch(
        "Space",
        .subset2(idd_env$class, "class_name")
    )]
    has_sp <- !is.na(sp_cid) &&
        any(.subset2(idf_env$object, "class_id") == sp_cid)

    if (!has_sp) {
        space <- data.table(
            id = integer(),
            name = character(),
            type = character(),
            zone = character()
        )
    } else {
        space <- get_idf_value(
            idd_env,
            idf_env,
            class = "Space",
            field = c("Name", "Zone Name", "Space Type")
        )
        space <- standardize_geom_value(idd_env, idf_env, space, keep = FALSE)
        space <- geom_pivot_meta_chr(
            space,
            extra_id_cols = character(0L),
            required_fields = c("Name", "Space Type", "Zone Name")
        )
        setnames(space, lower_name(names(space)))
        setcolorder(space, c("object_id", "name", "space_type", "zone_name"))
        setnames(space, c("id", "name", "type", "zone"))
        setattr(space, "sorted", "id")
    }
    space
}

# extract_geom {{{
extract_geom <- function(idf, object = NULL, geom_class = NULL) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf, object)
    }

    # get current global geometry rules
    rules <- get_global_geom_rules(idf)

    # convert to counter clockwise vertex entry direction
    if (rules$vertex_entry_direction == "clockwise") {
        warn(paste(
            "'Clockwise' vertex entry direction found in 'GlobalGeometryRules'.",
            "All vertices will be changed to 'Counterclockwise' direction."
        ))
        idf <- reverse_idf_detailed_vertices(idf, geom_class)
        rules$vertex_entry_direction <- "counterclockwise"
    }

    # extract surface data
    surface <- extract_geom_surface(idf, geom_class)

    # extract subsurface data
    subsurface <- extract_geom_subsurface(idf, geom_class, surface = surface)

    # extract shading data
    shading <- extract_geom_shading(idf, geom_class, subsurface = subsurface)

    # extract daylighting reference point data
    dayl_pnts <- extract_geom_daylighting_point(idf, geom_class)

    # merge all vertices
    vertices <- rbindlist(list(
        surface$vertices,
        subsurface$vertices,
        shading$vertices,
        dayl_pnts$vertices
    ))
    if (nrow(vertices)) {
        setindexv(vertices, "id")
    }

    # building transformation
    building <- get_building_transformation(idf)

    # zone transformation
    zone <- get_zone_transformation(idf)

    # spaces
    space <- get_spaces(idf)

    list(
        rules = rules,
        building = building,
        zone = zone,
        space = space,
        surface = surface$meta,
        subsurface = subsurface$meta,
        shading = shading$meta,
        daylighting_point = dayl_pnts$meta,
        vertices = vertices
    )
}
# }}}

# geom_combine_detailed_simple {{{
geom_combine_detailed_simple <- function(detailed, simple) {
    if (!nrow(simple$meta)) {
        meta <- detailed$meta
        vertices <- detailed$vertices
    } else if (!nrow(detailed$meta)) {
        meta <- simple$meta
        vertices <- simple$vertices
    } else {
        meta <- rbindlist(list(detailed$meta, simple$meta))
        vertices <- rbindlist(list(detailed$vertices, simple$vertices))
    }
    if (nrow(meta)) {
        if (!is.null(attr(meta, "sorted"))) {
            setattr(meta, "sorted", NULL)
        }
        if (!is.null(attr(vertices, "sorted"))) {
            setattr(vertices, "sorted", NULL)
        }
        if (is.unsorted(.subset2(meta, "id"))) {
            setorderv(meta, "id")
        }
        if (is.unsorted(.subset2(vertices, "id"))) setorderv(vertices, "id")
    }
    list(meta = meta, vertices = vertices)
}
# }}}

# extract_geom_surface {{{
extract_geom_surface <- function(idf, geom_class = NULL, object = NULL) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf, object)
    }

    if (!nrow(geom_class)) {
        return(list(meta = data.table(), vertices = data.table()))
    }

    detailed <- extract_geom_surface_detailed(idf, geom_class)
    simple <- extract_geom_surface_simple(idf, geom_class)

    geom_combine_detailed_simple(detailed, simple)
}
# }}}

# extract_geom_surface_detailed {{{
extract_geom_surface_detailed <- function(
    idf,
    geom_class = NULL,
    object = NULL
) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf, object)
    }
    geom_class <- geom_class[intersect(
        collapse::whichv(geom_class$category, "Surface"),
        collapse::whichv(geom_class$subtype, "Detailed")
    )]

    if (!nrow(geom_class)) {
        return(list(meta = data.table(), vertices = data.table()))
    }

    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()

    # NOTE: handle 'Space' class added in EnergyPlus v9.6
    has_space <- idf$version() > "9.5"

    # fields needed
    fld <- get_idd_field(
        idd_env,
        "BuildingSurface:Detailed",
        # NOTE: Always check 'BuildingSurface:Detailed' class when adding
        # compatibility for new EnergyPlus versions
        c(1:8, if (has_space) 9L)
    )$field_name

    # direct value slice via idf_value_rows + idd_field_id_rows
    objs <- geom_resolve_objects(
        idd_env,
        idf_env,
        geom_class$class,
        geom_class$id
    )
    v_rows <- idf_value_rows(idf_env, objs$object_id, order = "table")
    val_dt <- idf_env$value
    fld_dt <- idd_env$field
    idd_cache <- get_idd_cache(idd_env)

    v_oids <- .subset2(val_dt, "object_id")[v_rows]
    v_fids <- .subset2(val_dt, "field_id")[v_rows]
    frows <- idd_field_id_rows(idd_cache, fld_dt, v_fids)
    egrp <- .subset2(fld_dt, "extensible_group")[frows]
    fnms <- .subset2(fld_dt, "field_name")[frows]

    is_ext <- egrp > 0L
    m_idx <- collapse::whichv(!is_ext & fnms %chin% fld, TRUE)
    v_idx <- collapse::whichv(is_ext, TRUE)

    # meta
    o_map <- collapse::fmatch(v_oids[m_idx], objs$object_id)
    meta <- list(
        object_id = v_oids[m_idx],
        class_name = objs$class_name[o_map],
        field_id = v_fids[m_idx],
        field_name = fnms[m_idx],
        value_id = .subset2(val_dt, "value_id")[v_rows[m_idx]],
        value_chr = .subset2(val_dt, "value_chr")[v_rows[m_idx]],
        value_num = .subset2(val_dt, "value_num")[v_rows[m_idx]]
    )
    setDT(meta)
    meta <- standardize_geom_value(idd_env, idf_env, meta, keep = FALSE)
    meta <- geom_pivot_meta_chr(
        meta,
        extra_id_cols = "class_name",
        required_fields = fld
    )
    setnames(meta, lower_name(names(meta)))
    meta[
        geom_class[!J("Detailed"), on = "subtype"],
        on = c(class_name = "class"),
        surface_type := i.subtype
    ]
    if (!has_space) {
        set(meta, NULL, "space_name", NA_character_)
    }
    setcolorder(
        meta,
        c(
            "object_id",
            "name",
            "class_name",
            "surface_type",
            "construction_name",
            "space_name",
            "zone_name"
        )
    )
    # a surface will be an adiabatic one if the outside boundary condition
    # object is itself
    meta[
        name == outside_boundary_condition_object,
        `:=`(
            outside_boundary_condition = "Adiabatic",
            outside_boundary_condition_object = NA_character_
        )
    ]
    setnames(meta, c("object_id", "class_name"), c("id", "class"))

    # vertices (direct 3-stride slice without constructing intermediate DT)
    vertices <- extract_detailed_vertices_from_vecs(
        oids = v_oids[v_idx],
        egrp = egrp[v_idx],
        fidx = .subset2(fld_dt, "field_index")[frows[v_idx]],
        vnum = .subset2(val_dt, "value_num")[v_rows[v_idx]]
    )

    list(meta = meta, vertices = vertices)
}
# }}}

# extract_geom_surface_simple {{{
extract_geom_surface_simple <- function(idf, geom_class = NULL, object = NULL) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf, object)
    }
    geom_class <- geom_class[category == "Surface" & subtype != "Detailed"]

    if (!nrow(geom_class)) {
        return(list(meta = data.table(), vertices = data.table()))
    }

    # extract data
    dt <- get_idf_value(
        get_priv_env(idf)$idd_env(),
        get_priv_env(idf)$idf_env(),
        class = geom_class$class,
        object = geom_class$id,
        all = TRUE
    )

    dt <- standardize_idf_value(
        get_priv_env(idf)$idd_env(),
        get_priv_env(idf)$idf_env(),
        dt,
        keep = FALSE
    )

    # add surface type
    dt[geom_class, on = c("class_name" = "class"), surface_type := i.type]

    # use "height" for all
    dt[surface_type != "Wall" & field_name == "Width", field_name := "Height"]

    # change to wide
    dt <- dcast.data.table(
        dt,
        object_id + class_name + surface_type ~ field_name,
        value.var = "value_chr"
    )

    # rename
    setnames(dt, lower_name(names(dt)))

    # in case there is no '*.Interzone'
    if (!"outside_boundary_condition_object" %chin% names(dt)) {
        set(dt, NULL, "outside_boundary_condition_object", NA_character_)
    }

    # rename
    setnames(
        dt,
        paste0("starting_", c("x", "y", "z"), "_coordinate"),
        c("x0", "y0", "z0")
    )
    setnames(dt, c("azimuth_angle", "tilt_angle"), c("azimuth", "tilt"))

    # format numeric fields
    cols <- c("azimuth", "tilt", "length", "height", "x0", "y0", "z0")
    dt[, c(cols) := lapply(.SD, as.numeric), .SDcols = cols]

    # calculate vertices
    vertices <- get_vertices_from_specs(
        dt$azimuth,
        dt$tilt,
        dt$length,
        dt$height,
        dt$x0,
        dt$y0,
        dt$z0
    )
    vertices <- data.table(
        id = rep(dt$object_id, each = 4L),
        index = rep(1:4, nrow(dt)),
        x = round(as.numeric(t(matrix(unlist(vertices$x), ncol = 4L))), 4L),
        y = round(as.numeric(t(matrix(unlist(vertices$y), ncol = 4L))), 4L),
        z = round(as.numeric(t(matrix(unlist(vertices$z), ncol = 4L))), 4L)
    )

    # extract meta
    set(
        dt,
        NULL,
        c("azimuth", "tilt", "length", "height", "x0", "y0", "z0"),
        NULL
    )

    # complete column
    set(
        geom_class,
        NULL,
        c("outside_boundary_condition", "sun_exposure", "wind_exposure"),
        list(NA_character_, NA_character_, NA_character_)
    )
    i <- geom_class$subtype %iin% c("Exterior", "")
    if (length(i)) {
        set(
            geom_class,
            i,
            c("outside_boundary_condition", "sun_exposure", "wind_exposure"),
            list("Outdoors", "SunExposed", "WindExposed")
        )
    }
    i <- geom_class$subtype %iin% c("Adiabatic", "Ground", "GroundContact")
    if (length(i)) {
        set(
            geom_class,
            i,
            c("outside_boundary_condition", "sun_exposure", "wind_exposure"),
            list(
                gsub("Contact", "", geom_class$subtype[i], fixed = TRUE),
                "NoSun",
                "NoWind"
            )
        )
    }
    i <- collapse::whichv(geom_class$subtype, "Interzone")
    if (length(i)) {
        set(
            geom_class,
            i,
            c("outside_boundary_condition", "sun_exposure", "wind_exposure"),
            list("Surface", "NoSun", "NoWind")
        )
    }

    dt[
        geom_class,
        on = c("class_name" = "class"),
        `:=`(
            outside_boundary_condition = i.outside_boundary_condition,
            sun_exposure = i.sun_exposure,
            wind_exposure = i.wind_exposure
        )
    ]

    # NOTE: handle 'Space' class added in EnergyPlus v9.6
    has_space <- idf$version() > "9.5"
    if (!has_space) {
        set(dt, NULL, "space_name", NA_character_)
    }
    setnames(dt, c("object_id", "class_name"), c("id", "class"))
    setcolorder(
        dt,
        c(
            "id",
            "name",
            "class",
            "surface_type",
            "construction_name",
            "space_name",
            "zone_name",
            "outside_boundary_condition"
        )
    )
    list(meta = dt, vertices = vertices)
}
# }}}

# extract_geom_subsurface {{{
extract_geom_subsurface <- function(
    idf,
    geom_class = NULL,
    object = NULL,
    surface = NULL
) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf, object)
    }

    if (!nrow(geom_class)) {
        return(list(meta = data.table(), vertices = data.table()))
    }

    detailed <- extract_geom_subsurface_detailed(idf, geom_class)
    simple <- extract_geom_subsurface_simple(idf, geom_class, surface = surface)

    geom_combine_detailed_simple(detailed, simple)
}
# }}}

# extract_geom_subsurface_detailed {{{
extract_geom_subsurface_detailed <- function(
    idf,
    geom_class = NULL,
    object = NULL
) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf, object)
    }

    # currently only 'FenestrationSurface:Detailed' is the detailed geometry
    geom_class <- geom_class[intersect(
        collapse::whichv(geom_class$category, "SubSurface"),
        collapse::whichv(geom_class$subtype, "Detailed")
    )]

    if (!nrow(geom_class)) {
        return(list(meta = data.table(), vertices = data.table()))
    }

    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()

    # direct value slice via idf_value_rows + idd_field_id_rows
    objs <- geom_resolve_objects(
        idd_env,
        idf_env,
        geom_class$class,
        geom_class$id
    )
    v_rows <- idf_value_rows(idf_env, objs$object_id, order = "table")
    val_dt <- idf_env$value
    fld_dt <- idd_env$field
    idd_cache <- get_idd_cache(idd_env)

    v_oids <- .subset2(val_dt, "object_id")[v_rows]
    v_fids <- .subset2(val_dt, "field_id")[v_rows]
    frows <- idd_field_id_rows(idd_cache, fld_dt, v_fids)
    v_fidx <- .subset2(fld_dt, "field_index")[frows]
    fnms <- .subset2(fld_dt, "field_name")[frows]

    # meta: fields 1:5
    # NOTE: Always check 'FenestrationSurface:Detailed' class when adding
    # compatibility for new EnergyPlus versions
    req_flds <- get_idd_field(
        idd_env,
        "FenestrationSurface:Detailed",
        1:5
    )$field_name
    m_idx <- collapse::whichv(v_fidx <= 5L, TRUE)
    o_map <- collapse::fmatch(v_oids[m_idx], objs$object_id)
    meta <- list(
        object_id = v_oids[m_idx],
        class_name = objs$class_name[o_map],
        field_id = v_fids[m_idx],
        field_name = fnms[m_idx],
        value_id = .subset2(val_dt, "value_id")[v_rows[m_idx]],
        value_chr = .subset2(val_dt, "value_chr")[v_rows[m_idx]],
        value_num = .subset2(val_dt, "value_num")[v_rows[m_idx]]
    )
    setDT(meta)
    meta <- standardize_geom_value(idd_env, idf_env, meta, keep = FALSE)
    meta <- geom_pivot_meta_chr(
        meta,
        extra_id_cols = "class_name",
        required_fields = req_flds
    )
    setnames(meta, lower_name(names(meta)))
    setcolorder(
        meta,
        c(
            "object_id",
            "name",
            "class_name",
            "surface_type",
            "construction_name"
        )
    )
    setnames(meta, c("object_id", "class_name"), c("id", "class"))

    # vertices: dense 4-vertex scatter (handles triangles and quads without all=TRUE padding)
    fldid_start <- get_first_vertex_field_index(idf$version())[[
        "FenestrationSurface:Detailed"
    ]]
    f_end <- fldid_start + 11L
    u_oid <- .subset2(meta, "id")
    n_obj <- length(u_oid)
    v_x <- rep.int(NA_real_, n_obj * 4L)
    v_y <- rep.int(NA_real_, n_obj * 4L)
    v_z <- rep.int(NA_real_, n_obj * 4L)

    v_sub <- collapse::whichv(v_fidx >= fldid_start & v_fidx <= f_end, TRUE)
    if (length(v_sub)) {
        oid_pos <- collapse::fmatch(v_oids[v_sub], u_oid)
        rel <- v_fidx[v_sub] - fldid_start
        vtx_idx <- rel %/% 3L
        coord <- rel %% 3L
        slot <- (oid_pos - 1L) * 4L + vtx_idx + 1L
        vv <- .subset2(val_dt, "value_num")[v_rows[v_sub]]
        ix <- collapse::whichv(coord, 0L)
        if (length(ix)) {
            v_x[slot[ix]] <- vv[ix]
        }
        iy <- collapse::whichv(coord, 1L)
        if (length(iy)) {
            v_y[slot[iy]] <- vv[iy]
        }
        iz <- collapse::whichv(coord, 2L)
        if (length(iz)) v_z[slot[iz]] <- vv[iz]
    }

    vertices <- data.table(
        id = rep(u_oid, each = 4L),
        index = rep.int(1:4, n_obj),
        x = v_x,
        y = v_y,
        z = v_z
    )

    # A triangle has a fully blank fourth XYZ group, regardless of the value in
    # Number of Vertices. Keep partially populated groups for validation below.
    drop4 <- collapse::whichv(
        vertices$index == 4L & is.na(v_x) & is.na(v_y) & is.na(v_z),
        TRUE
    )
    if (length(drop4)) {
        vertices <- collapse::ss(
            vertices,
            seq_len(nrow(vertices))[-drop4],
            check = FALSE
        )
    }
    if (
        any(
            !is.finite(vertices$x) |
                !is.finite(vertices$y) |
                !is.finite(vertices$z)
        )
    ) {
        abort(
            "'FenestrationSurface:Detailed' objects must contain three or four complete, finite XYZ vertex groups.",
            "invalid_geom_vertices"
        )
    }

    list(meta = meta, vertices = vertices)
}
# }}}

# extract_geom_subsurface_simple {{{
extract_geom_subsurface_simple <- function(
    idf,
    geom_class = NULL,
    object = NULL,
    surface = NULL
) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf, object)
    }
    geom_class <- geom_class[category == "SubSurface" & subtype != "Detailed"]

    if (!nrow(geom_class)) {
        return(list(meta = data.table(), vertices = data.table()))
    }

    # extract data
    dt <- get_idf_value(
        get_priv_env(idf)$idd_env(),
        get_priv_env(idf)$idf_env(),
        class = geom_class$class,
        object = geom_class$id,
        all = TRUE
    )

    dt <- standardize_idf_value(
        get_priv_env(idf)$idd_env(),
        get_priv_env(idf)$idf_env(),
        dt,
        keep = FALSE
    )

    # remove uncessary fields
    drop <- dt$field_name %iin%
        c("Frame and Divider Name", "Multiplier", "Shading Control Name")
    if (length(drop)) {
        dt <- dt[-drop]
    }

    # change to wide
    dt <- dcast.data.table(
        dt,
        object_id + class_name ~ field_name,
        value.var = "value_chr"
    )

    # rename
    setnames(dt, lower_name(names(dt)))

    # in case there is no '*.Interzone'
    if (!"outside_boundary_condition_object" %chin% names(dt)) {
        set(dt, NULL, "outside_boundary_condition_object", NA_character_)
    }

    # rename
    setnames(dt, paste0("starting_", c("x", "z"), "_coordinate"), c("x0", "z0"))

    # format numeric fields
    cols <- c("length", "height", "x0", "z0")
    dt[, c(cols) := lapply(.SD, as.numeric), .SDcols = cols]

    # vertices
    # remove ones that have incomplete data
    vertices <- dt[,
        by = "object_id",
        list(
            index = 1:4,
            x = c(x0, x0, x0 + length, x0 + length),
            y = c(z0 + height, z0, z0, z0 + height),
            z = 0.0
        )
    ]
    setnames(vertices, "object_id", "id")

    # meta
    meta <- set(dt, NULL, cols, NULL)
    # add surface type
    meta[geom_class, on = c("class_name" = "class"), surface_type := i.type]
    # rename
    setnames(meta, c("object_id", "class_name"), c("id", "class"))
    setcolorder(
        meta,
        c(
            "id",
            "name",
            "class",
            "surface_type",
            "construction_name",
            "building_surface_name",
            "outside_boundary_condition_object"
        )
    )

    # get parent surface vertices
    nm_surface <- meta[
        J(unique(vertices$id)),
        on = "id",
        unique(building_surface_name)
    ]
    if (is.null(surface)) {
        surface <- extract_geom_surface(idf, object = nm_surface)
    } else {
        surface$meta <- surface$meta[J(nm_surface), on = "name"]
        surface$vertices <- surface$vertices[surface$meta, on = "id"]
    }

    # get transformation from face coordinates to zone
    surface$trans <- align_face(surface$vertices)

    # add surface name for matching
    surface$trans[surface$meta, on = "id", building_surface_name := i.name]
    vertices[meta, on = "id", building_surface_name := i.building_surface_name]

    # transform
    vertices[surface$trans, on = "building_surface_name", "trans" := i.trans][,
        by = "id",
        c("x", "y", "z") := {
            if (is.null(trans[[1L]])) {
                list(NA_real_, NA_real_, NA_real_)
            } else {
                vert <- apply(
                    matrix(c(x, y, z, rep(1.0, .N)), ncol = 4L),
                    1,
                    function(x) trans[[1L]] %*% x
                )[1:3, ]
                list(vert[1L, ], vert[2L, ], vert[3L, ])
            }
        }
    ]
    set(vertices, NULL, c("building_surface_name", "trans"), NULL)

    list(meta = meta, vertices = vertices)
}
# }}}

# extract_geom_shading {{{
extract_geom_shading <- function(
    idf,
    geom_class = NULL,
    object = NULL,
    subsurface = NULL
) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf, object)
    }

    if (!nrow(geom_class)) {
        return(list(meta = data.table(), vertices = data.table()))
    }

    detailed <- extract_geom_shading_detailed(idf, geom_class)
    simple <- extract_geom_shading_simple(
        idf,
        geom_class,
        subsurface = subsurface
    )

    geom_combine_detailed_simple(detailed, simple)
}
# }}}

# extract_geom_shading_detailed {{{
extract_geom_shading_detailed <- function(
    idf,
    geom_class = NULL,
    object = NULL
) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf, object)
    }
    geom_class <- geom_class[intersect(
        collapse::whichv(geom_class$category, "Shading"),
        collapse::whichv(geom_class$misc, "Detailed")
    )]

    if (!nrow(geom_class)) {
        return(list(meta = data.table(), vertices = data.table()))
    }

    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()

    # direct value slice via idf_value_rows + idd_field_id_rows
    objs <- geom_resolve_objects(
        idd_env,
        idf_env,
        geom_class$class,
        geom_class$id
    )
    v_rows <- idf_value_rows(idf_env, objs$object_id, order = "table")
    val_dt <- idf_env$value
    fld_dt <- idd_env$field
    idd_cache <- get_idd_cache(idd_env)

    v_oids <- .subset2(val_dt, "object_id")[v_rows]
    v_fids <- .subset2(val_dt, "field_id")[v_rows]
    frows <- idd_field_id_rows(idd_cache, fld_dt, v_fids)
    egrp <- .subset2(fld_dt, "extensible_group")[frows]
    fnms <- .subset2(fld_dt, "field_name")[frows]

    is_ext <- egrp > 0L
    m_idx <- collapse::whichv(
        !is_ext & fnms %chin% c("Name", "Base Surface Name"),
        TRUE
    )
    v_idx <- collapse::whichv(is_ext, TRUE)

    # meta
    o_map <- collapse::fmatch(v_oids[m_idx], objs$object_id)
    meta <- list(
        object_id = v_oids[m_idx],
        class_name = objs$class_name[o_map],
        field_id = v_fids[m_idx],
        field_name = fnms[m_idx],
        value_id = .subset2(val_dt, "value_id")[v_rows[m_idx]],
        value_chr = .subset2(val_dt, "value_chr")[v_rows[m_idx]],
        value_num = .subset2(val_dt, "value_num")[v_rows[m_idx]]
    )
    setDT(meta)
    meta <- standardize_geom_value(idd_env, idf_env, meta, keep = FALSE)
    meta <- geom_pivot_meta_chr(meta, extra_id_cols = "class_name")
    setnames(meta, lower_name(names(meta)))
    # in case there is no Shading:Zone:Detailed
    if (!"base_surface_name" %chin% names(meta)) {
        set(meta, NULL, "base_surface_name", NA_character_)
    }
    meta[
        geom_class,
        on = c(class_name = "class"),
        surface_type := paste0(i.subtype, "Shading")
    ]
    setcolorder(
        meta,
        c(
            "object_id",
            "name",
            "class_name",
            "surface_type",
            "base_surface_name"
        )
    )
    setnames(
        meta,
        c("id", "name", "class", "surface_type", "base_surface_name")
    )

    # vertices
    vertices <- extract_detailed_vertices_from_vecs(
        oids = v_oids[v_idx],
        egrp = egrp[v_idx],
        fidx = .subset2(fld_dt, "field_index")[frows[v_idx]],
        vnum = .subset2(val_dt, "value_num")[v_rows[v_idx]]
    )

    list(meta = meta, vertices = vertices)
}
# }}}

# extract_detailed_vertices_from_vecs {{{
extract_detailed_vertices_from_vecs <- function(oids, egrp, fidx, vnum) {
    n <- length(oids)
    if (!n) {
        return(data.table(
            id = integer(),
            index = integer(),
            x = double(),
            y = double(),
            z = double()
        ))
    }

    if (is.unsorted(oids)) {
        ord <- collapse::radixorder(oids, egrp, fidx)
        oids <- oids[ord]
        egrp <- egrp[ord]
        fidx <- fidx[ord]
        vnum <- vnum[ord]
    }

    if (n %% 3L == 0L) {
        i1 <- seq.int(1L, n, by = 3L)
        i2 <- i1 + 1L
        i3 <- i1 + 2L
        if (all(oids[i1] == oids[i3] & egrp[i1] == egrp[i3])) {
            return(data.table(
                id = oids[i1],
                index = egrp[i1],
                x = vnum[i1],
                y = vnum[i2],
                z = vnum[i3]
            ))
        }
    }

    vertices <- data.table(
        object_id = oids,
        extensible_group = egrp,
        value_num = vnum
    )
    vertices[,
        by = c("object_id", "extensible_group"),
        extensible_group_index := seq_len(.N)
    ]
    vertices <- dcast.data.table(
        vertices,
        object_id + extensible_group ~ extensible_group_index,
        value.var = "value_num"
    )
    for (col in c("1", "2", "3")) {
        if (!col %chin% names(vertices)) set(vertices, NULL, col, NA_real_)
    }
    setcolorder(vertices, c("object_id", "extensible_group", "1", "2", "3"))
    setnames(vertices, c("id", "index", "x", "y", "z"))
    vertices
}
# }}}

# extract_geom_shading_simple {{{
extract_geom_shading_simple <- function(
    idf,
    geom_class = NULL,
    object = NULL,
    subsurface = NULL
) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf, object)
    }
    geom_class <- geom_class[category == "Shading" & misc != "Detailed"]

    if (!nrow(geom_class)) {
        return(list(meta = data.table(), vertices = data.table()))
    }

    # extract data
    dt <- get_idf_value(
        get_priv_env(idf)$idd_env(),
        get_priv_env(idf)$idf_env(),
        class = geom_class$class,
        object = geom_class$id,
        all = TRUE
    )

    dt <- standardize_idf_value(
        get_priv_env(idf)$idd_env(),
        get_priv_env(idf)$idf_env(),
        dt,
        keep = FALSE
    )

    # add surface type
    dt[
        geom_class,
        on = c("class_name" = "class"),
        surface_type := paste0(i.subtype, "Shading")
    ]

    # Site and Building shadings {{{
    meta_shade <- data.table()
    vertices_shade <- data.table()
    if (any(c("Site", "Building") %chin% geom_class$subtype)) {
        shade <- dt[
            surface_type %chin%
                c("SiteShading", "BuildingShading") &
                field_index != 1L
        ]
        shade <- dcast.data.table(
            shade,
            object_id + object_name + class_name + surface_type ~ field_name,
            value.var = "value_num"
        )
        setnames(shade, lower_name(names(shade)))
        setnames(
            shade,
            paste0("starting_", c("x", "y", "z"), "_coordinate"),
            c("x0", "y0", "z0")
        )
        setnames(shade, c("azimuth_angle", "tilt_angle"), c("azimuth", "tilt"))

        # calculate vertices
        vertices <- get_vertices_from_specs(
            shade$azimuth,
            shade$tilt,
            shade$length,
            shade$height,
            shade$x0,
            shade$y0,
            shade$z0
        )
        vertices_shade <- data.table(
            id = rep(shade$object_id, each = 4L),
            index = rep(1:4, nrow(shade)),
            x = as.numeric(t(matrix(unlist(vertices$x), ncol = 4L))),
            y = as.numeric(t(matrix(unlist(vertices$y), ncol = 4L))),
            z = as.numeric(t(matrix(unlist(vertices$z), ncol = 4L)))
        )

        # extract meta
        meta_shade <- set(
            shade,
            NULL,
            c("azimuth", "tilt", "length", "height", "x0", "y0", "z0"),
            NULL
        )
        setnames(meta_shade, c("id", "name", "class", "surface_type"))

        # make sure all meta tables have the same column
        set(meta_shade, NULL, "base_surface_name", NA_character_)
    }
    # }}}

    # Overhang {{{
    meta_overhang <- data.table()
    vertices_overhang <- data.table()
    if ("Overhang" %chin% geom_class$subtype) {
        overhang <- dt[collapse::whichv(dt$surface_type, "OverhangShading")]
        meta_overhang <- overhang[collapse::whichv(overhang$field_index, 2L)]
        set(
            meta_overhang,
            NULL,
            value = NULL,
            setdiff(
                names(meta_overhang),
                c(
                    "object_id",
                    "object_name",
                    "class_name",
                    "surface_type",
                    "value_chr"
                )
            )
        )
        setnames(
            meta_overhang,
            c("class", "id", "name", "window_or_door_name", "surface_type")
        )
        setcolorder(meta_overhang, c("id", "name", "class", "surface_type"))
        set(meta_overhang, NULL, "surface_type", "ZoneShading")

        # calculate vertices
        drop <- overhang$field_index %iin% 1:2
        vertices_overhang <- if (length(drop)) {
            overhang[-drop]
        } else {
            copy(overhang)
        }
        i <- collapse::whichv(vertices_overhang$field_index, 7L)
        if (length(i)) {
            set(vertices_overhang, i, "field_name", "Depth")
        }
        vertices_overhang <- dcast.data.table(
            vertices_overhang,
            object_id + object_name + class_name + surface_type ~ field_name,
            value.var = "value_num"
        )
        setnames(vertices_overhang, lower_name(names(vertices_overhang)))
        setnames(
            vertices_overhang,
            gsub(
                "_(from|above){0,1}_window(_or){0,1}_door(_width){0,1}",
                "",
                names(vertices_overhang)
            )
        )
        setnames(vertices_overhang, "object_id", "id")

        # get parent subsurface vertices
        if (any(!is.na(meta_overhang$window_or_door_name))) {
            nm_subsurf <- unique(meta_overhang$window_or_door_name[collapse::whichNA(
                meta_overhang$window_or_door_name,
                invert = TRUE
            )])
            if (is.null(subsurface)) {
                subsurf <- extract_geom_subsurface(idf, object = nm_subsurf)
            } else {
                subsurf <- subsurface
                subsurf$meta <- subsurf$meta[J(nm_subsurf), on = "name"]
                subsurf$vertices <- subsurf$vertices[subsurf$meta, on = "id"]
            }
            # get transformation from face coordinates to zone
            subsurf$trans <- align_face(subsurf$vertices)

            # figure out bounds of the subsurface in face coordinates
            bound_verts <- subsurf$vertices[
                subsurf$trans,
                on = "id",
                by = .EACHI,
                {
                    align_inv <- solve(i.trans[[1L]])
                    align_vert <- apply(
                        matrix(c(x, y, z, rep(1.0, .N)), ncol = 4L),
                        1,
                        function(x) align_inv %*% x
                    )[1:3, ]
                    r_x <- range(align_vert[1, ])
                    r_y <- range(align_vert[2, ])
                    list(
                        min_x = r_x[[1L]],
                        max_x = r_x[[2L]],
                        min_y = r_y[[1L]],
                        max_y = r_y[[2L]]
                    )
                }
            ]
            bound_verts[subsurf$meta, on = "id", window_or_door_name := i.name]
            set(bound_verts, NULL, "id", NULL)

            # add subsurface name
            vertices_overhang[
                meta_overhang,
                on = "id",
                window_or_door_name := i.window_or_door_name
            ]
            # add subsurface bounds
            vertices_overhang[
                bound_verts,
                on = "window_or_door_name",
                `:=`(
                    min_x = i.min_x,
                    max_x = i.max_x,
                    min_y = i.min_y,
                    max_y = i.max_y
                )
            ]

            # get depth for overhang projection
            i <- collapse::whichv(
                vertices_overhang$class_name,
                "Shading:Overhang:Projection"
            )
            if (length(i)) {
                set(
                    vertices_overhang,
                    i,
                    "depth",
                    vertices_overhang$depth[i] *
                        (vertices_overhang$max_y[i] -
                            vertices_overhang$min_y[i])
                )
            }

            # transform vertices
            subsurf$trans[
                subsurf$meta,
                on = "id",
                window_or_door_name := i.name
            ]
            vertices_overhang[
                subsurf$trans,
                on = "window_or_door_name",
                "trans" := i.trans
            ]

            vertices_overhang <- vertices_overhang[, by = "id", {
                if (is.null(trans[[1L]])) {
                    list(index = 1:4, x = NA_real_, y = NA_real_, z = NA_real_)
                } else {
                    x <- c(
                        max_x + right_extension,
                        max_x + right_extension,
                        min_x - left_extension,
                        min_x - left_extension
                    )
                    y <- c(
                        max_y + height + depth * cos(deg_to_rad(tilt_angle)),
                        max_y + height,
                        max_y + height,
                        max_y + height + depth * cos(deg_to_rad(tilt_angle))
                    )
                    z <- c(
                        depth * sin(deg_to_rad(tilt_angle)),
                        0.0,
                        0.0,
                        depth * sin(deg_to_rad(tilt_angle))
                    )
                    vert <- apply(
                        matrix(c(x, y, z, rep(1.0, 4L)), ncol = 4L),
                        1,
                        function(x) trans[[1L]] %*% x
                    )[1:3, ]
                    list(
                        index = 1:4,
                        x = vert[1L, ],
                        y = vert[2L, ],
                        z = vert[3L, ]
                    )
                }
            }]

            # add building surface name
            meta_overhang[
                subsurf$meta,
                on = c("window_or_door_name" = "name"),
                base_surface_name := i.building_surface_name
            ]
            set(meta_overhang, NULL, "window_or_door_name", NULL)
        }
    }
    # }}}

    # Fin {{{
    meta_fin <- data.table()
    vertices_fin <- data.table()
    if ("Fin" %chin% geom_class$subtype) {
        fin <- dt[collapse::whichv(dt$surface_type, "FinShading")]
        meta_fin <- fin[collapse::whichv(fin$field_index, 2L)]
        set(
            meta_fin,
            NULL,
            value = NULL,
            setdiff(
                names(meta_fin),
                c(
                    "object_id",
                    "object_name",
                    "class_name",
                    "surface_type",
                    "value_chr"
                )
            )
        )
        setnames(
            meta_fin,
            c("class", "id", "name", "window_or_door_name", "surface_type")
        )
        setcolorder(meta_fin, c("id", "name", "class", "surface_type"))
        set(meta_fin, NULL, "surface_type", "ZoneShading")

        # calculate vertices
        drop <- fin$field_index %iin% 1:2
        vertices_fin <- if (length(drop)) fin[-drop] else copy(fin)
        i <- collapse::whichv(vertices_fin$class_name, "Shading:Fin:Projection")
        if (length(i)) {
            set(
                vertices_fin,
                i,
                "field_name",
                gsub(
                    "((Left|Right) Depth).*",
                    "\\1",
                    vertices_fin$field_name[i]
                )
            )
        }
        vertices_fin <- dcast.data.table(
            vertices_fin,
            object_id + object_name + class_name + surface_type ~ field_name,
            value.var = "value_num"
        )
        setnames(vertices_fin, lower_name(names(vertices_fin)))
        setnames(vertices_fin, gsub("_from.+", "", names(vertices_fin)))
        setnames(
            vertices_fin,
            gsub("(above|below).+", "\\1", names(vertices_fin))
        )
        setnames(vertices_fin, "object_id", "id")

        # get parent subsurface vertices
        if (any(!is.na(meta_fin$window_or_door_name))) {
            nm_subsurf <- unique(meta_fin$window_or_door_name[collapse::whichNA(
                meta_fin$window_or_door_name,
                invert = TRUE
            )])
            if (is.null(subsurface)) {
                subsurf <- extract_geom_subsurface(idf, object = nm_subsurf)
            } else {
                subsurf <- subsurface
                subsurf$meta <- subsurf$meta[J(nm_subsurf), on = "name"]
                subsurf$vertices <- subsurf$vertices[subsurf$meta, on = "id"]
            }

            # get transformation from face coordinates to zone
            subsurf$trans <- align_face(subsurf$vertices)

            # figure out bounds of the subsurf in face coordinates
            bound_verts <- subsurf$vertices[
                subsurf$trans,
                on = "id",
                by = .EACHI,
                {
                    align_inv <- solve(i.trans[[1L]])
                    align_vert <- apply(
                        matrix(c(x, y, z, rep(1.0, .N)), ncol = 4L),
                        1,
                        function(x) align_inv %*% x
                    )[1:3, ]

                    r_x <- range(align_vert[1, ])
                    r_y <- range(align_vert[2, ])
                    list(
                        min_x = r_x[[1L]],
                        max_x = r_x[[2L]],
                        min_y = r_y[[1L]],
                        max_y = r_y[[2L]]
                    )
                }
            ]
            bound_verts[subsurf$meta, on = "id", window_or_door_name := i.name]
            set(bound_verts, NULL, "id", NULL)

            # add subsurface name
            vertices_fin[
                meta_fin,
                on = "id",
                window_or_door_name := i.window_or_door_name
            ]
            # add subsurface bounds
            vertices_fin[
                bound_verts,
                on = "window_or_door_name",
                `:=`(
                    min_x = i.min_x,
                    max_x = i.max_x,
                    min_y = i.min_y,
                    max_y = i.max_y
                )
            ]

            # get depth for fin projection
            i <- collapse::whichv(
                vertices_fin$class_name,
                "Shading:Fin:Projection"
            )
            if (length(i)) {
                dy <- vertices_fin$max_y[i] - vertices_fin$min_y[i]
                set(
                    vertices_fin,
                    i,
                    c("left_depth", "right_depth"),
                    list(
                        vertices_fin$left_depth[i] * dy,
                        vertices_fin$right_depth[i] * dy
                    )
                )
            }

            # transform vertices
            subsurf$trans[
                subsurf$meta,
                on = "id",
                window_or_door_name := i.name
            ]
            vertices_fin[
                subsurf$trans,
                on = "window_or_door_name",
                "trans" := i.trans
            ]

            vertices_fin <- vertices_fin[, by = "id", {
                if (is.null(trans[[1L]])) {
                    # set id of right fins to negative to distinguish
                    list(
                        new_id = c(rep(.BY$id, 4L), rep(-.BY$id, 4L)),
                        index = rep(1:4, 2),
                        x = NA_real_,
                        y = NA_real_,
                        z = NA_real_
                    )
                } else {
                    lx <- c(
                        min_x -
                            left_extension +
                            left_depth * cos(deg_to_rad(left_tilt_angle)),
                        min_x -
                            left_extension +
                            left_depth * cos(deg_to_rad(left_tilt_angle)),
                        min_x - left_extension,
                        min_x - left_extension
                    )
                    ly <- c(
                        max_y + left_distance_above,
                        min_y - left_distance_below,
                        min_y - left_distance_below,
                        max_y + left_distance_above
                    )
                    lz <- c(
                        left_depth * sin(deg_to_rad(left_tilt_angle)),
                        left_depth * sin(deg_to_rad(left_tilt_angle)),
                        0.0,
                        0.0
                    )
                    lvert <- apply(
                        matrix(c(lx, ly, lz, rep(1.0, 4L)), ncol = 4L),
                        1,
                        function(x) trans[[1L]] %*% x
                    )[1:3, ]

                    rx <- c(
                        max_x +
                            right_extension +
                            right_depth * cos(deg_to_rad(right_tilt_angle)),
                        max_x +
                            right_extension +
                            right_depth * cos(deg_to_rad(right_tilt_angle)),
                        max_x + right_extension,
                        max_x + right_extension
                    )
                    ry <- c(
                        max_y + right_distance_above,
                        min_y - right_distance_below,
                        min_y - right_distance_below,
                        max_y + right_distance_above
                    )
                    rz <- c(
                        right_depth * sin(deg_to_rad(right_tilt_angle)),
                        right_depth * sin(deg_to_rad(right_tilt_angle)),
                        0.0,
                        0.0
                    )
                    rvert <- apply(
                        matrix(c(rx, ry, rz, rep(1.0, 4L)), ncol = 4L),
                        1,
                        function(x) trans[[1L]] %*% x
                    )[1:3, ]

                    # set id of right fins to negative to distinguish
                    list(
                        new_id = c(rep(.BY$id, 4L), rep(-.BY$id, 4L)),
                        index = rep(1:4, 2),
                        x = c(lvert[1L, ], rvert[1L, ]),
                        y = c(lvert[2L, ], rvert[2L, ]),
                        z = c(lvert[3L, ], rvert[3L, ])
                    )
                }
            }]
            set(vertices_fin, NULL, "id", NULL)
            setnames(vertices_fin, "new_id", "id")

            # add building surface name
            meta_fin[
                subsurf$meta,
                on = c("window_or_door_name" = "name"),
                base_surface_name := i.building_surface_name
            ]
            set(meta_fin, NULL, "window_or_door_name", NULL)

            meta_fin[, by = "id", index := .I]
            meta_fin <- rbindlist(list(
                copy(meta_fin)[, name := paste(name, "Left")],
                meta_fin[, `:=`(id = -id, name = paste(name, "Right"))]
            ))
            setorderv(meta_fin, "index")
            set(meta_fin, NULL, "index", NULL)
        }
    }
    # }}}

    meta <- rbindlist(list(meta_shade, meta_overhang, meta_fin))
    vertices <- rbindlist(list(vertices_shade, vertices_overhang, vertices_fin))

    list(meta = meta, vertices = vertices)
}
# }}}

# extract_geom_daylighting_point {{{
extract_geom_daylighting_point <- function(
    idf,
    geom_class = NULL,
    object = NULL
) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf, object)
    }

    # Previous v8.6, normal daylighting control ref pnts are saved in
    # 'Daylighting:Controls' and DE daylighting in
    # 'Daylighting:DELight:ReferencePoint'
    if (idf$version() > "8.5") {
        geom_class <- geom_class[intersect(
            collapse::whichv(geom_class$category, "Daylighting"),
            collapse::whichv(geom_class$subtype, "ReferencePoint")
        )]

        if (!nrow(geom_class)) {
            return(list(meta = data.table(), vertices = data.table()))
        }

        priv <- get_priv_env(idf)
        idd_env <- priv$idd_env()
        idf_env <- priv$idf_env()

        # direct value slice via idf_value_rows + idd_field_id_rows
        objs <- geom_resolve_objects(
            idd_env,
            idf_env,
            geom_class$class,
            geom_class$id
        )
        u_oid <- objs$object_id
        n_obj <- length(u_oid)

        v_rows <- idf_value_rows(idf_env, u_oid, order = "table")
        val_dt <- idf_env$value
        fld_dt <- idd_env$field
        idd_cache <- get_idd_cache(idd_env)

        v_oids <- .subset2(val_dt, "object_id")[v_rows]
        v_fids <- .subset2(val_dt, "field_id")[v_rows]
        frows <- idd_field_id_rows(idd_cache, fld_dt, v_fids)
        v_fidx <- .subset2(fld_dt, "field_index")[frows]

        # meta: field 2 (Zone Name / Zone or Space Name)
        i2 <- collapse::whichv(v_fidx, 2L)
        meta_ref <- list(
            object_id = v_oids[i2],
            field_id = v_fids[i2],
            value_id = .subset2(val_dt, "value_id")[v_rows[i2]],
            value_chr = .subset2(val_dt, "value_chr")[v_rows[i2]],
            value_num = .subset2(val_dt, "value_num")[v_rows[i2]]
        )
        setDT(meta_ref)
        meta_ref <- standardize_geom_value(
            idd_env,
            idf_env,
            meta_ref,
            keep = FALSE
        )
        z_nm <- rep.int(NA_character_, n_obj)
        if (nrow(meta_ref)) {
            z_nm[collapse::fmatch(
                .subset2(meta_ref, "object_id"),
                u_oid
            )] <- .subset2(meta_ref, "value_chr")
        }
        meta <- data.table(
            id = u_oid,
            name = objs$object_name,
            class = objs$class_name,
            zone_name = z_nm
        )

        # vertices: fields 3, 4, 5 -> x, y, z (direct dense scatter, zero dcast)
        v_x <- rep.int(NA_real_, n_obj)
        v_y <- rep.int(NA_real_, n_obj)
        v_z <- rep.int(NA_real_, n_obj)
        v_sub <- collapse::whichv(v_fidx >= 3L & v_fidx <= 5L, TRUE)
        if (length(v_sub)) {
            oid_pos <- collapse::fmatch(v_oids[v_sub], u_oid)
            vf <- v_fidx[v_sub]
            vn <- .subset2(val_dt, "value_num")[v_rows[v_sub]]
            ix <- collapse::whichv(vf, 3L)
            if (length(ix)) {
                v_x[oid_pos[ix]] <- vn[ix]
            }
            iy <- collapse::whichv(vf, 4L)
            if (length(iy)) {
                v_y[oid_pos[iy]] <- vn[iy]
            }
            iz <- collapse::whichv(vf, 5L)
            if (length(iz)) v_z[oid_pos[iz]] <- vn[iz]
        }
        vertices <- data.table(
            id = u_oid,
            index = rep.int(1L, n_obj),
            x = v_x,
            y = v_y,
            z = v_z
        )
        if (n_obj > 1L && is.unsorted(u_oid)) setorderv(vertices, "id")
    } else {
        meta <- data.table()
        vertices <- data.table()
        # points in 'Daylighting:Controls'
        if (
            nrow(
                ctrl <- geom_class[intersect(
                    collapse::whichv(geom_class$category, "Daylighting"),
                    collapse::whichv(geom_class$subtype, "Controls")
                )]
            )
        ) {
            # extract data
            dt <- get_idf_value(
                get_priv_env(idf)$idd_env(),
                get_priv_env(idf)$idf_env(),
                class = ctrl$class,
                object = ctrl$object,
                field = c(1:8)
            )

            # meta
            meta <- dt[collapse::whichv(dt$field_index, 1L)]
            meta <- standardize_idf_value(
                get_priv_env(idf)$idd_env(),
                get_priv_env(idf)$idf_env(),
                meta,
                keep = FALSE
            )
            set(
                meta,
                NULL,
                setdiff(
                    names(meta),
                    c("class_name", "object_id", "object_name", "value_chr")
                ),
                NULL
            )
            setnames(meta, c("class", "id", "name", "zone_name"))
            setcolorder(meta, c("id", "name"))
            # generate ref point names in the same way as transition program
            meta <- meta[,
                by = "id",
                list(
                    name = paste0(
                        data.table::fifelse(is.na(zone_name), "", zone_name),
                        c("_DaylRefPt1", "_DaylRefPt2")
                    ),
                    class = rep(class, 2L),
                    zone_name = rep(zone_name, 2L)
                )
            ]

            # vertices
            drop <- dt$field_index %iin% 1:2
            vsub <- if (length(drop)) dt[-drop] else dt
            vertices <- vsub[,
                by = "object_id",
                list(
                    index = rep(1:2, each = 3L),
                    field = rep(c("x", "y", "z"), 2L),
                    value_num
                )
            ]
            vertices <- dcast.data.table(
                vertices,
                object_id + index ~ field,
                value.var = "value_num"
            )
            setnames(vertices, "object_id", "id")
        }

        # points in 'Daylighting:DELight:ReferencePoint'
        if (
            nrow(
                ctrl <- geom_class[intersect(
                    collapse::whichv(geom_class$subtype, "DELight"),
                    collapse::whichv(geom_class$misc, "ReferencePoint")
                )]
            )
        ) {
            # extract data
            dt <- get_idf_value(
                get_priv_env(idf)$idd_env(),
                get_priv_env(idf)$idf_env(),
                class = ctrl$class,
                object = ctrl$object,
                field = 1:5
            )

            # meta
            meta2 <- dt[collapse::whichv(dt$field_index, 2L)]
            meta2 <- standardize_idf_value(
                get_priv_env(idf)$idd_env(),
                get_priv_env(idf)$idf_env(),
                meta2,
                keep = FALSE
            )
            set(
                meta2,
                NULL,
                setdiff(
                    names(meta2),
                    c("class_name", "object_id", "object_name", "value_chr")
                ),
                NULL
            )
            setnames(meta2, c("class", "id", "name", "delight_name"))
            setcolorder(meta2, c("id", "name"))
            # get zone name
            if (!"Daylighting:DELight:Controls" %chin% geom_class$class) {
                setnames(meta2, "delight_name", "zone_name")
                set(meta2, NULL, "zone_name", NA_character_)
            } else {
                de <- get_idf_value(
                    get_priv_env(idf)$idd_env(),
                    get_priv_env(idf)$idf_env(),
                    class = "Daylighting:DELight:Controls",
                    field = 2L
                )
                meta2[
                    de,
                    on = c("delight_name" = "object_name"),
                    zone_name := i.value_chr
                ]
                set(meta2, NULL, "delight_name", NULL)
            }

            # vertices
            drop <- dt$field_index %iin% 1:2
            vsub <- if (length(drop)) dt[-drop] else dt
            vertices2 <- vsub[,
                by = "object_id",
                list(index = field_index - 2L, value_num)
            ]
            vertices2 <- dcast.data.table(
                vertices2,
                object_id ~ index,
                value.var = "value_num"
            )
            setnames(vertices2, c("id", "x", "y", "z"))
            set(vertices2, NULL, "index", 1L)
            setcolorder(vertices2, c("id", "index"))

            meta <- rbindlist(list(meta, meta2))
            vertices <- rbindlist(list(vertices, vertices2))
        }
    }

    list(meta = meta, vertices = vertices)
}
# }}}

# convert_geom {{{
convert_geom <- function(
    idf,
    geoms = NULL,
    type = c("surface", "subsurface", "shading")
) {
    assert_subset(type, c("surface", "subsurface", "shading"), empty.ok = FALSE)

    if (is.null(geoms)) {
        geoms <- extract_geom(idf)
    }

    surf <- list()
    if ("surface" %chin% type) {
        surf <- convert_geom_surface_simple(
            idf,
            list(meta = geoms$surface, vertices = geoms$vertices)
        )
    }
    subsurf <- list()
    if ("subsurface" %chin% type) {
        subsurf <- convert_geom_subsurface_simple(
            idf,
            list(meta = geoms$subsurface, vertices = geoms$vertices)
        )
    }
    shading <- list()
    if ("shading" %chin% type) {
        shading <- convert_geom_shading_simple(
            idf,
            list(meta = geoms$shading, vertices = geoms$vertices)
        )
    }

    object <- rbindlist(list(surf$object, subsurf$object, shading$object))
    if (!nrow(object)) {
        return(list(idf = idf, map = data.table()))
    }

    value <- rbindlist(list(surf$value, subsurf$value, shading$value))
    map <- rbindlist(list(surf$map, subsurf$map, shading$map))

    object_set <- object[object_id > 0L]
    value_set <- value[object_id > 0L]

    object_add <- object[object_id < 0L]
    value_add <- value[object_id < 0L]

    set <- set_idf_object(
        get_priv_env(idf)$idd_env(),
        get_priv_env(idf)$idf_env(),
        object_set,
        value_set,
        replace = TRUE
    )

    get_priv_env(idf)$commit_idf_env(set, action = "modify")

    if (nrow(object_add)) {
        add <- add_idf_object(
            get_priv_env(idf)$idd_env(),
            get_priv_env(idf)$idf_env(),
            object_add,
            value_add
        )

        get_priv_env(idf)$commit_idf_env(add, action = "add")
    }

    # update actual object id for newly add objects in the mapping
    id <- get_idf_object(
        get_priv_env(idf)$idd_env(),
        get_priv_env(idf)$idf_env(),
        class = map[new_id < 0L, new_class],
        object = map[new_id < 0L, new_name]
    )$object_id
    map[new_id < 0L, new_id := id]

    list(idf = idf, map = map)
}
# }}}

# convert_geom_simple {{{
convert_geom_simple <- function(
    idf,
    geom,
    target_class,
    field_keep = NULL,
    first_vertex
) {
    if (!nrow(geom$meta)) {
        return(list(
            object = data.table(),
            value = data.table(),
            map = data.table()
        ))
    }

    # init object table {{{
    obj <- init_idf_object(
        get_priv_env(idf)$idd_env(),
        get_priv_env(idf)$idf_env(),
        rep(target_class, nrow(geom$meta)),
        id = FALSE,
        name = FALSE
    )
    # restore original comments
    ori_obj <- get_idf_object(
        get_priv_env(idf)$idd_env(),
        get_priv_env(idf)$idf_env(),
        object = geom$meta$id
    )
    set(
        obj,
        NULL,
        c("object_id", "object_name", "object_name_lower", "comment"),
        list(
            ori_obj$object_id,
            ori_obj$object_name,
            ori_obj$object_name_lower,
            ori_obj$comment
        )
    )

    # store mapping
    ori_map <- fast_subset(ori_obj, c("object_id", "object_name", "class_name"))
    new_map <- fast_subset(obj, c("object_id", "object_name", "class_name"))
    map <- setnames(
        cbind(ori_map, new_map),
        c("ori_id", "ori_name", "ori_class", "new_id", "new_name", "new_class")
    )
    # }}}

    # init value table {{{
    # make sure enough fields
    num <- geom$vertices[, by = "id", .N]
    val <- init_idf_value(
        get_priv_env(idf)$idd_env(),
        get_priv_env(idf)$idf_env(),
        rep(target_class, nrow(num)),
        first_vertex - 1L + num$N * 3L,
        id = FALSE,
        complete = TRUE
    )
    set(val, NULL, "field_in", NULL)

    # update object id and name
    val[
        obj,
        on = "rleid",
        `:=`(object_id = i.object_id, object_name = i.object_name)
    ]

    # use the original value id for handling references
    if (!is.null(field_keep)) {
        ori_val <- get_idf_value(
            get_priv_env(idf)$idd_env(),
            get_priv_env(idf)$idf_env(),
            object = num$id,
            all = TRUE
        )[
            J(field_keep),
            on = "field_name",
            nomatch = NULL
        ]
        val[
            ori_val,
            on = c("object_id", "field_name"),
            `:=`(value_id = i.value_id, value_chr = i.value_chr)
        ]
    }

    # assign new character values
    new_val <- melt.data.table(
        geom$meta,
        id.vars = c("id", "name", "class"),
        variable.name = "field_in",
        variable.factor = FALSE,
        value.name = "value_chr"
    )
    set(val, NULL, "field_in", lower_name(val$field_name))
    val[
        new_val,
        on = c("object_id" = "id", "field_in"),
        value_chr := i.value_chr
    ]
    set(val, NULL, "field_in", NULL)

    # assign new vertices
    vert <- melt.data.table(geom$vertices, id.vars = c("id", "index"))
    setorderv(vert, c("id", "index"))
    vert[, field_index := first_vertex - 1L + seq_len(.N), by = "id"]
    val[
        vert,
        on = c("object_id" = "id", "field_index"),
        `:=`(value_chr = as.character(i.value), value_num = i.value)
    ]

    # set value id for all new fields to negative
    i <- collapse::whichNA(val$value_id)
    if (length(i)) {
        set(val, i, "value_id", -seq_len(length(i)))
    }
    # }}}

    list(object = obj, value = val, map = map)
}
# }}}

# convert_geom_surface_simple {{{
convert_geom_surface_simple <- function(idf, geom = NULL) {
    if (is.null(geom)) {
        geom <- extract_geom_surface_simple(idf)
    } else {
        if (
            !any(is_simple <- !stri_endswith_fixed(geom$meta$class, "Detailed"))
        ) {
            geom <- list(meta = data.table(), vertices = data.table())
        } else {
            geom$meta <- geom$meta[is_simple]
            geom$vertices <- geom$vertices[
                J(geom$meta$id[is_simple]),
                on = "id",
                nomatch = NULL
            ]
        }
    }
    # NOTE: handle 'Space' class added in EnergyPlus v9.6
    convert_geom_simple(
        idf,
        geom,
        "BuildingSurface:Detailed",
        c(
            "Name",
            "Construction Name",
            "Zone Name",
            "Outside Boundary Condition Object"
        ),
        first_vertex = get_first_vertex_field_index(idf$version())[[
            "BuildingSurface:Detailed"
        ]]
    )
}
# }}}

# convert_geom_subsurface_simple {{{
convert_geom_subsurface_simple <- function(idf, geom = NULL) {
    if (is.null(geom)) {
        geom <- extract_geom_subsurface_simple(idf)
    } else {
        if (
            !any(is_simple <- geom$meta$class != "FenestrationSurface:Detailed")
        ) {
            geom <- list(meta = data.table(), vertices = data.table())
        } else {
            geom$meta <- geom$meta[is_simple]
            geom$vertices <- geom$vertices[
                J(geom$meta$id[is_simple]),
                on = "id",
                nomatch = NULL
            ]
        }
    }
    convert_geom_simple(
        idf,
        geom,
        "FenestrationSurface:Detailed",
        c(
            "Name",
            "Construction Name",
            "Building Surface Name",
            "Frame and Divider Name",
            "Outside Boundary Condition Object"
        ),
        first_vertex = get_first_vertex_field_index(idf$version())[[
            "FenestrationSurface:Detailed"
        ]]
    )
}
# }}}

# convert_geom_shading_simple {{{
convert_geom_shading_simple <- function(idf, geom = NULL) {
    if (is.null(geom)) {
        geom <- extract_geom_shading_simple(idf)
    } else {
        if (
            !any(is_simple <- !stri_endswith_fixed(geom$meta$class, "Detailed"))
        ) {
            geom <- list(meta = data.table(), vertices = data.table())
        } else {
            geom$meta <- geom$meta[is_simple]
            geom$vertices <- geom$vertices[
                J(geom$meta$id[is_simple]),
                on = "id",
                nomatch = NULL
            ]
        }
    }

    if (!nrow(geom$meta)) {
        return(list(
            object = data.table(),
            value = data.table(),
            map = data.table()
        ))
    }

    meta <- split(geom$meta, by = "surface_type")

    site <- list()
    bldg <- list()
    zone <- list()

    if ("SiteShading" %chin% names(meta)) {
        site <- convert_geom_simple(
            idf,
            list(
                meta = meta$SiteShading,
                vertices = geom$vertices[J(meta$SiteShading$id), on = "id"]
            ),
            "Shading:Site:Detailed",
            c("Name", "Transmittance Schedule Name"),
            first_vertex = get_first_vertex_field_index(idf$version())[[
                "Shading:Site:Detailed"
            ]]
        )
    }
    if ("BuildingShading" %chin% names(meta)) {
        bldg <- convert_geom_simple(
            idf,
            list(
                meta = meta$BuildingShading,
                vertices = geom$vertices[J(meta$BuildingShading$id), on = "id"]
            ),
            "Shading:Building:Detailed",
            c("Name", "Transmittance Schedule Name"),
            first_vertex = get_first_vertex_field_index(idf$version())[[
                "Shading:Building:Detailed"
            ]]
        )
    }
    if ("ZoneShading" %chin% names(meta)) {
        overhang <- list()
        fin <- list()

        if (
            any(
                c("Shading:Overhang", "Shading:Overhang:Projection") %chin%
                    meta$ZoneShading$class
            )
        ) {
            overhang$meta <- meta$ZoneShading[
                J(c("Shading:Overhang", "Shading:Overhang:Projection")),
                on = "class",
                nomatch = NULL
            ]
            overhang$vertices <- geom$vertices[J(overhang$meta$id), on = "id"]

            overhang <- convert_geom_simple(
                idf,
                overhang,
                "Shading:Zone:Detailed",
                "Name",
                first_vertex = get_first_vertex_field_index(idf$version())[[
                    "Shading:Zone:Detailed"
                ]]
            )
        }

        # should handle fin shading separately
        if (
            any(
                c("Shading:Fin", "Shading:Fin:Projection") %chin%
                    meta$ZoneShading$class
            )
        ) {
            fin$meta <- meta$ZoneShading[
                J(c("Shading:Fin", "Shading:Fin:Projection")),
                on = "class",
                nomatch = NULL
            ]
            fin$vertices <- geom$vertices[J(fin$meta$id), on = "id"]

            fin_left <- convert_geom_simple(
                idf,
                list(
                    meta = fin$meta[id > 0L],
                    vertices = fin$vertices[id > 0L]
                ),
                "Shading:Zone:Detailed",
                "Name",
                first_vertex = get_first_vertex_field_index(idf$version())[[
                    "Shading:Zone:Detailed"
                ]]
            )
            set(
                fin_left$object,
                NULL,
                c("object_name", "object_name_lower"),
                list(
                    paste(fin_left$object$object_name, "Left"),
                    paste(fin_left$object$object_name_lower, "left")
                )
            )
            # in case adding a suffix 'Left' can introduce name conflict
            fin_left$object <- make_idf_object_name(
                get_priv_env(idf)$idd_env(),
                get_priv_env(idf)$idf_env(),
                fin_left$object,
                use_old = TRUE
            )
            # update name
            set(
                fin_left$object,
                NULL,
                c("object_name", "object_name_lower"),
                NULL
            )
            setnames(
                fin_left$object,
                c("new_object_name", "new_object_name_lower"),
                c("object_name", "object_name_lower")
            )
            fin_left$value[
                fin_left$object,
                on = "object_id",
                object_name := i.object_name
            ]
            i <- collapse::whichv(fin_left$value$field_index, 1L)
            if (length(i)) {
                set(
                    fin_left$value,
                    i,
                    "value_chr",
                    fin_left$value$object_name[i]
                )
            }
            set(fin_left$map, NULL, "new_name", fin_left$object$object_name)

            fin_right <- convert_geom_simple(
                idf,
                list(
                    meta = fin$meta[id < 0L][, id := -id],
                    vertices = fin$vertices[id < 0L][, id := -id]
                ),
                "Shading:Zone:Detailed",
                "Name",
                first_vertex = get_first_vertex_field_index(idf$version())[[
                    "Shading:Zone:Detailed"
                ]]
            )
            set(
                fin_right$object,
                NULL,
                c("object_name", "object_name_lower"),
                list(
                    paste(fin_right$object$object_name, "Right"),
                    paste(fin_right$object$object_name_lower, "right")
                )
            )
            # in case adding a suffix 'Right' can introduce name conflict
            fin_right$object <- make_idf_object_name(
                get_priv_env(idf)$idd_env(),
                get_priv_env(idf)$idf_env(),
                fin_right$object,
                use_old = TRUE
            )
            # update name
            set(
                fin_right$object,
                NULL,
                c("object_name", "object_name_lower"),
                NULL
            )
            setnames(
                fin_right$object,
                c("new_object_name", "new_object_name_lower"),
                c("object_name", "object_name_lower")
            )
            fin_right$value[
                fin_right$object,
                on = "object_id",
                object_name := i.object_name
            ]
            i <- collapse::whichv(fin_right$value$field_index, 1L)
            if (length(i)) {
                set(
                    fin_right$value,
                    i,
                    "value_chr",
                    fin_right$value$object_name[i]
                )
            }
            set(fin_right$map, NULL, "new_name", fin_right$object$object_name)

            set(
                fin_right$object,
                NULL,
                "object_id",
                -fin_right$object$object_id
            )
            set(fin_right$value, NULL, "object_id", -fin_right$value$object_id)
            set(fin_right$map, NULL, "new_id", -fin_right$map$new_id)

            fin$object <- rbindlist(list(fin_left$object, fin_right$object))
            fin$value <- rbindlist(list(fin_left$value, fin_right$value))
            fin$map <- rbindlist(list(fin_left$map, fin_right$map))
        }

        zone$object <- rbindlist(
            list(overhang$object, fin$object),
            use.names = TRUE
        )
        zone$value <- rbindlist(list(overhang$value, fin$value))
        zone$map <- rbindlist(list(overhang$map, fin$map))
    }

    list(
        object = rbindlist(
            list(site$object, bldg$object, zone$object),
            use.names = TRUE
        ),
        value = rbindlist(list(site$value, bldg$value, zone$value)),
        map = rbindlist(list(site$map, bldg$map, zone$map))
    )
}
# }}}

# subset_geom {{{
subset_geom <- function(
    geoms,
    type = c(
        "all",
        "floor",
        "wall",
        "roof",
        "window",
        "door",
        "shading",
        "daylighting"
    ),
    zone = NULL,
    surface = NULL,
    space = NULL
) {
    assert_subset(
        type,
        c(
            "all",
            "floor",
            "wall",
            "roof",
            "window",
            "door",
            "shading",
            "daylighting"
        )
    )
    zone <- assert_valid_type(unique(zone), "Zone ID|Name", null.ok = TRUE)
    surface <- assert_valid_type(
        unique(surface),
        "Surface ID|Name",
        null.ok = TRUE
    )
    space <- assert_valid_type(unique(space), "Space ID|Name", null.ok = TRUE)

    # subset geoms by spaces {{{
    if (!is.null(space)) {
        if (nrow(geoms$space)) {
            keep <- if (is.integer(space)) {
                geoms$space$id %iin% space
            } else {
                stri_trans_tolower(geoms$space$name) %iin%
                    stri_trans_tolower(space)
            }
            geoms$space <- geoms$space[keep]
        }
        if (nrow(geoms$zone)) {
            z_keep <- collapse::funique(collapse::na_rm(geoms$space$zone))
            geoms$zone <- if (length(z_keep)) {
                geoms$zone[geoms$zone$name %iin% z_keep]
            } else {
                geoms$zone[0L]
            }
        }

        if (!nrow(geoms$space)) {
            geoms$surface <- geoms$surface[0L]
            geoms$subsurface <- geoms$subsurface[0L]
            geoms$shading <- geoms$shading[0L]
            geoms$daylighting_point <- geoms$daylighting_point[0L]
        } else {
            if (nrow(geoms$surface)) {
                geoms$surface <- geoms$surface[
                    geoms$surface$space_name %iin% geoms$space$name
                ]
            }
            if (nrow(geoms$subsurface)) {
                geoms$subsurface <- if (nrow(geoms$surface)) {
                    geoms$subsurface[
                        geoms$subsurface$building_surface_name %iin%
                            geoms$surface$name
                    ]
                } else {
                    geoms$subsurface[0L]
                }
            }
            if (nrow(geoms$shading)) {
                geoms$shading <- if (nrow(geoms$surface)) {
                    geoms$shading[
                        geoms$shading$base_surface_name %iin% geoms$surface$name
                    ]
                } else {
                    geoms$shading[0L]
                }
            }
        }
    }
    # }}}

    # subset geoms by zones {{{
    if (!is.null(zone)) {
        if (nrow(geoms$zone)) {
            keep <- if (is.integer(zone)) {
                geoms$zone$id %iin% zone
            } else {
                stri_trans_tolower(geoms$zone$name) %iin%
                    stri_trans_tolower(zone)
            }
            geoms$zone <- geoms$zone[keep]
        }
        if (nrow(geoms$space)) {
            geoms$space <- if (nrow(geoms$zone)) {
                geoms$space[geoms$space$zone %iin% geoms$zone$name]
            } else {
                geoms$space[0L]
            }
        }

        if (!nrow(geoms$zone)) {
            geoms$surface <- geoms$surface[0L]
            geoms$subsurface <- geoms$subsurface[0L]
            geoms$shading <- geoms$shading[0L]
            geoms$daylighting_point <- geoms$daylighting_point[0L]
        } else {
            if (nrow(geoms$surface)) {
                geoms$surface <- geoms$surface[
                    geoms$surface$zone_name %iin% geoms$zone$name
                ]
            }
            if (nrow(geoms$subsurface)) {
                geoms$subsurface <- if (nrow(geoms$surface)) {
                    geoms$subsurface[
                        geoms$subsurface$building_surface_name %iin%
                            geoms$surface$name
                    ]
                } else {
                    geoms$subsurface[0L]
                }
            }
            if (nrow(geoms$shading)) {
                geoms$shading <- if (nrow(geoms$surface)) {
                    geoms$shading[
                        geoms$shading$base_surface_name %iin% geoms$surface$name
                    ]
                } else {
                    geoms$shading[0L]
                }
            }
        }
    }
    # }}}

    # subset geoms by surfaces {{{
    if (!is.null(surface)) {
        is_int <- is.integer(surface)
        if (!is_int) {
            surface <- stri_trans_tolower(surface)
        }

        if (nrow(geoms$surface)) {
            keep <- if (is_int) {
                geoms$surface$id %iin% surface
            } else {
                stri_trans_tolower(geoms$surface$name) %iin% surface
            }
            geoms$surface <- geoms$surface[keep]
        }
        if (nrow(geoms$subsurface)) {
            keep <- if (is_int) {
                geoms$subsurface$id %iin% surface
            } else {
                stri_trans_tolower(geoms$subsurface$name) %iin% surface
            }
            geoms$subsurface <- geoms$subsurface[keep]
        }
        if (nrow(geoms$shading)) {
            keep <- if (is_int) {
                geoms$shading$id %iin% surface
            } else {
                stri_trans_tolower(geoms$shading$name) %iin% surface
            }
            geoms$shading <- geoms$shading[keep]
        }
    }
    # }}}

    # subset daylighting points by zones/spaces/surfaces {{{
    if (
        (!is.null(zone) || !is.null(surface) || !is.null(space)) &&
            nrow(geoms$daylighting_point)
    ) {
        ref_names <- if (!is.null(surface)) {
            if (nrow(geoms$surface)) {
                collapse::funique(collapse::na_rm(c(
                    geoms$surface$zone_name,
                    geoms$surface$space_name
                )))
            } else {
                character(0L)
            }
        } else {
            collapse::funique(collapse::na_rm(c(
                geoms$zone$name,
                geoms$space$name
            )))
        }
        geoms$daylighting_point <- if (length(ref_names)) {
            geoms$daylighting_point[
                geoms$daylighting_point$zone_name %iin% ref_names
            ]
        } else {
            geoms$daylighting_point[0L]
        }
    }
    # }}}

    # subset geoms by components {{{
    if (!length(type)) {
        geoms$surface <- geoms$surface[0L]
        geoms$subsurface <- geoms$subsurface[0L]
        geoms$shading <- geoms$shading[0L]
        geoms$daylighting_point <- geoms$daylighting_point[0L]
        geoms$vertices <- geoms$vertices[0L]
        if (has_names(geoms, "vertices2")) {
            geoms$vertices2 <- geoms$vertices2[0L]
        }
        return(geoms)
    }

    ALL_COMP <- c(
        "floor",
        "wall",
        "roof",
        "window",
        "door",
        "shading",
        "daylighting"
    )
    if ("all" %chin% type) {
        type <- ALL_COMP
    }
    dshow <- setdiff(ALL_COMP, type)
    if (length(dshow)) {
        dshow_surf <- c("Floor", "Wall", "Roof")[
            c("floor", "wall", "roof") %chin% dshow
        ]
        dshow_subsurf <- c("Window", "Door")[c("window", "door") %chin% dshow]
        if (nrow(geoms$surface)) {
            if ("Roof" %chin% dshow_surf) {
                dshow_surf <- c(dshow_surf, "Ceiling")
            }
            if (length(dshow_surf)) {
                drop <- geoms$surface$surface_type %iin% dshow_surf
                if (length(drop)) geoms$surface <- geoms$surface[-drop]
            }
        }

        if (nrow(geoms$subsurface)) {
            if ("Door" %chin% dshow_subsurf) {
                dshow_subsurf <- c(dshow_subsurf, "GlassDoor")
            }
            if (length(dshow_subsurf)) {
                drop <- geoms$subsurface$surface_type %iin% dshow_subsurf
                if (length(drop)) geoms$subsurface <- geoms$subsurface[-drop]
            }
        }

        if (nrow(geoms$shading) && "shading" %chin% dshow) {
            geoms$shading <- geoms$shading[0L]
        }

        if (nrow(geoms$daylighting_point) && "daylighting" %chin% dshow) {
            geoms$daylighting_point <- geoms$daylighting_point[0L]
        }
    }
    # }}}

    vid <- c(
        geoms$surface$id,
        geoms$subsurface$id,
        geoms$shading$id,
        geoms$daylighting_point$id,
        geoms$hole$id
    )
    if (!length(vid)) {
        geoms$vertices <- geoms$vertices[0L]
        if (NROW(geoms$vertices2)) geoms$vertices2 <- geoms$vertices2[0L]
    } else if (nrow(geoms$vertices)) {
        vid <- collapse::funique(vid)
        geoms$vertices <- geoms$vertices[geoms$vertices$id %iin% vid]
        if (NROW(geoms$vertices2)) {
            geoms$vertices2 <- geoms$vertices2[geoms$vertices2$id %iin% vid]
        }
    }
    geoms
}
# }}}

# align_coord_system {{{
align_coord_system <- function(
    geoms,
    detailed = NULL,
    simple = NULL,
    daylighting = NULL
) {
    assert_choice(detailed, c("world", "relative"), null.ok = TRUE)
    assert_choice(simple, c("world", "relative"), null.ok = TRUE)
    assert_choice(daylighting, c("world", "relative"), null.ok = TRUE)

    if (is.null(detailed) && is.null(simple) && is.null(daylighting)) {
        return(geoms)
    }
    if (!nrow(geoms$zone)) {
        if (!is.null(detailed)) {
            geoms$rules$coordinate_system <- detailed
        }
        if (!is.null(simple)) {
            geoms$rules$rectangular_surface_coordinate_system <- simple
        }
        if (!is.null(daylighting)) {
            geoms$rules$daylighting_reference_point_coordinate_system <- daylighting
        }
        return(geoms)
    }

    has_sub_zone <- has_names(geoms$subsurface, "zone_name")
    has_sub_space <- has_names(geoms$subsurface, "space_name")
    has_shd_zone <- has_names(geoms$shading, "zone_name")
    has_shd_space <- has_names(geoms$shading, "space_name")

    add_zone_space_name(geoms)
    on.exit(
        {
            if (nrow(geoms$surface) && has_names(geoms$surface, "mult")) {
                set(geoms$surface, NULL, "mult", NULL)
            }
            if (nrow(geoms$subsurface)) {
                drop_sub <- c(
                    if (has_names(geoms$subsurface, "mult")) "mult",
                    if (
                        !has_sub_zone &&
                            has_names(geoms$subsurface, "zone_name")
                    ) {
                        "zone_name"
                    },
                    if (
                        !has_sub_space &&
                            has_names(geoms$subsurface, "space_name")
                    ) {
                        "space_name"
                    }
                )
                if (length(drop_sub)) {
                    set(geoms$subsurface, NULL, drop_sub, NULL)
                }
            }
            if (nrow(geoms$shading)) {
                drop_shd <- c(
                    if (has_names(geoms$shading, "mult")) "mult",
                    if (
                        !has_shd_zone && has_names(geoms$shading, "zone_name")
                    ) {
                        "zone_name"
                    },
                    if (
                        !has_shd_space && has_names(geoms$shading, "space_name")
                    ) {
                        "space_name"
                    }
                )
                if (length(drop_shd)) set(geoms$shading, NULL, drop_shd, NULL)
            }
            if (
                nrow(geoms$daylighting_point) &&
                    has_names(geoms$daylighting_point, "mult")
            ) {
                set(geoms$daylighting_point, NULL, "mult", NULL)
            }
        },
        add = TRUE
    )

    # init mult only on non-empty tables so empty schemas are never clobbered
    if (nrow(geoms$surface)) {
        set(geoms$surface, NULL, "mult", 0L)
    }
    if (nrow(geoms$subsurface)) {
        set(geoms$subsurface, NULL, "mult", 0L)
    }
    if (nrow(geoms$shading)) {
        set(geoms$shading, NULL, "mult", 0L)
    }
    if (nrow(geoms$daylighting_point)) {
        set(geoms$daylighting_point, NULL, "mult", 0L)
    }

    # indicates whether detailed/simple class names have been checked
    has_checked <- FALSE
    has_changed <- FALSE

    if (!is.null(detailed) && detailed != geoms$rules$coordinate_system) {
        has_checked <- TRUE
        has_changed <- TRUE

        is_det_surf <- if (nrow(geoms$surface)) {
            stri_endswith_fixed(geoms$surface$class, "Detailed")
        } else {
            logical()
        }
        is_det_subsurf <- if (nrow(geoms$subsurface)) {
            stri_endswith_fixed(geoms$subsurface$class, "Detailed")
        } else {
            logical()
        }
        is_det_shading <- if (nrow(geoms$shading)) {
            stri_endswith_fixed(geoms$shading$class, "Detailed")
        } else {
            logical()
        }

        # update rules
        geoms$rules$coordinate_system <- detailed

        # -1 for world to relative and 1 for relative to world
        mult <- if (detailed == "relative") -1L else 1L

        if (any(is_det_surf)) {
            set(geoms$surface, which(is_det_surf), "mult", mult)
        }
        if (any(is_det_subsurf) && nrow(geoms$surface)) {
            set(geoms$subsurface, which(is_det_subsurf), "mult", mult)
        }
        if (any(is_det_shading) && nrow(geoms$surface)) {
            set(geoms$shading, which(is_det_shading), "mult", mult)
        }
    }

    if (
        !is.null(simple) &&
            simple != geoms$rules$rectangular_surface_coordinate_system
    ) {
        has_changed <- TRUE
        if (has_checked) {
            is_sim_surf <- !is_det_surf
            is_sim_subsurf <- !is_det_subsurf
            is_sim_shading <- !is_det_shading
        } else {
            is_sim_surf <- if (nrow(geoms$surface)) {
                !stri_endswith_fixed(geoms$surface$class, "Detailed")
            } else {
                logical()
            }
            is_sim_subsurf <- if (nrow(geoms$subsurface)) {
                !stri_endswith_fixed(geoms$subsurface$class, "Detailed")
            } else {
                logical()
            }
            is_sim_shading <- if (nrow(geoms$shading)) {
                !stri_endswith_fixed(geoms$shading$class, "Detailed")
            } else {
                logical()
            }
        }

        # update rules
        geoms$rules$rectangular_surface_coordinate_system <- simple

        # -1 for world to relative and 1 for relative to world
        mult <- if (simple == "relative") -1L else 1L

        if (any(is_sim_surf)) {
            set(geoms$surface, which(is_sim_surf), "mult", mult)
        }
        if (any(is_sim_subsurf) && nrow(geoms$surface)) {
            set(geoms$subsurface, which(is_sim_subsurf), "mult", mult)
        }
        if (any(is_sim_shading) && nrow(geoms$surface)) {
            set(geoms$shading, which(is_sim_shading), "mult", mult)
        }
    }

    if (
        !is.null(daylighting) &&
            daylighting !=
                geoms$rules$daylighting_reference_point_coordinate_system
    ) {
        has_changed <- TRUE
        # update rules
        geoms$rules$daylighting_reference_point_coordinate_system <- daylighting

        if (nrow(geoms$daylighting_point)) {
            # -1 for world to relative and 1 for relative to world
            mult <- if (daylighting == "relative") -1L else 1L
            set(geoms$daylighting_point, NULL, "mult", mult)
        }
    }

    if (!has_changed) {
        return(geoms)
    }

    # combine
    cols_meta <- c("id", "zone_name", "mult")
    meta <- rbindlist(list(
        if (nrow(geoms$surface)) fast_subset(geoms$surface, cols_meta),
        if (
            nrow(geoms$subsurface) && has_names(geoms$subsurface, "zone_name")
        ) {
            fast_subset(geoms$subsurface, cols_meta)
        },
        if (nrow(geoms$shading) && has_names(geoms$shading, "zone_name")) {
            fast_subset(geoms$shading, cols_meta)
        },
        if (nrow(geoms$daylighting_point)) {
            fast_subset(geoms$daylighting_point, cols_meta)
        }
    ))

    if (nrow(meta) && nrow(geoms$vertices)) {
        # add data to the vertices table
        add_joined_cols(meta, geoms$vertices, "id", c("zone_name", "mult"))

        # transform
        geoms$vertices[
            geoms$zone,
            on = c("zone_name" = "name"),
            c("x", "y", "z") := {
                x <- x + mult * i.x
                y <- y + mult * i.y
                z <- z + mult * i.z

                deg <- mult * (i.dir_relative_north)

                # rotate by z-axis
                # NOTE: use formula specific for z-rotation, avoid grouping to speed up
                rot <- deg != 0.0
                sina <- sin(deg_to_rad(deg[rot]))
                cosa <- cos(deg_to_rad(deg[rot]))

                x[rot] <- x[rot] * cosa + y[rot] * sina
                y[rot] <- x[rot] * -sina + y[rot] * cosa
                list(x, y, z)
            }
        ]

        set(geoms$vertices, NULL, c("zone_name", "mult"), NULL)
    }

    geoms
}
# }}}

# set_geom_vertices {{{
set_geom_vertices <- function(idf, geom, digits = NULL) {
    if (!NROW(geom$meta)) {
        return(idf)
    }

    # only works for detailed geometry classes
    fldid <- get_first_vertex_field_index(idf$version())
    map <- data.table(class = names(fldid), first_vertex = fldid)
    meta <- geom$meta[map, on = "class", nomatch = NULL, list(id, first_vertex)]
    if (!nrow(meta)) {
        return(idf)
    }

    vert <- geom$vertices[meta, on = "id", nomatch = NULL]
    if (!is.null(digits)) {
        assert_count(digits)
        vert[,
            c("x", "y", "z") := lapply(.SD, round, digits = digits),
            .SDcols = c("x", "y", "z")
        ]
    }

    vert <- melt.data.table(vert, id.vars = c("id", "index", "first_vertex"))
    setorderv(vert, c("id", "index"))
    vert[, field_index := first_vertex - 1L + seq_len(.N), by = "id"]

    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()
    idf_cache <- get_idf_cache(idf_env)
    idd_cache <- get_idd_cache(idd_env)
    u_ids <- collapse::funique(vert$id)
    v_rows <- idf_value_rows(idf_env, u_ids, order = "table", cache = idf_cache)
    if (length(v_rows)) {
        fld_dt <- idd_env$field
        v_oids <- .subset2(idf_env$value, "object_id")[v_rows]
        v_fids <- .subset2(idf_env$value, "field_id")[v_rows]
        v_fidx <- .subset2(fld_dt, "field_index")[idd_field_id_rows(
            idd_cache,
            fld_dt,
            v_fids
        )]
        m <- collapse::fmatch(
            list(.subset2(vert, "id"), .subset2(vert, "field_index")),
            list(v_oids, v_fidx),
            overid = 2L
        )
        ok <- collapse::whichNA(m, invert = TRUE)
        if (length(ok)) {
            idf_state_detach(idf_env, "value", preserve_cache = TRUE)
            vals <- .subset2(vert, "value")[ok]
            set(
                idf_env$value,
                v_rows[m[ok]],
                c("value_chr", "value_num"),
                list(as.character(vals), vals)
            )
        }
    }
    idf_state_commit(
        idf_env,
        log = priv$m_log,
        action = "add",
        modified = u_ids,
        structural = FALSE,
        name_changed = FALSE,
        dirty_oids = u_ids
    )

    idf
}
# }}}

# add_zone_space_name {{{
add_zone_space_name <- function(geoms) {
    if (!nrow(geoms$surface)) {
        return(geoms)
    }

    if (nrow(geoms$subsurface)) {
        geoms$subsurface[
            geoms$surface,
            on = c("building_surface_name" = "name"),
            `:=`(zone_name = i.zone_name, space_name = i.space_name)
        ]
    }
    if (nrow(geoms$shading)) {
        geoms$shading[
            geoms$surface,
            on = c("base_surface_name" = "name"),
            `:=`(zone_name = i.zone_name, space_name = i.space_name)
        ]
    }
    geoms
}
# }}}

# del_zone_space_name {{{
del_zone_space_name <- function(geoms) {
    if (nrow(geoms$subsurface) && has_names(geoms$subsurface, "zone_name")) {
        set(geoms$subsurface, NULL, c("zone_name", "space_name"), NULL)
    }
    if (nrow(geoms$shading) && has_names(geoms$shading, "zone_name")) {
        set(geoms$shading, NULL, c("zone_name", "space_name"), NULL)
    }
    geoms
}
# }}}

# normalize_geom_list {{{
normalize_geom_list <- function(geoms, enrich = TRUE) {
    if (enrich) {
        add_zone_space_name(geoms)
    }

    if (!nrow(geoms$zone)) {
        geoms$zone <- data.table(
            id = integer(),
            name = character(),
            x = double(),
            y = double(),
            z = double(),
            dir_relative_north = double()
        )
    } else {
        setcolorder(
            geoms$zone,
            c("id", "name", "x", "y", "z", "dir_relative_north")
        )
    }

    if (!nrow(geoms$space)) {
        geoms$space <- data.table(
            id = integer(),
            name = character(),
            type = character(),
            zone = character()
        )
    } else {
        setcolorder(geoms$space, c("id", "name", "type", "zone"))
    }

    surf_cols <- c(
        "id",
        "name",
        "class",
        "surface_type",
        "construction_name",
        "space_name",
        "zone_name",
        "outside_boundary_condition",
        "outside_boundary_condition_object",
        "sun_exposure",
        "wind_exposure"
    )
    if (!nrow(geoms$surface)) {
        geoms$surface <- data.table(
            id = integer(),
            name = character(),
            class = character(),
            surface_type = character(),
            construction_name = character(),
            space_name = character(),
            zone_name = character(),
            outside_boundary_condition = character(),
            outside_boundary_condition_object = character(),
            sun_exposure = character(),
            wind_exposure = character()
        )
    } else {
        setcolorder(geoms$surface, surf_cols)
    }

    subsurf_cols <- c(
        "id",
        "name",
        "class",
        "surface_type",
        "construction_name",
        "building_surface_name",
        "outside_boundary_condition_object",
        "zone_name",
        "space_name"
    )
    if (!nrow(geoms$subsurface)) {
        geoms$subsurface <- data.table(
            id = integer(),
            name = character(),
            class = character(),
            surface_type = character(),
            construction_name = character(),
            building_surface_name = character(),
            outside_boundary_condition_object = character(),
            zone_name = character(),
            space_name = character()
        )
    } else {
        if (!has_names(geoms$subsurface, "zone_name")) {
            set(geoms$subsurface, NULL, "zone_name", NA_character_)
        }
        if (!has_names(geoms$subsurface, "space_name")) {
            set(geoms$subsurface, NULL, "space_name", NA_character_)
        }
        setcolorder(geoms$subsurface, subsurf_cols)
    }

    shading_cols <- c(
        "id",
        "name",
        "class",
        "surface_type",
        "base_surface_name",
        "zone_name",
        "space_name"
    )
    if (!nrow(geoms$shading)) {
        geoms$shading <- data.table(
            id = integer(),
            name = character(),
            class = character(),
            surface_type = character(),
            base_surface_name = character(),
            zone_name = character(),
            space_name = character()
        )
    } else {
        if (!has_names(geoms$shading, "zone_name")) {
            set(geoms$shading, NULL, "zone_name", NA_character_)
        }
        if (!has_names(geoms$shading, "space_name")) {
            set(geoms$shading, NULL, "space_name", NA_character_)
        }
        setcolorder(geoms$shading, shading_cols)
    }

    if (!nrow(geoms$daylighting_point)) {
        geoms$daylighting_point <- data.table(
            id = integer(),
            name = character(),
            class = character(),
            zone_name = character()
        )
    } else {
        setcolorder(
            geoms$daylighting_point,
            c("id", "name", "class", "zone_name")
        )
    }

    if (!nrow(geoms$vertices)) {
        geoms$vertices <- data.table(
            id = integer(),
            index = integer(),
            x = double(),
            y = double(),
            z = double()
        )
    } else {
        setcolorder(geoms$vertices, c("id", "index", "x", "y", "z"))
    }

    geoms[c(
        "rules",
        "building",
        "zone",
        "space",
        "surface",
        "subsurface",
        "shading",
        "daylighting_point",
        "vertices"
    )]
}
# }}}

# remove_incomplete_vertices {{{
remove_incomplete_vertices <- function(vertices) {
    # only keep rows that have valid x, y, z values from the beginning
    vertices_valid <- na.omit(vertices, cols = c("x", "y", "z"))
    if (nrow(vertices_valid) != nrow(vertices)) {
        vertices <- vertices[, by = "id", {
            index <- index[index == seq_len(.N)]
            list(index = index, x = x[index], y = y[index], z = z[index])
        }]
    }
    vertices
}
# }}}

# reverse_idf_detailed_vertices {{{
reverse_idf_detailed_vertices <- function(idf, geom_class = NULL) {
    if (is.null(geom_class)) {
        geom_class <- get_geom_class(idf)
    }

    detailed <- geom_class[collapse::whichv(geom_class$subtype, "Detailed")]
    if (!nrow(detailed)) {
        return(idf)
    }

    # only works for detailed geometry classes
    fldid <- get_first_vertex_field_index(idf$version())
    map <- data.table(class = names(fldid), first_vertex = fldid)
    detailed <- detailed[
        map,
        on = "class",
        nomatch = NULL,
        list(class, first_vertex)
    ]

    dt <- idf$to_table(class = detailed$class)
    set(dt, NULL, "field_index", dt$index)

    dt <- dt[detailed, on = list(class, field_index >= first_vertex)][,
        by = "id",
        value := {
            i <- (index - field_index + 1L) %% 3L
            value[i == 1L] <- rev(value[i == 1L])
            value[i == 2L] <- rev(value[i == 2L])
            value[i == 0L] <- rev(value[i == 0L])
            value
        }
    ]

    idf$update(dt, .default = FALSE, .empty = TRUE)

    idf
}
# }}}

# apply_upper_left_corner_rule {{{
apply_upper_left_corner_rule <- function(vertices) {
    n <- nrow(vertices)
    if (!n) {
        return(vertices)
    }

    comp <- align_face_components(vertices)
    g <- comp$g
    gid <- g$group.id
    sizes <- g$group.sizes

    # Rigid-body inverse M^{-1} * v = R^T * v - min_v (zero per-surface solve())
    ax <- comp$inv_x - comp$min_x[gid]
    ay <- comp$inv_y - comp$min_y[gid]
    az <- comp$inv_z - comp$min_z[gid]

    has_poly <- sizes >= 3L
    if (!any(has_poly)) {
        return(vertices)
    }

    poly_mask <- has_poly[gid]
    if (any(az[poly_mask] >= 0.001)) {
        abort("invalid align transformation")
    }

    x <- .subset2(vertices, "x")
    y <- .subset2(vertices, "y")
    z <- .subset2(vertices, "z")
    x_out <- x
    y_out <- y
    z_out <- z

    n_grp <- g$N.groups
    ids <- .subset2(vertices, "id")
    is_contig <- (n_grp == 1L) || (sum(ids[-1L] != ids[-n]) == n_grp - 1L)

    starts <- if (is_contig) g$group.starts else NULL
    grp_rows <- if (is_contig) NULL else collapse::gsplit(seq_len(n), g)
    for (k in collapse::whichv(has_poly, TRUE)) {
        rows_k <- if (is_contig) {
            seq.int(starts[k], starts[k] + sizes[k] - 1L)
        } else {
            grp_rows[[k]]
        }
        m <- length(rows_k)
        max_y <- -Inf
        min_x <- Inf
        ulc_index <- 1L
        for (i in seq_len(m)) {
            idx <- rows_k[i]
            ayi <- ay[idx]
            axi <- ax[idx]
            if (max_y < ayi || (max_y < ayi + 1E-5 && min_x > axi)) {
                ulc_index <- i
                max_y <- ayi
                min_x <- axi
            }
        }
        if (ulc_index != 1L) {
            rot <- rows_k[c(seq.int(ulc_index, m), seq_len(ulc_index - 1L))]
            x_out[rows_k] <- x[rot]
            y_out[rows_k] <- y[rot]
            z_out[rows_k] <- z[rot]
        }
    }

    set(vertices, NULL, c("x", "y", "z"), list(x_out, y_out, z_out))
    vertices
}
# }}}

# get_vertices_from_specs {{{
get_vertices_from_specs <- function(azimuth, tilt, length, height, x0, y0, z0) {
    cos_azimuth <- cos(deg_to_rad(azimuth))
    sin_azimuth <- sin(deg_to_rad(azimuth))
    cos_tilt <- cos(deg_to_rad(tilt))
    sin_tilt <- sin(deg_to_rad(tilt))

    x_init <- list(0.0, 0.0, length, length)
    y_init <- list(height, 0.0, 0.0, height)

    x <- mapply(
        function(x, y) x0 - cos_azimuth * x - cos_tilt * sin_azimuth * y,
        x = x_init,
        y = y_init,
        SIMPLIFY = FALSE
    )

    y <- mapply(
        function(x, y) y0 + sin_azimuth * x - cos_tilt * cos_azimuth * y,
        x = x_init,
        y = y_init,
        SIMPLIFY = FALSE
    )

    z <- lapply(y_init, function(y) z0 + sin_tilt * y)

    list(x = x, y = y, z = z)
}
# }}}

# align_face_components {{{
align_face_components <- function(vertices) {
    g <- collapse::GRP(.subset2(vertices, "id"), sort = FALSE)
    norm <- get_outward_normal(vertices)
    m <- nrow(norm)

    nx <- .subset2(norm, "x")
    ny <- .subset2(norm, "y")
    nz <- .subset2(norm, "z")
    mag <- sqrt(nx * nx + ny * ny + nz * nz)
    zp_x <- nx / mag
    zp_y <- ny / mag
    zp_z <- nz / mag

    xp_x <- rep.int(NA_real_, m)
    xp_y <- rep.int(NA_real_, m)
    xp_z <- rep.int(NA_real_, m)
    yp_x <- rep.int(NA_real_, m)
    yp_y <- rep.int(NA_real_, m)
    yp_z <- rep.int(NA_real_, m)

    bad <- is.na(zp_z) | is.nan(zp_z)
    not_vert <- collapse::whichv(!bad & abs(zp_z) < 0.99, TRUE)
    if (length(not_vert)) {
        zx <- zp_x[not_vert]
        zy <- zp_y[not_vert]
        zz <- zp_z[not_vert]
        y0x <- -zz * zx
        y0y <- -zz * zy
        y0z <- 1.0 - zz * zz
        ym <- sqrt(y0x * y0x + y0y * y0y + y0z * y0z)
        ypx <- y0x / ym
        ypy <- y0y / ym
        ypz <- y0z / ym
        yp_x[not_vert] <- ypx
        yp_y[not_vert] <- ypy
        yp_z[not_vert] <- ypz
        # xp = yp x zp
        xp_x[not_vert] <- ypy * zz - ypz * zy
        xp_y[not_vert] <- ypz * zx - ypx * zz
        xp_z[not_vert] <- ypx * zy - ypy * zx
    }

    is_vert <- collapse::whichv(!bad & abs(zp_z) >= 0.99, TRUE)
    if (length(is_vert)) {
        zx <- zp_x[is_vert]
        zy <- zp_y[is_vert]
        zz <- zp_z[is_vert]
        x0x <- -1.0 + zx * zx
        x0y <- zx * zy
        x0z <- zx * zz
        xm <- sqrt(x0x * x0x + x0y * x0y + x0z * x0z)
        xpx <- x0x / xm
        xpy <- x0y / xm
        xpz <- x0z / xm
        xp_x[is_vert] <- xpx
        xp_y[is_vert] <- xpy
        xp_z[is_vert] <- xpz
        # yp = zp x xp
        yp_x[is_vert] <- zy * xpz - zz * xpy
        yp_y[is_vert] <- zz * xpx - zx * xpz
        yp_z[is_vert] <- zx * xpy - zy * xpx
    }

    # Orthogonal transpose R^T * v (exact inverse of rotation matrix [R 0; 0 1])
    gid <- g$group.id
    vx <- .subset2(vertices, "x")
    vy <- .subset2(vertices, "y")
    vz <- .subset2(vertices, "z")
    inv_x <- vx * xp_x[gid] + vy * xp_y[gid] + vz * xp_z[gid]
    inv_y <- vx * yp_x[gid] + vy * yp_y[gid] + vz * yp_z[gid]
    inv_z <- vx * zp_x[gid] + vy * zp_y[gid] + vz * zp_z[gid]

    mins <- collapse::fmin(
        list(x = inv_x, y = inv_y, z = inv_z),
        g = g,
        use.g.names = FALSE,
        na.rm = FALSE
    )

    min_x <- mins$x
    min_y <- mins$y
    min_z <- mins$z

    tx <- min_x * xp_x + min_y * yp_x + min_z * zp_x
    ty <- min_x * xp_y + min_y * yp_y + min_z * zp_y
    tz <- min_x * xp_z + min_y * yp_z + min_z * zp_z

    list(
        g = g,
        id = .subset2(norm, "id"),
        bad = bad,
        xp_x = xp_x,
        xp_y = xp_y,
        xp_z = xp_z,
        yp_x = yp_x,
        yp_y = yp_y,
        yp_z = yp_z,
        zp_x = zp_x,
        zp_y = zp_y,
        zp_z = zp_z,
        tx = tx,
        ty = ty,
        tz = tz,
        inv_x = inv_x,
        inv_y = inv_y,
        inv_z = inv_z,
        min_x = min_x,
        min_y = min_y,
        min_z = min_z
    )
}
# }}}

# align_face {{{
align_face <- function(vertices) {
    if (!nrow(vertices)) {
        return(data.table(id = integer(), trans = list()))
    }
    comp <- align_face_components(vertices)
    m <- length(comp$id)
    bad <- comp$bad
    xp_x <- comp$xp_x
    xp_y <- comp$xp_y
    xp_z <- comp$xp_z
    yp_x <- comp$yp_x
    yp_y <- comp$yp_y
    yp_z <- comp$yp_z
    zp_x <- comp$zp_x
    zp_y <- comp$zp_y
    zp_z <- comp$zp_z
    tx <- comp$tx
    ty <- comp$ty
    tz <- comp$tz

    na_mat <- matrix(NA_real_, nrow = 4L, ncol = 4L)
    trans_list <- vector("list", m)
    for (k in seq_len(m)) {
        if (bad[k]) {
            trans_list[[k]] <- na_mat
        } else {
            trans_list[[k]] <- matrix(
                c(
                    xp_x[k],
                    xp_y[k],
                    xp_z[k],
                    0.0,
                    yp_x[k],
                    yp_y[k],
                    yp_z[k],
                    0.0,
                    zp_x[k],
                    zp_y[k],
                    zp_z[k],
                    0.0,
                    tx[k],
                    ty[k],
                    tz[k],
                    1.0
                ),
                nrow = 4L,
                ncol = 4L
            )
        }
    }

    data.table(id = comp$id, trans = trans_list)
}
# }}}

# get_newall_vector {{{
get_newall_vector <- function(vertices) {
    # Reference: https://www.khronos.org/opengl/wiki/Calculating_a_Surface_Normal#Newell.27s_Method
    n <- nrow(vertices)
    if (!n) {
        return(data.table(
            id = integer(),
            x = double(),
            y = double(),
            z = double()
        ))
    }

    ids <- .subset2(vertices, "id")
    x <- .subset2(vertices, "x")
    y <- .subset2(vertices, "y")
    z <- .subset2(vertices, "z")

    g <- collapse::GRP(ids, sort = FALSE)
    n_grp <- g$N.groups
    is_contig <- (n_grp == 1L) || (sum(ids[-1L] != ids[-n]) == n_grp - 1L)

    if (!is_contig) {
        ord <- collapse::radixorder(g$group.id)
        ids <- ids[ord]
        x <- x[ord]
        y <- y[ord]
        z <- z[ord]
        g <- collapse::GRP(ids, sort = FALSE)
    }

    starts <- g$group.starts
    ends <- starts + g$group.sizes - 1L
    nx <- seq.int(2L, n + 1L)
    nx[ends] <- starts

    dx <- (z + z[nx]) * (y - y[nx])
    dy <- (x + x[nx]) * (z - z[nx])
    dz <- (y + y[nx]) * (x - x[nx])

    res <- collapse::fsum(
        list(x = dx, y = dy, z = dz),
        g = g,
        use.g.names = FALSE,
        na.rm = FALSE
    )
    data.table(id = grp_group_values(g), x = res$x, y = res$y, z = res$z)
}
# }}}

# get_outward_normal {{{
get_outward_normal <- function(vertices) {
    # calculate normal vector of surfaces using Newell Method
    # Reference: https://www.khronos.org/opengl/wiki/Calculating_a_Surface_Normal#Newell.27s_Method
    res <- get_newall_vector(vertices)
    if (nrow(res)) {
        x <- .subset2(res, "x")
        y <- .subset2(res, "y")
        z <- .subset2(res, "z")
        mag <- sqrt(x * x + y * y + z * z)
        set(res, NULL, c("x", "y", "z"), list(x / mag, y / mag, z / mag))
    }
    res
}
# }}}

# align_z_prime {{{
align_z_prime <- function(x, y, z) {
    axis_x <- c(1, 0, 0)
    axis_y <- c(0, 1, 0)
    axis_z <- c(0, 0, 1)
    axis_x_neg <- c(-1, 0, 0)

    zp <- normalize(c(x, y, z))

    dot_zp <- as.numeric(zp %*% axis_z)

    if (is.na(dot_zp) || is.nan(dot_zp)) {
        return(matrix(rep(NA_real_, 16L), ncol = 4L))
    }

    # check if face normal is up or down
    # not facing up or down, set yPrime along zAxis
    if (abs(dot_zp) < 0.99) {
        yp <- normalize(axis_z - as.numeric(zp %*% axis_z) * zp)
        xp <- crossproduct(yp, zp)
    } else {
        xp <- normalize(axis_x_neg - as.numeric(zp %*% axis_x_neg) * zp)
        yp <- crossproduct(zp, xp)
    }

    trans <- diag(nrow = 4L)
    trans[1:3, 1] <- xp
    trans[1:3, 2] <- yp
    trans[1:3, 3] <- zp
    trans
}
# }}}

# crossproduct {{{
crossproduct <- function(v1, v2) {
    v1[c(2L, 3L, 1L)] *
        v2[c(3L, 1L, 2L)] -
        v1[c(3L, 1L, 2L)] * v2[c(2L, 3L, 1L)]
}
# }}}

# normalize {{{
normalize <- function(v) v / sqrt(sum(v^2))
# }}}

# deg_to_rad {{{
deg_to_rad <- function(x) x / 180 * pi
# }}}

# rad_to_deg {{{
rad_to_deg <- function(x) x / pi * 180
# }}}

# get_angle {{{
get_angle <- function(v1, v2) {
    d <- rad_to_deg(acos(normalize(v1) %*% normalize(v2)))[1]
    if (v1[[1]] < 0) {
        d <- d + 180
    }
    d
}
# }}}

# get_tilt {{{
get_tilt <- function(out_norm) {
    get_angle(out_norm, c(0, 0, 1))
}
# }}}

# get_azimuth {{{
get_azimuth <- function(out_norm) {
    get_angle(out_norm, c(0, 1, 0))
}
# }}}

# get_area {{{
get_area <- function(newall) {
    sqrt(sum(newall^2)) / 2.0
}
# }}}

# vim: set fdm=marker:
