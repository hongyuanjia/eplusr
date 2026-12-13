# Output profile resolution, v9.4+ IDF configuration, and post-run cleanup helpers

RUN__OUTPUT_PRESETS <- c("default", "minimal", "bare")

RUN__OUTPUT_ALIASES <- c(
    sqlite = "sql",
    tabular = "table",
    extshd = "shading",
    zone_sizing = "zsz",
    system_sizing = "ssz",
    plant_component_sizing = "plant_sizing"
)

RUN__OUTPUT_SPECS <- list(
    sql = list(
        ep_fields = "Output SQLite",
        file_keys = "sqlite"
    ),
    sqlite_err = list(
        ep_fields = "Output SQLite",
        file_keys = "sqlite_err"
    ),
    err = list(
        ep_fields = character(),
        file_keys = "err"
    ),
    rdd = list(
        ep_fields = "Output RDD",
        file_keys = "rdd"
    ),
    mdd = list(
        ep_fields = "Output MDD",
        file_keys = "mdd"
    ),
    csv = list(
        ep_fields = "Output CSV",
        file_keys = c("variable", "meter")
    ),
    variable = list(
        ep_fields = "Output CSV",
        file_keys = "variable"
    ),
    meter = list(
        ep_fields = "Output CSV",
        file_keys = "meter"
    ),
    mtr = list(
        ep_fields = "Output MTR",
        file_keys = "mtr"
    ),
    eso = list(
        ep_fields = "Output ESO",
        file_keys = "eso"
    ),
    eio = list(
        ep_fields = "Output EIO",
        file_keys = "eio"
    ),
    table = list(
        ep_fields = "Output Tabular",
        file_keys = "table"
    ),
    json = list(
        ep_fields = "Output JSON",
        file_keys = c("json", "cbor", "msgpack", "epjson")
    ),
    audit = list(
        ep_fields = "Output AUDIT",
        file_keys = "audit"
    ),
    zsz = list(
        ep_fields = "Output Zone Sizing",
        file_keys = "zsz"
    ),
    ssz = list(
        ep_fields = "Output System Sizing",
        file_keys = "ssz"
    ),
    space_sizing = list(
        ep_fields = "Output Space Sizing",
        file_keys = character()
    ),
    plant_sizing = list(
        ep_fields = "Output Plant Component Sizing",
        file_keys = character()
    ),
    dxf = list(
        ep_fields = "Output DXF",
        file_keys = "dxf"
    ),
    bnd = list(
        ep_fields = "Output BND",
        file_keys = "bnd"
    ),
    svg = list(
        ep_fields = "Output BND",
        file_keys = "svg"
    ),
    mtd = list(
        ep_fields = "Output MTD",
        file_keys = "mtd"
    ),
    end = list(
        ep_fields = "Output END",
        file_keys = "end"
    ),
    shd = list(
        ep_fields = "Output SHD",
        file_keys = "shd"
    ),
    shading = list(
        ep_fields = "Output ExtShd",
        file_keys = "shading"
    ),
    dfs = list(
        ep_fields = "Output DFS",
        file_keys = "dfs"
    ),
    glhe = list(
        ep_fields = "Output GLHE",
        file_keys = "glhe"
    ),
    delight = list(
        ep_fields = c("Output DelightIn", "Output DelightELdmp", "Output DelightDFdmp"),
        file_keys = "delight"
    ),
    edd = list(
        ep_fields = "Output EDD",
        file_keys = "edd"
    ),
    dbg = list(
        ep_fields = "Output DBG",
        file_keys = "dbg"
    ),
    perflog = list(
        ep_fields = "Output PerfLog",
        file_keys = "perflog"
    ),
    sln = list(
        ep_fields = "Output SLN",
        file_keys = "sln"
    ),
    sci = list(
        ep_fields = "Output SCI",
        file_keys = "sci"
    ),
    wrl = list(
        ep_fields = "Output WRL",
        file_keys = "wrl"
    ),
    screen = list(
        ep_fields = "Output Screen",
        file_keys = "screen"
    ),
    tarcog = list(
        ep_fields = "Output Tarcog",
        file_keys = character()
    ),
    map = list(
        ep_fields = character(),
        file_keys = "map"
    ),
    ads = list(
        ep_fields = character(),
        file_keys = "ads"
    ),
    rvaudit = list(
        ep_fields = character(),
        file_keys = "rvaudit"
    ),
    log = list(
        ep_fields = character(),
        file_keys = "log"
    ),
    ipeso = list(
        ep_fields = "Output ESO",
        file_keys = "ipeso"
    ),
    ipmtr = list(
        ep_fields = "Output MTR",
        file_keys = "ipmtr"
    ),
    iperr = list(
        ep_fields = character(),
        file_keys = "iperr"
    ),
    epmidf = list(
        ep_fields = character(),
        file_keys = "epmidf"
    ),
    epmdet = list(
        ep_fields = character(),
        file_keys = "epmdet"
    ),
    expidf = list(
        ep_fields = character(),
        file_keys = "expidf"
    ),
    experr = list(
        ep_fields = character(),
        file_keys = "experr"
    ),
    bsmt = list(
        ep_fields = character(),
        file_keys = c("bsmt_idf", "bsmt_csv", "bsmt_out", "bsmt_audit")
    ),
    slab = list(
        ep_fields = character(),
        file_keys = c("slab_gtp", "slab_out", "slab_ger")
    )
)

run__output_profile <- function(output = "default", readvars = NULL) {
    assert_flag(readvars, null.ok = TRUE)

    if (!is.character(output) || !length(output) || anyNA(output)) {
        abort(
            "'output' must be 'default', 'minimal', 'bare', or a non-empty character vector of output types.",
            "invalid_output_profile"
        )
    }

    vals <- tolower(trimws(output))
    if (any(!nzchar(vals))) {
        abort(
            "'output' cannot contain empty strings.",
            "invalid_output_profile"
        )
    }

    if (length(vals) == 1L && vals %chin% RUN__OUTPUT_PRESETS) {
        mode <- vals
        if (identical(mode, "default")) {
            return(list(
                mode = "default",
                keep = NULL,
                readvars = if (is.null(readvars)) TRUE else isTRUE(readvars),
                hvac_diagram = TRUE,
                ep_fields = NULL,
                file_keys = NULL
            ))
        }
        keep <- if (identical(mode, "minimal")) {
            c("sql", "err", "rdd", "mdd")
        } else {
            c("sql", "err")
        }
        readvars_default <- FALSE
        hvac_diagram <- FALSE
    } else {
        if (any(vals %chin% RUN__OUTPUT_PRESETS)) {
            bad_presets <- unique(vals[vals %chin% RUN__OUTPUT_PRESETS])
            abort(
                sprintf(
                    "Output profile preset(s) %s cannot be combined with explicit output types.",
                    collapse_chr(bad_presets)
                ),
                "invalid_output_profile"
            )
        }

        alias_idx <- match(vals, names(RUN__OUTPUT_ALIASES))
        has_alias <- !is.na(alias_idx)
        if (any(has_alias)) {
            vals[has_alias] <- unname(RUN__OUTPUT_ALIASES[alias_idx[has_alias]])
        }

        known <- names(RUN__OUTPUT_SPECS)
        unknown <- unique(vals[!vals %chin% known])
        if (length(unknown)) {
            abort(
                sprintf(
                    "Invalid output type(s) in 'output': %s. Supported presets: %s. Supported types: %s.",
                    collapse_chr(unknown),
                    collapse_chr(RUN__OUTPUT_PRESETS),
                    collapse_chr(known)
                ),
                "invalid_output_profile"
            )
        }

        mode <- "custom"
        keep <- unique(vals)
        readvars_default <- any(keep %chin% c("csv", "variable", "mtr", "meter"))
        hvac_diagram <- any(keep %chin% c("bnd", "svg"))
    }

    resolved_readvars <- if (is.null(readvars)) readvars_default else isTRUE(readvars)
    ep_fields <- unique(unlist(lapply(RUN__OUTPUT_SPECS[keep], "[[", "ep_fields"), use.names = FALSE))
    file_keys <- unique(unlist(lapply(RUN__OUTPUT_SPECS[keep], "[[", "file_keys"), use.names = FALSE))

    if (isTRUE(resolved_readvars)) {
        if ("csv" %chin% keep) {
            ep_fields <- unique(c(ep_fields, "Output CSV", "Output ESO", "Output MTR"))
        }
        if ("variable" %chin% keep) {
            ep_fields <- unique(c(ep_fields, "Output CSV", "Output ESO"))
        }
        if ("meter" %chin% keep) {
            ep_fields <- unique(c(ep_fields, "Output CSV", "Output MTR"))
        }
        if ("mtr" %chin% keep) {
            ep_fields <- unique(c(ep_fields, "Output CSV", "Output MTR"))
            file_keys <- unique(c(file_keys, "meter"))
        }
        if (!any(keep %chin% c("csv", "variable", "mtr", "meter"))) {
            # Explicit readvars = TRUE override on minimal/bare/custom without csv/mtr:
            # enable ESO/MTR generation for ReadVarsESO and keep the resulting CSV outputs.
            ep_fields <- unique(c(ep_fields, "Output CSV", "Output ESO", "Output MTR"))
            file_keys <- unique(c(file_keys, "variable", "meter"))
        }
    }

    list(
        mode = mode,
        keep = keep,
        readvars = resolved_readvars,
        hvac_diagram = hvac_diagram,
        ep_fields = ep_fields,
        file_keys = file_keys
    )
}

run__resolve_output_idd <- function(pipe) {
    is_usable_idd <- function(idd) {
        is_idd(idd) && isTRUE(tryCatch(idd$is_valid_class("Version"), error = function(e) FALSE))
    }

    if (!is.null(pipe$idd) && file.exists(pipe$idd)) {
        idd <- tryCatch(with_silent(use_idd(pipe$idd)), error = function(e) NULL)
        if (is_usable_idd(idd)) return(idd)
    }

    if (!is.null(pipe$eplus_ver) && is_avail_idd(pipe$eplus_ver)) {
        idd <- tryCatch(with_silent(use_idd(pipe$eplus_ver)), error = function(e) NULL)
        if (is_usable_idd(idd)) return(idd)
    }

    if (!is.null(pipe$cmd$energyplus)) {
        idd_path <- file.path(dirname(pipe$cmd$energyplus), "Energy+.idd")
        if (file.exists(idd_path)) {
            idd <- tryCatch(with_silent(use_idd(idd_path)), error = function(e) NULL)
            if (is_usable_idd(idd)) return(idd)
        }
    }

    NULL
}

run__configure_idf_output <- function(idf, profile, eplus_ver = NULL, in_place = FALSE) {
    if (!is_idf(idf)) abort("'idf' must be an Idf object.", "invalid_output_profile")
    if (is.character(profile)) profile <- run__output_profile(profile)
    if (identical(profile$mode, "default")) {
        out <- if (in_place) idf else idf$clone(deep = TRUE)
        setattr(out, "output_modified", FALSE)
        return(out)
    }

    target <- if (in_place) idf else idf$clone(deep = TRUE)
    ver <- eplus_ver %||% target$version()
    if (!inherits(ver, "numeric_version")) ver <- numeric_version(as.character(ver))

    modified <- FALSE
    want_sql <- "sql" %chin% profile$keep
    want_dict <- any(c("rdd", "mdd") %chin% profile$keep)

    with_silent(without_checking({
        if (want_sql) {
            if (idf_add_output_sqlite(target)) modified <- TRUE
        } else if (ver < "9.4" && target$is_valid_class("Output:SQLite")) {
            target$del(target$object_id("Output:SQLite", simplify = TRUE), .force = TRUE)
            modified <- TRUE
        }

        if (want_dict) {
            if (idf_add_output_vardict(target)) modified <- TRUE
        }

        cls <- "OutputControl:Files"
        if (ver >= "9.4" && target$is_valid_class(cls, all = TRUE)) {
            all_fields <- target$definition(cls)$field_name()
            yes_fields <- intersect(profile$ep_fields, all_fields)

            vals <- as.list(rep.int("No", length(all_fields)))
            names(vals) <- all_fields
            if (length(yes_fields)) {
                vals[yes_fields] <- "Yes"
            }

            if (target$is_valid_class(cls)) {
                target$object_unique(cls)$set(vals)
            } else {
                target$add(OutputControl_Files = vals)
            }
            modified <- TRUE
        }
    }))

    setattr(target, "output_modified", modified)
    target
}

run__apply_output_profile <- function(pipe) {
    profile <- pipe$output_profile
    if (is.null(profile) || identical(profile$mode, "default")) {
        return(invisible(FALSE))
    }

    if (is.null(pipe$cmd$idf) || !file.exists(pipe$cmd$idf)) {
        return(invisible(FALSE))
    }

    idd <- run__resolve_output_idd(pipe)
    if (is.null(idd)) {
        return(invisible(FALSE))
    }

    idf <- tryCatch(with_silent(read_idf(pipe$cmd$idf, idd = idd)), error = function(e) NULL)
    if (is.null(idf)) {
        return(invisible(FALSE))
    }

    idf <- run__configure_idf_output(idf, profile, eplus_ver = pipe$eplus_ver, in_place = TRUE)
    if (isTRUE(attr(idf, "output_modified"))) {
        write_lines(idf$to_string(), pipe$cmd$idf)
        return(invisible(TRUE))
    }

    invisible(FALSE)
}

run__clean_output_files <- function(pipe, file) {
    profile <- pipe$output_profile
    if (is.null(profile) || identical(profile$mode, "default")) {
        return(file)
    }

    output_dir <- pipe$cmd$output_dir
    protected_keys <- c("idf", "imf", "epw", "resource")
    keep_keys <- profile$file_keys %||% character()

    # Protect input model, weather, and any external resource files from deletion
    protected_paths <- character()
    if (!is.null(pipe$cmd$model)) {
        protected_paths <- c(protected_paths, pipe$path_out(pipe$cmd$model))
    }
    if (!is.null(pipe$cmd$weather)) {
        protected_paths <- c(protected_paths, pipe$path_out(pipe$cmd$weather))
    }
    if (!is.null(pipe$resources) && length(pipe$resources)) {
        protected_paths <- c(protected_paths, normalizePath(pipe$resources, mustWork = FALSE))
    }
    for (pk in intersect(protected_keys, names(file))) {
        vals <- file[[pk]]
        vals <- vals[!is.na(vals) & nzchar(vals)]
        if (length(vals)) {
            protected_paths <- c(protected_paths, normalizePath(file.path(output_dir, vals), mustWork = FALSE))
        }
    }
    protected_paths <- unique(protected_paths)

    # Map kept inventory keys to get_eplus_output_name() keys (handles legacy 'epxidf' typo)
    keep_name_keys <- keep_keys
    if ("expidf" %chin% keep_keys) {
        keep_name_keys <- c(keep_name_keys, "epxidf")
    }

    all_out_names <- get_eplus_output_name(pipe$cmd$output_prefix, pipe$output_suffix)

    # Protect all kept output file paths in case any output category shares a filename
    kept_out_files <- unlist(all_out_names[intersect(names(all_out_names), keep_name_keys)], use.names = FALSE)
    kept_paths <- if (length(kept_out_files)) {
        normalizePath(file.path(output_dir, kept_out_files), mustWork = FALSE)
    } else {
        character()
    }
    for (kk in intersect(keep_keys, names(file))) {
        vals <- file[[kk]]
        vals <- vals[!is.na(vals) & nzchar(vals)]
        if (length(vals)) {
            kept_paths <- c(kept_paths, normalizePath(file.path(output_dir, vals), mustWork = FALSE))
        }
    }
    kept_paths <- unique(kept_paths)

    # Collect all non-whitelisted EnergyPlus output files for removal
    drop_name_keys <- setdiff(names(all_out_names), keep_name_keys)
    drop_candidates <- unlist(all_out_names[drop_name_keys], use.names = FALSE)
    drop_paths <- if (length(drop_candidates)) {
        normalizePath(file.path(output_dir, drop_candidates), mustWork = FALSE)
    } else {
        character()
    }

    drop_file_keys <- setdiff(names(file), c(protected_keys, keep_keys))
    for (dk in drop_file_keys) {
        vals <- file[[dk]]
        vals <- vals[!is.na(vals) & nzchar(vals)]
        if (length(vals)) {
            drop_paths <- c(drop_paths, normalizePath(file.path(output_dir, vals), mustWork = FALSE))
        }
    }

    drop_paths <- setdiff(unique(drop_paths), c(protected_paths, kept_paths))
    if (length(drop_paths)) {
        exist_drop <- drop_paths[file.exists(drop_paths)]
        if (length(exist_drop)) {
            unlink(exist_drop)
        }
    }

    # Reflect removed files in the finalized file inventory
    for (dk in drop_file_keys) {
        file[[dk]] <- NA_character_
    }

    file
}
