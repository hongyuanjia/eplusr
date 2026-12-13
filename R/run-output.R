# Output profile resolution, v9.4+ IDF configuration, and EPTEMP move-boundary helpers

RUN__OUTPUT_PRESETS <- c("default", "minimal", "bare")

RUN__OUTPUT_ALIASES <- c(
    sqlite = "sql",
    tabular = "table",
    extshd = "shading",
    zone_sizing = "zsz",
    system_sizing = "ssz",
    space_sizing = "spsz",
    plant_sizing = "psz",
    plant_component_sizing = "psz"
)

RUN__OUTPUT_SPECS <- list(
    sql = list(
        # EnergyPlus requires Output EIO = Yes to populate InitializationSummary
        # tables in SQLite; the .eio file itself is gated out unless requested.
        ep_fields = c("Output SQLite", "Output EIO"),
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
    spsz = list(
        ep_fields = "Output Space Sizing",
        file_keys = "spsz"
    ),
    psz = list(
        ep_fields = "Output Plant Component Sizing",
        file_keys = "psz"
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
        ep_fields = c(
            "Output DelightIn",
            "Output DelightELdmp",
            "Output DelightDFdmp"
        ),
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

# Resolve and validate a simulation output profile specification into an
# internal `eplusr_output_profile` object describing kept output keys,
# OutputControl:Files fields, and post-processor flags. Already-resolved
# profiles are returned directly to avoid redundant parsing across internal
# call layers.
run__output_profile <- function(output = "default", readvars = NULL) {
    assert_flag(readvars, null.ok = TRUE)

    if (inherits(output, "eplusr_output_profile")) {
        if (
            is.null(readvars) ||
                identical(isTRUE(readvars), isTRUE(output$readvars))
        ) {
            return(output)
        }
        output <- if (identical(output$mode, "custom")) {
            output$keep
        } else {
            output$mode
        }
    }

    if (!is.character(output) || !length(output) || anyNA(output)) {
        abort(
            "'output' must be 'default', 'minimal', 'bare', or a non-empty character vector of output types.",
            "invalid_output_profile"
        )
    }

    vals <- unname(tolower(trimws(output)))
    if (any(!nzchar(vals))) {
        abort(
            "'output' cannot contain empty strings.",
            "invalid_output_profile"
        )
    }

    if (length(vals) == 1L && vals %chin% RUN__OUTPUT_PRESETS) {
        mode <- vals[[1L]]
        if (identical(mode, "default")) {
            return(structure(
                list(
                    mode = "default",
                    keep = NULL,
                    readvars = if (is.null(readvars)) {
                        TRUE
                    } else {
                        isTRUE(readvars)
                    },
                    hvac_diagram = TRUE,
                    ep_fields = NULL,
                    file_keys = NULL
                ),
                class = "eplusr_output_profile"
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
        readvars_default <- any(keep %chin% c("csv", "variable", "meter"))
        hvac_diagram <- "svg" %chin% keep
    }

    resolved_readvars <- if (is.null(readvars)) {
        readvars_default
    } else {
        isTRUE(readvars)
    }
    ep_fields <- unique(unlist(
        lapply(RUN__OUTPUT_SPECS[keep], "[[", "ep_fields"),
        use.names = FALSE
    ))
    file_keys <- unique(unlist(
        lapply(RUN__OUTPUT_SPECS[keep], "[[", "file_keys"),
        use.names = FALSE
    ))

    if (isTRUE(resolved_readvars)) {
        if ("csv" %chin% keep) {
            ep_fields <- unique(c(
                ep_fields,
                "Output CSV",
                "Output ESO",
                "Output MTR"
            ))
        }
        if ("variable" %chin% keep) {
            ep_fields <- unique(c(ep_fields, "Output CSV", "Output ESO"))
        }
        if ("meter" %chin% keep) {
            ep_fields <- unique(c(ep_fields, "Output CSV", "Output MTR"))
        }
        if (!any(keep %chin% c("csv", "variable", "meter"))) {
            # Explicit readvars = TRUE override on minimal/bare/custom without
            # CSV types: enable ESO/MTR inputs for ReadVarsESO and keep CSVs.
            ep_fields <- unique(c(
                ep_fields,
                "Output CSV",
                "Output ESO",
                "Output MTR"
            ))
            file_keys <- unique(c(file_keys, "variable", "meter"))
        }
    }

    structure(
        list(
            mode = mode,
            keep = keep,
            readvars = resolved_readvars,
            hvac_diagram = hvac_diagram,
            ep_fields = ep_fields,
            file_keys = file_keys
        ),
        class = "eplusr_output_profile"
    )
}

# Locate a usable Idd object for configuring the temporary simulation IDF
# copy inside EPTEMP, preferring an explicit pipe$idd, then cached versioned
# IDD, then Energy+.idd beside the resolved EnergyPlus executable.
run__resolve_output_idd <- function(pipe) {
    is_usable_idd <- function(idd) {
        is_idd(idd) &&
            isTRUE(tryCatch(
                idd$is_valid_class("Version"),
                error = function(e) FALSE
            ))
    }

    if (!is.null(pipe$idd) && file.exists(pipe$idd)) {
        idd <- tryCatch(
            with_silent(use_idd(pipe$idd)),
            error = function(e) NULL
        )
        if (is_usable_idd(idd)) return(idd)
    }

    if (!is.null(pipe$eplus_ver) && is_avail_idd(pipe$eplus_ver)) {
        idd <- tryCatch(
            with_silent(use_idd(pipe$eplus_ver)),
            error = function(e) NULL
        )
        if (is_usable_idd(idd)) return(idd)
    }

    if (!is.null(pipe$cmd$energyplus)) {
        idd_path <- file.path(dirname(pipe$cmd$energyplus), "Energy+.idd")
        if (file.exists(idd_path)) {
            idd <- tryCatch(
                with_silent(use_idd(idd_path)),
                error = function(e) NULL
            )
            if (is_usable_idd(idd)) return(idd)
        }
    }

    NULL
}

# Configure Output:SQLite, Output:VariableDictionary, and (on EnergyPlus
# v9.4+) OutputControl:Files on an Idf object according to `profile`. Clones
# by default so caller-owned Idf objects are never mutated; passes `in_place =
# TRUE` only for the temporary EPTEMP copy.
run__configure_idf_output <- function(
    idf,
    profile,
    eplus_ver = NULL,
    in_place = FALSE
) {
    if (!is_idf(idf)) {
        abort("'idf' must be an Idf object.", "invalid_output_profile")
    }
    if (is.character(profile)) {
        profile <- run__output_profile(profile)
    }
    if (identical(profile$mode, "default")) {
        out <- if (in_place) idf else idf$clone(deep = TRUE)
        setattr(out, "output_modified", FALSE)
        return(out)
    }

    target <- if (in_place) idf else idf$clone(deep = TRUE)
    ver <- eplus_ver %||% target$version()
    if (!inherits(ver, "numeric_version")) {
        ver <- numeric_version(as.character(ver))
    }

    modified <- FALSE
    want_sql <- "sql" %chin% profile$keep
    want_dict <- any(c("rdd", "mdd") %chin% profile$keep)

    with_silent(without_checking({
        if (want_sql) {
            if (idf_add_output_sqlite(target)) modified <- TRUE
        } else if (ver < "9.4" && target$is_valid_class("Output:SQLite")) {
            target$del(
                target$object_id("Output:SQLite", simplify = TRUE),
                .force = TRUE
            )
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

# Apply a non-default output profile to the temporary simulation IDF inside
# EPTEMP before launching EnergyPlus. Aborts clearly instead of silently
# skipping when the IDD cannot be located or the IDF fails to parse.
run__apply_output_profile <- function(pipe) {
    profile <- pipe$output_profile
    if (is.null(profile) || identical(profile$mode, "default")) {
        return(invisible(FALSE))
    }

    if (is.null(pipe$cmd$idf) || !file.exists(pipe$cmd$idf)) {
        abort(
            sprintf(
                "Failed to apply output profile '%s': simulation IDF '%s' does not exist.",
                profile$mode,
                pipe$cmd$idf %||% "<NULL>"
            ),
            "output_profile_apply"
        )
    }

    idd <- run__resolve_output_idd(pipe)
    if (is.null(idd)) {
        abort(
            sprintf(
                "Failed to apply output profile '%s': unable to locate a valid EnergyPlus IDD for version '%s'.",
                profile$mode,
                as.character(pipe$eplus_ver %||% "<unknown>")
            ),
            "output_profile_apply"
        )
    }

    idf <- tryCatch(
        with_silent(read_idf(pipe$cmd$idf, idd = idd)),
        error = function(e) {
            abort(
                sprintf(
                    "Failed to apply output profile '%s': failed to parse simulation IDF '%s': %s",
                    profile$mode,
                    basename(pipe$cmd$model %||% pipe$cmd$idf),
                    conditionMessage(e)
                ),
                "output_profile_apply"
            )
        }
    )

    idf <- run__configure_idf_output(
        idf,
        profile,
        eplus_ver = pipe$eplus_ver,
        in_place = TRUE
    )
    # Protect any external dependencies revealed after EPMacro/ExpandObjects
    ext_deps <- run__idf_external_dep_paths(
        idf,
        c(pipe$cmd$output_dir, dirname(pipe$cmd$model))
    )
    if (length(ext_deps)) {
        pipe$protected_paths <- unique(c(
            pipe$protected_paths,
            run__path_key(ext_deps),
            run__path_key(normalizePath(ext_deps, mustWork = FALSE))
        ))
    }
    if (isTRUE(attr(idf, "output_modified"))) {
        write_lines(idf$to_string(), pipe$cmd$idf)
        return(invisible(TRUE))
    }

    invisible(FALSE)
}

# Check whether a simulation output inventory key is allowed to be moved from
# EPTEMP into output_dir under `profile`.
run__should_keep_file <- function(profile, key) {
    if (is.null(profile) || identical(profile$mode, "default")) {
        return(TRUE)
    }
    is.character(key) &&
        length(key) == 1L &&
        !is.na(key) &&
        key %chin% profile$file_keys
}

# Check whether ReadVarsESO should process the .mtr output under pipe's profile.
run__want_readvars_mtr <- function(pipe) {
    profile <- pipe$output_profile
    if (is.null(profile) || identical(profile$mode, "default")) {
        return(TRUE)
    }
    keys <- profile$file_keys
    "meter" %chin% keys || ("rvaudit" %chin% keys && !"variable" %chin% keys)
}

# Check whether ReadVarsESO should process the .eso output under pipe's profile.
run__want_readvars_eso <- function(pipe) {
    profile <- pipe$output_profile
    if (is.null(profile) || identical(profile$mode, "default")) {
        return(TRUE)
    }
    keys <- profile$file_keys
    "variable" %chin% keys || ("rvaudit" %chin% keys && !"meter" %chin% keys)
}

# Build a comparable path key by normalizing only the parent directory so
# symlink basenames in output_dir are never dereferenced to external targets.
run__path_key <- function(path) {
    if (!length(path)) {
        return(character())
    }
    norm <- file.path(
        normalizePath(dirname(path), mustWork = FALSE),
        basename(path)
    )
    if (os_type() %in% c("windows", "macos")) tolower(norm) else norm
}

# Collect external file dependency paths referenced by a parsed Idf across
# `base_dirs`, preserving unresolved paths alongside normalized targets so
# symlinked files inside output_dir remain protected from output overwrites.
run__idf_external_dep_paths <- function(idf, base_dirs) {
    if (!is_idf(idf) || !length(base_dirs)) {
        return(character())
    }
    base_dirs <- unique(base_dirs[!is.na(base_dirs) & nzchar(base_dirs)])
    base_dirs <- base_dirs[dir.exists(base_dirs)]
    if (!length(base_dirs)) {
        return(character())
    }

    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()
    if (!idf_has_external_dep_class(idd_env, idf_env)) {
        return(character())
    }

    out <- character()
    for (bdir in base_dirs) {
        val <- tryCatch(
            get_idf_external_deps(idd_env, idf_env, base_dir = bdir),
            error = function(e) data.table()
        )
        if (!nrow(val)) {
            next
        }
        paths <- val$path
        non_py <- if ("class_name" %in% names(val)) {
            val$class_name != "PythonPlugin:Instance"
        } else {
            rep.int(TRUE, nrow(val))
        }
        if (any(non_py) && "value_chr" %in% names(val)) {
            raw <- val$value_chr[non_py]
            raw <- raw[!is.na(raw) & nzchar(raw)]
            if (length(raw)) {
                raw_resolved <- data.table::fifelse(
                    is_abs_path(raw),
                    raw,
                    file.path(bdir, raw)
                )
                paths <- c(paths, raw_resolved)
            }
        }
        out <- c(out, paths[!is.na(paths) & nzchar(paths)])
    }
    unique(out)
}

# Detect external file dependency paths referenced by pipe$cmd$model so
# simulation outputs cannot overwrite them even when copy_external = FALSE.
# Uses a fast fixed-string pre-scan to avoid parsing models without external
# dependency classes.
run__model_external_deps <- function(pipe) {
    model <- pipe$cmd$model
    if (is.null(model) || !file.exists(model)) {
        return(character())
    }
    if (!job_model_store_file_has_ext_class(model)) {
        return(character())
    }
    idd <- run__resolve_output_idd(pipe)
    if (is.null(idd)) {
        return(character())
    }
    idf <- tryCatch(
        with_silent(read_idf(model, idd = idd)),
        error = function(e) NULL
    )
    if (is.null(idf)) {
        return(character())
    }
    run__idf_external_dep_paths(
        idf,
        c(pipe$cmd$output_dir, dirname(model))
    )
}

# Collect comparable path keys for protected input model, weather, explicit
# resources, and IDF external dependency files in output_dir that simulation
# outputs must never delete or overwrite.
run__protected_output_paths <- function(
    pipe,
    resources = pipe$resources,
    extra_paths = character()
) {
    paths <- c(
        if (!is.null(pipe$cmd$model)) {
            c(pipe$cmd$model, pipe$path_out(pipe$cmd$model))
        },
        if (!is.null(pipe$cmd$weather)) {
            c(pipe$cmd$weather, pipe$path_out(pipe$cmd$weather))
        },
        if (!is.null(resources) && length(resources)) {
            c(resources, pipe$path_out(resources))
        },
        if (!is.null(extra_paths) && length(extra_paths)) extra_paths
    )
    paths <- paths[!is.na(paths) & nzchar(paths)]
    if (!length(paths)) {
        return(character())
    }
    unique(c(
        run__path_key(paths),
        run__path_key(normalizePath(paths, mustWork = FALSE))
    ))
}

# Check whether a simulation result's recorded file inventory includes
# `target_path`. Returns TRUE when no inventory is present (e.g. legacy or
# synthetic test mocks without a `file` list).
run__inventory_has_output <- function(result, target_path) {
    if (!is.list(result) || !is.list(result$file)) {
        return(TRUE)
    }
    recorded <- unlist(result$file, recursive = FALSE, use.names = FALSE)
    recorded <- recorded[!is.na(recorded) & nzchar(recorded)]
    if (!length(recorded)) {
        return(FALSE)
    }
    target_name <- basename(target_path)
    if (os_type() %in% c("windows", "macos")) {
        tolower(target_name) %chin% tolower(recorded)
    } else {
        target_name %chin% recorded
    }
}

# Abort before moving a kept simulation output into output_dir if its target
# path collides with a protected input model, weather, or resource file.
run__assert_no_output_collision <- function(pipe, dst, key) {
    if (!length(dst) || all(is.na(dst))) {
        return(invisible(NULL))
    }
    protected <- pipe$protected_paths
    if (is.null(protected) || !length(protected)) {
        return(invisible(NULL))
    }

    valid <- dst[!is.na(dst) & nzchar(dst)]
    if (!length(valid)) {
        return(invisible(NULL))
    }

    hit <- run__path_key(valid) %chin% protected
    if (any(hit)) {
        bad <- unique(basename(valid[hit]))
        abort(
            sprintf(
                "Simulation output %s (type '%s') conflicts with protected input or resource file %s. Rename the conflicting file or exclude this output type.",
                collapse_chr(bad),
                key %||% "<unknown>",
                collapse_chr(bad)
            ),
            "output_file_collision"
        )
    }

    invisible(NULL)
}
