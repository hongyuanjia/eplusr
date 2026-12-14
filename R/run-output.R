# Output profile resolution, v9.4+ IDF configuration, and EPTEMP move-boundary helpers

RUN__OUTPUT_PRESETS <- c("default", "minimal", "bare")

# Non-output input keys excluded from strict output inventory membership checks.
# "idf" is intentionally retained for backward compatibility with
# `$locate_output(".idf")` (covered by test-sql.R).
RUN__INPUT_FILE_KEYS <- c("imf", "epw", "resource")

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
        readvars_default <- any(
            keep %chin% c("csv", "variable", "meter", "rvaudit")
        )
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
            if ("rvaudit" %chin% keep) {
                # Audit-only profile: enable ESO/MTR inputs for ReadVarsESO
                # without adding variable/meter CSVs to kept output keys.
                ep_fields <- unique(c(ep_fields, "Output ESO", "Output MTR"))
            } else {
                # Explicit readvars = TRUE override on minimal/bare/custom without
                # CSV/rvaudit types: enable ESO/MTR inputs and keep CSVs.
                ep_fields <- unique(c(
                    ep_fields,
                    "Output CSV",
                    "Output ESO",
                    "Output MTR"
                ))
                file_keys <- unique(c(file_keys, "variable", "meter"))
            }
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

# Validate that an explicit output_prefix is a single filename component without
# directory separators, relative directory segments, or Windows drive prefixes
# so EnergyPlus cannot write outside EPTEMP.
run__assert_output_prefix <- function(output_prefix) {
    if (is.null(output_prefix)) {
        return(invisible(NULL))
    }
    if (
        !is.character(output_prefix) ||
            length(output_prefix) != 1L ||
            is.na(output_prefix) ||
            !nzchar(output_prefix) ||
            output_prefix %in% c(".", "..") ||
            grepl("[/\\\\]", output_prefix) ||
            grepl("^[A-Za-z]:", output_prefix)
    ) {
        shown <- if (
            is.character(output_prefix) &&
                length(output_prefix) == 1L &&
                !is.na(output_prefix)
        ) {
            surround(output_prefix)
        } else {
            "<invalid>"
        }
        abort(
            sprintf(
                "Invalid 'output_prefix' %s: must be a non-empty filename without directory separators or relative path components.",
                shown
            ),
            "invalid_output_prefix"
        )
    }
    invisible(NULL)
}

# Validate source/destination copy pairs before writing into output_dir:
# reject conflicting duplicate basenames pointing to different files and refuse
# to overwrite an existing destination symlink whose target differs from source.
run__assert_safe_copy <- function(from, to, label = "file") {
    if (!length(from)) {
        return(invisible(NULL))
    }
    from_norm <- normalizePath(from, mustWork = TRUE)
    from_keys <- run__path_key(from_norm)
    to_keys <- run__path_key(to)

    if (length(to_keys) > 1L && anyDuplicated(to_keys)) {
        dup_keys <- unique(to_keys[duplicated(to_keys)])
        bad <- vcapply(
            dup_keys,
            function(dk) {
                idx <- which(to_keys == dk)
                if (length(unique(from_keys[idx])) > 1L) {
                    basename(to[[idx[[1L]]]])
                } else {
                    NA_character_
                }
            },
            use.names = FALSE
        )
        bad <- bad[!is.na(bad)]
        if (length(bad)) {
            abort(
                sprintf(
                    "Conflicting %s file(s) map to the same destination %s.",
                    label,
                    collapse_chr(unique(bad))
                ),
                "output_file_collision"
            )
        }
    }

    dst_paths <- file.path(
        normalizePath(dirname(to), mustWork = FALSE),
        basename(to)
    )
    links <- Sys.readlink(dst_paths)
    is_link <- !is.na(links) & nzchar(links)
    if (any(is_link)) {
        link_idx <- which(is_link)
        bad_mask <- vlapply(link_idx, function(i) {
            !(file.exists(dst_paths[[i]]) &&
                identical(
                    run__path_key(normalizePath(
                        dst_paths[[i]],
                        mustWork = TRUE
                    )),
                    from_keys[[i]]
                ))
        })
        if (any(bad_mask)) {
            bad_links <- basename(dst_paths[link_idx[bad_mask]])
            abort(
                sprintf(
                    "Refusing to overwrite destination symlink %s when copying %s file(s).",
                    collapse_chr(unique(bad_links)),
                    label
                ),
                "output_file_collision"
            )
        }
    }

    invisible(NULL)
}

# Snapshot existing non-directory files (including symlinks) in a directory so
# they remain protected if external dependency discovery cannot parse the IDF.
run__list_existing_files <- function(dir) {
    if (is.null(dir) || is.na(dir) || !nzchar(dir) || !dir.exists(dir)) {
        return(character())
    }
    entries <- list.files(
        dir,
        all.files = TRUE,
        full.names = TRUE,
        no.. = TRUE
    )
    if (!length(entries)) {
        return(character())
    }
    entries[!dir.exists(entries)]
}

# Register additional protected file paths onto a simulation pipeline so neither
# default cleanup nor output moves can delete or overwrite them.
run__register_protected_paths <- function(pipe, paths) {
    paths <- paths[!is.na(paths) & nzchar(paths)]
    if (!length(paths)) {
        return(invisible(pipe))
    }
    pipe$protected_paths <- unique(c(
        pipe$protected_paths,
        run__path_key(paths),
        run__path_key(normalizePath(paths, mustWork = FALSE))
    ))
    invisible(pipe)
}

# Apply a non-default output profile to the temporary simulation IDF inside
# EPTEMP before launching EnergyPlus, and inspect expanded inputs for external
# dependencies across all profiles (including "default"). Aborts clearly on
# non-default profiles when the IDD cannot be located or the IDF fails to parse.
run__apply_output_profile <- function(pipe) {
    profile <- pipe$output_profile
    base_dirs <- c(
        pipe$cmd$sim_dir,
        pipe$cmd$output_dir,
        if (!is.null(pipe$cmd$model)) dirname(pipe$cmd$model)
    )

    if (is.null(profile) || identical(profile$mode, "default")) {
        # Skip re-parsing when preprocessors did not modify the model, since
        # ep_pipeline_init() already scanned pipe$cmd$model.
        if (isTRUE(pipe$idf_modified_by_preproc)) {
            ext_info <- run__scan_file_external_deps(
                pipe$cmd$idf,
                base_dirs = base_dirs,
                idd = pipe$idd,
                eplus_ver = pipe$eplus_ver,
                energyplus = pipe$cmd$energyplus,
                output_dir = pipe$cmd$output_dir
            )
            if (length(ext_info$paths)) {
                run__register_protected_paths(pipe, ext_info$paths)
            }
            if (isTRUE(ext_info$uncertain)) {
                pipe$ext_dep_uncertain <- TRUE
                run__register_protected_paths(pipe, pipe$preexisting_out_files)
            }
        }
        if (isTRUE(pipe$defer_default_clean)) {
            .clean_wd(
                pipe$path_out(pipe$cmd$model),
                pipe$output_suffix,
                exclude_keys = pipe$protected_paths
            )
            pipe$defer_default_clean <- FALSE
        }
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
    ext_info <- run__idf_external_dep_paths(
        idf,
        base_dirs,
        output_dir = pipe$cmd$output_dir
    )
    if (length(ext_info$paths)) {
        run__register_protected_paths(pipe, ext_info$paths)
    }
    if (isTRUE(ext_info$uncertain)) {
        pipe$ext_dep_uncertain <- TRUE
        run__register_protected_paths(pipe, pipe$preexisting_out_files)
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
# Returns list(paths = character(), uncertain = logical(1L)).
run__idf_external_dep_paths <- function(idf, base_dirs, output_dir = NULL) {
    if (!is_idf(idf)) {
        return(list(paths = character(), uncertain = FALSE))
    }
    base_dirs <- unique(base_dirs[!is.na(base_dirs) & nzchar(base_dirs)])
    base_dirs <- base_dirs[dir.exists(base_dirs)]
    if (!length(base_dirs)) {
        return(list(paths = character(), uncertain = FALSE))
    }

    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()
    if (!idf_has_external_dep_class(idd_env, idf_env)) {
        return(list(paths = character(), uncertain = FALSE))
    }

    has_out_dir <- !is.null(output_dir) &&
        length(output_dir) == 1L &&
        !is.na(output_dir) &&
        nzchar(output_dir)

    # Query IDF external dependency values once against base_dirs[[1L]], then
    # vectorize standard path resolution across all remaining base_dirs. Only
    # re-query get_idf_external_deps() for remaining dirs when PythonPlugin or
    # FMU classes are present (whose search paths / archives depend on base_dir).
    val0 <- tryCatch(
        get_idf_external_deps(idd_env, idf_env, base_dir = base_dirs[[1L]]),
        error = function(e) NULL
    )
    if (is.null(val0)) {
        return(list(paths = character(), uncertain = TRUE))
    }

    chunks <- vector("list", length(base_dirs) + 2L)
    k <- 0L
    uncertain <- FALSE

    if (nrow(val0)) {
        k <- k + 1L
        chunks[[k]] <- c(
            val0$path,
            unlist(attr(val0, "extra"), use.names = FALSE)
        )
        non_py <- if ("class_name" %in% names(val0)) {
            val0$class_name != "PythonPlugin:Instance"
        } else {
            rep.int(TRUE, nrow(val0))
        }
        if (any(non_py) && "value_chr" %in% names(val0)) {
            raw <- unique(val0$value_chr[non_py])
            raw <- raw[!is.na(raw) & nzchar(raw)]
            if (length(raw)) {
                is_abs <- is_abs_path(raw)
                abs_raw <- raw[is_abs]
                rel_raw <- raw[!is_abs]
                rel_resolved <- if (length(rel_raw)) {
                    unlist(
                        lapply(base_dirs, function(bd) file.path(bd, rel_raw)),
                        use.names = FALSE
                    )
                } else {
                    character()
                }
                up_resolved <- character()
                # Predict EPTEMP child-dir relative paths (e.g. "../model.csv")
                # against output_dir even before EPTEMP is created.
                if (has_out_dir && length(rel_raw)) {
                    rel_clean <- sub("^(?:\\.[/\\\\])+", "", rel_raw)
                    up <- grepl("^\\.\\.[/\\\\]", rel_clean)
                    if (any(up)) {
                        up_resolved <- file.path(
                            output_dir,
                            sub("^\\.\\.[/\\\\]", "", rel_clean[up])
                        )
                    }
                }
                k <- k + 1L
                chunks[[k]] <- c(abs_raw, rel_resolved, up_resolved)
            }
        }
    }

    needs_per_dir <- length(base_dirs) > 1L &&
        (idf$is_valid_class("PythonPlugin:Instance") ||
            (nrow(val0) && any(tools::file_ext(val0$path) == "fmu")))
    if (needs_per_dir) {
        for (bdir in base_dirs[-1L]) {
            val <- tryCatch(
                get_idf_external_deps(idd_env, idf_env, base_dir = bdir),
                error = function(e) NULL
            )
            if (is.null(val)) {
                uncertain <- TRUE
                next
            }
            if (nrow(val)) {
                k <- k + 1L
                chunks[[k]] <- c(
                    val$path,
                    unlist(attr(val, "extra"), use.names = FALSE)
                )
            }
        }
    }

    out <- if (k > 0L) {
        unlist(chunks[seq_len(k)], use.names = FALSE)
    } else {
        character()
    }
    out <- unique(out[!is.na(out) & nzchar(out)])
    list(paths = out, uncertain = uncertain)
}

# Scan an IDF file on disk for external file dependencies using a fast
# fixed-string pre-scan. Marks `uncertain = TRUE` when the file mentions an
# external dependency class but IDD resolution, parsing, or extraction fails.
run__scan_file_external_deps <- function(
    file_path,
    base_dirs,
    idd = NULL,
    eplus_ver = NULL,
    energyplus = NULL,
    output_dir = NULL,
    skip_prescan = FALSE
) {
    if (is.null(file_path) || !length(file_path) || !file.exists(file_path)) {
        return(list(paths = character(), uncertain = FALSE))
    }
    if (
        !isTRUE(skip_prescan) && !job_model_store_file_has_ext_class(file_path)
    ) {
        return(list(paths = character(), uncertain = FALSE))
    }
    idd_obj <- run__resolve_output_idd(list(
        idd = idd,
        eplus_ver = eplus_ver,
        cmd = list(energyplus = energyplus)
    ))
    if (is.null(idd_obj)) {
        return(list(paths = character(), uncertain = TRUE))
    }
    idf <- tryCatch(
        with_silent(read_idf(file_path, idd = idd_obj)),
        error = function(e) NULL
    )
    if (is.null(idf)) {
        return(list(paths = character(), uncertain = TRUE))
    }
    run__idf_external_dep_paths(idf, base_dirs, output_dir = output_dir)
}

# Detect external file dependency paths referenced by pipe$cmd$model so
# simulation outputs cannot overwrite them even when copy_external = FALSE.
run__model_external_deps <- function(pipe, skip_prescan = FALSE) {
    model <- pipe$cmd$model
    run__scan_file_external_deps(
        model,
        base_dirs = c(
            pipe$cmd$sim_dir,
            pipe$cmd$output_dir,
            if (!is.null(model)) dirname(model)
        ),
        idd = pipe$idd,
        eplus_ver = pipe$eplus_ver,
        energyplus = pipe$cmd$energyplus,
        output_dir = pipe$cmd$output_dir,
        skip_prescan = skip_prescan
    )
}

# Collect comparable path keys for protected input model, weather, explicit
# resources, and IDF external dependency files in output_dir that simulation
# outputs must never delete or overwrite.
run__protected_output_paths <- function(
    pipe,
    resources = pipe$resources,
    extra_paths = character(),
    extra_keys = character()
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
    keys <- if (length(paths)) {
        c(
            run__path_key(paths),
            run__path_key(normalizePath(paths, mustWork = FALSE))
        )
    } else {
        character()
    }
    if (!is.null(extra_keys) && length(extra_keys)) {
        keys <- c(keys, extra_keys[!is.na(extra_keys) & nzchar(extra_keys)])
    }
    unique(keys)
}

# Validate cross-case output collisions and aggregate shared protected input and
# dependency paths for multi-case runs sharing the same output_dir.
run__prepare_multi_protection <- function(state) {
    run__assert_output_prefix(state$options$output_prefix %||% NULL)
    if (
        isTRUE(state$multi_protected) ||
            is.null(state$jobs) ||
            nrow(state$jobs) <= 1L
    ) {
        return(state)
    }

    jobs <- state$jobs
    n_jobs <- nrow(jobs)
    dir_keys <- normalizePath(jobs$output_dir, mustWork = FALSE)
    if (os_type() %in% c("windows", "macos")) {
        dir_keys <- tolower(dir_keys)
    }

    extra_protected <- vector("list", n_jobs)
    pre_scanned_ext <- vector("list", n_jobs)
    groups <- split(seq_len(n_jobs), dir_keys)
    shared_groups <- groups[lengths(groups) >= 2L]

    if (!length(shared_groups)) {
        state$extra_protected_paths <- extra_protected
        state$pre_scanned_ext <- pre_scanned_ext
        state$multi_protected <- TRUE
        return(state)
    }

    profile <- run__output_profile(
        state$options$output %||% "default",
        readvars = if (is.null(state$options$readvars)) {
            NULL
        } else {
            isTRUE(state$options$readvars)
        }
    )
    output_suffix <- state$options$output_suffix %||% "C"
    opt_prefix <- state$options$output_prefix %||% NULL
    idd_opt <- state$options$idd %||% NULL

    # Cache EnergyPlus version lookup by executable path across shared cases.
    ep_ver_cache <- new.env(hash = TRUE, parent = emptyenv())
    get_ep_ver <- function(ep) {
        if (is.null(ep) || is.na(ep) || !nzchar(ep)) {
            return(NULL)
        }
        if (exists(ep, envir = ep_ver_cache, inherits = FALSE)) {
            return(get(ep, envir = ep_ver_cache, inherits = FALSE))
        }
        ver <- tryCatch(
            get_ver_from_eplus_path(dirname(ep)),
            error = function(e) NULL
        )
        assign(ep, ver, envir = ep_ver_cache)
        ver
    }

    for (idx in shared_groups) {
        dir_i <- jobs$output_dir[[idx[[1L]]]]
        n_grp <- length(idx)

        # 1. Reject overlapping kept output destinations across cases in dir_i
        claimed_owner <- new.env(hash = TRUE, parent = emptyenv())
        for (i in idx) {
            prefix_i <- opt_prefix %||%
                tools::file_path_sans_ext(basename(jobs$model[[i]]))
            out_map <- get_eplus_output_name(prefix_i, output_suffix)
            kept_mask <- vlapply(names(out_map), function(k) {
                run__should_keep_file(profile, k)
            })
            cand_files <- unique(unlist(
                out_map[kept_mask],
                use.names = FALSE
            ))
            if (!length(cand_files)) {
                next
            }
            cand_keys <- run__path_key(file.path(dir_i, cand_files))
            hit <- vlapply(
                cand_keys,
                exists,
                envir = claimed_owner,
                inherits = FALSE
            )
            if (any(hit)) {
                hit_keys <- cand_keys[hit]
                first_owner <- get(
                    hit_keys[[1L]],
                    envir = claimed_owner,
                    inherits = FALSE
                )
                bad_names <- unique(cand_files[hit])
                abort(
                    sprintf(
                        "Multiple simulations in output directory %s target the same output file(s) %s (%s and %s). Run them in separate directories or exclude the conflicting output type.",
                        surround(dir_i),
                        collapse_chr(bad_names),
                        surround(basename(jobs$model[[first_owner]])),
                        surround(basename(jobs$model[[i]]))
                    ),
                    "output_file_collision"
                )
            }
            for (ck in cand_keys) {
                assign(ck, i, envir = claimed_owner)
            }
        }

        # 2. Validate cross-case input/weather/resource copies and union
        # protected paths across all cases sharing dir_i
        copy_src_list <- vector("list", n_grp)
        copy_dst_list <- vector("list", n_grp)
        prot_list <- vector("list", n_grp)
        any_uncertain <- FALSE

        for (pos in seq_len(n_grp)) {
            i <- idx[[pos]]
            src_i <- list()
            dst_i <- list()
            p_i <- list()

            m_i <- jobs$model[[i]]
            if (!is.na(m_i) && nzchar(m_i)) {
                p_i[[length(p_i) + 1L]] <- c(
                    m_i,
                    file.path(dir_i, basename(m_i))
                )
                if (file.exists(m_i)) {
                    src_i[[length(src_i) + 1L]] <- m_i
                    dst_i[[length(dst_i) + 1L]] <- file.path(
                        dir_i,
                        basename(m_i)
                    )
                }
            }

            w_i <- unlist(jobs$weather[[i]])
            w_i <- w_i[!is.na(w_i) & nzchar(w_i)]
            if (length(w_i)) {
                p_i[[length(p_i) + 1L]] <- c(
                    w_i,
                    file.path(dir_i, basename(w_i))
                )
                exist_w <- w_i[file.exists(w_i)]
                if (length(exist_w)) {
                    src_i[[length(src_i) + 1L]] <- exist_w
                    dst_i[[length(dst_i) + 1L]] <- file.path(
                        dir_i,
                        basename(exist_w)
                    )
                }
            }

            r_i <- if ("resources" %in% names(jobs)) {
                unlist(jobs$resources[[i]])
            } else {
                character()
            }
            r_i <- r_i[!is.na(r_i) & nzchar(r_i)]
            if (length(r_i)) {
                p_i[[length(p_i) + 1L]] <- c(
                    r_i,
                    file.path(dir_i, basename(r_i))
                )
                exist_r <- r_i[file.exists(r_i)]
                if (length(exist_r)) {
                    src_i[[length(src_i) + 1L]] <- exist_r
                    dst_i[[length(dst_i) + 1L]] <- file.path(
                        dir_i,
                        basename(exist_r)
                    )
                }
            }

            ep_i <- if ("energyplus_exe" %in% names(jobs)) {
                jobs$energyplus_exe[[i]]
            } else {
                NULL
            }
            ext_info <- run__scan_file_external_deps(
                m_i,
                base_dirs = c(dir_i, dirname(m_i)),
                idd = idd_opt,
                eplus_ver = get_ep_ver(ep_i),
                energyplus = ep_i,
                output_dir = dir_i
            )
            pre_scanned_ext[[i]] <- ext_info
            if (length(ext_info$paths)) {
                p_i[[length(p_i) + 1L]] <- ext_info$paths
            }
            if (isTRUE(ext_info$uncertain)) {
                any_uncertain <- TRUE
            }

            copy_src_list[[pos]] <- unlist(src_i, use.names = FALSE)
            copy_dst_list[[pos]] <- unlist(dst_i, use.names = FALSE)
            prot_list[[pos]] <- unlist(p_i, use.names = FALSE)
        }

        copy_src <- unlist(copy_src_list, use.names = FALSE)
        copy_dst <- unlist(copy_dst_list, use.names = FALSE)
        if (length(copy_src)) {
            run__assert_safe_copy(copy_src, copy_dst, "input or resource")
        }

        protected_paths <- unlist(prot_list, use.names = FALSE)
        if (any_uncertain) {
            protected_paths <- c(
                protected_paths,
                run__list_existing_files(dir_i)
            )
        }
        protected_paths <- protected_paths[
            !is.na(protected_paths) & nzchar(protected_paths)
        ]
        shared_keys <- if (length(protected_paths)) {
            unique(c(
                run__path_key(protected_paths),
                run__path_key(normalizePath(protected_paths, mustWork = FALSE))
            ))
        } else {
            character()
        }
        for (i in idx) {
            extra_protected[[i]] <- shared_keys
        }
    }

    state$extra_protected_paths <- extra_protected
    state$pre_scanned_ext <- pre_scanned_ext
    state$multi_protected <- TRUE
    state
}

# Check whether a simulation result's recorded file inventory includes
# `target_path`, excluding non-output input keys (`imf`, `epw`, `resource`).
# Returns TRUE when no inventory is present (e.g. legacy or synthetic test mocks
# without a `file` list).
run__inventory_has_output <- function(result, target_path) {
    if (!is.list(result) || !is.list(result$file)) {
        return(TRUE)
    }
    files <- result$file
    nms <- names(files)
    if (!is.null(nms)) {
        files <- files[!(nms %chin% RUN__INPUT_FILE_KEYS)]
    }
    recorded <- unlist(files, recursive = FALSE, use.names = FALSE)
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
        reason <- if (isTRUE(pipe$ext_dep_uncertain)) {
            sprintf(
                "Simulation output %s (type '%s') conflicts with pre-existing file %s while external IDF dependencies could not be verified. Rename or remove the conflicting file, fix IDF parsing, or exclude this output type.",
                collapse_chr(bad),
                key %||% "<unknown>",
                collapse_chr(bad)
            )
        } else {
            sprintf(
                "Simulation output %s (type '%s') conflicts with protected input or resource file %s. Rename the conflicting file or exclude this output type.",
                collapse_chr(bad),
                key %||% "<unknown>",
                collapse_chr(bad)
            )
        }
        abort(reason, "output_file_collision")
    }

    invisible(NULL)
}
