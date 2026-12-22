# Output profile resolution, v9.4+ IDF configuration, and EPTEMP move-boundary helpers

RUN__OUTPUT_PRESETS <- c("default", "minimal", "bare")

# Non-output input keys excluded from strict output inventory membership checks.
# "idf" is intentionally retained for backward compatibility with
# `$locate_output(".idf")` (covered by test-sql.R).
RUN__INPUT_FILE_KEYS <- c("imf", "epw", "resource")

# Non-output input keys excluded from per-case `case$files` and post-hook resync
# so user `unlink(unlist(case$files), expand = FALSE)` can never delete inputs.
RUN__CASE_INPUT_FILE_KEYS <- c("idf", "epw", "imf", "resource")

# Pure EnergyPlus simulation-only output extensions that cannot serve as user
# external dependencies when falling back to directory snapshots under
# uncertain IDF parsing.
RUN__EPLUS_ONLY_EXTS <- c(
    "err",
    "sql",
    "end",
    "eio",
    "rdd",
    "mdd",
    "eso",
    "mtr",
    "audit",
    "bnd",
    "dxf",
    "edd",
    "mtd",
    "shd",
    "svg",
    "rvaudit",
    "htm",
    "html",
    "tab",
    "expidf",
    "experr",
    "epmidf",
    "epmdet",
    "ipeso",
    "ipmtr",
    "iperr",
    "dbg",
    "dfs",
    "glhe",
    "sln",
    "sci",
    "wrl",
    "delightin",
    "delightout",
    "delighteldmp",
    "delightdfdmp",
    "cbor",
    "msgpack",
    "epjsonout",
    "log"
)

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
        return(output)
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
            # Enable ESO/MTR inputs for ReadVarsESO without expanding the
            # requested output file retention whitelist.
            ep_fields <- unique(c(ep_fields, "Output ESO", "Output MTR"))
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
# v9.4+) OutputControl:Files in place on the temporary EPTEMP simulation Idf
# according to a resolved non-default `profile`.
run__configure_idf_output <- function(
    idf,
    profile,
    eplus_ver = NULL
) {
    ver <- eplus_ver %||% idf$version()
    if (!inherits(ver, "numeric_version")) {
        ver <- numeric_version(as.character(ver))
    }

    modified <- FALSE
    want_sql <- any(c("sql", "sqlite_err") %chin% profile$keep)
    want_dict <- any(c("rdd", "mdd") %chin% profile$keep)

    with_silent(without_checking({
        if (want_sql) {
            if (idf_add_output_sqlite(idf)) modified <- TRUE
        } else if (ver < "9.4" && idf$is_valid_class("Output:SQLite")) {
            idf$del(
                idf$object_id("Output:SQLite", simplify = TRUE),
                .force = TRUE
            )
            modified <- TRUE
        }

        if (want_dict) {
            if (idf_add_output_vardict(idf)) modified <- TRUE
        }

        cls <- "OutputControl:Files"
        if (ver >= "9.4" && idf$is_valid_class(cls, all = TRUE)) {
            all_fields <- idf$definition(cls)$field_name()
            yes_fields <- intersect(profile$ep_fields, all_fields)

            vals <- as.list(rep.int("No", length(all_fields)))
            names(vals) <- all_fields
            if (length(yes_fields)) {
                vals[yes_fields] <- "Yes"
            }

            if (idf$is_valid_class(cls)) {
                idf$object_unique(cls)$set(vals)
            } else {
                idf$add(OutputControl_Files = vals)
            }
            modified <- TRUE
        }
    }))

    setattr(idf, "output_modified", modified)
    idf
}

# Validate that an explicit output_prefix is a single filename component without
# directory separators, relative directory segments, or (on Windows) drive
# prefixes so EnergyPlus cannot write outside EPTEMP.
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
            (is_windows() && grepl("^[A-Za-z]:", output_prefix))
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
        first_idx <- collapse::fmatch(to_keys, to_keys)
        cand_bad <- which(from_keys != from_keys[first_idx])
        if (length(cand_bad)) {
            bad_keys <- unique(to_keys[cand_bad])
            conflict_names <- character(length(bad_keys))
            n_conf <- 0L
            for (bk in bad_keys) {
                g <- collapse::whichv(to_keys, bk)
                is_self <- from_keys[g] == to_keys[g]
                non_self <- g[!is_self]
                self_idx <- g[is_self]
                # Permit an existing destination sentinel (from == to) to
                # coexist with a single external source only when both files
                # have identical bytes; distinct external sources always fail.
                is_conflict <- if (!length(self_idx)) {
                    TRUE
                } else if (length(unique(from_keys[non_self])) > 1L) {
                    TRUE
                } else if (length(non_self) >= 1L) {
                    s_path <- from_norm[[non_self[[1L]]]]
                    d_path <- from_norm[[self_idx[[1L]]]]
                    info <- file.info(c(s_path, d_path))
                    same_bytes <- !anyNA(info$size) &&
                        identical(info$size[[1L]], info$size[[2L]]) &&
                        {
                            h <- unname(tools::md5sum(c(s_path, d_path)))
                            !anyNA(h) && identical(h[[1L]], h[[2L]])
                        }
                    !same_bytes
                } else {
                    FALSE
                }
                if (is_conflict) {
                    n_conf <- n_conf + 1L
                    conflict_names[[n_conf]] <- basename(to[[g[[1L]]]])
                }
            }
            if (n_conf > 0L) {
                abort(
                    sprintf(
                        "Conflicting %s file(s) map to the same destination %s.",
                        label,
                        collapse_chr(unique(conflict_names[seq_len(n_conf)]))
                    ),
                    "output_file_collision"
                )
            }
        }
    }

    dst_paths <- run__unresolved_path(to)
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

# Validate existing source files against destination paths in `dest_dir` before
# copying so conflicting basenames or mismatched symlinks abort upfront.
run__assert_safe_dir_copy <- function(
    from,
    dest_dir,
    label = "external resource"
) {
    from_ok <- unique(from[!is.na(from) & nzchar(from) & file.exists(from)])
    if (length(from_ok)) {
        run__assert_safe_copy(
            from_ok,
            file.path(dest_dir, basename(from_ok)),
            label
        )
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
    entries[!dir.exists(entries)]
}

# Check whether an existing non-symlink .csv/.txt/.xml/.json file carries a
# standard EnergyPlus generated output header so reruns under uncertain IDF
# parsing can safely overwrite prior EnergyPlus outputs without touching user
# schedules or other external dependencies.
run__is_eplus_generated_text_output <- function(path, ext) {
    n_lines <- if (identical(ext, "json")) 12L else 3L
    hdr <- tryCatch(
        readLines(path, n = n_lines, warn = FALSE),
        error = function(e) character()
    )
    if (!length(hdr)) {
        return(FALSE)
    }
    if (identical(ext, "csv")) {
        grepl(
            "^(?:Date/Time,|Program Version:?[, ]+EnergyPlus,|Program,Environment,)",
            hdr[[1L]],
            perl = TRUE
        ) ||
            (grepl("^Time,[^,]+:[^,]+\\[[^\\]]+\\]", hdr[[1L]], perl = TRUE) &&
                (length(hdr) == 1L ||
                    grepl("^\\d{2}:\\d{2}:\\d{2},", hdr[[2L]], perl = TRUE)))
    } else if (identical(ext, "txt")) {
        grepl("^Program Version:?[, ]+EnergyPlus,", hdr[[1L]], perl = TRUE) ||
            (grepl("^Time[ \\t]+.+:.+\\[[^\\]]+\\]", hdr[[1L]], perl = TRUE) &&
                (length(hdr) == 1L ||
                    grepl(
                        "^\\d{2}:\\d{2}:\\d{2}[ \\t]",
                        hdr[[2L]],
                        perl = TRUE
                    )))
    } else if (identical(ext, "xml")) {
        any(grepl("<EnergyPlusTabularReports", hdr, fixed = TRUE))
    } else {
        txt <- paste(hdr, collapse = "\n")
        grepl(
            '^\\s*\\{\\s*"(?:MeterData|MeterVariables|OutputVariables|SimulationResults|TabularReports)"\\s*:',
            txt,
            perl = TRUE
        ) ||
            (grepl('^\\s*\\{\\s*"Cols"\\s*:\\s*\\[', txt, perl = TRUE) &&
                grepl('"(?:Variable|ReportFrequency)"\\s*:', txt, perl = TRUE))
    }
}

# Filter existing files in `dir` to potential external dependencies when IDF
# parsing fails (`uncertain = TRUE`), excluding pure EnergyPlus simulation-only
# outputs and unreferenced EnergyPlus-headered text outputs so repeated
# "default" reruns in the same directory succeed while user inputs remain safe.
run__list_potential_dep_files <- function(dir, model_paths = NULL) {
    entries <- run__list_existing_files(dir)
    if (!length(entries)) {
        return(character())
    }

    links <- Sys.readlink(entries)
    is_link <- !is.na(links) & nzchar(links)
    nms_lower <- tolower(basename(entries))
    exts <- tolower(tools::file_ext(nms_lower))

    is_pure_eplus <- !is_link &
        (exts %chin%
            RUN__EPLUS_ONLY_EXTS |
            grepl(
                "(?:_bsmt\\.(?:idf|out|audit)|_slab\\.(?:gtp|out|ger))$",
                nms_lower
            ))
    keep <- !is_pure_eplus

    text_cand <- which(
        keep & !is_link & exts %chin% c("csv", "txt", "xml", "json")
    )
    if (length(text_cand)) {
        model_text <- ""
        if (!is.null(model_paths) && length(model_paths)) {
            valid_models <- unique(model_paths[
                !is.na(model_paths) &
                    nzchar(model_paths) &
                    file.exists(model_paths)
            ])
            if (length(valid_models)) {
                chunks <- lapply(valid_models, function(mp) {
                    tryCatch(
                        paste(readLines(mp, warn = FALSE), collapse = "\n"),
                        error = function(e) ""
                    )
                })
                model_text <- tolower(paste(chunks, collapse = "\n"))
            }
        }
        has_model_text <- nzchar(model_text)
        for (idx in text_cand) {
            if (
                has_model_text &&
                    grepl(nms_lower[[idx]], model_text, fixed = TRUE)
            ) {
                next
            }
            if (
                run__is_eplus_generated_text_output(entries[[idx]], exts[[idx]])
            ) {
                keep[[idx]] <- FALSE
            }
        }
    }

    entries[keep]
}

# Return TRUE on platforms whose default filesystem matches paths
# case-insensitively.
run__is_case_insensitive_fs <- function() {
    os_type() %in% c("windows", "macos")
}

# Expand file paths into comparable path keys for both their unresolved
# locations (protecting symlink basenames) and normalized target paths.
run__expand_path_keys <- function(paths) {
    paths <- paths[!is.na(paths) & nzchar(paths)]
    if (!length(paths)) {
        return(character())
    }
    unique(c(
        run__path_key(paths),
        run__path_key(normalizePath(paths, mustWork = FALSE))
    ))
}

# Register additional protected file paths onto a simulation pipeline so neither
# default cleanup nor output moves can delete or overwrite them.
run__register_protected_paths <- function(pipe, paths) {
    keys <- run__expand_path_keys(paths)
    if (!length(keys)) {
        return(invisible(pipe))
    }
    pipe$protected_paths <- unique(c(pipe$protected_paths, keys))
    invisible(pipe)
}

# Apply discovered external dependency paths and uncertainty fallback onto a
# simulation pipeline's protected-path registry.
run__apply_ext_info <- function(pipe, ext_info) {
    if (length(ext_info$paths)) {
        run__register_protected_paths(pipe, ext_info$paths)
    }
    if (isTRUE(ext_info$uncertain)) {
        pipe$ext_dep_uncertain <- TRUE
        run__register_protected_paths(pipe, pipe$preexisting_out_files)
    }
    invisible(pipe)
}

# Collect all path keys that default-profile pre-run cleanup must preserve:
# protected inputs/resources/dependencies plus outputs already claimed by
# sibling cases in the same batch sharing output_dir.
run__clean_exclude_keys <- function(pipe) {
    claimed <- pipe$claimed_outputs
    if (is.environment(claimed)) {
        claimed_keys <- ls(claimed, all.names = TRUE)
        if (length(claimed_keys)) {
            return(unique(c(pipe$protected_paths, claimed_keys)))
        }
    }
    pipe$protected_paths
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
            run__apply_ext_info(pipe, ext_info)
        }
        if (isTRUE(pipe$defer_default_clean)) {
            .clean_wd(
                pipe$path_out(pipe$cmd$model),
                pipe$output_suffix,
                exclude_keys = run__clean_exclude_keys(pipe)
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
        eplus_ver = pipe$eplus_ver
    )
    # Protect any external dependencies revealed after EPMacro/ExpandObjects
    ext_info <- run__idf_external_dep_paths(
        idf,
        base_dirs,
        output_dir = pipe$cmd$output_dir
    )
    run__apply_ext_info(pipe, ext_info)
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
    "meter" %chin% keys || !("variable" %chin% keys)
}

# Check whether ReadVarsESO should process the .eso output under pipe's profile.
run__want_readvars_eso <- function(pipe) {
    profile <- pipe$output_profile
    if (is.null(profile) || identical(profile$mode, "default")) {
        return(TRUE)
    }
    keys <- profile$file_keys
    "variable" %chin% keys || !("meter" %chin% keys)
}

# Normalize only parent directories using the platform's native separator so
# pre-existing destination symlinks are not dereferenced before validation
# while Windows paths preserve native backslashes. Walks up to the nearest
# existing ancestor so nested uncreated relative paths become absolute.
run__unresolved_path <- function(path) {
    if (!length(path)) {
        return(character())
    }
    sep <- if (is_windows()) "\\" else "/"
    out <- character(length(path))
    na_mask <- is.na(path) | !nzchar(path)
    out[na_mask] <- path[na_mask]
    valid_idx <- which(!na_mask)
    if (!length(valid_idx)) {
        return(out)
    }

    p_valid <- path[valid_idx]
    p_clean <- sub("[/\\\\]+$", "", p_valid)
    is_root <- !nzchar(p_clean) |
        (is_windows() & grepl("^[A-Za-z]:$", p_clean))
    if (any(is_root)) {
        r_idx <- valid_idx[is_root]
        r_raw <- path[r_idx]
        if (is_windows()) {
            bare_drv <- grepl("^[A-Za-z]:$", p_clean[is_root])
            r_raw[bare_drv] <- paste0(p_clean[is_root][bare_drv], "\\")
        }
        out[r_idx] <- normalizePath(r_raw, mustWork = FALSE)
    }

    rem_pos <- which(!is_root)
    if (!length(rem_pos)) {
        return(out)
    }

    rem_clean <- p_clean[rem_pos]
    parents <- dirname(rem_clean)
    leaves <- basename(rem_clean)
    same_parent <- parents == rem_clean
    if (any(same_parent)) {
        sp_idx <- valid_idx[rem_pos[same_parent]]
        out[sp_idx] <- normalizePath(rem_clean[same_parent], mustWork = FALSE)
        rem_pos <- rem_pos[!same_parent]
        rem_clean <- p_clean[rem_pos]
        parents <- dirname(rem_clean)
        leaves <- basename(rem_clean)
    }
    if (!length(rem_pos)) {
        return(out)
    }

    # Fast vectorized path when immediate parent directories already exist.
    p_ex <- dir.exists(parents)
    if (any(p_ex)) {
        norm_p <- normalizePath(parents[p_ex], mustWork = FALSE)
        norm_p <- sub("[/\\\\]+$", "", norm_p)
        fast_out <- data.table::fifelse(
            nzchar(norm_p),
            paste0(norm_p, sep, leaves[p_ex]),
            paste0(sep, leaves[p_ex])
        )
        out[valid_idx[rem_pos[p_ex]]] <- fast_out
    }

    # Walk up missing ancestor directories until reaching an existing anchor.
    miss_pos <- which(!p_ex)
    for (m in miss_pos) {
        cur <- parents[[m]]
        segs <- leaves[[m]]
        while (!file.exists(cur)) {
            parent <- dirname(cur)
            if (identical(parent, cur)) {
                break
            }
            seg <- basename(cur)
            if (!identical(seg, ".")) {
                segs <- c(seg, segs)
            }
            cur <- parent
        }
        anchor <- sub("[/\\\\]+$", "", normalizePath(cur, mustWork = FALSE))
        joined <- paste(segs, collapse = sep)
        out[[valid_idx[[rem_pos[[m]]]]]] <- if (nzchar(anchor)) {
            paste0(anchor, sep, joined)
        } else {
            paste0(sep, joined)
        }
    }
    out
}

# Normalize paths against their nearest existing ancestor. When `resolve_leaf`
# is TRUE, existing paths are normalized directly; when FALSE, the leaf
# component stays unresolved so destination symlinks are never dereferenced.
run__normalize_existing_paths <- function(
    paths,
    is_dir = FALSE,
    resolve_leaf = TRUE
) {
    if (!length(paths)) {
        return(character())
    }
    out <- character(length(paths))
    na_mask <- is.na(paths) | !nzchar(paths)
    out[na_mask] <- NA_character_
    valid <- !na_mask
    if (!any(valid)) {
        return(out)
    }
    if (isTRUE(resolve_leaf)) {
        ex <- valid &
            (if (isTRUE(is_dir)) dir.exists(paths) else file.exists(paths))
        if (any(ex)) {
            out[ex] <- normalizePath(paths[ex], mustWork = FALSE)
        }
        rem <- valid & !ex
        if (any(rem)) {
            out[rem] <- run__unresolved_path(paths[rem])
        }
    } else {
        out[valid] <- run__unresolved_path(paths[valid])
    }
    out
}

# Build a comparable path key by normalizing only the parent directory so
# symlink basenames in output_dir are never dereferenced to external targets.
run__path_key <- function(path) {
    if (!length(path)) {
        return(character())
    }
    norm <- run__unresolved_path(path)
    if (run__is_case_insensitive_fs()) tolower(norm) else norm
}

# Collect external file dependency paths referenced by a parsed Idf across
# `base_dirs`, preserving unresolved paths alongside normalized targets so
# symlinked files inside output_dir remain protected from output overwrites.
# Returns list(paths = character(), uncertain = logical(1L)).
run__idf_external_dep_paths <- function(idf, base_dirs, output_dir = NULL) {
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
        non_py <- val0$class_name != "PythonPlugin:Instance"
        if (any(non_py)) {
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
    keys <- run__expand_path_keys(paths)
    if (!is.null(extra_keys) && length(extra_keys)) {
        keys <- unique(c(
            keys,
            extra_keys[!is.na(extra_keys) & nzchar(extra_keys)]
        ))
    }
    keys
}

# Abort with a consistent diagnostic when multiple simulations sharing an
# output directory map to or produce the same output file(s).
run__abort_multi_output_collision <- function(
    output_dir,
    files,
    first_model,
    second_model,
    verb = "target"
) {
    abort(
        sprintf(
            "Multiple simulations in output directory %s %s the same output file(s) %s (%s and %s). Run them in separate directories or exclude the conflicting output type.",
            surround(output_dir),
            verb,
            collapse_chr(files),
            surround(first_model),
            surround(second_model)
        ),
        "output_file_collision"
    )
}

# Validate cross-case output collisions and aggregate shared protected input and
# dependency paths for multi-case runs sharing the same output_dir.
run__prepare_multi_protection <- function(state) {
    run__assert_output_prefix(state$options$output_prefix %||% NULL)
    if (isTRUE(state$multi_protected)) {
        return(state)
    }
    if (is.null(state$jobs) || nrow(state$jobs) <= 1L) {
        state$shared_dir_groups <- list()
        return(state)
    }

    jobs <- state$jobs
    n_jobs <- nrow(jobs)
    skip_mask <- state$options$skip %||% rep.int(FALSE, n_jobs)
    ci_fs <- run__is_case_insensitive_fs()
    dir_keys <- run__normalize_existing_paths(jobs$output_dir, is_dir = TRUE)
    if (ci_fs) {
        dir_keys <- tolower(dir_keys)
    }

    extra_protected <- vector("list", n_jobs)
    pre_scanned_ext <- vector("list", n_jobs)
    groups <- split(seq_len(n_jobs), dir_keys)
    shared_groups <- unname(groups[lengths(groups) >= 2L])

    if (!length(shared_groups)) {
        state$extra_protected_paths <- extra_protected
        state$pre_scanned_ext <- pre_scanned_ext
        state$shared_dir_groups <- list()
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
    is_default_profile <- identical(profile$mode, "default")
    kept_keys <- if (!is_default_profile) {
        out_names <- names(get_eplus_output_name("model", output_suffix))
        out_names[out_names %chin% profile$file_keys]
    } else {
        character()
    }
    has_resources_col <- "resources" %in% names(jobs)
    has_ep_col <- "energyplus_exe" %in% names(jobs)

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
        active_pos <- which(!skip_mask[idx])

        # Skip prospective collision checks when every case sharing dir_i is skipped.
        if (!length(active_pos)) {
            next
        }

        act_idx <- idx[active_pos]
        n_act <- length(act_idx)
        if (n_act >= 2L) {
            prefixes <- if (!is.null(opt_prefix)) {
                rep_len(opt_prefix, n_act)
            } else {
                tools::file_path_sans_ext(basename(jobs$model[act_idx]))
            }

            # 1. Reject overlapping output destinations across active cases sharing dir_i
            if (is_default_profile) {
                # Under "default", check only guaranteed upfront collisions
                # (legacy suffix "L" or duplicate output prefixes); runtime
                # move-time tracking catches actual overlapping outputs without
                # false positives on unused suffixed outputs like base_hourly.json.
                if (identical(output_suffix, "L")) {
                    run__abort_multi_output_collision(
                        dir_i,
                        "eplusout.err",
                        basename(jobs$model[[act_idx[[1L]]]]),
                        basename(jobs$model[[act_idx[[2L]]]])
                    )
                }
                prefix_keys <- if (ci_fs) tolower(prefixes) else prefixes
                dup_pos <- anyDuplicated(prefix_keys)
                if (dup_pos > 0L) {
                    first_pos <- collapse::fmatch(
                        prefix_keys[[dup_pos]],
                        prefix_keys
                    )
                    run__abort_multi_output_collision(
                        dir_i,
                        paste0(prefixes[[dup_pos]], ".err"),
                        basename(jobs$model[[act_idx[[first_pos]]]]),
                        basename(jobs$model[[act_idx[[dup_pos]]]])
                    )
                }
            } else if (length(kept_keys)) {
                cand_files_list <- vector("list", n_act)
                for (pos in seq_len(n_act)) {
                    out_map <- get_eplus_output_name(
                        prefixes[[pos]],
                        output_suffix
                    )
                    cf <- unique(unlist(out_map[kept_keys], use.names = FALSE))
                    if (ci_fs && length(cf) > 1L) {
                        cf <- cf[!duplicated(tolower(cf))]
                    }
                    cand_files_list[[pos]] <- cf
                }
                all_files <- unlist(cand_files_list, use.names = FALSE)
                if (length(all_files)) {
                    all_owners <- rep.int(act_idx, lengths(cand_files_list))
                    all_keys <- if (ci_fs) tolower(all_files) else all_files
                    dup_pos <- anyDuplicated(all_keys)
                    if (dup_pos > 0L) {
                        dup_owner <- all_owners[[dup_pos]]
                        first_pos <- collapse::fmatch(
                            all_keys[[dup_pos]],
                            all_keys
                        )
                        first_owner <- all_owners[[first_pos]]
                        earlier_keys <- all_keys[seq_len(dup_pos - 1L)]
                        owner_idx <- collapse::whichv(all_owners, dup_owner)
                        hit_idx <- owner_idx[
                            all_keys[owner_idx] %chin% earlier_keys
                        ]
                        bad_names <- unique(all_files[hit_idx])
                        run__abort_multi_output_collision(
                            dir_i,
                            bad_names,
                            basename(jobs$model[[first_owner]]),
                            basename(jobs$model[[dup_owner]])
                        )
                    }
                }
            }
        }

        # 2. Validate prospective input/weather/resource copies for active cases
        # against each other and against existing on-disk inputs of skipped cases,
        # and union protected paths across all cases sharing dir_i
        copy_src_list <- vector("list", n_grp)
        copy_dst_list <- vector("list", n_grp)
        prot_list <- vector("list", n_grp)
        any_uncertain <- FALSE

        for (pos in seq_len(n_grp)) {
            i <- idx[[pos]]
            is_skipped_i <- isTRUE(skip_mask[[i]])

            m_i <- jobs$model[[i]]
            has_m <- !is.na(m_i) && nzchar(m_i)
            m_src <- if (has_m && file.exists(m_i)) m_i else character()
            m_prot <- if (has_m) {
                c(m_i, file.path(dir_i, basename(m_i)))
            } else {
                character()
            }

            w_i <- unlist(jobs$weather[[i]], use.names = FALSE)
            w_i <- w_i[!is.na(w_i) & nzchar(w_i)]
            w_src <- if (length(w_i)) w_i[file.exists(w_i)] else character()
            w_prot <- if (length(w_i)) {
                c(w_i, file.path(dir_i, basename(w_i)))
            } else {
                character()
            }

            r_i <- if (has_resources_col) {
                unlist(jobs$resources[[i]], use.names = FALSE)
            } else {
                character()
            }
            r_i <- r_i[!is.na(r_i) & nzchar(r_i)]
            r_src <- if (length(r_i)) r_i[file.exists(r_i)] else character()
            r_prot <- if (length(r_i)) {
                c(r_i, file.path(dir_i, basename(r_i)))
            } else {
                character()
            }

            ep_i <- if (has_ep_col) jobs$energyplus_exe[[i]] else NULL
            ext_info <- if (!is_skipped_i || (has_m && file.exists(m_i))) {
                run__scan_file_external_deps(
                    m_i,
                    base_dirs = c(dir_i, dirname(m_i)),
                    idd = idd_opt,
                    eplus_ver = get_ep_ver(ep_i),
                    energyplus = ep_i,
                    output_dir = dir_i
                )
            } else {
                list(paths = character(), uncertain = FALSE)
            }
            pre_scanned_ext[[i]] <- ext_info
            if (!is_skipped_i && isTRUE(ext_info$uncertain)) {
                any_uncertain <- TRUE
            }

            if (!is_skipped_i) {
                src_vec <- c(m_src, w_src, r_src)
                copy_src_list[[pos]] <- src_vec
                copy_dst_list[[pos]] <- if (length(src_vec)) {
                    file.path(dir_i, basename(src_vec))
                } else {
                    character()
                }
                prot_list[[pos]] <- c(m_prot, w_prot, r_prot, ext_info$paths)
            } else {
                # Only protect files belonging to skipped cases that actually
                # exist on disk in dir_i so active cases cannot overwrite them.
                cand_src <- c(m_src, w_src, r_src)
                if (length(cand_src)) {
                    cand_dst <- file.path(dir_i, basename(cand_src))
                    ex_dst <- file.exists(cand_dst)
                    if (any(ex_dst)) {
                        copy_src_list[[pos]] <- cand_src[ex_dst]
                        copy_dst_list[[pos]] <- cand_dst[ex_dst]
                    }
                }
                skip_prot <- c(m_prot, w_prot, r_prot, ext_info$paths)
                prot_list[[pos]] <- skip_prot[file.exists(skip_prot)]
            }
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
                run__list_potential_dep_files(
                    dir_i,
                    model_paths = jobs$model[idx]
                )
            )
        }
        shared_keys <- run__expand_path_keys(protected_paths)
        extra_protected[idx] <- list(shared_keys)
    }

    state$extra_protected_paths <- extra_protected
    state$pre_scanned_ext <- pre_scanned_ext
    state$shared_dir_groups <- shared_groups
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
    if (run__is_case_insensitive_fs()) {
        tolower(target_name) %chin% tolower(recorded)
    } else {
        target_name %chin% recorded
    }
}

# Abort before moving a kept simulation output into output_dir if its target
# path collides with a protected input/resource file or with an output already
# moved by a sibling case sharing output_dir.
run__assert_no_output_collision <- function(pipe, dst, key) {
    if (!length(dst) || collapse::allNA(dst)) {
        return(invisible(NULL))
    }
    protected <- pipe$protected_paths
    claimed <- pipe$claimed_outputs
    has_protected <- !is.null(protected) && length(protected) > 0L
    has_claimed <- is.environment(claimed)
    if (!has_protected && !has_claimed) {
        return(invisible(NULL))
    }

    valid <- dst[!is.na(dst) & nzchar(dst)]
    if (!length(valid)) {
        return(invisible(NULL))
    }

    dst_keys <- run__path_key(valid)
    if (has_protected) {
        hit <- dst_keys %chin% protected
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
    }

    if (has_claimed) {
        self_id <- pipe$cmd$sim_dir
        hit <- vlapply(dst_keys, function(k) {
            exists(k, envir = claimed, inherits = FALSE) &&
                !identical(
                    get(k, envir = claimed, inherits = FALSE)$sim_dir,
                    self_id
                )
        })
        if (any(hit)) {
            hit_keys <- dst_keys[hit]
            first_owner <- get(
                hit_keys[[1L]],
                envir = claimed,
                inherits = FALSE
            )
            bad <- unique(basename(valid[hit]))
            run__abort_multi_output_collision(
                pipe$cmd$output_dir,
                bad,
                first_owner$model,
                basename(pipe$cmd$model),
                verb = "produced"
            )
        }
        owner <- list(
            sim_dir = self_id,
            model = basename(pipe$cmd$model)
        )
        for (k in dst_keys) {
            assign(k, owner, envir = claimed)
        }
    }

    invisible(NULL)
}
