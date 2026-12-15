#' Manage Global Portable EnergyPlus Cache
#'
#' Inspect, locate, or clean EnergyPlus installations stored in the user-level
#' global portable cache directory.
#'
#' @param action Character string specifying the cache operation:
#'   * `"list"`: list cached EnergyPlus installations as a
#'     [data.table][data.table::data.table()] with columns `version`, `dir`, and
#'     `size_bytes`, sorted by version.
#'   * `"dir"`: return the EnergyPlus cache directory path
#'     (`file.path(cache_root, "eplus")`, where `cache_root` is environment
#'     variable `EPLUSR_CACHE_DIR` or `tools::R_user_dir("eplusr", "cache")`).
#'   * `"clean"`: delete cached installation(s) (including dangling
#'     version-directory symbolic links) for `ver` (or all cached versions when
#'     `ver = NULL`) from disk, remove matching entries from the session
#'     registry while preserving independent explicit registrations, and
#'     invisibly return the removed directory paths.
#' @param ver Optional character, numeric, or [numeric_version][base::numeric_version()]
#'   vector of EnergyPlus versions to filter (`action = "list"`) or remove
#'   (`action = "clean"`). Ignored when `action = "dir"`. Default: `NULL`.
#'
#' @return
#' * For `action = "dir"`: a scalar character string.
#' * For `action = "list"`: a [data.table][data.table::data.table()] with
#'   columns `version` (`character`), `dir` (`character`), and `size_bytes`
#'   (`numeric`).
#' * For `action = "clean"`: an invisible character vector of removed directory
#'   paths.
#'
#' @seealso [install_eplus()], [sync_eplus()], [export_eplus()], [use_eplus()]
#' @examples
#' eplus_cache("dir")
#' eplus_cache("list")
#'
#' \dontrun{
#' install_eplus("25.1.0", cache = TRUE)
#' eplus_cache("list")
#' eplus_cache("clean", "25.1.0")
#' }
#' @export
#' @author Hongyuan Jia
eplus_cache <- function(action = c("list", "dir", "clean"), ver = NULL) {
    action <- match.arg(action)

    if (action == "dir") {
        return(eplus_cache_dir())
    }

    dt <- eplus_cache__scan(include_dangling = identical(action, "clean"))

    if (!is.null(ver)) {
        target_vers <- eplus_cache__parse_filter_vers(ver)
        dt <- dt[dt$version %chin% target_vers]
    }

    if (action == "list") {
        return(dt)
    }

    n_rows <- nrow(dt)
    if (!n_rows) {
        return(invisible(character()))
    }

    removed <- character(n_rows)
    for (i in seq_len(n_rows)) {
        v <- dt$version[[i]]
        d <- dt$dir[[i]]
        resolved_d <- normalizePath(d, mustWork = FALSE)

        # Remove symlinks directly without glob expansion so cleaning never
        # deletes external targets or sibling directories matching wildcards.
        is_symlink <- eplus_cache__is_symlink(d)
        if (is_symlink) {
            rc <- unlink(d, recursive = FALSE, force = TRUE, expand = FALSE)
            still_exists <- eplus_cache__is_symlink(d)
        } else {
            rc <- unlink(d, recursive = TRUE, force = TRUE, expand = FALSE)
            still_exists <- dir.exists(d)
        }
        if (!identical(rc, 0L) || still_exists) {
            abort(paste0(
                "Failed to remove cached EnergyPlus v",
                v,
                " at ",
                surround(d),
                "."
            ))
        }
        removed[[i]] <- d

        # Evict matching session cache and updater entries. When only a cache
        # symlink was unlinked, preserve an independent explicit registration
        # whose external target still exists on disk.
        entry <- .globals$eplus[[v]]
        if (!is.null(entry)) {
            keep_explicit <- is_symlink &&
                is_eplus_entry_source(v, "explicit") &&
                is_valid_eplus_install_ver(entry$dir, v)
            if (!keep_explicit) {
                entry_dir <- normalizePath(entry$dir, mustWork = FALSE)
                if (
                    identical(entry_dir, d) || identical(entry_dir, resolved_d)
                ) {
                    rm_global_cache("eplus", v)
                }
            }
        }
        updater <- .globals$eplus_updater[[v]]
        if (
            is.list(updater) &&
                is.character(updater$dir) &&
                length(updater$dir) == 1L
        ) {
            keep_explicit_upd <- is_symlink &&
                identical(updater$source, "explicit") &&
                is_valid_eplus_updater_dir(updater$dir, v)
            if (!keep_explicit_upd) {
                updater_dir <- normalizePath(updater$dir, mustWork = FALSE)
                if (
                    identical(updater_dir, d) ||
                        identical(updater_dir, resolved_d)
                ) {
                    .globals$eplus_updater[[v]] <- NULL
                }
            }
        }
    }

    invisible(removed)
}

#' Synchronize Project EnergyPlus Versions
#'
#' Resolve and register exact EnergyPlus version(s) declared in a project's
#' `.eplus-version` file and/or passed via `ver`, optionally installing missing
#' versions into the global portable cache and enabling strict, cross-process
#' discovery environment variables (`EPLUSR_STRICT`, `EPLUSR_EPLUS_VERSIONS`,
#' `EPLUSR_EPLUS_DIRS`).
#'
#' @param path Path to a project directory (searched upward through ancestor
#'   directories for the nearest `.eplus-version` file), a direct path to a
#'   version file, or `NULL` (only valid when `ver` is provided). Default: `"."`.
#' @param ver Optional character or [numeric_version][base::numeric_version()]
#'   vector of exact `major.minor.patch` EnergyPlus versions (e.g.,
#'   `c("24.2.0", "25.1.0")`). If both `.eplus-version` and `ver` are present,
#'   both must declare the exact same set of versions. Default: `NULL`.
#' @param install Whether to automatically install missing versions into the
#'   global portable cache via `install_eplus(v, cache = TRUE)`. When `FALSE`,
#'   missing versions raise an error instead of downloading. Default: `TRUE`.
#' @param strict Whether to activate strict cross-process environment variables
#'   after resolution (`EPLUSR_STRICT = "true"`, `EPLUSR_EPLUS_VERSIONS`, and
#'   prepending resolved directories to `EPLUSR_EPLUS_DIRS` so `callr` / `crew`
#'   child workers inherit them). When `FALSE`, any active
#'   `EPLUSR_EPLUS_VERSIONS` allowlist is enforced rather than replaced.
#'   Default: `TRUE`.
#'
#' @details
#' `.eplus-version` is a plain-text file with one exact `major.minor.patch`
#' EnergyPlus version per line. Blank lines and `#` comments are ignored. When
#' `path` is a directory, `sync_eplus()` searches upward from `path` to the
#' filesystem root for the nearest `.eplus-version` file.
#'
#' For each requested version, `sync_eplus()` searches already-registered
#' explicit paths, `EPLUSR_EPLUS_DIRS`, `options(eplusr.eplus_dirs)`, and the
#' global cache (`eplus_cache("dir")`), without falling back to user/system
#' default installation directories. Every candidate installation is verified
#' for IDD version identity, executable containment, and allowlist compliance
#' before publishing strict state. Missing versions are installed via
#' `install_eplus(v, cache = TRUE)` when `install = TRUE`.
#'
#' @return A [data.table][data.table::data.table()] with columns:
#' * `version`: exact EnergyPlus version string (`character`).
#' * `dir`: normalized EnergyPlus installation directory (`character`).
#' * `source`: resolution source (`"explicit"`, `"dirs"`, `"env"`, `"option"`,
#'   or `"cache"`).
#'
#' @seealso [install_eplus()], [eplus_cache()], [export_eplus()], [use_eplus()]
#' @examples
#' \dontrun{
#' # Read ./.eplus-version, install missing versions into cache, and lock env vars
#' sync_eplus()
#'
#' # Validate only (do not download) in a pipeline
#' sync_eplus(install = FALSE, strict = TRUE)
#' }
#' @export
#' @author Hongyuan Jia
sync_eplus <- function(path = ".", ver = NULL, install = TRUE, strict = TRUE) {
    checkmate::assert_flag(install)
    checkmate::assert_flag(strict)

    file_vers <- NULL
    ver_file <- NULL
    if (!is.null(path)) {
        checkmate::assert_string(path, na.ok = FALSE, min.chars = 1L)
        if (dir.exists(path)) {
            cand_file <- eplus_cache__find_version_file(path)
            if (!is.null(cand_file)) {
                ver_file <- cand_file
                file_vers <- eplus_cache__read_version_file(ver_file)
            }
        } else if (file.exists(path)) {
            ver_file <- path
            file_vers <- eplus_cache__read_version_file(ver_file)
        } else {
            abort(
                paste0("Path ", surround(path), " does not exist."),
                "missing_eplus_version"
            )
        }
    }

    arg_vers <- NULL
    if (!is.null(ver)) {
        arg_vers <- eplus_cache__parse_exact_vers(ver, label = "`ver`")
    }

    if (is.null(file_vers) && is.null(arg_vers)) {
        where <- if (is.null(path)) {
            "no `path` provided"
        } else {
            paste0(
                "no '.eplus-version' file found at or above ",
                surround(path)
            )
        }
        abort(
            paste0(
                "No EnergyPlus versions specified: `ver` is NULL and ",
                where,
                "."
            ),
            "missing_eplus_version"
        )
    }

    if (
        !is.null(file_vers) &&
            !is.null(arg_vers) &&
            !setequal(file_vers, arg_vers)
    ) {
        abort(
            paste0(
                "Version mismatch between ",
                surround(ver_file),
                " (",
                collapse_chr(eplus_cache__sort_ver_chr(file_vers)),
                ") and `ver` (",
                collapse_chr(eplus_cache__sort_ver_chr(arg_vers)),
                ")."
            ),
            "eplus_version_mismatch"
        )
    }

    target_vers <- eplus_cache__sort_ver_chr(
        if (!is.null(file_vers)) file_vers else arg_vers
    )
    sync_eplus_discovery_state()

    # When strict = FALSE, honor any active EPLUSR_EPLUS_VERSIONS allowlist
    # before resolving or downloading; strict = TRUE supersedes the allowlist.
    if (!isTRUE(strict)) {
        for (v in target_vers) {
            filter_eplus_allowed_ver(numeric_version(v), requested = v)
        }
    }

    # Snapshot both discovery cache and environment variables so any failure
    # during resolution, validation, or installation rolls back cleanly.
    snap <- eplus_cache__snapshot_state()
    succeeded <- FALSE
    on.exit(
        if (!succeeded) {
            eplus_cache__restore_state(snap)
        },
        add = TRUE
    )

    n <- length(target_vers)
    resolved_dirs <- character(n)
    resolved_sources <- character(n)
    is_missing <- logical(n)
    allowed_check <- if (isTRUE(strict)) target_vers else NULL

    # Phase 1: resolve and validate all requested versions across Tiers 1-3
    # before installing any missing version so installing one version never
    # discards another already-resolved registration (e.g., from `dirs`).
    for (i in seq_len(n)) {
        found <- eplus_cache__resolve_for_sync(
            target_vers[[i]],
            allowed_vers = allowed_check
        )
        if (!is.null(found)) {
            resolved_dirs[[i]] <- found$dir
            resolved_sources[[i]] <- found$source
        } else {
            is_missing[[i]] <- TRUE
        }
    }

    # Phase 2: install missing versions into the global cache (or error when
    # install = FALSE) and verify each newly installed directory.
    if (any(is_missing)) {
        missing_idx <- which(is_missing)
        if (!isTRUE(install)) {
            abort(
                paste0(
                    "EnergyPlus version(s) ",
                    collapse_chr(target_vers[missing_idx]),
                    " not found in explicit paths, 'EPLUSR_EPLUS_DIRS', option 'eplusr.eplus_dirs', ",
                    "or global cache (",
                    surround(eplus_cache_dir()),
                    "). ",
                    "Run `sync_eplus(install = TRUE)` to install missing versions into the cache."
                ),
                "sync_eplus_missing"
            )
        }

        for (i in missing_idx) {
            v <- target_vers[[i]]
            res <- eplus_cache__install_for_sync(
                v,
                override_allowlist = strict,
                allowed_vers = target_vers
            )
            inst_path <- attr(res, "path")
            if (is.null(inst_path) || !nzchar(inst_path)) {
                abort(paste0(
                    "Failed to determine installed cache path for EnergyPlus v",
                    v,
                    "."
                ))
            }
            cfg <- eplus_cache__validate_sync_dir(
                inst_path,
                v,
                allowed_vers = allowed_check
            )
            resolved_dirs[[i]] <- cfg$dir
            resolved_sources[[i]] <- "cache"
        }
    }

    # Phase 3: publish strict env vars (when requested) and register every
    # resolved version while preserving its original discovery provenance.
    if (isTRUE(strict)) {
        existing_env <- eplus_env_dirs()
        merged_dirs <- unique(c(resolved_dirs, existing_env))
        Sys.setenv(
            EPLUSR_STRICT = "true",
            EPLUSR_EPLUS_VERSIONS = paste(target_vers, collapse = ","),
            EPLUSR_EPLUS_DIRS = paste(
                merged_dirs,
                collapse = .Platform$path.sep
            )
        )
        sync_eplus_discovery_state()
    }

    for (i in seq_len(n)) {
        register_eplus(
            numeric_version(target_vers[[i]]),
            resolved_dirs[[i]],
            source = resolved_sources[[i]],
            verbose = FALSE
        )
    }

    succeeded <- TRUE
    data.table::data.table(
        version = target_vers,
        dir = resolved_dirs,
        source = resolved_sources
    )
}

#' Export a Portable (Optionally Slimmed) Copy of EnergyPlus
#'
#' Copy an installed or cached EnergyPlus directory to `dir` as a standalone
#' portable directory, optionally omitting large non-simulation components for
#' Docker images, CI runners, or offline archives. The source installation and
#' global cache are never modified.
#'
#' @param ver An EnergyPlus version (e.g., `"25.1.0"`) or an EnergyPlus
#'   installation directory path.
#' @param dir Target directory path for the exported EnergyPlus copy. Must not
#'   overlap with the source installation directory or the global EnergyPlus
#'   cache directory (`eplus_cache("dir")`).
#' @param strip Optional character vector of components to omit from the
#'   exported copy, or `NULL`/`character()` to keep everything. Supported values:
#'   * `"docs"`: `Documentation/`
#'   * `"examples"`: `ExampleFiles/` (disables [path_eplus_example()])
#'   * `"weather"`: `WeatherData/` (disables [path_eplus_weather()])
#'   * `"datasets"`: `DataSets/` and `MacroDataSets/` (disables
#'     [path_eplus_dataset()])
#'   * `"gui"`: `EP-Launch*` / `EPLaunch*`, `IDFEditor*`,
#'     `IDFVersionUpdater*` / `VersionUpdater*`, `PreProcess/IDFVersionUpdater`,
#'     `PreProcess/EP-Launch*`, and `maintenancetool*`
#'   * `"python_stdlib"`: `python_standard_lib/` and `python_lib/`
#'     (experimental; disables `PythonPlugin:*` objects and [eplus_plugin()],
#'     while preserving `pyenergyplus/` and `libpython*` / `python*.dll` shared
#'     libraries). Only include `"python_stdlib"` after verifying that the
#'     models to be run do not use `PythonPlugin:*` objects or [eplus_plugin()].
#'
#'   Default: `c("docs", "examples", "weather", "datasets")`.
#' @param overwrite Whether to replace an existing non-empty `dir` (staged into
#'   a sibling temporary directory and replaced atomically only after copying
#'   succeeds). Default: `FALSE`.
#'
#' @details
#' `export_eplus()` always stages the copy into a sibling temporary directory
#' before replacing an existing `dir`, so a failed copy never destroys a
#' previously usable export. Symbolic links inside the source installation that
#' escape outside the source directory are rejected, and `dir` is rejected if
#' it overlaps the source installation or the global cache (`eplus_cache("dir")`).
#'
#' Because `export_eplus()` does not inspect user simulation models, callers
#' must explicitly verify that their models do not rely on `PythonPlugin:*`
#' objects or [eplus_plugin()] before adding `"python_stdlib"` to `strip`.
#'
#' @return The normalized target directory path `dir`, invisibly.
#'
#' @seealso [install_eplus()], [eplus_cache()], [sync_eplus()], [use_eplus()]
#' @examples
#' \dontrun{
#' export_eplus("25.1.0", ".eplus/EnergyPlus-25-1-0")
#' export_eplus("25.1.0", ".eplus/full", strip = NULL)
#' }
#' @export
#' @author Hongyuan Jia
export_eplus <- function(
    ver,
    dir,
    strip = c("docs", "examples", "weather", "datasets"),
    overwrite = FALSE
) {
    checkmate::assert_vector(ver, len = 1L)
    checkmate::assert_string(dir, na.ok = FALSE, min.chars = 1L)
    checkmate::assert_flag(overwrite)

    valid_strip <- c(
        "docs",
        "examples",
        "weather",
        "datasets",
        "gui",
        "python_stdlib"
    )
    if (is.null(strip)) {
        strip <- character()
    } else {
        checkmate::assert_character(strip, any.missing = FALSE)
        if (length(strip)) {
            checkmate::assert_subset(strip, valid_strip)
            strip <- unique(strip)
        }
    }

    if (
        is.character(ver) &&
            length(ver) == 1L &&
            !is.na(ver) &&
            is_eplus_path(ver)
    ) {
        cfg <- resolve_eplus_dir_config(ver, register = FALSE)
    } else {
        cfg <- tryCatch(
            eplus_config(ver),
            eplusr_warning_miss_eplus_config = function(w) {
                abort(conditionMessage(w), "miss_eplus_config")
            }
        )
        cfg <- resolve_eplus_dir_config(
            cfg$dir,
            register = FALSE,
            ver = cfg$version
        )
    }
    src_dir <- cfg$dir
    src_ver <- cfg$version

    # Validate lexical, prefix, and resolved destination locations against both
    # `src_dir` and the global cache before creating or mutating anything.
    protected <- unique(c(
        src_dir,
        eplus_cache__normalize_deep(eplus_cache_dir()),
        eplus_cache_dir()
    ))
    dest_info <- eplus_cache__prepare_export_dest(
        dir,
        protected_roots = protected,
        overwrite = overwrite
    )

    # Select entries to export and validate all source symlinks recursively
    # before creating directories or copying so external targets are never read.
    entries <- eplus_cache__list_dir(
        src_dir,
        full.names = TRUE,
        label = "Source EnergyPlus directory",
        err_class = "invalid_export_source"
    )
    strip_gui <- "gui" %chin% strip
    top_copy <- character()
    pre_dir <- NULL
    pre_children <- character()
    for (entry in entries) {
        nm <- basename(entry)
        if (eplus_cache__should_strip_top(nm, strip)) {
            next
        }
        if (strip_gui && tolower(nm) == "preprocess" && dir.exists(entry)) {
            if (eplus_cache__is_symlink(entry)) {
                eplus_cache__validate_source_entries(entry, src_dir)
            }
            pre_dir <- entry
            kids <- eplus_cache__list_dir(
                entry,
                full.names = TRUE,
                label = "Source EnergyPlus directory",
                err_class = "invalid_export_source"
            )
            keep <- !grepl(
                "^(idfversionupdater|ep-?launch)",
                tolower(basename(kids))
            )
            pre_children <- kids[keep]
            next
        }
        top_copy <- c(top_copy, entry)
    }
    eplus_cache__validate_source_entries(c(top_copy, pre_children), src_dir)

    # Ensure destination parent exists and revalidate the final target path.
    dest_parent <- dirname(dest_info$dest_unresolved)
    eplus_cache__dir_create(dest_parent)
    dest_parent_norm <- normalizePath(dest_parent, mustWork = TRUE)
    dest_target <- eplus_cache__path_join(
        dest_parent_norm,
        basename(dest_info$dest_unresolved)
    )
    eplus_cache__check_protected_overlap(
        eplus_cache__analyze_dest_path(dest_target),
        protected_roots = protected
    )
    is_dest_symlink <- eplus_cache__is_symlink(dest_target)

    # Stage the export into a sibling temporary directory so any copy failure
    # leaves an existing destination untouched.
    stage_dir <- tempfile(".eplus-export-", tmpdir = dest_parent_norm)
    eplus_cache__dir_create(stage_dir, "temporary staging directory")
    on.exit(
        if (dir.exists(stage_dir)) {
            unlink(stage_dir, recursive = TRUE, force = TRUE, expand = FALSE)
        },
        add = TRUE
    )

    for (entry in top_copy) {
        eplus_cache__copy_entry(entry, stage_dir)
    }
    if (!is.null(pre_dir)) {
        stage_pre <- eplus_cache__path_join(stage_dir, basename(pre_dir))
        eplus_cache__dir_create(stage_pre)
        for (child in pre_children) {
            eplus_cache__copy_entry(child, stage_pre)
        }
    }

    eplus_cache__replace_dir(
        stage_dir,
        dest_target,
        target_is_symlink = is_dest_symlink
    )
    dest_dir <- normalizePath(dest_target, mustWork = TRUE)

    if (length(strip)) {
        note_map <- c(
            examples = "path_eplus_example()",
            weather = "path_eplus_weather()",
            datasets = "path_eplus_dataset()",
            gui = "version_updater()"
        )
        notes <- unname(note_map[intersect(names(note_map), strip)])

        verbose_info(
            "Exported EnergyPlus v",
            src_ver,
            " to ",
            surround(dest_dir),
            " (stripped: ",
            collapse_chr(strip),
            ").",
            if (length(notes)) {
                paste0(
                    " Unavailable helpers on this copy: ",
                    paste(notes, collapse = ", "),
                    "."
                )
            } else {
                ""
            }
        )

        if ("python_stdlib" %chin% strip) {
            verbose_info(
                "NOTE: 'python_stdlib' was stripped ('python_standard_lib' and 'python_lib' omitted). ",
                "Models using PythonPlugin:* objects or eplus_plugin() will not run with this exported copy ",
                "('pyenergyplus' and shared libraries 'libpython*' / 'python*.dll' were preserved)."
            )
        }
    } else {
        verbose_info(
            "Exported intact EnergyPlus v",
            src_ver,
            " to ",
            surround(dest_dir),
            "."
        )
    }

    invisible(dest_dir)
}

# Internal helpers {{{

# Join path components with the native platform separator (`\` on Windows, `/`
# on Unix) so normalized parent paths never mix separators with child names.
eplus_cache__path_join <- function(...) {
    sep <- if (is_windows()) "\\" else "/"
    parts <- list(...)
    parts[[1L]] <- sub("[/\\\\]+$", "", parts[[1L]])
    do.call(file.path, c(parts, list(fsep = sep)))
}

# List entries inside `dir`, aborting cleanly when `dir` is not readable so
# execute-only (`chmod 0111`) directories are never misclassified as empty.
eplus_cache__list_dir <- function(
    dir,
    full.names = FALSE,
    label = "Directory",
    err_class = NULL
) {
    if (!is_windows() && !identical(unname(file.access(dir, 4L)), 0L)) {
        abort(
            paste0(label, " ", surround(dir), " is not readable."),
            err_class
        )
    }
    list.files(
        dir,
        all.files = TRUE,
        full.names = full.names,
        no.. = TRUE
    )
}

# Ensure `path` exists as a directory, creating missing parents recursively.
eplus_cache__dir_create <- function(path, label = "target directory") {
    if (!dir.exists(path)) {
        ok <- dir.create(path, recursive = TRUE)
        if (!isTRUE(ok) && !dir.exists(path)) {
            abort(paste0("Failed to create ", label, " ", surround(path), "."))
        }
    }
    invisible(path)
}

# Vectorized Sys.readlink() wrapper that strips trailing separators so directory
# links (including Windows symlinks/junctions) are never dereferenced.
eplus_cache__readlinks <- function(paths) {
    clean <- sub("[/\\\\]+$", "", paths)
    out <- rep(NA_character_, length(clean))
    ok <- !is.na(clean) & nzchar(clean)
    if (any(ok)) {
        out[ok] <- tryCatch(
            Sys.readlink(clean[ok]),
            error = function(e) rep(NA_character_, sum(ok))
        )
    }
    out
}

# Return TRUE when `path` is an existing symbolic link (or Windows junction).
eplus_cache__is_symlink <- function(path) {
    link <- eplus_cache__readlinks(path)
    length(link) == 1L && !is.na(link) && nzchar(link)
}

# Build the canonical cache path `<cache_root>/EnergyPlus-X-Y-Z` by normalizing
# only the cache parent while keeping the final version component unresolved so
# existing symlinks at the target path are never dereferenced.
eplus_cache__target_dir <- function(ver, create_parent = FALSE) {
    ver <- standardize_ver(ver)
    cache_root <- eplus_cache_dir()
    if (isTRUE(create_parent)) {
        eplus_cache__dir_create(cache_root, "EnergyPlus cache directory")
    }
    parent_norm <- if (dir.exists(cache_root)) {
        normalizePath(cache_root, mustWork = TRUE)
    } else {
        eplus_cache__normalize_deep(cache_root)
    }
    ver_dash <- gsub(".", "-", as.character(ver), fixed = TRUE)
    eplus_cache__path_join(parent_norm, paste0("EnergyPlus-", ver_dash))
}

# Enforce `force = FALSE` cache-installation guards (symlink, existing cached
# version, regular file, or non-empty target directory) before downloading.
eplus_cache__guard_install_target <- function(ver, target_dir) {
    if (eplus_cache__is_symlink(target_dir)) {
        abort(paste0(
            "Target cache directory ",
            surround(target_dir),
            " is a symbolic link. Set `force` to `TRUE` to reinstall."
        ))
    }
    cached_dir <- eplus_cache__find(ver)
    if (!is.null(cached_dir)) {
        abort(paste0(
            "It seems EnergyPlus v",
            ver,
            " has been already cached at ",
            surround(cached_dir),
            ". Set `force` to `TRUE` to reinstall."
        ))
    }
    if (file.exists(target_dir) && !dir.exists(target_dir)) {
        abort(
            paste0(
                "Target cache path ",
                surround(target_dir),
                " already exists and is not a directory."
            ),
            "invalid_install_eplus"
        )
    }
    if (dir.exists(target_dir)) {
        existing <- eplus_cache__list_dir(
            target_dir,
            label = "Target cache directory",
            err_class = "invalid_install_eplus"
        )
        if (length(existing) > 0L) {
            abort(paste0(
                "Target cache directory ",
                surround(target_dir),
                " already exists and is not empty. Set `force` to `TRUE` to reinstall."
            ))
        }
    }
    invisible(TRUE)
}

# Validate a staged portable cache extraction for completeness, IDD version
# equality with `ver`, and executable containment before replacing `target_dir`.
eplus_cache__verify_staged_install <- function(stage_dir, ver) {
    if (!is_eplus_path(stage_dir)) {
        abort(
            paste0(
                "Extracted archive for EnergyPlus v",
                ver,
                " is not a complete EnergyPlus installation (missing executable or 'Energy+.idd')."
            ),
            "invalid_install_eplus"
        )
    }
    actual_ver <- tryCatch(
        get_ver_from_eplus_path(stage_dir),
        error = function(e) NULL
    )
    if (
        is.null(actual_ver) ||
            !identical(as.character(actual_ver), as.character(ver))
    ) {
        abort(
            paste0(
                "Extracted archive contains EnergyPlus v",
                if (is.null(actual_ver)) "unknown" else actual_ver,
                " instead of requested v",
                ver,
                "."
            ),
            "eplus_ver_mismatch"
        )
    }
    validate_eplus_exe(stage_dir, strict_dir = TRUE)
    invisible(TRUE)
}

# Atomically replace `target_dir` with an already-validated sibling `stage_dir`,
# unlinking symlinks without touching external targets and rolling back on
# rename failure so an existing usable directory is never destroyed.
eplus_cache__replace_dir <- function(
    stage_dir,
    target_dir,
    target_is_symlink = FALSE
) {
    if (isTRUE(target_is_symlink)) {
        old_target <- eplus_cache__readlinks(target_dir)
        rc <- unlink(
            target_dir,
            recursive = FALSE,
            force = TRUE,
            expand = FALSE
        )
        if (!identical(rc, 0L) || eplus_cache__is_symlink(target_dir)) {
            abort(paste0(
                "Failed to remove existing symbolic link ",
                surround(target_dir),
                "."
            ))
        }
        if (!isTRUE(file.rename(stage_dir, target_dir))) {
            if (!is_windows() && !is.na(old_target) && nzchar(old_target)) {
                try(file.symlink(old_target, target_dir), silent = TRUE)
            }
            abort(paste0(
                "Failed to move staged directory into ",
                surround(target_dir),
                "."
            ))
        }
        return(invisible(target_dir))
    }

    backup_dir <- NULL
    if (dir.exists(target_dir)) {
        backup_dir <- tempfile(".eplus-backup-", tmpdir = dirname(target_dir))
        if (!isTRUE(file.rename(target_dir, backup_dir))) {
            abort(paste0(
                "Failed to replace existing target directory ",
                surround(target_dir),
                "."
            ))
        }
    }

    if (!isTRUE(file.rename(stage_dir, target_dir))) {
        if (!is.null(backup_dir) && dir.exists(backup_dir)) {
            try(file.rename(backup_dir, target_dir), silent = TRUE)
        }
        abort(paste0(
            "Failed to move staged directory into ",
            surround(target_dir),
            "."
        ))
    }

    if (!is.null(backup_dir) && dir.exists(backup_dir)) {
        unlink(backup_dir, recursive = TRUE, force = TRUE, expand = FALSE)
    }
    invisible(target_dir)
}

# Locate an existing cached installation directory for exact version `ver`
# under `eplus_cache_dir()`, verifying its Energy+.idd version identity.
eplus_cache__find <- function(ver) {
    ver_num <- standardize_ver(ver)
    if (anyNA(ver_num)) {
        return(NULL)
    }
    ver_chr <- as.character(ver_num)
    cache_dir <- eplus_cache_dir()
    if (!dir.exists(cache_dir)) {
        return(NULL)
    }

    cands <- eplus_extra_candidates(ver_num, cache_dir)
    for (cand in cands) {
        if (is_valid_eplus_install_ver(cand, ver_chr)) {
            return(normalizePath(cand, mustWork = TRUE))
        }
    }

    NULL
}

# Extract an exact `X.Y.Z` version from standard EnergyPlus directory names
# (`EnergyPlus-X-Y-Z` or `EnergyPlusVX-Y-Z`) for dangling cache symlinks.
eplus_cache__parse_dir_ver <- function(name) {
    m <- regexec("^energyplus(?:-|v)([0-9]+)-([0-9]+)-([0-9]+)$", tolower(name))
    parts <- regmatches(tolower(name), m)[[1L]]
    if (length(parts) != 4L) {
        return(NA_character_)
    }
    paste(parts[2L:4L], collapse = ".")
}

# Scan `eplus_cache_dir()` for valid EnergyPlus installations (and optionally
# dangling version-directory symlinks for `clean()`), keeping top-level paths
# anchored under the cache root without following external symlinks.
eplus_cache__scan <- function(include_dangling = FALSE) {
    empty <- data.table::data.table(
        version = character(),
        dir = character(),
        size_bytes = numeric()
    )

    cache_dir <- eplus_cache_dir()
    if (!dir.exists(cache_dir)) {
        return(empty)
    }

    cache_dir_norm <- normalizePath(cache_dir, mustWork = TRUE)
    raw_names <- list.files(cache_dir_norm, all.files = TRUE, no.. = TRUE)
    if (!length(raw_names)) {
        return(empty)
    }

    # Keep paths anchored under cache_dir_norm with native separators so
    # top-level symlinks never expand to external directories during clean().
    entries <- eplus_cache__path_join(cache_dir_norm, raw_names)
    n <- length(entries)
    vers <- rep(NA_character_, n)
    sizes <- numeric(n)
    keep <- logical(n)

    for (i in seq_len(n)) {
        p <- entries[[i]]
        is_link <- eplus_cache__is_symlink(p)
        if (dir.exists(p) && is_eplus_path(p)) {
            v <- tryCatch(
                as.character(get_ver_from_eplus_path(p)),
                error = function(e) NA_character_
            )
            if (!is.na(v)) {
                vers[[i]] <- v
                sizes[[i]] <- eplus_cache__dir_size(p)
                keep[[i]] <- TRUE
            }
        } else if (
            isTRUE(include_dangling) &&
                is_link &&
                !file.exists(p) &&
                !dir.exists(p)
        ) {
            v <- eplus_cache__parse_dir_ver(raw_names[[i]])
            if (!is.na(v)) {
                vers[[i]] <- v
                sizes[[i]] <- 0
                keep[[i]] <- TRUE
            }
        }
    }

    if (!any(keep)) {
        return(empty)
    }

    vers <- vers[keep]
    dirs <- entries[keep]
    sizes <- sizes[keep]
    ord <- order(numeric_version(vers), dirs)
    data.table::data.table(
        version = vers[ord],
        dir = dirs[ord],
        size_bytes = sizes[ord]
    )
}

# Compute recursive byte size of regular files under `dir` without following
# symbolic links (symlink entries report 0 bytes and are never traversed).
eplus_cache__dir_size <- function(dir) {
    if (eplus_cache__is_symlink(dir) || !dir.exists(dir)) {
        return(0)
    }
    total <- 0
    queue <- dir
    idx <- 1L
    while (idx <= length(queue)) {
        cur <- queue[[idx]]
        idx <- idx + 1L
        kids <- list.files(
            cur,
            all.files = TRUE,
            full.names = TRUE,
            no.. = TRUE
        )
        if (!length(kids)) {
            next
        }
        links <- eplus_cache__readlinks(kids)
        non_links <- kids[is.na(links) | !nzchar(links)]
        if (!length(non_links)) {
            next
        }
        info <- file.info(non_links, extra_cols = FALSE)
        is_dir <- !is.na(info$isdir) & info$isdir
        if (any(is_dir)) {
            queue <- c(queue, non_links[is_dir])
        }
        file_sizes <- info$size[!is_dir]
        if (length(file_sizes)) {
            total <- total + sum(as.numeric(file_sizes[!is.na(file_sizes)]))
        }
    }
    total
}

# Parse and standardize version filters for eplus_cache(action = "list" | "clean").
eplus_cache__parse_filter_vers <- function(ver) {
    if (!length(ver)) {
        return(character())
    }
    if (
        !inherits(ver, "numeric_version") &&
            !is.character(ver) &&
            !is.numeric(ver)
    ) {
        abort(
            "`ver` must be a character, numeric, or `numeric_version` vector of EnergyPlus versions.",
            "invalid_eplus_versions"
        )
    }
    std <- standardize_ver(ver, strict = FALSE, complete = TRUE)
    if (anyNA(std)) {
        abort(
            paste0(
                "Invalid EnergyPlus version(s) in `ver`: ",
                collapse_chr(as.character(ver)[is.na(std)]),
                "."
            ),
            "invalid_eplus_versions"
        )
    }
    unique(as.character(std))
}

# Shared exact `major.minor.patch` token validator preserving caller-specific
# error prefixes, suffixes, and typed condition classes.
eplus_cache__validate_exact_tokens <- function(
    tokens,
    err_prefix,
    err_suffix,
    err_class
) {
    bad <- !grepl("^[0-9]+\\.[0-9]+\\.[0-9]+$", tokens)
    if (any(bad)) {
        abort(
            paste0(err_prefix, collapse_chr(tokens[bad]), ". ", err_suffix),
            err_class
        )
    }
    unique(as.character(numeric_version(tokens)))
}

# Validate and normalize exact major.minor.patch versions for sync_eplus().
eplus_cache__parse_exact_vers <- function(ver, label = "`ver`") {
    if (
        !length(ver) ||
            (!inherits(ver, "numeric_version") &&
                !is.character(ver) &&
                !is.numeric(ver)) ||
            anyNA(ver)
    ) {
        abort(
            paste0(
                label,
                " must contain one or more exact 'major.minor.patch' EnergyPlus versions ",
                "(e.g., \"24.2.0\")."
            ),
            "invalid_eplus_versions"
        )
    }
    eplus_cache__validate_exact_tokens(
        trimws(as.character(ver)),
        err_prefix = paste0("Invalid version(s) in ", label, ": "),
        err_suffix = "Expected exact 'major.minor.patch' versions (e.g., \"24.2.0\").",
        err_class = "invalid_eplus_versions"
    )
}

# Read and validate a plain-text `.eplus-version` file (ignoring blank lines
# and `#` comments, and stripping any leading UTF-8 BOM).
eplus_cache__read_version_file <- function(file) {
    lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
    if (length(lines)) {
        lines[[1L]] <- sub("^\ufeff", "", lines[[1L]])
    }
    lines <- trimws(sub("#.*$", "", lines))
    lines <- lines[nzchar(lines)]
    if (!length(lines)) {
        abort(
            paste0(
                "No EnergyPlus versions found in ",
                surround(file),
                ". ",
                "Expected one exact 'major.minor.patch' version per line."
            ),
            "invalid_eplus_version_file"
        )
    }
    eplus_cache__validate_exact_tokens(
        lines,
        err_prefix = paste0(
            "Invalid version line(s) in ",
            surround(file),
            ": "
        ),
        err_suffix = "Expected one exact 'major.minor.patch' version per line.",
        err_class = "invalid_eplus_version_file"
    )
}

# Search upward from `start_dir` to the filesystem root for the nearest
# `.eplus-version` file, returning its path or NULL when none exists.
eplus_cache__find_version_file <- function(start_dir) {
    cur <- normalizePath(start_dir, mustWork = TRUE)
    repeat {
        cand <- eplus_cache__path_join(cur, ".eplus-version")
        if (file.exists(cand) && !dir.exists(cand)) {
            return(cand)
        }
        parent <- dirname(cur)
        if (identical(parent, cur)) {
            return(NULL)
        }
        cur <- parent
    }
}

# Return unique version strings sorted in ascending numeric_version order.
eplus_cache__sort_ver_chr <- function(vers) {
    vers <- unique(as.character(vers))
    vers[order(numeric_version(vers))]
}

# Snapshot `.globals` EnergyPlus discovery state and `EPLUSR_*` sync env vars.
eplus_cache__snapshot_state <- function() {
    env_vars <- c("EPLUSR_STRICT", "EPLUSR_EPLUS_VERSIONS", "EPLUSR_EPLUS_DIRS")
    list(
        eplus = .globals$eplus,
        eplus_source = .globals$eplus_source,
        eplus_updater = .globals$eplus_updater,
        eplus_scanned = .globals$eplus_scanned,
        eplus_env_sig = .globals$eplus_env_sig,
        env = Sys.getenv(env_vars, unset = NA_character_)
    )
}

# Restore `.globals` EnergyPlus discovery state and `EPLUSR_*` sync env vars.
eplus_cache__restore_state <- function(snap) {
    .globals$eplus <- snap$eplus
    .globals$eplus_source <- snap$eplus_source
    .globals$eplus_updater <- snap$eplus_updater
    .globals$eplus_scanned <- snap$eplus_scanned
    .globals$eplus_env_sig <- snap$eplus_env_sig
    for (nm in names(snap$env)) {
        val <- snap$env[[nm]]
        if (is.na(val)) {
            Sys.unsetenv(nm)
        } else {
            do.call(Sys.setenv, stats::setNames(list(val), nm))
        }
    }
    invisible(NULL)
}

# Validate a candidate installation directory for `sync_eplus()` using
# `resolve_eplus_dir_config()` (which checks completeness, IDD version match,
# allowlist, and `validate_eplus_exe()`) without mutating discovery state.
eplus_cache__validate_sync_dir <- function(dir, ver_chr, allowed_vers = NULL) {
    snap <- eplus_cache__snapshot_state()
    on.exit(eplus_cache__restore_state(snap), add = TRUE)
    if (!is.null(allowed_vers)) {
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = paste(allowed_vers, collapse = ","))
    }
    resolve_eplus_dir_config(dir, register = FALSE, ver = ver_chr)
}

# Resolve exact version `ver_chr` across Tiers 1-3 (skipping Tier 4 defaults)
# for sync_eplus(), verifying IDD identity, executable safety, and allowlist.
eplus_cache__resolve_for_sync <- function(ver_chr, allowed_vers = NULL) {
    ver_num <- numeric_version(ver_chr)
    cand <- eplus_candidate_entries(ver_num, dirs = NULL, default = FALSE)
    if (!length(cand$paths)) {
        return(NULL)
    }

    for (i in seq_along(cand$paths)) {
        p <- cand$paths[[i]]
        if (is_valid_eplus_install_ver(p, ver_chr)) {
            cfg <- eplus_cache__validate_sync_dir(
                p,
                ver_chr,
                allowed_vers = allowed_vers
            )
            return(list(
                version = ver_num,
                dir = cfg$dir,
                source = cand$sources[[i]]
            ))
        }
    }

    NULL
}

# Install a missing exact version into the cache for sync_eplus(); when
# strict = TRUE, temporarily allow `allowed_vers` so switching from another
# project's EPLUSR_EPLUS_VERSIONS succeeds while restoring prior env state.
eplus_cache__install_for_sync <- function(
    ver_chr,
    override_allowlist = FALSE,
    allowed_vers = ver_chr
) {
    if (isTRUE(override_allowlist)) {
        old_val <- Sys.getenv("EPLUSR_EPLUS_VERSIONS", unset = NA_character_)
        if (!is.na(old_val) && nzchar(trimws(old_val))) {
            on.exit(Sys.setenv(EPLUSR_EPLUS_VERSIONS = old_val), add = TRUE)
            Sys.setenv(
                EPLUSR_EPLUS_VERSIONS = paste(allowed_vers, collapse = ",")
            )
        }
    }
    install_eplus(ver_chr, cache = TRUE)
}

# Normalize a path string for comparison using forward slashes, no trailing
# slash (except root), and case folding on Windows.
eplus_cache__norm_cmp_str <- function(p) {
    p <- gsub("\\\\", "/", p)
    if (!grepl("^(/|[A-Za-z]:/)$", p)) {
        p <- sub("/+$", "", p)
    }
    if (is_windows()) tolower(p) else p
}

# Normalize an existing or non-existent path by resolving its deepest existing
# ancestor (following symlinks along existing prefixes) with native separators.
eplus_cache__normalize_deep <- function(path) {
    p <- path.expand(path)
    if (file.exists(p) || dir.exists(p)) {
        return(normalizePath(p, mustWork = TRUE))
    }

    max_depth <- length(strsplit(p, "[/\\\\]+")[[1L]]) + 1L
    tail_parts <- character(max_depth)
    k <- 0L
    cur <- p
    repeat {
        parent <- dirname(cur)
        if (identical(parent, cur)) {
            break
        }
        k <- k + 1L
        tail_parts[[k]] <- basename(cur)
        cur <- parent
        if (file.exists(cur) || dir.exists(cur)) {
            base_norm <- normalizePath(cur, mustWork = TRUE)
            return(do.call(
                eplus_cache__path_join,
                c(list(base_norm), as.list(rev(tail_parts[seq_len(k)])))
            ))
        }
    }
    normalizePath(p, mustWork = FALSE)
}

# Split `path` into lexical, parent-resolved (final component unresolved),
# resolved-target, and intermediate-prefix representations, cleaning trailing
# `/.` segments and rejecting ambiguous `..` traversal through missing dirs.
eplus_cache__analyze_dest_path <- function(path) {
    p <- gsub("\\\\", "/", path.expand(path))
    if (!is_abs_path(p)) {
        p <- paste0(sub("/+$", "", gsub("\\\\", "/", getwd())), "/", p)
    }

    m_root <- regexpr("^(//[^/]+/[^/]+|[A-Za-z]:/?|/)", p)
    root_raw <- regmatches(p, m_root)
    rest <- substring(p, attr(m_root, "match.length") + 1L)
    root_fwd <- if (grepl("^[A-Za-z]:$", root_raw)) {
        paste0(root_raw, "/")
    } else {
        root_raw
    }
    root_native <- if (is_windows()) gsub("/", "\\\\", root_fwd) else root_fwd

    segs <- strsplit(rest, "/", fixed = TRUE)[[1L]]
    segs <- segs[nzchar(segs) & segs != "."]

    # Compute collapsed lexical path (detecting missing/../src overlaps).
    lex_stack <- character()
    for (seg in segs) {
        if (seg == "..") {
            if (length(lex_stack)) {
                lex_stack <- lex_stack[-length(lex_stack)]
            }
        } else {
            lex_stack <- c(lex_stack, seg)
        }
    }
    lex_path <- if (length(lex_stack)) {
        paste0(sub("/+$", "", root_fwd), "/", paste(lex_stack, collapse = "/"))
    } else {
        root_fwd
    }

    m <- length(segs)
    if (!m) {
        return(list(
            lex_path = lex_path,
            dest_unresolved = root_native,
            dest_resolved = root_native,
            prefixes = character(),
            is_root = TRUE
        ))
    }

    # Walk segments on disk, resolving existing intermediate prefixes while
    # keeping the final component unresolved so `link` / `link/.` is detected.
    cur <- root_native
    prefixes <- character()
    dest_unresolved <- root_native
    for (j in seq_len(m)) {
        seg <- segs[[j]]
        if (seg == "..") {
            if (!dir.exists(cur)) {
                abort(
                    paste0(
                        "Target `dir` (",
                        surround(path),
                        ") contains ambiguous '..' traversal through non-existent directory ",
                        surround(cur),
                        "."
                    ),
                    "invalid_export_dir"
                )
            }
            cur <- dirname(normalizePath(cur, mustWork = TRUE))
            if (j == m) {
                dest_unresolved <- cur
            }
            next
        }

        next_p <- eplus_cache__path_join(cur, seg)
        if (j < m) {
            prefixes <- c(prefixes, next_p)
            if (dir.exists(next_p)) {
                cur <- normalizePath(next_p, mustWork = TRUE)
                prefixes <- c(prefixes, cur)
            } else {
                cur <- next_p
            }
        } else {
            parent_norm <- if (dir.exists(cur)) {
                normalizePath(cur, mustWork = TRUE)
            } else {
                cur
            }
            dest_unresolved <- eplus_cache__path_join(parent_norm, seg)
        }
    }

    dest_resolved <- if (
        file.exists(dest_unresolved) || dir.exists(dest_unresolved)
    ) {
        normalizePath(dest_unresolved, mustWork = TRUE)
    } else {
        dest_unresolved
    }

    list(
        lex_path = lex_path,
        dest_unresolved = dest_unresolved,
        dest_resolved = dest_resolved,
        prefixes = unique(prefixes),
        is_root = identical(dirname(dest_unresolved), dest_unresolved)
    )
}

# Reject `dest_info` if its lexical, unresolved, or resolved target equals, is
# inside, or encloses any protected directory (`src_dir` or global cache), or
# if any intermediate prefix passes inside a protected directory.
eplus_cache__check_protected_overlap <- function(dest_info, protected_roots) {
    same_or_inside <- function(a, b) {
        identical(a, b) || startsWith(a, paste0(sub("/$", "", b), "/"))
    }
    prot_cmp <- unique(vcapply(
        protected_roots,
        eplus_cache__norm_cmp_str,
        use.names = FALSE
    ))
    dest_cands <- unique(vcapply(
        c(
            dest_info$lex_path,
            dest_info$dest_unresolved,
            dest_info$dest_resolved
        ),
        eplus_cache__norm_cmp_str,
        use.names = FALSE
    ))

    for (p in prot_cmp) {
        for (d in dest_cands) {
            if (same_or_inside(d, p) || same_or_inside(p, d)) {
                abort(
                    paste0(
                        "Target `dir` (",
                        surround(dest_info$dest_unresolved),
                        ") must not overlap the source EnergyPlus installation or ",
                        "global cache directory (",
                        surround(protected_roots[[1L]]),
                        ")."
                    ),
                    "invalid_export_dir"
                )
            }
        }
    }

    if (length(dest_info$prefixes)) {
        pref_cmp <- unique(vcapply(
            dest_info$prefixes,
            eplus_cache__norm_cmp_str,
            use.names = FALSE
        ))
        for (p in prot_cmp) {
            for (pr in pref_cmp) {
                if (same_or_inside(pr, p)) {
                    abort(
                        paste0(
                            "Target `dir` (",
                            surround(dest_info$dest_unresolved),
                            ") traverses inside a protected EnergyPlus directory."
                        ),
                        "invalid_export_dir"
                    )
                }
            }
        }
    }

    invisible(TRUE)
}

# Validate an export destination path before creating parents or copying files.
eplus_cache__prepare_export_dest <- function(dir, protected_roots, overwrite) {
    info <- eplus_cache__analyze_dest_path(dir)
    if (isTRUE(info$is_root)) {
        abort(
            paste0(
                "Target `dir` (",
                surround(dir),
                ") cannot be a filesystem root."
            ),
            "invalid_export_dir"
        )
    }
    eplus_cache__check_protected_overlap(info, protected_roots)

    dest <- info$dest_unresolved
    if (eplus_cache__is_symlink(dest)) {
        if (!isTRUE(overwrite)) {
            abort(
                paste0(
                    "Target `dir` (",
                    surround(dest),
                    ") is a symbolic link. Set `overwrite = TRUE` to replace it."
                ),
                "export_dir_not_empty"
            )
        }
        return(info)
    }

    if (file.exists(dest) && !dir.exists(dest)) {
        abort(
            paste0(
                "Target `dir` (",
                surround(dest),
                ") already exists and is not a directory."
            ),
            "invalid_export_dir"
        )
    }

    if (dir.exists(dest) && !isTRUE(overwrite)) {
        existing <- eplus_cache__list_dir(
            dest,
            label = "Target directory",
            err_class = "invalid_export_dir"
        )
        if (length(existing) > 0L) {
            abort(
                paste0(
                    "Target directory ",
                    surround(dest),
                    " is not empty. ",
                    "Set `overwrite = TRUE` to replace its contents."
                ),
                "export_dir_not_empty"
            )
        }
    }

    info
}

# Recursively validate all source entries scheduled to be copied by
# `export_eplus()`, allowing internal EnergyPlus symlinks while rejecting broken
# symlinks or symlinks resolving outside `src_root`.
eplus_cache__validate_source_entries <- function(entries, src_root) {
    norm_root <- eplus_cache__norm_cmp_str(normalizePath(
        src_root,
        mustWork = TRUE
    ))
    root_prefix <- paste0(sub("/$", "", norm_root), "/")
    visited <- new.env(hash = TRUE, parent = emptyenv())

    check_batch <- function(paths) {
        links <- eplus_cache__readlinks(paths)
        is_link <- !is.na(links) & nzchar(links)
        next_dirs <- character()

        if (any(is_link)) {
            for (lp in paths[is_link]) {
                if (!file.exists(lp) && !dir.exists(lp)) {
                    abort(
                        paste0(
                            "Source EnergyPlus entry ",
                            surround(lp),
                            " is a broken symbolic link."
                        ),
                        "invalid_export_source"
                    )
                }
                resolved <- normalizePath(lp, mustWork = TRUE)
                resolved_cmp <- eplus_cache__norm_cmp_str(resolved)
                if (
                    !identical(resolved_cmp, norm_root) &&
                        !startsWith(resolved_cmp, root_prefix)
                ) {
                    abort(
                        paste0(
                            "Source EnergyPlus symbolic link ",
                            surround(lp),
                            " resolves outside the source installation directory (",
                            surround(resolved),
                            ")."
                        ),
                        "invalid_export_source"
                    )
                }
                if (
                    dir.exists(resolved) &&
                        !exists(resolved_cmp, envir = visited, inherits = FALSE)
                ) {
                    assign(resolved_cmp, TRUE, envir = visited)
                    next_dirs <- c(next_dirs, resolved)
                }
            }
        }

        non_links <- paths[!is_link]
        if (length(non_links)) {
            info <- file.info(non_links, extra_cols = FALSE)
            dirs <- non_links[!is.na(info$isdir) & info$isdir]
            for (d in dirs) {
                d_cmp <- eplus_cache__norm_cmp_str(normalizePath(
                    d,
                    mustWork = TRUE
                ))
                if (!exists(d_cmp, envir = visited, inherits = FALSE)) {
                    assign(d_cmp, TRUE, envir = visited)
                    next_dirs <- c(next_dirs, d)
                }
            }
        }
        next_dirs
    }

    queue <- if (length(entries)) check_batch(entries) else character()
    idx <- 1L
    while (idx <= length(queue)) {
        cur_dir <- queue[[idx]]
        idx <- idx + 1L
        kids <- eplus_cache__list_dir(
            cur_dir,
            full.names = TRUE,
            label = "Source EnergyPlus directory",
            err_class = "invalid_export_source"
        )
        if (length(kids)) {
            more <- check_batch(kids)
            if (length(more)) {
                queue <- c(queue, more)
            }
        }
    }
    invisible(TRUE)
}

# Decide whether a top-level entry `name` inside an EnergyPlus installation
# should be omitted under `strip`, always preserving Python shared libraries
# and the `pyenergyplus/` SDK directory.
eplus_cache__should_strip_top <- function(name, strip) {
    if (!length(strip)) {
        return(FALSE)
    }
    nm <- tolower(name)

    # Never strip shared Python libraries
    if (grepl("^libpython|^python[0-9.]*\\.dll$", nm)) {
        return(FALSE)
    }

    if ("docs" %chin% strip && nm == "documentation") {
        return(TRUE)
    }
    if ("examples" %chin% strip && nm == "examplefiles") {
        return(TRUE)
    }
    if ("weather" %chin% strip && nm == "weatherdata") {
        return(TRUE)
    }
    if ("datasets" %chin% strip && nm %chin% c("datasets", "macrodatasets")) {
        return(TRUE)
    }
    if (
        "gui" %chin%
            strip &&
            grepl(
                "^(ep-?launch|idfeditor|(idf)?versionupdater|maintenancetool)",
                nm
            )
    ) {
        return(TRUE)
    }
    if (
        "python_stdlib" %chin%
            strip &&
            nm %chin% c("python_standard_lib", "python_lib")
    ) {
        return(TRUE)
    }

    FALSE
}

# Copy a single file or directory entry into `dest_dir`, preserving permissions
# and timestamps and aborting cleanly on failure.
eplus_cache__copy_entry <- function(from, dest_dir) {
    ok <- file.copy(
        from = from,
        to = dest_dir,
        overwrite = TRUE,
        recursive = dir.exists(from),
        copy.mode = TRUE,
        copy.date = TRUE
    )
    if (!isTRUE(ok)) {
        abort(paste0(
            "Failed to copy ",
            surround(from),
            " into ",
            surround(dest_dir),
            "."
        ))
    }
    invisible(TRUE)
}
# }}}

# vim: set fdm=marker:
