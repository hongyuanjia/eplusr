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
#'   * `"clean"`: delete cached installation(s) for `ver` (or all cached
#'     versions when `ver = NULL`) from disk, remove matching entries from the
#'     session registry, and invisibly return the removed directory paths.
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

    dt <- eplus_cache__scan()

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

        # Remove symlinks directly so cleaning never deletes external targets.
        is_symlink <- eplus_cache__is_symlink(d)
        if (is_symlink) {
            rc <- unlink(d)
            still_exists <- eplus_cache__is_symlink(d)
        } else {
            rc <- unlink(d, recursive = TRUE, force = TRUE)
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

        # Evict matching session cache and updater entries without touching
        # registrations pointing to unrelated installations of the same version.
        entry <- .globals$eplus[[v]]
        if (!is.null(entry)) {
            entry_dir <- normalizePath(entry$dir, mustWork = FALSE)
            if (identical(entry_dir, d) || identical(entry_dir, resolved_d)) {
                rm_global_cache("eplus", v)
            }
        }
        updater <- .globals$eplus_updater[[v]]
        if (
            is.list(updater) &&
                is.character(updater$dir) &&
                length(updater$dir) == 1L
        ) {
            updater_dir <- normalizePath(updater$dir, mustWork = FALSE)
            if (
                identical(updater_dir, d) || identical(updater_dir, resolved_d)
            ) {
                .globals$eplus_updater[[v]] <- NULL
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
#' @param path Path to a project directory containing `.eplus-version`, a direct
#'   path to a version file, or `NULL` (only valid when `ver` is provided).
#'   Default: `"."`.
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
#' EnergyPlus version per line. Blank lines and `#` comments are ignored.
#'
#' For each requested version, `sync_eplus()` searches already-registered
#' explicit paths, `EPLUSR_EPLUS_DIRS`, `options(eplusr.eplus_dirs)`, and the
#' global cache (`eplus_cache("dir")`), without falling back to user/system
#' default installation directories. Missing versions are installed via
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
            cand_file <- file.path(path, ".eplus-version")
            if (file.exists(cand_file)) {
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
            paste0("no '.eplus-version' file found at ", surround(path))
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

    n <- length(target_vers)
    resolved_dirs <- character(n)
    resolved_sources <- character(n)
    is_missing <- logical(n)

    for (i in seq_len(n)) {
        v <- target_vers[[i]]
        found <- eplus_cache__resolve_for_sync(v)
        if (!is.null(found)) {
            resolved_dirs[[i]] <- normalizePath(found$dir, mustWork = TRUE)
            resolved_sources[[i]] <- found$source
        } else if (isTRUE(install)) {
            res <- eplus_cache__install_for_sync(v, override_allowlist = strict)
            inst_path <- attr(res, "path")
            if (is.null(inst_path) || !nzchar(inst_path)) {
                abort(paste0(
                    "Failed to determine installed cache path for EnergyPlus v",
                    v,
                    "."
                ))
            }
            resolved_dirs[[i]] <- normalizePath(inst_path, mustWork = FALSE)
            resolved_sources[[i]] <- "cache"
        } else {
            is_missing[[i]] <- TRUE
        }
    }

    missing_vers <- target_vers[is_missing]
    if (length(missing_vers)) {
        abort(
            paste0(
                "EnergyPlus version(s) ",
                collapse_chr(missing_vers),
                " not found in explicit paths, 'EPLUSR_EPLUS_DIRS', option 'eplusr.eplus_dirs', ",
                "or global cache (",
                surround(eplus_cache_dir()),
                "). ",
                "Run `sync_eplus(install = TRUE)` to install missing versions into the cache."
            ),
            "sync_eplus_missing"
        )
    }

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

    # Register every resolved version while preserving its discovery provenance
    # so automatic entries are not promoted to "explicit".
    for (i in seq_len(n)) {
        register_eplus(
            numeric_version(target_vers[[i]]),
            resolved_dirs[[i]],
            source = resolved_sources[[i]],
            verbose = FALSE
        )
    }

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
#'   overlap with the source installation directory.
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
#'   * `"python_stdlib"`: `python_standard_lib/`, `python_lib/`, and
#'     `pyenergyplus/` (experimental; disables `PythonPlugin:*` objects and
#'     [eplus_plugin()], while always preserving `libpython*` / `python*.dll`
#'     shared libraries)
#'
#'   Default: `c("docs", "examples", "weather", "datasets")`.
#' @param overwrite Whether to replace an existing non-empty `dir`. Default:
#'   `FALSE`.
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

    # Guard against overlapping paths and handle symlink targets safely before
    # touching the destination directory.
    dest_raw <- sub("[/\\\\]+$", "", path.expand(dir))
    if (!nzchar(dest_raw)) {
        dest_raw <- path.expand(dir)
    }
    if (eplus_cache__same_or_nested_path(dest_raw, src_dir)) {
        abort(
            paste0(
                "Target `dir` (",
                surround(eplus_cache__normalize_deep(dest_raw)),
                ") must not be the same as, ",
                "inside, or a parent of source EnergyPlus directory (",
                surround(src_dir),
                ")."
            ),
            "invalid_export_dir"
        )
    }

    is_dest_symlink <- eplus_cache__is_symlink(dest_raw)
    if (is_dest_symlink) {
        if (!isTRUE(overwrite)) {
            abort(
                paste0(
                    "Target `dir` (",
                    surround(dest_raw),
                    ") is a symbolic link. Set `overwrite = TRUE` to replace it."
                ),
                "export_dir_not_empty"
            )
        }
        rc <- unlink(dest_raw)
        if (!identical(rc, 0L) || eplus_cache__is_symlink(dest_raw)) {
            abort(paste0(
                "Failed to remove existing symbolic link ",
                surround(dest_raw),
                "."
            ))
        }
    }

    dest_dir <- normalizePath(dest_raw, mustWork = FALSE)
    if (file.exists(dest_dir) && !dir.exists(dest_dir)) {
        abort(
            paste0(
                "Target `dir` (",
                surround(dest_dir),
                ") already exists and is not a directory."
            ),
            "invalid_export_dir"
        )
    }

    if (dir.exists(dest_dir)) {
        existing <- list.files(dest_dir, all.files = TRUE, no.. = TRUE)
        if (length(existing) > 0L) {
            if (!isTRUE(overwrite)) {
                abort(
                    paste0(
                        "Target directory ",
                        surround(dest_dir),
                        " is not empty. ",
                        "Set `overwrite = TRUE` to replace its contents."
                    ),
                    "export_dir_not_empty"
                )
            }
            rc <- unlink(dest_dir, recursive = TRUE, force = TRUE)
            if (!identical(rc, 0L) || dir.exists(dest_dir)) {
                abort(paste0(
                    "Failed to clear existing target directory ",
                    surround(dest_dir),
                    "."
                ))
            }
        }
    }

    if (!dir.exists(dest_dir)) {
        ok <- dir.create(dest_dir, recursive = TRUE)
        if (!isTRUE(ok) && !dir.exists(dest_dir)) {
            abort(paste0(
                "Failed to create target directory ",
                surround(dest_dir),
                "."
            ))
        }
    }
    dest_dir <- normalizePath(dest_dir, mustWork = TRUE)

    entries <- list.files(
        src_dir,
        all.files = TRUE,
        full.names = TRUE,
        no.. = TRUE
    )
    for (entry in entries) {
        nm <- basename(entry)
        if (eplus_cache__should_strip_top(nm, strip)) {
            next
        }

        if (
            "gui" %chin%
                strip &&
                tolower(nm) == "preprocess" &&
                dir.exists(entry)
        ) {
            eplus_cache__copy_preprocess_without_updater(
                entry,
                file.path(dest_dir, nm)
            )
            next
        }

        ok <- file.copy(
            from = entry,
            to = dest_dir,
            overwrite = TRUE,
            recursive = dir.exists(entry),
            copy.mode = TRUE,
            copy.date = TRUE
        )
        if (!isTRUE(ok)) {
            abort(paste0(
                "Failed to copy ",
                surround(entry),
                " into ",
                surround(dest_dir),
                "."
            ))
        }
    }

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
                "NOTE: 'python_stdlib' was stripped ('python_standard_lib', 'python_lib', and 'pyenergyplus' omitted). ",
                "Models using PythonPlugin:* objects or eplus_plugin() will not run with this exported copy ",
                "(shared libraries 'libpython*' / 'python*.dll' were preserved)."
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

# Return TRUE when `path` is an existing symbolic link (always FALSE on Windows).
eplus_cache__is_symlink <- function(path) {
    if (is_windows()) {
        return(FALSE)
    }
    link <- Sys.readlink(path)
    !is.na(link) && nzchar(link)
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
    cands <- cands[is_eplus_path(cands)]
    if (!length(cands)) {
        return(NULL)
    }

    for (cand in cands) {
        cand_ver <- tryCatch(
            as.character(get_ver_from_eplus_path(cand)),
            error = function(e) NA_character_
        )
        if (identical(cand_ver, ver_chr)) {
            return(normalizePath(cand, mustWork = TRUE))
        }
    }

    NULL
}

# Scan `eplus_cache_dir()` for valid EnergyPlus installations and return a
# version-sorted data.table without following top-level directory symlinks.
eplus_cache__scan <- function() {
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
    subdirs <- list.dirs(cache_dir_norm, full.names = TRUE, recursive = FALSE)
    subdirs <- subdirs[is_eplus_path(subdirs)]
    if (!length(subdirs)) {
        return(empty)
    }

    vers <- vcapply(
        subdirs,
        function(d) {
            tryCatch(
                as.character(get_ver_from_eplus_path(d)),
                error = function(e) NA_character_
            )
        },
        use.names = FALSE
    )
    keep <- !is.na(vers)
    if (!any(keep)) {
        return(empty)
    }

    vers <- vers[keep]
    # Keep paths anchored under cache_dir_norm so symlinks inside the cache
    # never expand to external directories during clean().
    dirs <- file.path(cache_dir_norm, basename(subdirs[keep]))
    sizes <- vapply(dirs, eplus_cache__dir_size, numeric(1L), USE.NAMES = FALSE)

    ord <- order(numeric_version(vers), dirs)
    data.table::data.table(
        version = vers[ord],
        dir = dirs[ord],
        size_bytes = sizes[ord]
    )
}

# Compute total recursive byte size of all files under `dir`.
eplus_cache__dir_size <- function(dir) {
    files <- list.files(
        dir,
        all.files = TRUE,
        full.names = TRUE,
        recursive = TRUE,
        no.. = TRUE
    )
    if (!length(files)) {
        return(0)
    }
    sizes <- file.info(files, extra_cols = FALSE)$size
    sum(as.numeric(sizes[!is.na(sizes)]))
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
    tokens <- trimws(as.character(ver))
    bad <- !grepl("^[0-9]+\\.[0-9]+\\.[0-9]+$", tokens)
    if (any(bad)) {
        abort(
            paste0(
                "Invalid version(s) in ",
                label,
                ": ",
                collapse_chr(tokens[bad]),
                ". ",
                "Expected exact 'major.minor.patch' versions (e.g., \"24.2.0\")."
            ),
            "invalid_eplus_versions"
        )
    }
    unique(as.character(numeric_version(tokens)))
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
    bad <- !grepl("^[0-9]+\\.[0-9]+\\.[0-9]+$", lines)
    if (any(bad)) {
        abort(
            paste0(
                "Invalid version line(s) in ",
                surround(file),
                ": ",
                collapse_chr(lines[bad]),
                ". ",
                "Expected one exact 'major.minor.patch' version per line."
            ),
            "invalid_eplus_version_file"
        )
    }
    unique(as.character(numeric_version(lines)))
}

# Return unique version strings sorted in ascending numeric_version order.
eplus_cache__sort_ver_chr <- function(vers) {
    vers <- unique(as.character(vers))
    vers[order(numeric_version(vers))]
}

# Resolve exact version `ver_chr` across Tiers 1-3 (skipping Tier 4 defaults)
# for sync_eplus(), checking IDD version identity.
eplus_cache__resolve_for_sync <- function(ver_chr) {
    ver_num <- numeric_version(ver_chr)
    cand <- eplus_candidate_entries(ver_num, dirs = NULL, default = FALSE)
    ok <- is_eplus_path(cand$paths)
    paths <- cand$paths[ok]
    sources <- cand$sources[ok]
    if (!length(paths)) {
        return(NULL)
    }

    for (i in seq_along(paths)) {
        p_ver <- tryCatch(
            as.character(get_ver_from_eplus_path(paths[[i]])),
            error = function(e) NA_character_
        )
        if (identical(p_ver, ver_chr)) {
            return(list(
                version = ver_num,
                dir = paths[[i]],
                source = sources[[i]]
            ))
        }
    }

    NULL
}

# Install a missing exact version into the cache for sync_eplus(); when
# strict = TRUE, temporarily allow `ver_chr` so switching from another project's
# EPLUSR_EPLUS_VERSIONS succeeds while restoring prior env state on error.
eplus_cache__install_for_sync <- function(ver_chr, override_allowlist = FALSE) {
    if (isTRUE(override_allowlist)) {
        old_val <- Sys.getenv("EPLUSR_EPLUS_VERSIONS", unset = NA_character_)
        if (!is.na(old_val) && nzchar(trimws(old_val))) {
            on.exit(Sys.setenv(EPLUSR_EPLUS_VERSIONS = old_val), add = TRUE)
            Sys.setenv(EPLUSR_EPLUS_VERSIONS = ver_chr)
        }
    }
    install_eplus(ver_chr, cache = TRUE)
}

# Normalize an existing or non-existent path by resolving its deepest existing
# ancestor (following symlinks along existing prefixes).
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
                file.path,
                c(list(base_norm), as.list(rev(tail_parts[seq_len(k)])))
            ))
        }
    }
    normalizePath(p, mustWork = FALSE)
}

# Return TRUE when paths `a` and `b` refer to the same directory or one is
# nested inside the other (case-insensitive on Windows).
eplus_cache__same_or_nested_path <- function(a, b) {
    norm_cmp <- function(p) {
        p <- eplus_cache__normalize_deep(p)
        p <- gsub("\\\\", "/", p)
        p <- sub("/+$", "", p)
        if (is_windows()) tolower(p) else p
    }
    a <- norm_cmp(a)
    b <- norm_cmp(b)
    identical(a, b) ||
        startsWith(a, paste0(b, "/")) ||
        startsWith(b, paste0(a, "/"))
}

# Decide whether a top-level entry `name` inside an EnergyPlus installation
# should be omitted under `strip`, always preserving Python shared libraries.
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
            nm %chin% c("python_standard_lib", "python_lib", "pyenergyplus")
    ) {
        return(TRUE)
    }

    FALSE
}

# Copy PreProcess/ into `dest_pre` while omitting GUI updater/launcher subdirs
# and preserving simulation preprocessors such as GrndTempCalc.
eplus_cache__copy_preprocess_without_updater <- function(src_pre, dest_pre) {
    if (!dir.exists(dest_pre)) {
        ok <- dir.create(dest_pre, recursive = TRUE)
        if (!isTRUE(ok) && !dir.exists(dest_pre)) {
            abort(paste0(
                "Failed to create target directory ",
                surround(dest_pre),
                "."
            ))
        }
    }
    children <- list.files(
        src_pre,
        all.files = TRUE,
        full.names = TRUE,
        no.. = TRUE
    )
    for (child in children) {
        if (
            grepl("^(idfversionupdater|ep-?launch)", tolower(basename(child)))
        ) {
            next
        }
        ok <- file.copy(
            from = child,
            to = dest_pre,
            overwrite = TRUE,
            recursive = dir.exists(child),
            copy.mode = TRUE,
            copy.date = TRUE
        )
        if (!isTRUE(ok)) {
            abort(paste0(
                "Failed to copy ",
                surround(child),
                " into ",
                surround(dest_pre),
                "."
            ))
        }
    }
    invisible(dest_pre)
}
# }}}

# vim: set fdm=marker:
