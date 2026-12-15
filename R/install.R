#' @importFrom data.table data.table fread
#' @importFrom tools file_path_sans_ext
#' @importFrom utils download.file
#' @importFrom cli rule
NULL

#' Download and Install EnergyPlus
#'
#' Download specified version of EnergyPlus for your platform from GitHub and
#' install it.
#'
#' @param ver The EnergyPlus version number, e.g., `"8.7"`. For `download_eplus()`
#'        and `install_eplus()`, the special value `"latest"`, which is the
#'        default, means the latest version supported by eplusr.
#'
#' @param local Whether to install EnergyPlus only for current user. For Windows
#'        and Linux, if `FALSE`, administrative privileges are required to
#'        install EnergyPlus to the default system-level location. See details.
#'        `local` should be also set to `FALSE` if you do not have the write
#'        access to the directory specified via `dir`. Default: `FALSE`. For
#'        macOS, administrative privileges are always required no matter you
#'        want EnergyPlus to be install at `/Applications` or `~/Applications`.
#'
#' @param dir A single string of directory.
#'
#'   * For `download_eplus()`, where to save EnergyPlus installer file.
#'     Default: `"."`.
#'   * For `install_eplus()`, the installer will always be saved into
#'     [tempdir()]. But you can use `dir` to specify the **parent** directory
#'     of EnergyPlus installation, i.e. the **parent** directory of
#'     `EnergyPlusVX-Y-0` on Windows and `EnergyPlus-X-Y-0` on Linux and macOS.
#'     If `NULL`, the default installation path will be used.
#'     See details for more information. Please note that on macOS, `dir` only
#'     works when `portable` is `TRUE`; otherwise EnergyPlus will always be
#'     installed into the default location. Default: `NULL`.
#'
#' @param force Whether to install EnergyPlus even if it has already been
#'        installed. Setting to `TRUE` if you want to install the downloaded
#'        EnergyPlus anyway. Please note that this may results in multiple
#'        EnergyPlus installations of the same version at different locations.
#'        eplusr will only use the first EnergyPlus installation. Default: `FALSE`.
#'
#' @param portable Whether to install EnergyPlus using the portable `zip` (on
#'        Windows) and `tar.gz` (on macOS and Linux) installer for EnergyPlus
#'        v8.8 and above. Default: `FALSE`.
#'
#' @param ... Other arguments to be passed to the installer. Current only one
#'        additional argument exists and is only for Linux:
#'
#'   * `dir_bin`: A path where symbolic links will be created to the software
#'     executables. The default is `/usr/local/bin` if `local` is `FALSE`
#'     and `~/.local/bin` if `local` is `TRUE`.
#'
#' @param cache Whether to install an intact official portable EnergyPlus
#'        archive into the global eplusr cache directory
#'        (`file.path(eplus_cache("dir"), "EnergyPlus-X-Y-Z")`, controlled by
#'        `EPLUSR_CACHE_DIR`). Implies `portable = TRUE` and `local = TRUE`,
#'        and cannot be combined with a non-`NULL` `dir`. When `cache = TRUE`
#'        and `force = FALSE`, installation is skipped only if that exact
#'        version is already present in the cache directory (or the target
#'        cache directory is a symbolic link or non-empty). Default: `FALSE`.
#'
#' @details
#'
#' `download_eplus()` downloads specified version of EnergyPlus from
#' [EnergyPlus GitHub Repository](https://github.com/NatLabRockies/EnergyPlus).
#'
#' `install_eplus()` tries to install EnergyPlus into the default location,
#' e.g. \verb{C:\EnergyPlusVX-Y-0} on Windows, `/usr/local/EnergyPlus-X-Y-0` on
#' Linux, and `/Applications/EnergyPlus-X-Y-0` on macOS.
#'
#' Note that installing to the default location requires administrative
#' privileges and you have to run R with administrator (or with sudo if you are
#' on Linux) to make it work if you are not in interactive mode.
#'
#' If you can't run R with administrator, it is possible to install EnergyPlus
#' to your home corresponding directory by setting `local` to `TRUE`.
#'
#' The user level EnergyPlus installation path is:
#'
#' * Windows:
#'   - `dir(Sys.getenv("LOCALAPPDATA"), "EnergyPlusVX-Y-0")` OR
#'   - \verb{C:\Users\<User>\AppData\Local\EnergyPlusVX-Y-0} if environment
#'     variable `"LOCALAPPDATA"` is not set
#' * macOS: `/Users/User/Applications/EnergyPlus-X-Y-0`
#' * Linux: `"~/.local/EnergyPlus-X-Y-0"`
#'
#' On Windows and Linux, you can also specify your custom directory using the
#' `dir` argument. Remember to change `local` to `FALSE` in order to ask for
#' administrator privileges if you do not have the write access to that
#' directory. On macOS, `dir` only works when `portable` is set to `TRUE`.
#'
#' Please note that when `local` is set to `FALSE`, no symbolic links
#' will be created, since this process requires administrative privileges.
#'
#' `uninstall_eplus()` tries to uninstall specified version of EnergyPlus
#' located by eplusr. Similar as `install_eplus()`, administrative privileges
#' may be required.
#'
#' `install_eplus()`, `download_eplus()`, and `uninstall_eplus()` honor the
#' `EPLUSR_EPLUS_VERSIONS` allowlist (see [use_eplus()]) and raise a typed error
#' (`eplusr_error_eplus_version_not_allowed`) when given a disallowed version.
#' When `force = FALSE`, `install_eplus()` checks both discovered installations
#' and the destination installation directory before downloading, so existing
#' installations at the target directory are guarded even when `EPLUSR_STRICT`
#' hides default installation paths.
#'
#' @name install_eplus
#' @return An invisible integer `0` if succeed. Moreover, some attributes will
#' also be returned:
#' * For `install_eplus()`:
#'     - `path`: the EnergyPlus installation path
#'     - `installer`: the path of downloaded EnergyPlus installer file
#' * For `download_eplus()`:
#'     - `file`: the path of downloaded EnergyPlus installer file
#'
#' @examples
#' \dontrun{
#' # download the latest version of EnergyPlus
#' download_eplus("latest", dir = tempdir())
#' # install the latest version of EnergyPlus system-wide which is the default
#' # and requires administrative privileges
#' install_eplus("latest")
#'
#' # for a specific version of EnergyPlus
#' download_eplus("8.8", dir = tempdir())
#' install_eplus("8.8")
#'
#' # force to reinstall
#' install_eplus("8.8", force = TRUE)
#'
#' # install EnergyPlus in your home directory
#' install_eplus("8.8", local = TRUE, force = TRUE)
#'
#' # custom EnergyPlus install home directory
#' install_eplus("8.8", dir = "~/MyPrograms", local = TRUE, force = TRUE)
#' }
#' @author Hongyuan Jia
#' @export
#' @importFrom checkmate assert_string
# install_eplus {{{
install_eplus <- function(
    ver = "latest",
    local = FALSE,
    dir = NULL,
    force = FALSE,
    portable = FALSE,
    ...,
    cache = FALSE
) {
    checkmate::assert_atomic_vector(ver, any.missing = FALSE, len = 1L)
    checkmate::assert_flag(local)
    checkmate::assert_flag(force)
    checkmate::assert_flag(portable)
    checkmate::assert_flag(cache)
    ver <- resolve_eplus_action_ver(ver, complete_unset = TRUE)

    if (isTRUE(cache)) {
        if (!is.null(dir)) {
            abort(
                paste0(
                    "Cannot specify `dir` when `cache = TRUE`. ",
                    "Cached installations are placed under ",
                    surround(eplus_cache_dir()),
                    " (controlled by environment variable 'EPLUSR_CACHE_DIR')."
                ),
                "invalid_install_eplus"
            )
        }
        if (!is.na(ver) && ver < "8.8") {
            abort(
                "Portable cached installation (`cache = TRUE`) is only available for EnergyPlus v8.8 and above."
            )
        }

        # Keep the final version directory component unresolved so symlinks
        # pointing to empty external directories are caught before downloading.
        target_dir <- eplus_install_target_dir(ver, cache = TRUE)
        if (!isTRUE(force)) {
            eplus_cache__guard_install_target(ver, target_dir)
        }

        local <- TRUE
        portable <- TRUE
    } else {
        target_dir <- eplus_install_target_dir(ver, local = local, dir = dir, portable = portable)

        # Check both discovered installations and the actual destination directory
        # so force = FALSE protects existing installs even when hidden by strict mode.
        if (!isTRUE(force)) {
            existing_dir <- if (is_avail_eplus(ver)) {
                eplus_config(ver)$dir
            } else if (!is.na(target_dir) && nzchar(target_dir) && is_eplus_path(target_dir)) {
                target_dir
            } else {
                NULL
            }
            if (!is.null(existing_dir)) {
                abort(paste0("It seems EnergyPlus v", ver, " has been already installed at ",
                    surround(existing_dir), ". Set `force` to `TRUE` to reinstall."
                ))
            }
        }
    }

    verbose_info(sprintf("Starting to download EnergyPlus v%s...", ver))

    dl <- download_eplus(ver, tempdir(), portable = portable)
    inst <- attr(dl, "file")

    path <- install_eplus_from_file(
        ver,
        inst,
        local = local,
        dir = dir,
        portable = portable,
        target_dir = target_dir,
        ...,
        cache = cache,
        force = force
    )

    res <- 0L
    attr(res, "path") <- path
    attr(res, "installer") <- inst

    invisible(res)
}
# }}}
# Resolve a version specifier for install/download/uninstall while enforcing
# EPLUSR_EPLUS_VERSIONS before partial-version patch completion. When the
# allowlist is unset, preserve each caller's default partial-version semantics.
# resolve_eplus_action_ver {{{
resolve_eplus_action_ver <- function(ver, all_ver = ALL_EPLUS_VER, complete_unset = TRUE) {
    check_eplus_ver_allowed(ver, strict = FALSE)
    allowed <- eplus_allowed_versions()
    if (is.null(allowed)) {
        if (isTRUE(complete_unset)) return(standardize_ver(ver))
        return(match_minor_ver(standardize_ver(ver, complete = FALSE), all_ver, "eplus"))
    }

    ver_part <- standardize_ver(ver, complete = FALSE)
    allowed_chr <- as.character(allowed)
    ver_m <- match_minor_ver(ver_part, intersect(all_ver, allowed_chr), "eplus")
    if (!is.na(ver_m)) return(ver_m)

    ver_m <- match_minor_ver(ver_part, allowed_chr, "eplus")
    if (!is.na(ver_m)) return(ver_m)

    standardize_ver(ver)
}
# }}}
# Compute the destination directory that install_eplus() and the platform
# installers write into without creating folders, so the force = FALSE guard
# and each platform installer share a single path definition.
# eplus_install_target_dir {{{
eplus_install_target_dir <- function(ver, local = FALSE, dir = NULL, portable = FALSE, cache = FALSE, os = NULL) {
    ver <- standardize_ver(ver)
    if (isTRUE(cache)) {
        # Delegate to the shared cache-target builder so parent normalization
        # never dereferences a symlink at the final EnergyPlus-<ver> component.
        return(eplus_cache__target_dir(ver, create_parent = FALSE))
    }

    use_default_os <- is.null(os)
    if (use_default_os) os <- os_type()

    if (is.null(dir) || (identical(os, "macos") && !isTRUE(portable))) {
        def <- if (use_default_os) {
            eplus_default_path(ver, local = local)
        } else {
            eplus_platform_default_path(ver, local = local, os = os, error = TRUE)
        }
        if (is.na(def) || !nzchar(def)) return(NA_character_)
        return(normalizePath(path.expand(def), mustWork = FALSE))
    }

    ver_dash <- gsub(".", "-", as.character(ver), fixed = TRUE)
    subdir <- if (identical(os, "windows")) {
        paste0("EnergyPlusV", ver_dash)
    } else {
        paste0("EnergyPlus-", ver_dash)
    }
    normalizePath(file.path(path.expand(dir), subdir), mustWork = FALSE)
}
# }}}
# Ensure the parent of a checked installation target exists and normalize the
# target path without replacing its basename (preserving symlink targets).
# resolve_install_target_dir {{{
resolve_install_target_dir <- function(dir_eplus) {
    parent <- dirname(dir_eplus)
    if (!dir.exists(parent)) dir.create(parent, recursive = TRUE)
    if (dir.exists(dir_eplus)) {
        normalizePath(dir_eplus, mustWork = TRUE)
    } else {
        file.path(normalizePath(parent, mustWork = TRUE), basename(dir_eplus))
    }
}
# }}}
# install_eplus_from_file {{{
install_eplus_from_file <- function(
    ver,
    inst,
    local = FALSE,
    dir = NULL,
    portable = FALSE,
    target_dir = NULL,
    ...,
    cache = FALSE,
    force = FALSE
) {
    checkmate::assert_flag(local)
    checkmate::assert_flag(portable)
    checkmate::assert_flag(cache)
    checkmate::assert_flag(force)
    ver <- resolve_eplus_action_ver(ver, complete_unset = TRUE)
    if (is.null(target_dir)) {
        target_dir <- eplus_install_target_dir(ver, local = local, dir = dir, portable = portable, cache = cache)
    }
    verbose_info(sprintf("Starting to install EnergyPlus v%s...", ver))

    if (!local && !portable && !cache)
        verbose_info("NOTE: Administrative privileges required during installation. ",
            "Please make sure R is running with an administrator account or equivalent.")

    if (isTRUE(cache)) {
        # Construct `<cache_root>/EnergyPlus-X-Y-Z` with only the parent normalized
        # so an existing symlink at the version directory is never followed.
        target_dir <- eplus_cache__target_dir(ver, create_parent = TRUE)
        if (!isTRUE(force)) {
            eplus_cache__guard_install_target(ver, target_dir)
        } else if (
            !eplus_cache__is_symlink(target_dir) &&
                file.exists(target_dir) &&
                !dir.exists(target_dir)
        ) {
            abort(
                paste0(
                    "Target cache path ",
                    surround(target_dir),
                    " already exists and is not a directory."
                ),
                "invalid_install_eplus"
            )
        }

        # Stage portable extraction in a sibling temporary directory under
        # `dirname(target_dir)` so identity validation completes before replacing
        # any existing cached installation and corrupt archives leave the prior
        # installation intact.
        stage_dir <- tempfile(".eplus-stage-", tmpdir = dirname(target_dir))
        eplus_cache__dir_create(stage_dir, "temporary staging directory")
        on.exit(
            if (dir.exists(stage_dir)) {
                unlink(stage_dir, recursive = TRUE, force = TRUE, expand = FALSE)
            },
            add = TRUE
        )

        res <- install_eplus_portable(ver, inst, stage_dir)
        if (!identical(as.integer(res), 0L)) {
            abort(paste0("Failed to install EnergyPlus v", ver, "."))
        }

        # Verify extracted archive completeness, IDD version identity, and
        # executable containment before committing the staged directory.
        eplus_cache__verify_staged_install(stage_dir, ver)
        eplus_cache__replace_dir(
            stage_dir,
            target_dir,
            target_is_symlink = eplus_cache__is_symlink(target_dir)
        )
        path <- normalizePath(target_dir, mustWork = TRUE)
    } else {
        res <- switch(
            os_type(),
            windows = install_eplus_win(ver,   inst, local = local, dir = dir, portable = portable, target_dir = target_dir),
            linux   = install_eplus_linux(ver, inst, local = local, dir = dir, portable = portable, target_dir = target_dir, ...),
            macos   = install_eplus_macos(ver, inst, local = local, dir = dir, portable = portable, target_dir = target_dir)
        )
        if (res != 0L) abort(paste0("Failed to install EnergyPlus v", ver, "."))
        path <- attr(res, "path")
    }

    verbose_info(sprintf("EnergyPlus v%s successfully installed into '%s'.", ver, path))

    # Add newly installed EnergyPlus to dictionary without clobbering active
    # higher-tier registrations when installing into the Tier 3 cache.
    if (isTRUE(cache)) {
        sync_eplus_discovery_state()
        ver_chr <- as.character(ver)
        higher_tiers <- c("explicit", "scoped", "dirs", "env", "option")
        keep_existing <- is_eplus_entry_source(ver_chr, higher_tiers) &&
            is_valid_eplus_install_ver(.globals$eplus[[ver_chr]]$dir, ver_chr)
        if (!keep_existing) {
            register_eplus(ver, path, source = "cache", verbose = TRUE)
        }
    } else {
        use_eplus(path)
    }

    path
}
# }}}

#' @name install_eplus
#' @export
# uninstall_eplus {{{
uninstall_eplus <- function(ver) {
    sync_eplus_discovery_state()
    check_eplus_ver_allowed(ver, strict = FALSE)
    ver <- if (is.null(eplus_allowed_versions())) {
        standardize_ver(ver)
    } else {
        standardize_ver(ver, complete = FALSE)
    }

    # Check an already-cached visible entry before eplus_config() evicts stale
    # entries so in-place upgrades still raise the explicit uninstall mismatch error.
    cached_ver <- convert_to_eplus_ver(ver, all_ver = eplus_visible_cached_versions())
    if (!is.na(cached_ver)) {
        cfg <- .globals$eplus[[as.character(cached_ver)]]
    } else {
        # stop if cannot locate EnergyPlus
        cfg <- tryCatch(eplus_config(ver), eplusr_warning_miss_eplus_config = function(w) abort(conditionMessage(w)))
    }
    dir <- cfg$dir
    ver <- cfg$version

    # Revalidate the cached directory against its actual IDD version before
    # running an uninstaller so an in-place upgrade cannot uninstall the wrong version.
    if (!is_valid_eplus_install_ver(dir, ver)) {
        rm_global_cache("eplus", ver)
        actual_ver <- if (is_eplus_path(dir)) {
            tryCatch(as.character(get_ver_from_eplus_path(dir)), error = function(e) NA_character_)
        } else {
            NA_character_
        }
        if (!is.na(actual_ver)) {
            abort(paste0(
                "Cached EnergyPlus v", ver, " directory ", surround(dir),
                " now contains EnergyPlus v", actual_ver,
                ". Refusing to uninstall; run `locate_eplus()` to refresh configuration."
            ), "eplus_ver_mismatch")
        }
        abort(paste0(
            "Cached EnergyPlus v", ver, " directory ", surround(dir),
            " is no longer a valid EnergyPlus installation."
        ), "miss_eplus_config")
    }

    verbose_info(sprintf("Start uninstalling EnergyPlus v%s...", ver))

    verbose_info("NOTE: Administrative privileges may be required during uninstallation. ",
        "Please make sure R is running with an administrator acount or equivalent.")

    res <- switch(os_type(),
        windows = uninstall_eplus_win(ver, dir),
        linux   = uninstall_eplus_linux(ver, dir),
        macos   = uninstall_eplus_macos(ver, dir)
    )

    if (res != 0L) abort(paste0("Failed to uninstall EnergyPlus v", ver, "."))

    verbose_info(sprintf("EnergyPlus v%s ('%s') has been uninstalled successfully.", ver, dir))

    # remove config
    rm_global_cache("eplus", ver)
    verbose_info(sprintf("Configuration of EnergyPlus v%s has been removed.", ver))

    attr(res, "path") <- dir

    invisible(res)
}
# }}}

#' @name install_eplus
#' @param portable Whether to download the portable version of EnergyPlus. Only
#' works for EnergyPlus v8.8 and above. Default: `FALSE`.
#' @export
# download_eplus {{{
download_eplus <- function(ver = "latest", dir, portable = FALSE) {
    checkmate::assert_flag(portable)
    # Enforce EPLUSR_EPLUS_VERSIONS before selecting a patch, evaluating `dir`,
    # or constructing the download URL.
    ver <- resolve_eplus_action_ver(ver, complete_unset = FALSE)
    url <- eplus_download_url(ver, portable = portable)

    file <- basename(url)

    dest <- normalizePath(file.path(dir, file), mustWork = FALSE)
    # set timeout option to a large number: 30 mins
    old <- options("timeout" = 60 * 30)
    dl <- download_file(url, dest)
    on.exit(options("timeout" = old), add = TRUE)

    if (dl != 0L) stop("Failed to download EnergyPlus v", ver, ".", call. = FALSE)

    verbose_info("The installer file of EnergyPlus ", paste0("v", ver), " ",
        surround(file), " has been successfully downloaded into ", dir, ".")

    attr(dl, "file") <- dest
    invisible(dl)
}
# }}}

# eplus_download_url: get EnergyPlus installer download URL {{{
eplus_download_url <- function(ver, portable = FALSE) {
    base_url <- "https://github.com/NREL/EnergyPlus/releases/download/"

    cmt <- eplus_release_commit(ver)

    if (!nrow(cmt)) {
        abort(paste0(
            "Failed to get installer data for EnergyPlus v", ver, ". ",
            "All available version are: ",
            collapse_chr(ALL_EPLUS_RELEASE_COMMIT[order(version), version]), "."
        ))
    }

    # get operating system
    os <- os_type()
    if (os == "unknown") abort("Unsupported operating system.")
    ostype <- switch(os,
        windows = "Windows", macos = "Darwin", linux = "Linux"
    )

    # get installer file extension
    if (!portable) {
        ext <- switch(os_type(), windows = "exe", macos = "dmg", linux = "sh")
    } else {
        if (numeric_version(cmt$version) < "8.8") {
            abort("Portable version of EnergyPlus is only available for v8.8 and above.")
        }
        ext <- switch(os_type(), windows = "zip", macos = "tar.gz", linux = "tar.gz")
    }

    # get architecture
    info_arch <- Sys.info()[["machine"]]
    if (info_arch %in% c("x86-64", "x86_64")) {
        arch <- "x86_64"
    } else {
        arch <- info_arch
        # stop if it is a 32-bit system for Linux
        if (arch == "i386" && os != "windows") {
            abort("EnergyPlus does not provide 32-bit version installer for macOS and Linux.")
        }
        # These releases lack i386 executables; v24.2 and v26.1 also lack ZIPs.
        if (
            arch == "i386" &&
                os == "windows" &&
                cmt$version %in% c("24.2.0", "25.1.0", "25.2.0", "26.1.0", "26.2.0") &&
                (!portable || cmt$version %in% c("24.2.0", "26.1.0"))
        ) {
            abort(paste0(
                "EnergyPlus v",
                cmt$version,
                " does not provide a Windows i386 ",
                if (portable) "portable" else "non-portable",
                " installer."
            ))
        }
    }

    # EnergyPlus v9.4 and above provide different installers for various
    # Ubuntu distribution and macOS versions and should be handled differently
    if (os == "windows" || !cmt$version %in% names(ALL_EPLUS_OSVER)) {
        # no macOS arm64 installer provided for EnergyPlus v9.4 and below.
        # Windows arm64 installers are available starting from v25.2.0.
        if (arch == "arm64" && !(os == "windows" && numeric_version(cmt$version) >= "25.2.0")) {
            verbose_info(
                "EnergyPlus does not provide v", cmt$version, " installer for ",
                if (ostype == "Darwin") "macOS" else ostype, " arm64 platform. ",
                "The x86_64 installer will be used instead."
            )
            arch <- "x86_64"
        }

        file <- sprintf("EnergyPlus-%s-%s-%s-%s.%s", cmt$version, cmt$commit, ostype, arch, ext)
        return(paste0(base_url, "v", cmt$version, "/", file))
    }

    # if arm64 installer is not provided, use the x86_64 one
    if (arch == "arm64" && is.null(ALL_EPLUS_OSVER[[cmt$version]][[os]][[arch]])) {
        verbose_info(
            "EnergyPlus does not provide v", cmt$version, " installer for ", ostype, " arm64 platform. ",
            "The x86_64 installer will be used instead."
        )
        arch <- "x86_64"
    }

    idx_osver <- NA_integer_
    osver_cur <- os_version()
    osver_cur_num <- numeric_version(osver_cur, FALSE)
    osvers_nm <- ALL_EPLUS_OSVER[[cmt$version]][[os]][[arch]]
    # Asset prefixes name the distribution, not the generic Linux platform.
    osvers <- sub("^(macOS|Ubuntu)", "", osvers_nm, ignore.case = TRUE)
    dist <- linux_dist()

    # use the latest installer if not Ubuntu
    if (os == "linux" && dist != "ubuntu") {
        idx_osver <- length(osvers)
        verbose_info(
            "Current distribution is ", dist, ". ",
            "Currently, EnergyPlus only provides installers for Ubuntu. ",
            "The latest installer for Ubuntu ", osvers[idx_osver], " will be used."
        )
    }

    if (in_verbose()) osname <- if (os == "macos") "macOS" else "Ubuntu"

    # use the latest installer if fail to get the os version
    if (is.na(idx_osver) && (is.na(osver_cur) || is.na(osver_cur_num))) {
        idx_osver <- length(osvers)

        verbose_info(
            "Failed to determine the current ", osname, " version. ",
            "The latest installer for ", osname, " ", osvers[idx_osver], " will be used."
        )
    }

    if (is.na(idx_osver)) {
        # check if the exact version is supported
        if (osver_cur %in% osvers) {
            idx_osver <- which(osvers == osver_cur)
        } else {
            osver_cur_num <- numeric_version(osver_cur, FALSE)
            osvers_num <- numeric_version(osvers)

            # if the major version is not supported, use the nearest installer
            if (!length(idx_major <- which(osver_cur_num[, 1L] == osvers_num[, 1L]))) {
                idx_osver <- which.min(abs(
                    as.numeric(osver_cur_num[, 1L]) - as.numeric(osvers_num[, 1L])
                ))

                verbose_info(
                    "EnergyPlus does not provide v", cmt$version, " installer for ", osname,  " ", osver_cur, ". ",
                    "The nearest installer for ", osname, " ", osvers[idx_osver], " will be used."
                )
            } else {
                # only minor version mismatches
                if (length(idx_major) == 1L) {
                   idx_osver <- idx_major
                # in case multiple major version matches
                } else {
                    # if no minor version, use the latest installer
                    if (is.na(osver_cur_num[, 2L])) {
                        idx_osver <- idx_major[osvers_num[idx_major] == max(osvers_num[idx_major])]
                    } else {
                        idx_osver <- idx_major[which.min(abs(
                            as.numeric(osver_cur_num[, 2L]) - as.numeric(osvers_num[idx_major][, 2L])
                        ))]
                    }
                }
                verbose_info(
                    "EnergyPlus does not provide v", cmt$version, " installer for ", osname,  " ", osver_cur, ". ",
                    "Installer for ", osname, " ", osvers[idx_major], " is available and will be used.",
                )
            }
        }
    }

    if (is.na(idx_osver)) {
        abort(paste0("Failed to determine the installer for EnergyPlus v", cmt$version, "."))
    }
    osver <- osvers_nm[idx_osver]

    file <- sprintf("EnergyPlus-%s-%s-%s-%s-%s.%s",
        cmt$version, cmt$commit, ostype, osver, arch, ext
    )
    paste0(base_url, "v", cmt$version, "/", file)
}
# }}}
# eplus_release_commit: return EnergyPlus release commit data {{{
eplus_release_commit <- function(ver) {
    ver <- standardize_ver(ver)

    ALL_EPLUS_RELEASE_COMMIT[version == as.character(ver)]
}
# }}}
# download_file: same as download.file except that it creates the target directory if necessary {{{
download_file <- function(url, dest) {
    if (file.exists(dest))
        tryCatch(unlink(dest),
            warning = function(w) {
                stop("Failed to delete the existing file ",
                    surround(dest), "before downloading.", call. = FALSE)
            }
        )

    dest_dir <- dirname(dest)

    if (!dir.exists(dest_dir))
        tryCatch(dir.create(dest_dir, recursive = TRUE), warning = function(w) stop(w, call. = FALSE))

    utils::download.file(url, dest, mode = "wb")
}
# }}}
# install_eplus_win {{{
install_eplus_win <- function(ver, exec, local = FALSE, dir = NULL, portable = FALSE, target_dir = NULL) {
    ver <- standardize_ver(ver)
    if (is.null(target_dir) || is.na(target_dir)) {
        target_dir <- eplus_install_target_dir(ver, local = local, dir = dir, portable = portable, os = "windows")
    }
    dir <- resolve_install_target_dir(target_dir)

    if (isTRUE(portable)) {
        # install using the portable version
        res <- install_eplus_portable(ver, exec, dir)
    } else {
        if (ver >= "9.2") {
            res <- install_eplus_qt(ver, exec, dir, local = local)
        } else {
            res <- system(sprintf("%s /S /D=%s", exec, dir))
        }
        attr(res, "path") <- dir
    }
    res
}
# }}}
# get_win_user_path {{{
get_win_user_path <- function(error = FALSE) {
    appdata <- Sys.getenv("LOCALAPPDATA", "")
    if (appdata != "") return(normalizePath(appdata))

    # get the current user name
    user <- Sys.getenv("USERNAME", "")
    if (user == "") {
        userp <- Sys.getenv("USERPROFILE", "")
        if (userp != "") {
            user <- basename(userp)
        } else if (Sys.which("whoami") == "") {
            whoami <- processx::run("whoami", error_on_status = FALSE)
            if (whoami$status != 0L) {
                if (!error) return("")

                abort("Cannot get the user-level install path because it failed to get current logged user name.")
            }

            user <- gsub("\r\n", "", basename(whoami$stdout), fixed = TRUE)
        }
    }

    normalizePath(file.path("C:/Users", user, "AppData/Local"))
}
# }}}
# sudo_on_mac {{{
sudo_on_mac <- function(cmd) {
    if (interactive()) {
        # see: https://stackoverflow.com/questions/1517183/is-there-any-graphical-sudo-for-mac-os-x
        system(sprintf("osascript -e 'do shell script \"%s\" with administrator privileges'", cmd))
    } else {
        system(sprintf("sudo %s", cmd))
    }
}
# }}}
# macos_mount_dmg {{{
macos_mount_dmg <- function(exec, no_ext) {
    res <- system(sprintf("hdiutil mount %s", shQuote(exec)))
    attr(res, "mount_dir") <- file.path("/Volumes", no_ext)
    res
}
# }}}
# macos_unmount_dmg {{{
macos_unmount_dmg <- function(mount_dir) {
    system(sprintf("hdiutil unmount %s", shQuote(mount_dir)))
}
# }}}
# macos_qt_installer_exec {{{
macos_qt_installer_exec <- function(mount_dir, no_ext) {
    mount_dir <- normalizePath(mount_dir, mustWork = TRUE)

    app_dirs <- list.files(mount_dir, pattern = "\\.app$", full.names = TRUE)
    app_dirs <- unique(c(file.path(mount_dir, paste0(no_ext, ".app")), app_dirs))
    app_dirs <- app_dirs[dir.exists(app_dirs)]

    for (app_dir in app_dirs) {
        exec_dir <- file.path(app_dir, "Contents", "MacOS")
        if (!dir.exists(exec_dir)) next

        app_exec <- file.path(exec_dir, tools::file_path_sans_ext(basename(app_dir)))
        execs <- unique(c(app_exec, list.files(exec_dir, full.names = TRUE)))
        execs <- execs[file.exists(execs)]
        info <- file.info(execs)
        execs <- execs[!is.na(info$isdir) & !info$isdir & file.access(execs, 1L) == 0L]

        if (length(execs)) return(normalizePath(execs[[1L]], mustWork = TRUE))
    }

    root_exec <- unique(c(file.path(mount_dir, no_ext), list.files(mount_dir, full.names = TRUE)))
    root_exec <- root_exec[file.exists(root_exec)]
    info <- file.info(root_exec)
    root_exec <- root_exec[!is.na(info$isdir) & !info$isdir & file.access(root_exec, 1L) == 0L]

    if (length(root_exec)) return(normalizePath(root_exec[[1L]], mustWork = TRUE))

    abort("Failed to locate the EnergyPlus QtIFW installer executable in mounted disk image '", mount_dir, "'.")
}
# }}}
# install_eplus_macos {{{
install_eplus_macos <- function(ver, exec, local = FALSE, dir = NULL, portable = FALSE, target_dir = NULL) {
    ver <- standardize_ver(ver)
    no_ext <- tools::file_path_sans_ext(basename(exec))
    dir_eplus <- if (is.null(target_dir) || is.na(target_dir)) {
        eplus_install_target_dir(ver, local = local, dir = dir, portable = portable, os = "macos")
    } else {
        target_dir
    }

    if (isTRUE(portable)) {
        if (!dir.exists(dir_eplus)) dir.create(dir_eplus, recursive = TRUE)
        dir <- normalizePath(dir_eplus, mustWork = TRUE)

        # install using the portable version
        res <- install_eplus_portable(ver, exec, dir)
    } else {
        # mount
        res <- macos_mount_dmg(exec, no_ext)
        if (res != 0L) return(res)

        mount_dir <- attr(res, "mount_dir")
        on.exit(macos_unmount_dmg(mount_dir), add = TRUE)

        if (ver < "9.1") {
            pkg <- file.path(mount_dir, paste0(no_ext, ".pkg"))
            if (local) {
                res <- system(sprintf("installer -pkg %s -target CurrentUserHomeDirectory", shQuote(pkg)))
            } else {
                res <- sudo_on_mac(sprintf("installer -pkg %s -target LocalSystem", shQuote(pkg)))
            }
            attr(res, "path") <- dir_eplus
        } else {
            qt_exec <- macos_qt_installer_exec(mount_dir, no_ext)
            res <- install_eplus_qt(ver, qt_exec, dir_eplus, local = local)
            attr(res, "path") <- dir_eplus
        }
    }
    res
}
# }}}
# install_eplus_linux {{{
#' @importFrom checkmate assert_string
install_eplus_linux <- function(ver, exec, local = FALSE, dir = NULL, dir_bin = NULL, portable = FALSE, target_dir = NULL) {
    ver <- standardize_ver(ver)
    if (is.null(target_dir) || is.na(target_dir)) {
        target_dir <- eplus_install_target_dir(ver, local = local, dir = dir, portable = portable, os = "linux")
    }
    if (is.null(dir_bin)) {
        dir_bin <- if (local) "~/.local/bin" else "/usr/local/bin"
    }

    assert_string(dir_bin)
    dir_eplus <- resolve_install_target_dir(target_dir)
    dir <- normalizePath(dirname(dir_eplus), mustWork = TRUE)
    if (!dir.exists(dir_bin)) dir.create(dir_bin, recursive = TRUE)
    dir_bin <- normalizePath(dir_bin, mustWork = TRUE)

    if (isTRUE(portable)) {
        # install using the portable version
        res <- install_eplus_portable(ver, exec, dir_eplus)
    } else {
        # EnergyPlus installation are broken since 9.1.0, which extract all files
        # directly into `/usr/local.
        # see https://github.com/NREL/EnergyPlus/issues/7256
        if (ver == "9.1") {
            if (Sys.which("sed") != "") {
                # copy the original installer
                temp_exec <- file.path(tempdir(), paste0("patched-", basename(exec)))
                flag <- file.copy(exec, temp_exec, overwrite = TRUE, copy.date = TRUE)
                if (!flag) {
                    abort(paste0(
                        "Failed to create a temporary copy of EnergyPlus installer '",
                        dir, "' at temporary directory '", tempdir(), "'."
                    ))
                }
                patch_eplus_linux_sh(ver, temp_exec)
                exec <- temp_exec
            } else {
                inform("There is a known issue in EnergyPlus installation for v9.1.0 which ",
                    "fails to extract files into correct directory ('", dir_eplus, "'). ",
                    "eplusr uses 'sed' to fix the issue before running the installation, ",
                    "but 'sed' is not found on current system. ",
                    "Please remember to manually move corresponding files ",
                    "from '", dir, "' to '", dir_eplus, "' in order to make sure ",
                    "eplusr can locate EnergyPlus v", ver, "correctly.",
                    "For more information, please see https://github.com/NREL/EnergyPlus/issues/7256",
                    class = "install_known_issue"
                )
            }
        }

        # EnergyPlus v9.3 and above provide a QtIFW based installer for Linux
        system(sprintf('chmod +x %s', exec))
        # installers for EnergyPlus v9.2 and above should provide the full path
        # of EnergyPlus install directory
        if (ver >= "9.2") dir <- dir_eplus
        if (local) {
            res <- system(sprintf('echo "y\n%s\n%s" | %s', dir, dir_bin, exec))
            res <- res + system(sprintf('chmod -R a+w %s', dir_eplus))
        } else {
            res <- system(sprintf('echo "y\n%s\n%s" | sudo %s', dir, dir_bin, exec))
            res <- res + system(sprintf('sudo chmod -R a+w %s', dir_eplus))
        }
        attr(res, "path") <- dir_eplus
    }

    res
}
# }}}
# patch_eplus_linux_sh {{{
patch_eplus_linux_sh <- function(ver, exec) {
    if (ver == "9.1") {
        system(sprintf("sed -i '%is/%s/%s/' %s",
            77,
            "\\${install_directory}",
            "\\${install_directory}\\/\\${package_name}",
            exec
        ))
        system(sprintf("sed -i '%is/%s/%s/' %s",
            79,
            "\\${install_directory}",
            "\\${install_directory}\\/\\${package_name}",
            exec
        ))
        system(sprintf("sed -i '%is/%s/%s/' %s",
            116,
            "ParametricPreProcessor",
            "ParametricPreprocessor",
            exec
        ))
    }
}
# }}}
# install_eplus_qt {{{
install_eplus_qt <- function(ver, exec, dir, local = FALSE, verbose = FALSE) {
    ver <- standardize_ver(ver)
    # create a tempfile of QTIFW control script
    ctrl <- tempfile(fileext = ".qs")
    # NOTE: shoud escape slash twice here
    if (is_windows()) dir <- gsub("\\", "\\\\", dir, fixed = TRUE)
    write_lines(file = ctrl, x = paste0("
        function Controller() {
            installer.installationFinished.connect(function() {
                gui.clickButton(buttons.NextButton);
            })
            installer.uninstallationFinished.connect(function() {
                gui.clickButton(buttons.NextButton);
            })

            gui.setSilent(true);
        };

        Controller.prototype.IntroductionPageCallback = function() {
            gui.clickButton(buttons.NextButton);
        };

        Controller.prototype.TargetDirectoryPageCallback = function() {
            var page = gui.pageWidgetByObjectName('TargetDirectoryPage');
            page.TargetDirectoryLineEdit.setText(\"", dir, "\");
            gui.clickButton(buttons.NextButton, 1000);
        };

        Controller.prototype.ComponentSelectionPageCallback = function() {
        ",
        if (local) {
            "gui.currentPageWidget().deselectComponent(\"Symlinks\");"
        },
        "
            gui.clickButton(buttons.NextButton, 1000);
        };

        Controller.prototype.LicenseAgreementPageCallback = function() {
        ",
        if (ver < "9.6") {
        "
            gui.currentPageWidget().AcceptLicenseRadioButton.setChecked(true);
        "
        # Fix action of license acceptance
        # see: https://github.com/NREL/EnergyPlus/issues/9174
        } else {
        '
            gui.currentPageWidget().AcceptLicenseCheckBox.setChecked(true);
        '
        },
        "
            gui.clickButton(buttons.NextButton, 1000);
        };

        Controller.prototype.StartMenuDirectoryPageCallback = function() {
            gui.clickButton(buttons.NextButton);
        };

        Controller.prototype.ReadyForInstallationPageCallback = function() {
            gui.clickButton(buttons.CommitButton);
        };

        Controller.prototype.PerformInstallationPageCallback = function()
        {
            gui.clickButton(buttons.CommitButton);
        };

        Controller.prototype.FinishedPageCallback = function() {
            gui.clickButton(buttons.FinishButton);
        };
    ", collapse = "\n"))
    res <- system(paste(shQuote(exec), if (verbose) "--verbose" else NULL, "--script", shQuote(ctrl)))
    # sometimes QtIFW returns 1 if success for EnergyPlus v9.5 installer
    if (res == 1L) res <- res - 1L
    res
}
# }}}
# install_eplus_portable {{{
install_eplus_portable <- function(ver, file, dir) {
    ver <- standardize_ver(ver)
    file <- normalizePath(file, mustWork = TRUE)
    if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
    ext <- tolower(tools::file_ext(file))

    # It is possible that unzip fails due to very long path on Windows So first
    # unzip it in R's temporary directory and then move the extracted files to
    # the target directory
    if (is_windows()) {
        tmpdir <- tempfile("epinst-")
    } else {
        tmpdir <- tempfile(tmpdir = dirname(dir))
    }
    dir.create(tmpdir)
    on.exit(unlink(tmpdir, recursive = TRUE, force = TRUE, expand = FALSE), add = TRUE)

    if (ext == "zip") {
        # Escalate unzip warnings (e.g., CRC/deflate or truncation errors) so a
        # damaged archive cannot partially extract and overwrite a valid install.
        withCallingHandlers(
            utils::unzip(file, overwrite = TRUE, exdir = tmpdir),
            warning = function(w) {
                abort(
                    paste0(
                        "Failed to extract EnergyPlus v", ver, " portable archive ",
                        surround(file), ": ", conditionMessage(w)
                    ),
                    "invalid_install_eplus"
                )
            }
        )
        res <- 0L
    } else if (ext == "gz" && tolower(tools::file_ext(tools::file_path_sans_ext(file))) == "tar") {
        res <- utils::untar(file, exdir = tmpdir)
        if (res != 0L) return(res)
    } else {
        abort("Unsupported portable EnergyPlus installer file format.")
    }

    epdir <- list.files(tmpdir, full.names = TRUE)
    if (!(length(epdir) == 1L && dir.exists(epdir))) epdir <- tmpdir

    # file.rename only works if dest does not exist or is empty
    files <- list.files(epdir, all.files = TRUE, full.names = TRUE, no.. = TRUE)
    if (!length(files)) {
        res <- 1L
        attr(res, "path") <- dir
        return(res)
    }
    if (length(list.files(dir, all.files = TRUE, no.. = TRUE)) == 0L) {
        res <- suppressWarnings(file.rename(files, file.path(dir, basename(files))))
        # file.rename can fail across filesystems or drives; copy failed entries
        # into the existing target parent directory `dir` so `recursive = TRUE`
        # preserves subdirectories cleanly.
        if (!all(res)) {
            res[!res] <- file.copy(
                files[!res], dir,
                overwrite = TRUE, recursive = TRUE, copy.mode = TRUE, copy.date = TRUE
            )
        }
    } else {
        res <- file.copy(
            files, dir,
            overwrite = TRUE, recursive = TRUE, copy.mode = TRUE, copy.date = TRUE
        )
    }

    res <- as.integer(!all(res))
    attr(res, "path") <- dir
    res
}
# }}}
# uninstall_eplus_win {{{
uninstall_eplus_win <- function(ver, dir) {
    ver <- standardize_ver(ver)

    if (ver >= "9.2") {
        if (file.exists(uninstall_eplus_qt_path(dir))) {
            return(uninstall_eplus_qt(ver, dir))
        }
    } else {
        uninstaller <- normalizePath(file.path(dir, "Uninstall.exe"), mustWork = FALSE)
        if (file.exists(uninstaller)) {
            inform(paste("The uninstaller will pop up a message box asking",
                "whether to remove files copied to the system directory during installation.",
                "Please make your choice."
            ), class = "uninstall_note")
            return(system(paste(shQuote(uninstaller), "/S")))
        }
    }

    uninstall_eplus_portable(ver, dir)
}
# }}}
# uninstall_eplus_macos {{{
uninstall_eplus_macos <- function(ver, dir) {
    ver <- standardize_ver(ver)

    if (ver >= "9.1" && file.exists(uninstall_eplus_qt_path(dir))) {
        return(uninstall_eplus_qt(ver, dir))
    }

    uninstall_eplus_portable(ver, dir)
}
# }}}
# uninstall_eplus_qt_path {{{
uninstall_eplus_qt_path <- function(dir) {
    exe <- switch(os_type(),
        windows = "maintenancetool.exe",
        macos   = "maintenancetool.app/Contents/MacOS/maintenancetool",
        linux   = "maintenancetool"
    )

    normalizePath(file.path(dir, exe), mustWork = FALSE)
}
# }}}
# uninstall_eplus_qt {{{
uninstall_eplus_qt <- function(ver, dir) {
    ver <- standardize_ver(ver)

    uninstaller <- uninstall_eplus_qt_path(dir)
    if (!file.exists(uninstaller)) {
        abort(sprintf(
            "Failed to locate '%s' under EnergyPlus installation directory '%s'.",
            basename(uninstaller), dir)
        )
    }
    install_eplus_qt(ver, uninstaller, dir)
}
# }}}
# uninstall_eplus_linux {{{
uninstall_eplus_linux <- function(ver, dir, force = FALSE) {
    ver <- standardize_ver(ver)
    uninstaller <- normalizePath(file.path(dir, "uninstall.sh"), mustWork = FALSE)
    if (!file.exists(uninstaller)) {
        if (force) {
            warn(sprintf(paste0(
                "Failed to locate 'uninstall.sh' under EnergyPlus installation directory '%s'. ",
                "Symbolic links will NOT be removed"
            ), dir))
        }
        return(uninstall_eplus_portable(ver, dir))
    }

    if (!utils::file_test("-x", uninstaller)) {
        res <- system(sprintf("sudo chmod +x %s", shQuote(uninstaller)))
        if (res != 0L) return(res)
    }

    verbose_info(sprintf("Removing symbolic links for EnergyPlus v%s.", ver))
    res <- system(sprintf("sudo bash %s", shQuote(uninstaller)))
    if (res != 0L) return(res)

    verbose_info(sprintf("Removing installation directory of EnergyPlus v%s.", ver))
    system(sprintf("sudo rm -rf %s", shQuote(dir)))
}
# }}}
# uninstall_eplus_portable {{{
uninstall_eplus_portable <- function(ver, dir) {
    if (is_windows()) {
        unlink(dir, recursive = TRUE, force = TRUE)
    } else {
        # test if EnergyPlus directory is accessible for current user
        if (identical(unname(try(file.access(dir, 2L), silent = TRUE)), 0L)) {
            unlink(dir, recursive = TRUE, force = TRUE)
        } else {
            if (is_macos()) {
                sudo_on_mac(sprintf("rm -rf %s", shQuote(dir)))
            } else {
                system(sprintf("sudo rm -rf %s", shQuote(dir)))
            }
        }
    }
}
# }}}

#' Configure which version of EnergyPlus to use
#'
#' @param eplus An acceptable EnergyPlus version or an EnergyPlus installation
#'        path.
#' @param ver An acceptable EnergyPlus version.
#' @param dirs A character vector of extra locations to search for EnergyPlus
#'        installations. Each entry can be either an EnergyPlus installation
#'        directory, or a parent directory that contains installations using
#'        standard EnergyPlus directory names. Default: `NULL`.
#'
#' @details
#'
#' `use_eplus()` adds an EnergyPlus version into the EnergyPlus version cache in
#' eplusr. That cache will be used to get corresponding [Idd] object when
#' parsing IDF files and call corresponding EnergyPlus to run models.
#'
#' `eplus_config()` returns a list of configure data of specified version of
#' EnergyPlus. If no data is cached yet, eplusr will try to locate that version
#' using the 4-tier discovery precedence below. If still no data is found, an
#' empty list will be returned with a warning.
#'
#' `avail_eplus()` returns all versions of available EnergyPlus. The first call
#' (or after discovery environment variables / options change) locates
#' EnergyPlus installations using the same 4-tier precedence.
#'
#' `locate_eplus()` searches EnergyPlus installations across the configured
#' locations and any extra `dirs`, preserving already-registered explicit paths,
#' and returns versions of EnergyPlus it finds.
#'
#' `is_avail_eplus()` checks if the specified version of EnergyPlus is
#' available or not.
#'
#' ## Discovery Precedence and Environment Variables
#'
#' EnergyPlus discovery follows a strict 4-tier precedence (highest to lowest)
#' to break ties between installations of the same version, while partial
#' version requests (e.g., `"9.0"`) always select the highest available patch:
#'
#' 1. **Explicit path**: an installation path passed directly to `use_eplus()`
#'    (or already registered via `use_eplus(path)`), and explicit `dirs` passed
#'    to `locate_eplus(dirs = ...)`.
#' 2. **Environment variable and R option**: directories in environment variable
#'    `EPLUSR_EPLUS_DIRS` (searched first) followed by
#'    `options(eplusr.eplus_dirs = ...)`. Multiple paths in a single string are
#'    split by `.Platform$path.sep` (`:` on Unix, `;` on Windows).
#' 3. **Global portable cache**: `file.path(cache_root, "eplus")`, where
#'    `cache_root` is `EPLUSR_CACHE_DIR` when set or
#'    `tools::R_user_dir("eplusr", "cache")` otherwise.
#' 4. **User and system default install paths**: standard user-level and
#'    system-level EnergyPlus locations. This tier is skipped when strict mode
#'    is enabled.
#'
#' The following environment variables control discovery and are inherited
#' automatically by child R processes (such as `callr` / `crew` workers);
#' prefer absolute paths for cross-process configuration:
#'
#' * `EPLUSR_EPLUS_DIRS`: Extra EnergyPlus search directories separated by
#'   `.Platform$path.sep`, searched ahead of `options(eplusr.eplus_dirs)`.
#' * `EPLUSR_CACHE_DIR`: Overrides the default cache root directory
#'   `tools::R_user_dir("eplusr", "cache")`. EnergyPlus cache installations are
#'   searched under `file.path(cache_root, "eplus")`.
#' * `EPLUSR_STRICT`: Set to a truthy value (`"true"`, `"1"`, or `"yes"`,
#'   case-insensitive) to enable strict mode, forbidding fallback to user and
#'   system default EnergyPlus installation paths. Only explicit paths,
#'   `EPLUSR_EPLUS_DIRS`, `options(eplusr.eplus_dirs)`, and the global cache
#'   are searched.
#' * `EPLUSR_EPLUS_VERSIONS`: Comma-separated exact EnergyPlus version
#'   allowlist (e.g., `"24.2.0,25.1.0"`). When set, requesting a version
#'   outside the allowlist via `use_eplus()` or `eplus_config()` raises a typed
#'   error (`eplusr_error_eplus_version_not_allowed`) even if installed on the
#'   system; `avail_eplus()` and `locate_eplus()` only report allowed versions,
#'   and `is_avail_eplus()` returns `FALSE` for disallowed versions.
#'
#' @return
#' * For `use_eplus()` and `eplus_config()`, an (invisible for
#'   `use_eplus()`) list of three contains EnergyPlus version, directory and
#'   EnergyPlus executable.
#' * For `avail_eplus()`, a [numeric_version][base::numeric_version()] vector or `NULL` if no
#'   available EnergyPlus is found;
#' * For `is_avail_eplus()`, a scalar logical vector.
#'
#' @rdname use_eplus
#' @examples
#' \dontrun{
#' # add specific version of EnergyPlus
#' use_eplus("8.9")
#' use_eplus("8.8.0")
#'
#' # get configure data of specific EnergyPlus version if avaiable
#' eplus_config("8.6")
#' }
#'
#' # get all versions of avaiable EnergyPlus
#' avail_eplus()
#'
#' # check if specific version of EnergyPlus is available
#' is_avail_eplus("8.5")
#' is_avail_eplus("8.8")
#'
#' @seealso [download_eplus()] and [install_eplus()] for downloading and
#' installing EnergyPlus
#'
#' @export
# use_eplus {{{
#' @importFrom checkmate assert_vector
use_eplus <- function(eplus) {
    assert_vector(eplus, len = 1L)
    sync_eplus_discovery_state()

    ver <- convert_to_eplus_ver(eplus, strict = TRUE, all_ver = eplus_known_versions(), max = FALSE)[[1L]]
    # if eplus is a version, try to locate it
    if (!anyNA(ver)) {
        ver <- filter_eplus_allowed_ver(ver, requested = eplus)
        ori_ver <- if (length(ver) == 1L) ver else unique(ver[, 1:2])
        found <- find_eplus_install(ver)
        if (is.null(found)) {
            msg <- NULL
            if (length(ver) > 1L) {
                msg <- paste0("Multiple possible versions found for EnergyPlus v", ori_ver, ": ",
                    collapse_chr(paste0("v", ver)), ".\n")
            }

            cands <- eplus_candidate_entries(ver)$paths
            if (eplus_is_strict()) {
                fail <- if (length(cands)) {
                    paste0(
                        "Cannot locate EnergyPlus v", ori_ver,
                        " in strict mode ('EPLUSR_STRICT' is enabled; user and system default ",
                        "installation paths are skipped). Searched: ",
                        paste0(surround(cands), collapse = ", "), "."
                    )
                } else {
                    paste0(
                        "Cannot locate EnergyPlus v", ori_ver,
                        " in strict mode ('EPLUSR_STRICT' is enabled; user and system default ",
                        "installation paths are skipped, and no candidate directories exist in ",
                        "'EPLUSR_EPLUS_DIRS', option 'eplusr.eplus_dirs', or cache directory ",
                        surround(eplus_cache_dir()), ")."
                    )
                }
            } else {
                fail <- paste0("Cannot locate EnergyPlus v", ori_ver, " at default ",
                    "installation path, cache directory, or extra paths from ",
                    "'EPLUSR_EPLUS_DIRS' / option 'eplusr.eplus_dirs': ",
                    surround(cands), collapse = "\n")
            }
            abort(paste0(msg, fail, "\nPlease specify explicitly the path of EnergyPlus installation."), "locate_eplus")
        }

        ver <- found$version
        eplus_dir <- found$dir
        source <- found$source
    } else if (is_eplus_path(eplus)) {
        ver <- get_ver_from_eplus_path(eplus)
        filter_eplus_allowed_ver(ver, requested = ver)
        eplus_dir <- eplus
        source <- "explicit"
    } else {
        # Ensure exact/partial versions absent from ALL_EPLUS_VER raise the
        # same typed allowlist error as eplus_config() when disallowed.
        check_eplus_ver_allowed(eplus, strict = TRUE)
        abort("`eplus` should be either a valid EnergyPlus version or an EnergyPlus installation path.")
    }

    res <- register_eplus(ver, eplus_dir, source = source, verbose = TRUE)
    invisible(res)
}
# }}}
# eplus_exe_name {{{
# Return the actual EnergyPlus executable filename in `dir`, honoring both
# lowercase and capitalized variants on case-sensitive filesystems.
eplus_exe_name <- function(dir) {
    cands <- paste0(c("energyplus", "EnergyPlus"), if (is_windows()) ".exe" else "")
    hit <- cands[file.exists(file.path(dir, cands))]
    if (length(hit)) hit[[1L]] else cands[[1L]]
}
# }}}

#' @rdname use_eplus
#' @export
# eplus_config {{{
eplus_config <- function(ver) {
    assert_vector(ver, len = 1L)
    sync_eplus_discovery_state()

    check_eplus_ver_allowed(ver, strict = FALSE)

    cached_vers <- eplus_visible_cached_versions()
    ver_m <- convert_to_eplus_ver(ver, all_ver = cached_vers)

    # Revalidate cached match against on-disk IDD identity so deleted,
    # stripped, or in-place upgraded directories are evicted before returning
    # or dispatching (while preserving updater-only directories separately).
    while (!is.na(ver_m)) {
        ver_m_chr <- as.character(ver_m)
        if (is_valid_eplus_install_ver(.globals$eplus[[ver_m_chr]]$dir, ver_m_chr)) {
            break
        }
        is_scoped <- is_eplus_entry_source(ver_m_chr, "scoped")
        bad_dir <- .globals$eplus[[ver_m_chr]]$dir
        evict_eplus_entry(ver_m_chr, preserve_updater = !is_scoped)
        if (is_scoped) {
            abort(paste0(
                "Scoped EnergyPlus v", ver_m_chr, " installation directory ",
                surround(bad_dir), " is no longer a valid installation."
            ), "miss_eplus_config")
        }
        cached_vers <- eplus_visible_cached_versions()
        ver_m <- convert_to_eplus_ver(ver, all_ver = cached_vers)
    }

    # Keep warm-cache lookups consistent with fresh use_eplus() discovery:
    # scoped entries stay pinned, explicit entries only probe for higher
    # allowed patches on partial requests, and automatic entries recheck
    # candidate precedence so higher-priority roots or higher patches win.
    if (!is.na(ver_m) && !is_eplus_entry_source(as.character(ver_m), "scoped")) {
        ver_m_chr <- as.character(ver_m)
        ver_cands <- convert_to_eplus_ver(ver, strict = FALSE, all_ver = eplus_known_versions(), max = FALSE)[[1L]]
        if (!anyNA(ver_cands)) {
            allowed <- eplus_allowed_versions()
            if (!is.null(allowed)) {
                ver_cands <- ver_cands[as.character(ver_cands) %chin% as.character(allowed)]
            }
            if (is_eplus_entry_source(ver_m_chr, "explicit")) {
                higher <- ver_cands[ver_cands > ver_m]
                if (length(higher)) {
                    found_higher <- find_eplus_install(higher)
                    if (!is.null(found_higher)) {
                        register_eplus(found_higher$version, found_higher$dir, source = found_higher$source, verbose = FALSE)
                        ver_m <- found_higher$version
                    }
                }
            } else if (length(ver_cands)) {
                found <- find_eplus_install(ver_cands)
                if (!is.null(found)) {
                    if (found$version != ver_m ||
                        !identical(normalizePath(found$dir), .globals$eplus[[ver_m_chr]]$dir)) {
                        register_eplus(found$version, found$dir, source = found$source, verbose = FALSE)
                        ver_m <- found$version
                    }
                } else {
                    evict_eplus_entry(ver_m_chr, preserve_updater = FALSE)
                    ver_m <- numeric_version(NA_character_, strict = FALSE)
                }
            }
        }
    }

    if (is.na(ver_m)) {
        suppressMessages(tryCatch(
            use_eplus(ver),
            eplusr_error_eplus_version_not_allowed = function(e) stop(e),
            eplusr_error_invalid_eplus_versions = function(e) stop(e),
            error = function(e) NULL
        ))
        cached_vers <- eplus_visible_cached_versions()
        ver_m <- convert_to_eplus_ver(ver, all_ver = cached_vers)
    }

    if (is.na(ver_m)) {
        warn(paste0("Failed to find configuration data of EnergyPlus v", standardize_ver(ver)), "miss_eplus_config")
        return(list())
    }

    .globals$eplus[[as.character(ver_m)]]
}
# }}}

#' @rdname use_eplus
#' @export
# avail_eplus {{{
avail_eplus <- function() {
    sync_eplus_discovery_state()
    if (!isTRUE(.globals$eplus_scanned)) locate_eplus()
    eplus_versions()
}
# }}}

# eplus_versions {{{
eplus_versions <- function() {
    res <- eplus_visible_cached_versions()
    if (!length(res)) return(NULL)
    sort(numeric_version(res))
}
# }}}

#' @rdname use_eplus
#' @export
# is_avail_eplus {{{
is_avail_eplus <- function(ver) {
    tryCatch(
        length(suppressWarnings(eplus_config(ver))) > 0L,
        eplusr_error_eplus_version_not_allowed = function(e) FALSE
    )
}
# }}}

#' @rdname use_eplus
#' @export
# locate_eplus {{{
locate_eplus <- function(dirs = NULL) {
    sync_eplus_discovery_state()

    # Drop all prior automatic registrations before rescanning so installations
    # that are no longer reachable through the current candidate set (e.g.,
    # after removing a symlink) are not retained; preserve valid explicit and
    # scoped registrations while archiving stripped updater-only explicit dirs.
    existing_vers <- names(.globals$eplus)
    for (ver in existing_vers) {
        if (is_eplus_entry_source(ver, c("explicit", "scoped"))) {
            if (!is_valid_eplus_install_ver(.globals$eplus[[ver]]$dir, ver)) {
                evict_eplus_entry(ver, preserve_updater = TRUE)
            }
        } else {
            rm_global_cache("eplus", ver)
        }
    }
    for (ver in names(.globals$eplus_updater)) {
        u <- .globals$eplus_updater[[ver]]
        keep <- is.list(u) &&
            is.character(u$source) &&
            length(u$source) == 1L &&
            u$source %chin% c("explicit", "scoped") &&
            is_valid_eplus_updater_dir(u$dir, ver)
        if (!keep) .globals$eplus_updater[[ver]] <- NULL
    }

    allowed <- eplus_allowed_versions()
    vers_scan <- if (is.null(allowed)) {
        rev(ALL_EPLUS_RELEASE_COMMIT$version)
    } else {
        as.character(sort(allowed, decreasing = TRUE))
    }

    for (ver in vers_scan) {
        if (is_eplus_entry_source(ver, c("explicit", "scoped"))) {
            next
        }

        found <- find_eplus_install(ver, dirs = dirs, default = TRUE)
        if (!is.null(found)) {
            register_eplus(found$version, found$dir, source = found$source, verbose = FALSE)
        }
    }

    .globals$eplus_scanned <- TRUE
    eplus_versions()
}
# }}}
# Resolve the eplusr cache root directory, honoring EPLUSR_CACHE_DIR ahead of
# tools::R_user_dir("eplusr", "cache").
# eplusr_cache_dir {{{
eplusr_cache_dir <- function() {
    dir <- trimws(Sys.getenv("EPLUSR_CACHE_DIR", ""))
    if (nzchar(dir)) {
        path.expand(dir)
    } else {
        tools::R_user_dir("eplusr", "cache")
    }
}
# }}}
# Return the global portable EnergyPlus installation cache directory (Tier 3).
# eplus_cache_dir {{{
eplus_cache_dir <- function() {
    root <- normalizePath(eplusr_cache_dir(), mustWork = FALSE)
    eplus_cache__path_join(root, "eplus")
}
# }}}
# Return TRUE when strict discovery mode (EPLUSR_STRICT) is enabled, skipping
# user and system default installation paths (Tier 4).
# eplus_is_strict {{{
eplus_is_strict <- function() {
    tolower(trimws(Sys.getenv("EPLUSR_STRICT", ""))) %chin% c("true", "1", "yes")
}
# }}}
# Parse and validate the EPLUSR_EPLUS_VERSIONS comma-separated exact version
# allowlist, returning NULL when unset or a numeric_version vector when active.
# eplus_allowed_versions {{{
eplus_allowed_versions <- function() {
    raw <- trimws(Sys.getenv("EPLUSR_EPLUS_VERSIONS", ""))
    if (!nzchar(raw)) return(NULL)

    tokens <- trimws(strsplit(raw, ",", fixed = TRUE)[[1L]])
    tokens <- tokens[nzchar(tokens)]
    if (!length(tokens)) {
        abort(paste0(
            "Environment variable 'EPLUSR_EPLUS_VERSIONS' is set but contains no valid versions. ",
            "Expected comma-separated exact 'major.minor.patch' versions (e.g., \"24.2.0,25.1.0\")."
        ), "invalid_eplus_versions")
    }

    bad <- !grepl("^[0-9]+\\.[0-9]+\\.[0-9]+$", tokens)
    if (any(bad)) {
        abort(paste0(
            "Invalid version(s) in environment variable 'EPLUSR_EPLUS_VERSIONS': ",
            collapse_chr(tokens[bad]), ". ",
            "Expected comma-separated exact 'major.minor.patch' versions (e.g., \"24.2.0,25.1.0\")."
        ), "invalid_eplus_versions")
    }

    numeric_version(unique(as.character(numeric_version(tokens))))
}
# }}}
# Return all known EnergyPlus version strings across built-in releases, cached
# entries, and any custom exact versions declared in EPLUSR_EPLUS_VERSIONS.
# eplus_known_versions {{{
eplus_known_versions <- function() {
    allowed <- eplus_allowed_versions()
    if (is.null(allowed)) {
        c(ALL_EPLUS_VER, names(.globals$eplus))
    } else {
        unique(c(ALL_EPLUS_VER, names(.globals$eplus), as.character(allowed)))
    }
}
# }}}
# Return cached EnergyPlus version strings visible under EPLUSR_EPLUS_VERSIONS.
# eplus_visible_cached_versions {{{
eplus_visible_cached_versions <- function() {
    res <- names(.globals$eplus)
    allowed <- eplus_allowed_versions()
    if (!is.null(allowed)) {
        res <- intersect(res, as.character(allowed))
    }
    res
}
# }}}
# Filter candidate versions against EPLUSR_EPLUS_VERSIONS; for partial requests
# (e.g., "9.0" -> 9.0.0, 9.0.1), keep allowed patches and abort with a typed
# error only when no candidate patch is allowed.
# filter_eplus_allowed_ver {{{
filter_eplus_allowed_ver <- function(ver, requested = ver) {
    allowed <- eplus_allowed_versions()
    if (is.null(allowed)) return(ver)

    allowed_chr <- as.character(allowed)
    keep <- !is.na(ver) & (as.character(ver) %chin% allowed_chr)
    if (any(keep)) return(ver[keep])

    req_lbl <- if (inherits(requested, "numeric_version")) {
        collapse_chr(paste0("v", as.character(unique(requested))), out = NULL)
    } else {
        std <- standardize_ver(requested, strict = FALSE, complete = FALSE)
        if (!anyNA(std)) paste0("v", as.character(std[[1L]])) else surround(as.character(requested[[1L]]))
    }

    abort(paste0(
        "EnergyPlus ", req_lbl, " is not allowed by environment variable ",
        "'EPLUSR_EPLUS_VERSIONS' (", collapse_chr(allowed_chr), ")."
    ), "eplus_version_not_allowed")
}
# }}}
# Validate a version specifier against EPLUSR_EPLUS_VERSIONS, falling back to
# standardize_ver() so exact versions absent from ALL_EPLUS_VER still raise
# eplusr_error_eplus_version_not_allowed consistently across callers.
# check_eplus_ver_allowed {{{
check_eplus_ver_allowed <- function(ver, strict = FALSE) {
    allowed <- eplus_allowed_versions()
    if (is.null(allowed)) return(invisible(NULL))

    ver_req <- convert_to_eplus_ver(ver, strict = strict, all_ver = eplus_known_versions(), max = FALSE)[[1L]]
    if (!anyNA(ver_req)) {
        return(filter_eplus_allowed_ver(ver_req, requested = ver))
    }

    std <- standardize_ver(ver, strict = strict, complete = FALSE)
    if (!anyNA(std)) {
        return(filter_eplus_allowed_ver(std, requested = ver))
    }

    invisible(NULL)
}
# }}}
# Resolve search roots to absolute paths (expanding relative paths against
# getwd() even before they exist) so discovery signatures detect setwd() shifts.
# normalize_eplus_search_dirs {{{
normalize_eplus_search_dirs <- function(paths) {
    if (!length(paths)) return(character())
    is_abs <- grepl("^(/|~|[A-Za-z]:[/\\\\]|\\\\\\\\)", paths)
    if (any(!is_abs)) {
        wd <- getwd()
        paths[!is_abs] <- file.path(wd, paths[!is_abs])
    }
    normalizePath(paths, mustWork = FALSE)
}
# }}}
# Snapshot the effective discovery configuration (resolved roots, strict flag,
# and allowlist) so sync_eplus_discovery_state() invalidates cached automatic
# registrations whenever env vars, options, or working directory change.
# eplus_discovery_signature {{{
eplus_discovery_signature <- function() {
    list(
        env_dirs = normalize_eplus_search_dirs(eplus_env_dirs()),
        cache_dir = normalize_eplus_search_dirs(eplusr_cache_dir()),
        strict = eplus_is_strict(),
        versions = Sys.getenv("EPLUSR_EPLUS_VERSIONS", ""),
        opt_dirs = normalize_eplus_search_dirs(split_eplus_dirs(getOption("eplusr.eplus_dirs")))
    )
}
# }}}
# Check whether `x` is a single non-NA path to an existing directory.
# is_existing_dir {{{
is_existing_dir <- function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x) && dir.exists(x)
}
# }}}
# Check whether a cached version entry originated from one of `source` (e.g.,
# "explicit", "dirs", or "scoped"). Provenance is stored separately in
# .globals$eplus_source so public eplus_config() lists stay plain 3-element lists.
# is_eplus_entry_source {{{
is_eplus_entry_source <- function(ver_chr, source) {
    entry <- .globals$eplus[[ver_chr]]
    meta <- .globals$eplus_source[[ver_chr]]
    !is.null(entry) &&
        is.list(meta) &&
        is.character(meta$source) &&
        length(meta$source) == 1L &&
        meta$source %chin% source &&
        identical(meta$dir, entry$dir)
}
# }}}
# Check whether `ver` is already cached at `dir` regardless of provenance so
# internal path forwarding does not promote automatic entries to "explicit".
# is_registered_eplus_dir {{{
is_registered_eplus_dir <- function(ver, dir) {
    entry <- .globals$eplus[[as.character(ver)]]
    !is.null(entry) && identical(entry$dir, normalizePath(dir, mustWork = FALSE))
}
# }}}
# Validate that `dir` still exists as a complete EnergyPlus installation whose
# Energy+.idd reports `ver`.
# is_valid_eplus_install_ver {{{
is_valid_eplus_install_ver <- function(dir, ver) {
    if (!is_existing_dir(dir) || !is_eplus_path(dir)) return(FALSE)
    actual_ver <- tryCatch(
        as.character(get_ver_from_eplus_path(dir)),
        error = function(e) NA_character_
    )
    !is.na(actual_ver) && identical(actual_ver, as.character(ver))
}
# }}}
# Validate that `dir` still exists with a PreProcess/IDFVersionUpdater folder
# and does not contain a root Energy+.idd reporting a different version.
# is_valid_eplus_updater_dir {{{
is_valid_eplus_updater_dir <- function(dir, ver) {
    if (!is_existing_dir(dir)) return(FALSE)
    if (!dir.exists(file.path(dir, "PreProcess", "IDFVersionUpdater"))) return(FALSE)
    if (!file.exists(file.path(dir, "Energy+.idd"))) return(TRUE)
    actual_ver <- tryCatch(
        as.character(get_ver_from_eplus_path(dir)),
        error = function(e) NA_character_
    )
    !is.na(actual_ver) && identical(actual_ver, as.character(ver))
}
# }}}
# Evict a cached EnergyPlus entry, optionally archiving its directory in
# .globals$eplus_updater when only root Energy+.idd is missing so repeated
# use_idd() calls can still fall back to PreProcess/IDFVersionUpdater.
# evict_eplus_entry {{{
evict_eplus_entry <- function(ver, preserve_updater = FALSE) {
    ver_chr <- as.character(ver)
    entry <- .globals$eplus[[ver_chr]]
    meta <- .globals$eplus_source[[ver_chr]]
    updater <- NULL
    if (isTRUE(preserve_updater) && !is.null(entry) &&
        !file.exists(file.path(entry$dir, "Energy+.idd")) &&
        is_valid_eplus_updater_dir(entry$dir, ver_chr)) {
        src <- if (is.list(meta) && is.character(meta$source) && length(meta$source) == 1L) {
            meta$source
        } else {
            "explicit"
        }
        updater <- list(dir = entry$dir, source = src)
    }
    rm_global_cache("eplus", ver_chr)
    if (!is.null(updater)) {
        .globals$eplus_updater[[ver_chr]] <- updater
    }
    invisible(NULL)
}
# }}}
# Check whether the EnergyPlus executable inside `dir` exists and resolves
# (after following symlinks) within `dir`, preserving same-directory symlinks
# while flagging cross-directory symlinks to another installation.
# is_eplus_exe_in_dir {{{
is_eplus_exe_in_dir <- function(dir, exe = NULL) {
    if (!is_existing_dir(dir)) return(FALSE)
    norm_dir <- normalizePath(dir, mustWork = TRUE)
    exe_path <- if (is.null(exe)) file.path(norm_dir, eplus_exe_name(norm_dir)) else exe
    if (!file.exists(exe_path)) return(FALSE)
    resolved_exe <- tryCatch(normalizePath(exe_path, mustWork = TRUE), error = function(e) NA_character_)
    if (is.na(resolved_exe)) return(FALSE)
    resolved_dir <- normalizePath(dirname(resolved_exe), mustWork = TRUE)
    if (is_windows()) {
        identical(tolower(resolved_dir), tolower(norm_dir))
    } else {
        identical(resolved_dir, norm_dir)
    }
}
# }}}
# Validate that an EnergyPlus executable belongs to a valid, allowed
# installation: same-directory executables always pass; cross-directory
# symlinks always enforce EPLUSR_EPLUS_VERSIONS and version equality, and
# are rejected when `strict_dir = TRUE` or when `expected_exe` does not match
# (e.g. a frozen session whose executable was swapped to another install).
# validate_eplus_exe {{{
validate_eplus_exe <- function(dir, exe = NULL, strict_dir = FALSE, expected_exe = NULL) {
    norm_dir <- normalizePath(dir, mustWork = TRUE)
    exe_path <- if (is.null(exe)) file.path(norm_dir, eplus_exe_name(norm_dir)) else exe
    resolved_exe <- normalizePath(exe_path, mustWork = TRUE)
    same_path <- function(a, b) {
        if (is_windows()) identical(tolower(a), tolower(b)) else identical(a, b)
    }

    if (!is.null(expected_exe) && !same_path(resolved_exe, expected_exe)) {
        abort(paste0(
            "EnergyPlus executable ", surround(exe_path),
            " no longer resolves to frozen executable ", surround(expected_exe),
            " (target: ", surround(resolved_exe), ")."
        ), "miss_eplus_config")
    }

    if (is_eplus_exe_in_dir(norm_dir, resolved_exe)) {
        return(resolved_exe)
    }

    resolved_dir <- normalizePath(dirname(resolved_exe), mustWork = TRUE)
    if (is_eplus_path(resolved_dir)) {
        target_ver <- tryCatch(get_ver_from_eplus_path(resolved_dir), error = function(e) NULL)
        if (!is.null(target_ver)) {
            filter_eplus_allowed_ver(target_ver, requested = target_ver)
            if (!isTRUE(strict_dir)) {
                dir_ver <- tryCatch(get_ver_from_eplus_path(norm_dir), error = function(e) NULL)
                if (!is.null(dir_ver) && identical(as.character(target_ver), as.character(dir_ver))) {
                    return(resolved_exe)
                }
            }
        }
    }
    abort(paste0(
        "EnergyPlus executable ", surround(exe_path),
        " resolves outside installation directory ", surround(norm_dir),
        " (target: ", surround(resolved_exe), ")."
    ), "miss_eplus_config")
}
# }}}
# Resolve an EnergyPlus version specifier or installation directory to a
# configuration list, preserving existing discovery provenance when an
# installation directory is passed directly.
# resolve_eplus_config {{{
resolve_eplus_config <- function(eplus, fallback = eplus_config) {
    if (is.character(eplus) && length(eplus) == 1L && !is.na(eplus) && is_eplus_path(eplus)) {
        resolve_eplus_dir_config(eplus)
    } else {
        suppressMessages(fallback(eplus))
    }
}
# }}}
# Resolve an EnergyPlus installation directory while enforcing completeness,
# optional expected version match, and allowlist rules, preserving existing
# discovery provenance when the directory is already registered for its version.
# resolve_eplus_dir_config {{{
resolve_eplus_dir_config <- function(dir, register = TRUE, ver = NULL,
                                     strict_exe = FALSE, expected_exe = NULL) {
    sync_eplus_discovery_state()
    if (!is_existing_dir(dir)) {
        if (isTRUE(register)) {
            return(suppressMessages(use_eplus(dir)))
        }
        abort(paste0(
            "EnergyPlus installation directory ", surround(dir),
            " does not exist or is no longer a valid EnergyPlus installation."
        ), "miss_eplus_config")
    }
    norm_dir <- normalizePath(dir, mustWork = TRUE)
    if (!is_eplus_path(norm_dir)) {
        abort(paste0(
            "EnergyPlus installation directory ", surround(norm_dir),
            " is not a complete EnergyPlus installation (missing executable or 'Energy+.idd')."
        ), "miss_eplus_config")
    }
    actual_ver <- get_ver_from_eplus_path(norm_dir)
    if (!is.null(ver)) {
        expected_ver <- standardize_ver(ver)
        if (!identical(as.character(actual_ver), as.character(expected_ver))) {
            abort(paste0(
                "EnergyPlus installation directory ", surround(norm_dir),
                " now contains EnergyPlus v", actual_ver,
                " instead of expected v", expected_ver, "."
            ), "eplus_ver_mismatch")
        }
    }
    filter_eplus_allowed_ver(actual_ver, requested = actual_ver)
    validate_eplus_exe(norm_dir, strict_dir = strict_exe, expected_exe = expected_exe)

    if (is_registered_eplus_dir(actual_ver, norm_dir)) {
        return(.globals$eplus[[as.character(actual_ver)]])
    }
    if (isTRUE(register)) {
        return(suppressMessages(use_eplus(norm_dir)))
    }
    list(version = actual_ver, dir = norm_dir, exe = eplus_exe_name(norm_dir))
}
# }}}
# Temporarily bind a validated installation directory in .globals$eplus only
# for the duration of a single dispatch expression so automatic or strict-hidden
# installations are never permanently promoted to "explicit" and invalid frozen
# installations fail explicitly instead of silently switching installations.
# with_eplus_dir_config {{{
with_eplus_dir_config <- function(dir, expr, ver = NULL, expected_exe = NULL) {
    sync_eplus_discovery_state()
    cfg <- resolve_eplus_dir_config(
        dir, register = FALSE, ver = ver,
        strict_exe = is.null(expected_exe), expected_exe = expected_exe
    )
    ver_chr <- as.character(cfg$version)
    prev_entry <- .globals$eplus[[ver_chr]]
    prev_source <- .globals$eplus_source[[ver_chr]]
    on.exit({
        .globals$eplus[[ver_chr]] <- prev_entry
        .globals$eplus_source[[ver_chr]] <- prev_source
    }, add = TRUE)

    .globals$eplus[[ver_chr]] <- cfg
    .globals$eplus_source[[ver_chr]] <- list(dir = cfg$dir, source = "scoped")
    force(expr)
}
# }}}
# Invalidate automatically discovered entries and reset the full-scan flag when
# the discovery signature changes; explicit use_eplus(path) registrations
# survive configuration changes (while still filtered by EPLUSR_EPLUS_VERSIONS).
# sync_eplus_discovery_state {{{
sync_eplus_discovery_state <- function() {
    sig <- eplus_discovery_signature()
    prev <- .globals$eplus_env_sig
    if (identical(prev, sig)) return(invisible(FALSE))

    if (!is.null(prev)) {
        nms <- union(names(.globals$eplus), names(.globals$eplus_source))
        if (length(nms)) {
            evict <- nms[!vlapply(nms, is_eplus_entry_source, source = "explicit")]
            if (length(evict)) rm_global_cache("eplus", evict)
        }
        for (v in names(.globals$eplus_updater)) {
            u <- .globals$eplus_updater[[v]]
            if (!is.list(u) || !identical(u$source, "explicit")) {
                .globals$eplus_updater[[v]] <- NULL
            }
        }
        .globals$eplus_scanned <- FALSE
    }

    .globals$eplus_env_sig <- sig
    invisible(TRUE)
}
# }}}
# Record an EnergyPlus installation in .globals$eplus alongside its provenance
# metadata in .globals$eplus_source.
# register_eplus {{{
register_eplus <- function(ver, eplus_dir, source = "explicit", verbose = TRUE) {
    eplus_dir <- normalizePath(eplus_dir)
    exe <- eplus_exe_name(eplus_dir)
    res <- list(version = ver, dir = eplus_dir, exe = exe)

    ver_chr <- as.character(ver)
    ori <- .globals$eplus[[ver_chr]]
    .globals$eplus[[ver_chr]] <- res
    .globals$eplus_source[[ver_chr]] <- list(dir = eplus_dir, source = source)
    .globals$eplus_updater[[ver_chr]] <- NULL

    if (verbose) {
        if (is.null(ori)) {
            verbose_info("EnergyPlus v", ver, " located at ", surround(eplus_dir),
                " has been added.")
        } else if (identical(ori$dir, eplus_dir)) {
            verbose_info("Configure data of EnergyPlus v", ver, " located at ",
                surround(eplus_dir), " already exists. No Updating performed.")
        } else {
            verbose_info("Update configure data of EnergyPlus v", ver, ":\n",
                "  Former location: ", surround(ori$dir), " ---> ",
                "New location: ", surround(eplus_dir))
        }

        if (ver < "8.3") {
            verbose_info("NOTE: Currently, eplusr only supports running IDFs of EnergyPlus v8.3 and above. ",
                "This is because eplusr uses EnergyPlus command line interface ",
                "which is available only in EnergyPlus v8.3 and above. ",
                "However, IDF modifications are supported regardless of versions."
            )
        }
    }

    res
}
# }}}
# Collect cached installation directories matching `ver` whose provenance tag
# belongs to `source` (used for Tier 1a "explicit" and Tier 1b "dirs" lookup).
# eplus_source_candidates {{{
eplus_source_candidates <- function(ver, source) {
    if (!length(.globals$eplus) || !length(.globals$eplus_source)) return(character())
    ver_chr <- as.character(ver)
    nms <- names(.globals$eplus)
    keep <- (nms %chin% ver_chr) & vlapply(nms, is_eplus_entry_source, source = source)
    if (!any(keep)) return(character())
    vcapply(.globals$eplus[nms[keep]], `[[`, "dir", use.names = FALSE)
}
# }}}
# Parse a directory vector or path-separator-delimited string into expanded,
# deduplicated search roots while keeping existing literal paths intact.
# split_eplus_dirs {{{
split_eplus_dirs <- function(dirs) {
    if (is.null(dirs) || !length(dirs)) return(character())
    dirs <- as.character(dirs)
    dirs <- dirs[!is.na(dirs)]
    dirs <- trimws(dirs)
    dirs <- dirs[nzchar(dirs)]
    if (!length(dirs)) return(character())

    sep <- .Platform$path.sep
    out <- unlist(lapply(dirs, function(d) {
        expanded <- path.expand(d)
        if (dir.exists(expanded)) {
            expanded
        } else {
            parts <- trimws(strsplit(d, sep, fixed = TRUE)[[1L]])
            parts <- parts[nzchar(parts)]
            if (length(parts)) path.expand(parts) else character()
        }
    }), use.names = FALSE)

    unique(out[!is.na(out) & nzchar(out)])
}
# }}}
# Return search roots configured via EPLUSR_EPLUS_DIRS (Tier 2a).
# eplus_env_dirs {{{
eplus_env_dirs <- function() {
    raw <- Sys.getenv("EPLUSR_EPLUS_DIRS", "")
    if (!nzchar(trimws(raw))) return(character())
    split_eplus_dirs(raw)
}
# }}}
# Assemble ordered candidate installation directories and provenance tags across
# the 4-tier discovery precedence (explicit, env/option, cache, and defaults).
# eplus_candidate_entries {{{
eplus_candidate_entries <- function(ver, dirs = NULL, default = TRUE) {
    paths <- character()
    sources <- character()

    add_entries <- function(p, src) {
        if (!length(p)) return(invisible(NULL))
        p <- path.expand(as.character(p))
        p <- p[!is.na(p) & nzchar(p)]
        if (!length(p)) return(invisible(NULL))
        paths <<- c(paths, p)
        sources <<- c(sources, rep(src, length(p)))
        invisible(NULL)
    }

    # Tier 1a: already-registered explicit use_eplus(path) entries
    add_entries(eplus_source_candidates(ver, "explicit"), "explicit")

    # Tier 1b: explicit dirs argument (e.g., locate_eplus(dirs = ...)) and
    # active "dirs" selections retained since the last locate_eplus(dirs = ...)
    dir_arg <- split_eplus_dirs(dirs)
    if (length(dir_arg)) {
        add_entries(eplus_extra_candidates(ver, dir_arg), "dirs")
    }
    add_entries(eplus_source_candidates(ver, "dirs"), "dirs")

    # Tier 2a: EPLUSR_EPLUS_DIRS environment variable
    env_dirs <- eplus_env_dirs()
    if (length(env_dirs)) {
        add_entries(eplus_extra_candidates(ver, env_dirs), "env")
    }

    # Tier 2b: options(eplusr.eplus_dirs)
    opt_dirs <- split_eplus_dirs(getOption("eplusr.eplus_dirs"))
    if (length(opt_dirs)) {
        add_entries(eplus_extra_candidates(ver, opt_dirs), "option")
    }

    # Tier 3: global cache <cache_root>/eplus
    cache_dir <- eplus_cache_dir()
    if (nzchar(cache_dir)) {
        add_entries(eplus_extra_candidates(ver, cache_dir), "cache")
    }

    # Tier 4: user and system default install paths (skipped in strict mode)
    if (isTRUE(default) && !eplus_is_strict()) {
        add_entries(eplus_default_path(ver, local = TRUE), "default")
        add_entries(eplus_default_path(ver, local = FALSE), "default")
    }

    if (!length(paths)) {
        return(list(paths = character(), sources = character()))
    }

    dup <- duplicated(paths)
    list(paths = paths[!dup], sources = sources[!dup])
}
# }}}
# find_eplus_install {{{
find_eplus_install <- function(ver, dirs = NULL, default = TRUE) {
    ver <- convert_to_eplus_ver(ver, all_ver = eplus_known_versions())
    cand <- eplus_candidate_entries(ver, dirs = dirs, default = default)
    ok <- is_eplus_path(cand$paths)
    paths <- cand$paths[ok]
    sources <- cand$sources[ok]
    if (!length(paths)) return(NULL)

    ver_chr <- as.character(ver)
    if (length(ver_chr) == 1L) {
        for (i in seq_along(paths)) {
            v_i <- tryCatch(as.character(get_ver_from_eplus_path(paths[[i]])), error = function(e) NA_character_)
            if (!is.na(v_i) && identical(v_i, ver_chr)) {
                return(list(version = ver, dir = paths[[i]], source = sources[[i]]))
            }
        }
        return(NULL)
    }

    vers <- vcapply(paths, function(path) {
        tryCatch(as.character(get_ver_from_eplus_path(path)), error = function(e) NA_character_)
    })
    keep <- !is.na(vers) & vers %chin% ver_chr
    if (!any(keep)) return(NULL)

    paths <- paths[keep]
    sources <- sources[keep]
    vers <- numeric_version(vers[keep])
    i <- which(vers == max(vers))[[1L]]

    list(version = vers[i], dir = paths[i], source = sources[i])
}
# }}}
# eplus_extra_candidates {{{
eplus_extra_candidates <- function(ver, dirs) {
    if (!length(dirs)) return(character())

    names <- eplus_dir_names(ver)
    paths <- unlist(lapply(dirs, function(dir) {
        if (is_eplus_path(dir)) {
            dir
        } else if (dir.exists(dir)) {
            file.path(dir, names)
        } else {
            character()
        }
    }), use.names = FALSE)

    unique(paths)
}
# }}}
# eplus_dir_names {{{
eplus_dir_names <- function(ver) {
    if (!length(ver)) {
        return(character())
    }
    # Bypass convert_to_eplus_ver() when `ver` is already an exact
    # major.minor.patch numeric_version so exact-version lookups (e.g.,
    # sync_eplus() and eplus_cache__find()) work even for versions outside
    # ALL_EPLUS_VER or under a different EPLUSR_EPLUS_VERSIONS allowlist.
    if (
        !inherits(ver, "numeric_version") ||
            anyNA(ver) ||
            suppressWarnings(anyNA(ver[, 3L]))
    ) {
        ver <- convert_to_eplus_ver(ver, all_ver = eplus_known_versions())
    }
    ver <- ver[!is.na(ver)]
    if (!length(ver)) {
        return(character())
    }
    ver_dash <- paste0(ver[, 1L], "-", ver[, 2L], "-", ver[, 3L])
    c(paste0("EnergyPlus-", ver_dash), paste0("EnergyPlusV", ver_dash))
}
# }}}
# Compute platform-specific default EnergyPlus installation path(s) for `ver`
# on `os`, shared by eplus_default_path() and eplus_install_target_dir().
# eplus_platform_default_path {{{
eplus_platform_default_path <- function(ver, local = FALSE, os = os_type(), error = FALSE) {
    ver_dash <- paste0(ver[, 1L], "-", ver[, 2L], "-", ver[, 3L])
    if (identical(os, "windows")) {
        if (isTRUE(local)) {
            d <- get_win_user_path(error = error)
            if (!nzchar(d)) return(NA_character_)
            normalizePath(file.path(d, paste0("EnergyPlusV", ver_dash)), mustWork = FALSE)
        } else {
            paste0("C:\\EnergyPlusV", ver_dash)
        }
    } else if (identical(os, "linux")) {
        paste0(if (isTRUE(local)) "~/.local/EnergyPlus-" else "/usr/local/EnergyPlus-", ver_dash)
    } else {
        paste0(if (isTRUE(local)) "~/Applications/EnergyPlus-" else "/Applications/EnergyPlus-", ver_dash)
    }
}
# }}}
# eplus_default_path {{{
eplus_default_path <- function(ver, local = FALSE) {
    if (anyNA(ver <- convert_to_eplus_ver(ver, all_ver = eplus_known_versions()))) {
        stop("'ver' must be a vector of valid EnergyPlus versions")
    }
    eplus_platform_default_path(ver, local = local, os = os_type(), error = FALSE)
}
# }}}
# get_ver_from_eplus_path {{{
get_ver_from_eplus_path <- function(path) {
    idd_file <- normalizePath(file.path(path, "Energy+.idd"), mustWork = TRUE)

    tryCatch(get_idd_ver(read_lines(idd_file, nrows = 1L)),
        error = function(e) {
            stop("Failed to parse EnergyPlus version using IDD ",
                surround(idd_file), ".\n", conditionMessage(e)
            )
        }
    )
}
# }}}

# vim: set fdm=marker:
