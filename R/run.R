#' @importFrom callr r_bg
#' @importFrom checkmate assert_flag assert_file_exists assert_directory_exists
#' @importFrom checkmate assert_logical
#' @importFrom cli cat_line
#' @importFrom data.table data.table setattr setnames
#' @importFrom lubridate with_tz
#' @importFrom tools file_path_sans_ext
#' @importFrom processx process
#' @importFrom tools file_path_sans_ext
NULL

# get current time with system time zone
current <- function() {
    tm <- Sys.time()
    attr(tm, "tzone") <- Sys.timezone()
    tm
}

#' Get file path from EnergyPlus installation directory
#'
#' @details
#'
#' * `path_eplus()` returns the file path specified in EnergyPlus installation
#'   directory.
#' * `path_eplus_processor()` is the same as `path_eplus()` expect it
#'   automatically prepend the executable extension, i.e. `.exe` on Windows and
#'   empty on macOS and Linux.
#' * `path_eplus_example()` returns the file path specified under the `ExampleFiles`
#'   folder in EnergyPlus installation directory.
#' * `path_eplus_weather()` returns the file path specified under the
#'   `WeatherData` folder in EnergyPlus installation directory.
#' * `path_eplus_dataset()` returns the file path specified under the
#'   `DataSets` folder in EnergyPlus installation directory.
#'
#' @param ver An acceptable EnergyPlus version or an EnergyPlus installation
#'        directory
#' @param ... File paths passed to [base::file.path()].
#' @param file A single string of file name.
#' @param strict If `TRUE`, an error will be issued if the specified file does
#'        not exist
#'
#' @examples
#' \dontrun{
#' path_eplus("8.8", "Energy+.idd")
#'
#' path_eplus_processor("8.8", "EPMacro", strict = TRUE)
#' path_eplus_processor("8.8", "PreProcess", "GrndTempCalc", "Slab", strict = TRUE)
#'
#' path_eplus_example("8.8", "1ZoneUncontrolled.idf")
#' path_eplus_example("8.8", "BasicFiles/Exercise1A.idf")
#'
#' path_eplus_weather("8.8", "USA_CA_San.Francisco.Intl.AP.724940_TMY3.ddy")
#'
#' path_eplus_dataset("8.8", "Boilers.idf")
#' path_eplus_dataset("8.8", "FMUs/MoistAir.fmu")
#' }
#' @export
#' @author Hongyuan Jia
path_eplus <- function(ver, ..., strict = FALSE) {
    inputs <- list(...)
    dir <- resolve_eplus_config(ver, fallback = use_eplus)$dir

    path <- normalizePath(do.call(file.path, c(dir, inputs)), mustWork = FALSE)
    if (strict && any(miss <- !file.exists(path))) {
        abort(sprintf(
            "Failed to find file(s) under EnergyPlus installation directory ('%s'):\n%s",
            dir,
            paste0(
                collapse = "\n",
                sprintf(
                    " #%s| '%s'",
                    lpad(which(miss), "0"),
                    substring(gsub(dir, "", path, fixed = TRUE), 2L)
                )
            )
        ))
    }
    path
}

#' @export
#' @rdname path_eplus
path_eplus_processor <- function(ver, ..., strict = FALSE) {
    inputs <- list(...)
    exe <- if (is_windows()) ".exe" else ""
    inputs[[length(inputs)]] <- sprintf("%s%s", inputs[[length(inputs)]], exe)
    do.call(path_eplus, c(ver = ver, inputs, strict = strict))
}

#' @export
#' @rdname path_eplus
path_eplus_example <- function(ver, file, strict = FALSE) {
    path_eplus(ver, "ExampleFiles", file, strict = strict)
}

#' @export
#' @rdname path_eplus
path_eplus_weather <- function(ver, file, strict = FALSE) {
    path_eplus(ver, "WeatherData", file, strict = strict)
}

#' @export
#' @rdname path_eplus
path_eplus_dataset <- function(ver, file, strict = FALSE) {
    path_eplus(ver, "DataSets", file, strict = strict)
}

#' Clean working directory of a previous EnergyPlus simulation
#'
#' Clean working directory of an EnergyPlus simulation by deleting all input and
#' output files of previous simulation.
#'
#' @param path An `.idf` or `.imf` file path.
#'
#' @details
#'
#' `clean_wd()` imitates the same process that EnergyPlus does whenever a new
#'  simulation is getting to start. It deletes all related output files that
#'  have the same name prefix as the input path. The input model itself and
#'  any weather file are not deleted. `clean_wd()` is called internally when
#'  running EnergyPlus models using [run_idf()] and [run_multi()].
#'
#' @examples
#' \dontrun{
#' # run a test simulation
#' idf_path <- system.file("extdata/1ZoneUncontrolled.idf", package = "eplusr")
#' epw_path <- path_eplus_weather("8.8",
#'      "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
#' )
#' dir <- file.path(tempdir(), "test")
#' run_idf(idf_path, epw_path, output_dir = dir, echo = FALSE)
#'
#' list.files(dir)
#'
#' # remove all output files
#' clean_wd(file.path(dir, basename(idf_path)))
#'
#' list.files(dir)
#' }
#' @export
#' @author Hongyuan Jia
clean_wd <- function(path) .clean_wd(path, "C")
.clean_wd <- function(
    path,
    suffix_type = c("C", "L", "D"),
    exclude = NULL,
    exclude_keys = NULL
) {
    assert_string(path)
    assert_character(exclude, null.ok = TRUE)
    assert_character(exclude_keys, null.ok = TRUE)
    wd <- dirname(path)

    suffix_type <- match.arg(suffix_type)

    out_files <- unlist(
        get_eplus_output_name(path, suffix_type),
        use.names = FALSE
    )

    individuals <- c(
        "Energy+.ini",
        "Energy+.idd",
        # EPMacro input
        "in.imf",
        # EnergyPlus input
        "in.idf",
        # EnergyPlus epJSON input
        "in.epJSON",
        # EnergyPlus weather input
        "in.epw",
        # EnergyPlus weather input
        "in.stat",
        # EPMacro output
        "out.idf",
        # temporary mvi file used for ReadVarsESO for eplusout.mtr
        "test.mvi",
        # ReadVarsESO output
        "readvars.audit",
        # ExpandObjects output
        "expanded.idf",
        "expandedidf.err",
        "BasementGHTIn.idf",
        "GHTIn.idf",
        # Basement preprocessor output
        "EPObjects.TXT",
        "GrTemp.TXT",
        "TempInit.TXT",
        "RunSolar.TXT",
        "RunINPUT.TXT",
        "RunTGMAVG.TXT",
        "RunDEBUGOUT.TXT",
        "basementout.audit",
        "MonthlyResults.csv",
        # Slab preprocessor output
        "slab.int",
        "SLABSurfaceTemps.TXT",
        "SLABINP.txt",
        "eplusout.err",
        "SLABDBOUT.TXT",
        "SLABSplit Surface Temps.TXT",
        "audit.out",

        "fort.6"
    )

    if (tolower(tools::file_path_sans_ext(basename(path))) == "in") {
        # Keep the original input model/EPW and any pre-existing sibling in.idf
        # when the input is a preprocessor model (in.expidf / in.epmidf).
        ext_in <- tolower(tools::file_ext(path))
        keep_in <- c("in.epw", sprintf("in.%s", ext_in))
        if (ext_in %in% c("expidf", "epmidf")) {
            keep_in <- c(keep_in, "in.idf")
        }
        individuals <- individuals[!(tolower(individuals) %chin% keep_in)]
    }

    targets <- c(out_files, individuals)
    if (!is.null(exclude)) {
        targets <- setdiff(targets, exclude)
    }

    targets <- file.path(wd, targets)
    if (!is.null(exclude_keys) && length(exclude_keys)) {
        targets <- targets[!(run__path_key(targets) %chin% exclude_keys)]
    }

    unlink(targets[file.exists(targets)], expand = FALSE)
}

get_eplus_output_name <- function(path, suffix_type = c("C", "L", "D")) {
    suffix_type <- match.arg(suffix_type)

    if (is.null(path)) {
        without_ext <- "eplus"
    } else {
        without_ext <- basename(path)
    }

    pre <- switch(
        suffix_type,
        "C" = without_ext,
        "L" = "eplusout",
        "D" = without_ext
    )

    files <- list(
        # TODO: did not know what this output is used for
        log = list(pre = pre, ext = ".log"),

        # output from EPMacro program
        epmidf = list(pre = pre, ext = ".epmidf"),
        epmdet = list(pre = pre, ext = ".epmdet"),
        # output from ExpandObjects program
        expidf = list(pre = pre, ext = ".expidf"),
        experr = list(pre = pre, ext = ".experr"),
        # output from Basement program
        bsmt_idf = list(pre = pre, ext = "_bsmt.idf"),
        bsmt_csv = list(pre = pre, ext = "_bsmt.csv"),
        bsmt_out = list(pre = pre, ext = "_bsmt.out"),
        bsmt_audit = list(pre = pre, ext = "_bsmt.audit"),
        # output from Slab program
        slab_gtp = list(pre = pre, ext = "_slab.gtp"),
        slab_out = list(pre = pre, ext = "_slab.out"),
        slab_ger = list(pre = pre, ext = "_slab.ger"),
        # echo of input
        audit = list(pre = pre, ext = ".audit"),
        # branches and nodes
        bnd = list(pre = pre, ext = ".bnd"),
        # debug output
        dbg = list(pre = pre, ext = ".dbg"),
        # surface drawing
        dxf = list(pre = pre, ext = ".dxf"),
        # EMS report
        edd = list(pre = pre, ext = ".edd"),
        # standard and optional reports
        eio = list(pre = pre, ext = ".eio"),
        # standard output file
        eso = list(pre = pre, ext = ".eso"),
        variable = list(pre = pre, ext = ".csv"),
        # one line summary of success or failure
        end = list(pre = pre, ext = ".end"),
        # error file
        err = list(pre = pre, ext = ".err"),
        # meter names
        mdd = list(pre = pre, ext = ".mdd"),
        # meter details report
        mtd = list(pre = pre, ext = ".mtd"),
        # log file for PerformancePrecisionTradeoffs
        perflog = list(pre = paste0(pre, "_perflog"), ext = ".csv"),
        # variable names
        rdd = list(pre = pre, ext = ".rdd"),
        # results from Output:Surfaces:List, Lines
        sln = list(pre = pre, ext = ".sln"),
        # daylighting factors for exterior windows
        dfs = list(pre = pre, ext = ".dfs"),
        # HVAC-Diagram output
        svg = list(pre = pre, ext = ".svg"),
        # cost information
        sci = list(pre = pre, ext = ".sci"),
        # results from Output:Surfaces:List, VRML
        wrl = list(pre = pre, ext = ".wrl"),
        # SQLite file
        sqlite = list(pre = pre, ext = ".sql"),
        # GLHE
        glhe = list(pre = pre, ext = ".glhe"),
        # output from convertESOMTR program
        ipeso = list(pre = pre, ext = ".ipeso"),
        ipmtr = list(pre = pre, ext = ".ipmtr"),
        iperr = list(pre = pre, ext = ".iperr"),
        # ReadVarsESO audit
        rvaudit = list(pre = pre, ext = ".rvaudit"),
        # JSON outputs
        json = list(
            pre = paste0(
                pre,
                c(
                    "",
                    "_detailed_zone",
                    "_detailed_HVAC",
                    "_timestep",
                    "_yearly",
                    "_monthly",
                    "_daily",
                    "_hourly",
                    "_runperiod"
                )
            ),
            ext = ".json"
        ),
        epjson = list(pre = pre, ext = ".epJSONout"),

        # tabular outputs
        table = list(
            pre = pre,
            ext = c(".csv", ".tab", ".txt", ".htm", ".xml")
        ),
        # daylighting intensity map output
        map = list(pre = pre, ext = c(".csv", ".tab", ".txt")),
        # results from Sizing:System
        ssz = list(pre = pre, ext = c(".csv", ".tab", ".txt")),
        # results from Sizing:Zone
        zsz = list(pre = pre, ext = c(".csv", ".tab", ".txt")),
        # results from Sizing:Space
        spsz = list(pre = pre, ext = c(".csv", ".tab", ".txt")),
        # results from Sizing:Plant / Plant Component Sizing
        psz = list(pre = pre, ext = c(".csv", ".tab", ".txt")),
        # meter output file
        mtr = list(pre = pre, ext = ".mtr"),
        meter = list(pre = pre, ext = ".csv"),
        # SQLite error file
        sqlite_err = list(pre = pre, ext = ".err"),
        # TODO: did not know what this output is used for
        ads = list(pre = pre, ext = ".out"),
        # window screen transmittance map output
        screen = list(pre = pre, ext = ".csv"),
        # surface shading combination report
        shd = list(pre = pre, ext = ".shd"),
        shading = list(pre = pre, ext = ".csv"),
        # descriptive of inputs into DElight inputs and simulation results
        delight = list(
            pre = pre,
            ext = c(
                ".delightin",
                ".delightout",
                ".delighteldmp",
                ".delightdfdmp"
            )
        )
    )
    files$cbor <- files$msgpack <- files$json
    files$cbor$ext <- ".cbor"
    files$msgpack$ext <- ".msgpack"

    if (suffix_type == "C") {
        files$table$pre <- paste0(pre, "Table")
        files$map$pre <- paste0(pre, "Map")
        files$zsz$pre <- paste0(pre, "Zsz")
        files$ssz$pre <- paste0(pre, "Ssz")
        files$spsz$pre <- paste0(pre, "Spsz")
        files$psz$pre <- paste0(pre, "Psz")
        files$meter$pre <- paste0(pre, "Meter")
        files$ads$pre <- paste0(pre, "Ads")
        files$sqlite_err$pre <- paste0(pre, "Sqlite")
        files$screen$pre <- paste0(pre, "Screen")
        files$shading$pre <- paste0(pre, "Shading")
        files$delight$pre <- paste0(pre, "DElight")
        files$delight$ext <- c(".in", ".out", ".dfdmp", ".eldmp")
    } else if (suffix_type == "L") {
        files$table$pre <- "eplustbl"
        files$map$pre <- "eplusmap"
        files$zsz$pre <- "epluszsz"
        files$ssz$pre <- "eplusssz"
        files$spsz$pre <- "eplusspsz"
        files$psz$pre <- "epluspsz"
        files$meter$pre <- "eplusmtr"
        files$ads$pre <- "eplusADS"
        files$sqlite_err$pre <- "sqlite"
        files$screen$pre <- "eplusscreen"
        files$shading$pre <- "eplusshading"
        files$delight$pre <- "eplusout"
        files$delight$ext <- c(
            ".delightin",
            ".delightout",
            ".delightdfdmp",
            ".delighteldmp"
        )
    } else {
        files$table$pre <- paste0(pre, "-table")
        files$map$pre <- paste0(pre, "-map")
        files$zsz$pre <- paste0(pre, "-zsz")
        files$ssz$pre <- paste0(pre, "-ssz")
        files$spsz$pre <- paste0(pre, "-spsz")
        files$psz$pre <- paste0(pre, "-psz")
        files$meter$pre <- paste0(pre, "-meter")
        files$sqlite_err$pre <- paste0(pre, "-sqlite")
        files$ads$pre <- paste0(pre, "-ads")
        files$screen$pre <- paste0(pre, "-screen")
        files$shading$pre <- paste0(pre, "-shading")
        files$delight$pre <- paste0(pre, "-delight")
        files$delight$ext <- c(".in", ".out", ".dfdmp", ".eldmp")
    }

    lapply(files, function(f) paste0(f$pre, f$ext))
}

# Resolve an EnergyPlus executable path from an executable file, installation
# directory, or version specifier while enforcing EPLUSR_EPLUS_VERSIONS,
# executable symlink identity, and discovery provenance.
eplus_exe <- function(eplus, register = TRUE) {
    is_exe <- checkmate::test_file_exists(eplus, "x") ||
        (is_windows() && has_ext(eplus, "exe"))
    if (is_exe || is_eplus_path(eplus)) {
        eplus_dir <- if (is_exe) dirname(eplus) else eplus
        if (is_eplus_path(eplus_dir)) {
            config <- resolve_eplus_dir_config(eplus_dir, register = register)
            return(validate_eplus_exe(
                config$dir,
                exe = if (is_exe) eplus else NULL
            ))
        }
        resolved_exe <- normalizePath(eplus, mustWork = TRUE)
        if (is_eplus_path(dirname(resolved_exe))) {
            config <- resolve_eplus_dir_config(
                dirname(resolved_exe),
                register = register
            )
            return(validate_eplus_exe(config$dir, exe = resolved_exe))
        }
        if (register) {
            suppressMessages(use_eplus(eplus_dir))
        }
        return(resolved_exe)
    }

    if (!is_avail_eplus(eplus)) {
        use_eplus(eplus)
    }
    config <- tryCatch(
        eplus_config(eplus),
        eplusr_warning_miss_eplus_config = function(w) {
            abort(conditionMessage(w), "miss_eplus_config")
        }
    )

    validate_eplus_exe(config$dir, file.path(config$dir, config$exe))
}

create_energyplus_ini <- function(eplus, output_dir) {
    dir <- normalizePath(dirname(eplus))
    sep <- if (is_windows()) "\\" else "/"
    if (is_windows()) {
        dir <- paste0(utils::shortPathName(dir), sep)
    } else {
        dir <- paste0(dir, sep)
    }

    ini <- c(
        "[program]",
        sprintf("dir=%s", dir),
        "[BasementGHT]",
        sprintf("dir=PreProcess%sGrndTempCalc%s", sep, sep),
        "[SlabGHT]",
        sprintf("dir=PreProcess%sGrndTempCalc%s", sep, sep)
    )

    out <- normalizePath(file.path(output_dir, "Energy+.ini"), mustWork = FALSE)
    write_lines(ini, out)
    out
}

copy_energyplus_idd <- function(
    eplus,
    output_dir,
    idd = NULL,
    name = "Energy+.idd"
) {
    output_dir <- normalizePath(output_dir, "/")
    if (is.null(idd)) {
        # directly use the IDD file from EnergyPlus folder
        idd <- normalizePath(file.path(dirname(eplus), name), mustWork = FALSE)
        # nocov start
        if (!file.exists(idd)) {
            abort(sprintf(
                "'%s' file did not found in EnergyPlus installation folder: '%s'",
                name,
                dirname(idd)
            ))
        }
        # nocov end
    } else {
        assert_file_exists(idd, "r", "idd")
        idd <- normalizePath(idd)
    }
    if (idd_copied <- output_dir != dirname(idd) || basename(idd) != name) {
        idd <- file_copy(idd, file.path(output_dir, name))
    }

    attr(idd, "copied") <- idd_copied
    idd
}

run__validate_env <- function(env) {
    if (is.null(env)) {
        return(NULL)
    }
    if (!is.character(env) || !is.null(dim(env))) {
        abort(
            "'env' must be NULL or a named character vector of environment variable overrides.",
            "invalid_env"
        )
    }
    if (!length(env)) {
        return(NULL)
    }
    nms <- names(env)
    if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
        abort(
            "All elements of 'env' must have non-empty, non-NA names.",
            "invalid_env"
        )
    }
    if (any(grepl("=", nms, fixed = TRUE))) {
        abort(
            "Environment variable names in 'env' must not contain '='.",
            "invalid_env"
        )
    }
    key_nms <- if (is_windows()) toupper(nms) else nms
    if (anyDuplicated(key_nms)) {
        abort(
            "Environment variable names in 'env' must be unique.",
            "invalid_env"
        )
    }
    env
}

run__merge_env <- function(base, env, drop_na = FALSE) {
    base_nms <- names(base) %||% character(length(base))
    env_nms <- names(env)
    if (is_windows()) {
        base_key <- toupper(base_nms)
        env_key <- toupper(env_nms)
    } else {
        base_key <- base_nms
        env_key <- env_nms
    }
    base <- base[!(base_key %chin% env_key)]
    if (isTRUE(drop_na)) {
        env <- env[!is.na(env)]
    }
    if (length(env)) {
        base <- c(base, env)
    }
    base
}

run__processx_env <- function(env) {
    env <- run__validate_env(env)
    if (is.null(env)) {
        return(NULL)
    }
    # processx::process$new() replaces the full environment and rejects NA values.
    run__merge_env(unclass(Sys.getenv()), env, drop_na = TRUE)
}

run__callr_env <- function(env) {
    env <- run__validate_env(env)
    base <- callr::rcmd_safe_env()
    if (is.null(env)) {
        return(base)
    }
    # callr::r_bg() merges env over the inherited environment and treats NA_character_ as unset.
    run__merge_env(base, env, drop_na = FALSE)
}

run_command <- function(
    command,
    args = NULL,
    wd,
    wait = TRUE,
    echo = TRUE,
    post_callback = NULL,
    post_name = NULL,
    exit_msg = NULL,
    exit_callback = NULL,
    call_r = FALSE,
    kill_tree = FALSE,
    env = NULL
) {
    assert_flag(wait)
    assert_flag(echo)
    assert_string(post_name, null.ok = TRUE)
    assert_string(exit_msg, null.ok = TRUE)
    assert_function(post_callback, null.ok = TRUE)
    assert_function(exit_callback, null.ok = TRUE)
    assert_flag(call_r)
    assert_flag(kill_tree)
    env <- run__validate_env(env)
    if (!call_r) {
        assert_character(args, null.ok = TRUE)
    }

    start_time <- current()

    args <- args %||% character()

    if (wait) {
        std_out <- "|"
        std_err <- "|"
        post_fun <- NULL
    } else {
        std_out <- tempfile()
        std_err <- tempfile()

        post_fun <- function() {
            out <- suppressWarnings(read_lines(std_out)$string)
            err <- suppressWarnings(read_lines(std_err)$string)

            # remove "\r"
            out <- gsub("\r", "", out, fixed = TRUE)
            err <- gsub("\r", "", err, fixed = TRUE)

            if (!length(out)) {
                out <- NULL
            }
            if (!length(err)) {
                err <- NULL
            }
            unlink(c(std_out, std_err))

            res <- list(stdout = out, stderr = err, end_time = current())

            if (!is.null(post_callback)) {
                res <- list(post_callback(), run = res)
                if (!is.null(post_name)) {
                    names(res) <- c(post_name, "run")
                }
            }

            res
        }
    }

    if (call_r) {
        if (!length(args)) {
            args <- list()
        }
        proc <- callr::r_bg(
            func = command,
            args = args,
            wd = wd,
            cleanup = TRUE,
            cleanup_tree = TRUE,
            windows_verbatim_args = FALSE,
            stdout = std_out,
            stderr = std_err,
            post_process = post_fun,
            package = TRUE,
            supervise = kill_tree,
            env = run__callr_env(env)
        )
    } else {
        proc <- processx::process$new(
            command = command,
            args = args,
            wd = wd,
            cleanup = TRUE,
            cleanup_tree = TRUE,
            windows_verbatim_args = FALSE,
            stdout = std_out,
            stderr = std_err,
            post_process = post_fun,
            env = run__processx_env(env)
        )
    }

    if (!wait) {
        # just return the process
        res <- list(
            process = proc,
            exit_status = NULL,
            stdout = NULL,
            stderr = NULL,
            start_time = start_time,
            end_time = NULL
        )
    } else {
        # Reap API descendants before a foreground condition leaves the caller's stack.
        callback <- function() {
            if (!proc$is_alive()) {
                return(NULL)
            }

            k <- if (kill_tree) {
                run__api_kill(proc)
            } else {
                # nocov start
                tryCatch(proc$kill(), error = function(e) FALSE)
                # nocov end
            }

            # nocov start
            if (!is.null(exit_callback)) {
                exit_callback(command, args)
            }

            if (k && !is.null(exit_msg)) {
                cli::cat_line(exit_msg, col = "white", background_col = "red")
            }
            # nocov end
        }

        # kill the process when exits
        on.exit(callback(), add = TRUE)

        stdout <- c()
        stderr <- c()
        get_output <- function(echo = TRUE) {
            newout <- proc$read_output_lines(2000)
            if (length(newout) && all(nzchar(newout))) {
                newout <- gsub("\r", "", newout, fixed = TRUE)
                if (echo) {
                    cli::cat_line(newout)
                }
                stdout <<- c(stdout, newout)
            }

            newerr <- proc$read_error(2000)
            if (length(newerr) && all(nzchar(newerr))) {
                newerr <- gsub("\r", "", newerr, fixed = TRUE)
                if (echo) {
                    cli::cat_line(newerr, col = "red")
                }
                stderr <<- c(stderr, newerr)
            }
        }

        while (proc$is_alive()) {
            polled <- proc$poll_io(200)

            # if output/error, collect it
            if (any(polled == "ready")) get_output(echo)
        }

        # needed to get the exit status
        proc$wait()

        # might still have output
        while (proc$is_incomplete_output() || proc$is_incomplete_error()) {
            proc$poll_io(-1)
            get_output(echo)
        }

        list(
            process = proc,
            exit_status = proc$get_exit_status(),
            stdout = stdout,
            stderr = stderr,
            start_time = start_time,
            end_time = current()
        )
    }
}

get_ver_from_idf_path <- function(path) get_idf_ver(read_lines(path))

get_eplus_loc_from_input <- function(idf, eplus = NULL, register = TRUE) {
    eplus <- eplus %||% as.character(get_ver_from_idf_path(idf))
    if (!length(eplus)) {
        abort(
            paste0(
                "Missing version field in input IDF file '",
                normalizePath(idf),
                "'. ",
                "Failed to determine the version of EnergyPlus to use."
            ),
            "miss_idf_ver"
        )
    }

    eplus_exe(eplus, register = register)
}

# Resolve EnergyPlus executable path in the parent process before spawning a
# background callr worker without mutating the parent's .globals$eplus cache
# when an explicit installation directory or executable path is passed.
resolve_eplus_for_worker <- function(idf, eplus = NULL) {
    get_eplus_loc_from_input(idf, eplus, register = FALSE)
}

get_ver_from_output_string <- function(line) {
    re <- "Program Version,EnergyPlus, Version (\\d{1,2}\\.\\d\\.\\d)-[0-9a-f]+, YMD=\\d+\\.\\d{2}\\.\\d{2} \\d{2}:\\d{2}"
    standardize_ver(regmatches(line, regexec(re, line))[[1L]][2L])
}

# Stage legacy in.<ext> model and weather copies in `dir` for preprocessors and
# EnergyPlus < v8.3.
run__stage_legacy_inputs <- function(model, weather, dir) {
    idf <- NULL
    epw <- NULL
    name_model <- tools::file_path_sans_ext(basename(model))
    ext_model <- tolower(tools::file_ext(model))
    if (tolower(name_model) == "in" && ext_model == "idf") {
        idf <- model
    } else {
        if (ext_model %in% c("epmidf", "expidf")) {
            ext_model <- "idf"
        }
        if (ext_model %in% c("idf", "imf")) {
            idf <- file_copy(model, file.path(dir, sprintf("in.%s", ext_model)))
        }
    }

    if (!is.null(weather)) {
        weather_in <- tools::file_path_sans_ext(basename(weather))
        weather_ext <- tools::file_ext(weather)
        if (tolower(weather_in) != "in") {
            epw <- file_copy(
                weather,
                file.path(dir, sprintf("in.%s", weather_ext))
            )
        }
    }

    list(idf = idf, epw = epw)
}

pre_eplus_command <- function(
    exectuable,
    model,
    weather = NULL,
    output_dir = NULL,
    output_prefix = NULL,
    wait = TRUE,
    echo = TRUE,
    eplus = NULL,
    strict = TRUE,
    legacy = TRUE,
    copy_inputs = TRUE,
    resources = NULL
) {
    assert_flag(wait)
    assert_flag(echo)
    assert_flag(strict)
    assert_flag(legacy)
    assert_flag(copy_inputs)
    run__assert_output_prefix(output_prefix)

    if (!strict) {
        assert_file_exists(model, "r")
    } else {
        assert_file_exists(model, "r", c("idf", "epmidf", "expidf", "imf"))
    }

    model <- normalizePath(model)
    dir_model <- normalizePath(dirname(model))
    file_model <- basename(model)
    name_model <- tools::file_path_sans_ext(file_model)
    ext_model <- tools::file_ext(model)

    if (!is.null(weather)) {
        assert_file_exists(weather, "r", "epw")
        weather <- normalizePath(weather)
        dir_weather <- normalizePath(dirname(weather))
        file_weather <- basename(weather)
    }

    if (!strict) {
        energyplus_exe <- NULL
        if (!is.null(eplus)) {
            energyplus_exe <- eplus_exe(eplus)
        } else {
            l <- read_lines(model, nrows = 1L)$string
            energyplus_exe <- eplus_exe(get_ver_from_output_string(l))
        }
    } else {
        energyplus_exe <- get_eplus_loc_from_input(model, eplus)
    }

    assert_string(output_dir, null.ok = TRUE)
    output_dir <- normalizePath(output_dir %||% dir_model, mustWork = FALSE)
    # nocov start
    if (!dir.exists(output_dir) && !dir.create(output_dir, FALSE, TRUE)) {
        abort(sprintf("Failed to create output directory '%s'.", output_dir))
    }
    # nocov end

    # Validate model, weather, and explicit resource destinations together
    # before copying any input file into output_dir so collisions never
    # overwrite an existing file or resource before aborting.
    if (copy_inputs) {
        has_resources <- !is.null(resources) && length(resources)
        check_src <- character()
        check_dst <- character()
        if (output_dir != dir_model || has_resources) {
            check_src <- c(check_src, model)
            check_dst <- c(check_dst, file.path(output_dir, file_model))
        }
        if (!is.null(weather) && (output_dir != dir_weather || has_resources)) {
            check_src <- c(check_src, weather)
            check_dst <- c(check_dst, file.path(output_dir, file_weather))
        }
        if (has_resources) {
            check_src <- c(check_src, resources)
            check_dst <- c(
                check_dst,
                file.path(output_dir, basename(resources))
            )
        }
        if (length(check_src)) {
            run__assert_safe_copy(check_src, check_dst, "input or resource")
        }
        if (output_dir != dir_model) {
            file_copy(model, file.path(output_dir, file_model))
        }
        if (!is.null(weather) && output_dir != dir_weather) {
            file_copy(weather, file.path(output_dir, file_weather))
        }
    }

    if (is.null(output_prefix)) {
        output_prefix <- tools::file_path_sans_ext(file_model)
    }

    if (is.null(exectuable)) {
        exectuable <- energyplus_exe
    } else {
        exectuable <- do.call(
            path_eplus_processor,
            c(ver = dirname(energyplus_exe), as.list(exectuable), strict = TRUE)
        )
    }

    idf <- NULL
    epw <- NULL

    if (legacy) {
        staged <- run__stage_legacy_inputs(model, weather, dir_model)
        idf <- staged$idf
        epw <- staged$epw
    }

    list(
        energyplus = energyplus_exe,
        exectuable = exectuable,
        model = model,
        weather = weather,
        idf = idf,
        epw = epw,
        output_dir = output_dir,
        output_prefix = output_prefix
    )
}

remove_eplus_in_files <- function(model, weather = NULL) {
    wd <- dirname(model)
    if (tolower(tools::file_path_sans_ext(basename(model))) != "in") {
        ext_model <- tools::file_ext(model)
        if (tolower(ext_model) %in% c("epmidf", "expidf")) {
            ext_model <- "idf"
        }
        unlink(file.path(wd, sprintf("in.%s", ext_model)))
    }

    if (!is.null(weather)) {
        if (tolower(tools::file_path_sans_ext(basename(weather))) != "in") {
            unlink(file.path(wd, sprintf("in.%s", tools::file_ext(weather))))
        }
    }
}

interrupted_msg <- function(exe, idf, epw) {
    sprintf(
        "TERMINATED [%s] --> [IDF] '%s' + [EPW] '%s'",
        exe,
        basename(idf),
        basename(epw %||% "<Empty>")
    )
}

#' @rdname energyplus
#' @keywords internal
#' @export
EPMacro <- function(
    model,
    output_dir = NULL,
    output_prefix = NULL,
    wait = TRUE,
    echo = TRUE,
    eplus = NULL,
    env = NULL
) {
    env <- run__validate_env(env)
    cmd <- pre_eplus_command(
        exectuable = "EPMacro",
        model = model,
        weather = NULL,
        output_dir = output_dir,
        output_prefix = output_prefix,
        wait = wait,
        echo = echo,
        eplus = eplus
    )

    if (!has_ext(model, "imf")) {
        verbose_info(sprintf(
            "Input model has an extension of '.%s' but not '.imf'. Skip...",
            tools::file_ext(model)
        ))
        remove_eplus_in_files(cmd$model)

        return(list(file = NULL, run = NULL))
    }

    path_sim <- function(file) {
        normalizePath(
            file.path(dirname(cmd$model), basename(file)),
            mustWork = FALSE
        )
    }
    path_out <- function(file) {
        normalizePath(
            file.path(cmd$output_dir, basename(file)),
            mustWork = FALSE
        )
    }
    path_out2 <- function(suffix) {
        normalizePath(
            file.path(
                cmd$output_dir,
                sprintf("%s%s", cmd$output_prefix, suffix)
            ),
            mustWork = FALSE
        )
    }

    # handle ouput file renaming
    file_callback <- function() {
        remove_eplus_in_files(cmd$model)

        file <- list()
        file$imf <- path_out(cmd$model)
        file$epmidf <- file_rename_if_exist(
            path_sim("out.idf"),
            path_out2(".epmidf")
        )
        file$epmdet <- file_rename_if_exist(
            path_sim("audit.out"),
            path_out2(".epmdet")
        )
        file
    }

    # only run post processing when running in background
    post_callback <- NULL
    if (!wait) {
        post_callback <- file_callback
    }

    run <- run_command(
        cmd$exectuable,
        wd = dirname(cmd$model),
        wait = wait,
        echo = echo,
        post_callback = post_callback,
        post_name = "file",
        exit_msg = interrupted_msg("EPMacro", cmd$model, cmd$weather),
        env = env
    )

    file <- NULL
    if (wait) {
        file <- file_callback()
    }

    list(file = file, run = run)
}

#' @rdname energyplus
#' @keywords internal
#' @export
ExpandObjects <- function(
    model,
    output_dir = NULL,
    output_prefix = NULL,
    wait = TRUE,
    echo = TRUE,
    eplus = NULL,
    idd = NULL,
    env = NULL
) {
    env <- run__validate_env(env)
    cmd <- pre_eplus_command(
        exectuable = "ExpandObjects",
        model = model,
        weather = NULL,
        output_dir = output_dir,
        output_prefix = output_prefix,
        wait = wait,
        echo = echo,
        eplus = eplus
    )

    if (!is.null(idd)) {
        assert_file_exists(idd, "r", "idd")
    }

    wd <- dirname(cmd$idf)
    path_sim <- function(file) {
        normalizePath(file.path(wd, basename(file)), mustWork = FALSE)
    }
    path_out <- function(file) {
        normalizePath(
            file.path(cmd$output_dir, basename(file)),
            mustWork = FALSE
        )
    }
    path_out2 <- function(suffix) {
        normalizePath(
            file.path(
                cmd$output_dir,
                sprintf("%s%s", cmd$output_prefix, suffix)
            ),
            mustWork = FALSE
        )
    }

    create_energyplus_ini(cmd$energyplus, wd)
    copy_energyplus_idd(cmd$energyplus, wd, idd)

    # handle ouput file renaming
    file_callback <- function() {
        if (tools::file_ext(cmd$model) != "idf") {
            unlink(cmd$idf, expand = FALSE)
        }
        remove_eplus_in_files(cmd$model)

        unlink(path_sim("Energy+.ini"), expand = FALSE)
        if (wd != dirname(cmd$energyplus)) {
            unlink(path_sim("Energy+.idd"), expand = FALSE)
        }

        file <- list()
        file$idf <- path_out(cmd$model)
        file$expidf <- file_rename_if_exist(
            path_sim("expanded.idf"),
            path_out2(".expidf")
        )
        file$basement <- file_rename_if_exist(
            path_sim("BasementGHTIn.idf"),
            path_out("BasementGHTIn.idf")
        )
        file$slab <- file_rename_if_exist(
            path_sim("GHTIn.idf"),
            path_out("GHTIn.idf")
        )
        file$experr <- file_rename_if_exist(
            path_sim("expandedidf.err"),
            path_out2(".experr")
        )
        file
    }

    # only run post processing when running in background
    post_callback <- NULL
    if (!wait) {
        post_callback <- file_callback
    }

    run <- run_command(
        cmd$exectuable,
        wd = dirname(cmd$idf),
        wait = wait,
        echo = echo,
        post_callback = post_callback,
        post_name = "file",
        exit_msg = interrupted_msg("ExpandObjects", cmd$model, cmd$weather),
        env = env
    )

    file <- NULL
    if (wait) {
        file <- file_callback()
    }

    list(file = file, run = run)
}

#' @rdname energyplus
#' @keywords internal
#' @export
Basement <- function(
    model,
    weather,
    output_dir = NULL,
    output_prefix = NULL,
    wait = TRUE,
    echo = TRUE,
    eplus = NULL,
    idd = NULL,
    env = NULL
) {
    env <- run__validate_env(env)
    cmd <- pre_eplus_command(
        exectuable = c("PreProcess", "GrndTempCalc", "Basement"),
        model = model,
        weather = weather,
        output_dir = output_dir,
        output_prefix = output_prefix,
        wait = wait,
        echo = echo,
        eplus = eplus
    )

    if (!is.null(idd)) {
        assert_file_exists(idd, "r", "idd")
    }

    wd <- dirname(cmd$idf)
    path_sim <- function(file) {
        normalizePath(file.path(wd, basename(file)), mustWork = FALSE)
    }
    path_out <- function(file) {
        normalizePath(
            file.path(cmd$output_dir, basename(file)),
            mustWork = FALSE
        )
    }
    path_sim2 <- function(suffix) {
        normalizePath(
            file.path(wd, sprintf("%s%s", cmd$output_prefix, suffix)),
            mustWork = FALSE
        )
    }
    path_out2 <- function(suffix) {
        normalizePath(
            file.path(
                cmd$output_dir,
                sprintf("%s%s", cmd$output_prefix, suffix)
            ),
            mustWork = FALSE
        )
    }

    cmd$idf <- file_rename_if_exist(cmd$idf, path_sim("BasementGHTIn.idf"))

    unlink(path_sim(c(
        "EPObjects.TXT",
        "GrTemp.TXT",
        "TempInit.TXT",
        "RunSolar.TXT",
        "RunINPUT.TXT",
        "RunTGMAVG.TXT",
        "eplusout.end",
        "audit.out",
        "rundebugout.txt",
        "basementout.audit"
    )))

    unlink(path_sim2(c(
        ".audit",
        ".out",
        "_out.idf",
        "_bsmt.csv",
        "_bsmt.audit",
        "_bsmt.out",
        "_out_bsmt.idf"
    )))

    create_energyplus_ini(cmd$energyplus, wd)

    # copy BasementGHT.idd
    idd <- copy_energyplus_idd(cmd$exectuable, wd, idd, "BasementGHT.idd")

    # handle ouput file renaming
    file_callback <- function() {
        remove_eplus_in_files(cmd$model, cmd$weather)
        if (attr(idd, "copied")) {
            unlink(path_sim("BasementGHT.idd"), expand = FALSE)
        }
        unlink(path_sim("Energy+.ini"), expand = FALSE)

        file <- list()
        file$idf <- path_out(cmd$model)
        file$epw <- path_out(cmd$weather)

        file$bsmt_idf <- file_rename_if_exist(
            path_sim("EPObjects.TXT"),
            path_out2("_bsmt.idf")
        )
        file$bsmt_csv <- file_rename_if_exist(
            path_sim("MonthlyResults.csv"),
            path_out2("_bsmt.csv")
        )
        file$bsmt_out <- file_rename_if_exist(
            path_sim("RunINPUT.TXT"),
            path_out2("_bsmt.out")
        )

        if (!file.exists(path_sim("RunDEBUGOUT.TXT"))) {
            file$bsmt_audit <- path_out2("_bsmt.audit")
            write_lines("Basement Audit File", file$bsmt_audit)
        } else {
            file$bsmt_audit <- file_rename(
                path_sim("RunDEBUGOUT.TXT"),
                path_out2("_bsmt.audit")
            )
        }

        if (file.exists(path_sim("audit.out"))) {
            write_lines(
                read_lines(path_sim("audit.out")),
                file$bsmt_audit,
                append = TRUE
            )
        }
        if (file.exists(path_sim("eplusout.err"))) {
            write_lines(
                read_lines(path_sim("eplusout.err")),
                file$bsmt_audit,
                append = TRUE
            )
        }

        unlink(path_sim(c(
            "EPObjects.TXT",
            "GrTemp.TXT",
            "TempInit.TXT",
            "RunSolar.TXT",
            "RunINPUT.TXT",
            "RunTGMAVG.TXT",
            "eplusout.end",
            "audit.out",
            "RunDEBUGOUT.TXT",
            "basementout.audit",
            "eplusout.err"
        )))

        file
    }

    # only run post processing when running in background
    post_callback <- NULL
    if (!wait) {
        post_callback <- file_callback
    }

    run <- run_command(
        cmd$exectuable,
        wd = dirname(cmd$idf),
        wait = wait,
        echo = echo,
        post_callback = post_callback,
        post_name = "file",
        exit_msg = interrupted_msg("Basement", cmd$model, cmd$weather),
        env = env
    )

    file <- NULL
    if (wait) {
        file <- file_callback()
    }

    list(file = file, run = run)
}

#' @rdname energyplus
#' @keywords internal
#' @export
Slab <- function(
    model,
    weather,
    output_dir = NULL,
    output_prefix = NULL,
    wait = TRUE,
    echo = TRUE,
    eplus = NULL,
    idd = NULL,
    env = NULL
) {
    env <- run__validate_env(env)
    cmd <- pre_eplus_command(
        exectuable = c("PreProcess", "GrndTempCalc", "Slab"),
        model = model,
        weather = weather,
        output_dir = output_dir,
        output_prefix = output_prefix,
        wait = wait,
        echo = echo,
        eplus = eplus
    )

    wd <- dirname(cmd$idf)

    path_sim <- function(file) {
        normalizePath(file.path(wd, basename(file)), mustWork = FALSE)
    }
    path_out <- function(file) {
        normalizePath(
            file.path(cmd$output_dir, basename(file)),
            mustWork = FALSE
        )
    }
    path_sim2 <- function(suffix) {
        normalizePath(
            file.path(wd, sprintf("%s%s", cmd$output_prefix, suffix)),
            mustWork = FALSE
        )
    }
    path_out2 <- function(suffix) {
        normalizePath(
            file.path(
                cmd$output_dir,
                sprintf("%s%s", cmd$output_prefix, suffix)
            ),
            mustWork = FALSE
        )
    }

    cmd$idf <- file_rename_if_exist(cmd$idf, path_sim("GHTIn.idf"))

    unlink(path_sim(c(
        "EPObjects.TXT",
        "SLABDBOUT.TXT",
        "SLABINP.TXT",
        "SLABSplit Surface Temps.TXT",
        "eplusout.end",
        "audit.out"
    )))
    unlink(path_sim2(c(".gtp", ".ger", "_slab.gtp", "_slab.ger")))

    create_energyplus_ini(cmd$energyplus, wd)

    # copy SlabGHT.idd
    idd <- copy_energyplus_idd(cmd$exectuable, wd, idd, "SlabGHT.idd")

    # handle ouput file renaming
    file_callback <- function() {
        remove_eplus_in_files(cmd$model, cmd$weather)
        if (attr(idd, "copied")) {
            unlink(path_sim("SlabGHT.idd"), expand = FALSE)
        }
        unlink(path_sim("Energy+.ini"), expand = FALSE)

        file <- list()
        file$idf <- path_out(cmd$model)
        file$epw <- path_out(cmd$weather)

        file$slab_gtp <- file_rename_if_exist(
            path_sim("SLABSurfaceTemps.TXT"),
            path_out2("_slab.gtp")
        )
        file$slab_out <- file_rename_if_exist(
            path_sim("SLABINP.TXT"),
            path_out2("_slab.out")
        )
        file$slab_ger <- file_rename_if_exist(
            path_sim("eplusout.err"),
            path_out2("_slab.ger")
        )

        unlink(path_sim(c(
            "EPObjects.TXT",
            "eplusout.err",
            "SLABDBOUT.TXT",
            "SLABSplit Surface Temps.TXT",
            "eplusout.end",
            "audit.out"
        )))

        file
    }

    # only run post processing when running in background
    post_callback <- NULL
    if (!wait) {
        post_callback <- file_callback
    }

    run <- run_command(
        cmd$exectuable,
        wd = dirname(cmd$idf),
        wait = wait,
        echo = echo,
        post_callback = post_callback,
        post_name = "file",
        exit_msg = interrupted_msg("Slab", cmd$model, cmd$weather),
        env = env
    )

    file <- NULL
    if (wait) {
        file <- file_callback()
    }

    list(file = file, run = run)
}

# Internal EnergyPlus execution engine shared by public EnergyPlus() (which
# copies inputs into output_dir when distinct) and default_sim_runner_adapter()
# (which writes outputs into an isolated EPTEMP/_eplus_out directory without
# duplicating staged inputs).
run__energyplus_exec <- function(
    model,
    weather,
    output_dir = NULL,
    output_prefix = NULL,
    output_suffix = c("C", "L", "D"),
    wait = TRUE,
    echo = TRUE,
    annual = FALSE,
    design_day = FALSE,
    idd = NULL,
    eplus = NULL,
    backend = "cli",
    copy_inputs = TRUE,
    env = NULL
) {
    assert_flag(copy_inputs)
    env <- run__validate_env(env)
    configuration <- run__backend(backend)
    backend <- configuration$engine
    api_setup <- configuration$setup
    run__assert_output_prefix(output_prefix)
    if (backend == "api" && !wait) {
        eplus <- resolve_eplus_for_worker(model, eplus)
        # Orchestration returns a normal R process; live API objects stay in its engine child.
        runner <- run_command(
            function(...) {
                result <- run__energyplus_exec(..., wait = TRUE)
                result$run$process <- NULL
                result
            },
            list(
                model = model,
                weather = weather,
                output_dir = output_dir,
                output_prefix = output_prefix,
                output_suffix = output_suffix,
                echo = echo,
                annual = annual,
                design_day = design_day,
                idd = idd,
                eplus = eplus,
                backend = api_setup %||% backend,
                copy_inputs = copy_inputs,
                env = env
            ),
            wd = tempdir(),
            wait = FALSE,
            echo = echo,
            call_r = TRUE,
            kill_tree = TRUE,
            env = env
        )
        return(list(file = NULL, run = runner, backend = backend))
    }
    assert_flag(annual)
    assert_flag(design_day)
    output_suffix <- match.arg(output_suffix)

    cmd <- pre_eplus_command(
        exectuable = NULL,
        model = model,
        weather = weather,
        output_dir = output_dir,
        output_prefix = output_prefix,
        wait = wait,
        echo = echo,
        eplus = eplus,
        legacy = FALSE,
        copy_inputs = copy_inputs
    )

    eplus_ver <- get_ver_from_eplus_path(dirname(cmd$energyplus))
    if (backend == "api") {
        run__api_version(eplus_ver)
    }
    # just for test purpose
    legacy <- getOption("eplusr.eplus_legacy", eplus_ver < "8.3")

    # cannot set annual and design_day if energy
    if (any(annual, design_day) && legacy) {
        abort(
            paste0(
                "Currently, 'annual' and 'design_day' options are only supported when running IDFs of EnergyPlus v8.3 and above. ",
                "This is because those options are only implemented in EnergyPlus command line interface ",
                "which is available only in EnergyPlus v8.3 and above. ",
                "You can update the version of your model using 'transition()' or 'version_updater()' and try again."
            ),
            "eplus_ver_not_supported"
        )
    }

    # cannot set both annual and design_day
    if (annual && design_day) {
        abort(
            "Cannot force both design-day and annual simulations",
            "both_ddy_annual"
        )
    }

    wd_model <- dirname(cmd$model)
    if (legacy) {
        staged <- run__stage_legacy_inputs(cmd$model, cmd$weather, wd_model)
        cmd$idf <- staged$idf
        cmd$epw <- staged$epw
    }

    protected_in <- run__expand_path_keys(c(
        cmd$model,
        cmd$weather,
        cmd$idf,
        cmd$epw
    ))

    # clean up working directory only when legacy or writing directly into it
    # so isolated EPTEMP output subdirectories never delete staged resources
    if (
        legacy ||
            identical(
                run__path_key(wd_model),
                run__path_key(cmd$output_dir)
            )
    ) {
        .clean_wd(cmd$idf %||% cmd$model, "L", exclude_keys = protected_in)
    }

    # get all legacy EnergyPlus output file names
    legacy_files <- get_eplus_output_name(NULL, "L")

    # get all targeted EnergyPlus output file names
    out_files <- get_eplus_output_name(cmd$output_prefix, output_suffix)

    # exclude EPMacro and ExpandObjects outputs before cleanup so preprocessor
    # inputs (.epmidf/.expidf) in output_dir are never deleted
    out_files <- out_files[
        !names(out_files) %in% c("epmidf", "epmdet", "expidf", "experr")
    ]
    legacy_files <- legacy_files[names(legacy_files) %in% names(out_files)]

    # remove all old output files in the output directory
    old_out <- file.path(cmd$output_dir, unlist(out_files, use.names = FALSE))
    old_out <- old_out[!(run__path_key(old_out) %chin% protected_in)]
    unlink(old_out, expand = FALSE)

    clean_idf_dir <- NULL
    launched_bg <- FALSE
    on.exit(
        if (!launched_bg && !is.null(clean_idf_dir)) {
            unlink(
                clean_idf_dir,
                recursive = TRUE,
                force = TRUE,
                expand = FALSE
            )
        },
        add = TRUE
    )

    # handle EnergyPlus < v8.3 where there is no EnergyPlus command line
    # interface
    if (legacy) {
        args <- NULL

        wd <- wd_model

        # create ini file in and copy idd
        create_energyplus_ini(cmd$energyplus, wd)
        idd <- copy_energyplus_idd(cmd$energyplus, wd, idd)

        # handle ouput file renaming
        file_callback <- function() {
            remove_eplus_in_files(cmd$model, cmd$weather)
            if (attr(idd, "copied")) {
                unlink(file.path(wd, "Energy+.idd"), expand = FALSE)
            }
            unlink(file.path(wd, "Energy+.ini"), expand = FALSE)

            # manually handle file renaming
            file <- lapply(seq_along(legacy_files), function(i) {
                from <- file.path(wd, legacy_files[[i]])
                to <- file.path(cmd$output_dir, out_files[[i]])
                files <- file_rename_if_exist(from, to)
                files <- files[!is.na(files)]
                if (!length(files)) {
                    files <- NA_character_
                }
                files
            })
            names(file) <- names(out_files)

            file
        }
    } else {
        if (output_suffix == "L") {
            cmd$output_prefix <- "eplus"
        }

        args <- c(
            "--output-directory",
            cmd$output_dir,
            "--output-prefix",
            cmd$output_prefix,
            "--output-suffix",
            output_suffix
        )

        if (annual) {
            args <- c(args, "--annual")
        }
        if (design_day) {
            args <- c(args, "--design-day")
        }
        if (!is.null(idd)) {
            args <- c(args, "--idd", normalizePath(idd, mustWork = FALSE))
        }
        if (!is.null(weather)) {
            args <- c(
                args,
                "--weather",
                normalizePath(weather, mustWork = FALSE)
            )
        }

        # NOTE: if input file has an extension of 'epmidf' or 'expidf', copy it
        # as '.idf' inside a private temporary directory so sibling '<name>.idf'
        # files in dirname(model) are never overwritten or deleted
        model <- cmd$model
        if (tolower(tools::file_ext(model)) %in% c("epmidf", "expidf")) {
            clean_idf_dir <- tempfile("eplus-idf-")
            dir.create(clean_idf_dir, recursive = TRUE, showWarnings = FALSE)
            model <- file_copy(
                model,
                file.path(
                    clean_idf_dir,
                    sprintf(
                        "%s.idf",
                        tools::file_path_sans_ext(basename(model))
                    )
                )
            )
        }

        args <- c(args, model)

        file_callback <- function() {
            if (!is.null(clean_idf_dir)) {
                unlink(
                    clean_idf_dir,
                    recursive = TRUE,
                    force = TRUE,
                    expand = FALSE
                )
            }
            file <- list()
            idf_dir <- if (copy_inputs) cmd$output_dir else dirname(cmd$model)
            file$idf <- normalizePath(file.path(idf_dir, basename(cmd$model)))
            if (!is.null(cmd$weather)) {
                epw_dir <- if (copy_inputs) {
                    cmd$output_dir
                } else {
                    dirname(cmd$weather)
                }
                file$epw <- normalizePath(file.path(
                    epw_dir,
                    basename(cmd$weather)
                ))
            }
            out <- lapply(out_files, function(files) {
                files <- file.path(cmd$output_dir, files)
                files <- files[file.exists(files)]
                if (!length(files)) {
                    NA_character_
                } else {
                    normalizePath(files)
                }
            })

            c(file, out)
        }
    }

    # only run post processing when running in background
    post_callback <- NULL
    if (!wait) {
        post_callback <- file_callback
    }

    run <- if (backend == "api") {
        run__api_command(
            dirname(cmd$energyplus),
            args,
            wd_model,
            echo,
            api_setup,
            env = env
        )
    } else {
        run_command(
            cmd$exectuable,
            args,
            wd = wd_model,
            wait = wait,
            echo = echo,
            post_callback = post_callback,
            post_name = "file",
            exit_msg = interrupted_msg("EnergyPlus", cmd$model, cmd$weather),
            env = env
        )
    }
    if (!wait) {
        launched_bg <- TRUE
    }

    file <- NULL
    if (wait) {
        file <- file_callback()
    }

    list(file = file, run = run, backend = backend)
}

#' @rdname energyplus
#' @keywords internal
#' @export
EnergyPlus <- function(
    model,
    weather,
    output_dir = NULL,
    output_prefix = NULL,
    output_suffix = c("C", "L", "D"),
    wait = TRUE,
    echo = TRUE,
    annual = FALSE,
    design_day = FALSE,
    idd = NULL,
    eplus = NULL,
    backend = "cli",
    env = NULL
) {
    run__energyplus_exec(
        model = model,
        weather = weather,
        output_dir = output_dir,
        output_prefix = output_prefix,
        output_suffix = output_suffix,
        wait = wait,
        echo = echo,
        annual = annual,
        design_day = design_day,
        idd = idd,
        eplus = eplus,
        backend = backend,
        copy_inputs = TRUE,
        env = env
    )
}

#' @rdname energyplus
#' @keywords internal
#' @export
convertESOMTR <- function(
    eso,
    output_dir = NULL,
    output_prefix = NULL,
    rules = NULL,
    wait = TRUE,
    echo = TRUE,
    eplus = NULL,
    env = NULL
) {
    env <- run__validate_env(env)
    assert_file_exists(eso, "r", c("eso", "mtr"))

    cmd <- pre_eplus_command(
        exectuable = c("PostProcess", "convertESOMTRpgm", "convertESOMTR"),
        model = eso,
        weather = NULL,
        output_dir = output_dir,
        output_prefix = output_prefix,
        wait = wait,
        echo = echo,
        eplus = eplus,
        strict = FALSE
    )

    wd <- normalizePath(dirname(cmd$model))
    path_sim <- function(file) {
        normalizePath(file.path(wd, basename(file)), mustWork = FALSE)
    }
    path_out <- function(file) {
        normalizePath(
            file.path(cmd$output_dir, basename(file)),
            mustWork = FALSE
        )
    }
    path_out2 <- function(suffix) {
        normalizePath(
            file.path(
                cmd$output_dir,
                sprintf("%s%s", cmd$output_prefix, suffix)
            ),
            mustWork = FALSE
        )
    }

    if (is.null(rules)) {
        rules <- normalizePath(
            file.path(dirname(cmd$exectuable), "convert.txt"),
            mustWork = TRUE
        )
        rules_copied <- TRUE
    } else {
        rules <- normalizePath(assert_file_exists(rules, "r"))
        rules_copied <- tolower(basename(rules)) != "convert.txt" ||
            normalizePath(dirname(rules)) != wd
    }
    # copy conversion rules into the working directory
    rules <- file_copy(rules, path_sim("convert.txt"))

    # copy eso file
    ext <- tools::file_ext(cmd$model)
    eso <- sprintf("eplusout.%s", ext)
    if (eso_copied <- basename(cmd$model) != eso) {
        eso <- file_copy(cmd$model, path_sim(sprintf("eplusout.%s", ext)))
    }

    # handle ouput file renaming
    file_callback <- function() {
        file <- list()
        file$eso <- NA_character_
        file$mtr <- NA_character_
        file$ipeso <- NA_character_
        file$ipmtr <- NA_character_
        file$iperr <- NA_character_

        if (ext == "eso") {
            file$eso <- path_out(cmd$model)
        } else {
            file$mtr <- path_out(cmd$model)
        }

        if (rules_copied) {
            unlink(rules, expand = FALSE)
        }

        if (file.exists(path_sim("ip.eso"))) {
            if (eso_copied) {
                unlink(path_sim("eplusout.eso"), expand = FALSE)
            }
            file$ipeso <- file_rename(path_sim("ip.eso"), path_out2(".ipeso"))
        }

        if (file.exists(path_sim("ip.mtr"))) {
            if (eso_copied) {
                unlink(path_sim("eplusout.mtr"), expand = FALSE)
            }
            file$ipmtr <- file_rename(path_sim("ip.mtr"), path_out2(".ipmtr"))
        }

        if (file.exists(path_sim("ip.err"))) {
            file$iperr <- file_rename(path_sim("ip.err"), path_out2(".iperr"))
        }

        file
    }

    # only run post processing when running in background
    post_callback <- NULL
    if (!wait) {
        post_callback <- file_callback
    }

    run <- run_command(
        cmd$exectuable,
        wd = wd,
        wait = wait,
        echo = echo,
        post_callback = post_callback,
        post_name = "file",
        exit_msg = interrupted_msg("convertESOMTR", cmd$model, cmd$weather),
        env = env
    )

    file <- NULL
    if (wait) {
        file <- file_callback()
    }

    list(file = file, run = run)
}

#' @rdname energyplus
#' @keywords internal
#' @export
ReadVarsESO <- function(
    eso,
    output_dir = NULL,
    output_prefix = NULL,
    output_suffix = c("C", "L", "D"),
    max_col = NULL,
    wait = TRUE,
    echo = TRUE,
    eplus = NULL,
    env = NULL
) {
    env <- run__validate_env(env)
    assert_file_exists(eso, "r", c("eso", "mtr", "ipeso", "ipmtr"))
    output_suffix <- match.arg(output_suffix)

    max_col <- assert_int(
        max_col,
        lower = 1L,
        upper = 250L,
        null.ok = TRUE,
        coerce = TRUE
    )
    if (is.null(max_col)) {
        max_col <- "unlimited"
    }

    cmd <- pre_eplus_command(
        exectuable = c("PostProcess", "ReadVarsESO"),
        model = eso,
        weather = NULL,
        output_dir = output_dir,
        output_prefix = output_prefix,
        wait = wait,
        echo = echo,
        eplus = eplus,
        strict = FALSE
    )

    wd <- dirname(cmd$model)
    path_sim <- function(file) {
        normalizePath(file.path(wd, basename(file)), mustWork = FALSE)
    }
    path_out <- function(file) {
        normalizePath(
            file.path(cmd$output_dir, basename(file)),
            mustWork = FALSE
        )
    }
    path_out2 <- function(suffix) {
        normalizePath(
            file.path(
                cmd$output_dir,
                sprintf("%s%s", cmd$output_prefix, suffix)
            ),
            mustWork = FALSE
        )
    }

    # file name without extension
    nm <- tools::file_path_sans_ext(basename(cmd$model))
    ext_in <- tools::file_ext(cmd$model)
    # handle eso and mtr after convertESOMTR
    ext_in <- switch(ext_in, ipeso = "eso", ipmtr = "mtr", ext_in)

    # copy files
    if (copied <- basename(cmd$model) != sprintf("eplusout.%s", ext_in)) {
        eso <- file_copy(cmd$model, path_sim(sprintf("eplusout.%s", ext_in)))
    }

    out <- get_eplus_output_name(cmd$output_prefix, output_suffix)

    if (ext_in == "eso") {
        ext <- "rvi"
        inp <- "eplusout.inp"
        csv <- out$variable
    } else {
        ext <- "mvi"
        inp <- "eplusmtr.inp"
        csv <- out$meter
    }

    # copy inp file if exists
    if (file.exists(inp_in <- path_sim(sprintf("%s.%s", nm, ext)))) {
        inp <- file_copy(inp_in, path_sim(inp))
        # create a temporary rvi if eplusout.inp does not exist
    } else {
        inp <- path_sim(inp)
        write_lines(c(sprintf("eplusout.%s", ext_in), csv, ""), inp)
    }

    # handle ouput file renaming
    file_callback <- function() {
        file <- list()
        file$eso <- NA_character_
        file$mtr <- NA_character_
        file$variable <- NA_character_
        file$meter <- NA_character_
        file$rvaudit <- NA_character_

        if (ext_in == "eso") {
            file$eso <- path_out(cmd$model)
        } else {
            file$mtr <- path_out(cmd$model)
        }

        if (copied) {
            unlink(eso, expand = FALSE)
        }

        unlink(inp, expand = FALSE)

        if (file.exists(path_sim(csv))) {
            csv <- file_rename(path_sim(csv), path_out(csv))
            if (ext_in == "eso") {
                file$variable <- csv
            } else {
                file$meter <- csv
            }
        }

        if (file.exists(path_sim("readvars.audit"))) {
            file$rvaudit <- file_rename(
                path_sim("readvars.audit"),
                path_out2(".rvaudit")
            )
        }

        file
    }

    # only run post processing when running in background
    post_callback <- NULL
    if (!wait) {
        post_callback <- file_callback
    }

    run <- run_command(
        cmd$exectuable,
        c(basename(inp), max_col),
        wd = wd,
        wait = wait,
        echo = echo,
        post_callback = post_callback,
        post_name = "file",
        exit_msg = interrupted_msg("ReadVarsESO", cmd$model, cmd$weather),
        env = env
    )

    file <- NULL
    if (wait) {
        file <- file_callback()
    }

    list(file = file, run = run)
}

#' @rdname energyplus
#' @keywords internal
#' @export
HVAC_Diagram <- function(
    bnd,
    output_dir = NULL,
    output_prefix = NULL,
    wait = TRUE,
    echo = TRUE,
    eplus = NULL,
    env = NULL
) {
    env <- run__validate_env(env)
    assert_file_exists(bnd, "r", "bnd")

    cmd <- pre_eplus_command(
        exectuable = c("PostProcess", "HVAC-Diagram"),
        model = bnd,
        weather = NULL,
        output_dir = output_dir,
        output_prefix = output_prefix,
        wait = wait,
        echo = echo,
        eplus = eplus,
        strict = FALSE
    )

    wd <- dirname(cmd$model)
    path_sim <- function(file) {
        normalizePath(file.path(wd, basename(file)), mustWork = FALSE)
    }
    path_out <- function(file) {
        normalizePath(
            file.path(cmd$output_dir, basename(file)),
            mustWork = FALSE
        )
    }
    path_out2 <- function(suffix) {
        normalizePath(
            file.path(
                cmd$output_dir,
                sprintf("%s%s", cmd$output_prefix, suffix)
            ),
            mustWork = FALSE
        )
    }

    if (copied <- basename(cmd$model) != "eplusout.bnd") {
        bnd <- file_copy(cmd$model, path_sim("eplusout.bnd"))
    }

    # handle ouput file renaming
    file_callback <- function() {
        file <- list()
        file$bnd <- path_out(cmd$model)
        file$svg <- NA_character_

        if (copied) {
            unlink(bnd, expand = FALSE)
        }

        if (file.exists(path_sim("eplusout.svg"))) {
            file$svg <- file_rename(path_sim("eplusout.svg"), path_out2(".svg"))
        }

        file
    }

    # only run post processing when running in background
    post_callback <- NULL
    if (!wait) {
        post_callback <- file_callback
    }

    run <- run_command(
        cmd$exectuable,
        wd = wd,
        wait = wait,
        echo = echo,
        post_callback = post_callback,
        post_name = "file",
        exit_msg = interrupted_msg("HVAC-Diagram", cmd$model, cmd$weather),
        env = env
    )

    file <- NULL
    if (wait) {
        file <- file_callback()
    }

    list(file = file, run = run)
}

#' Run EnergyPlus and its various processors
#'
#' @details
#'
#' `EPMacro()` calls the EnergyPlus EPMacro processor.
#'
#' `ExpandObjects()` calls the EnergyPlus ExpandObjects processor.
#'
#' `Basement()` calls the EnergyPlus Basement preprocessor.
#'
#' `Slab()` calls the EnergyPlus Slab preprocessor.
#'
#' `EnergyPlus()` calls EnergyPlus itself.
#'
#' `convertESOMTR()` calls EnergyPlus convertESOMTR post-processor.
#'
#' `ReadVarsESO()` calls EnergyPlus ReadVarsESO post-processor.
#'
#' `HVAC_Diagram()` calls EnergyPlus HVAC-Diagram post-processor.
#'
#' `energyplus()` is the one which correctly chains all the steps that call
#' those pre- and post- processors to form a complete EnergyPlus simulation.
#'
#' @note
#'
#' `energyplus()` can only run in waiting mode.
#'
#' @param model \[`character(1)`\]\cr
#' A path of an EnergyPlus IDF or IMF file.
#'
#' @param eso \[`character(1)`\]\cr
#' A path of an EnergyPlus standard output (`.eso`) or EnergyPlus meter output
#' (`.mtr`) file.
#'
#' @param bnd \[`character(1)`\]\cr
#' A path of an EnergyPlus branch node details (`.bnd`) file.
#'
#' @param weather \[`character(1)` or `NULL`\]\cr
#' A path of an EnergyPlus weather (EPW) file. If `NULL`, design-day-only
#' simulation is triggered, regardless of the `design_day` value.
#'
#' @param output_dir \[`character(1)` or `NULL`\]\cr
#' Output directory of EnergyPlus simulation outputs. If `NULL`, the directory
#' where the input `model` locates is used. Default: `NULL`.
#'
#' @param output_prefix \[`character(1)` or `NULL`\]\cr
#' Prefix for EnergyPlus output file names. If `NULL`, the input `model` file
#' name is used.  Default: `NULL`.
#'
#' @param output_suffix \[`character(1)`\]\cr
#' Suffix style for EnergyPlus output file names. Should be one of the
#' followings:
#'
#' - `C`: **Capital**, e.g. `eplusTable.csv`. This is the default.
#' - `L`: **Legacy**, e.g. `eplustbl.csv`.
#' - `D`: **Dash**, e.g. `eplus-table.csv`.
#'
#' @param epmacro \[`logical(1)`\]\cr
#' If `TRUE`, EPMacro processor is called prior to simulation. Only applicable
#' if input file is an `IMF` file. Default: `TRUE`.
#'
#' @param expand_obj \[`logical(1)`\]\cr
#' If `TRUE`, ExpandObjects processor is called prior to simulation. Should be
#' `TRUE` if calling Basement or Slab preprocessors is desired. Default: `TRUE`.
#'
#' @param annual \[`logical(1)`\]\cr
#' If `TRUE`, annual simulation is forced. Currently, only support EnergyPlus >=
#' v8.3. Note that `annual` and `design_day` cannot both be `TRUE`. Default:
#' `FALSE`.
#'
#' @param design_day \[`logical(1)`\]\cr
#' If `TRUE`, design-day-only simulation is forced. Currently, only support
#' EnergyPlus >= v8.3. Note that `annual` and `design_day` cannot both be
#' `TRUE`. Default: `FALSE`.
#'
#' @param eso_to_ip \[`logical(1)`\]\cr
#' If `TRUE`, convertESOMTR post-processor is called after simulation to convert
#' the units of data in `eso` file from SI units to IP units. Default: `FALSE`.
#'
#' @param readvars \[`logical(1)`\]\cr
#' If `TRUE`, ReadVarsESO post-processor is called after simulation. When
#' omitted, the effective default follows `output`: `TRUE` for `"default"` and
#' custom profiles requesting `"csv"`, `"variable"`, `"meter"`, or `"rvaudit"`,
#' and `FALSE` for `"minimal"`, `"bare"`, and other custom profiles. Passing
#' `TRUE` or `FALSE` explicitly overrides whether `ReadVarsESO` runs without
#' changing which output file types `output` retains.
#'
#' @param echo \[`logical(1)`\]\cr
#' Whether to show standard output and error from EnergyPlus and its pre- and
#' post- processors. Default: `TRUE`.
#'
#' @param wait \[`logical(1)`\]\cr
#' If `FALSE`, simulation is run in the background and a [processx::process]
#' object is returned. Extra steps are needed to collect the results after the
#' process completes.
#'
#' @param idd \[`character(1)` or `NULL`\]\cr
#' The full path of EnergyPlus IDD (Input Data Dictionary). If `NULL`,
#' `Energy+.idd` file in EnergyPlus installation directory is used. Default:
#' `NULL`.
#'
#' @param eplus \[`character(1)` or `NULL`\]\cr
#' An EnergyPlus version or a path of EnergyPlus installation directory. If
#' `NULL`, the version of EnergyPlus to use is determined by the version of
#' input `model`. Default: `NULL`.
#'
#' @param resources \[`character()` or `NULL`\]\cr
#' Any external file dependencies that EnergyPlus will use for simulation. If
#' not `NULL`, files will be copied to the output directory. Default: `NULL`.
#'
#' @param backend Simulation engine: `"cli"` (default), experimental `"api"`,
#'   or an initialization `function(api, state)` which selects the API engine.
#'   The API backend supports stock EnergyPlus 9.4 through 26.2 and creates a fresh R process
#'   for each engine run. Preprocessing and result collection use the same pipeline.
#'   A function is executed once in the engine worker
#'   before simulation. Register requests and callbacks using the supplied managed
#'   objects. Capture serializable lexical configuration in a self-contained closure;
#'   Live API objects and native pointers cannot be transferred. The return value is ignored.
#'   Controller failures and worker interrupts yield failed
#'   results with condition metadata; an explicit stop yields a stopped result.
#'   Results record the resolved `"cli"` or `"api"` backend; API results also carry
#'   `$api` metadata. Existing CLI result fields
#'   remain available. Job orchestration may use additional R processes.
#'
#' @param output \[`character()`\]\cr
#'   Simulation output profile controlling which EnergyPlus output files are
#'   moved from the temporary simulation directory into `output_dir` and which
#'   post-processors run. Should be one of:
#'   - `"default"`: Keep all native EnergyPlus outputs and preserve existing
#'     defaults (`readvars = TRUE` and `HVAC_Diagram` when `.bnd` exists).
#'   - `"minimal"`: Keep `c("sql", "err", "rdd", "mdd")`, default `readvars` to
#'     `FALSE` (unless explicitly supplied), and skip `HVAC_Diagram`.
#'   - `"bare"`: Keep `c("sql", "err")`, default `readvars` to `FALSE` (unless
#'     explicitly supplied), and skip `HVAC_Diagram`.
#'   - A non-empty character vector of specific output types (e.g.
#'     `c("sql", "err", "eio")`), keeping only the requested types, running
#'     `ReadVarsESO` by default only when `"csv"`, `"variable"`, `"meter"`, or
#'     `"rvaudit"` is requested, and running `HVAC_Diagram` only when `"svg"` is
#'     requested.
#'     Supported types include `"sql"`, `"sqlite_err"`, `"err"`, `"rdd"`,
#'     `"mdd"`, `"csv"`, `"variable"`, `"meter"`, `"mtr"`, `"eso"`, `"eio"`,
#'     `"table"`, `"json"`, `"audit"`, `"zsz"`, `"ssz"`, `"spsz"`, `"psz"`,
#'     `"dxf"`, `"bnd"`, `"svg"`, `"mtd"`, `"end"`, `"shd"`, `"shading"`,
#'     `"dfs"`, `"glhe"`, `"delight"`, `"edd"`, `"dbg"`, `"perflog"`, `"sln"`,
#'     `"sci"`, `"wrl"`, `"screen"`, `"map"`, `"ads"`, `"rvaudit"`, `"log"`,
#'     `"ipeso"`, `"ipmtr"`, `"iperr"`, `"epmidf"`, `"epmdet"`, `"expidf"`,
#'     `"experr"`, `"bsmt"`, and `"slab"`; aliases `"sqlite"` (`"sql"`),
#'     `"tabular"` (`"table"`), `"extshd"` (`"shading"`), `"zone_sizing"`
#'     (`"zsz"`), `"system_sizing"` (`"ssz"`), `"space_sizing"` (`"spsz"`),
#'     and `"plant_sizing"` / `"plant_component_sizing"` (`"psz"`) are also
#'     accepted.
#'   On EnergyPlus v9.4+, `OutputControl:Files` is configured in the temporary
#'   simulation copy of the IDF (with `Output EIO` kept enabled internally when
#'   `"sql"` is requested so SQLite `InitializationSummary` tables remain
#'   complete). For non-default profiles, pre-existing files in `output_dir`
#'   are not speculatively cleaned before running; only requested outputs
#'   produced in the temporary simulation directory are moved into `output_dir`
#'   (overwriting matching non-protected outputs). Across all profiles,
#'   execution aborts before overwriting protected input models, weather files,
#'   `resources`, or IDF external file dependencies. Default: `"default"`.
#'
#' @param env \[`character()` or `NULL`\]\cr
#'   Optional named character vector of per-call environment variable overrides
#'   forwarded to spawned EnergyPlus CLI processes (including pre- and
#'   post-processors) and `callr` background or API workers (for example,
#'   `c(OMP_NUM_THREADS = "1")`). Overrides are merged on top of the inherited
#'   environment (preserving `PATH`, `R_LIBS`, and `EPLUSR_*`); names must be
#'   non-missing, non-empty, and unique, `""` sets an empty value, and
#'   `NA_character_` unsets the variable in the spawned subprocess. Default:
#'   `NULL`.
#'
#' @keywords internal
#' @return
#'
#' Functions except for `energyplus()` return a list containing:
#'
#' - `file`: a named list of full paths of output files
#' - `run`: a named list of outputs from the process.
#'   `EnergyPlus()` also returns `backend`, the resolved engine name.
#'
#' `energyplus()` returns a list containing:
#'
#' - `version`: EnergyPlus [version][numeric_version()] used
#' - `energyplus`: EnergyPlus installation directory
#' - `start_time`: a [POSIXct()] giving the local time when the simulation
#'   starts
#' - `end_time`: a [POSIXct()] giving the local time when the simulation ends
#' - `output_dir`: full path of output directory of simulation outputs
#' - `file`: a named list of relative paths of output files under `output_dir`
#' - `run`: a [data.table][data.table::data.table()] of each outputs from the
#'   all called processes
#' - `backend`: the resolved engine name, `"cli"` or `"api"`
#' - `api`: native identity and outcome metadata, present only for the API engine
#'
#' @export
energyplus <- function(
    model,
    weather,
    output_dir = NULL,
    output_prefix = NULL,
    output_suffix = c("C", "L", "D"),
    epmacro = TRUE,
    expand_obj = TRUE,
    annual = FALSE,
    design_day = FALSE,
    eso_to_ip = FALSE,
    readvars = TRUE,
    echo = TRUE,
    wait = TRUE,
    idd = NULL,
    eplus = NULL,
    resources = NULL,
    backend = "cli",
    output = "default",
    env = NULL
) {
    env <- run__validate_env(env)
    configuration <- run__backend(backend)
    backend <- configuration$engine
    api_setup <- configuration$setup
    assert_flag(wait)
    if (!missing(readvars)) {
        assert_flag(readvars)
    }
    run__assert_output_prefix(output_prefix)
    profile <- run__output_profile(
        output,
        readvars = if (missing(readvars)) NULL else readvars
    )

    if (wait) {
        run_energyplus(
            model = model,
            weather = weather,
            output_dir = output_dir,
            output_prefix = output_prefix,
            output_suffix = output_suffix,
            epmacro = epmacro,
            expand_obj = expand_obj,
            annual = annual,
            design_day = design_day,
            eso_to_ip = eso_to_ip,
            readvars = profile$readvars,
            echo = echo,
            idd = idd,
            eplus = eplus,
            resources = resources,
            backend = api_setup %||% backend,
            output = profile,
            env = env
        )
    } else {
        eplus <- resolve_eplus_for_worker(model, eplus)
        run_command(
            function(...) energyplus(...),
            args = list(
                model = model,
                weather = weather,
                output_dir = output_dir,
                output_prefix = output_prefix,
                output_suffix = output_suffix,
                epmacro = epmacro,
                expand_obj = expand_obj,
                annual = annual,
                design_day = design_day,
                eso_to_ip = eso_to_ip,
                readvars = profile$readvars,
                echo = echo,
                idd = idd,
                eplus = eplus,
                resources = resources,
                backend = api_setup %||% backend,
                output = profile,
                env = env
            ),
            wd = tempdir(),
            call_r = TRUE,
            wait = FALSE,
            kill_tree = backend == "api",
            env = env
        )$process
    }
}
default_sim_runner_adapter <- function() {
    list(
        pre_command = function(
            model,
            weather,
            output_dir,
            output_prefix,
            echo,
            eplus,
            resources = NULL
        ) {
            pre_eplus_command(
                exectuable = NULL,
                model = model,
                weather = weather,
                output_dir = output_dir,
                output_prefix = output_prefix,
                echo = echo,
                eplus = eplus,
                legacy = FALSE,
                resources = resources
            )
        },
        eplus_version = function(energyplus_exe) {
            get_ver_from_eplus_path(dirname(energyplus_exe))
        },
        EPMacro = EPMacro,
        ExpandObjects = ExpandObjects,
        Basement = Basement,
        Slab = Slab,
        # Pipeline adapter wrapper that launches EnergyPlus into the isolated
        # EPTEMP/_eplus_out directory without re-copying inputs already staged
        # by pre_eplus_command().
        EnergyPlus = function(
            model,
            weather,
            output_dir = NULL,
            output_prefix = NULL,
            output_suffix = c("C", "L", "D"),
            wait = TRUE,
            echo = TRUE,
            annual = FALSE,
            design_day = FALSE,
            idd = NULL,
            eplus = NULL,
            backend = "cli",
            env = NULL
        ) {
            run__energyplus_exec(
                model = model,
                weather = weather,
                output_dir = output_dir,
                output_prefix = output_prefix,
                output_suffix = output_suffix,
                wait = wait,
                echo = echo,
                annual = annual,
                design_day = design_day,
                idd = idd,
                eplus = eplus,
                backend = backend,
                copy_inputs = FALSE,
                env = env
            )
        },
        convertESOMTR = convertESOMTR,
        ReadVarsESO = ReadVarsESO,
        HVAC_Diagram = HVAC_Diagram,
        poll = processx::poll
    )
}

sim_proc_is_alive <- function(p) {
    !is.null(p) && is.function(p$is_alive) && isTRUE(p$is_alive())
}

sim_proc_kill <- function(p) {
    if (is.null(p)) {
        return(FALSE)
    }
    killed <- FALSE
    if (is.function(p$kill_tree)) {
        res <- tryCatch(p$kill_tree(), error = function(e) NULL)
        killed <- if (is.logical(res)) {
            isTRUE(res)
        } else {
            is.numeric(res) && length(res) > 0L
        }
        if (killed && is.function(p$wait)) {
            tryCatch(p$wait(timeout = 500L), error = function(e) NULL)
        }
    }
    if ((!killed || sim_proc_is_alive(p)) && is.function(p$kill)) {
        k <- tryCatch(isTRUE(p$kill()), error = function(e) FALSE)
        killed <- killed || k
    }
    killed
}

sim_proc_close_poll <- function(p) {
    if (is.null(p) || !is.function(p$get_poll_connection)) {
        return(invisible(NULL))
    }
    tryCatch(
        {
            conn <- p$get_poll_connection()
            if (!is.null(conn)) close(conn)
        },
        error = function(e) NULL
    )
    invisible(NULL)
}

ep_pipeline_cleanup <- function(pipe) {
    if (is.null(pipe)) {
        return(invisible(NULL))
    }
    if (!is.null(pipe$active_res) && !is.null(pipe$active_res$run$process)) {
        sim_proc_close_poll(pipe$active_res$run$process)
        pipe$active_res$run$process <- NULL
    }
    if (isTRUE(pipe$cleaned)) {
        return(invisible(NULL))
    }
    sim_dir <- if (!is.null(pipe$cmd)) pipe$cmd$sim_dir else NULL
    if (!is.null(sim_dir) && dir.exists(sim_dir)) {
        unlink(
            pipe$path_sim("tmp-fmus"),
            recursive = TRUE,
            force = TRUE,
            expand = FALSE
        )
        unlink(sim_dir, recursive = TRUE, force = TRUE, expand = FALSE)
        # On Windows, NTFS file handles or antivirus scanners may briefly hold
        # unmoved files in EPTEMP right after energyplus.exe exits (especially
        # when post-processors are skipped under non-default output profiles).
        if (is_windows() && dir.exists(sim_dir)) {
            for (i in seq_len(10L)) {
                Sys.sleep(0.05)
                unlink(sim_dir, recursive = TRUE, force = TRUE, expand = FALSE)
                if (!dir.exists(sim_dir)) break
            }
        }
    }
    pipe$cleaned <- is.null(sim_dir) || !dir.exists(sim_dir)
    invisible(NULL)
}

ep_pipeline_init <- function(
    model,
    weather,
    output_dir = NULL,
    output_prefix = NULL,
    output_suffix = c("C", "L", "D"),
    epmacro = TRUE,
    expand_obj = TRUE,
    annual = FALSE,
    design_day = FALSE,
    eso_to_ip = FALSE,
    readvars = NULL,
    echo = TRUE,
    idd = NULL,
    eplus = NULL,
    resources = NULL,
    adapter = default_sim_runner_adapter(),
    backend = "cli",
    output = "default",
    extra_protected_paths = NULL,
    ext_info = NULL,
    claimed_outputs = NULL,
    env = NULL
) {
    env <- run__validate_env(env)
    configuration <- run__backend(backend)
    backend <- configuration$engine
    api_setup <- configuration$setup
    assert_flag(epmacro)
    assert_flag(expand_obj)
    assert_flag(eso_to_ip)
    assert_flag(readvars, null.ok = TRUE)
    run__assert_output_prefix(output_prefix)
    output_profile <- run__output_profile(output, readvars = readvars)
    if (!is.null(resources)) {
        assert_file_exists(resources)
    }
    output_suffix <- match.arg(output_suffix)

    start_time <- current()

    # validate inputs (including explicit resources) and copy input files into
    # the output directory before creating EPTEMP
    pre_args <- list(
        model = model,
        weather = weather,
        output_dir = output_dir,
        output_prefix = output_prefix,
        echo = echo,
        eplus = eplus
    )
    if ("resources" %in% names(formals(adapter$pre_command))) {
        pre_args$resources <- resources
    }
    cmd <- do.call(adapter$pre_command, pre_args)

    # get EnergyPlus executable version
    eplus_ver <- adapter$eplus_version(cmd$energyplus)
    if (backend == "api") {
        run__api_version(eplus_ver)
    }

    # run simulation in a temporary simulation directory
    # NOTE: Copy input files to a temporary folder inside the specified output
    #       directory in case that multiple EnergyPlus instances are running
    #       with that folder being the output directory which all expect an
    #       "in.idf" input file. This behavior mimics EP-Launch.
    cmd$sim_dir <- normalizePath(
        tempfile("EPTEMP-", cmd$output_dir),
        mustWork = FALSE
    )
    # nocov start
    while (dir.exists(cmd$sim_dir)) {
        cmd$sim_dir <- normalizePath(
            tempfile("EPTEMP-", cmd$output_dir),
            mustWork = FALSE
        )
    }
    if (!dir.create(cmd$sim_dir, FALSE)) {
        abort(sprintf(
            "Failed to create simulation directory '%s'.",
            cmd$sim_dir
        ))
    }
    # nocov end

    pipe <- new.env(parent = emptyenv())
    pipe$cmd <- cmd
    pipe$cmd$eplus_out_dir <- normalizePath(
        file.path(cmd$sim_dir, "_eplus_out"),
        mustWork = FALSE
    )
    pipe$eplus_ver <- eplus_ver
    pipe$start_time <- start_time
    pipe$output_suffix <- output_suffix
    pipe$epmacro <- epmacro
    pipe$expand_obj <- expand_obj
    pipe$annual <- annual
    pipe$design_day <- design_day
    pipe$eso_to_ip <- eso_to_ip
    pipe$output_profile <- output_profile
    pipe$readvars <- output_profile$readvars
    pipe$hvac_diagram <- output_profile$hvac_diagram
    pipe$echo <- echo
    pipe$idd <- idd
    pipe$backend <- backend
    pipe$api_setup <- api_setup
    pipe$env <- env
    pipe$cleaned <- FALSE
    pipe$completed <- FALSE
    pipe$active_stage <- NULL
    pipe$active_res <- NULL
    pipe$res_eplus <- NULL
    pipe$res_ip <- list(
        file = list(
            eso = NA_character_,
            mtr = NA_character_,
            ipeso = NA_character_,
            ipmtr = NA_character_,
            iperr = NA_character_
        )
    )
    pipe$mtr_rvaudit <- NULL
    pipe$mtr_rvaudit_file <- NA_character_
    pipe$claimed_outputs <- claimed_outputs
    pipe$failed_exit_status <- NULL
    pipe$result <- NULL

    pipe$path_sim <- function(file) {
        normalizePath(
            file.path(pipe$cmd$sim_dir, basename(file)),
            mustWork = FALSE
        )
    }
    # Resolve a filename inside the isolated EnergyPlus output subdirectory of EPTEMP.
    pipe$path_eplus <- function(file) {
        normalizePath(
            file.path(pipe$cmd$eplus_out_dir, basename(file)),
            mustWork = FALSE
        )
    }
    pipe$path_out <- function(file) {
        file.path(pipe$cmd$output_dir, basename(file))
    }
    pipe$path_sim2 <- function(suffix) {
        normalizePath(
            file.path(
                pipe$cmd$sim_dir,
                sprintf("%s%s", pipe$cmd$output_prefix, suffix)
            ),
            mustWork = FALSE
        )
    }

    temp_name <- function() basename(tempfile(tmpdir = pipe$cmd$sim_dir))
    pipe$file_temp <- function(file, ext = NULL) {
        if (is.null(file) || !length(file)) {
            return(NA_character_)
        }
        res <- rep(NA_character_, length(file))
        if (all(isna <- is.na(file))) {
            return(res)
        }
        if (is.null(ext)) {
            ext <- paste0(".", tools::file_ext(file))
        }
        res[!isna] <- file_rename(
            file[!isna],
            pipe$path_sim(sprintf("%s%s", temp_name(), ext))
        )
        res
    }
    # Move kept simulation output(s) from EPTEMP into output_dir after validating
    # against protected inputs and sibling-case claimed outputs.
    pipe$move_out <- function(from, to, key) {
        if (is.null(from) || !length(from)) {
            return(NA_character_)
        }
        if (!run__should_keep_file(pipe$output_profile, key)) {
            return(NA_character_)
        }
        valid <- !is.na(from) & nzchar(from) & file.exists(from)
        if (!any(valid)) {
            return(NA_character_)
        }
        run__assert_no_output_collision(pipe, to[valid], key)
        file_rename(from[valid], to[valid])
    }
    pipe$file_out <- function(file, ext = NULL, key = NULL) {
        if (is.null(file) || !length(file)) {
            return(NA_character_)
        }
        if (!is.null(key) && !run__should_keep_file(pipe$output_profile, key)) {
            return(NA_character_)
        }
        res <- rep(NA_character_, length(file))
        if (all(isna <- is.na(file))) {
            return(res)
        }
        if (is.null(ext)) {
            ext <- paste0(".", tools::file_ext(file))
        }
        if (length(ext) == 1L && length(file) > 1L) {
            ext <- rep_len(ext, length(file))
        }
        to <- pipe$path_out(sprintf("%s%s", pipe$cmd$output_prefix, ext[!isna]))
        run__assert_no_output_collision(pipe, to, key)
        res[!isna] <- file_rename(file[!isna], to)
        res
    }
    # Move deferred .eso/.mtr (and optional IP-converted) streams into output_dir
    # when retained by the active output profile.
    pipe$flush_stream <- function(stream = c("mtr", "eso")) {
        stream <- match.arg(stream)
        ext <- paste0(".", stream)
        if (!pipe$eso_to_ip) {
            out <- pipe$file_out(
                pipe$res_eplus$file[[stream]],
                ext,
                key = stream
            )
            pipe$res_eplus$file[[stream]] <- out
            pipe$file[[stream]] <- out
        } else {
            ip_key <- paste0("ip", stream)
            ip_out <- pipe$file_out(
                pipe$res_ip$file[[ip_key]],
                paste0(".", ip_key),
                key = ip_key
            )
            pipe$res_ip$file[[ip_key]] <- ip_out
            pipe$file[[ip_key]] <- ip_out

            si_out <- pipe$file_out(
                pipe$res_ip$file[[stream]],
                ext,
                key = stream
            )
            pipe$res_ip$file[[stream]] <- si_out
            pipe$file[[stream]] <- si_out
        }
        invisible(pipe)
    }

    committed <- FALSE
    on.exit(if (!committed) ep_pipeline_cleanup(pipe), add = TRUE)

    # Snapshot pre-existing potential dependency files only when external-dep
    # uncertainty is possible (model mentions an external-dep class or is an
    # EPMacro .imf).
    is_imf <- epmacro && has_ext(cmd$model, "imf")
    has_ext_hint <- if (is.null(ext_info)) {
        job_model_store_file_has_ext_class(cmd$model)
    } else {
        isTRUE(ext_info$uncertain)
    }
    pipe$preexisting_out_files <- if (is_imf || has_ext_hint) {
        run__list_potential_dep_files(cmd$output_dir, model_paths = cmd$model)
    } else {
        character()
    }
    pipe$idf_modified_by_preproc <- FALSE
    orig_resources <- resources
    if (!is.null(orig_resources) && length(orig_resources)) {
        res_dst <- pipe$path_out(orig_resources)
        base_src <- c(cmd$model, if (!is.null(cmd$weather)) cmd$weather)
        base_dst <- pipe$path_out(base_src)
        run__assert_safe_copy(
            c(base_src, orig_resources),
            c(base_dst, res_dst),
            "resource"
        )
        orig_resources <- orig_resources[!duplicated(run__path_key(res_dst))]
    }
    if (is.null(ext_info)) {
        ext_info <- if (has_ext_hint) {
            run__model_external_deps(pipe, skip_prescan = TRUE)
        } else {
            list(paths = character(), uncertain = FALSE)
        }
    }
    pipe$ext_dep_uncertain <- isTRUE(ext_info$uncertain)
    pipe$protected_paths <- run__protected_output_paths(
        pipe,
        resources = orig_resources,
        extra_paths = c(
            ext_info$paths,
            if (pipe$ext_dep_uncertain) pipe$preexisting_out_files
        ),
        extra_keys = extra_protected_paths
    )

    # clean output directory only for default profile while preserving protected files;
    # defer cleanup for EPMacro inputs until after macro expansion reveals any
    # included external dependencies; non-default profiles never speculatively clean
    pipe$defer_default_clean <- FALSE
    if (identical(output_profile$mode, "default")) {
        if (is_imf) {
            pipe$defer_default_clean <- TRUE
        } else {
            .clean_wd(
                pipe$path_out(cmd$model),
                output_suffix,
                exclude_keys = run__clean_exclude_keys(pipe)
            )
        }
    }

    file <- list()
    # create "in.i[dm]f" file in the simulation directory
    pipe$cmd$idf <- file_copy(
        cmd$model,
        pipe$path_sim(sprintf("in.%s", file_ext(cmd$model)))
    )
    file$epw <- NA_character_
    if (!is.null(cmd$weather)) {
        file$epw <- pipe$path_out(cmd$weather)
        pipe$cmd$epw <- file_copy(
            cmd$weather,
            pipe$path_sim(sprintf("in.%s", file_ext(cmd$weather)))
        )
    }

    # make sure resources are copied to both temporary and output directories
    if (!is.null(orig_resources)) {
        file_copy(orig_resources, pipe$path_sim(orig_resources))
        resources <- file_copy(orig_resources, pipe$path_out(orig_resources))
    }
    pipe$resources <- resources

    # initialize file fields in exact order matching run_energyplus()
    file$imf <- NA_character_
    file$epmidf <- NA_character_
    file$epmdet <- NA_character_
    file$expidf <- NA_character_
    file$experr <- NA_character_
    file$bsmt_idf <- NA_character_
    file$bsmt_csv <- NA_character_
    file$bsmt_out <- NA_character_
    file$bsmt_audit <- NA_character_
    file$slab_gtp <- NA_character_
    file$slab_out <- NA_character_
    file$slab_ger <- NA_character_
    file$eso <- NA_character_
    file$mtr <- NA_character_
    file$ipeso <- NA_character_
    file$ipmtr <- NA_character_
    file$iperr <- NA_character_
    file$variable <- NA_character_
    file$meter <- NA_character_
    file$rvaudit <- NA_character_
    pipe$file <- file

    pipe$run <- list(
        EPMacro = list(),
        ExpandObjects = list(),
        Basement = list(),
        Slab = list(),
        EnergyPlus = list(),
        convertESOMTR = list(),
        ReadVarsESO_MTR = list(),
        ReadVarsESO_ESO = list(),
        HVAC_Diagram = list()
    )
    pipe$next_stage <- "EPMacro"

    committed <- TRUE
    pipe
}

ep_pipeline_start_stage <- function(pipe, stage, adapter, wait = FALSE) {
    # Forward env only when the adapter stage accepts it, preserving fixed-formals test adapters.
    call_stage <- function(fn, args) {
        if (
            !is.null(pipe$env) && any(c("env", "...") %in% names(formals(fn)))
        ) {
            args$env <- pipe$env
        }
        do.call(fn, args)
    }

    switch(
        stage,
        EPMacro = {
            if (!pipe$epmacro && has_ext(pipe$cmd$idf, "imf")) {
                pipe$epmacro <- TRUE
            }
            if (!(pipe$epmacro && has_ext(pipe$cmd$idf, "imf"))) {
                pipe$file$idf <- pipe$path_out(pipe$cmd$model)
                return(list(action = "skip", next_stage = "ExpandObjects"))
            }
            pipe$file$imf <- pipe$path_out(pipe$cmd$model)
            res <- call_stage(
                adapter$EPMacro,
                list(
                    model = pipe$cmd$idf,
                    output_dir = pipe$cmd$sim_dir,
                    output_prefix = pipe$cmd$output_prefix,
                    wait = wait,
                    echo = pipe$echo,
                    eplus = pipe$cmd$energyplus
                )
            )
            list(action = "run", res = res)
        },
        ExpandObjects = {
            if (!pipe$expand_obj) {
                return(list(action = "skip", next_stage = "Basement"))
            }
            res <- call_stage(
                adapter$ExpandObjects,
                list(
                    model = pipe$cmd$idf,
                    output_dir = pipe$cmd$sim_dir,
                    output_prefix = pipe$cmd$output_prefix,
                    wait = wait,
                    echo = pipe$echo,
                    eplus = pipe$cmd$energyplus,
                    idd = pipe$idd
                )
            )
            list(action = "run", res = res)
        },
        Basement = {
            if (is.null(pipe$file$basement) || is.na(pipe$file$basement)) {
                return(list(action = "skip", next_stage = "Slab"))
            }
            if (is.null(pipe$cmd$epw)) {
                abort(paste(
                    "'BasementGHTIn.idf' found after running ExpandObjects",
                    "which means that the Basement preprocessor is needed to run",
                    "before running EnergyPlus. However, no weather input is found.",
                    "Please specify a non-NULL 'weather' argument and run again."
                ))
            }
            res <- call_stage(
                adapter$Basement,
                list(
                    model = pipe$file$basement,
                    weather = pipe$cmd$epw,
                    output_dir = pipe$cmd$sim_dir,
                    output_prefix = pipe$cmd$output_prefix,
                    wait = wait,
                    echo = pipe$echo,
                    eplus = pipe$cmd$energyplus
                )
            )
            list(action = "run", res = res)
        },
        Slab = {
            if (is.null(pipe$file$slab) || is.na(pipe$file$slab)) {
                return(list(action = "skip", next_stage = "EnergyPlus"))
            }
            if (is.null(pipe$cmd$epw)) {
                abort(paste(
                    "'GHTIn.idf' found after running ExpandObjects ",
                    "which means that the Slab preprocessor is needed to run ",
                    "before running EnergyPlus. However, no weather input is found.",
                    "Please specify a non-NULL 'weather' argument and run again."
                ))
            }
            res <- call_stage(
                adapter$Slab,
                list(
                    model = pipe$file$slab,
                    weather = pipe$cmd$epw,
                    output_dir = pipe$cmd$sim_dir,
                    output_prefix = pipe$cmd$output_prefix,
                    wait = wait,
                    echo = pipe$echo,
                    eplus = pipe$cmd$energyplus
                )
            )
            list(action = "run", res = res)
        },
        EnergyPlus = {
            run__apply_output_profile(pipe)
            if (!dir.exists(pipe$cmd$eplus_out_dir)) {
                dir.create(pipe$cmd$eplus_out_dir, FALSE)
            }
            ep_args <- list(
                model = pipe$cmd$idf,
                weather = pipe$cmd$epw,
                output_dir = pipe$cmd$eplus_out_dir,
                output_prefix = pipe$cmd$output_prefix,
                output_suffix = pipe$output_suffix,
                wait = wait,
                echo = pipe$echo,
                annual = pipe$annual,
                design_day = pipe$design_day,
                idd = pipe$idd,
                eplus = pipe$cmd$energyplus
            )
            if (identical(pipe$backend, "api")) {
                ep_args$backend <- pipe$api_setup %||% pipe$backend
            }
            res <- call_stage(adapter$EnergyPlus, ep_args)
            list(action = "run", res = res)
        },
        convertESOMTR = {
            if (
                !pipe$eso_to_ip ||
                    (is.na(pipe$res_eplus$file$eso) &&
                        is.na(pipe$res_eplus$file$mtr))
            ) {
                return(list(action = "skip", next_stage = "ReadVarsESO_MTR"))
            }
            eso_in <- if (!is.na(pipe$res_eplus$file$eso)) {
                pipe$res_eplus$file$eso
            } else {
                pipe$res_eplus$file$mtr
            }
            res <- call_stage(
                adapter$convertESOMTR,
                list(
                    eso = eso_in,
                    output_dir = pipe$cmd$sim_dir,
                    output_prefix = pipe$cmd$output_prefix,
                    wait = wait,
                    echo = pipe$echo,
                    eplus = pipe$cmd$energyplus
                )
            )
            list(action = "run", res = res)
        },
        ReadVarsESO_MTR = {
            if (!pipe$readvars) {
                return(list(action = "skip", next_stage = "HVAC_Diagram"))
            }
            mtr <- if (!pipe$eso_to_ip) {
                pipe$res_eplus$file$mtr
            } else {
                pipe$res_ip$file$ipmtr
            }
            if (!run__want_readvars_mtr(pipe) || is.null(mtr) || is.na(mtr)) {
                pipe$flush_stream("mtr")
                return(list(action = "skip", next_stage = "ReadVarsESO_ESO"))
            }
            res <- call_stage(
                adapter$ReadVarsESO,
                list(
                    eso = mtr,
                    output_dir = pipe$cmd$sim_dir,
                    output_prefix = pipe$cmd$output_prefix,
                    output_suffix = pipe$output_suffix,
                    wait = wait,
                    echo = pipe$echo,
                    eplus = pipe$cmd$energyplus
                )
            )
            list(action = "run", res = res)
        },
        ReadVarsESO_ESO = {
            if (!pipe$readvars) {
                return(list(action = "skip", next_stage = "HVAC_Diagram"))
            }
            eso <- if (!pipe$eso_to_ip) {
                pipe$res_eplus$file$eso
            } else {
                pipe$res_ip$file$ipeso
            }
            if (!run__want_readvars_eso(pipe) || is.null(eso) || is.na(eso)) {
                pipe$flush_stream("eso")
                if (
                    !is.null(pipe$mtr_rvaudit_file) &&
                        !is.na(pipe$mtr_rvaudit_file)
                ) {
                    pipe$file$rvaudit <- pipe$file_out(
                        pipe$mtr_rvaudit_file,
                        ".rvaudit",
                        key = "rvaudit"
                    )
                }
                return(list(action = "skip", next_stage = "HVAC_Diagram"))
            }
            res <- call_stage(
                adapter$ReadVarsESO,
                list(
                    eso = eso,
                    output_dir = pipe$cmd$sim_dir,
                    output_prefix = pipe$cmd$output_prefix,
                    output_suffix = pipe$output_suffix,
                    wait = wait,
                    echo = pipe$echo,
                    eplus = pipe$cmd$energyplus
                )
            )
            list(action = "run", res = res)
        },
        HVAC_Diagram = {
            if (
                !isTRUE(pipe$hvac_diagram) ||
                    is.null(pipe$res_eplus$file$bnd) ||
                    is.na(pipe$res_eplus$file$bnd)
            ) {
                return(list(action = "skip", next_stage = "done"))
            }
            pipe$res_eplus$file$bnd <- file_rename(
                pipe$res_eplus$file$bnd,
                pipe$path_sim("eplusout.bnd")
            )
            res <- call_stage(
                adapter$HVAC_Diagram,
                list(
                    bnd = pipe$res_eplus$file$bnd,
                    output_dir = pipe$cmd$sim_dir,
                    output_prefix = pipe$cmd$output_prefix,
                    wait = wait,
                    echo = FALSE,
                    eplus = pipe$cmd$energyplus
                )
            )
            list(action = "run", res = res)
        }
    )
}

ep_pipeline_collect_stage <- function(pipe) {
    res <- pipe$active_res
    proc <- res$run$process
    is_api_eplus <- identical(pipe$backend, "api") &&
        identical(pipe$active_stage, "EnergyPlus")
    if (!is.null(proc)) {
        poll_closed <- FALSE
        on.exit(if (!poll_closed) sim_proc_close_poll(proc), add = TRUE)
        if (is.function(proc$wait)) {
            proc$wait()
        }
        exit_status <- if (is.function(proc$get_exit_status)) {
            proc$get_exit_status()
        } else {
            0L
        }
        post <- if (is_api_eplus && is.function(proc$get_result)) {
            out <- tryCatch(proc$get_result(), error = function(condition) {
                run__api_failure(condition, pipe$cmd$output_dir, pipe$cmd$epw)
            })
            if (is.null(out)) {
                out <- run__api_failure(
                    simpleError(
                        "EnergyPlus API worker exited without returning lifecycle metadata."
                    ),
                    pipe$cmd$output_dir,
                    pipe$cmd$epw
                )
            }
            out
        } else if (is.function(proc$get_result)) {
            proc$get_result()
        } else {
            NULL
        }
        sim_proc_close_poll(proc)
        poll_closed <- TRUE
        res$run$process <- NULL
    } else {
        exit_status <- res$run$exit_status
        post <- NULL
    }

    if (!is.null(post)) {
        res$file <- post$file
        if (!is.null(post$run)) {
            res$run["stdout"] <- list(post$run$stdout)
            res$run["stderr"] <- list(post$run$stderr)
            res$run["end_time"] <- list(post$run$end_time %||% current())
        }
        if (is_api_eplus) {
            post_exit <- post$run$exit_status %||% post$exit_status
            if (!is.null(post_exit)) {
                exit_status <- post_exit
            }
            post_api <- post$run$api %||% post$api
            if (!is.null(post_api)) {
                res$run$api <- post_api
            }
            res$backend <- "api"
        }
    }
    res$run["exit_status"] <- list(exit_status)
    if (is.null(res$run$end_time)) {
        res$run$end_time <- current()
    }

    pipe$active_stage <- NULL
    pipe$active_res <- NULL
    res
}

ep_pipeline_apply_stage_result <- function(pipe, stage, res) {
    switch(
        stage,
        EPMacro = {
            pipe$run$EPMacro <- res$run

            # Since cmd$idf has the legacy name "in.imf", EPMacro() will not delete it
            unlink(pipe$cmd$idf, expand = FALSE)

            pipe$file$epmidf <- NA_character_
            if (!is.null(res$file) && !is.na(res$file$epmidf)) {
                pipe$file$epmidf <- pipe$file_temp(res$file$epmidf)
                pipe$cmd$idf <- file_copy(
                    pipe$file$epmidf,
                    pipe$path_sim("in.epmidf")
                )
                pipe$idf_modified_by_preproc <- TRUE
            }

            pipe$file$epmdet <- NA_character_
            if (!is.null(res$file) && !is.na(res$file$epmdet)) {
                pipe$file$epmdet <- pipe$file_temp(res$file$epmdet)
            }

            if (
                (is.null(res$file) || is.na(res$file$epmidf)) &&
                    !is.null(res$run$exit_status) &&
                    !is.na(res$run$exit_status) &&
                    res$run$exit_status != 0L
            ) {
                pipe$failed_exit_status <- as.integer(res$run$exit_status)
                pipe$next_stage <- "done"
            } else {
                pipe$next_stage <- "ExpandObjects"
            }
        },
        ExpandObjects = {
            pipe$run$ExpandObjects <- res$run

            if (!is.null(res$file)) {
                if (!is.null(res$file$basement) && !is.na(res$file$basement)) {
                    pipe$file$basement <- res$file$basement
                }
                if (!is.null(res$file$slab) && !is.na(res$file$slab)) {
                    pipe$file$slab <- res$file$slab
                }
                if (!is.null(res$file$expidf) && !is.na(res$file$expidf)) {
                    pipe$file$expidf <- pipe$file_temp(res$file$expidf)
                    unlink(pipe$cmd$idf, expand = FALSE)
                    pipe$cmd$idf <- file_copy(
                        pipe$file$expidf,
                        pipe$path_sim2("_expanded.idf")
                    )
                    pipe$idf_modified_by_preproc <- TRUE
                }
                if (!is.null(res$file$experr) && !is.na(res$file$experr)) {
                    pipe$file$experr <- pipe$file_temp(res$file$experr)
                }
            }
            pipe$next_stage <- "Basement"
        },
        Basement = {
            pipe$run$Basement <- res$run

            unlink(pipe$file$basement, expand = FALSE)
            pipe$file$basement <- NULL

            if (
                !is.null(res$file) &&
                    !is.null(res$file$bsmt_idf) &&
                    !is.na(res$file$bsmt_idf)
            ) {
                bsmt_lines <- read_lines(res$file$bsmt_idf)
                if (!is.na(pipe$file$expidf)) {
                    write_lines(bsmt_lines, pipe$file$expidf, append = TRUE)
                }
                write_lines(bsmt_lines, pipe$cmd$idf, append = TRUE)
                pipe$idf_modified_by_preproc <- TRUE
            }

            if (!is.null(res$file)) {
                pipe$file$bsmt_idf <- pipe$file_temp(
                    res$file$bsmt_idf,
                    "_bsmt.idf"
                )
                pipe$file$bsmt_csv <- pipe$file_temp(
                    res$file$bsmt_csv,
                    "_bsmt.csv"
                )
                pipe$file$bsmt_out <- pipe$file_temp(
                    res$file$bsmt_out,
                    "_bsmt.out"
                )
                pipe$file$bsmt_audit <- pipe$file_temp(
                    res$file$bsmt_audit,
                    "_bsmt.audit"
                )
            }
            pipe$next_stage <- "Slab"
        },
        Slab = {
            pipe$run$Slab <- res$run

            unlink(pipe$file$slab, expand = FALSE)
            pipe$file$slab <- NULL

            if (
                !is.null(res$file) &&
                    !is.null(res$file$slab_gtp) &&
                    !is.na(res$file$slab_gtp)
            ) {
                slab_lines <- read_lines(res$file$slab_gtp)
                if (!is.na(pipe$file$expidf)) {
                    write_lines(slab_lines, pipe$file$expidf, append = TRUE)
                }
                write_lines(slab_lines, pipe$cmd$idf, append = TRUE)
                pipe$idf_modified_by_preproc <- TRUE
            }

            if (!is.null(res$file)) {
                pipe$file$slab_gtp <- pipe$file_temp(
                    res$file$slab_gtp,
                    "_slab.gtp"
                )
                pipe$file$slab_out <- pipe$file_temp(
                    res$file$slab_out,
                    "_slab.out"
                )
                pipe$file$slab_ger <- pipe$file_temp(
                    res$file$slab_ger,
                    "_slab.ger"
                )
            }
            pipe$next_stage <- "EnergyPlus"
        },
        EnergyPlus = {
            res$file$idf <- NULL
            res$file$epw <- NULL
            # Defer .eso/.mtr when convertESOMTR or ReadVarsESO will consume
            # them in EPTEMP, and defer .bnd when HVAC_Diagram will render .svg.
            # All other outputs move directly from EPTEMP/_eplus_out to
            # output_dir subject to the active profile and collision checks.
            defer_eso <- pipe$eso_to_ip || pipe$readvars
            defer_bnd <- isTRUE(pipe$hvac_diagram)

            eso_sim <- if (
                is.null(res$file$eso) ||
                    (length(res$file$eso) == 1L && is.na(res$file$eso))
            ) {
                NA_character_
            } else {
                res$file$eso
            }
            mtr_sim <- if (
                is.null(res$file$mtr) ||
                    (length(res$file$mtr) == 1L && is.na(res$file$mtr))
            ) {
                NA_character_
            } else {
                res$file$mtr
            }
            bnd_sim <- if (
                is.null(res$file$bnd) ||
                    (length(res$file$bnd) == 1L && is.na(res$file$bnd))
            ) {
                NA_character_
            } else {
                res$file$bnd
            }

            for (nm in names(res$file)) {
                if (defer_eso && (nm == "eso" || nm == "mtr")) {
                    next
                }
                if (defer_bnd && nm == "bnd") {
                    next
                }
                f <- res$file[[nm]]
                if (length(f) == 1L && is.na(f)) {
                    next
                }
                res$file[[nm]] <- pipe$move_out(
                    pipe$path_eplus(f),
                    pipe$path_out(f),
                    key = nm
                )
            }
            if (is.null(res$file$eso)) {
                res$file$eso <- NA_character_
            }
            if (is.null(res$file$mtr)) {
                res$file$mtr <- NA_character_
            }
            if (is.null(res$file$bnd)) {
                res$file$bnd <- NA_character_
            }

            # Stage deferred .eso/.mtr into EPTEMP under the legacy names
            # expected by convertESOMTR and ReadVarsESO; flush_stream() moves
            # retained streams to output_dir once post-processing finishes.
            if (defer_eso) {
                res$file$eso <- if (is.na(eso_sim)) {
                    NA_character_
                } else {
                    file_rename_if_exist(
                        pipe$path_eplus(eso_sim),
                        pipe$path_sim("eplusout.eso")
                    )
                }
                res$file$mtr <- if (is.na(mtr_sim)) {
                    NA_character_
                } else {
                    file_rename_if_exist(
                        pipe$path_eplus(mtr_sim),
                        pipe$path_sim("eplusout.mtr")
                    )
                }
            } else {
                pipe$file$eso <- res$file$eso
                pipe$file$mtr <- res$file$mtr
            }

            # Keep .bnd in EPTEMP/_eplus_out until HVAC_Diagram stages it as
            # eplusout.bnd; HVAC_Diagram moves .bnd to output_dir if retained.
            if (defer_bnd) {
                res$file$bnd <- if (is.na(bnd_sim)) {
                    NA_character_
                } else {
                    pipe$path_eplus(bnd_sim)
                }
            }

            # Retain native EnergyPlus CSV outputs in pipe$file so finalize()
            # preserves them when ReadVarsESO is skipped (e.g. readvars = FALSE).
            pipe$file$variable <- res$file$variable %||% NA_character_
            pipe$file$meter <- res$file$meter %||% NA_character_

            pipe$res_eplus <- res
            pipe$run$EnergyPlus <- res$run

            # move whitelisted output files from EPMacro, ExpandObjects, Basement and Slab to output_dir
            pipe$file$epmidf <- pipe$file_out(pipe$file$epmidf, key = "epmidf")
            pipe$file$epmdet <- pipe$file_out(pipe$file$epmdet, key = "epmdet")
            pipe$file$expidf <- pipe$file_out(pipe$file$expidf, key = "expidf")
            pipe$file$experr <- pipe$file_out(pipe$file$experr, key = "experr")
            pipe$file$bsmt_idf <- pipe$file_out(
                pipe$file$bsmt_idf,
                "_bsmt.idf",
                key = "bsmt_idf"
            )
            pipe$file$bsmt_csv <- pipe$file_out(
                pipe$file$bsmt_csv,
                "_bsmt.csv",
                key = "bsmt_csv"
            )
            pipe$file$bsmt_out <- pipe$file_out(
                pipe$file$bsmt_out,
                "_bsmt.out",
                key = "bsmt_out"
            )
            pipe$file$bsmt_audit <- pipe$file_out(
                pipe$file$bsmt_audit,
                "_bsmt.audit",
                key = "bsmt_audit"
            )
            pipe$file$slab_gtp <- pipe$file_out(
                pipe$file$slab_gtp,
                "_slab.gtp",
                key = "slab_gtp"
            )
            pipe$file$slab_out <- pipe$file_out(
                pipe$file$slab_out,
                "_slab.out",
                key = "slab_out"
            )
            pipe$file$slab_ger <- pipe$file_out(
                pipe$file$slab_ger,
                "_slab.ger",
                key = "slab_ger"
            )

            pipe$next_stage <- "convertESOMTR"
        },
        convertESOMTR = {
            pipe$run$convertESOMTR <- res$run

            if (!is.na(pipe$res_eplus$file$eso)) {
                res$file$eso <- pipe$res_eplus$file$eso
            }
            if (!is.na(pipe$res_eplus$file$mtr)) {
                res$file$mtr <- pipe$res_eplus$file$mtr
            }

            res$file$iperr <- pipe$file_out(res$file$iperr, key = "iperr")
            pipe$file$iperr <- res$file$iperr

            if (!pipe$readvars) {
                pipe$file$ipeso <- pipe$file_out(res$file$ipeso, key = "ipeso")
                pipe$file$ipmtr <- pipe$file_out(res$file$ipmtr, key = "ipmtr")
                pipe$file$eso <- pipe$file_out(res$file$eso, key = "eso")
                pipe$file$mtr <- pipe$file_out(res$file$mtr, key = "mtr")
            } else {
                res$file$eso <- file_rename_if_exist(
                    res$file$eso,
                    pipe$path_sim("eplusout.sieso")
                )
                res$file$mtr <- file_rename_if_exist(
                    res$file$mtr,
                    pipe$path_sim("eplusout.simtr")
                )
                res$file$ipeso <- file_rename_if_exist(
                    res$file$ipeso,
                    pipe$path_sim("eplusout.eso")
                )
                res$file$ipmtr <- file_rename_if_exist(
                    res$file$ipmtr,
                    pipe$path_sim("eplusout.mtr")
                )
            }

            pipe$res_ip <- res
            pipe$next_stage <- "ReadVarsESO_MTR"
        },
        ReadVarsESO_MTR = {
            pipe$run$ReadVarsESO_MTR <- res$run

            meter_out <- pipe$move_out(
                res$file$meter,
                pipe$path_out(res$file$meter),
                key = "meter"
            )
            if (!is.na(meter_out)) {
                pipe$file$meter <- meter_out
            }

            pipe$mtr_rvaudit <- NULL
            pipe$mtr_rvaudit_file <- NA_character_
            if (
                !is.null(res$file$rvaudit) &&
                    !is.na(res$file$rvaudit) &&
                    file.exists(res$file$rvaudit)
            ) {
                pipe$mtr_rvaudit <- read_lines(res$file$rvaudit, trim = FALSE)
                pipe$mtr_rvaudit_file <- pipe$file_temp(
                    res$file$rvaudit,
                    ".rvaudit"
                )
            }

            pipe$flush_stream("mtr")

            pipe$next_stage <- "ReadVarsESO_ESO"
        },
        ReadVarsESO_ESO = {
            pipe$run$ReadVarsESO_ESO <- res$run

            var_out <- pipe$move_out(
                res$file$variable,
                pipe$path_out(res$file$variable),
                key = "variable"
            )
            if (!is.na(var_out)) {
                pipe$file$variable <- var_out
            }

            if (
                !is.null(pipe$mtr_rvaudit) &&
                    nrow(pipe$mtr_rvaudit) &&
                    !is.null(res$file$rvaudit) &&
                    !is.na(res$file$rvaudit) &&
                    file.exists(res$file$rvaudit)
            ) {
                write_lines(pipe$mtr_rvaudit, res$file$rvaudit, append = TRUE)
            }
            pipe$file$rvaudit <- pipe$file_out(
                res$file$rvaudit,
                ".rvaudit",
                key = "rvaudit"
            )

            pipe$flush_stream("eso")

            pipe$next_stage <- "HVAC_Diagram"
        },
        HVAC_Diagram = {
            pipe$run$HVAC_Diagram <- res$run

            pipe$res_eplus$file$bnd <- pipe$file_out(
                res$file$bnd,
                ".bnd",
                key = "bnd"
            )
            pipe$res_eplus$file$svg <- pipe$file_out(
                res$file$svg,
                ".svg",
                key = "svg"
            )

            pipe$next_stage <- "done"
        }
    )

    invisible(pipe)
}

ep_pipeline_finalize <- function(pipe) {
    if (is.null(pipe$res_eplus)) {
        pipe$file$epmidf <- pipe$file_out(pipe$file$epmidf, key = "epmidf")
        pipe$file$epmdet <- pipe$file_out(pipe$file$epmdet, key = "epmdet")
        pipe$file$expidf <- pipe$file_out(pipe$file$expidf, key = "expidf")
        pipe$file$experr <- pipe$file_out(pipe$file$experr, key = "experr")
        base_files <- list()
        exit_status <- pipe$failed_exit_status %||% 1L
    } else {
        base_files <- pipe$res_eplus$file
        exit_status <- pipe$res_eplus$run$exit_status
    }

    file <- utils::modifyList(base_files, pipe$file)
    file <- file[order(names(file))]
    file$idf <- NA_character_
    if (is.na(file$imf)) {
        file$idf <- pipe$path_out(pipe$cmd$model)
    }
    file <- lapply(file, basename)
    resources <- pipe$resources
    if (is.null(resources)) {
        resources <- NA_character_
    }
    file["resource"] <- list(basename(resources))

    run <- data.table(
        program = names(pipe$run),
        exit_status = lapply(pipe$run, "[[", "exit_status"),
        start_time = lapply(pipe$run, "[[", "start_time"),
        end_time = lapply(pipe$run, "[[", "end_time"),
        stdout = lapply(pipe$run, "[[", "stdout"),
        stderr = lapply(pipe$run, "[[", "stderr")
    )

    ep_pipeline_cleanup(pipe)

    result <- list(
        version = pipe$eplus_ver,
        energyplus = normalizePath(
            dirname(pipe$cmd$energyplus),
            mustWork = FALSE
        ),
        start_time = pipe$start_time,
        end_time = current(),
        exit_status = exit_status,
        output_dir = pipe$cmd$output_dir,
        file = file,
        run = run,
        backend = pipe$backend %||% "cli"
    )
    if (identical(pipe$backend, "api")) {
        result$api <- if (
            !is.null(pipe$res_eplus) && !is.null(pipe$res_eplus$run$api)
        ) {
            pipe$res_eplus$run$api
        } else {
            run__api_failure(
                simpleError(
                    "EnergyPlus preprocessing failed before starting the API engine."
                ),
                pipe$cmd$output_dir,
                pipe$cmd$epw
            )$api
        }
    }
    pipe$result <- result
    pipe$completed <- TRUE
    invisible(pipe)
}

ep_pipeline_advance <- function(pipe, adapter, wait = FALSE) {
    while (!isTRUE(pipe$completed)) {
        stage <- pipe$next_stage
        if (identical(stage, "done")) {
            ep_pipeline_finalize(pipe)
            return("done")
        }

        launch <- ep_pipeline_start_stage(
            pipe,
            stage,
            adapter = adapter,
            wait = wait
        )
        if (identical(launch$action, "skip")) {
            pipe$next_stage <- launch$next_stage
            next
        }

        if (wait) {
            ep_pipeline_apply_stage_result(pipe, stage, launch$res)
        } else {
            pipe$active_stage <- stage
            pipe$active_res <- launch$res
            return("running")
        }
    }

    "done"
}

run_energyplus <- function(
    model,
    weather,
    output_dir = NULL,
    output_prefix = NULL,
    output_suffix = c("C", "L", "D"),
    epmacro = TRUE,
    expand_obj = TRUE,
    annual = FALSE,
    design_day = FALSE,
    eso_to_ip = FALSE,
    readvars = NULL,
    echo = TRUE,
    idd = NULL,
    eplus = NULL,
    resources = NULL,
    backend = "cli",
    output = "default",
    env = NULL
) {
    adapter <- default_sim_runner_adapter()
    pipe <- ep_pipeline_init(
        model = model,
        weather = weather,
        output_dir = output_dir,
        output_prefix = output_prefix,
        output_suffix = output_suffix,
        epmacro = epmacro,
        expand_obj = expand_obj,
        annual = annual,
        design_day = design_day,
        eso_to_ip = eso_to_ip,
        readvars = readvars,
        echo = echo,
        idd = idd,
        eplus = eplus,
        resources = resources,
        adapter = adapter,
        backend = backend,
        output = output,
        env = env
    )
    on.exit(ep_pipeline_cleanup(pipe), add = TRUE)

    ep_pipeline_advance(pipe, adapter = adapter, wait = TRUE)
    pipe$result
}

# reference: https://github.com/r-lib/revdepcheck/blob/master/R/event-loop.R
run_sim_event_loop <- function(state, adapter = NULL) {
    if (!nrow(state$jobs)) {
        return()
    }

    # in case run in background
    setDT(state$jobs)

    # validate cross-case output collisions and aggregate shared protections
    state <- run__prepare_multi_protection(state)

    # Share per-directory claimed output registries across cases sharing an
    # output_dir so move-time collisions (e.g. A.idf + AMeter.idf under
    # output = "default") are caught cleanly without upfront false positives.
    n_jobs <- nrow(state$jobs)
    claimed_outputs <- vector("list", n_jobs)
    for (idx in state$shared_dir_groups) {
        claimed_outputs[idx] <- list(new.env(hash = TRUE, parent = emptyenv()))
    }
    state$claimed_outputs <- claimed_outputs

    # initialize job status and worker
    set(
        state$jobs,
        NULL,
        c(
            "status",
            "process",
            "exit_status",
            "result",
            "start_time",
            "end_time",
            "stdout",
            "stderr"
        ),
        list(
            "waiting",
            list(),
            NA_integer_,
            list(),
            as.POSIXct(NA),
            as.POSIXct(NA),
            list(),
            list()
        )
    )
    if (is.function(state$options$on_finish)) {
        set(state$jobs, NULL, "callback_error", NA_character_)
    }

    state$adapter <- adapter %||%
        state$adapter %||%
        default_sim_runner_adapter()
    state$pipelines <- vector("list", nrow(state$jobs))

    # global progress bar
    state$progress <- cli::cli_progress_bar(
        total = nrow(state$jobs),
        clear = FALSE,
        format = "[{cli::pb_current}/{cli::pb_total}] | {cli::pb_percent} {cli::pb_bar} [Elapsed: {cli::pb_elapsed}]"
    )
    # catch current environment where the progress bar is created
    # this is needed to correctly update the progress
    state$env <- environment()

    # kill all simulation jobs and clean up EPTEMP-* once exit
    on.exit(kill_all_sims(state), add = TRUE)

    # pre-mark skipped rows before scheduling any simulation
    state <- run__apply_skipped_jobs(state)

    # fill all initial parallel slots (up to num_parallel)
    state <- schedule_next_sim(state)
    state <- do_sim(state)

    poll_ms <- as.integer(state$options$poll_ms %||% 100L)

    # run simulations until all simulations complete
    while (!are_all_completed(state)) {
        active_idx <- which(state$jobs$status == "running")
        if (length(active_idx)) {
            active_procs <- state$jobs$process[active_idx]
            alive <- vlapply(active_procs, sim_proc_is_alive)
            if (any(alive) && all(alive)) {
                state$adapter$poll(active_procs[alive], poll_ms)
            }
        }

        state <- handle_sim_events(state)
        state <- schedule_next_sim(state)
        state <- do_sim(state)
    }

    state$options$on_finish <- NULL
    state$prior_results <- NULL
    state$pipelines <- NULL
    state$claimed_outputs <- NULL
    state$shared_dir_groups <- NULL
    state$adapter <- NULL
    state
}

# nocov start
kill_all_sims <- function(state) {
    # check if any running simulations (processx::process, r_process, or in-flight pipeline)
    is_running <- which(
        state$jobs$status == "running" |
            vlapply(state$jobs$process, sim_proc_is_alive)
    )

    if (length(is_running)) {
        # kill all running simulation process trees cleanly
        for (i in is_running) {
            if (identical(state$options$backend, "api")) {
                run__api_kill(state$jobs$process[[i]])
            } else {
                sim_proc_kill(state$jobs$process[[i]])
            }
        }

        # change status
        set(state$jobs, is_running, "status", "terminated")

        # update the output from terminated jobs safely
        set(
            state$jobs,
            is_running,
            "exit_status",
            viapply(state$jobs$process[is_running], function(p) {
                if (is.null(p) || !is.function(p$get_exit_status)) {
                    return(NA_integer_)
                }
                es <- tryCatch(p$get_exit_status(), error = function(e) {
                    NA_integer_
                })
                if (is.null(es) || !length(es)) {
                    NA_integer_
                } else {
                    as.integer(es[[1L]])
                }
            })
        )
        set(
            state$jobs,
            is_running,
            "stdout",
            lapply(state$jobs$process[is_running], function(p) {
                if (is.null(p) || !is.function(p$read_all_output_lines)) {
                    return(NA_character_)
                }
                tryCatch(p$read_all_output_lines(), error = function(e) {
                    NA_character_
                })
            })
        )
        set(
            state$jobs,
            is_running,
            "stderr",
            lapply(state$jobs$process[is_running], function(p) {
                if (is.null(p) || !is.function(p$read_all_error_lines)) {
                    return(NA_character_)
                }
                tryCatch(p$read_all_error_lines(), error = function(e) {
                    NA_character_
                })
            })
        )

        # close poll connections and release process handles for terminated jobs
        for (i in is_running) {
            sim_proc_close_poll(state$jobs$process[[i]])
        }
        set(
            state$jobs,
            is_running,
            "process",
            list(vector("list", length(is_running)))
        )
    }

    # clean up all in-flight EPTEMP-* directories and pipeline process handles
    if (!is.null(state$pipelines)) {
        for (pipe in state$pipelines) {
            ep_pipeline_cleanup(pipe)
        }
    }

    # check if any waiting simulations
    is_waiting <- which(state$jobs$status %chin% c("waiting", "ready"))

    # change status
    if (length(is_waiting)) {
        set(state$jobs, is_waiting, "status", "cancelled")
    }

    # print info of terminated jobs
    if (isTRUE(state$options$echo)) {
        if (length(is_running)) {
            terminated <- state$jobs[
                is_running,
                get_sim_status_string("terminated", index, model, weather)
            ]
            cat_line(terminated, col = "white", background_col = "red")
        }

        if (length(is_waiting)) {
            cancelled <- state$jobs[
                is_waiting,
                get_sim_status_string("cancelled", index, model, weather)
            ]
            cat_line(cancelled, col = "white", background_col = "red")
        }
    }

    state
}
# nocov end

schedule_next_sim <- function(state) {
    # refill ALL available num_parallel slots in this tick
    n_active <- sum(state$jobs$status %chin% c("running", "ready"))
    avail <- as.integer(state$options$num_parallel) - n_active
    if (avail <= 0L) {
        return(state)
    }

    waiting <- which(state$jobs$status == "waiting")
    if (!length(waiting)) {
        return(state)
    }

    n_sched <- min(avail, length(waiting))
    set(state$jobs, waiting[seq_len(n_sched)], "status", "ready")

    state
}

ep_sim_record_completion <- function(state, idx, pipe) {
    res <- pipe$result
    # somehow get_exit_status() function may return NA after execution
    # of a (successful) command
    # ref: https://github.com/r-lib/processx/issues/220
    exit_status <- res$exit_status
    if (is.null(exit_status) || is.na(exit_status)) {
        exit_status <- 0L
    }
    exit_status <- as.integer(exit_status)

    status_val <- if (identical(res$api$phase, "stopped")) {
        "stopped"
    } else if (exit_status == 0L) {
        "completed"
    } else {
        "failed"
    }

    sim_proc_close_poll(state$jobs$process[[idx]])
    set(state$jobs, idx, "process", list(list(NULL)))
    set(state$jobs, idx, "stdout", list(list(unlist(res$run$stdout))))
    set(state$jobs, idx, "stderr", list(list(unlist(res$run$stderr))))
    set(state$jobs, idx, "exit_status", exit_status)
    set(state$jobs, idx, "result", list(list(res)))
    set(state$jobs, idx, "status", status_val)
    set(state$jobs, idx, "end_time", current())

    state$pipelines[[idx]] <- NULL
    if (is.function(state$options$on_finish)) {
        run__invoke_on_finish(state, idx)
    }
    invisible(state)
}

ep_sim_emit_completed <- function(state, completed_idx) {
    if (!length(completed_idx)) {
        return(invisible(NULL))
    }

    if (isTRUE(state$options$echo)) {
        comp <- get_sim_status_string(
            "completed",
            state$jobs$index[completed_idx],
            state$jobs$model[completed_idx],
            state$jobs$weather[completed_idx],
            state$jobs$exit_status[completed_idx]
        )
        cli::cli_progress_output(
            paste0(comp, collapse = "\n"),
            id = state$progress,
            .envir = state$env
        )
    }
    cli::cli_progress_update(
        inc = length(completed_idx),
        id = state$progress,
        .envir = state$env
    )
    invisible(NULL)
}

ep_sim_apply_advance <- function(state, idx, pipe, adapter) {
    ep_pipeline_advance(pipe, adapter = adapter, wait = FALSE)

    if (isTRUE(pipe$completed)) {
        ep_sim_record_completion(state, idx, pipe)
        return(TRUE)
    }

    set(state$jobs, idx, "process", list(list(pipe$active_res$run$process)))
    FALSE
}

handle_sim_events <- function(state) {
    running_idx <- which(state$jobs$status == "running")
    if (!length(running_idx)) {
        return(state)
    }

    adapter <- state$adapter %||% default_sim_runner_adapter()
    completed_idx <- integer()

    for (i in running_idx) {
        proc <- state$jobs$process[[i]]
        if (sim_proc_is_alive(proc)) {
            next
        }

        pipe <- state$pipelines[[i]]
        stage <- pipe$active_stage
        stage_res <- ep_pipeline_collect_stage(pipe)
        set(state$jobs, i, "process", list(list(NULL)))
        ep_pipeline_apply_stage_result(pipe, stage, stage_res)

        if (ep_sim_apply_advance(state, i, pipe, adapter)) {
            completed_idx <- c(completed_idx, i)
        }
    }

    ep_sim_emit_completed(state, completed_idx)

    state
}

do_sim <- function(state) {
    ready <- which(state$jobs$status == "ready")
    if (!length(ready)) {
        return(state)
    }

    # Clean up any EPTEMP-* directories or processes created inside this tick
    # if launching a pipeline fails before the updated state list is returned.
    committed <- FALSE
    on.exit(if (!committed) kill_all_sims(state), add = TRUE)

    adapter <- state$adapter %||% default_sim_runner_adapter()
    epmacro <- isTRUE(state$options$epmacro %||% TRUE)
    expand_obj <- isTRUE(state$options$expand_obj %||% TRUE)
    eso_to_ip <- isTRUE(state$options$eso_to_ip %||% FALSE)
    output <- state$options$output %||% "default"
    readvars <- if (is.null(state$options$readvars)) {
        NULL
    } else {
        isTRUE(state$options$readvars)
    }
    output_prefix <- state$options$output_prefix %||% NULL
    output_suffix <- state$options$output_suffix %||% "C"
    idd <- state$options$idd %||% NULL
    completed_idx <- integer()

    for (i in ready) {
        set(state$jobs, i, "status", "running")
        set(state$jobs, i, "start_time", current())

        if (isTRUE(state$options$echo)) {
            run_msg <- get_sim_status_string(
                "running",
                state$jobs$index[[i]],
                state$jobs$model[[i]],
                state$jobs$weather[i]
            )
            cli::cli_progress_output(
                paste0(run_msg, collapse = "\n"),
                id = state$progress,
                .envir = state$env
            )
        }

        pipe <- ep_pipeline_init(
            model = state$jobs$model[[i]],
            weather = unlist(state$jobs$weather[[i]]),
            output_dir = state$jobs$output_dir[[i]],
            output_prefix = output_prefix,
            output_suffix = output_suffix,
            epmacro = epmacro,
            expand_obj = expand_obj,
            annual = isTRUE(state$jobs$annual[[i]]),
            design_day = isTRUE(state$jobs$design_day[[i]]),
            eso_to_ip = eso_to_ip,
            readvars = readvars,
            echo = FALSE,
            idd = idd,
            eplus = state$jobs$energyplus_exe[[i]],
            resources = state$jobs$resources[[i]],
            adapter = adapter,
            backend = state$options$api_setup %||%
                state$options$backend %||%
                "cli",
            output = output,
            extra_protected_paths = if (!is.null(state$extra_protected_paths)) {
                state$extra_protected_paths[[i]]
            } else {
                NULL
            },
            ext_info = if (!is.null(state$pre_scanned_ext)) {
                state$pre_scanned_ext[[i]]
            } else {
                NULL
            },
            claimed_outputs = if (!is.null(state$claimed_outputs)) {
                state$claimed_outputs[[i]]
            } else {
                NULL
            },
            env = state$options$env %||% NULL
        )
        state$pipelines[[i]] <- pipe

        if (ep_sim_apply_advance(state, i, pipe, adapter)) {
            completed_idx <- c(completed_idx, i)
        }
    }

    ep_sim_emit_completed(state, completed_idx)

    committed <- TRUE
    state
}

get_sim_status_string <- function(
    type,
    index,
    model,
    weather,
    exit_code = NULL
) {
    status <- c("running", "completed", "cancelled", "terminated", "skipped")
    if (length(type) == 1L && type %in% status) {
        type <- switch(
            type,
            running = "RUNNING   ",
            completed = "COMPLETED ",
            cancelled = "CANCELLED ",
            terminated = "TERMINATED",
            skipped = "SKIPPED   "
        )
        if (!is.null(exit_code)) type[exit_code != 0L] <- "FAILED    "
    }

    mes <- paste0(
        lpad(index, "0"),
        "|",
        type,
        " --> ",
        "[IDF]",
        surround(basename(model))
    )

    has_epw <- !vlapply(weather, function(x) is.null(x) || is.na(x))

    if (any(has_epw)) {
        mes[has_epw] <- paste0(
            mes[has_epw],
            " + ",
            "[EPW]",
            surround(basename(unlist(weather[has_epw])))
        )
    }

    mes
}

are_all_completed <- function(state) {
    all(state$jobs$status %chin% c("completed", "failed", "stopped", "skipped"))
}

pre_job_inputs <- function(
    model,
    weather,
    output_dir,
    design_day = FALSE,
    annual = FALSE,
    eplus = NULL,
    skip = NULL
) {
    n <- length(model)
    if (is.null(skip)) {
        skip <- rep.int(FALSE, n)
    } else {
        assert_logical(skip, len = n, any.missing = FALSE)
    }
    active <- !skip

    if (any(active)) {
        assert_file_exists(model[active])
    }
    model_norm <- character(n)
    if (any(active)) {
        model_norm[active] <- normalizePath(model[active], mustWork = TRUE)
    }
    if (any(skip)) {
        model_norm[skip] <- run__normalize_existing_paths(
            model[skip],
            is_dir = FALSE,
            resolve_leaf = FALSE
        )
    }
    model <- model_norm

    jobs <- data.table(model = model)

    # validate output_dir
    assert_character(output_dir, any.missing = FALSE, null.ok = TRUE)
    if (is.null(output_dir)) {
        if (anyDuplicated(model)) {
            abort(
                "'model' cannot have any duplications when 'output_dir' is NULL.",
                "duplicated_sim"
            )
        }
        output_dir <- run__normalize_existing_paths(
            dirname(model),
            is_dir = TRUE
        )
    } else {
        assert_same_len(model, output_dir)
        output_dir <- run__normalize_existing_paths(output_dir, is_dir = TRUE)
    }
    set(jobs, NULL, "output_dir", output_dir)
    if (anyDuplicated(jobs)) {
        abort(
            paste0(
                "Duplication found in the combination of 'model' and 'output_dir'. ",
                "One model could not be run in the same output directory multiple times simultaneously."
            ),
            "duplicated_sim"
        )
    }

    # validate weather
    assert_character(weather, null.ok = TRUE)
    if (is.null(weather)) {
        weather <- rep(NA_character_, length(model))
    } else if (length(weather) == 1L) {
        weather <- rep(weather, length(model))
    } else {
        assert_same_len(model, weather)
    }
    ddy <- is.na(weather)
    weather <- as.list(weather)
    weather[ddy] <- list(NULL)
    if (any(ddy) && length(weather) == 1L) {
        weather <- list()
    }
    set(jobs, NULL, "weather", weather)

    # validate eplus
    if (is.null(eplus)) {
        ep_vec <- rep.int(NA_character_, n)
        if (any(active)) {
            act_idx <- which(active)
            act_models <- model[act_idx]
            uniq_models <- unique(act_models)
            vers <- lapply(uniq_models, get_ver_from_idf_path)
            is_miss <- viapply(vers, length) == 0L
            if (any(is_miss)) {
                msg <- paste0(
                    "  #",
                    lpad(seq_along(uniq_models[is_miss])),
                    "| ",
                    surround(uniq_models[is_miss]),
                    collapse = "\n"
                )
                abort(
                    paste0(
                        "Missing version field in input IDF file. Failed to determine the ",
                        "version of EnergyPlus to use:\n",
                        msg
                    ),
                    "miss_idf_ver"
                )
            }
            uniq_exes <- vcapply(vers, function(v) eplus_exe(v[[1L]]))
            ep_vec[act_idx] <- uniq_exes[collapse::fmatch(
                act_models,
                uniq_models
            )]
        }
        if (any(skip)) {
            for (i in which(skip)) {
                if (file.exists(model[[i]])) {
                    ver_i <- tryCatch(
                        get_ver_from_idf_path(model[[i]]),
                        error = function(e) NULL
                    )
                    if (length(ver_i)) {
                        ep_vec[[i]] <- tryCatch(
                            eplus_exe(ver_i[[1L]]),
                            error = function(e) NA_character_
                        )
                    }
                }
            }
        }
        set(jobs, NULL, "energyplus_exe", ep_vec)
    } else {
        if (length(eplus) != 1L) {
            assert_same_len(model, eplus)
            ep_in <- eplus
        } else {
            ep_in <- rep.int(eplus, n)
        }
        ep_vec <- rep.int(NA_character_, n)
        if (any(active)) {
            ep_vec[active] <- vcapply(ep_in[active], eplus_exe)
        }
        if (any(skip)) {
            for (i in which(skip)) {
                ep_vec[[i]] <- tryCatch(
                    eplus_exe(ep_in[[i]]),
                    error = function(e) NA_character_
                )
            }
        }
        set(jobs, NULL, "energyplus_exe", ep_vec)
    }

    # validate design_day and annual
    assert_logical(design_day, any.missing = FALSE)
    assert_logical(annual, any.missing = FALSE)
    if (length(design_day) != 1L) {
        assert_same_len(model, design_day)
    }
    if (length(annual) != 1L) {
        assert_same_len(model, annual)
    }
    if (any(annual & design_day)) {
        abort(
            "Cannot force both design-day-only simulation and annual simulation at the same time",
            "both_ddy_annual"
        )
    }
    set(jobs, NULL, c("design_day", "annual"), list(design_day, annual))

    set(jobs, NULL, "index", seq_len(nrow(jobs)))
    setcolorder(jobs, "index")

    jobs
}

#' Run simulations of EnergyPlus models.
#'
#' @param model A path (for `run_idf()`) or a vector of paths (for
#'        `run_multi()`) of EnergyPlus IDF or IMF files.
#'
#' @param weather A path (for `run_idf()`) or a vector of paths (for
#'        `run_multi()`) of EnergyPlus EPW weather files.
#'        If set to `NULL`, design-day-only simulation will be triggered,
#'        regardless of the `design-day` value.
#'        For `run_multi()`, `weather` can also be a single EPW file path. In
#'        this case, that weather will be used for all simulations; otherwise,
#'        `model` and `weather` should have the same length. You can set to
#'        design-day-only simulation to some specific simulations by setting the
#'        corresponding weather to `NA`.
#'
#' @param output_dir Output directory path (for `rum_idf()`) or paths (for
#'        `run_mult()`). If NULL, the directory of input model is used. For
#'        `run_multi()`, `output_dir`, if not `NULL`, should have the same
#'        length as `model`. Any duplicated combination of `model` and
#'        `output_dir` is prohibited.
#'
#' @param design_day Force design-day-only simulation. For `rum_multi()`,
#'        `design_day` can also be a logical vector which has the same length as
#'        `model`. Note that `design_day` and `annual` cannot be all `TRUE` at
#'        the same time. Default: `FALSE`.
#'
#' @param annual Force annual simulation. For `rum_multi()`,
#'        `annual` can also be a logical vector which has the same length as
#'        `model`. Note that `design_day` and `annual` cannot be all `TRUE` at
#'        the same time. Default: `FALSE`.
#'
#' @param backend Simulation engine: `"cli"` (default), experimental `"api"`,
#'   or an initialization `function(api, state)` which selects the API engine.
#'   The API backend supports stock EnergyPlus 9.4 through 26.2 and creates a fresh R process
#'   for each engine run. Preprocessing and result collection use the same pipeline.
#'   A function is executed once in the engine worker
#'   before simulation. Register requests and callbacks using the supplied managed
#'   objects. Capture serializable lexical configuration in a self-contained closure;
#'   Live API objects and native pointers cannot be transferred. The return value is ignored.
#'   Controller failures and worker interrupts yield failed
#'   results with condition metadata; an explicit stop yields a stopped result.
#'   Results record the resolved `"cli"` or `"api"` backend; API results also carry
#'   `$api` metadata. Existing CLI result fields
#'   remain available. Job orchestration may use additional R processes.
#'
#' @param output Simulation output profile controlling which EnergyPlus output
#'   files are moved from the temporary simulation directory into `output_dir`
#'   and which post-processors run: `"default"` (all native outputs,
#'   backward-compatible default), `"minimal"` (`c("sql", "err", "rdd", "mdd")`,
#'   skipping `ReadVarsESO` and `HVAC_Diagram`), `"bare"` (`c("sql", "err")`,
#'   skipping `ReadVarsESO` and `HVAC_Diagram`), or a non-empty character vector
#'   of output types (e.g. `c("sql", "err", "eio")`; see [energyplus()] for all
#'   supported types and aliases). On EnergyPlus v9.4+, `OutputControl:Files` is
#'   configured in the temporary simulation copy of the IDF; for non-default
#'   profiles, pre-existing files in `output_dir` are not speculatively cleaned
#'   before running, only requested outputs produced in the temporary
#'   simulation directory are moved into `output_dir` (overwriting matching
#'   non-protected outputs), and execution aborts before overwriting protected
#'   input models, weather files, or external dependencies. Default: `"default"`.
#'
#' @param on_finish Only applicable to `run_multi()`. Optional per-case
#'   completion hook (`NULL` or a `function(case)`). Invoked synchronously in
#'   the event-loop process right after each case reaches a natural terminal
#'   status (`"completed"`, `"failed"`, or `"stopped"`), before the next queued
#'   case is scheduled; never called for `"skipped"`, `"terminated"`, or
#'   `"cancelled"` cases. `case` is a plain named list with fields `index`,
#'   `name` (filename stem of `idf`), `status`, `exit_status`, `idf`, `epw`,
#'   `output_dir`, `files`, `version`, `energyplus`, `start_time`, `end_time`,
#'   `stdout`, `stderr`, `backend`, plus `api` when `backend == "api"`.
#'   `case$files` contains only that case's existing output files as full
#'   normalized paths keyed identically to `EplusGroupJob$list_files()$type`
#'   (excluding input `idf`, `epw`, `imf`, and `resource` files), so pruning
#'   outputs inside `on_finish` cannot delete inputs or sibling cases' outputs.
#'   On Windows, always pass `expand = FALSE` to `unlink()` (for example,
#'   `unlink(case$files$sqlite, expand = FALSE)` or
#'   `unlink(unlist(case$files), expand = FALSE)`) so paths containing brackets
#'   are not glob-expanded. Return values are discarded by default to avoid
#'   memory accumulation across large batches. Errors thrown inside `on_finish`
#'   are isolated without aborting remaining cases: the simulation's `status`,
#'   `exit_status`, and remaining disk files are preserved, a warning is
#'   emitted, and the message is recorded in a trailing `callback_error` column
#'   (present whenever `on_finish` is supplied). Immediately after `on_finish`
#'   returns, `eplusr` resyncs the case's recorded file inventory against disk.
#'   Supported for both `wait = TRUE` and `wait = FALSE`; when `wait = FALSE`,
#'   the closure is validated and its lexical dependencies are frozen upfront
#'   (following `mirai`-style constraints: use explicit `pkg::fn()` calls for
#'   non-base packages and do not capture live connections, external pointers,
#'   or EnergyPlus handles). Default: `NULL`.
#'
#' @param skip Only applicable to `run_multi()`. Optional explicit selector of
#'   cases to skip before running: `NULL` (skip nothing), a logical vector of
#'   length `length(model)` with no `NA`, an integer vector of 1-based case
#'   indices, or a predicate `function(case)` returning a single non-`NA`
#'   logical (`TRUE` to skip) given a lightweight pre-run list
#'   `list(index, name, idf, epw, output_dir, output_prefix)`. Character case
#'   names are not supported on `run_multi()` (use [EplusGroupJob] or
#'   [ParametricJob] for named cases). `skip` is evaluated upfront in the
#'   caller process before spawning background workers (`wait = FALSE`), so
#'   predicates have no closure-serialization constraints. Skipped cases record
#'   `status = "skipped"`, `exit_status = NA_integer_`, `start_time = NA`, and
#'   `end_time = NA`, and do not trigger `on_finish`. Note that `eplusr` does
#'   not perform implicit content-hash dependency invalidation; for automatic
#'   content-hash DAG caching across models, weather, and R code, use the
#'   `eplustar` package with `targets`. Default: `NULL`.
#'
#' @param env Optional named character vector of per-call environment variable
#'   overrides forwarded to spawned EnergyPlus CLI processes (including pre-
#'   and post-processors) and `callr` background or API workers (for example,
#'   `c(OMP_NUM_THREADS = "1")`). Merged over the inherited environment
#'   (preserving `PATH`, `R_LIBS`, and `EPLUSR_*`); names must be non-missing,
#'   non-empty, and unique, `""` sets an empty value, and `NA_character_`
#'   unsets the variable in the spawned subprocess. Default: `NULL`.
#'
#' @param expand_obj Whether to run ExpandObjects preprocessor before simulation.
#'        Default: TRUE.
#'
#' @param echo Only applicable when `wait` is `TRUE`. Whether to show standard
#'        output and error from EnergyPlus for `run_idf()` and simulation status
#'        for `run_multi()`. Default: `TRUE`.
#'
#' @param wait If `TRUE`, R will hang on and wait all EnergyPlus simulations
#'        finish. If `FALSE`, all EnergyPlus simulations are run in the
#'        background, and a [process][processx::process] object is returned.
#'
#' @param eplus An acceptable input (for `run_idf()`) or inputs (for
#'        `run_multi()`) of [use_eplus()] and [eplus_config()]. If `NULL`, which
#'        is the default, the version of EnergyPlus to use is determined by the
#'        version of input model. For `run_multi()`, `eplus`, if not `NULL`,
#'        should have the same length as `model`.
#'
#' @details
#'
#' `run_idf()` is a wrapper of EnergyPlus itself, plus various pre-processors
#' and post-processors which enables to run EnergyPlus model with different
#' options.
#'
#' `run_multi()` provides the functionality of running multiple models in
#' parallel.
#'
#' It is suggested to run simulations using [EplusJob] class and [EplusGroupJob]
#' class, which provide much more detailed controls on the simulation and also
#' methods to extract simulation outputs.
#'
#' @return
#'
#' * For `run_idf()`, if `wait` is `TRUE`, a named list containing:
#'
#' | No.  | Column        | Type                      | Description                                                          |
#' | ---: | -----         | -----                     | -----                                                                |
#' | 1    | `idf`         | `character(1)`            | Full path of input IDF file                                          |
#' | 2    | `epw`         | `character(1)` or `NULL`  | Full path of input EPW file                                          |
#' | 3    | `version`     | `character(1)`            | Version of called EnergyPlus                                         |
#' | 4    | `exit_status` | `integer(1)` or `NULL`    | Exit status of EnergyPlus. `NULL` if terminated or `wait` is `FALSE` |
#' | 5    | `start_time`  | `POSIXct(1)`              | Start of time of simulation                                          |
#' | 6    | `end_time`    | `POSIXct(1)` or `NULL`    | End of time of simulation. `NULL` if `wait` is `FALSE`               |
#' | 7    | `output_dir`  | `character(1)`            | Full path of simulation output directory                             |
#' | 8    | `energyplus`  | `character(1)`            | Full path of called EnergyPlus executable                            |
#' | 9    | `stdout`      | `character(1)` or `NULL`  | Standard output of EnergyPlus during simulation                      |
#' | 10   | `stderr`      | `character(1)` or `NULL`  | Standard error of EnergyPlus during simulation                       |
#' | 11   | `process`     | [r_process][callr::r_bg()] | A process object which called EnergyPlus and ran the simulation      |
#' | 12   | `backend`     | `character(1)`            | Resolved engine name, `"cli"` or `"api"`                            |
#'
#'   If `wait` is `FALSE`, the [R process][callr::r_bg()] is directly returned.
#'   You can get the results by calling `result <- proc$get_result()` (`proc` is
#'   the returned process). Please note that in this case, `result$process` will
#'   always be `NULL`. But you can easily assign it by running `result$process
#'   <- proc`
#'
#' * For `run_multi()`, if `wait` is TRUE, a
#'   [data.table][data.table::data.table()] containing:
#'
#'   | No.  | Column        | Type        | Description                                                      |
#'   | ---: | -----         | -----       | -----                                                            |
#'   | 1    | `index`       | `integer`   | Index of simulation                                              |
#'   | 2    | `status`      | `character` | Simulation status                                                |
#'   | 3    | `idf`         | `character` | Full path of input IDF file                                      |
#'   | 4    | `epw`         | `character` | Full path of input EPW file. `NA` for design-day-only simulation |
#'   | 5    | `version`     | `character` | Version of EnergyPlus                                            |
#'   | 6    | `exit_status` | `integer`   | Exit status of EnergyPlus. `NA` if terminated                    |
#'   | 7    | `start_time`  | `POSIXct`   | Start of time of simulation                                      |
#'   | 8    | `end_time`    | `POSIXct`   | End of time of simulation.                                       |
#'   | 9    | `output_dir`  | `character` | Full path of simulation output directory                         |
#'   | 10   | `energyplus`  | `character` | Full path of called EnergyPlus executable                        |
#'   | 11   | `stdout`      | `list`      | Standard output of EnergyPlus during simulation                  |
#'   | 12   | `stderr`      | `list`      | Standard error of EnergyPlus during simulation                   |
#'   | 13   | `backend`     | `character` | Resolved engine name, `"cli"` or `"api"`                         |
#'
#'   Both result forms also include API outcome metadata as `api` when the
#'   API engine is selected. For `run_multi()`, a trailing `callback_error`
#'   character column is also appended whenever `on_finish` is supplied
#'   (`NA_character_` when the callback succeeded or was not invoked).
#'
#'   For column `status`, there are 6 possible values:
#'   - `"completed"`: the simulation job is completed successfully
#'   - `"skipped"`: the simulation job was explicitly skipped via `skip`
#'   - `"stopped"`: the simulation was stopped early by an API callback/controller
#'     with partial finalized outputs
#'   - `"failed"`: the simulation job ended with error
#'   - `"terminated"`: the simulation job started but was terminated
#'   - `"cancelled"`: the simulation job was cancelled, i.e. did not start at all
#'
#' * For `run_multi()`, if `wait` is `FALSE`, a [r_process][callr::r_bg()]
#'   object of background R process which handles all simulation jobs is
#'   returned. You can check if the jobs are completed using `$is_alive()` and
#'   get the final data.table using `$get_result()` method.
#'
#' @note
#' If your input model has external file dependencies, e.g. FMU, schedule files,
#' etc. `run_idf()` and `run_multi()` will not work if the output directory is
#' different that where the input mode lives. If this is the case, parse the
#' model using [read_idf()] and use [Idf$run()][Idf] or [eplus_job()] instead.
#' They are able to automatically change the paths of external files to absolute
#' paths or copy them into the output directory, based on your choice.
#'
#' @references
#' [Running EnergyPlus from Command Line (EnergyPlus GitHub Repository)](https://github.com/NatLabRockies/EnergyPlus/blob/develop/doc/running-energyplus-from-command-line.md)
#'
#' @examples
#' \dontrun{
#' idf_path <- system.file("extdata/1ZoneUncontrolled.idf", package = "eplusr")
#'
#' if (is_avail_eplus("8.8")) {
#'     # run a single model
#'     epw_path <- file.path(
#'         eplus_config("8.8")$dir,
#'         "WeatherData",
#'         "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
#'     )
#'
#'     run_idf(idf_path, epw_path, output_dir = tempdir())
#'
#'     # run multiple model in parallel
#'     idf_paths <- file.path(eplus_config("8.8")$dir, "ExampleFiles",
#'         c("1ZoneUncontrolled.idf", "1ZoneUncontrolledFourAlgorithms.idf")
#'     )
#'     epw_paths <- rep(epw_path, times = 2L)
#'     output_dirs <- file.path(tempdir(), tools::file_path_sans_ext(basename(idf_paths)))
#'     run_multi(idf_paths, epw_paths, output_dir = output_dirs)
#' }
#' }
#' @rdname run_model
#' @seealso
#' [EplusJob] class and [ParametricJob] class which provide a more friendly
#' interface to run EnergyPlus simulations and collect outputs.
#' @author Hongyuan Jia
#' @export
run_idf <- function(
    model,
    weather,
    output_dir,
    design_day = FALSE,
    annual = FALSE,
    expand_obj = TRUE,
    wait = TRUE,
    echo = TRUE,
    eplus = NULL,
    backend = "cli",
    output = "default",
    env = NULL
) {
    env <- run__validate_env(env)
    configuration <- run__backend(backend)
    backend <- configuration$engine
    api_setup <- configuration$setup
    assert_flag(wait)
    profile <- run__output_profile(output)

    if (is.null(weather)) {
        design_day <- TRUE
    }

    eplus <- get_eplus_loc_from_input(model, eplus)

    start_time <- current()

    post_fun <- function(res) {
        out <- list()
        out$idf <- normalizePath(model, mustWork = FALSE)
        if (is.na(res$file$epw)) {
            out["epw"] <- list(NULL)
        } else {
            out$epw <- normalizePath(weather, mustWork = FALSE)
        }
        out$version <- res$version
        out$exit_status <- res$exit_status
        out$start_time <- res$start_time
        out$end_time <- res$end_time
        out$output_dir <- res$output_dir
        out$energyplus <- normalizePath(
            file.path(res$energyplus, eplus_exe_name(res$energyplus))
        )
        out$stdout <- unlist(res$run$stdout)
        # in case there is no stderr message
        out["stderr"] <- list(unlist(res$run$stderr))
        out$backend <- res$backend
        if (identical(res$backend, "api")) {
            out$api <- res$api
        }
        out
    }

    proc <- run_command(
        function(
            model,
            weather,
            output_dir,
            annual,
            design_day,
            echo,
            eplus,
            post_fun,
            expand_obj,
            backend,
            output,
            readvars,
            env
        ) {
            post_fun(energyplus(
                model = model,
                weather = weather,
                output_dir = output_dir,
                annual = annual,
                design_day = design_day,
                echo = echo,
                eplus = eplus,
                expand_obj = expand_obj,
                readvars = readvars,
                backend = backend,
                output = output,
                env = env
            ))
        },
        list(
            model = model,
            weather = weather,
            output_dir = output_dir,
            annual = annual,
            design_day = design_day,
            echo = echo,
            eplus = eplus,
            post_fun = post_fun,
            expand_obj = expand_obj,
            backend = api_setup %||% backend,
            output = profile,
            readvars = profile$readvars,
            env = env
        ),
        wd = tempdir(),
        call_r = TRUE,
        wait = wait,
        kill_tree = backend == "api",
        env = env
    )

    if (!wait) {
        return(proc$process)
    }

    out <- proc$process$get_result()
    out$process <- proc$process
    out
}

#' @export
#' @rdname run_model
run_multi <- function(
    model,
    weather,
    output_dir,
    design_day = FALSE,
    annual = FALSE,
    expand_obj = TRUE,
    wait = TRUE,
    echo = TRUE,
    eplus = NULL,
    backend = "cli",
    output = "default",
    on_finish = NULL,
    skip = NULL,
    env = NULL
) {
    env <- run__validate_env(env)
    configuration <- run__backend(backend)
    backend <- configuration$engine
    api_setup <- configuration$setup
    # for weather, NA here means design-day-simulation
    assert_flag(expand_obj)
    assert_flag(wait)
    assert_flag(echo)
    profile <- run__output_profile(output)
    on_finish <- run__validate_on_finish(on_finish, wait = wait)

    assert_character(model, any.missing = FALSE)
    assert_character(output_dir, any.missing = FALSE, null.ok = TRUE)
    assert_character(weather, null.ok = TRUE)
    n_cases <- length(model)
    # Normalize existing caller-supplied source model inputs before evaluating
    # `skip(case)` so source symlinks present consistent canonical `idf`/`name`/
    # `output_prefix` to both `skip` and `on_finish`; non-existent paths stay
    # unresolved for skipped cases.
    ex_model <- nzchar(model) & file.exists(model)
    if (any(ex_model)) {
        model[ex_model] <- normalizePath(model[ex_model], mustWork = TRUE)
    }
    skip_dirs <- if (is.null(output_dir)) {
        dirname(model)
    } else {
        assert_same_len(model, output_dir)
        output_dir
    }
    skip_epws <- if (is.null(weather)) {
        rep.int(NA_character_, n_cases)
    } else if (length(weather) == 1L) {
        rep.int(weather, n_cases)
    } else {
        assert_same_len(model, weather)
        weather
    }
    skip_mask <- run__resolve_skip(
        skip = skip,
        models = model,
        weathers = skip_epws,
        output_dirs = skip_dirs,
        allow_names = FALSE
    )

    jobs <- pre_job_inputs(
        model,
        weather,
        output_dir,
        design_day,
        annual,
        eplus,
        skip = skip_mask
    )
    set(jobs, NULL, "resources", list())
    options <- list(
        num_parallel = eplusr_option("num_parallel"),
        echo = echo,
        expand_obj = expand_obj,
        readvars = profile$readvars,
        output = profile,
        backend = backend,
        api_setup = api_setup,
        on_finish = on_finish,
        skip = skip_mask,
        env = env
    )
    state <- list(jobs = jobs, options = options)
    state <- run__prepare_multi_protection(state)

    if (wait) {
        post_process_sim_state(run_sim_event_loop(state))
    } else {
        # Redirect background stdout/stderr away from blocking OS pipes so large
        # batches (e.g. 1,000+ skipped cases) never deadlock awaiting a reader.
        out_file <- if (isTRUE(echo)) tempfile("eplusr-multi-out-") else NULL
        err_file <- if (isTRUE(echo)) tempfile("eplusr-multi-err-") else NULL
        proc <- callr::r_bg(
            function(state) post_process_sim_state(run_sim_event_loop(state)),
            args = list(state = state),
            stdout = out_file,
            stderr = err_file,
            package = TRUE,
            cleanup = TRUE,
            cleanup_tree = TRUE,
            supervise = backend == "api",
            env = run__callr_env(env)
        )
        if (!is.null(out_file) || !is.null(err_file)) {
            guard <- new.env(parent = emptyenv())
            guard$files <- c(out_file, err_file)
            reg.finalizer(
                guard,
                function(e) unlink(e$files, force = TRUE, expand = FALSE),
                onexit = TRUE
            )
            attr(proc, ".eplusr_bg_stream_guard") <- guard
        }
        proc
    }
}

post_process_sim_state <- function(state) {
    jobs <- copy(state$jobs)

    set(jobs, NULL, "idf", run__unresolved_path(jobs$model))
    set(jobs, NULL, "model", NULL)

    has_ddy <- "design_day" %in% names(jobs)
    epw_col <- character(nrow(jobs))
    for (i in seq_len(nrow(jobs))) {
        res <- jobs$result[[i]]
        weather <- jobs$weather[[i]]
        has_w <- !is.null(weather) &&
            length(weather) &&
            !is.na(weather[[1L]]) &&
            nzchar(weather[[1L]])
        is_skip <- identical(jobs$status[[i]], "skipped")
        is_ddy <- has_ddy && isTRUE(jobs$design_day[[i]])
        if (is_skip) {
            epw_col[[i]] <- if (has_w && !is_ddy) {
                run__normalize_existing_paths(
                    as.character(weather[[1L]]),
                    is_dir = FALSE,
                    resolve_leaf = TRUE
                )
            } else {
                NA_character_
            }
        } else if (
            is.null(res) ||
                is.null(res$file$epw) ||
                is.na(res$file$epw) ||
                !has_w
        ) {
            epw_col[[i]] <- NA_character_
        } else {
            epw_col[[i]] <- normalizePath(
                as.character(weather[[1L]]),
                mustWork = FALSE
            )
        }
    }
    set(jobs, NULL, "epw", epw_col)
    set(jobs, NULL, "weather", NULL)

    # Prefer the stored result version so portable restored jobs without host-local
    # energyplus_exe paths still report their EnergyPlus version cleanly.
    set(
        jobs,
        NULL,
        "version",
        apply2_chr(jobs$result, jobs$energyplus_exe, function(res, ep) {
            if (
                !is.null(res) &&
                    !is.null(res$version) &&
                    length(res$version) &&
                    !is.na(res$version)
            ) {
                as.character(res$version)
            } else if (
                !is.na(ep) && file.exists(file.path(dirname(ep), "Energy+.idd"))
            ) {
                as.character(get_ver_from_eplus_path(dirname(ep)))
            } else {
                NA_character_
            }
        })
    )

    set(
        jobs,
        NULL,
        "output_dir",
        apply2_chr(jobs$result, jobs$output_dir, function(res, fallback) {
            if (
                !is.null(res) &&
                    !is.null(res$output_dir) &&
                    length(res$output_dir) &&
                    !is.na(res$output_dir[[1L]])
            ) {
                as.character(res$output_dir[[1L]])
            } else {
                as.character(fallback)
            }
        })
    )

    setnames(jobs, "energyplus_exe", "energyplus")

    cols <- c(
        "index",
        "status",
        "idf",
        "epw",
        "version",
        "exit_status",
        "start_time",
        "end_time",
        "output_dir",
        "energyplus",
        "stdout",
        "stderr"
    )

    # Batch results retain a scalar engine label, never the initializer closure.
    set(jobs, NULL, "backend", state$options$backend %||% "cli")
    cols <- c(cols, "backend")
    if (identical(state$options$backend, "api")) {
        set(
            jobs,
            NULL,
            "api",
            lapply(jobs$result, function(res) {
                if (is.list(res)) res$api else NULL
            })
        )
        cols <- c(cols, "api")
    }
    if ("callback_error" %in% names(jobs)) {
        cols <- c(cols, "callback_error")
    }

    set(jobs, NULL, setdiff(names(jobs), cols), NULL)
    setcolorder(jobs, cols)
    jobs
}

# vim: set fdm=marker:

# Resolve the public selector once, keeping engine identity separate from frozen worker setup.
run__backend <- function(backend) {
    if (is.function(backend)) {
        # Validate before freezing so live native resources never enter the worker payload.
        run__check_setup(backend)
        return(list(engine = "api", setup = run__prepare_setup(backend)))
    }
    if (
        !is.character(backend) ||
            length(backend) != 1L ||
            is.na(backend) ||
            !backend %in% c("cli", "api")
    ) {
        abort(
            "'backend' must be 'cli', 'api', or an initialization function(api, state).",
            "backend"
        )
    }
    list(engine = backend, setup = NULL)
}

# Validate per-case `on_finish` callback upfront and freeze lexical dependencies for wait = FALSE.
run__validate_on_finish <- function(on_finish, wait = TRUE) {
    if (is.null(on_finish)) {
        return(NULL)
    }
    if (!is.function(on_finish)) {
        abort(
            "'on_finish' must be NULL or a function accepting at least one argument (case).",
            "on_finish"
        )
    }
    fmls <- if (is.primitive(on_finish)) {
        formals(args(on_finish))
    } else {
        formals(on_finish)
    }
    if (length(fmls) < 1L) {
        abort(
            "'on_finish' must be a function accepting at least one argument (case).",
            "on_finish"
        )
    }
    if (!isTRUE(wait)) {
        run__check_setup(
            on_finish,
            arg = "on_finish",
            error_class = "on_finish"
        )
        on_finish <- run__prepare_setup(
            on_finish,
            arg = "on_finish",
            error_class = "on_finish"
        )
    }
    on_finish
}

# Resolve explicit `skip` argument upfront into a length-N logical mask in the caller process.
run__resolve_skip <- function(
    skip,
    models,
    weathers,
    output_dirs,
    case_names = NULL,
    allow_names = FALSE,
    resolve_names = NULL
) {
    n <- length(models)
    if (is.null(skip)) {
        return(rep.int(FALSE, n))
    }

    if (is.logical(skip)) {
        if (length(skip) != n || anyNA(skip)) {
            abort(
                sprintf(
                    "'skip' logical vector must have length %d with no missing values (NA).",
                    n
                ),
                "skip"
            )
        }
        return(as.logical(skip))
    }

    if (is.numeric(skip)) {
        if (!length(skip)) {
            return(rep.int(FALSE, n))
        }
        if (
            n == 0L ||
                !checkmate::test_integerish(
                    skip,
                    lower = 1L,
                    upper = n,
                    any.missing = FALSE
                )
        ) {
            abort(
                sprintf(
                    "'skip' integer indices must be non-missing whole numbers between 1 and %d.",
                    n
                ),
                "skip"
            )
        }
        mask <- rep.int(FALSE, n)
        mask[as.integer(round(skip))] <- TRUE
        return(mask)
    }

    if (is.character(skip)) {
        if (!isTRUE(allow_names)) {
            abort(
                "'skip' cannot be a character vector of case names for 'run_multi()'. Use a logical vector, integer indices, or a predicate function(case).",
                "skip"
            )
        }
        if (anyNA(skip)) {
            abort(
                "'skip' case names cannot contain missing values (NA).",
                "skip"
            )
        }
        if (!length(skip)) {
            return(rep.int(FALSE, n))
        }
        idx <- tryCatch(
            resolve_names(skip),
            error = function(e) abort(conditionMessage(e), "skip")
        )
        mask <- rep.int(FALSE, n)
        mask[as.integer(idx)] <- TRUE
        return(mask)
    }

    if (is.function(skip)) {
        fmls <- if (is.primitive(skip)) {
            formals(args(skip))
        } else {
            formals(skip)
        }
        if (length(fmls) < 1L) {
            abort(
                "'skip' must be a function accepting at least one argument (case).",
                "skip"
            )
        }

        idf_norm <- run__normalize_existing_paths(
            models,
            is_dir = FALSE,
            resolve_leaf = FALSE
        )
        dir_norm <- run__normalize_existing_paths(output_dirs, is_dir = TRUE)
        epw_norm <- if (is.null(weathers)) {
            rep.int(NA_character_, n)
        } else {
            run__normalize_existing_paths(
                as.character(weathers),
                is_dir = FALSE,
                resolve_leaf = TRUE
            )
        }
        prefixes <- tools::file_path_sans_ext(basename(idf_norm))
        nms <- if (!is.null(case_names)) {
            as.character(case_names)
        } else {
            prefixes
        }

        mask <- logical(n)
        for (i in seq_len(n)) {
            case_obj <- list(
                index = i,
                name = nms[[i]],
                idf = idf_norm[[i]],
                epw = epw_norm[[i]],
                output_dir = dir_norm[[i]],
                output_prefix = prefixes[[i]]
            )
            res <- skip(case_obj)
            if (!is.logical(res) || length(res) != 1L || is.na(res)) {
                abort(
                    sprintf(
                        "'skip' predicate must return a single non-NA logical value (TRUE or FALSE) for case %d (%s).",
                        i,
                        nms[[i]]
                    ),
                    "skip"
                )
            }
            mask[[i]] <- res
        }
        return(mask)
    }

    abort(
        "'skip' must be NULL, a logical vector, integer indices, case names (for group/parametric jobs), or a predicate function(case).",
        "skip"
    )
}

# Parse the EnergyPlus version from the header of an existing `.err` file.
run__read_err_version <- function(err_path) {
    if (
        is.null(err_path) ||
            !length(err_path) ||
            is.na(err_path[[1L]]) ||
            !file.exists(err_path[[1L]])
    ) {
        return(NULL)
    }
    first_lines <- tryCatch(
        readLines(err_path[[1L]], n = 5L, warn = FALSE),
        error = function(e) character()
    )
    if (!length(first_lines)) {
        return(NULL)
    }
    first_lines <- stri_trim_both(first_lines)
    first_lines <- first_lines[nzchar(first_lines)]
    if (!length(first_lines)) {
        return(NULL)
    }
    head_line <- first_lines[[1L]]
    if (!stri_detect_fixed(head_line, "Program Version")) {
        return(NULL)
    }
    m <- stri_match_first_regex(
        head_line,
        "Version\\s+(\\d{1,2}\\.\\d\\.\\d)"
    )
    if (is.na(m[1L, 2L])) {
        return(NULL)
    }
    standardize_ver(m[1L, 2L])
}

# Synthesize a lightweight result list for a skipped case by scanning existing
# on-disk output files matching `(output_prefix, output_suffix)` and parsing `.err`.
run__scan_skipped_result <- function(
    model,
    weather,
    output_dir,
    energyplus_exe = NA_character_,
    output_prefix = NULL,
    output_suffix = "C",
    backend = "cli"
) {
    out_dir <- run__normalize_existing_paths(output_dir, is_dir = TRUE)
    prefix <- output_prefix %||% tools::file_path_sans_ext(basename(model))
    out_map <- get_eplus_output_name(prefix, output_suffix)

    file_list <- vector("list", length(out_map))
    names(file_list) <- names(out_map)
    has_out_dir <- dir.exists(out_dir)
    if (has_out_dir) {
        all_cands <- unique(unlist(out_map, use.names = FALSE))
        existing_set <- all_cands[file.exists(file.path(out_dir, all_cands))]
        for (k in names(out_map)) {
            hits <- out_map[[k]][out_map[[k]] %chin% existing_set]
            file_list[[k]] <- if (length(hits)) hits else NA_character_
        }
    } else {
        for (k in names(out_map)) {
            file_list[[k]] <- NA_character_
        }
    }

    w_val <- unlist(weather, use.names = FALSE)
    epw_base <- if (
        length(w_val) && !is.na(w_val[[1L]]) && nzchar(w_val[[1L]])
    ) {
        basename(as.character(w_val[[1L]]))
    } else {
        NA_character_
    }
    file_list$epw <- if (
        has_out_dir &&
            !is.na(epw_base) &&
            file.exists(file.path(out_dir, epw_base))
    ) {
        epw_base
    } else {
        NA_character_
    }
    file_list$imf <- NA_character_
    file_list <- file_list[order(names(file_list))]
    idf_base <- if (
        !is.null(model) &&
            length(model) &&
            !is.na(model[[1L]]) &&
            nzchar(model[[1L]])
    ) {
        basename(model[[1L]])
    } else {
        NA_character_
    }
    file_list$idf <- if (
        has_out_dir &&
            !is.na(idf_base) &&
            file.exists(file.path(out_dir, idf_base))
    ) {
        idf_base
    } else {
        NA_character_
    }
    file_list$resource <- NA_character_

    err_name <- file_list$err
    err_path <- if (length(err_name) && !is.na(err_name[[1L]])) {
        file.path(out_dir, err_name[[1L]])
    } else {
        NULL
    }
    ver <- run__read_err_version(err_path)
    if (
        is.null(ver) &&
            !is.null(energyplus_exe) &&
            length(energyplus_exe) &&
            !is.na(energyplus_exe[[1L]]) &&
            file.exists(file.path(dirname(energyplus_exe[[1L]]), "Energy+.idd"))
    ) {
        ver <- tryCatch(
            get_ver_from_eplus_path(dirname(energyplus_exe[[1L]])),
            error = function(e) NULL
        )
    }

    ep_dir <- if (
        !is.null(energyplus_exe) &&
            length(energyplus_exe) &&
            !is.na(energyplus_exe[[1L]]) &&
            nzchar(energyplus_exe[[1L]])
    ) {
        normalizePath(dirname(energyplus_exe[[1L]]), mustWork = FALSE)
    } else {
        NA_character_
    }

    list(
        version = ver,
        energyplus = ep_dir,
        start_time = as.POSIXct(NA),
        end_time = as.POSIXct(NA),
        exit_status = NA_integer_,
        output_dir = out_dir,
        file = file_list,
        run = data.table(
            program = character(),
            exit_status = list(),
            start_time = list(),
            end_time = list(),
            stdout = list(),
            stderr = list()
        ),
        backend = backend
    )
}

# Pre-mark skipped job rows after event-loop initialization, reusing matching
# prior results or scanning on-disk outputs and emitting SKIPPED progress lines.
run__apply_skipped_jobs <- function(state) {
    skip_mask <- state$options$skip
    if (is.null(skip_mask) || !any(skip_mask)) {
        return(state)
    }

    skipped_idx <- which(skip_mask)
    prior_list <- state$prior_results
    backend <- state$options$backend %||% "cli"
    output_prefix <- state$options$output_prefix %||% NULL
    output_suffix <- state$options$output_suffix %||% "C"
    has_ep_col <- "energyplus_exe" %in% names(state$jobs)
    has_cb_col <- "callback_error" %in% names(state$jobs)

    for (i in skipped_idx) {
        prior <- if (!is.null(prior_list) && length(prior_list) >= i) {
            prior_list[[i]]
        } else {
            NULL
        }

        reused_prior <- !is.null(prior) && is.list(prior$result)
        if (reused_prior) {
            res <- run__resync_result_files(prior$result)
            st_time <- prior$start_time %||%
                res$start_time %||%
                as.POSIXct(NA)
            en_time <- prior$end_time %||% res$end_time %||% as.POSIXct(NA)
            if (
                has_ep_col &&
                    is.na(state$jobs$energyplus_exe[[i]]) &&
                    !is.null(prior$energyplus_exe) &&
                    !is.na(prior$energyplus_exe[[1L]])
            ) {
                set(
                    state$jobs,
                    i,
                    "energyplus_exe",
                    as.character(prior$energyplus_exe[[1L]])
                )
            }
        } else {
            ep_exe <- if (has_ep_col) {
                state$jobs$energyplus_exe[[i]]
            } else {
                NA_character_
            }
            res <- run__scan_skipped_result(
                model = state$jobs$model[[i]],
                weather = state$jobs$weather[[i]],
                output_dir = state$jobs$output_dir[[i]],
                energyplus_exe = ep_exe,
                output_prefix = output_prefix,
                output_suffix = output_suffix,
                backend = backend
            )
            st_time <- as.POSIXct(NA)
            en_time <- as.POSIXct(NA)
        }

        set(state$jobs, i, "status", "skipped")
        set(state$jobs, i, "exit_status", NA_integer_)
        set(state$jobs, i, "result", list(list(res)))
        set(state$jobs, i, "start_time", st_time)
        set(state$jobs, i, "end_time", en_time)
        set(state$jobs, i, "stdout", list(list(NULL)))
        set(state$jobs, i, "stderr", list(list(NULL)))
        if (has_cb_col) {
            set(state$jobs, i, "callback_error", NA_character_)
        }

        # Register existing outputs of skipped cases in the shared-directory
        # claimed registry before active cases launch so active siblings cannot
        # delete or overwrite them (e.g. A.idf meter vs skipped AMeter.idf).
        if (
            !is.null(state$claimed_outputs) &&
                is.environment(state$claimed_outputs[[i]])
        ) {
            out_dir_i <- state$jobs$output_dir[[i]]
            out_files <- run__result_output_paths(res, fallback_dir = out_dir_i)
            if (reused_prior) {
                ep_exe <- if (has_ep_col) {
                    state$jobs$energyplus_exe[[i]]
                } else {
                    NA_character_
                }
                scanned <- run__scan_skipped_result(
                    model = state$jobs$model[[i]],
                    weather = state$jobs$weather[[i]],
                    output_dir = out_dir_i,
                    energyplus_exe = ep_exe,
                    output_prefix = output_prefix,
                    output_suffix = output_suffix,
                    backend = backend
                )
                out_files <- unique(c(
                    out_files,
                    run__result_output_paths(scanned, fallback_dir = out_dir_i)
                ))
            }
            if (length(out_files)) {
                claimed_env <- state$claimed_outputs[[i]]
                owner <- list(
                    sim_dir = paste0("skipped:", i),
                    model = basename(state$jobs$model[[i]])
                )
                for (k in run__expand_path_keys(out_files)) {
                    if (!exists(k, envir = claimed_env, inherits = FALSE)) {
                        assign(k, owner, envir = claimed_env)
                    }
                }
            }
        }
    }

    if (isTRUE(state$options$echo)) {
        skipped_msg <- get_sim_status_string(
            "skipped",
            state$jobs$index[skipped_idx],
            state$jobs$model[skipped_idx],
            state$jobs$weather[skipped_idx]
        )
        cli::cli_progress_output(
            paste0(skipped_msg, collapse = "\n"),
            id = state$progress,
            .envir = state$env
        )
    }
    cli::cli_progress_update(
        inc = length(skipped_idx),
        id = state$progress,
        .envir = state$env
    )

    state
}

# Extract existing unresolved output file paths from a simulation result object.
run__result_output_paths <- function(res, fallback_dir = NULL) {
    if (!is.list(res) || !is.list(res$file) || !length(res$file)) {
        return(character())
    }
    res_dir <- res$output_dir %||% fallback_dir
    if (is.null(res_dir) || !length(res_dir) || is.na(res_dir[[1L]])) {
        return(character())
    }
    nms <- names(res$file)
    if (is.null(nms)) {
        return(character())
    }
    keep_keys <- nms[!(nms %chin% RUN__CASE_INPUT_FILE_KEYS)]
    if (!length(keep_keys)) {
        return(character())
    }
    vals <- unlist(res$file[keep_keys], use.names = FALSE)
    vals <- as.character(vals)
    vals <- vals[!is.na(vals) & nzchar(vals)]
    if (!length(vals)) {
        return(character())
    }
    full <- run__unresolved_path(file.path(res_dir[[1L]], vals))
    full[file.exists(full)]
}

# Build the output-only `case$files` map as normalized full paths keyed identically to `$list_files()$type`.
run__case_output_files <- function(res) {
    empty <- stats::setNames(list(), character(0L))
    if (!is.list(res) || !is.list(res$file) || !length(res$file)) {
        return(empty)
    }
    out_dir <- res$output_dir
    if (is.null(out_dir) || !length(out_dir) || is.na(out_dir[[1L]])) {
        return(empty)
    }
    nms <- names(res$file)
    if (is.null(nms)) {
        return(empty)
    }

    keep_keys <- nms[!(nms %chin% RUN__CASE_INPUT_FILE_KEYS)]
    if (!length(keep_keys)) {
        return(empty)
    }

    files <- vector("list", length(keep_keys))
    names(files) <- keep_keys
    has_any <- logical(length(keep_keys))

    for (k in seq_along(keep_keys)) {
        vals <- res$file[[keep_keys[[k]]]]
        if (is.null(vals) || !length(vals)) {
            next
        }
        vals <- as.character(vals)
        vals <- vals[!is.na(vals) & nzchar(vals)]
        if (!length(vals)) {
            next
        }
        full <- normalizePath(file.path(out_dir, vals), mustWork = FALSE)
        exists_mask <- file.exists(full)
        if (any(exists_mask)) {
            files[[k]] <- full[exists_mask]
            has_any[[k]] <- TRUE
        }
    }

    files[has_any]
}

# Assemble the plain named list passed to `on_finish(case)` for a finalized case row.
run__build_case_payload <- function(state, idx) {
    jobs <- state$jobs
    res <- jobs$result[[idx]]
    model_path <- jobs$model[[idx]]
    case_name <- if (
        "case_name" %in%
            names(jobs) &&
            !is.na(jobs$case_name[[idx]]) &&
            nzchar(jobs$case_name[[idx]])
    ) {
        as.character(jobs$case_name[[idx]])
    } else {
        tools::file_path_sans_ext(basename(model_path))
    }

    weather_val <- jobs$weather[[idx]]
    epw_val <- if (
        is.null(res$file$epw) ||
            is.na(res$file$epw) ||
            is.null(weather_val) ||
            !length(weather_val) ||
            is.na(weather_val[[1L]])
    ) {
        NA_character_
    } else {
        normalizePath(as.character(weather_val[[1L]]), mustWork = FALSE)
    }

    out_dir <- res$output_dir %||% jobs$output_dir[[idx]]
    out_dir_val <- if (is.null(out_dir) || is.na(out_dir[[1L]])) {
        NA_character_
    } else {
        normalizePath(as.character(out_dir[[1L]]), mustWork = FALSE)
    }

    ver_val <- if (
        !is.null(res$version) &&
            length(res$version) &&
            !is.na(res$version[[1L]])
    ) {
        as.character(res$version[[1L]])
    } else {
        NA_character_
    }

    ep_exe <- if ("energyplus_exe" %in% names(jobs)) {
        jobs$energyplus_exe[[idx]]
    } else {
        NULL
    }
    ep_val <- if (!is.null(ep_exe) && length(ep_exe) && !is.na(ep_exe[[1L]])) {
        as.character(ep_exe[[1L]])
    } else if (
        !is.null(res$energyplus) &&
            length(res$energyplus) &&
            !is.na(res$energyplus[[1L]])
    ) {
        as.character(res$energyplus[[1L]])
    } else {
        NA_character_
    }

    backend_val <- as.character(
        res$backend %||% state$options$backend %||% "cli"
    )[[1L]]

    payload <- list(
        index = as.integer(jobs$index[[idx]]),
        name = case_name,
        status = as.character(jobs$status[[idx]])[[1L]],
        exit_status = as.integer(jobs$exit_status[[idx]]),
        idf = normalizePath(model_path, mustWork = FALSE),
        epw = epw_val,
        output_dir = out_dir_val,
        files = run__case_output_files(res),
        version = ver_val,
        energyplus = ep_val,
        start_time = jobs$start_time[[idx]],
        end_time = jobs$end_time[[idx]],
        stdout = jobs$stdout[[idx]],
        stderr = jobs$stderr[[idx]],
        backend = backend_val
    )
    if (identical(backend_val, "api")) {
        payload$api <- res$api
    }
    payload
}

# Reconcile `res$file` output entries against current disk existence after `on_finish(case)`.
run__resync_result_files <- function(res) {
    if (!is.list(res) || !is.list(res$file) || !length(res$file)) {
        return(res)
    }
    out_dir <- res$output_dir
    if (is.null(out_dir) || !length(out_dir) || is.na(out_dir[[1L]])) {
        return(res)
    }
    nms <- names(res$file)
    if (is.null(nms)) {
        return(res)
    }

    for (key in nms[!(nms %chin% RUN__CASE_INPUT_FILE_KEYS)]) {
        vals <- res$file[[key]]
        if (is.null(vals) || !length(vals) || collapse::allNA(vals)) {
            next
        }
        vals_chr <- as.character(vals)
        valid <- !is.na(vals_chr) & nzchar(vals_chr)
        if (!any(valid)) {
            res$file[[key]] <- NA_character_
            next
        }
        kept <- vals_chr[valid]
        exists_mask <- file.exists(file.path(out_dir, kept))
        if (all(exists_mask)) {
            next
        }
        res$file[[key]] <- if (any(exists_mask)) {
            kept[exists_mask]
        } else {
            NA_character_
        }
    }

    res
}

# Emit the typed `eplusr_warning_on_finish_error` diagnostic safely so
# `options(warn = 2)` cannot escalate it into an uncaught error that aborts
# remaining cases or status collection.
run__warn_on_finish_error <- function(index, name, msg) {
    text <- sprintf(
        "'on_finish' callback failed for case %d (%s): %s",
        as.integer(index),
        as.character(name),
        as.character(msg)
    )
    tryCatch(
        warn(text, "on_finish_error"),
        error = function(e) invisible(NULL)
    )
}

# Run `on_finish(case)` synchronously with return discard, error isolation, and post-hook resync.
run__invoke_on_finish <- function(state, idx) {
    on_finish <- state$options$on_finish
    case_obj <- run__build_case_payload(state, idx)

    cb_err <- NULL
    tryCatch(
        {
            on_finish(case_obj)
            NULL
        },
        error = function(e) {
            msg <- conditionMessage(e)
            if (!length(msg) || !nzchar(msg[[1L]])) {
                msg <- "Unknown error in 'on_finish' callback."
            }
            cb_err <<- msg[[1L]]
            NULL
        }
    )

    # Resync disk inventory unconditionally (even if callback errored after partial pruning).
    res <- state$jobs$result[[idx]]
    if (!is.null(res)) {
        res <- run__resync_result_files(res)
        set(state$jobs, idx, "result", list(list(res)))
    }

    if (!is.null(cb_err)) {
        if (!"callback_error" %in% names(state$jobs)) {
            set(state$jobs, NULL, "callback_error", NA_character_)
        }
        set(state$jobs, idx, "callback_error", cb_err)
        run__warn_on_finish_error(case_obj$index, case_obj$name, cb_err)
    }

    invisible(NULL)
}

# Inspect captured configuration while leaving namespace references and data.table selfrefs portable.
run__check_setup <- function(setup, arg = "backend", error_class = arg) {
    seen <- list()
    functions <- list()
    err_msg <- if (identical(arg, "backend")) {
        "Create API objects and native handles inside the 'backend' initialization function; live objects cannot be transferred to a worker."
    } else {
        sprintf(
            "Cannot capture live connections, external pointers, or EnergyPlus handles in '%s' when 'wait = FALSE'.",
            arg
        )
    }
    # Follow the serialized object graph, recording cycles before visiting dependencies.
    inspect <- function(object) {
        if (
            inherits(
                object,
                c(
                    "EnergyPlusAPI",
                    "EnergyPlusState",
                    "EnergyPlusHandle",
                    "EnergyPlusFunctional",
                    "EnergyPlusSession",
                    "EnergyPlusPluginContext",
                    "connection"
                )
            ) ||
                typeof(object) %in% c("externalptr", "weakref")
        ) {
            abort(err_msg, error_class)
        }
        if (is.function(object)) {
            if (any(vlapply(functions, function(x) identical(x, object)))) {
                return(invisible(NULL))
            }
            functions[[length(functions) + 1L]] <<- object
            env <- environment(object)
            if (is.null(env) || isNamespace(env) || identical(env, baseenv())) {
                return(invisible(NULL))
            }
            # Inspect free variables, not unrelated jobs or pointers in the surrounding caller frame.
            for (name in run__setup_globals(object)) {
                if (exists(name, env, inherits = TRUE)) {
                    inspect(get(name, env, inherits = TRUE))
                }
            }
        } else if (is.environment(object)) {
            if (
                isNamespace(object) ||
                    identical(object, globalenv()) ||
                    identical(object, baseenv()) ||
                    identical(object, emptyenv()) ||
                    any(vlapply(seen, function(x) identical(x, object)))
            ) {
                return(invisible(NULL))
            }
            seen[[length(seen) + 1L]] <<- object
            for (name in ls(object, all.names = TRUE)) {
                inspect(get(name, object, inherits = FALSE))
            }
            # Ordinary environment parents are serialized too; special named environments are not.
            inspect(parent.env(object))
        } else if (is.list(object)) {
            for (value in object) {
                inspect(value)
            }
        }
        # data.table repairs its internal self-reference when deserialized; it is not a user native handle.
        for (attribute in attributes(object)[setdiff(
            names(attributes(object)),
            ".internal.selfref"
        )]) {
            inspect(attribute)
        }
        invisible(NULL)
    }
    inspect(setup)
}

# Keep the experimental ABI gate independent of normal CLI installation discovery.
run__api_version <- function(version) {
    tryCatch(
        api_profile__select(as.character(standardize_ver(version))),
        eplusr_api_error = function(e) abort(conditionMessage(e), "api_version")
    )
    invisible(NULL)
}

# Own exactly one engine lifecycle inside a fresh process; only plain result metadata leaves it.
run__api_engine <- function(directory, args, api_setup = NULL) {
    # This marker is scoped to the package-owned engine worker, never inherited through environment variables.
    worker_pid <- api__running$worker_pid
    api__running$worker_pid <- Sys.getpid()
    on.exit(api__running$worker_pid <- worker_pid, add = TRUE)
    api <- NULL
    state <- NULL
    stage <- "load"
    metadata <- list(
        version = NA_character_,
        api_version = NA_character_,
        library = NA_character_,
        pid = Sys.getpid(),
        phase = "failed",
        stop_reason = NULL,
        native_exit_status = NA_integer_,
        error = NULL
    )
    code <- 1L
    on.exit(if (!is.null(api)) try(api$close(), silent = TRUE), add = TRUE)
    # Preserve failure diagnostics while leaving quarantined native ownership to process exit.
    capture <- function(condition) {
        metadata$error <<- list(
            class = class(condition),
            message = conditionMessage(condition)
        )
        metadata$stop_reason <<- if (inherits(condition, "interrupt")) {
            "interrupt"
        } else {
            paste0(stage, "_error")
        }
        if (!is.null(state)) {
            status <- api$state_manager$status(state)
            metadata$state_phase <<- status$phase
            if (length(status$plugins)) {
                metadata$plugins <<- status$plugins
            }
            metadata$phase <<- if (identical(status$phase, "quarantined")) {
                "quarantined"
            } else {
                "failed"
            }
            metadata$native_exit_status <<- status$exit_code %||% NA_integer_
            if (
                isTRUE(
                    status$stop_reason %in%
                        c(
                            "callback_error",
                            "plugin_initialize_error",
                            "plugin_finalize_error"
                        )
                ) &&
                    !inherits(condition, "interrupt")
            ) {
                metadata$stop_reason <<- status$stop_reason
            }
        }
        code <<- if (inherits(condition, "interrupt")) 130L else 1L
        invisible(NULL)
    }
    tryCatch(
        {
            api <- eplus_api(directory)
            info <- api$info()
            metadata[names(info)[names(info) %in% names(metadata)]] <- info[
                names(info) %in% names(metadata)
            ]
            state <- api$state_manager$new_state()
            api$runtime$set_console_output_status(state, TRUE)
            # Every zone boundary enters R so an OS interrupt can request an orderly native stop.
            api__host_callback(
                api,
                state,
                "callback_begin_zone_timestep_before_init_heat_balance",
                function(s) invisible(NULL)
            )
            stage <- "setup"
            if (!is.null(api_setup)) {
                setup_result <- api_setup(api, state)
                # A package-owned session bridge sends its final snapshot after the cleanup handler.
                # Ordinary user setup return values remain ignored.
                if (inherits(setup_result, "EnergyPlusSessionBridge")) {
                    on.exit(setup_result$finish(metadata), add = TRUE)
                }
            }
            stage <- "engine"
            code <- api$runtime$run_energyplus(state, args)
            status <- api$state_manager$status(state)
            metadata$phase <- status$phase
            metadata$stop_reason <- status$stop_reason
            metadata$native_exit_status <- code
            if (length(status$plugins)) {
                metadata$plugins <- status$plugins
            }
            # A stopped simulation has partial finalized results and must not report full completion.
            if (identical(status$phase, "stopped")) code <- 1L
        },
        error = capture,
        interrupt = capture
    )
    # Preserve the session command reason alongside the underlying native stop reason.
    if (
        exists("setup_result", inherits = FALSE) &&
            inherits(setup_result, "EnergyPlusSessionBridge")
    ) {
        metadata <- setup_result$metadata(metadata)
    }
    list(exit_status = code, api = metadata)
}

# Capture native stdout/stderr through process pipes rather than accumulating callback messages in RAM.
run__api_command <- function(directory, args, wd, echo, api_setup, env = NULL) {
    run <- run_command(
        function(directory, args, api_setup) {
            run__api_engine(directory, args, api_setup)
        },
        list(directory = directory, args = args, api_setup = api_setup),
        wd = wd,
        wait = TRUE,
        echo = echo,
        call_r = TRUE,
        kill_tree = TRUE,
        env = env
    )
    result <- tryCatch(run$process$get_result(), error = function(condition) {
        run__api_failure(condition, wd, NULL)
    })
    # Native helper options can exit(0) before callr writes a lifecycle result.
    if (is.null(result)) {
        result <- run__api_failure(
            simpleError(
                "EnergyPlus API worker exited without returning lifecycle metadata."
            ),
            wd,
            NULL
        )
    }
    run$exit_status <- result$exit_status
    run$api <- result$api
    if (!is.null(result$api$error)) {
        run$stderr <- c(run$stderr, result$api$error$message)
    }
    run
}

# Include replacement-assignment reads that codetools treats as local bindings.
run__setup_globals <- function(fun) {
    # Analyze one lexical scope at a time, so worker-created locals do not capture caller siblings.
    scope <- function(parameters, expression, outer = character()) {
        locals <- parameters
        roots <- character()
        children <- list()
        # First collect whole-variable bindings; nested functions define separate scopes.
        declarations <- function(node) {
            if (!is.call(node)) {
                return(invisible(NULL))
            }
            operator <- if (is.symbol(node[[1L]])) {
                as.character(node[[1L]])
            } else {
                ""
            }
            if (
                operator %in% c("function", "quote", "substitute", "expression")
            ) {
                return(invisible(NULL))
            }
            if (operator %in% c("<-", "=") && is.symbol(node[[2L]])) {
                locals <<- c(locals, as.character(node[[2L]]))
            }
            if (operator == "for") {
                locals <<- c(locals, as.character(node[[2L]]))
            }
            for (index in seq_along(node)[-1L]) {
                if (!identical(node[[index]], quote(expr = ))) {
                    declarations(node[[index]])
                }
            }
            invisible(NULL)
        }
        declarations(expression)
        # Replacement assignment reads its root object before updating the local binding.
        references <- function(node) {
            if (!is.call(node)) {
                return(invisible(NULL))
            }
            operator <- if (is.symbol(node[[1L]])) {
                as.character(node[[1L]])
            } else {
                ""
            }
            if (operator %in% c("quote", "substitute", "expression")) {
                return(invisible(NULL))
            }
            if (operator == "function") {
                children[[length(children) + 1L]] <<- node
                return(invisible(NULL))
            }
            if (operator %in% c("<-", "=", "<<-") && is.call(node[[2L]])) {
                root <- node[[2L]]
                while (is.call(root) && length(root) >= 2L) {
                    root <- root[[2L]]
                }
                if (is.symbol(root)) roots <<- c(roots, as.character(root))
            }
            for (index in seq_along(node)[-1L]) {
                if (!identical(node[[index]], quote(expr = ))) {
                    references(node[[index]])
                }
            }
            invisible(NULL)
        }
        references(expression)
        result <- setdiff(roots, c(locals, outer))
        for (child in children) {
            result <- c(
                result,
                scope(names(child[[2L]]), child[[3L]], c(outer, locals))
            )
        }
        unique(result)
    }
    unique(c(
        codetools::findGlobals(fun, merge = TRUE),
        scope(names(formals(fun)), body(fun))
    ))
}

# Freeze each controller's lexical dependencies so callr does not serialize its entire caller frame.
run__prepare_setup <- function(setup, arg = "backend", error_class = arg) {
    if (is.null(setup)) {
        return(NULL)
    }
    originals <- list()
    copies <- list()
    populated <- list()
    pending <- list()
    bindings <- list()
    scheduled <- new.env(parent = emptyenv())
    # Reuse each lexical frame, copying only referenced bindings rather than the caller's whole frame.
    scope <- function(env) {
        if (
            identical(env, baseenv()) ||
                identical(env, emptyenv()) ||
                isNamespace(env)
        ) {
            return(env)
        }
        index <- which(vlapply(originals, function(x) identical(x, env)))
        if (length(index)) {
            return(copies[[index[1L]]])
        }
        copy <- new.env(parent = baseenv())
        originals[[length(originals) + 1L]] <<- env
        copies[[length(copies) + 1L]] <<- copy
        parent.env(copy) <- scope(parent.env(env))
        copy
    }
    # Locate the actual binding owner so closures in sibling frames share inherited mutable state too.
    binding_owner <- function(name, env) {
        while (!exists(name, env, inherits = FALSE)) {
            env <- parent.env(env)
        }
        env
    }
    # Freeze metadata dependencies too; data.table alone owns and repairs its native self-reference.
    freeze_attributes <- function(value) {
        result <- attributes(value)
        for (name in setdiff(names(result), ".internal.selfref")) {
            result[[name]] <- freeze(result[[name]])
        }
        result
    }
    # Freeze lexical dependencies throughout ordinary containers while preserving cycles and aliases.
    freeze <- function(value) {
        if (is.function(value)) {
            env <- environment(value)
            if (is.null(env) || isNamespace(env) || identical(env, baseenv())) {
                return(value)
            }
            index <- which(vlapply(originals, function(x) identical(x, value)))
            if (length(index)) {
                return(copies[[index[1L]]])
            }
            copy <- value
            environment(copy) <- scope(env)
            # Memoize before recursing into helper containers and mutually recursive functions.
            originals[[length(originals) + 1L]] <<- value
            copies[[length(copies) + 1L]] <<- copy
            copy_index <- length(copies)
            # Register the closure before visiting metadata, which may refer back to its lexical frame.
            attributes(copy) <- freeze_attributes(value)
            copies[[copy_index]] <<- copy
            for (name in run__setup_globals(value)) {
                if (exists(name, env, inherits = TRUE)) {
                    owner <- binding_owner(name, env)
                    if (isNamespace(owner) || identical(owner, baseenv())) {
                        next
                    }
                    target <- scope(owner)
                    key <- paste(
                        which(vlapply(originals, function(x) {
                            identical(x, owner)
                        }))[[1L]],
                        name
                    )
                    # Defer binding installation until every closure has its final attribute graph.
                    if (
                        !exists(name, target, inherits = FALSE) &&
                            !exists(key, scheduled, inherits = FALSE)
                    ) {
                        assign(key, TRUE, scheduled)
                        bindings[[length(bindings) + 1L]] <<- list(
                            owner = owner,
                            name = name,
                            target = target
                        )
                    }
                }
            }
            return(copy)
        }
        if (is.environment(value)) {
            if (
                isNamespace(value) ||
                    identical(value, globalenv()) ||
                    identical(value, baseenv()) ||
                    identical(value, emptyenv())
            ) {
                return(value)
            }
            copy <- scope(value)
            if (any(vlapply(populated, function(x) identical(x, value)))) {
                return(copy)
            }
            # Queue full fields until closures have their final attributes, retaining metadata cycles safely.
            populated[[length(populated) + 1L]] <<- value
            pending[[length(pending) + 1L]] <<- value
            return(copy)
        }
        if (is.list(value)) {
            copy <- lapply(value, freeze)
            attributes(copy) <- freeze_attributes(value)
            return(copy)
        }
        attributes(value) <- freeze_attributes(value)
        value
    }
    # Install lexical dependencies only after recursive closure metadata has finished freezing.
    populate_binding <- function(binding) {
        if (exists(binding$name, binding$target, inherits = FALSE)) {
            return(invisible(NULL))
        }
        if (bindingIsActive(binding$name, binding$owner)) {
            fun <- activeBindingFunction(binding$name, binding$owner)
            run__check_setup(fun, arg = arg, error_class = error_class)
            makeActiveBinding(binding$name, freeze(fun), binding$target)
        } else {
            assign(
                binding$name,
                freeze(get(binding$name, binding$owner, inherits = FALSE)),
                binding$target
            )
        }
        invisible(NULL)
    }
    # Fill mutable environment shells after immutable closure copies are fully memoized.
    populate <- function(value) {
        copy <- scope(value)
        for (name in ls(value, all.names = TRUE)) {
            if (bindingIsActive(name, value)) {
                binding <- activeBindingFunction(name, value)
                run__check_setup(binding, arg = arg, error_class = error_class)
                if (!exists(name, copy, inherits = FALSE)) {
                    makeActiveBinding(name, freeze(binding), copy)
                }
            } else {
                assign(
                    name,
                    freeze(get(name, value, inherits = FALSE)),
                    envir = copy
                )
            }
            if (bindingIsLocked(name, value)) lockBinding(name, copy)
        }
        # Keep the lazy global-frame snapshot: the live global environment is not portable.
        if (!identical(parent.env(value), globalenv())) {
            parent.env(copy) <- freeze(parent.env(value))
        }
        attributes(copy) <- freeze_attributes(value)
        if (environmentIsLocked(value)) {
            lockEnvironment(copy, bindings = FALSE)
        }
        invisible(NULL)
    }
    result <- freeze(setup)
    while (length(bindings) || length(pending)) {
        if (length(bindings)) {
            binding <- bindings[[1L]]
            bindings[[1L]] <- NULL
            populate_binding(binding)
        } else {
            value <- pending[[1L]]
            pending[[1L]] <- NULL
            populate(value)
        }
    }
    result
}

# Extract a non-empty failure diagnostic message from a condition or interrupt.
run__failure_message <- function(condition) {
    message <- conditionMessage(condition)
    if (!length(message) || !nzchar(message[[1L]])) {
        message <- if (inherits(condition, "interrupt")) {
            "Simulation interrupted."
        } else {
            "Simulation pipeline failed."
        }
    }
    message
}

# Resolve EnergyPlus version and directory metadata for failure records so
# failed jobs serialize cleanly through save_job() / read_job().
run__resolve_failure_eplus <- function(eplus = NULL) {
    if (is.null(eplus) || !length(eplus)) {
        return(list(version = NULL, energyplus = NULL))
    }
    if (inherits(eplus, "numeric_version")) {
        ep_dir <- tryCatch(dirname(eplus_exe(eplus)), error = function(e) NULL)
        ver <- if (!is.null(ep_dir)) {
            tryCatch(get_ver_from_eplus_path(ep_dir), error = function(e) eplus)
        } else {
            eplus
        }
        return(list(
            version = ver,
            energyplus = if (!is.null(ep_dir)) {
                normalizePath(ep_dir, mustWork = FALSE)
            } else {
                NULL
            }
        ))
    }
    ep_str <- as.character(eplus)[[1L]]
    if (is.na(ep_str) || !nzchar(ep_str)) {
        return(list(version = NULL, energyplus = NULL))
    }
    ep_dir <- if (dir.exists(ep_str)) ep_str else dirname(ep_str)
    ver <- tryCatch(
        get_ver_from_eplus_path(ep_dir),
        error = function(e) {
            tryCatch(standardize_ver(ep_str), error = function(e2) NULL)
        }
    )
    list(
        version = ver,
        energyplus = if (dir.exists(ep_dir)) {
            normalizePath(ep_dir, mustWork = FALSE)
        } else {
            NULL
        }
    )
}

# Build a failed group/parametric simulation state, preserving any cases already
# finalized before the failure while recording empty per-case output inventories
# for unfinalized cases.
run__failed_state <- function(
    state,
    condition,
    failure_fn,
    terminated = FALSE,
    exit_code = 1L
) {
    jobs <- copy(state$jobs)
    n <- nrow(jobs)

    if (!"status" %in% names(jobs)) {
        set(
            jobs,
            NULL,
            c(
                "status",
                "process",
                "exit_status",
                "result",
                "start_time",
                "end_time",
                "stdout",
                "stderr"
            ),
            list(
                "waiting",
                vector("list", n),
                NA_integer_,
                vector("list", n),
                as.POSIXct(NA),
                as.POSIXct(NA),
                vector("list", n),
                vector("list", n)
            )
        )
    }

    finalized <- jobs$status %chin%
        c("completed", "failed", "stopped", "skipped") &
        !vlapply(jobs$result, is.null)
    update_idx <- which(!finalized)

    if (length(update_idx)) {
        ep_exes <- if ("energyplus_exe" %in% names(jobs)) {
            jobs$energyplus_exe[update_idx]
        } else {
            rep_len(NA_character_, length(update_idx))
        }
        results <- Map(
            function(directory, weather, ep_exe) {
                failure_fn(condition, directory, weather, terminated, ep_exe)
            },
            jobs$output_dir[update_idx],
            jobs$weather[update_idx],
            ep_exes
        )
        extract_stream <- function(x, field) {
            val <- x$run[[field]]
            if (is.data.frame(x$run)) unlist(val) else val
        }
        set(
            jobs,
            update_idx,
            "process",
            list(vector("list", length(update_idx)))
        )
        set(jobs, update_idx, "result", list(results))
        set(
            jobs,
            update_idx,
            "status",
            if (terminated) "terminated" else "failed"
        )
        set(jobs, update_idx, "exit_status", as.integer(exit_code))
        set(
            jobs,
            update_idx,
            "stdout",
            list(lapply(results, extract_stream, field = "stdout"))
        )
        set(
            jobs,
            update_idx,
            "stderr",
            list(lapply(results, extract_stream, field = "stderr"))
        )
        set(jobs, update_idx, "start_time", as.POSIXct(NA))
        set(jobs, update_idx, "end_time", current())
    }

    if (
        is.function(state$options$on_finish) &&
            !"callback_error" %in% names(jobs)
    ) {
        set(jobs, NULL, "callback_error", NA_character_)
    }
    state$options$on_finish <- NULL
    state$prior_results <- NULL
    state$jobs <- jobs
    state$pipelines <- NULL
    state$claimed_outputs <- NULL
    state$shared_dir_groups <- NULL
    state$adapter <- NULL
    state
}

# Record a caller-side CLI pipeline failure with an empty output inventory and
# schema-compatible metadata so failed reruns never report stale outputs and
# serialize cleanly through save_job() / read_job().
run__cli_failure <- function(
    condition,
    output_dir,
    weather,
    terminated = FALSE,
    eplus = NULL
) {
    message <- run__failure_message(condition)
    code <- if (terminated) 130L else 1L
    meta <- run__resolve_failure_eplus(eplus)
    now <- current()
    list(
        version = meta$version,
        energyplus = meta$energyplus,
        start_time = as.POSIXct(NA),
        end_time = now,
        exit_status = code,
        output_dir = output_dir,
        backend = "cli",
        file = list(
            epw = if (
                is.null(weather) || !length(weather) || is.na(weather[[1L]])
            ) {
                NA_character_
            } else {
                basename(weather[[1L]])
            }
        ),
        run = data.table(
            program = "EnergyPlus",
            exit_status = list(code),
            start_time = list(as.POSIXct(NA)),
            end_time = list(now),
            stdout = list(NULL),
            stderr = list(message)
        )
    )
}

# Record a foreground caller-side failure for either the API or CLI backend,
# setting pipeline-specific stop metadata and exit status.
run__capture_failure <- function(
    backend,
    condition,
    output_dir,
    weather,
    interrupted = FALSE,
    eplus = NULL
) {
    if (identical(backend, "api")) {
        result <- run__api_failure(
            condition,
            output_dir,
            weather,
            interrupted,
            eplus = eplus
        )
        result$api$stop_reason <- if (interrupted) {
            "interrupt"
        } else {
            "pipeline_error"
        }
        result$exit_status <- if (interrupted) 130L else 1L
        result
    } else {
        run__cli_failure(
            condition,
            output_dir,
            weather,
            interrupted,
            eplus = eplus
        )
    }
}

# Report an unavailable pipeline result without inventing native identity or cleanup outcomes.
run__api_failure <- function(
    condition,
    output_dir,
    weather,
    terminated = FALSE,
    eplus = NULL
) {
    # OS interrupt conditions can have no message; retain a usable diagnostic and list-column value.
    message <- run__failure_message(condition)
    meta <- run__resolve_failure_eplus(eplus)
    list(
        version = meta$version,
        energyplus = meta$energyplus,
        start_time = as.POSIXct(NA),
        end_time = current(),
        exit_status = 1L,
        output_dir = output_dir,
        backend = "api",
        file = list(
            epw = if (
                is.null(weather) || !length(weather) || is.na(weather[[1L]])
            ) {
                NA_character_
            } else {
                basename(weather[[1L]])
            }
        ),
        run = list(stdout = NULL, stderr = message),
        api = list(
            version = NA_character_,
            api_version = NA_character_,
            library = NA_character_,
            pid = NA_integer_,
            native_exit_status = NA_integer_,
            phase = if (terminated) "terminated" else "failed",
            stop_reason = if (terminated) {
                "process_terminated"
            } else {
                "worker_error"
            },
            error = list(
                class = class(condition),
                message = message
            )
        )
    )
}

# Convert a dead API pipeline into a failed result while retaining successful metadata verbatim.
run__api_collect <- function(process, output_dir, weather, terminated = FALSE) {
    tryCatch(process$get_result(), error = function(condition) {
        run__api_failure(condition, output_dir, weather, terminated)
    })
}

# A killed group cannot recover completed case results; retain inputs and mark completion unknown.
run__api_failed_state <- function(state, condition, terminated = FALSE) {
    run__failed_state(
        state,
        condition,
        run__api_failure,
        terminated = terminated,
        exit_code = 1L
    )
}

# Share the bounded tree shutdown across jobs, groups and foreground command cleanup.
run__api_kill <- function(process) {
    tryCatch(
        {
            # Retain descendant identities before signalling, while their parent is still present.
            descendants <- tryCatch(
                ps::ps_children(
                    ps::ps_handle(process$get_pid()),
                    recursive = TRUE
                ),
                no_such_process = function(condition) list(),
                zombie_process = function(condition) list()
            )
            process$kill_tree()
            deadline <- proc.time()[["elapsed"]] + 2
            process$wait(1000)
            # Verify the same captured identities directly: OS wait notifications can fail after exit.
            # This also detects exited but unreaped descendants within the existing total waiting budget.
            alive <- function() {
                any(vapply(descendants, ps::ps_is_running, logical(1L)))
            }
            while (alive() && proc.time()[["elapsed"]] < deadline) {
                Sys.sleep(min(
                    0.01,
                    max(0, deadline - proc.time()[["elapsed"]])
                ))
            }
            !process$is_alive() && !alive()
        },
        error = function(condition) FALSE
    )
}
