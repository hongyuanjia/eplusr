#' @importFrom data.table data.table set setcolorder setattr
#' @importFrom stringi stri_match_first_regex stri_detect_fixed stri_detect_regex
#' @importFrom stringi stri_endswith_fixed stri_split_fixed stri_startswith_fixed
#' @importFrom stringi stri_sub stri_wrap
#' @importFrom cli cat_line cat_rule rule
NULL

#' Read an EnergyPlus Simulation Error File
#'
#' `read_err()` takes a file path of EnergyPlus simulation error file, usually
#' with an extension `.err`, parses it and returns an `ErrFile` object.
#'
#' Basically, an `ErrFile` object is a [data.table][data.table::data.table()]
#' with 6 columns and 6 additional attributes:
#'
#' 6 Columns:
#'
#' * `index`: Integer. Index of messages.
#' * `envir_index`: Integer. Index of simulation environments.
#' * `envir`: Character. Names of simulation environments.
#' * `level_index`: Integer. Index for each severe level.
#' * `level`: Character. Name of severe levels. Possible values: `Info`,
#'   `Warning`, `Severe`, and etc.
#' * `message`: Character. Error messages.
#'
#' 6 Attributes:
#'
#' * `path`: A single string. The path of input file.
#' * `eplus_version`: A [numeric_version][base::numeric_version()] object. The
#'   version of EnergyPlus used during the simulation.
#' * `eplus_build`: A single string. The build tag of EnergyPlus used during the
#'   simulation.
#' * `datetime`: A DateTime (POSIXct). The time when the simulation started.
#' * `idd_version`: A [numeric_version][base::numeric_version()]. The version of
#'   IDD used during the simulation.
#' * `successful`: `TRUE` when the simulation ended successfully, and `FALSE`
#'   otherwise.
#' * `terminated`: `TRUE` when the simulation was terminated, and `FALSE`
#'   otherwise.
#'
#' @param path a file path of EnergyPlus simulation error file, usually
#' with an extension `.err`.
#' @return An `ErrFile` object.
#' @export
#' @examples
#' \dontrun{
#' # run simulation and get the err file
#' idf_name <- "1ZoneUncontrolled.idf"
#' epw_name <-  "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
#' idf_path <- file.path(eplus_config(8.8)$dir, "ExampleFiles", idf_name)
#' epw_path <- file.path(eplus_config(8.8)$dir, "WeatherData", epw_name)
#' job <- eplus_job(idf_path, epw_path)
#' job$run(dir = tempdir())
#'
#' # read the err file
#' read_err(job$locate_output(".err"))
#' }
#' @importFrom checkmate assert_file
# read_err {{{
read_err <- function(path) {
    checkmate::assert_file(path, extension = c("err", "vcperr"))
    parse_err_file(path)
}
# }}}

# parse_err_file {{{
parse_err_file <- function(path, info = TRUE) {
    assert_flag(info)
    is_trans <- tolower(tools::file_ext(path)) == "vcperr"

    # attributes
    if (is_trans) {
        cls <- c("TransitionErrFile", "ErrFile", "data.table", "data.frame")

        att <- list(
            path = normalizePath(path, mustWork = FALSE),
            from = numeric_version(NA_character_, strict = FALSE),
            to = numeric_version(NA_character_, strict = FALSE),
            successful = FALSE
        )
    } else {
        cls <- c("ErrFile", "data.table", "data.frame")

        att <- list(
            path = normalizePath(path, mustWork = FALSE),
            eplus_version = numeric_version(NA_character_, strict = FALSE), eplus_build = NA_character_,
            datetime = as.POSIXct(NA), idd_version = NA,
            successful = FALSE, terminated = FALSE
        )
    }

    make_empty <- function(with_num = FALSE) {
        err <- if (with_num) {
            data.table(index = integer(), envir_index = integer(),
                envir = character(), level_index = integer(), level = character(),
                message = character(), num = integer()
            )
        } else {
            data.table(index = integer(), envir_index = integer(),
                envir = character(), level_index = integer(), level = character(),
                message = character()
            )
        }
        for (i in names(att)) setattr(err, i, att[[i]])
        setattr(err, "class", cls)
        err
    }

    # return empty err
    if (!file.exists(path)) return(make_empty())

    # read err file lines directly as character vector
    lines <- tryCatch(
        readLines(path, warn = FALSE),
        error = function(e) abort(paste0("Failed to read input file. ", conditionMessage(e)), "read_lines")
    )
    if (!length(lines)) return(make_empty())

    lines <- stringi::stri_trim_both(lines)
    keep_nz <- collapse::whichv(lines, "", invert = TRUE)
    if (!length(keep_nz)) return(make_empty())
    if (length(keep_nz) < length(lines)) lines <- lines[keep_nz]

    # parse header line
    if (stri_detect_fixed(lines[[1L]], "Program Version")) {
        err_head <- stri_split_fixed(lines[[1L]], ",")[[1L]]

        # EnergyPlus {{{
        if (!is_trans) {
            # EnergyPlus version and build
            ver_bld <- stri_match_first_regex(err_head[3L], "Version (\\d{1,2}\\.\\d\\.\\d)-([0-9a-z]{10})")
            if (!is.na(ver_bld[, 2L])) att$eplus_version <- standardize_ver(ver_bld[, 2L])
            if (!is.na(ver_bld[, 3L])) att$eplus_build <- ver_bld[, 3L]

            # simulation date time
            d <- stri_match_first_regex(err_head[4L], "YMD=(\\d{4}\\.\\d{2}\\.\\d{2} \\d{2}:\\d{2})")[, 2L]
            if (!is.na(d)) att$datetime <- as.POSIXct(d, format = "%Y.%m.%d %H:%M", tz = Sys.timezone())

            # IDD version
            v <- stri_match_first_regex(err_head[5L], "IDD_Version (\\d{1,2}\\.\\d\\.\\d)")[, 2L]
            if (!is.na(v)) att$idd_version <- standardize_ver(v)

            lines <- lines[-1L]
        # }}}
        # IDFVersionUpdater {{{
        } else {
            trans_ver <- stri_match_first_regex(err_head[2L], "Conversion (\\d{1,2}\\.\\d) => (\\d{1,2}\\.\\d)")
            if (!is.na(trans_ver[, 2L])) att$from <- standardize_ver(trans_ver[, 2L])
            if (!is.na(trans_ver[, 3L])) att$to <- standardize_ver(trans_ver[, 3L])
            n_lines <- length(lines)
            att$successful <- stri_detect_fixed(lines[[n_lines]], "Conversion Completed Successfully")
            if (n_lines <= 2L) return(make_empty())
            lines <- lines[2L:(n_lines - 1L)]
        }
        # }}}
    }

    n <- length(lines)
    if (!n) return(make_empty())

    # extract message
    # first need to check if string starts with "**", in case of style below
    # occur:
    # **  Fatal  ** IP:
    # ...Summary ...
    # ..... Reference ...
    # ..... Last severe ...
    prefix <- rep.int("**   ~~~   **", n)
    message <- lines

    i_star <- collapse::whichv(stri_startswith_fixed(lines, "**"), TRUE)
    if (length(i_star)) {
        s_star <- lines[i_star]
        prefix[i_star] <- stri_sub(s_star, 1L, 13L)
        msg_star <- stri_sub(s_star, 15L)
        message[i_star] <- msg_star

        # recurring error messages
        i_rec <- collapse::whichv(stri_startswith_fixed(msg_star, " **"), TRUE)
        if (length(i_rec)) {
            idx_rec <- i_star[i_rec]
            msg_rec <- msg_star[i_rec]
            prefix[idx_rec] <- stri_sub(msg_rec, 1L, 14L)
            message[idx_rec] <- stri_sub(msg_rec, 16L)
        }
    }

    # exclude empty lines
    keep_msg <- collapse::whichv(message, "", invert = TRUE)
    if (!length(keep_msg)) return(make_empty())
    if (length(keep_msg) < n) {
        prefix <- prefix[keep_msg]
        message <- message[keep_msg]
        n <- length(keep_msg)
    }

    # check if simulation complete successfully
    if (any(stri_startswith_fixed(message, "EnergyPlus Completed Successfully")) ||
        (any(stri_startswith_fixed(message, "GroupdTempCalc")) &&
         any(stri_detect_regex(message, "^GroupdTempCalc\\S* Completed Successfully")))) {
        att$successful <- TRUE
    } else if (any(stri_startswith_fixed(message, "EnergyPlus Terminated"))) {
        att$terminated <- TRUE
    }

    # exclude unuseful lines
    i_sum <- collapse::whichv(stri_detect_fixed(message, "Error Summary"), TRUE)
    if (length(i_sum)) {
        i_end <- i_sum[stri_detect_regex(message[i_sum], "(Final|(EnergyPlus Warmup|Sizing)) Error Summary")]
        if (length(i_end)) {
            end_pos <- i_end[[1L]] - 1L
            if (end_pos <= 0L) return(make_empty())
            keep_end <- seq_len(end_pos)
            prefix <- prefix[keep_end]
            message <- message[keep_end]
            n <- end_pos
        }
    }

    # extract envir and fill downwards without grouped cumsum
    i_beg <- collapse::whichv(stri_startswith_fixed(message, "Beginning"), TRUE)
    i_rec_hdr <- collapse::whichv(stri_startswith_fixed(message, "===== Recurring Error Summary ====="), TRUE)

    if (!length(i_beg) && !length(i_rec_hdr)) {
        envir_index <- rep.int(1L, n)
        envir <- rep.int("Simulation Initiation", n)
    } else {
        env_marker <- rep.int(NA_character_, n)
        if (length(i_beg)) env_marker[i_beg] <- stri_sub(message[i_beg], 11L)
        if (length(i_rec_hdr)) env_marker[i_rec_hdr] <- "Recurring Errors"

        hdr_pos <- collapse::whichNA(env_marker, invert = TRUE)
        n_hdr <- length(hdr_pos)
        seg_lens <- c(hdr_pos, n + 1L) - c(0L, hdr_pos) - 1L
        if (!sum(seg_lens)) return(make_empty())

        has_init <- seg_lens[[1L]] > 0L
        seg_env_idx <- if (has_init) seq_len(n_hdr + 1L) else seq.int(0L, n_hdr)
        seg_env_nm <- c("Simulation Initiation", env_marker[hdr_pos])

        prefix <- prefix[-hdr_pos]
        message <- message[-hdr_pos]
        n <- length(message)
        envir_index <- rep.int(seg_env_idx, seg_lens)
        envir <- rep.int(seg_env_nm, seg_lens)
    }

    # extract log level via unique prefixes
    g_pref <- collapse::GRP(prefix, sort = FALSE, return.groups = TRUE, return.order = FALSE)
    u_pref <- if (is.list(g_pref$groups)) g_pref$groups[[1L]] else g_pref$groups
    u_level <- stri_match_first_regex(u_pref, "[^~\\s\\*]+")[, 1L]
    level <- u_level[g_pref$group.id]

    # different message types {{{
    # separate message
    # (a) separate by level
    # ** Warning ** Weather file ...
    # **   ~~~   ** ..Location object ...
    # **   ~~~   ** ..Weather File ...
    # **   ~~~   ** ..due to ...
    # **   ~~~   ** ..Time Zone ...
    # ** Warning ** GetSurfaceData ...
    #
    # (b) separate by 13 stars
    # ************* SizeLowTempRadiantSystem ...
    # **   ~~~   ** User-Specified ...
    # **   ~~~   ** differs from Design ...
    # **   ~~~   ** This may, or may not ...
    # **   ~~~   ** Verify that the value ...
    # ************* SizeLowTempRadiantSystem ...
    # **   ~~~   ** User-Specified Maximum ...
    #
    # (c) continuous messages
    #     message starts with a class name should be treated as part of previous
    #     message
    #     This type is hard to parse correctly, as it is difficult to determine
    #     the ending of the message. Here only the first message is used
    # ** Warning ** The following schedule ...
    # **   ~~~   **  file but are never ...
    # ************* Schedule:Year or ...
    # ************* Schedule:Year or ...
    # ************* Schedule:Year or ...
    #
    # (d) continuous messages
    #     message starts with ".." should be treated as part of previous message
    # ************* The following error ...
    # ************* Nominally Unused Constructions
    # ************* ..The nominally unused ...
    # ************* ..extra time during ...
    # ************* ..object. You may ...
    #
    # (e) recurring error message
    # ************* ===== Recurring Error Summary =====
    # ************* Nominally Unused Constructions
    # *************  ** Warning ** GetSpecificHeatGlycol: Temperature out of ...
    # *************  **   ~~~   **   This error occurred 6260 total times;
    # *************  **   ~~~   **   during Warmup 0 times;
    # *************  **   ~~~   **   during Sizing 0 times.
    # *************  **   ~~~   **   Max=34813.033168 {C}  Min=125.270579 {C}
    # }}}

    # mark normal informative 13-star messages unless they are continuations
    i_star13 <- collapse::whichv(prefix, "*************")
    if (length(i_star13)) {
        m13 <- message[i_star13]
        is_cont <- (stri_startswith_fixed(m13, "The following") & envir[i_star13] != "Recurring Errors") |
                   stri_endswith_fixed(m13, "is shown.") |
                   stri_startswith_fixed(m13, "..")
        i_info <- i_star13[collapse::whichv(is_cont, FALSE)]
        if (length(i_info)) level[i_info] <- "Info"
    }

    # check recurring section presence before optional Info filtering
    has_rec_env <- collapse::anyv(envir, "Recurring Errors")

    # number all messages and fill downwards without grouped cumsum
    msg_pos <- collapse::whichNA(level, invert = TRUE)
    n_msg <- length(msg_pos)
    if (!n_msg) {
        index <- rep.int(NA_integer_, n)
        level <- rep.int(NA_character_, n)
        level_index <- rep.int(NA_integer_, n)
    } else {
        msg_level <- level[msg_pos]
        msg_index <- seq_len(n_msg)
        msg_level_index <- data.table::rowid(msg_level)

        seg_lens <- diff(c(msg_pos, n + 1L))
        n_lead <- msg_pos[[1L]] - 1L
        if (n_lead > 0L) {
            seg_lens <- c(n_lead, seg_lens)
            seg_index <- c(NA_integer_, msg_index)
            seg_level <- c(NA_character_, msg_level)
            seg_level_index <- c(NA_integer_, msg_level_index)
        } else {
            seg_index <- msg_index
            seg_level <- msg_level
            seg_level_index <- msg_level_index
        }

        if (!info) {
            keep_seg <- collapse::whichv(seg_level, "Info", invert = TRUE)
            if (!length(keep_seg)) return(make_empty(with_num = has_rec_env))
            if (length(keep_seg) < length(seg_lens)) {
                seg_keep_flag <- rep.int(FALSE, length(seg_lens))
                seg_keep_flag[keep_seg] <- TRUE
                keep_rows <- collapse::whichv(rep.int(seg_keep_flag, seg_lens), TRUE)
                envir_index <- envir_index[keep_rows]
                envir <- envir[keep_rows]
                message <- message[keep_rows]
                n <- length(keep_rows)
                seg_lens <- seg_lens[keep_seg]
                seg_index <- seg_index[keep_seg]
                seg_level <- seg_level[keep_seg]
                seg_level_index <- seg_level_index[keep_seg]
            }
        }

        index <- rep.int(seg_index, seg_lens)
        level <- rep.int(seg_level, seg_lens)
        level_index <- rep.int(seg_level_index, seg_lens)
    }

    # extract total recurring times
    if (has_rec_env) {
        num <- rep.int(NA_integer_, n)
        i_rec_env <- collapse::whichv(envir, "Recurring Errors")
        if (length(i_rec_env)) {
            rec_msg <- message[i_rec_env]
            i_hit <- collapse::whichv(stri_detect_fixed(rec_msg, "total times;"), TRUE)
            if (length(i_hit)) {
                rec_cnt <- as.integer(stri_match_first_regex(rec_msg[i_hit], "This error occurred (\\d+) total times;")[, 2L])
                ok <- collapse::whichNA(rec_cnt, invert = TRUE)
                if (length(ok)) {
                    i_hit <- i_hit[ok]
                    rec_cnt <- rec_cnt[ok]
                    rec_lidx <- level_index[i_rec_env]
                    hit_lidx <- rec_lidx[i_hit]
                    if (!collapse::any_duplicated(hit_lidx)) {
                        m <- collapse::fmatch(rec_lidx, hit_lidx)
                        has_m <- collapse::whichNA(m, invert = TRUE)
                        if (length(has_m)) num[i_rec_env[has_m]] <- rec_cnt[m[has_m]]
                    } else {
                        g_rec <- collapse::GRP(rec_lidx, sort = FALSE, return.groups = FALSE, return.order = FALSE)
                        rec_vals <- rep.int(NA_integer_, length(i_rec_env))
                        rec_vals[i_hit] <- rec_cnt
                        for (sp in collapse::gsplit(seq_along(i_rec_env), g_rec)) {
                            v <- rec_vals[sp]
                            v_ok <- v[!is.na(v)]
                            if (length(v_ok)) num[i_rec_env[sp]] <- rep(v_ok, length.out = length(sp))
                        }
                    }
                }
            }
        }

        err_dt <- data.table(
            index = index, envir_index = envir_index, envir = envir,
            level_index = level_index, level = level, message = message,
            num = num
        )
    } else {
        err_dt <- data.table(
            index = index, envir_index = envir_index, envir = envir,
            level_index = level_index, level = level, message = message
        )
    }

    # assign attributes
    for (i in names(att)) setattr(err_dt, i, att[[i]])
    setattr(err_dt, "class", cls)

    err_dt
}
# }}}

#' Print EnergyPlus Error File
#'
#' `ErrFile` is mainly used to extract and print data in an EnergyPlus Error
#' File (`.err`).
#'
#' @param x An `ErrFile` created using [read_err()].
#' @param brief If `TRUE`, only summary data is printed. Default: `FALSE`.
#' @param info If `FALSE`, informative messages are excluded. Only warnings and
#' errors are printed. Default: `TRUE`.
#' @param ... Further arguments passed to or from other methods.
#' @return An `ErrFile` object, invisibly.
#' @export
# print.ErrFile {{{
print.ErrFile <- function(x, brief = FALSE, info = TRUE, ...) {
    cli::cat_rule("EnergyPlus Error File", line = 2)

    if (!is.null(attr(x, "eplus_build")) && !is.na(attr(x, "eplus_build"))) {
        cli::cat_line(paste0("  * EnergyPlus version: ", attr(x, "eplus_version"), " (", attr(x, "eplus_build"), ")"))
    } else {
        cli::cat_line(paste0("  * EnergyPlus version: ", attr(x, "eplus_version")))
    }
    cli::cat_line(paste0("  * Simulation started: ", attr(x, "datetime")))
    cli::cat_line(paste0("  * Terminated: ", attr(x, "terminated")))
    cli::cat_line(paste0("  * Successful: ", attr(x, "successful")))

    if (info) {
        dt <- x
    } else {
        dt <- x[!J("Info"), on = "level"]
    }

    if (!nrow(dt)) {
        cli::cat_line()
        cli::cat_line("  [EnergyPlus did not generate any message...]")
        return(invisible(x))
    }

    # error summary
    if (any(dt$level != "Info")) {
        num_sum <- dt[!J("Info"), on = "level", list(num = max(level_index)), by = c("level")]
        set(num_sum, NULL, "level", factor(num_sum$level, c("Warning", "Severe", "Fatal"), ordered = TRUE))
        err_sm <- num_sum[order(level), paste0("  * ", rpad(paste0(as.character(level), "[", stri_sub(as.character(level), to = 1L, ), "]: "), " "), num)]
        cli::cat_line(err_sm)
    }

    if (brief) return(invisible(x))

    cli::cat_line()
    cli::cat_line(format_errdt(dt, info))

    return(invisible(x))
}
# }}}

#' Print EnergyPlus Transition Error File
#'
#' `TransitionErrFile` is mainly used to extract and print data in an EnergyPlus
#' Transition Error File (`.vcperr`).
#'
#' @param x An `TransitionErrFile` created using [read_err()].
#' @param brief If `TRUE`, only summary data is printed. Default: `FALSE`.
#' @param info If `FALSE`, informative messages are excluded. Only warnings and
#' errors are printed. Default: `TRUE`.
#' @param ... Further arguments passed to or from other methods.
#' @return An `TransitionErrFile` object, invisibly.
#' @export
# print.TransitionErrFile {{{
print.TransitionErrFile <- function(x, brief = FALSE, info = TRUE, ...) {
    cli::cat_rule("IDFVersionUpdater Error File", line = 2)

    path <- attr(x, "path")
    path_idf <- normalizePath(paste0(tools::file_path_sans_ext(path), ".idf"), mustWork = FALSE)
    cli::cat_line(paste0("  * Input file: ", path_idf))
    cli::cat_line(paste0("  *  From  Ver: ", attr(x, "from")))
    cli::cat_line(paste0("  * Toward Ver: ", attr(x, "to")))

    if (info) {
        dt <- x
    } else {
        dt <- x[!J("Info"), on = "level"]
    }

    if (!nrow(dt)) {
        cli::cat_line()
        cli::cat_line("  [IDFVersionUpdater did not generate any message...]")
        return(invisible(x))
    }

    # error summary
    if (any(dt$level != "Info")) {
        num_sum <- dt[!J("Info"), on = "level", list(num = max(level_index)), by = c("level")]
        set(num_sum, NULL, "level", factor(num_sum$level, c("Warning", "Severe", "Fatal"), ordered = TRUE))
        err_sm <- num_sum[order(level), paste0("  * ", rpad(paste0(as.character(level), "[", stri_sub(as.character(level), to = 1L, ), "]: "), " "), num)]
        cli::cat_line(err_sm)
    }

    if (brief) return(invisible(x))

    cli::cat_line()
    cli::cat_line(format_errdt(dt, info))

    return(invisible(x))
}
# }}}

# format_errdt {{{
format_errdt <- function(dt, info = TRUE) {
    # add row id
    set(dt, NULL, "id", seq_len(nrow(dt)))
    # line wrap long message and extend 8 spaces
    set(dt, NULL, "out",
        vapply(stri_wrap(dt$message, exdent = 8L, simplify = FALSE),
            paste0, character(1L), collapse = "\n"
        )
    )
    # exdent 8 spaces for multiple-line messages
    dt[dt[, .I[-1L], by = c("index")]$V1, out := paste0(stringi::stri_dup(" ", 8L), out)]

    # get all total message number in a level
    dt[, level_num := max(level_index), by = "level"]
    # add "[W 1/n]" prefix at the beginning
    dt[dt[!J("Recurring Errors"), on = "envir", .I[1L], by = c("level", "level_index")]$V1,
       out := paste0("[", stri_sub(level, to = 1L), " ", level_index, "/", level_num, "] ", out)
    ]
    dt[dt[J("Recurring Errors"), on = "envir", .I[1L], nomatch = 0L, by = c("level", "level_index")]$V1,
       out := {
           rec_times <- rep("", .N)
           rec_times[!is.na(num)] <- paste0(" (", num[!is.na(num)], ")")
           paste0("[", stri_sub(level, to = 1L), " ", level_index, "/", level_num, rec_times, "] ", out)
       }
    ]

    # add envir name heading
    dt[dt[!J("Recurring Errors"), on = "envir", .I[1L], by = c("envir_index")]$V1,
        out := paste0(rule(paste0("During ", envir)), "\n", out), by = "id"]
    dt[dt[J("Recurring Errors"), on = "envir", .I[1L], nomatch = 0L, by = c("envir_index")]$V1,
        out := paste0(rule(envir), "\n", out), by = "id"]
    # separate different envir
    dt[dt[, .I[1L], by = c("envir_index")]$V1[-1L], out := paste0("\n", out)]

    # clean
    if (info) set(dt, NULL, c("id", "level_num"), NULL)

    on.exit(set(dt, NULL, "out", NULL), add = TRUE)
    dt$out
}
# }}}

# vim: set fdm=marker:
