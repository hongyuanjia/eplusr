#' @importFrom tools file_ext
#' @importFrom checkmate test_class test_r6
#' @include constants.R
NULL

# convert_to_ver {{{
convert_to_eplus_ver <- function(
    ver,
    strict = FALSE,
    all_ver = c(ALL_EPLUS_VER, names(.globals$eplus)),
    max = TRUE,
    verbose = FALSE
) {
    ver <- standardize_ver(ver, strict = strict, complete = FALSE)
    res <- lapply(
        ver,
        match_minor_ver,
        all_ver = all_ver,
        type = "eplus",
        max = max,
        verbose = verbose
    )
    if (max) do.call(c, res) else res
}
convert_to_idd_ver <- function(
    ver,
    strict = FALSE,
    all_ver = c(ALL_IDD_VER, names(.globals$idd)),
    max = TRUE,
    verbose = FALSE
) {
    ver <- standardize_ver(ver, strict = strict, complete = FALSE)
    res <- lapply(
        ver,
        match_minor_ver,
        all_ver = all_ver,
        type = "idd",
        max = max,
        verbose = verbose
    )
    if (max) do.call(c, res) else res
}
# }}}

# Match exact `major.minor.patch` tokens against known EnergyPlus versions,
# returning normalized version strings (or NA_character_ for invalid entries).
# match_exact_eplus_ver {{{
match_exact_eplus_ver <- function(tokens) {
    nv <- suppressWarnings(numeric_version(tokens, strict = FALSE))
    norm <- as.character(nv)
    ok <- !is.na(nv) &
        lengths(unclass(nv)) == 3L &
        !grepl("-", tokens, fixed = TRUE) &
        norm %chin% c(ALL_EPLUS_VER, names(.globals$eplus))
    norm[!ok] <- NA_character_
    norm
}
# }}}

# Validate and normalize exact `major.minor.patch` EnergyPlus version tokens,
# preserving caller-specific error prefixes, suffixes, and condition classes.
# parse_exact_eplus_ver {{{
parse_exact_eplus_ver <- function(
    tokens,
    err_prefix = "Invalid EnergyPlus version(s) in `ver`: ",
    err_suffix = "Expected exact 'major.minor.patch' EnergyPlus versions (e.g., \"24.2.0\").",
    err_class = "invalid_eplus_versions"
) {
    norm <- match_exact_eplus_ver(tokens)
    if (anyNA(norm)) {
        abort(
            paste0(
                err_prefix,
                collapse_chr(tokens[is.na(norm)]),
                ". ",
                err_suffix
            ),
            err_class
        )
    }
    unique(norm)
}
# }}}

#' Parse and Validate Exact EnergyPlus Versions
#'
#' Parse, validate, and normalize exact `major.minor.patch` EnergyPlus versions
#' into a deduplicated character vector.
#'
#' `ver` must be a non-empty character or
#' [numeric_version][base::numeric_version()] vector of exact
#' `major.minor.patch` EnergyPlus versions matching a known release (or an
#' EnergyPlus version registered in the current session via [use_eplus()]).
#' Leading and trailing whitespace is trimmed and numeric components are
#' normalized (for example, `" 025.01.00 "` becomes `"25.1.0"`). Partial
#' versions (such as `"25.1"` or `25.1`), four-segment versions, `"latest"`,
#' unknown versions (such as `"999.0.0"`), `NA`, empty vectors, and invalid
#' input types abort with an error of class `eplusr_error_invalid_eplus_versions`.
#'
#' @param ver A non-empty character or [numeric_version][base::numeric_version()]
#'   vector of exact `major.minor.patch` EnergyPlus versions.
#'
#' @return A deduplicated character vector of normalized `major.minor.patch`
#'   EnergyPlus version strings, preserving first-seen order.
#'
#' @seealso [is_eplus_ver()], [sync_eplus()], [use_eplus()], [avail_eplus()]
#' @examples
#' parse_eplus_ver("25.1.0")
#' parse_eplus_ver(c(" 24.2.0 ", "25.1.0", "024.02.00"))
#' parse_eplus_ver(numeric_version("25.1.0"))
#' @export
#' @author Hongyuan Jia
# parse_eplus_ver {{{
parse_eplus_ver <- function(ver) {
    if (
        !length(ver) ||
            (!is.character(ver) && !inherits(ver, "numeric_version")) ||
            anyNA(ver)
    ) {
        abort(
            paste0(
                "`ver` must contain one or more exact 'major.minor.patch' ",
                "EnergyPlus versions (e.g., \"24.2.0\")."
            ),
            "invalid_eplus_versions"
        )
    }

    parse_exact_eplus_ver(trimws(as.character(ver)))
}
# }}}

#' Check for Idd, Idf and Epw objects
#'
#' These functions test if input is a valid object of Idd, Idf, Epw and other
#' main classes.
#'
#' `is_eplus_ver()` returns `TRUE` if input is a valid EnergyPlus version.
#'
#' `is_idd_ver()` returns `TRUE` if input is a valid EnergyPlus IDD version.
#'
#' `is_eplus_path()` returns `TRUE` if input path is a valid EnergyPlus path,
#' i.e. a path where there is an `energyplus` executable and an `Energy+.idd`
#' file.
#'
#' `is_idd()` returns `TRUE` if input is an Idd object.
#'
#' `is_idf()` returns `TRUE` if input is an Idf object.
#'
#' `is_iddobject()` returns `TRUE` if input is an IddObject object.
#'
#' `is_idfobject()` returns `TRUE` if input is an IdfObject object.
#'
#' `is_idfobjects()` returns `TRUE` if input is an IdfObjects object.
#'
#' `is_epw()` returns `TRUE` if input is an Epw object.
#'
#' @param ver A character or numeric vector with suitable numeric version
#' strings.
#' @param strict If `FALSE`, `ver` can be a special string "latest" which
#' represents the latest version.
#' @param exact Logical flag (for `is_eplus_ver()` only). If `TRUE`, only exact
#' `major.minor.patch` character or [numeric_version][base::numeric_version()]
#' inputs are accepted (partial versions such as `"8.8"`, numeric inputs, and
#' `"latest"` return `FALSE`). Default: `FALSE`.
#' @return A logical vector.
#' @seealso [parse_eplus_ver()]
#' @rdname assertion
#' @export
#' @examples
#' is_eplus_ver("8.8")
#' is_eplus_ver("8.0")
#' is_eplus_ver("latest", strict = FALSE)
#' is_eplus_ver("25.1.0", exact = TRUE)
#' is_eplus_ver("25.1", exact = TRUE)
#'
#' is_idd_ver("9.0.1")
#' is_idd_ver("8.0.1")
#'
#' is_eplus_path("C:/EnergyPlusV9-0-0")
#' is_eplus_path("/usr/local/EnergyPlus-9-0-1")
#'
#' \dontrun{
#' is_idd(use_idd("8.8", download = "auto"))
#'
#' idf <- read_idf(system.file("extdata/1ZoneUncontrolled.idf", package = "eplusr"),
#'     idd = use_idd("8.8", download = "auto"))
#' is_idf(idf)
#'
#' is_iddobject(idd_object("8.8", "Version"))
#'
#' is_idfobject(idf_object(idf, 1))
#'
#' is_idfobjects(idf$objects(1:2))
#'
#' is_epw(read_epw(download_weather("los angeles.*tmy3", type = "epw", ask = FALSE, max_match = 1)))
#' }
# is_eplus_ver {{{
is_eplus_ver <- function(ver, strict = FALSE, exact = FALSE) {
    checkmate::assert_flag(strict)
    checkmate::assert_flag(exact)

    if (exact) {
        if (!is.character(ver) && !inherits(ver, "numeric_version")) {
            return(rep(FALSE, length(ver)))
        }
        return(!is.na(match_exact_eplus_ver(as.character(ver))))
    }

    !is.na(convert_to_eplus_ver(ver, strict))
}
# }}}

#' @rdname assertion
#' @export
# is_idd_ver {{{
is_idd_ver <- function(ver, strict = FALSE) {
    !is.na(convert_to_eplus_ver(ver, strict))
}
# }}}

#' @param path A path to test.
#' @rdname assertion
#' @export
# is_eplus_path {{{
is_eplus_path <- function(path) {
    eplus <- paste0("energyplus", if (is_windows()) ".exe" else "")
    eplus1 <- paste0("EnergyPlus", if (is_windows()) ".exe" else "")
    # in case input is a numeric version
    path <- as.character(path)
    dir.exists(path) &
        (file.exists(file.path(path, eplus)) |
            file.exists(file.path(path, eplus1))) &
        file.exists(file.path(path, "Energy+.idd"))
}
# }}}

#' @param x An object to test.
#' @rdname assertion
#' @export
# is_idd {{{
is_idd <- function(x) test_r6(x, "Idd")
# }}}

#' @rdname assertion
#' @export
# is_idf {{{
is_idf <- function(x) test_r6(x, "Idf")
# }}}

#' @rdname assertion
#' @export
# is_iddobject {{{
is_iddobject <- function(x) test_r6(x, "IddObject")
# }}}

#' @rdname assertion
#' @export
# is_idfobject {{{
is_idfobject <- function(x) test_r6(x, "IdfObject")
# }}}

#' @rdname assertion
#' @export
# is_idfobjects {{{
is_idfobjects <- function(x) test_r6(x, "IdfObjects")
# }}}

#' @rdname assertion
#' @export
# is_epw {{{
is_epw <- function(x) test_r6(x, "Epw")
# }}}

# is_rdd {{{
is_rdd <- function(x) checkmate::test_class(x, "RddFile")
is_mdd <- function(x) checkmate::test_class(x, "MddFile")
# }}}

# assert_same_len {{{
check_same_len <- function(x, y) {
    if (NROW(x) == NROW(y)) TRUE else "Must have same length"
}
test_same_len <- checkmate::makeTestFunction(check_same_len)
assert_same_len <- function(
    x,
    y,
    .var.name = paste(checkmate::vname(x), "and", checkmate::vname(y)),
    add = NULL
) {
    res <- check_same_len(x, y)
    checkmate::makeAssertion(x, res, .var.name, add)
}
# }}}

# in_range {{{
in_range <- function(x, range) {
    if (range$lower_incbounds == range$upper_incbounds) {
        between(x, range$minimum, range$maximum, range$lower_incbounds)
    } else {
        if (range$lower_incbounds) {
            x >= range$minimum & x < range$maximum
        } else {
            x > range$minimum & x <= range$maximum
        }
    }
}
# }}}

# has_names {{{
has_names <- function(x, names) names %chin% names(x)
# }}}

# has_ext {{{
has_ext <- function(path, ext) tolower(tools::file_ext(path)) %chin% ext
# }}}

# is_epwdate {{{
is_epwdate <- function(x) {
    length(x) == 1L && !is.na(epw_date(x))
}
# }}}

# is_windows {{{
is_windows <- function() .Platform$OS.type == 'windows'
# }}}
# is_linux {{{
is_linux <- function() Sys.info()["sysname"] == "Linux"
# }}}
# is_macos {{{
is_macos <- function() Sys.info()["sysname"] == "Darwin"
# }}}

# vim: set fdm=marker:
