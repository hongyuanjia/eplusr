# download weather.geojson from EnergyPlus GitHub repo
download_geojson <- function(eplus_src = NULL, dir = tempdir()) {
    if (!is.null(eplus_src)) {
        url_json <- normalizePath(
            file.path(eplus_src, "weather", "master.geojson"),
            mustWork = TRUE
        )
        path_json <- file.path(dir, "weather.geojson")
        file.copy(url_json, path_json, overwrite = TRUE, copy.mode = TRUE)
    } else {
        url_json <- "https://raw.githubusercontent.com/NREL/EnergyPlus/develop/weather/master.geojson"
        path_json <- file.path(dir, "weather.geojson")
        download.file(url_json, path_json, mode = "wb")
    }

    normalizePath(path_json)
}

# download kml files from Climate.OneBuilding.Org
download_kml <- function(dir = tempdir(), retries = 3L, timeout = 300L) {
    old_timeout <- getOption("timeout")
    if (
        is.null(old_timeout) ||
            !is.numeric(old_timeout) ||
            old_timeout < timeout
    ) {
        options(timeout = timeout)
        on.exit(options(timeout = old_timeout), add = TRUE)
    }

    page <- xml2::read_html(
        "http://climate.onebuilding.org/sources/default.html"
    )
    kml <- xml2::xml_attr(xml2::xml_find_all(page, "//li//a"), "href")
    kml <- unique(kml[grepl("\\.kml$", kml)])

    root <- "http://climate.onebuilding.org/sources"

    links <- data.table::fifelse(
        grepl("^https?://", kml, ignore.case = TRUE),
        kml,
        file.path(root, kml)
    )
    dest <- file.path(dir, basename(kml))
    failed <- character()

    for (i in seq_along(links)) {
        tmp <- paste0(dest[[i]], ".tmp")
        ok <- FALSE

        for (attempt in seq_len(retries)) {
            if (file.exists(tmp)) {
                unlink(tmp, force = TRUE, expand = FALSE)
            }
            status <- tryCatch(
                download.file(links[[i]], tmp, "libcurl", mode = "wb"),
                error = function(e) 1L
            )
            if (
                isTRUE(status == 0L) &&
                    file.exists(tmp) &&
                    isTRUE(file.info(tmp)$size > 0)
            ) {
                if (file.exists(dest[[i]])) {
                    unlink(dest[[i]], force = TRUE, expand = FALSE)
                }
                ok <- isTRUE(file.rename(tmp, dest[[i]]))
                if (ok) {
                    break
                }
            }
            if (file.exists(tmp)) {
                unlink(tmp, force = TRUE, expand = FALSE)
            }
        }

        if (!ok) {
            failed <- c(failed, basename(dest[[i]]))
        }
    }

    if (length(failed)) {
        stop(
            sprintf(
                "Failed to download %d KML file(s) from Climate.OneBuilding.Org after %d attempts: %s",
                length(failed),
                as.integer(retries),
                paste(failed, collapse = ", ")
            ),
            call. = FALSE
        )
    }

    normalizePath(dest, mustWork = TRUE)
}

# Parse OneBuilding KML HTML description tables with vectorized fast path and
# rvest fallback for rows with HTML entities or non-standard markup.
parse_kml_desc <- function(descs) {
    no_tags <- stringi::stri_replace_all_regex(
        descs,
        "</?(?:b|i|u|font|span|strong|em|a)[^>]*>",
        ""
    )
    title <- trimws(stringi::stri_match_first_regex(
        no_tags,
        "(?i)<td[^>]*>([^<]+)"
    )[, 2L])
    source_type <- trimws(stringi::stri_match_first_regex(
        no_tags,
        "(?i)<td[^>]*>Data Source ([^<]+)"
    )[, 2L])
    wmo_number <- trimws(stringi::stri_match_first_regex(
        no_tags,
        "(?i)<td[^>]*>WMO ([^<]+)"
    )[, 2L])
    zip_url <- trimws(stringi::stri_match_first_regex(
        no_tags,
        "(?i)<td[^>]*>URL ([^<]+)"
    )[, 2L])

    needs_fallback <- which(
        is.na(title) |
            is.na(source_type) |
            is.na(wmo_number) |
            is.na(zip_url) |
            stringi::stri_detect_regex(title, "&(?:#?[A-Za-z0-9]+);") |
            stringi::stri_detect_regex(source_type, "&(?:#?[A-Za-z0-9]+);") |
            stringi::stri_detect_regex(wmo_number, "&(?:#?[A-Za-z0-9]+);") |
            stringi::stri_detect_regex(zip_url, "&(?:#?[A-Za-z0-9]+);")
    )

    if (length(needs_fallback)) {
        for (idx in needs_fallback) {
            html <- xml2::read_html(descs[[idx]])
            node <- rvest::html_node(html, "table")
            if (inherits(node, "xml_missing")) {
                next
            }
            tbl <- rvest::html_table(node, header = FALSE)[[1L]]
            if (!length(tbl)) {
                next
            }
            title[[idx]] <- tbl[[1L]]
            src <- stringi::stri_subset_regex(tbl, "^Data Source ")[1L]
            source_type[[idx]] <- if (is.na(src)) {
                NA_character_
            } else {
                stringi::stri_sub(src, 13L)
            }
            wmo <- stringi::stri_subset_regex(tbl, "^WMO ")[1L]
            wmo_number[[idx]] <- if (is.na(wmo)) {
                NA_character_
            } else {
                stringi::stri_sub(wmo, 5L)
            }
            url <- stringi::stri_subset_regex(tbl, "^URL ")[1L]
            zip_url[[idx]] <- if (is.na(url)) {
                NA_character_
            } else {
                stringi::stri_sub(url, 5L)
            }
        }
    }

    wmo_region <- as.integer(stringi::stri_extract_first_regex(
        zip_url,
        "(?<=onebuilding.org/WMO_Region_)\\d+(?=\\D+)",
        case_insensitive = TRUE
    ))

    data.table::data.table(
        title = title,
        source_type = source_type,
        wmo_number = wmo_number,
        zip_url = zip_url,
        wmo_region = wmo_region
    )
}

# parse kml files
parse_kml <- function(path_kml, path_codes) {
    sz <- file.info(path_kml)$size
    if (is.na(sz) || sz == 0) {
        stop(
            sprintf("KML file is missing or empty: '%s'.", path_kml),
            call. = FALSE
        )
    }

    txt <- rawToChar(readBin(path_kml, "raw", sz))
    # Some OneBuilding KMLs declare UTF-8 while containing Latin-1 bytes
    if (!validUTF8(txt)) {
        txt <- iconv(txt, from = "latin1", to = "UTF-8")
    }
    # Strip any BOM or leading garbage before the XML declaration
    pos <- regexpr("<?xml", txt, fixed = TRUE)
    if (pos > 1L) {
        txt <- substring(txt, pos)
    }
    # Strip default KML namespace so XPath queries work without slow xml_ns_strip()
    txt <- sub(
        "(<kml\\b[^>]*?)\\s+xmlns=[\"'][^\"']*[\"']",
        "\\1",
        txt,
        perl = TRUE
    )

    doc <- xml2::read_xml(txt, options = c("RECOVER", "HUGE", "NOBLANKS"))
    pms <- xml2::xml_find_all(doc, ".//Placemark")

    # skip features with no description
    descs <- xml2::xml_text(xml2::xml_find_first(pms, "./description"))
    keep <- !is.na(descs) & nzchar(trimws(descs))
    pms <- pms[keep]
    descs <- descs[keep]

    if (!length(pms)) {
        return(data.table::data.table(
            country = character(),
            state_province = character(),
            location = character(),
            wmo_number = character(),
            source_type = character(),
            longitude = double(),
            latitude = double(),
            zip_url = character(),
            title = character(),
            wmo_region = integer(),
            provider = character()
        ))
    }

    names_v <- trimws(xml2::xml_text(xml2::xml_find_first(pms, "./name")))
    coords_txt <- trimws(xml2::xml_text(xml2::xml_find_first(
        pms,
        ".//Point/coordinates"
    )))

    # country, state_province, city
    loc <- stringi::stri_match_first_regex(
        names_v,
        "(.+) ([A-Z a-z]+) ([A-Z]+)"
    )[, -1L, drop = FALSE]
    colnames(loc) <- c("location", "state_province", "country_code")
    loc <- data.table::as.data.table(loc)

    # data source, wmo number, etc.
    desc <- parse_kml_desc(descs)

    # coordinates: "lon,lat[,alt]"
    coord_mat <- stringi::stri_split_fixed(
        coords_txt,
        ",",
        n = 3L,
        simplify = TRUE
    )
    if (ncol(coord_mat) < 2L) {
        stop(
            sprintf(
                "Failed to parse Point coordinates from KML '%s'.",
                basename(path_kml)
            ),
            call. = FALSE
        )
    }
    coord <- data.table::data.table(
        longitude = as.double(coord_mat[, 1L]),
        latitude = as.double(coord_mat[, 2L])
    )

    tbl <- cbind(desc, coord, loc)
    data.table::set(
        tbl,
        NULL,
        "title",
        stringi::stri_replace_all_fixed(tbl$title, " ", "_")
    )
    data.table::setcolorder(
        tbl,
        c(
            "country_code",
            "state_province",
            "location",
            "wmo_number",
            "source_type",
            "longitude",
            "latitude",
            "zip_url"
        )
    )

    # get country codes
    codes <- data.table::fread(path_codes, na.strings = "")
    db <- codes[tbl, on = list(iso_codes = country_code)]
    data.table::set(db, NULL, "iso_codes", NULL)
    data.table::set(db, NULL, "provider", "Climate.OneBuilding.Org")
    db
}

# read ISO 3166-1 alpha-3 country codes from Wikipedia
download_countrycode <- function(dir = tempdir()) {
    u <- "https://en.wikipedia.org/wiki/ISO_3166-1_alpha-3"

    div <- rvest::html_nodes(xml2::read_html(u), "div.plainlist ul li")

    codes <- data.table::data.table(
        iso_codes = vapply(
            div,
            function(node) {
                s <- rvest::html_nodes(node, "span.monospaced")
                if (length(s)) {
                    trimws(rvest::html_text(s[[1L]]))
                } else {
                    NA_character_
                }
            },
            character(1L)
        ),
        country = vapply(
            div,
            function(node) {
                text <- rvest::html_text(rvest::html_nodes(node, "a"))
                paste0(text, collapse = ", ")
            },
            character(1L)
        )
    )

    if (
        nrow(codes) < 200L ||
            anyNA(codes$iso_codes) ||
            !all(grepl("^[A-Z]{3}$", codes$iso_codes)) ||
            anyDuplicated(codes$iso_codes) ||
            anyNA(codes$country) ||
            any(!nzchar(codes$country))
    ) {
        stop(
            sprintf(
                "Failed to parse ISO 3166-1 alpha-3 country codes from Wikipedia (parsed %d rows).",
                nrow(codes)
            ),
            call. = FALSE
        )
    }

    path <- normalizePath(file.path(dir, "country_codes.csv"), mustWork = FALSE)
    data.table::fwrite(codes, path)
    path
}

# parse weather.geojson file
parse_weather_geojson <- function(path_json, path_codes) {
    json <- jsonlite::fromJSON(path_json)
    p <- json$features$properties
    data.table::setDT(p)
    g <- json$features$geometry
    data.table::setDT(g)
    m <- cbind(p, g)

    m[,
        `:=`(
            longitude = coordinates[[1L]][1L],
            latitude = coordinates[[1L]][2L]
        ),
        by = seq.int(nrow(m))
    ]
    m[, coordinates := NULL]

    re <- "(?<=\\<a href=).*(epw|ddy|stat|zip)"
    m[, `:=`(
        epw_url = stringi::stri_extract_first_regex(epw, re),
        ddy_url = stringi::stri_extract_first_regex(ddy, re),
        stat_url = stringi::stri_extract_first_regex(stat, re),
        zip_url = stringi::stri_extract_first_regex(all, re)
    )]

    re <- "weather-location/.+_wmo_region_(\\d)/([A-Z]{3})/(.*/?)[A-Z]{3}_(.*?)(?:\\.(\\d+?))*_([A-Za-z0-9]+?)>"
    matched <- stringi::stri_match_first_regex(m$dir, re)[, -1]
    data.table::set(
        m,
        NULL,
        c(
            "wmo_region",
            "country_code",
            "state_province",
            "location",
            "wmo_number",
            "source_type"
        ),
        data.table::as.data.table(matched)
    )
    data.table::set(m, NULL, "wmo_region", as.integer(m$wmo_region))

    m[stringi::stri_isempty(state_province), state_province := NA_character_]
    m[
        stringi::stri_endswith_fixed(state_province, "/"),
        state_province := stringi::stri_sub(state_province, to = -2L)
    ]

    # for California climate zone
    m[
        stringr::str_detect(title, "CZ\\d{2}RV2"),
        `:=`(
            country_code = "USA",
            state_province = "California",
            location = paste0(
                "California Climate Zone ",
                stringr::str_extract(title, "(?<=CZ)\\d{2}")
            )
        )
    ]

    # for other non recognized
    m[is.na(location), location := title]

    # get country codes
    codes <- data.table::fread(path_codes, na.strings = "")

    m <- codes[m, on = list(iso_codes = country_code)]

    m[
        country == "China",
        `:=`(
            state_province = stringr::str_extract(
                location,
                "[A-Za-z]+?(?=\\.)"
            ),
            location = stringr::str_extract(location, "(?<=\\.).*$")
        )
    ]

    m[, list(
        title,
        location,
        state_province,
        country,
        wmo_region,
        wmo_number,
        source_type,
        longitude,
        latitude,
        epw_url,
        ddy_url,
        stat_url,
        zip_url,
        provider = "EnergyPlus.net"
    )]
}

# Required schema columns for exported weather_db.rds tables
WEATHER_DB_COLUMNS <- c(
    "title",
    "location",
    "state_province",
    "country",
    "wmo_region",
    "wmo_number",
    "source_type",
    "longitude",
    "latitude",
    "epw_url",
    "ddy_url",
    "stat_url",
    "zip_url",
    "provider"
)

# Compute lowercase SHA-256 hex digest for an exported artifact
compute_weather_db_sha256 <- function(path) {
    if (exists("sha256sum", envir = asNamespace("tools"), inherits = FALSE)) {
        fn <- get("sha256sum", envir = asNamespace("tools"), inherits = FALSE)
        return(tolower(unname(as.character(fn(path))[[1L]])))
    }
    if (
        requireNamespace("cli", quietly = TRUE) &&
            exists(
                "hash_file_sha256",
                envir = asNamespace("cli"),
                inherits = FALSE
            )
    ) {
        fn <- get(
            "hash_file_sha256",
            envir = asNamespace("cli"),
            inherits = FALSE
        )
        return(tolower(unname(as.character(fn(path))[[1L]])))
    }
    stop(
        "Neither tools::sha256sum() nor cli::hash_file_sha256() is available to compute SHA-256.",
        call. = FALSE
    )
}

# Export standalone weather_db.parquet, GNU sha256sum sidecar, and JSON manifest
export_weather_db <- function(
    db,
    dir = ".",
    filename = "weather_db.parquet",
    compression = "zstd"
) {
    if (!is.data.frame(db) || !nrow(db)) {
        stop(
            "'db' must be a non-empty data.frame or data.table.",
            call. = FALSE
        )
    }
    missing_cols <- setdiff(WEATHER_DB_COLUMNS, names(db))
    if (length(missing_cols)) {
        stop(
            "'db' is missing required columns: ",
            paste(missing_cols, collapse = ", "),
            call. = FALSE
        )
    }

    if (!dir.exists(dir)) {
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    }

    dt <- data.table::as.data.table(db)[, WEATHER_DB_COLUMNS, with = FALSE]
    path_parquet <- file.path(dir, filename)
    con <- duckdb::dbConnect(
        suppressMessages(duckdb::duckdb()),
        dbdir = ":memory:"
    )
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    duckdb::duckdb_register(con, "weather_db", dt)
    path_q <- duckdb::dbQuoteLiteral(
        con,
        normalizePath(path_parquet, winslash = "/", mustWork = FALSE)
    )
    duckdb::sql_exec(
        sprintf(
            "COPY weather_db TO %s (FORMAT PARQUET, COMPRESSION %s)",
            path_q,
            toupper(compression)
        ),
        conn = con
    )

    sha256 <- compute_weather_db_sha256(path_parquet)
    path_sha <- paste0(path_parquet, ".sha256")
    writeLines(
        sprintf("%s  %s", sha256, basename(path_parquet)),
        path_sha,
        useBytes = TRUE
    )

    provider_counts <- as.list(table(dt$provider))
    manifest <- list(
        file = basename(path_parquet),
        sha256 = sha256,
        sha256_file = basename(path_sha),
        bytes = as.numeric(file.info(path_parquet)$size),
        nrow = nrow(dt),
        providers = provider_counts,
        updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    )
    path_manifest <- file.path(dir, "weather_db.manifest.json")
    jsonlite::write_json(
        manifest,
        path_manifest,
        pretty = TRUE,
        auto_unbox = TRUE
    )

    invisible(list(
        parquet = normalizePath(path_parquet, mustWork = TRUE),
        sha256_file = normalizePath(path_sha, mustWork = TRUE),
        manifest = normalizePath(path_manifest, mustWork = TRUE),
        sha256 = sha256,
        nrow = nrow(dt),
        bytes = manifest$bytes
    ))
}

# Fetch and parse both upstream weather catalogs into a single data.table
build_weather_db <- function(
    eplus_src = NULL,
    dir_work = tempfile("weather_db_build_")
) {
    dir_json <- file.path(dir_work, "EnergyPlus")
    dir_kml <- file.path(dir_work, "OneBuilding")
    dir.create(dir_json, recursive = TRUE, showWarnings = FALSE)
    dir.create(dir_kml, recursive = TRUE, showWarnings = FALSE)

    geojson <- download_geojson(eplus_src = eplus_src, dir = dir_json)
    kml <- sort(download_kml(dir = dir_kml))
    if (!length(kml)) {
        stop(
            "Failed to download any KML weather index files from Climate.OneBuilding.Org.",
            call. = FALSE
        )
    }
    country_code <- download_countrycode(dir = dir_work)

    db_geojson <- parse_weather_geojson(geojson, country_code)
    db_kml <- data.table::rbindlist(lapply(
        kml,
        parse_kml,
        path_codes = country_code
    ))
    db <- data.table::rbindlist(
        list(db_geojson, db_kml),
        use.names = TRUE,
        fill = TRUE
    )

    # Guard against silent upstream outages producing a single-provider index
    providers <- unique(db$provider)
    expected_providers <- c("EnergyPlus.net", "Climate.OneBuilding.Org")
    missing_providers <- setdiff(expected_providers, providers)
    if (length(missing_providers)) {
        stop(
            "Built weather database is missing expected provider(s): ",
            paste(missing_providers, collapse = ", "),
            call. = FALSE
        )
    }

    db
}

# Build upstream weather catalog and export standalone Parquet + SHA-256 + manifest
build_and_export_weather_db <- function(
    dir_out,
    eplus_src = NULL,
    dir_work = tempfile("weather_db_build_"),
    filename = "weather_db.parquet",
    compression = "zstd",
    min_rows = 10000L
) {
    on.exit(
        unlink(dir_work, recursive = TRUE, force = TRUE, expand = FALSE),
        add = TRUE
    )
    db <- build_weather_db(eplus_src = eplus_src, dir_work = dir_work)
    if (nrow(db) < min_rows) {
        stop(
            sprintf(
                "Refusing to export weather database with only %d rows (minimum required: %d).",
                nrow(db),
                as.integer(min_rows)
            ),
            call. = FALSE
        )
    }
    export_weather_db(
        db,
        dir = dir_out,
        filename = filename,
        compression = compression
    )
}
