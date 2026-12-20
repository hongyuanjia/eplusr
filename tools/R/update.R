# Update weather_db from upstream assets and optionally export standalone RDS + SHA-256
update_weather_db <- function(
    eplus_src = NULL,
    force = FALSE,
    dir_assets = here::here("tools/data/weather_db"),
    dir_out = NULL
) {
    meta <- read_meta()
    if (is.null(meta$weather_db)) {
        force <- TRUE
    }

    if (is.null(dir_assets)) {
        dir_assets <- here::here("tools/data/weather_db")
    }
    if (force && !dir.exists(dir_assets)) {
        dir.create(dir_assets, recursive = TRUE)
    }

    dir_assets_json <- file.path(dir_assets, "EnergyPlus")
    if (force && !dir.exists(dir_assets_json)) {
        dir.create(dir_assets_json, recursive = TRUE)
    }

    dir_assets_kml <- file.path(dir_assets, "OneBuilding")
    if (force && !dir.exists(dir_assets_kml)) {
        dir.create(dir_assets_kml, recursive = TRUE)
    }

    if (!force) {
        geojson <- normalizePath(
            file.path(dir_assets_json, "weather.geojson"),
            mustWork = TRUE
        )
        kml <- normalizePath(
            list.files(dir_assets_kml, "\\.kml$", full.names = TRUE),
            mustWork = TRUE
        )
        country_code <- normalizePath(
            file.path(dir_assets, "country_codes.csv"),
            mustWork = TRUE
        )
    } else {
        geojson <- download_geojson(
            eplus_src,
            file.path(dir_assets, "EnergyPlus")
        )
        kml <- download_kml(dir_assets_kml)
        country_code <- download_countrycode(dir_assets)
    }

    kml <- sort(kml)

    # current hash
    new_hash_geojson <- tools::md5sum(geojson)
    new_hash_kml <- tools::md5sum(kml)
    new_hash_country <- tools::md5sum(country_code)
    names(new_hash_geojson) <- basename(names(new_hash_geojson))
    names(new_hash_kml) <- basename(names(new_hash_kml))
    names(new_hash_country) <- basename(names(new_hash_country))

    hash <- list(
        geojson = as.list(new_hash_geojson),
        kml = as.list(new_hash_kml),
        country_code = as.list(new_hash_country)
    )

    if (identical(meta$weather_db, hash) && !force) {
        message("'weather.geojson' did not change since last update. Skip")
        return(invisible())
    }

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

    write_meta(meta, weather_db = hash)

    if (!is.null(dir_out)) {
        export_weather_db(db, dir = dir_out)
    }

    db
}

read_extdata_parquet <- function(path) {
    con <- duckdb::dbConnect(
        suppressMessages(duckdb::duckdb()),
        dbdir = ":memory:"
    )
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    q <- duckdb::dbQuoteLiteral(
        con,
        normalizePath(path, winslash = "/", mustWork = TRUE)
    )
    data.table::setDT(duckdb::sql_query(
        paste0("SELECT * FROM read_parquet(", q, ")"),
        conn = con
    ))
}

write_extdata_parquet <- function(dt, path) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    con <- duckdb::dbConnect(
        suppressMessages(duckdb::duckdb()),
        dbdir = ":memory:"
    )
    on.exit(duckdb::dbDisconnect(con, shutdown = TRUE), add = TRUE)
    duckdb::duckdb_register(con, "tbl", dt)
    q <- duckdb::dbQuoteLiteral(
        con,
        normalizePath(path, winslash = "/", mustWork = FALSE)
    )
    duckdb::sql_exec(
        sprintf("COPY tbl TO %s (FORMAT PARQUET, COMPRESSION ZSTD)", q),
        conn = con
    )
}

update_output_vars <- function(
    eplus_src,
    force = FALSE,
    path = "inst/extdata/output_vars.parquet"
) {
    meta <- read_meta()

    if (is.null(meta$output_vars) || !file.exists(path)) {
        force <- TRUE
    }

    if (force) {
        ver <- eplusr:::ALL_EPLUS_VER
        output_vars <- data.table::rbindlist(
            extract_output_vars(eplus_src, ver),
            idcol = "version"
        )
    } else {
        i <- which(meta$output_vars == eplusr:::ALL_EPLUS_VER)
        if (i == length(eplusr:::ALL_EPLUS_VER)) {
            message("Output variables did not change since last update. Skip")
            return(invisible())
        }
        ver <- eplusr:::ALL_EPLUS_VER[(i + 1):length(eplusr:::ALL_EPLUS_VER)]
        output_vars <- data.table::rbindlist(list(
            read_extdata_parquet(path),
            data.table::rbindlist(
                extract_output_vars(eplus_src, ver),
                idcol = "version"
            )
        ))
    }

    write_extdata_parquet(output_vars, path)
    write_meta(meta, output_vars = eplusr:::LATEST_EPLUS_VER)

    output_vars
}

update_reportvar_rules <- function(
    eplus_src,
    force = FALSE,
    path = "inst/extdata/reportvar_rules.parquet"
) {
    meta <- read_meta()

    if (is.null(meta$reportvar_rules) || !file.exists(path)) {
        force <- TRUE
    }

    if (force) {
        ver <- eplusr:::ALL_EPLUS_VER
        reportvar_rules <- extract_reportvar_rules(eplus_src, ver)
    } else {
        i <- which(meta$reportvar_rules == eplusr:::ALL_EPLUS_VER)
        if (i == length(eplusr:::ALL_EPLUS_VER)) {
            message(
                "Report variable rules did not change since last update. Skip"
            )
            return(invisible())
        }
        ver <- eplusr:::ALL_EPLUS_VER[(i + 1):length(eplusr:::ALL_EPLUS_VER)]

        reportvar_rules <- data.table::rbindlist(list(
            read_extdata_parquet(path),
            extract_reportvar_rules(eplus_src, ver)
        ))
    }

    write_extdata_parquet(reportvar_rules, path)
    write_meta(meta, reportvar_rules = eplusr:::LATEST_EPLUS_VER)

    reportvar_rules
}

# Update bundled Parquet metadata in inst/extdata/ (output_vars.parquet and
# reportvar_rules.parquet). WEATHER_DB is no longer bundled; export it
# separately via update_weather_db() or build_and_export_weather_db().
update_internal_data <- function(eplus_src, force = FALSE) {
    "%||%" <- function(x, y) if (is.null(x)) y else x
    if (is.logical(force) && length(force) == 1L && !is.na(force)) {
        force_reportvar_rules <- force_output_vars <- force
    } else if (is.list(force) && !is.null(names(force))) {
        if (!is.null(force$weather_db)) {
            warning(
                "'WEATHER_DB' is no longer bundled in the package; use update_weather_db() or build_and_export_weather_db() instead.",
                call. = FALSE
            )
        }
        force_reportvar_rules <- force$reportvar_rules %||% FALSE
        force_output_vars <- force$output_vars %||% FALSE
    } else {
        stop("'force' should be a length-1 logical vector or a named list")
    }

    REPORTVAR_RULES <- update_reportvar_rules(
        eplus_src,
        force = force_reportvar_rules
    )
    OUTPUT_VARS <- update_output_vars(eplus_src, force = force_output_vars)

    if (is.null(REPORTVAR_RULES) && is.null(OUTPUT_VARS)) {
        message("Nothing has been updated.")
    }
    invisible()
}
