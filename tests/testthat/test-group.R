test_that("Group methods", {
    skip_on_cran()
    skip_if_not_integration()

    eplusr_option(verbose_info = FALSE)

    path_idfs <- path_eplus_example(LATEST_EPLUS_VER,
        c("1ZoneEvapCooler.idf",
          "1ZoneParameterAspect.idf"
        )
    )
    path_epws <- path_eplus_weather(LATEST_EPLUS_VER,
        c("USA_CO_Golden-NREL.724666_TMY3.epw",
          "USA_FL_Tampa.Intl.AP.722110_TMY3.epw"
        )
    )

    expect_error(group_job(empty_idf(LATEST_EPLUS_VER)), "local", class = "eplusr_error")
    # can stop if input model is not saved after modification
    expect_error(
        group_job(
            list(
                {idf <- read_idf(path_idfs[[1]]); idf$RunPeriod <- NULL; idf},
                path_idfs[1]
            ),
            NULL
        ),
        "save",
        class = "eplusr_error"
    )
    expect_silent(group_job(path_idfs, path_epws[1L]))
    expect_silent(group_job(path_idfs[1], path_epws))
    expect_silent(grp <- group_job(path_idfs, NULL))
    expect_equal(grp$status(),
        list(run_before = FALSE, alive = FALSE, terminated = NA,
            successful = NA, changed_after = NA,
            job_status = data.table(index = 1:2, status = "idle",
                idf = path_idfs, epw = NA_character_
            )
        )
    )

    # Run and Status {{{
    # can run in the same folder
    expect_equal({
        grp$run(dir = file.path(tempdir(), "test"), separate = FALSE)
        basename(grp$status()$job_status$output_dir)
    }, rep("test", 2L))
    # can run in different folders
    expect_equal({
        grp$run(dir = file.path(tempdir(), "test"), separate = TRUE, echo = FALSE)
        status <- grp$status()
        basename(status$job_status$output_dir)
    }, tools::file_path_sans_ext(basename(path_idfs)))

    # Reuse the final real run for status and output getters instead of running
    # the same two-model group a third time.
    expect_equal(names(status),
        c("run_before", "alive", "terminated", "successful", "changed_after", "job_status")
    )
    expect_equal(status[c("run_before", "alive", "terminated", "successful", "changed_after")],
        list(run_before = TRUE, alive = FALSE, terminated = FALSE,
            successful = FALSE, changed_after = FALSE
        )
    )
    expect_equal(
        names(status$job_status),
        c(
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
            "stderr",
            "backend"
        )
    )
    expect_equal(status$job_status$exit_status, c(0L, 1L))
    # }}}

    # Errors {{{
    expect_silent(grp$errors(1))
    expect_warning(grp$errors(2), class = "eplusr_warning_job_error")
    # }}}

    # Output Dir{{{
    expect_silent(grp$output_dir(1))
    expect_warning(grp$output_dir(2), class = "eplusr_warning_job_error")
    # }}}

    # Table {{{
    expect_error(grp$list_table())
    expect_silent(lsts <- grp$list_table(1))
    expect_type(lsts, "list")
    expect_equal(length(lsts), 1L)

    expect_error(grp$read_table())
    expect_silent(tables <- grp$read_table(1, "Zones"))
    expect_equal(names(tables)[1:2], c("index", "case"))
    # }}}

    # RDD & MDD {{{
    expect_error(grp$read_rdd(2))
    expect_silent(rdds <- grp$read_rdd(1))
    expect_s3_class(rdds, "data.table")
    expect_error(grp$read_mdd(2))
    expect_silent(mdds <- grp$read_mdd(1))
    expect_s3_class(mdds, "data.table")
    # }}}

    # Report Data Dict {{{
    expect_error(grp$report_data_dict(), class = "eplusr_error_job_error")
    expect_s3_class(grp$report_data_dict(1), "data.table")
    expect_true(has_names(grp$report_data_dict(1), "index"))
    expect_true(has_names(grp$report_data_dict(1), "case"))
    expect_equal(nrow(grp$report_data_dict(1)), 23)
    expect_equal(nrow(grp$report_data_dict("1zoneevapcooler")), 23)
    # }}}

    # Tabular Data {{{
    expect_equal(nrow(grp$tabular_data(1)), 4768L)
    expect_equal(nrow(grp$tabular_data(1,
        report_name = c(
            "AnnualBuildingUtilityPerformanceSummary",
            "Initialization Summary"
        ))),
        829L
    )
    expect_equal(nrow(grp$tabular_data(1, table_name = "Site and Source Energy")), 12)
    expect_equal(nrow(grp$tabular_data(1, column_name = "Total Energy")), 4)
    expect_equal(nrow(grp$tabular_data(1, row_name = "Total Site Energy")), 3)
    expect_equal(nrow(grp$tabular_data(1)), 4768)
    expect_equal(nrow(grp$tabular_data(1,
        report_name = c(
            "AnnualBuildingUtilityPerformanceSummary",
            "Initialization Summary"
        ))),
        829L
    )
    expect_equal(nrow(grp$tabular_data("1zoneevapcooler", table_name = "Site and Source Energy")), 12)
    expect_equal(nrow(grp$tabular_data("1zoneevapcooler", column_name = "Total Energy")), 4)
    expect_equal(nrow(grp$tabular_data("1zoneevapcooler", row_name = "Total Site Energy")), 3)
    # can convert to wide table
    expect_silent(tab <- grp$tabular_data("1zoneevapcooler", row_name = "Total Site Energy", wide = TRUE))
    expect_equal(names(tab), "AnnualBuildingUtilityPerformanceSummary.Entire Facility.Site and Source Energy")
    expect_equal(
        ignore_attr = TRUE,
        tab[[1L]][, lapply(.SD, class)],
        data.table(
            index = "integer",
            case = "character",
            report_name = "character",
            report_for = "character",
            table_name = "character",
            row_name = "character",
            `Total Energy [GJ]` = "numeric",
            `Energy Per Total Building Area [MJ/m2]` = "numeric",
            `Energy Per Conditioned Building Area [MJ/m2]` = "numeric"
        )
    )
    # }}}

    # Report Data {{{
    expect_equal(nrow(grp$report_data(1, grp$report_data_dict(1))), 920)
    expect_equal(nrow(grp$report_data(1)), 920)
    expect_equal(nrow(grp$report_data(1, name = c("Electricity:Facility", "Electricity:HVAC"))), 8)
    expect_equal(lubridate::tz(grp$report_data(1, tz = "Asia/Shanghai")$datetime),
        "Asia/Shanghai"
    )
    expect_equal(names(grp$report_data(1, all = TRUE)),
        c("index", "case", "datetime", "month", "day", "hour", "minute", "dst", "interval",
          "simulation_days", "day_type", "environment_name",
          "environment_period_index", "is_meter", "type", "index_group",
          "timestep_type", "key_value", "name", "reporting_frequency",
          "schedule_name", "units", "value"
        )
    )

    expect_equal(nrow(grp$report_data(1, period = seq(
        lubridate::ymd_hms("2019-12-21 1:0:0"), lubridate::ymd_hms("2019-12-22 0:0:0"), "1 hour")
    )), 437)
    expect_equal(nrow(grp$report_data(1, month = 12)), 460)
    expect_equal(nrow(grp$report_data(1, month = 12, hour = 1)), 19)
    expect_equal(nrow(grp$report_data(1, minute = 0)), 920)
    # See https://github.com/NREL/EnergyPlus/issues/8367
    expect_equal(nrow(grp$report_data(1, interval = 60)), 920)
    expect_equal(nrow(grp$report_data(1, simulation_days = 1)), 920)
    expect_equal(nrow(grp$report_data(1, day_type = "WinterDesignDay")), 460)
    expect_equal(nrow(grp$report_data(1, environment_name = "DENVER CENTENNIAL ANN HTG 99.6% CONDNS DB")), 460)
    # }}}

    # S3 {{{
    expect_output(grp$print())
    expect_true(grp == grp)
    expect_false(grp != grp)
    # }}}

    skip_on_os("mac")
    # Locate Output {{{
    expect_error(grp$locate_output(suffix = ".sql"))
    expect_equal(grp$locate_output(1, suffix = ".sql"),
        normalizePath(file.path(tempdir(), "test",
            tools::file_path_sans_ext(basename(path_idfs[1])),
            paste0(tools::file_path_sans_ext(basename(path_idfs[1])), ".sql")
        ))
    )
    # }}}

    # List files {{{
    expect_type(files <- grp$list_files(1, simplify = TRUE), "list")
    expect_equal(length(files), 1L)
    expect_equal(length(files[[1]]), 21L)

    expect_type(files <- grp$list_files(1, simplify = TRUE, full = TRUE), "list")
    expect_equal(length(files), 1L)
    expect_equal(normalizePath(dirname(files[[1]])), rep(grp$output_dir(1), 21L))

    expect_s3_class(files <- grp$list_files(1, simplify = FALSE), "data.table")
    expect_equal(names(files), c("index", "type", "file"))
    expect_equal(nrow(files), 59L)

    expect_s3_class(files <- grp$list_files(1, simplify = FALSE, full = TRUE), "data.table")
    expect_equal(names(files), c("index", "type", "file"))
    expect_equal(nrow(files), 59L)
    # }}}
})

test_that("EplusGroupJob materialization reuses cached external dependencies across shared models", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    root <- tempfile("eplusr-group-ext-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    csv_path <- file.path(root, "group_sched.csv")
    writeLines(c("Header", rep("1.0", 24L)), csv_path)

    idf_path <- file.path(root, "group_ext.idf")
    idf <- read_idf(path_idf)
    idf$add(Schedule_File = list(
        name = "GrpExtSched",
        schedule_type_limits_name = "Fraction",
        file_name = normalizePath(csv_path),
        column_number = 1L,
        rows_to_skip_at_top = 1L
    ))
    idf$save(idf_path, overwrite = TRUE, copy_external = FALSE)

    epw_1 <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw")
    epw_2 <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CO_Golden-NREL.724666_TMY3.epw")
    grp <- group_job(idf_path, c(epw_1, epw_2, epw_1))
    store <- get_priv_env(grp)$m_model_store

    out_paths <- file.path(root, paste0("run_", 1:3), "group_ext.idf")
    load_count <- 0L
    orig_load <- store$load_model
    unlockBinding("load_model", store)
    store$load_model <- function(model_id) {
        load_count <<- load_count + 1L
        orig_load(model_id)
    }
    res <- store$materialize_cases(out_paths, copy_external = TRUE)

    expect_equal(load_count, 1L)
    for (k in 1:3) {
        exp_csv <- normalizePath(file.path(dirname(out_paths[[k]]), basename(csv_path)))
        expect_true(file.exists(out_paths[[k]]))
        expect_true(file.exists(exp_csv))
        expect_equal(res$resources[[k]], exp_csv)
    }
})

test_that("epgroup_kill() terminates process tree and cleans up leftover EPTEMP-* directories", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    root <- tempfile("eplusr-group-kill-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    grp <- group_job(rep(path_idf, 2L), NULL)
    priv <- get_priv_env(grp)

    out_dirs <- file.path(root, paste0("case_", 1:2))
    out_paths <- file.path(out_dirs, paste0("case_", 1:2, ".idf"))
    priv$m_model_store$materialize_cases(out_paths, copy_external = FALSE)

    eptemp_1 <- file.path(out_dirs[[1L]], "EPTEMP-abc1")
    eptemp_2 <- file.path(out_dirs[[2L]], "EPTEMP-abc2")
    keep_dir <- file.path(out_dirs[[1L]], "OTHER-keep")
    dir.create(eptemp_1)
    dir.create(eptemp_2)
    dir.create(keep_dir)
    writeLines("tmp", file.path(eptemp_1, "in.idf"))

    killed_tree <- FALSE
    killed_plain <- FALSE
    alive <- TRUE
    mock_proc <- structure(list(
        is_alive = function() alive,
        kill_tree = function() {
            killed_tree <<- TRUE
            alive <<- FALSE
            c(R = 99999L, energyplus = 99998L)
        },
        kill = function() {
            killed_plain <<- TRUE
            alive <<- FALSE
            TRUE
        },
        wait = function(timeout = 500L) invisible(NULL)
    ), class = "process")
    priv$m_job <- mock_proc

    expect_true(grp$kill())
    expect_true(killed_tree)
    expect_false(killed_plain)
    expect_true(isTRUE(priv$m_log$killed))
    expect_false(dir.exists(eptemp_1))
    expect_false(dir.exists(eptemp_2))
    expect_true(dir.exists(keep_dir))
})

test_that("epgroup_bind_case_tables() preserves column order, types, empty tables, and which ordering", {
    # Normal binding with reversed which ordering and numeric index coercion
    res <- epgroup_bind_case_tables(
        list(
            data.table(a = 1:2, b = c("x", "y")),
            data.table(a = 3L, b = "z")
        ),
        index = c(3, 1),
        case = c("case_3", "case_1")
    )
    expect_s3_class(res, "data.table")
    expect_equal(names(res), c("index", "case", "a", "b"))
    expect_type(res$index, "integer")
    expect_equal(res$index, c(3L, 3L, 1L))
    expect_equal(res$case, c("case_3", "case_3", "case_1"))
    expect_equal(res$a, c(1L, 2L, 3L))

    # Named input list still resolves by integer position (not character names)
    res_named <- epgroup_bind_case_tables(
        list(
            foo = data.table(val = 10L),
            foo = data.table(val = 20L)
        ),
        index = c(2L, 5L),
        case = c("c2", "c5")
    )
    expect_equal(res_named$index, c(2L, 5L))
    expect_equal(res_named$case, c("c2", "c5"))

    # Overwrites existing `index` column (as in read_rdd/read_mdd) and returns plain data.table
    rdd1 <- data.table(index = 1:2, variable = c("v1", "v2"))
    data.table::setattr(rdd1, "class", c("RddFile", class(rdd1)))
    rdd2 <- data.table(index = 1L, variable = "v3")
    data.table::setattr(rdd2, "class", c("RddFile", class(rdd2)))
    res_rdd <- epgroup_bind_case_tables(list(rdd1, rdd2), c(4L, 2L), c("c4", "c2"))
    expect_identical(class(res_rdd), c("data.table", "data.frame"))
    expect_equal(names(res_rdd), c("index", "case", "variable"))
    expect_equal(res_rdd$index, c(4L, 4L, 2L))
    expect_equal(res_rdd$case, c("c4", "c4", "c2"))

    # Empty table behaviors
    expect_equal(epgroup_bind_case_tables(list(), integer(), character()), data.table())

    res_all_empty <- epgroup_bind_case_tables(
        list(
            data.table(a = integer(), b = character()),
            data.table(a = integer(), b = character())
        ),
        index = c(1L, 2L),
        case = c("c1", "c2")
    )
    expect_equal(nrow(res_all_empty), 0L)
    expect_equal(names(res_all_empty), c("index", "case", "a", "b"))
    expect_type(res_all_empty$index, "integer")
    expect_type(res_all_empty$case, "character")

    res_mixed <- epgroup_bind_case_tables(
        list(
            data.table(a = integer(), b = character()),
            data.table(a = 7L, b = "ok")
        ),
        index = c(1L, 2L),
        case = c("c1", "c2")
    )
    expect_equal(nrow(res_mixed), 1L)
    expect_equal(res_mixed$index, 2L)
    expect_equal(res_mixed$case, "c2")

    res_zero_col <- epgroup_bind_case_tables(
        list(data.table(), data.table()),
        index = c(1L, 2L),
        case = c("c1", "c2")
    )
    expect_equal(nrow(res_zero_col), 0L)
    expect_equal(names(res_zero_col), c("index", "case"))

    # Fill mismatched columns
    res_fill <- epgroup_bind_case_tables(
        list(data.table(a = 1L), data.table(b = "x")),
        index = c(2L, 1L),
        case = c("c2", "c1")
    )
    expect_equal(names(res_fill), c("index", "case", "a", "b"))
    expect_equal(res_fill$index, c(2L, 1L))
})

test_that("epgroup_resolve_outputs() and epgroup_list_files() resolve in one pass and handle edge cases", {
    tmp_dir <- tempfile("group_resolve_")
    dir.create(tmp_dir, recursive = TRUE)
    tmp_dir <- normalizePath(tmp_dir, mustWork = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

    d1 <- file.path(tmp_dir, "case_a")
    d2 <- file.path(tmp_dir, "case_b")
    d3 <- file.path(tmp_dir, "case_c")
    dir.create(d1)
    dir.create(d2)
    dir.create(d3)

    m1 <- normalizePath(file.path(d1, "case_a.idf"), mustWork = FALSE)
    m2 <- normalizePath(file.path(d2, "case_b.idf"), mustWork = FALSE)
    m3 <- normalizePath(file.path(d3, "case_c.idf"), mustWork = FALSE)
    file.create(file.path(d1, "case_a.err"), file.path(d1, "case_a.sql"))
    file.create(file.path(d2, "case_b.err"))
    file.create(file.path(d3, "case_c.err"))

    make_mock_priv <- function(cases_valid = TRUE, killed = NULL, run = TRUE) {
        store <- list(
            case_names = function() c("Case_A", "Case_B", "Case_C"),
            case_count = function() 3L,
            cases_valid = function() cases_valid
        )
        now <- Sys.time()
        jobs_dt <- data.table(
            index = 1:3,
            status = c("completed", "completed", "failed"),
            model = c(m1, m2, m3),
            weather = rep(NA_character_, 3L),
            energyplus_exe = rep("energyplus", 3L),
            exit_status = c(0L, 0L, 1L),
            start_time = rep(now, 3L),
            end_time = rep(now, 3L),
            output_dir = normalizePath(c(d1, d2, d3), mustWork = FALSE),
            stdout = vector("list", 3L),
            stderr = vector("list", 3L),
            result = list(
                list(output_dir = normalizePath(d1, mustWork = FALSE),
                     file = list(ads = NA_character_, err = "case_a.err", table = c("a1.csv", "a2.csv")),
                     run = NULL),
                list(output_dir = normalizePath(d2, mustWork = FALSE),
                     file = list(ads = NA_character_, err = "case_b.err", table = "b1.csv"),
                     run = NULL),
                list(output_dir = normalizePath(d3, mustWork = FALSE),
                     file = NULL,
                     run = NULL)
            )
        )
        priv <- new.env(parent = emptyenv())
        priv$m_model_store <- store
        priv$m_epws_path <- NULL
        priv$m_log <- new.env(parent = emptyenv())
        priv$m_log$killed <- killed
        priv$m_log$end_time <- now
        priv$m_job <- if (run) list(jobs = jobs_dt, options = list()) else NULL
        priv
    }

    # Guard errors: not run, terminated, changed_after warning
    priv_unrun <- make_mock_priv(run = FALSE)
    expect_error(epgroup_resolve_outputs(NULL, priv_unrun), "did not run before")

    priv_term <- make_mock_priv(killed = TRUE)
    expect_error(epgroup_resolve_outputs(NULL, priv_term), "terminated before")

    priv_changed <- make_mock_priv(cases_valid = FALSE)
    expect_warning(
        out_ch <- epgroup_resolve_outputs(NULL, priv_changed, which = 1L, suffix = ".err"),
        "changed since last run"
    )
    expect_equal(out_ch$index, 1L)
    expect_equal(out_ch$case, "Case_A")

    # Single-pass resolution with reversed case-insensitive names and suffix
    priv <- make_mock_priv()
    out <- epgroup_resolve_outputs(NULL, priv, which = c("case_b", "case_a"), suffix = ".err")
    expect_equal(out$index, c(2L, 1L))
    expect_equal(out$case, c("Case_B", "Case_A"))
    expect_equal(out$paths, normalizePath(c(
        file.path(d2, "case_b.err"),
        file.path(d1, "case_a.err")
    ), mustWork = FALSE))

    # Invalid which errors
    expect_error(epgroup_resolve_outputs(NULL, priv, which = "no_such_case"), "Invalid job name")
    expect_error(epgroup_resolve_outputs(NULL, priv, which = 99L), "Invalid job index")
    expect_error(epgroup_resolve_outputs(NULL, priv, which = TRUE), "character or an integer")

    # Failed job aborts when keep_unsucess = FALSE, warns when TRUE
    expect_error(epgroup_resolve_outputs(NULL, priv, which = 3L), class = "eplusr_error_job_error")
    expect_warning(
        out_fail <- epgroup_resolve_outputs(NULL, priv, which = 3L, suffix = ".err", keep_unsucess = TRUE),
        class = "eplusr_warning_job_error"
    )
    expect_equal(out_fail$index, 3L)

    # Missing output file error with strict = TRUE, allowed with strict = FALSE
    expect_error(epgroup_resolve_outputs(NULL, priv, which = 2L, suffix = ".sql", strict = TRUE), "Path does not exist")
    out_ns <- epgroup_resolve_outputs(NULL, priv, which = 2L, suffix = ".sql", strict = FALSE)
    expect_equal(out_ns$paths, normalizePath(file.path(d2, "case_b.sql"), mustWork = FALSE))

    # Empty which produces length-0 paths (not ".sql")
    out_empty <- epgroup_resolve_outputs(NULL, priv, which = integer(0L), suffix = ".sql")
    expect_identical(out_empty$index, integer(0L))
    expect_identical(out_empty$case, character(0L))
    expect_identical(out_empty$paths, character(0L))

    # epgroup_list_files across all 4 (simplify, full) combinations including multi-file and NULL result
    lf_sf <- epgroup_list_files(NULL, priv, which = c(2L, 1L), simplify = FALSE, full = FALSE)
    expect_s3_class(lf_sf, "data.table")
    expect_equal(names(lf_sf), c("index", "type", "file"))
    expect_equal(lf_sf$index, c(2L, 2L, 2L, 1L, 1L, 1L))
    expect_equal(lf_sf$file[[6L]], c("a1.csv", "a2.csv"))

    lf_ft <- epgroup_list_files(NULL, priv, which = c(2L, 1L), simplify = FALSE, full = TRUE)
    expect_true(is.na(lf_ft$file[[1L]]))
    expect_equal(lf_ft$file[[2L]], normalizePath(file.path(d2, "case_b.err"), mustWork = FALSE))
    expect_equal(lf_ft$file[[6L]], normalizePath(file.path(d1, c("a1.csv", "a2.csv")), mustWork = FALSE))

    lf_ts <- epgroup_list_files(NULL, priv, which = c(2L, 1L), simplify = TRUE, full = FALSE)
    expect_equal(lf_ts, list(c("case_b.err", "b1.csv"), c("case_a.err", "a1.csv", "a2.csv")))

    lf_tf <- epgroup_list_files(NULL, priv, which = c(2L, 1L), simplify = TRUE, full = TRUE)
    expect_equal(lf_tf[[1L]], normalizePath(file.path(d2, c("case_b.err", "b1.csv")), mustWork = FALSE))
    expect_equal(lf_tf[[2L]], normalizePath(file.path(d1, c("case_a.err", "a1.csv", "a2.csv")), mustWork = FALSE))

    # Duplicate which indices in list_files(simplify = FALSE) match grouped-by-index contract
    lf_dup <- epgroup_list_files(NULL, priv, which = c(1L, 1L), simplify = FALSE, full = FALSE)
    expect_equal(nrow(lf_dup), 3L)
})

test_that("epgroup_read_rdd() and epgroup_read_mdd() deduplicate identical files by content hash", {
    tmp_dir <- tempfile("group_rdd_dedup_")
    dir.create(tmp_dir, recursive = TRUE)
    tmp_dir <- normalizePath(tmp_dir, mustWork = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

    dirs <- file.path(tmp_dir, paste0("case_", 1:4))
    for (d in dirs) dir.create(d)
    models <- normalizePath(file.path(dirs, paste0("case_", 1:4, ".idf")), mustWork = FALSE)

    rdd_a <- c(
        "! Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.01 12:00",
        "! Output:Variable Objects (applicable to this run)",
        "Output:Variable,*,Site Outdoor Air Drybulb Temperature,hourly; !- Zone Average [C]",
        "Output:Variable,*,Zone Mean Air Temperature,hourly; !- Zone Average [C]"
    )
    rdd_b <- c(
        "! Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.01 12:00",
        "! Output:Variable Objects (applicable to this run)",
        "Output:Variable,*,Site Wind Speed,hourly; !- Zone Average [m/s]"
    )
    mdd_a <- c(
        "! Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.01 12:00",
        "! Output:Meter Objects (applicable to this run)",
        "Output:Meter,Electricity:Facility,hourly; !- [J]"
    )
    mdd_b <- c(
        "! Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.01 12:00",
        "! Output:Meter Objects (applicable to this run)",
        "Output:Meter,NaturalGas:Facility,hourly; !- [J]",
        "Output:Meter,DistrictHeating:Facility,hourly; !- [J]"
    )

    for (k in c(1L, 2L, 4L)) {
        writeLines(rdd_a, file.path(dirs[[k]], paste0("case_", k, ".rdd")))
        writeLines(mdd_a, file.path(dirs[[k]], paste0("case_", k, ".mdd")))
    }
    writeLines(rdd_b, file.path(dirs[[3L]], "case_3.rdd"))
    writeLines(mdd_b, file.path(dirs[[3L]], "case_3.mdd"))

    now <- Sys.time()
    jobs_dt <- data.table(
        index = 1:4,
        status = rep("completed", 4L),
        model = models,
        weather = rep(NA_character_, 4L),
        energyplus_exe = rep("energyplus", 4L),
        exit_status = rep(0L, 4L),
        start_time = rep(now, 4L),
        end_time = rep(now, 4L),
        output_dir = normalizePath(dirs, mustWork = FALSE),
        stdout = vector("list", 4L),
        stderr = vector("list", 4L),
        result = vector("list", 4L)
    )
    priv <- new.env(parent = emptyenv())
    priv$m_model_store <- list(
        case_names = function() paste0("Case_", 1:4),
        case_count = function() 4L,
        cases_valid = function() TRUE
    )
    priv$m_epws_path <- NULL
    priv$m_log <- new.env(parent = emptyenv())
    priv$m_log$killed <- NULL
    priv$m_log$end_time <- now
    priv$m_job <- list(jobs = jobs_dt, options = list())

    # 4 cases (3 identical + 1 distinct) -> parse_rdd_file called only TWICE
    n_parse <- 0L
    orig_parse <- parse_rdd_file
    rdd_res <- with_mocked_bindings(
        epgroup_read_rdd(NULL, priv, which = c(4L, 3L, 1L, 2L)),
        parse_rdd_file = function(...) {
            n_parse <<- n_parse + 1L
            orig_parse(...)
        }
    )
    expect_equal(n_parse, 2L)
    expect_identical(class(rdd_res), c("data.table", "data.frame"))
    expect_equal(names(rdd_res), c("index", "case", "reported_time_step", "report_type", "variable", "units"))
    expect_equal(rdd_res$index, c(4L, 4L, 3L, 1L, 1L, 2L, 2L))
    expect_equal(rdd_res$case, c("Case_4", "Case_4", "Case_3", "Case_1", "Case_1", "Case_2", "Case_2"))
    expect_equal(rdd_res[index == 3L, variable], "Site Wind Speed")

    n_parse <- 0L
    mdd_res <- with_mocked_bindings(
        epgroup_read_mdd(NULL, priv, which = c(2L, 3L, 1L, 4L)),
        parse_rdd_file = function(...) {
            n_parse <<- n_parse + 1L
            orig_parse(...)
        }
    )
    expect_equal(n_parse, 2L)
    expect_equal(mdd_res$index, c(2L, 3L, 3L, 1L, 4L))
    expect_equal(mdd_res$case, c("Case_2", "Case_3", "Case_3", "Case_1", "Case_4"))
    expect_equal(mdd_res[index == 3L, variable], c("NaturalGas:Facility", "DistrictHeating:Facility"))
})

test_that("Multi-case ParametricJob output methods preserve exact schemas and which ordering", {
    skip_on_cran()
    skip_if_not_integration()

    eplusr_option(verbose_info = FALSE)

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path, NULL)
    param$apply_measure(function(idf, num) idf, num = 1:2, .names = c("alpha", "beta"))
    param$run(dir = tempfile("param_out_"), echo = FALSE)

    # $errors() returns named list of ErrFile objects in requested which order
    errs <- param$errors(c("beta", "alpha"), info = FALSE)
    expect_type(errs, "list")
    expect_equal(names(errs), c("beta", "alpha"))
    expect_s3_class(errs[[1L]], "ErrFile")
    expect_s3_class(errs[[2L]], "ErrFile")
    expect_false(any(errs[[1L]]$level == "Info"))

    errs_info <- param$errors(c(2L, 1L), info = TRUE)
    expect_equal(names(errs_info), c("beta", "alpha"))
    expect_true(nrow(errs_info[[1L]]) >= nrow(errs[[1L]]))

    # $list_table()
    tbls <- param$list_table(c(2L, 1L))
    expect_equal(names(tbls), c("beta", "alpha"))
    expect_true("Zones" %in% tbls[[1L]])

    # $read_table(), $read_rdd(), $read_mdd(), $report_data_dict()
    zones <- param$read_table(c(2L, 1L), "Zones")
    expect_equal(names(zones)[1:2], c("index", "case"))
    expect_equal(unique(zones$index), c(2L, 1L))
    expect_equal(unique(zones$case), c("beta", "alpha"))

    rdd <- param$read_rdd(c(2L, 1L))
    expect_s3_class(rdd, "data.table")
    expect_equal(names(rdd)[1:2], c("index", "case"))
    expect_equal(unique(rdd$index), c(2L, 1L))
    expect_equal(unique(rdd$case), c("beta", "alpha"))

    mdd <- param$read_mdd(c(2L, 1L))
    expect_s3_class(mdd, "data.table")
    expect_equal(names(mdd)[1:2], c("index", "case"))
    expect_equal(unique(mdd$index), c(2L, 1L))

    dict <- param$report_data_dict(c(2L, 1L))
    expect_equal(names(dict)[1:2], c("index", "case"))
    expect_equal(unique(dict$index), c(2L, 1L))

    # $report_data() and $tabular_data() via sql_batch_* seam
    rd <- param$report_data(c(2L, 1L), name = "Electricity:Facility")
    expect_equal(names(rd)[1:2], c("index", "case"))
    expect_equal(unique(rd$index), c(2L, 1L))
    expect_equal(unique(rd$case), c("beta", "alpha"))

    td_long <- param$tabular_data(c(2L, 1L), table_name = "Site and Source Energy")
    expect_equal(names(td_long)[1:2], c("index", "case"))
    expect_equal(unique(td_long$index), c(2L, 1L))

    td_wide <- param$tabular_data(c(2L, 1L), row_name = "Total Site Energy", wide = TRUE)
    expect_type(td_wide, "list")
    expect_equal(names(td_wide[[1L]])[1:2], c("index", "case"))
    expect_equal(td_wide[[1L]]$index, c(2L, 1L))
    expect_equal(td_wide[[1L]]$case, c("beta", "alpha"))
})

test_that("epgroup_output_errors() passes info directly to parse_err_file() with exact parity", {
    tmp_dir <- tempfile("group_err_")
    dir.create(tmp_dir, recursive = TRUE)
    tmp_dir <- normalizePath(tmp_dir, mustWork = TRUE)
    on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

    d1 <- file.path(tmp_dir, "c1")
    d2 <- file.path(tmp_dir, "c2")
    dir.create(d1)
    dir.create(d2)

    m1 <- normalizePath(file.path(d1, "c1.idf"), mustWork = FALSE)
    m2 <- normalizePath(file.path(d2, "c2.idf"), mustWork = FALSE)
    err1 <- file.path(d1, "c1.err")
    err2 <- file.path(d2, "c2.err")

    writeLines(c(
        "Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.15 10:30",
        "   ************* Testing Individual Branch Integrity",
        "   ** Warning ** First warning in case 1",
        "   **   ~~~   ** detail line",
        "   ************* EnergyPlus Completed Successfully-- 1 Warning; 0 Severe Errors;"
    ), err1)
    writeLines(c(
        "Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.15 10:30",
        "   ************* Testing Individual Branch Integrity",
        "   ************* EnergyPlus Completed Successfully-- 0 Warning; 0 Severe Errors;"
    ), err2)

    now <- Sys.time()
    jobs_dt <- data.table(
        index = 1:2,
        status = c("completed", "completed"),
        model = c(m1, m2),
        weather = rep(NA_character_, 2L),
        energyplus_exe = rep("energyplus", 2L),
        exit_status = c(0L, 0L),
        start_time = rep(now, 2L),
        end_time = rep(now, 2L),
        output_dir = normalizePath(c(d1, d2), mustWork = FALSE),
        stdout = vector("list", 2L),
        stderr = vector("list", 2L),
        result = vector("list", 2L)
    )
    priv <- new.env(parent = emptyenv())
    priv$m_model_store <- list(
        case_names = function() c("Case_1", "Case_2"),
        case_count = function() 2L,
        cases_valid = function() TRUE
    )
    priv$m_epws_path <- NULL
    priv$m_log <- new.env(parent = emptyenv())
    priv$m_log$killed <- NULL
    priv$m_log$end_time <- now
    priv$m_job <- list(jobs = jobs_dt, options = list())

    seen_info <- logical()
    orig_parse <- parse_err_file
    res_noinfo <- with_mocked_bindings(
        epgroup_output_errors(NULL, priv, which = c(2L, 1L), info = FALSE),
        parse_err_file = function(path, info = TRUE) {
            seen_info <<- c(seen_info, info)
            orig_parse(path, info = info)
        }
    )
    expect_equal(seen_info, c(FALSE, FALSE))
    expect_equal(names(res_noinfo), c("Case_2", "Case_1"))
    expect_equal(nrow(res_noinfo$Case_2), 0L)
    expect_equal(res_noinfo$Case_1, read_err(err1)[!data.table::J("Info"), on = "level"])

    res_info <- epgroup_output_errors(NULL, priv, which = c(2L, 1L), info = TRUE)
    expect_equal(names(res_info), c("Case_2", "Case_1"))
    expect_equal(res_info$Case_2, read_err(err2))
    expect_equal(res_info$Case_1, read_err(err1))
})

# vim: set fdm=marker:

test_that("stock API group jobs keep parallel worker identity", {
    fixture <- testrun__api_fixture()
    on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
    previous <- eplusr_option(num_parallel = 2L)
    on.exit(do.call(eplusr_option, previous), add = TRUE)
    group <- group_job(rep(fixture$model, 2L), fixture$weather)
    group$run(
        dir = file.path(fixture$directory, c("case-a", "case-b")),
        backend = "api",
        echo = FALSE,
        readvars = FALSE
    )
    statuses <- group$status()$job_status
    expect_true(all(statuses$status == "completed"))
    expect_identical(
        length(unique(vapply(statuses$api, "[[", integer(1L), "pid"))),
        2L
    )
})
test_that("killing an API group terminates its worker tree and preserves every case status", {
    skip_if_not_installed("ps")
    fixture <- testrun__api_fixture()
    marker <- tempfile()
    dir.create(marker)
    setup <- local({
        directory <- marker
        function(api, state) {
            api$runtime$callback_begin_new_environment(state, function(state) {
                writeLines(
                    as.character(Sys.getpid()),
                    file.path(directory, paste0(Sys.getpid(), ".ready"))
                )
                Sys.sleep(60)
            })
            writeLines(
                "started",
                file.path(directory, paste0(Sys.getpid(), ".started"))
            )
        }
    })
    old <- eplusr_option(num_parallel = 2L)
    on.exit(do.call(eplusr_option, old), add = TRUE)
    group <- group_job(rep(fixture$model, 2L), fixture$weather)
    group$run(
        dir = file.path(fixture$directory, c("kill-a", "kill-b")),
        backend = setup,
        wait = FALSE,
        echo = FALSE,
        readvars = FALSE
    )
    on.exit(group$kill(), add = TRUE)
    testrun__api_started(
        function() length(list.files(marker, pattern = "[.]started$")) == 2L,
        function() group$status()$alive
    )
    deadline <- Sys.time() + 30
    while (
        length(list.files(marker, pattern = "[.]ready$")) < 2L &&
            Sys.time() < deadline
    ) {
        Sys.sleep(0.1)
    }
    expect_length(list.files(marker, pattern = "[.]ready$"), 2L)
    handles <- lapply(
        list.files(marker, pattern = "[.]ready$", full.names = TRUE),
        function(path) {
            ps::ps_handle(as.integer(readLines(path)))
        }
    )
    expect_true(group$kill())
    status <- group$status()
    expect_true(status$terminated)
    expect_false(status$alive)
    expect_false(status$successful)
    expect_true(all(status$job_status$status == "terminated"))
    expect_true(all(
        vapply(status$job_status$api, "[[", character(1L), "stop_reason") ==
            "process_terminated"
    ))
    deadline <- Sys.time() + 10
    while (
        any(vapply(handles, ps::ps_is_running, logical(1L))) &&
            Sys.time() < deadline
    ) {
        Sys.sleep(0.1)
    }
    expect_false(any(vapply(handles, ps::ps_is_running, logical(1L))))
})

test_that("foreground API Group conditions retain every failed case before rethrow", {
    fixture <- testrun__api_fixture()
    condition <- NULL
    local_mocked_bindings(run_sim_event_loop = function(state) stop(condition))
    group <- group_job(rep(fixture$model, 2L), fixture$weather)
    for (cause in list(
        simpleError("foreground group failure"),
        structure(
            list(message = "foreground group interrupt", call = NULL),
            class = c("interrupt", "condition")
        )
    )) {
        condition <- cause
        caught <- tryCatch(
            group$run(
                dir = file.path(fixture$directory, c("failed-a", "failed-b")),
                backend = "api",
                echo = FALSE,
                readvars = FALSE
            ),
            error = identity,
            interrupt = identity
        )
        expect_identical(caught, cause)
        status <- group$status()
        expect_true(status$run_before)
        expect_false(status$successful)
        expect_identical(status$terminated, inherits(cause, "interrupt"))
        expect_equal(nrow(status$job_status), 2L)
        expect_true(all(
            vapply(status$job_status$api, "[[", character(1L), "stop_reason") ==
                if (inherits(cause, "interrupt")) {
                    "interrupt"
                } else {
                    "pipeline_error"
                }
        ))
    }
})


test_that("CLI group cancellation failures retain their previous status", {
    private <- new.env(parent = emptyenv())
    private$m_job <- testrun__denied_process()
    private$m_log <- list()
    expect_false(epgroup_kill(NULL, private))
    expect_false(isTRUE(private$m_log$killed))
})

test_that("stopped API group jobs print STOPPED and allow partial output reads with warning", {
    fixture <- testrun__api_fixture()
    on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
    stop_early <- function(api, state) {
        api$runtime$callback_end_zone_timestep_after_zone_reporting(
            state,
            function(state) {
                if (
                    api$exchange$kind_of_sim(state) == 3L &&
                        !api$exchange$warmup_flag(state)
                ) {
                    api$runtime$stop_simulation(state)
                }
            }
        )
    }
    group <- group_job(fixture$model, fixture$weather)
    group$run(
        dir = file.path(fixture$directory, "stopped-group"),
        backend = stop_early,
        echo = FALSE,
        readvars = FALSE
    )
    status <- group$status()
    expect_identical(status$job_status$status, "stopped")
    printed <- paste(capture.output(group$print()), collapse = "\n")
    expect_match(printed, "<-- STOPPED")
    expect_no_match(printed, "<-- FAILED")
    expect_warning(
        errs <- group$errors(),
        class = "eplusr_warning_job_stopped"
    )
    expect_length(errs, 1L)
})

test_that("EplusGroupJob$run() supports output profiles", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) skip("Latest EnergyPlus is not installed.")

    root <- tempfile("eplusr-group-output-profile-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    idf_path <- file.path(root, "1ZoneUncontrolled.idf")
    file.copy(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), idf_path)

    grp <- group_job(idf_path, NULL)
    expect_error(grp$run(dir = root, echo = FALSE, output = "bogus"), class = "eplusr_error_invalid_output_profile")

    out_dir <- file.path(root, "run")
    grp$run(dir = out_dir, echo = FALSE, output = "bare")
    expect_true(grp$status()$successful)
    expect_identical(
        sort(list.files(file.path(out_dir, "1ZoneUncontrolled"))),
        sort(c("1ZoneUncontrolled.idf", "1ZoneUncontrolled.sql", "1ZoneUncontrolled.err"))
    )

    # Re-running minimal -> csv in the same dir rejects stale .sql (sync and background)
    dir_stale <- file.path(root, "same_dir_stale")
    grp$run(dir = dir_stale, echo = FALSE, output = "minimal")
    expect_gt(nrow(grp$report_data()), 0L)
    grp$run(dir = dir_stale, echo = FALSE, output = "csv")
    expect_true(file.exists(file.path(dir_stale, "1ZoneUncontrolled", "1ZoneUncontrolled.sql")))
    expect_error(grp$report_data(), "Path does not exist")
    expect_error(grp$read_rdd(), "Path does not exist")
    expect_error(grp$errors(), "Path does not exist")

    if (eplus_bg_has_output()) {
        grp$run(dir = dir_stale, wait = FALSE, echo = FALSE, output = "csv")
        while (grp$status()$alive) Sys.sleep(0.1)
        expect_true(grp$status()$successful)
        expect_error(grp$report_data(), "Path does not exist")
    }

    # Shared-directory base.idf + base_hourly.idf succeeds under "default"
    # (no false-positive collision on unused base_hourly.json), while explicit
    # output = "json" rejects the overlap upfront and invalidates prior state
    dir_shared <- file.path(root, "shared_default_and_json")
    dir.create(dir_shared)
    m_base <- file.path(root, "base.idf")
    m_hourly <- file.path(root, "base_hourly.idf")
    file.copy(idf_path, m_base)
    file.copy(idf_path, m_hourly)
    grp_shared <- group_job(c(m_base, m_hourly), NULL)
    old_par <- eplusr_option("num_parallel")
    on.exit(eplusr_option(num_parallel = old_par), add = TRUE)
    eplusr_option(num_parallel = 1L)
    grp_shared$run(dir = dir_shared, separate = FALSE, echo = FALSE, output = "default")
    eplusr_option(num_parallel = old_par)
    expect_true(grp_shared$status()$successful)
    expect_gt(nrow(grp_shared$report_data()), 0L)
    expect_true(all(c("base.err", "base_hourly.err") %in% list.files(dir_shared)))
    expect_error(
        grp_shared$run(dir = dir_shared, separate = FALSE, echo = FALSE, output = "json"),
        class = "eplusr_error_output_file_collision"
    )
    expect_false(grp_shared$status()$successful)
    expect_error(grp_shared$report_data(), class = "eplusr_error_job_error")

    # Shared-directory copy_external = TRUE rejects distinct resources sharing a basename
    dir_res1 <- file.path(root, "res_src1")
    dir_res2 <- file.path(root, "res_src2")
    dir_res_out <- file.path(root, "res_shared_out")
    dir.create(dir_res1)
    dir.create(dir_res2)
    dir.create(dir_res_out)
    sched1 <- file.path(dir_res1, "sched.csv")
    sched2 <- file.path(dir_res2, "sched.csv")
    writeLines(c("Val", rep("0.1", 8760L)), sched1)
    writeLines(c("Val", rep("0.2", 8760L)), sched2)
    idf_r1 <- read_idf(idf_path)
    idf_r1$add(
        Schedule_File = list(
            Name = "SchedOne",
            File_Name = sched1,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    idf_r2 <- read_idf(idf_path)
    idf_r2$add(
        Schedule_File = list(
            Name = "SchedTwo",
            File_Name = sched2,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    m_r1 <- file.path(dir_res1, "m1.idf")
    m_r2 <- file.path(dir_res2, "m2.idf")
    idf_r1$save(m_r1, overwrite = TRUE, copy_external = FALSE)
    idf_r2$save(m_r2, overwrite = TRUE, copy_external = FALSE)
    grp_res <- group_job(c(m_r1, m_r2), NULL)
    expect_error(
        grp_res$run(
            dir = dir_res_out,
            separate = FALSE,
            copy_external = TRUE,
            echo = FALSE,
            output = "bare"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(list.files(dir_res_out), character())

    # Duplicate model destinations in shared dir abort before writing models or resources
    dir_dup_out <- file.path(root, "dup_model_out")
    dir.create(dir_dup_out)
    writeLines("! preserve preexisting case.idf", file.path(dir_dup_out, "case.idf"))
    m_dup1 <- file.path(dir_res1, "case.idf")
    m_dup2 <- file.path(dir_res2, "case.idf")
    idf_r1$save(m_dup1, overwrite = TRUE, copy_external = FALSE)
    idf_r2$save(m_dup2, overwrite = TRUE, copy_external = FALSE)
    expect_error(
        group_job(c(m_dup1, m_dup2), NULL)$run(
            dir = dir_dup_out, separate = FALSE, copy_external = TRUE, echo = FALSE, output = "bare"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(file.path(dir_dup_out, "case.idf")), "! preserve preexisting case.idf")
    expect_false(file.exists(file.path(dir_dup_out, "sched.csv")))

    # Shared-directory copy_external = TRUE succeeds when cases reference the same schedule
    idf_r2$Schedule_File$SchedTwo$File_Name <- sched1
    idf_r2$save(m_r2, overwrite = TRUE, copy_external = FALSE)
    grp_res_ok <- group_job(c(m_r1, m_r2), NULL)
    grp_res_ok$run(dir = dir_res_out, separate = FALSE, copy_external = TRUE, echo = FALSE, output = "bare")
    expect_true(grp_res_ok$status()$successful)
    expect_true(all(c("m1.sql", "m2.sql", "sched.csv") %in% list.files(dir_res_out)))
    m_res_ok <- file.path(dir_res_out, "grp_ok.json")
    save_job(grp_res_ok, m_res_ok)
    expect_true(read_job(m_res_ok, validate = TRUE, verify = "error")$status()$successful)

    # Later case collision preserves earlier finalized case inventories and saves cleanly
    dir_part <- file.path(root, "partial_fail")
    dir.create(file.path(dir_part, "second"), recursive = TRUE)
    m_p1 <- file.path(root, "first.idf")
    file.copy(idf_path, m_p1)
    prot_p2 <- file.path(dir_part, "second", "second.csv")
    writeLines(c("Val", rep("1", 8760L)), prot_p2)
    idf_p2 <- read_idf(idf_path)
    idf_p2$add(Schedule_File = list(Name = "Prot2", File_Name = prot_p2, Column_Number = 1L, Rows_to_Skip_at_Top = 1L))
    m_p2 <- file.path(root, "second.idf")
    idf_p2$save(m_p2, overwrite = TRUE, copy_external = FALSE)
    grp_part <- group_job(c(m_p1, m_p2), NULL)
    eplusr_option(num_parallel = 1L)
    expect_error(
        grp_part$run(dir = dir_part, separate = TRUE, echo = FALSE, output = c("sql", "csv")),
        class = "eplusr_error_output_file_collision"
    )
    eplusr_option(num_parallel = old_par)
    expect_identical(grp_part$status()$job_status$status, c("completed", "failed"))
    expect_true(all(c("first.sql", "first.csv") %in% grp_part$list_files(1L, simplify = TRUE)[[1L]]))
    expect_warning(
        expect_length(grp_part$list_files(2L, simplify = TRUE)[[1L]], 0L),
        "Some of jobs failed to complete"
    )
    m_part <- file.path(dir_part, "grp_part.json")
    save_job(grp_part, m_part)
    expect_identical(
        read_job(m_part, validate = TRUE, verify = "error")$status()$job_status$status,
        c("completed", "failed")
    )
})
