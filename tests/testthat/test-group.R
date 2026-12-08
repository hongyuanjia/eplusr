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
    expect_equal(names(status$job_status),
        c("index", "status", "idf", "epw", "version", "exit_status", "start_time", "end_time",
          "output_dir", "energyplus", "stdout", "stderr"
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
    expect_equal(nrow(files), 57L)

    expect_s3_class(files <- grp$list_files(1, simplify = FALSE, full = TRUE), "data.table")
    expect_equal(names(files), c("index", "type", "file"))
    expect_equal(nrow(files), 57L)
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

# vim: set fdm=marker:
