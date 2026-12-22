test_that("Group methods", {
    skip_on_cran()
    skip_if_not_integration()

    eplusr_option(verbose_info = FALSE)

    path_idfs <- path_eplus_example(
        LATEST_EPLUS_VER,
        c("1ZoneEvapCooler.idf", "1ZoneParameterAspect.idf")
    )
    path_epws <- path_eplus_weather(
        LATEST_EPLUS_VER,
        c(
            "USA_CO_Golden-NREL.724666_TMY3.epw",
            "USA_FL_Tampa.Intl.AP.722110_TMY3.epw"
        )
    )

    expect_error(
        group_job(empty_idf(LATEST_EPLUS_VER)),
        "local",
        class = "eplusr_error"
    )
    # can stop if input model is not saved after modification
    expect_error(
        group_job(
            list(
                {
                    idf <- read_idf(path_idfs[[1]])
                    idf$RunPeriod <- NULL
                    idf
                },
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
    expect_equal(
        grp$status(),
        list(
            run_before = FALSE,
            alive = FALSE,
            terminated = NA,
            successful = NA,
            changed_after = NA,
            job_status = data.table(
                index = 1:2,
                status = "idle",
                idf = path_idfs,
                epw = NA_character_
            )
        )
    )

    # Run and Status {{{
    # can run in the same folder
    expect_equal(
        {
            grp$run(dir = file.path(tempdir(), "test"), separate = FALSE)
            basename(grp$status()$job_status$output_dir)
        },
        rep("test", 2L)
    )
    # can run in different folders
    expect_equal(
        {
            grp$run(
                dir = file.path(tempdir(), "test"),
                separate = TRUE,
                echo = FALSE
            )
            status <- grp$status()
            basename(status$job_status$output_dir)
        },
        tools::file_path_sans_ext(basename(path_idfs))
    )

    # Reuse the final real run for status and output getters instead of running
    # the same two-model group a third time.
    expect_equal(
        names(status),
        c(
            "run_before",
            "alive",
            "terminated",
            "successful",
            "changed_after",
            "job_status"
        )
    )
    expect_equal(
        status[c(
            "run_before",
            "alive",
            "terminated",
            "successful",
            "changed_after"
        )],
        list(
            run_before = TRUE,
            alive = FALSE,
            terminated = FALSE,
            successful = FALSE,
            changed_after = FALSE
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
    expect_equal(
        nrow(grp$tabular_data(
            1,
            report_name = c(
                "AnnualBuildingUtilityPerformanceSummary",
                "Initialization Summary"
            )
        )),
        829L
    )
    expect_equal(
        nrow(grp$tabular_data(1, table_name = "Site and Source Energy")),
        12
    )
    expect_equal(nrow(grp$tabular_data(1, column_name = "Total Energy")), 4)
    expect_equal(nrow(grp$tabular_data(1, row_name = "Total Site Energy")), 3)
    expect_equal(nrow(grp$tabular_data(1)), 4768)
    expect_equal(
        nrow(grp$tabular_data(
            1,
            report_name = c(
                "AnnualBuildingUtilityPerformanceSummary",
                "Initialization Summary"
            )
        )),
        829L
    )
    expect_equal(
        nrow(grp$tabular_data(
            "1zoneevapcooler",
            table_name = "Site and Source Energy"
        )),
        12
    )
    expect_equal(
        nrow(grp$tabular_data("1zoneevapcooler", column_name = "Total Energy")),
        4
    )
    expect_equal(
        nrow(grp$tabular_data(
            "1zoneevapcooler",
            row_name = "Total Site Energy"
        )),
        3
    )
    # can convert to wide table
    expect_silent(
        tab <- grp$tabular_data(
            "1zoneevapcooler",
            row_name = "Total Site Energy",
            wide = TRUE
        )
    )
    expect_equal(
        names(tab),
        "AnnualBuildingUtilityPerformanceSummary.Entire Facility.Site and Source Energy"
    )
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
    expect_equal(
        nrow(grp$report_data(
            1,
            name = c("Electricity:Facility", "Electricity:HVAC")
        )),
        8
    )
    expect_equal(
        lubridate::tz(grp$report_data(1, tz = "Asia/Shanghai")$datetime),
        "Asia/Shanghai"
    )
    expect_equal(
        names(grp$report_data(1, all = TRUE)),
        c(
            "index",
            "case",
            "datetime",
            "month",
            "day",
            "hour",
            "minute",
            "dst",
            "interval",
            "simulation_days",
            "day_type",
            "environment_name",
            "environment_period_index",
            "is_meter",
            "type",
            "index_group",
            "timestep_type",
            "key_value",
            "name",
            "reporting_frequency",
            "schedule_name",
            "units",
            "value"
        )
    )

    expect_equal(
        nrow(grp$report_data(
            1,
            period = seq(
                lubridate::ymd_hms("2019-12-21 1:0:0"),
                lubridate::ymd_hms("2019-12-22 0:0:0"),
                "1 hour"
            )
        )),
        437
    )
    expect_equal(nrow(grp$report_data(1, month = 12)), 460)
    expect_equal(nrow(grp$report_data(1, month = 12, hour = 1)), 19)
    expect_equal(nrow(grp$report_data(1, minute = 0)), 920)
    # See https://github.com/NREL/EnergyPlus/issues/8367
    expect_equal(nrow(grp$report_data(1, interval = 60)), 920)
    expect_equal(nrow(grp$report_data(1, simulation_days = 1)), 920)
    expect_equal(nrow(grp$report_data(1, day_type = "WinterDesignDay")), 460)
    expect_equal(
        nrow(grp$report_data(
            1,
            environment_name = "DENVER CENTENNIAL ANN HTG 99.6% CONDNS DB"
        )),
        460
    )
    # }}}

    # S3 {{{
    expect_output(grp$print())
    expect_true(grp == grp)
    expect_false(grp != grp)
    # }}}

    skip_on_os("mac")
    # Locate Output {{{
    expect_error(grp$locate_output(suffix = ".sql"))
    expect_equal(
        grp$locate_output(1, suffix = ".sql"),
        normalizePath(file.path(
            tempdir(),
            "test",
            tools::file_path_sans_ext(basename(path_idfs[1])),
            paste0(tools::file_path_sans_ext(basename(path_idfs[1])), ".sql")
        ))
    )
    # }}}

    # List files {{{
    expect_type(files <- grp$list_files(1, simplify = TRUE), "list")
    expect_equal(length(files), 1L)
    expect_equal(length(files[[1]]), 21L)

    expect_type(
        files <- grp$list_files(1, simplify = TRUE, full = TRUE),
        "list"
    )
    expect_equal(length(files), 1L)
    expect_equal(
        normalizePath(dirname(files[[1]])),
        rep(grp$output_dir(1), 21L)
    )

    expect_s3_class(files <- grp$list_files(1, simplify = FALSE), "data.table")
    expect_equal(names(files), c("index", "type", "file"))
    expect_equal(nrow(files), 59L)

    expect_s3_class(
        files <- grp$list_files(1, simplify = FALSE, full = TRUE),
        "data.table"
    )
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
    idf$add(
        Schedule_File = list(
            name = "GrpExtSched",
            schedule_type_limits_name = "Fraction",
            file_name = normalizePath(csv_path),
            column_number = 1L,
            rows_to_skip_at_top = 1L
        )
    )
    idf$save(idf_path, overwrite = TRUE, copy_external = FALSE)

    epw_1 <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )
    epw_2 <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CO_Golden-NREL.724666_TMY3.epw"
    )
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
        exp_csv <- normalizePath(file.path(
            dirname(out_paths[[k]]),
            basename(csv_path)
        ))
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
    mock_proc <- structure(
        list(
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
        ),
        class = "process"
    )
    priv$m_job <- mock_proc

    expect_true(grp$kill())
    expect_true(killed_tree)
    expect_false(killed_plain)
    expect_true(isTRUE(priv$m_log$killed))
    expect_false(dir.exists(eptemp_1))
    expect_false(dir.exists(eptemp_2))
    expect_true(dir.exists(keep_dir))
})

test_that("Multi-case ParametricJob output methods preserve exact schemas and which ordering", {
    skip_on_cran()
    skip_if_not_integration()

    eplusr_option(verbose_info = FALSE)

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path, NULL)
    param$apply_measure(
        function(idf, num) idf,
        num = 1:2,
        .names = c("alpha", "beta")
    )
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

    td_long <- param$tabular_data(
        c(2L, 1L),
        table_name = "Site and Source Energy"
    )
    expect_equal(names(td_long)[1:2], c("index", "case"))
    expect_equal(unique(td_long$index), c(2L, 1L))

    td_wide <- param$tabular_data(
        c(2L, 1L),
        row_name = "Total Site Energy",
        wide = TRUE
    )
    expect_type(td_wide, "list")
    expect_equal(names(td_wide[[1L]])[1:2], c("index", "case"))
    expect_equal(td_wide[[1L]]$index, c(2L, 1L))
    expect_equal(td_wide[[1L]]$case, c("beta", "alpha"))
})

# vim: set fdm=marker:

test_that("stock API group jobs keep parallel worker identity", {
    skip_on_cran()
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
    skip_on_cran()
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
    skip_on_cran()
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
    skip_on_cran()
    private <- new.env(parent = emptyenv())
    private$m_job <- testrun__denied_process()
    private$m_log <- list()
    expect_false(epgroup_kill(NULL, private))
    expect_false(isTRUE(private$m_log$killed))
})

test_that("stopped API group jobs print STOPPED and allow partial output reads with warning", {
    skip_on_cran()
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
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-group-output-profile-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    idf_path <- file.path(root, "1ZoneUncontrolled.idf")
    file.copy(
        path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"),
        idf_path
    )

    grp <- group_job(idf_path, NULL)
    expect_error(
        grp$run(dir = root, echo = FALSE, output = "bogus"),
        class = "eplusr_error_invalid_output_profile"
    )

    out_dir <- file.path(root, "run")
    grp$run(dir = out_dir, echo = FALSE, output = "bare")
    expect_true(grp$status()$successful)
    expect_identical(
        sort(list.files(file.path(out_dir, "1ZoneUncontrolled"))),
        sort(c(
            "1ZoneUncontrolled.idf",
            "1ZoneUncontrolled.sql",
            "1ZoneUncontrolled.err"
        ))
    )

    # Re-running minimal -> csv in the same dir rejects stale .sql (sync and background)
    dir_stale <- file.path(root, "same_dir_stale")
    grp$run(dir = dir_stale, echo = FALSE, output = "minimal")
    expect_gt(nrow(grp$report_data()), 0L)
    grp$run(dir = dir_stale, echo = FALSE, output = "csv")
    expect_true(file.exists(file.path(
        dir_stale,
        "1ZoneUncontrolled",
        "1ZoneUncontrolled.sql"
    )))
    expect_error(grp$report_data(), "Path does not exist")
    expect_error(grp$read_rdd(), "Path does not exist")
    expect_error(grp$errors(), "Path does not exist")

    if (eplus_bg_has_formal("energyplus", "output")) {
        grp$run(dir = dir_stale, wait = FALSE, echo = FALSE, output = "csv")
        while (grp$status()$alive) {
            Sys.sleep(0.1)
        }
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
    grp_shared$run(
        dir = dir_shared,
        separate = FALSE,
        echo = FALSE,
        output = "default"
    )
    eplusr_option(num_parallel = old_par)
    expect_true(grp_shared$status()$successful)
    expect_gt(nrow(grp_shared$report_data()), 0L)
    expect_true(all(
        c("base.err", "base_hourly.err") %in% list.files(dir_shared)
    ))
    expect_error(
        grp_shared$run(
            dir = dir_shared,
            separate = FALSE,
            echo = FALSE,
            output = "json"
        ),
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
    writeLines(
        "! preserve preexisting case.idf",
        file.path(dir_dup_out, "case.idf")
    )
    m_dup1 <- file.path(dir_res1, "case.idf")
    m_dup2 <- file.path(dir_res2, "case.idf")
    idf_r1$save(m_dup1, overwrite = TRUE, copy_external = FALSE)
    idf_r2$save(m_dup2, overwrite = TRUE, copy_external = FALSE)
    expect_error(
        group_job(c(m_dup1, m_dup2), NULL)$run(
            dir = dir_dup_out,
            separate = FALSE,
            copy_external = TRUE,
            echo = FALSE,
            output = "bare"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(
        readLines(file.path(dir_dup_out, "case.idf")),
        "! preserve preexisting case.idf"
    )
    expect_false(file.exists(file.path(dir_dup_out, "sched.csv")))

    # Shared-directory copy_external = TRUE succeeds when cases reference the same schedule
    idf_r2$Schedule_File$SchedTwo$File_Name <- sched1
    idf_r2$save(m_r2, overwrite = TRUE, copy_external = FALSE)
    grp_res_ok <- group_job(c(m_r1, m_r2), NULL)
    grp_res_ok$run(
        dir = dir_res_out,
        separate = FALSE,
        copy_external = TRUE,
        echo = FALSE,
        output = "bare"
    )
    expect_true(grp_res_ok$status()$successful)
    expect_true(all(
        c("m1.sql", "m2.sql", "sched.csv") %in% list.files(dir_res_out)
    ))
    m_res_ok <- file.path(dir_res_out, "grp_ok.json")
    save_job(grp_res_ok, m_res_ok)
    expect_true(
        read_job(
            m_res_ok,
            validate = TRUE,
            verify = "error"
        )$status()$successful
    )

    # Later case collision preserves earlier finalized case inventories and saves cleanly
    dir_part <- file.path(root, "partial_fail")
    dir.create(file.path(dir_part, "second"), recursive = TRUE)
    m_p1 <- file.path(root, "first.idf")
    file.copy(idf_path, m_p1)
    prot_p2 <- file.path(dir_part, "second", "second.csv")
    writeLines(c("Val", rep("1", 8760L)), prot_p2)
    idf_p2 <- read_idf(idf_path)
    idf_p2$add(
        Schedule_File = list(
            Name = "Prot2",
            File_Name = prot_p2,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    m_p2 <- file.path(root, "second.idf")
    idf_p2$save(m_p2, overwrite = TRUE, copy_external = FALSE)
    grp_part <- group_job(c(m_p1, m_p2), NULL)
    eplusr_option(num_parallel = 1L)
    expect_error(
        grp_part$run(
            dir = dir_part,
            separate = TRUE,
            echo = FALSE,
            output = c("sql", "csv")
        ),
        class = "eplusr_error_output_file_collision"
    )
    eplusr_option(num_parallel = old_par)
    expect_identical(
        grp_part$status()$job_status$status,
        c("completed", "failed")
    )
    expect_true(all(
        c("first.sql", "first.csv") %in%
            grp_part$list_files(1L, simplify = TRUE)[[1L]]
    ))
    expect_warning(
        expect_length(grp_part$list_files(2L, simplify = TRUE)[[1L]], 0L),
        "Some of jobs failed to complete"
    )
    m_part <- file.path(dir_part, "grp_part.json")
    save_job(grp_part, m_part)
    expect_identical(
        read_job(
            m_part,
            validate = TRUE,
            verify = "error"
        )$status()$job_status$status,
        c("completed", "failed")
    )
})

test_that("EplusGroupJob$run(wait = FALSE) forwards env from orchestrator to child API workers", {
    skip_on_cran()
    fixture <- testrun__api_fixture()
    on.exit(
        unlink(fixture$directory, recursive = TRUE, expand = FALSE),
        add = TRUE
    )

    old_drop <- Sys.getenv("EPLUSR_TEST_GRP_DROP", unset = NA_character_)
    on.exit(
        if (is.na(old_drop)) {
            Sys.unsetenv("EPLUSR_TEST_GRP_DROP")
        } else {
            Sys.setenv(EPLUSR_TEST_GRP_DROP = old_drop)
        },
        add = TRUE
    )
    Sys.setenv(EPLUSR_TEST_GRP_DROP = "present")

    rec <- file.path(fixture$directory, "grp-api-env.rds")
    setup <- local({
        out_file <- rec
        function(api, state) {
            saveRDS(
                list(
                    omp = Sys.getenv("OMP_NUM_THREADS", unset = NA_character_),
                    drop = Sys.getenv(
                        "EPLUSR_TEST_GRP_DROP",
                        unset = NA_character_
                    ),
                    browser = Sys.getenv("R_BROWSER", unset = NA_character_)
                ),
                out_file
            )
        }
    })

    grp <- group_job(fixture$model, fixture$weather)
    grp$run(
        dir = file.path(fixture$directory, "grp_api"),
        wait = FALSE,
        echo = FALSE,
        readvars = FALSE,
        backend = setup,
        output = "bare",
        env = c(
            OMP_NUM_THREADS = "1",
            EPLUSR_TEST_GRP_DROP = NA_character_,
            R_BROWSER = "grp_custom"
        )
    )
    on.exit(if (grp$status()$alive) grp$kill(), add = TRUE)
    deadline <- Sys.time() + 180
    while (grp$status()$alive && Sys.time() < deadline) {
        Sys.sleep(0.1)
    }
    expect_false(grp$status()$alive)
    expect_true(grp$status()$successful)
    got <- readRDS(rec)
    expect_identical(got$omp, "1")
    expect_identical(got$drop, NA_character_)
    expect_identical(got$browser, "grp_custom")
})

test_that("EplusGroupJob$run() supports on_finish streaming extraction, pruning, resync, wait = FALSE, and error isolation", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-group-on-finish-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf_src <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    m1 <- file.path(root, "m1.idf")
    m2 <- file.path(root, "m2.idf")
    file.copy(idf_src, m1)
    file.copy(idf_src, m2)

    # 1. separate = TRUE: extract from sqlite and unlink(case$files$sqlite),
    # then verify $list_files(), $locate_output(), $report_data(), and save_job()/read_job()
    dir_sep <- file.path(root, "sep")
    extracted <- list()
    grp <- group_job(c(m1, m2), NULL)
    grp$run(
        dir = dir_sep,
        separate = TRUE,
        echo = FALSE,
        on_finish = function(case) {
            sql <- eplus_sql(case$files$sqlite)
            extracted[[case$name]] <<- nrow(sql$report_data())
            unlink(case$files$sqlite, expand = FALSE)
        }
    )

    st <- grp$status()
    expect_true(st$successful)
    expect_identical(tail(names(st$job_status), 1L), "callback_error")
    expect_identical(
        st$job_status$callback_error,
        c(NA_character_, NA_character_)
    )
    expect_gt(extracted[["m1"]], 0L)
    expect_gt(extracted[["m2"]], 0L)

    # Resynced inventory no longer lists pruned sqlite files
    files_tbl <- grp$list_files(simplify = FALSE)
    expect_true(all(is.na(files_tbl[type == "sqlite", file])))
    expect_false(any(grepl("\\.sql$", unlist(grp$list_files(simplify = TRUE)))))
    expect_error(
        grp$locate_output(1L, ".sql", strict = TRUE),
        "Path does not exist"
    )
    expect_identical(
        basename(grp$locate_output(1L, ".sql", strict = FALSE)),
        "m1.sql"
    )
    expect_error(grp$report_data(1L), "Path does not exist")
    # Remaining outputs (e.g. .err) remain accessible
    expect_s3_class(grp$errors(1L)[[1L]], "ErrFile")

    # save_job() / read_job(verify = "error") succeeds with pruned outputs
    manifest <- file.path(root, "grp_pruned.json")
    save_job(grp, manifest)
    restored <- read_job(manifest, validate = TRUE, verify = "error")
    expect_true(restored$status()$successful)

    # 2. separate = FALSE: unlink(unlist(case$files)) never deletes inputs or sibling outputs
    dir_shared <- file.path(root, "shared")
    grp_sh <- group_job(c(m1, m2), NULL)
    grp_sh$run(
        dir = dir_shared,
        separate = FALSE,
        echo = FALSE,
        on_finish = function(case) {
            if (identical(case$name, "m1")) {
                unlink(unlist(case$files), expand = FALSE)
            }
        }
    )
    expect_true(grp_sh$status()$successful)
    expect_true(file.exists(file.path(dir_shared, "m1.idf")))
    expect_true(file.exists(file.path(dir_shared, "m2.idf")))
    expect_false(file.exists(file.path(dir_shared, "m1.sql")))
    expect_true(file.exists(file.path(dir_shared, "m2.sql")))
    expect_gt(nrow(grp_sh$report_data(2L)), 0L)

    # 3. Callback error isolation: case 1 fails callback, case 2 succeeds,
    # status()$successful is FALSE, outputs stay preserved & readable
    dir_err <- file.path(root, "cb_err")
    grp_err <- group_job(c(m1, m2), NULL)
    expect_warning(
        grp_err$run(
            dir = dir_err,
            separate = TRUE,
            echo = FALSE,
            on_finish = function(case) {
                if (case$index == 1L) stop("extract failed on case 1")
            }
        ),
        regexp = "extract failed on case 1",
        class = "eplusr_warning_on_finish_error"
    )
    st_err <- grp_err$status()
    expect_false(st_err$successful)
    expect_identical(st_err$job_status$status, c("completed", "completed"))
    expect_identical(st_err$job_status$exit_status, c(0L, 0L))
    expect_identical(
        st_err$job_status$callback_error,
        c("extract failed on case 1", NA_character_)
    )
    expect_gt(nrow(grp_err$report_data(which = 1L)), 0L)
    expect_s3_class(grp_err$errors(which = 1L)[[1L]], "ErrFile")

    # 4. wait = FALSE upfront closure check and background streaming execution
    con <- textConnection("x")
    on.exit(close(con), add = TRUE)
    expect_error(
        grp$run(
            dir = file.path(root, "bg_bad"),
            wait = FALSE,
            echo = FALSE,
            on_finish = local({
                c_ref <- con
                function(case) readLines(c_ref)
            })
        ),
        regexp = "on_finish",
        class = "eplusr_error_on_finish"
    )

    if (eplus_bg_has_formal("run_multi", "on_finish")) {
        dir_bg <- file.path(root, "bg_ok")
        summary_dir <- file.path(root, "bg_summaries")
        dir.create(summary_dir, recursive = TRUE)
        grp_bg <- group_job(c(m1, m2), NULL)
        grp_bg$run(
            dir = dir_bg,
            separate = TRUE,
            wait = FALSE,
            echo = FALSE,
            on_finish = local({
                out_root <- summary_dir
                function(case) {
                    n_rows <- nrow(eplusr::eplus_sql(
                        case$files$sqlite
                    )$report_data())
                    writeLines(
                        as.character(n_rows),
                        file.path(out_root, paste0(case$name, ".txt"))
                    )
                    unlink(case$files$sqlite, expand = FALSE)
                }
            })
        )
        on.exit(if (grp_bg$status()$alive) grp_bg$kill(), add = TRUE)
        deadline <- Sys.time() + 120
        while (grp_bg$status()$alive && Sys.time() < deadline) {
            Sys.sleep(0.2)
        }
        expect_false(grp_bg$status()$alive)
        expect_true(grp_bg$status()$successful)
        expect_true(all(file.exists(file.path(
            summary_dir,
            c("m1.txt", "m2.txt")
        ))))
        expect_gt(
            as.integer(readLines(file.path(summary_dir, "m1.txt"))[[1L]]),
            0L
        )
        expect_false(any(grepl(
            "\\.sql$",
            unlist(grp_bg$list_files(simplify = TRUE))
        )))

        # Background callback error surfaces once on collection and $print() labels CALLBACK FAILED
        dir_bg_err <- file.path(root, "bg_cb_err")
        grp_bg_err <- group_job(c(m1, m2), NULL)
        grp_bg_err$run(
            dir = dir_bg_err,
            separate = TRUE,
            wait = FALSE,
            echo = FALSE,
            output = "bare",
            on_finish = function(case) {
                if (case$index == 2L) {
                    stop("background extraction failed")
                }
            }
        )
        on.exit(if (grp_bg_err$status()$alive) grp_bg_err$kill(), add = TRUE)
        bg_err_warn <- character()
        deadline <- Sys.time() + 120
        repeat {
            st_poll <- withCallingHandlers(
                grp_bg_err$status(),
                eplusr_warning_on_finish_error = function(w) {
                    bg_err_warn <<- c(bg_err_warn, conditionMessage(w))
                    invokeRestart("muffleWarning")
                }
            )
            if (!st_poll$alive || Sys.time() >= deadline) {
                break
            }
            Sys.sleep(0.2)
        }
        expect_false(st_poll$alive)
        expect_false(st_poll$successful)
        expect_length(bg_err_warn, 1L)
        expect_match(
            bg_err_warn[[1L]],
            "background extraction failed",
            fixed = TRUE
        )
        # Subsequent status checks do not re-emit the collection warning
        expect_silent(st_again <- grp_bg_err$status())
        expect_identical(
            st_again$job_status$callback_error,
            c(NA_character_, "background extraction failed")
        )
        printed_err <- paste(
            testthat::capture_output_lines(grp_bg_err$print()),
            collapse = "\n"
        )
        expect_match(printed_err, "CALLBACK FAILED", fixed = TRUE)
        expect_match(printed_err, "SUCCEEDED", fixed = TRUE)
    }
})

test_that("EplusGroupJob$run() materialization is content-idempotent and preserves symlink guards", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    eplusr_option(verbose_info = FALSE)

    root <- tempfile("eplusr-group-idempotent-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    src_base <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    m1 <- file.path(root, "case_a.idf")
    m2 <- file.path(root, "case_b.idf")
    idf_a <- read_idf(src_base)
    idf_a$Building$North_Axis <- 10
    idf_a$save(m1, overwrite = TRUE, copy_external = FALSE)
    idf_b <- read_idf(src_base)
    idf_b$Building$North_Axis <- 20
    idf_b$save(m2, overwrite = TRUE, copy_external = FALSE)

    old_time <- as.POSIXct(trunc(Sys.time() - 3600, "secs"))

    # 1. separate = TRUE: unchanged models preserve mtime; modified model overwrites
    out_sep <- file.path(root, "out_sep")
    grp <- group_job(c(m1, m2), NULL)
    grp$run(dir = out_sep, separate = TRUE, echo = FALSE, output = "bare")
    expect_true(grp$status()$successful)

    sep_idfs <- grp$status()$job_status$idf
    expect_true(all(file.exists(sep_idfs)))
    expect_true(all(Sys.setFileTime(sep_idfs, old_time)))
    expect_equal(
        as.numeric(file.mtime(sep_idfs)),
        rep(as.numeric(old_time), 2L)
    )

    grp$run(dir = out_sep, separate = TRUE, echo = FALSE, output = "bare")
    expect_true(grp$status()$successful)
    expect_equal(
        as.numeric(file.mtime(sep_idfs)),
        rep(as.numeric(old_time), 2L)
    )

    # Same-length numeric edit ("10" -> "45") ensures MD5 check catches equal-size change
    idf_a$Building$North_Axis <- 45
    idf_a$save(m1, overwrite = TRUE, copy_external = FALSE)
    grp_mod <- group_job(c(m1, m2), NULL)
    grp_mod$run(dir = out_sep, separate = TRUE, echo = FALSE, output = "bare")
    expect_true(grp_mod$status()$successful)
    expect_equal(read_idf(sep_idfs[[1L]])$Building$North_Axis, 45)
    expect_gt(as.numeric(file.mtime(sep_idfs[[1L]])), as.numeric(old_time))
    expect_equal(as.numeric(file.mtime(sep_idfs[[2L]])), as.numeric(old_time))

    # 2. separate = FALSE: unchanged models preserve mtime; modified model overwrites
    out_flat <- file.path(root, "out_flat")
    grp_flat <- group_job(c(m1, m2), NULL)
    grp_flat$run(
        dir = out_flat,
        separate = FALSE,
        echo = FALSE,
        output = "bare"
    )
    expect_true(grp_flat$status()$successful)

    flat_idfs <- grp_flat$status()$job_status$idf
    expect_true(all(Sys.setFileTime(flat_idfs, old_time)))

    grp_flat$run(
        dir = out_flat,
        separate = FALSE,
        echo = FALSE,
        output = "bare"
    )
    expect_true(grp_flat$status()$successful)
    expect_equal(
        as.numeric(file.mtime(flat_idfs)),
        rep(as.numeric(old_time), 2L)
    )

    idf_b$Building$North_Axis <- 60
    idf_b$save(m2, overwrite = TRUE, copy_external = FALSE)
    grp_flat_mod <- group_job(c(m1, m2), NULL)
    grp_flat_mod$run(
        dir = out_flat,
        separate = FALSE,
        echo = FALSE,
        output = "bare"
    )
    expect_true(grp_flat_mod$status()$successful)
    expect_equal(as.numeric(file.mtime(flat_idfs[[1L]])), as.numeric(old_time))
    expect_equal(read_idf(flat_idfs[[2L]])$Building$North_Axis, 60)
    expect_gt(as.numeric(file.mtime(flat_idfs[[2L]])), as.numeric(old_time))

    # 3. Existing destination symlink guard still rejects mismatched symlink before comparison
    if (!is_windows()) {
        out_sym <- file.path(root, "out_sym")
        dir.create(file.path(out_sym, "case_a"), recursive = TRUE)
        target_file <- file.path(root, "external_target.idf")
        file.copy(m1, target_file)
        sym_dst <- file.path(out_sym, "case_a", "case_a.idf")
        expect_true(file.symlink(target_file, sym_dst))

        grp_sym <- group_job(m1, NULL)
        expect_error(
            grp_sym$run(
                dir = out_sym,
                separate = TRUE,
                echo = FALSE,
                output = "bare"
            ),
            class = "eplusr_error_output_file_collision"
        )
        expect_true(nzchar(Sys.readlink(sym_dst)))
    }
})

test_that("EplusGroupJob$run() supports skip forms, materialization bypass, prior-result reuse, and mixed output queries", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-group-skip-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf_src <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    m1 <- file.path(root, "case_a.idf")
    m2 <- file.path(root, "case_b.idf")
    file.copy(idf_src, m1)
    file.copy(idf_src, m2)

    grp <- group_job(c(m1, m2), NULL)

    # 1. Invalid skip case name aborts upfront before creating output_dir or writing files
    bad_dir <- file.path(root, "never_created")
    expect_error(
        grp$run(dir = bad_dir, echo = FALSE, skip = "no_such_case"),
        class = "eplusr_error_skip"
    )
    expect_false(dir.exists(bad_dir))

    # 2. Skip case 2 by case-insensitive name on a fresh dir -> bypasses case 2 materialization
    run_dir <- file.path(root, "run_sep")
    cb_1 <- character()
    grp$run(
        dir = run_dir,
        separate = TRUE,
        echo = FALSE,
        output = "minimal",
        on_finish = function(case) {
            cb_1 <<- c(cb_1, case$name)
        },
        skip = "CASE_B"
    )
    expect_identical(cb_1, "case_a")
    expect_true(file.exists(file.path(run_dir, "case_a", "case_a.idf")))
    expect_false(dir.exists(file.path(run_dir, "case_b")))
    st_1 <- grp$status()
    expect_true(st_1$successful)
    expect_identical(st_1$job_status$status, c("completed", "skipped"))
    expect_identical(st_1$job_status$exit_status, c(0L, NA_integer_))
    expect_identical(
        st_1$job_status$callback_error,
        c(NA_character_, NA_character_)
    )
    expect_output(grp$print(), "SKIPPED")
    expect_no_match(
        paste(testthat::capture_output_lines(grp$print()), collapse = "\n"),
        "NA$"
    )

    # Record prior run timestamps for case 1, then remove case 1's .sql to verify
    # prior-result reuse preserves timestamps while refreshing result$file against disk
    prior_start_1 <- st_1$job_status$start_time[[1L]]
    prior_end_1 <- st_1$job_status$end_time[[1L]]
    prior_ver_1 <- st_1$job_status$version[[1L]]
    unlink(file.path(run_dir, "case_a", "case_a.sql"), expand = FALSE)

    # 3. Second run skips case 1 via logical vector (reusing prior metadata) and runs case 2
    cb_2 <- character()
    grp$run(
        dir = run_dir,
        separate = TRUE,
        echo = FALSE,
        output = "minimal",
        on_finish = function(case) {
            cb_2 <<- c(cb_2, case$name)
        },
        skip = grp$status()$job_status$status == "completed"
    )
    expect_identical(cb_2, "case_b")
    st_2 <- grp$status()
    expect_true(st_2$successful)
    expect_identical(st_2$job_status$status, c("skipped", "completed"))
    expect_identical(st_2$job_status$exit_status, c(NA_integer_, 0L))
    expect_identical(st_2$job_status$version[[1L]], prior_ver_1)
    expect_equal(st_2$job_status$start_time[[1L]], prior_start_1)
    expect_equal(st_2$job_status$end_time[[1L]], prior_end_1)

    # Resynced prior result reflects deleted case_a.sql while keeping case_a.err & case_b outputs
    files_tbl <- grp$list_files(simplify = FALSE)
    expect_true(is.na(files_tbl[index == 1L & type == "sqlite", file]))
    expect_identical(
        unlist(files_tbl[index == 1L & type == "err", file]),
        "case_a.err"
    )
    expect_identical(
        unlist(files_tbl[index == 2L & type == "sqlite", file]),
        "case_b.sql"
    )
    expect_error(
        grp$locate_output(1L, ".sql", strict = TRUE),
        "Path does not exist"
    )
    expect_true(file.exists(grp$locate_output(1L, ".err", strict = TRUE)))
    expect_s3_class(grp$errors(1L)[[1L]], "ErrFile")
    expect_gt(nrow(grp$report_data(2L)), 0L)

    # 4. Predicate skip + all-skipped batch (wait = TRUE)
    seen_cases <- list()
    ret_all <- grp$run(
        dir = run_dir,
        separate = TRUE,
        wait = TRUE,
        echo = FALSE,
        skip = function(case) {
            seen_cases[[case$index]] <<- case
            file.exists(file.path(
                case$output_dir,
                paste0(case$output_prefix, ".err")
            ))
        }
    )
    expect_identical(ret_all, grp)
    expect_length(seen_cases, 2L)
    expect_identical(
        vapply(seen_cases, `[[`, character(1L), "name"),
        c("case_a", "case_b")
    )
    expect_true(grp$status()$successful)
    expect_identical(grp$status()$job_status$status, c("skipped", "skipped"))
    expect_gt(nrow(grp$report_data(2L)), 0L)

    # 5. wait = FALSE background completion followed immediately by skip reuse
    #    without calling $status() first, plus all-skipped wait = FALSE
    if (eplus_bg_has_formal("run_multi", "skip")) {
        bg_dir <- file.path(root, "run_bg")
        grp_bg <- group_job(c(m1, m2), NULL)
        grp_bg$run(
            dir = bg_dir,
            separate = TRUE,
            wait = FALSE,
            echo = FALSE,
            output = "minimal",
            skip = 2L
        )
        on.exit(if (grp_bg$status()$alive) grp_bg$kill(), add = TRUE)
        deadline <- Sys.time() + 120
        while (grp_bg$status()$alive && Sys.time() < deadline) {
            Sys.sleep(0.2)
        }
        expect_false(grp_bg$status()$alive)

        # Fresh background run of case 1 only, then collect implicitly in next $run(skip = 1L)
        bg_dir2 <- file.path(root, "run_bg2")
        bg_done <- file.path(root, "bg2_done.txt")
        grp_bg2 <- group_job(c(m1, m2), NULL)
        grp_bg2$run(
            dir = bg_dir2,
            separate = TRUE,
            wait = FALSE,
            echo = FALSE,
            output = "minimal",
            on_finish = local({
                marker <- bg_done
                function(case) writeLines(case$status, marker)
            }),
            skip = 2L
        )
        on.exit(if (grp_bg2$status()$alive) grp_bg2$kill(), add = TRUE)
        # Wait on callback marker without calling grp_bg2$status() so m_job remains an r_process;
        # then retry briefly if the background R worker is still finalizing exit after on_finish.
        deadline <- Sys.time() + 60
        while (!file.exists(bg_done) && Sys.time() < deadline) {
            Sys.sleep(0.2)
        }
        expect_true(file.exists(bg_done))
        run_done <- FALSE
        retry_deadline <- Sys.time() + 30
        while (!run_done) {
            run_done <- tryCatch(
                {
                    grp_bg2$run(
                        dir = bg_dir2,
                        separate = TRUE,
                        wait = TRUE,
                        echo = FALSE,
                        output = "minimal",
                        skip = 1L
                    )
                    TRUE
                },
                error = function(e) {
                    if (
                        grepl(
                            "still running",
                            conditionMessage(e),
                            fixed = TRUE
                        ) &&
                            Sys.time() < retry_deadline
                    ) {
                        Sys.sleep(0.2)
                        FALSE
                    } else {
                        stop(e)
                    }
                }
            )
        }
        st_bg2 <- grp_bg2$status()
        expect_true(st_bg2$successful)
        expect_identical(st_bg2$job_status$status, c("skipped", "completed"))
        expect_false(is.na(st_bg2$job_status$start_time[[1L]]))
        expect_gt(nrow(grp_bg2$report_data(1L)), 0L)
        expect_gt(nrow(grp_bg2$report_data(2L)), 0L)

        # Direct background continuation without prior $status() emits unreported
        # callback_error warnings once from the finished background run
        bg_dir_cb <- file.path(root, "bg_skip_cb_direct")
        bg_cb_done <- file.path(root, "bg_cb_done.txt")
        grp_bg_cb <- group_job(c(m1, m2), NULL)
        grp_bg_cb$run(
            dir = bg_dir_cb,
            separate = TRUE,
            wait = FALSE,
            echo = FALSE,
            output = "bare",
            on_finish = local({
                marker <- bg_cb_done
                function(case) {
                    writeLines(case$status, marker)
                    stop("bg direct continuation boom")
                }
            }),
            skip = 2L
        )
        on.exit(if (grp_bg_cb$status()$alive) grp_bg_cb$kill(), add = TRUE)
        deadline <- Sys.time() + 60
        while (!file.exists(bg_cb_done) && Sys.time() < deadline) {
            Sys.sleep(0.2)
        }
        expect_true(file.exists(bg_cb_done))
        cb_warns <- character()
        cb_classes <- list()
        run_done <- FALSE
        retry_deadline <- Sys.time() + 30
        while (!run_done) {
            run_done <- tryCatch(
                withCallingHandlers(
                    {
                        grp_bg_cb$run(
                            dir = bg_dir_cb,
                            separate = TRUE,
                            wait = TRUE,
                            echo = FALSE,
                            output = "bare",
                            skip = 1L
                        )
                        TRUE
                    },
                    warning = function(w) {
                        cb_warns <<- c(cb_warns, conditionMessage(w))
                        cb_classes[[length(cb_classes) + 1L]] <<- class(w)
                        invokeRestart("muffleWarning")
                    }
                ),
                error = function(e) {
                    if (
                        grepl(
                            "still running",
                            conditionMessage(e),
                            fixed = TRUE
                        ) &&
                            Sys.time() < retry_deadline
                    ) {
                        Sys.sleep(0.2)
                        FALSE
                    } else {
                        stop(e)
                    }
                }
            )
        }
        expect_true(any(vlapply(
            cb_classes,
            function(cl) "eplusr_warning_on_finish_error" %in% cl
        )))
        expect_true(any(grepl(
            "bg direct continuation boom",
            cb_warns,
            fixed = TRUE
        )))
        # Subsequent status reflects the new run cleanly without re-emitting the old warning
        st_bg_cb <- expect_no_warning(grp_bg_cb$status())
        expect_true(st_bg_cb$successful)
        expect_identical(st_bg_cb$job_status$status, c("skipped", "completed"))

        # All-skipped under wait = FALSE completes cleanly
        grp_all_bg <- group_job(c(m1, m2), NULL)
        grp_all_bg$run(
            dir = bg_dir2,
            separate = TRUE,
            wait = FALSE,
            echo = FALSE,
            skip = c(TRUE, TRUE)
        )
        on.exit(if (grp_all_bg$status()$alive) grp_all_bg$kill(), add = TRUE)
        deadline <- Sys.time() + 60
        while (grp_all_bg$status()$alive && Sys.time() < deadline) {
            Sys.sleep(0.1)
        }
        expect_false(grp_all_bg$status()$alive)
        expect_true(grp_all_bg$status()$successful)
        expect_identical(
            grp_all_bg$status()$job_status$status,
            c("skipped", "skipped")
        )

        # Background all-skipped continuation after a completed background run
        # never prints a negative elapsed duration
        Sys.sleep(1.1)
        grp_bg$run(
            dir = bg_dir,
            separate = TRUE,
            wait = FALSE,
            echo = FALSE,
            skip = c(TRUE, TRUE)
        )
        deadline <- Sys.time() + 60
        while (grp_bg$status()$alive && Sys.time() < deadline) {
            Sys.sleep(0.1)
        }
        expect_false(grp_bg$status()$alive)
        expect_true(grp_bg$status()$successful)
        printed_cont <- paste(
            testthat::capture_output_lines(grp_bg$print()),
            collapse = "\n"
        )
        expect_false(grepl("after -", printed_cont, fixed = TRUE))
    }

    # 6. save_job() -> read_job() -> $run(skip = ...) continuation reuses prior metadata
    #    without unlocking manifest-origin trust for skipped cases
    manifest <- file.path(root, "grp_cont.json")
    cont_dir <- file.path(root, "cont_dir")
    grp_save <- group_job(c(m1, m2), NULL)
    grp_save$run(
        dir = cont_dir,
        separate = TRUE,
        echo = FALSE,
        output = "minimal"
    )
    save_job(grp_save, manifest, snapshot = FALSE, hash = FALSE)
    restored <- read_job(manifest, validate = TRUE, verify = "error")
    old_start <- restored$status()$job_status$start_time[[1L]]
    restored$run(
        dir = cont_dir,
        separate = TRUE,
        echo = FALSE,
        output = "minimal",
        skip = 1L
    )
    st_rest <- restored$status()
    expect_true(st_rest$successful)
    expect_identical(st_rest$job_status$status, c("skipped", "completed"))
    expect_equal(st_rest$job_status$start_time[[1L]], old_start)
    expect_gt(nrow(restored$report_data(1L)), 0L)
    expect_gt(nrow(restored$report_data(2L)), 0L)
    # Case 1 was skipped, so its unsigned manifest-origin trust must remain locked
    expect_error(
        save_job(
            restored,
            file.path(root, "grp_cont_resave.json"),
            snapshot = FALSE,
            hash = TRUE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )
})

test_that("EplusGroupJob$run() protects skipped copy_external resources, destination symlinks, nested dirs, and large bg skip", {
    skip_on_cran()
    root <- tempfile("eplusr-group-skip-edges-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    # 1. copy_external = TRUE with skip protects existing skipped sibling's sched.csv
    dir_r1 <- file.path(root, "r1")
    dir_r2 <- file.path(root, "r2")
    dir_shared <- file.path(root, "shared_ext")
    dir.create(dir_r1)
    dir.create(dir_r2)
    dir.create(dir_shared)
    sched1 <- file.path(dir_r1, "sched.csv")
    sched2 <- file.path(dir_r2, "sched.csv")
    writeLines(c("Val", "0.1"), sched1)
    writeLines(c("Val", "0.2"), sched2)
    base_idf <- empty_idf(LATEST_EPLUS_VER)
    idf1 <- base_idf$clone()
    idf1$add(
        Schedule_File = list(
            Name = "S1",
            File_Name = sched1,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    idf2 <- base_idf$clone()
    idf2$add(
        Schedule_File = list(
            Name = "S2",
            File_Name = sched2,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    m_r1 <- file.path(dir_r1, "m1.idf")
    m_r2 <- file.path(dir_r2, "m2.idf")
    idf1$save(m_r1, overwrite = TRUE, copy_external = FALSE)
    idf2$save(m_r2, overwrite = TRUE, copy_external = FALSE)

    # Pre-materialize case 2 and its sched.csv (0.2) into dir_shared
    idf2$save(
        file.path(dir_shared, "m2.idf"),
        overwrite = TRUE,
        copy_external = TRUE
    )
    expect_identical(readLines(file.path(dir_shared, "sched.csv"))[[2L]], "0.2")

    grp_ext <- group_job(c(m_r1, m_r2), NULL)
    expect_error(
        grp_ext$run(
            dir = dir_shared,
            separate = FALSE,
            copy_external = TRUE,
            echo = FALSE,
            skip = 2L
        ),
        class = "eplusr_error_output_file_collision"
    )
    # Skipped case 2's sched.csv must remain untouched
    expect_identical(readLines(file.path(dir_shared, "sched.csv"))[[2L]], "0.2")

    # 1b. Moving/deleting skipped case 2's original external dependency still protects
    #     its existing sched.csv copy in dir_shared from a different active sched.csv
    expect_true(unlink(sched2, expand = FALSE) == 0L)
    expect_false(file.exists(sched2))
    grp_ext_moved <- suppressWarnings(group_job(c(m_r1, m_r2), NULL))
    expect_error(
        grp_ext_moved$run(
            dir = dir_shared,
            separate = FALSE,
            copy_external = TRUE,
            echo = FALSE,
            skip = 2L
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(file.path(dir_shared, "sched.csv"))[[2L]], "0.2")

    # 1c. Active case external schedule B.csv must not overwrite skipped B.idf's
    #     existing B.csv output during materialization under separate = FALSE
    dir_out_prot <- file.path(root, "shared_out_prot")
    dir_src_a <- file.path(root, "src_a")
    dir.create(dir_out_prot)
    dir.create(dir_src_a)
    sched_b <- file.path(dir_src_a, "B.csv")
    writeLines(c("Val", "0.9"), sched_b)
    idf_act_a <- base_idf$clone()
    idf_act_a$add(
        Schedule_File = list(
            Name = "SchedB",
            File_Name = sched_b,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    m_act_a <- file.path(dir_src_a, "A.idf")
    m_skp_b <- file.path(root, "B.idf")
    idf_act_a$save(m_act_a, overwrite = TRUE, copy_external = FALSE)
    base_idf$save(m_skp_b, overwrite = TRUE, copy_external = FALSE)
    base_idf$save(
        file.path(dir_out_prot, "B.idf"),
        overwrite = TRUE,
        copy_external = FALSE
    )
    out_b_csv <- file.path(dir_out_prot, "B.csv")
    writeLines(
        c("Date/Time,Zone Mean Air Temperature", "01/01  01:00:00,21.5"),
        out_b_csv
    )
    writeLines(
        "Program Version,EnergyPlus, Version 23.2.0-7636e6b3e9, YMD=2026.01.01 00:00,",
        file.path(dir_out_prot, "B.err")
    )
    grp_out_prot <- group_job(c(m_act_a, m_skp_b), NULL)
    expect_error(
        grp_out_prot$run(
            dir = dir_out_prot,
            separate = FALSE,
            copy_external = TRUE,
            echo = FALSE,
            skip = 2L
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(
        readLines(out_b_csv),
        c("Date/Time,Zone Mean Air Temperature", "01/01  01:00:00,21.5")
    )
    expect_false(file.exists(file.path(dir_out_prot, "A.idf")))

    # 1d. Continuation after an all-skipped run (empty prior result for B) must
    #     still discover newly restored B.csv on disk and reject overwrite
    dir_out_cont <- file.path(root, "shared_out_cont")
    dir.create(dir_out_cont)
    grp_out_cont <- group_job(c(m_act_a, m_skp_b), NULL)
    grp_out_cont$run(
        dir = dir_out_cont,
        separate = FALSE,
        copy_external = TRUE,
        echo = FALSE,
        skip = c(TRUE, TRUE)
    )
    expect_identical(
        grp_out_cont$status()$job_status$status,
        c("skipped", "skipped")
    )
    cont_b_csv <- file.path(dir_out_cont, "B.csv")
    writeLines(
        c("Date/Time,Zone Mean Air Temperature", "01/01  01:00:00,21.5"),
        cont_b_csv
    )
    expect_error(
        grp_out_cont$run(
            dir = dir_out_cont,
            separate = FALSE,
            copy_external = TRUE,
            echo = FALSE,
            skip = 2L
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(
        readLines(cont_b_csv),
        c("Date/Time,Zone Mean Air Temperature", "01/01  01:00:00,21.5")
    )
    expect_false(file.exists(file.path(dir_out_cont, "A.idf")))

    # 2. Nested uncreated relative output_dir + weather input metadata consistency
    m_a <- file.path(root, "A.idf")
    w_a <- file.path(root, "foo.epw")
    base_idf$save(m_a, overwrite = TRUE)
    writeLines("LOCATION,Test;", w_a)
    old_wd <- setwd(root)
    on.exit(setwd(old_wd), add = TRUE)
    seen_case <- NULL
    grp_rel <- group_job(m_a, w_a)
    grp_rel$run(
        dir = file.path("new", "nested"),
        separate = TRUE,
        echo = FALSE,
        skip = function(case) {
            seen_case <<- case
            TRUE
        }
    )
    expect_true(is_abs_path(seen_case$idf))
    expect_true(is_abs_path(seen_case$output_dir))
    expect_true(is_abs_path(seen_case$epw))
    expect_false(dir.exists(file.path(root, "new")))
    st_rel <- grp_rel$status()
    expect_true(st_rel$successful)
    expect_identical(
        st_rel$job_status$epw,
        normalizePath(w_a, mustWork = TRUE)
    )
    files_rel <- grp_rel$list_files(simplify = FALSE, full = TRUE)
    expect_true(is.na(unlist(files_rel[type == "epw", file])))

    # 3. Skipped destination symlink preserves intended basename/dir and discovers A.err
    if (!is_windows()) {
        sym_dir <- file.path(root, "sym_out")
        dir.create(sym_dir)
        ext_target <- file.path(root, "AMeter.idf")
        base_idf$save(ext_target, overwrite = TRUE)
        link_idf <- file.path(sym_dir, "A.idf")
        if (
            isTRUE(tryCatch(
                file.symlink(ext_target, link_idf),
                warning = function(w) FALSE,
                error = function(e) FALSE
            ))
        ) {
            writeLines(
                "Program Version,EnergyPlus, Version 23.2.0-7636e6b3e9, YMD=2026.01.01 00:00,",
                file.path(sym_dir, "A.err")
            )
            grp_sym <- group_job(m_a, NULL)
            grp_sym$run(
                dir = sym_dir,
                separate = FALSE,
                echo = FALSE,
                skip = TRUE
            )
            st_sym <- grp_sym$status()$job_status
            expect_identical(basename(st_sym$idf), "A.idf")
            expect_identical(st_sym$version, "23.2.0")
            files_sym <- grp_sym$list_files(simplify = FALSE)
            expect_identical(unlist(files_sym[type == "err", file]), "A.err")
        }
    }

    # 4. Large all-skipped background EplusGroupJob completes without pipe deadlock
    if (eplus_bg_has_formal("run_multi", "skip")) {
        n_big <- 1100L
        big_dirs <- file.path(
            root,
            "big_grp",
            sprintf("c_%04d", seq_len(n_big))
        )
        grp_big <- group_job(m_a, rep(list(NULL), n_big))
        for (do_echo in c(FALSE, TRUE)) {
            grp_big$run(
                dir = big_dirs,
                separate = FALSE,
                wait = FALSE,
                echo = do_echo,
                skip = rep.int(TRUE, n_big)
            )
            on.exit(if (grp_big$status()$alive) grp_big$kill(), add = TRUE)
            deadline <- Sys.time() + 15
            while (grp_big$status()$alive && Sys.time() < deadline) {
                Sys.sleep(0.05)
            }
            st_big <- grp_big$status()
            expect_false(st_big$alive, info = paste("echo =", do_echo))
            expect_true(st_big$successful, info = paste("echo =", do_echo))
            expect_identical(nrow(st_big$job_status), n_big)
        }
    }
})
