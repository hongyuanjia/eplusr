test_that("Job methods", {
    skip_on_cran()
    skip_if_not_integration()

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CO_Golden-NREL.724666_TMY3.epw"
    )

    expect_s3_class(job <- eplus_job(path_idf, path_epw), "EplusJob")

    expect_equal(job$version(), numeric_version(LATEST_EPLUS_VER))
    expect_output(job$print())

    # can get job status
    expect_equal(
        job$status(),
        list(
            run_before = FALSE,
            alive = FALSE,
            terminated = NA,
            successful = NA,
            changed_after = NA
        )
    )

    # can run job in waiting mode
    expect_s3_class(job$run(wait = TRUE, echo = FALSE), "EplusJob")

    # can refresh job status
    expect_equal(
        job$status(),
        list(
            run_before = TRUE,
            alive = FALSE,
            terminated = FALSE,
            successful = TRUE,
            changed_after = FALSE
        )
    )

    # can kill job
    expect_false(job$kill())

    # can read ERR file
    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    job <- eplus_job(path_idf, path_epw)
    expect_s3_class(
        {
            job$run(echo = FALSE)
            job$errors()
        },
        "ErrFile"
    )
    expect_s3_class(job$errors(info = TRUE), "ErrFile")
    expect_silent({
        err <- job$errors()
    })
    expect_equal(
        names(err),
        c("index", "envir_index", "envir", "level_index", "level", "message")
    )
    expect_equal(attr(err, "eplus_version"), numeric_version(LATEST_EPLUS_VER))
    expect_equal(attr(err, "eplus_build"), ALL_EPLUS_RELEASE_COMMIT$commit[1])
    # New EnergyPlus version has removed the IDD version in ERR file
    expect_equal(attr(err, "idd_version"), NA)
    expect_equal(attr(err, "successful"), TRUE)
    expect_equal(attr(err, "terminated"), FALSE)

    # can retrieve simulation data
    idf <- read_idf(path_idf)
    job <- idf$run(path_epw, dir = NULL, echo = FALSE)
    # can get all table names
    expect_equal(length(job$list_table()), 44L)

    # can read table
    expect_error(job$read_table("a"), "no such table")
    expect_s3_class(job$read_table("Zones"), "data.table")

    # can read report data dictionary
    expect_s3_class(job$report_data_dict(), "data.table")

    # can read report data
    expect_equal(nrow(job$report_data()), 3840L)
    expect_equal(
        nrow(job$report_data(
            name = job$report_data_dict()[is.na(key_value), name]
        )),
        1344L
    )
    expect_equal(
        nrow(job$report_data(
            "TRANSFORMER 1",
            "Transformer Load Loss Rate"
        )),
        192L
    )
    expect_equal(
        nrow(job$report_data(
            "TRANSFORMER 1",
            "Transformer Load Loss Rate"
        )),
        192L
    )
    expect_equal(
        year(
            job$report_data(
                "TRANSFORMER 1",
                "Transformer Load Loss Rate",
                year = 2010
            )$datetime
        ),
        rep(2010, 192)
    )
    expect_equal(
        lubridate::tz(job$report_data(tz = "Asia/Shanghai")$datetime),
        "Asia/Shanghai"
    )
    expect_equal(job$report_data(case = "test")$case, rep("test", 3840))
    expect_equal(
        names(job$report_data(all = TRUE)),
        c(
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
        nrow(job$report_data(
            period = seq(
                lubridate::ymd_hms("2019-01-14 0:0:0"),
                lubridate::ymd_hms("2019-01-15 0:0:0"),
                "15 min"
            )
        )),
        1900
    )
    expect_equal(nrow(job$report_data(month = 1)), 1920)
    expect_equal(nrow(job$report_data(month = 1, hour = 1)), 80)
    expect_equal(nrow(job$report_data(minute = 0)), 960)
    expect_equal(nrow(job$report_data(interval = 15)), 3840)
    expect_equal(nrow(job$report_data(simulation_days = 1)), 3840)
    expect_equal(nrow(job$report_data(day_type = "Tuesday")), 3840)
    expect_equal(nrow(job$report_data(environment_name = "WINTERDAY")), 1920)

    expect_true(job == job)
    expect_false(job != job)

    skip_on_os("mac")
    # can get path
    expect_equal(job$path(), c(idf = path_idf, epw = path_epw))
    expect_equal(job$path("idf"), c(path_idf))
    expect_equal(job$path("epw"), c(path_epw))

    # can get output dir
    expect_equal(job$output_dir(), normalizePath(dirname(path_idf)))

    # can get output file path
    expect_equal(
        job$locate_output(".err"),
        normalizePath(file.path(tempdir(), "5Zone_Transformer.err"))
    )

    # can list all output files
    expect_equal(length(job$list_files()), 59L)
    expect_equal(length(job$list_files(full = TRUE)), 59L)
    expect_equal(length(job$list_files(simplify = TRUE)), 24L)
    expect_equal(length(job$list_files(simplify = TRUE, full = TRUE)), 24L)
    expect_equal(
        normalizePath(unique(dirname(job$list_files(
            simplify = TRUE,
            full = TRUE
        )))),
        job$output_dir()
    )

    clean_wd(path_idf)
    unlink(c(path_idf, file.path(tempdir(), basename(path_epw))))
})

test_that("get_init_epw() inspects Epw metadata without deep-cloning while preserving validation", {
    skip_on_cran()

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CO_Golden-NREL.724666_TMY3.epw"
    )
    tmp_epw <- tempfile(fileext = ".epw")
    expect_true(file.copy(path_epw, tmp_epw))
    on.exit(unlink(tmp_epw), add = TRUE)

    # 1. File path string: valid vs nonexistent
    expect_equal(get_init_epw(tmp_epw), normalizePath(tmp_epw))
    expect_error(
        get_init_epw(file.path(tempdir(), "does_not_exist_12345.epw")),
        class = "eplusr_error_epw_path_not_exist"
    )

    # 2. Saved Epw object: returns normalized path WITHOUT calling $clone() and leaves object untouched
    epw <- read_epw(tmp_epw)
    clone_called <- FALSE
    orig_clone <- epw$clone
    unlockBinding("clone", epw)
    epw$clone <- function(...) {
        clone_called <<- TRUE
        orig_clone(...)
    }
    lockBinding("clone", epw)

    expect_equal(get_init_epw(epw), normalizePath(tmp_epw))
    expect_false(clone_called)
    expect_false(epw$is_unsaved())
    expect_equal(epw$path(), normalizePath(tmp_epw))

    # 3. Unsaved Epw object is rejected with eplusr_error_epw_not_saved
    epw$comment1("ModifiedComment")
    expect_true(epw$is_unsaved())
    expect_error(get_init_epw(epw), class = "eplusr_error_epw_not_saved")

    # 4. Epw object with missing local file on disk -> eplusr_error_epw_path_not_exist
    tmp_del <- tempfile(fileext = ".epw")
    expect_true(file.copy(path_epw, tmp_del))
    epw_del <- read_epw(tmp_del)
    unlink(tmp_del)
    expect_error(
        get_init_epw(epw_del),
        class = "eplusr_error_epw_path_not_exist"
    )

    # 5. Epw object not created from local file (path() == NULL) -> eplusr_error_epw_not_local
    epw_mem <- read_epw(tmp_epw)
    epw_mem_priv <- get_priv_env(epw_mem)
    epw_mem_priv$m_path <- NULL
    expect_error(get_init_epw(epw_mem), class = "eplusr_error_epw_not_local")
})

# vim: set fdm=marker:

test_that("stock API jobs preserve SQL results and separate consecutive worker lifecycles", {
    skip_on_cran()
    fixture <- testrun__api_fixture()
    on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
    cli <- eplus_job(fixture$model, fixture$weather)
    cli$run(
        dir = file.path(fixture$directory, "cli"),
        readvars = FALSE,
        echo = FALSE,
        wait = FALSE
    )
    cli_process <- cli$.__enclos_env__$private$m_job
    on.exit(if (cli_process$is_alive()) cli$kill(), add = TRUE)
    api <- read_idf(fixture$model)$run(
        fixture$weather,
        dir = file.path(fixture$directory, "api"),
        readvars = FALSE,
        echo = FALSE,
        backend = "api"
    )
    expect_true(
        api$status()$successful,
        info = jsonlite::toJSON(
            api$status()$api,
            auto_unbox = TRUE,
            null = "null"
        )
    )
    expect_identical(api$status()$backend, "api")
    expect_match(
        api$status()$api$version,
        paste0(Sys.getenv("_EPLUSR_TEST_API_VERSION_", "26.1"), ".0"),
        fixed = TRUE
    )
    expect_false(identical(api$status()$api$pid, Sys.getpid()))
    api_data <- api$read_table("ReportData")
    cli_process$wait(60000)
    expect_false(cli_process$is_alive())
    expect_identical(
        cli$status(),
        list(
            run_before = TRUE,
            alive = FALSE,
            terminated = FALSE,
            successful = TRUE,
            changed_after = FALSE
        )
    )
    cli_data <- cli$read_table("ReportData")
    expect_gt(nrow(api_data), 0L)
    expect_identical(nrow(api_data), nrow(cli_data))
    expect_equal(api_data$value, cli_data$value, tolerance = 1e-10)
    first_pid <- api$status()$api$pid
    api$run(
        dir = file.path(fixture$directory, "api-second"),
        readvars = TRUE,
        echo = FALSE,
        backend = "api"
    )
    expect_true(api$status()$successful)
    expect_false(identical(api$status()$api$pid, first_pid))
    expect_true(any(grepl("\\.csv$", api$list_files(simplify = TRUE))))
})

test_that("killing a background API job reaps its native worker and returns a terminated status", {
    skip_on_cran()
    skip_if_not_installed("ps")
    fixture <- testrun__api_fixture()
    marker <- tempfile()
    setup <- local({
        path <- marker
        function(api, state) {
            api$runtime$callback_begin_new_environment(state, function(state) {
                writeLines(as.character(Sys.getpid()), path)
                Sys.sleep(60)
            })
            writeLines("started", paste0(path, ".started"))
        }
    })
    job <- read_idf(fixture$model)$run(
        fixture$weather,
        dir = file.path(tempdir(), "api-kill"),
        wait = FALSE,
        echo = FALSE,
        readvars = FALSE,
        backend = setup
    )
    on.exit(job$kill(), add = TRUE)
    testrun__api_started(
        function() file.exists(paste0(marker, ".started")),
        function() job$status()$alive
    )
    deadline <- Sys.time() + 30
    while (!file.exists(marker) && Sys.time() < deadline) {
        Sys.sleep(0.1)
    }
    expect_true(file.exists(marker))
    pid <- as.integer(readLines(marker))
    handle <- ps::ps_handle(pid)
    expect_true(ps::ps_is_running(handle))
    expect_true(job$kill())
    status <- job$status()
    expect_false(status$alive)
    expect_false(status$successful)
    expect_true(status$terminated)
    expect_identical(status$api$stop_reason, "process_terminated")
    deadline <- Sys.time() + 10
    while (ps::ps_is_running(handle) && Sys.time() < deadline) {
        Sys.sleep(0.1)
    }
    expect_false(ps::ps_is_running(handle))
})

# A process-wait notification failure must not override successful physical tree termination.
test_that("API job cancellation verifies exit despite failed process wait notifications", {
    skip_on_cran()
    skip_if_not_installed("ps")
    fixture <- testrun__api_fixture()
    on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
    marker <- file.path(fixture$directory, "worker-pid")
    # Keep a real native callback active so cancellation owns a live engine descendant.
    setup <- local({
        path <- marker
        function(api, state) {
            api$runtime$callback_begin_new_environment(state, function(state) {
                writeLines(as.character(Sys.getpid()), path)
                Sys.sleep(60)
            })
        }
    })
    job <- read_idf(fixture$model)$run(
        fixture$weather,
        dir = file.path(fixture$directory, "wait-notification"),
        wait = FALSE,
        echo = FALSE,
        readvars = FALSE,
        backend = setup
    )
    on.exit(job$kill(), add = TRUE)
    testrun__api_started(
        function() file.exists(marker),
        function() job$status()$alive
    )
    handle <- ps::ps_handle(as.integer(readLines(marker)))
    expect_true(ps::ps_is_running(handle))
    # Model the OS wait-notification failure independently of actual process identity/liveness queries.
    local_mocked_bindings(
        ps_wait = function(...) stop("WaitForMultipleObjects: invalid handle"),
        .package = "ps"
    )
    expect_true(job$kill())
    status <- job$status()
    expect_false(status$alive)
    expect_true(status$terminated)
    expect_identical(status$api$stop_reason, "process_terminated")
    expect_false(ps::ps_is_running(handle))
})

test_that("foreground API Job conditions replace previous success before rethrow", {
    skip_on_cran()
    fixture <- testrun__api_fixture()
    condition <- NULL
    local_mocked_bindings(energyplus = function(...) {
        if (!is.null(condition)) {
            stop(condition)
        }
        list(exit_status = 0L, backend = "api", api = list(phase = "completed"))
    })
    job <- eplus_job(fixture$model, fixture$weather)
    directory <- file.path(fixture$directory, "foreground-failure")
    job$run(dir = directory, backend = "api", echo = FALSE, readvars = FALSE)
    expect_true(job$status()$successful)
    for (cause in list(
        simpleError("foreground failure"),
        structure(
            list(message = "foreground interrupt", call = NULL),
            class = c("interrupt", "condition")
        )
    )) {
        condition <- cause
        caught <- tryCatch(
            job$run(
                dir = directory,
                backend = "api",
                echo = FALSE,
                readvars = FALSE
            ),
            error = identity,
            interrupt = identity
        )
        expect_identical(caught, cause)
        status <- job$status()
        expect_true(status$run_before)
        expect_false(status$successful)
        expect_identical(status$terminated, inherits(cause, "interrupt"))
        expect_identical(
            status$api$stop_reason,
            if (inherits(cause, "interrupt")) "interrupt" else "pipeline_error"
        )
        expect_identical(status$api$error$class, class(cause))
    }
})


test_that("CLI job cancellation failures do not claim successful termination", {
    skip_on_cran()
    private <- new.env(parent = emptyenv())
    private$m_job <- testrun__denied_process()
    private$m_log <- list(backend = "cli")
    expect_false(job_kill(NULL, private))
    expect_false(isTRUE(private$m_log$killed))
})

test_that("Idf$run() and EplusJob$run() support output profiles, InitializationSummary, named presets, and CSV manifests", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-job-output-profile-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    idf_path <- file.path(root, "1ZoneUncontrolled.idf")
    file.copy(
        path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"),
        idf_path
    )
    idf <- read_idf(idf_path)
    had_ocf <- idf$is_valid_class("OutputControl:Files")

    # Baseline "default" via named preset vector
    profiles <- c(full = "default", light = "minimal")
    dir_def <- file.path(root, "default")
    job_def <- idf$run(
        NULL,
        dir = dir_def,
        echo = FALSE,
        output = profiles["full"]
    )
    expect_true(file.exists(file.path(dir_def, "1ZoneUncontrolled.eio")))
    init_def <- job_def$tabular_data(report_name = "InitializationSummary")
    expect_gt(nrow(init_def), 0L)

    # "minimal" via named preset keeps InitializationSummary intact while omitting .eio
    dir_min <- file.path(root, "minimal")
    job_min <- idf$run(
        NULL,
        dir = dir_min,
        echo = FALSE,
        output = profiles["light"]
    )
    expect_identical(idf$is_valid_class("OutputControl:Files"), had_ocf)
    expect_identical(
        sort(list.files(dir_min)),
        sort(c(
            "1ZoneUncontrolled.idf",
            "1ZoneUncontrolled.sql",
            "1ZoneUncontrolled.err",
            "1ZoneUncontrolled.rdd",
            "1ZoneUncontrolled.mdd"
        ))
    )
    expect_identical(
        job_min$tabular_data(report_name = "InitializationSummary"),
        init_def
    )
    expect_s3_class(job_min$errors(), "ErrFile")
    expect_s3_class(job_min$read_rdd(), "RddFile")
    expect_s3_class(job_min$report_data(), "data.table")

    # save_job() / read_job(verify = "error") stays consistent with kept inventory
    manifest <- file.path(dir_min, "job.json")
    save_job(job_min, manifest)
    restored <- read_job(manifest, validate = TRUE, verify = "error")
    expect_identical(
        sort(restored$list_files(simplify = TRUE)),
        sort(job_min$list_files(simplify = TRUE))
    )

    # Re-running with "bare" preserves InitializationSummary without leaving .eio
    dir_bare <- file.path(root, "bare")
    job_min$run(NULL, dir = dir_bare, echo = FALSE, output = "bare")
    expect_identical(
        sort(list.files(dir_bare)),
        sort(c(
            "1ZoneUncontrolled.idf",
            "1ZoneUncontrolled.sql",
            "1ZoneUncontrolled.err"
        ))
    )
    expect_identical(
        job_min$tabular_data(report_name = "InitializationSummary"),
        init_def
    )

    # Native CSVs with readvars = FALSE are tracked in list_files() and verified by read_job()
    dir_csv <- file.path(root, "csv_norv")
    job_csv <- eplus_job(idf_path, NULL)
    job_csv$run(dir = dir_csv, echo = FALSE, output = "csv", readvars = FALSE)
    expect_identical(
        sort(job_csv$list_files(simplify = TRUE)),
        sort(c(
            "1ZoneUncontrolled.idf",
            "1ZoneUncontrolled.csv",
            "1ZoneUncontrolledMeter.csv"
        ))
    )
    m_csv <- file.path(dir_csv, "job_csv.json")
    save_job(job_csv, m_csv)
    expect_no_error(read_job(m_csv, validate = TRUE, verify = "error"))
    unlink(file.path(dir_csv, "1ZoneUncontrolled.csv"), expand = FALSE)
    expect_error(read_job(m_csv, validate = TRUE, verify = "error"))

    # Re-running minimal -> csv in the same dir must reject stale .sql/.rdd/.err (sync & bg)
    dir_stale <- file.path(root, "same_dir_stale")
    job_stale <- eplus_job(idf_path, NULL)
    job_stale$run(dir = dir_stale, echo = FALSE, output = "minimal")
    expect_gt(nrow(job_stale$report_data()), 0L)
    job_stale$run(dir = dir_stale, echo = FALSE, output = "csv")
    expect_true(file.exists(file.path(dir_stale, "1ZoneUncontrolled.sql")))
    expect_error(
        job_stale$report_data(),
        class = "eplusr_error_missing_output_file"
    )
    expect_error(
        job_stale$read_rdd(),
        class = "eplusr_error_missing_output_file"
    )
    expect_error(job_stale$errors(), class = "eplusr_error_missing_output_file")
    expect_error(
        job_stale$locate_output(".sql", strict = TRUE),
        class = "eplusr_error_missing_output_file"
    )
    expect_true(file.exists(job_stale$locate_output(".csv", strict = TRUE)))

    if (eplus_bg_has_output()) {
        job_stale$run(
            dir = dir_stale,
            wait = FALSE,
            echo = FALSE,
            output = "csv"
        )
        while (job_stale$status()$alive) {
            Sys.sleep(0.1)
        }
        expect_true(job_stale$status()$successful)
        expect_error(
            job_stale$report_data(),
            class = "eplusr_error_missing_output_file"
        )
    }

    # Cross-version parity when a pre-9.4 EnergyPlus (e.g. 9.3.0) is also installed
    if (is_avail_eplus("9.3.0")) {
        idf93_path <- file.path(root, "1ZoneUncontrolled93.idf")
        file.copy(
            path_eplus_example("9.3.0", "1ZoneUncontrolled.idf"),
            idf93_path
        )
        dir_93 <- file.path(root, "minimal_93")
        job93 <- eplus_job(idf93_path, NULL)
        job93$run(dir = dir_93, echo = FALSE, output = "minimal")
        expect_identical(
            sort(list.files(dir_93)),
            sort(c(
                "1ZoneUncontrolled93.idf",
                "1ZoneUncontrolled93.sql",
                "1ZoneUncontrolled93.err",
                "1ZoneUncontrolled93.rdd",
                "1ZoneUncontrolled93.mdd"
            ))
        )
        m93 <- file.path(dir_93, "job93.json")
        save_job(job93, m93)
        expect_no_error(read_job(m93, validate = TRUE, verify = "error"))
    }

    # Failed synchronous CLI rerun invalidates previous successful result & report_data()
    dir_fail <- file.path(root, "sync_cli_fail")
    dir.create(dir_fail)
    dep_csv <- file.path(dir_fail, "model.csv")
    writeLines(c("Val", rep("1", 8760L)), dep_csv)
    idf_fail <- read_idf(idf_path)
    idf_fail$add(
        Schedule_File = list(
            Name = "FailSched",
            File_Name = dep_csv,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    model_fail <- file.path(root, "model.idf")
    idf_fail$save(model_fail, overwrite = TRUE, copy_external = FALSE)
    job_fail <- eplus_job(model_fail, NULL)
    job_fail$run(dir = dir_fail, echo = FALSE, output = "minimal")
    expect_true(job_fail$status()$successful)
    expect_gt(nrow(job_fail$report_data()), 0L)
    expect_error(
        job_fail$run(dir = dir_fail, echo = FALSE, output = "variable"),
        class = "eplusr_error_output_file_collision"
    )
    expect_false(job_fail$status()$successful)
    expect_warning(
        expect_error(
            job_fail$report_data(),
            class = "eplusr_error_missing_output_file"
        ),
        "Simulation ended with errors"
    )
    m_fail <- file.path(dir_fail, "job_fail.json")
    save_job(job_fail, m_fail)
    expect_false(read_job(m_fail, validate = TRUE)$status()$successful)

    # Single-job copy_external = TRUE preserves distinct same-basename external schedules
    dir_dup_out <- file.path(root, "dup_sched_out")
    dir_dup_oth <- file.path(root, "dup_sched_oth")
    dir.create(dir_dup_out)
    dir.create(dir_dup_oth)
    sched_out <- file.path(dir_dup_out, "sched.csv")
    sched_oth <- file.path(dir_dup_oth, "sched.csv")
    writeLines(c("Val", rep("0.1", 8760L)), sched_out)
    writeLines(c("Val", rep("0.2", 8760L)), sched_oth)
    idf_dup <- read_idf(idf_path)
    idf_dup$add(
        Schedule_File = list(
            Name = "SOut",
            File_Name = sched_out,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        ),
        Schedule_File = list(
            Name = "SOth",
            File_Name = sched_oth,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    model_dup <- file.path(root, "dup_sched.idf")
    idf_dup$save(model_dup, overwrite = TRUE, copy_external = FALSE)
    job_dup <- eplus_job(model_dup, NULL)
    job_dup$run(
        dir = dir_dup_out,
        copy_external = TRUE,
        echo = FALSE,
        output = "bare"
    )
    expect_true(job_dup$status()$successful)
    expect_identical(readLines(sched_out, n = 2L), c("Val", "0.1"))
    dup_saved <- read_idf(file.path(dir_dup_out, "dup_sched.idf"))
    expect_identical(
        normalizePath(dup_saved$object("SOut")$File_Name, mustWork = TRUE),
        normalizePath(sched_out, mustWork = TRUE)
    )
    expect_identical(
        readLines(
            file.path(dir_dup_out, dup_saved$object("SOth")$File_Name),
            n = 2L
        ),
        c("Val", "0.2")
    )

    # Strict locate_output() excludes copied resource inputs (e.g. model.txt)
    dir_txt_src <- file.path(root, "txt_src")
    dir_txt_run <- file.path(root, "txt_run")
    dir.create(dir_txt_src)
    dir.create(dir_txt_run)
    sched_txt <- file.path(dir_txt_src, "model.txt")
    writeLines(c("Val", rep("1", 8760L)), sched_txt)
    idf_txt <- read_idf(idf_path)
    idf_txt$add(
        Schedule_File = list(
            Name = "TxtSched",
            File_Name = sched_txt,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    model_txt <- file.path(dir_txt_src, "model.idf")
    idf_txt$save(model_txt, overwrite = TRUE, copy_external = FALSE)
    job_txt <- eplus_job(model_txt, NULL)
    job_txt$run(
        dir = dir_txt_run,
        copy_external = TRUE,
        echo = FALSE,
        output = "bare"
    )
    expect_true(job_txt$status()$successful)
    expect_true(file.exists(file.path(dir_txt_run, "model.txt")))
    expect_error(
        job_txt$locate_output(".txt", strict = TRUE),
        class = "eplusr_error_missing_output_file"
    )

    # Pre-existing destination IDF symlink pointing outside dir is rejected before materialization
    if (!is_windows()) {
        dir_sym_out <- file.path(root, "sym_dest_out")
        dir.create(dir_sym_out)
        outside_idf <- file.path(root, "outside_target.idf")
        writeLines("! outside target must remain untouched", outside_idf)
        sym_dst <- file.path(dir_sym_out, basename(idf_path))
        if (isTRUE(suppressWarnings(file.symlink(outside_idf, sym_dst)))) {
            job_sym <- eplus_job(idf_path, NULL)
            expect_error(
                job_sym$run(dir = dir_sym_out, echo = FALSE, output = "bare"),
                class = "eplusr_error_output_file_collision"
            )
            expect_identical(
                readLines(outside_idf),
                "! outside target must remain untouched"
            )
        }
    }
})

test_that("Idf$run() and EplusJob$run() forward env overrides", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-job-env-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf_path <- file.path(root, "1ZoneUncontrolled.idf")
    file.copy(
        path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"),
        idf_path
    )
    env_args <- c(
        OMP_NUM_THREADS = "1",
        EPLUSR_TEST_JOB_ENV = "job_ok",
        EPLUSR_TEST_JOB_UNSET = NA_character_
    )

    idf <- read_idf(idf_path)
    j1 <- idf$run(
        NULL,
        dir = file.path(root, "idf_run"),
        echo = FALSE,
        output = "bare",
        env = env_args
    )
    expect_true(j1$status()$successful)

    j2 <- eplus_job(idf_path, NULL)
    j2$run(
        NULL,
        dir = file.path(root, "job_run"),
        echo = FALSE,
        output = "bare",
        env = env_args
    )
    expect_true(j2$status()$successful)
})

test_that("EplusJob$run() forwards env into API engine worker in background mode", {
    skip_on_cran()
    fixture <- testrun__api_fixture()
    on.exit(
        unlink(fixture$directory, recursive = TRUE, expand = FALSE),
        add = TRUE
    )

    old_drop <- Sys.getenv("EPLUSR_TEST_JOB_DROP", unset = NA_character_)
    on.exit(
        if (is.na(old_drop)) {
            Sys.unsetenv("EPLUSR_TEST_JOB_DROP")
        } else {
            Sys.setenv(EPLUSR_TEST_JOB_DROP = old_drop)
        },
        add = TRUE
    )
    Sys.setenv(EPLUSR_TEST_JOB_DROP = "present")

    rec <- file.path(fixture$directory, "job-api-env.rds")
    setup <- local({
        out_file <- rec
        function(api, state) {
            saveRDS(
                list(
                    omp = Sys.getenv("OMP_NUM_THREADS", unset = NA_character_),
                    drop = Sys.getenv(
                        "EPLUSR_TEST_JOB_DROP",
                        unset = NA_character_
                    )
                ),
                out_file
            )
        }
    })

    job <- eplus_job(fixture$model, fixture$weather)
    job$run(
        dir = file.path(fixture$directory, "job_api"),
        wait = FALSE,
        echo = FALSE,
        readvars = FALSE,
        backend = setup,
        output = "bare",
        env = c(OMP_NUM_THREADS = "1", EPLUSR_TEST_JOB_DROP = NA_character_)
    )
    on.exit(if (job$status()$alive) job$kill(), add = TRUE)
    deadline <- Sys.time() + 180
    while (job$status()$alive && Sys.time() < deadline) {
        Sys.sleep(0.1)
    }
    expect_false(job$status()$alive)
    expect_true(job$status()$successful)
    got <- readRDS(rec)
    expect_identical(got$omp, "1")
    expect_identical(got$drop, NA_character_)
})
