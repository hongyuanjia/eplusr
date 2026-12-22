has_hashed_result_file <- function(info) {
    if (is.null(info) || !length(info)) {
        return(FALSE)
    }

    any(vapply(
        info,
        function(x) {
            isTRUE(x$exists) &&
                !is.null(x$hash_algorithm) &&
                x$hash_algorithm %in% c("sha256", "md5") &&
                !is.null(x$hash) &&
                nzchar(x$hash) &&
                !is.null(x$size) &&
                x$size >= 0
        },
        logical(1L)
    ))
}

manifest_file_path <- function(path, manifest_path) {
    if (grepl("^(/|[A-Za-z]:[/\\\\]|[/\\\\]{2})", path)) {
        normalizePath(path, mustWork = FALSE)
    } else {
        normalizePath(file.path(dirname(manifest_path), path), mustWork = FALSE)
    }
}

write_job_manifest <- function(x, path) {
    jsonlite::write_json(
        x,
        path,
        pretty = TRUE,
        auto_unbox = TRUE,
        null = "null",
        na = "null"
    )
}

test_that("save_job() and read_job() round-trip job manifests", {
    skip_on_cran()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CO_Golden-NREL.724666_TMY3.epw"
    )

    job <- eplus_job(path_idf, path_epw)
    path <- tempfile(fileext = ".json")

    expect_equal(save_job(job, path), path)
    expect_true(jsonlite::validate(paste(readLines(path), collapse = "\n")))
    manifest <- jsonlite::fromJSON(
        path,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_named(manifest$inputs, c("model_store", "epw"))

    restored <- read_job(path)
    expect_s3_class(restored, "EplusJob")
    expect_equal(restored$path(), job$path())
    expect_equal(restored$status(), job$status())

    sub_path <- file.path(tempfile("job-rel-"), "job.json")
    save_job(job, sub_path)
    sub_manifest <- jsonlite::fromJSON(
        sub_path,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_identical(
        sub_manifest$inputs$model_store$models[[1L]]$source_path,
        "../1ZoneUncontrolled.idf"
    )
    expect_identical(read_job(sub_path)$path(), job$path())

    invalid <- tempfile(fileext = ".json")
    writeLines('{"format":"eplusr-job"}', invalid)
    expect_error(read_job(invalid), "job manifest")

    invalid_kind <- jsonlite::fromJSON(
        path,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    invalid_kind$inputs$idfs <- "unexpected.idf"
    invalid <- tempfile(fileext = ".json")
    write_job_manifest(invalid_kind, invalid)
    expect_error(read_job(invalid), "job manifest\\$inputs")

    invalid_store <- manifest
    invalid_store$inputs$model_store$models[[1L]]$prepared_path <- NULL
    invalid <- tempfile(fileext = ".json")
    write_job_manifest(invalid_store, invalid)
    expect_error(read_job(invalid), "job manifest\\$inputs\\$model_store")

    invalid_ref <- manifest
    invalid_ref$inputs$model_store$cases[[1L]]$model_id <- 999L
    invalid <- tempfile(fileext = ".json")
    write_job_manifest(invalid_ref, invalid)
    expect_error(read_job(invalid), class = "eplusr_error_job_json_model_store")
})

test_that("completed EplusJob results can be restored from JSON", {
    skip_on_cran()
    skip_if_not_integration()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    # The hash-verification branch changes the ERR file, so work on a private
    # copy of the session-level real output bundle.
    bundle <- copy_latest_output_bundle()
    job <- bundle$job

    path <- file.path(job$output_dir(), "completed_job.json")
    save_job(job, path)

    manifest <- jsonlite::fromJSON(
        path,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_true(has_hashed_result_file(manifest$run$file_info))
    expect_identical(manifest$run$output_dir, ".")
    expect_null(manifest$run$energyplus)

    restored <- read_job(path)
    expect_equal(restored$status(), job$status())
    expect_equal(
        restored$list_files(simplify = TRUE),
        job$list_files(simplify = TRUE)
    )
    expect_s3_class(restored$errors(), "ErrFile")

    err_index <- which(vapply(
        manifest$run$file_info,
        function(x) {
            identical(x$type, "err") && isTRUE(x$exists)
        },
        logical(1L)
    ))[[1L]]
    err_file <- manifest$run$file_info[[err_index]]$path
    cat(
        "\nmodified after save_job()\n",
        file = manifest_file_path(err_file, path),
        append = TRUE
    )

    expect_warning(
        read_job(path),
        class = "eplusr_warning_job_json_file_changed"
    )
    expect_error(
        read_job(path, verify = "error"),
        class = "eplusr_error_job_json_file_changed"
    )
    expect_silent(read_job(path, verify = "ignore"))
})

test_that("EplusGroupJob run state can be restored from JSON", {
    skip_on_cran()
    skip_if_not_integration()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    bundle <- copy_latest_output_bundle()
    path_idf <- bundle$idf_path
    path_epw <- bundle$epw_path
    job <- bundle$job
    result <- get_priv_env(job)$m_job

    group <- group_job(path_idf, path_epw)
    priv <- get_priv_env(group)
    jobs <- pre_job_inputs(
        path_idf,
        path_epw,
        result$output_dir,
        design_day = FALSE,
        eplus = LATEST_EPLUS_VER
    )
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
            "completed",
            list(NULL),
            0L,
            list(result),
            result$start_time,
            result$end_time,
            list(character()),
            list(character())
        )
    )
    priv$m_job <- list(
        jobs = jobs,
        options = list(
            num_parallel = 1L,
            echo = FALSE,
            expand_obj = TRUE,
            readvars = TRUE
        )
    )
    priv$m_log$start_time <- result$start_time
    priv$m_log$end_time <- result$end_time

    path <- tempfile(fileext = ".json")
    save_job(group, path)

    manifest <- jsonlite::fromJSON(
        path,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_true(has_hashed_result_file(
        manifest$run$jobs[[1L]]$result$file_info
    ))
    expect_null(manifest$run$jobs[[1L]]$energyplus_exe)
    expect_null(manifest$run$jobs[[1L]]$result$energyplus)

    invalid_kind <- manifest
    invalid_kind$run$version <- as.character(LATEST_EPLUS_VER)
    invalid <- tempfile(fileext = ".json")
    write_job_manifest(invalid_kind, invalid)
    expect_error(read_job(invalid), class = "eplusr_error_job_json_kind")

    restored <- read_job(path)
    expect_s3_class(restored, "EplusGroupJob")
    expect_equal(restored$status()[1:5], group$status()[1:5])
    expect_equal(restored$status()$job_status$exit_status, 0L)
    expect_identical(
        restored$status()$job_status$version,
        group$status()$job_status$version
    )
    expect_equal(
        restored$list_files(1, simplify = TRUE),
        group$list_files(1, simplify = TRUE)
    )
})

test_that("ParametricJob generated models are snapshotted and restored", {
    skip_on_cran()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    path_epws <- path_eplus_weather(
        LATEST_EPLUS_VER,
        c(
            "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw",
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )
    )

    param <- param_job(path_idf, NULL)
    param$weathers(path_epws, names = c("sf", "golden"))
    param$apply_measure(function(idf, num) idf, num = 1:2, .names = "case")

    path <- tempfile(fileext = ".json")
    save_job(param, path)

    manifest <- jsonlite::fromJSON(
        path,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_length(manifest$inputs$weather_cases, 2L)
    expect_length(manifest$parametric$model_cases, 2L)
    expect_length(manifest$parametric$run_cases, 4L)

    snap_dir <- file.path(
        dirname(path),
        paste0(tools::file_path_sans_ext(basename(path)), "_files"),
        "model_store"
    )
    expect_true(dir.exists(snap_dir))
    expect_length(
        list.files(snap_dir, "\\.idf$", full.names = TRUE, recursive = TRUE),
        3L
    )

    invalid_kind <- manifest
    invalid_kind$parametric <- NULL
    invalid <- tempfile(fileext = ".json")
    write_job_manifest(invalid_kind, invalid)
    expect_error(read_job(invalid), class = "eplusr_error_job_json_kind")

    invalid_weather <- manifest
    invalid_weather$inputs$weather_cases[[1L]]$weather_index <- NULL
    invalid <- tempfile(fileext = ".json")
    write_job_manifest(invalid_weather, invalid)
    expect_error(read_job(invalid), class = "eplusr_error_job_json_kind")

    invalid_run <- manifest
    invalid_run$parametric$run_cases[[1L]]$weather_index <- "bad"
    invalid <- tempfile(fileext = ".json")
    write_job_manifest(invalid_run, invalid)
    expect_error(read_job(invalid), class = "eplusr_error_job_json_kind")

    restored <- read_job(path)
    expect_s3_class(restored, "ParametricJob")
    expect_equal(names(restored$models()), names(param$models()))
    expect_equal(restored$weathers(), param$weathers())
    expect_equal(restored$cases(), param$cases())
    expect_equal(restored$cases("run"), param$cases("run"))
})

test_that("save_job(hash = FALSE), snapshot(hash = FALSE), and vectorized file verification work accurately", {
    skip_on_cran()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    root <- normalizePath(tempfile("eplusr-job-json-vec-"), mustWork = FALSE)
    dir.create(root, recursive = TRUE)
    root <- normalizePath(root, mustWork = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    param <- param_job(path_idf, NULL)
    param$apply_measure(function(idf, num) idf, num = 1:3, .names = "case")

    # 1. JobModelStore$snapshot(hash = FALSE) skips MD5 while keeping size/mtime
    store <- get_priv_env(param)$m_model_store
    snap_nohash <- store$snapshot(
        file.path(root, "snap_nohash"),
        overwrite = TRUE,
        hash = FALSE
    )
    expect_true(all(is.na(snap_nohash$models$signature)))
    expect_true(all(
        !is.na(snap_nohash$models$size) & snap_nohash$models$size > 0
    ))
    expect_true(all(!is.na(snap_nohash$models$mtime)))

    snap_hash <- store$snapshot(
        file.path(root, "snap_hash"),
        overwrite = TRUE,
        hash = TRUE
    )
    expect_true(all(
        !is.na(snap_hash$models$signature) & nzchar(snap_hash$models$signature)
    ))

    # 2. save_job(..., hash = FALSE) validates and round-trips without hashing models
    p_nohash <- file.path(root, "param_nohash.json")
    expect_equal(
        save_job(param, p_nohash, hash = FALSE),
        normalizePath(p_nohash, mustWork = FALSE)
    )
    m_nohash <- jsonlite::fromJSON(
        p_nohash,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_true(all(vapply(
        m_nohash$inputs$model_store$models,
        function(r) is.null(r$signature),
        logical(1L)
    )))
    expect_true(all(vapply(
        m_nohash$inputs$model_store$models,
        function(r) isFALSE(r$has_external),
        logical(1L)
    )))

    restored_nohash <- read_job(p_nohash)
    expect_s3_class(restored_nohash, "ParametricJob")
    expect_equal(
        names(restored_nohash$models()),
        c("case_1", "case_2", "case_3")
    )

    # Restored hash = FALSE store preserves character signature column and re-hashes cleanly
    nh_store <- get_priv_env(restored_nohash)$m_model_store
    expect_type(get_priv_env(nh_store)$m_models$signature, "character")
    expect_silent(sigs_re <- nh_store$case_signatures(ensure = TRUE))
    expect_type(sigs_re, "character")
    expect_false(anyNA(sigs_re))
    expect_true(all(nzchar(sigs_re)))
    expect_silent(
        seed_sig_re <- nh_store$model_signature(
            nh_store$seed_model_id(),
            ensure = TRUE
        )
    )
    expect_true(
        is.character(seed_sig_re) && !is.na(seed_sig_re) && nzchar(seed_sig_re)
    )

    p_rehash <- file.path(root, "param_rehash.json")
    expect_silent(save_job(restored_nohash, p_rehash, hash = TRUE))
    m_rehash <- jsonlite::fromJSON(
        p_rehash,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_true(all(vapply(
        m_rehash$inputs$model_store$models,
        function(r) is.character(r$signature) && nzchar(r$signature),
        logical(1L)
    )))
    # Snapshot conversion of an unsigned manifest preserves untrusted provenance
    r_rehash <- read_job(p_rehash, verify = "error")
    expect_error(
        save_job(
            r_rehash,
            file.path(root, "param_rehash_ref.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # Legacy manifest omitting has_external validates and backfills cleanly
    m_legacy <- m_nohash
    for (k in seq_along(m_legacy$inputs$model_store$models)) {
        m_legacy$inputs$model_store$models[[k]]$has_external <- NULL
    }
    p_legacy <- file.path(root, "param_legacy.json")
    write_job_manifest(m_legacy, p_legacy)
    restored_legacy <- read_job(p_legacy)
    r_store <- get_priv_env(restored_legacy)$m_model_store
    expect_true(all(is.na(get_priv_env(r_store)$m_models$has_external)))
    mat_out <- file.path(root, "leg_mat", paste0("c", 1:3, ".idf"))
    r_store$materialize_cases(mat_out, copy_external = TRUE)
    expect_identical(
        get_priv_env(r_store)$m_models$has_external[2:4],
        c(FALSE, FALSE, FALSE)
    )

    # 3. Public read_job() verification catches modified, missing, and metadata_changed files
    rehash_m1 <- file.path(
        root,
        m_rehash$inputs$model_store$models[[1L]]$prepared_path
    )
    rehash_m2 <- file.path(
        root,
        m_rehash$inputs$model_store$models[[2L]]$prepared_path
    )
    write("! modified", rehash_m1, append = TRUE)
    unlink(rehash_m2)
    cnd_hash <- expect_error(
        read_job(p_rehash, verify = "error"),
        class = "eplusr_error_job_json_file_changed"
    )
    expect_identical(cnd_hash$changes$problem, c("modified", "missing"))
    expect_identical(cnd_hash$changes$type, c("model:seed", "model:case"))

    nohash_m1 <- file.path(
        root,
        m_nohash$inputs$model_store$models[[1L]]$prepared_path
    )
    write("! extra bytes to change size", nohash_m1, append = TRUE)
    cnd_meta <- expect_error(
        read_job(p_nohash, verify = "error"),
        class = "eplusr_error_job_json_file_changed"
    )
    expect_identical(cnd_meta$changes$problem, "metadata_changed")
    expect_identical(cnd_meta$changes$type, "model:seed")
})

test_that("save_job(snapshot = FALSE) skips snapshots, keeps portable references, and guards temp-only models", {
    skip_on_cran()

    parent <- tempfile("eplusr-nosnap-")
    proj <- file.path(parent, "proj")
    raw_dir <- file.path(proj, "data-raw")
    sim_dir <- file.path(proj, "data", "sim")
    model_dir <- file.path(proj, "data", "models")
    dir.create(raw_dir, recursive = TRUE)
    dir.create(sim_dir, recursive = TRUE)
    on.exit(unlink(parent, recursive = TRUE), add = TRUE)

    idf1 <- file.path(raw_dir, "model1.idf")
    idf2 <- file.path(raw_dir, "model2.idf")
    epw_path <- file.path(raw_dir, "weather.epw")
    empty_idf(LATEST_EPLUS_VER)$save(idf1)
    empty_idf(LATEST_EPLUS_VER)$save(idf2)
    writeLines("", epw_path)

    # 1. EplusJob: no <stem>_files created, portable relative reference
    job <- eplus_job(idf1, epw_path)
    job_status <- job$status()
    p_job <- file.path(sim_dir, "single.json")
    expect_equal(
        normalizePath(save_job(job, p_job, snapshot = FALSE, relative = TRUE)),
        normalizePath(p_job)
    )
    expect_false(dir.exists(file.path(sim_dir, "single_files")))

    m_job <- jsonlite::fromJSON(
        p_job,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_identical(
        m_job$inputs$model_store$models[[1L]]$source_path,
        "../../data-raw/model1.idf"
    )
    expect_identical(
        m_job$inputs$model_store$models[[1L]]$prepared_path,
        "../../data-raw/model1.idf"
    )

    # 2. EplusGroupJob: no <stem>_files created, portable relative references
    group <- group_job(c(idf1, idf2), epw_path)
    group_status <- group$status()
    p_grp <- file.path(sim_dir, "group.json")
    save_job(group, p_grp, snapshot = FALSE, relative = TRUE)
    expect_false(dir.exists(file.path(sim_dir, "group_files")))

    m_grp <- jsonlite::fromJSON(
        p_grp,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_identical(
        vapply(
            m_grp$inputs$model_store$models,
            `[[`,
            character(1L),
            "prepared_path"
        ),
        c("../../data-raw/model1.idf", "../../data-raw/model2.idf")
    )

    # 3. ParametricJob: unrun/unsaved temp-only models must error cleanly
    param <- param_job(idf1, epw_path)
    param$apply_measure(function(idf, num) idf, num = 1:2, .names = "old")
    p_unrun <- file.path(sim_dir, "param_unrun.json")
    expect_error(
        save_job(param, p_unrun, snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )
    expect_false(file.exists(p_unrun))
    expect_false(dir.exists(file.path(sim_dir, "param_unrun_files")))

    # Cross-job temp-store guard: a model loaded from another job's temporary
    # store must be rejected by snapshot = FALSE
    job_from_temp <- eplus_job(param$models()[[1L]], epw_path)
    expect_error(
        save_job(
            job_from_temp,
            file.path(sim_dir, "from_temp.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # Re-apply measure (leaving superseded temp models in store) and materialize active cases
    param$apply_measure(function(idf, num) idf, num = 1:2, .names = "case")
    param$save(model_dir)

    p_param <- file.path(sim_dir, "param.json")
    save_job(param, p_param, snapshot = FALSE, relative = TRUE)
    expect_false(dir.exists(file.path(sim_dir, "param_files")))

    m_param <- jsonlite::fromJSON(
        p_param,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_identical(
        vapply(
            m_param$inputs$model_store$models,
            `[[`,
            character(1L),
            "prepared_path"
        ),
        c(
            "../../data-raw/model1.idf",
            "../models/case_1/case_1.idf",
            "../models/case_2/case_2.idf"
        )
    )

    # Custom root encodes paths relative to project root while recording paths_relative_to
    p_param_root <- file.path(sim_dir, "param_root.json")
    expect_error(save_job(
        param,
        p_param_root,
        relative = TRUE,
        root = file.path(proj, "missing_dir")
    ))
    expect_silent(save_job(
        param,
        p_param_root,
        relative = TRUE,
        root = proj,
        snapshot = FALSE
    ))
    expect_false(dir.exists(file.path(sim_dir, "param_root_files")))
    m_param_root <- jsonlite::fromJSON(
        p_param_root,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_identical(m_param_root$paths_relative_to, "../..")
    expect_identical(
        vapply(
            m_param_root$inputs$model_store$models,
            `[[`,
            character(1L),
            "prepared_path"
        ),
        c(
            "data-raw/model1.idf",
            "data/models/case_1/case_1.idf",
            "data/models/case_2/case_2.idf"
        )
    )
    expect_identical(m_param_root$inputs$weather, "data-raw/weather.epw")

    # snapshot = TRUE with custom root keeps <stem>_files beside manifest and encodes relative to root
    p_job_root_snap <- file.path(sim_dir, "single_root_snap.json")
    expect_silent(save_job(
        job,
        p_job_root_snap,
        relative = TRUE,
        root = proj,
        snapshot = TRUE
    ))
    expect_true(dir.exists(file.path(
        sim_dir,
        "single_root_snap_files",
        "model_store"
    )))
    m_job_root_snap <- jsonlite::fromJSON(
        p_job_root_snap,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_identical(m_job_root_snap$paths_relative_to, "../..")
    expect_identical(
        m_job_root_snap$inputs$model_store$models[[1L]]$prepared_path,
        "data/sim/single_root_snap_files/model_store/models/0001/model1.idf"
    )

    # root == dirname(path) matches default paths_relative_to == "."
    p_job_same_root <- file.path(sim_dir, "single_same_root.json")
    expect_silent(save_job(
        job,
        p_job_same_root,
        relative = TRUE,
        root = sim_dir,
        snapshot = FALSE
    ))
    expect_identical(
        jsonlite::fromJSON(
            p_job_same_root,
            simplifyVector = FALSE
        )$paths_relative_to,
        "."
    )

    # Move the whole project and verify all manifests restore cleanly
    # with get_init_idf() output preparation restored on source-backed models
    moved <- file.path(parent, "moved_proj")
    expect_true(file.rename(proj, moved))

    r_param_root_m <- read_job(
        file.path(moved, "data", "sim", "param_root.json"),
        validate = TRUE,
        verify = "error"
    )
    expect_s3_class(r_param_root_m, "ParametricJob")
    expect_equal(names(r_param_root_m$models()), c("case_1", "case_2"))
    expect_s3_class(
        read_job(
            file.path(moved, "data", "sim", "single_root_snap.json"),
            validate = TRUE,
            verify = "error"
        ),
        "EplusJob"
    )

    r_job_m <- read_job(
        file.path(moved, "data", "sim", "single.json"),
        validate = TRUE
    )
    expect_s3_class(r_job_m, "EplusJob")
    expect_identical(
        unname(r_job_m$path("idf")),
        normalizePath(file.path(moved, "data-raw", "model1.idf"))
    )
    expect_equal(r_job_m$status(), job_status)

    r_grp_m <- read_job(
        file.path(moved, "data", "sim", "group.json"),
        validate = TRUE
    )
    expect_s3_class(r_grp_m, "EplusGroupJob")
    expect_equal(r_grp_m$status()[1:5], group_status[1:5])
    expect_equal(nrow(r_grp_m$status()$job_status), 2L)

    r_param_m <- read_job(
        file.path(moved, "data", "sim", "param.json"),
        validate = TRUE
    )
    expect_s3_class(r_param_m, "ParametricJob")
    expect_equal(names(r_param_m$models()), c("case_1", "case_2"))
    expect_equal(r_param_m$cases(), param$cases())
    expect_equal(nrow(r_param_m$cases("run")), nrow(param$cases("run")))
    expect_true(r_param_m$seed()$is_valid_class("Output:SQLite"))
    expect_true(r_param_m$seed()$is_valid_class("Output:VariableDictionary"))

    # Re-saving a restored snapshot = FALSE ParametricJob preserves references and run_path
    p_param2 <- file.path(moved, "data", "sim", "param_resaved.json")
    expect_silent(save_job(
        r_param_m,
        p_param2,
        snapshot = FALSE,
        relative = TRUE
    ))
    expect_false(dir.exists(file.path(
        moved,
        "data",
        "sim",
        "param_resaved_files"
    )))
    m_param2 <- jsonlite::fromJSON(
        p_param2,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_identical(
        vapply(
            m_param2$inputs$model_store$cases,
            `[[`,
            character(1L),
            "run_path"
        ),
        c("../models/case_1/case_1.idf", "../models/case_2/case_2.idf")
    )
    expect_s3_class(read_job(p_param2, validate = TRUE), "ParametricJob")

    # 4. Seed-only ParametricJob (1-EPW and 2-EPW) round-trips cleanly with snapshot = FALSE
    epw2_path <- file.path(moved, "data-raw", "weather2.epw")
    writeLines("", epw2_path)
    moved_idf1 <- file.path(moved, "data-raw", "model1.idf")
    moved_epw1 <- file.path(moved, "data-raw", "weather.epw")

    seed1 <- param_job(moved_idf1, moved_epw1)
    p_seed1 <- file.path(moved, "data", "sim", "seed1.json")
    save_job(seed1, p_seed1, snapshot = FALSE, relative = TRUE)
    r_seed1 <- read_job(p_seed1, validate = TRUE)
    expect_s3_class(r_seed1, "ParametricJob")
    expect_null(with_silent(r_seed1$models()))
    expect_null(with_silent(r_seed1$cases()))
    expect_true(r_seed1$seed()$is_valid_class("Output:SQLite"))

    seed2 <- param_job(moved_idf1, c(moved_epw1, epw2_path))
    p_seed2 <- file.path(moved, "data", "sim", "seed2.json")
    save_job(seed2, p_seed2, snapshot = FALSE, relative = TRUE)
    r_seed2 <- read_job(p_seed2, validate = TRUE)
    expect_s3_class(r_seed2, "ParametricJob")
    expect_null(with_silent(r_seed2$models()))
    expect_null(with_silent(r_seed2$cases()))
    expect_equal(r_seed2$cases("run"), seed2$cases("run"))
})

test_that("save_job(snapshot = FALSE) validates candidate identity, copy_external, and relative materialization", {
    skip_on_cran()

    root <- tempfile("eplusr-nosnap-id-")
    raw_dir <- file.path(root, "raw")
    mat_dir <- file.path(root, "models")
    dir.create(raw_dir, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    # Seed with an external Schedule:File so copy_external = TRUE rewrites paths
    writeLines(c("1", "2"), file.path(raw_dir, "sched.csv"))
    seed_path <- file.path(raw_dir, "seed.idf")
    epw_path <- file.path(raw_dir, "weather.epw")
    seed <- empty_idf(LATEST_EPLUS_VER)
    with_silent(seed$add(
        Building = list(name = "Base"),
        Schedule_File = list("MySched", "", "sched.csv", 1, 0, 8760)
    ))
    seed$save(seed_path, overwrite = TRUE, copy_external = FALSE)
    writeLines("", epw_path)

    set_bldg <- function(idf, nm) {
        idf$set(Building := list(name = nm))
        idf
    }

    # 1. Restoring a snapshot of unmaterialized cases and saving with snapshot = FALSE
    #    must error rather than referencing the previous <stem>_files/model_store/
    p_unmat <- param_job(seed_path, epw_path)
    p_unmat$apply_measure(set_bldg, nm = c("A", "B"), .names = c("low", "high"))
    snap_unmat <- file.path(root, "unmat_snap.json")
    save_job(p_unmat, snap_unmat, snapshot = TRUE)
    r_unmat <- read_job(snap_unmat, validate = TRUE)
    expect_error(
        save_job(r_unmat, file.path(root, "unmat_ref.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 2. Overwriting a materialization directory with another study must be rejected
    #    when re-saving the restored first study with snapshot = FALSE
    p1 <- param_job(seed_path, epw_path)
    p1$apply_measure(
        set_bldg,
        nm = c("Study1_Low", "Study1_High"),
        .names = c("low", "high")
    )
    p1$save(mat_dir, copy_external = TRUE)

    # Legitimate copy_external = TRUE path rewrites must still pass identity validation
    p1_ref <- file.path(root, "p1_ref.json")
    expect_silent(save_job(p1, p1_ref, snapshot = FALSE, relative = TRUE))

    # Restored copy_external = TRUE reference:
    # (a) copy_external = FALSE re-materialization rewrites relative schedules to mat_dir
    r_p1_ref <- read_job(p1_ref, validate = TRUE, verify = "error")
    mat_nocopy <- file.path(root, "models_nocopy")
    r_p1_ref$save(mat_nocopy, copy_external = FALSE)
    expect_false(file.exists(file.path(mat_nocopy, "low", "sched.csv")))
    expect_identical(
        normalizePath(
            with_silent(read_idf(file.path(
                mat_nocopy,
                "low",
                "low.idf"
            )))$object("MySched")$File_Name,
            mustWork = TRUE
        ),
        normalizePath(file.path(mat_dir, "low", "sched.csv"), mustWork = TRUE)
    )

    # (b) Converting a copy_external = TRUE reference to snapshot = TRUE preserves
    #     adjacent relative schedules inside the snapshot directory
    p1_conv_snap <- file.path(root, "p1_conv_snap.json")
    save_job(r_p1_ref, p1_conv_snap, snapshot = TRUE)
    r_p1_conv <- read_job(p1_conv_snap, validate = TRUE, verify = "error")
    conv_mat <- file.path(root, "conv_mat")
    r_p1_conv$save(conv_mat, copy_external = FALSE)
    conv_sched <- normalizePath(
        with_silent(read_idf(file.path(conv_mat, "low", "low.idf")))$object(
            "MySched"
        )$File_Name,
        mustWork = TRUE
    )
    expect_true(startsWith(
        conv_sched,
        normalizePath(
            file.path(root, "p1_conv_snap_files", "model_store"),
            mustWork = TRUE
        )
    ))

    # (c) Byte-identical IDF in another directory with modified relative sched.csv
    #     must be rejected instead of taking the byte-MD5 shortcut
    mat_dir2 <- file.path(root, "models_copy2")
    r_p1_ref$save(mat_dir2, copy_external = TRUE)
    writeLines(c("9", "9"), file.path(mat_dir2, "low", "sched.csv"))
    expect_error(
        save_job(
            r_p1_ref,
            file.path(root, "p1_mod_sched.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    p1_snap <- file.path(root, "p1_snap.json")
    save_job(p1, p1_snap, snapshot = TRUE)
    r_p1 <- read_job(p1_snap, validate = TRUE)

    p2 <- param_job(seed_path, epw_path)
    p2$apply_measure(
        set_bldg,
        nm = c("Study2_Low", "Study2_High"),
        .names = c("low", "high")
    )
    p2$save(mat_dir, copy_external = TRUE)

    expect_error(
        save_job(r_p1, file.path(root, "p1_stale.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )
    expect_error(
        save_job(p1, file.path(root, "p1_live_stale.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 3. Relative materialization paths normalized with mustWork = TRUE survive setwd()
    rel_work <- file.path(root, "work")
    other_wd <- file.path(root, "other")
    dir.create(rel_work)
    dir.create(other_wd)
    ori_wd <- getwd()
    on.exit(setwd(ori_wd), add = TRUE)

    setwd(rel_work)
    p2$save("rel_models")
    setwd(other_wd)
    p2_rel <- file.path(root, "p2_rel.json")
    expect_silent(save_job(p2, p2_rel, snapshot = FALSE, relative = TRUE))
    expect_identical(
        vapply(
            jsonlite::fromJSON(
                p2_rel,
                simplifyVector = FALSE,
                simplifyDataFrame = FALSE,
                simplifyMatrix = FALSE
            )$inputs$model_store$cases,
            `[[`,
            character(1L),
            "run_path"
        ),
        c("work/rel_models/low/low.idf", "work/rel_models/high/high.idf")
    )
})

test_that("save_job(snapshot = FALSE) enforces hash, canonical, result-run, and temp-strip guards", {
    skip_on_cran()

    root <- tempfile("eplusr-nosnap-guards-")
    raw_dir <- file.path(root, "raw")
    dir.create(raw_dir, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    epw_path <- file.path(raw_dir, "weather.epw")
    epw2_path <- file.path(raw_dir, "weather2.epw")
    writeLines("", epw_path)
    writeLines("", epw2_path)

    mock_eplus_run <- function(model, output_dir = NULL, ...) {
        od <- output_dir %||% dirname(model)
        list(
            version = LATEST_EPLUS_VER,
            energyplus = NULL,
            start_time = current(),
            end_time = current(),
            exit_status = 0L,
            output_dir = normalizePath(od, mustWork = FALSE),
            file = list(idf = basename(model), epw = NA_character_),
            run = data.table()
        )
    }

    # 1. Restored hash = FALSE manifests (reference or snapshot) reject snapshot = FALSE
    #    re-save even when unchanged because cryptographic model signatures are absent
    seed_deg <- empty_idf(LATEST_EPLUS_VER)
    with_silent(seed_deg$add(Building = list(name = "Bldg", north_axis = 0)))
    seed_deg_path <- file.path(raw_dir, "seed_deg.idf")
    seed_deg$save(seed_deg_path, overwrite = TRUE)

    p_deg <- param_job(seed_deg_path, epw_path)
    p_deg$param(
        Building := list(north_axis = c(40, 50)),
        .case_names = c("c1", "c2")
    )
    deg_dir <- file.path(root, "deg_models")
    p_deg$save(deg_dir)

    p_deg_nohash <- file.path(root, "deg_nohash.json")
    save_job(p_deg, p_deg_nohash, snapshot = FALSE, hash = FALSE)
    r_deg_nohash <- read_job(p_deg_nohash, verify = "error")
    expect_error(
        save_job(
            r_deg_nohash,
            file.path(root, "deg_nohash_resave.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    p_deg_snap <- file.path(root, "deg_snap_nohash.json")
    save_job(p_deg, p_deg_snap, snapshot = TRUE, hash = FALSE)
    r_deg_snap <- read_job(p_deg_snap, verify = "error")
    expect_error(
        save_job(
            r_deg_snap,
            file.path(root, "deg_snap_resave.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 2. Completed EplusJob saved with hash = FALSE in a separate run directory
    #    must not establish a trusted baseline after restoring a modified run IDF
    run_a_dir <- file.path(root, "run_a")
    dir.create(run_a_dir)
    job_a <- eplus_job(seed_deg_path, epw_path)
    local_mocked_bindings(energyplus = mock_eplus_run)
    job_a$run(dir = run_a_dir, echo = FALSE)
    p_a <- file.path(run_a_dir, "job_a.json")
    save_job(job_a, p_a, snapshot = FALSE, hash = FALSE)

    # Freshly re-running an unchanged hash = FALSE restored job unlocks snapshot = FALSE,
    # whereas bridging through snapshot = TRUE without re-running preserves unsigned provenance
    r_a_clean <- read_job(p_a, verify = "error")
    reload(r_a_clean)
    expect_error(
        save_job(
            r_a_clean,
            file.path(run_a_dir, "job_a_unrun_resave.json"),
            snapshot = FALSE,
            hash = TRUE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )
    p_a_bridge <- file.path(run_a_dir, "job_a_bridge.json")
    save_job(r_a_clean, p_a_bridge, snapshot = TRUE, hash = TRUE)
    expect_error(
        save_job(
            read_job(p_a_bridge, verify = "error"),
            file.path(run_a_dir, "job_a_bridge_ref.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )
    run_a_fresh <- file.path(root, "run_a_fresh")
    dir.create(run_a_fresh)
    r_a_clean$run(dir = run_a_fresh, echo = FALSE)
    p_a_fresh <- file.path(run_a_fresh, "job_a_fresh.json")
    expect_silent(save_job(r_a_clean, p_a_fresh, snapshot = FALSE, hash = TRUE))
    expect_s3_class(
        read_job(p_a_fresh, validate = TRUE, verify = "error"),
        "EplusJob"
    )

    # Freshly re-running in the original run directory unlocks snapshot = FALSE
    # and retains refreshed trusted evidence so subsequent tampering blocks snapshot = TRUE too
    r_a_same <- read_job(p_a, verify = "error")
    r_a_same$run(dir = run_a_dir, echo = FALSE)
    p_a_same <- file.path(run_a_dir, "job_a_same.json")
    expect_silent(save_job(r_a_same, p_a_same, snapshot = FALSE, hash = TRUE))
    expect_s3_class(
        read_job(p_a_same, validate = TRUE, verify = "error"),
        "EplusJob"
    )

    run_a_idf <- with_silent(read_idf(file.path(run_a_dir, "seed_deg.idf")))
    run_a_idf$set(
        Building := list(
            name = "Bldg_Modified_Longer_Than_Column_Padding",
            north_axis = 77
        )
    )
    run_a_idf$save(file.path(run_a_dir, "seed_deg.idf"), overwrite = TRUE)
    expect_error(
        save_job(
            r_a_same,
            file.path(run_a_dir, "job_a_same_tampered_ref.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )
    expect_error(
        save_job(
            r_a_same,
            file.path(run_a_dir, "job_a_same_tampered_snap.json"),
            snapshot = TRUE
        ),
        class = "eplusr_error_job_json_file_changed"
    )
    expect_error(
        read_job(p_a, verify = "error"),
        class = "eplusr_error_job_json_file_changed"
    )
    r_a <- read_job(p_a, verify = "ignore")
    expect_error(
        save_job(
            r_a,
            file.path(run_a_dir, "job_a_resave.json"),
            snapshot = FALSE,
            hash = TRUE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 3. Completed EplusJob saved with hash = TRUE when run_path == source_path
    #    with an external schedule must not establish a trusted baseline after
    #    modifying the IDF and restoring with verify = "warn" / "ignore"
    same_dir <- file.path(root, "same_dir")
    dir.create(same_dir)
    writeLines(c("1", "2"), file.path(same_dir, "sched.csv"))
    same_idf_path <- file.path(same_dir, "same.idf")
    same_idf <- empty_idf(LATEST_EPLUS_VER)
    with_silent(same_idf$add(
        Building = list(name = "SameBldg", north_axis = 0),
        Schedule_File = list("SameSched", "", "sched.csv", 1L, 0L, 8760L)
    ))
    same_idf$save(same_idf_path, overwrite = TRUE, copy_external = FALSE)
    job_b <- eplus_job(same_idf_path, epw_path)
    job_b$run(dir = same_dir, copy_external = FALSE, echo = FALSE)
    p_b <- file.path(same_dir, "job_b.json")
    save_job(job_b, p_b, snapshot = FALSE, hash = TRUE)

    mod_b <- with_silent(read_idf(same_idf_path))
    mod_b$set(Building := list(north_axis = 77))
    mod_b$save(same_idf_path, overwrite = TRUE, copy_external = FALSE)
    expect_error(
        read_job(p_b, verify = "error"),
        class = "eplusr_error_job_json_file_changed"
    )
    expect_warning(
        r_b <- read_job(p_b, verify = "warn"),
        class = "eplusr_warning_job_json_file_changed"
    )
    expect_error(
        save_job(
            r_b,
            file.path(same_dir, "job_b_resave.json"),
            snapshot = FALSE,
            hash = TRUE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 4. Overwritten simulation directory must reject snapshot = FALSE instead
    #    of falling back to the first job's source_path, for both EplusJob and
    #    shared-model cases
    ov_src1 <- file.path(root, "ov1", "model.idf")
    ov_src2 <- file.path(root, "ov2", "model.idf")
    ov_sim <- file.path(root, "ov_sim")
    dir.create(dirname(ov_src1))
    dir.create(dirname(ov_src2))
    dir.create(ov_sim)
    idf_ov1 <- empty_idf(LATEST_EPLUS_VER)
    with_silent(idf_ov1$add(Building = list(name = "Job1", north_axis = 0)))
    idf_ov1$save(ov_src1, overwrite = TRUE)
    idf_ov2 <- empty_idf(LATEST_EPLUS_VER)
    with_silent(idf_ov2$add(Building = list(name = "Job2", north_axis = 90)))
    idf_ov2$save(ov_src2, overwrite = TRUE)

    j_ov1 <- eplus_job(ov_src1, epw_path)
    j_ov2 <- eplus_job(ov_src2, epw_path)
    j_ov1$run(dir = ov_sim, echo = FALSE)
    j_ov2$run(dir = ov_sim, echo = FALSE)
    expect_error(
        save_job(j_ov1, file.path(ov_sim, "ov1.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # Shared model across 2 weather cases: overwriting only case 2 must reject export
    p_shared <- param_job(ov_src1, c(epw_path, epw2_path))
    p_shared$apply_measure(function(idf, x) idf, x = 1L, .names = "m1")
    shared_sim <- file.path(root, "shared_sim")
    local_mocked_bindings(
        run_sim_event_loop = function(state) {
            jobs <- data.table::copy(state$jobs)
            n_j <- nrow(jobs)
            now <- current()
            res <- lapply(seq_len(n_j), function(k) {
                mock_eplus_run(jobs$model[[k]], dirname(jobs$model[[k]]))
            })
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
                    rep.int("completed", n_j),
                    vector("list", n_j),
                    rep.int(0L, n_j),
                    res,
                    rep(now, n_j),
                    rep(now, n_j),
                    replicate(n_j, character(), simplify = FALSE),
                    replicate(n_j, character(), simplify = FALSE)
                )
            )
            list(jobs = jobs, options = state$options)
        }
    )
    p_shared$run(dir = shared_sim, echo = FALSE)
    idf_ov2$save(
        get_priv_env(p_shared)$m_job$jobs$model[[2L]],
        overwrite = TRUE
    )
    expect_error(
        save_job(
            p_shared,
            file.path(shared_sim, "shared.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # Running generated cases of a hash = FALSE restored ParametricJob never
    # unlocks the unexecuted seed model, whereas running all models of a
    # hash = FALSE restored EplusGroupJob unlocks snapshot = FALSE.
    deg_fresh_dir <- file.path(root, "deg_fresh")
    r_deg_nohash$run(dir = deg_fresh_dir, echo = FALSE)
    expect_error(
        save_job(
            r_deg_nohash,
            file.path(deg_fresh_dir, "deg_fresh.json"),
            snapshot = FALSE,
            hash = TRUE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    grp_nohash <- group_job(c(seed_deg_path, ov_src1), epw_path)
    p_grp_nohash <- file.path(root, "grp_nohash.json")
    save_job(grp_nohash, p_grp_nohash, snapshot = FALSE, hash = FALSE)
    r_grp_nohash <- read_job(p_grp_nohash, verify = "error")
    expect_error(
        save_job(
            r_grp_nohash,
            file.path(root, "grp_nohash_unrun.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )
    r_grp_nohash$run(dir = file.path(root, "grp_fresh"), echo = FALSE)
    p_grp_fresh <- file.path(root, "grp_fresh", "grp_fresh.json")
    expect_silent(save_job(
        r_grp_nohash,
        p_grp_fresh,
        snapshot = FALSE,
        hash = TRUE
    ))
    expect_s3_class(
        read_job(p_grp_fresh, validate = TRUE, verify = "error"),
        "EplusGroupJob"
    )

    # 5. Completed EplusJob with copy_external = FALSE prefers portable relative
    #    source_path so relocating the project keeps external schedules valid on rerun
    rel_proj <- file.path(root, "ext_proj")
    rel_raw <- file.path(rel_proj, "raw")
    rel_sim <- file.path(rel_proj, "sim")
    dir.create(rel_raw, recursive = TRUE)
    dir.create(rel_sim, recursive = TRUE)
    writeLines(c("1", "1"), file.path(rel_raw, "sched.csv"))
    rel_idf_path <- file.path(rel_raw, "model.idf")
    rel_idf <- empty_idf(LATEST_EPLUS_VER)
    with_silent(rel_idf$add(
        Building = list(name = "RelExt"),
        Schedule_File = list("RelSched", "", "sched.csv", 1L, 0L, 8760L)
    ))
    rel_idf$save(rel_idf_path, overwrite = TRUE, copy_external = FALSE)
    j_rel <- eplus_job(rel_idf_path, epw_path)
    j_rel$run(dir = rel_sim, copy_external = FALSE, echo = FALSE)
    p_rel <- file.path(rel_sim, "job.json")
    save_job(j_rel, p_rel, snapshot = FALSE, relative = TRUE)
    m_rel <- jsonlite::fromJSON(
        p_rel,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_identical(
        m_rel$inputs$model_store$models[[1L]]$prepared_path,
        "../raw/model.idf"
    )

    rel_moved <- file.path(root, "ext_proj_moved")
    expect_true(file.rename(rel_proj, rel_moved))
    r_rel <- read_job(
        file.path(rel_moved, "sim", "job.json"),
        validate = TRUE,
        verify = "error"
    )
    launched_rel <- NULL
    local_mocked_bindings(
        energyplus = function(model, output_dir = NULL, ...) {
            launched_rel <<- model
            mock_eplus_run(model, output_dir)
        }
    )
    r_rel$run(
        dir = file.path(rel_moved, "rerun"),
        copy_external = FALSE,
        echo = FALSE
    )
    expect_identical(
        normalizePath(
            with_silent(read_idf(launched_rel))$object("RelSched")$File_Name,
            mustWork = TRUE
        ),
        normalizePath(file.path(rel_moved, "raw", "sched.csv"), mustWork = TRUE)
    )

    # 6. Running an EplusJob created from another job's temp store into a
    #    persistent dir strips the temp source_path from manifest and restored paths
    persist_dir <- file.path(root, "persist_run")
    dir.create(persist_dir)
    job_tmp_src <- eplus_job(p_deg$models()[[1L]], epw_path)
    local_mocked_bindings(energyplus = mock_eplus_run)
    job_tmp_src$run(dir = persist_dir, echo = FALSE)
    p_persist <- file.path(persist_dir, "persist.json")
    save_job(job_tmp_src, p_persist, snapshot = FALSE, relative = TRUE)
    m_persist <- jsonlite::fromJSON(
        p_persist,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_null(m_persist$inputs$model_store$models[[1L]]$source_path)
    r_persist <- read_job(p_persist, validate = TRUE, verify = "error")
    expect_identical(
        unname(r_persist$path("idf")),
        normalizePath(file.path(persist_dir, "c1.idf"), mustWork = TRUE)
    )
    default_persist <- save_job(r_persist)
    expect_identical(
        default_persist,
        normalizePath(
            file.path(persist_dir, "eplusr-job.json"),
            mustWork = TRUE
        )
    )
    expect_true(file.exists(default_persist))

    # 7. Changed hashed source_path (0 -> 30) triggers verify and refuses snapshot = FALSE re-save
    p_seed_hash <- file.path(root, "seed_hashed.json")
    p_seed_only <- param_job(seed_deg_path, epw_path)
    save_job(p_seed_only, p_seed_hash, snapshot = FALSE, hash = TRUE)

    seed_deg$set(Building := list(north_axis = 30))
    seed_deg$save(seed_deg_path, overwrite = TRUE)

    expect_error(
        read_job(p_seed_hash, verify = "error"),
        class = "eplusr_error_job_json_file_changed"
    )
    expect_warning(
        r_seed_changed <- read_job(p_seed_hash, verify = "warn"),
        class = "eplusr_warning_job_json_file_changed"
    )
    expect_error(
        save_job(
            r_seed_changed,
            file.path(root, "seed_changed_resave.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 8. Canonical comparison rejects A/sched.csv vs B/sched.csv (same basename)
    dir_a <- file.path(raw_dir, "A")
    dir_b <- file.path(raw_dir, "B")
    dir.create(dir_a)
    dir.create(dir_b)
    writeLines(c("1", "1"), file.path(dir_a, "sched.csv"))
    writeLines(c("0", "0"), file.path(dir_b, "sched.csv"))

    ext_idf <- empty_idf(LATEST_EPLUS_VER)
    with_silent(ext_idf$add(
        Building = list(name = "ExtBldg"),
        Schedule_File = list("MySched", "", "A/sched.csv", 1, 0, 8760)
    ))
    ext_path <- file.path(raw_dir, "ext_model.idf")
    ext_idf$save(ext_path, overwrite = TRUE, copy_external = FALSE)
    job_ext <- eplus_job(ext_path, epw_path)

    ext_idf$set(Schedule_File := list(file_name = "B/sched.csv"))
    ext_idf$save(ext_path, overwrite = TRUE, copy_external = FALSE)
    expect_error(
        save_job(
            job_ext,
            file.path(root, "ext_mismatch.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 9. Canonical comparison preserves case for PythonPlugin:Instance class names
    py_idf <- empty_idf(LATEST_EPLUS_VER)
    with_silent(py_idf$add(
        Building = list(name = "PyBldg"),
        PythonPlugin_Instance = list("Inst1", "No", "my_mod", "MyPluginClass")
    ))
    py_path <- file.path(raw_dir, "py_model.idf")
    py_idf$save(py_path, overwrite = TRUE, copy_external = FALSE)
    job_py <- eplus_job(py_path, epw_path)

    py_idf$set(
        PythonPlugin_Instance := list(plugin_class_name = "mypluginclass")
    )
    py_idf$save(py_path, overwrite = TRUE, copy_external = FALSE)
    expect_error(
        save_job(
            job_py,
            file.path(root, "py_case_mismatch.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 10. Unchanged symlinked schedule with different target basename is accepted
    shared_dir <- file.path(root, "shared")
    dir.create(shared_dir)
    target_csv <- file.path(shared_dir, "real_schedule_target.csv")
    writeLines(c("1", "2"), target_csv)
    link_csv <- file.path(raw_dir, "sched_link.csv")
    if (isTRUE(suppressWarnings(file.symlink(target_csv, link_csv)))) {
        sym_idf <- empty_idf(LATEST_EPLUS_VER)
        with_silent(sym_idf$add(
            Building = list(name = "SymBldg"),
            Schedule_File = list("SymSched", "", "sched_link.csv", 1, 0, 8760)
        ))
        sym_path <- file.path(raw_dir, "sym_model.idf")
        sym_idf$save(sym_path, overwrite = TRUE, copy_external = FALSE)
        job_sym <- eplus_job(sym_path, epw_path)
        expect_silent(save_job(
            job_sym,
            file.path(root, "sym_ok.json"),
            snapshot = FALSE
        ))
    }
})

test_that("save_job(snapshot = FALSE) restores completed outputs and runs unrun restored jobs", {
    skip_on_cran()
    skip_if_not_integration()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    parent <- tempfile("eplusr-nosnap-run-")
    proj <- file.path(parent, "proj")
    raw_dir <- file.path(proj, "data-raw")
    sim_single <- file.path(proj, "data", "sim", "single")
    sim_group <- file.path(proj, "data", "sim", "group")
    sim_param <- file.path(proj, "data", "sim", "param")
    dir.create(raw_dir, recursive = TRUE)
    dir.create(sim_single, recursive = TRUE)
    dir.create(sim_group, recursive = TRUE)
    dir.create(sim_param, recursive = TRUE)
    on.exit(unlink(parent, recursive = TRUE), add = TRUE)

    # Use a 1-day RunPeriod copy of 1ZoneUncontrolled.idf (lacks Output:SQLite and
    # Output:VariableDictionary on disk) for fast full output generation
    seed_idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf",
        strict = TRUE
    ))
    seed_idf$set(
        RunPeriod := list(
            begin_month = 1L,
            begin_day_of_month = 1L,
            end_month = 1L,
            end_day_of_month = 1L
        )
    )
    idf_path <- file.path(raw_dir, "model.idf")
    seed_idf$save(idf_path)
    epw_path <- file.path(raw_dir, "weather.epw")
    expect_true(file.copy(
        path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        ),
        epw_path
    ))

    # 1. Completed EplusJob, EplusGroupJob, and ParametricJob
    job <- eplus_job(idf_path, epw_path)
    p_unrun_single <- file.path(sim_single, "unrun_job.json")
    save_job(job, p_unrun_single, snapshot = FALSE, relative = TRUE)
    job$run(dir = sim_single, echo = FALSE)
    p_single <- file.path(sim_single, "job.json")
    save_job(job, p_single, snapshot = FALSE, relative = TRUE, hash = TRUE)
    expect_false(dir.exists(file.path(sim_single, "job_files")))

    group <- group_job(idf_path, epw_path)
    p_unrun_group <- file.path(sim_group, "unrun_group.json")
    save_job(group, p_unrun_group, snapshot = FALSE, relative = TRUE)
    group$run(dir = sim_group, echo = FALSE)
    p_group <- file.path(sim_group, "group.json")
    save_job(group, p_group, snapshot = FALSE, relative = TRUE, hash = TRUE)
    expect_false(dir.exists(file.path(sim_group, "group_files")))

    param <- param_job(idf_path, epw_path)
    param$apply_measure(function(idf, num) idf, num = 1:2, .names = "case")
    param$run(dir = sim_param, echo = FALSE)
    p_param <- file.path(sim_param, "param.json")
    save_job(param, p_param, snapshot = FALSE, relative = TRUE, hash = TRUE)
    expect_false(dir.exists(file.path(sim_param, "param_files")))

    # Move entire project before restoring to verify portability + representative outputs
    moved <- file.path(parent, "moved_proj")
    expect_true(file.rename(proj, moved))

    r_job <- read_job(
        file.path(moved, "data", "sim", "single", "job.json"),
        validate = TRUE,
        verify = "error"
    )
    expect_true(r_job$status()$successful)
    expect_s3_class(r_job$errors(), "ErrFile")
    expect_gt(nrow(r_job$report_data()), 0L)

    r_grp <- read_job(
        file.path(moved, "data", "sim", "group", "group.json"),
        validate = TRUE,
        verify = "error"
    )
    expect_true(r_grp$status()$successful)
    expect_gt(nrow(r_grp$tabular_data()), 0L)
    expect_gt(nrow(r_grp$read_rdd()), 0L)

    r_param <- read_job(
        file.path(moved, "data", "sim", "param", "param.json"),
        validate = TRUE,
        verify = "error"
    )
    expect_true(r_param$status()$successful)
    expect_equal(r_param$cases(), param$cases())
    expect_gt(nrow(r_param$report_data()), 0L)
    expect_equal(unique(r_param$read_mdd()$case), c("case_1", "case_2"))

    # 2. Restored unrun jobs (snapshot = FALSE) must preserve get_init_idf() output
    #    preparation and allow subsequent snapshot = FALSE after in-place execution
    r_unrun_grp <- read_job(
        file.path(moved, "data", "sim", "group", "unrun_group.json"),
        validate = TRUE
    )
    r_unrun_grp$run(dir = file.path(moved, "rerun_group"), echo = FALSE)
    expect_true(r_unrun_grp$status()$successful)
    expect_gt(nrow(r_unrun_grp$report_data()), 0L)

    r_unrun_job <- read_job(
        file.path(moved, "data", "sim", "single", "unrun_job.json"),
        validate = TRUE,
        verify = "error"
    )
    r_unrun_job$run(echo = FALSE)
    expect_true(r_unrun_job$status()$successful)
    expect_gt(nrow(r_unrun_job$report_data()), 0L)
    expect_s3_class(r_unrun_job$read_rdd(), "RddFile")
    expect_s3_class(r_unrun_job$read_mdd(), "MddFile")
    p_unrun_after <- file.path(
        moved,
        "data",
        "sim",
        "single",
        "unrun_after_inplace.json"
    )
    expect_silent(save_job(
        r_unrun_job,
        p_unrun_after,
        snapshot = FALSE,
        relative = TRUE
    ))
    expect_s3_class(
        read_job(p_unrun_after, validate = TRUE, verify = "error"),
        "EplusJob"
    )

    # Regenerating parametric cases from restored seed must also keep SQLite/RDD/MDD
    r_param$apply_measure(function(idf, num) idf, num = 1L, .names = "regen")
    r_param$run(dir = file.path(moved, "rerun_param"), echo = FALSE)
    expect_true(r_param$status()$successful)
    expect_gt(nrow(r_param$report_data()), 0L)

    # 3. Restored unrun snapshot = FALSE job with relative Schedule:File and
    #    pre-existing Output:SQLite/Output:VariableDictionary (sql = FALSE, dict = FALSE)
    #    must resolve relative external deps against dirname(source_path) AND restore
    #    output objects if the source is regenerated without them.
    ext_dir <- file.path(moved, "ext_src")
    dir.create(ext_dir)
    writeLines(rep.int("1", 8760L), file.path(ext_dir, "sched.csv"))

    ext_idf_path <- file.path(ext_dir, "model_ext.idf")
    expect_true(file.copy(
        path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf",
            strict = TRUE
        ),
        ext_idf_path
    ))
    ext_idf <- read_idf(ext_idf_path)
    ext_idf$set(
        RunPeriod := list(
            begin_month = 1L,
            begin_day_of_month = 1L,
            end_month = 1L,
            end_day_of_month = 1L
        )
    )
    with_silent(ext_idf$add(
        Schedule_File = list("ExtSched", "", "sched.csv", 1L, 0L, 8760L)
    ))
    ext_idf_no_out <- ext_idf$clone(deep = TRUE)
    with_silent(ext_idf$add(Output_SQLite = list("SimpleAndTabular")))
    if (!ext_idf$is_valid_class("Output:VariableDictionary")) {
        with_silent(ext_idf$add(Output_VariableDictionary = list("IDF")))
    }
    ext_idf$save(ext_idf_path, overwrite = TRUE, copy_external = FALSE)
    moved_epw <- file.path(moved, "data-raw", "weather.epw")

    job_ext <- eplus_job(ext_idf_path, moved_epw)
    p_ext_unrun <- file.path(moved, "ext_unrun.json")
    save_job(job_ext, p_ext_unrun, snapshot = FALSE, relative = TRUE)
    m_ext <- jsonlite::fromJSON(
        p_ext_unrun,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_false(isTRUE(m_ext$inputs$model_store$models[[1L]]$sql))
    expect_false(isTRUE(m_ext$inputs$model_store$models[[1L]]$dict))

    r_ext <- read_job(p_ext_unrun, validate = TRUE, verify = "error")
    r_ext$run(
        dir = file.path(moved, "rerun_ext"),
        copy_external = FALSE,
        echo = FALSE
    )
    expect_true(r_ext$status()$successful)
    expect_gt(nrow(r_ext$report_data()), 0L)

    # Regenerate source without Output:SQLite: verify flags the change, and
    # verify = "ignore" restores Output:SQLite before run
    ext_idf_no_out$save(ext_idf_path, overwrite = TRUE, copy_external = FALSE)
    expect_error(
        read_job(p_ext_unrun, verify = "error"),
        class = "eplusr_error_job_json_file_changed"
    )
    r_ext_regen <- read_job(p_ext_unrun, verify = "ignore")
    r_ext_regen$run(
        dir = file.path(moved, "rerun_ext_regen"),
        copy_external = FALSE,
        echo = FALSE
    )
    expect_true(r_ext_regen$status()$successful)
    expect_gt(nrow(r_ext_regen$report_data()), 0L)
    expect_s3_class(r_ext_regen$read_rdd(), "RddFile")
})

test_that("save_job() preserves positional compatibility, Python plugin parity/identity, trust guards, and relocated deps", {
    skip_on_cran()

    root <- tempfile("eplusr-job-json-reg-")
    raw_dir <- file.path(root, "raw")
    dir.create(raw_dir, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    epw_path <- file.path(raw_dir, "weather.epw")
    writeLines("", epw_path)

    base_idf <- empty_idf(LATEST_EPLUS_VER)
    with_silent(base_idf$add(Building = list(name = "Base", north_axis = 0)))
    base_path <- file.path(raw_dir, "base.idf")
    base_idf$save(base_path, overwrite = TRUE)

    # 1. S1: v0.18.0 5-argument positional signature (x, path, overwrite, relative, hash)
    job_pos <- eplus_job(base_path, epw_path)
    p_pos <- file.path(root, "pos_compat.json")
    expect_silent(save_job(job_pos, p_pos, FALSE, TRUE, FALSE))
    expect_true(dir.exists(file.path(root, "pos_compat_files", "model_store")))
    m_pos <- jsonlite::fromJSON(
        p_pos,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_null(m_pos$inputs$model_store$models[[1L]]$signature)
    expect_identical(m_pos$paths_relative_to, ".")

    # 2. S2 & P4: Local Python plugin snapshot parity after copy_external = FALSE
    #    and identity rejection when copied local .py contents change
    py_dir <- file.path(root, "py_proj")
    dir.create(py_dir)
    py_file <- file.path(py_dir, "my_plugin.py")
    writeLines("class MyCtrl:\n    val = 1\n", py_file)
    py_idf <- empty_idf(LATEST_EPLUS_VER)
    with_silent(py_idf$add(
        Building = list(name = "PyBldg", north_axis = 0),
        PythonPlugin_SearchPaths = list(
            "PyPaths",
            "Yes",
            "Yes",
            "Yes",
            normalizePath(py_dir, mustWork = TRUE)
        ),
        PythonPlugin_Instance = list("Ctrl1", "No", "my_plugin", "MyCtrl")
    ))
    py_seed_path <- file.path(py_dir, "py_seed.idf")
    py_idf$save(py_seed_path, overwrite = TRUE, copy_external = FALSE)

    p_py <- param_job(py_seed_path, epw_path)
    p_py$param(
        Building := list(north_axis = c(10, 20)),
        .case_names = c("p1", "p2")
    )
    py_mat <- file.path(py_dir, "mat")
    p_py$save(py_mat, copy_external = TRUE)
    expect_true(file.exists(file.path(py_mat, "p1", "my_plugin.py")))

    p_py_ref <- file.path(py_dir, "py_ref.json")
    expect_silent(save_job(p_py, p_py_ref, snapshot = FALSE))

    # Direct snapshot vs $save(copy_external = FALSE) followed by snapshot must match
    r_py_direct <- read_job(p_py_ref, verify = "error")
    p_py_snap1 <- file.path(py_dir, "py_snap_direct.json")
    save_job(r_py_direct, p_py_snap1, snapshot = TRUE)
    snap1_py <- list.files(
        file.path(py_dir, "py_snap_direct_files", "model_store"),
        pattern = "^my_plugin\\.py$",
        recursive = TRUE
    )

    r_py_after_nocopy <- read_job(p_py_ref, verify = "error")
    r_py_after_nocopy$save(
        file.path(py_dir, "nocopy_mat"),
        copy_external = FALSE
    )
    p_py_snap2 <- file.path(py_dir, "py_snap_after.json")
    save_job(r_py_after_nocopy, p_py_snap2, snapshot = TRUE)
    snap2_py <- list.files(
        file.path(py_dir, "py_snap_after_files", "model_store"),
        pattern = "^my_plugin\\.py$",
        recursive = TRUE
    )
    expect_true(length(snap1_py) >= 2L)
    expect_identical(snap2_py, snap1_py)

    # P4: Replacing copied local .py plugin content (with same module & class name)
    #     blocks snapshot = FALSE while unchanged local .py & stdlib modules pass
    py_loc_dir <- file.path(root, "py_local")
    dir.create(py_loc_dir)
    writeLines(
        "class LocalCtrl:\n    val = 1\n",
        file.path(py_loc_dir, "local_plug.py")
    )
    py_loc_idf <- empty_idf(LATEST_EPLUS_VER)
    with_silent(py_loc_idf$add(
        Building = list(name = "PyLoc", north_axis = 0),
        PythonPlugin_Instance = list("Loc1", "No", "local_plug", "LocalCtrl"),
        PythonPlugin_Instance = list("Std1", "No", "json", "JSONDecoder")
    ))
    py_loc_path <- file.path(py_loc_dir, "model.idf")
    py_loc_idf$save(py_loc_path, overwrite = TRUE, copy_external = FALSE)

    make_mock_res <- function(model, output_dir, exit_status = 0L) {
        od <- output_dir %||% dirname(model)
        list(
            version = LATEST_EPLUS_VER,
            energyplus = NULL,
            start_time = current(),
            end_time = current(),
            exit_status = as.integer(exit_status),
            output_dir = normalizePath(od, mustWork = FALSE),
            file = list(idf = basename(model), epw = NA_character_),
            run = data.table()
        )
    }

    job_py_loc <- eplus_job(py_loc_path, epw_path)
    py_run_dir <- file.path(root, "py_local_run")
    dir.create(py_run_dir)
    local_mocked_bindings(
        energyplus = function(model, output_dir = NULL, ...) {
            make_mock_res(model, output_dir, 0L)
        }
    )
    job_py_loc$run(dir = py_run_dir, copy_external = TRUE, echo = FALSE)
    expect_true(file.exists(file.path(py_run_dir, "local_plug.py")))
    expect_silent(save_job(
        job_py_loc,
        file.path(py_run_dir, "py_ok.json"),
        snapshot = FALSE
    ))

    writeLines(
        "class LocalCtrl:\n    val = 999\n",
        file.path(py_run_dir, "local_plug.py")
    )
    expect_error(
        save_job(
            job_py_loc,
            file.path(py_run_dir, "py_tampered.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # Generated parametric cases inherit implicit local .py modules beside seed IDF
    p_py_imp <- param_job(py_loc_path, epw_path)
    p_py_imp$param(
        Building := list(north_axis = c(10, 20)),
        .case_names = c("i1", "i2")
    )
    p_py_imp_mat <- file.path(root, "py_imp_mat")
    p_py_imp$save(p_py_imp_mat, copy_external = TRUE)
    expect_true(all(file.exists(file.path(
        p_py_imp_mat,
        c("i1", "i2"),
        "local_plug.py"
    ))))
    p_py_imp_snap <- file.path(root, "py_imp_snap.json")
    save_job(p_py_imp, p_py_imp_snap, snapshot = TRUE)
    expect_length(
        list.files(
            file.path(root, "py_imp_snap_files", "model_store"),
            pattern = "^local_plug\\.py$",
            recursive = TRUE
        ),
        3L
    )

    # 3. Tampered seed, failed runs, background runs, snapshot laundering,
    #    and zero extra MD5 hashing on ordinary non-manifest $run()
    ord_dir <- file.path(root, "ord_run")
    dir.create(ord_dir)
    p_ord <- param_job(base_path, epw_path)
    p_ord$param(
        Building := list(north_axis = c(15, 25)),
        .case_names = c("o1", "o2")
    )
    local_mocked_bindings(
        run_sim_event_loop = function(state) {
            jobs <- data.table::copy(state$jobs)
            n_j <- nrow(jobs)
            now <- current()
            res <- lapply(seq_len(n_j), function(k) {
                make_mock_res(jobs$model[[k]], dirname(jobs$model[[k]]), 0L)
            })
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
                    rep.int("completed", n_j),
                    vector("list", n_j),
                    rep.int(0L, n_j),
                    res,
                    rep(now, n_j),
                    rep(now, n_j),
                    replicate(n_j, character(), simplify = FALSE),
                    replicate(n_j, character(), simplify = FALSE)
                )
            )
            list(jobs = jobs, options = state$options)
        }
    )
    with_mocked_bindings(
        md5sum = function(...) stop("unexpected md5sum during ordinary run"),
        .package = "tools",
        p_ord$run(dir = file.path(ord_dir, "param_ord"), echo = FALSE)
    )

    job_ord <- eplus_job(base_path, epw_path)
    job_ord$run(dir = ord_dir, echo = FALSE)

    # P2: Tampered completed run IDF cannot be laundered via snapshot = TRUE bridge
    p_done <- file.path(ord_dir, "done.json")
    save_job(job_ord, p_done, snapshot = FALSE, hash = TRUE)
    done_idf <- with_silent(read_idf(file.path(ord_dir, "base.idf")))
    done_idf$set(Building := list(north_axis = 77))
    done_idf$save(file.path(ord_dir, "base.idf"), overwrite = TRUE)

    r_tampered <- read_job(p_done, verify = "ignore")
    expect_error(
        save_job(
            r_tampered,
            file.path(ord_dir, "direct.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )
    p_bridge <- file.path(ord_dir, "bridge.json")
    expect_error(
        save_job(r_tampered, p_bridge, snapshot = TRUE),
        class = "eplusr_error_job_json_file_changed"
    )
    expect_false(file.exists(p_bridge))
    expect_false(dir.exists(file.path(ord_dir, "bridge_files")))

    # Post-read_job() on-disk mutation also blocks snapshot = TRUE
    done_idf$set(Building := list(north_axis = 0))
    done_idf$save(file.path(ord_dir, "base.idf"), overwrite = TRUE)
    p_clean <- file.path(ord_dir, "clean.json")
    job_ord2 <- eplus_job(file.path(ord_dir, "base.idf"), epw_path)
    job_ord2$run(dir = ord_dir, echo = FALSE)
    save_job(job_ord2, p_clean, snapshot = FALSE, hash = TRUE)
    r_clean_snap <- read_job(p_clean, verify = "error")
    done_idf$set(Building := list(north_axis = 55))
    done_idf$save(file.path(ord_dir, "base.idf"), overwrite = TRUE)
    expect_error(
        save_job(
            r_clean_snap,
            file.path(ord_dir, "mutated_snap.json"),
            snapshot = TRUE
        ),
        class = "eplusr_error_job_json_file_changed"
    )

    # P1(a): Tampered seed in ParametricJob stays locked even after rerunning cases
    seed_t_dir <- file.path(root, "tampered_seed")
    dir.create(seed_t_dir)
    seed_t_path <- file.path(seed_t_dir, "seed.idf")
    base_idf$save(seed_t_path, overwrite = TRUE)
    p_t <- param_job(seed_t_path, epw_path)
    p_t$param(
        Building := list(north_axis = c(10, 20)),
        .case_names = c("c1", "c2")
    )
    p_t$save(file.path(seed_t_dir, "models"))
    p_t_json <- file.path(seed_t_dir, "param.json")
    save_job(p_t, p_t_json, snapshot = FALSE, hash = TRUE)

    mod_seed <- with_silent(read_idf(seed_t_path))
    mod_seed$set(Building := list(north_axis = 77))
    mod_seed$save(seed_t_path, overwrite = TRUE)

    r_t <- read_job(p_t_json, verify = "ignore")
    r_t$run(dir = file.path(seed_t_dir, "rerun"), echo = FALSE)
    expect_error(
        save_job(
            r_t,
            file.path(seed_t_dir, "after_rerun_ref.json"),
            snapshot = FALSE
        ),
        class = "eplusr_error_job_json_snapshot_required"
    )
    expect_error(
        save_job(
            r_t,
            file.path(seed_t_dir, "after_rerun_snap.json"),
            snapshot = TRUE
        ),
        class = "eplusr_error_job_json_file_changed"
    )

    # P1(b): Failed simulation (exit_status != 0) does NOT unlock snapshot = FALSE
    p_nohash_fail <- file.path(root, "fail_nohash.json")
    save_job(
        eplus_job(base_path, epw_path),
        p_nohash_fail,
        snapshot = FALSE,
        hash = FALSE
    )
    r_fail <- read_job(p_nohash_fail, verify = "error")
    local_mocked_bindings(
        energyplus = function(model, output_dir = NULL, ...) {
            make_mock_res(model, output_dir, 1L)
        }
    )
    r_fail$run(dir = file.path(root, "fail_run"), echo = FALSE)
    expect_false(r_fail$status()$successful)
    expect_error(
        save_job(r_fail, file.path(root, "fail_resave.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # P1(c): Background run (wait = FALSE) unlocks ONLY after $status() collects exit_status == 0
    bg_alive <- TRUE
    bg_exit <- 0L
    bg_dir <- file.path(root, "bg_run")
    dir.create(bg_dir)
    make_mock_proc <- function(model, output_dir) {
        structure(
            list(
                is_alive = function() bg_alive,
                wait = function() invisible(NULL),
                get_result = function() {
                    make_mock_res(model, output_dir, bg_exit)
                }
            ),
            class = "process"
        )
    }
    r_bg <- read_job(p_nohash_fail, verify = "error")
    local_mocked_bindings(
        energyplus = function(model, output_dir = NULL, wait = TRUE, ...) {
            make_mock_proc(model, output_dir)
        }
    )
    r_bg$run(dir = bg_dir, wait = FALSE, echo = FALSE)
    expect_true(r_bg$status()$alive)

    # After finishing with exit_status == 0, collecting via $status() unlocks snapshot = FALSE
    bg_alive <- FALSE
    expect_true(r_bg$status()$successful)
    p_bg_ok <- file.path(bg_dir, "bg_ok.json")
    expect_silent(save_job(r_bg, p_bg_ok, snapshot = FALSE, hash = TRUE))
    expect_s3_class(
        read_job(p_bg_ok, validate = TRUE, verify = "error"),
        "EplusJob"
    )

    # Background run finishing with non-zero exit_status stays locked
    bg_alive <- TRUE
    bg_exit <- 1L
    r_bg_fail <- read_job(p_nohash_fail, verify = "error")
    r_bg_fail$run(dir = file.path(root, "bg_fail"), wait = FALSE, echo = FALSE)
    bg_alive <- FALSE
    expect_false(r_bg_fail$status()$successful)
    expect_error(
        save_job(r_bg_fail, file.path(root, "bg_fail.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 4. Relocating a project preserves distinct same-basename schedules,
    #    source-backed absolute deps & PythonPlugin:SearchPaths, and in-place snapshot MD5
    rel_parent <- file.path(root, "p3_parent")
    rel_proj <- file.path(rel_parent, "proj")
    rel_raw <- file.path(rel_proj, "raw")
    rel_a <- file.path(rel_raw, "a")
    rel_b <- file.path(rel_raw, "b")
    rel_plug <- file.path(rel_proj, "plugins")
    rel_models <- file.path(rel_proj, "models")
    rel_sim <- file.path(rel_proj, "sim")
    for (d in c(rel_a, rel_b, rel_plug, rel_sim)) {
        dir.create(d, recursive = TRUE)
    }

    writeLines("1", file.path(rel_a, "sched.csv"))
    writeLines("2", file.path(rel_b, "sched.csv"))
    writeLines(
        "class RelPlug:\n    val = 1\n",
        file.path(rel_plug, "rel_plug.py")
    )
    writeLines("", file.path(rel_raw, "w.epw"))
    p3_seed <- empty_idf(LATEST_EPLUS_VER)
    with_silent(p3_seed$add(
        Building = list(name = "P3Bldg", north_axis = 0),
        Schedule_File = list("SchedA", "", "a/sched.csv", 1L, 0L, 8760L),
        Schedule_File = list("SchedB", "", "b/sched.csv", 1L, 0L, 8760L)
    ))
    p3_seed_path <- file.path(rel_raw, "seed.idf")
    p3_seed$save(p3_seed_path, overwrite = TRUE, copy_external = FALSE)

    p3_abs_idf <- empty_idf(LATEST_EPLUS_VER)
    with_silent(p3_abs_idf$add(
        Building = list(name = "AbsBldg", north_axis = 0),
        Schedule_File = list(
            "AbsSched",
            "",
            normalizePath(file.path(rel_a, "sched.csv"), mustWork = TRUE),
            1L,
            0L,
            8760L
        ),
        PythonPlugin_SearchPaths = list(
            "AbsPy",
            "No",
            "No",
            "No",
            normalizePath(rel_plug, mustWork = TRUE)
        ),
        PythonPlugin_Instance = list("AbsInst", "No", "rel_plug", "RelPlug")
    ))
    p3_abs_path <- file.path(rel_raw, "abs_model.idf")
    p3_abs_idf$save(p3_abs_path, overwrite = TRUE, copy_external = FALSE)

    p3_param <- param_job(p3_seed_path, file.path(rel_raw, "w.epw"))
    p3_param$param(
        Building := list(north_axis = c(10, 20)),
        .case_names = c("k1", "k2")
    )
    p3_param$save(rel_models, copy_external = FALSE)
    save_job(
        p3_param,
        file.path(rel_sim, "param.json"),
        snapshot = FALSE,
        relative = TRUE
    )

    p3_single <- eplus_job(p3_abs_path, file.path(rel_raw, "w.epw"))
    save_job(
        p3_single,
        file.path(rel_sim, "single.json"),
        snapshot = FALSE,
        relative = TRUE
    )

    rel_moved <- file.path(rel_parent, "moved_proj")
    expect_true(file.rename(rel_proj, rel_moved))
    moved_sched_a <- normalizePath(
        file.path(rel_moved, "raw", "a", "sched.csv"),
        mustWork = TRUE
    )

    # Rematerializing parametric cases resolves relocated schedules; snapshot preserves distinct basenames
    r_p3 <- read_job(
        file.path(rel_moved, "sim", "param.json"),
        verify = "error"
    )
    remat_p3 <- r_p3$save(file.path(rel_moved, "remat"), copy_external = FALSE)
    expect_identical(
        normalizePath(
            with_silent(read_idf(remat_p3$model[[1L]]))$object(
                "SchedA"
            )$File_Name,
            mustWork = TRUE
        ),
        moved_sched_a
    )
    p3_snap <- file.path(rel_moved, "sim", "param_snap.json")
    save_job(r_p3, p3_snap, snapshot = TRUE)
    r_p3_snap <- read_job(p3_snap, verify = "error")
    m_snap_k1 <- r_p3_snap$models()[[1L]]
    snap_k1_dir <- file.path(
        rel_moved,
        "sim",
        "param_snap_files",
        "model_store",
        "models",
        "0002"
    )
    expect_identical(
        readLines(file.path(snap_k1_dir, m_snap_k1$object("SchedA")$File_Name)),
        "1"
    )
    expect_identical(
        readLines(file.path(snap_k1_dir, m_snap_k1$object("SchedB")$File_Name)),
        "2"
    )

    # Relocated source-backed EplusJob emits relocated abs schedule on default materialization,
    # preserves relocated PythonPlugin:SearchPaths .py in snapshot, and refreshes MD5 on in-place overwrite
    r_p3_single <- read_job(
        file.path(rel_moved, "sim", "single.json"),
        verify = "error"
    )
    launched_abs <- NULL
    local_mocked_bindings(
        energyplus = function(model, output_dir = NULL, ...) {
            launched_abs <<- model
            make_mock_res(model, output_dir, 0L)
        }
    )
    r_p3_single$run(
        dir = file.path(rel_moved, "abs_run"),
        copy_external = FALSE,
        echo = FALSE
    )
    expect_identical(
        normalizePath(
            with_silent(read_idf(launched_abs))$object("AbsSched")$File_Name,
            mustWork = TRUE
        ),
        moved_sched_a
    )
    p3_single_snap <- file.path(rel_moved, "sim", "single_snap.json")
    save_job(r_p3_single, p3_single_snap, snapshot = TRUE)
    expect_true(all(file.exists(file.path(
        rel_moved,
        "sim",
        "single_snap_files",
        "model_store",
        "models",
        "0001",
        c("sched.csv", "rel_plug.py")
    ))))

    rel_moved2 <- file.path(rel_parent, "moved_proj_2")
    expect_true(file.rename(rel_moved, rel_moved2))
    p3_single_snap_m2 <- file.path(rel_moved2, "sim", "single_snap.json")
    r_p3_single_m2 <- read_job(p3_single_snap_m2, verify = "error")
    expect_silent(save_job(
        r_p3_single_m2,
        p3_single_snap_m2,
        overwrite = TRUE,
        snapshot = TRUE
    ))
    expect_s3_class(read_job(p3_single_snap_m2, verify = "error"), "EplusJob")
})

test_that("save_job() and read_job() round-trip callback_error, pruned outputs, skipped cases, and snapshot = FALSE", {
    skip_on_cran()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    root <- tempfile("eplusr-json-stream-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf_src <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    m1 <- file.path(root, "case_1.idf")
    m2 <- file.path(root, "case_2.idf")
    m3 <- file.path(root, "case_3.idf")
    file.copy(idf_src, m1)
    file.copy(idf_src, m2)
    file.copy(idf_src, m3)

    run_dir <- file.path(root, "run_out")
    grp <- group_job(c(m1, m2, m3), NULL)
    expect_warning(
        grp$run(
            dir = run_dir,
            separate = TRUE,
            echo = FALSE,
            output = "minimal",
            env = c(OMP_NUM_THREADS = "1", EPL_UNSET_TEST = NA_character_),
            skip = 3L,
            on_finish = function(case) {
                if (case$index == 1L) {
                    unlink(case$files$sqlite, expand = FALSE)
                } else if (case$index == 2L) {
                    stop("extract failed")
                }
            }
        ),
        class = "eplusr_warning_on_finish_error"
    )
    expect_false(dir.exists(file.path(run_dir, "case_3")))

    manifest_snap <- file.path(root, "stream_snap.json")
    expect_silent(save_job(grp, manifest_snap, snapshot = TRUE))

    raw <- jsonlite::fromJSON(
        manifest_snap,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_false("env" %in% names(raw$run$options))
    expect_null(raw$run$jobs[[1L]]$callback_error)
    expect_identical(raw$run$jobs[[2L]]$callback_error, "extract failed")
    expect_null(raw$run$jobs[[3L]]$callback_error)
    expect_identical(raw$run$jobs[[3L]]$status, "skipped")

    restored <- expect_silent(
        read_job(manifest_snap, validate = TRUE, verify = "error")
    )
    st <- restored$status()
    expect_false(st$successful)
    expect_identical(
        st$job_status$status,
        c("completed", "completed", "skipped")
    )
    expect_identical(st$job_status$exit_status, c(0L, 0L, NA_integer_))
    expect_identical(
        st$job_status$callback_error,
        c(NA_character_, "extract failed", NA_character_)
    )
    expect_true(is.na(st$job_status$start_time[[3L]]))
    expect_true(is.na(st$job_status$end_time[[3L]]))

    files_1 <- restored$list_files(1L, simplify = FALSE)
    expect_true(is.na(files_1[type == "sqlite", file]))
    expect_identical(unlist(files_1[type == "err", file]), "case_1.err")
    expect_error(
        restored$locate_output(1L, ".sql", strict = TRUE),
        "Path does not exist"
    )
    expect_true(file.exists(restored$locate_output(2L, ".sql", strict = TRUE)))
    expect_s3_class(restored$errors(1L)[[1L]], "ErrFile")
    expect_s3_class(restored$errors(2L)[[1L]], "ErrFile")

    # snapshot = FALSE succeeds when a skipped case was never materialized on disk
    manifest_nosnap <- file.path(root, "stream_nosnap.json")
    expect_silent(save_job(grp, manifest_nosnap, snapshot = FALSE))
    restored_ns <- expect_silent(
        read_job(manifest_nosnap, validate = TRUE, verify = "error")
    )
    expect_identical(
        restored_ns$status()$job_status$callback_error,
        c(NA_character_, "extract failed", NA_character_)
    )
    expect_identical(
        restored_ns$status()$job_status$status,
        c("completed", "completed", "skipped")
    )
})

test_that("read_job() keeps legacy v2 manifests compatible, strips non-JSON/env options, and round-trips skipped/callback_error offline", {
    root <- tempfile("eplusr-json-legacy-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf1 <- file.path(root, "m1.idf")
    idf2 <- file.path(root, "m2.idf")
    idf3 <- file.path(root, "m3.idf")
    epw <- file.path(root, "w.epw")
    empty_idf(LATEST_EPLUS_VER)$save(idf1)
    empty_idf(LATEST_EPLUS_VER)$save(idf2)
    empty_idf(LATEST_EPLUS_VER)$save(idf3)
    writeLines("", epw)

    # 1. Legacy v2 manifest without callback_error + stripping runtime objects & env
    grp <- group_job(c(idf1, idf2), epw)
    run_dir <- file.path(root, "sim")
    local_mocked_bindings(
        run_sim_event_loop = function(state) {
            jobs <- data.table::copy(state$jobs)
            n_j <- nrow(jobs)
            now <- current()
            res <- lapply(seq_len(n_j), function(k) {
                od <- dirname(jobs$model[[k]])
                stem <- tools::file_path_sans_ext(basename(jobs$model[[k]]))
                err_name <- paste0(stem, ".err")
                writeLines(
                    c(
                        "Program Version,EnergyPlus, Version 25.1.0-68a4a7c774, YMD=2026.01.01 00:00,",
                        "************* EnergyPlus Completed Successfully-- 0 Warning; 0 Severe Errors; Elapsed Time=00hr 00min  0.10sec"
                    ),
                    file.path(od, err_name)
                )
                list(
                    version = numeric_version("25.1.0"),
                    energyplus = dirname(jobs$energyplus_exe[[k]]),
                    start_time = now,
                    end_time = now,
                    exit_status = 0L,
                    output_dir = od,
                    file = list(
                        err = err_name,
                        idf = basename(jobs$model[[k]])
                    ),
                    run = data.table(program = "EnergyPlus", exit_status = 0L)
                )
            })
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
                    rep.int("completed", n_j),
                    vector("list", n_j),
                    rep.int(0L, n_j),
                    res,
                    rep(now, n_j),
                    rep(now, n_j),
                    replicate(n_j, character(), simplify = FALSE),
                    replicate(n_j, character(), simplify = FALSE)
                )
            )
            opts <- state$options
            opts$api_setup <- function(api, st) NULL
            opts$on_finish <- function(case) NULL
            opts$runtime_env <- new.env(parent = emptyenv())
            list(jobs = jobs, options = opts)
        }
    )

    grp$run(
        dir = run_dir,
        separate = TRUE,
        echo = FALSE,
        env = c(OMP_NUM_THREADS = "1", SECRET_TOKEN = "do_not_persist")
    )

    manifest_path <- file.path(root, "legacy_v2.json")
    expect_silent(save_job(grp, manifest_path, snapshot = TRUE))

    raw <- jsonlite::fromJSON(
        manifest_path,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )
    expect_false("api_setup" %in% names(raw$run$options))
    expect_false("on_finish" %in% names(raw$run$options))
    expect_false("runtime_env" %in% names(raw$run$options))
    expect_false("env" %in% names(raw$run$options))
    expect_false("callback_error" %in% names(raw$run$jobs[[1L]]))
    expect_false("callback_error" %in% names(raw$run$jobs[[2L]]))

    restored <- expect_silent(
        read_job(manifest_path, validate = TRUE, verify = "error")
    )
    st <- restored$status()
    expect_true(st$successful)
    expect_false("callback_error" %in% names(st$job_status))
    expect_identical(st$job_status$status, c("completed", "completed"))

    # 2. Offline round-trip of skipped case + callback_error + pruned output (CRAN-runnable)
    grp_stream <- group_job(c(idf1, idf2, idf3), NULL)
    stream_dir <- file.path(root, "sim_stream")
    local_mocked_bindings(
        run_sim_event_loop = function(state) {
            jobs <- data.table::copy(state$jobs)
            now <- current()
            od1 <- dirname(jobs$model[[1L]])
            od2 <- dirname(jobs$model[[2L]])
            od3 <- dirname(jobs$model[[3L]])
            writeLines("err1", file.path(od1, "m1.err"))
            writeLines("err2", file.path(od2, "m2.err"))
            res <- list(
                list(
                    version = numeric_version("25.1.0"),
                    energyplus = NA_character_,
                    start_time = now,
                    end_time = now,
                    exit_status = 0L,
                    output_dir = od1,
                    file = list(
                        err = "m1.err",
                        sqlite = NA_character_,
                        idf = "m1.idf"
                    ),
                    run = data.table(program = "EnergyPlus", exit_status = 0L)
                ),
                list(
                    version = numeric_version("25.1.0"),
                    energyplus = NA_character_,
                    start_time = now,
                    end_time = now,
                    exit_status = 0L,
                    output_dir = od2,
                    file = list(err = "m2.err", idf = "m2.idf"),
                    run = data.table(program = "EnergyPlus", exit_status = 0L)
                ),
                list(
                    version = numeric_version("25.1.0"),
                    energyplus = NA_character_,
                    start_time = as.POSIXct(NA),
                    end_time = as.POSIXct(NA),
                    exit_status = NA_integer_,
                    output_dir = od3,
                    file = list(err = NA_character_, idf = NA_character_),
                    run = data.table(
                        program = character(),
                        exit_status = list()
                    )
                )
            )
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
                    "stderr",
                    "callback_error"
                ),
                list(
                    c("completed", "completed", "skipped"),
                    vector("list", 3L),
                    c(0L, 0L, NA_integer_),
                    res,
                    c(now, now, as.POSIXct(NA)),
                    c(now, now, as.POSIXct(NA)),
                    replicate(3L, NULL, simplify = FALSE),
                    replicate(3L, NULL, simplify = FALSE),
                    c(NA_character_, "offline extract error", NA_character_)
                )
            )
            list(jobs = jobs, options = state$options)
        }
    )

    grp_stream$run(
        dir = stream_dir,
        separate = TRUE,
        echo = FALSE,
        skip = 3L,
        on_finish = function(case) NULL
    )
    stream_manifest <- file.path(root, "offline_stream.json")
    expect_silent(save_job(grp_stream, stream_manifest, snapshot = TRUE))
    restored_s <- expect_silent(
        read_job(stream_manifest, validate = TRUE, verify = "error")
    )
    st_s <- restored_s$status()
    expect_false(st_s$successful)
    expect_identical(
        st_s$job_status$status,
        c("completed", "completed", "skipped")
    )
    expect_identical(
        st_s$job_status$callback_error,
        c(NA_character_, "offline extract error", NA_character_)
    )
    expect_true(is.na(st_s$job_status$start_time[[3L]]))
})

test_that("save_job() -> read_job() -> $run(skip = ...) continuation preserves metadata and outputs", {
    skip_on_cran()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    root <- tempfile("eplusr-json-cont-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf_src <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    m1 <- file.path(root, "part_1.idf")
    m2 <- file.path(root, "part_2.idf")
    file.copy(idf_src, m1)
    file.copy(idf_src, m2)

    cont_dir <- file.path(root, "cont_run")
    grp <- group_job(c(m1, m2), NULL)
    grp$run(
        dir = cont_dir,
        separate = TRUE,
        echo = FALSE,
        output = "minimal",
        skip = 2L
    )
    st_before <- grp$status()
    expect_true(st_before$successful)
    expect_identical(st_before$job_status$status, c("completed", "skipped"))
    prior_start_1 <- st_before$job_status$start_time[[1L]]
    prior_end_1 <- st_before$job_status$end_time[[1L]]
    prior_ver_1 <- st_before$job_status$version[[1L]]

    manifest <- file.path(root, "cont.json")
    expect_silent(save_job(grp, manifest, snapshot = TRUE))

    restored <- expect_silent(
        read_job(manifest, validate = TRUE, verify = "error")
    )
    restored$run(
        dir = cont_dir,
        separate = TRUE,
        echo = FALSE,
        output = "minimal",
        skip = restored$status()$job_status$status == "completed"
    )

    st_after <- restored$status()
    expect_true(st_after$successful)
    expect_identical(st_after$job_status$status, c("skipped", "completed"))
    expect_identical(st_after$job_status$exit_status, c(NA_integer_, 0L))
    expect_equal(st_after$job_status$start_time[[1L]], prior_start_1)
    expect_equal(st_after$job_status$end_time[[1L]], prior_end_1)
    expect_identical(st_after$job_status$version[[1L]], prior_ver_1)

    files_after <- restored$list_files(simplify = FALSE)
    expect_identical(
        unlist(files_after[index == 1L & type == "err", file]),
        "part_1.err"
    )
    expect_identical(
        unlist(files_after[index == 2L & type == "err", file]),
        "part_2.err"
    )
    expect_identical(
        unlist(files_after[index == 1L & type == "sqlite", file]),
        "part_1.sql"
    )
    expect_identical(
        unlist(files_after[index == 2L & type == "sqlite", file]),
        "part_2.sql"
    )

    errs <- restored$errors()
    expect_length(errs, 2L)
    expect_s3_class(errs[[1L]], "ErrFile")
    expect_s3_class(errs[[2L]], "ErrFile")

    expect_silent(save_job(
        restored,
        manifest,
        overwrite = TRUE,
        snapshot = TRUE
    ))
    reloaded <- expect_silent(
        read_job(manifest, validate = TRUE, verify = "error")
    )
    expect_true(reloaded$status()$successful)
    expect_identical(
        reloaded$status()$job_status$status,
        c("skipped", "completed")
    )
})

test_that("save_job() and read_job() preserve skipped destination symlink identity", {
    skip_on_os("windows")

    root <- tempfile("eplusr-json-sym-skip-")
    out_dir <- file.path(root, "out")
    ext_dir <- file.path(root, "external")
    dir.create(out_dir, recursive = TRUE)
    dir.create(ext_dir, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    base_idf <- empty_idf(LATEST_EPLUS_VER)
    src_a <- file.path(root, "A.idf")
    ext_target <- file.path(ext_dir, "AMeter.idf")
    base_idf$save(src_a, overwrite = TRUE)
    base_idf$save(ext_target, overwrite = TRUE)

    link_idf <- file.path(out_dir, "A.idf")
    if (
        !isTRUE(tryCatch(
            file.symlink(ext_target, link_idf),
            warning = function(w) FALSE,
            error = function(e) FALSE
        ))
    ) {
        skip("Filesystem does not allow creating symlinks.")
    }
    writeLines(
        "Program Version,EnergyPlus, Version 23.2.0-7636e6b3e9, YMD=2026.01.01 00:00,",
        file.path(out_dir, "A.err")
    )

    grp <- group_job(src_a, NULL)
    grp$run(dir = out_dir, separate = FALSE, echo = FALSE, skip = 1L)
    st_before <- grp$status()$job_status
    expect_identical(basename(st_before$idf), "A.idf")
    expect_identical(
        dirname(st_before$idf),
        normalizePath(out_dir, mustWork = TRUE)
    )

    for (rel in c(FALSE, TRUE)) {
        manifest <- file.path(
            root,
            sprintf("sym_skip_%s.json", if (rel) "rel" else "abs")
        )
        expect_silent(save_job(
            grp,
            manifest,
            relative = rel,
            snapshot = TRUE,
            hash = TRUE
        ))
        restored <- expect_silent(
            read_job(manifest, validate = TRUE, verify = "error")
        )
        st_after <- restored$status()$job_status
        expect_identical(st_after$idf, st_before$idf)
        expect_identical(basename(st_after$idf), "A.idf")
        files_after <- restored$list_files(1L, simplify = FALSE)
        expect_identical(unlist(files_after[type == "err", file]), "A.err")
        expect_identical(unlist(files_after[type == "idf", file]), "A.idf")
    }
})
