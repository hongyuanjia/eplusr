has_hashed_result_file <- function(info) {
    if (is.null(info) || !length(info)) return(FALSE)

    any(vapply(info, function(x) {
        isTRUE(x$exists) &&
            !is.null(x$hash_algorithm) &&
            x$hash_algorithm %in% c("sha256", "md5") &&
            !is.null(x$hash) &&
            nzchar(x$hash) &&
            !is.null(x$size) &&
            x$size >= 0
    }, logical(1L)))
}

manifest_file_path <- function(path, manifest_path) {
    if (grepl("^(/|[A-Za-z]:[/\\\\]|[/\\\\]{2})", path)) {
        normalizePath(path, mustWork = FALSE)
    } else {
        normalizePath(file.path(dirname(manifest_path), path), mustWork = FALSE)
    }
}

write_job_manifest <- function(x, path) {
    jsonlite::write_json(x, path, pretty = TRUE, auto_unbox = TRUE,
        null = "null", na = "null")
}

test_that("save_job() and read_job() round-trip job manifests", {
    skip_on_cran()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    path_epw <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CO_Golden-NREL.724666_TMY3.epw")

    job <- eplus_job(path_idf, path_epw)
    path <- tempfile(fileext = ".json")

    expect_equal(save_job(job, path), path)
    expect_true(jsonlite::validate(paste(readLines(path), collapse = "\n")))
    manifest <- jsonlite::fromJSON(path,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_named(manifest$inputs, c("model_store", "epw"))

    restored <- read_job(path)
    expect_s3_class(restored, "EplusJob")
    expect_equal(restored$path(), job$path())
    expect_equal(restored$status(), job$status())

    sub_path <- file.path(tempfile("job-rel-"), "job.json")
    save_job(job, sub_path)
    sub_manifest <- jsonlite::fromJSON(sub_path,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_identical(sub_manifest$inputs$model_store$models[[1L]]$source_path, "../1ZoneUncontrolled.idf")
    expect_identical(read_job(sub_path)$path(), job$path())

    invalid <- tempfile(fileext = ".json")
    writeLines('{"format":"eplusr-job"}', invalid)
    expect_error(read_job(invalid), "job manifest")

    invalid_kind <- jsonlite::fromJSON(path,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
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

    manifest <- jsonlite::fromJSON(path,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_true(has_hashed_result_file(manifest$run$file_info))
    expect_identical(manifest$run$output_dir, ".")
    expect_null(manifest$run$energyplus)

    restored <- read_job(path)
    expect_equal(restored$status(), job$status())
    expect_equal(restored$list_files(simplify = TRUE), job$list_files(simplify = TRUE))
    expect_s3_class(restored$errors(), "ErrFile")

    err_index <- which(vapply(manifest$run$file_info, function(x) {
        identical(x$type, "err") && isTRUE(x$exists)
    }, logical(1L)))[[1L]]
    err_file <- manifest$run$file_info[[err_index]]$path
    cat("\nmodified after save_job()\n", file = manifest_file_path(err_file, path),
        append = TRUE)

    expect_warning(read_job(path), class = "eplusr_warning_job_json_file_changed")
    expect_error(read_job(path, verify = "error"), class = "eplusr_error_job_json_file_changed")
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
    jobs <- pre_job_inputs(path_idf, path_epw, result$output_dir,
        design_day = FALSE, eplus = LATEST_EPLUS_VER)
    set(jobs, NULL,
        c("status", "process", "exit_status", "result", "start_time",
          "end_time", "stdout", "stderr"),
        list("completed", list(NULL), 0L, list(result), result$start_time,
            result$end_time, list(character()), list(character()))
    )
    priv$m_job <- list(
        jobs = jobs,
        options = list(num_parallel = 1L, echo = FALSE, expand_obj = TRUE, readvars = TRUE)
    )
    priv$m_log$start_time <- result$start_time
    priv$m_log$end_time <- result$end_time

    path <- tempfile(fileext = ".json")
    save_job(group, path)

    manifest <- jsonlite::fromJSON(path,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_true(has_hashed_result_file(manifest$run$jobs[[1L]]$result$file_info))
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
    expect_identical(restored$status()$job_status$version, group$status()$job_status$version)
    expect_equal(restored$list_files(1, simplify = TRUE), group$list_files(1, simplify = TRUE))
})

test_that("ParametricJob generated models are snapshotted and restored", {
    skip_on_cran()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    path_epws <- path_eplus_weather(LATEST_EPLUS_VER,
        c("USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw",
          "USA_CO_Golden-NREL.724666_TMY3.epw")
    )

    param <- param_job(path_idf, NULL)
    param$weathers(path_epws, names = c("sf", "golden"))
    param$apply_measure(function(idf, num) idf, num = 1:2, .names = "case")

    path <- tempfile(fileext = ".json")
    save_job(param, path)

    manifest <- jsonlite::fromJSON(path,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_length(manifest$inputs$weather_cases, 2L)
    expect_length(manifest$parametric$model_cases, 2L)
    expect_length(manifest$parametric$run_cases, 4L)

    snap_dir <- file.path(dirname(path),
        paste0(tools::file_path_sans_ext(basename(path)), "_files"), "model_store")
    expect_true(dir.exists(snap_dir))
    expect_length(list.files(snap_dir, "\\.idf$", full.names = TRUE, recursive = TRUE), 3L)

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
    snap_nohash <- store$snapshot(file.path(root, "snap_nohash"), overwrite = TRUE, hash = FALSE)
    expect_true(all(is.na(snap_nohash$models$signature)))
    expect_true(all(!is.na(snap_nohash$models$size) & snap_nohash$models$size > 0))
    expect_true(all(!is.na(snap_nohash$models$mtime)))

    snap_hash <- store$snapshot(file.path(root, "snap_hash"), overwrite = TRUE, hash = TRUE)
    expect_true(all(!is.na(snap_hash$models$signature) & nzchar(snap_hash$models$signature)))

    # 2. save_job(..., hash = FALSE) validates and round-trips without hashing models
    p_nohash <- file.path(root, "param_nohash.json")
    expect_equal(save_job(param, p_nohash, hash = FALSE), normalizePath(p_nohash, mustWork = FALSE))
    m_nohash <- jsonlite::fromJSON(p_nohash,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_true(all(vapply(m_nohash$inputs$model_store$models, function(r) is.null(r$signature), logical(1L))))
    expect_true(all(vapply(m_nohash$inputs$model_store$models, function(r) isFALSE(r$has_external), logical(1L))))

    restored_nohash <- read_job(p_nohash)
    expect_s3_class(restored_nohash, "ParametricJob")
    expect_equal(names(restored_nohash$models()), c("case_1", "case_2", "case_3"))

    # Restored hash = FALSE store preserves character signature column and re-hashes cleanly
    nh_store <- get_priv_env(restored_nohash)$m_model_store
    expect_type(get_priv_env(nh_store)$m_models$signature, "character")
    expect_silent(sigs_re <- nh_store$case_signatures(ensure = TRUE))
    expect_type(sigs_re, "character")
    expect_false(anyNA(sigs_re))
    expect_true(all(nzchar(sigs_re)))
    expect_silent(seed_sig_re <- nh_store$model_signature(nh_store$seed_model_id(), ensure = TRUE))
    expect_true(is.character(seed_sig_re) && !is.na(seed_sig_re) && nzchar(seed_sig_re))

    p_rehash <- file.path(root, "param_rehash.json")
    expect_silent(save_job(restored_nohash, p_rehash, hash = TRUE))
    m_rehash <- jsonlite::fromJSON(p_rehash,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_true(all(vapply(m_rehash$inputs$model_store$models,
        function(r) is.character(r$signature) && nzchar(r$signature), logical(1L))))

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
    expect_identical(get_priv_env(r_store)$m_models$has_external[2:4], c(FALSE, FALSE, FALSE))

    # 3. Vectorized file_info encoding and read_job() change detection (missing, modified, metadata_changed)
    res_dir <- file.path(root, "sim_out")
    dir.create(res_dir)
    f_err <- file.path(res_dir, "out.err")
    f_eso <- file.path(res_dir, "out.eso")
    f_del <- file.path(res_dir, "out.mtr")
    writeLines("err line 1", f_err)
    writeLines("eso line 1", f_eso)
    writeLines("mtr line 1", f_del)

    files_list <- list(err = "out.err", eso = "out.eso", mtr = "out.mtr", empty = NA_character_)
    enc_hashed <- job_json_encode_file_info(files_list, res_dir, base = root, relative = TRUE, hash = TRUE)
    expect_length(enc_hashed, 4L)
    expect_true(has_hashed_result_file(enc_hashed))
    expect_false(enc_hashed[[4L]]$exists)

    manifest_fake <- list(run = list(file_info = enc_hashed))
    expect_equal(nrow(job_json_file_changes(manifest_fake, root)), 0L)

    # Modify f_err and remove f_del -> vectorized verification catches both
    writeLines("err line 1 modified", f_err)
    unlink(f_del)
    chg_hash <- job_json_file_changes(manifest_fake, root)
    expect_equal(chg_hash$problem, c("modified", "missing"))
    expect_equal(chg_hash$type, c("err", "mtr"))

    # Without hash: detects metadata_changed when file size changes
    enc_unhashed <- job_json_encode_file_info(list(eso = "out.eso"), res_dir, base = root, relative = TRUE, hash = FALSE)
    expect_null(enc_unhashed[[1L]]$hash)
    writeLines(c("eso line 1", "extra bytes to change size"), f_eso)
    chg_meta <- job_json_file_changes(list(run = list(file_info = enc_unhashed)), root)
    expect_equal(chg_meta$problem, "metadata_changed")
    expect_equal(chg_meta$type, "eso")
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

    m_job <- jsonlite::fromJSON(p_job,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_identical(m_job$inputs$model_store$models[[1L]]$source_path, "../../data-raw/model1.idf")
    expect_identical(m_job$inputs$model_store$models[[1L]]$prepared_path, "../../data-raw/model1.idf")

    # 2. EplusGroupJob: no <stem>_files created, portable relative references
    group <- group_job(c(idf1, idf2), epw_path)
    group_status <- group$status()
    p_grp <- file.path(sim_dir, "group.json")
    save_job(group, p_grp, snapshot = FALSE, relative = TRUE)
    expect_false(dir.exists(file.path(sim_dir, "group_files")))

    m_grp <- jsonlite::fromJSON(p_grp,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_identical(
        vapply(m_grp$inputs$model_store$models, `[[`, character(1L), "prepared_path"),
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
        save_job(job_from_temp, file.path(sim_dir, "from_temp.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # Re-apply measure (leaving superseded temp models in store) and materialize active cases
    param$apply_measure(function(idf, num) idf, num = 1:2, .names = "case")
    param$save(model_dir)

    p_param <- file.path(sim_dir, "param.json")
    save_job(param, p_param, snapshot = FALSE, relative = TRUE)
    expect_false(dir.exists(file.path(sim_dir, "param_files")))

    m_param <- jsonlite::fromJSON(p_param,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_identical(
        vapply(m_param$inputs$model_store$models, `[[`, character(1L), "prepared_path"),
        c("../../data-raw/model1.idf", "../models/case_1/case_1.idf", "../models/case_2/case_2.idf")
    )

    # Move the whole project and verify all three manifests restore cleanly
    # with get_init_idf() output preparation restored on source-backed models
    moved <- file.path(parent, "moved_proj")
    expect_true(file.rename(proj, moved))

    r_job_m <- read_job(file.path(moved, "data", "sim", "single.json"), validate = TRUE)
    expect_s3_class(r_job_m, "EplusJob")
    expect_identical(unname(r_job_m$path("idf")), normalizePath(file.path(moved, "data-raw", "model1.idf")))
    expect_equal(r_job_m$status(), job_status)
    r_job_idf <- get_priv_env(r_job_m)$m_model_store$load_model(1L)
    expect_true(r_job_idf$is_valid_class("Output:SQLite"))
    expect_true(r_job_idf$is_valid_class("Output:VariableDictionary"))

    r_grp_m <- read_job(file.path(moved, "data", "sim", "group.json"), validate = TRUE)
    expect_s3_class(r_grp_m, "EplusGroupJob")
    expect_equal(r_grp_m$status()[1:5], group_status[1:5])
    expect_equal(nrow(r_grp_m$status()$job_status), 2L)
    r_grp_idf2 <- get_priv_env(r_grp_m)$m_model_store$load_model(2L)
    expect_true(r_grp_idf2$is_valid_class("Output:SQLite"))
    expect_true(r_grp_idf2$is_valid_class("Output:VariableDictionary"))

    r_param_m <- read_job(file.path(moved, "data", "sim", "param.json"), validate = TRUE)
    expect_s3_class(r_param_m, "ParametricJob")
    expect_equal(names(r_param_m$models()), c("case_1", "case_2"))
    expect_equal(r_param_m$cases(), param$cases())
    expect_equal(nrow(r_param_m$cases("run")), nrow(param$cases("run")))
    expect_true(r_param_m$seed()$is_valid_class("Output:SQLite"))
    expect_true(r_param_m$seed()$is_valid_class("Output:VariableDictionary"))

    # Re-saving a restored snapshot = FALSE ParametricJob preserves references and run_path
    p_param2 <- file.path(moved, "data", "sim", "param_resaved.json")
    expect_silent(save_job(r_param_m, p_param2, snapshot = FALSE, relative = TRUE))
    expect_false(dir.exists(file.path(moved, "data", "sim", "param_resaved_files")))
    m_param2 <- jsonlite::fromJSON(p_param2,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_identical(
        vapply(m_param2$inputs$model_store$cases, `[[`, character(1L), "run_path"),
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
    p1$apply_measure(set_bldg, nm = c("Study1_Low", "Study1_High"), .names = c("low", "high"))
    p1$save(mat_dir, copy_external = TRUE)

    # Legitimate copy_external = TRUE path rewrites must still pass identity validation
    p1_ref <- file.path(root, "p1_ref.json")
    expect_silent(save_job(p1, p1_ref, snapshot = FALSE, relative = TRUE))

    p1_snap <- file.path(root, "p1_snap.json")
    save_job(p1, p1_snap, snapshot = TRUE)
    r_p1 <- read_job(p1_snap, validate = TRUE)

    p2 <- param_job(seed_path, epw_path)
    p2$apply_measure(set_bldg, nm = c("Study2_Low", "Study2_High"), .names = c("low", "high"))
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
            jsonlite::fromJSON(p2_rel, simplifyVector = FALSE, simplifyDataFrame = FALSE,
                simplifyMatrix = FALSE)$inputs$model_store$cases,
            `[[`, character(1L), "run_path"
        ),
        c("work/rel_models/low/low.idf", "work/rel_models/high/high.idf")
    )
})

test_that("save_job(snapshot = FALSE) enforces hash, canonical, source-change, and cross-process temp guards", {
    skip_on_cran()

    root <- tempfile("eplusr-nosnap-guards-")
    raw_dir <- file.path(root, "raw")
    dir.create(raw_dir, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    epw_path <- file.path(raw_dir, "weather.epw")
    writeLines("", epw_path)

    # 1. hash = FALSE re-save rejects equal-size modified IDF (40 -> 70)
    seed_deg <- empty_idf(LATEST_EPLUS_VER)
    with_silent(seed_deg$add(Building = list(name = "Bldg", north_axis = 0)))
    seed_deg_path <- file.path(raw_dir, "seed_deg.idf")
    seed_deg$save(seed_deg_path, overwrite = TRUE)

    p_deg <- param_job(seed_deg_path, epw_path)
    p_deg$param(Building := list(north_axis = c(40, 50)), .case_names = c("c1", "c2"))
    deg_dir <- file.path(root, "deg_models")
    p_deg$save(deg_dir)

    p_deg_nohash <- file.path(root, "deg_nohash.json")
    save_job(p_deg, p_deg_nohash, snapshot = FALSE, hash = FALSE)
    r_deg_nohash <- read_job(p_deg_nohash, verify = "ignore")

    c1_path <- file.path(deg_dir, "c1", "c1.idf")
    c1_txt <- readLines(c1_path)
    c1_mod <- sub("40,", "70,", c1_txt, fixed = TRUE)
    expect_false(identical(c1_mod, c1_txt))
    writeLines(c1_mod, c1_path)
    expect_identical(
        as.numeric(file.info(c1_path)$size),
        as.numeric(jsonlite::fromJSON(p_deg_nohash, simplifyVector = FALSE)$inputs$model_store$models[[2L]]$size)
    )
    expect_error(
        save_job(r_deg_nohash, file.path(root, "deg_nohash_resave.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # Restored snapshot = TRUE, hash = FALSE compares actual bytes against snapshot
    p_deg_snap <- file.path(root, "deg_snap_nohash.json")
    save_job(p_deg, p_deg_snap, snapshot = TRUE, hash = FALSE)
    r_deg_snap <- read_job(p_deg_snap, verify = "ignore")
    expect_error(
        save_job(r_deg_snap, file.path(root, "deg_snap_resave.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 2. Changed hashed source_path (0 -> 30) triggers verify and refuses snapshot = FALSE re-save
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
        save_job(r_seed_changed, file.path(root, "seed_changed_resave.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 3. Canonical comparison rejects A/sched.csv vs B/sched.csv (same basename)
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
        save_job(job_ext, file.path(root, "ext_mismatch.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 4. Canonical comparison preserves case for PythonPlugin:Instance class names
    py_idf <- empty_idf(LATEST_EPLUS_VER)
    with_silent(py_idf$add(
        Building = list(name = "PyBldg"),
        PythonPlugin_Instance = list("Inst1", "No", "my_mod", "MyPluginClass")
    ))
    py_path <- file.path(raw_dir, "py_model.idf")
    py_idf$save(py_path, overwrite = TRUE, copy_external = FALSE)
    job_py <- eplus_job(py_path, epw_path)

    py_idf$set(PythonPlugin_Instance := list(plugin_class_name = "mypluginclass"))
    py_idf$save(py_path, overwrite = TRUE, copy_external = FALSE)
    expect_error(
        save_job(job_py, file.path(root, "py_case_mismatch.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )

    # 5. Unchanged symlinked schedule with different target basename is accepted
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
        expect_silent(save_job(job_sym, file.path(root, "sym_ok.json"), snapshot = FALSE))
    }

    # 6. Cross-process temp-store guard rejects eplusr-job-model-store-* outside current tempdir()
    other_store_dir <- file.path(root, "other_proc_tmp", "eplusr-job-model-store-parent123", "models", "0001")
    dir.create(other_store_dir, recursive = TRUE)
    other_idf <- file.path(other_store_dir, "model.idf")
    empty_idf(LATEST_EPLUS_VER)$save(other_idf)
    job_other_tmp <- eplus_job(other_idf, epw_path)
    expect_error(
        save_job(job_other_tmp, file.path(root, "other_tmp.json"), snapshot = FALSE),
        class = "eplusr_error_job_json_snapshot_required"
    )
})

test_that("restored snapshot = FALSE jobs rewrite relative external dependencies with copy_external = FALSE", {
    skip_on_cran()

    root <- tempfile("eplusr-nosnap-ext-nocopy-")
    src_dir <- file.path(root, "src")
    out_dir <- file.path(root, "run_out")
    dir.create(src_dir, recursive = TRUE)
    dir.create(out_dir, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    sched_path <- file.path(src_dir, "sched.csv")
    writeLines(c("1", "1"), sched_path)
    epw_path <- file.path(src_dir, "weather.epw")
    writeLines("", epw_path)

    idf <- empty_idf(LATEST_EPLUS_VER)
    with_silent(idf$add(
        Building = list(name = "ExtNoCopy"),
        Schedule_File = list("ExtSched", "", "sched.csv", 1L, 0L, 8760L)
    ))
    idf_path <- file.path(src_dir, "model.idf")
    idf$save(idf_path, overwrite = TRUE, copy_external = FALSE)

    job <- eplus_job(idf_path, epw_path)
    json_path <- file.path(root, "job.json")
    save_job(job, json_path, snapshot = FALSE, relative = TRUE)

    restored <- read_job(json_path, validate = TRUE, verify = "error")
    launched_model <- NULL
    local_mocked_bindings(
        energyplus = function(model, ...) {
            launched_model <<- model
            list(exit_status = 0L, stdout = character(), stderr = character(),
                start_time = current(), end_time = current(), file = list())
        }
    )
    restored$run(dir = out_dir, copy_external = FALSE, echo = FALSE)

    expect_true(file.exists(launched_model))
    expect_false(file.exists(file.path(out_dir, "sched.csv")))
    mat_idf <- with_silent(read_idf(launched_model))
    expect_identical(
        normalizePath(mat_idf$object("ExtSched")$File_Name, mustWork = TRUE),
        normalizePath(sched_path, mustWork = TRUE)
    )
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
    seed_idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf", strict = TRUE))
    seed_idf$set(RunPeriod := list(begin_month = 1L, begin_day_of_month = 1L,
        end_month = 1L, end_day_of_month = 1L))
    idf_path <- file.path(raw_dir, "model.idf")
    seed_idf$save(idf_path)
    epw_path <- file.path(raw_dir, "weather.epw")
    expect_true(file.copy(
        path_eplus_weather(LATEST_EPLUS_VER, "USA_CO_Golden-NREL.724666_TMY3.epw"),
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

    r_job <- read_job(file.path(moved, "data", "sim", "single", "job.json"),
        validate = TRUE, verify = "error")
    expect_true(r_job$status()$successful)
    expect_s3_class(r_job$errors(), "ErrFile")
    expect_gt(nrow(r_job$report_data()), 0L)

    r_grp <- read_job(file.path(moved, "data", "sim", "group", "group.json"),
        validate = TRUE, verify = "error")
    expect_true(r_grp$status()$successful)
    expect_gt(nrow(r_grp$tabular_data()), 0L)
    expect_gt(nrow(r_grp$read_rdd()), 0L)

    r_param <- read_job(file.path(moved, "data", "sim", "param", "param.json"),
        validate = TRUE, verify = "error")
    expect_true(r_param$status()$successful)
    expect_equal(r_param$cases(), param$cases())
    expect_gt(nrow(r_param$report_data()), 0L)
    expect_equal(unique(r_param$read_mdd()$case), c("case_1", "case_2"))

    # 2. Restored unrun jobs (snapshot = FALSE) must preserve get_init_idf() output
    #    preparation so running them produces SQLite, RDD, and MDD outputs
    r_unrun_job <- read_job(file.path(moved, "data", "sim", "single", "unrun_job.json"),
        validate = TRUE)
    r_unrun_job$run(dir = file.path(moved, "rerun_single"), echo = FALSE)
    expect_true(r_unrun_job$status()$successful)
    expect_gt(nrow(r_unrun_job$report_data()), 0L)
    expect_s3_class(r_unrun_job$read_rdd(), "RddFile")
    expect_s3_class(r_unrun_job$read_mdd(), "MddFile")

    r_unrun_grp <- read_job(file.path(moved, "data", "sim", "group", "unrun_group.json"),
        validate = TRUE)
    r_unrun_grp$run(dir = file.path(moved, "rerun_group"), echo = FALSE)
    expect_true(r_unrun_grp$status()$successful)
    expect_gt(nrow(r_unrun_grp$report_data()), 0L)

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
        path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf", strict = TRUE),
        ext_idf_path
    ))
    ext_idf <- read_idf(ext_idf_path)
    ext_idf$set(RunPeriod := list(begin_month = 1L, begin_day_of_month = 1L,
        end_month = 1L, end_day_of_month = 1L))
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
    m_ext <- jsonlite::fromJSON(p_ext_unrun,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_false(isTRUE(m_ext$inputs$model_store$models[[1L]]$sql))
    expect_false(isTRUE(m_ext$inputs$model_store$models[[1L]]$dict))

    r_ext <- read_job(p_ext_unrun, validate = TRUE, verify = "error")
    r_ext$run(dir = file.path(moved, "rerun_ext"), copy_external = FALSE, echo = FALSE)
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
    r_ext_regen$run(dir = file.path(moved, "rerun_ext_regen"), copy_external = FALSE, echo = FALSE)
    expect_true(r_ext_regen$status()$successful)
    expect_gt(nrow(r_ext_regen$report_data()), 0L)
    expect_s3_class(r_ext_regen$read_rdd(), "RddFile")
})
