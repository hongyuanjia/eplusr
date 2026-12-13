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

test_that("save_job() writes portable cross-directory relative paths and restores after moving project", {
    skip_on_cran()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    parent <- tempfile("eplusr-rel-proj-")
    proj <- file.path(parent, "proj")
    raw_dir <- file.path(proj, "data-raw")
    sim_deep <- file.path(proj, "data", "sim", "case1")
    sim_sib <- file.path(proj, "sim")
    dir.create(raw_dir, recursive = TRUE)
    dir.create(sim_deep, recursive = TRUE)
    dir.create(sim_sib, recursive = TRUE)
    on.exit(unlink(parent, recursive = TRUE), add = TRUE)

    idf_path <- file.path(raw_dir, "model.idf")
    epw_path <- file.path(raw_dir, "weather.epw")
    empty_idf()$save(idf_path)
    writeLines("", epw_path)

    job <- eplus_job(idf_path, epw_path)

    # Multi-level parent (../../../data-raw/...) and subdirectory snapshot
    m_deep_path <- file.path(sim_deep, "job.json")
    save_job(job, m_deep_path, relative = TRUE)
    m_deep <- jsonlite::fromJSON(m_deep_path,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_identical(m_deep$inputs$epw, "../../../data-raw/weather.epw")
    expect_identical(m_deep$inputs$model_store$models[[1L]]$source_path, "../../../data-raw/model.idf")
    expect_identical(
        m_deep$inputs$model_store$models[[1L]]$prepared_path,
        "job_files/model_store/models/0001/model.idf"
    )

    # Sibling directory (../data-raw/...) including ParametricJob run_cases[].epw
    m_sib_path <- file.path(sim_sib, "job.json")
    save_job(job, m_sib_path, relative = TRUE)
    m_sib <- jsonlite::fromJSON(m_sib_path,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_identical(m_sib$inputs$epw, "../data-raw/weather.epw")

    param <- param_job(idf_path, epw_path)
    param$apply_measure(function(idf, x) idf, x = 1L, .names = "c")
    m_param_path <- file.path(sim_sib, "param.json")
    save_job(param, m_param_path, relative = TRUE)
    m_param <- jsonlite::fromJSON(m_param_path,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_identical(m_param$parametric$run_cases[[1L]]$epw, "../data-raw/weather.epw")

    # Same directory
    m_same_path <- file.path(raw_dir, "job.json")
    save_job(job, m_same_path, relative = TRUE)
    m_same <- jsonlite::fromJSON(m_same_path,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_identical(m_same$inputs$epw, "weather.epw")

    # relative = FALSE keeps absolute path
    m_abs_path <- file.path(sim_sib, "job_abs.json")
    save_job(job, m_abs_path, relative = FALSE)
    m_abs <- jsonlite::fromJSON(m_abs_path,
        simplifyVector = FALSE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
    expect_identical(m_abs$inputs$epw, normalizePath(epw_path))

    # Round-trip after moving the entire project directory
    moved <- file.path(parent, "moved_proj")
    expect_true(file.rename(proj, moved))
    restored <- read_job(file.path(moved, "data", "sim", "case1", "job.json"))
    expect_identical(unname(restored$path("idf")), normalizePath(file.path(moved, "data-raw", "model.idf")))
    expect_identical(unname(restored$path("epw")), normalizePath(file.path(moved, "data-raw", "weather.epw")))
})
