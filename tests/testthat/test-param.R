test_that("Parametric methods", {
    skip_on_cran()

    # can stop if idf is not saved
    expect_error(
        param_job(empty_idf(LATEST_EPLUS_VER), NULL),
        class = "eplusr_error_idf_not_local"
    )

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )

    param <- param_job(path_idf, path_epw)

    # $version()
    expect_equal(param$version(), numeric_version(LATEST_EPLUS_VER))

    # $seed()
    expect_s3_class(param$seed(), "Idf")
    expect_s3_class(param$seed(new = path_idf), "ParametricJob")

    # $weather()
    expect_s3_class(param$weather(), "Epw")
    expect_null(param_job(path_idf, NULL)$weather())

    # $weathers()
    path_epws <- path_eplus_weather(
        LATEST_EPLUS_VER,
        c(
            "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw",
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )
    )
    param <- param_job(path_idf, NULL)
    expect_s3_class(
        param$weathers(path_epws, names = c("sf", "golden")),
        "ParametricJob"
    )
    expect_equal(
        ignore_attr = TRUE,
        param$weathers(),
        data.table(
            weather_index = 1:2,
            weather_case = c("sf", "golden"),
            epw = normalizePath(path_epws)
        )
    )
    expect_type(param$weather(), "list")
})

test_that("$apply_measure()", {
    skip_on_cran()

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path_idf, NULL)

    mea <- function(idf, num) idf

    expect_error(param$apply_measure(function(idf) idf))
    expect_error(param$apply_measure(function(idf, ...) 1, a = 1:5))
    expect_s3_class(
        param$apply_measure(mea, num = 1:2, .names = "case"),
        "ParametricJob"
    )
    expect_equal(names(param$models()), c("case_1", "case_2"))
    expect_error(param$apply_measure(mea, num = 1:2, .names = c("a", "b", "c")))

    eplusr_option(verbose_info = FALSE)
    param <- param_job(path_idf, NULL)
    eplusr_option(verbose_info = TRUE)
    expect_message(
        param$apply_measure(function(idf, num) idf, num = 1:2),
        "function"
    )
    expect_message(param$apply_measure(mea, num = 1:2), "mea")

    param <- param_job(path_idf, NULL)
    msg <- catch_cnd(param$apply_measure(mea, num = 1:27))
    expect_s3_class(msg, "eplusr_message_param_measure")
    expect_match(conditionMessage(msg), "... and 7 more", fixed = TRUE)
    expect_match(conditionMessage(msg), "[20]: mea_20", fixed = TRUE)
    expect_no_match(conditionMessage(msg), "[21]: mea_21", fixed = TRUE)
})

test_that("$param()", {
    skip_on_cran()

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path, NULL)

    expect_s3_class(
        class = "ParametricJob",
        param$param(
            "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8)),
            .cross = TRUE
        )
    )
    expect_equal(length(param$models()), 3L)

    expect_s3_class(
        class = "ParametricJob",
        param$param(
            Material := list(
                Thickness = seq(0.1, 1, length.out = 3),
                Conductivity = seq(0.1, 0.6, length.out = 3)
            ),
            "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8))
        )
    )
    expect_equal(length(param$models()), 3L)

    expect_s3_class(
        class = "ParametricJob",
        param$param(
            Material := list(
                Thickness = seq(0.1, 1, length.out = 3),
                Conductivity = seq(0.1, 0.6, length.out = 3)
            ),
            "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8)),
            .cross = TRUE
        )
    )
    expect_equal(length(param$models()), 27L)

    expect_error(
        param$param(
            "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8)),
            .names = c("p1", "p2")
        )
    )
    expect_s3_class(
        class = "ParametricJob",
        param$param(
            "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8)),
            .names = "fan_eff"
        )
    )
})

test_that("$param() supports .case_names on direct-patch and fallback paths", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path, NULL)

    # Exact case names vector on direct-patch path
    expect_s3_class(
        param$param(
            "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8)),
            .names = "fan_eff",
            .case_names = c("low", "mid", "high")
        ),
        "ParametricJob"
    )
    expect_identical(param$cases()$case, c("low", "mid", "high"))
    expect_identical(names(param$models()), c("low", "mid", "high"))

    # Scalar prefix with n_cases > 1 (zero-padded when >= 10)
    param$param(
        "Supply Fan 1" = list(
            fan_total_efficiency = seq(0.1, 0.9, length.out = 10L)
        ),
        .case_names = "cfg"
    )
    expect_identical(param$cases()$case, sprintf("cfg_%02d", 1:10))

    # Scalar name when n_cases == 1 stays verbatim
    param$param(
        "Supply Fan 1" = list(fan_total_efficiency = 0.6),
        .case_names = "single"
    )
    expect_identical(param$cases()$case, "single")

    # Duplicate names are deduplicated with "_"
    param$param(
        "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8)),
        .case_names = c("dup", "dup", "high")
    )
    expect_identical(param$cases()$case, c("dup", "dup_1", "high"))

    # Invalid length fails fast before mutating cases
    p_err <- param_job(path, NULL)
    expect_error(
        p_err$param(
            "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8)),
            .case_names = c("a", "b")
        ),
        class = "eplusr_error_param_names"
    )
    expect_null(p_err$cases())

    # .names + .case_names + .cross = TRUE + multi-weather Cartesian run-case names
    path_epws <- path_eplus_weather(
        LATEST_EPLUS_VER,
        c(
            "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw",
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )
    )
    p_cross <- param_job(path, NULL)
    p_cross$weathers(path_epws, names = c("sf", "golden"))
    p_cross$param(
        "Supply Fan 1" = list(fan_total_efficiency = c(0.4, 0.7)),
        c("GP01", "GP02") := list(thickness = c(0.01, 0.02)),
        .names = c("fan_eff", "thick"),
        .case_names = c("c_a", "c_b", "c_c", "c_d"),
        .cross = TRUE
    )
    expect_identical(p_cross$cases()$case, c("c_a", "c_b", "c_c", "c_d"))
    expect_identical(
        p_cross$cases("run")$case,
        c(
            "c_a__sf",
            "c_a__golden",
            "c_b__sf",
            "c_b__golden",
            "c_c__sf",
            "c_c__golden",
            "c_d__sf",
            "c_d__golden"
        )
    )

    # Fallback path (unmaterialized extensible field) covers NULL, prefix, exact, duplicates, invalid length & save_job/read_job
    path_1z <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    p_ext <- param_job(path_1z, NULL)
    surf_nm <- p_ext$seed()$object_name(
        "BuildingSurface:Detailed",
        simplify = TRUE
    )[[1L]]
    ext_args <- setNames(
        list(list(
            vertex_5_x_coordinate = c(1, 2),
            vertex_5_y_coordinate = c(3, 4),
            vertex_5_z_coordinate = c(5, 6)
        )),
        surf_nm
    )

    # Default NULL case names on fallback path
    do.call(p_ext$param, c(ext_args, list(.names = c("vx", "vy", "vz"))))
    expect_identical(p_ext$cases()$case, c("case_1", "case_2"))

    # Scalar prefix and duplicate deduplication on fallback path
    do.call(p_ext$param, c(ext_args, list(.case_names = "ext")))
    expect_identical(p_ext$cases()$case, c("ext_1", "ext_2"))
    do.call(p_ext$param, c(ext_args, list(.case_names = c("dup", "dup"))))
    expect_identical(p_ext$cases()$case, c("dup", "dup_1"))

    # Invalid length on fallback path fails fast
    expect_error(
        do.call(p_ext$param, c(ext_args, list(.case_names = c("a", "b", "c")))),
        class = "eplusr_error_param_names"
    )

    # Exact vector on fallback path + save_job/read_job round-trip
    do.call(
        p_ext$param,
        c(
            ext_args,
            list(
                .names = c("vx", "vy", "vz"),
                .case_names = c("ext_a", "ext_b")
            )
        )
    )
    expect_identical(p_ext$cases()$case, c("ext_a", "ext_b"))
    expect_identical(names(p_ext$models()), c("ext_a", "ext_b"))

    manifest_path <- tempfile(fileext = ".json")
    on.exit(unlink(manifest_path), add = TRUE)
    save_job(p_ext, manifest_path, overwrite = TRUE)
    manifest <- jsonlite::read_json(manifest_path, simplifyVector = FALSE)
    expect_true(isTRUE(manifest$parametric$replayable))
    reloaded <- read_job(manifest_path)
    expect_identical(reloaded$cases()$case, c("ext_a", "ext_b"))
})

test_that("$models()", {
    skip_on_cran()

    eplusr_option(verbose_info = FALSE)
    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path_idf, NULL)

    expect_null(param$models())
    expect_identical(expect_invisible(param$models("new name")), param)

    param$apply_measure(function(idf, num) idf, num = 1:2)

    expect_type(param$models(), "list")
    expect_equal(length(param$models()), 2)
    expect_equal(names(param$models()), c("case_1", "case_2"))

    expect_identical(expect_invisible(param$models(names = "model")), param)
    expect_equal(names(param$models()), c("model_1", "model_2"))
    expect_error(
        param$models(names = c("a", "b", "c")),
        class = "eplusr_error_param_names"
    )

    models <- param$models()
    models[[1L]]$set(Material := list(thickness = 0.05))
    expect_false(param$models()[[1L]]$is_unsaved())
})

test_that("$cases()", {
    skip_on_cran()

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")

    param <- param_job(path, NULL)

    expect_null(param$cases())

    param$param(
        "Supply Fan 1" = list(
            fan_total_efficiency = c(0.1, 0.2),
            availability_schedule_name = c("FanAvailSched", "Always On")
        ),
        c("GP01", "GP02") := .(thickness = c(0.01, 0.02))
    )
    expect_equal(
        ignore_attr = TRUE,
        param$cases(),
        data.table(
            index = 1:2,
            case = c("case_1", "case_2"),
            param_1 = c(0.1, 0.2),
            param_2 = c("FanAvailSched", "Always On"),
            param_3 = c(0.01, 0.02)
        )
    )

    param$apply_measure(
        function(idf, eff, sch) {
            idf$set(
                "Supply Fan 1" = list(
                    fan_total_efficiency = eff,
                    availability_schedule_name = sch
                )
            )
            idf
        },
        c("FanAvailSched", "Always On"),
        eff = c(0.1, 0.2)
    )
    expect_equal(
        ignore_attr = TRUE,
        param$cases(),
        data.table(
            index = 1:2,
            case = c("case_1", "case_2"),
            eff = c(0.1, 0.2),
            sch = c("FanAvailSched", "Always On")
        )
    )

    path_epws <- path_eplus_weather(
        LATEST_EPLUS_VER,
        c(
            "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw",
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )
    )
    param$weathers(path_epws, names = c("sf", "golden"))
    expect_equal(
        ignore_attr = TRUE,
        param$cases("run"),
        data.table(
            index = 1:4,
            case = c(
                "case_1__sf",
                "case_1__golden",
                "case_2__sf",
                "case_2__golden"
            ),
            model_index = c(1L, 1L, 2L, 2L),
            model_case = c("case_1", "case_1", "case_2", "case_2"),
            weather_index = c(1L, 2L, 1L, 2L),
            weather_case = c("sf", "golden", "sf", "golden"),
            epw = normalizePath(path_epws[c(1L, 2L, 1L, 2L)]),
            eff = c(0.1, 0.1, 0.2, 0.2),
            sch = c("FanAvailSched", "FanAvailSched", "Always On", "Always On")
        )
    )

    param <- param_job(path, path_epws)
    expect_null(param$cases())
    expect_equal(
        ignore_attr = TRUE,
        param$cases("run"),
        data.table(
            index = 1:2,
            case = tools::file_path_sans_ext(basename(path_epws)),
            model_index = c(1L, 1L),
            model_case = c("seed", "seed"),
            weather_index = 1:2,
            weather_case = tools::file_path_sans_ext(basename(path_epws)),
            epw = normalizePath(path_epws)
        )
    )
})

test_that("$models(names = ...) and $weathers(names = ...) rename cases without loading IDFs and enforce guards", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path, NULL)

    # No models yet: gentle no-op returning self invisibly
    expect_identical(expect_invisible(param$models(names = c("a", "b"))), param)
    expect_null(param$cases())

    # Single default design-day weather can be renamed without supplying epws
    expect_identical(expect_invisible(param$weathers(names = "ddy")), param)
    expect_identical(param$weathers()$weather_case, "ddy")

    param$param(
        "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8)),
        .names = "fan_eff"
    )
    uuid_before <- get_priv_env(param)$m_log$uuid

    # Verify zero IDF loading from JobModelStore
    store <- get_priv_env(param)$m_model_store
    load_count <- 0L
    orig_load <- store$load_model
    unlockBinding("load_model", store)
    store$load_model <- function(model_id) {
        load_count <<- load_count + 1L
        orig_load(model_id)
    }

    res <- expect_invisible(param$models(names = c("led", "mid", "base")))
    expect_identical(res, param)
    expect_equal(load_count, 0L)
    expect_false(identical(get_priv_env(param)$m_log$uuid, uuid_before))
    expect_identical(param$cases()$case, c("led", "mid", "base"))
    expect_identical(param$cases("run")$case, c("led", "mid", "base"))

    # Scalar prefix and duplicate deduplication on $models(names = ...)
    param$models(names = "cfg")
    expect_identical(param$cases()$case, c("cfg_1", "cfg_2", "cfg_3"))
    param$models(names = c("dup", "dup", "base"))
    expect_identical(param$cases()$case, c("dup", "dup_1", "base"))
    expect_equal(load_count, 0L)

    # Multi-weather run-case regeneration via both $models(names = ...) and $weathers(names = ...)
    path_epws <- path_eplus_weather(
        LATEST_EPLUS_VER,
        c(
            "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw",
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )
    )
    param$weathers(path_epws, names = c("sf", "golden"))
    param$models(names = c("led", "mid", "base"))
    expect_identical(param$cases()$case, c("led", "mid", "base"))
    expect_identical(
        param$cases("run")$case,
        c(
            "led__sf",
            "led__golden",
            "mid__sf",
            "mid__golden",
            "base__sf",
            "base__golden"
        )
    )
    expect_equal(load_count, 0L)

    # Rename existing weathers in place without re-passing epws
    uuid_weather <- get_priv_env(param)$m_log$uuid
    res_w <- expect_invisible(param$weathers(names = c("sfo", "den")))
    expect_identical(res_w, param)
    expect_false(identical(get_priv_env(param)$m_log$uuid, uuid_weather))
    expect_identical(param$weathers()$weather_case, c("sfo", "den"))
    expect_identical(
        param$cases("run")$case,
        c(
            "led__sfo",
            "led__den",
            "mid__sfo",
            "mid__den",
            "base__sfo",
            "base__den"
        )
    )
    expect_equal(load_count, 0L)

    # Scalar prefix and duplicate deduplication on $weathers(names = ...)
    param$weathers(names = "loc")
    expect_identical(param$weathers()$weather_case, c("loc_1", "loc_2"))
    param$weathers(names = c("site", "site"))
    expect_identical(param$weathers()$weather_case, c("site", "site_1"))
    expect_error(
        param$weathers(names = c("a", "b", "c")),
        class = "eplusr_error_param_names"
    )
    param$weathers(names = c("sf", "golden"))
    expect_equal(load_count, 0L)

    # Seed-only multi-weather rename via $weathers(names = ...)
    p_seed_only <- param_job(path, path_epws)
    p_seed_only$weathers(names = c("sf", "golden"))
    expect_identical(p_seed_only$cases("run")$case, c("sf", "golden"))

    # Validation error: wrong length on $models(names = ...)
    expect_error(
        param$models(names = c("a", "b")),
        class = "eplusr_error_param_names"
    )

    # Round-trip via save_job() / read_job()
    manifest_path <- tempfile(fileext = ".json")
    on.exit(unlink(manifest_path), add = TRUE)
    save_job(param, manifest_path, overwrite = TRUE)
    reloaded <- read_job(manifest_path)
    expect_identical(reloaded$cases()$case, c("led", "mid", "base"))
    expect_identical(
        reloaded$cases("run")$case,
        c(
            "led__sf",
            "led__golden",
            "mid__sf",
            "mid__golden",
            "base__sf",
            "base__golden"
        )
    )

    # Restore original load_model before running-job & stale-seed checks
    store$load_model <- orig_load

    # Running-job guard on $models(names = ...), $weathers(names = ...), $param(), $apply_measure()
    priv <- get_priv_env(param)
    fake_proc <- structure(
        list(is_alive = function() TRUE),
        class = "r_process"
    )
    priv$m_job <- fake_proc
    on.exit(priv$m_job <- NULL, add = TRUE)
    expect_error(
        param$models(names = c("x", "y", "z")),
        class = "eplusr_error_param_running"
    )
    expect_error(
        param$weathers(names = c("w1", "w2")),
        class = "eplusr_error_param_running"
    )
    expect_error(
        param$param("Supply Fan 1" = list(fan_total_efficiency = c(0.2, 0.4))),
        class = "eplusr_error_param_running"
    )
    expect_error(
        param$apply_measure(function(idf, num) idf, num = 1:2),
        class = "eplusr_error_param_running"
    )
    # Read-only $cases() and $weathers() still work while running
    expect_identical(param$cases()$case, c("led", "mid", "base"))
    expect_identical(param$weathers()$weather_case, c("sf", "golden"))
    priv$m_job <- NULL

    # Stale seed guard on $models(names = ...)
    param$seed(new = path)
    expect_error(
        param$models(names = c("x", "y", "z")),
        class = "eplusr_error_param_models_stale"
    )
})

test_that("$run()", {
    skip_on_cran()
    skip_if_not_integration()

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path, NULL)

    expect_error(param$run(), "No measure")

    param$apply_measure(function(idf, num) idf, num = 1:2)
    param$models()[[1L]]$set(Material := list(thickness = 0.05))
    expect_s3_class(param$run(), "ParametricJob")

    path_epw <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
    )
    param <- param_job(path, path_epw)
    param$apply_measure(function(idf, num) idf, num = 1:2)
    expect_s3_class(param$run(), "ParametricJob")
})

test_that("$seed(new=) invalidates generated parametric models", {
    skip_on_cran()

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path, NULL)
    param$apply_measure(function(idf, num) idf, num = 1:2)

    expect_s3_class(param$seed(new = path), "ParametricJob")
    expect_error(param$models(), class = "eplusr_error_param_models_stale")
    expect_error(param$cases(), class = "eplusr_error_param_models_stale")
    expect_error(param$save(), class = "eplusr_error_param_models_stale")
    expect_error(param$run(), class = "eplusr_error_param_models_stale")

    expect_s3_class(
        param$apply_measure(function(idf, num) idf, num = 1:2),
        "ParametricJob"
    )
    expect_equal(names(param$models()), c("case_1", "case_2"))
})

test_that("$save()", {
    skip_on_cran()

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path, NULL)
    expect_error(param$save())

    param$apply_measure(function(idf, num) idf, num = 1:2)
    expect_equal(
        ignore_attr = TRUE,
        param$save(),
        data.table(
            model = normalizePath(file.path(
                tempdir(),
                c("case_1", "case_2"),
                c("case_1.idf", "case_2.idf")
            )),
            weather = NA_character_
        )
    )

    param <- param_job(
        path,
        path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
        )
    )
    param$apply_measure(function(idf, num) idf, num = 1:2)
    expect_equal(
        ignore_attr = TRUE,
        param$save(separate = FALSE),
        data.table(
            model = normalizePath(file.path(
                tempdir(),
                c("case_1.idf", "case_2.idf")
            )),
            weather = normalizePath(file.path(
                tempdir(),
                "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
            ))
        )
    )

    path_epws <- path_eplus_weather(
        LATEST_EPLUS_VER,
        c(
            "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw",
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )
    )
    param <- param_job(path, NULL)
    param$weathers(path_epws, names = c("sf", "golden"))
    param$apply_measure(function(idf, num) idf, num = 1:2)
    expect_equal(
        ignore_attr = TRUE,
        param$save(separate = FALSE),
        data.table(
            model = normalizePath(file.path(
                tempdir(),
                c(
                    "case_1__sf.idf",
                    "case_1__golden.idf",
                    "case_2__sf.idf",
                    "case_2__golden.idf"
                )
            )),
            weather = normalizePath(file.path(
                tempdir(),
                basename(path_epws[c(1L, 2L, 1L, 2L)])
            ))
        )
    )
})

test_that("$print()", {
    skip_on_cran()

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path, NULL)
    expect_output(param$print())

    mea <- function(idf, num) idf
    param$apply_measure(mea, num = 1:2)
    expect_output(param$print())

    param <- param_job(path, NULL)
    suppressMessages(param$apply_measure(mea, num = 1:27))
    out <- paste0(utils::capture.output(param$print()), collapse = "\n")
    expect_match(out, "Simulation Status Summary")
    expect_match(out, "idle: 27")
    expect_match(out, "... and 7 more", fixed = TRUE)
    expect_match(out, "Use $cases() to inspect all cases", fixed = TRUE)
    expect_no_match(out, "mea_21", fixed = TRUE)
})

test_that("==.ParametricJob and !=.ParametricJob", {
    skip_on_cran()

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path, NULL)

    expect_false(param == 1)
    expect_true(param == param)
    expect_false(param != param)
})

test_that("$param() direct batch-patch matches idf$update() byte-for-byte across all save_format options", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)
    read_bytes <- function(p) readBin(p, "raw", n = file.info(p)$size + 16L)

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")

    for (fmt_opt in c("sorted", "new_top", "new_bot", "asis")) {
        with_option(list(save_format = fmt_opt), {
            p_fast <- param_job(path, NULL)
            p_fast$param(
                "Supply Fan 1" = list(
                    fan_total_efficiency = c(0.4, 0.7),
                    availability_schedule_name = c("FanAvailSched", "Always On")
                ),
                c("GP01", "GP02") := list(thickness = c(0.015, 0.025))
            )

            p_ref <- param_job(path, NULL)
            p_ref$apply_measure(
                function(idf, eff, sch, thk) {
                    dt <- data.table(
                        id = c(
                            idf$object("Supply Fan 1")$id(),
                            idf$object("Supply Fan 1")$id(),
                            idf$object("GP01")$id(),
                            idf$object("GP02")$id()
                        ),
                        class = c(
                            "Fan:VariableVolume",
                            "Fan:VariableVolume",
                            "Material",
                            "Material"
                        ),
                        index = c(3L, 2L, 3L, 3L),
                        value = c(
                            as.character(eff),
                            sch,
                            as.character(thk),
                            as.character(thk)
                        )
                    )
                    idf$update(dt)
                    idf
                },
                eff = c(0.4, 0.7),
                sch = c("FanAvailSched", "Always On"),
                thk = c(0.015, 0.025)
            )

            fast_paths <- get_priv_env(p_fast)$m_model_store$case_model_paths()
            ref_paths <- get_priv_env(p_ref)$m_model_store$case_model_paths()
            expect_equal(length(fast_paths), 2L)
            for (i in seq_along(fast_paths)) {
                expect_identical(
                    read_bytes(fast_paths[[i]]),
                    read_bytes(ref_paths[[i]])
                )
            }
        })
    }
})

test_that("$param() validates fail-fast before writing and handles Name/NA fallbacks", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param <- param_job(path, NULL)
    param$param("Supply Fan 1" = list(fan_total_efficiency = c(0.5, 0.6)))
    old_cases <- param$cases()
    old_paths <- get_priv_env(param)$m_model_store$case_model_paths()

    # Invalid range fails fast without clobbering existing cases
    expect_error(
        param$param("Supply Fan 1" = list(fan_total_efficiency = c(0.5, 2.5))),
        class = "eplusr_error_validity_check"
    )
    expect_equal(param$cases(), old_cases)
    expect_equal(
        get_priv_env(param)$m_model_store$case_model_paths(),
        old_paths
    )

    # Invalid object-list reference fails fast
    expect_error(
        param$param(
            "Supply Fan 1" = list(
                availability_schedule_name = c(
                    "FanAvailSched",
                    "NoSuchSchedule"
                )
            )
        ),
        class = "eplusr_error_validity_check"
    )
    expect_equal(param$cases(), old_cases)

    # validate_level = "none" allows out-of-range values
    with_option(list(validate_level = "none"), {
        p_none <- param_job(path, NULL)
        expect_s3_class(
            p_none$param(
                "Supply Fan 1" = list(fan_total_efficiency = c(0.5, 2.5))
            ),
            "ParametricJob"
        )
        expect_equal(
            p_none$models()[[2L]]$object("Supply Fan 1")$Fan_Total_Efficiency,
            2.5
        )
    })

    # Mixed numeric + "autosize" character vector works on direct-patch path
    p_auto <- param_job(path, NULL)
    expect_s3_class(
        p_auto$param(
            "Supply Fan 1" = list(maximum_flow_rate = c("autosize", 1.5, 2.0))
        ),
        "ParametricJob"
    )
    auto_mods <- p_auto$models()
    expect_equal(
        auto_mods[[1L]]$object("Supply Fan 1")$Maximum_Flow_Rate,
        "autosize"
    )
    expect_equal(auto_mods[[2L]]$object("Supply Fan 1")$Maximum_Flow_Rate, 1.5)
    expect_equal(auto_mods[[3L]]$object("Supply Fan 1")$Maximum_Flow_Rate, 2.0)

    # Name field fallback updates referencing Construction objects
    p_nm <- param_job(path, NULL)
    p_nm$param("GP01" = list(name = c("GP01_A", "GP01_B")))
    mods <- p_nm$models()
    expect_true(mods[[1L]]$is_valid_name("GP01_A"))
    expect_equal(mods[[1L]]$object("WALL-1")$Layer_4, "GP01_A")
    expect_equal(mods[[2L]]$object("WALL-1")$Layer_4, "GP01_B")
})

test_that("$apply_measure() streams arbitrary measures, preserves atomicity, isolates seed cache, and defers MD5", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)
    read_bytes <- function(p) readBin(p, "raw", n = file.info(p)$size + 16L)

    path_z5 <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    path_1z <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    param <- param_job(path_z5, NULL)

    # Seed cache isolation: mutating returned $seed() must not affect cached seed
    s1 <- param$seed()
    s1$set("Supply Fan 1" = list(fan_total_efficiency = 0.123))
    expect_false(identical(
        param$seed()$object("Supply Fan 1")$Fan_Total_Efficiency,
        0.123
    ))

    # Foreign read_idf() measure (Branch 3) produces exact foreign model
    param$apply_measure(
        function(idf, path) read_idf(path),
        path = c(path_1z, path_1z),
        .names = "ext"
    )
    ext_mods <- param$models()
    expect_equal(names(ext_mods), c("ext_1", "ext_2"))
    expect_false(ext_mods[[1L]]$is_valid_name("Supply Fan 1"))
    expect_true(ext_mods[[1L]]$is_valid_name("ZONE ONE"))

    # Recycled scalar argument matches mapply semantics
    param$apply_measure(
        function(idf, eff, scale) {
            idf$set("Supply Fan 1" = list(fan_total_efficiency = eff * scale))
            idf
        },
        eff = c(0.4, 0.6),
        scale = 1.0,
        .names = "rec"
    )
    expect_equal(
        vapply(
            param$models(),
            function(m) m$object("Supply Fan 1")$Fan_Total_Efficiency,
            numeric(1L)
        ),
        c(rec_1 = 0.4, rec_2 = 0.6)
    )

    # List argument containing NULL preserves named & positional argument slots
    param$apply_measure(
        function(idf, eff, opt) {
            if (!is.null(opt)) {
                idf$set("Supply Fan 1" = list(fan_total_efficiency = opt))
            } else {
                idf$set("Supply Fan 1" = list(fan_total_efficiency = eff))
            }
            idf
        },
        eff = c(0.45, 0.55),
        opt = list(NULL, 0.85),
        .names = "nul"
    )
    expect_equal(
        vapply(
            param$models(),
            function(m) m$object("Supply Fan 1")$Fan_Total_Efficiency,
            numeric(1L)
        ),
        c(nul_1 = 0.45, nul_2 = 0.85)
    )

    # Toggling view_in_ip invalidates cached seed unit system
    expect_false(get_priv_env(param$seed())$m_log$view_in_ip)
    with_option(list(view_in_ip = TRUE), {
        expect_true(get_priv_env(param$seed())$m_log$view_in_ip)
    })
    expect_false(get_priv_env(param$seed())$m_log$view_in_ip)

    # Deferred MD5: signatures are NA in raw table until queried, then populated on demand
    store <- get_priv_env(param)$m_model_store
    raw_models <- get_priv_env(store)$m_models
    expect_true(anyNA(raw_models$signature))
    sigs <- store$case_signatures()
    expect_false(anyNA(sigs))
    expect_true(all(nzchar(sigs)))

    # Mid-batch error keeps previous cases intact and cleans up reserved directories
    old_cases <- param$cases()
    store_root <- get_priv_env(store)$m_model_dir
    dirs_before <- list.dirs(store_root, recursive = FALSE)
    expect_error(
        param$apply_measure(
            function(idf, i) {
                if (i == 2L) {
                    stop("boom on case 2")
                }
                idf
            },
            i = 1:3
        ),
        "boom on case 2"
    )
    expect_equal(param$cases(), old_cases)
    expect_equal(list.dirs(store_root, recursive = FALSE), dirs_before)

    # saveRDS + reload preserves truelength > 0 on store, case state, and cached seed
    f_rds <- tempfile(fileext = ".rds")
    on.exit(unlink(f_rds), add = TRUE)
    saveRDS(param, f_rds)
    reloaded <- reload(readRDS(f_rds))
    r_priv <- get_priv_env(reloaded)
    expect_true(
        data.table::truelength(get_priv_env(r_priv$m_model_store)$m_models) > 0L
    )
    expect_true(
        data.table::truelength(
            get_priv_env(r_priv$m_case_state)$m_model_cases
        ) >
            0L
    )
    expect_true(
        data.table::truelength(get_priv_env(reloaded$seed())$idf_env()$value) >
            0L
    )
})

test_that("JobModelStore$materialize_cases() tracks paths in O(N) and caches external dependency resolution", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    root <- tempfile("eplusr-materialize-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    # 1. Model with NO external dependencies: copy_external = TRUE avoids read_idf()
    path_no_ext <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    param_no_ext <- param_job(path_no_ext, NULL)
    param_no_ext$param(
        "Supply Fan 1" = list(fan_total_efficiency = c(0.4, 0.5, 0.6, 0.7))
    )
    store_no_ext <- get_priv_env(param_no_ext)$m_model_store

    out_no_ext <- file.path(
        root,
        "no_ext",
        c("c1.idf", "c2.idf", "c3.idf", "c4.idf")
    )
    load_count_0 <- 0L
    orig_load_0 <- store_no_ext$load_model
    unlockBinding("load_model", store_no_ext)
    store_no_ext$load_model <- function(model_id) {
        load_count_0 <<- load_count_0 + 1L
        orig_load_0(model_id)
    }
    res_no_ext <- store_no_ext$materialize_cases(
        out_no_ext,
        copy_external = TRUE
    )
    expect_equal(load_count_0, 0L)
    expect_true(all(file.exists(unique(res_no_ext$paths))))
    expect_equal(res_no_ext$resources, rep(list(NULL), 4L))

    # 2. Model WITH Schedule:File external dependency: shared seed resolves once across N cases
    csv_1 <- file.path(root, "sched_a.csv")
    csv_2 <- file.path(root, "sched_b.csv")
    writeLines(c("Header", rep("1.0", 24L)), csv_1)
    writeLines(c("Header", rep("0.5", 24L)), csv_2)

    seed_ext_path <- file.path(root, "seed_ext.idf")
    idf_seed <- read_idf(path_no_ext)
    idf_seed$add(
        Schedule_File = list(
            name = "ExtSched1",
            schedule_type_limits_name = "Fraction",
            file_name = normalizePath(csv_1),
            column_number = 1L,
            rows_to_skip_at_top = 1L
        )
    )
    idf_seed$save(seed_ext_path, overwrite = TRUE, copy_external = FALSE)

    param_ext <- param_job(seed_ext_path, NULL)
    param_ext$param(
        "Supply Fan 1" = list(fan_total_efficiency = c(0.4, 0.5, 0.6, 0.7, 0.8))
    )
    store_ext <- get_priv_env(param_ext)$m_model_store

    out_ext <- file.path(
        root,
        "ext_cases",
        paste0("case_", 1:5),
        paste0("case_", 1:5, ".idf")
    )
    load_count_1 <- 0L
    orig_load_1 <- store_ext$load_model
    unlockBinding("load_model", store_ext)
    store_ext$load_model <- function(model_id) {
        load_count_1 <<- load_count_1 + 1L
        orig_load_1(model_id)
    }
    res_ext <- store_ext$materialize_cases(out_ext, copy_external = TRUE)

    # Only the first case parsed via load_model(); cases 2..5 hit the cached external-dep resolution
    expect_equal(load_count_1, 1L)
    for (k in 1:5) {
        expected_csv <- normalizePath(file.path(
            dirname(out_ext[[k]]),
            basename(csv_1)
        ))
        expect_true(file.exists(out_ext[[k]]))
        expect_true(file.exists(expected_csv))
        expect_equal(res_ext$resources[[k]], expected_csv)
        parsed <- read_idf(out_ext[[k]])
        expect_equal(parsed$object("ExtSched1")$File_Name, basename(csv_1))
        expect_equal(
            parsed$object("Supply Fan 1")$Fan_Total_Efficiency,
            c(0.4, 0.5, 0.6, 0.7, 0.8)[[k]]
        )
    }

    # 3. Measure overriding Schedule:File on one case copies the overridden CSV accurately
    param_mix <- param_job(seed_ext_path, NULL)
    param_mix$apply_measure(
        function(idf, csv) {
            if (!is.null(csv)) {
                idf$set(ExtSched1 = list(file_name = csv))
            }
            idf
        },
        csv = list(NULL, normalizePath(csv_2), NULL),
        .names = paste0("mix_", 1:3)
    )
    store_mix <- get_priv_env(param_mix)$m_model_store
    out_mix <- file.path(
        root,
        "mix_cases",
        paste0("mix_", 1:3),
        paste0("mix_", 1:3, ".idf")
    )
    load_count_2 <- 0L
    orig_load_2 <- store_mix$load_model
    unlockBinding("load_model", store_mix)
    store_mix$load_model <- function(model_id) {
        load_count_2 <<- load_count_2 + 1L
        orig_load_2(model_id)
    }
    res_mix <- store_mix$materialize_cases(out_mix, copy_external = TRUE)
    # 2 distinct external-dep signatures (csv_1 for cases 1 & 3, csv_2 for case 2)
    expect_equal(load_count_2, 2L)
    expect_equal(
        res_mix$resources[[1L]],
        normalizePath(file.path(dirname(out_mix[[1L]]), basename(csv_1)))
    )
    expect_equal(
        res_mix$resources[[2L]],
        normalizePath(file.path(dirname(out_mix[[2L]]), basename(csv_2)))
    )
    expect_equal(
        res_mix$resources[[3L]],
        normalizePath(file.path(dirname(out_mix[[3L]]), basename(csv_1)))
    )
    expect_true(file.exists(res_mix$resources[[2L]]))
    expect_equal(
        read_idf(out_mix[[2L]])$object("ExtSched1")$File_Name,
        basename(csv_2)
    )

    # 4. External-dep blocks exceeding 10,000 bytes hash safely without hitting R's symbol limit
    seed_big_path <- file.path(root, "seed_big_ext.idf")
    idf_big <- read_idf(path_no_ext)
    big_defs <- lapply(seq_len(60L), function(k) {
        list(
            name = sprintf("ExtSchedBig_%03d", k),
            schedule_type_limits_name = "Fraction",
            file_name = normalizePath(csv_1),
            column_number = 1L,
            rows_to_skip_at_top = 1L
        )
    })
    names(big_defs) <- rep("Schedule:File", length(big_defs))
    do.call(idf_big$add, big_defs)
    idf_big$save(seed_big_path, overwrite = TRUE, copy_external = FALSE)

    big_ext <- job_model_store_extract_ext_blocks(
        read_lines(seed_big_path, trim = FALSE)$string
    )
    expect_true(big_ext$ok)
    expect_gt(
        nchar(paste(big_ext$blocks, collapse = "\n\n"), type = "bytes"),
        10000L
    )

    param_big <- param_job(seed_big_path, NULL)
    param_big$param(
        "Supply Fan 1" = list(fan_total_efficiency = c(0.45, 0.55, 0.65))
    )
    store_big <- get_priv_env(param_big)$m_model_store
    out_big <- file.path(
        root,
        "big_cases",
        paste0("big_", 1:3),
        paste0("big_", 1:3, ".idf")
    )
    load_count_3 <- 0L
    orig_load_3 <- store_big$load_model
    unlockBinding("load_model", store_big)
    store_big$load_model <- function(model_id) {
        load_count_3 <<- load_count_3 + 1L
        orig_load_3(model_id)
    }
    res_big <- store_big$materialize_cases(out_big, copy_external = TRUE)
    expect_equal(load_count_3, 1L)
    for (k in 1:3) {
        exp_csv <- normalizePath(file.path(
            dirname(out_big[[k]]),
            basename(csv_1)
        ))
        expect_true(file.exists(out_big[[k]]))
        expect_true(file.exists(exp_csv))
        expect_equal(res_big$resources[[k]], exp_csv)
    }
})

test_that("$param() direct-patches unmaterialized non-extensible optional fields with byte-for-byte parity", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)
    read_bytes <- function(p) readBin(p, "raw", n = file.info(p)$size + 16L)

    path <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    param <- param_job(path, NULL)
    seed <- param$seed()
    idd_env <- get_priv_env(seed)$idd_env()
    idf_env <- get_priv_env(seed)$idf_env()
    tpl <- get_priv_env(param)$m_model_store$seed_template()

    # Verify HeatBalanceAlgorithm (cur=1) patching field 3 (skips field 2 with default 200)
    # and Zone (cur=9) patching field 13 (skips fields 10..12 with NA defaults) are BOTH direct-patch eligible
    dt_probe <- data.table(
        case_index = c(1L, 1L, 2L, 2L),
        object_id = c(4L, 18L, 4L, 18L),
        class_name = c(
            "HeatBalanceAlgorithm",
            "Zone",
            "HeatBalanceAlgorithm",
            "Zone"
        ),
        field_index = c(3L, 13L, 3L, 13L),
        value_chr = c("0.15", "Yes", "0.25", "No"),
        value_num = c(0.15, NA_real_, 0.25, NA_real_)
    )
    expect_true(param_can_direct_patch(idd_env, idf_env, dt_probe, tpl))

    # Run $param() across all save_format options and verify byte-for-byte parity with clone + $update()
    for (fmt_opt in c("sorted", "new_top", "new_bot")) {
        with_option(list(save_format = fmt_opt), {
            p <- param_job(path, NULL)
            p$param(
                HeatBalanceAlgorithm := list(..3 = c(0.15, 0.25)),
                `ZONE ONE` = list(part_of_total_floor_area = c("Yes", "No")),
                .cross = FALSE
            )
            paths <- get_priv_env(p)$m_model_store$case_model_paths()
            vals3 <- c("0.15", "0.25")
            vals13 <- c("Yes", "No")
            for (k in 1:2) {
                f_ref <- tempfile(fileext = ".idf")
                on.exit(unlink(f_ref), add = TRUE)
                cl <- p$seed()$clone(deep = TRUE)
                cl$update(data.table(
                    id = c(4L, 18L),
                    class = c("HeatBalanceAlgorithm", "Zone"),
                    index = c(3L, 13L),
                    value = c(vals3[[k]], vals13[[k]])
                ))
                cl$save(
                    f_ref,
                    format = fmt_opt,
                    overwrite = TRUE,
                    copy_external = FALSE
                )
                expect_identical(read_bytes(paths[[k]]), read_bytes(f_ref))
            }
        })
    }

    # Invalid value on an unmaterialized optional field fails fast before writing
    p_err <- param_job(path, NULL)
    expect_error(
        p_err$param(
            `ZONE ONE` = list(
                part_of_total_floor_area = c("Yes", "InvalidChoice")
            )
        ),
        class = "eplusr_error_validity_check"
    )
    expect_null(p_err$cases())

    # Unmaterialized extensible field still falls back cleanly and produces exact result
    p_ext <- param_job(path, NULL)
    surf_nm <- seed$object_name("BuildingSurface:Detailed", simplify = TRUE)[[
        1L
    ]]
    expect_s3_class(
        do.call(
            p_ext$param,
            setNames(
                list(list(
                    vertex_5_x_coordinate = c(1, 2),
                    vertex_5_y_coordinate = c(3, 4),
                    vertex_5_z_coordinate = c(5, 6)
                )),
                surf_nm
            )
        ),
        "ParametricJob"
    )
    expect_equal(p_ext$models()[[1L]]$object(surf_nm)$Vertex_5_X_coordinate, 1)
    expect_equal(p_ext$models()[[2L]]$object(surf_nm)$Vertex_5_Z_coordinate, 6)
})

test_that("JobModelStore persists has_external, backfills legacy reloaded stores, and unblocks Seed-Delta on Table:Lookup/Schedule:File", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    root <- tempfile("eplusr-store-has-ext-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    # 1. Model without external deps records has_external = FALSE
    path_5z <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    p_no <- param_job(path_5z, NULL)
    p_no$param("Supply Fan 1" = list(fan_total_efficiency = c(0.45, 0.55)))
    st_no <- get_priv_env(p_no)$m_model_store
    expect_identical(
        get_priv_env(st_no)$m_models$has_external,
        c(FALSE, FALSE, FALSE)
    )

    # param$models() preserves plain named list<Idf> return type
    mods <- p_no$models()
    expect_true(is.list(mods) && !is.object(mods))
    expect_identical(names(mods), c("case_1", "case_2"))
    expect_s3_class(mods[[1L]], "Idf")

    # Legacy reloaded store (missing has_external column) backfills via fixed-string search and persists
    m_raw <- get_priv_env(st_no)$m_models
    set(m_raw, NULL, "has_external", NULL)
    st_no$reload()
    expect_true("has_external" %in% names(get_priv_env(st_no)$m_models))
    expect_true(all(is.na(get_priv_env(st_no)$m_models$has_external)))

    out_leg <- file.path(root, "legacy", c("c1.idf", "c2.idf"))
    res_leg <- st_no$materialize_cases(out_leg, copy_external = TRUE)
    expect_true(all(file.exists(res_leg$paths)))
    expect_identical(
        get_priv_env(st_no)$m_models$has_external[2:3],
        c(FALSE, FALSE)
    )

    # 2. Seed with Table:Lookup (blank External File Name) records has_external = FALSE and direct-patches
    path_tbl <- file.path(root, "tbl_seed.idf")
    idf_tbl <- read_idf(path_5z)
    idf_tbl$add(
        Table_IndependentVariable = list(
            name = "IV1",
            interpolation_method = "Linear",
            extrapolation_method = "Constant",
            minimum_value = 0,
            maximum_value = 10,
            unit_type = "Dimensionless",
            value_1 = 0,
            value_2 = 10
        ),
        Table_IndependentVariableList = list(
            name = "IVL1",
            independent_variable_1_name = "IV1"
        ),
        Table_Lookup = list(
            name = "TL1",
            independent_variable_list_name = "IVL1",
            normalization_method = "None",
            output_value_1 = 1,
            output_value_2 = 2
        )
    )
    idf_tbl$save(path_tbl, overwrite = TRUE, copy_external = FALSE)

    p_tbl <- param_job(path_tbl, NULL)
    p_tbl$param("Supply Fan 1" = list(fan_total_efficiency = c(0.5, 0.7)))
    st_tbl <- get_priv_env(p_tbl)$m_model_store
    expect_identical(
        get_priv_env(st_tbl)$m_models$has_external,
        c(FALSE, FALSE, FALSE)
    )
    out_tbl <- file.path(root, "tbl_out", c("c1", "c2"), c("c1.idf", "c2.idf"))
    res_tbl <- st_tbl$materialize_cases(out_tbl, copy_external = TRUE)
    expect_equal(res_tbl$resources, list(NULL, NULL))
    expect_equal(
        read_idf(out_tbl[[2L]])$object("Supply Fan 1")$Fan_Total_Efficiency,
        0.7
    )

    # 3. Seed with Schedule:File records has_external = TRUE, uses direct-patch, and copies CSV on copy_external = TRUE
    csv_path <- file.path(root, "param_sched.csv")
    writeLines(c("Header", rep("0.8", 24L)), csv_path)
    path_sf <- file.path(root, "sf_seed.idf")
    idf_sf <- read_idf(path_5z)
    idf_sf$add(
        Schedule_File = list(
            name = "ParamExtSched",
            schedule_type_limits_name = "Fraction",
            file_name = normalizePath(csv_path),
            column_number = 1L,
            rows_to_skip_at_top = 1L
        )
    )
    idf_sf$save(path_sf, overwrite = TRUE, copy_external = FALSE)

    p_sf <- param_job(path_sf, NULL)
    p_sf$param("Supply Fan 1" = list(fan_total_efficiency = c(0.52, 0.72)))
    st_sf <- get_priv_env(p_sf)$m_model_store
    expect_identical(
        get_priv_env(st_sf)$m_models$has_external,
        c(TRUE, TRUE, TRUE)
    )
    saved_sf <- p_sf$save(
        file.path(root, "sf_saved"),
        separate = TRUE,
        copy_external = TRUE
    )
    for (k in 1:2) {
        expect_true(file.exists(file.path(
            dirname(saved_sf$model[[k]]),
            basename(csv_path)
        )))
        m_k <- read_idf(saved_sf$model[[k]])
        expect_equal(m_k$object("ParamExtSched")$File_Name, basename(csv_path))
        expect_equal(
            m_k$object("Supply Fan 1")$Fan_Total_Efficiency,
            c(0.52, 0.72)[[k]]
        )
    }
})

# vim: set fdm=marker:

test_that("stock API parametric jobs run in the background", {
    skip_on_cran()
    fixture <- testrun__api_fixture()
    on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
    marker <- file.path(fixture$directory, "bootstrap")
    dir.create(marker)
    old <- eplusr_option(num_parallel = 2L)
    on.exit(do.call(eplusr_option, old), add = TRUE)
    setup <- local({
        directory <- marker
        # Signal that both native workers have loaded dependencies and initialized their API.
        function(api, state) {
            writeLines(
                "started",
                file.path(directory, paste0(Sys.getpid(), ".started"))
            )
        }
    })
    param <- param_job(fixture$model, fixture$weather)
    param$apply_measure(function(idf, value) idf, value = 1:2)
    param$run(
        dir = file.path(fixture$directory, "param"),
        backend = setup,
        echo = FALSE,
        readvars = FALSE,
        wait = FALSE
    )
    on.exit(if (param$status()$alive) param$kill(), add = TRUE)
    testrun__api_started(
        function() length(list.files(marker, pattern = "[.]started$")) == 2L,
        function() param$status()$alive,
        diagnostic = function() {
            status <- param$status()
            list(
                alive = status$alive,
                started = list.files(marker),
                jobs = status$job_status[,
                    intersect(
                        c("status", "exit_status", "api"),
                        names(status$job_status)
                    ),
                    with = FALSE
                ]
            )
        }
    )
    deadline <- Sys.time() + 30
    while (param$status()$alive && Sys.time() < deadline) {
        Sys.sleep(0.1)
    }
    expect_false(param$status()$alive)
    expect_true(param$status()$successful)
    expect_true(all(param$status()$job_status$backend == "api"))
})

test_that("ParametricJob$run() supports output profiles", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-param-output-profile-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    idf_path <- file.path(root, "1ZoneUncontrolled.idf")
    file.copy(
        path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"),
        idf_path
    )

    param <- param_job(idf_path, NULL)
    param$apply_measure(
        function(idf, axis) {
            idf$Building$North_Axis <- axis
            idf
        },
        axis = c(0, 90),
        .names = c("case_0", "case_90")
    )

    expect_error(
        param$run(dir = root, echo = FALSE, output = "bogus"),
        class = "eplusr_error_invalid_output_profile"
    )

    out_dir <- file.path(root, "run")
    param$run(dir = out_dir, echo = FALSE, output = "minimal")
    expect_true(param$status()$successful)
    for (nm in c("case_0", "case_90")) {
        expect_identical(
            sort(list.files(file.path(out_dir, nm))),
            sort(paste0(nm, c(".idf", ".sql", ".err", ".rdd", ".mdd")))
        )
    }
})

test_that("ParametricJob$run() forwards env overrides in CLI runs", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-param-env-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf_path <- file.path(root, "1ZoneUncontrolled.idf")
    file.copy(
        path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"),
        idf_path
    )

    param <- param_job(idf_path, NULL)
    param$apply_measure(
        function(idf, axis) {
            idf$Building$North_Axis <- axis
            idf
        },
        axis = c(0, 90),
        .names = c("c0", "c90")
    )
    param$run(
        dir = file.path(root, "run"),
        echo = FALSE,
        output = "bare",
        env = c(
            OMP_NUM_THREADS = "1",
            EPLUSR_TEST_PARAM_ENV = "param_ok",
            EPLUSR_TEST_PARAM_UNSET = NA_character_
        )
    )
    expect_true(param$status()$successful)
})

test_that("ParametricJob$run(wait = FALSE) forwards env from orchestrator to child API workers", {
    skip_on_cran()
    fixture <- testrun__api_fixture()
    on.exit(
        unlink(fixture$directory, recursive = TRUE, expand = FALSE),
        add = TRUE
    )

    old_drop <- Sys.getenv("EPLUSR_TEST_PARAM_DROP", unset = NA_character_)
    on.exit(
        if (is.na(old_drop)) {
            Sys.unsetenv("EPLUSR_TEST_PARAM_DROP")
        } else {
            Sys.setenv(EPLUSR_TEST_PARAM_DROP = old_drop)
        },
        add = TRUE
    )
    Sys.setenv(EPLUSR_TEST_PARAM_DROP = "present")

    rec_dir <- file.path(fixture$directory, "param-api-env")
    dir.create(rec_dir)
    setup <- local({
        out_dir <- rec_dir
        function(api, state) {
            saveRDS(
                list(
                    omp = Sys.getenv("OMP_NUM_THREADS", unset = NA_character_),
                    drop = Sys.getenv(
                        "EPLUSR_TEST_PARAM_DROP",
                        unset = NA_character_
                    )
                ),
                file.path(out_dir, paste0(Sys.getpid(), ".rds"))
            )
        }
    })

    param <- param_job(fixture$model, fixture$weather)
    param$apply_measure(
        function(idf, axis) {
            idf$Building$North_Axis <- axis
            idf
        },
        axis = c(0, 90),
        .names = c("p0", "p90")
    )
    param$run(
        dir = file.path(fixture$directory, "param_api"),
        wait = FALSE,
        echo = FALSE,
        readvars = FALSE,
        backend = setup,
        output = "bare",
        env = c(OMP_NUM_THREADS = "1", EPLUSR_TEST_PARAM_DROP = NA_character_)
    )
    on.exit(if (param$status()$alive) param$kill(), add = TRUE)
    deadline <- Sys.time() + 180
    while (param$status()$alive && Sys.time() < deadline) {
        Sys.sleep(0.1)
    }
    expect_false(param$status()$alive)
    expect_true(param$status()$successful)
    rec_files <- list.files(rec_dir, pattern = "[.]rds$", full.names = TRUE)
    expect_length(rec_files, 2L)
    for (rf in rec_files) {
        got <- readRDS(rf)
        expect_identical(got$omp, "1")
        expect_identical(got$drop, NA_character_)
    }
})

test_that("ParametricJob$run() supports on_finish streaming extraction, pruning, wait = FALSE, and error isolation", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-param-on-finish-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf_path <- file.path(root, "1ZoneUncontrolled.idf")
    file.copy(
        path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"),
        idf_path
    )

    param <- param_job(idf_path, NULL)
    param$apply_measure(
        function(idf, axis) {
            idf$Building$North_Axis <- axis
            idf
        },
        axis = c(0, 90),
        .names = c("case_0", "case_90")
    )

    # 1. Streaming extraction + sqlite pruning preserves ParametricJob case names
    seen_names <- character()
    extracted <- list()
    param$run(
        dir = file.path(root, "sync"),
        echo = FALSE,
        on_finish = function(case) {
            seen_names <<- c(seen_names, case$name)
            extracted[[case$name]] <<- nrow(eplus_sql(
                case$files$sqlite
            )$report_data())
            unlink(case$files$sqlite, expand = FALSE)
        }
    )
    expect_setequal(seen_names, c("case_0", "case_90"))
    expect_true(param$status()$successful)
    expect_gt(extracted[["case_0"]], 0L)
    expect_gt(extracted[["case_90"]], 0L)
    expect_false(any(grepl(
        "\\.sql$",
        unlist(param$list_files(simplify = TRUE))
    )))
    expect_error(param$report_data(), "Path does not exist")

    # 2. Callback error isolation preserves outputs and sets status()$successful = FALSE
    expect_warning(
        param$run(
            dir = file.path(root, "cb_err"),
            echo = FALSE,
            on_finish = function(case) {
                if (identical(case$name, "case_90")) stop("param cb error")
            }
        ),
        regexp = "param cb error",
        class = "eplusr_warning_on_finish_error"
    )
    st_err <- param$status()
    expect_false(st_err$successful)
    expect_identical(st_err$job_status$status, c("completed", "completed"))
    expect_identical(
        st_err$job_status$callback_error,
        c(NA_character_, "param cb error")
    )
    expect_gt(nrow(param$report_data(which = "case_90")), 0L)
    expect_s3_class(param$errors(which = "case_90")[[1L]], "ErrFile")

    # 3. wait = FALSE background streaming execution
    if (eplus_bg_has_on_finish()) {
        marker_dir <- file.path(root, "bg_markers")
        dir.create(marker_dir, recursive = TRUE)
        param$run(
            dir = file.path(root, "bg"),
            wait = FALSE,
            echo = FALSE,
            on_finish = local({
                mdir <- marker_dir
                function(case) {
                    writeLines(
                        as.character(nrow(eplusr::eplus_sql(
                            case$files$sqlite
                        )$report_data())),
                        file.path(mdir, paste0(case$name, ".txt"))
                    )
                    unlink(case$files$sqlite, expand = FALSE)
                }
            })
        )
        on.exit(if (param$status()$alive) param$kill(), add = TRUE)
        deadline <- Sys.time() + 120
        while (param$status()$alive && Sys.time() < deadline) {
            Sys.sleep(0.2)
        }
        expect_false(param$status()$alive)
        expect_true(param$status()$successful)
        expect_true(all(file.exists(file.path(
            marker_dir,
            c("case_0.txt", "case_90.txt")
        ))))
        expect_false(any(grepl(
            "\\.sql$",
            unlist(param$list_files(simplify = TRUE))
        )))
    }
})

test_that("ParametricJob$save() and $run() materialization are content-idempotent with external dependencies", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    root <- tempfile("eplusr-param-idempotent-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    src_dir <- file.path(root, "src")
    dir.create(src_dir, recursive = TRUE)
    csv_a <- file.path(src_dir, "sched_a.csv")
    csv_b <- file.path(src_dir, "sched_b.csv")
    writeLines(c("Header", rep("1.0", 24L)), csv_a)
    writeLines(c("Header", rep("0.5", 24L)), csv_b)

    seed_path <- file.path(src_dir, "seed_ext.idf")
    file.copy(
        path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"),
        seed_path
    )
    idf_seed <- read_idf(seed_path)
    idf_seed$add(
        Schedule_File = list(
            name = "ExtSched",
            file_name = "sched_a.csv",
            column_number = 1L,
            rows_to_skip_at_top = 1L
        )
    )
    idf_seed$save(seed_path, overwrite = TRUE, copy_external = FALSE)

    old_time <- as.POSIXct(trunc(Sys.time() - 3600, "secs"))
    measure_fn <- function(idf, axis, csv) {
        idf$Building$North_Axis <- axis
        if (!is.null(csv)) {
            idf$set(ExtSched = list(file_name = csv))
        }
        idf
    }

    # 1. copy_external = TRUE via $save() covers both idf$save() (case 1) and block-cache write_lines() (cases 2..3)
    param <- param_job(seed_path, NULL)
    param$apply_measure(
        measure_fn,
        axis = c(10, 20, 30),
        csv = list(NULL, NULL, NULL),
        .names = c("c1", "c2", "c3")
    )

    out_save <- file.path(root, "save_ext")
    saved_1 <- param$save(dir = out_save, separate = TRUE, copy_external = TRUE)
    expect_true(all(file.exists(saved_1$model)))
    expect_true(all(Sys.setFileTime(saved_1$model, old_time)))

    saved_2 <- param$save(dir = out_save, separate = TRUE, copy_external = TRUE)
    expect_equal(
        as.numeric(file.mtime(saved_2$model)),
        rep(as.numeric(old_time), 3L)
    )
    for (p in saved_2$model) {
        expect_false(any(startsWith(
            list.files(dirname(p), all.files = TRUE),
            ".eplusr-mat-"
        )))
        expect_true(file.exists(file.path(dirname(p), "sched_a.csv")))
    }

    # Equal-length external dependency rename ("sched_a.csv" -> "sched_b.csv") on case 2 overwrites only case 2
    param$apply_measure(
        measure_fn,
        axis = c(10, 20, 30),
        csv = list(NULL, normalizePath(csv_b), NULL),
        .names = c("c1", "c2", "c3")
    )
    saved_3 <- param$save(dir = out_save, separate = TRUE, copy_external = TRUE)
    expect_equal(
        as.numeric(file.mtime(saved_3$model[[1L]])),
        as.numeric(old_time)
    )
    expect_gt(as.numeric(file.mtime(saved_3$model[[2L]])), as.numeric(old_time))
    expect_equal(
        as.numeric(file.mtime(saved_3$model[[3L]])),
        as.numeric(old_time)
    )
    expect_identical(
        read_idf(saved_3$model[[2L]])$object("ExtSched")$File_Name,
        "sched_b.csv"
    )
    expect_true(file.exists(file.path(
        dirname(saved_3$model[[2L]]),
        "sched_b.csv"
    )))

    # 2. Public $run() with copy_external = TRUE (separate = TRUE) and restored rewrite_external_idf() (copy_external = FALSE)
    if (is_avail_eplus(LATEST_EPLUS_VER)) {
        out_run <- file.path(root, "run_ext")
        param$run(
            dir = out_run,
            separate = TRUE,
            copy_external = TRUE,
            echo = FALSE,
            output = "bare"
        )
        expect_true(param$status()$successful)
        run_idfs <- param$status()$job_status$idf
        expect_true(all(Sys.setFileTime(run_idfs, old_time)))

        param$run(
            dir = out_run,
            separate = TRUE,
            copy_external = TRUE,
            echo = FALSE,
            output = "bare"
        )
        expect_true(param$status()$successful)
        expect_equal(
            as.numeric(file.mtime(run_idfs)),
            rep(as.numeric(old_time), 3L)
        )

        # Save snapshot manifest and reload so relative external deps trigger rewrite_external_idf() on copy_external = FALSE
        manifest <- file.path(root, "param_manifest.json")
        save_job(param, manifest, snapshot = TRUE)
        restored <- read_job(manifest)

        out_rew <- file.path(root, "run_rewrite")
        restored$run(
            dir = out_rew,
            separate = FALSE,
            copy_external = FALSE,
            echo = FALSE,
            output = "bare"
        )
        expect_true(restored$status()$successful)
        rew_idfs <- restored$status()$job_status$idf
        expect_true(all(Sys.setFileTime(rew_idfs, old_time)))

        restored_2 <- read_job(manifest)
        restored_2$run(
            dir = out_rew,
            separate = FALSE,
            copy_external = FALSE,
            echo = FALSE,
            output = "bare"
        )
        expect_true(restored_2$status()$successful)
        expect_equal(
            as.numeric(file.mtime(rew_idfs)),
            rep(as.numeric(old_time), 3L)
        )

        # Mutate destination case 1 with an equal-size change and confirm rewrite_external_idf() overwrites it
        idf_tamper <- read_idf(rew_idfs[[1L]])
        idf_tamper$Building$North_Axis <- 99
        idf_tamper$save(rew_idfs[[1L]], overwrite = TRUE, copy_external = FALSE)
        expect_true(Sys.setFileTime(rew_idfs[[1L]], old_time))

        restored_3 <- read_job(manifest)
        restored_3$run(
            dir = out_rew,
            separate = FALSE,
            copy_external = FALSE,
            echo = FALSE,
            output = "bare"
        )
        expect_true(restored_3$status()$successful)
        expect_equal(read_idf(rew_idfs[[1L]])$Building$North_Axis, 10)
        expect_gt(as.numeric(file.mtime(rew_idfs[[1L]])), as.numeric(old_time))
        expect_equal(
            as.numeric(file.mtime(rew_idfs[[2L]])),
            as.numeric(old_time)
        )
        expect_equal(
            as.numeric(file.mtime(rew_idfs[[3L]])),
            as.numeric(old_time)
        )
    }
})

test_that("ParametricJob$run() supports skip forms, materialization bypass, prior reuse, and upfront wait = FALSE predicate", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-param-skip-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf_path <- file.path(root, "1ZoneUncontrolled.idf")
    file.copy(
        path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"),
        idf_path
    )

    param <- param_job(idf_path, NULL)
    param$apply_measure(
        function(idf, axis) {
            idf$Building$North_Axis <- axis
            idf
        },
        axis = c(0, 90),
        .names = c("case_0", "case_90")
    )

    # 1. Case-insensitive name skip bypasses skipped case materialization
    out_dir <- file.path(root, "out")
    param$run(
        dir = out_dir,
        separate = TRUE,
        echo = FALSE,
        output = "minimal",
        skip = "CASE_90"
    )
    expect_true(file.exists(file.path(out_dir, "case_0", "case_0.idf")))
    expect_false(dir.exists(file.path(out_dir, "case_90")))
    st1 <- param$status()
    expect_true(st1$successful)
    expect_identical(st1$job_status$status, c("completed", "skipped"))
    expect_output(param$print(), "SKIPPED")

    # 2. Second run skips case_0 by predicate (reusing prior metadata) and runs case_90
    prior_start <- st1$job_status$start_time[[1L]]
    seen <- character()
    param$run(
        dir = out_dir,
        separate = TRUE,
        echo = FALSE,
        output = "minimal",
        skip = function(case) {
            seen <<- c(seen, case$name)
            identical(case$name, "case_0")
        }
    )
    expect_identical(seen, c("case_0", "case_90"))
    st2 <- param$status()
    expect_true(st2$successful)
    expect_identical(st2$job_status$status, c("skipped", "completed"))
    expect_equal(st2$job_status$start_time[[1L]], prior_start)
    expect_gt(nrow(param$report_data(which = "case_0")), 0L)
    expect_gt(nrow(param$report_data(which = "case_90")), 0L)
    expect_s3_class(param$errors(which = "case_0")[[1L]], "ErrFile")

    # 3. wait = FALSE evaluates skip predicate upfront in caller process (even capturing a connection)
    if (eplus_bg_has_skip()) {
        con <- textConnection("local-only")
        on.exit(close(con), add = TRUE)
        param$run(
            dir = out_dir,
            separate = TRUE,
            wait = FALSE,
            echo = FALSE,
            skip = function(case) isOpen(con)
        )
        on.exit(if (param$status()$alive) param$kill(), add = TRUE)
        deadline <- Sys.time() + 60
        while (param$status()$alive && Sys.time() < deadline) {
            Sys.sleep(0.1)
        }
        expect_false(param$status()$alive)
        expect_true(param$status()$successful)
        expect_identical(
            param$status()$job_status$status,
            c("skipped", "skipped")
        )
    }
})
