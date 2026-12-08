test_that("clean_wd()", {
    skip_on_cran()

    expect_true(file.create(f <- tempfile()))
    expect_true({clean_wd(f); file.exists(f)})
    unlink(f)

    expect_true(file.create(f <- tempfile(fileext = ".idf")))
    expect_silent({clean_wd(f); file.exists(f)})
    unlink(f)

    expect_true(file.create(f <- file.path(tempdir(), "in.idf")))
    expect_true({clean_wd(f); file.exists(f)})

    expect_true(file.create(fidf <- file.path(tempdir(), "test.idf")))
    expect_true(file.create(fcsv <- file.path(tempdir(), "test.csv")))
    expect_true({.clean_wd(fidf, "D", basename(fcsv)); file.exists(fcsv)})
    unlink(c(fidf, fcsv))
})

test_that("path_eplus()", {
    skip_on_cran()

    expect_equal(basename(path_eplus(LATEST_EPLUS_VER, "a", "b")), "b")
    expect_error(basename(path_eplus(LATEST_EPLUS_VER, "a", "b", strict = TRUE)))

    expect_true(is.character(path_eplus_processor(LATEST_EPLUS_VER, "EPMacro", strict = TRUE)))
    expect_true(is.character(path_eplus_processor(LATEST_EPLUS_VER, "PreProcess", "GrndTempCalc", "Slab", strict = TRUE)))

    expect_true(is.character(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")))
    expect_true(is.character(path_eplus_example(LATEST_EPLUS_VER, "BasicFiles/Exercise1A.idf")))

    expect_true(is.character(path_eplus_weather(LATEST_EPLUS_VER, "USA_CA_San.Francisco.Intl.AP.724940_TMY3.ddy")))

    expect_true(is.character(path_eplus_dataset(LATEST_EPLUS_VER, "Boilers.idf")))
    expect_true(is.character(path_eplus_dataset(LATEST_EPLUS_VER, "FMUs/MoistAir.fmu")))
})

test_that("copy_energyplus_idd()", {
    skip_on_cran()

    expect_silent(res <- copy_energyplus_idd(path_eplus(LATEST_EPLUS_VER, "energyplus"), tempdir()))
    expect_true(file.exists(file.path(tempdir(), "Energy+.idd")))
    expect_true(attr(res, "copied"))

    expect_silent(res <- copy_energyplus_idd(NULL, tempdir(), res))
    expect_true(file.exists(file.path(tempdir(), "Energy+.idd")))
    expect_false(attr(res, "copied"))

    unlink(file.path(tempdir(), "Energy+.idd"))

    expect_silent(res <- copy_energyplus_idd(NULL, tempdir(), path_eplus(LATEST_EPLUS_VER, "Energy+.idd")))
    expect_true(file.exists(file.path(tempdir(), "Energy+.idd")))
    unlink(file.path(tempdir(), "Energy+.idd"))
})

test_that("EPMacro()", {
    skip_on_cran()
    skip_if_not_integration()

    out_dir <- file.path(tempdir(), "EPMacro")
    if (!dir.exists(out_dir)) dir.create(out_dir)

    main <- file.path(out_dir, "macro.imf")
    part <- file.path(out_dir, "part.idf")
    write_lines(sprintf("##include part.idf\nVersion,%s;", LATEST_EPLUS_VER), main)
    write_lines("Building,\nBldg;", part)

    res <- EPMacro(part, echo = FALSE, eplus = LATEST_EPLUS_VER)
    expect_equal(names(res), c("file", "run"))
    expect_equal(res$file, NULL)
    expect_equal(res$run, NULL)

    res <- EPMacro(main, echo = FALSE, eplus = LATEST_EPLUS_VER)
    expect_equal(names(res), c("file", "run"))
    expect_true(file.exists(res$file$imf))
    expect_true(file.exists(res$file$epmidf))
    expect_true(file.exists(res$file$epmdet))
    expect_equal(names(res$file), c("imf", "epmidf", "epmdet"))
    expect_equal(names(res$run), c("process", "exit_status", "stdout",
        "stderr", "start_time", "end_time"))
    expect_equal(res$run$stdout, NULL)
    expect_equal(res$run$stderr, NULL)
    unlink(c(res$file$epmidf, res$file$epmdet))

    res <- EPMacro(main, tempdir())
    expect_equal(dirname(res$file$imf), normalizePath(tempdir(), "/"))
    expect_equal(dirname(res$file$epmidf), normalizePath(tempdir(), "/"))
    expect_equal(dirname(res$file$epmdet), normalizePath(tempdir(), "/"))
    unlink(unlist(res$file))

    res <- EPMacro(main, output_prefix = "test")
    expect_equal(basename(res$file$epmidf), "test.epmidf")
    expect_equal(basename(res$file$epmdet), "test.epmdet")
    unlink(c(res$file$epmidf, res$file$epmdet))

    res <- EPMacro(main, wait = FALSE, echo = FALSE)
    expect_equal(res$file, NULL)
    expect_equal(res$run$exit_status, NULL)
    expect_equal(res$run$stdout, NULL)
    expect_equal(res$run$stderr, NULL)
    expect_equal(res$run$end_time, NULL)
    while(res$run$process$is_alive()) Sys.sleep(0.1)
    post <- res$run$process$get_result()
    expect_equal(names(post), c("file", "run"))
    res <- modifyList(res, post)
    expect_equal(basename(res$file$imf), "macro.imf")
    expect_equal(basename(res$file$epmidf), "macro.epmidf")
    expect_equal(basename(res$file$epmdet), "macro.epmdet")
    expect_null(res$run$stdout)
    expect_null(res$run$stderr)
    expect_equal(res$run$process$get_exit_status(), 0L)
    unlink(unlist(res$file))

    unlink(out_dir, recursive = TRUE)
    unlink(c(main, part))
})

test_that("ExpandObjects()", {
    skip_on_cran()
    skip_if_not_integration()

    out_dir <- file.path(tempdir(), "ExpandObjects")
    if (!dir.exists(out_dir)) dir.create(out_dir)

    path <- file.path(out_dir, "expandobj.idf")
    write_lines(sprintf(
        "Version, %s;
        HVACTemplate:Thermostat,
            All Zones,
            ,
            20,
            ,
            26;
        ", LATEST_EPLUS_VER),
        path
    )

    res <- ExpandObjects(path, echo = FALSE, idd = path_eplus(LATEST_EPLUS_VER, "Energy+.idd"))
    expect_equal(names(res), c("file", "run"))
    expect_equal(names(res$file), c("idf", "expidf", "basement", "slab", "experr"))
    expect_true(file.exists(res$file$idf))
    expect_true(file.exists(res$file$expidf))
    expect_equal(res$file$basement, NA_character_)
    expect_equal(res$file$slab, NA_character_)
    expect_equal(res$file$experr, NA_character_)
    expect_equal(names(res$run), c("process", "exit_status", "stdout",
        "stderr", "start_time", "end_time"))
    expect_false(is.null(res$run$stdout))
    expect_null(res$run$stderr)
    unlink(res$file$expidf)

    res <- ExpandObjects(path, tempdir(), echo = FALSE)
    expect_equal(dirname(res$file$idf), normalizePath(tempdir(), "/"))
    expect_equal(dirname(res$file$expidf), normalizePath(tempdir(), "/"))
    expect_equal(res$file$basement, NA_character_)
    expect_equal(res$file$slab, NA_character_)
    expect_equal(res$file$experr, NA_character_)
    unlink(c(res$file$idf, res$file$expidf))

    res <- ExpandObjects(path, output_prefix = "test", echo = FALSE)
    expect_equal(basename(res$file$expidf), "test.expidf")
    expect_equal(res$file$basement, NA_character_)
    expect_equal(res$file$slab, NA_character_)
    expect_equal(res$file$experr, NA_character_)
    unlink(res$file$expidf)

    res <- ExpandObjects(path, wait = FALSE, echo = FALSE)
    expect_equal(res$file, NULL)
    expect_equal(res$run$exit_status, NULL)
    expect_equal(res$run$stdout, NULL)
    expect_equal(res$run$stderr, NULL)
    expect_equal(res$run$end_time, NULL)
    while(res$run$process$is_alive()) Sys.sleep(0.1)
    post <- res$run$process$get_result()
    expect_equal(names(post), c("file", "run"))
    res <- modifyList(res, post)
    expect_equal(basename(res$file$expidf), "expandobj.expidf")
    expect_false(is.null(res$run$stdout))
    expect_null(res$run$stderr)
    expect_equal(res$file$experr, NA_character_)
    expect_equal(res$run$process$get_exit_status(), 0L)
    unlink(res$file$expidf)

    unlink(out_dir, recursive = TRUE)
    unlink(path)
})

test_that("Basement()", {
    skip_on_cran()
    skip_if_not_integration()
    out_dir <- file.path(tempdir(), "Basement")
    if (!dir.exists(out_dir)) dir.create(out_dir)

    path <- file.path(out_dir, "basement.idf")
    write_lines(
        "SimParameters,
           0.1,
           1;

         MatlProps,
           1,
           2242.6,
           2242.6,
           311.66,
           1500.0,
           2000.0,
           448.5,
           880.0,
           880.0,
           1513.0,
           840.0,
           720.0,
           1630.0,
           1.402,
           1.402,
           0.093,
           0.5,
           1.9,
           0.119;

         Insulation,
           5.0,
           TRUE;

         SurfaceProps,
           0.16,
           0.40,
           0.94,
           0.86,
           6.0,
           0.25,
           TRUE;

         BldgData,
           0.2,
           0.1,
           0.3,
           0.2,
           0.1;

         Interior,
           TRUE,
           0.92,
           4.04,
           3.08,
           6.13,
           9.26,
           8.29;

         ComBldg,
           20.,
           20.,
           20.,
           20.,
           20.,
           20.,
           20.,
           20.,
           20.,
           20.,
           20.,
           20.,
           0.0;

         EquivSlab,
           15.0,
           TRUE;

         EquivAutoGrid,
           1,
           0.1,
           0.5;
        ",
        path
    )
    weather <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CO_Golden-NREL.724666_TMY3.epw")

    res <- Basement(path, weather, echo = FALSE, eplus = LATEST_EPLUS_VER,
        idd = path_eplus(LATEST_EPLUS_VER, "PreProcess", "GrndTempCalc", "BasementGHT.idd")
    )
    expect_equal(names(res), c("file", "run"))
    expect_equal(names(res$file), c("idf", "epw", "bsmt_idf", "bsmt_csv", "bsmt_out", "bsmt_audit"))
    expect_true(file.exists(res$file$idf))
    expect_true(file.exists(res$file$epw))
    expect_equal(basename(res$file$bsmt_idf), "basement_bsmt.idf")
    expect_equal(basename(res$file$bsmt_csv), "basement_bsmt.csv")
    expect_equal(basename(res$file$bsmt_out), "basement_bsmt.out")
    expect_equal(basename(res$file$bsmt_audit), "basement_bsmt.audit")
    expect_equal(names(res$run), c("process", "exit_status", "stdout",
        "stderr", "start_time", "end_time"))
    expect_false(is.null(res$run$stdout))
    expect_false(is.null(res$run$stderr))
    unlink(unlist(res$file))

    unlink(out_dir, recursive = TRUE)
    unlink(path)
})

test_that("Slab()", {
    skip_on_cran()
    skip_if_not_integration()
    out_dir <- file.path(tempdir(), "Basement")
    if (!dir.exists(out_dir)) dir.create(out_dir)

    path <- file.path(out_dir, "slab.idf")
    write_lines(
        "Materials,
             1,
             0.158,
             0.379,
             0.9,
             0.9,
             0.75,
             0.03,
             6.13,
             9.26;

         MatlProps,
             2300,
             1200,
             653,
             1200,
             0.93,
             1;

         BoundConds,
             TRUE,
             TRUE,
             10,
             False,
             ;

         BldgProps,
             1,
             0,
             4,
             18,
             18,
             18,
             20,
             20,
             20,
             22,
             22,
             22,
             22,
             20,
             20,
             0,
             0.10;

         Insulation,
             0.,
             0.,
             2.0,
             2.0,
             1;

         EquivalentSlab,
             10,
             0.1,
             15,
             10.;
        ",
        path
    )
    weather <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CO_Golden-NREL.724666_TMY3.epw")

    res <- Slab(path, weather, eplus = LATEST_EPLUS_VER, echo = FALSE,
        idd = path_eplus(LATEST_EPLUS_VER, "PreProcess", "GrndTempCalc", "SlabGHT.idd")
    )
    expect_equal(names(res), c("file", "run"))
    expect_equal(names(res$file), c("idf", "epw", "slab_gtp", "slab_out", "slab_ger"))
    expect_true(file.exists(res$file$idf))
    expect_true(file.exists(res$file$epw))
    expect_equal(basename(res$file$slab_gtp), "slab_slab.gtp")
    expect_equal(basename(res$file$slab_out), "slab_slab.out")
    expect_equal(basename(res$file$slab_ger), "slab_slab.ger")
    expect_equal(names(res$run), c("process", "exit_status", "stdout",
        "stderr", "start_time", "end_time"))
    expect_false(is.null(res$run$stdout))
    expect_false(is.null(res$run$stderr))
    unlink(unlist(res$file))

    unlink(out_dir, recursive = TRUE)
    unlink(path)
})

test_that("EnergyPlus()", {
    skip_on_cran()
    skip_if_not_integration()

    out_dir <- file.path(tempdir(), "Energyplus")
    if (!dir.exists(out_dir)) dir.create(out_dir)

    path <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    weather <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CO_Golden-NREL.724666_TMY3.epw")

    res <- EnergyPlus(path, weather, out_dir, eplus = LATEST_EPLUS_VER, echo = FALSE)
    expect_equal(names(res), c("file", "run"))
    expect_equal(length(res$file), 51L)
    expect_equal(
        sort(names(which(vapply(res$file, function(x) !anyNA(x), logical(1))))),
        c("audit", "bnd", "dxf", "eio", "end", "epw", "err", "eso", "idf",
            # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
            # a SQLite output
            "mdd", "mtd", "mtr", "rdd", "shd", "table")
    )
    expect_equal(names(res$run), c("process", "exit_status", "stdout",
        "stderr", "start_time", "end_time"))
    expect_false(is.null(res$run$stdout))

    # can use legacy output name style
    res_legacy <- EnergyPlus(path, weather, out_dir, output_suffix = "L", eplus = LATEST_EPLUS_VER, echo = FALSE)
    files <- basename(unlist(res_legacy$file, FALSE, FALSE))
    files <- files[!is.na(files)]
    expect_equal(setdiff(
        names(tbl <- table(tools::file_path_sans_ext(files))),
        c("1ZoneUncontrolled", "eplusout", "eplustbl", "sqlite",
          "USA_CO_Golden-NREL.724666_TMY3")
    ), character())
    # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
    # a SQLite output
    expect_equal(sort(as.integer(tbl)), c(1L, 1L, 5L, 12L))

    # can run annual simulation with custom IDD
    expect_silent(
        EnergyPlus(path, weather, out_dir, annual = TRUE, eplus = LATEST_EPLUS_VER,
            echo = FALSE, idd = path_eplus(LATEST_EPLUS_VER, "Energy+.idd")
        )
    )

    unlink(out_dir, recursive = TRUE)
    unlink(path)
})

test_that("convertESOMTR()", {
    skip_on_cran()
    skip_if_not_integration()

    out_dir <- file.path(tempdir(), "convertESOMTR")
    if (!dir.exists(out_dir)) dir.create(out_dir)

    path <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    weather <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CO_Golden-NREL.724666_TMY3.epw")

    res <- EnergyPlus(path, weather, out_dir, eplus = LATEST_EPLUS_VER, echo = FALSE)

    eso <- convertESOMTR(res$file$eso, eplus = LATEST_EPLUS_VER, echo = FALSE,
        rules = path_eplus(LATEST_EPLUS_VER, "PostProcess", "convertESOMTRpgm", "convert.txt")
    )
    expect_equal(names(eso), c("file", "run"))
    expect_equal(names(eso$file), c("eso", "mtr", "ipeso", "ipmtr", "iperr"))
    expect_true(file.exists(eso$file$eso))
    expect_true(file.exists(eso$file$ipeso))
    expect_true(is.na(eso$file$mtr))
    expect_true(is.na(eso$file$ipmtr))
    expect_true(is.na(eso$file$iperr))
    expect_equal(names(eso$run), c("process", "exit_status", "stdout",
        "stderr", "start_time", "end_time"))
    expect_false(is.null(eso$run$stdout))
    expect_true(is.null(eso$run$stderr))
    unlink(unlist(eso$file))

    mtr <- convertESOMTR(res$file$mtr, eplus = LATEST_EPLUS_VER, echo = FALSE)
    expect_equal(names(mtr), c("file", "run"))
    expect_equal(names(mtr$file), c("eso", "mtr", "ipeso", "ipmtr", "iperr"))
    expect_true(file.exists(mtr$file$mtr))
    expect_true(file.exists(mtr$file$ipmtr))
    expect_true(is.na(mtr$file$eso))
    expect_true(is.na(mtr$file$ipeso))
    expect_true(is.na(mtr$file$iperr))
    expect_equal(names(mtr$run), c("process", "exit_status", "stdout",
        "stderr", "start_time", "end_time"))
    expect_false(is.null(mtr$run$stdout))
    expect_true(is.null(mtr$run$stderr))
    unlink(unlist(mtr$file))
    unlink(unlist(res$file))

    unlink(out_dir, recursive = TRUE)
    unlink(path)
})

test_that("ReadVarsESO()", {
    skip_on_cran()
    skip_if_not_integration()

    out_dir <- file.path(tempdir(), "ReadVarsESO")
    if (!dir.exists(out_dir)) dir.create(out_dir)

    path <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    weather <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CO_Golden-NREL.724666_TMY3.epw")

    res <- EnergyPlus(path, weather, out_dir, eplus = LATEST_EPLUS_VER, echo = FALSE)

    eso <- ReadVarsESO(res$file$eso, eplus = LATEST_EPLUS_VER, echo = FALSE)
    expect_equal(names(eso), c("file", "run"))
    expect_equal(names(eso$file), c("eso", "mtr", "variable", "meter", "rvaudit"))
    expect_true(file.exists(eso$file$eso))
    expect_true(file.exists(eso$file$variable))
    expect_true(file.exists(eso$file$rvaudit))
    expect_true(is.na(eso$file$mtr))
    expect_true(is.na(eso$file$meter))
    expect_equal(names(eso$run), c("process", "exit_status", "stdout",
        "stderr", "start_time", "end_time"))
    expect_true(!is.na(eso$file$variable))
    expect_true(is.na(eso$file$meter))
    expect_true(!is.na(eso$file$rvaudit))
    unlink(unlist(eso$file))

    mtr <- ReadVarsESO(res$file$mtr, eplus = LATEST_EPLUS_VER, echo = FALSE)
    expect_equal(names(mtr$file), c("eso", "mtr", "variable", "meter", "rvaudit"))
    expect_true(file.exists(mtr$file$mtr))
    expect_true(file.exists(mtr$file$meter))
    expect_true(file.exists(mtr$file$rvaudit))
    expect_true(is.na(mtr$file$eso))
    expect_true(is.na(mtr$file$variable))
    expect_equal(names(mtr$run), c("process", "exit_status", "stdout",
        "stderr", "start_time", "end_time"))
    expect_true(is.na(mtr$file$variable))
    expect_true(!is.na(mtr$file$meter))
    expect_true(!is.na(mtr$file$rvaudit))
    unlink(unlist(mtr$file))
    unlink(unlist(res$file))

    unlink(out_dir, recursive = TRUE)
    unlink(path)
})

test_that("HVAC_Diagram()", {
    skip_on_cran()
    skip_if_not_integration()

    out_dir <- file.path(tempdir(), "HVAC_Diagram")
    if (!dir.exists(out_dir)) dir.create(out_dir)

    model <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    weather <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CO_Golden-NREL.724666_TMY3.epw")

    res <- EnergyPlus(model, weather, out_dir, eplus = LATEST_EPLUS_VER, echo = FALSE)

    svg <- HVAC_Diagram(res$file$bnd, echo = FALSE)
    expect_equal(names(svg), c("file", "run"))
    expect_equal(names(svg$file), c("bnd", "svg"))
    expect_true(file.exists(svg$file$bnd))
    expect_true(file.exists(svg$file$bnd))
    expect_equal(names(svg$run), c("process", "exit_status", "stdout",
        "stderr", "start_time", "end_time"))
    expect_true(!is.na(svg$file$svg))
    unlink(unlist(svg$file))
    unlink(unlist(res$file))

    unlink(out_dir, recursive = TRUE)
    unlink(model)
})

test_that("energyplus()", {
    skip_on_cran()
    skip_if_not_integration()

    out_dir <- file.path(tempdir(), "run-energyplus")
    if (!dir.exists(out_dir)) dir.create(out_dir)

    weather <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CO_Golden-NREL.724666_TMY3.epw")

    # can run EPMacro
    path_imf <- copy_eplus_example(LATEST_EPLUS_VER, "AbsorptionChiller_Macro.imf")
    path_resources <- c(
        copy_eplus_example(LATEST_EPLUS_VER, "HVAC3ZoneChillerSpec.imf"),
        copy_eplus_example(LATEST_EPLUS_VER, "HVAC3ZoneGeometry.imf"),
        copy_eplus_example(LATEST_EPLUS_VER, "HVAC3Zone-IntGains-Def.imf"),
        copy_eplus_example(LATEST_EPLUS_VER, "HVAC3ZoneMat-Const.imf")
    )
    res_imf <- energyplus(path_imf, weather, out_dir, echo = FALSE, resources = path_resources)
    expect_equal(names(res_imf), c("version", "energyplus", "start_time", "end_time", "exit_status", "output_dir", "file", "run"))
    expect_equal(as.character(res_imf$version), LATEST_EPLUS_VER)
    expect_equal(res_imf$energyplus, eplus_config(LATEST_EPLUS_VER)$dir)
    expect_s3_class(res_imf$start_time, "POSIXct")
    expect_s3_class(res_imf$end_time, "POSIXct")
    expect_equal(res_imf$output_dir, normalizePath(out_dir))
    expect_equal(length(res_imf$file), 57L)
    # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
    # a SQLite output
    expect_equal({files <- unlist(res_imf$file); files <- files[!is.na(files)]; length(files)}, 23L)
    expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
    expect_equal(sort(unname(files[names(files) != "epw"])),
        sort(c(list.files(out_dir, "AbsorptionChiller_Macro"), basename(path_resources)))
    )
    expect_s3_class(res_imf$run, "data.table")
    expect_equal(names(res_imf$run),
        c("program", "exit_status", "start_time", "end_time", "stdout", "stderr")
    )
    expect_equal(res_imf$run$program,
        c("EPMacro", "ExpandObjects", "Basement", "Slab", "EnergyPlus",
          "convertESOMTR", "ReadVarsESO_MTR", "ReadVarsESO_ESO", "HVAC_Diagram")
    )
    expect_equal(res_imf$run[program == "EPMacro", exit_status], list(0L))
    expect_true(file.exists(file.path(out_dir, files["epmidf"])))
    expect_true(file.exists(file.path(out_dir, files["epmdet"])))
    expect_true(file.exists(file.path(out_dir, files["eso"])))
    expect_true(file.exists(file.path(out_dir, files["mtr"])))
    expect_true(file.exists(file.path(out_dir, files["bnd"])))
    expect_true(file.exists(file.path(out_dir, files["svg"])))
    unlink(c(path_imf, path_resources, out_dir), recursive = TRUE)

    # can run ExpandObjects
    path_exp <- copy_eplus_example(LATEST_EPLUS_VER, "HVACTemplate-5ZoneFanCoil.idf")
    res_exp <- energyplus(path_exp, weather, out_dir, echo = FALSE)
    expect_equal(length(res_exp$file), 57L)
    # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
    # a SQLite output
    expect_equal({files <- unlist(res_exp$file); files <- files[!is.na(files)]; length(files)}, 22L)
    expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
    expect_equal(sort(unname(files[names(files) != "epw"])), list.files(out_dir, "HVACTemplate-5ZoneFanCoil"))
    expect_equal(res_exp$run[program == "ExpandObjects", exit_status], list(0L))
    expect_true(file.exists(file.path(out_dir, files["expidf"])))
    expect_true(is.na(files["experr"]))
    unlink(c(path_exp, out_dir), recursive = TRUE)

    # NOTE: There is a bug in the basement preprocessor in EnergyPlus from v9.4 to v22.1
    # Ref: https://github.com/NREL/EnergyPlus/pull/9356
    if (numeric_version(LATEST_EPLUS_VER) > "22.1") {
        # can run Basement
        path_base <- copy_eplus_example(LATEST_EPLUS_VER, "LgOffVAVusingBasement.idf")
        expect_error(energyplus(path_base, NULL, out_dir, echo = FALSE))
        # modify the input in order to reduce the simulation time
        l <- read_lines(path_base)
        l[grepl("IYRS: Maximum number of yearly iterations", string), string := "1;"]
        l[grepl("NMAT: Number of materials in this domain", string), string := "1,"]
        l[grepl("CLEARANCE: Distance from outside of wall", string), string := "1,"]
        l[grepl("BaseDepth: Depth of the basement wall", string), string := "0.5;"]
        write_lines(l, path_base)
        res_base <- energyplus(path_base, weather, out_dir, design_day = TRUE, echo = FALSE)
        expect_equal(length(res_base$file), 57L)
        # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
        # a SQLite output
        expect_equal({files <- unlist(res_base$file); files <- files[!is.na(files)]; length(files)}, 26L)
        expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
        expect_equal(sort(unname(files[names(files) != "epw"])), list.files(out_dir, "LgOffVAVusingBasement"))
        expect_equal(res_base$run[program == "Basement", exit_status], list(0L))
        expect_true(file.exists(file.path(out_dir, files["expidf"])))
        expect_true(file.exists(file.path(out_dir, files["bsmt_idf"])))
        expect_true(file.exists(file.path(out_dir, files["bsmt_csv"])))
        expect_true(file.exists(file.path(out_dir, files["bsmt_out"])))
        expect_true(file.exists(file.path(out_dir, files["bsmt_audit"])))
        unlink(c(path_base, out_dir), recursive = TRUE)
    }

    # can run Slab
    path_slab <- copy_eplus_example(LATEST_EPLUS_VER, "5ZoneAirCooledWithSlab.idf")
    expect_error(energyplus(path_slab, NULL, out_dir, echo = FALSE))
    # modify the input in order to reduce the simulation time
    l <- read_lines(path_slab)
    l[grepl("IYRS: Number of years to iterate", string), string := "1,"]
    l[grepl("ConvTol: Convergence Tolerance", string), string := "1;"]
    write_lines(l, path_slab)
    res_slab <- energyplus(path_slab, weather, out_dir, echo = FALSE)
    expect_equal(length(res_slab$file), 57L)
    # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
    # a SQLite output
    expect_equal({files <- unlist(res_slab$file); files <- files[!is.na(files)]; length(files)}, 25L)
    expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
    expect_equal(sort(unname(files[names(files) != "epw"])), list.files(out_dir, "5ZoneAirCooledWithSlab"))
    expect_equal(res_slab$run[program == "Slab", exit_status], list(0L))
    expect_true(file.exists(file.path(out_dir, files["slab_ger"])))
    expect_true(file.exists(file.path(out_dir, files["slab_gtp"])))
    expect_true(file.exists(file.path(out_dir, files["slab_out"])))
    unlink(c(path_slab, out_dir), recursive = TRUE)

    # can convert eso to IP
    path_ip <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    res_ip <- energyplus(path_ip, weather, out_dir, eso_to_ip = TRUE, echo = FALSE)
    expect_equal(length(res_ip$file), 57L)
    # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
    # a SQLite output
    expect_equal({files <- unlist(res_ip$file); files <- files[!is.na(files)]; length(files)}, 25L)
    expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
    expect_equal(sort(unname(files[names(files) != "epw"])), list.files(out_dir, "1ZoneUncontrolled"))
    expect_equal(res_ip$run[program == "convertESOMTR", exit_status], list(0L))
    expect_true(file.exists(file.path(out_dir, files["ipeso"])))
    expect_true(file.exists(file.path(out_dir, files["ipmtr"])))
    expect_true(is.na(files["iperr"]))
    unlink(out_dir, recursive = TRUE)
    res_ip2 <- energyplus(path_ip, weather, out_dir, eso_to_ip = TRUE, readvars = FALSE, echo = FALSE)
    expect_equal(length(res_ip2$file), 57L)
    # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
    # a SQLite output
    expect_equal({files2 <- unlist(res_ip2$file); files2 <- files2[!is.na(files2)]; length(files2)}, 22L)
    expect_equal(sum(!file.exists(file.path(out_dir, files2))), 0L)
    expect_true(file.exists(file.path(out_dir, files2["ipeso"])))
    expect_true(file.exists(file.path(out_dir, files2["ipmtr"])))
    expect_true(is.na(files2["iperr"]))
    unlink(out_dir, recursive = TRUE)

    # can run with EnergyPlus < 8.3
    options("eplusr.eplus_legacy" = TRUE)
    path_legacy <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    expect_error(energyplus(path_legacy, weather, out_dir, design_day = TRUE, echo = FALSE))
    res_legacy <- energyplus(path_legacy, weather, out_dir, echo = FALSE)
    expect_equal(length(res_legacy$file), 57L)
    # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
    # a SQLite output
    expect_equal({files <- unlist(res_legacy$file); files <- files[!is.na(files)]; length(files)}, 23L)
    expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
    expect_equal(sort(unname(files[names(files) != "epw"])), list.files(out_dir, "1ZoneUncontrolled"))
    unlink(out_dir, recursive = TRUE)
    options("eplusr.eplus_legacy" = NULL)
    expect_error(energyplus(path_legacy, weather, out_dir, design_day = TRUE, annual = TRUE, echo = FALSE))
    res_norm <- energyplus(path_legacy, weather, out_dir, echo = FALSE)
    expect_equal(res_legacy$file, res_norm$file)

    unlink(out_dir, recursive = TRUE)
})

test_that("run_idf()", {
    skip_on_cran()
    skip_if_not_integration()

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    path_epw <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CO_Golden-NREL.724666_TMY3.epw")

    # can run ddy simulation
    expect_type(res <- run_idf(path_idf, NULL, output_dir = tempdir(), echo = FALSE), "list")
    # can specify EnergyPlus version
    expect_type(res <- run_idf(path_idf, NULL, output_dir = tempdir(), echo = FALSE, LATEST_EPLUS_VER), "list")
    expect_null(res$epw)
    # can stop if failed to find version
    expect_error({
        f <- tempfile(fileext = ".idf")
        write_lines(read_lines(path_idf)[-91], f)
        run_idf(f, NULL, output_dir = tempdir(), echo = FALSE)
    }, "Missing version field")
    # can use input file directory
    expect_type({
        f <- tempfile(fileext = ".idf")
        file.copy(path_idf, f, overwrite = TRUE)
        res <- run_idf(f, NULL, output_dir = NULL, echo = FALSE)
    }, "list")

    # can run simulation with weather
    expect_type(res <- run_idf(path_idf, path_epw, output_dir = tempdir(), echo = FALSE), "list")
    expect_equal(res$idf, normalizePath(path_idf))
    expect_equal(res$epw, normalizePath(path_epw))
    expect_equal(res$version, numeric_version(LATEST_EPLUS_VER))
    expect_equal(res$exit_status, 0L)
    expect_s3_class(res$start_time, "POSIXct")
    expect_s3_class(res$end_time, "POSIXct")
    expect_equal(res$output_dir, normalizePath(tempdir(), mustWork = FALSE))
    expect_equal(res$energyplus, eplus_exe(LATEST_EPLUS_VER))
    expect_type(res$stdout, "character")
    expect_true("stderr" %in% names(res))
    expect_s3_class(res$process, "process")
    expect_true(file.exists(res$idf))
    expect_true(file.exists(res$epw))

    # can run in the background
    expect_s3_class(proc <- run_idf(path_idf, NULL, output_dir = tempdir(), wait = FALSE), "r_process")
    expect_type({proc$wait(); res <- proc$get_result()}, "list")
    expect_equal(res$idf, normalizePath(path_idf))
    expect_null(res$epw)
    expect_equal(res$version, numeric_version(LATEST_EPLUS_VER))
    expect_equal(res$exit_status, 0L)
    expect_s3_class(res$start_time, "POSIXct")
    expect_s3_class(res$end_time, "POSIXct")
    expect_equal(res$output_dir, normalizePath(tempdir(), mustWork = FALSE))
    expect_equal(res$energyplus, eplus_exe(LATEST_EPLUS_VER))
    expect_type(res$stdout, "character")
    expect_null(res$process)
})

test_that("run_multi()", {
    skip_on_cran()
    skip_if_not_integration()

    path_idf <- copy_eplus_example(LATEST_EPLUS_VER, c("1ZoneUncontrolled.idf", "5Zone_Transformer.idf"))
    path_epw <- path_eplus_weather(LATEST_EPLUS_VER, "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw")

    # can stop if idf and epw does not have the same length
    expect_error(run_multi(path_idf, rep(path_epw, 3), NULL), "Must have same length")
    # can stop if idf and eplus does not have the same length
    expect_error(run_multi(path_idf, NULL, NULL, eplus = rep(LATEST_EPLUS_VER, 3)), "Must have same length")
    # can stop if idf and design does not have the same length
    expect_error(run_multi(path_idf, NULL, NULL, design_day = rep(FALSE, 3)), "Must have same length")
    # can stop if idf and annual does not have the same length
    expect_error(run_multi(path_idf, NULL, NULL, annual = rep(FALSE, 3)), "Must have same length")
    # can stop if both design and annual is TRUE
    expect_error(run_multi(path_idf, NULL, NULL, annual = TRUE, design_day = TRUE), "both design-day-only", class = "eplusr_error_both_ddy_annual")
    # can stop if model does not exist
    expect_error(run_multi(tempfile(), NULL))
    # can stop if model does not contain version
    expect_error({
        f <- tempfile(fileext = ".idf")
        write_lines(read_lines(path_idf[1])[-91], f)
        run_multi(f, NULL, output_dir = tempdir())
    }, "Failed to determine the version of EnergyPlus", class = "eplusr_error_miss_idf_ver")
    # can stop if target EnergyPlus is not found
    expect_error(run_multi(path_idf, NULL, NULL, eplus = 8.0), "Cannot locate EnergyPlus", class = "eplusr_error_locate_eplus")
    # can stop if input idf contain duplications
    expect_error(run_multi(rep(path_idf, 2), NULL, NULL), class = "eplusr_error_duplicated_sim")
    # can stop if idf and output directory does not have the same length
    expect_error(run_multi(path_idf, NULL, output_dir = tempdir()), "Must have same length")
    # can stop if idf and output directory combines same job
    expect_error(run_multi(rep(path_idf[1], 2), NULL, rep(tempdir(), 2L)), "Duplication found")

    expect_message(
        res <- run_multi(path_idf, NULL, file.path(tempdir(), c("a", "b"))),
        "FAILED"
    )
    expect_s3_class(res, "data.table")
    expect_equal(names(res), c("index", "status", "idf", "epw", "version",
            "exit_status", "start_time", "end_time", "output_dir", "energyplus",
            "stdout", "stderr"))
    expect_equal(res$index, 1:2)
    expect_equal(res$status, rep("failed", 2))
    expect_equal(res$idf, normalizePath(path_idf))
    expect_equal(res$epw, rep(NA_character_, 2))
    expect_equal(res$version, rep(LATEST_EPLUS_VER, 2))
    expect_equal(res$exit_status > 0, rep(TRUE, 2))
    expect_s3_class(res$start_time, "POSIXct")
    expect_s3_class(res$end_time, "POSIXct")
    expect_equal(res$energyplus, rep(eplus_exe(LATEST_EPLUS_VER), 2L))
    checkmate::expect_list(res$stdout, "character")

    expect_silent(res <- run_multi(path_idf, NULL, file.path(tempdir(), c("a", "b")), wait = FALSE))
    expect_s3_class(res, "r_process")
    expect_equal({res$wait(); res$get_exit_status()}, 0L)
    expect_silent(res <- res$get_result())
    expect_s3_class(res, "data.table")
    expect_equal(names(res), c("index", "status", "idf", "epw", "version",
            "exit_status", "start_time", "end_time", "output_dir", "energyplus",
            "stdout", "stderr"))
    expect_equal(res$index, 1:2)
    expect_equal(res$status, rep("failed", 2))
    expect_equal(res$idf, normalizePath(path_idf, mustWork = FALSE))
    expect_equal(res$epw, rep(NA_character_, 2))
    expect_equal(res$version, rep(LATEST_EPLUS_VER, 2))
    expect_equal(res$exit_status > 0, rep(TRUE, 2))
    expect_s3_class(res$start_time, "POSIXct")
    expect_s3_class(res$end_time, "POSIXct")
    expect_equal(res$output_dir, normalizePath(file.path(tempdir(), c("a", "b")), mustWork = FALSE))
    expect_equal(res$energyplus, rep(eplus_exe(LATEST_EPLUS_VER), 2L))
    checkmate::expect_list(res$stdout, "character")
})

test_that("run_sim_event_loop() drives all 8 EnergyPlus stages via adapter without callr::r_bg", {
    skip_on_cran()

    make_fake_proc <- function(exit_status = 0L, post_fn = NULL, stdout = NULL, stderr = NULL) {
        env <- new.env(parent = emptyenv())
        env$alive <- TRUE
        env$killed <- FALSE
        env$kill_tree_called <- FALSE
        env$exit_status <- as.integer(exit_status)
        env$result <- NULL
        env$post_done <- FALSE

        env$is_alive <- function() env$alive
        env$wait <- function() {
            env$alive <- FALSE
            invisible(env)
        }
        env$get_exit_status <- function() env$exit_status
        env$get_result <- function() {
            if (!env$post_done) {
                env$post_done <- TRUE
                file_res <- if (is.function(post_fn)) post_fn() else NULL
                env$result <- list(
                    file = file_res,
                    run = list(stdout = stdout, stderr = stderr, end_time = current())
                )
            }
            env$result
        }
        env$kill_tree <- function() {
            env$kill_tree_called <- TRUE
            env$killed <- TRUE
            env$alive <- FALSE
            TRUE
        }
        env$kill <- function() {
            env$killed <- TRUE
            env$alive <- FALSE
            TRUE
        }
        env$read_all_output_lines <- function() stdout %||% character()
        env$read_all_error_lines <- function() stderr %||% character()
        env
    }

    make_fake_adapter <- function(config = list()) {
        calls <- list()
        poll_log <- list()
        eplus_seen_idf <- list()

        record <- function(stage, ...) {
            calls[[length(calls) + 1L]] <<- list(stage = stage, args = list(...))
        }

        launch <- function(stage, wait, exit_status = 0L, post_fn = NULL, stdout = NULL, stderr = NULL) {
            start_tm <- current()
            if (isTRUE(wait)) {
                file_res <- if (is.function(post_fn)) post_fn() else NULL
                return(list(
                    file = file_res,
                    run = list(
                        process = NULL,
                        exit_status = as.integer(exit_status),
                        stdout = stdout,
                        stderr = stderr,
                        start_time = start_tm,
                        end_time = current()
                    )
                ))
            }
            proc <- make_fake_proc(exit_status = exit_status, post_fn = post_fn,
                stdout = stdout, stderr = stderr)
            list(
                file = NULL,
                run = list(
                    process = proc,
                    exit_status = NULL,
                    stdout = NULL,
                    stderr = NULL,
                    start_time = start_tm,
                    end_time = NULL
                )
            )
        }

        adapter <- list(
            calls = function() calls,
            poll_log = function() poll_log,
            eplus_seen_idf = function() eplus_seen_idf,
            pre_command = function(model, weather, output_dir, output_prefix, echo, eplus) {
                model <- normalizePath(model, mustWork = TRUE)
                output_dir <- normalizePath(output_dir %||% dirname(model), mustWork = FALSE)
                if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
                if (output_dir != normalizePath(dirname(model))) {
                    file.copy(model, file.path(output_dir, basename(model)), overwrite = TRUE)
                }
                if (!is.null(weather)) {
                    weather <- normalizePath(weather, mustWork = TRUE)
                    if (output_dir != normalizePath(dirname(weather))) {
                        file.copy(weather, file.path(output_dir, basename(weather)), overwrite = TRUE)
                    }
                }
                list(
                    energyplus = eplus,
                    exectuable = eplus,
                    model = model,
                    weather = weather,
                    idf = NULL,
                    epw = NULL,
                    output_dir = output_dir,
                    output_prefix = output_prefix %||% tools::file_path_sans_ext(basename(model))
                )
            },
            eplus_version = function(energyplus_exe) numeric_version("25.1.0"),
            EPMacro = function(model, output_dir, output_prefix, wait, echo, eplus) {
                record("EPMacro", model = model, output_dir = output_dir, output_prefix = output_prefix, wait = wait)
                es <- config$epmacro_exit %||% 0L
                launch("EPMacro", wait = wait, exit_status = es, stdout = "epmacro ok",
                    post_fn = function() {
                        if (es != 0L && isTRUE(config$epmacro_no_out)) {
                            return(list(imf = file.path(output_dir, basename(model)),
                                epmidf = NA_character_, epmdet = NA_character_))
                        }
                        epmidf <- normalizePath(file.path(output_dir, paste0(output_prefix, ".epmidf")), mustWork = FALSE)
                        epmdet <- normalizePath(file.path(output_dir, paste0(output_prefix, ".epmdet")), mustWork = FALSE)
                        writeLines("Version,25.1;", epmidf)
                        writeLines("macro details", epmdet)
                        list(imf = file.path(output_dir, basename(model)), epmidf = epmidf, epmdet = epmdet)
                    }
                )
            },
            ExpandObjects = function(model, output_dir, output_prefix, wait, echo, eplus, idd) {
                record("ExpandObjects", model = model, output_dir = output_dir, output_prefix = output_prefix, wait = wait)
                launch("ExpandObjects", wait = wait, exit_status = 0L, stdout = "expand ok",
                    post_fn = function() {
                        expidf <- normalizePath(file.path(output_dir, paste0(output_prefix, ".expidf")), mustWork = FALSE)
                        writeLines("Version,25.1;\nBuilding,Expanded;", expidf)
                        bsmt <- NA_character_
                        slab <- NA_character_
                        if (isTRUE(config$with_basement)) {
                            bsmt <- normalizePath(file.path(output_dir, "BasementGHTIn.idf"), mustWork = FALSE)
                            writeLines("SimParameters,0.1,1;", bsmt)
                        }
                        if (isTRUE(config$with_slab)) {
                            slab <- normalizePath(file.path(output_dir, "GHTIn.idf"), mustWork = FALSE)
                            writeLines("Materials,1;", slab)
                        }
                        list(idf = file.path(output_dir, basename(model)),
                             expidf = expidf, basement = bsmt, slab = slab, experr = NA_character_)
                    }
                )
            },
            Basement = function(model, weather, output_dir, output_prefix, wait, echo, eplus) {
                record("Basement", model = model, weather = weather, output_dir = output_dir, output_prefix = output_prefix, wait = wait)
                launch("Basement", wait = wait, exit_status = 0L, stdout = "basement ok",
                    post_fn = function() {
                        f_idf <- normalizePath(file.path(output_dir, paste0(output_prefix, "_bsmt.idf")), mustWork = FALSE)
                        f_csv <- normalizePath(file.path(output_dir, paste0(output_prefix, "_bsmt.csv")), mustWork = FALSE)
                        f_out <- normalizePath(file.path(output_dir, paste0(output_prefix, "_bsmt.out")), mustWork = FALSE)
                        f_aud <- normalizePath(file.path(output_dir, paste0(output_prefix, "_bsmt.audit")), mustWork = FALSE)
                        writeLines("! BASEMENT_APPENDED", f_idf)
                        writeLines("month,temp", f_csv)
                        writeLines("bsmt out", f_out)
                        writeLines("bsmt audit", f_aud)
                        list(idf = file.path(output_dir, basename(model)), epw = file.path(output_dir, basename(weather)),
                             bsmt_idf = f_idf, bsmt_csv = f_csv, bsmt_out = f_out, bsmt_audit = f_aud)
                    }
                )
            },
            Slab = function(model, weather, output_dir, output_prefix, wait, echo, eplus) {
                record("Slab", model = model, weather = weather, output_dir = output_dir, output_prefix = output_prefix, wait = wait)
                launch("Slab", wait = wait, exit_status = 0L, stdout = "slab ok",
                    post_fn = function() {
                        f_gtp <- normalizePath(file.path(output_dir, paste0(output_prefix, "_slab.gtp")), mustWork = FALSE)
                        f_out <- normalizePath(file.path(output_dir, paste0(output_prefix, "_slab.out")), mustWork = FALSE)
                        f_ger <- normalizePath(file.path(output_dir, paste0(output_prefix, "_slab.ger")), mustWork = FALSE)
                        writeLines("! SLAB_APPENDED", f_gtp)
                        writeLines("slab out", f_out)
                        writeLines("slab ger", f_ger)
                        list(idf = file.path(output_dir, basename(model)), epw = file.path(output_dir, basename(weather)),
                             slab_gtp = f_gtp, slab_out = f_out, slab_ger = f_ger)
                    }
                )
            },
            EnergyPlus = function(model, weather, output_dir, output_prefix, output_suffix,
                                  wait, echo, annual, design_day, idd, eplus) {
                record("EnergyPlus", model = model, weather = weather, output_dir = output_dir,
                       output_prefix = output_prefix, output_suffix = output_suffix, wait = wait)
                eplus_seen_idf[[length(eplus_seen_idf) + 1L]] <<- readLines(model, warn = FALSE)
                es <- if (is.function(config$eplus_exit)) config$eplus_exit(output_prefix) else (config$eplus_exit %||% 0L)
                launch("EnergyPlus", wait = wait, exit_status = es, stdout = paste("eplus", output_prefix),
                    post_fn = function() {
                        out_names <- get_eplus_output_name(output_prefix, output_suffix)
                        out_names <- out_names[!names(out_names) %in% c("epmidf", "epmdet", "epxidf", "experr")]
                        files <- lapply(out_names, function(x) NA_character_)
                        f_err <- normalizePath(file.path(output_dir, paste0(output_prefix, ".err")), mustWork = FALSE)
                        writeLines("Program Version,EnergyPlus, Version 25.1.0-abcdef, YMD=2025.01.01 00:00", f_err)
                        files$err <- f_err
                        if (es == 0L) {
                            if (!isFALSE(config$with_eso)) {
                                f_eso <- normalizePath(file.path(output_dir, paste0(output_prefix, ".eso")), mustWork = FALSE)
                                writeLines("eso data", f_eso)
                                files$eso <- f_eso
                            }
                            if (!isFALSE(config$with_mtr)) {
                                f_mtr <- normalizePath(file.path(output_dir, paste0(output_prefix, ".mtr")), mustWork = FALSE)
                                writeLines("mtr data", f_mtr)
                                files$mtr <- f_mtr
                            }
                            if (!isFALSE(config$with_bnd)) {
                                f_bnd <- normalizePath(file.path(output_dir, paste0(output_prefix, ".bnd")), mustWork = FALSE)
                                writeLines("bnd data", f_bnd)
                                files$bnd <- f_bnd
                            }
                        }
                        c(list(idf = file.path(output_dir, basename(model)),
                               epw = if (!is.null(weather)) file.path(output_dir, basename(weather)) else NULL),
                          files)
                    }
                )
            },
            convertESOMTR = function(eso, output_dir, output_prefix, wait, echo, eplus) {
                record("convertESOMTR", eso = eso, output_dir = output_dir, output_prefix = output_prefix, wait = wait)
                launch("convertESOMTR", wait = wait, exit_status = 0L, stdout = "convert ok",
                    post_fn = function() {
                        f_ipeso <- normalizePath(file.path(output_dir, paste0(output_prefix, ".ipeso")), mustWork = FALSE)
                        f_ipmtr <- normalizePath(file.path(output_dir, paste0(output_prefix, ".ipmtr")), mustWork = FALSE)
                        writeLines("ip eso", f_ipeso)
                        writeLines("ip mtr", f_ipmtr)
                        list(eso = eso, mtr = NA_character_, ipeso = f_ipeso, ipmtr = f_ipmtr, iperr = NA_character_)
                    }
                )
            },
            ReadVarsESO = function(eso, output_dir, output_prefix, output_suffix, wait, echo, eplus) {
                is_mtr <- identical(tools::file_ext(eso), "mtr")
                record(if (is_mtr) "ReadVarsESO_MTR" else "ReadVarsESO_ESO",
                       eso = eso, output_dir = output_dir, output_prefix = output_prefix, wait = wait)
                launch("ReadVarsESO", wait = wait, exit_status = 0L, stdout = if (is_mtr) "rv mtr" else "rv eso",
                    post_fn = function() {
                        out <- get_eplus_output_name(output_prefix, output_suffix)
                        f_aud <- normalizePath(file.path(output_dir, paste0(output_prefix, ".rvaudit")), mustWork = FALSE)
                        if (is_mtr) {
                            f_csv <- normalizePath(file.path(output_dir, out$meter), mustWork = FALSE)
                            writeLines("meter,csv", f_csv)
                            writeLines("MTR_AUDIT_LINE", f_aud)
                            list(eso = NA_character_, mtr = file.path(output_dir, basename(eso)),
                                 variable = NA_character_, meter = f_csv, rvaudit = f_aud)
                        } else {
                            f_csv <- normalizePath(file.path(output_dir, out$variable), mustWork = FALSE)
                            writeLines("var,csv", f_csv)
                            writeLines("ESO_AUDIT_LINE", f_aud)
                            list(eso = file.path(output_dir, basename(eso)), mtr = NA_character_,
                                 variable = f_csv, meter = NA_character_, rvaudit = f_aud)
                        }
                    }
                )
            },
            HVAC_Diagram = function(bnd, output_dir, output_prefix, wait, echo, eplus) {
                record("HVAC_Diagram", bnd = bnd, output_dir = output_dir, output_prefix = output_prefix, wait = wait)
                launch("HVAC_Diagram", wait = wait, exit_status = 0L, stdout = "hvac ok",
                    post_fn = function() {
                        f_svg <- normalizePath(file.path(output_dir, paste0(output_prefix, ".svg")), mustWork = FALSE)
                        writeLines("<svg/>", f_svg)
                        list(bnd = bnd, svg = f_svg)
                    }
                )
            },
            poll = function(procs, ms) {
                poll_log[[length(poll_log) + 1L]] <<- list(n = length(procs), ms = ms)
                for (p in procs) p$alive <- FALSE
                invisible(rep("ready", length(procs)))
            }
        )
        adapter
    }

    # 1. Full 8-wrapper pipeline (.imf + Basement + Slab + convertESOMTR + ReadVarsESO MTR/ESO + HVAC_Diagram)
    root <- tempfile("eplusr-fake-pipe-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    fake_ep_dir <- file.path(root, "EnergyPlus-25-1-0")
    dir.create(fake_ep_dir, recursive = TRUE)
    writeLines("!IDD_Version 25.1.0", file.path(fake_ep_dir, "Energy+.idd"))
    fake_ep_exe <- normalizePath(file.path(fake_ep_dir, "energyplus"), mustWork = FALSE)

    imf_path <- file.path(root, "case_full.imf")
    epw_path <- file.path(root, "weather.epw")
    out_dir <- file.path(root, "out_full")
    dir.create(out_dir, recursive = TRUE)
    writeLines("Version,25.1;", imf_path)
    writeLines("LOCATION,Test;", epw_path)

    adapter <- make_fake_adapter(list(with_basement = TRUE, with_slab = TRUE))
    jobs <- data.table(
        index = 1L,
        model = normalizePath(imf_path),
        output_dir = normalizePath(out_dir),
        weather = list(normalizePath(epw_path)),
        energyplus_exe = fake_ep_exe,
        design_day = FALSE,
        annual = FALSE,
        resources = list(NULL)
    )
    state <- list(
        jobs = jobs,
        options = list(
            num_parallel = 2L, echo = FALSE, epmacro = TRUE,
            expand_obj = TRUE, eso_to_ip = TRUE, readvars = TRUE
        )
    )

    res_state <- run_sim_event_loop(state, adapter = adapter)
    stages <- vapply(adapter$calls(), "[[", character(1L), "stage")
    expect_equal(stages, c(
        "EPMacro", "ExpandObjects", "Basement", "Slab",
        "EnergyPlus", "convertESOMTR", "ReadVarsESO_MTR", "ReadVarsESO_ESO", "HVAC_Diagram"
    ))
    expect_true(all(vapply(adapter$calls(), function(x) identical(x$args$wait, FALSE), logical(1L))))

    # Basement and Slab outputs were appended to both expidf and EnergyPlus input IDF
    expect_true(any(grepl("BASEMENT_APPENDED", adapter$eplus_seen_idf()[[1L]], fixed = TRUE)))
    expect_true(any(grepl("SLAB_APPENDED", adapter$eplus_seen_idf()[[1L]], fixed = TRUE)))
    expidf_out <- file.path(out_dir, "case_full.expidf")
    expect_true(file.exists(expidf_out))
    expect_true(any(grepl("BASEMENT_APPENDED", readLines(expidf_out), fixed = TRUE)))
    expect_true(any(grepl("SLAB_APPENDED", readLines(expidf_out), fixed = TRUE)))

    # convertESOMTR received non-NULL output_prefix (typo cmd$outptu_prefix fixed)
    conv_call <- Filter(function(x) x$stage == "convertESOMTR", adapter$calls())[[1L]]
    expect_equal(conv_call$args$output_prefix, "case_full")

    # ReadVarsESO MTR audit appended to ESO audit
    rvaudit_lines <- readLines(file.path(out_dir, "case_full.rvaudit"))
    expect_equal(rvaudit_lines, c("ESO_AUDIT_LINE", "MTR_AUDIT_LINE"))

    # Output files moved cleanly and EPTEMP-* removed
    expect_true(file.exists(file.path(out_dir, "case_full.ipeso")))
    expect_true(file.exists(file.path(out_dir, "case_full.ipmtr")))
    expect_true(file.exists(file.path(out_dir, "case_full.eso")))
    expect_true(file.exists(file.path(out_dir, "case_full.mtr")))
    expect_true(file.exists(file.path(out_dir, "case_full.svg")))
    expect_true(file.exists(file.path(out_dir, "case_full.bnd")))
    expect_equal(length(list.files(out_dir, pattern = "^EPTEMP-")), 0L)

    # Result structure matches energyplus() / post_process_sim_state() contract
    r1 <- res_state$jobs$result[[1L]]
    expect_equal(names(r1), c("version", "energyplus", "start_time", "end_time", "exit_status", "output_dir", "file", "run"))
    expect_equal(length(r1$file), 57L)
    expect_equal(r1$run$program, c(
        "EPMacro", "ExpandObjects", "Basement", "Slab", "EnergyPlus",
        "convertESOMTR", "ReadVarsESO_MTR", "ReadVarsESO_ESO", "HVAC_Diagram"
    ))
    expect_equal(unlist(r1$run$exit_status), rep(0L, 9L))
    expect_equal(res_state$jobs$status, "completed")
    expect_equal(res_state$jobs$exit_status, 0L)

    post <- post_process_sim_state(res_state)
    expect_equal(names(post), c(
        "index", "status", "idf", "epw", "version", "exit_status",
        "start_time", "end_time", "output_dir", "energyplus", "stdout", "stderr"
    ))
    expect_equal(post$status, "completed")

    # 2. Minimal conditional path (.idf, no weather, expand_obj = FALSE, readvars = FALSE, no bnd)
    idf_path <- file.path(root, "case_min.idf")
    out_min <- file.path(root, "out_min")
    dir.create(out_min, recursive = TRUE)
    writeLines("Version,25.1;", idf_path)
    ad_min <- make_fake_adapter(list(with_eso = FALSE, with_mtr = FALSE, with_bnd = FALSE))
    st_min <- list(
        jobs = data.table(
            index = 1L, model = normalizePath(idf_path), output_dir = normalizePath(out_min),
            weather = list(NULL), energyplus_exe = "/fake/EnergyPlus-25-1-0/energyplus",
            design_day = TRUE, annual = FALSE, resources = list(NULL)
        ),
        options = list(num_parallel = 1L, echo = FALSE, expand_obj = FALSE, readvars = FALSE)
    )
    res_min <- run_sim_event_loop(st_min, adapter = ad_min)
    expect_equal(vapply(ad_min$calls(), "[[", character(1L), "stage"), "EnergyPlus")
    expect_equal(res_min$jobs$status, "completed")
    expect_equal(length(list.files(out_min, pattern = "^EPTEMP-")), 0L)

    # 3. Multi-slot refill per poll wakeup (6 jobs, num_parallel = 3 -> 2 poll waves of 3)
    idfs_6 <- file.path(root, sprintf("m_%d.idf", 1:6))
    outs_6 <- file.path(root, sprintf("out_%d", 1:6))
    for (k in 1:6) {
        writeLines("Version,25.1;", idfs_6[[k]])
        dir.create(outs_6[[k]], recursive = TRUE)
    }
    ad_6 <- make_fake_adapter(list(with_eso = FALSE, with_mtr = FALSE, with_bnd = FALSE))
    st_6 <- list(
        jobs = data.table(
            index = 1:6, model = normalizePath(idfs_6), output_dir = normalizePath(outs_6),
            weather = rep(list(NULL), 6L), energyplus_exe = rep("/fake/EnergyPlus-25-1-0/energyplus", 6L),
            design_day = rep(TRUE, 6L), annual = rep(FALSE, 6L), resources = rep(list(NULL), 6L)
        ),
        options = list(num_parallel = 3L, echo = FALSE, expand_obj = FALSE, readvars = FALSE)
    )
    res_6 <- run_sim_event_loop(st_6, adapter = ad_6)
    expect_equal(res_6$jobs$status, rep("completed", 6L))
    expect_equal(vapply(ad_6$poll_log(), "[[", integer(1L), "n"), c(3L, 3L))
    expect_equal(vapply(ad_6$poll_log(), "[[", integer(1L), "ms"), c(100L, 100L))

    # 4. Mid-pipeline failures (non-zero EnergyPlus exit & EPMacro fatal failure)
    ad_fail <- make_fake_adapter(list(
        with_eso = FALSE, with_mtr = FALSE, with_bnd = FALSE,
        eplus_exit = function(prefix) if (prefix == "m_2") 1L else 0L
    ))
    st_fail <- list(
        jobs = data.table(
            index = 1:2, model = normalizePath(idfs_6[1:2]), output_dir = normalizePath(outs_6[1:2]),
            weather = rep(list(NULL), 2L), energyplus_exe = rep("/fake/EnergyPlus-25-1-0/energyplus", 2L),
            design_day = rep(TRUE, 2L), annual = rep(FALSE, 2L), resources = rep(list(NULL), 2L)
        ),
        options = list(num_parallel = 2L, echo = FALSE, expand_obj = TRUE, readvars = FALSE)
    )
    res_fail <- run_sim_event_loop(st_fail, adapter = ad_fail)
    expect_equal(res_fail$jobs$status, c("completed", "failed"))
    expect_equal(res_fail$jobs$exit_status, c(0L, 1L))
    expect_equal(length(list.files(outs_6[[2L]], pattern = "^EPTEMP-")), 0L)

    ad_epm_fail <- make_fake_adapter(list(epmacro_exit = 2L, epmacro_no_out = TRUE))
    st_epm_fail <- list(
        jobs = data.table(
            index = 1L, model = normalizePath(imf_path), output_dir = normalizePath(out_dir),
            weather = list(normalizePath(epw_path)), energyplus_exe = "/fake/EnergyPlus-25-1-0/energyplus",
            design_day = FALSE, annual = FALSE, resources = list(NULL)
        ),
        options = list(num_parallel = 1L, echo = FALSE, epmacro = TRUE, expand_obj = TRUE, readvars = FALSE)
    )
    res_epm_fail <- run_sim_event_loop(st_epm_fail, adapter = ad_epm_fail)
    expect_equal(res_epm_fail$jobs$status, "failed")
    expect_equal(res_epm_fail$jobs$exit_status, 2L)
    expect_equal(length(list.files(out_dir, pattern = "^EPTEMP-")), 0L)

    # 5. Mid-pipeline R error (Basement without weather) triggers kill_all_sims() & EPTEMP-* cleanup
    ad_err <- make_fake_adapter(list(with_basement = TRUE))
    st_err <- list(
        jobs = data.table(
            index = 1:2, model = normalizePath(idfs_6[1:2]), output_dir = normalizePath(outs_6[1:2]),
            weather = rep(list(NULL), 2L), energyplus_exe = rep("/fake/EnergyPlus-25-1-0/energyplus", 2L),
            design_day = rep(TRUE, 2L), annual = rep(FALSE, 2L), resources = rep(list(NULL), 2L)
        ),
        options = list(num_parallel = 2L, echo = FALSE, expand_obj = TRUE, readvars = FALSE)
    )
    expect_error(run_sim_event_loop(st_err, adapter = ad_err), "BasementGHTIn.idf")
    expect_equal(length(list.files(outs_6[[1L]], pattern = "^EPTEMP-")), 0L)
    expect_equal(length(list.files(outs_6[[2L]], pattern = "^EPTEMP-")), 0L)
})

test_that("kill_all_sims() terminates processx trees and cleans up EPTEMP-* directories", {
    skip_on_cran()

    root <- tempfile("eplusr-kill-test-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    sim_dir_1 <- file.path(root, "EPTEMP-fake1")
    sim_dir_2 <- file.path(root, "EPTEMP-fake2")
    dir.create(sim_dir_1)
    dir.create(sim_dir_2)
    writeLines("tmp", file.path(sim_dir_1, "in.idf"))

    # Real processx::process (short sleep) + mock process
    r_bin <- file.path(R.home("bin"), if (is_windows()) "Rscript.exe" else "Rscript")
    real_proc <- processx::process$new(
        r_bin, c("-e", "Sys.sleep(30)"),
        cleanup = TRUE, cleanup_tree = TRUE,
        stdout = tempfile(), stderr = tempfile()
    )
    on.exit(if (real_proc$is_alive()) real_proc$kill_tree(), add = TRUE)

    mock_killed_tree <- FALSE
    mock_proc <- list(
        is_alive = function() !mock_killed_tree,
        kill_tree = function() { mock_killed_tree <<- TRUE; TRUE },
        get_exit_status = function() NA_integer_,
        read_all_output_lines = function() character(),
        read_all_error_lines = function() character()
    )

    make_pipe <- function(sdir) {
        p <- new.env(parent = emptyenv())
        p$cmd <- list(sim_dir = sdir)
        p$cleaned <- FALSE
        p$path_sim <- function(f) file.path(sdir, basename(f))
        p
    }

    st <- list(
        jobs = data.table(
            index = 1:3,
            model = c("a.idf", "b.idf", "c.idf"),
            weather = list(NULL, NULL, NULL),
            status = c("running", "running", "waiting"),
            process = list(real_proc, mock_proc, NULL),
            exit_status = rep(NA_integer_, 3L),
            stdout = vector("list", 3L),
            stderr = vector("list", 3L)
        ),
        pipelines = list(make_pipe(sim_dir_1), make_pipe(sim_dir_2), NULL),
        options = list(echo = FALSE)
    )

    res <- kill_all_sims(st)
    expect_false(real_proc$is_alive())
    expect_true(mock_killed_tree)
    expect_false(dir.exists(sim_dir_1))
    expect_false(dir.exists(sim_dir_2))
    expect_equal(res$jobs$status, c("terminated", "terminated", "cancelled"))
    expect_true(all(vapply(res$jobs$process, is.null, logical(1L))))

    # sim_proc_kill() handles named PID vectors and falls back to kill() on empty kill_tree()
    fallback_called <- FALSE
    empty_tree_proc <- list(
        is_alive = function() !fallback_called,
        kill_tree = function() stats::setNames(integer(), character()),
        kill = function() { fallback_called <<- TRUE; TRUE }
    )
    expect_true(sim_proc_kill(empty_tree_proc))
    expect_true(fallback_called)

    named_pid_alive <- TRUE
    named_pid_kill <- FALSE
    named_pid_proc <- list(
        is_alive = function() named_pid_alive,
        kill_tree = function() { named_pid_alive <<- FALSE; c(R = 12345L) },
        kill = function() { named_pid_kill <<- TRUE; TRUE },
        wait = function(timeout = 500L) invisible(NULL)
    )
    expect_true(sim_proc_kill(named_pid_proc))
    expect_false(named_pid_kill)
})

test_that("sim_proc_close_poll() and event loop close poll connections without leaking FDs", {
    skip_on_cran()

    # 1. sim_proc_close_poll() defensive handling
    expect_null(sim_proc_close_poll(NULL))
    expect_null(sim_proc_close_poll(list()))
    expect_null(sim_proc_close_poll(list(get_poll_connection = function() NULL)))
    expect_null(sim_proc_close_poll(list(get_poll_connection = function() stop("no poll"))))

    rc <- rawConnection(raw())
    expect_true(isOpen(rc))
    expect_null(sim_proc_close_poll(list(get_poll_connection = function() rc)))
    expect_false(tryCatch(isOpen(rc), error = function(e) FALSE))

    # 2. Real processx::process poll connection closes immediately without gc()
    has_dev_fd <- !is_windows() && dir.exists("/dev/fd")
    count_fds <- function() length(list.files("/dev/fd"))
    true_bin <- if (!is_windows() && nzchar(Sys.which("true"))) Sys.which("true") else NULL
    false_bin <- if (!is_windows() && nzchar(Sys.which("false"))) Sys.which("false") else NULL
    r_bin <- file.path(R.home("bin"), if (is_windows()) "Rscript.exe" else "Rscript")

    spawn_fast_proc <- function(fail = FALSE, post_fn = NULL) {
        out_f <- tempfile()
        err_f <- tempfile()
        post_process <- function() {
            unlink(c(out_f, err_f))
            file_res <- if (is.function(post_fn)) post_fn() else NULL
            list(file = file_res, run = list(stdout = NULL, stderr = NULL, end_time = current()))
        }
        if (!fail && !is.null(true_bin)) {
            cmd <- true_bin
            args <- character()
        } else if (fail && !is.null(false_bin)) {
            cmd <- false_bin
            args <- character()
        } else {
            cmd <- r_bin
            args <- c("--vanilla", "-e", if (fail) "quit(save = 'no', status = 1L)" else "quit(save = 'no', status = 0L)")
        }
        processx::process$new(
            command = cmd, args = args,
            cleanup = TRUE, cleanup_tree = TRUE,
            stdout = out_f, stderr = err_f,
            post_process = post_process
        )
    }

    if (has_dev_fd) {
        gc()
        fd_base <- count_fds()
        p <- spawn_fast_proc()
        p$wait()
        p$get_result()
        expect_gt(count_fds(), fd_base)
        sim_proc_close_poll(p)
        expect_equal(count_fds(), fd_base)
        # idempotent second close
        expect_null(sim_proc_close_poll(p))
        expect_equal(count_fds(), fd_base)
    }

    # 3. Multi-case, multi-stage run_sim_event_loop() with real processx::process handles
    #    (includes both completed and failed jobs) keeps /dev/fd flat and clears state$jobs$process
    root <- tempfile("eplusr-fd-leak-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    n_cases <- 8L
    idfs <- file.path(root, sprintf("case_%02d.idf", seq_len(n_cases)))
    outs <- file.path(root, sprintf("out_%02d", seq_len(n_cases)))
    for (k in seq_len(n_cases)) {
        writeLines("Version,25.1;", idfs[[k]])
        dir.create(outs[[k]], recursive = TRUE)
    }

    stage_procs <- list()
    launch_stage <- function(fail = FALSE, post_fn = NULL) {
        proc <- spawn_fast_proc(fail = fail, post_fn = post_fn)
        stage_procs[[length(stage_procs) + 1L]] <<- proc
        list(
            file = NULL,
            run = list(
                process = proc,
                exit_status = NULL,
                stdout = NULL,
                stderr = NULL,
                start_time = current(),
                end_time = NULL
            )
        )
    }

    real_proc_adapter <- list(
        pre_command = function(model, weather, output_dir, output_prefix, echo, eplus) {
            model <- normalizePath(model, mustWork = TRUE)
            output_dir <- normalizePath(output_dir %||% dirname(model), mustWork = FALSE)
            if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
            if (output_dir != normalizePath(dirname(model))) {
                file.copy(model, file.path(output_dir, basename(model)), overwrite = TRUE)
            }
            list(
                energyplus = eplus, exectuable = eplus,
                model = model, weather = NULL, idf = NULL, epw = NULL,
                output_dir = output_dir,
                output_prefix = output_prefix %||% tools::file_path_sans_ext(basename(model))
            )
        },
        eplus_version = function(energyplus_exe) numeric_version("25.1.0"),
        ExpandObjects = function(model, output_dir, output_prefix, wait, echo, eplus, idd) {
            launch_stage(fail = FALSE, post_fn = function() {
                expidf <- normalizePath(file.path(output_dir, paste0(output_prefix, ".expidf")), mustWork = FALSE)
                writeLines("Version,25.1;", expidf)
                list(idf = file.path(output_dir, basename(model)), expidf = expidf,
                     basement = NA_character_, slab = NA_character_, experr = NA_character_)
            })
        },
        EnergyPlus = function(model, weather, output_dir, output_prefix, output_suffix,
                              wait, echo, annual, design_day, idd, eplus) {
            fail_this <- identical(output_prefix, "case_04")
            launch_stage(fail = fail_this, post_fn = function() {
                out_names <- get_eplus_output_name(output_prefix, output_suffix)
                out_names <- out_names[!names(out_names) %in% c("epmidf", "epmdet", "epxidf", "experr")]
                files <- lapply(out_names, function(x) NA_character_)
                if (!fail_this) {
                    f_bnd <- normalizePath(file.path(output_dir, paste0(output_prefix, ".bnd")), mustWork = FALSE)
                    writeLines("bnd data", f_bnd)
                    files$bnd <- f_bnd
                }
                c(list(idf = file.path(output_dir, basename(model)), epw = NULL), files)
            })
        },
        HVAC_Diagram = function(bnd, output_dir, output_prefix, wait, echo, eplus) {
            launch_stage(fail = FALSE, post_fn = function() {
                f_svg <- normalizePath(file.path(output_dir, paste0(output_prefix, ".svg")), mustWork = FALSE)
                writeLines("<svg/>", f_svg)
                list(bnd = bnd, svg = f_svg)
            })
        },
        poll = function(procs, ms) processx::poll(procs, ms = ms)
    )

    st <- list(
        jobs = data.table(
            index = seq_len(n_cases),
            model = normalizePath(idfs),
            output_dir = normalizePath(outs),
            weather = rep(list(NULL), n_cases),
            energyplus_exe = rep("/fake/EnergyPlus-25-1-0/energyplus", n_cases),
            design_day = rep(TRUE, n_cases),
            annual = rep(FALSE, n_cases),
            resources = rep(list(NULL), n_cases)
        ),
        options = list(num_parallel = 4L, echo = FALSE, expand_obj = TRUE, readvars = FALSE)
    )

    if (has_dev_fd) {
        gc()
        fd_before <- count_fds()
    }

    res_state <- run_sim_event_loop(st, adapter = real_proc_adapter)

    # 7 cases x 3 stages + 1 failed case x 2 stages = 23 real processx processes
    expect_equal(length(stage_procs), 23L)
    expect_equal(res_state$jobs$status, c(rep("completed", 3L), "failed", rep("completed", 4L)))
    expect_true(all(vapply(res_state$jobs$process, is.null, logical(1L))))

    if (has_dev_fd) {
        # Even while stage_procs keeps R references to all 23 finished processes (no gc()),
        # every poll connection must already be closed so /dev/fd stays flat.
        expect_equal(count_fds(), fd_before)
    }

    # 4. kill_all_sims() closes poll connections on real processx::process handles immediately
    if (has_dev_fd) {
        gc()
        fd_kill_before <- count_fds()
        p_sleep <- processx::process$new(
            r_bin, c("--vanilla", "-e", "Sys.sleep(30)"),
            cleanup = TRUE, cleanup_tree = TRUE,
            stdout = tempfile(), stderr = tempfile(),
            post_process = function() NULL
        )
        on.exit(if (p_sleep$is_alive()) p_sleep$kill_tree(), add = TRUE)
        expect_gt(count_fds(), fd_kill_before)

        st_kill <- list(
            jobs = data.table(
                index = 1L, model = "a.idf", weather = list(NULL),
                status = "running", process = list(p_sleep),
                exit_status = NA_integer_, stdout = vector("list", 1L), stderr = vector("list", 1L)
            ),
            pipelines = list(NULL),
            options = list(echo = FALSE)
        )
        res_kill <- kill_all_sims(st_kill)
        expect_equal(res_kill$jobs$status, "terminated")
        expect_true(is.null(res_kill$jobs$process[[1L]]))
        # Even with p_sleep still referenced locally (no gc()), its poll FD is closed
        expect_equal(count_fds(), fd_kill_before)
    }
})

# vim: set fdm=marker:
