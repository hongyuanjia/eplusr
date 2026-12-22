describe("run", {
    test_that("clean_wd()", {
        skip_on_cran()

        expect_true(file.create(f <- tempfile()))
        expect_true({
            clean_wd(f)
            file.exists(f)
        })
        unlink(f)

        expect_true(file.create(f <- tempfile(fileext = ".idf")))
        expect_silent({
            clean_wd(f)
            file.exists(f)
        })
        unlink(f)

        expect_true(file.create(f <- file.path(tempdir(), "in.idf")))
        expect_true({
            clean_wd(f)
            file.exists(f)
        })

        expect_true(file.create(fidf <- file.path(tempdir(), "test.idf")))
        expect_true(file.create(fcsv <- file.path(tempdir(), "test.csv")))
        expect_true({
            .clean_wd(fidf, "D", basename(fcsv))
            file.exists(fcsv)
        })
        unlink(c(fidf, fcsv))
    })

    test_that("path_eplus()", {
        skip_on_cran()

        expect_equal(basename(path_eplus(LATEST_EPLUS_VER, "a", "b")), "b")
        expect_error(basename(path_eplus(
            LATEST_EPLUS_VER,
            "a",
            "b",
            strict = TRUE
        )))

        expect_true(is.character(path_eplus_processor(
            LATEST_EPLUS_VER,
            "EPMacro",
            strict = TRUE
        )))
        expect_true(is.character(path_eplus_processor(
            LATEST_EPLUS_VER,
            "PreProcess",
            "GrndTempCalc",
            "Slab",
            strict = TRUE
        )))

        expect_true(is.character(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )))
        expect_true(is.character(path_eplus_example(
            LATEST_EPLUS_VER,
            "BasicFiles/Exercise1A.idf"
        )))

        expect_true(is.character(path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CA_San.Francisco.Intl.AP.724940_TMY3.ddy"
        )))

        expect_true(is.character(path_eplus_dataset(
            LATEST_EPLUS_VER,
            "Boilers.idf"
        )))
        expect_true(is.character(path_eplus_dataset(
            LATEST_EPLUS_VER,
            "FMUs/MoistAir.fmu"
        )))
    })

    test_that("copy_energyplus_idd()", {
        skip_on_cran()

        expect_silent(
            res <- copy_energyplus_idd(
                path_eplus(LATEST_EPLUS_VER, "energyplus"),
                tempdir()
            )
        )
        expect_true(file.exists(file.path(tempdir(), "Energy+.idd")))
        expect_true(attr(res, "copied"))

        expect_silent(res <- copy_energyplus_idd(NULL, tempdir(), res))
        expect_true(file.exists(file.path(tempdir(), "Energy+.idd")))
        expect_false(attr(res, "copied"))

        unlink(file.path(tempdir(), "Energy+.idd"))

        expect_silent(
            res <- copy_energyplus_idd(
                NULL,
                tempdir(),
                path_eplus(LATEST_EPLUS_VER, "Energy+.idd")
            )
        )
        expect_true(file.exists(file.path(tempdir(), "Energy+.idd")))
        unlink(file.path(tempdir(), "Energy+.idd"))
    })

    test_that("EPMacro()", {
        skip_on_cran()
        skip_if_not_integration()

        out_dir <- file.path(tempdir(), "EPMacro")
        if (!dir.exists(out_dir)) {
            dir.create(out_dir)
        }

        main <- file.path(out_dir, "macro.imf")
        part <- file.path(out_dir, "part.idf")
        write_lines(
            sprintf("##include part.idf\nVersion,%s;", LATEST_EPLUS_VER),
            main
        )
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
        expect_equal(
            names(res$run),
            c(
                "process",
                "exit_status",
                "stdout",
                "stderr",
                "start_time",
                "end_time"
            )
        )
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
        while (res$run$process$is_alive()) {
            Sys.sleep(0.1)
        }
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
        if (!dir.exists(out_dir)) {
            dir.create(out_dir)
        }

        path <- file.path(out_dir, "expandobj.idf")
        write_lines(
            sprintf(
                "Version, %s;
        HVACTemplate:Thermostat,
            All Zones,
            ,
            20,
            ,
            26;
        ",
                LATEST_EPLUS_VER
            ),
            path
        )

        res <- ExpandObjects(
            path,
            echo = FALSE,
            idd = path_eplus(LATEST_EPLUS_VER, "Energy+.idd")
        )
        expect_equal(names(res), c("file", "run"))
        expect_equal(
            names(res$file),
            c("idf", "expidf", "basement", "slab", "experr")
        )
        expect_true(file.exists(res$file$idf))
        expect_true(file.exists(res$file$expidf))
        expect_equal(res$file$basement, NA_character_)
        expect_equal(res$file$slab, NA_character_)
        expect_equal(res$file$experr, NA_character_)
        expect_equal(
            names(res$run),
            c(
                "process",
                "exit_status",
                "stdout",
                "stderr",
                "start_time",
                "end_time"
            )
        )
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
        while (res$run$process$is_alive()) {
            Sys.sleep(0.1)
        }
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
        if (!dir.exists(out_dir)) {
            dir.create(out_dir)
        }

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
        weather <- path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )

        res <- Basement(
            path,
            weather,
            echo = FALSE,
            eplus = LATEST_EPLUS_VER,
            idd = path_eplus(
                LATEST_EPLUS_VER,
                "PreProcess",
                "GrndTempCalc",
                "BasementGHT.idd"
            )
        )
        expect_equal(names(res), c("file", "run"))
        expect_equal(
            names(res$file),
            c("idf", "epw", "bsmt_idf", "bsmt_csv", "bsmt_out", "bsmt_audit")
        )
        expect_true(file.exists(res$file$idf))
        expect_true(file.exists(res$file$epw))
        expect_equal(basename(res$file$bsmt_idf), "basement_bsmt.idf")
        expect_equal(basename(res$file$bsmt_csv), "basement_bsmt.csv")
        expect_equal(basename(res$file$bsmt_out), "basement_bsmt.out")
        expect_equal(basename(res$file$bsmt_audit), "basement_bsmt.audit")
        expect_equal(
            names(res$run),
            c(
                "process",
                "exit_status",
                "stdout",
                "stderr",
                "start_time",
                "end_time"
            )
        )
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
        if (!dir.exists(out_dir)) {
            dir.create(out_dir)
        }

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
        weather <- path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )

        res <- Slab(
            path,
            weather,
            eplus = LATEST_EPLUS_VER,
            echo = FALSE,
            idd = path_eplus(
                LATEST_EPLUS_VER,
                "PreProcess",
                "GrndTempCalc",
                "SlabGHT.idd"
            )
        )
        expect_equal(names(res), c("file", "run"))
        expect_equal(
            names(res$file),
            c("idf", "epw", "slab_gtp", "slab_out", "slab_ger")
        )
        expect_true(file.exists(res$file$idf))
        expect_true(file.exists(res$file$epw))
        expect_equal(basename(res$file$slab_gtp), "slab_slab.gtp")
        expect_equal(basename(res$file$slab_out), "slab_slab.out")
        expect_equal(basename(res$file$slab_ger), "slab_slab.ger")
        expect_equal(
            names(res$run),
            c(
                "process",
                "exit_status",
                "stdout",
                "stderr",
                "start_time",
                "end_time"
            )
        )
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
        if (!dir.exists(out_dir)) {
            dir.create(out_dir)
        }

        path <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
        weather <- path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )

        res <- EnergyPlus(
            path,
            weather,
            out_dir,
            eplus = LATEST_EPLUS_VER,
            echo = FALSE
        )
        expect_equal(names(res), c("file", "run", "backend"))
        expect_identical(res$backend, "cli")
        expect_equal(length(res$file), 53L)
        expect_equal(
            sort(names(which(vapply(
                res$file,
                function(x) !anyNA(x),
                logical(1)
            )))),
            c(
                "audit",
                "bnd",
                "dxf",
                "eio",
                "end",
                "epw",
                "err",
                "eso",
                "idf",
                # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
                # a SQLite output
                "mdd",
                "mtd",
                "mtr",
                "rdd",
                "shd",
                "table"
            )
        )
        expect_equal(
            names(res$run),
            c(
                "process",
                "exit_status",
                "stdout",
                "stderr",
                "start_time",
                "end_time"
            )
        )
        expect_false(is.null(res$run$stdout))

        # can use legacy output name style
        res_legacy <- EnergyPlus(
            path,
            weather,
            out_dir,
            output_suffix = "L",
            eplus = LATEST_EPLUS_VER,
            echo = FALSE
        )
        files <- basename(unlist(res_legacy$file, FALSE, FALSE))
        files <- files[!is.na(files)]
        expect_equal(
            setdiff(
                names(tbl <- table(tools::file_path_sans_ext(files))),
                c(
                    "1ZoneUncontrolled",
                    "eplusout",
                    "eplustbl",
                    "sqlite",
                    "USA_CO_Golden-NREL.724666_TMY3"
                )
            ),
            character()
        )
        # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
        # a SQLite output
        expect_equal(sort(as.integer(tbl)), c(1L, 1L, 5L, 12L))

        # can run annual simulation with custom IDD
        expect_silent(
            EnergyPlus(
                path,
                weather,
                out_dir,
                annual = TRUE,
                eplus = LATEST_EPLUS_VER,
                echo = FALSE,
                idd = path_eplus(LATEST_EPLUS_VER, "Energy+.idd")
            )
        )

        unlink(out_dir, recursive = TRUE)
        unlink(path)
    })

    test_that("convertESOMTR()", {
        skip_on_cran()
        skip_if_not_integration()

        out_dir <- file.path(tempdir(), "convertESOMTR")
        if (!dir.exists(out_dir)) {
            dir.create(out_dir)
        }

        path <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
        weather <- path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )

        res <- EnergyPlus(
            path,
            weather,
            out_dir,
            eplus = LATEST_EPLUS_VER,
            echo = FALSE
        )

        eso <- convertESOMTR(
            res$file$eso,
            eplus = LATEST_EPLUS_VER,
            echo = FALSE,
            rules = path_eplus(
                LATEST_EPLUS_VER,
                "PostProcess",
                "convertESOMTRpgm",
                "convert.txt"
            )
        )
        expect_equal(names(eso), c("file", "run"))
        expect_equal(
            names(eso$file),
            c("eso", "mtr", "ipeso", "ipmtr", "iperr")
        )
        expect_true(file.exists(eso$file$eso))
        expect_true(file.exists(eso$file$ipeso))
        expect_true(is.na(eso$file$mtr))
        expect_true(is.na(eso$file$ipmtr))
        expect_true(is.na(eso$file$iperr))
        expect_equal(
            names(eso$run),
            c(
                "process",
                "exit_status",
                "stdout",
                "stderr",
                "start_time",
                "end_time"
            )
        )
        expect_false(is.null(eso$run$stdout))
        expect_true(is.null(eso$run$stderr))
        unlink(unlist(eso$file))

        mtr <- convertESOMTR(
            res$file$mtr,
            eplus = LATEST_EPLUS_VER,
            echo = FALSE
        )
        expect_equal(names(mtr), c("file", "run"))
        expect_equal(
            names(mtr$file),
            c("eso", "mtr", "ipeso", "ipmtr", "iperr")
        )
        expect_true(file.exists(mtr$file$mtr))
        expect_true(file.exists(mtr$file$ipmtr))
        expect_true(is.na(mtr$file$eso))
        expect_true(is.na(mtr$file$ipeso))
        expect_true(is.na(mtr$file$iperr))
        expect_equal(
            names(mtr$run),
            c(
                "process",
                "exit_status",
                "stdout",
                "stderr",
                "start_time",
                "end_time"
            )
        )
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
        if (!dir.exists(out_dir)) {
            dir.create(out_dir)
        }

        path <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
        weather <- path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )

        res <- EnergyPlus(
            path,
            weather,
            out_dir,
            eplus = LATEST_EPLUS_VER,
            echo = FALSE
        )

        eso <- ReadVarsESO(res$file$eso, eplus = LATEST_EPLUS_VER, echo = FALSE)
        expect_equal(names(eso), c("file", "run"))
        expect_equal(
            names(eso$file),
            c("eso", "mtr", "variable", "meter", "rvaudit")
        )
        expect_true(file.exists(eso$file$eso))
        expect_true(file.exists(eso$file$variable))
        expect_true(file.exists(eso$file$rvaudit))
        expect_true(is.na(eso$file$mtr))
        expect_true(is.na(eso$file$meter))
        expect_equal(
            names(eso$run),
            c(
                "process",
                "exit_status",
                "stdout",
                "stderr",
                "start_time",
                "end_time"
            )
        )
        expect_true(!is.na(eso$file$variable))
        expect_true(is.na(eso$file$meter))
        expect_true(!is.na(eso$file$rvaudit))
        unlink(unlist(eso$file))

        mtr <- ReadVarsESO(res$file$mtr, eplus = LATEST_EPLUS_VER, echo = FALSE)
        expect_equal(
            names(mtr$file),
            c("eso", "mtr", "variable", "meter", "rvaudit")
        )
        expect_true(file.exists(mtr$file$mtr))
        expect_true(file.exists(mtr$file$meter))
        expect_true(file.exists(mtr$file$rvaudit))
        expect_true(is.na(mtr$file$eso))
        expect_true(is.na(mtr$file$variable))
        expect_equal(
            names(mtr$run),
            c(
                "process",
                "exit_status",
                "stdout",
                "stderr",
                "start_time",
                "end_time"
            )
        )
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
        if (!dir.exists(out_dir)) {
            dir.create(out_dir)
        }

        model <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
        weather <- path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )

        res <- EnergyPlus(
            model,
            weather,
            out_dir,
            eplus = LATEST_EPLUS_VER,
            echo = FALSE
        )

        svg <- HVAC_Diagram(res$file$bnd, echo = FALSE)
        expect_equal(names(svg), c("file", "run"))
        expect_equal(names(svg$file), c("bnd", "svg"))
        expect_true(file.exists(svg$file$bnd))
        expect_true(file.exists(svg$file$bnd))
        expect_equal(
            names(svg$run),
            c(
                "process",
                "exit_status",
                "stdout",
                "stderr",
                "start_time",
                "end_time"
            )
        )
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
        if (!dir.exists(out_dir)) {
            dir.create(out_dir)
        }

        weather <- path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )

        # can run EPMacro
        path_imf <- copy_eplus_example(
            LATEST_EPLUS_VER,
            "AbsorptionChiller_Macro.imf"
        )
        path_resources <- c(
            copy_eplus_example(LATEST_EPLUS_VER, "HVAC3ZoneChillerSpec.imf"),
            copy_eplus_example(LATEST_EPLUS_VER, "HVAC3ZoneGeometry.imf"),
            copy_eplus_example(LATEST_EPLUS_VER, "HVAC3Zone-IntGains-Def.imf"),
            copy_eplus_example(LATEST_EPLUS_VER, "HVAC3ZoneMat-Const.imf")
        )
        res_imf <- energyplus(
            path_imf,
            weather,
            out_dir,
            echo = FALSE,
            resources = path_resources
        )
        expect_equal(
            names(res_imf),
            c(
                "version",
                "energyplus",
                "start_time",
                "end_time",
                "exit_status",
                "output_dir",
                "file",
                "run",
                "backend"
            )
        )
        expect_equal(as.character(res_imf$version), LATEST_EPLUS_VER)
        expect_equal(res_imf$energyplus, eplus_config(LATEST_EPLUS_VER)$dir)
        expect_s3_class(res_imf$start_time, "POSIXct")
        expect_s3_class(res_imf$end_time, "POSIXct")
        expect_equal(res_imf$output_dir, normalizePath(out_dir))
        expect_equal(length(res_imf$file), 59L)
        # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
        # a SQLite output
        expect_equal(
            {
                files <- unlist(res_imf$file)
                files <- files[!is.na(files)]
                length(files)
            },
            23L
        )
        expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
        expect_equal(
            sort(unname(files[names(files) != "epw"])),
            sort(c(
                list.files(out_dir, "AbsorptionChiller_Macro"),
                basename(path_resources)
            ))
        )
        expect_s3_class(res_imf$run, "data.table")
        expect_equal(
            names(res_imf$run),
            c(
                "program",
                "exit_status",
                "start_time",
                "end_time",
                "stdout",
                "stderr"
            )
        )
        expect_equal(
            res_imf$run$program,
            c(
                "EPMacro",
                "ExpandObjects",
                "Basement",
                "Slab",
                "EnergyPlus",
                "convertESOMTR",
                "ReadVarsESO_MTR",
                "ReadVarsESO_ESO",
                "HVAC_Diagram"
            )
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
        path_exp <- copy_eplus_example(
            LATEST_EPLUS_VER,
            "HVACTemplate-5ZoneFanCoil.idf"
        )
        res_exp <- energyplus(path_exp, weather, out_dir, echo = FALSE)
        expect_equal(length(res_exp$file), 59L)
        # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
        # a SQLite output
        expect_equal(
            {
                files <- unlist(res_exp$file)
                files <- files[!is.na(files)]
                length(files)
            },
            23L
        )
        expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
        expect_equal(
            sort(unname(files[names(files) != "epw"])),
            list.files(out_dir, "HVACTemplate-5ZoneFanCoil")
        )
        expect_equal(
            res_exp$run[program == "ExpandObjects", exit_status],
            list(0L)
        )
        expect_true(file.exists(file.path(out_dir, files["expidf"])))
        expect_true(is.na(files["experr"]))
        unlink(c(path_exp, out_dir), recursive = TRUE)

        # NOTE: There is a bug in the basement preprocessor in EnergyPlus from v9.4 to v22.1
        # Ref: https://github.com/NREL/EnergyPlus/pull/9356
        if (numeric_version(LATEST_EPLUS_VER) > "22.1") {
            # can run Basement
            path_base <- copy_eplus_example(
                LATEST_EPLUS_VER,
                "LgOffVAVusingBasement.idf"
            )
            expect_error(energyplus(path_base, NULL, out_dir, echo = FALSE))
            # modify the input in order to reduce the simulation time
            l <- read_lines(path_base)
            l[
                grepl("IYRS: Maximum number of yearly iterations", string),
                string := "1;"
            ]
            l[
                grepl("NMAT: Number of materials in this domain", string),
                string := "1,"
            ]
            l[
                grepl("CLEARANCE: Distance from outside of wall", string),
                string := "1,"
            ]
            l[
                grepl("BaseDepth: Depth of the basement wall", string),
                string := "0.5;"
            ]
            write_lines(l, path_base)
            res_base <- energyplus(
                path_base,
                weather,
                out_dir,
                design_day = TRUE,
                echo = FALSE
            )
            expect_equal(length(res_base$file), 59L)
            # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
            # a SQLite output
            expect_equal(
                {
                    files <- unlist(res_base$file)
                    files <- files[!is.na(files)]
                    length(files)
                },
                27L
            )
            expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
            expect_equal(
                sort(unname(files[names(files) != "epw"])),
                list.files(out_dir, "LgOffVAVusingBasement")
            )
            expect_equal(
                res_base$run[program == "Basement", exit_status],
                list(0L)
            )
            expect_true(file.exists(file.path(out_dir, files["expidf"])))
            expect_true(file.exists(file.path(out_dir, files["bsmt_idf"])))
            expect_true(file.exists(file.path(out_dir, files["bsmt_csv"])))
            expect_true(file.exists(file.path(out_dir, files["bsmt_out"])))
            expect_true(file.exists(file.path(out_dir, files["bsmt_audit"])))
            unlink(c(path_base, out_dir), recursive = TRUE)
        }

        # can run Slab
        path_slab <- copy_eplus_example(
            LATEST_EPLUS_VER,
            "5ZoneAirCooledWithSlab.idf"
        )
        expect_error(energyplus(path_slab, NULL, out_dir, echo = FALSE))
        # modify the input in order to reduce the simulation time
        l <- read_lines(path_slab)
        l[grepl("IYRS: Number of years to iterate", string), string := "1,"]
        l[grepl("ConvTol: Convergence Tolerance", string), string := "1;"]
        write_lines(l, path_slab)
        res_slab <- energyplus(path_slab, weather, out_dir, echo = FALSE)
        expect_equal(length(res_slab$file), 59L)
        # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
        # a SQLite output
        expect_equal(
            {
                files <- unlist(res_slab$file)
                files <- files[!is.na(files)]
                length(files)
            },
            26L
        )
        expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
        expect_equal(
            sort(unname(files[names(files) != "epw"])),
            list.files(out_dir, "5ZoneAirCooledWithSlab")
        )
        expect_equal(res_slab$run[program == "Slab", exit_status], list(0L))
        expect_true(file.exists(file.path(out_dir, files["slab_ger"])))
        expect_true(file.exists(file.path(out_dir, files["slab_gtp"])))
        expect_true(file.exists(file.path(out_dir, files["slab_out"])))
        unlink(c(path_slab, out_dir), recursive = TRUE)

        # can convert eso to IP
        path_ip <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
        res_ip <- energyplus(
            path_ip,
            weather,
            out_dir,
            eso_to_ip = TRUE,
            echo = FALSE
        )
        expect_equal(length(res_ip$file), 59L)
        # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
        # a SQLite output
        expect_equal(
            {
                files <- unlist(res_ip$file)
                files <- files[!is.na(files)]
                length(files)
            },
            25L
        )
        expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
        expect_equal(
            sort(unname(files[names(files) != "epw"])),
            list.files(out_dir, "1ZoneUncontrolled")
        )
        expect_equal(
            res_ip$run[program == "convertESOMTR", exit_status],
            list(0L)
        )
        expect_true(file.exists(file.path(out_dir, files["ipeso"])))
        expect_true(file.exists(file.path(out_dir, files["ipmtr"])))
        expect_true(is.na(files["iperr"]))
        unlink(out_dir, recursive = TRUE)
        res_ip2 <- energyplus(
            path_ip,
            weather,
            out_dir,
            eso_to_ip = TRUE,
            readvars = FALSE,
            echo = FALSE
        )
        expect_equal(length(res_ip2$file), 59L)
        # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
        # a SQLite output
        expect_equal(
            {
                files2 <- unlist(res_ip2$file)
                files2 <- files2[!is.na(files2)]
                length(files2)
            },
            22L
        )
        expect_equal(sum(!file.exists(file.path(out_dir, files2))), 0L)
        expect_true(file.exists(file.path(out_dir, files2["ipeso"])))
        expect_true(file.exists(file.path(out_dir, files2["ipmtr"])))
        expect_true(is.na(files2["iperr"]))
        unlink(out_dir, recursive = TRUE)

        # can run with EnergyPlus < 8.3
        options("eplusr.eplus_legacy" = TRUE)
        path_legacy <- copy_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )
        expect_error(energyplus(
            path_legacy,
            weather,
            out_dir,
            design_day = TRUE,
            echo = FALSE
        ))
        res_legacy <- energyplus(path_legacy, weather, out_dir, echo = FALSE)
        expect_equal(length(res_legacy$file), 59L)
        # NOTE: From EnergyPlus v22.1.0, Sqlite.err is only generated if there is
        # a SQLite output
        expect_equal(
            {
                files <- unlist(res_legacy$file)
                files <- files[!is.na(files)]
                length(files)
            },
            23L
        )
        expect_equal(sum(!file.exists(file.path(out_dir, files))), 0L)
        expect_equal(
            sort(unname(files[names(files) != "epw"])),
            list.files(out_dir, "1ZoneUncontrolled")
        )
        unlink(out_dir, recursive = TRUE)
        options("eplusr.eplus_legacy" = NULL)
        expect_error(energyplus(
            path_legacy,
            weather,
            out_dir,
            design_day = TRUE,
            annual = TRUE,
            echo = FALSE
        ))
        res_norm <- energyplus(path_legacy, weather, out_dir, echo = FALSE)
        expect_equal(res_legacy$file, res_norm$file)

        unlink(out_dir, recursive = TRUE)
    })

    test_that("run_idf()", {
        skip_on_cran()
        skip_if_not_integration()

        path_idf <- copy_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )
        path_epw <- path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )

        # can run ddy simulation
        expect_type(
            res <- run_idf(
                path_idf,
                NULL,
                output_dir = tempdir(),
                echo = FALSE
            ),
            "list"
        )
        # can specify EnergyPlus version
        expect_type(
            res <- run_idf(
                path_idf,
                NULL,
                output_dir = tempdir(),
                echo = FALSE,
                LATEST_EPLUS_VER
            ),
            "list"
        )
        expect_null(res$epw)
        # can stop if failed to find version
        expect_error(
            {
                f <- tempfile(fileext = ".idf")
                write_lines(read_lines(path_idf)[-91], f)
                run_idf(f, NULL, output_dir = tempdir(), echo = FALSE)
            },
            "Missing version field"
        )
        # can use input file directory
        expect_type(
            {
                f <- tempfile(fileext = ".idf")
                file.copy(path_idf, f, overwrite = TRUE)
                res <- run_idf(f, NULL, output_dir = NULL, echo = FALSE)
            },
            "list"
        )

        # can run simulation with weather
        expect_type(
            res <- run_idf(
                path_idf,
                path_epw,
                output_dir = tempdir(),
                echo = FALSE
            ),
            "list"
        )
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
        expect_s3_class(
            proc <- run_idf(
                path_idf,
                NULL,
                output_dir = tempdir(),
                wait = FALSE
            ),
            "r_process"
        )
        expect_type(
            {
                proc$wait()
                res <- proc$get_result()
            },
            "list"
        )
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

        path_idf <- copy_eplus_example(
            LATEST_EPLUS_VER,
            c("1ZoneUncontrolled.idf", "5Zone_Transformer.idf")
        )
        path_epw <- path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw"
        )

        # can stop if idf and epw does not have the same length
        expect_error(
            run_multi(path_idf, rep(path_epw, 3), NULL),
            "Must have same length"
        )
        # can stop if idf and eplus does not have the same length
        expect_error(
            run_multi(path_idf, NULL, NULL, eplus = rep(LATEST_EPLUS_VER, 3)),
            "Must have same length"
        )
        # can stop if idf and design does not have the same length
        expect_error(
            run_multi(path_idf, NULL, NULL, design_day = rep(FALSE, 3)),
            "Must have same length"
        )
        # can stop if idf and annual does not have the same length
        expect_error(
            run_multi(path_idf, NULL, NULL, annual = rep(FALSE, 3)),
            "Must have same length"
        )
        # can stop if both design and annual is TRUE
        expect_error(
            run_multi(path_idf, NULL, NULL, annual = TRUE, design_day = TRUE),
            "both design-day-only",
            class = "eplusr_error_both_ddy_annual"
        )
        # can stop if model does not exist
        expect_error(run_multi(tempfile(), NULL))
        # can stop if model does not contain version
        expect_error(
            {
                f <- tempfile(fileext = ".idf")
                write_lines(read_lines(path_idf[1])[-91], f)
                run_multi(f, NULL, output_dir = tempdir())
            },
            "Failed to determine the version of EnergyPlus",
            class = "eplusr_error_miss_idf_ver"
        )
        # can stop if target EnergyPlus is not found
        expect_error(
            run_multi(path_idf, NULL, NULL, eplus = 8.0),
            "Cannot locate EnergyPlus",
            class = "eplusr_error_locate_eplus"
        )
        # can stop if input idf contain duplications
        expect_error(
            run_multi(rep(path_idf, 2), NULL, NULL),
            class = "eplusr_error_duplicated_sim"
        )
        # can stop if idf and output directory does not have the same length
        expect_error(
            run_multi(path_idf, NULL, output_dir = tempdir()),
            "Must have same length"
        )
        # can stop if idf and output directory combines same job
        expect_error(
            run_multi(rep(path_idf[1], 2), NULL, rep(tempdir(), 2L)),
            "Duplication found"
        )

        expect_message(
            res <- run_multi(path_idf, NULL, file.path(tempdir(), c("a", "b"))),
            "FAILED"
        )
        expect_s3_class(res, "data.table")
        expect_equal(
            names(res),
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
        expect_identical(res$backend, rep("cli", 2L))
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

        expect_silent(
            res <- run_multi(
                path_idf,
                NULL,
                file.path(tempdir(), c("a", "b")),
                wait = FALSE
            )
        )
        expect_s3_class(res, "r_process")
        expect_equal(
            {
                res$wait()
                res$get_exit_status()
            },
            0L
        )
        expect_silent(res <- res$get_result())
        expect_s3_class(res, "data.table")
        expect_equal(
            names(res),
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
        expect_identical(res$backend, rep("cli", 2L))
        expect_equal(res$index, 1:2)
        expect_equal(res$status, rep("failed", 2))
        expect_equal(res$idf, normalizePath(path_idf, mustWork = FALSE))
        expect_equal(res$epw, rep(NA_character_, 2))
        expect_equal(res$version, rep(LATEST_EPLUS_VER, 2))
        expect_equal(res$exit_status > 0, rep(TRUE, 2))
        expect_s3_class(res$start_time, "POSIXct")
        expect_s3_class(res$end_time, "POSIXct")
        expect_equal(
            res$output_dir,
            normalizePath(file.path(tempdir(), c("a", "b")), mustWork = FALSE)
        )
        expect_equal(res$energyplus, rep(eplus_exe(LATEST_EPLUS_VER), 2L))
        checkmate::expect_list(res$stdout, "character")
    })

    test_that("run_sim_event_loop() drives all 8 EnergyPlus stages via adapter without callr::r_bg", {
        skip_on_cran()

        make_fake_proc <- function(
            exit_status = 0L,
            post_fn = NULL,
            stdout = NULL,
            stderr = NULL
        ) {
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
                        run = list(
                            stdout = stdout,
                            stderr = stderr,
                            end_time = current()
                        )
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
                calls[[length(calls) + 1L]] <<- list(
                    stage = stage,
                    args = list(...)
                )
            }

            launch <- function(
                stage,
                wait,
                exit_status = 0L,
                post_fn = NULL,
                stdout = NULL,
                stderr = NULL
            ) {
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
                proc <- make_fake_proc(
                    exit_status = exit_status,
                    post_fn = post_fn,
                    stdout = stdout,
                    stderr = stderr
                )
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
                pre_command = function(
                    model,
                    weather,
                    output_dir,
                    output_prefix,
                    echo,
                    eplus
                ) {
                    model <- normalizePath(model, mustWork = TRUE)
                    output_dir <- normalizePath(
                        output_dir %||% dirname(model),
                        mustWork = FALSE
                    )
                    if (!dir.exists(output_dir)) {
                        dir.create(
                            output_dir,
                            recursive = TRUE,
                            showWarnings = FALSE
                        )
                    }
                    if (output_dir != normalizePath(dirname(model))) {
                        file.copy(
                            model,
                            file.path(output_dir, basename(model)),
                            overwrite = TRUE
                        )
                    }
                    if (!is.null(weather)) {
                        weather <- normalizePath(weather, mustWork = TRUE)
                        if (output_dir != normalizePath(dirname(weather))) {
                            file.copy(
                                weather,
                                file.path(output_dir, basename(weather)),
                                overwrite = TRUE
                            )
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
                        output_prefix = output_prefix %||%
                            tools::file_path_sans_ext(basename(model))
                    )
                },
                eplus_version = function(energyplus_exe) {
                    numeric_version("25.1.0")
                },
                EPMacro = function(
                    model,
                    output_dir,
                    output_prefix,
                    wait,
                    echo,
                    eplus
                ) {
                    record(
                        "EPMacro",
                        model = model,
                        output_dir = output_dir,
                        output_prefix = output_prefix,
                        wait = wait
                    )
                    es <- config$epmacro_exit %||% 0L
                    launch(
                        "EPMacro",
                        wait = wait,
                        exit_status = es,
                        stdout = "epmacro ok",
                        post_fn = function() {
                            if (es != 0L && isTRUE(config$epmacro_no_out)) {
                                return(list(
                                    imf = file.path(
                                        output_dir,
                                        basename(model)
                                    ),
                                    epmidf = NA_character_,
                                    epmdet = NA_character_
                                ))
                            }
                            epmidf <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, ".epmidf")
                                ),
                                mustWork = FALSE
                            )
                            epmdet <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, ".epmdet")
                                ),
                                mustWork = FALSE
                            )
                            writeLines("Version,25.1;", epmidf)
                            writeLines("macro details", epmdet)
                            list(
                                imf = file.path(output_dir, basename(model)),
                                epmidf = epmidf,
                                epmdet = epmdet
                            )
                        }
                    )
                },
                ExpandObjects = function(
                    model,
                    output_dir,
                    output_prefix,
                    wait,
                    echo,
                    eplus,
                    idd
                ) {
                    record(
                        "ExpandObjects",
                        model = model,
                        output_dir = output_dir,
                        output_prefix = output_prefix,
                        wait = wait
                    )
                    launch(
                        "ExpandObjects",
                        wait = wait,
                        exit_status = 0L,
                        stdout = "expand ok",
                        post_fn = function() {
                            expidf <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, ".expidf")
                                ),
                                mustWork = FALSE
                            )
                            writeLines(
                                "Version,25.1;\nBuilding,Expanded;",
                                expidf
                            )
                            bsmt <- NA_character_
                            slab <- NA_character_
                            if (isTRUE(config$with_basement)) {
                                bsmt <- normalizePath(
                                    file.path(output_dir, "BasementGHTIn.idf"),
                                    mustWork = FALSE
                                )
                                writeLines("SimParameters,0.1,1;", bsmt)
                            }
                            if (isTRUE(config$with_slab)) {
                                slab <- normalizePath(
                                    file.path(output_dir, "GHTIn.idf"),
                                    mustWork = FALSE
                                )
                                writeLines("Materials,1;", slab)
                            }
                            list(
                                idf = file.path(output_dir, basename(model)),
                                expidf = expidf,
                                basement = bsmt,
                                slab = slab,
                                experr = NA_character_
                            )
                        }
                    )
                },
                Basement = function(
                    model,
                    weather,
                    output_dir,
                    output_prefix,
                    wait,
                    echo,
                    eplus
                ) {
                    record(
                        "Basement",
                        model = model,
                        weather = weather,
                        output_dir = output_dir,
                        output_prefix = output_prefix,
                        wait = wait
                    )
                    launch(
                        "Basement",
                        wait = wait,
                        exit_status = 0L,
                        stdout = "basement ok",
                        post_fn = function() {
                            f_idf <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, "_bsmt.idf")
                                ),
                                mustWork = FALSE
                            )
                            f_csv <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, "_bsmt.csv")
                                ),
                                mustWork = FALSE
                            )
                            f_out <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, "_bsmt.out")
                                ),
                                mustWork = FALSE
                            )
                            f_aud <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, "_bsmt.audit")
                                ),
                                mustWork = FALSE
                            )
                            writeLines("! BASEMENT_APPENDED", f_idf)
                            writeLines("month,temp", f_csv)
                            writeLines("bsmt out", f_out)
                            writeLines("bsmt audit", f_aud)
                            list(
                                idf = file.path(output_dir, basename(model)),
                                epw = file.path(output_dir, basename(weather)),
                                bsmt_idf = f_idf,
                                bsmt_csv = f_csv,
                                bsmt_out = f_out,
                                bsmt_audit = f_aud
                            )
                        }
                    )
                },
                Slab = function(
                    model,
                    weather,
                    output_dir,
                    output_prefix,
                    wait,
                    echo,
                    eplus
                ) {
                    record(
                        "Slab",
                        model = model,
                        weather = weather,
                        output_dir = output_dir,
                        output_prefix = output_prefix,
                        wait = wait
                    )
                    launch(
                        "Slab",
                        wait = wait,
                        exit_status = 0L,
                        stdout = "slab ok",
                        post_fn = function() {
                            f_gtp <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, "_slab.gtp")
                                ),
                                mustWork = FALSE
                            )
                            f_out <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, "_slab.out")
                                ),
                                mustWork = FALSE
                            )
                            f_ger <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, "_slab.ger")
                                ),
                                mustWork = FALSE
                            )
                            writeLines("! SLAB_APPENDED", f_gtp)
                            writeLines("slab out", f_out)
                            writeLines("slab ger", f_ger)
                            list(
                                idf = file.path(output_dir, basename(model)),
                                epw = file.path(output_dir, basename(weather)),
                                slab_gtp = f_gtp,
                                slab_out = f_out,
                                slab_ger = f_ger
                            )
                        }
                    )
                },
                EnergyPlus = function(
                    model,
                    weather,
                    output_dir,
                    output_prefix,
                    output_suffix,
                    wait,
                    echo,
                    annual,
                    design_day,
                    idd,
                    eplus
                ) {
                    record(
                        "EnergyPlus",
                        model = model,
                        weather = weather,
                        output_dir = output_dir,
                        output_prefix = output_prefix,
                        output_suffix = output_suffix,
                        wait = wait
                    )
                    eplus_seen_idf[[length(eplus_seen_idf) + 1L]] <<- readLines(
                        model,
                        warn = FALSE
                    )
                    es <- if (is.function(config$eplus_exit)) {
                        config$eplus_exit(output_prefix)
                    } else {
                        (config$eplus_exit %||% 0L)
                    }
                    launch(
                        "EnergyPlus",
                        wait = wait,
                        exit_status = es,
                        stdout = paste("eplus", output_prefix),
                        post_fn = function() {
                            out_names <- get_eplus_output_name(
                                output_prefix,
                                output_suffix
                            )
                            out_names <- out_names[
                                !names(out_names) %in%
                                    c("epmidf", "epmdet", "expidf", "experr")
                            ]
                            files <- lapply(out_names, function(x) {
                                NA_character_
                            })
                            f_err <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, ".err")
                                ),
                                mustWork = FALSE
                            )
                            writeLines(
                                "Program Version,EnergyPlus, Version 25.1.0-abcdef, YMD=2025.01.01 00:00",
                                f_err
                            )
                            files$err <- f_err
                            if (es == 0L) {
                                if (!isFALSE(config$with_eso)) {
                                    f_eso <- normalizePath(
                                        file.path(
                                            output_dir,
                                            paste0(output_prefix, ".eso")
                                        ),
                                        mustWork = FALSE
                                    )
                                    writeLines("eso data", f_eso)
                                    files$eso <- f_eso
                                }
                                if (!isFALSE(config$with_mtr)) {
                                    f_mtr <- normalizePath(
                                        file.path(
                                            output_dir,
                                            paste0(output_prefix, ".mtr")
                                        ),
                                        mustWork = FALSE
                                    )
                                    writeLines("mtr data", f_mtr)
                                    files$mtr <- f_mtr
                                }
                                if (!isFALSE(config$with_bnd)) {
                                    f_bnd <- normalizePath(
                                        file.path(
                                            output_dir,
                                            paste0(output_prefix, ".bnd")
                                        ),
                                        mustWork = FALSE
                                    )
                                    writeLines("bnd data", f_bnd)
                                    files$bnd <- f_bnd
                                }
                            }
                            c(
                                list(
                                    idf = file.path(
                                        output_dir,
                                        basename(model)
                                    ),
                                    epw = if (!is.null(weather)) {
                                        file.path(output_dir, basename(weather))
                                    } else {
                                        NULL
                                    }
                                ),
                                files
                            )
                        }
                    )
                },
                convertESOMTR = function(
                    eso,
                    output_dir,
                    output_prefix,
                    wait,
                    echo,
                    eplus
                ) {
                    record(
                        "convertESOMTR",
                        eso = eso,
                        output_dir = output_dir,
                        output_prefix = output_prefix,
                        wait = wait
                    )
                    launch(
                        "convertESOMTR",
                        wait = wait,
                        exit_status = 0L,
                        stdout = "convert ok",
                        post_fn = function() {
                            f_ipeso <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, ".ipeso")
                                ),
                                mustWork = FALSE
                            )
                            f_ipmtr <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, ".ipmtr")
                                ),
                                mustWork = FALSE
                            )
                            writeLines("ip eso", f_ipeso)
                            writeLines("ip mtr", f_ipmtr)
                            list(
                                eso = eso,
                                mtr = NA_character_,
                                ipeso = f_ipeso,
                                ipmtr = f_ipmtr,
                                iperr = NA_character_
                            )
                        }
                    )
                },
                ReadVarsESO = function(
                    eso,
                    output_dir,
                    output_prefix,
                    output_suffix,
                    wait,
                    echo,
                    eplus
                ) {
                    is_mtr <- identical(tools::file_ext(eso), "mtr")
                    record(
                        if (is_mtr) "ReadVarsESO_MTR" else "ReadVarsESO_ESO",
                        eso = eso,
                        output_dir = output_dir,
                        output_prefix = output_prefix,
                        wait = wait
                    )
                    launch(
                        "ReadVarsESO",
                        wait = wait,
                        exit_status = 0L,
                        stdout = if (is_mtr) "rv mtr" else "rv eso",
                        post_fn = function() {
                            out <- get_eplus_output_name(
                                output_prefix,
                                output_suffix
                            )
                            f_aud <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, ".rvaudit")
                                ),
                                mustWork = FALSE
                            )
                            if (is_mtr) {
                                f_csv <- normalizePath(
                                    file.path(output_dir, out$meter),
                                    mustWork = FALSE
                                )
                                writeLines("meter,csv", f_csv)
                                writeLines("MTR_AUDIT_LINE", f_aud)
                                list(
                                    eso = NA_character_,
                                    mtr = file.path(output_dir, basename(eso)),
                                    variable = NA_character_,
                                    meter = f_csv,
                                    rvaudit = f_aud
                                )
                            } else {
                                f_csv <- normalizePath(
                                    file.path(output_dir, out$variable),
                                    mustWork = FALSE
                                )
                                writeLines("var,csv", f_csv)
                                writeLines("ESO_AUDIT_LINE", f_aud)
                                list(
                                    eso = file.path(output_dir, basename(eso)),
                                    mtr = NA_character_,
                                    variable = f_csv,
                                    meter = NA_character_,
                                    rvaudit = f_aud
                                )
                            }
                        }
                    )
                },
                HVAC_Diagram = function(
                    bnd,
                    output_dir,
                    output_prefix,
                    wait,
                    echo,
                    eplus
                ) {
                    record(
                        "HVAC_Diagram",
                        bnd = bnd,
                        output_dir = output_dir,
                        output_prefix = output_prefix,
                        wait = wait
                    )
                    launch(
                        "HVAC_Diagram",
                        wait = wait,
                        exit_status = 0L,
                        stdout = "hvac ok",
                        post_fn = function() {
                            f_svg <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, ".svg")
                                ),
                                mustWork = FALSE
                            )
                            writeLines("<svg/>", f_svg)
                            list(bnd = bnd, svg = f_svg)
                        }
                    )
                },
                poll = function(procs, ms) {
                    poll_log[[length(poll_log) + 1L]] <<- list(
                        n = length(procs),
                        ms = ms
                    )
                    for (p in procs) {
                        p$alive <- FALSE
                    }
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
        fake_ep_exe <- normalizePath(
            file.path(fake_ep_dir, "energyplus"),
            mustWork = FALSE
        )

        imf_path <- file.path(root, "case_full.imf")
        epw_path <- file.path(root, "weather.epw")
        out_dir <- file.path(root, "out_full")
        dir.create(out_dir, recursive = TRUE)
        writeLines("Version,25.1;", imf_path)
        writeLines("LOCATION,Test;", epw_path)

        adapter <- make_fake_adapter(list(
            with_basement = TRUE,
            with_slab = TRUE
        ))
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
                num_parallel = 2L,
                echo = FALSE,
                epmacro = TRUE,
                expand_obj = TRUE,
                eso_to_ip = TRUE,
                readvars = TRUE
            )
        )

        res_state <- run_sim_event_loop(state, adapter = adapter)
        stages <- vapply(adapter$calls(), "[[", character(1L), "stage")
        expect_equal(
            stages,
            c(
                "EPMacro",
                "ExpandObjects",
                "Basement",
                "Slab",
                "EnergyPlus",
                "convertESOMTR",
                "ReadVarsESO_MTR",
                "ReadVarsESO_ESO",
                "HVAC_Diagram"
            )
        )
        expect_true(all(vapply(
            adapter$calls(),
            function(x) identical(x$args$wait, FALSE),
            logical(1L)
        )))

        # Basement and Slab outputs were appended to both expidf and EnergyPlus input IDF
        expect_true(any(grepl(
            "BASEMENT_APPENDED",
            adapter$eplus_seen_idf()[[1L]],
            fixed = TRUE
        )))
        expect_true(any(grepl(
            "SLAB_APPENDED",
            adapter$eplus_seen_idf()[[1L]],
            fixed = TRUE
        )))
        expidf_out <- file.path(out_dir, "case_full.expidf")
        expect_true(file.exists(expidf_out))
        expect_true(any(grepl(
            "BASEMENT_APPENDED",
            readLines(expidf_out),
            fixed = TRUE
        )))
        expect_true(any(grepl(
            "SLAB_APPENDED",
            readLines(expidf_out),
            fixed = TRUE
        )))

        # convertESOMTR received non-NULL output_prefix (typo cmd$outptu_prefix fixed)
        conv_call <- Filter(
            function(x) x$stage == "convertESOMTR",
            adapter$calls()
        )[[1L]]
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
        expect_equal(
            names(r1),
            c(
                "version",
                "energyplus",
                "start_time",
                "end_time",
                "exit_status",
                "output_dir",
                "file",
                "run",
                "backend"
            )
        )
        expect_equal(length(r1$file), 59L)
        expect_equal(
            r1$run$program,
            c(
                "EPMacro",
                "ExpandObjects",
                "Basement",
                "Slab",
                "EnergyPlus",
                "convertESOMTR",
                "ReadVarsESO_MTR",
                "ReadVarsESO_ESO",
                "HVAC_Diagram"
            )
        )
        expect_equal(unlist(r1$run$exit_status), rep(0L, 9L))
        expect_equal(res_state$jobs$status, "completed")
        expect_equal(res_state$jobs$exit_status, 0L)

        post <- post_process_sim_state(res_state)
        expect_equal(
            names(post),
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
        expect_equal(post$status, "completed")

        # 2. Minimal conditional path (.idf, no weather, expand_obj = FALSE, readvars = FALSE, no bnd)
        idf_path <- file.path(root, "case_min.idf")
        out_min <- file.path(root, "out_min")
        dir.create(out_min, recursive = TRUE)
        writeLines("Version,25.1;", idf_path)
        ad_min <- make_fake_adapter(list(
            with_eso = FALSE,
            with_mtr = FALSE,
            with_bnd = FALSE
        ))
        st_min <- list(
            jobs = data.table(
                index = 1L,
                model = normalizePath(idf_path),
                output_dir = normalizePath(out_min),
                weather = list(NULL),
                energyplus_exe = "/fake/EnergyPlus-25-1-0/energyplus",
                design_day = TRUE,
                annual = FALSE,
                resources = list(NULL)
            ),
            options = list(
                num_parallel = 1L,
                echo = FALSE,
                expand_obj = FALSE,
                readvars = FALSE
            )
        )
        res_min <- run_sim_event_loop(st_min, adapter = ad_min)
        expect_equal(
            vapply(ad_min$calls(), "[[", character(1L), "stage"),
            "EnergyPlus"
        )
        expect_equal(res_min$jobs$status, "completed")
        expect_equal(length(list.files(out_min, pattern = "^EPTEMP-")), 0L)

        # 3. Multi-slot refill per poll wakeup (6 jobs, num_parallel = 3 -> 2 poll waves of 3)
        idfs_6 <- file.path(root, sprintf("m_%d.idf", 1:6))
        outs_6 <- file.path(root, sprintf("out_%d", 1:6))
        for (k in 1:6) {
            writeLines("Version,25.1;", idfs_6[[k]])
            dir.create(outs_6[[k]], recursive = TRUE)
        }
        ad_6 <- make_fake_adapter(list(
            with_eso = FALSE,
            with_mtr = FALSE,
            with_bnd = FALSE
        ))
        st_6 <- list(
            jobs = data.table(
                index = 1:6,
                model = normalizePath(idfs_6),
                output_dir = normalizePath(outs_6),
                weather = rep(list(NULL), 6L),
                energyplus_exe = rep("/fake/EnergyPlus-25-1-0/energyplus", 6L),
                design_day = rep(TRUE, 6L),
                annual = rep(FALSE, 6L),
                resources = rep(list(NULL), 6L)
            ),
            options = list(
                num_parallel = 3L,
                echo = FALSE,
                expand_obj = FALSE,
                readvars = FALSE
            )
        )
        res_6 <- run_sim_event_loop(st_6, adapter = ad_6)
        expect_equal(res_6$jobs$status, rep("completed", 6L))
        expect_equal(vapply(ad_6$poll_log(), "[[", integer(1L), "n"), c(3L, 3L))
        expect_equal(
            vapply(ad_6$poll_log(), "[[", integer(1L), "ms"),
            c(100L, 100L)
        )

        # 4. Mid-pipeline failures (non-zero EnergyPlus exit & EPMacro fatal failure)
        ad_fail <- make_fake_adapter(list(
            with_eso = FALSE,
            with_mtr = FALSE,
            with_bnd = FALSE,
            eplus_exit = function(prefix) if (prefix == "m_2") 1L else 0L
        ))
        st_fail <- list(
            jobs = data.table(
                index = 1:2,
                model = normalizePath(idfs_6[1:2]),
                output_dir = normalizePath(outs_6[1:2]),
                weather = rep(list(NULL), 2L),
                energyplus_exe = rep("/fake/EnergyPlus-25-1-0/energyplus", 2L),
                design_day = rep(TRUE, 2L),
                annual = rep(FALSE, 2L),
                resources = rep(list(NULL), 2L)
            ),
            options = list(
                num_parallel = 2L,
                echo = FALSE,
                expand_obj = TRUE,
                readvars = FALSE
            )
        )
        res_fail <- run_sim_event_loop(st_fail, adapter = ad_fail)
        expect_equal(res_fail$jobs$status, c("completed", "failed"))
        expect_equal(res_fail$jobs$exit_status, c(0L, 1L))
        expect_equal(length(list.files(outs_6[[2L]], pattern = "^EPTEMP-")), 0L)

        ad_epm_fail <- make_fake_adapter(list(
            epmacro_exit = 2L,
            epmacro_no_out = TRUE
        ))
        st_epm_fail <- list(
            jobs = data.table(
                index = 1L,
                model = normalizePath(imf_path),
                output_dir = normalizePath(out_dir),
                weather = list(normalizePath(epw_path)),
                energyplus_exe = "/fake/EnergyPlus-25-1-0/energyplus",
                design_day = FALSE,
                annual = FALSE,
                resources = list(NULL)
            ),
            options = list(
                num_parallel = 1L,
                echo = FALSE,
                epmacro = TRUE,
                expand_obj = TRUE,
                readvars = FALSE
            )
        )
        res_epm_fail <- run_sim_event_loop(st_epm_fail, adapter = ad_epm_fail)
        expect_equal(res_epm_fail$jobs$status, "failed")
        expect_equal(res_epm_fail$jobs$exit_status, 2L)
        expect_equal(length(list.files(out_dir, pattern = "^EPTEMP-")), 0L)

        # 5. Mid-pipeline R error (Basement without weather) triggers kill_all_sims() & EPTEMP-* cleanup
        ad_err <- make_fake_adapter(list(with_basement = TRUE))
        st_err <- list(
            jobs = data.table(
                index = 1:2,
                model = normalizePath(idfs_6[1:2]),
                output_dir = normalizePath(outs_6[1:2]),
                weather = rep(list(NULL), 2L),
                energyplus_exe = rep("/fake/EnergyPlus-25-1-0/energyplus", 2L),
                design_day = rep(TRUE, 2L),
                annual = rep(FALSE, 2L),
                resources = rep(list(NULL), 2L)
            ),
            options = list(
                num_parallel = 2L,
                echo = FALSE,
                expand_obj = TRUE,
                readvars = FALSE
            )
        )
        expect_error(
            run_sim_event_loop(st_err, adapter = ad_err),
            "BasementGHTIn.idf"
        )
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
        r_bin <- file.path(
            R.home("bin"),
            if (is_windows()) "Rscript.exe" else "Rscript"
        )
        real_proc <- processx::process$new(
            r_bin,
            c("-e", "Sys.sleep(30)"),
            cleanup = TRUE,
            cleanup_tree = TRUE,
            stdout = tempfile(),
            stderr = tempfile()
        )
        on.exit(if (real_proc$is_alive()) real_proc$kill_tree(), add = TRUE)

        mock_killed_tree <- FALSE
        mock_proc <- list(
            is_alive = function() !mock_killed_tree,
            kill_tree = function() {
                mock_killed_tree <<- TRUE
                TRUE
            },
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
        expect_equal(
            res$jobs$status,
            c("terminated", "terminated", "cancelled")
        )
        expect_true(all(vapply(res$jobs$process, is.null, logical(1L))))

        # sim_proc_kill() handles named PID vectors and falls back to kill() on empty kill_tree()
        fallback_called <- FALSE
        empty_tree_proc <- list(
            is_alive = function() !fallback_called,
            kill_tree = function() stats::setNames(integer(), character()),
            kill = function() {
                fallback_called <<- TRUE
                TRUE
            }
        )
        expect_true(sim_proc_kill(empty_tree_proc))
        expect_true(fallback_called)

        named_pid_alive <- TRUE
        named_pid_kill <- FALSE
        named_pid_proc <- list(
            is_alive = function() named_pid_alive,
            kill_tree = function() {
                named_pid_alive <<- FALSE
                c(R = 12345L)
            },
            kill = function() {
                named_pid_kill <<- TRUE
                TRUE
            },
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
        expect_null(sim_proc_close_poll(list(get_poll_connection = function() {
            NULL
        })))
        expect_null(sim_proc_close_poll(list(get_poll_connection = function() {
            stop("no poll")
        })))

        rc <- rawConnection(raw())
        expect_true(isOpen(rc))
        expect_null(sim_proc_close_poll(list(get_poll_connection = function() {
            rc
        })))
        expect_false(tryCatch(isOpen(rc), error = function(e) FALSE))

        # 2. Real processx::process poll connection closes immediately without gc()
        has_dev_fd <- !is_windows() && dir.exists("/dev/fd")
        count_fds <- function() length(list.files("/dev/fd"))
        true_bin <- if (!is_windows() && nzchar(Sys.which("true"))) {
            Sys.which("true")
        } else {
            NULL
        }
        false_bin <- if (!is_windows() && nzchar(Sys.which("false"))) {
            Sys.which("false")
        } else {
            NULL
        }
        r_bin <- file.path(
            R.home("bin"),
            if (is_windows()) "Rscript.exe" else "Rscript"
        )

        spawn_fast_proc <- function(fail = FALSE, post_fn = NULL) {
            out_f <- tempfile()
            err_f <- tempfile()
            post_process <- function() {
                unlink(c(out_f, err_f))
                file_res <- if (is.function(post_fn)) post_fn() else NULL
                list(
                    file = file_res,
                    run = list(
                        stdout = NULL,
                        stderr = NULL,
                        end_time = current()
                    )
                )
            }
            if (!fail && !is.null(true_bin)) {
                cmd <- true_bin
                args <- character()
            } else if (fail && !is.null(false_bin)) {
                cmd <- false_bin
                args <- character()
            } else {
                cmd <- r_bin
                args <- c(
                    "--vanilla",
                    "-e",
                    if (fail) {
                        "quit(save = 'no', status = 1L)"
                    } else {
                        "quit(save = 'no', status = 0L)"
                    }
                )
            }
            processx::process$new(
                command = cmd,
                args = args,
                cleanup = TRUE,
                cleanup_tree = TRUE,
                stdout = out_f,
                stderr = err_f,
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

        n_cases <- 3L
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
            pre_command = function(
                model,
                weather,
                output_dir,
                output_prefix,
                echo,
                eplus
            ) {
                model <- normalizePath(model, mustWork = TRUE)
                output_dir <- normalizePath(
                    output_dir %||% dirname(model),
                    mustWork = FALSE
                )
                if (!dir.exists(output_dir)) {
                    dir.create(
                        output_dir,
                        recursive = TRUE,
                        showWarnings = FALSE
                    )
                }
                if (output_dir != normalizePath(dirname(model))) {
                    file.copy(
                        model,
                        file.path(output_dir, basename(model)),
                        overwrite = TRUE
                    )
                }
                list(
                    energyplus = eplus,
                    exectuable = eplus,
                    model = model,
                    weather = NULL,
                    idf = NULL,
                    epw = NULL,
                    output_dir = output_dir,
                    output_prefix = output_prefix %||%
                        tools::file_path_sans_ext(basename(model))
                )
            },
            eplus_version = function(energyplus_exe) numeric_version("25.1.0"),
            ExpandObjects = function(
                model,
                output_dir,
                output_prefix,
                wait,
                echo,
                eplus,
                idd
            ) {
                launch_stage(fail = FALSE, post_fn = function() {
                    expidf <- normalizePath(
                        file.path(output_dir, paste0(output_prefix, ".expidf")),
                        mustWork = FALSE
                    )
                    writeLines("Version,25.1;", expidf)
                    list(
                        idf = file.path(output_dir, basename(model)),
                        expidf = expidf,
                        basement = NA_character_,
                        slab = NA_character_,
                        experr = NA_character_
                    )
                })
            },
            EnergyPlus = function(
                model,
                weather,
                output_dir,
                output_prefix,
                output_suffix,
                wait,
                echo,
                annual,
                design_day,
                idd,
                eplus
            ) {
                fail_this <- identical(output_prefix, "case_02")
                launch_stage(fail = fail_this, post_fn = function() {
                    out_names <- get_eplus_output_name(
                        output_prefix,
                        output_suffix
                    )
                    out_names <- out_names[
                        !names(out_names) %in%
                            c("epmidf", "epmdet", "expidf", "experr")
                    ]
                    files <- lapply(out_names, function(x) NA_character_)
                    if (!fail_this) {
                        f_bnd <- normalizePath(
                            file.path(
                                output_dir,
                                paste0(output_prefix, ".bnd")
                            ),
                            mustWork = FALSE
                        )
                        writeLines("bnd data", f_bnd)
                        files$bnd <- f_bnd
                    }
                    c(
                        list(
                            idf = file.path(output_dir, basename(model)),
                            epw = NULL
                        ),
                        files
                    )
                })
            },
            HVAC_Diagram = function(
                bnd,
                output_dir,
                output_prefix,
                wait,
                echo,
                eplus
            ) {
                launch_stage(fail = FALSE, post_fn = function() {
                    f_svg <- normalizePath(
                        file.path(output_dir, paste0(output_prefix, ".svg")),
                        mustWork = FALSE
                    )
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
                energyplus_exe = rep(
                    "/fake/EnergyPlus-25-1-0/energyplus",
                    n_cases
                ),
                design_day = rep(TRUE, n_cases),
                annual = rep(FALSE, n_cases),
                resources = rep(list(NULL), n_cases)
            ),
            options = list(
                num_parallel = 2L,
                echo = FALSE,
                expand_obj = TRUE,
                readvars = FALSE
            )
        )

        if (has_dev_fd) {
            gc()
            fd_before <- count_fds()
        }

        res_state <- run_sim_event_loop(st, adapter = real_proc_adapter)

        # 2 cases x 3 stages + 1 failed case x 2 stages = 8 real processx processes
        expect_equal(length(stage_procs), 8L)
        expect_equal(
            res_state$jobs$status,
            c("completed", "failed", "completed")
        )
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
                r_bin,
                c("--vanilla", "-e", "Sys.sleep(30)"),
                cleanup = TRUE,
                cleanup_tree = TRUE,
                stdout = tempfile(),
                stderr = tempfile(),
                post_process = function() NULL
            )
            on.exit(if (p_sleep$is_alive()) p_sleep$kill_tree(), add = TRUE)
            expect_gt(count_fds(), fd_kill_before)

            st_kill <- list(
                jobs = data.table(
                    index = 1L,
                    model = "a.idf",
                    weather = list(NULL),
                    status = "running",
                    process = list(p_sleep),
                    exit_status = NA_integer_,
                    stdout = vector("list", 1L),
                    stderr = vector("list", 1L)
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
})

describe("run-api", {
    test_that("stock API execution adapters support background and run_idf workflows", {
        skip_on_cran()
        fixture <- testrun__api_fixture()
        on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
        process <- energyplus(
            fixture$model,
            fixture$weather,
            output_dir = file.path(fixture$directory, "background"),
            backend = "api",
            wait = FALSE,
            readvars = FALSE,
            echo = FALSE
        )
        on.exit(if (process$is_alive()) process$kill(), add = TRUE)
        # Instrumented worker startup can exceed the ordinary simulation deadline.
        process$wait(180000)
        expect_false(process$is_alive())
        expect_identical(process$get_result()$api$phase, "completed")
        single <- run_idf(
            fixture$model,
            fixture$weather,
            output_dir = file.path(fixture$directory, "run-idf"),
            backend = "api",
            expand_obj = FALSE,
            echo = FALSE
        )
        expect_identical(single$backend, "api")
        expect_identical(single$exit_status, 0L)
        low <- EnergyPlus(
            fixture$model,
            fixture$weather,
            output_dir = file.path(fixture$directory, "low-background"),
            backend = "api",
            wait = FALSE,
            echo = FALSE
        )
        on.exit(
            if (low$run$process$is_alive()) low$run$process$kill(),
            add = TRUE
        )
        low$run$process$wait(180000)
        expect_identical(
            low$run$process$get_result()$run$api$phase,
            "completed"
        )

        # Background API output profile gating and stale-SQL rejection
        bg_dir <- file.path(fixture$directory, "bg-profile")
        bg_job <- eplus_job(fixture$model, fixture$weather)
        bg_job$run(
            dir = bg_dir,
            backend = "api",
            wait = FALSE,
            echo = FALSE,
            output = "minimal"
        )
        while (bg_job$status()$alive) {
            Sys.sleep(0.1)
        }
        expect_true(bg_job$status()$successful)
        expect_gt(nrow(bg_job$report_data()), 0L)

        bg_job$run(
            dir = bg_dir,
            backend = "api",
            wait = FALSE,
            echo = FALSE,
            output = "csv"
        )
        while (bg_job$status()$alive) {
            Sys.sleep(0.1)
        }
        expect_true(bg_job$status()$successful)
        expect_true(file.exists(file.path(bg_dir, "model.sql")))
        expect_error(
            bg_job$report_data(),
            class = "eplusr_error_missing_output_file"
        )
    })

    test_that("stock API controls stop safely and independent parallel jobs retain identity", {
        skip_on_cran()
        fixture <- testrun__api_fixture()
        on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
        setup <- function(api, state) {
            api$runtime$callback_begin_zone_timestep_after_init_heat_balance(
                state,
                function(s) {
                    api$runtime$stop_simulation(s)
                }
            )
        }
        stopped <- energyplus(
            fixture$model,
            fixture$weather,
            output_dir = file.path(fixture$directory, "stop"),
            backend = setup,
            readvars = FALSE,
            echo = FALSE
        )
        expect_identical(
            stopped$api$phase,
            "stopped",
            info = jsonlite::toJSON(
                list(api = stopped$api, stderr = stopped$stderr),
                auto_unbox = TRUE,
                null = "null"
            )
        )
        expect_identical(stopped$api$stop_reason, "user_stop")
        expect_identical(stopped$api$native_exit_status, 0L)
        expect_false(stopped$exit_status == 0L)
        failed <- energyplus(
            fixture$model,
            fixture$weather,
            output_dir = file.path(fixture$directory, "error"),
            readvars = FALSE,
            echo = FALSE,
            backend = function(api, state) {
                api$runtime$callback_begin_zone_timestep_after_init_heat_balance(
                    state,
                    function(s) stop("controller failed")
                )
            }
        )
        expect_identical(
            failed$api$stop_reason,
            "callback_error",
            info = jsonlite::toJSON(
                list(api = failed$api, stderr = failed$stderr),
                auto_unbox = TRUE,
                null = "null"
            )
        )
        expect_match(failed$api$error$message, "controller failed")
        expect_identical(failed$api$state_phase, "closed")
    })

    test_that("stock API run_multi reports finalized controller stops", {
        skip_on_cran()
        fixture <- testrun__api_fixture()
        on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
        setup <- function(api, state) {
            api$runtime$callback_begin_zone_timestep_after_init_heat_balance(
                state,
                function(s) {
                    api$runtime$stop_simulation(s)
                }
            )
        }
        multiple <- run_multi(
            rep(fixture$model, 2L),
            fixture$weather,
            output_dir = file.path(fixture$directory, c("multi-a", "multi-b")),
            backend = setup,
            echo = FALSE
        )
        expect_true(all(multiple$status == "stopped"))
        expect_true(all(multiple$backend == "api"))
    })

    test_that("foreground API loop interruption reaps its actual native engine descendant", {
        skip_on_cran()
        skip_if_not_installed("ps")
        fixture <- testrun__api_fixture()
        marker <- tempfile()
        setup <- local({
            path <- marker
            function(api, state) {
                api$runtime$callback_begin_new_environment(
                    state,
                    function(state) {
                        writeLines(as.character(Sys.getpid()), path)
                        Sys.sleep(60)
                    }
                )
                writeLines("started", paste0(path, ".started"))
            }
        })
        handle <- NULL
        interruption <- structure(
            list(message = "test foreground interrupt", call = NULL),
            class = c("interrupt", "condition")
        )
        orig_handle <- handle_sim_events
        local_mocked_bindings(handle_sim_events = function(state) {
            if (!identical(state$pipelines[[1L]]$active_stage, "EnergyPlus")) {
                return(orig_handle(state))
            }
            testrun__api_started(
                function() file.exists(paste0(marker, ".started")),
                function() {
                    any(vapply(
                        state$jobs$process,
                        function(p) p$is_alive(),
                        logical(1L)
                    ))
                }
            )
            deadline <- Sys.time() + 30
            while (!file.exists(marker) && Sys.time() < deadline) {
                Sys.sleep(.1)
            }
            expect_true(file.exists(marker))
            handle <<- ps::ps_handle(as.integer(readLines(marker)))
            expect_true(ps::ps_is_running(handle))
            stop(interruption)
        })
        condition <- tryCatch(
            run_multi(
                fixture$model,
                fixture$weather,
                output_dir = file.path(
                    fixture$directory,
                    "foreground-interrupt"
                ),
                backend = setup,
                echo = FALSE
            ),
            interrupt = identity
        )
        expect_identical(condition, interruption)
        deadline <- Sys.time() + 10
        while (ps::ps_is_running(handle) && Sys.time() < deadline) {
            Sys.sleep(.1)
        }
        expect_false(ps::ps_is_running(handle))
    })

    test_that("raw background API process death automatically reaps its engine worker", {
        skip_on_cran()
        skip_if_not_installed("ps")
        fixture <- testrun__api_fixture()
        marker <- tempfile()
        setup <- local({
            path <- marker
            function(api, state) {
                api$runtime$callback_begin_new_environment(
                    state,
                    function(state) {
                        writeLines(as.character(Sys.getpid()), path)
                        Sys.sleep(60)
                    }
                )
                writeLines("started", paste0(path, ".started"))
            }
        })
        process <- energyplus(
            fixture$model,
            fixture$weather,
            output_dir = file.path(fixture$directory, "parent-death"),
            backend = setup,
            wait = FALSE,
            echo = FALSE,
            readvars = FALSE
        )
        on.exit(if (process$is_alive()) run__api_kill(process), add = TRUE)
        testrun__api_started(
            function() file.exists(paste0(marker, ".started")),
            function() process$is_alive()
        )
        deadline <- Sys.time() + 30
        while (!file.exists(marker) && Sys.time() < deadline) {
            Sys.sleep(.1)
        }
        expect_true(file.exists(marker))
        handle <- ps::ps_handle(as.integer(readLines(marker)))
        expect_true(ps::ps_is_running(handle))
        expect_true(process$kill())
        process$wait(1000)
        deadline <- Sys.time() + 10
        while (ps::ps_is_running(handle) && Sys.time() < deadline) {
            Sys.sleep(.1)
        }
        expect_false(ps::ps_is_running(handle))
    })

    # Every public execution entry exposes only the unified backend selector.
    test_that("public runners expose one backend selector without setup compatibility", {
        methods <- lapply(
            list(Idf, EplusJob, EplusGroupJob, ParametricJob),
            function(class) {
                class$public_methods$run
            }
        )
        for (runner in c(
            list(EnergyPlus, energyplus, run_idf, run_multi),
            methods
        )) {
            expect_false("api_setup" %in% names(formals(runner)))
            expect_identical(formals(runner)$backend, "cli")
        }
        expect_error(
            energyplus("unused.idf", NULL, api_setup = function(api, state) {
                NULL
            }),
            "unused argument"
        )
        expect_error(
            run_idf("unused.idf", NULL, "unused", api_setup = NULL),
            "unused argument"
        )
    })

    # Check both orchestration modes using actual workers, rather than mocked forwarding.
    test_that("function backends initialize once through low-level and standalone runners", {
        skip_on_cran()
        fixture <- testrun__api_fixture()
        on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
        for (runner in c("EnergyPlus", "energyplus", "run_idf")) {
            for (wait in c(TRUE, FALSE)) {
                directory <- file.path(
                    fixture$directory,
                    paste(
                        match(runner, c("EnergyPlus", "energyplus", "run_idf")),
                        wait,
                        sep = "-"
                    )
                )
                marker <- paste0(directory, ".initialized")
                setup <- local({
                    file <- marker
                    # A non-NULL return is ignored; initialization still runs once before simulation.
                    function(api, state) {
                        write(as.character(Sys.getpid()), file, append = TRUE)
                        "ignored initialization result"
                    }
                })
                args <- list(
                    model = fixture$model,
                    weather = fixture$weather,
                    output_dir = directory,
                    backend = setup,
                    wait = wait,
                    echo = FALSE
                )
                if (runner == "energyplus") {
                    args$readvars <- FALSE
                }
                result <- do.call(get(runner), args)
                if (!wait) {
                    process <- if (runner == "EnergyPlus") {
                        result$run$process
                    } else {
                        result
                    }
                    on.exit(
                        if (process$is_alive()) run__api_kill(process),
                        add = TRUE
                    )
                    process$wait(180000)
                    expect_false(process$is_alive())
                    result <- process$get_result()
                }
                metadata <- if (runner == "EnergyPlus") {
                    result$run$api
                } else {
                    result$api
                }
                expect_identical(
                    metadata$phase,
                    "completed",
                    info = jsonlite::toJSON(
                        metadata,
                        auto_unbox = TRUE,
                        null = "null"
                    )
                )
                expect_length(readLines(marker), 1L)
                expect_identical(as.integer(readLines(marker)), metadata$pid)
                expect_false(identical(metadata$pid, Sys.getpid()))
                expect_identical(result$backend, "api")
            }
        }
    })

    # Stock CLI results expose the same engine identity without native API metadata.
    test_that("standalone CLI results retain a string backend identity", {
        skip_on_cran()
        fixture <- testrun__api_fixture()
        on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
        for (runner in c("EnergyPlus", "energyplus", "run_idf")) {
            directory <- file.path(
                fixture$directory,
                paste0(
                    "cli-",
                    match(runner, c("EnergyPlus", "energyplus", "run_idf"))
                )
            )
            args <- list(
                model = fixture$model,
                weather = fixture$weather,
                output_dir = directory,
                backend = "cli",
                echo = FALSE
            )
            if (runner == "energyplus") {
                args$readvars <- FALSE
            }
            result <- do.call(get(runner), args)
            expect_identical(result$backend, "cli")
            expect_null(result$api)
        }
    })

    # 9.4 exposes its four groups inside the same public worker backend used by later releases.
    test_that("stock 9.4 workers contain one state and preserve functional and feedback calls", {
        skip_on_cran()
        skip_if_not(identical(Sys.getenv("_EPLUSR_TEST_API_VERSION_"), "9.4"))
        fixture <- testapi__controlled_fixture()
        on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
        marker <- file.path(fixture$directory, "legacy94.rds")
        # Keep native objects in the worker and publish only plain measurements and capability errors.
        setup <- function(api, state) {
            psych <- api$functional$psychrometrics(state)
            water <- api$functional$glycol(state, "WATER")
            steam <- api$functional$refrigerant(state, "STEAM")
            evidence <- list(
                info = api$info(),
                methods = api$methods(),
                heat_capacity = psych$specific_heat(state, 0),
                water_capacity = water$specific_heat(state, 20),
                steam_pressure = steam$saturation_pressure(state, 100),
                second_state = tryCatch(
                    api$state_manager$new_state(),
                    error = conditionMessage
                ),
                reset = tryCatch(
                    api$state_manager$reset_state(state),
                    error = conditionMessage
                ),
                second_api = tryCatch(
                    eplusr::eplus_api("9.4"),
                    error = conditionMessage
                ),
                version = api$functional$ep_version()
            )
            water$delete(state)
            steam$delete(state)
            api$exchange$request_variable(
                state,
                "Zone Mean Air Temperature",
                "ZONE ONE"
            )
            # Feedback remains on the owning R thread and runs only after real exchange readiness.
            api$runtime$callback_begin_system_timestep_before_predictor(
                state,
                function(s) {
                    if (
                        !api$exchange$api_data_fully_ready(s) ||
                            api$exchange$warmup_flag(s)
                    ) {
                        return()
                    }
                    temperature <- api$exchange$get_variable_handle(
                        s,
                        "Zone Mean Air Temperature",
                        "ZONE ONE"
                    )
                    schedule <- api$exchange$get_actuator_handle(
                        s,
                        "Schedule:Constant",
                        "Schedule Value",
                        "Session Heating"
                    )
                    evidence$temperature <- api$exchange$get_variable_value(
                        s,
                        temperature
                    )
                    api$exchange$set_actuator_value(s, schedule, 22)
                    evidence$control <- api$exchange$get_actuator_value(
                        s,
                        schedule
                    )
                    saveRDS(evidence, marker)
                    api$runtime$stop_simulation(s)
                }
            )
        }
        result <- energyplus(
            fixture$model,
            fixture$weather,
            eplus = "9.4",
            backend = setup,
            output_dir = file.path(fixture$directory, "feedback"),
            readvars = FALSE,
            echo = FALSE
        )
        expect_identical(
            result$api$stop_reason,
            "user_stop",
            info = result$api$error$message
        )
        expect_true(file.exists(marker))
        if (!file.exists(marker)) {
            return()
        }
        evidence <- readRDS(marker)
        expect_match(evidence$version, "9.4.0", fixed = TRUE)
        expect_equal(evidence$heat_capacity, 1004.8585895, tolerance = 1e-9)
        expect_gt(evidence$water_capacity, 4100)
        expect_lt(evidence$water_capacity, 4300)
        expect_gt(evidence$steam_pressure, 90000)
        expect_lt(evidence$steam_pressure, 110000)
        expect_match(evidence$second_state, "one state lifetime")
        expect_match(evidence$reset, "9[.]4.*reset|reset.*9[.]4")
        expect_match(evidence$second_api, "fresh worker")
        expect_true(is.finite(evidence$temperature))
        expect_equal(evidence$control, 22)
        expect_false(identical(evidence$info$pid, Sys.getpid()))
    })

    # Global functional error callbacks must remain valid through disposal and vanish with their worker.
    test_that("stock 9.4 callback failures retire their worker without poisoning the caller", {
        skip_on_cran()
        skip_if_not(identical(Sys.getenv("_EPLUSR_TEST_API_VERSION_"), "9.4"))
        fixture <- testrun__api_fixture()
        on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
        # A functional callback runs before the simulation, through the shared managed callback boundary.
        setup <- function(api, state) {
            api$functional$callback_error(state, function(level, message) {
                stop("legacy functional callback failure")
            })
            water <- api$functional$glycol(state, "WATER")
            water$specific_heat(state, -1000)
        }
        failed <- energyplus(
            fixture$model,
            fixture$weather,
            eplus = "9.4",
            backend = setup,
            output_dir = file.path(fixture$directory, "failure"),
            readvars = FALSE,
            echo = FALSE
        )
        expect_identical(failed$api$phase, "failed")
        expect_match(
            failed$api$error$message,
            "legacy functional callback failure"
        )
        # The next call starts a distinct process instead of reusing global callback storage.
        completed <- energyplus(
            fixture$model,
            fixture$weather,
            eplus = "9.4",
            backend = "api",
            output_dir = file.path(fixture$directory, "following"),
            readvars = FALSE,
            echo = FALSE
        )
        expect_identical(
            completed$api$phase,
            "completed",
            info = completed$api$error$message
        )
        expect_false(identical(failed$api$pid, completed$api$pid))
    })

    # Stock 9.4 calls exit() for helper flags and malformed arguments even in library mode.
    test_that("stock 9.4 CLI exits are contained by the public worker backend", {
        skip_on_cran()
        skip_if_not(identical(Sys.getenv("_EPLUSR_TEST_API_VERSION_"), "9.4"))
        fixture <- testrun__api_fixture()
        on.exit(unlink(fixture$directory, recursive = TRUE), add = TRUE)
        for (flag in c("--help", "--eplusr-invalid-argument")) {
            # Deliberately exercise ProcessArgs in the disposable worker, where native exit cannot kill the caller.
            setup <- function(api, state) {
                api$runtime$run_energyplus(state, c(flag, fixture$model))
            }
            failed <- energyplus(
                fixture$model,
                fixture$weather,
                eplus = "9.4",
                backend = setup,
                output_dir = file.path(fixture$directory, gsub("-", "", flag)),
                readvars = FALSE,
                echo = FALSE
            )
            expect_identical(failed$api$phase, "failed")
            expect_identical(failed$api$stop_reason, "worker_error")
            expect_false(identical(failed$exit_status, 0L))
        }
        completed <- energyplus(
            fixture$model,
            fixture$weather,
            eplus = "9.4",
            backend = "api",
            output_dir = file.path(fixture$directory, "after-cli-exits"),
            readvars = FALSE,
            echo = FALSE
        )
        expect_identical(
            completed$api$phase,
            "completed",
            info = completed$api$error$message
        )
    })
})

test_that("output profiles protect pre-existing files, symlinks, resources, sizing outputs, and parse errors", {
    skip_on_cran()
    expect_error(
        run_idf("unused.idf", NULL, tempdir(), output = "bogus"),
        class = "eplusr_error_invalid_output_profile"
    )
    expect_error(
        run_multi("unused.idf", NULL, tempdir(), output = "bogus"),
        class = "eplusr_error_invalid_output_profile"
    )
    expect_error(
        energyplus("unused.idf", NULL, tempdir(), output = "bogus"),
        class = "eplusr_error_invalid_output_profile"
    )
    expect_error(
        energyplus("unused.idf", NULL, tempdir(), output = character()),
        class = "eplusr_error_invalid_output_profile"
    )
    expect_error(
        energyplus("unused.idf", NULL, tempdir(), output = ""),
        class = "eplusr_error_invalid_output_profile"
    )
    expect_error(
        energyplus("unused.idf", NULL, tempdir(), output = c("minimal", "eio")),
        class = "eplusr_error_invalid_output_profile"
    )

    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-out-profile-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    src_1z <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")

    # 1. Pre-existing user files (including symlinks) are never deleted or modified
    dir_pre <- file.path(root, "preexisting")
    dir.create(dir_pre)
    model_pre <- file.path(dir_pre, "model.idf")
    file.copy(src_1z, model_pre)
    writeLines("keep bsmt", file.path(dir_pre, "model_bsmt.idf"))
    writeLines("keep csv", file.path(dir_pre, "model.csv"))
    outside_target <- file.path(root, "outside.txt")
    writeLines("keep outside", outside_target)
    has_symlink <- !is_windows() &&
        isTRUE(suppressWarnings(file.symlink(
            outside_target,
            file.path(dir_pre, "model.json")
        )))

    res_pre <- energyplus(
        model_pre,
        NULL,
        output_dir = dir_pre,
        design_day = TRUE,
        echo = FALSE,
        output = "bare"
    )
    expect_identical(res_pre$exit_status, 0L)
    expect_identical(
        readLines(file.path(dir_pre, "model_bsmt.idf")),
        "keep bsmt"
    )
    expect_identical(readLines(file.path(dir_pre, "model.csv")), "keep csv")
    if (has_symlink) {
        expect_true(file.exists(file.path(dir_pre, "model.json")))
        expect_identical(readLines(outside_target), "keep outside")
    }
    expect_true(all(c("model.sql", "model.err") %in% list.files(dir_pre)))
    expect_false(file.exists(file.path(dir_pre, "model.eio")))
    expect_false(file.exists(file.path(dir_pre, "model.rdd")))

    # 1b. Legacy suffix "bare" run must not wipe pre-existing legacy/preprocessor files
    dir_leg <- file.path(root, "preexisting_legacy")
    dir.create(dir_leg)
    model_leg <- file.path(dir_leg, "model.idf")
    file.copy(src_1z, model_leg)
    keep_leg <- c(
        "epluspsz.csv",
        "eplusspsz.csv",
        "in.idf",
        "MonthlyResults.csv"
    )
    for (f in keep_leg) {
        writeLines(paste("keep", f), file.path(dir_leg, f))
    }

    res_leg <- energyplus(
        model_leg,
        NULL,
        output_dir = dir_leg,
        output_suffix = "L",
        design_day = TRUE,
        echo = FALSE,
        output = "bare"
    )
    expect_identical(res_leg$exit_status, 0L)
    for (f in keep_leg) {
        expect_identical(readLines(file.path(dir_leg, f)), paste("keep", f))
    }
    expect_true(all(c("eplusout.sql", "eplusout.err") %in% list.files(dir_leg)))

    # 2. Glob-like filename case[1].idf must not delete pre-existing case1.dxf
    check_glob_case <- function(ver, tag) {
        d <- file.path(root, tag)
        dir.create(d)
        m <- file.path(d, "case[1].idf")
        file.copy(path_eplus_example(ver, "1ZoneUncontrolled.idf"), m)
        writeLines("keep dxf", file.path(d, "case1.dxf"))
        r <- energyplus(
            m,
            NULL,
            output_dir = d,
            design_day = TRUE,
            echo = FALSE,
            eplus = ver,
            output = "bare"
        )
        expect_identical(r$exit_status, 0L)
        expect_identical(readLines(file.path(d, "case1.dxf")), "keep dxf")
        expect_false(file.exists(file.path(d, "case[1].dxf")))
        expect_true(all(c("case[1].sql", "case[1].err") %in% list.files(d)))
    }
    check_glob_case(LATEST_EPLUS_VER, "glob_latest")
    if (is_avail_eplus("9.3.0")) {
        check_glob_case("9.3.0", "glob_93")
    }

    # 3. External resource protection: non-requested CSV is not moved, conflicting requested CSV aborts
    res_src_dir <- file.path(root, "res_src")
    dir.create(res_src_dir)
    res_csv <- file.path(res_src_dir, "model.csv")
    writeLines("99,99,99", res_csv)

    dir_meter <- file.path(root, "res_meter")
    dir.create(dir_meter)
    model_meter <- file.path(dir_meter, "model.idf")
    file.copy(src_1z, model_meter)
    res_meter <- energyplus(
        model_meter,
        NULL,
        output_dir = dir_meter,
        design_day = TRUE,
        echo = FALSE,
        resources = res_csv,
        output = "meter"
    )
    expect_identical(res_meter$exit_status, 0L)
    expect_identical(readLines(file.path(dir_meter, "model.csv")), "99,99,99")
    expect_true(file.exists(file.path(dir_meter, "modelMeter.csv")))
    expect_identical(res_meter$file$meter, "modelMeter.csv")
    expect_identical(res_meter$file$variable, NA_character_)

    dir_collide <- file.path(root, "res_collide")
    dir.create(dir_collide)
    model_collide <- file.path(dir_collide, "model.idf")
    file.copy(src_1z, model_collide)
    expect_error(
        energyplus(
            model_collide,
            NULL,
            output_dir = dir_collide,
            design_day = TRUE,
            echo = FALSE,
            resources = res_csv,
            output = "variable"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(file.path(dir_collide, "model.csv")), "99,99,99")

    # 3b. Mixed local (already in output_dir) + external resources keep local paths protected
    ext_extra <- file.path(res_src_dir, "extra.csv")
    writeLines("1,2,3", ext_extra)

    dir_mix <- file.path(root, "res_mixed")
    dir.create(dir_mix)
    model_mix <- file.path(dir_mix, "model.idf")
    file.copy(src_1z, model_mix)
    local_csv <- file.path(dir_mix, "model.csv")
    writeLines("keep local", local_csv)

    expect_error(
        energyplus(
            model_mix,
            NULL,
            output_dir = dir_mix,
            design_day = TRUE,
            echo = FALSE,
            resources = c(local_csv, ext_extra),
            output = "variable"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(local_csv), "keep local")

    res_mix_ok <- energyplus(
        model_mix,
        NULL,
        output_dir = dir_mix,
        design_day = TRUE,
        echo = FALSE,
        resources = c(local_csv, ext_extra),
        output = "meter"
    )
    expect_identical(res_mix_ok$exit_status, 0L)
    expect_identical(readLines(local_csv), "keep local")
    expect_identical(
        sort(res_mix_ok$file$resource),
        c("extra.csv", "model.csv")
    )

    # 3c. Schedule:File absolute dependency inside output_dir is protected with copy_external = FALSE
    dir_extdep <- file.path(root, "extdep_nocopy")
    dir.create(dir_extdep)
    sched_csv <- file.path(dir_extdep, "model.csv")
    writeLines(c("Hour,Val", rep("1", 8760L)), sched_csv)
    idf_dep <- read_idf(src_1z)
    idf_dep$add(
        Schedule_File = list(
            Name = "ExtSched",
            File_Name = sched_csv,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    model_dep <- file.path(root, "model.idf")
    idf_dep$save(model_dep, overwrite = TRUE, copy_external = FALSE)
    job_dep <- eplus_job(model_dep, NULL)
    expect_error(
        job_dep$run(
            dir = dir_extdep,
            copy_external = FALSE,
            echo = FALSE,
            output = "variable"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(sched_csv, n = 1L), "Hour,Val")

    # 4. mtr stays separate from meter, and default + readvars = FALSE tracks eso/mtr
    dir_mtr <- file.path(root, "cust_mtr")
    dir.create(dir_mtr)
    model_mtr <- file.path(dir_mtr, "model.idf")
    file.copy(src_1z, model_mtr)
    res_mtr <- energyplus(
        model_mtr,
        NULL,
        output_dir = dir_mtr,
        design_day = TRUE,
        echo = FALSE,
        output = c("mtr", "err")
    )
    expect_identical(
        sort(list.files(dir_mtr)),
        sort(c("model.idf", "model.mtr", "model.err"))
    )
    expect_identical(res_mtr$file$mtr, "model.mtr")
    expect_identical(res_mtr$file$meter, NA_character_)

    dir_norv <- file.path(root, "def_norv")
    dir.create(dir_norv)
    model_norv <- file.path(dir_norv, "model.idf")
    file.copy(src_1z, model_norv)
    res_norv <- energyplus(
        model_norv,
        NULL,
        output_dir = dir_norv,
        design_day = TRUE,
        readvars = FALSE,
        eso_to_ip = FALSE,
        echo = FALSE,
        output = "default"
    )
    expect_identical(res_norv$file$eso, "model.eso")
    expect_identical(res_norv$file$mtr, "model.mtr")

    # 4b. eso_to_ip = TRUE with single-stream ReadVarsESO skip retains requested ipmtr/ipeso
    dir_ip_var <- file.path(root, "ip_var_only")
    dir.create(dir_ip_var)
    model_ip_var <- file.path(dir_ip_var, "model.idf")
    file.copy(src_1z, model_ip_var)
    res_ip_var <- energyplus(
        model_ip_var,
        NULL,
        output_dir = dir_ip_var,
        design_day = TRUE,
        eso_to_ip = TRUE,
        echo = FALSE,
        output = c("variable", "ipmtr", "mtr")
    )
    expect_identical(res_ip_var$exit_status, 0L)
    expect_identical(res_ip_var$file$variable, "model.csv")
    expect_identical(res_ip_var$file$ipmtr, "model.ipmtr")
    expect_identical(res_ip_var$file$mtr, "model.mtr")
    expect_identical(res_ip_var$file$meter, NA_character_)

    dir_ip_mtr <- file.path(root, "ip_mtr_only")
    dir.create(dir_ip_mtr)
    model_ip_mtr <- file.path(dir_ip_mtr, "model.idf")
    file.copy(src_1z, model_ip_mtr)
    res_ip_mtr <- energyplus(
        model_ip_mtr,
        NULL,
        output_dir = dir_ip_mtr,
        design_day = TRUE,
        eso_to_ip = TRUE,
        echo = FALSE,
        output = c("meter", "ipeso", "eso")
    )
    expect_identical(res_ip_mtr$exit_status, 0L)
    expect_identical(res_ip_mtr$file$meter, "modelMeter.csv")
    expect_identical(res_ip_mtr$file$ipeso, "model.ipeso")
    expect_identical(res_ip_mtr$file$eso, "model.eso")
    expect_identical(res_ip_mtr$file$variable, NA_character_)

    # 5. Real space_sizing and plant_sizing outputs are retained and inventoried
    sz_example <- path_eplus_example(
        LATEST_EPLUS_VER,
        "5ZoneAirCooledWithSpaceHeatBalance.idf"
    )
    if (file.exists(sz_example)) {
        dir_sz <- file.path(root, "sizing")
        dir.create(dir_sz)
        model_sz <- file.path(dir_sz, "size.idf")
        file.copy(sz_example, model_sz)
        res_sz <- energyplus(
            model_sz,
            NULL,
            output_dir = dir_sz,
            design_day = TRUE,
            echo = FALSE,
            output = c("space_sizing", "plant_sizing", "err")
        )
        expect_identical(res_sz$exit_status, 0L)
        expect_identical(
            sort(list.files(dir_sz)),
            sort(c("size.idf", "size.err", "sizeSpsz.csv", "sizePsz.csv"))
        )
        expect_identical(res_sz$file$spsz, "sizeSpsz.csv")
        expect_identical(res_sz$file$psz, "sizePsz.csv")
    }

    # 6. Non-default profile aborts clearly when simulation IDF fails to parse
    dir_bad <- file.path(root, "parse_fail")
    dir.create(dir_bad)
    model_bad <- file.path(dir_bad, "two_per_line.idf")
    file.copy(src_1z, model_bad)
    write(
        "Output:Variable,*,Zone Air Temperature,Hourly; Output:Variable,*,Zone Air Humidity Ratio,Hourly;",
        file = model_bad,
        append = TRUE
    )
    expect_error(
        energyplus(
            model_bad,
            NULL,
            output_dir = dir_bad,
            design_day = TRUE,
            echo = FALSE,
            output = "minimal"
        ),
        class = "eplusr_error_output_profile_apply"
    )

    # 6b. run_multi(expand_obj = FALSE) cleans up EPTEMP on parse failure (sync and bg)
    dir_bad_sync <- file.path(root, "parse_fail_multi_sync")
    dir.create(dir_bad_sync)
    expect_error(
        run_multi(
            model_bad,
            NA_character_,
            output_dir = dir_bad_sync,
            design_day = TRUE,
            expand_obj = FALSE,
            wait = TRUE,
            echo = FALSE,
            output = "minimal"
        ),
        class = "eplusr_error_output_profile_apply"
    )
    expect_identical(
        list.dirs(dir_bad_sync, full.names = FALSE, recursive = FALSE),
        character()
    )

    if (eplus_bg_has_formal("energyplus", "output")) {
        dir_bad_bg <- file.path(root, "parse_fail_multi_bg")
        dir.create(dir_bad_bg)
        proc_bad <- run_multi(
            model_bad,
            NA_character_,
            output_dir = dir_bad_bg,
            design_day = TRUE,
            expand_obj = FALSE,
            wait = FALSE,
            echo = FALSE,
            output = "minimal"
        )
        proc_bad$wait(30000)
        expect_false(proc_bad$is_alive())
        err_bg <- expect_error(proc_bad$get_result())
        bg_msg <- paste(
            conditionMessage(err_bg),
            tryCatch(conditionMessage(err_bg$parent), error = function(e) "")
        )
        expect_match(bg_msg, "Failed to apply output profile")
        expect_identical(
            list.dirs(dir_bad_bg, full.names = FALSE, recursive = FALSE),
            character()
        )
    }
})

test_that("output profiles harden prefix, resource copy, EPTEMP isolation, expanded deps, and shared-dir collisions", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-out-harden-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    src_1z <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")

    # 0. clean_wd() cleans spsz and psz consistently alongside zsz and ssz
    dir_cln <- file.path(root, "clean_sizing")
    dir.create(dir_cln)
    for (f in c("mZsz.csv", "mSsz.csv", "mSpsz.csv", "mPsz.csv", "keep.csv")) {
        writeLines("x", file.path(dir_cln, f))
    }
    clean_wd(file.path(dir_cln, "m"))
    expect_identical(list.files(dir_cln), "keep.csv")

    # 1. Path-containing output_prefix is rejected before any file writes
    dir_pfx <- file.path(root, "bad_prefix")
    dir.create(dir_pfx)
    model_pfx <- file.path(dir_pfx, "model.idf")
    file.copy(src_1z, model_pfx)
    guard_err <- file.path(root, "test.err")
    writeLines("keep parent err", guard_err)
    expect_error(
        energyplus(
            model_pfx,
            NULL,
            output_dir = dir_pfx,
            output_prefix = "../test",
            design_day = TRUE,
            echo = FALSE,
            output = "bare"
        ),
        class = "eplusr_error_invalid_output_prefix"
    )
    expect_identical(readLines(guard_err), "keep parent err")
    expect_false(file.exists(file.path(root, "test.eio")))

    # 2. Resource copying rejects conflicting basenames and destination symlinks
    dir_rc <- file.path(root, "res_conflict")
    dir_other <- file.path(root, "res_other")
    dir.create(dir_rc)
    dir.create(dir_other)
    model_rc <- file.path(dir_rc, "model.idf")
    file.copy(src_1z, model_rc)
    sched_a <- file.path(dir_rc, "sched.csv")
    sched_b <- file.path(dir_other, "sched.csv")
    writeLines("orig a", sched_a)
    writeLines("from b", sched_b)
    expect_error(
        energyplus(
            model_rc,
            NULL,
            output_dir = dir_rc,
            design_day = TRUE,
            echo = FALSE,
            resources = c(sched_a, sched_b),
            output = "bare"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(sched_a), "orig a")

    outside_csv <- file.path(root, "outside_sched.csv")
    outside_idf <- file.path(root, "outside_model.idf")
    writeLines("keep outside csv", outside_csv)
    writeLines("keep outside idf", outside_idf)
    dir_sym <- file.path(root, "res_symlink")
    dir.create(dir_sym)
    if (
        !is_windows() &&
            isTRUE(suppressWarnings(file.symlink(
                outside_csv,
                file.path(dir_sym, "sched.csv")
            )))
    ) {
        file.copy(src_1z, file.path(dir_sym, "model.idf"))
        expect_error(
            energyplus(
                file.path(dir_sym, "model.idf"),
                NULL,
                output_dir = dir_sym,
                design_day = TRUE,
                echo = FALSE,
                resources = sched_b,
                output = "bare"
            ),
            class = "eplusr_error_output_file_collision"
        )
        expect_identical(readLines(outside_csv), "keep outside csv")
    }
    dir_sym_m <- file.path(root, "model_symlink")
    dir.create(dir_sym_m)
    if (
        !is_windows() &&
            isTRUE(suppressWarnings(file.symlink(
                outside_idf,
                file.path(dir_sym_m, "model.idf")
            )))
    ) {
        expect_error(
            energyplus(
                model_rc,
                NULL,
                output_dir = dir_sym_m,
                design_day = TRUE,
                echo = FALSE,
                output = "bare"
            ),
            class = "eplusr_error_output_file_collision"
        )
        expect_identical(readLines(outside_idf), "keep outside idf")
    }

    # 3. Relative ../model.csv Schedule:File (resolved from EPTEMP) is protected
    dir_rel <- file.path(root, "rel_extdep")
    dir.create(dir_rel)
    rel_csv <- file.path(dir_rel, "model.csv")
    writeLines(c("Val", rep("1", 8760L)), rel_csv)
    idf_rel <- read_idf(src_1z)
    idf_rel$add(
        Schedule_File = list(
            Name = "RelSched",
            File_Name = "../model.csv",
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    model_rel <- file.path(dir_rel, "model.idf")
    suppressWarnings(idf_rel$save(
        model_rel,
        overwrite = TRUE,
        copy_external = FALSE
    ))
    expect_error(
        energyplus(
            model_rel,
            NULL,
            output_dir = dir_rel,
            design_day = TRUE,
            echo = FALSE,
            output = "variable"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(rel_csv, n = 1L), "Val")

    # 4. EPMacro ##include introducing model.csv dependency is protected under "default"
    dir_imf <- file.path(root, "imf_extdep")
    dir.create(dir_imf)
    imf_csv <- file.path(dir_imf, "model.csv")
    writeLines(c("Val", rep("1", 8760L)), imf_csv)
    inc_file <- file.path(root, "inc_sched.imf")
    writeLines(
        c(
            "Schedule:File,",
            "  IncSched,",
            "  ,",
            paste0("  ", imf_csv, ","),
            "  1,",
            "  1,",
            "  8760;"
        ),
        inc_file
    )
    model_imf <- file.path(dir_imf, "model.imf")
    writeLines(
        c(readLines(src_1z, warn = FALSE), paste("##include", inc_file)),
        model_imf
    )
    expect_error(
        energyplus(
            model_imf,
            NULL,
            output_dir = dir_imf,
            design_day = TRUE,
            echo = FALSE,
            output = "default"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(imf_csv, n = 1L), "Val")

    # 5. Unparseable IDF (two objects on one line) with Schedule:File under "default":
    # protects pre-existing colliding model.csv, while succeeding with no collision
    dir_unp <- file.path(root, "unparseable_default")
    dir.create(dir_unp)
    unp_csv <- file.path(dir_unp, "model.csv")
    writeLines(c("Val", rep("1", 8760L)), unp_csv)
    model_unp <- file.path(dir_unp, "model.idf")
    writeLines(
        c(
            readLines(src_1z, warn = FALSE),
            "Output:Variable,*,Zone Air Temperature,Hourly; Output:Variable,*,Zone Air Humidity Ratio,Hourly;",
            sprintf("Schedule:File, UnpSched, , %s, 1, 1, 8760;", unp_csv)
        ),
        model_unp
    )
    expect_error(
        energyplus(
            model_unp,
            NULL,
            output_dir = dir_unp,
            design_day = TRUE,
            echo = FALSE,
            output = "default"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(unp_csv, n = 1L), "Val")

    dir_unp_ok <- file.path(root, "unparseable_ok")
    dir.create(dir_unp_ok)
    ok_csv <- file.path(dir_unp_ok, "other_sched.csv")
    writeLines(c("Val", rep("1", 8760L)), ok_csv)
    user_json <- file.path(dir_unp_ok, "user_config.json")
    writeLines('{"user_setting": true}', user_json)
    model_unp_ok <- file.path(dir_unp_ok, "model.idf")
    writeLines(
        c(
            readLines(src_1z, warn = FALSE),
            "Output:Variable,*,Zone Air Temperature,Hourly; Output:Variable,*,Zone Air Humidity Ratio,Hourly;",
            "Output:JSON,TimeSeriesAndTabular,Yes,No,No;",
            sprintf("Schedule:File, UnpSched, , %s, 1, 1, 8760;", ok_csv)
        ),
        model_unp_ok
    )
    res_unp_ok <- energyplus(
        model_unp_ok,
        NULL,
        output_dir = dir_unp_ok,
        design_day = TRUE,
        echo = FALSE,
        output = "default"
    )
    expect_identical(res_unp_ok$exit_status, 0L)
    expect_true(file.exists(file.path(dir_unp_ok, "model.json")))
    expect_identical(readLines(ok_csv, n = 1L), "Val")
    expect_identical(readLines(user_json, n = 1L), '{"user_setting": true}')

    # Re-running the same unparseable IDF with Output:JSON a second time in the
    # same dir under output = "default" succeeds while protecting user JSON/CSV
    res_unp_ok2 <- energyplus(
        model_unp_ok,
        NULL,
        output_dir = dir_unp_ok,
        design_day = TRUE,
        echo = FALSE,
        output = "default"
    )
    expect_identical(res_unp_ok2$exit_status, 0L)
    expect_true(file.exists(file.path(dir_unp_ok, "model.json")))
    expect_identical(readLines(ok_csv, n = 1L), "Val")
    expect_identical(readLines(user_json, n = 1L), '{"user_setting": true}')

    # Sizing CSVs (e.g. sizeSsz.csv) also rerun cleanly under uncertain dep scan
    src_sz <- path_eplus_example(
        LATEST_EPLUS_VER,
        "5ZoneAirCooledWithSpaceHeatBalance.idf"
    )
    if (file.exists(src_sz)) {
        dir_sz <- file.path(root, "unp_sizing")
        dir.create(dir_sz)
        sz_csv <- file.path(dir_sz, "user_sched.csv")
        writeLines(c("Val", rep("0.5", 8760L)), sz_csv)
        idf_sz <- read_idf(src_sz)
        idf_sz$add(
            Schedule_File = list(
                Name = "SzSched",
                File_Name = sz_csv,
                Column_Number = 1L,
                Rows_to_Skip_at_Top = 1L
            )
        )
        m_sz <- file.path(dir_sz, "size.idf")
        idf_sz$save(m_sz, overwrite = TRUE, copy_external = FALSE)
        writeLines(
            c(
                readLines(m_sz, warn = FALSE),
                "Output:Variable,*,Zone Air Temperature,Hourly; Output:Variable,*,Zone Air Humidity Ratio,Hourly;"
            ),
            m_sz
        )
        epw_sz <- path_eplus_weather(
            LATEST_EPLUS_VER,
            "USA_CO_Golden-NREL.724666_TMY3.epw"
        )
        res_sz1 <- energyplus(
            m_sz,
            epw_sz,
            output_dir = dir_sz,
            design_day = TRUE,
            echo = FALSE,
            output = "default"
        )
        res_sz2 <- energyplus(
            m_sz,
            epw_sz,
            output_dir = dir_sz,
            design_day = TRUE,
            echo = FALSE,
            output = "default"
        )
        expect_identical(c(res_sz1$exit_status, res_sz2$exit_status), c(0L, 0L))
        expect_true(file.exists(file.path(dir_sz, "sizeSsz.csv")))
        expect_identical(readLines(sz_csv, n = 1L), "Val")
    }

    # 6. Model actively consuming Schedule:File named model.csv with copy_external = TRUE
    # succeeds under output = "bare" without inner EnergyPlus deleting staged EPTEMP input
    dir_consume_src <- file.path(root, "consume_src")
    dir_consume_run <- file.path(root, "consume_run")
    dir.create(dir_consume_src)
    dir.create(dir_consume_run)
    consume_csv <- file.path(dir_consume_src, "model.csv")
    writeLines(c("Val", rep("0.5", 8760L)), consume_csv)
    idf_consume <- read_idf(src_1z)
    idf_consume$add(
        Schedule_File = list(
            Name = "ActiveSched",
            File_Name = consume_csv,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        ),
        OtherEquipment = list(
            Name = "TestLoad",
            Fuel_Type = "Electricity",
            Zone_or_ZoneList_or_Space_or_SpaceList_Name = "ZONE ONE",
            Schedule_Name = "ActiveSched",
            Design_Level_Calculation_Method = "EquipmentLevel",
            Design_Level = 100
        )
    )
    model_consume <- file.path(dir_consume_src, "model.idf")
    idf_consume$save(model_consume, overwrite = TRUE, copy_external = FALSE)
    job_consume <- eplus_job(model_consume, NULL)
    job_consume$run(
        dir = dir_consume_run,
        copy_external = TRUE,
        echo = FALSE,
        output = "bare"
    )
    expect_true(job_consume$status()$successful)
    expect_identical(
        readLines(file.path(dir_consume_run, "model.csv"), n = 1L),
        "Val"
    )
    expect_true(all(
        c("model.sql", "model.err") %in% list.files(dir_consume_run)
    ))

    # 7. Shared-directory multi-case collisions in run_multi()
    dir_shared_dep <- file.path(root, "shared_dep")
    dir.create(dir_shared_dep)
    a_csv <- file.path(dir_shared_dep, "A.csv")
    writeLines(c("Val", rep("1", 8760L)), a_csv)
    model_a <- file.path(dir_shared_dep, "A.idf")
    file.copy(src_1z, model_a)
    idf_b <- read_idf(src_1z)
    idf_b$add(
        Schedule_File = list(
            Name = "SharedDep",
            File_Name = a_csv,
            Column_Number = 1L,
            Rows_to_Skip_at_Top = 1L
        )
    )
    model_b <- file.path(dir_shared_dep, "B.idf")
    idf_b$save(model_b, overwrite = TRUE, copy_external = FALSE)
    expect_error(
        run_multi(
            c(model_a, model_b),
            NA_character_,
            output_dir = c(dir_shared_dep, dir_shared_dep),
            design_day = TRUE,
            echo = FALSE,
            output = "variable"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(a_csv, n = 1L), "Val")

    dir_shared_out <- file.path(root, "shared_out")
    dir.create(dir_shared_out)
    m_a <- file.path(dir_shared_out, "A.idf")
    m_ameter <- file.path(dir_shared_out, "AMeter.idf")
    file.copy(src_1z, m_a)
    file.copy(src_1z, m_ameter)
    expect_error(
        run_multi(
            c(m_a, m_ameter),
            NA_character_,
            output_dir = c(dir_shared_out, dir_shared_out),
            design_day = TRUE,
            echo = FALSE,
            output = "csv"
        ),
        class = "eplusr_error_output_file_collision"
    )
    # Runtime move-time collision under output = "default" when both models
    # actually produce AMeter.csv
    expect_error(
        run_multi(
            c(m_a, m_ameter),
            NA_character_,
            output_dir = c(dir_shared_out, dir_shared_out),
            design_day = TRUE,
            echo = FALSE,
            output = "default"
        ),
        class = "eplusr_error_output_file_collision"
    )

    # Upfront shared-directory default collisions: legacy suffix "L" and
    # duplicate explicit output_prefix both abort before launching simulations
    epw_src <- path_eplus_weather(
        LATEST_EPLUS_VER,
        "USA_CO_Golden-NREL.724666_TMY3.epw"
    )
    jobs_shared <- pre_job_inputs(
        c(m_a, m_ameter),
        if (file.exists(epw_src)) epw_src else NULL,
        c(dir_shared_out, dir_shared_out),
        TRUE,
        FALSE,
        LATEST_EPLUS_VER
    )
    expect_error(
        run__prepare_multi_protection(list(
            jobs = jobs_shared,
            options = list(output = "default", output_suffix = "L")
        )),
        class = "eplusr_error_output_file_collision"
    )
    expect_error(
        run__prepare_multi_protection(list(
            jobs = jobs_shared,
            options = list(output = "default", output_prefix = "same")
        )),
        class = "eplusr_error_output_file_collision"
    )

    # Shared-directory multi-case run with an unparseable IDF triggers
    # directory-wide potential dependency protection across sibling cases
    dir_shared_unp <- file.path(root, "shared_unp")
    dir.create(dir_shared_unp)
    shared_unp_csv <- file.path(dir_shared_unp, "sib.csv")
    writeLines(c("Val", rep("1", 8760L)), shared_unp_csv)
    m_unp_s <- file.path(dir_shared_unp, "unp.idf")
    m_sib_s <- file.path(dir_shared_unp, "sib.idf")
    writeLines(
        c(
            readLines(src_1z, warn = FALSE),
            "Output:Variable,*,Zone Air Temperature,Hourly; Output:Variable,*,Zone Air Humidity Ratio,Hourly;",
            sprintf(
                "Schedule:File, SibSched, , %s, 1, 1, 8760;",
                shared_unp_csv
            )
        ),
        m_unp_s
    )
    file.copy(src_1z, m_sib_s)
    expect_error(
        run_multi(
            c(m_unp_s, m_sib_s),
            NA_character_,
            output_dir = c(dir_shared_unp, dir_shared_unp),
            design_day = TRUE,
            echo = FALSE,
            output = "default"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(shared_unp_csv, n = 1L), "Val")

    # 8. Explicit readvars = TRUE runs ReadVarsESO without expanding the whitelist,
    # while output = "rvaudit" retains only .rvaudit
    dir_rv_err <- file.path(root, "rv_err")
    dir.create(dir_rv_err)
    res_rv_err <- energyplus(
        src_1z,
        NULL,
        output_dir = dir_rv_err,
        design_day = TRUE,
        readvars = TRUE,
        echo = FALSE,
        output = "err"
    )
    expect_identical(res_rv_err$exit_status, 0L)
    expect_identical(
        res_rv_err$run[program == "ReadVarsESO_ESO", exit_status][[1L]],
        0L
    )
    expect_identical(
        sort(list.files(dir_rv_err)),
        sort(c("1ZoneUncontrolled.idf", "1ZoneUncontrolled.err"))
    )

    dir_rva <- file.path(root, "rvaudit_only")
    dir.create(dir_rva)
    res_rva <- energyplus(
        src_1z,
        NULL,
        output_dir = dir_rva,
        design_day = TRUE,
        echo = FALSE,
        output = "rvaudit"
    )
    expect_identical(res_rva$exit_status, 0L)
    expect_identical(
        sort(list.files(dir_rva)),
        sort(c("1ZoneUncontrolled.idf", "1ZoneUncontrolled.rvaudit"))
    )

    # 9. Model named in.idf retains its requested outputs consistently
    dir_in <- file.path(root, "in_model")
    dir.create(dir_in)
    in_idf <- file.path(dir_in, "in.idf")
    file.copy(src_1z, in_idf)
    res_in <- energyplus(
        in_idf,
        NULL,
        output_dir = dir_in,
        design_day = TRUE,
        echo = FALSE,
        output = "bare"
    )
    expect_identical(res_in$exit_status, 0L)
    expect_identical(
        sort(list.files(dir_in)),
        sort(c("in.idf", "in.sql", "in.err"))
    )

    # 10. Non-Windows output_prefix with colon (e.g. "A:summer") remains supported
    if (!is_windows()) {
        dir_colon <- file.path(root, "colon_prefix")
        dir.create(dir_colon)
        res_colon <- energyplus(
            src_1z,
            NULL,
            output_dir = dir_colon,
            output_prefix = "A:summer",
            design_day = TRUE,
            echo = FALSE,
            output = "bare"
        )
        expect_identical(res_colon$exit_status, 0L)
        expect_identical(
            sort(list.files(dir_colon)),
            sort(c("1ZoneUncontrolled.idf", "A:summer.sql", "A:summer.err"))
        )
    }

    # 11. .expidf inputs preserve original model and pre-existing sibling in.idf
    # in same-dir runs and never overwrite sibling .idf in separate-dir runs
    dir_exp_same <- file.path(root, "expidf_same")
    dir.create(dir_exp_same)
    exp_same <- file.path(dir_exp_same, "in.expidf")
    in_sibling <- file.path(dir_exp_same, "in.idf")
    file.copy(src_1z, exp_same)
    writeLines("! preserve sibling in.idf", in_sibling)
    res_exp_same <- EnergyPlus(
        model = exp_same,
        weather = NULL,
        output_dir = dir_exp_same,
        design_day = TRUE,
        echo = FALSE
    )
    expect_identical(res_exp_same$run$exit_status, 0L)
    expect_identical(readLines(in_sibling), "! preserve sibling in.idf")
    res_exp_pipe <- energyplus(
        model = exp_same,
        weather = NULL,
        output_dir = dir_exp_same,
        design_day = TRUE,
        echo = FALSE,
        output = "default"
    )
    expect_identical(res_exp_pipe$exit_status, 0L)
    expect_true(file.exists(exp_same))
    expect_identical(readLines(in_sibling), "! preserve sibling in.idf")
    expect_true(file.exists(file.path(dir_exp_same, "in.err")))

    dir_exp_src <- file.path(root, "expidf_src")
    dir_exp_out <- file.path(root, "expidf_out")
    dir.create(dir_exp_src)
    dir.create(dir_exp_out)
    exp_sep <- file.path(dir_exp_src, "case.expidf")
    sibling_idf <- file.path(dir_exp_src, "case.idf")
    file.copy(src_1z, exp_sep)
    writeLines("! preserve sibling case.idf", sibling_idf)
    res_exp_sep <- EnergyPlus(
        model = exp_sep,
        weather = NULL,
        output_dir = dir_exp_out,
        design_day = TRUE,
        echo = FALSE
    )
    expect_identical(res_exp_sep$run$exit_status, 0L)
    expect_true(file.exists(exp_sep))
    expect_true(file.exists(sibling_idf))
    expect_identical(readLines(sibling_idf), "! preserve sibling case.idf")
    expect_true(file.exists(file.path(dir_exp_out, "case.err")))

    # 12. Explicit resource colliding with input model aborts before copying
    dir_res_src <- file.path(root, "explicit_res_src")
    dir_res_dst <- file.path(root, "explicit_res_dst")
    dir.create(dir_res_src)
    dir.create(dir_res_dst)
    res_src_idf <- file.path(dir_res_src, "test.idf")
    res_dst_idf <- file.path(dir_res_dst, "test.idf")
    file.copy(src_1z, res_src_idf)
    writeLines("! keep dest resource", res_dst_idf)
    expect_error(
        energyplus(
            res_src_idf,
            NULL,
            output_dir = dir_res_dst,
            resources = res_dst_idf,
            design_day = TRUE,
            echo = FALSE,
            output = "bare"
        ),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(res_dst_idf), "! keep dest resource")
})

test_that("background runners resolve custom EnergyPlus paths before spawning workers", {
    skip_on_cran()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))

    root <- tempfile("eplus-custom-bg-")
    custom_dir <- fake_eplus_install(
        root,
        ver = LATEST_EPLUS_VER,
        name = "custom-eplus"
    )
    other_dir <- fake_eplus_install(
        root,
        ver = LATEST_EPLUS_VER,
        name = "other-eplus"
    )
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    idf_path <- file.path(root, "model.idf")
    empty_idf()$save(idf_path)
    epw_path <- file.path(root, "weather.epw")
    writeLines("", epw_path)

    with_clean_eplus_cache({
        exe_name <- paste0("energyplus", if (is_windows()) ".exe" else "")
        exe_custom <- normalizePath(
            file.path(custom_dir, exe_name),
            mustWork = TRUE
        )
        exe_other <- normalizePath(
            file.path(other_dir, exe_name),
            mustWork = TRUE
        )

        suppressMessages(use_eplus(custom_dir))

        captured <- list()
        local_mocked_bindings(
            run_command = function(command, args = NULL, ...) {
                captured <<- c(captured, list(args$eplus))
                list(process = "mock_proc")
            }
        )

        energyplus(
            model = idf_path,
            weather = NULL,
            output_dir = root,
            wait = FALSE,
            eplus = LATEST_EPLUS_VER
        )
        EnergyPlus(
            model = idf_path,
            weather = NULL,
            output_dir = root,
            wait = FALSE,
            eplus = LATEST_EPLUS_VER,
            backend = "api"
        )
        eplus_job(idf_path, epw_path)$run(
            dir = root,
            wait = FALSE,
            echo = FALSE
        )
        # Explicit directory path for a one-off background run must not mutate parent config
        energyplus(
            model = idf_path,
            weather = NULL,
            output_dir = root,
            wait = FALSE,
            eplus = other_dir
        )

        expect_identical(
            captured,
            list(exe_custom, exe_custom, exe_custom, exe_other)
        )
        expect_identical(
            eplus_config(LATEST_EPLUS_VER)$dir,
            normalizePath(custom_dir)
        )
    })
})

test_that("internal simulation stage forwarding preserves automatic discovery provenance and enforces allowlist", {
    skip_on_cran()
    with_clean_eplus_cache({
        base <- tempfile("eplus-stage-prov-")
        on.exit(unlink(base, recursive = TRUE), add = TRUE)

        root_def <- file.path(base, "default")
        def_dir <- fake_eplus_install(root_def, ver = "25.1.0")
        exe_name <- paste0("energyplus", if (is_windows()) ".exe" else "")
        def_exe <- normalizePath(file.path(def_dir, exe_name), mustWork = TRUE)
        expand_exe <- file.path(
            def_dir,
            paste0("ExpandObjects", if (is_windows()) ".exe" else "")
        )
        file.create(expand_exe)
        if (!is_windows()) {
            Sys.chmod(expand_exe, "755")
        }
        out_dir <- file.path(base, "out")
        dir.create(out_dir, recursive = TRUE)

        idf_path <- file.path(base, "model.idf")
        writeLines(c("Version, 25.1;", "Building, Test;"), idf_path)

        dispatched <- list()
        local_mocked_bindings(
            eplus_default_path = mock_eplus_default_path(root_def),
            run_command = function(command, ...) {
                dispatched <<- c(dispatched, list(command))
                list(process = "mock_proc")
            }
        )

        # Stage 1 discovers default install; forwarding the executable path to
        # ExpandObjects() and EnergyPlus() must preserve automatic provenance.
        EnergyPlus(
            model = idf_path,
            weather = NULL,
            output_dir = out_dir,
            wait = FALSE,
            echo = FALSE,
            eplus = NULL
        )
        ExpandObjects(
            model = idf_path,
            output_dir = out_dir,
            wait = FALSE,
            echo = FALSE,
            eplus = def_exe
        )
        EnergyPlus(
            model = idf_path,
            weather = NULL,
            output_dir = out_dir,
            wait = FALSE,
            echo = FALSE,
            eplus = def_exe
        )
        expect_identical(
            dispatched,
            list(def_exe, normalizePath(expand_exe, mustWork = TRUE), def_exe)
        )

        # Enabling strict mode must now invalidate the automatic default entry
        Sys.setenv(EPLUSR_STRICT = "true")
        expect_false(is_avail_eplus("25.1.0"))

        # Non-registering background worker resolution must still enforce EPLUSR_EPLUS_VERSIONS
        local_mocked_bindings(
            run_command = function(...) {
                abort("run_command should not be called")
            }
        )
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "24.2.0")
        expect_error(
            energyplus(
                model = idf_path,
                weather = NULL,
                output_dir = out_dir,
                wait = FALSE,
                eplus = def_dir
            ),
            class = "eplusr_error_eplus_version_not_allowed"
        )

        # Executable symlinks: same-dir symlinks succeed; cross-dir symlinks to
        # disallowed installations are blocked via both version and external link paths.
        if (!is_windows()) {
            dir_242 <- fake_eplus_install(
                file.path(base, "allowed"),
                ver = "24.2.0"
            )
            exe_242 <- file.path(dir_242, "energyplus")
            real_242 <- file.path(dir_242, "energyplus-24.2.0")
            expect_true(file.rename(exe_242, real_242))
            expect_true(file.symlink(real_242, exe_242))
            Sys.setenv(EPLUSR_EPLUS_DIRS = file.path(base, "allowed"))

            seen_cmd <- NULL
            local_mocked_bindings(
                run_command = function(command, ...) {
                    seen_cmd <<- command
                    list(process = "mock_proc")
                }
            )
            EnergyPlus(
                model = idf_path,
                weather = NULL,
                output_dir = out_dir,
                wait = FALSE,
                echo = FALSE,
                eplus = "24.2.0"
            )
            expect_identical(seen_cmd, normalizePath(real_242, mustWork = TRUE))
            ext_ok <- file.path(base, "ext-energyplus-ok")
            expect_true(file.symlink(real_242, ext_ok))
            EnergyPlus(
                model = idf_path,
                weather = NULL,
                output_dir = out_dir,
                wait = FALSE,
                echo = FALSE,
                eplus = ext_ok
            )
            expect_identical(seen_cmd, normalizePath(real_242, mustWork = TRUE))

            expect_identical(unlink(exe_242), 0L)
            expect_true(file.symlink(def_exe, exe_242))
            expect_error(
                EnergyPlus(
                    model = idf_path,
                    weather = NULL,
                    output_dir = out_dir,
                    wait = FALSE,
                    echo = FALSE,
                    eplus = "24.2.0"
                ),
                class = "eplusr_error_eplus_version_not_allowed"
            )
            ext_link <- file.path(base, "ext-energyplus")
            expect_true(file.symlink(def_exe, ext_link))
            expect_error(
                EnergyPlus(
                    model = idf_path,
                    weather = NULL,
                    output_dir = out_dir,
                    wait = FALSE,
                    echo = FALSE,
                    eplus = ext_link
                ),
                class = "eplusr_error_eplus_version_not_allowed"
            )

            # Same-version symlinked staging directory (e.g. wrapper/SDK tests) is accepted
            stage_242 <- file.path(base, "stage-242")
            dir.create(stage_242)
            expect_true(file.symlink(
                real_242,
                file.path(stage_242, "energyplus")
            ))
            expect_true(file.symlink(
                file.path(dir_242, "Energy+.idd"),
                file.path(stage_242, "Energy+.idd")
            ))
            EnergyPlus(
                model = idf_path,
                weather = NULL,
                output_dir = out_dir,
                wait = FALSE,
                echo = FALSE,
                eplus = stage_242
            )
            expect_identical(seen_cmd, normalizePath(real_242, mustWork = TRUE))
            Sys.unsetenv("EPLUSR_EPLUS_DIRS")
        }

        # Genuine user use_eplus(path) still records "explicit" and survives strict mode
        Sys.unsetenv("EPLUSR_EPLUS_VERSIONS")
        suppressMessages(use_eplus(def_dir))
        expect_identical(eplus_config("25.1.0")$dir, normalizePath(def_dir))

        # Replacing a cached allowlisted installation in-place must block execution
        Sys.setenv(EPLUSR_EPLUS_VERSIONS = "25.1.0")
        writeLines("!IDD_Version 26.1.0", file.path(def_dir, "Energy+.idd"))
        expect_error(
            energyplus(
                model = idf_path,
                weather = NULL,
                output_dir = out_dir,
                wait = FALSE,
                eplus = "25.1.0"
            ),
            class = "eplusr_error_locate_eplus"
        )
    })
})

test_that("run_command() validates and forwards env across processx and callr subprocesses", {
    r_bin <- file.path(
        R.home("bin"),
        if (is_windows()) "Rscript.exe" else "Rscript"
    )
    wd <- tempdir()

    # Invalid env inputs fail upfront before spawning any subprocess
    bad_envs <- list(
        unnamed = c("1"),
        empty_name = c("1", OMP_NUM_THREADS = "1"),
        na_name = stats::setNames("1", NA_character_),
        dup_name = c(OMP_NUM_THREADS = "1", OMP_NUM_THREADS = "2"),
        equals_name = stats::setNames("1", "BAD=NAME"),
        numeric_val = c(OMP_NUM_THREADS = 1),
        logical_na = c(OMP_NUM_THREADS = NA),
        list_val = list(OMP_NUM_THREADS = "1")
    )
    for (nm in names(bad_envs)) {
        expect_error(
            run_command(
                r_bin,
                c("-e", "quit(status = 0)"),
                wd = wd,
                wait = TRUE,
                echo = FALSE,
                call_r = FALSE,
                env = bad_envs[[nm]]
            ),
            class = "eplusr_error_invalid_env",
            info = nm
        )
        expect_error(
            run_command(
                function() TRUE,
                list(),
                wd = wd,
                wait = TRUE,
                echo = FALSE,
                call_r = TRUE,
                env = bad_envs[[nm]]
            ),
            class = "eplusr_error_invalid_env",
            info = nm
        )
    }

    # Set parent vars to verify inheritance, override, empty string, and unset
    parent_keys <- c(
        "EPLUSR_TEST_KEEP",
        "EPLUSR_TEST_OVERRIDE",
        "EPLUSR_TEST_UNSET",
        "EPLUSR_TEST_EMPTY"
    )
    old_parent <- Sys.getenv(parent_keys, unset = NA_character_)
    on.exit(
        {
            for (k in parent_keys) {
                if (is.na(old_parent[[k]])) {
                    Sys.unsetenv(k)
                } else {
                    do.call(
                        Sys.setenv,
                        stats::setNames(list(old_parent[[k]]), k)
                    )
                }
            }
        },
        add = TRUE
    )
    Sys.setenv(
        EPLUSR_TEST_KEEP = "keep_val",
        EPLUSR_TEST_OVERRIDE = "old_val",
        EPLUSR_TEST_UNSET = "remove_me",
        EPLUSR_TEST_EMPTY = "non_empty"
    )

    # NULL and empty character(0) preserve default inherited environment
    for (noop_env in list(NULL, character(0))) {
        res_px_noop <- run_command(
            r_bin,
            c(
                "-e",
                "cat(Sys.getenv('EPLUSR_TEST_KEEP', unset = '<NA>'), '\n', sep = '')"
            ),
            wd = wd,
            wait = TRUE,
            echo = FALSE,
            call_r = FALSE,
            env = noop_env
        )
        expect_identical(res_px_noop$exit_status, 0L)
        expect_identical(res_px_noop$stdout, "keep_val")

        res_cr_noop <- run_command(
            function() {
                list(
                    keep = Sys.getenv(
                        "EPLUSR_TEST_KEEP",
                        unset = NA_character_
                    ),
                    browser = Sys.getenv("R_BROWSER", unset = NA_character_),
                    path_ok = nzchar(Sys.getenv("PATH"))
                )
            },
            list(),
            wd = wd,
            wait = TRUE,
            echo = FALSE,
            call_r = TRUE,
            env = noop_env
        )
        expect_identical(res_cr_noop$exit_status, 0L)
        val_cr_noop <- res_cr_noop$process$get_result()
        expect_identical(val_cr_noop$keep, "keep_val")
        expect_identical(val_cr_noop$browser, "false")
        expect_true(val_cr_noop$path_ok)
    }

    # Merged overrides + empty string + NA_character_ unset on processx (call_r = FALSE)
    env_override <- c(
        EPLUSR_TEST_NEW = "new_val",
        EPLUSR_TEST_OVERRIDE = "overridden",
        EPLUSR_TEST_EMPTY = "",
        EPLUSR_TEST_UNSET = NA_character_,
        EPLUSR_TEST_ABSENT_UNSET = NA_character_
    )
    out_px <- tempfile("eplusr-env-px-", fileext = ".rds")
    on.exit(unlink(out_px, expand = FALSE), add = TRUE)
    expr_px <- paste(
        "saveRDS(list(",
        "  keep = Sys.getenv('EPLUSR_TEST_KEEP', unset = NA_character_),",
        "  new = Sys.getenv('EPLUSR_TEST_NEW', unset = NA_character_),",
        "  over = Sys.getenv('EPLUSR_TEST_OVERRIDE', unset = NA_character_),",
        "  empty = Sys.getenv('EPLUSR_TEST_EMPTY', unset = NA_character_),",
        "  unset = Sys.getenv('EPLUSR_TEST_UNSET', unset = NA_character_),",
        "  absent = Sys.getenv('EPLUSR_TEST_ABSENT_UNSET', unset = NA_character_),",
        "  path_ok = nzchar(Sys.getenv('PATH'))",
        sprintf("), %s)", deparse(out_px))
    )
    res_px <- run_command(
        r_bin,
        c("-e", expr_px),
        wd = wd,
        wait = TRUE,
        echo = FALSE,
        call_r = FALSE,
        env = env_override
    )
    expect_identical(res_px$exit_status, 0L)
    got_px <- readRDS(out_px)
    expect_identical(got_px$keep, "keep_val")
    expect_identical(got_px$new, "new_val")
    expect_identical(got_px$over, "overridden")
    expect_identical(got_px$empty, "")
    expect_identical(got_px$unset, NA_character_)
    expect_identical(got_px$absent, NA_character_)
    expect_true(got_px$path_ok)

    # Merged overrides + empty string + NA_character_ unset on callr (call_r = TRUE)
    # Also verify R_BROWSER override on top of callr::rcmd_safe_env() and R_LIBS preservation
    env_callr <- c(env_override, R_BROWSER = "custom_browser")
    res_cr <- run_command(
        function() {
            list(
                keep = Sys.getenv("EPLUSR_TEST_KEEP", unset = NA_character_),
                new = Sys.getenv("EPLUSR_TEST_NEW", unset = NA_character_),
                over = Sys.getenv(
                    "EPLUSR_TEST_OVERRIDE",
                    unset = NA_character_
                ),
                empty = Sys.getenv("EPLUSR_TEST_EMPTY", unset = NA_character_),
                unset = Sys.getenv("EPLUSR_TEST_UNSET", unset = NA_character_),
                absent = Sys.getenv(
                    "EPLUSR_TEST_ABSENT_UNSET",
                    unset = NA_character_
                ),
                browser = Sys.getenv("R_BROWSER", unset = NA_character_),
                pdfviewer = Sys.getenv("R_PDFVIEWER", unset = NA_character_),
                path_ok = nzchar(Sys.getenv("PATH")),
                r_libs = Sys.getenv("R_LIBS", unset = NA_character_)
            )
        },
        list(),
        wd = wd,
        wait = TRUE,
        echo = FALSE,
        call_r = TRUE,
        env = env_callr
    )
    expect_identical(res_cr$exit_status, 0L)
    got_cr <- res_cr$process$get_result()
    expect_identical(got_cr$keep, "keep_val")
    expect_identical(got_cr$new, "new_val")
    expect_identical(got_cr$over, "overridden")
    expect_identical(got_cr$empty, "")
    expect_identical(got_cr$unset, NA_character_)
    expect_identical(got_cr$absent, NA_character_)
    expect_identical(got_cr$browser, "custom_browser")
    expect_identical(got_cr$pdfviewer, "false")
    expect_true(got_cr$path_ok)
    expect_identical(got_cr$r_libs, Sys.getenv("R_LIBS", unset = NA_character_))
})

test_that("all run entrypoints expose trailing env = NULL, validate upfront, and forward through pipeline stages", {
    skip_on_cran()

    # 1. All 7 public run entrypoints and 8 processor functions end with expected trailing formals
    runners <- list(
        energyplus = energyplus,
        run_idf = run_idf,
        run_multi = run_multi,
        `Idf$run` = Idf$public_methods$run,
        `EplusJob$run` = EplusJob$public_methods$run,
        `EplusGroupJob$run` = EplusGroupJob$public_methods$run,
        `ParametricJob$run` = ParametricJob$public_methods$run,
        EPMacro = EPMacro,
        ExpandObjects = ExpandObjects,
        Basement = Basement,
        Slab = Slab,
        EnergyPlus = EnergyPlus,
        convertESOMTR = convertESOMTR,
        ReadVarsESO = ReadVarsESO,
        HVAC_Diagram = HVAC_Diagram
    )
    for (nm in names(runners)) {
        fmls <- formals(runners[[nm]])
        expect_identical(
            names(fmls)[[length(fmls)]],
            "env",
            info = nm
        )
        expect_null(fmls$env, info = nm)
    }
    for (nm in c("run_multi", "EplusGroupJob$run", "ParametricJob$run")) {
        fmls <- formals(runners[[nm]])
        expect_identical(
            tail(names(fmls), 3L),
            c("on_finish", "skip", "env"),
            info = nm
        )
        expect_null(fmls$on_finish, info = nm)
        expect_null(fmls$skip, info = nm)
    }

    # 2. Upfront validation rejects bad env before spawning or touching files
    root <- tempfile("eplusr-env-validate-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf_path <- file.path(root, "minimal.idf")
    writeLines(
        c(
            "Version, 25.1;",
            "Building, Test;",
            "Timestep, 4;",
            "Site:Location, TestLoc, 0, 0, 0, 0;",
            "SizingPeriod:DesignDay, DD, 1, 21, WinterDesignDay, 0, 0, , , WetBulb, 0, , , , , 101325, 0, 0, No, No, No, ASHRAEClearSky, , , , , 0;",
            "SimulationControl, No, No, No, Yes, No;"
        ),
        idf_path
    )
    bad <- c("unnamed")

    expect_error(
        energyplus(idf_path, NULL, output_dir = root, echo = FALSE, env = bad),
        class = "eplusr_error_invalid_env"
    )
    expect_error(
        run_idf(idf_path, NULL, output_dir = root, echo = FALSE, env = bad),
        class = "eplusr_error_invalid_env"
    )
    expect_error(
        run_multi(idf_path, NULL, output_dir = root, echo = FALSE, env = bad),
        class = "eplusr_error_invalid_env"
    )

    idf <- read_idf(idf_path)
    out_untouched <- file.path(root, "should_not_exist")
    expect_error(
        idf$run(NULL, dir = out_untouched, echo = FALSE, env = bad),
        class = "eplusr_error_invalid_env"
    )
    expect_false(dir.exists(out_untouched))

    job <- eplus_job(idf_path, NULL)
    expect_error(
        job$run(NULL, dir = out_untouched, echo = FALSE, env = bad),
        class = "eplusr_error_invalid_env"
    )
    expect_false(dir.exists(out_untouched))

    grp <- group_job(idf_path, NULL)
    expect_error(
        grp$run(dir = out_untouched, echo = FALSE, env = bad),
        class = "eplusr_error_invalid_env"
    )
    expect_false(dir.exists(out_untouched))

    param <- param_job(idf_path, NULL)
    param$apply_measure(function(idf, x) idf, x = 1L, .names = "case1")
    expect_error(
        param$run(dir = out_untouched, echo = FALSE, env = bad),
        class = "eplusr_error_invalid_env"
    )
    expect_false(dir.exists(out_untouched))

    # 3. Pipeline forwards state$options$env into every invoked adapter stage
    out_stage <- file.path(root, "stage_run")
    dir.create(out_stage)
    imf_path <- file.path(out_stage, "full.imf")
    epw_path <- file.path(out_stage, "fake.epw")
    writeLines("Version, 25.1;", imf_path)
    writeLines("LOCATION,Fake;", epw_path)

    seen_env <- list()
    make_done_proc <- function(post_fn) {
        p <- new.env(parent = emptyenv())
        p$alive <- TRUE
        p$done <- FALSE
        p$res <- NULL
        p$is_alive <- function() p$alive
        p$wait <- function() {
            p$alive <- FALSE
            invisible(p)
        }
        p$get_exit_status <- function() 0L
        p$get_result <- function() {
            if (!p$done) {
                p$done <- TRUE
                p$res <- list(
                    file = post_fn(),
                    run = list(
                        stdout = character(),
                        stderr = character(),
                        end_time = current()
                    )
                )
            }
            p$res
        }
        p$kill <- function() {
            p$alive <- FALSE
            TRUE
        }
        p$kill_tree <- function() {
            p$alive <- FALSE
            TRUE
        }
        p
    }
    stage_launch <- function(stage, env_val, post_fn) {
        seen_env[[stage]] <<- env_val
        list(
            file = NULL,
            run = list(
                process = make_done_proc(post_fn),
                exit_status = NULL,
                stdout = NULL,
                stderr = NULL,
                start_time = current(),
                end_time = NULL
            )
        )
    }
    env_adapter <- list(
        pre_command = function(
            model,
            weather,
            output_dir,
            output_prefix,
            echo,
            eplus,
            resources = NULL
        ) {
            list(
                energyplus = eplus,
                model = normalizePath(model, mustWork = TRUE),
                weather = normalizePath(weather, mustWork = TRUE),
                output_dir = normalizePath(output_dir, mustWork = TRUE),
                output_prefix = output_prefix %||%
                    tools::file_path_sans_ext(basename(model))
            )
        },
        eplus_version = function(energyplus_exe) numeric_version("25.1.0"),
        EPMacro = function(
            model,
            output_dir,
            output_prefix,
            wait,
            echo,
            eplus,
            env = NULL
        ) {
            stage_launch("EPMacro", env, function() {
                epmidf <- file.path(
                    output_dir,
                    paste0(output_prefix, ".epmidf")
                )
                writeLines("Version, 25.1;", epmidf)
                list(imf = model, epmidf = epmidf, epmdet = NA_character_)
            })
        },
        ExpandObjects = function(
            model,
            output_dir,
            output_prefix,
            wait,
            echo,
            eplus,
            idd,
            env = NULL
        ) {
            stage_launch("ExpandObjects", env, function() {
                expidf <- file.path(
                    output_dir,
                    paste0(output_prefix, ".expidf")
                )
                bsmt <- file.path(output_dir, "BasementGHTIn.idf")
                slab <- file.path(output_dir, "GHTIn.idf")
                writeLines("Version, 25.1;", expidf)
                writeLines("bsmt", bsmt)
                writeLines("slab", slab)
                list(
                    idf = model,
                    expidf = expidf,
                    basement = bsmt,
                    slab = slab,
                    experr = NA_character_
                )
            })
        },
        Basement = function(
            model,
            weather,
            output_dir,
            output_prefix,
            wait,
            echo,
            eplus,
            env = NULL
        ) {
            stage_launch("Basement", env, function() {
                bi <- file.path(output_dir, paste0(output_prefix, "_bsmt.idf"))
                writeLines("bsmt out", bi)
                list(
                    idf = model,
                    epw = weather,
                    bsmt_idf = bi,
                    bsmt_csv = NA_character_,
                    bsmt_out = NA_character_,
                    bsmt_audit = NA_character_
                )
            })
        },
        Slab = function(
            model,
            weather,
            output_dir,
            output_prefix,
            wait,
            echo,
            eplus,
            env = NULL
        ) {
            stage_launch("Slab", env, function() {
                sg <- file.path(output_dir, paste0(output_prefix, "_slab.gtp"))
                writeLines("slab out", sg)
                list(
                    idf = model,
                    epw = weather,
                    slab_gtp = sg,
                    slab_out = NA_character_,
                    slab_ger = NA_character_
                )
            })
        },
        EnergyPlus = function(
            model,
            weather,
            output_dir,
            output_prefix,
            output_suffix,
            wait,
            echo,
            annual,
            design_day,
            idd,
            eplus,
            env = NULL
        ) {
            stage_launch("EnergyPlus", env, function() {
                err <- file.path(output_dir, paste0(output_prefix, ".err"))
                eso <- file.path(output_dir, paste0(output_prefix, ".eso"))
                mtr <- file.path(output_dir, paste0(output_prefix, ".mtr"))
                bnd <- file.path(output_dir, paste0(output_prefix, ".bnd"))
                writeLines("ok", err)
                writeLines("eso", eso)
                writeLines("mtr", mtr)
                writeLines("bnd", bnd)
                list(
                    idf = model,
                    epw = weather,
                    err = err,
                    eso = eso,
                    mtr = mtr,
                    bnd = bnd
                )
            })
        },
        convertESOMTR = function(
            eso,
            output_dir,
            output_prefix,
            wait,
            echo,
            eplus,
            env = NULL
        ) {
            stage_launch("convertESOMTR", env, function() {
                ipeso <- file.path(output_dir, paste0(output_prefix, ".ipeso"))
                ipmtr <- file.path(output_dir, paste0(output_prefix, ".ipmtr"))
                writeLines("ipeso", ipeso)
                writeLines("ipmtr", ipmtr)
                list(
                    eso = eso,
                    mtr = NA_character_,
                    ipeso = ipeso,
                    ipmtr = ipmtr,
                    iperr = NA_character_
                )
            })
        },
        ReadVarsESO = function(
            eso,
            output_dir,
            output_prefix,
            output_suffix,
            wait,
            echo,
            eplus,
            env = NULL
        ) {
            is_mtr <- grepl("mtr$", eso)
            key <- if (is_mtr) "ReadVarsESO_MTR" else "ReadVarsESO_ESO"
            stage_launch(key, env, function() {
                out_csv <- file.path(
                    output_dir,
                    paste0(output_prefix, if (is_mtr) "Meter.csv" else ".csv")
                )
                writeLines("csv", out_csv)
                list(
                    eso = if (is_mtr) NA_character_ else eso,
                    mtr = if (is_mtr) eso else NA_character_,
                    variable = if (is_mtr) NA_character_ else out_csv,
                    meter = if (is_mtr) out_csv else NA_character_,
                    rvaudit = NA_character_
                )
            })
        },
        HVAC_Diagram = function(
            bnd,
            output_dir,
            output_prefix,
            wait,
            echo,
            eplus,
            env = NULL
        ) {
            stage_launch("HVAC_Diagram", env, function() {
                svg <- file.path(output_dir, paste0(output_prefix, ".svg"))
                writeLines("<svg/>", svg)
                list(bnd = bnd, svg = svg)
            })
        },
        poll = function(procs, ms) {
            for (p in procs) {
                p$wait()
            }
            rep("ready", length(procs))
        }
    )

    test_env <- c(OMP_NUM_THREADS = "1", CUSTOM_FLAG = "on")
    state <- list(
        jobs = data.table(
            index = 1L,
            model = imf_path,
            output_dir = out_stage,
            weather = list(epw_path),
            energyplus_exe = file.path(root, "energyplus"),
            design_day = FALSE,
            annual = FALSE,
            resources = list(NULL)
        ),
        options = list(
            num_parallel = 1L,
            echo = FALSE,
            epmacro = TRUE,
            expand_obj = TRUE,
            eso_to_ip = TRUE,
            readvars = TRUE,
            output = run__output_profile("default"),
            backend = "cli",
            env = test_env,
            poll_ms = 1L
        )
    )
    res_state <- run_sim_event_loop(state, adapter = env_adapter)
    expect_identical(res_state$jobs$status, "completed")
    expected_stages <- c(
        "EPMacro",
        "ExpandObjects",
        "Basement",
        "Slab",
        "EnergyPlus",
        "convertESOMTR",
        "ReadVarsESO_MTR",
        "ReadVarsESO_ESO",
        "HVAC_Diagram"
    )
    expect_identical(names(seen_env), expected_stages)
    for (st in expected_stages) {
        expect_identical(seen_env[[st]], test_env, info = st)
    }

    # Legacy fixed-formals adapter without `env` still works cleanly even when env is supplied
    legacy_adapter <- env_adapter
    legacy_adapter$EnergyPlus <- function(
        model,
        weather,
        output_dir,
        output_prefix,
        output_suffix,
        wait,
        echo,
        annual,
        design_day,
        idd,
        eplus
    ) {
        env_adapter$EnergyPlus(
            model,
            weather,
            output_dir,
            output_prefix,
            output_suffix,
            wait,
            echo,
            annual,
            design_day,
            idd,
            eplus,
            env = NULL
        )
    }
    state_legacy <- state
    state_legacy$options$epmacro <- FALSE
    state_legacy$options$expand_obj <- FALSE
    state_legacy$options$eso_to_ip <- FALSE
    state_legacy$options$readvars <- FALSE
    state_legacy$options$output <- run__output_profile("bare")
    state_legacy$jobs <- data.table(
        index = 1L,
        model = idf_path,
        output_dir = root,
        weather = list(epw_path),
        energyplus_exe = file.path(root, "energyplus"),
        design_day = FALSE,
        annual = FALSE,
        resources = list(NULL)
    )
    res_legacy <- run_sim_event_loop(state_legacy, adapter = legacy_adapter)
    expect_identical(res_legacy$jobs$status, "completed")
})

test_that("CLI runners observably forward env overrides and NA_character_ unsets into EnergyPlus", {
    skip_on_cran()
    skip_on_os("windows")
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-env-cli-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    src <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    old_tz <- Sys.getenv("TZ", unset = NA_character_)
    on.exit(
        if (is.na(old_tz)) Sys.unsetenv("TZ") else Sys.setenv(TZ = old_tz),
        add = TRUE
    )

    read_err_ymd <- function(err_path) {
        hd <- readLines(err_path, n = 1L, warn = FALSE)
        m <- regmatches(
            hd,
            regexpr("YMD=[0-9]{4}\\.[0-9]{2}\\.[0-9]{2} [0-9]{2}:[0-9]{2}", hd)
        )
        expect_length(m, 1L)
        as.POSIXct(sub("^YMD=", "", m), format = "%Y.%m.%d %H:%M", tz = "UTC")
    }

    # 1. Explicit TZ override visibly shifts EnergyPlus .err YMD timestamp by +14h
    dir_utc <- file.path(root, "tz_utc")
    dir_ki <- file.path(root, "tz_ki")
    dir.create(dir_utc)
    dir.create(dir_ki)
    file.copy(src, file.path(dir_utc, "m.idf"))
    file.copy(src, file.path(dir_ki, "m.idf"))

    res_utc <- energyplus(
        file.path(dir_utc, "m.idf"),
        NULL,
        output_dir = dir_utc,
        design_day = TRUE,
        echo = FALSE,
        output = "bare",
        env = c(TZ = "UTC")
    )
    res_ki <- energyplus(
        file.path(dir_ki, "m.idf"),
        NULL,
        output_dir = dir_ki,
        design_day = TRUE,
        echo = FALSE,
        output = "bare",
        env = c(TZ = "Pacific/Kiritimati")
    )
    expect_identical(res_utc$exit_status, 0L)
    expect_identical(res_ki$exit_status, 0L)
    ts_utc <- read_err_ymd(file.path(dir_utc, "m.err"))
    ts_ki <- read_err_ymd(file.path(dir_ki, "m.err"))
    diff_hrs <- as.numeric(difftime(ts_ki, ts_utc, units = "hours"))
    expect_true(abs(diff_hrs - 14) <= 0.1)

    # 2. NA_character_ unsets parent TZ (Pacific/Kiritimati -> host system local TZ)
    #    Choose an extreme parent TZ guaranteed to differ from host local TZ.
    Sys.unsetenv("TZ")
    host_off <- suppressWarnings(as.numeric(format(Sys.time(), "%z")))
    parent_tz <- if (!is.na(host_off) && host_off >= 0) {
        "Pacific/Pago_Pago"
    } else {
        "Pacific/Kiritimati"
    }
    Sys.setenv(TZ = parent_tz)
    dir_par <- file.path(root, "tz_parent")
    dir_unset <- file.path(root, "tz_unset")
    dir.create(dir_par)
    dir.create(dir_unset)
    file.copy(src, file.path(dir_par, "m.idf"))
    file.copy(src, file.path(dir_unset, "m.idf"))

    res_par <- run_multi(
        file.path(dir_par, "m.idf"),
        NA_character_,
        output_dir = dir_par,
        design_day = TRUE,
        wait = TRUE,
        echo = FALSE,
        output = "bare"
    )
    res_unset <- run_multi(
        file.path(dir_unset, "m.idf"),
        NA_character_,
        output_dir = dir_unset,
        design_day = TRUE,
        wait = TRUE,
        echo = FALSE,
        output = "bare",
        env = c(TZ = NA_character_)
    )
    expect_identical(res_par$exit_status, 0L)
    expect_identical(res_unset$exit_status, 0L)
    ts_par <- read_err_ymd(file.path(dir_par, "m.err"))
    ts_unset <- read_err_ymd(file.path(dir_unset, "m.err"))
    expect_gt(abs(as.numeric(difftime(ts_unset, ts_par, units = "hours"))), 1)

    # 3. Background run_multi(wait = FALSE) also forwards TZ override into CLI child
    if (eplus_bg_has_formal("energyplus", "env")) {
        dir_bg <- file.path(root, "multi_bg")
        dir.create(dir_bg)
        file.copy(src, file.path(dir_bg, "m.idf"))
        proc_bg <- run_multi(
            file.path(dir_bg, "m.idf"),
            NA_character_,
            output_dir = dir_bg,
            design_day = TRUE,
            wait = FALSE,
            echo = FALSE,
            output = "bare",
            env = c(TZ = "UTC")
        )
        on.exit(if (proc_bg$is_alive()) proc_bg$kill_tree(), add = TRUE)
        proc_bg$wait(60000)
        expect_false(proc_bg$is_alive())
        res_bg <- proc_bg$get_result()
        expect_identical(res_bg$status, "completed")
        expect_identical(res_bg$exit_status, 0L)
        ts_bg <- read_err_ymd(file.path(dir_bg, "m.err"))
        expect_true(
            abs(as.numeric(difftime(ts_bg, ts_utc, units = "hours"))) <= 0.2
        )
    }
})

test_that("API runners forward env overrides and NA_character_ unsets into engine workers", {
    skip_on_cran()
    fixture <- testrun__api_fixture()
    on.exit(
        unlink(fixture$directory, recursive = TRUE, expand = FALSE),
        add = TRUE
    )

    parent_keys <- c(
        "EPLUSR_TEST_API_KEEP",
        "EPLUSR_TEST_API_OVER",
        "EPLUSR_TEST_API_UNSET",
        "EPLUSR_TEST_API_EMPTY"
    )
    old_parent <- Sys.getenv(parent_keys, unset = NA_character_)
    on.exit(
        {
            for (k in parent_keys) {
                if (is.na(old_parent[[k]])) {
                    Sys.unsetenv(k)
                } else {
                    do.call(
                        Sys.setenv,
                        stats::setNames(list(old_parent[[k]]), k)
                    )
                }
            }
        },
        add = TRUE
    )
    Sys.setenv(
        EPLUSR_TEST_API_KEEP = "keep_api",
        EPLUSR_TEST_API_OVER = "old_api",
        EPLUSR_TEST_API_UNSET = "drop_api",
        EPLUSR_TEST_API_EMPTY = "nonempty_api"
    )

    env_args <- c(
        OMP_NUM_THREADS = "1",
        EPLUSR_TEST_API_OVER = "new_api",
        EPLUSR_TEST_API_EMPTY = "",
        EPLUSR_TEST_API_UNSET = NA_character_,
        R_BROWSER = "custom_api_browser"
    )

    make_env_setup <- function(record_path) {
        local({
            out_file <- record_path
            function(api, state) {
                saveRDS(
                    list(
                        omp = Sys.getenv(
                            "OMP_NUM_THREADS",
                            unset = NA_character_
                        ),
                        keep = Sys.getenv(
                            "EPLUSR_TEST_API_KEEP",
                            unset = NA_character_
                        ),
                        over = Sys.getenv(
                            "EPLUSR_TEST_API_OVER",
                            unset = NA_character_
                        ),
                        empty = Sys.getenv(
                            "EPLUSR_TEST_API_EMPTY",
                            unset = NA_character_
                        ),
                        unset = Sys.getenv(
                            "EPLUSR_TEST_API_UNSET",
                            unset = NA_character_
                        ),
                        browser = Sys.getenv(
                            "R_BROWSER",
                            unset = NA_character_
                        ),
                        pdfviewer = Sys.getenv(
                            "R_PDFVIEWER",
                            unset = NA_character_
                        ),
                        path_ok = nzchar(Sys.getenv("PATH"))
                    ),
                    out_file
                )
            }
        })
    }

    assert_worker_env <- function(record_path, label) {
        expect_true(file.exists(record_path), info = label)
        got <- readRDS(record_path)
        expect_identical(got$omp, "1", info = label)
        expect_identical(got$keep, "keep_api", info = label)
        expect_identical(got$over, "new_api", info = label)
        expect_identical(got$empty, "", info = label)
        expect_identical(got$unset, NA_character_, info = label)
        expect_identical(got$browser, "custom_api_browser", info = label)
        expect_identical(got$pdfviewer, "false", info = label)
        expect_true(got$path_ok, info = label)
    }

    bg_procs <- list()
    on.exit(
        {
            for (p in bg_procs) {
                if (p$is_alive()) run__api_kill(p)
            }
        },
        add = TRUE
    )
    cases <- list(
        list(runner = "energyplus", wait = TRUE),
        list(runner = "energyplus", wait = FALSE),
        list(runner = "run_idf", wait = TRUE),
        list(runner = "run_idf", wait = FALSE),
        list(runner = "run_multi", wait = TRUE),
        list(runner = "run_multi", wait = FALSE)
    )
    for (i in seq_along(cases)) {
        cs <- cases[[i]]
        label <- paste(cs$runner, cs$wait, sep = "-")
        out_dir <- file.path(fixture$directory, paste0("env-", label))
        dir.create(out_dir)
        rec <- file.path(fixture$directory, paste0("env-", label, ".rds"))
        setup <- make_env_setup(rec)

        if (cs$runner == "energyplus") {
            res <- energyplus(
                model = fixture$model,
                weather = fixture$weather,
                output_dir = out_dir,
                wait = cs$wait,
                echo = FALSE,
                readvars = FALSE,
                backend = setup,
                output = "bare",
                env = env_args
            )
            if (!cs$wait) {
                bg_procs[[length(bg_procs) + 1L]] <- res
                res$wait(180000)
                expect_false(res$is_alive(), info = label)
                res <- res$get_result()
            }
            expect_identical(res$exit_status, 0L, info = label)
            expect_identical(res$backend, "api", info = label)
        } else if (cs$runner == "run_idf") {
            res <- run_idf(
                model = fixture$model,
                weather = fixture$weather,
                output_dir = out_dir,
                wait = cs$wait,
                echo = FALSE,
                backend = setup,
                output = "bare",
                env = env_args
            )
            if (!cs$wait) {
                bg_procs[[length(bg_procs) + 1L]] <- res
                res$wait(180000)
                expect_false(res$is_alive(), info = label)
                res <- res$get_result()
            }
            expect_identical(res$exit_status, 0L, info = label)
            expect_identical(res$backend, "api", info = label)
        } else {
            res <- run_multi(
                model = fixture$model,
                weather = fixture$weather,
                output_dir = out_dir,
                wait = cs$wait,
                echo = FALSE,
                backend = setup,
                output = "bare",
                env = env_args
            )
            if (!cs$wait) {
                bg_procs[[length(bg_procs) + 1L]] <- res
                res$wait(180000)
                expect_false(res$is_alive(), info = label)
                res <- res$get_result()
            }
            expect_identical(res$status, "completed", info = label)
            expect_identical(res$backend, "api", info = label)
        }

        assert_worker_env(rec, label)
    }
})

test_that("on_finish upfront validation works across multi-case runners", {
    # Invalid types and zero-argument functions fail upfront before file I/O
    expect_error(
        run_multi("unused.idf", NULL, tempdir(), on_finish = 123),
        class = "eplusr_error_on_finish"
    )
    expect_error(
        run_multi("unused.idf", NULL, tempdir(), on_finish = function() NULL),
        class = "eplusr_error_on_finish"
    )

    # Under wait = FALSE, captured connections fail upfront with an on_finish-specific error
    con <- textConnection("hello")
    on.exit(close(con), add = TRUE)
    bad_cb <- local({
        conn <- con
        function(case) readLines(conn)
    })
    expect_error(
        run_multi(
            "unused.idf",
            NULL,
            tempdir(),
            wait = FALSE,
            on_finish = bad_cb
        ),
        regexp = "on_finish",
        class = "eplusr_error_on_finish"
    )

    # Under wait = FALSE, captured bare external pointers fail upfront too
    raw_ptr <- attr(data.table::data.table(x = 1L), ".internal.selfref")
    bad_ptr <- local({
        p <- raw_ptr
        function(case) p
    })
    expect_error(
        run_multi(
            "unused.idf",
            NULL,
            tempdir(),
            wait = FALSE,
            on_finish = bad_ptr
        ),
        regexp = "on_finish",
        class = "eplusr_error_on_finish"
    )

    # Recursive run__prepare_setup() active-binding checks also report on_finish
    bad_active <- local({
        env <- new.env(parent = emptyenv())
        makeActiveBinding("c_active", function() con, env)
        function(case) env$c_active
    })
    expect_error(
        run_multi(
            "unused.idf",
            NULL,
            tempdir(),
            wait = FALSE,
            on_finish = bad_active
        ),
        regexp = "on_finish",
        class = "eplusr_error_on_finish"
    )
})

test_that("run_sim_event_loop() on_finish contract, output-only files, disk resync, and error isolation", {
    make_on_finish_adapter <- function(
        exit_map = list(),
        api_phase_map = list(),
        interrupt_on_poll = FALSE
    ) {
        poll_count <- 0L
        make_proc <- function(
            exit_status = 0L,
            post_fn = NULL,
            stdout = NULL,
            stderr = NULL,
            api_meta = NULL
        ) {
            env <- new.env(parent = emptyenv())
            env$alive <- TRUE
            env$exit_status <- as.integer(exit_status)
            env$done <- FALSE
            env$res <- NULL
            env$is_alive <- function() env$alive
            env$wait <- function() {
                env$alive <- FALSE
                invisible(env)
            }
            env$get_exit_status <- function() env$exit_status
            env$get_result <- function() {
                if (!env$done) {
                    env$done <- TRUE
                    f <- if (is.function(post_fn)) post_fn() else NULL
                    run_info <- list(
                        stdout = stdout,
                        stderr = stderr,
                        end_time = current()
                    )
                    if (!is.null(api_meta)) {
                        run_info$api <- api_meta
                        run_info$exit_status <- as.integer(exit_status)
                    }
                    env$res <- list(file = f, run = run_info)
                }
                env$res
            }
            env$kill <- function() {
                env$alive <- FALSE
                TRUE
            }
            env$kill_tree <- function() {
                env$alive <- FALSE
                TRUE
            }
            env$read_all_output_lines <- function() stdout %||% character()
            env$read_all_error_lines <- function() stderr %||% character()
            env
        }

        list(
            pre_command = function(
                model,
                weather,
                output_dir,
                output_prefix,
                echo,
                eplus
            ) {
                model <- normalizePath(model, mustWork = TRUE)
                output_dir <- normalizePath(
                    output_dir %||% dirname(model),
                    mustWork = FALSE
                )
                if (!dir.exists(output_dir)) {
                    dir.create(
                        output_dir,
                        recursive = TRUE,
                        showWarnings = FALSE
                    )
                }
                if (output_dir != normalizePath(dirname(model))) {
                    file.copy(
                        model,
                        file.path(output_dir, basename(model)),
                        overwrite = TRUE
                    )
                }
                if (!is.null(weather)) {
                    weather <- normalizePath(weather, mustWork = TRUE)
                    if (output_dir != normalizePath(dirname(weather))) {
                        file.copy(
                            weather,
                            file.path(output_dir, basename(weather)),
                            overwrite = TRUE
                        )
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
                    output_prefix = output_prefix %||%
                        tools::file_path_sans_ext(basename(model))
                )
            },
            eplus_version = function(energyplus_exe) numeric_version("25.1.0"),
            EnergyPlus = function(
                model,
                weather,
                output_dir,
                output_prefix,
                output_suffix,
                wait,
                echo,
                annual,
                design_day,
                idd,
                eplus,
                backend = "cli"
            ) {
                es <- exit_map[[output_prefix]] %||% 0L
                api_phase <- api_phase_map[[output_prefix]]
                api_meta <- if (!is.null(api_phase)) {
                    list(phase = api_phase, pid = 12345L)
                } else {
                    NULL
                }
                proc <- make_proc(
                    exit_status = es,
                    stdout = paste("out", output_prefix),
                    stderr = paste("err", output_prefix),
                    api_meta = api_meta,
                    post_fn = function() {
                        out_names <- get_eplus_output_name(
                            output_prefix,
                            output_suffix
                        )
                        out_names <- out_names[
                            !names(out_names) %in%
                                c("epmidf", "epmdet", "expidf", "experr")
                        ]
                        files <- lapply(out_names, function(x) NA_character_)
                        f_err <- normalizePath(
                            file.path(
                                output_dir,
                                paste0(output_prefix, ".err")
                            ),
                            mustWork = FALSE
                        )
                        writeLines(
                            "Program Version,EnergyPlus, Version 25.1.0-abc",
                            f_err
                        )
                        files$err <- f_err
                        f_sql <- normalizePath(
                            file.path(
                                output_dir,
                                paste0(output_prefix, ".sql")
                            ),
                            mustWork = FALSE
                        )
                        writeLines("sqlite payload", f_sql)
                        files$sqlite <- f_sql
                        if (es == 0L) {
                            f_rdd <- normalizePath(
                                file.path(
                                    output_dir,
                                    paste0(output_prefix, ".rdd")
                                ),
                                mustWork = FALSE
                            )
                            writeLines("rdd data", f_rdd)
                            files$rdd <- f_rdd
                        }
                        files
                    }
                )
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
            },
            poll = function(procs, timeout) {
                poll_count <<- poll_count + 1L
                if (isTRUE(interrupt_on_poll)) {
                    stop(structure(
                        list(message = "simulated interrupt"),
                        class = c("interrupt", "condition")
                    ))
                }
                if (length(procs)) {
                    procs[[1L]]$alive <- FALSE
                }
                invisible(NULL)
            }
        )
    }

    root <- tempfile("eplusr-on-finish-loop-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    # Shared output_dir with 2 cases + weather + external resource:
    # Case 1 succeeds, Case 2 fails (exit_status = 1L).
    shared_dir <- file.path(root, "shared")
    dir.create(shared_dir, recursive = TRUE)
    m1 <- file.path(shared_dir, "case_a.idf")
    m2 <- file.path(shared_dir, "case_b.idf")
    epw <- file.path(shared_dir, "weather.epw")
    res_file <- file.path(shared_dir, "sched.csv")
    writeLines("Version,25.1;", m1)
    writeLines("Version,25.1;", m2)
    writeLines("LOCATION,Test;", epw)
    writeLines("0.5", res_file)

    fake_exe <- file.path(root, "fake_energyplus")
    file.create(fake_exe)

    build_state <- function(
        models,
        weathers,
        out_dirs,
        case_names = NULL,
        resources = list(NULL, NULL),
        backend = "cli",
        on_finish = NULL
    ) {
        n <- length(models)
        jobs <- data.table::data.table(
            index = seq_len(n),
            model = normalizePath(models, mustWork = TRUE),
            output_dir = normalizePath(out_dirs, mustWork = FALSE),
            weather = weathers,
            energyplus_exe = rep(normalizePath(fake_exe, mustWork = FALSE), n),
            design_day = rep(FALSE, n),
            annual = rep(FALSE, n),
            resources = resources
        )
        if (!is.null(case_names)) {
            data.table::set(jobs, NULL, "case_name", case_names)
        }
        list(
            jobs = jobs,
            options = list(
                num_parallel = 2L,
                echo = FALSE,
                epmacro = FALSE,
                expand_obj = FALSE,
                eso_to_ip = FALSE,
                readvars = FALSE,
                output = run__output_profile("default"),
                backend = backend,
                on_finish = on_finish,
                poll_ms = 1L
            )
        )
    }

    # 1. Control run with on_finish = NULL has no callback_error column
    st_null <- run_sim_event_loop(
        build_state(
            c(m1, m2),
            list(epw, NULL),
            c(shared_dir, shared_dir),
            resources = list(res_file, NULL),
            on_finish = NULL
        ),
        adapter = make_on_finish_adapter(
            exit_map = list(case_a = 0L, case_b = 1L)
        )
    )
    dt_null <- post_process_sim_state(st_null)
    expect_false("callback_error" %in% names(dt_null))

    # 2. Streaming run: payload contract, output-only case$files (safe unlink in shared dir),
    # return value discard, post-hook resync, and options$on_finish cleared.
    seen <- list()
    st_ok <- run_sim_event_loop(
        build_state(
            c(m1, m2),
            list(epw, NULL),
            c(shared_dir, shared_dir),
            case_names = c("alpha", "beta"),
            resources = list(res_file, NULL),
            on_finish = function(case) {
                seen[[length(seen) + 1L]] <<- case
                # Deleting unlist(case$files) must NOT touch inputs or sibling outputs
                if (identical(case$name, "alpha")) {
                    unlink(case$files$sqlite, expand = FALSE)
                } else {
                    unlink(unlist(case$files), expand = FALSE)
                }
                # Return a large sentinel object that must be discarded
                list(sentinel = rep.int(99L, 1000L))
            }
        ),
        adapter = make_on_finish_adapter(
            exit_map = list(case_a = 0L, case_b = 1L)
        )
    )

    expect_null(st_ok$options$on_finish)
    expect_length(seen, 2L)
    expect_identical(
        vapply(seen, `[[`, character(1L), "name"),
        c("alpha", "beta")
    )
    expect_identical(
        vapply(seen, `[[`, character(1L), "status"),
        c("completed", "failed")
    )
    expect_identical(vapply(seen, `[[`, integer(1L), "exit_status"), c(0L, 1L))

    c1 <- seen[[1L]]
    expect_true(is.list(c1) && !is.object(c1))
    expect_identical(
        names(c1),
        c(
            "index",
            "name",
            "status",
            "exit_status",
            "idf",
            "epw",
            "output_dir",
            "files",
            "version",
            "energyplus",
            "start_time",
            "end_time",
            "stdout",
            "stderr",
            "backend"
        )
    )
    expect_identical(c1$index, 1L)
    expect_identical(c1$idf, normalizePath(m1, mustWork = FALSE))
    expect_identical(c1$epw, normalizePath(epw, mustWork = FALSE))
    expect_identical(c1$output_dir, normalizePath(shared_dir, mustWork = FALSE))
    expect_identical(c1$version, "25.1.0")
    expect_identical(c1$energyplus, normalizePath(fake_exe, mustWork = FALSE))
    expect_s3_class(c1$start_time, "POSIXct")
    expect_s3_class(c1$end_time, "POSIXct")
    expect_identical(c1$stdout, "out case_a")
    expect_identical(c1$stderr, "err case_a")
    expect_identical(c1$backend, "cli")
    # case$files has strictly output keys (no idf, epw, imf, resource)
    expect_false(any(c("idf", "epw", "imf", "resource") %in% names(c1$files)))
    expect_setequal(names(c1$files), c("err", "rdd", "sqlite"))
    expect_identical(
        c1$files$sqlite,
        normalizePath(file.path(c1$output_dir, "case_a.sql"), mustWork = FALSE)
    )

    c2 <- seen[[2L]]
    expect_true(is.na(c2$epw))
    expect_setequal(names(c2$files), c("err", "sqlite"))

    # Inputs and alpha's surviving outputs remain intact even after beta unlinked all case$files
    expect_true(file.exists(m1))
    expect_true(file.exists(m2))
    expect_true(file.exists(epw))
    expect_true(file.exists(res_file))
    expect_true(file.exists(file.path(shared_dir, "case_a.err")))
    expect_true(file.exists(file.path(shared_dir, "case_a.rdd")))
    expect_false(file.exists(file.path(shared_dir, "case_a.sql")))
    expect_false(file.exists(file.path(shared_dir, "case_b.sql")))
    expect_false(file.exists(file.path(shared_dir, "case_b.err")))

    # Post-hook disk resync updated result$file accurately while keeping input keys
    expect_true(is.na(st_ok$jobs$result[[1L]]$file$sqlite))
    expect_identical(st_ok$jobs$result[[1L]]$file$err, "case_a.err")
    expect_identical(st_ok$jobs$result[[1L]]$file$idf, "case_a.idf")
    expect_identical(st_ok$jobs$result[[1L]]$file$epw, "weather.epw")
    expect_identical(st_ok$jobs$result[[1L]]$file$resource, "sched.csv")
    expect_true(is.na(st_ok$jobs$result[[2L]]$file$sqlite))
    expect_true(is.na(st_ok$jobs$result[[2L]]$file$err))

    dt_ok <- post_process_sim_state(st_ok)
    expect_identical(tail(names(dt_ok), 1L), "callback_error")
    expect_identical(dt_ok$callback_error, c(NA_character_, NA_character_))

    # 3. API backend includes case$api and fires on "stopped" status
    seen_api <- list()
    st_api <- run_sim_event_loop(
        build_state(
            c(m1, m2),
            list(NULL, NULL),
            c(shared_dir, shared_dir),
            backend = "api",
            on_finish = function(case) {
                seen_api[[length(seen_api) + 1L]] <<- case
            }
        ),
        adapter = make_on_finish_adapter(
            exit_map = list(case_a = 0L, case_b = 0L),
            api_phase_map = list(case_a = "completed", case_b = "stopped")
        )
    )
    expect_length(seen_api, 2L)
    expect_identical(
        vapply(seen_api, `[[`, character(1L), "status"),
        c("completed", "stopped")
    )
    expect_identical(seen_api[[2L]]$backend, "api")
    expect_identical(seen_api[[2L]]$api$phase, "stopped")
    # Default name falls back to filename stem when case_name column is absent
    expect_identical(
        vapply(seen_api, `[[`, character(1L), "name"),
        c("case_a", "case_b")
    )
    dt_api <- post_process_sim_state(st_api)
    expect_identical(tail(names(dt_api), 2L), c("api", "callback_error"))

    # 4. Callback error isolation: case 1 throws after partial prune, case 2 still finishes
    seen_err <- character()
    expect_warning(
        st_err <- run_sim_event_loop(
            build_state(
                c(m1, m2),
                list(NULL, NULL),
                c(shared_dir, shared_dir),
                case_names = c("boom_case", "ok_case"),
                on_finish = function(case) {
                    seen_err <<- c(seen_err, case$name)
                    if (identical(case$name, "boom_case")) {
                        unlink(case$files$rdd, expand = FALSE)
                        stop("custom callback boom")
                    }
                }
            ),
            adapter = make_on_finish_adapter()
        ),
        regexp = "custom callback boom",
        class = "eplusr_warning_on_finish_error"
    )
    expect_identical(seen_err, c("boom_case", "ok_case"))
    dt_err <- post_process_sim_state(st_err)
    expect_identical(dt_err$status, c("completed", "completed"))
    expect_identical(dt_err$exit_status, c(0L, 0L))
    expect_identical(
        dt_err$callback_error,
        c("custom callback boom", NA_character_)
    )
    # Partial prune before callback error was still resynced; untouched sqlite stays recorded
    expect_true(is.na(st_err$jobs$result[[1L]]$file$rdd))
    expect_identical(st_err$jobs$result[[1L]]$file$sqlite, "case_a.sql")

    # 4b. options(warn = 2) must not escalate callback warning to abort remaining cases
    old_warn <- getOption("warn")
    on.exit(options(warn = old_warn), add = TRUE)
    options(warn = 2L)
    st_w2_in <- build_state(
        c(m1, m2),
        list(NULL, NULL),
        c(shared_dir, shared_dir),
        case_names = c("boom_w2", "ok_w2"),
        on_finish = function(case) {
            if (identical(case$name, "boom_w2")) {
                stop("warn2 marker")
            }
        }
    )
    st_w2_in$options$num_parallel <- 1L
    st_w2 <- run_sim_event_loop(st_w2_in, adapter = make_on_finish_adapter())
    options(warn = old_warn)
    dt_w2 <- post_process_sim_state(st_w2)
    expect_identical(dt_w2$status, c("completed", "completed"))
    expect_identical(dt_w2$exit_status, c(0L, 0L))
    expect_identical(dt_w2$callback_error, c("warn2 marker", NA_character_))

    # 5. Interrupt-induced terminated / cancelled cases never invoke on_finish
    called_int <- 0L
    st_int_in <- build_state(
        c(m1, m2),
        list(NULL, NULL),
        c(shared_dir, shared_dir),
        on_finish = function(case) {
            called_int <<- called_int + 1L
        }
    )
    st_int_in$options$num_parallel <- 1L
    tryCatch(
        run_sim_event_loop(
            st_int_in,
            adapter = make_on_finish_adapter(interrupt_on_poll = TRUE)
        ),
        interrupt = function(e) NULL
    )
    expect_identical(called_int, 0L)
    expect_identical(st_int_in$jobs$status, c("terminated", "cancelled"))

    # 6. run__failed_state() clears state$options$on_finish
    st_fail <- run__failed_state(
        build_state(
            c(m1),
            list(NULL),
            c(shared_dir),
            on_finish = function(case) NULL
        ),
        simpleError("early failure"),
        function(cond, dir, weather, term, ep_exe = NULL) {
            run__cli_failure(cond, dir, weather, term, eplus = ep_exe)
        }
    )
    expect_null(st_fail$options$on_finish)
})

test_that("run_multi() supports on_finish with wait = TRUE/FALSE and API stopped cases", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-run-multi-on-finish-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf_src <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    m1 <- file.path(root, "r1.idf")
    m2 <- file.path(root, "r2.idf")
    file.copy(idf_src, m1)
    file.copy(idf_src, m2)

    # 1. wait = TRUE streaming extraction + sqlite pruning + callback_error column
    seen_names <- character()
    res_sync <- run_multi(
        c(m1, m2),
        NULL,
        file.path(root, c("sync_1", "sync_2")),
        design_day = TRUE,
        echo = FALSE,
        output = "minimal",
        on_finish = function(case) {
            seen_names <<- c(seen_names, case$name)
            expect_true(file.exists(case$files$sqlite))
            unlink(case$files$sqlite, expand = FALSE)
        }
    )
    expect_setequal(seen_names, c("r1", "r2"))
    expect_identical(tail(names(res_sync), 1L), "callback_error")
    expect_identical(res_sync$callback_error, c(NA_character_, NA_character_))
    expect_false(file.exists(file.path(root, "sync_1", "r1.sql")))
    expect_false(file.exists(file.path(root, "sync_2", "r2.sql")))
    expect_true(file.exists(file.path(root, "sync_1", "r1.err")))

    # 2. wait = FALSE background streaming execution
    if (eplus_bg_has_formal("run_multi", "on_finish")) {
        marker_dir <- file.path(root, "bg_markers")
        dir.create(marker_dir, recursive = TRUE)
        proc <- run_multi(
            c(m1, m2),
            NULL,
            file.path(root, c("bg_1", "bg_2")),
            design_day = TRUE,
            wait = FALSE,
            echo = FALSE,
            output = "minimal",
            on_finish = local({
                mdir <- marker_dir
                function(case) {
                    writeLines(
                        c(
                            case$status,
                            as.character(file.exists(case$files$sqlite))
                        ),
                        file.path(mdir, paste0(case$name, ".done"))
                    )
                    unlink(case$files$sqlite, expand = FALSE)
                }
            })
        )
        on.exit(if (proc$is_alive()) proc$kill_tree(), add = TRUE)
        proc$wait(120000)
        expect_false(proc$is_alive())
        res_bg <- proc$get_result()
        expect_identical(res_bg$status, c("completed", "completed"))
        expect_identical(res_bg$callback_error, c(NA_character_, NA_character_))
        expect_true(all(file.exists(file.path(
            marker_dir,
            c("r1.done", "r2.done")
        ))))
        expect_identical(
            readLines(file.path(marker_dir, "r1.done")),
            c("completed", "TRUE")
        )
        expect_false(file.exists(file.path(root, "bg_1", "r1.sql")))
        expect_false(file.exists(file.path(root, "bg_2", "r2.sql")))
    }

    # 3. backend = "api" with controller stop invokes on_finish with status = "stopped" and case$api
    if (identical(Sys.getenv("_EPLUSR_RUN_API_TESTS_"), "true")) {
        fixture <- testrun__api_fixture()
        on.exit(
            unlink(fixture$directory, recursive = TRUE, expand = FALSE),
            add = TRUE
        )
        stop_setup <- function(api, state) {
            api$runtime$callback_begin_zone_timestep_after_init_heat_balance(
                state,
                function(s) {
                    api$runtime$stop_simulation(s)
                }
            )
        }
        seen_api <- list()
        res_api <- run_multi(
            rep(fixture$model, 2L),
            fixture$weather,
            output_dir = file.path(fixture$directory, c("api-1", "api-2")),
            backend = stop_setup,
            echo = FALSE,
            on_finish = function(case) {
                seen_api[[length(seen_api) + 1L]] <<- case
            }
        )
        expect_length(seen_api, 2L)
        expect_identical(
            vapply(seen_api, `[[`, character(1L), "status"),
            c("stopped", "stopped")
        )
        expect_identical(
            vapply(seen_api, `[[`, character(1L), "backend"),
            c("api", "api")
        )
        expect_identical(seen_api[[1L]]$api$phase, "stopped")
        expect_identical(seen_api[[2L]]$api$phase, "stopped")
        expect_identical(tail(names(res_api), 2L), c("api", "callback_error"))
        expect_identical(
            res_api$callback_error,
            c(NA_character_, NA_character_)
        )
    }
})

test_that("skip upfront validation works on run_multi()", {
    # Wrong logical length and NA logical abort upfront before file checks
    expect_error(
        run_multi(
            c("a.idf", "b.idf"),
            NULL,
            c(tempdir(), tempdir()),
            skip = TRUE
        ),
        class = "eplusr_error_skip"
    )
    expect_error(
        run_multi(
            c("a.idf", "b.idf"),
            NULL,
            c(tempdir(), tempdir()),
            skip = c(TRUE, NA)
        ),
        class = "eplusr_error_skip"
    )

    # Out-of-range, NA, or non-integer numeric indices abort upfront
    expect_error(
        run_multi(
            c("a.idf", "b.idf"),
            NULL,
            c(tempdir(), tempdir()),
            skip = 0L
        ),
        class = "eplusr_error_skip"
    )
    expect_error(
        run_multi(
            c("a.idf", "b.idf"),
            NULL,
            c(tempdir(), tempdir()),
            skip = 3L
        ),
        class = "eplusr_error_skip"
    )
    expect_error(
        run_multi(
            c("a.idf", "b.idf"),
            NULL,
            c(tempdir(), tempdir()),
            skip = c(1L, NA_integer_)
        ),
        class = "eplusr_error_skip"
    )
    expect_error(
        run_multi(
            c("a.idf", "b.idf"),
            NULL,
            c(tempdir(), tempdir()),
            skip = 1.5
        ),
        class = "eplusr_error_skip"
    )

    # Character case names are rejected clearly on run_multi()
    expect_error(
        run_multi(
            c("a.idf", "b.idf"),
            NULL,
            c(tempdir(), tempdir()),
            skip = "a"
        ),
        class = "eplusr_error_skip"
    )

    # Invalid types, zero-arg predicates, and non-scalar/NA predicate returns abort upfront
    expect_error(
        run_multi("a.idf", NULL, tempdir(), skip = list(TRUE)),
        class = "eplusr_error_skip"
    )
    expect_error(
        run_multi("a.idf", NULL, tempdir(), skip = function() TRUE),
        class = "eplusr_error_skip"
    )
    expect_error(
        run_multi("a.idf", NULL, tempdir(), skip = function(case) NA),
        class = "eplusr_error_skip"
    )
    expect_error(
        run_multi("a.idf", NULL, tempdir(), skip = function(case) {
            c(TRUE, FALSE)
        }),
        class = "eplusr_error_skip"
    )
    expect_error(
        run_multi("a.idf", NULL, tempdir(), skip = function(case) "yes"),
        class = "eplusr_error_skip"
    )
})

test_that("run_sim_event_loop() skips cases, scans disk outputs/.err version, omits on_finish, and handles all-skipped batches", {
    root <- tempfile("eplusr-skip-loop-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    d1 <- file.path(root, "case_1")
    d2 <- file.path(root, "case_2")
    dir.create(d1, recursive = TRUE)
    dir.create(d2, recursive = TRUE)

    m1 <- file.path(d1, "m1.idf")
    m2 <- file.path(d2, "m2.idf")
    writeLines("Version,25.1;", m2)
    # m1 is intentionally unmaterialized, while prior disk outputs exist in d1
    writeLines(
        c(
            "Program Version,EnergyPlus, Version 24.2.0-abcdef0123, YMD=2025.01.02 03:04",
            "   ************* EnergyPlus Completed Successfully-- 0 Warning; 0 Severe Errors;"
        ),
        file.path(d1, "m1.err")
    )
    writeLines("sql-placeholder", file.path(d1, "m1.sql"))

    fake_exe <- file.path(root, "fake_energyplus")
    file.create(fake_exe)

    launched <- character()
    make_skip_adapter <- function() {
        make_proc <- function(post_fn = NULL) {
            env <- new.env(parent = emptyenv())
            env$alive <- TRUE
            env$done <- FALSE
            env$res <- NULL
            env$is_alive <- function() env$alive
            env$wait <- function() {
                env$alive <- FALSE
                invisible(env)
            }
            env$get_exit_status <- function() 0L
            env$get_result <- function() {
                if (!env$done) {
                    env$done <- TRUE
                    env$res <- if (is.function(post_fn)) post_fn() else NULL
                }
                env$res
            }
            env$read_all_output_lines <- function() "ok"
            env$read_all_error_lines <- function() character()
            env$kill <- function() {
                env$alive <- FALSE
                TRUE
            }
            env$kill_tree <- function() {
                env$alive <- FALSE
                TRUE
            }
            env
        }
        list(
            pre_command = function(
                model,
                weather,
                output_dir,
                output_prefix,
                echo,
                eplus
            ) {
                model <- normalizePath(model, mustWork = TRUE)
                output_dir <- normalizePath(
                    output_dir %||% dirname(model),
                    mustWork = FALSE
                )
                list(
                    energyplus = eplus,
                    exectuable = eplus,
                    model = model,
                    weather = weather,
                    idf = NULL,
                    epw = NULL,
                    output_dir = output_dir,
                    output_prefix = output_prefix %||%
                        tools::file_path_sans_ext(basename(model))
                )
            },
            eplus_version = function(energyplus_exe) numeric_version("25.1.0"),
            EnergyPlus = function(
                model,
                weather,
                output_dir,
                output_prefix,
                output_suffix,
                wait,
                echo,
                annual,
                design_day,
                idd,
                eplus,
                backend = "cli"
            ) {
                launched <<- c(launched, output_prefix)
                proc <- make_proc(post_fn = function() {
                    out_names <- get_eplus_output_name(
                        output_prefix,
                        output_suffix
                    )
                    out_names <- out_names[
                        !names(out_names) %in%
                            c("epmidf", "epmdet", "expidf", "experr")
                    ]
                    files <- lapply(out_names, function(x) NA_character_)
                    err_f <- normalizePath(
                        file.path(output_dir, paste0(output_prefix, ".err")),
                        mustWork = FALSE
                    )
                    sql_f <- normalizePath(
                        file.path(output_dir, paste0(output_prefix, ".sql")),
                        mustWork = FALSE
                    )
                    writeLines("EnergyPlus Completed Successfully", err_f)
                    writeLines("sql-2", sql_f)
                    files$err <- err_f
                    files$sqlite <- sql_f
                    files
                })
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
            },
            poll = function(procs, ms) {
                for (p in procs) {
                    p$alive <- FALSE
                }
                invisible(NULL)
            }
        )
    }

    build_state <- function(skip_mask, on_finish = NULL, echo = FALSE) {
        jobs <- data.table::data.table(
            index = 1:2,
            model = c(m1, normalizePath(m2, mustWork = TRUE)),
            output_dir = normalizePath(c(d1, d2), mustWork = FALSE),
            weather = list(NULL, NULL),
            energyplus_exe = c(
                NA_character_,
                normalizePath(fake_exe, mustWork = FALSE)
            ),
            design_day = c(FALSE, FALSE),
            annual = c(FALSE, FALSE),
            resources = list(NULL, NULL)
        )
        list(
            jobs = jobs,
            options = list(
                num_parallel = 2L,
                echo = echo,
                epmacro = FALSE,
                expand_obj = FALSE,
                eso_to_ip = FALSE,
                readvars = FALSE,
                output = run__output_profile("default"),
                backend = "cli",
                on_finish = on_finish,
                skip = skip_mask,
                poll_ms = 1L
            )
        )
    }

    # 1. Mixed skipped + active: skipped case never invokes adapter or on_finish,
    #    disk scan populates existing outputs and parses version from .err
    cb_seen <- integer()
    st_mix <- run_sim_event_loop(
        build_state(
            c(TRUE, FALSE),
            on_finish = function(case) {
                cb_seen <<- c(cb_seen, case$index)
            },
            echo = TRUE
        ),
        adapter = make_skip_adapter()
    )
    expect_identical(launched, "m2")
    expect_identical(cb_seen, 2L)
    expect_identical(st_mix$jobs$status, c("skipped", "completed"))
    expect_identical(st_mix$jobs$exit_status, c(NA_integer_, 0L))
    expect_true(is.na(st_mix$jobs$start_time[[1L]]))
    expect_true(is.na(st_mix$jobs$end_time[[1L]]))
    expect_identical(
        st_mix$jobs$callback_error,
        c(NA_character_, NA_character_)
    )

    res1 <- st_mix$jobs$result[[1L]]
    expect_identical(as.character(res1$version), "24.2.0")
    expect_identical(res1$file$err, "m1.err")
    expect_identical(res1$file$sqlite, "m1.sql")
    expect_true(is.na(res1$file$rdd))
    expect_true(is.na(res1$file$idf))

    dt_mix <- post_process_sim_state(st_mix)
    expect_identical(dt_mix$status, c("skipped", "completed"))
    expect_identical(dt_mix$version, c("24.2.0", "25.1.0"))
    expect_identical(dt_mix$exit_status, c(NA_integer_, 0L))
    expect_true(is.na(dt_mix$epw[[1L]]))
    expect_identical(
        dt_mix$output_dir[[1L]],
        normalizePath(d1, mustWork = FALSE)
    )
    expect_identical(dt_mix$callback_error, c(NA_character_, NA_character_))

    # 2. All-skipped batch (0 queued) completes cleanly without launching adapter
    launched <- character()
    cb_seen <- integer()
    st_all <- run_sim_event_loop(
        build_state(
            c(TRUE, TRUE),
            on_finish = function(case) {
                cb_seen <<- c(cb_seen, case$index)
            }
        ),
        adapter = make_skip_adapter()
    )
    expect_identical(launched, character())
    expect_identical(cb_seen, integer())
    expect_identical(st_all$jobs$status, c("skipped", "skipped"))
    expect_identical(st_all$jobs$exit_status, c(NA_integer_, NA_integer_))
    expect_identical(
        st_all$jobs$callback_error,
        c(NA_character_, NA_character_)
    )

    # 3. run__failed_state() preserves already-skipped rows
    st_partial <- build_state(c(TRUE, FALSE))
    data.table::set(
        st_partial$jobs,
        NULL,
        c(
            "status",
            "exit_status",
            "result",
            "start_time",
            "end_time",
            "stdout",
            "stderr"
        ),
        list(
            c("skipped", "waiting"),
            c(NA_integer_, NA_integer_),
            list(res1, NULL),
            as.POSIXct(c(NA, NA)),
            as.POSIXct(c(NA, NA)),
            list(NULL, NULL),
            list(NULL, NULL)
        )
    )
    st_fail <- run__failed_state(
        st_partial,
        simpleError("boom"),
        function(cond, dir, weather, term, ep_exe = NULL) {
            run__cli_failure(cond, dir, weather, term, eplus = ep_exe)
        }
    )
    expect_identical(st_fail$jobs$status, c("skipped", "failed"))
    expect_identical(st_fail$jobs$result[[1L]]$file$err, "m1.err")
})

test_that("run_multi() supports skip forms, disk-scan .err version, all-skipped wait = TRUE/FALSE, and on_finish non-triggering", {
    skip_on_cran()
    if (!is_avail_eplus(LATEST_EPLUS_VER)) {
        skip("Latest EnergyPlus is not installed.")
    }

    root <- tempfile("eplusr-run-multi-skip-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    idf_src <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    m1 <- file.path(root, "s1.idf")
    m2 <- file.path(root, "s2.idf")
    file.copy(idf_src, m1)
    file.copy(idf_src, m2)
    out_dirs <- file.path(root, c("out_1", "out_2"))

    # 1. Initial run creates real EnergyPlus outputs for case 1 only (skip case 2 by integer index)
    cb_1 <- character()
    res_1 <- run_multi(
        c(m1, m2),
        NULL,
        out_dirs,
        design_day = TRUE,
        echo = FALSE,
        output = "minimal",
        on_finish = function(case) {
            cb_1 <<- c(cb_1, case$name)
        },
        skip = c(2L, 2L)
    )
    expect_identical(cb_1, "s1")
    expect_identical(res_1$status, c("completed", "skipped"))
    expect_identical(res_1$exit_status, c(0L, NA_integer_))
    expect_identical(res_1$callback_error, c(NA_character_, NA_character_))
    expect_true(file.exists(file.path(out_dirs[[1L]], "s1.err")))
    expect_false(file.exists(file.path(out_dirs[[2L]], "s2.err")))

    # 2. Predicate skip sees pre-run case contract and skips case 1 (scanning existing .err version)
    seen_pred <- list()
    cb_2 <- character()
    res_2 <- run_multi(
        c(m1, m2),
        NULL,
        out_dirs,
        design_day = TRUE,
        echo = FALSE,
        output = "minimal",
        on_finish = function(case) {
            cb_2 <<- c(cb_2, case$name)
        },
        skip = function(case) {
            seen_pred[[case$index]] <<- case
            file.exists(file.path(
                case$output_dir,
                paste0(case$output_prefix, ".err")
            ))
        }
    )
    expect_length(seen_pred, 2L)
    expect_identical(
        names(seen_pred[[1L]]),
        c("index", "name", "idf", "epw", "output_dir", "output_prefix")
    )
    expect_identical(seen_pred[[1L]]$name, "s1")
    expect_identical(seen_pred[[1L]]$output_prefix, "s1")
    expect_identical(cb_2, "s2")
    expect_identical(res_2$status, c("skipped", "completed"))
    expect_identical(res_2$exit_status, c(NA_integer_, 0L))
    expect_identical(res_2$version[[1L]], res_1$version[[1L]])
    expect_true(is.na(res_2$start_time[[1L]]))
    expect_true(is.na(res_2$end_time[[1L]]))

    # 3. All-skipped batch under wait = TRUE returns data.table immediately
    res_all_sync <- run_multi(
        c(m1, m2),
        NULL,
        out_dirs,
        design_day = TRUE,
        wait = TRUE,
        echo = FALSE,
        skip = c(TRUE, TRUE)
    )
    expect_s3_class(res_all_sync, "data.table")
    expect_identical(res_all_sync$status, c("skipped", "skipped"))
    expect_identical(res_all_sync$exit_status, c(NA_integer_, NA_integer_))
    expect_identical(res_all_sync$version, rep(res_1$version[[1L]], 2L))

    # 4. All-skipped batch under wait = FALSE returns r_process and evaluates
    #    skip predicate upfront in caller process (even when capturing a connection)
    if (eplus_bg_has_formal("run_multi", "skip")) {
        con <- textConnection("upfront")
        on.exit(close(con), add = TRUE)
        pred_calls <- 0L
        proc <- run_multi(
            c(m1, m2),
            NULL,
            out_dirs,
            design_day = TRUE,
            wait = FALSE,
            echo = FALSE,
            skip = function(case) {
                pred_calls <<- pred_calls + 1L
                isOpen(con)
            }
        )
        on.exit(if (proc$is_alive()) proc$kill_tree(), add = TRUE)
        expect_identical(pred_calls, 2L)
        expect_s3_class(proc, "r_process")
        proc$wait(60000)
        expect_false(proc$is_alive())
        res_all_bg <- proc$get_result()
        expect_s3_class(res_all_bg, "data.table")
        expect_identical(res_all_bg$status, c("skipped", "skipped"))
        expect_identical(res_all_bg$exit_status, c(NA_integer_, NA_integer_))
    }
})

test_that("skip guards shared-dir outputs, all-skipped duplicate weather, integerish rounding, and large bg batches", {
    root <- tempfile("eplusr-skip-guards-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE, expand = FALSE), add = TRUE)

    # 1. Integerish floating-point skip index rounds cleanly (2 - 1e-9 skips case 2, not case 1)
    m_a <- file.path(root, "A.idf")
    m_b <- file.path(root, "B.idf")
    writeLines("Version,25.1;", m_a)
    writeLines("Version,25.1;", m_b)
    mask_round <- run__resolve_skip(
        skip = 2 - 1e-9,
        models = c(m_a, m_b),
        weathers = NULL,
        output_dirs = c(root, root)
    )
    expect_identical(mask_round, c(FALSE, TRUE))

    # 2. All-skipped batch sharing output_dir with duplicate weather basenames succeeds
    w_dir1 <- file.path(root, "city1")
    w_dir2 <- file.path(root, "city2")
    shared_all <- file.path(root, "shared_all")
    dir.create(w_dir1)
    dir.create(w_dir2)
    dir.create(shared_all)
    w1 <- file.path(w_dir1, "weather.epw")
    w2 <- file.path(w_dir2, "weather.epw")
    writeLines("LOCATION,City1;", w1)
    writeLines("LOCATION,City2;", w2)
    writeLines(
        "Program Version,EnergyPlus, Version 23.2.0-7636e6b3e9, YMD=2026.01.01 00:00,",
        file.path(shared_all, "A.err")
    )
    writeLines(
        "Program Version,EnergyPlus, Version 24.1.0-9d7789a3ac, YMD=2026.01.01 00:00,",
        file.path(shared_all, "B.err")
    )
    res_dup_w <- run_multi(
        c(m_a, m_b),
        c(w1, w2),
        output_dir = c(shared_all, shared_all),
        wait = TRUE,
        echo = FALSE,
        skip = c(TRUE, TRUE)
    )
    expect_identical(res_dup_w$status, c("skipped", "skipped"))
    expect_identical(res_dup_w$version, c("23.2.0", "24.1.0"))
    expect_identical(
        res_dup_w$epw,
        normalizePath(c(w1, w2), mustWork = TRUE)
    )

    # 3. Shared-dir active case cannot overwrite or delete skipped sibling's existing output
    dir_col <- file.path(root, "shared_collision")
    dir.create(dir_col)
    m_act <- file.path(dir_col, "A.idf")
    m_skp <- file.path(dir_col, "AMeter.idf")
    writeLines("Version,25.1;", m_act)
    writeLines("Version,25.1;", m_skp)
    skp_csv <- file.path(dir_col, "AMeter.csv")
    writeLines("skipped-meter-var-content", skp_csv)
    fake_exe <- file.path(root, "fake_ep")
    file.create(fake_exe)

    make_done_p <- function(post_fn) {
        p <- new.env(parent = emptyenv())
        p$alive <- TRUE
        p$done <- FALSE
        p$res <- NULL
        p$is_alive <- function() p$alive
        p$wait <- function() {
            p$alive <- FALSE
            invisible(p)
        }
        p$get_exit_status <- function() 0L
        p$get_result <- function() {
            if (!p$done) {
                p$done <- TRUE
                p$res <- list(
                    file = post_fn(),
                    run = list(
                        stdout = character(),
                        stderr = character(),
                        end_time = current()
                    )
                )
            }
            p$res
        }
        p$kill <- function() {
            p$alive <- FALSE
            TRUE
        }
        p$kill_tree <- function() {
            p$alive <- FALSE
            TRUE
        }
        p
    }
    col_adapter <- list(
        pre_command = function(
            model,
            weather,
            output_dir,
            output_prefix,
            echo,
            eplus,
            resources = NULL
        ) {
            list(
                energyplus = eplus,
                model = normalizePath(model, mustWork = TRUE),
                weather = NULL,
                output_dir = normalizePath(output_dir, mustWork = TRUE),
                output_prefix = output_prefix %||%
                    tools::file_path_sans_ext(basename(model))
            )
        },
        eplus_version = function(energyplus_exe) numeric_version("25.1.0"),
        EnergyPlus = function(
            model,
            weather,
            output_dir,
            output_prefix,
            output_suffix,
            wait,
            echo,
            annual,
            design_day,
            idd,
            eplus,
            env = NULL
        ) {
            list(
                file = NULL,
                run = list(
                    process = make_done_p(function() {
                        err <- file.path(
                            output_dir,
                            paste0(output_prefix, ".err")
                        )
                        mtr <- file.path(
                            output_dir,
                            paste0(output_prefix, ".mtr")
                        )
                        writeLines("ok", err)
                        writeLines("mtr", mtr)
                        list(
                            idf = model,
                            epw = NA_character_,
                            err = err,
                            mtr = mtr
                        )
                    }),
                    exit_status = NULL,
                    stdout = NULL,
                    stderr = NULL,
                    start_time = current(),
                    end_time = NULL
                )
            )
        },
        ReadVarsESO = function(
            eso,
            output_dir,
            output_prefix,
            output_suffix,
            wait,
            echo,
            eplus,
            env = NULL
        ) {
            list(
                file = NULL,
                run = list(
                    process = make_done_p(function() {
                        # Active A.idf produces AMeter.csv which collides with skipped AMeter.idf's AMeter.csv
                        out_csv <- file.path(
                            output_dir,
                            paste0(output_prefix, "Meter.csv")
                        )
                        writeLines("active-overwrote", out_csv)
                        list(
                            eso = NA_character_,
                            mtr = eso,
                            variable = NA_character_,
                            meter = out_csv,
                            rvaudit = NA_character_
                        )
                    }),
                    exit_status = NULL,
                    stdout = NULL,
                    stderr = NULL,
                    start_time = current(),
                    end_time = NULL
                )
            )
        },
        poll = function(procs, ms) {
            for (p in procs) {
                p$wait()
            }
            rep("ready", length(procs))
        }
    )
    st_col <- list(
        jobs = data.table(
            index = 1:2,
            model = normalizePath(c(m_act, m_skp), mustWork = TRUE),
            output_dir = normalizePath(c(dir_col, dir_col), mustWork = TRUE),
            weather = list(NULL, NULL),
            energyplus_exe = rep(normalizePath(fake_exe, mustWork = FALSE), 2L),
            design_day = c(TRUE, TRUE),
            annual = c(FALSE, FALSE),
            resources = list(NULL, NULL)
        ),
        options = list(
            num_parallel = 1L,
            echo = FALSE,
            epmacro = FALSE,
            expand_obj = FALSE,
            eso_to_ip = FALSE,
            readvars = TRUE,
            output = run__output_profile("default"),
            backend = "cli",
            skip = c(FALSE, TRUE),
            poll_ms = 1L
        )
    )
    expect_error(
        run_sim_event_loop(st_col, adapter = col_adapter),
        class = "eplusr_error_output_file_collision"
    )
    # Skipped sibling's AMeter.csv must survive untouched
    expect_identical(readLines(skp_csv), "skipped-meter-var-content")

    # 3b. Reusing an empty prior_results entry for skipped case 2 still discovers
    #     restored AMeter.csv on disk and registers it in state$claimed_outputs
    st_col_prior <- list(
        jobs = data.table(
            index = 1:2,
            model = normalizePath(c(m_act, m_skp), mustWork = TRUE),
            output_dir = normalizePath(c(dir_col, dir_col), mustWork = TRUE),
            weather = list(NULL, NULL),
            energyplus_exe = rep(normalizePath(fake_exe, mustWork = FALSE), 2L),
            design_day = c(TRUE, TRUE),
            annual = c(FALSE, FALSE),
            resources = list(NULL, NULL)
        ),
        options = st_col$options,
        prior_results = list(
            NULL,
            list(
                result = list(
                    output_dir = normalizePath(dir_col, mustWork = TRUE),
                    file = list(csv = NA_character_, err = NA_character_)
                ),
                start_time = as.POSIXct(NA),
                end_time = as.POSIXct(NA),
                energyplus_exe = NA_character_
            )
        )
    )
    expect_error(
        run_sim_event_loop(st_col_prior, adapter = col_adapter),
        class = "eplusr_error_output_file_collision"
    )
    expect_identical(readLines(skp_csv), "skipped-meter-var-content")

    # 4. Large all-skipped run_multi(wait = FALSE) completes fast without pipe deadlock
    #    and cleans up temp stdout/stderr stream files when the process object is GC'd
    skip_on_cran()
    if (eplus_bg_has_formal("run_multi", "skip")) {
        n_big <- 1100L
        big_models <- rep(m_a, n_big)
        big_dirs <- file.path(
            root,
            "big_multi",
            sprintf("c_%04d", seq_len(n_big))
        )
        for (do_echo in c(FALSE, TRUE)) {
            proc <- run_multi(
                big_models,
                NULL,
                output_dir = big_dirs,
                wait = FALSE,
                echo = do_echo,
                skip = rep.int(TRUE, n_big)
            )
            on.exit(
                if (exists("proc", inherits = FALSE) && proc$is_alive()) {
                    proc$kill_tree()
                },
                add = TRUE
            )
            stream_files <- if (do_echo) {
                c(proc$get_output_file(), proc$get_error_file())
            } else {
                character()
            }
            proc$wait(15000)
            expect_false(proc$is_alive(), info = paste("echo =", do_echo))
            res_big <- proc$get_result()
            expect_identical(nrow(res_big), n_big)
            expect_true(all(res_big$status == "skipped"))
            if (do_echo) {
                expect_length(stream_files, 2L)
                expect_true(any(file.exists(stream_files)))
                rm(proc)
                gc()
                expect_false(any(file.exists(stream_files)))
            }
        }
    }

    # 5. Active run_multi() source symlink presents identical canonical identity to
    #    both skip(case) and on_finish(case)
    if (!is_windows() && is_avail_eplus(LATEST_EPLUS_VER)) {
        sym_root <- file.path(root, "multi_src_sym")
        out_sym <- file.path(sym_root, "out")
        dir.create(out_sym, recursive = TRUE)
        real_idf <- file.path(sym_root, "Real.idf")
        alias_idf <- file.path(sym_root, "Alias.idf")
        file.copy(
            path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"),
            real_idf
        )
        if (
            isTRUE(tryCatch(
                file.symlink(real_idf, alias_idf),
                warning = function(w) FALSE,
                error = function(e) FALSE
            ))
        ) {
            skip_seen <- NULL
            finish_seen <- NULL
            res_sym <- run_multi(
                model = alias_idf,
                weather = NULL,
                output_dir = out_sym,
                echo = FALSE,
                output = "bare",
                skip = function(case) {
                    skip_seen <<- case
                    FALSE
                },
                on_finish = function(case) {
                    finish_seen <<- case
                }
            )
            real_norm <- normalizePath(real_idf, mustWork = TRUE)
            expect_identical(skip_seen$idf, real_norm)
            expect_identical(skip_seen$name, "Real")
            expect_identical(skip_seen$output_prefix, "Real")
            expect_identical(finish_seen$idf, real_norm)
            expect_identical(finish_seen$name, "Real")
            expect_identical(basename(finish_seen$files$err), "Real.err")
            expect_identical(res_sym$idf, real_norm)
        }
    }
})
