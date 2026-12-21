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
                fail_this <- identical(output_prefix, "case_04")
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
                num_parallel = 4L,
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

        # 7 cases x 3 stages + 1 failed case x 2 stages = 23 real processx processes
        expect_equal(length(stage_procs), 23L)
        expect_equal(
            res_state$jobs$status,
            c(rep("completed", 3L), "failed", rep("completed", 4L))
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
    test_that("API backend setup is portable and rejects native ownership across workers", {
        skip_on_cran()
        expect_identical(
            run__backend("cli"),
            list(engine = "cli", setup = NULL)
        )
        expect_identical(
            run__backend("api"),
            list(engine = "api", setup = NULL)
        )
        expect_error(run__backend("other"), "backend")
        for (invalid in list(
            NULL,
            NA_character_,
            character(),
            c("cli", "api"),
            "a",
            "CLI",
            1,
            list(),
            new.env()
        )) {
            expect_error(run__backend(invalid), "backend")
        }
        ordinary <- local({
            config <- data.table(target = 21)
            function(api, state) config$target
        })
        expect_identical(run__backend(ordinary)$engine, "api")
        native <- local({
            state <- structure(new.env(), class = "EnergyPlusState")
            function(api, current) state
        })
        expect_error(run__backend(native), "live objects")
        skip_if_not_installed("rdyncall")
        pointer <- local({
            value <- rdyncall::as.externalptr(integer(1L))
            function(api, state) value
        })
        expect_error(run__backend(pointer), "live objects")
        expect_null(run__api_version(numeric_version("26.1")))
        expect_null(run__api_version(numeric_version("26.2")))
        expect_null(run__api_version(numeric_version("25.2")))
        expect_error(run__api_version(numeric_version("9.3")), "installation")
    })

    test_that("API workers clean up on completion, stops, setup and callback conditions", {
        skip_on_cran()
        phase <- "completed"
        stopped <- FALSE
        closed <- 0L
        fake <- list(
            info = function() {
                list(
                    version = "26.1.0-test",
                    api_version = "0.2",
                    library = "test-library",
                    pid = Sys.getpid()
                )
            },
            state_manager = list(
                new_state = function() {
                    # Host callback registration keeps its retention record on the owning state.
                    state <- new.env(parent = emptyenv())
                    attr(state, "entry") <- list2env(
                        list(callback_records = list()),
                        parent = emptyenv()
                    )
                    state
                },
                status = function(state) {
                    list(
                        phase = if (stopped) "closed" else phase,
                        stop_reason = if (stopped) "callback_error" else NULL,
                        exit_code = 0L
                    )
                }
            ),
            runtime = list(
                set_console_output_status = function(...) NULL,
                callback_begin_zone_timestep_before_init_heat_balance = function(
                    state,
                    f
                ) {
                    # Mirror registration without entering a native engine in lifecycle-only checks.
                    entry <- attr(state, "entry")
                    entry$callback_records[[
                        length(entry$callback_records) + 1L
                    ]] <- new.env(parent = emptyenv())
                    invisible(NULL)
                },
                run_energyplus = function(...) {
                    if (stopped) {
                        stop("callback failure")
                    }
                    0L
                }
            ),
            close = function() {
                closed <<- closed + 1L
                invisible(NULL)
            }
        )
        local_mocked_bindings(eplus_api = function(directory) fake)
        result <- run__api_engine("test", "model.idf")
        expect_identical(result$exit_status, 0L)
        expect_identical(result$api$phase, "completed")
        expect_identical(result$api$library, "test-library")
        phase <- "stopped"
        expect_identical(run__api_engine("test", "model.idf")$exit_status, 1L)
        expect_identical(
            run__api_engine("test", "model.idf")$api$native_exit_status,
            0L
        )
        setup <- function(api, state) stop("setup failure")
        result <- run__api_engine("test", "model.idf", setup)
        expect_identical(result$api$stop_reason, "setup_error")
        expect_match(result$api$error$message, "setup failure")
        stopped <- TRUE
        result <- run__api_engine("test", "model.idf")
        expect_identical(result$api$stop_reason, "callback_error")
        expect_identical(result$api$phase, "failed")
        expect_identical(result$api$state_phase, "closed")
        interrupt <- function(api, state) {
            stop(structure(
                list(message = "interrupt", call = NULL),
                class = c("interrupt", "condition")
            ))
        }
        result <- run__api_engine("test", "model.idf", interrupt)
        expect_identical(result$exit_status, 130L)
        expect_identical(result$api$stop_reason, "interrupt")
        expect_equal(closed, 6L)
        # Unexpected native unwinds retain quarantine rather than claiming normal state disposal.
        fake$state_manager$status <- function(state) {
            list(
                phase = "quarantined",
                stop_reason = "unexpected_unwind",
                exit_code = NULL
            )
        }
        result <- run__api_engine("test", "model.idf")
        expect_identical(result$api$phase, "quarantined")
        expect_identical(result$api$state_phase, "quarantined")
        expect_true(is.na(result$api$native_exit_status))
        local_mocked_bindings(eplus_api = function(directory) {
            stop("missing bridge")
        })
        result <- run__api_engine("test", "model.idf")
        expect_identical(result$api$stop_reason, "load_error")
        expect_match(result$api$error$message, "missing bridge")
    })

    test_that("API command runners retain process output and diagnose dead workers", {
        skip_on_cran()
        failure <- FALSE
        local_mocked_bindings(run_command = function(command, args, ...) {
            expect_equal(args$directory, "test")
            list(
                exit_status = 0L,
                stdout = "native output",
                stderr = character(),
                process = list(
                    get_result = function() {
                        if (failure) {
                            stop("worker crashed")
                        }
                        list(
                            exit_status = 0L,
                            api = list(phase = "completed", error = NULL)
                        )
                    }
                )
            )
        })
        result <- run__api_command("test", "model.idf", tempdir(), FALSE, NULL)
        expect_equal(result$stdout, "native output")
        expect_equal(result$api$phase, "completed")
        failure <- TRUE
        result <- run__api_command("test", "model.idf", tempdir(), FALSE, NULL)
        expect_equal(result$exit_status, 1L)
        expect_equal(result$api$stop_reason, "worker_error")
        expect_match(result$stderr, "worker crashed")
    })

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

    test_that("API setup snapshots lexical data and recursive helpers without unrelated native captures", {
        skip_on_cran()
        expect_null(run__prepare_setup(NULL))
        expect_identical(run__prepare_setup(sum), sum)
        expect_identical(run__prepare_setup(stats::median), stats::median)
        setup <- local({
            config <- data.table(target = 21)
            unrelated <- structure(new.env(), class = "EnergyPlusState")
            countdown <- function(n) {
                if (n == 0L) config$target else countdown(n - 1L)
            }
            function(api, state) countdown(3L)
        })
        expect_identical(run__backend(setup)$engine, "api")
        frozen <- run__prepare_setup(setup)
        portable <- unserialize(serialize(frozen, NULL))
        expect_equal(portable(NULL, NULL), 21)
        expect_false(exists("unrelated", environment(frozen), inherits = FALSE))
        environment(setup)$config <- data.table(target = 30)
        expect_equal(frozen(NULL, NULL), 21)

        cyclic <- local({
            config <- new.env(parent = emptyenv())
            config$self <- config
            config$target <- 22
            function(api, state) config$target
        })
        expect_identical(run__backend(cyclic)$engine, "api")
        expect_equal(
            unserialize(serialize(run__prepare_setup(cyclic), NULL))(
                NULL,
                NULL
            ),
            22
        )

        attributed <- local({
            config <- structure(
                1,
                owner = structure(new.env(), class = "EnergyPlusState")
            )
            function(api, state) config
        })
        expect_error(run__backend(attributed), "live objects")
    })

    test_that("unavailable API pipeline results keep explicit failure and termination semantics", {
        skip_on_cran()
        process <- list(get_result = function() stop("pipeline lost"))
        failed <- run__api_collect(process, tempdir(), "weather.epw")
        expect_identical(failed$api$stop_reason, "worker_error")
        expect_identical(failed$file$epw, "weather.epw")
        terminated <- run__api_collect(process, tempdir(), NULL, TRUE)
        expect_identical(terminated$api$phase, "terminated")
        expect_identical(terminated$api$stop_reason, "process_terminated")
        expect_true(is.na(terminated$api$native_exit_status))
        state <- list(
            jobs = data.table(
                model = "model.idf",
                weather = list(NULL),
                output_dir = tempdir(),
                energyplus_exe = file.path(tempdir(), "energyplus"),
                index = 1L
            ),
            options = list(backend = "api")
        )
        interrupted <- run__api_failed_state(state, simpleError("lost"), TRUE)
        expect_identical(interrupted$jobs$status, "terminated")
        expect_identical(
            interrupted$jobs$result[[1L]]$api$stop_reason,
            "process_terminated"
        )
        failed <- run__api_failed_state(state, simpleError("crashed"))
        expect_identical(failed$jobs$status, "failed")
        expect_identical(failed$jobs$result[[1L]]$api$phase, "failed")
    })

    test_that("API setup rejects native objects in captured environment parent chains", {
        skip_on_cran()
        setup <- local({
            parent <- new.env(parent = emptyenv())
            parent$owner <- structure(
                new.env(parent = emptyenv()),
                class = "EnergyPlusState"
            )
            config <- new.env(parent = parent)
            config$target <- 22
            function(api, state) config$target
        })
        expect_error(run__backend(setup), "live objects")
        pointer <- local({
            parent <- new.env(parent = emptyenv())
            parent$pointer <- new("externalptr")
            config <- new.env(parent = parent)
            function(api, state) config
        })
        expect_error(run__backend(pointer), "live objects")
    })

    test_that("API tree shutdown remains bounded and reports failures explicitly", {
        skip_on_cran()
        # Keep this external-process seam isolated; actual descendants are checked below.
        local_mocked_bindings(
            ps_children = function(...) list(),
            .package = "ps"
        )
        calls <- character()
        process <- list(
            get_pid = function() Sys.getpid(),
            kill_tree = function() calls <<- c(calls, "tree"),
            wait = function(timeout) {
                expect_identical(timeout, 1000)
                calls <<- c(calls, "wait")
            },
            is_alive = function() FALSE
        )
        expect_true(run__api_kill(process))
        expect_identical(calls, c("tree", "wait"))
        process$kill_tree <- function() stop("kill denied")
        expect_false(run__api_kill(process))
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

    test_that("synchronous API command conditions reap the worker tree before rethrow", {
        skip_on_cran()
        # The external process fake owns no descendants; keep the real process tree outside this seam.
        local_mocked_bindings(
            ps_children = function(...) list(),
            .package = "ps"
        )
        alive <- TRUE
        reaped <- FALSE
        condition <- simpleError("foreground pipe failure")
        local_mocked_bindings(
            r_bg = function(..., supervise) {
                expect_true(supervise)
                list(
                    # Supply the external process identity used before bounded tree cleanup.
                    get_pid = function() Sys.getpid(),
                    is_alive = function() alive,
                    poll_io = function(...) stop(condition),
                    kill_tree = function() {
                        alive <<- FALSE
                        reaped <<- TRUE
                    },
                    wait = function(...) invisible(NULL)
                )
            },
            .package = "callr"
        )
        caught <- tryCatch(
            run_command(
                function() NULL,
                wd = tempdir(),
                wait = TRUE,
                echo = FALSE,
                call_r = TRUE,
                kill_tree = TRUE
            ),
            error = identity
        )
        expect_identical(caught, condition)
        expect_true(reaped)
        expect_false(alive)
    })

    test_that("empty failure messages retain API diagnostics and single-case columns", {
        skip_on_cran()
        failure <- run__api_failure(simpleError(""), tempdir(), NULL)
        expect_identical(failure$run$stderr, "Simulation pipeline failed.")
        expect_identical(failure$api$phase, "failed")
        condition <- structure(
            list(call = NULL),
            class = c("interrupt", "condition")
        )
        result <- run__api_failure(condition, tempdir(), NULL, TRUE)
        expect_match(result$run$stderr, "interrupted")
        state <- list(
            jobs = data.table(
                model = "m.idf",
                weather = list(NULL),
                output_dir = tempdir(),
                energyplus_exe = "energyplus",
                index = 1L
            ),
            options = list(backend = "api")
        )
        result <- run__api_failed_state(state, condition, TRUE)
        expect_true(all(c("stdout", "stderr") %in% names(result$jobs)))
        expect_match(result$jobs$stderr[[1L]], "interrupted")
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

    # A frame can be both a function's lexical scope and an explicit environment with active fields.
    test_that("API setup freezing preserves active bindings, globals, attributes, cycles, and replacement roots", {
        skip_on_cran()

        # 1. Shared active bindings between lexical and explicit environments
        holder <- new.env(parent = baseenv())
        makeActiveBinding(
            "value",
            local({
                count <- 0L
                function(value) {
                    if (missing(value)) {
                        count <<- count + 1L
                        count
                    } else {
                        count <<- value
                    }
                }
            }),
            holder
        )
        fun <- function() value
        environment(fun) <- holder
        recipe <- local({
            afun <- fun
            zdata <- holder
            function() list(afun = afun, zdata = zdata)
        })
        frozen <- run__prepare_setup(recipe)()
        expect_identical(environment(frozen$afun), frozen$zdata)
        expect_true(bindingIsActive("value", frozen$zdata))
        expect_identical(frozen$afun(), 1L)
        expect_identical(frozen$zdata$value, 2L)
        frozen$zdata$value <- 10L
        expect_identical(frozen$afun(), 11L)
        expect_identical(holder$value, 1L)

        # 2. Explicit environments preserve frozen global parent bindings
        assign(".eplusr_freeze_test_value", 7L, globalenv())
        on.exit(
            rm(".eplusr_freeze_test_value", envir = globalenv()),
            add = TRUE
        )
        g_holder <- new.env(parent = globalenv())
        g_fun <- function() .eplusr_freeze_test_value
        environment(g_fun) <- g_holder
        g_recipe <- local({
            afun <- g_fun
            zdata <- g_holder
            function() list(afun = afun, zdata = zdata)
        })
        g_frozen <- run__prepare_setup(g_recipe)
        assign(".eplusr_freeze_test_value", 99L, globalenv())
        g_val <- unserialize(serialize(g_frozen, NULL))()
        expect_identical(environment(g_val$afun), g_val$zdata)
        expect_identical(g_val$afun(), 7L)

        # 3. Helpers in ordinary object attributes, direct & deferred metadata cycles, and methods in own env
        amount <- 7L
        helper <- function() amount
        a_holder <- new.env(parent = baseenv())
        a_holder$self <- a_holder
        attr(a_holder, "helper") <- helper
        container <- structure(
            list(
                a_holder,
                structure(1L, helper = helper),
                structure(function() NULL, helper = helper)
            ),
            helper = helper
        )
        run__check_setup(function() container)
        a_frozen <- run__prepare_setup(function() container)

        m_env <- new.env(parent = baseenv())
        cyc_helper <- structure(function() amount, metadata = m_env)
        m_env$helper <- cyc_helper
        cyc_frozen <- run__prepare_setup(function() cyc_helper)

        d_holder <- new.env(parent = baseenv())
        sibling <- function() d_helper
        environment(sibling) <- d_holder
        d_helper <- structure(function() amount, sibling = sibling)
        d_holder$d_helper <- d_helper
        d_frozen <- run__prepare_setup(function() d_helper)

        obj <- new.env(parent = baseenv())
        obj$value <- 7L
        obj$read <- function() value
        environment(obj$read) <- obj
        obj_frozen <- run__prepare_setup(function() obj)

        amount <- 99L
        obj$value <- 99L

        a_val <- unserialize(serialize(a_frozen, NULL))()
        expect_identical(attr(a_val, "helper")(), 7L)
        expect_identical(attr(a_val[[1L]], "helper")(), 7L)
        expect_identical(attr(a_val[[2L]], "helper")(), 7L)
        expect_identical(attr(a_val[[3L]], "helper")(), 7L)
        expect_identical(a_val[[1L]]$self, a_val[[1L]])
        expect_identical(attr(a_val, "helper"), attr(a_val[[1L]], "helper"))
        expect_identical(helper(), 99L)

        cyc_val <- unserialize(serialize(cyc_frozen, NULL))()
        expect_identical(cyc_val(), 7L)
        expect_identical(attr(cyc_val, "metadata")$helper(), 7L)
        expect_identical(
            attr(attr(cyc_val, "metadata")$helper, "metadata"),
            attr(cyc_val, "metadata")
        )

        d_val <- unserialize(serialize(d_frozen, NULL))()
        second <- attr(d_val, "sibling")()
        third <- attr(second, "sibling")()
        expect_identical(d_val(), 7L)
        expect_identical(second(), 7L)
        expect_identical(third(), 7L)
        expect_identical(d_val, second)
        expect_identical(second, third)

        obj_val <- unserialize(serialize(obj_frozen, NULL))()
        expect_identical(environment(obj_val$read), obj_val)
        expect_identical(obj_val$read(), 7L)
        obj_val$value <- 8L
        expect_identical(obj_val$read(), 8L)
        expect_identical(obj$value, 99L)

        # 4. Replacement roots, omitted indices, and live native-object rejection
        r_helper <- new.env(parent = emptyenv())
        r_helper$n <- 0L
        code <- function(argument) {
            local <- list()
            local$field <- 1
            for (index in 1:2) {
                r_helper$n <- r_helper$n + index
            }
            matrix <- matrix(1:4, 2)
            matrix[, 1] <- 0
            quote(unused$field <- 1)
            nested <- function(parameter) r_helper$n <- r_helper$n + parameter
            nested(argument)
            r_helper$n
        }
        globals <- run__setup_globals(code)
        expect_true("r_helper" %in% globals)
        expect_false(any(
            c("local", "index", "parameter", "matrix", "unused") %in%
                setdiff(globals, codetools::findGlobals(code, merge = TRUE))
        ))
        copy <- run__prepare_setup(code)
        r_helper$n <- 100L
        expect_identical(copy(2L), 5L)
        expect_identical(r_helper$n, 100L)
        ctx <- testapi__fake()
        cached <- ctx$api$state_manager$new_state()
        expect_error(
            eplus_plugin(list(initialize = function(api, state, plugin) {
                cached$field <- 1
            })),
            "live"
        )
        ctx$api$close()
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

    if (eplus_bg_has_output()) {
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
