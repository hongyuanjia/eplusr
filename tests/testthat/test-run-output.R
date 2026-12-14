test_that("RUN__OUTPUT_SPECS covers all get_eplus_output_name() keys and separates ReadVarsESO execution from retention", {
    # Every output key in get_eplus_output_name() must map to RUN__OUTPUT_SPECS
    expect_true(setequal(
        names(get_eplus_output_name("model", "C")),
        unique(unlist(lapply(RUN__OUTPUT_SPECS, "[[", "file_keys")))
    ))

    # Explicit readvars = TRUE enables ESO/MTR inputs without expanding the whitelist
    p_err_rv <- run__output_profile("err", readvars = TRUE)
    expect_true(p_err_rv$readvars)
    expect_identical(p_err_rv$ep_fields, c("Output ESO", "Output MTR"))
    expect_identical(p_err_rv$file_keys, "err")

    p_bare_rv <- run__output_profile("bare", readvars = TRUE)
    expect_true(p_bare_rv$readvars)
    expect_identical(p_bare_rv$file_keys, c("sqlite", "err"))

    p_min_rv <- run__output_profile("minimal", readvars = TRUE)
    expect_true(p_min_rv$readvars)
    expect_identical(p_min_rv$file_keys, c("sqlite", "err", "rdd", "mdd"))

    p_rva <- run__output_profile("rvaudit")
    expect_true(p_rva$readvars)
    expect_identical(p_rva$ep_fields, c("Output ESO", "Output MTR"))
    expect_identical(p_rva$file_keys, "rvaudit")
})

test_that("run__configure_idf_output() maps v9.4+ OutputControl:Files fields and pre-9.4 switches", {
    skip_on_cran()

    idf <- empty_idf(LATEST_EPLUS_VER)

    # "minimal" adds SQLite, VariableDictionary, and OutputControl:Files (with Output EIO = Yes for InitializationSummary)
    idf_min <- run__configure_idf_output(
        idf$clone(deep = TRUE),
        run__output_profile("minimal")
    )
    expect_true(idf_min$is_valid_class("Output:SQLite"))
    expect_true(idf_min$is_valid_class("Output:VariableDictionary"))
    vals_min <- idf_min$object_unique("OutputControl:Files")$value(all = TRUE)
    yes_min <- c("Output SQLite", "Output EIO", "Output RDD", "Output MDD")
    expect_identical(unname(unlist(vals_min[yes_min])), rep("Yes", 4L))
    other_min <- setdiff(names(vals_min), yes_min)
    expect_true(all(unlist(vals_min[other_min]) == "No"))

    # "bare" turns off RDD and MDD while keeping Output SQLite and Output EIO enabled
    idf_bare <- run__configure_idf_output(
        idf_min$clone(deep = TRUE),
        run__output_profile("bare")
    )
    vals_bare <- idf_bare$object_unique("OutputControl:Files")$value(all = TRUE)
    expect_identical(
        unname(unlist(vals_bare[c(
            "Output SQLite",
            "Output EIO",
            "Output RDD",
            "Output MDD"
        )])),
        c("Yes", "Yes", "No", "No")
    )

    # Custom profile without sql turns off Output SQLite and Output EIO
    idf_err <- run__configure_idf_output(
        idf_min$clone(deep = TRUE),
        run__output_profile("err")
    )
    vals_err <- idf_err$object_unique("OutputControl:Files")$value(all = TRUE)
    expect_identical(
        unname(unlist(vals_err[c("Output SQLite", "Output EIO")])),
        c("No", "No")
    )

    # < v9.4 never adds OutputControl:Files and aligns Output:SQLite / VariableDictionary
    idf_pre94 <- run__configure_idf_output(
        idf$clone(deep = TRUE),
        run__output_profile("minimal"),
        eplus_ver = "9.3.0"
    )
    expect_false(idf_pre94$is_valid_class("OutputControl:Files"))
    expect_true(idf_pre94$is_valid_class("Output:SQLite"))
    expect_true(idf_pre94$is_valid_class("Output:VariableDictionary"))

    idf_nosql <- run__configure_idf_output(
        idf_pre94$clone(deep = TRUE),
        run__output_profile(c("err", "eio")),
        eplus_ver = "9.3.0"
    )
    expect_false(idf_nosql$is_valid_class("Output:SQLite"))

    # < v9.4 parity for sqlite_err: keep/add Output:SQLite so Sqlite.err is emitted
    idf_sqlerr93 <- run__configure_idf_output(
        idf$clone(deep = TRUE),
        run__output_profile("sqlite_err"),
        eplus_ver = "9.3.0"
    )
    expect_true(idf_sqlerr93$is_valid_class("Output:SQLite"))
})

test_that("run__apply_output_profile() resolves explicit IDD paths and aborts on missing inputs", {
    skip_on_cran()

    root <- tempfile("eplus-out-apply-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    prof_min <- run__output_profile("minimal")

    # Missing simulation IDF aborts clearly
    expect_error(
        run__apply_output_profile(list(
            output_profile = prof_min,
            cmd = list(idf = file.path(root, "missing.idf"))
        )),
        class = "eplusr_error_output_profile_apply"
    )

    idf_path <- file.path(root, "model.idf")
    empty_idf(LATEST_EPLUS_VER)$save(idf_path, overwrite = TRUE)

    # Unresolvable IDD aborts clearly
    expect_error(
        run__apply_output_profile(list(
            output_profile = prof_min,
            idd = NULL,
            eplus_ver = "99.9.9",
            cmd = list(idf = idf_path, energyplus = NULL)
        )),
        class = "eplusr_error_output_profile_apply"
    )

    # Explicit IDD file path is used when provided
    idd_path <- if (is_avail_eplus(LATEST_EPLUS_VER)) {
        path_eplus(LATEST_EPLUS_VER, "Energy+.idd")
    } else {
        use_idd(LATEST_EPLUS_VER)$path()
    }
    skip_if(
        is.null(idd_path) || !file.exists(idd_path),
        "No usable IDD file on disk."
    )
    pipe <- list(
        output_profile = prof_min,
        idd = idd_path,
        eplus_ver = "99.9.9",
        cmd = list(idf = idf_path, model = idf_path, energyplus = NULL)
    )
    expect_true(run__apply_output_profile(pipe))
    written <- with_silent(read_idf(idf_path, idd = idd_path))
    expect_true(written$is_valid_class("OutputControl:Files"))

    # Fallback locates Energy+.idd beside the EnergyPlus executable
    idf_fb <- file.path(root, "model_fb.idf")
    empty_idf(LATEST_EPLUS_VER)$save(idf_fb, overwrite = TRUE)
    pipe_fb <- list(
        output_profile = prof_min,
        idd = NULL,
        eplus_ver = "99.9.9",
        cmd = list(
            idf = idf_fb,
            model = idf_fb,
            energyplus = file.path(dirname(idd_path), "energyplus")
        )
    )
    expect_true(run__apply_output_profile(pipe_fb))

    # PythonPlugin external dependency scan resolves across multiple base_dirs
    py_dir1 <- file.path(root, "py1")
    py_dir2 <- file.path(root, "py2")
    dir.create(py_dir1)
    dir.create(py_dir2)
    py_file <- file.path(py_dir2, "my_plug.py")
    writeLines("class Plug: pass", py_file)
    idf_py <- empty_idf(LATEST_EPLUS_VER)
    idf_py$add(
        PythonPlugin_SearchPaths = list(
            "PyPaths",
            "Yes",
            "Yes",
            "Yes",
            py_dir2
        ),
        PythonPlugin_Instance = list("MyPlug", "No", "my_plug", "Plug")
    )
    dep_py <- run__idf_external_dep_paths(idf_py, c(py_dir1, py_dir2))
    expect_false(dep_py$uncertain)
    expect_true(normalizePath(py_file) %in% dep_py$paths)
})
