test_that("read_err() and parse_err_file() handle missing, empty, and header-only files", {
    skip_on_cran()
    f_miss <- tempfile(fileext = ".err")
    err_miss <- parse_err_file(f_miss)
    expect_s3_class(err_miss, "ErrFile")
    expect_equal(nrow(err_miss), 0L)
    expect_equal(
        names(err_miss),
        c("index", "envir_index", "envir", "level_index", "level", "message")
    )
    expect_false(attr(err_miss, "successful"))
    expect_false(attr(err_miss, "terminated"))
    expect_true(is.na(attr(err_miss, "eplus_version")))
    expect_true(is.na(attr(err_miss, "eplus_build")))
    expect_true(is.na(attr(err_miss, "datetime")))
    expect_true(is.na(attr(err_miss, "idd_version")))

    f_miss_vcp <- tempfile(fileext = ".vcperr")
    vcp_miss <- parse_err_file(f_miss_vcp)
    expect_s3_class(vcp_miss, c("TransitionErrFile", "ErrFile"))
    expect_equal(nrow(vcp_miss), 0L)
    expect_false(attr(vcp_miss, "successful"))

    f_empty <- tempfile(fileext = ".err")
    on.exit(unlink(f_empty), add = TRUE)
    file.create(f_empty)
    err_empty <- read_err(f_empty)
    expect_s3_class(err_empty, "ErrFile")
    expect_equal(nrow(err_empty), 0L)
    expect_output(print(err_empty), "did not generate any message")

    f_ws <- tempfile(fileext = ".err")
    on.exit(unlink(f_ws), add = TRUE)
    writeLines(c("   ", "\t"), f_ws)
    expect_equal(nrow(read_err(f_ws)), 0L)

    f_hdr <- tempfile(fileext = ".err")
    on.exit(unlink(f_hdr), add = TRUE)
    writeLines(
        "Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.15 10:30,IDD_Version 24.2.0",
        f_hdr
    )
    err_hdr <- read_err(f_hdr)
    expect_equal(nrow(err_hdr), 0L)
    expect_equal(attr(err_hdr, "eplus_version"), numeric_version("24.2.0"))
    expect_equal(attr(err_hdr, "eplus_build"), "94a887817b")
    expect_equal(attr(err_hdr, "idd_version"), numeric_version("24.2.0"))
    expect_equal(
        attr(err_hdr, "datetime"),
        as.POSIXct(
            "2025.01.15 10:30",
            format = "%Y.%m.%d %H:%M",
            tz = Sys.timezone()
        )
    )
})

test_that("parse_err_file() parses environments, levels, continuations, recurring counts, and print output", {
    skip_on_cran()
    f <- tempfile(fileext = ".err")
    on.exit(unlink(f), add = TRUE)
    writeLines(
        c(
            "Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.15 10:30,IDD_Version 24.2.0",
            "   ** Warning ** Weather file location will be used.",
            "   **   ~~~   ** ..Location object=CHICAGO",
            "   ************* The following schedule names are unused",
            "   ************* ..detail line 1",
            "   ************* Only first occurrence is shown.",
            "   ************* Testing Individual Branch Integrity",
            "   ************* Beginning Sizing",
            "   ************* Beginning Simulation",
            "   ** Warning ** GetSurfaceData: Construction WALL-1",
            "   **   ~~~   ** ..Surface=WALL_NORTH",
            "   ************* ===== Recurring Error Summary =====",
            "   ************* The following recurring error messages occurred.",
            "   *************  ** Warning ** GetSpecificHeatGlycol: Temperature out of range",
            "   *************  **   ~~~   **   This error occurred 6260 total times;",
            "   *************  **   ~~~   **   during Warmup 0 times;",
            "   *************  ** Severe  ** CalcIndirect: Invalid state",
            "   *************  **   ~~~   **   This error occurred 12 total times;",
            "   ************* EnergyPlus Warmup Error Summary. During Warmup: 0 Warning; 0 Severe Errors.",
            "   ************* EnergyPlus Completed Successfully-- 3 Warning; 1 Severe Errors; Elapsed Time=00hr 00min 1.00sec"
        ),
        f
    )

    err <- read_err(f)
    expect_s3_class(err, "ErrFile")
    expect_true(attr(err, "successful"))
    expect_false(attr(err, "terminated"))
    expect_equal(
        names(err),
        c(
            "index",
            "envir_index",
            "envir",
            "level_index",
            "level",
            "message",
            "num"
        )
    )

    # Simulation Initiation (1), empty Beginning Sizing (2 skipped), Simulation (3), Recurring Errors (4)
    expect_equal(unique(err$envir_index), c(1L, 3L, 4L))
    expect_equal(
        unique(err$envir),
        c("Simulation Initiation", "Simulation", "Recurring Errors")
    )

    # First warning absorbed the 13-star continuation lines ("The following", "..", "is shown.")
    expect_equal(
        err[envir == "Simulation Initiation" & level == "Warning", .N],
        5L
    )
    expect_equal(
        err[envir == "Simulation Initiation" & level == "Info", message],
        "Testing Individual Branch Integrity"
    )

    # Recurring section keeps "The following" as Info and populates recurring counts
    expect_equal(
        err[envir == "Recurring Errors" & level == "Info", message],
        "The following recurring error messages occurred."
    )
    expect_equal(
        unique(err[envir == "Recurring Errors" & level == "Warning", num]),
        6260L
    )
    expect_equal(
        unique(err[envir == "Recurring Errors" & level == "Severe", num]),
        12L
    )
    expect_true(all(is.na(err[envir != "Recurring Errors", num])))

    # Level counts
    expect_equal(max(err[level == "Warning", level_index]), 3L)
    expect_equal(max(err[level == "Severe", level_index]), 1L)
    expect_equal(max(err[level == "Info", level_index]), 2L)

    # Print output parity for info = TRUE, info = FALSE, and brief = TRUE
    out_full <- testthat::capture_output(print(err, info = TRUE))
    expect_match(out_full, "Warning\\[W\\]: 3")
    expect_match(out_full, "Severe\\[S\\]:  1")
    expect_match(out_full, "\\[W 3/3 \\(6260\\)\\]")
    expect_match(out_full, "\\[S 1/1 \\(12\\)\\]")
    expect_match(out_full, "Testing Individual Branch Integrity", fixed = TRUE)

    out_noinfo <- testthat::capture_output(print(err, info = FALSE))
    expect_match(out_noinfo, "Warning\\[W\\]: 3")
    expect_no_match(
        out_noinfo,
        "Testing Individual Branch Integrity",
        fixed = TRUE
    )

    out_brief <- testthat::capture_output(print(err, brief = TRUE))
    expect_match(out_brief, "Warning\\[W\\]: 3")
    expect_no_match(out_brief, "During Simulation", fixed = TRUE)
})

test_that("parse_err_file() handles terminated, unprefixed fatal, GroupdTempCalc, and .vcperr files", {
    skip_on_cran()
    # Fatal with unprefixed continuation lines and no Recurring Errors (6 columns, no num)
    f_fatal <- tempfile(fileext = ".err")
    on.exit(unlink(f_fatal), add = TRUE)
    writeLines(
        c(
            "Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.15 10:30",
            "   **  Fatal  ** IP: Errors occurred on processing IDF file.",
            "   ...Summary of Errors that led to program termination:",
            "   ..... Reference severe error count=1",
            "   ************* EnergyPlus Terminated--Fatal Error Detected."
        ),
        f_fatal
    )
    err_fatal <- read_err(f_fatal)
    expect_equal(
        names(err_fatal),
        c("index", "envir_index", "envir", "level_index", "level", "message")
    )
    expect_false(attr(err_fatal, "successful"))
    expect_true(attr(err_fatal, "terminated"))
    expect_equal(err_fatal[level == "Fatal", .N], 3L)

    # GroupdTempCalc completion
    f_gt <- tempfile(fileext = ".err")
    on.exit(unlink(f_gt), add = TRUE)
    writeLines(
        c(
            "Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.15 10:30",
            "   ************* GroupdTempCalcSlab Completed Successfully"
        ),
        f_gt
    )
    expect_true(attr(read_err(f_gt), "successful"))

    # Transition .vcperr file
    f_vcp <- tempfile(fileext = ".vcperr")
    on.exit(unlink(f_vcp), add = TRUE)
    writeLines(
        c(
            "Program Version,Conversion 8.8 => 8.9,YMD=2025.01.15 10:30",
            "   ** Warning ** Converted field X",
            "   **   ~~~   ** detail",
            "   Conversion Completed Successfully"
        ),
        f_vcp
    )
    vcp <- read_err(f_vcp)
    expect_s3_class(vcp, c("TransitionErrFile", "ErrFile"))
    expect_equal(attr(vcp, "from"), numeric_version("8.8.0"))
    expect_equal(attr(vcp, "to"), numeric_version("8.9.0"))
    expect_true(attr(vcp, "successful"))
    expect_equal(nrow(vcp), 2L)
    expect_output(print(vcp), "IDFVersionUpdater Error File")

    # 2-line .vcperr with only header + footer returns empty TransitionErrFile
    f_vcp_short <- tempfile(fileext = ".vcperr")
    on.exit(unlink(f_vcp_short), add = TRUE)
    writeLines(
        c(
            "Program Version,Conversion 8.8 => 8.9,YMD=2025.01.15 10:30",
            "   Conversion Completed Successfully"
        ),
        f_vcp_short
    )
    vcp_short <- read_err(f_vcp_short)
    expect_equal(nrow(vcp_short), 0L)
    expect_true(attr(vcp_short, "successful"))

    # Leading continuation lines before first leveled message (n_lead > 0L)
    f_lead <- tempfile(fileext = ".err")
    on.exit(unlink(f_lead), add = TRUE)
    writeLines(
        c(
            "   **   ~~~   ** orphan leading note",
            "   ** Warning ** Actual warning after orphan line"
        ),
        f_lead
    )
    err_lead <- read_err(f_lead)
    expect_equal(nrow(err_lead), 2L)
    expect_true(is.na(err_lead$index[[1L]]))
    expect_true(is.na(err_lead$level[[1L]]))
    expect_equal(err_lead$index[[2L]], 1L)
    expect_equal(err_lead$level[[2L]], "Warning")

    # Only continuation lines (no leveled messages)
    f_nomsg <- tempfile(fileext = ".err")
    on.exit(unlink(f_nomsg), add = TRUE)
    writeLines(c("   **   ~~~   ** line 1", "   **   ~~~   ** line 2"), f_nomsg)
    err_nomsg <- read_err(f_nomsg)
    expect_equal(nrow(err_nomsg), 2L)
    expect_true(all(is.na(err_nomsg$index)))

    # Empty message after prefix strip, header-only environments, and summary-at-line-1
    f_blank_msg <- tempfile(fileext = ".err")
    f_hdr_only <- tempfile(fileext = ".err")
    f_sum_first <- tempfile(fileext = ".err")
    on.exit(unlink(c(f_blank_msg, f_hdr_only, f_sum_first)), add = TRUE)
    writeLines("**   ~~~   **", f_blank_msg)
    expect_equal(nrow(read_err(f_blank_msg)), 0L)

    writeLines("   ************* Beginning Simulation", f_hdr_only)
    expect_equal(nrow(read_err(f_hdr_only)), 0L)

    writeLines(
        "   ************* EnergyPlus Warmup Error Summary. During Warmup: 0 Warning; 0 Severe Errors.",
        f_sum_first
    )
    expect_equal(nrow(read_err(f_sum_first)), 0L)
})

test_that("parse_err_file(info = FALSE) filters Info in a single pass with exact numbering and schema parity", {
    skip_on_cran()
    # 1. Mixed Info, Warning, Severe, and Recurring Errors
    f_mix <- tempfile(fileext = ".err")
    on.exit(unlink(f_mix), add = TRUE)
    writeLines(
        c(
            "Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.15 10:30,IDD_Version 24.2.0",
            "   ************* Testing Individual Branch Integrity",
            "   ** Warning ** Weather file location will be used.",
            "   **   ~~~   ** ..Location object=CHICAGO",
            "   ************* All Branches Passed Integrity Testing",
            "   ************* Beginning Simulation",
            "   ** Severe  ** CalcIndirect: Invalid state",
            "   ************* ===== Recurring Error Summary =====",
            "   ************* The following recurring error messages occurred.",
            "   *************  ** Warning ** GetSpecificHeatGlycol: Temperature out of range",
            "   *************  **   ~~~   **   This error occurred 42 total times;",
            "   ************* EnergyPlus Completed Successfully-- 2 Warning; 1 Severe Errors; Elapsed Time=00hr 00min 1.00sec"
        ),
        f_mix
    )

    err_full <- parse_err_file(f_mix, info = TRUE)
    err_noinfo <- parse_err_file(f_mix, info = FALSE)
    expect_equal(err_noinfo, err_full[!data.table::J("Info"), on = "level"])
    expect_false(any(err_noinfo$level == "Info", na.rm = TRUE))
    expect_equal(err_noinfo$index, c(2L, 2L, 4L, 6L, 6L))
    expect_equal(err_noinfo$level_index, c(1L, 1L, 1L, 2L, 2L))
    expect_equal(
        err_noinfo$num,
        c(NA_integer_, NA_integer_, NA_integer_, 42L, 42L)
    )
    expect_true(attr(err_noinfo, "successful"))

    # 2. All-Info file without Recurring Errors -> 6-col empty ErrFile with attributes preserved
    f_info_only <- tempfile(fileext = ".err")
    on.exit(unlink(f_info_only), add = TRUE)
    writeLines(
        c(
            "Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.15 10:30",
            "   ************* Testing Individual Branch Integrity",
            "   ************* EnergyPlus Completed Successfully-- 0 Warning; 0 Severe Errors;"
        ),
        f_info_only
    )
    e_io_full <- parse_err_file(f_info_only, info = TRUE)
    e_io_no <- parse_err_file(f_info_only, info = FALSE)
    expect_equal(e_io_no, e_io_full[!data.table::J("Info"), on = "level"])
    expect_equal(nrow(e_io_no), 0L)
    expect_equal(
        names(e_io_no),
        c("index", "envir_index", "envir", "level_index", "level", "message")
    )
    expect_true(attr(e_io_no, "successful"))

    # 3. All-Info file WITH Recurring Errors section -> 7-col empty ErrFile (with num)
    f_info_rec <- tempfile(fileext = ".err")
    on.exit(unlink(f_info_rec), add = TRUE)
    writeLines(
        c(
            "Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.15 10:30",
            "   ************* ===== Recurring Error Summary =====",
            "   ************* The following recurring error messages occurred."
        ),
        f_info_rec
    )
    e_ir_full <- parse_err_file(f_info_rec, info = TRUE)
    e_ir_no <- parse_err_file(f_info_rec, info = FALSE)
    expect_equal(e_ir_no, e_ir_full[!data.table::J("Info"), on = "level"])
    expect_equal(nrow(e_ir_no), 0L)
    expect_equal(
        names(e_ir_no),
        c(
            "index",
            "envir_index",
            "envir",
            "level_index",
            "level",
            "message",
            "num"
        )
    )

    # 4. Leading orphan continuation line before Info + Warning keeps orphan & Warning, drops Info
    f_lead_info <- tempfile(fileext = ".err")
    on.exit(unlink(f_lead_info), add = TRUE)
    writeLines(
        c(
            "   **   ~~~   ** orphan leading note",
            "   ************* Testing Individual Branch Integrity",
            "   ** Warning ** Actual warning after info"
        ),
        f_lead_info
    )
    e_li_full <- parse_err_file(f_lead_info, info = TRUE)
    e_li_no <- parse_err_file(f_lead_info, info = FALSE)
    expect_equal(e_li_no, e_li_full[!data.table::J("Info"), on = "level"])
    expect_equal(nrow(e_li_no), 2L)
    expect_true(is.na(e_li_no$level[[1L]]))
    expect_equal(e_li_no$level[[2L]], "Warning")
    expect_equal(e_li_no$index[[2L]], 2L)

    # 5. File with NO Info rows keeps all rows untouched
    f_no_info_rows <- tempfile(fileext = ".err")
    on.exit(unlink(f_no_info_rows), add = TRUE)
    writeLines(c("   ** Warning ** Only warning here"), f_no_info_rows)
    expect_equal(
        parse_err_file(f_no_info_rows, info = FALSE),
        parse_err_file(f_no_info_rows, info = TRUE)
    )

    # 6. Invalid info flag errors cleanly
    expect_error(parse_err_file(f_mix, info = "yes"))
})

# vim: set fdm=marker:
