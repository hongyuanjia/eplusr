test_that("Rdd", {
    skip_on_cran()
    skip_if_not_integration()

    bundle <- latest_output_bundle()
    idf <- bundle$idf
    job <- bundle$job

    expect_s3_class(parse_rdd_file(tempfile()), "RddFile")

    expect_silent(rdd <- job$read_rdd())
    expect_silent(mdd <- job$read_mdd())

    expect_output(print(rdd))
    expect_output(print(mdd))

    expect_equal(
        names(rdd),
        c("index", "reported_time_step", "report_type", "variable", "units")
    )
    expect_equal(
        names(mdd),
        c("index", "reported_time_step", "report_type", "variable", "units")
    )
    expect_equal(attr(rdd, "eplus_version"), idf$version())
    expect_equal(attr(mdd, "eplus_version"), idf$version())

    expect_error(
        rdd_to_load(rdd, reporting_frequency = "hour"),
        class = "eplusr_error"
    )
    expect_error(
        mdd_to_load(mdd, reporting_frequency = "hour"),
        class = "eplusr_error"
    )
    expect_error(
        rdd_to_load(rdd[1:2][, reporting_frequency := c(1, 2)]),
        class = "eplusr_error"
    )
    expect_error(
        mdd_to_load(mdd[1:2][, reporting_frequency := c(1, 2)]),
        class = "eplusr_error"
    )
    expect_error(mdd_to_load(mdd, class = ""))

    expect_equal(
        ignore_attr = TRUE,
        rdd_to_load(rdd[1L]),
        data.table(
            id = 1L,
            class = "Output:Variable",
            index = 1:3,
            field = c("Key Value", "Variable Name", "Reporting Frequency"),
            value = c("*", "Site Outdoor Air Drybulb Temperature", "Timestep")
        )
    )

    expect_equal(
        ignore_attr = TRUE,
        rdd_to_load(rdd[1L][, key_value := "Environment"]),
        data.table(
            id = 1L,
            class = "Output:Variable",
            index = 1:3,
            field = c("Key Value", "Variable Name", "Reporting Frequency"),
            value = c(
                "Environment",
                "Site Outdoor Air Drybulb Temperature",
                "Timestep"
            )
        )
    )

    expect_equal(
        ignore_attr = TRUE,
        mdd_to_load(mdd[1L]),
        data.table(
            id = 1L,
            class = "Output:Meter",
            index = 1:2,
            field = c("Key Name", "Reporting Frequency"),
            value = c("Electricity:Facility", "Timestep")
        )
    )
    expect_equal(
        ignore_attr = TRUE,
        mdd_to_load(mdd[1L], class = "Output:Meter:MeterFileOnly"),
        data.table(
            id = 1L,
            class = "Output:Meter:MeterFileOnly",
            index = 1:2,
            field = c("Key Name", "Reporting Frequency"),
            value = c("Electricity:Facility", "Timestep")
        )
    )
})

test_that("read_rdd_batch() and read_mdd_batch() deduplicate by content hash and isolate copies", {
    skip_on_cran()
    root <- tempfile("eplusr-rdd-batch-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    rdd_lines_a <- c(
        "! Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.01 12:00",
        "! Output:Variable Objects (applicable to this run)",
        "Output:Variable,*,Site Outdoor Air Drybulb Temperature,hourly; !- Zone Average [C]",
        "Output:Variable,*,Zone Mean Air Temperature,hourly; !- Zone Average [C]"
    )
    rdd_lines_b <- c(
        "! Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.01 12:00",
        "! Output:Variable Objects (applicable to this run)",
        "Output:Variable,*,Site Direct Solar Radiation Rate per Area,hourly; !- Zone Average [W/m2]"
    )
    mdd_lines_a <- c(
        "! Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.01 12:00",
        "! Output:Meter Objects (applicable to this run)",
        "Output:Meter,Electricity:Facility,hourly; !- [J]",
        "Output:Meter,NaturalGas:Facility,hourly; !- [J]"
    )
    mdd_lines_b <- c(
        "! Program Version,EnergyPlus, Version 24.2.0-94a887817b, YMD=2025.01.01 12:00",
        "! Output:Meter Objects (applicable to this run)",
        "Output:Meter,DistrictCooling:Facility,hourly; !- [J]"
    )

    p_rdd1 <- normalizePath(file.path(root, "case1.rdd"), mustWork = FALSE)
    p_rdd2 <- normalizePath(file.path(root, "case2.rdd"), mustWork = FALSE)
    p_rdd3 <- normalizePath(file.path(root, "case3.rdd"), mustWork = FALSE)
    writeLines(rdd_lines_a, p_rdd1)
    writeLines(rdd_lines_a, p_rdd2)
    writeLines(rdd_lines_b, p_rdd3)

    p_mdd1 <- normalizePath(file.path(root, "case1.mdd"), mustWork = FALSE)
    p_mdd2 <- normalizePath(file.path(root, "case2.mdd"), mustWork = FALSE)
    p_mdd3 <- normalizePath(file.path(root, "case3.mdd"), mustWork = FALSE)
    writeLines(mdd_lines_a, p_mdd1)
    writeLines(mdd_lines_a, p_mdd2)
    writeLines(mdd_lines_b, p_mdd3)

    # Empty input
    expect_identical(read_rdd_batch(character(0L)), list())
    expect_identical(read_mdd_batch(character(0L)), list())

    # 3 RDD files (2 identical content + 1 distinct) + 1 duplicate path -> parse_rdd_file called only TWICE
    parse_calls <- 0L
    orig_parse <- parse_rdd_file
    rdds <- with_mocked_bindings(
        read_rdd_batch(c(p_rdd1, p_rdd2, p_rdd3, p_rdd1)),
        parse_rdd_file = function(...) {
            parse_calls <<- parse_calls + 1L
            orig_parse(...)
        }
    )
    expect_equal(parse_calls, 2L)
    expect_length(rdds, 4L)
    expect_equal(rdds[[1L]], read_rdd(p_rdd1))
    expect_equal(rdds[[2L]], read_rdd(p_rdd2))
    expect_equal(rdds[[3L]], read_rdd(p_rdd3))
    expect_equal(rdds[[4L]], read_rdd(p_rdd1))

    # In-place mutation of one returned RddFile must NOT alias other cases
    data.table::set(rdds[[1L]], 1L, "variable", "MUTATED_VAR")
    data.table::setattr(rdds[[1L]], "eplus_build", "mutated")
    expect_equal(
        rdds[[2L]]$variable[[1L]],
        "Site Outdoor Air Drybulb Temperature"
    )
    expect_equal(
        rdds[[4L]]$variable[[1L]],
        "Site Outdoor Air Drybulb Temperature"
    )
    expect_equal(attr(rdds[[2L]], "eplus_build"), "94a887817b")

    # 3 MDD files (2 identical + 1 distinct) -> parse_rdd_file called only TWICE + independent copies
    parse_calls <- 0L
    mdds <- with_mocked_bindings(
        read_mdd_batch(c(p_mdd1, p_mdd2, p_mdd3)),
        parse_rdd_file = function(...) {
            parse_calls <<- parse_calls + 1L
            orig_parse(...)
        }
    )
    expect_equal(parse_calls, 2L)
    expect_length(mdds, 3L)
    expect_equal(mdds[[1L]], read_mdd(p_mdd1))
    expect_equal(mdds[[2L]], read_mdd(p_mdd2))
    expect_equal(mdds[[3L]], read_mdd(p_mdd3))

    data.table::set(mdds[[2L]], 1L, "variable", "MUTATED_METER")
    expect_equal(mdds[[1L]]$variable[[1L]], "Electricity:Facility")
})

# vim: set fdm=marker:
