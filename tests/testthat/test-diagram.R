test_that("hvac_diagram() emits classed deprecation warning with 0.20.0 removal notice", {
    expect_warning(
        res <- hvac_diagram(LATEST_EPLUS_VER, tempfile()),
        "deprecated.*0\\.20\\.0.*HVAC_Diagram\\(\\)",
        class = "eplusr_warning_deprecated_fun"
    )
    expect_null(res)
})

test_that("HVAC Diagram", {
    skip_on_cran()
    skip_if_not_integration()

    bundle <- latest_output_bundle()

    expect_s3_class(
        pending_job <- eplus_job(bundle$idf_path, bundle$epw_path),
        "EplusJob"
    )

    expect_warning(
        res <- hvac_diagram(pending_job$version(), tempfile()),
        class = "eplusr_warning_deprecated_fun"
    )

    expect_s3_class(job <- bundle$job, "EplusJob")

    expect_warning(
        res <- hvac_diagram(job$version(), job$locate_output(".bnd")),
        class = "eplusr_warning_deprecated_fun"
    )
    expect_type(res, "character")
})
