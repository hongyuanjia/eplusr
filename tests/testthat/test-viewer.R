# IdfViewer {{{
test_that("IdfViewer class", {
    skip_on_cran()
    skip_on_os("mac")

    # simple model
    path <- path_eplus_example(
        LATEST_EPLUS_VER,
        "4ZoneWithShading_Simple_1.idf"
    )
    expect_s3_class(idf <- read_idf(path), "Idf")

    expect_warning(
        expect_warning(
            viewer <- idf_viewer(idf),
            class = "eplusr_warning_deprecated_fun"
        ),
        "Relative"
    )
    expect_s3_class(viewer$parent(), "Idf")
    expect_s3_class(viewer$geometry(), "IdfGeometry")
    expect_null(viewer$device())
    expect_null(viewer$background())
    expect_null(viewer$viewpoint())
    expect_null(viewer$win_size())
    expect_null(viewer$mouse_mode())
    expect_true(viewer$axis())
    expect_true(viewer$ground())
    expect_true(viewer$wireframe())
    expect_true(viewer$x_ray())
    expect_equal(viewer$render_by(), "surface_type")

    expect_null(viewer$show())
    expect_null(viewer$show("floor"))
    expect_null(viewer$show("roof"))
    expect_null(viewer$show("window"))
    expect_null(viewer$show("shading"))
    expect_null(viewer$show("wall"))
    expect_null(viewer$show(NULL))

    expect_false(viewer$x_ray(FALSE))

    expect_false(viewer$axis(FALSE))
    expect_true(viewer$axis(TRUE))

    expect_true(viewer$ground(expand = 2, color = "grey"))
    expect_false(viewer$ground(FALSE))

    expect_null(viewer$show())
    expect_equal(viewer$render_by("normal"), "normal")
    expect_equal(viewer$render_by("construction"), "construction")
    expect_equal(viewer$render_by("zone"), "zone")
    expect_equal(viewer$render_by("boundary"), "boundary")
    expect_equal(viewer$render_by("surface_type"), "surface_type")

    expect_false(viewer$wireframe(FALSE))
    expect_true(viewer$wireframe(TRUE))

    expect_null(viewer$show(zone = "Zone 1"))
    expect_null(viewer$show(zone = "Zone 2"))
    expect_null(viewer$show(zone = "Zone"))
    expect_null(viewer$show(zone = "Zone 1", surface = names(idf$Window)))
    expect_null(viewer$show(surface = names(idf$Window)))

    # Snapshot capability and file-content checks live in test-impl-viewer.R.
    expect_null(viewer$focus())
    expect_null(viewer$close())

    expect_output(viewer$print())
})
# }}}

# Legacy rgl viewer deprecation {{{
test_that("Legacy rgl viewer entry points emit one classed deprecation warning per call", {
    skip_on_cran()

    path <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    idf <- read_idf(path)

    collect_deprecated <- function(expr) {
        warns <- list()
        val <- withCallingHandlers(
            expr,
            eplusr_warning_deprecated_fun = function(w) {
                warns[[length(warns) + 1L]] <<- w
                invokeRestart("muffleWarning")
            }
        )
        list(value = val, warnings = warns)
    }

    # Stub only external package availability and rgl rendering so all entry
    # points run headlessly without OpenGL or installed rgl/decido.
    orig_require_namespace <- base::requireNamespace
    local_mocked_bindings(
        requireNamespace = function(package, ...) {
            if (package %in% c("rgl", "decido")) {
                return(TRUE)
            }
            orig_require_namespace(package, ...)
        },
        .package = "base"
    )
    local_mocked_bindings(
        idfviewer_show = function(...) invisible(),
        .package = "eplusr"
    )

    # Direct IdfViewer$new()
    res_new <- collect_deprecated(IdfViewer$new(idf))
    expect_s3_class(res_new$value, "IdfViewer")
    expect_identical(length(res_new$warnings), 1L)
    expect_s3_class(res_new$warnings[[1L]], "eplusr_warning_deprecated_fun")
    expect_match(conditionMessage(res_new$warnings[[1L]]), "rgl")
    expect_match(conditionMessage(res_new$warnings[[1L]]), "eplusviz")
    expect_match(conditionMessage(res_new$warnings[[1L]]), "0\\.20\\.0")
    expect_s3_class(res_new$value$parent(), "Idf")
    expect_s3_class(res_new$value$geometry(), "IdfGeometry")

    # Direct idf_viewer() -> IdfViewer$new(): still exactly 1 warning
    res_fn <- collect_deprecated(idf_viewer(idf))
    expect_s3_class(res_fn$value, "IdfViewer")
    expect_identical(length(res_fn$warnings), 1L)
    expect_s3_class(res_fn$warnings[[1L]], "eplusr_warning_deprecated_fun")
    expect_match(conditionMessage(res_fn$warnings[[1L]]), "rgl")
    expect_match(conditionMessage(res_fn$warnings[[1L]]), "eplusviz")
    expect_match(conditionMessage(res_fn$warnings[[1L]]), "0\\.20\\.0")

    # IdfGeometry$view() cold call -> idf_viewer() -> IdfViewer$new(): 1 warning
    geom <- idf$geometry()
    res_geom1 <- collect_deprecated(geom$view(render_by = "zone"))
    expect_s3_class(res_geom1$value, "IdfViewer")
    expect_identical(length(res_geom1$warnings), 1L)
    expect_s3_class(res_geom1$warnings[[1L]], "eplusr_warning_deprecated_fun")
    expect_match(conditionMessage(res_geom1$warnings[[1L]]), "rgl")
    expect_match(conditionMessage(res_geom1$warnings[[1L]]), "eplusviz")
    expect_match(conditionMessage(res_geom1$warnings[[1L]]), "0\\.20\\.0")
    expect_match(conditionMessage(res_geom1$warnings[[1L]]), "delegate")

    # IdfGeometry$view(new = FALSE) warm cached viewer: still 1 warning & reused viewer
    res_geom2 <- collect_deprecated(geom$view(new = FALSE, axis = FALSE))
    expect_identical(res_geom2$value, res_geom1$value)
    expect_identical(length(res_geom2$warnings), 1L)

    # IdfGeometry$view(new = TRUE): fresh viewer & 1 warning
    res_geom3 <- collect_deprecated(geom$view(new = TRUE))
    expect_s3_class(res_geom3$value, "IdfViewer")
    expect_false(identical(res_geom3$value, res_geom1$value))
    expect_identical(length(res_geom3$warnings), 1L)

    # Idf$view() cold & warm calls: exactly 1 warning each mentioning delegation
    idf2 <- read_idf(path)
    res_idf1 <- collect_deprecated(idf2$view())
    expect_s3_class(res_idf1$value, "IdfViewer")
    expect_identical(length(res_idf1$warnings), 1L)
    expect_s3_class(res_idf1$warnings[[1L]], "eplusr_warning_deprecated_fun")
    expect_match(conditionMessage(res_idf1$warnings[[1L]]), "rgl")
    expect_match(conditionMessage(res_idf1$warnings[[1L]]), "eplusviz")
    expect_match(conditionMessage(res_idf1$warnings[[1L]]), "0\\.20\\.0")
    expect_match(conditionMessage(res_idf1$warnings[[1L]]), "delegate")

    res_idf2 <- collect_deprecated(idf2$view(new = FALSE))
    expect_identical(res_idf2$value, res_idf1$value)
    expect_identical(length(res_idf2$warnings), 1L)

    # plot(idf) -> idf$view() -> ...: exactly 1 warning
    res_plot <- collect_deprecated(plot(idf2))
    expect_s3_class(res_plot$value, "IdfViewer")
    expect_identical(length(res_plot$warnings), 1L)
    expect_match(conditionMessage(res_plot$warnings[[1L]]), "eplusviz")
})

test_that("Legacy rgl viewer deprecation guard resets cleanly when rgl is missing", {
    skip_on_cran()

    path <- path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    idf <- read_idf(path)

    orig_require_namespace <- base::requireNamespace
    local_mocked_bindings(
        requireNamespace = function(package, ...) {
            if (identical(package, "rgl")) {
                return(FALSE)
            }
            orig_require_namespace(package, ...)
        },
        .package = "base"
    )

    for (call_fn in list(
        function() idf$view(),
        function() idf$geometry()$view(),
        function() idf_viewer(idf),
        function() IdfViewer$new(idf)
    )) {
        warns <- list()
        expect_error(
            withCallingHandlers(
                call_fn(),
                eplusr_warning_deprecated_fun = function(w) {
                    warns[[length(warns) + 1L]] <<- w
                    invokeRestart("muffleWarning")
                }
            ),
            "rgl"
        )
        expect_identical(length(warns), 1L)
        expect_s3_class(warns[[1L]], "eplusr_warning_deprecated_fun")
    }
})
# }}}

# vim: set fdm=marker:
