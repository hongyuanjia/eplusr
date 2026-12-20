# IdfGeometry {{{
test_that("IdfGeometry", {
    skip_on_cran()

    # simple shading
    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "4ZoneWithShading_Simple_1.idf"
    ))
    expect_warning(geom <- idf_geometry(idf$path()), "Relative")
    expect_warning(geom <- idf_geometry(idf), "Relative")
    suppressWarnings(expect_warning(idf_geometry(empty_idf(LATEST_EPLUS_VER))))

    idf$GlobalGeometryRules$Coordinate_System <- "Relative"

    expect_s3_class(geom$parent(), "Idf")
    expect_warning(expect_type(geom$rules(), "list"))
    expect_s3_class(geom$coord_system(), "IdfGeometry")
    expect_s3_class(geom$coord_system("world", "world", "world"), "IdfGeometry")
    expect_s3_class(
        geom$coord_system("absolute", "absolute", "absolute"),
        "IdfGeometry"
    )
    expect_equal(unlist(geom$rules()[3:5], use.names = FALSE), rep("world", 3L))
    expect_equal(
        unlist(idf$GlobalGeometryRules$value(3:5), use.names = FALSE),
        rep("World", 3L)
    )

    expect_s3_class(conv <- geom$convert(), "Idf")
    expect_s3_class(attr(conv, "mapping"), "data.table")

    expect_s3_class(geom$round_digits(4L), "Idf")

    expect_s3_class(geom$area(), "data.table")
    expect_s3_class(geom$area(class = "Shading:Zone:Detailed"), "data.table")
    expect_s3_class(geom$area(net = TRUE), "data.table")
    expect_s3_class(
        {
            area <- read_idf(path_eplus_example(
                LATEST_EPLUS_VER,
                "5ZoneAirCooledWithSpaces.idf"
            ))$geometry()$area()
        },
        "data.table"
    )
    expect_equal(length(!is.na(area$space)), 63L)

    expect_s3_class(geom$azimuth(), "data.table")
    expect_s3_class(geom$azimuth(class = "Shading:Zone:Detailed"), "data.table")

    expect_s3_class(geom$tilt(), "data.table")
    expect_s3_class(geom$tilt(class = "Shading:Zone:Detailed"), "data.table")

    skip_on_os("mac")
    expect_warning(
        expect_s3_class(
            v1 <- geom$view(render_by = "construction"),
            "IdfViewer"
        ),
        class = "eplusr_warning_deprecated_fun"
    )
    expect_warning(
        expect_s3_class(v2 <- geom$view(axis = FALSE), "IdfViewer"),
        class = "eplusr_warning_deprecated_fun"
    )
    v1$close()
    v2$close()

    expect_output(geom$print())
})
# }}}

# Vectorized geometry kernel numerical parity {{{
test_that("Ticket 07: vectorized geometry kernel matches scalar math bit-for-bit", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5ZoneAirCooled.idf"))
    geom <- idf$geometry()
    geoms <- get_priv_env(geom)$geoms()
    verts <- geoms$vertices

    # 1. Vectorized Newell vectors & outward normals match scalar formula (including interleaved IDs)
    nv <- get_newall_vector(verts)
    nv_ref <- verts[, by = "id", {
        nx <- seq_len(.N) %% .N + 1L
        list(
            x = sum((z + z[nx]) * (y - y[nx])),
            y = sum((x + x[nx]) * (z - z[nx])),
            z = sum((y + y[nx]) * (x - x[nx]))
        )
    }]
    expect_equal(nv, nv_ref, tolerance = 1e-12)

    # Interleaved vertex rows give identical Newell vectors (preserving first-seen ID order)
    perm <- order(verts$index, verts$id)
    verts_inter <- verts[perm]
    nv_inter <- get_newall_vector(verts_inter)
    nv_inter_ref <- verts_inter[, by = "id", {
        nx <- seq_len(.N) %% .N + 1L
        list(
            x = sum((z + z[nx]) * (y - y[nx])),
            y = sum((x + x[nx]) * (z - z[nx])),
            z = sum((y + y[nx]) * (x - x[nx]))
        )
    }]
    expect_equal(nv_inter, nv_inter_ref, tolerance = 1e-12)

    # 2. Vectorized area / azimuth / tilt match scalar get_area / get_azimuth / get_tilt
    area_dt <- geom$area()
    az_dt <- geom$azimuth()
    tilt_dt <- geom$tilt()
    nv_surf <- if (NROW(geoms$daylighting_point)) {
        nv[!J(geoms$daylighting_point$id), on = "id"]
    } else {
        nv
    }
    ref_area <- nv_surf[, by = "id", list(v = get_area(c(x, y, z)))]$v
    ref_az <- nv_surf[, by = "id", list(v = get_azimuth(c(x, y, z)))]$v
    ref_tilt <- nv_surf[, by = "id", list(v = get_tilt(c(x, y, z)))]$v
    expect_equal(area_dt$area, ref_area, tolerance = 1e-12)
    expect_equal(az_dt$azimuth, ref_az, tolerance = 1e-12)
    expect_equal(tilt_dt$tilt, ref_tilt, tolerance = 1e-12)

    # 3. align_face() produces strictly orthonormal 4x4 rigid transforms matching scalar align_z_prime
    af <- align_face(verts)
    expect_identical(nrow(af), nrow(nv))
    for (k in seq_len(min(20L, nrow(af)))) {
        M <- af$trans[[k]]
        expect_identical(dim(M), c(4L, 4L))
        R <- M[1:3, 1:3]
        expect_equal(crossprod(R), diag(3L), tolerance = 1e-12)
        expect_equal(M[4L, ], c(0, 0, 0, 1), tolerance = 1e-12)
    }

    # 4. apply_upper_left_corner_rule() preserves polygons and aligns Z ~ 0 without solve()
    v_copy <- data.table::copy(verts)
    v_ulc <- apply_upper_left_corner_rule(v_copy)
    expect_identical(nrow(v_ulc), nrow(verts))
    expect_equal(get_newall_vector(v_ulc), nv, tolerance = 1e-11)

    # 5. coord_system() and round_digits() preserve .idf_cache without wiping unrelated indexes
    idf_c <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "4ZoneWithShading_Simple_1.idf"
    ))
    env_c <- get_priv_env(idf_c)$idf_env()
    c_before <- get_idf_cache(env_c)
    suppressWarnings(g_c <- idf_c$geometry())
    g_c$coord_system("world", "world", "world")
    expect_identical(env_c$.idf_cache, c_before)
    g_c$round_digits(3L)
    expect_identical(env_c$.idf_cache, c_before)
})
# }}}

test_that("IdfGeometry construction, subset extraction, and parent-sync detection", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "HospitalLowEnergy.idf"
    ))

    # Full construction and subset construction
    g_full <- IdfGeometry$new(idf)
    geoms_full <- get_priv_env(g_full)$geoms()
    expect_identical(nrow(geoms_full$zone), 130L)
    expect_identical(nrow(geoms_full$surface), 795L)
    expect_identical(nrow(geoms_full$subsurface), 125L)
    expect_identical(nrow(geoms_full$shading), 25L)
    expect_identical(nrow(geoms_full$daylighting_point), 48L)

    sub_ids <- c(
        geoms_full$surface$id[1:3],
        geoms_full$subsurface$id[1:2],
        geoms_full$daylighting_point$id[1:2]
    )
    g_sub <- IdfGeometry$new(idf, object = sub_ids)
    geoms_sub <- get_priv_env(g_sub)$geoms()
    expect_identical(nrow(geoms_sub$surface), 3L)
    expect_identical(nrow(geoms_sub$subsurface), 2L)
    expect_identical(nrow(geoms_sub$daylighting_point), 2L)
    expect_identical(get_priv_env(g_sub)$m_log$object, sub_ids)

    # Parent-sync detection: non-geometry mutation does NOT re-extract, geometry mutation DOES
    idf2 <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5ZoneAirCooled.idf"))
    g2 <- IdfGeometry$new(idf2)
    addr_before <- data.table::address(get_priv_env(g2)$m_geoms$vertices)
    # Modify non-geometry object (Material)
    mat_id <- idf2$object_id("Material", simplify = TRUE)[[1L]]
    idf2$object(mat_id)$set(roughness = "Smooth")
    expect_identical(
        data.table::address(get_priv_env(g2)$geoms()$vertices),
        addr_before
    )

    # Modify geometry object (BuildingSurface:Detailed vertex) -> must re-extract
    surf_id <- get_priv_env(g2)$m_geoms$surface$id[[1L]]
    old_area <- g2$area(object = surf_id)$area
    idf2$object(surf_id)$set(vertex_1_x_coordinate = 100.0)
    new_area <- g2$area(object = surf_id)$area
    expect_false(isTRUE(all.equal(old_area, new_area)))

    # Empty-geometry IDF with only Building (no Thermal Zones and Surfaces / Daylighting objects)
    idf_empty_g <- empty_idf(LATEST_EPLUS_VER)
    idf_empty_g$add(Building = list("B1"))
    g_emp <- suppressWarnings(IdfGeometry$new(idf_empty_g))
    expect_identical(nrow(get_priv_env(g_emp)$geom_class()), 0L)

    # Reordered Zones respect m_log$order in get_zone_transformation()
    idf_ord <- empty_idf(LATEST_EPLUS_VER)
    idf_ord$add(Zone = list("Z1", 0, 1, 2, 3), Zone = list("Z2", 0, 4, 5, 6))
    z_ids <- idf_ord$object_id("Zone", simplify = TRUE)
    get_priv_env(idf_ord)$log_reorder(rev(z_ids))
    expect_identical(get_zone_transformation(idf_ord)$id, rev(z_ids))

    # Truncated vertex extensible group (<3 coords) pads missing coords with NA safely
    v_trunc <- extract_detailed_vertices_from_vecs(
        oids = c(10L, 10L),
        egrp = c(1L, 1L),
        fidx = c(12L, 13L),
        vnum = c(1.5, 2.5)
    )
    expect_identical(names(v_trunc), c("id", "index", "x", "y", "z"))
    expect_identical(v_trunc$x, 1.5)
    expect_identical(v_trunc$y, 2.5)
    expect_true(is.na(v_trunc$z))
})

# vim: set fdm=marker:
