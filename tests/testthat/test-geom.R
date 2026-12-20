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

test_that("IdfGeometry$uuid() tracks parent geometry edits and own mutations", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5ZoneAirCooled.idf"))
    geom <- idf$geometry()

    u0 <- geom$uuid()
    expect_type(u0, "character")
    expect_length(u0, 1L)
    expect_true(nzchar(u0))
    expect_identical(geom$uuid(), u0)

    # Non-geometry parent edits must keep geom$uuid() stable
    mat_id <- idf$object_id("Material", simplify = TRUE)[[1L]]
    idf$object(mat_id)$set(roughness = "Smooth")
    expect_identical(geom$uuid(), u0)
    sched_id <- idf$object_id("Schedule:Compact", simplify = TRUE)[[1L]]
    idf$object(sched_id)$set(field_1 = "Through: 12/31")
    expect_identical(geom$uuid(), u0)
    idf$add(
        Output_Variable = list(
            "*",
            "Site Outdoor Air Drybulb Temperature",
            "Hourly"
        )
    )
    expect_identical(geom$uuid(), u0)

    # Geometry parent edits must rotate geom$uuid() immediately on direct $uuid() call
    # 1. Modify surface vertex
    surf_id <- idf$object_id("BuildingSurface:Detailed", simplify = TRUE)[[1L]]
    idf$object(surf_id)$set(vertex_1_x_coordinate = 12.5)
    u1 <- geom$uuid()
    expect_false(identical(u1, u0))
    expect_identical(geom$uuid(), u1)

    # 2. Modify GlobalGeometryRules
    idf$GlobalGeometryRules$Coordinate_System <- "World"
    u2 <- geom$uuid()
    expect_false(identical(u2, u1))
    expect_identical(geom$rules()$coordinate_system, "world")

    # 3. Modify Building North Axis
    idf$Building$North_Axis <- 30
    u3 <- geom$uuid()
    expect_false(identical(u3, u2))

    # 4. Modify Zone origin
    z_id <- idf$object_id("Zone", simplify = TRUE)[[1L]]
    idf$object(z_id)$set(x_origin = 2.0)
    u4 <- geom$uuid()
    expect_false(identical(u4, u3))

    # 5. Add and delete a Shading object
    shd <- idf$add(
        Shading_Site_Detailed = list(
            "Test_Site_Shade",
            NULL,
            4,
            0,
            0,
            0,
            1,
            0,
            0,
            1,
            1,
            0,
            0,
            1,
            0
        )
    )[[1L]]
    u5 <- geom$uuid()
    expect_false(identical(u5, u4))
    idf$del(shd$id())
    u6 <- geom$uuid()
    expect_false(identical(u6, u5))

    # Empty-geometry IDF with Building / GlobalGeometryRules still syncs on direct $uuid()
    idf_emp <- empty_idf(LATEST_EPLUS_VER)
    idf_emp$add(Building = list("B1", 0))
    idf_emp$add(
        GlobalGeometryRules = list(
            "UpperLeftCorner",
            "Counterclockwise",
            "Relative",
            "Relative",
            "Relative"
        )
    )
    g_emp <- idf_emp$geometry()
    ue0 <- g_emp$uuid()
    idf_emp$Building$North_Axis <- 45
    ue1 <- g_emp$uuid()
    expect_false(identical(ue1, ue0))
    idf_emp$GlobalGeometryRules$Coordinate_System <- "World"
    ue2 <- g_emp$uuid()
    expect_false(identical(ue2, ue1))
    expect_identical(g_emp$rules()$coordinate_system, "world")

    # IdfGeometry own mutators rotate $uuid() and remain synced afterwards
    idf_s <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "4ZoneWithShading_Simple_1.idf"
    ))
    suppressWarnings(g_s <- idf_s$geometry())
    us0 <- g_s$uuid()

    g_s$coord_system("world", "world", "world")
    us1 <- g_s$uuid()
    expect_false(identical(us1, us0))
    expect_identical(g_s$uuid(), us1)

    g_s$convert()
    us2 <- g_s$uuid()
    expect_false(identical(us2, us1))
    expect_identical(g_s$uuid(), us2)

    g_s$round_digits(3L)
    us3 <- g_s$uuid()
    expect_false(identical(us3, us2))
    # Stable on repeated $uuid() after $round_digits() (no stale parent_uuid re-rotation)
    expect_identical(g_s$uuid(), us3)

    # $round_digits() syncs parent edits before rounding and keeps $as_list() in sync
    s1_id <- g_s$as_list()$surface$id[[1L]]
    idf_s$object(s1_id)$set(vertex_1_x_coordinate = 3.1415926)
    g_s$round_digits(2L)
    us4 <- g_s$uuid()
    expect_false(identical(us4, us3))
    expect_identical(g_s$uuid(), us4)
    expect_equal(
        g_s$as_list(coord_system = NULL)$vertices[id == s1_id & index == 1L]$x,
        3.14
    )
})

test_that("IdfGeometry$as_list() exports isolated read-only 9-element list with coord_system support", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    expected_names <- c(
        "rules",
        "building",
        "zone",
        "space",
        "surface",
        "subsurface",
        "shading",
        "daylighting_point",
        "vertices"
    )

    # 1. Empty IDF returns 9 elements with typed 0-row schemas and no leaked columns
    idf_emp <- empty_idf(LATEST_EPLUS_VER)
    g_emp <- suppressWarnings(idf_emp$geometry())
    l_emp <- g_emp$as_list()
    expect_identical(names(l_emp), expected_names)
    expect_identical(l_emp$rules$coordinate_system, "world")
    expect_identical(l_emp$rules$rectangular_surface_coordinate_system, "world")
    expect_identical(
        l_emp$rules$daylighting_reference_point_coordinate_system,
        "world"
    )
    expect_identical(names(l_emp$building), c("id", "name", "north_axis"))
    expect_identical(
        names(l_emp$zone),
        c("id", "name", "x", "y", "z", "dir_relative_north")
    )
    expect_identical(names(l_emp$space), c("id", "name", "type", "zone"))
    expect_identical(
        names(l_emp$surface),
        c(
            "id",
            "name",
            "class",
            "surface_type",
            "construction_name",
            "space_name",
            "zone_name",
            "outside_boundary_condition",
            "outside_boundary_condition_object",
            "sun_exposure",
            "wind_exposure"
        )
    )
    expect_identical(
        names(l_emp$subsurface),
        c(
            "id",
            "name",
            "class",
            "surface_type",
            "construction_name",
            "building_surface_name",
            "outside_boundary_condition_object",
            "zone_name",
            "space_name"
        )
    )
    expect_identical(
        names(l_emp$shading),
        c(
            "id",
            "name",
            "class",
            "surface_type",
            "base_surface_name",
            "zone_name",
            "space_name"
        )
    )
    expect_identical(
        names(l_emp$daylighting_point),
        c("id", "name", "class", "zone_name")
    )
    expect_identical(names(l_emp$vertices), c("id", "index", "x", "y", "z"))
    for (nm in expected_names[-(1:2)]) {
        expect_s3_class(l_emp[[nm]], "data.table")
        expect_identical(nrow(l_emp[[nm]]), 0L)
        expect_false(any(c("mult", "name_lower") %in% names(l_emp[[nm]])))
    }
    expect_type(l_emp$zone$dir_relative_north, "double")

    # 2. Coordinate systems on relative model with nonzero zone origins (HospitalLowEnergy)
    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "HospitalLowEnergy.idf"
    ))
    geom <- idf$geometry()
    orig_ggr <- unlist(idf$GlobalGeometryRules$value(3:5), use.names = FALSE)
    u_before <- geom$uuid()

    # Pick a surface in a zone with non-zero origin
    l_rel <- geom$as_list(coord_system = "relative")
    l_null <- geom$as_list(coord_system = NULL)
    l_world <- geom$as_list(coord_system = "world")
    l_abs <- geom$as_list(coord_system = "absolute")

    expect_identical(names(l_world), expected_names)
    expect_identical(l_rel, l_null)
    expect_identical(l_world, l_abs)
    expect_identical(l_world$rules$coordinate_system, "world")
    expect_identical(
        l_world$rules$rectangular_surface_coordinate_system,
        "world"
    )
    expect_identical(
        l_world$rules$daylighting_reference_point_coordinate_system,
        "world"
    )
    expect_identical(l_rel$rules$coordinate_system, "relative")

    # World coordinates actually differ from relative coordinates when zone origin != 0
    nz_zone <- l_rel$zone[x != 0 | y != 0 | z != 0][1L]
    nz_surf <- l_rel$surface[zone_name == nz_zone$name][1L]
    v_rel <- l_rel$vertices[id == nz_surf$id]
    v_world <- l_world$vertices[id == nz_surf$id]
    expect_false(isTRUE(all.equal(v_rel$x, v_world$x)))

    # Strict read-only: parent Idf GlobalGeometryRules, vertices, and geom$uuid() untouched
    expect_identical(
        unlist(idf$GlobalGeometryRules$value(3:5), use.names = FALSE),
        orig_ggr
    )
    expect_identical(geom$rules()$coordinate_system, "relative")
    expect_identical(geom$uuid(), u_before)

    # Already-world model with empty daylighting_point does not leak mult/name_lower
    idf_5z <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "5ZoneAirCooled.idf"
    ))
    g_5z <- idf_5z$geometry()
    g_5z$coord_system("world", "world", "world")
    l_5z_world <- g_5z$as_list(coord_system = "world")
    expect_identical(
        names(l_5z_world$daylighting_point),
        c("id", "name", "class", "zone_name")
    )
    expect_identical(nrow(l_5z_world$daylighting_point), 0L)
    for (nm in expected_names[-(1:2)]) {
        expect_false(any(c("mult", "name_lower") %in% names(l_5z_world[[nm]])))
    }

    # 3. Deep-copy isolation: mutating returned tables never pollutes subsequent exports or $area()/$azimuth()/$tilt()
    area_before <- geom$area()
    az_before <- geom$azimuth()
    tilt_before <- geom$tilt()

    l_mut <- geom$as_list(coord_system = "world")
    data.table::set(l_mut$vertices, NULL, "x", 999999)
    data.table::set(l_mut$surface, NULL, "zone_name", "CORRUPTED")
    l_mut$rules$coordinate_system <- "CORRUPTED"

    expect_identical(geom$as_list(coord_system = "world"), l_world)
    expect_identical(geom$area(), area_before)
    expect_identical(geom$azimuth(), az_before)
    expect_identical(geom$tilt(), tilt_before)

    # 4. Parent edit synced and reflected immediately in $as_list()
    surf_id <- l_rel$surface$id[[1L]]
    idf$object(surf_id)$set(vertex_1_x_coordinate = 123.456)
    expect_false(identical(geom$uuid(), u_before))
    l_after <- geom$as_list(coord_system = NULL)
    expect_equal(l_after$vertices[id == surf_id & index == 1L]$x, 123.456)

    # Invalid coord_system rejected
    expect_error(geom$as_list(coord_system = "invalid"))
})

test_that("IdfGeometry$as_list() normalizes zone/space ownership and filters type/zone/space/surface", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    # 1. Zone/space enrichment on subsurface & shading (including Site/Building shading -> NA)
    idf_shd <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "4ZoneWithShading_Simple_1.idf"
    ))
    g_shd <- suppressWarnings(idf_shd$geometry())
    l_shd <- g_shd$as_list()

    expect_true(all(c("zone_name", "space_name") %in% names(l_shd$subsurface)))
    expect_true(all(c("zone_name", "space_name") %in% names(l_shd$shading)))
    expect_false(anyNA(l_shd$subsurface$zone_name))

    site_bldg_shd <- l_shd$shading[
        surface_type %in% c("SiteShading", "BuildingShading")
    ]
    zone_shd <- l_shd$shading[surface_type == "ZoneShading"]
    expect_gt(nrow(site_bldg_shd), 0L)
    expect_gt(nrow(zone_shd), 0L)
    expect_true(all(is.na(site_bldg_shd$zone_name)))
    expect_true(all(is.na(site_bldg_shd$space_name)))
    expect_false(anyNA(zone_shd$zone_name))

    # Subsetting to type = "shading" alone still preserves parent zone_name on zone shadings
    l_shd_only <- g_shd$as_list(type = "shading")
    expect_identical(nrow(l_shd_only$surface), 0L)
    expect_identical(l_shd_only$shading, l_shd$shading)
    expect_identical(
        sort(unique(l_shd_only$vertices$id)),
        sort(unique(l_shd_only$shading$id))
    )

    # Filtering Shading:Fin by its positive IDF ID retains both Left (+id) and Right (-id) fins
    fin_id <- idf_shd$object_id("Shading:Fin", simplify = TRUE)[[1L]]
    l_fin <- g_shd$as_list(surface = fin_id)
    expect_identical(nrow(l_fin$surface), 0L)
    expect_identical(nrow(l_fin$subsurface), 0L)
    expect_identical(sort(l_fin$shading$id), c(-fin_id, fin_id))
    expect_identical(sort(unique(l_fin$vertices$id)), c(-fin_id, fin_id))

    # GlazedDoor is excluded when "door" is omitted (type = "wall") and included by type = "door"
    win_const <- idf_shd$object(l_shd$subsurface[
        surface_type == "Window"
    ]$id[[1L]])$Construction_Name
    wall_name <- l_shd$surface[surface_type == "Wall"]$name[[1L]]
    gd_obj <- idf_shd$add(
        GlazedDoor = list(
            "Test_Glazed_Door",
            win_const,
            wall_name,
            NULL,
            1,
            0.5,
            0.0,
            1.0,
            2.0
        )
    )[[1L]]
    gd_id <- gd_obj$id()
    l_wall_only <- suppressWarnings(g_shd$as_list(type = "wall"))
    expect_identical(nrow(l_wall_only$subsurface), 0L)
    expect_false(gd_id %in% l_wall_only$vertices$id)
    l_door_only <- g_shd$as_list(type = "door")
    expect_true(gd_id %in% l_door_only$subsurface$id)
    expect_true(gd_id %in% l_door_only$vertices$id)

    # Standalone site shading with 0 surfaces still carries NA zone_name/space_name
    idf_site <- empty_idf(LATEST_EPLUS_VER)
    idf_site$add(
        Building = list("B_Site", 0),
        GlobalGeometryRules = list(
            "UpperLeftCorner",
            "Counterclockwise",
            "World",
            "World",
            "World"
        ),
        Shading_Site_Detailed = list(
            "Standalone_Shade",
            NULL,
            4,
            0,
            0,
            0,
            2,
            0,
            0,
            2,
            2,
            0,
            0,
            2,
            0
        )
    )
    l_site <- idf_site$geometry()$as_list()
    expect_identical(nrow(l_site$surface), 0L)
    expect_identical(nrow(l_site$shading), 1L)
    expect_identical(l_site$shading$zone_name, NA_character_)
    expect_identical(l_site$shading$space_name, NA_character_)

    # 2. Space ownership & filtering (5ZoneAirCooledWithSpaces)
    idf_sp <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "5ZoneAirCooledWithSpaces.idf"
    ))
    g_sp <- idf_sp$geometry()
    l_sp <- g_sp$as_list()
    expect_gt(nrow(l_sp$space), 0L)
    expect_false(anyNA(l_sp$subsurface$zone_name))
    expect_false(anyNA(l_sp$shading$zone_name))
    # Subsurface & shading space_name match their parent building surfaces exactly
    surf_space <- setNames(l_sp$surface$space_name, l_sp$surface$name)
    expect_identical(
        l_sp$subsurface$space_name,
        unname(surf_space[l_sp$subsurface$building_surface_name])
    )
    expect_identical(
        l_sp$shading$space_name,
        unname(surf_space[l_sp$shading$base_surface_name])
    )
    expect_true(any(!is.na(l_sp$subsurface$space_name)))

    sp1_name <- l_sp$subsurface[!is.na(space_name)]$space_name[[1L]]
    sp1_id <- l_sp$space[name == sp1_name]$id[[1L]]
    l_sp_chr <- g_sp$as_list(space = tolower(sp1_name))
    l_sp_int <- g_sp$as_list(space = sp1_id)
    expect_identical(l_sp_chr, l_sp_int)
    expect_identical(l_sp_chr$space$name, sp1_name)
    expect_true(all(l_sp_chr$surface$space_name == sp1_name))
    expect_gt(nrow(l_sp_chr$subsurface), 0L)
    expect_true(all(l_sp_chr$subsurface$space_name == sp1_name))
    expect_false(any(c("mult", "name_lower") %in% names(l_sp_chr$space)))

    # Shading attached to a space-assigned surface inherits both zone_name and space_name
    sp_surf <- l_sp$surface[space_name == sp1_name]$name[[1L]]
    sp_zone <- l_sp$surface[name == sp_surf]$zone_name[[1L]]
    u_sp_before <- g_sp$uuid()
    idf_sp$add(
        Shading_Zone_Detailed = list(
            "Space_Attached_Shade",
            sp_surf,
            NULL,
            4,
            0,
            0,
            2,
            1,
            0,
            2,
            1,
            1,
            2,
            0,
            1,
            2
        )
    )
    expect_false(identical(g_sp$uuid(), u_sp_before))
    l_sp_shd <- g_sp$as_list(space = sp1_name)
    expect_identical(l_sp_shd$shading$name, "Space_Attached_Shade")
    expect_identical(l_sp_shd$shading$zone_name, sp_zone)
    expect_identical(l_sp_shd$shading$space_name, sp1_name)

    # Multiple spaces sharing a single zone must not duplicate zone rows
    dup_zone <- l_sp$space[, .N, by = "zone"][N > 1L]$zone[[1L]]
    multi_sp <- l_sp$space[zone == dup_zone]$name
    l_multi_sp <- g_sp$as_list(space = multi_sp)
    expect_identical(nrow(l_multi_sp$zone), length(unique(l_multi_sp$zone$id)))

    # 3. HospitalLowEnergy: type = character(0), excluding daylighting, zone/surface filtering
    idf_h <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "HospitalLowEnergy.idf"
    ))
    g_h <- idf_h$geometry()
    l_h <- g_h$as_list()

    # type = character(0) keeps distinct typed 0-row schemas per table
    l_empty_type <- g_h$as_list(type = character(0L))
    expect_identical(nrow(l_empty_type$surface), 0L)
    expect_identical(nrow(l_empty_type$subsurface), 0L)
    expect_identical(nrow(l_empty_type$shading), 0L)
    expect_identical(nrow(l_empty_type$daylighting_point), 0L)
    expect_identical(nrow(l_empty_type$vertices), 0L)
    expect_identical(names(l_empty_type$surface), names(l_h$surface))
    expect_identical(names(l_empty_type$subsurface), names(l_h$subsurface))
    expect_identical(names(l_empty_type$shading), names(l_h$shading))
    expect_identical(
        names(l_empty_type$daylighting_point),
        names(l_h$daylighting_point)
    )
    expect_identical(names(l_empty_type$vertices), names(l_h$vertices))

    # Excluding "daylighting" clears daylighting_point and removes their vertices
    l_no_dayl <- g_h$as_list(
        type = c("floor", "wall", "roof", "window", "door", "shading")
    )
    expect_identical(nrow(l_no_dayl$daylighting_point), 0L)
    expect_identical(
        names(l_no_dayl$daylighting_point),
        names(l_h$daylighting_point)
    )
    expect_false(any(l_h$daylighting_point$id %in% l_no_dayl$vertices$id))

    # type = "daylighting" keeps only daylighting points and their vertices
    l_dayl_only <- g_h$as_list(type = "daylighting")
    expect_identical(nrow(l_dayl_only$surface), 0L)
    expect_identical(nrow(l_dayl_only$subsurface), 0L)
    expect_identical(nrow(l_dayl_only$shading), 0L)
    expect_identical(
        nrow(l_dayl_only$daylighting_point),
        nrow(l_h$daylighting_point)
    )
    expect_identical(
        sort(unique(l_dayl_only$vertices$id)),
        sort(unique(l_h$daylighting_point$id))
    )

    # Zone filtering by case-insensitive name & integer ID, with no duplicated daylighting points
    dayl_zone_name <- l_h$daylighting_point$zone_name[[1L]]
    dayl_zone_id <- l_h$zone[name == dayl_zone_name]$id[[1L]]
    expected_dayl_ids <- l_h$daylighting_point[zone_name == dayl_zone_name]$id

    l_z_chr <- g_h$as_list(zone = tolower(dayl_zone_name))
    l_z_int <- g_h$as_list(zone = dayl_zone_id)
    expect_identical(l_z_chr, l_z_int)
    expect_identical(l_z_chr$zone$name, dayl_zone_name)
    expect_true(all(l_z_chr$surface$zone_name == dayl_zone_name))
    expect_identical(
        sort(l_z_chr$daylighting_point$id),
        sort(expected_dayl_ids)
    )
    expect_false(any(c("mult", "name_lower") %in% names(l_z_chr$zone)))

    # Combined type + zone filtering (e.g. type = "daylighting" or "window" with zone)
    l_z_dayl <- g_h$as_list(type = "daylighting", zone = dayl_zone_name)
    expect_identical(nrow(l_z_dayl$surface), 0L)
    expect_identical(
        sort(l_z_dayl$daylighting_point$id),
        sort(expected_dayl_ids)
    )
    expect_identical(
        sort(unique(l_z_dayl$vertices$id)),
        sort(expected_dayl_ids)
    )

    win_zone <- l_h$subsurface[surface_type == "Window"]$zone_name[[1L]]
    expected_win_ids <- l_h$subsurface[
        surface_type == "Window" & zone_name == win_zone
    ]$id
    l_z_win <- g_h$as_list(type = "window", zone = win_zone)
    expect_identical(nrow(l_z_win$surface), 0L)
    expect_identical(sort(l_z_win$subsurface$id), sort(expected_win_ids))
    expect_true(all(l_z_win$subsurface$zone_name == win_zone))
    expect_identical(sort(unique(l_z_win$vertices$id)), sort(expected_win_ids))

    # Surface filtering by integer ID MUST also filter shading (both keeping target shading and excluding non-target shadings)
    target_surf_id <- l_h$surface$id[[1L]]
    target_surf_name <- l_h$surface$name[[1L]]
    l_surf_int <- g_h$as_list(surface = target_surf_id)
    l_surf_chr <- g_h$as_list(surface = tolower(target_surf_name))
    expect_identical(l_surf_int, l_surf_chr)
    expect_identical(l_surf_int$surface$id, target_surf_id)
    expect_identical(nrow(l_surf_int$subsurface), 0L)
    expect_identical(nrow(l_surf_int$shading), 0L)
    expect_false(any(c("mult", "name_lower") %in% names(l_surf_int$surface)))

    target_shd_id <- l_h$shading$id[[1L]]
    target_shd_name <- l_h$shading$name[[1L]]
    l_shd_int <- g_h$as_list(surface = target_shd_id)
    l_shd_chr <- g_h$as_list(surface = tolower(target_shd_name))
    expect_identical(l_shd_int, l_shd_chr)
    expect_identical(nrow(l_shd_int$surface), 0L)
    expect_identical(l_shd_int$shading$id, target_shd_id)
    expect_identical(unique(l_shd_int$vertices$id), target_shd_id)

    # Unmatched zone returns clean 0-row schemas across all tables
    l_none <- g_h$as_list(zone = "NO_SUCH_ZONE")
    expect_identical(nrow(l_none$zone), 0L)
    expect_identical(nrow(l_none$surface), 0L)
    expect_identical(nrow(l_none$subsurface), 0L)
    expect_identical(nrow(l_none$shading), 0L)
    expect_identical(nrow(l_none$daylighting_point), 0L)
    expect_identical(nrow(l_none$vertices), 0L)
    expect_identical(names(l_none$subsurface), names(l_h$subsurface))
    expect_identical(names(l_none$shading), names(l_h$shading))
})

test_that("Rotated-zone coordinate conversion matches EnergyPlus convention and round-trips", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- empty_idf(LATEST_EPLUS_VER)
    idf$add(
        Building = list("RotatedBldg", 0),
        GlobalGeometryRules = list(
            "UpperLeftCorner",
            "Counterclockwise",
            "Relative",
            "Relative",
            "Relative"
        ),
        Material_NoMass = list("Mat1", "Smooth", 0.5),
        Construction = list("Const1", "Mat1"),
        Zone = list("RotZone90", 90, 10, 20, 5),
        Zone = list("RotZone30", 30, -5, 12, 3),
        Zone = list("EmptyRotZone", 45, 1, 2, 3),
        BuildingSurface_Detailed = list(
            "Wall90",
            "Wall",
            "Const1",
            "RotZone90",
            NULL,
            "Outdoors",
            NULL,
            "SunExposed",
            "WindExposed",
            NULL,
            4,
            0,
            0,
            0,
            3,
            0,
            0,
            3,
            4,
            2,
            0,
            4,
            2
        ),
        BuildingSurface_Detailed = list(
            "Wall30",
            "Wall",
            "Const1",
            "RotZone30",
            NULL,
            "Outdoors",
            NULL,
            "SunExposed",
            "WindExposed",
            NULL,
            4,
            0,
            0,
            0,
            2,
            6,
            1,
            2,
            6,
            4,
            0,
            0,
            3
        )
    )

    geom <- idf$geometry()
    l_rel0 <- geom$as_list(coord_system = "relative")
    l_world <- geom$as_list(coord_system = "world")

    id90 <- l_rel0$surface[name == "Wall90"]$id
    id30 <- l_rel0$surface[name == "Wall30"]$id

    # Zone rotated 90 deg clockwise around Z then translated by (10, 20, 5):
    # (x_w, y_w, z_w) = (y_r + 10, -x_r + 20, z_r + 5)
    v90_world <- l_world$vertices[id == id90]
    expect_equal(v90_world$x, c(10, 10, 14, 14), tolerance = 1e-12)
    expect_equal(v90_world$y, c(20, 17, 17, 20), tolerance = 1e-12)
    expect_equal(v90_world$z, c(5, 5, 7, 7), tolerance = 1e-12)

    # Zone rotated 30 deg clockwise around Z then translated by (-5, 12, 3):
    # (2, 6, 1) -> (2*sqrt(3)/2 + 6*0.5 - 5, -2*0.5 + 6*sqrt(3)/2 + 12, 4)
    v30_world <- l_world$vertices[id == id30]
    expect_equal(
        v30_world$x,
        c(-5, sqrt(3) - 2, sqrt(3) - 2, -5),
        tolerance = 1e-12
    )
    expect_equal(
        v30_world$y,
        c(12, 3 * sqrt(3) + 11, 3 * sqrt(3) + 11, 12),
        tolerance = 1e-12
    )
    expect_equal(v30_world$z, c(3, 4, 7, 6), tolerance = 1e-12)

    # Round-trip: relative -> world -> relative -> world via $coord_system() and $as_list()
    geom$coord_system("world", "world", "world")
    expect_equal(
        geom$as_list(coord_system = NULL)$vertices,
        l_world$vertices,
        tolerance = 1e-12
    )
    expect_equal(
        geom$as_list(coord_system = "relative")$vertices,
        l_rel0$vertices,
        tolerance = 1e-12
    )

    geom$coord_system("relative", "relative", "relative")
    expect_equal(
        geom$as_list(coord_system = NULL)$vertices,
        l_rel0$vertices,
        tolerance = 1e-12
    )

    geom$coord_system("world", "world", "world")
    expect_equal(
        geom$as_list(coord_system = NULL)$vertices,
        l_world$vertices,
        tolerance = 1e-12
    )
})

# vim: set fdm=marker:
