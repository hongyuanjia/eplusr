# TABLE {{{
next_ids <- function(x, n) seq.int(nrow(x) + 1L, length.out = n)

test_that("table", {
    skip_on_cran()

    idf_env <- parse_idf_file(idftext("idf"))
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()
    cls_id <- function() get_idd_class(idd_env, class_name)$class_id
    fld_id <- function(ind) get_idd_field(idd_env, class_name, ind)$field_id

    # OBJECT {{{
    expect_equal(get_idf_object(idd_env, idf_env, 1),
        data.table(rleid = 1L, class_id = 1L, class_name = "Version",
            object_id = 5L, object_name = NA_character_,
            object_name_lower = NA_character_, comment = list()
        )
    )
    expect_equal(get_idf_object(idd_env, idf_env, "Version"),
        data.table(rleid = 1L, class_id = 1L, class_name = "Version",
            object_id = 5L, object_name = NA_character_,
            object_name_lower = NA_character_, comment = list()
        )
    )
    expect_equal(get_idf_object(idd_env, idf_env, "Version", 5),
        data.table(rleid = 1L, class_id = 1L, class_name = "Version",
            object_id = 5L, object_name = NA_character_,
            object_name_lower = NA_character_, comment = list()
        )
    )
    expect_equal(get_idf_object(idd_env, idf_env, "Version", 5, c("num_fields")),
        data.table(rleid = 1L, class_id = 1L, class_name = "Version",
            object_id = 5L, object_name = NA_character_,
            object_name_lower = NA_character_, comment = list(), num_fields = 1L
        )
    )
    expect_equal(get_idf_object(idd_env, idf_env), setcolorder(add_rleid(add_class_name(idd_env, copy(idf_env$object))), c("rleid", "class_id", "class_name")))
    expect_equal(get_idf_object(idd_env, idf_env, property = "has_name"),
        setcolorder(add_rleid(add_class_property(idd_env, add_class_name(idd_env, copy(idf_env$object)), "has_name")),
            c("rleid", "class_id", "class_name")
        )
    )
    expect_equal(get_idf_object(idd_env, idf_env, 58, property = "has_name")$has_name, c(TRUE, TRUE))
    expect_equal(get_idf_object(idd_env, idf_env, 58)$object_id, c(1L, 4L))
    expect_equal(get_idf_object(idd_env, idf_env, 58, c("WD02", "WD01"))$object_id, c(4L, 1L))
    expect_equal(get_idf_object(idd_env, idf_env, "Material")$object_id, c(1L, 4L))
    expect_equal(get_idf_object(idd_env, idf_env, "Material", c("WD02", "WD01"))$object_id, c(4L, 1L))
    expect_error(get_idf_object(idd_env, idf_env, 2), class = "eplusr_error_invalid_class_index")
    expect_error(get_idf_object(idd_env, idf_env, "Branch"), class = "eplusr_error_invalid_class_name")
    expect_error(get_idf_object(idd_env, idf_env, "Material", "wrong"), class = "eplusr_error_invalid_object_name")
    expect_error(get_idf_object(idd_env, idf_env, "Material", 15), class = "eplusr_error_invalid_object_id")
    expect_equal(get_idf_object(idd_env, idf_env, 58, c("wd02", "wd01"), ignore_case = TRUE)$object_id, c(4L, 1L))

    expect_equal(get_idf_object_multi_scope(idd_env, idf_env)$object_id, 1:5)
    expect_equal(get_idf_object_multi_scope(idd_env, idf_env, 1, "Construction", "Thermal Zones and Surfaces"),
        data.table(rleid = 1:3,
            class_id = get_idd_class(idd_env, c("Material", "Construction", "BuildingSurface:Detailed"))$class_id,
            class_name = c("Material", "Construction", "BuildingSurface:Detailed"),
            object_id = 1:3,
            object_name = c("WD01", "WALL-1", "WALL-1PF"),
            object_name_lower = c("wd01", "wall-1", "wall-1pf"),
            comment = list(" this is a test comment for WD01", NULL, NULL)
        )
    )

    # can stop if same names found in input class
    idf_env1 <- idf_env
    idf_env1$object <- rbindlist(list(idf_env1$object, idf_env1$object[1][, object_id := 6L]))
    expect_error(get_idf_object(idd_env, idf_env1, object = "WD01"), class = "eplusr_error_multi_match_by_name")

    expect_error(get_idf_object_id(idd_env, idf_env, 10000), class = "eplusr_error_invalid_class_index")
    expect_error(get_idf_object_id(idd_env, idf_env, "Branch"), class = "eplusr_error_invalid_class_name")
    expect_equal(get_idf_object_id(idd_env, idf_env),
        list(Version = 5L, Material = c(1L, 4L), Construction = 2L, `BuildingSurface:Detailed` = 3L)
    )
    expect_equal(get_idf_object_id(idd_env, idf_env, simplify = TRUE), 1L:5L)
    expect_equal(get_idf_object_id(idd_env, idf_env, "Material"), list(Material = c(1L, 4L)))
    expect_equal(get_idf_object_id(idd_env, idf_env, 58), list(Material = c(1L, 4L)))
    expect_equal(get_idf_object_id(idd_env, idf_env, 58, simplify = TRUE), c(1L, 4L))
    expect_equal(get_idf_object_id(idd_env, idf_env, "Material", simplify = TRUE), c(1L, 4L))

    expect_equal(get_idf_object_name(idd_env, idf_env),
        list(Version = NA_character_, Material = c("WD01", "WD02"),
            Construction = "WALL-1", `BuildingSurface:Detailed` = "WALL-1PF")
    )
    expect_equal(get_idf_object_name(idd_env, idf_env, simplify = TRUE),
        c("WD01", "WALL-1", "WALL-1PF", "WD02", NA_character_)
    )

    expect_equal(get_idf_object_num(idd_env, idf_env), 5L)
    expect_equal(get_idf_object_num(idd_env, idf_env, c(58, 58, 100)), c(2L, 2L, 0L))
    expect_error(get_idf_object_num(idd_env, idf_env, c(58, 58, 10000)), class = "eplusr_error_invalid_class_index")
    expect_equal(get_idf_object_num(idd_env, idf_env, c("Material", "Material")), c(2L, 2L))
    expect_equal(get_idf_object_num(idd_env, idf_env, c("Material", "Material", "Branch")), c(2L, 2L, 0L))
    expect_equal(get_idf_object_num(idd_env, idf_env, c("Version", "Material")), c(1L, 2L))

    expect_equal(get_idf_object_name(idd_env, idf_env, "Material"), list(Material = c("WD01", "WD02")))
    expect_equal(get_idf_object_name(idd_env, idf_env, 58), list(Material = c("WD01", "WD02")))
    expect_equal(get_idf_object_name(idd_env, idf_env, 58, simplify = TRUE), c("WD01", "WD02"))
    expect_equal(get_idf_object_name(idd_env, idf_env, "Material", simplify = TRUE), c("WD01", "WD02"))
    expect_equal(get_idf_object_name(idd_env, idf_env, c("Version", "Material")), list(Version = NA_character_, Material = c("WD01", "WD02")))
    expect_equal(get_idf_object_name(idd_env, idf_env, c("Version", "Material"), simplify = TRUE), c(NA_character_, c("WD01", "WD02")))

    expect_equal(get_idf_object_id(idd_env, idf_env, 1), list(Version = 5L))
    expect_equal(get_idf_object_id(idd_env, idf_env, "Version"), list(Version = 5L))
    expect_equal(get_idf_object_id(idd_env, idf_env, 1, simplify = TRUE), 5L)
    expect_equal(get_idf_object_id(idd_env, idf_env, "Version", simplify = TRUE), 5L)

    expect_equal(get_object_info(add_class_name(idd_env, idf_env$object[1])), " #1| Object ID [1] (name 'WD01') in class 'Material'")
    expect_equal(get_object_info(add_class_name(idd_env, idf_env$object[5])), " #1| Object ID [5] in class 'Version'")
    expect_equal(get_object_info(add_class_name(idd_env, idf_env$object[1]), "class"), " #1| Class 'Material'")
    expect_equal(get_object_info(add_class_name(idd_env, idf_env$object[c(1, 4)]), c("id", "class"), by_class = TRUE), " #1| Object ID [1] and ID [4] in class 'Material'")
    expect_equal(get_object_info(add_class_name(idd_env, idf_env$object[c(1, 4)][, rleid := 5:6]), "class", by_class = TRUE), sprintf(" #%i| Class 'Material'", 5:6))
    expect_equal(get_object_info(idf_env$object[1], c("id", "name")), " #1| Object ID [1] (name 'WD01')")
    expect_equal(get_object_info(idf_env$object[1], c("name", "id")), " #1| Object name 'WD01'(ID [1])")
    expect_equal(get_object_info(idf_env$object[1], c("name")), " #1| Object name 'WD01'")
    expect_equal(get_object_info(idf_env$object[1], c("name"), name_prefix = FALSE), " #1| Object 'WD01'")

    # can init object table
    expect_equal(init_idf_object(idd_env, idf_env, c("Version", rep("Material", 2))),
        data.table(rleid = 1:3, class_id = c(1L, 58L, 58L),
            class_name = c("Version", "Material", "Material"),
            group_id = c(1L, 5L, 5L), object_id = 6:8,
            object_name = c(NA_character_, "Material", "Material 1"),
            object_name_lower = c(NA_character_, "material", "material 1"),
            comment = list()
        )
    )
    expect_equal(init_idf_object(idd_env, NULL, "Material", name = FALSE),
        data.table(rleid = 1L, class_id = 58L,
            class_name = "Material", group_id = 5L, object_id = 1L,
            object_name = NA_character_, object_name_lower = NA_character_,
            comment = list()
        )
    )
    # }}}

    # VALUE {{{
    class_name <- "Material"
    # get all value from current idf {{{
    expect_equal(nrow(get_idf_value(idd_env, idf_env)), 47L)
    expect_equal(names(get_idf_value(idd_env, idf_env)),
        c("rleid", "class_id", "class_name", "object_id", "object_name",
        "field_id", "field_index", "field_name", "value_id", "value_chr", "value_num"
        )
    )
    # }}}
    # get value from class {{{
    # get values from certain class {{{
    expect_silent({val <- get_idf_value(idd_env, idf_env, "Material")})
    expect_equal(val$value_id, c(1:9, 41:44, 46:47))
    expect_equal(val$object_id, c(rep(1L, 9), rep(4L, 6)))
    expect_equal(val$field_id, fld_id(c(1:9, 1:6)))
    expect_equal(val$class_id, rep(cls_id(), 15))
    expect_equal(val$field_index, c(1:9, 1:6))
    expect_equal(val$field_name,
       c(
          c("Name", "Roughness", "Thickness", "Conductivity", "Density",
            "Specific Heat", "Thermal Absorptance", "Solar Absorptance",
            "Visible Absorptance"),
          c("Name", "Roughness", "Thickness", "Conductivity", "Density",
              "Specific Heat"
          )
       )
    )
    expect_equal(val$rleid, rep(1L, 15))
    expect_equal(val$class_name, rep("Material", 15))
    expect_equal(val$object_name, c(rep("WD01", 9), rep("WD02", 6)))
    # }}}
    # get values from class but ensure all objects have same field {{{
    expect_silent({val <- get_idf_value(idd_env, idf_env, "Material", align = TRUE)})
    expect_equal(val$value_id, c(1:9, 41:44, 46:47, -1:-3))
    expect_equal(val$object_id, rep(c(1L, 4L), each = 9))
    expect_equal(val$field_id, fld_id(rep(1:9, 2)))
    expect_equal(val$class_id, rep(cls_id(), 18))
    expect_equal(val$field_index, rep(1:9, 2))
    expect_equal(val$field_name,
       rep(
          c("Name", "Roughness", "Thickness", "Conductivity", "Density",
            "Specific Heat", "Thermal Absorptance", "Solar Absorptance",
            "Visible Absorptance"),
         2
       )
    )
    expect_equal(val$rleid, rep(1L, 18))
    expect_equal(val$class_name, rep("Material", 18))
    expect_equal(val$object_name, rep(c("WD01", "WD02"), each = 9))
    # }}}
    # get values from class and ensure all objects have min required fields {{{
    expect_silent({val <- get_idf_value(idd_env, idf_env, "Material", complete = TRUE)})
    expect_equal(val$value_id, c(1:9, 41:44, 46:47))
    expect_equal(val$object_id, c(rep(1L, 9), rep(4L, 6)))
    expect_equal(val$field_id, fld_id(c(1:9, 1:6)))
    expect_equal(val$class_id, rep(cls_id(), 15))
    expect_equal(val$field_index, c(1:9, 1:6))
    expect_equal(val$field_name,
       c(
          c("Name", "Roughness", "Thickness", "Conductivity", "Density",
            "Specific Heat", "Thermal Absorptance", "Solar Absorptance",
            "Visible Absorptance"),
          c("Name", "Roughness", "Thickness", "Conductivity", "Density", "Specific Heat")
       )
    )
    expect_equal(val$rleid, rep(1L, 15))
    expect_equal(val$class_name, rep("Material", 15))
    expect_equal(val$object_name, c(rep("WD01", 9), rep("WD02", 6)))
    # }}}
    # get values from class and ensure all objects have min required fields and same field number {{{
    expect_silent({val <- get_idf_value(idd_env, idf_env, "Material", align = TRUE, complete = TRUE)})
    expect_equal(val$value_id, c(1:9, 41:44, 46:47, -1:-3))
    expect_equal(val$object_id, rep(c(1L, 4L), each = 9))
    expect_equal(val$field_id, fld_id(rep(1:9, 2)))
    expect_equal(val$class_id, rep(cls_id(), 18))
    expect_equal(val$field_index, rep(1:9, 2))
    expect_equal(val$field_name,
       rep(
          c("Name", "Roughness", "Thickness", "Conductivity", "Density",
            "Specific Heat", "Thermal Absorptance", "Solar Absorptance",
            "Visible Absorptance"),
         2
       )
    )
    expect_equal(val$rleid, rep(1L, 18))
    expect_equal(val$class_name, rep("Material", 18))
    expect_equal(val$object_name, rep(c("WD01", "WD02"), each = 9))
    # }}}
    # get values from class and ensure all objects have all fields {{{
    expect_silent({
        val <- get_idf_value(idd_env, idf_env, "Material", all = TRUE)
    })
    expect_equal(val$value_id, c(1:9, -1:-3, 41:44, 46:47, -4:-9))
    expect_equal(val$object_id, rep(c(1L, 4L), each = 12))
    expect_equal(val$field_id, fld_id(rep(1:12, 2)))
    expect_equal(val$class_id, rep(cls_id(), 24))
    expect_equal(val$field_index, rep(1:12, 2))
    expect_equal(
        val$field_name,
        rep(
            c(
                "Name",
                "Roughness",
                "Thickness",
                "Conductivity",
                "Density",
                "Specific Heat",
                "Thermal Absorptance",
                "Solar Absorptance",
                "Visible Absorptance",
                "Thermal Absorptance Inside Face",
                "Solar Absorptance Inside Face",
                "Visible Absorptance Inside Face"
            ),
            2
        )
    )
    expect_equal(val$rleid, rep(1L, 24))
    expect_equal(val$class_name, rep("Material", 24))
    expect_equal(val$object_name, rep(c("WD01", "WD02"), each = 12))
    expect_equal(
        get_idf_value(idd_env, idf_env, "Material", all = TRUE),
        get_idf_value(idd_env, idf_env, "Material", all = TRUE, align = TRUE)
    )
    # }}}
    # }}}
    # get value from object {{{
    # get values from certain class {{{
    expect_silent({val <- get_idf_value(idd_env, idf_env, object = c("WD01", "WD02"))})
    expect_equal(val$value_id, c(1:9, 41:44, 46:47))
    expect_equal(val$object_id, c(rep(1L, 9), rep(4L, 6)))
    expect_equal(val$field_id, fld_id(c(1:9, 1:6)))
    expect_equal(val$class_id, rep(cls_id(), 15))
    expect_equal(val$field_index, c(1:9, 1:6))
    expect_equal(val$field_name,
       c(
          c("Name", "Roughness", "Thickness", "Conductivity", "Density",
            "Specific Heat", "Thermal Absorptance", "Solar Absorptance",
            "Visible Absorptance"),
          c("Name", "Roughness", "Thickness", "Conductivity", "Density",
            "Specific Heat")
       )
    )
    expect_equal(val$rleid, c(rep(1L, 9), rep(2L, 6)))
    expect_equal(val$class_name, rep("Material", 15))
    expect_equal(val$object_name, c(rep("WD01", 9), rep("WD02", 6)))
    # }}}
    # get values from class but ensure all objects have same field {{{
    expect_silent({val <- get_idf_value(idd_env, idf_env, object = c("WD01", "WD02"), align = TRUE)})
    expect_equal(val$value_id, c(1:9, 41:44, 46:47, -1:-3))
    expect_equal(val$object_id, rep(c(1L, 4L), each = 9))
    expect_equal(val$field_id, fld_id(rep(1:9, 2)))
    expect_equal(val$class_id, rep(cls_id(), 18))
    expect_equal(val$field_index, rep(1:9, 2))
    expect_equal(val$field_name,
       rep(
          c("Name", "Roughness", "Thickness", "Conductivity", "Density",
            "Specific Heat", "Thermal Absorptance", "Solar Absorptance",
            "Visible Absorptance"),
         2
       )
    )
    expect_equal(val$rleid, rep(c(1L, 2L), each = 9))
    expect_equal(val$class_name, rep("Material", 18))
    expect_equal(val$object_name, rep(c("WD01", "WD02"), each = 9))
    # }}}
    # get values from class and ensure all objects have min required fields {{{
    expect_silent({val <- get_idf_value(idd_env, idf_env, object = c("WD01", "WD02"), complete = TRUE)})
    expect_equal(val$value_id, c(1:9, 41:44, 46:47))
    expect_equal(val$object_id, c(rep(1L, 9), rep(4L, 6)))
    expect_equal(val$field_id, fld_id(c(1:9, 1:6)))
    expect_equal(val$class_id, rep(cls_id(), 15))
    expect_equal(val$field_index, c(1:9, 1:6))
    expect_equal(val$field_name,
       c(
          c("Name", "Roughness", "Thickness", "Conductivity", "Density",
            "Specific Heat", "Thermal Absorptance", "Solar Absorptance",
            "Visible Absorptance"),
          c("Name", "Roughness", "Thickness", "Conductivity", "Density", "Specific Heat")
       )
    )
    expect_equal(val$rleid, c(rep(1L, 9), rep(2L, 6)))
    expect_equal(val$class_name, rep("Material", 15))
    expect_equal(val$object_name, c(rep("WD01", 9), rep("WD02", 6)))
    # }}}
    # get values from class and ensure all objects have min required fields and same field number {{{
    expect_silent({val <- get_idf_value(idd_env, idf_env, object = c("WD01", "WD02"), align = TRUE, complete = TRUE)})
    expect_equal(val$value_id, c(1:9, 41:44, 46:47, -1:-3))
    expect_equal(val$object_id, rep(c(1L, 4L), each = 9))
    expect_equal(val$field_id, fld_id(rep(1:9, 2)))
    expect_equal(val$class_id, rep(cls_id(), 18))
    expect_equal(val$field_index, rep(1:9, 2))
    expect_equal(val$field_name,
       rep(
          c("Name", "Roughness", "Thickness", "Conductivity", "Density",
            "Specific Heat", "Thermal Absorptance", "Solar Absorptance",
            "Visible Absorptance"),
         2
       )
    )
    expect_equal(val$rleid, rep(c(1L, 2L), each = 9))
    expect_equal(val$class_name, rep("Material", 18))
    expect_equal(val$object_name, rep(c("WD01", "WD02"), each = 9))
    # }}}
    # get values from class and ensure all objects have all fields {{{
    expect_silent({
        val <- get_idf_value(
            idd_env,
            idf_env,
            object = c("WD01", "WD02"),
            all = TRUE
        )
    })
    expect_equal(val$value_id, c(1:9, -1:-3, 41:44, 46:47, -4:-9))
    expect_equal(val$object_id, rep(c(1L, 4L), each = 12))
    expect_equal(val$field_id, fld_id(rep(1:12, 2)))
    expect_equal(val$class_id, rep(cls_id(), 24))
    expect_equal(val$field_index, rep(1:12, 2))
    expect_equal(
        val$field_name,
        rep(
            c(
                "Name",
                "Roughness",
                "Thickness",
                "Conductivity",
                "Density",
                "Specific Heat",
                "Thermal Absorptance",
                "Solar Absorptance",
                "Visible Absorptance",
                "Thermal Absorptance Inside Face",
                "Solar Absorptance Inside Face",
                "Visible Absorptance Inside Face"
            ),
            2
        )
    )
    expect_equal(val$rleid, rep(c(1L, 2L), each = 12))
    expect_equal(val$class_name, rep("Material", 24))
    expect_equal(val$object_name, rep(c("WD01", "WD02"), each = 12))
    expect_equal(
        get_idf_value(idd_env, idf_env, object = c("WD01", "WD02"), all = TRUE),
        get_idf_value(
            idd_env,
            idf_env,
            object = c("WD01", "WD02"),
            all = TRUE,
            align = TRUE
        )
    )
    # }}}
    # }}}
    # get value from field {{{
    # one class, multiple fields {{{
    class_name <- "BuildingSurface:Detailed"
    expect_silent({val <- get_idf_value(idd_env, idf_env, "BuildingSurface:Detailed", field = 1:24)})
    expect_equal(val$value_id, c(15:38))
    expect_equal(val$object_id, rep(3L, 24))
    expect_equal(val$field_id, fld_id(1:24))
    expect_equal(val$class_id, rep(cls_id(), 24))
    expect_equal(val$field_index, 1:24)
    expect_equal(val$rleid, rep(1L, 24))
    expect_equal(val$class_name, rep("BuildingSurface:Detailed", 24))
    expect_equal(val$object_name, rep("WALL-1PF", 24))
    expect_equal(nrow(get_idf_value(idd_env, idf_env, "Material", field = c(8, 9), align = TRUE)), 4L)
    # }}}
    # one field for each class {{{
    class_name <- c(rep("Material", 2), "BuildingSurface:Detailed")
    expect_silent({val <- get_idf_value(idd_env, idf_env, c("Material", "BuildingSurface:Detailed"), field = c(4, 10))})
    expect_equal(val$value_id, c(4L, 44L, 24L))
    expect_equal(val$object_id, c(1L, 4L, 3L))
    expect_equal(val$field_id, fld_id(c(rep(4L, 2), 10L)))
    expect_equal(val$class_id, cls_id())
    expect_equal(val$field_index, c(rep(4L, 2), 10L))
    expect_equal(val$field_name, c(rep("Conductivity", 2), "View Factor to Ground"))
    expect_equal(val$rleid, c(1L, 1L, 2L))
    expect_equal(val$class_name, c(rep("Material", 2), "BuildingSurface:Detailed"))
    expect_equal(val$object_name, c("WD01", "WD02", "WALL-1PF"))
    expect_equal(nrow(get_idf_value(idd_env, idf_env, c("Material", "BuildingSurface:Detailed"), field = c(9, 24), align = TRUE)), 3)
    # }}}
    expect_equal(nrow(get_idf_value(idd_env, idf_env, object = c("WD01", "WD02"), field = c(4, 9), complete = TRUE)), 15)
    expect_equal(nrow(get_idf_value(idd_env, idf_env, c("Material", "BuildingSurface:Detailed"), field = c(4, 9), complete = TRUE)), 32)
    expect_equal(nrow(get_idf_value(idd_env, idf_env, object = c("WD01", "WD02"), field = c(4, 9), align = TRUE)), 2)
    expect_equal(nrow(get_idf_value(idd_env, idf_env, object = c("WD02"), field = c(4, 9), align = TRUE)), 2)
    expect_equal(nrow(get_idf_value(idd_env, idf_env, c("BuildingSurface:Detailed"), field = c(4, 9), align = TRUE)), 2)
    # }}}

    # misc
    expect_error(get_idf_value(idd_env, idf_env, 10000), class = "eplusr_error_invalid_class_index")
    expect_error(get_idf_value(idd_env, idf_env, ""), class = "eplusr_error_invalid_class_name")
    expect_error(get_idf_value(idd_env, idf_env, object = 10000), class = "eplusr_error_invalid_object_id")
    expect_error(get_idf_value(idd_env, idf_env, object = ""), class = "eplusr_error_invalid_object_name")
    expect_error(get_idf_value(idd_env, idf_env, "Version", field = 2L), class = "eplusr_error_invalid_field_index")
    expect_error(get_idf_value(idd_env, idf_env, "Version", field = "Version"), class = "eplusr_error_invalid_field_name")
    expect_error(get_idf_value(idd_env, idf_env, field = "Version"), class = "eplusr_error_missing_class_or_object")
    expect_error(get_idf_value(idd_env, idf_env, c("Material", "Construction"), field = 1), class = "eplusr_error_invalid_field_length")

    expect_equal(get_idf_value(idd_env, idf_env, "Version")$value_id, 45L)
    expect_equal(get_idf_value(idd_env, idf_env, "Version", field = 1L)$value_id, 45L)
    expect_equal(get_idf_value(idd_env, idf_env, "Version", field = "Version Identifier")$value_id, 45L)
    expect_equal(get_idf_value(idd_env, idf_env, "Material")$value_id, c(1L:9L, 41:44, 46:47))
    fld_nm <- c("Conductivity", "Visible Absorptance")
    expect_equal(get_idf_value(idd_env, idf_env, "Material", field = c(4L, 9L))$value_id, c(4L, 9L, 44L))
    expect_equal(get_idf_value(idd_env, idf_env, "Material", field = fld_nm)$value_id, c(4L, 9L, 44L))
    expect_equal(get_idf_value(idd_env, idf_env, "Material", field = c(4L, 9L), align = TRUE)$value_id, c(4L, 9L, 44L, -1L))
    expect_equal(get_idf_value(idd_env, idf_env, "Material", field = fld_nm, align = TRUE)$value_id, c(4L, 9L, 44L, -1L))
    expect_equal(get_idf_value(idd_env, idf_env, "Material", field = c(4L, 3L), complete = TRUE)$value_id, c(1:6, 41:44, 46:47))
    fld_nm <- c("Layer 3", "Visible Absorptance")
    expect_equal(get_idf_value(idd_env, idf_env, c("Construction", "Material"), field = c(4L, 9L))$value_id, c(13L, 9L))
    expect_equal(get_idf_value(idd_env, idf_env, c("Construction", "Material"), field = fld_nm)$value_id, c(13L, 9L))
    expect_equal(get_idf_value(idd_env, idf_env, c("Construction", "Material"),
            field = c(4L, 9L), align = TRUE)$value_id, c(13L, 9L, -1L)
    )
    expect_equal(get_idf_value(idd_env, idf_env, c("Construction", "Material"),
            field = fld_nm, align = TRUE)$value_id, c(13L, 9L, -1L)
    )

    # can init value table
    idf_env1 <- idf_env
    idf_env1$value <- idf_env1$value[0]
    expect_equal(init_idf_value(idd_env, idf_env1, "Material")$value_id, 1:6)

    class_name <- "Material"
    expect_equal(init_idf_value(idd_env, idf_env, "Material"),
        data.table(rleid = 1L, class_id = cls_id(), class_name = "Material",
            object_id = NA_integer_, object_name = NA_character_,
            field_id = fld_id(1:6), field_index = 1:6,
            field_name = c("Name", "Roughness", "Thickness", "Conductivity", "Density", "Specific Heat"),
            value_id = 48:53, value_chr = NA_character_, value_num = NA_real_
        )
    )
    expect_equal(init_idf_value(idd_env, idf_env, "Material", property = "is_name"),
        data.table(rleid = 1L, class_id = cls_id(), class_name = "Material",
            object_id = NA_integer_, object_name = NA_character_,
            field_id = fld_id(1:6), field_index = 1:6,
            field_name = c("Name", "Roughness", "Thickness", "Conductivity", "Density", "Specific Heat"),
            value_id = 48:53, value_chr = NA_character_, value_num = NA_real_,
            is_name = c(TRUE, rep(FALSE, 5))
        )
    )
    # }}}

    # VALUE RELATION {{{
    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    expect_s3_class(rel <- get_idf_relation(idd_env, idf_env, direction = "ref_to"), "data.table")
    expect_equal(nrow(rel), 21L)

    expect_s3_class(rel <- get_idf_relation(idd_env, idf_env, direction = "ref_by"), "data.table")
    expect_equal(nrow(rel), 21L)

    # can specify object id
    expect_equal(nrow(get_idf_relation(idd_env, idf_env, object_id = 15L, direction = "ref_to")), 1L)
    expect_equal(nrow(get_idf_relation(idd_env, idf_env, object_id = 15L, direction = "ref_by")), 4L)

    # can specify value id
    expect_equal(nrow(get_idf_relation(idd_env, idf_env, value_id = 113L, direction = "ref_to")), 1L)
    expect_equal(nrow(get_idf_relation(idd_env, idf_env, value_id = 118L, direction = "ref_by")), 8L)

    # can specify both object id and value id
    expect_equal(nrow(get_idf_relation(idd_env, idf_env, 15L, 113L, direction = "ref_to")), 1L)

    # can keep all input id
    expect_s3_class(ref <- get_idf_relation(idd_env, idf_env, value_id = 103:113, direction = "ref_to", keep_all = TRUE), "data.table")
    expect_equal(ref$value_id, 103:113)
    expect_equal(ref$src_object_id, c(rep(NA, 10), 12L))

    # can detect multiple depth
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()
    ext_lights_id <- get_idf_object(idd_env, idf_env, "Exterior:Lights", "ExtLights")$object_id
    always_on_id <- get_idf_object(idd_env, idf_env, "Schedule:Constant", "AlwaysOn")$object_id
    expect_equal(get_idf_relation(idd_env, idf_env, 21L, depth = NULL)$dep, c(0L, 0L, 1L))

    # can add format columns
    expect_s3_class(rel <- get_idf_relation(idd_env, idf_env, 21L, depth = NULL, name = TRUE), "data.table")
    expect_equal(names(rel), c(
        "class_id", "class_name",
        "object_id", "object_name",
        "field_id", "field_index", "field_name",
        "value_id", "value_chr", "value_num", "type_enum",
        "src_class_id", "src_class_name",
        "src_object_id", "src_object_name",
        "src_field_id", "src_field_index", "src_field_name",
        "src_value_id", "src_value_chr", "src_value_num", "src_type_enum",
        "src_enum", "dep"
    ))

    # can specify target group
    expect_equal(get_idf_relation(idd_env, idf_env, ext_lights_id, depth = NULL, group = "Schedules", name = TRUE)$src_class_name, "Schedule:Constant")

    # can specify target class
    expect_equal(get_idf_relation(idd_env, idf_env, ext_lights_id, depth = NULL, class = "Schedule:Constant", name = TRUE)$src_class_name, "Schedule:Constant")

    # can specify non-existing class
    expect_equal(nrow(get_idf_relation(idd_env, idf_env, ext_lights_id, depth = NULL, class = "Window")), 0L)

    # can specify target object
    expect_equal(get_idf_relation(idd_env, idf_env, ext_lights_id, object = always_on_id, name = TRUE)$src_object_name, "AlwaysOn")

    # read a more complex model
    path_idf <- path_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    idf_env <- parse_idf_file(path_idf, LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    # can handle class-name-references
    expect_equal(nrow(get_idf_relation(idd_env, idf_env, 217L, direction = "ref_to")), 8L)
    expect_equal(nrow(get_idf_relation(idd_env, idf_env, 217L, direction = "ref_to", class_ref = "none")), 4L)
    expect_equal(nrow(get_idf_relation(idd_env, idf_env, 217L, direction = "ref_to", class_ref = "all")), 15L)
    # }}}

    # NODE RELATION {{{
    # read idf
    path_idf <- path_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    idf_env <- parse_idf_file(path_idf, "latest")
    idd_env <- get_priv_env(use_idd("latest"))$idd_env()

    expect_error(get_idf_node_relation(idd_env, idf_env))

    val <- get_idf_value(idd_env, idf_env, object = 277L, field = 5)
    expect_equal(nrow(get_idf_node_relation(idd_env, idf_env, value_id = val$value_id, depth = NULL)), 10L)
    expect_equal(nrow(get_idf_node_relation(idd_env, idf_env, val$object_id, depth = NULL)), 12L)
    expect_equal(nrow(get_idf_node_relation(idd_env, idf_env, val$object_id, depth = NULL, keep_all = TRUE)), 26L)
    expect_equal(nrow(get_idf_node_relation(idd_env, idf_env, val$object_id, val$value_id, depth = NULL)), 10L)

    # can specify object id
    expect_equal(nrow(get_idf_node_relation(idd_env, idf_env, val$object_id, depth = NULL)), 12L)

    # can specify value id
    expect_equal(nrow(get_idf_node_relation(idd_env, idf_env, value_id = val$value_id, depth = NULL)), 10L)

    # can specify both object id and value id
    expect_equal(nrow(get_idf_node_relation(idd_env, idf_env, val$object_id, val$value_id, depth = NULL)), 10L)

    # can keep all input id
    expect_equal(nrow(get_idf_node_relation(idd_env, idf_env, val$object_id, depth = NULL, keep_all = TRUE)), 26L)

    # can add format columns
    expect_s3_class(rel <- get_idf_node_relation(idd_env, idf_env, val$object_id, depth = NULL, name = TRUE), "data.table")
    expect_equal(names(rel), c(
        "class_id", "class_name",
        "object_id", "object_name",
        "field_id", "field_index", "field_name",
        "value_id", "value_chr", "value_num", "type_enum",
        "src_class_id", "src_class_name",
        "src_object_id", "src_object_name",
        "src_field_id", "src_field_index", "src_field_name",
        "src_value_id", "src_value_chr", "src_value_num", "src_type_enum",
        "src_enum", "dep"
    ))

    # can specify target group
    expect_equal(get_idf_node_relation(idd_env, idf_env, val$object_id, depth = NULL, group = "Node-Branch Management", name = TRUE)$class_name,
        c(rep("Branch", 5), rep("Pipe:Adiabatic", 4)))

    # can specify target class
    expect_equal(get_idf_node_relation(idd_env, idf_env, val$object_id, depth = NULL, class = "Branch", name = TRUE)$class_name, rep("Branch", 5))

    # can specify non-existing class
    expect_equal(nrow(get_idf_node_relation(idd_env, idf_env, val$object_id, depth = NULL, class = "Window")), 0L)

    # can specify target object
    expect_equal(get_idf_node_relation(idd_env, idf_env, val$object_id, object = 223, name = TRUE)$class_name, "Branch")
    # }}}
})
# }}}

# NAME DOTS {{{
test_that("NAME DOTS", {
    skip_on_cran()

    # read idf
    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idf_env <- get_priv_env(idf)$idf_env()
    idd_env <- get_priv_env(idf)$idd_env()
    cls_id <- function() get_idd_class(idd_env, class_name)$class_id
    fld_id <- function(ind) get_idd_field(idd_env, class_name, ind)$field_id
    ext_lights_id <- get_idf_object(idd_env, idf_env, "Exterior:Lights", "ExtLights")$object_id

    # can stop if empty input
    expect_error(expand_idf_dots_name(idd_env, idf_env))
    # can stop if NULL
    expect_error(expand_idf_dots_name(idd_env, idf_env, NULL))
    # can stop if not integer or character
    expect_error(expand_idf_dots_name(idd_env, idf_env, list()))
    expect_error(expand_idf_dots_name(idd_env, idf_env, TRUE))
    expect_error(expand_idf_dots_name(idd_env, idf_env, NaN))
    expect_error(expand_idf_dots_name(idd_env, idf_env, Inf))
    expect_error(expand_idf_dots_name(idd_env, idf_env, list(0)))

    # can stop if contains NA
    expect_error(expand_idf_dots_name(idd_env, idf_env, NA))
    expect_error(expand_idf_dots_name(idd_env, idf_env, NA_character_))
    expect_error(expand_idf_dots_name(idd_env, idf_env, NA_integer_))

    # can work with only object ID inputs
    expect_equal(
        expand_idf_dots_name(idd_env, idf_env, 1:2, a = 3, .property = "has_name")[, -"comment"],
        data.table(rleid = 1:3,
            class_id = c(1L, 14L, 4L), class_name = c("Version", "Timestep", "Building"),
            object_id = 1:3,
            object_name = c(NA_character_, NA_character_, "Simple One Zone (Wireframe DXF)"),
            object_name_lower = c(NA_character_, NA_character_, "simple one zone (wireframe dxf)"),
            new_object_name = c(NA_character_, NA_character_, "a"),
            has_name = c(FALSE, FALSE, TRUE)
        )
    )

    # can exclude input names
    expect_equal(
        expand_idf_dots_name(idd_env, idf_env, 1:2, 3, .keep_name = FALSE)[, -"comment"],
        data.table(rleid = 1:3,
            class_id = c(1L, 14L, 4L),
            class_name = c("Version", "Timestep", "Building"),
            object_id = 1:3,
            object_name = c(NA_character_, NA_character_, "Simple One Zone (Wireframe DXF)"),
            object_name_lower = c(NA_character_, NA_character_, "simple one zone (wireframe dxf)")
        )
    )

    # can work with only object name inputs
    class_name <- c("Construction", "Zone", "Exterior:Lights")
    expect_equal(
        expand_idf_dots_name(idd_env, idf_env, Floor = "floor", c("zone one", l = "extlights"))[, -"comment"],
        data.table(rleid = 1:3,
            class_id = cls_id(),
            class_name = c("Construction", "Zone", "Exterior:Lights"),
            object_id = c(16L, 18L, ext_lights_id),
            object_name = c("FLOOR", "ZONE ONE", "ExtLights"),
            object_name_lower = c("floor", "zone one", "extlights"),
            new_object_name = c("Floor", NA_character_, "l")
        )
    )

    # can exclude input names
    expect_equal(
        expand_idf_dots_name(idd_env, idf_env, Floor = "floor", c("zone one", l = "extlights"), .keep_name = FALSE)[, -"comment"],
        data.table(rleid = 1:3,
            class_id = cls_id(),
            class_name = c("Construction", "Zone", "Exterior:Lights"),
            object_id = c(16L, 18L, ext_lights_id),
            object_name = c("FLOOR", "ZONE ONE", "ExtLights"),
            object_name_lower = c("floor", "zone one", "extlights")
        )
    )

    # can work with both object ID and name inputs
    class_name <- c("Version", "Construction")
    expect_equal(
        expand_idf_dots_name(idd_env, idf_env, 1L, Floor = "floor")[, -"comment"],
        data.table(rleid = 1:2,
            class_id = cls_id(),
            class_name = c("Version", "Construction"),
            object_id = c(1L, 16L),
            object_name = c(NA_character_, "FLOOR"),
            object_name_lower = c(NA_character_, "floor"),
            new_object_name = c(NA_character_, "Floor")
        )
    )
})
# }}}

# VALUE DOTS {{{
test_that("VALUE DOTS", {
    skip_on_cran()

    # parse_dots_value {{{
    # can stop if empty input
    expect_error(parse_dots_value(), "Must have length >= 1")
    expect_error(parse_dots_value(NULL), "missing value")

    # can stop if not named
    expect_error(parse_dots_value(list()), class = "eplusr_error_dots_no_name")
    expect_error({x <- list(1); parse_dots_value(x)}, class = "eplusr_error_dots_no_name")
    expect_error(parse_dots_value(1), class = "eplusr_error_dots_no_name")

    # can stop if not list
    expect_error(parse_dots_value(cls = "a"), "list")

    # can stop if missing value
    expect_error(parse_dots_value(cls = list(NA_character_)), "missing")

    # can stop if multiple value
    expect_error(parse_dots_value(cls = list(1:3)), "length")

    # can stop if nested list
    expect_error(parse_dots_value(cls = list(list())), "types")

    # can stop if duplicated field name
    expect_error(parse_dots_value(cls = list(..1 = "", ..1 = "")), "duplicated")

    # can stop if invalid LHS of ":="
    expect_error(parse_dots_value(f(x) := list(..1 = "name")), class = "eplusr_error_dots_ref_lhs")

    # can stop if LHS of ":=" is not allowed
    expect_error(parse_dots_value(a := list(..1 = "name"), .ref_assign = FALSE), class = "eplusr_error_dots_ref")

    # can stop if LHS of ":=" is not allowed
    expect_error(parse_dots_value(c(1, 2) := list(..1 = "name", ..2 = "sch", 1:3), .scalar = FALSE, .pair = TRUE), class = "eplusr_error_dots_pair_length")

    expect_equal(parse_dots_value(cls = list(..1 = "name", ..2 = 1L, NULL, NULL)),
        list(object = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                comment = list(), is_ref = FALSE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                 field_index = c(1:2, rep(NA_integer_, 2)), field_name = NA_character_,
                 value_chr = c("name", "1", rep(NA_character_, 2)),
                 value_num = c(NA_real_, 1, NA_real_, NA_real_)
             )
        )
    )

    expect_equal(
        parse_dots_value(cls = .(..1 = "name", ..2 = 1L, NULL, NULL)),
        parse_dots_value(cls = list(..1 = "name", ..2 = 1L, NULL, NULL))
    )

    # can separate numeric and character value
    expect_equal(parse_dots_value(cls = list(..1 = "name", ..2 = 1L, NULL, NULL)),
        list(object = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                comment = list(), is_ref = FALSE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                 field_index = c(1:2, rep(NA_integer_, 2)), field_name = NA_character_,
                 value_chr = c("name", "1", rep(NA_character_, 2)),
                 value_num = c(NA_real_, 1, NA_real_, NA_real_)
             )
        )
    )

    # can store multiple values
    expect_equal(parse_dots_value(cls = list(..1 = c("name1", "name2"), ..2 = 1:3, NULL, NULL), .scalar = FALSE),
        list(object = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                comment = list(), is_ref = FALSE, lhs_sgl = FALSE, rhs_sgl = FALSE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                 field_index = c(1:2, rep(NA_integer_, 2)), field_name = NA_character_,
                 value_chr = list(c("name1", "name2"), c("1", "2", "3"), NA_character_, NA_character_),
                 value_num = list(rep(NA_real_, 2), 1:3, NA_real_, NA_real_)
             )
        )
    )

    # can convert empty string to NA
    expect_equal(parse_dots_value(cls = list(roughness = "", ..2 = "  ", name = " ", ..4 = NULL)),
        list(object = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                comment = list(), is_ref = FALSE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                 field_index = c(NA_integer_, 2L, NA_integer_, 4L),
                 field_name = c("roughness", NA_character_, "name", NA_character_),
                 value_chr = NA_character_, value_num = NA_real_
             )
        )
    )

    # can detect empty object
    expect_equal(parse_dots_value(cls = list(), .empty = TRUE),
        list(object = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                comment = list(), is_ref = FALSE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = TRUE),
             value = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                 field_index = NA_integer_, field_name = NA_character_,
                 value_chr = NA_character_, value_num = NA_real_
             )
        )
    )

    # can use single name on LHS of ":="
    expect_equal(parse_dots_value(cls := list(..1 = "name")),
        list(object = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                comment = list(), is_ref = TRUE, lhs_sgl = TRUE, rhs_sgl = TRUE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                 field_index = 1L, field_name = NA_character_,
                 value_chr = "name", value_num = NA_real_
             )
        )
    )

    # can use multiple inputs on LHS of ":="
    expect_equal(parse_dots_value(.(1:3) := list(..1 = "name")),
        list(object = data.table(rleid = 1L, each_rleid = 1:3, id = 1:3, name = NA_character_,
                comment = list(), is_ref = TRUE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1:3, id = 1:3, name = NA_character_,
                 field_index = 1L, field_name = NA_character_,
                 value_chr = "name", value_num = NA_real_
             )
        )
    )
    expect_equal(parse_dots_value(c(1:3) := list(..1 = "name")),
        list(object = data.table(rleid = 1L, each_rleid = 1:3, id = 1:3, name = NA_character_,
                comment = list(), is_ref = TRUE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1:3, id = 1:3, name = NA_character_,
                 field_index = 1L, field_name = NA_character_,
                 value_chr = "name", value_num = NA_real_
             )
        )
    )
    a <- "cls1"
    expect_equal(parse_dots_value(..(a) := list(), ..("cls2") := list(), .empty = TRUE),
        list(object = data.table(rleid = c(1L, 2L), each_rleid = c(1L, 1L),
                id = NA_integer_, name = paste0("cls", 1:2),
                comment = list(), is_ref = TRUE, lhs_sgl = TRUE, rhs_sgl = TRUE, is_empty = TRUE),
             value = data.table(rleid = c(1L, 2L), each_rleid = c(1L, 1L),
                 id = NA_integer_, name = paste0("cls", 1:2),
                 field_index = NA_integer_, field_name = NA_character_,
                 value_chr = NA_character_, value_num = NA_real_
             )
        )
    )

    expect_equal(
        parse_dots_value(cls = .(), .empty = TRUE),
        parse_dots_value(cls = list(), .empty = TRUE)
    )

    expect_equal(
        parse_dots_value(cls := .(..1 = "name")),
        parse_dots_value(cls := list(..1 = "name"))
    )

    expect_equal(
        parse_dots_value(.(1:3) := .(..1 = "name")),
        parse_dots_value(.(1:3) := list(..1 = "name"))
    )

    a <- "cls1"
    expect_equal(
        parse_dots_value(..(a) := .(), ..("cls2") := .(), .empty = TRUE),
        parse_dots_value(..(a) := list(), ..("cls2") := list(), .empty = TRUE)
    )

    # can stop if multiple value for normal list when .pair is TRUE
    expect_error(
        parse_dots_value(
            ..11 = list(1:2), # invalid
            # single id & multi field & multi value
            ..12 = list(1:2, 3:4), # invalid
            .scalar = FALSE, .pair = TRUE
        ), class = "eplusr_error_dots_pair_length"
    )

    # can match multiple id and single value input
    expect_equal(
        parse_dots_value(c(5:6) := list(1), .scalar = FALSE, .pair = FALSE),
        list(
            object = data.table(rleid = 1L, each_rleid = 1:2, id = 5:6,
                name = NA_character_, comment = list(),
                is_ref = TRUE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = FALSE
            ),
            value = data.table(rleid = 1L, each_rleid = 1:2, id = 5:6, name = NA_character_,
                field_index = NA_integer_, field_name = NA_character_,
                value_chr = list("1"),
                value_num = list(1)
            )
        )
    )

    # can pair multiple id and multiple value input
    expect_equal(
        parse_dots_value(
            # multi id & single field & multi value
            c(1:2) := list(..1 = c("name1", "name2")),
            # multi id & multi field & multi value
            c(3:4) := list(..1 = c("name1", "name2"), ..2 = 1:2, NULL, "a"),
            # multi id & single field & scalar value
            c(5:6) := list(1),
            # multi id & multi field & scalar value
            c(7:8) := list(1, 2),
            # single id & single field & scalar value
            ..9 = list(1),
            # single id & multi field & scalar value
            ..10 = list(1, 2),
            cls := list(1:2),
            .scalar = FALSE, .pair = TRUE
        ),

        list(
            object = data.table(
                rleid = c(1L, 1L, 2L, 2L, 3L, 3L, 4L, 4L, 5L, 6L, 7L, 7L),
                each_rleid = c(rep(1:2, 4), 1L, 1L, 1:2),
                id = c(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, NA, NA),
                name = c(rep(NA_character_, 10), "cls", "cls"), comment = list(),
                is_ref = c(rep(TRUE, 8), rep(FALSE, 2), TRUE, TRUE),
                lhs_sgl = c(rep(FALSE, 10), TRUE, TRUE),
                rhs_sgl = c(rep(FALSE, 4), rep(TRUE, 6), rep(FALSE, 2)),
                is_empty = FALSE
            ),
            value = data.table(
                rleid = c(rep(1L, 2), rep(2L, 8), rep(3L, 2), rep(4L, 4), 5L, rep(6L, 2), rep(7L, 2)),
                each_rleid = c(1:2, rep(1:2, each = 4), 1:2, rep(1:2, each = 2), 1L, rep(1L, 2), 1:2),
                id = c(1L, 2L, rep(3L, 4), rep(4L, 4), 5L, 6L, rep(7L, 2), rep(8L, 2), 9L, rep(10L, 2), NA, NA),
                name = c(rep(NA_character_, 19), "cls", "cls"),
                field_index = c(1L, 1L, 1L, 2L, rep(NA, 2), 1L, 2L, rep(NA, 13)),
                field_name = NA_character_,
                value_chr = c(
                    "name1", "name2",
                    "name1", "1", NA, "a", "name2", "2", NA, "a",
                    "1", "1",
                    "1", "2", "1", "2",
                    "1",
                    "1", "2",
                    "1", "2"),
                value_num = c(
                    NA, NA,
                    NA, 1, NA, NA, NA, 2, NA, NA,
                    1, 1,
                    1, 2, 1, 2,
                    1,
                    1, 2,
                    1, 2
                )
            )
        )
    )

    # can stop if id and value length is not the same
    expect_error(
        parse_dots_value(c(1:3) := list(..1 = c("name1", "name2"), ..2 = 1:3), .scalar = FALSE, .pair = TRUE),
        class = "eplusr_error_dots_pair_length"
    )

    # can use variable input on LHS of ":="
    expect_equal({x <- 1:3; parse_dots_value(c(x) := list(..1 = "name"))},
        list(object = data.table(rleid = 1L, each_rleid = 1:3, id = 1:3, name = NA_character_,
                comment = list(), is_ref = TRUE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1:3, id = 1:3, name = NA_character_,
                 field_index = 1L, field_name = NA_character_,
                 value_chr = "name", value_num = NA_real_
             )
        )
    )
    expect_equal({x <- 1:3; parse_dots_value(.(x) := list(..1 = "name"))},
        list(object = data.table(rleid = 1L, each_rleid = 1:3, id = 1:3, name = NA_character_,
                comment = list(), is_ref = TRUE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1:3, id = 1:3, name = NA_character_,
                 field_index = 1L, field_name = NA_character_,
                 value_chr = "name", value_num = NA_real_
             )
        )
    )

    # can accept quote input on LHS of ":="
    expect_equal({x <- quote(cls := list(..1 = "name")); parse_dots_value(x)},
        list(object = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                comment = list(), is_ref = TRUE, lhs_sgl = TRUE, rhs_sgl = TRUE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "cls",
                 field_index = 1L, field_name = NA_character_,
                 value_chr = "name", value_num = NA_real_
             )
        )
    )

    # can accept variable input
    expect_equal({x <- list(a = 1L, b = 2L); parse_dots_value(obj = x, .empty = TRUE)},
        list(object = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "obj",
                comment = list(), is_ref = FALSE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1L, id = NA_integer_, name = "obj",
                 field_index = NA_integer_, field_name = c("a", "b"),
                 value_chr = c("1", "2"), value_num = 1:2
             )
        )
    )
    expect_equal({x <- list(a = list(1), b = list(), ..5 = list()); parse_dots_value(x, .empty = TRUE)},
        list(object = data.table(rleid = 1:3, each_rleid = 1L, id = c(NA, NA, 5L), name = c("a", "b", NA),
                comment = list(), is_ref = FALSE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = c(FALSE, TRUE, TRUE)),
             value = data.table(rleid = 1:3, each_rleid = 1L, id = c(NA, NA, 5L), name = c("a", "b", NA),
                 field_index = NA_integer_, field_name = NA_character_,
                 value_chr = c("1", NA, NA), value_num = c(1, NA, NA)
             )
        )
    )
    expect_equal(parse_dots_value(..5 = as.list(1:3)),
        list(object = data.table(rleid = 1, each_rleid = 1L, id = 5L, name = NA_character_,
                comment = list(), is_ref = FALSE, lhs_sgl = FALSE, rhs_sgl = TRUE, is_empty = FALSE),
             value = data.table(rleid = 1L, each_rleid = 1L, id = 5L, name = NA_character_,
                 field_index = NA_integer_, field_name = NA_character_,
                 value_chr = c("1", "2", "3"), value_num = c(1, 2, 3)
            )
        )
    )

    # whole game
    expect_equal(
        {
            x <- list(cls8 = list(fld1 = NULL, fld2 = "a", NULL, 2L, fld3 = NULL, .comment = c("a", "b")))
            parse_dots_value(
                # empty
                cls1 = list(),
                cls2 = list(.comment = c("a", "b")),
                cls3 = list(NULL, NULL, fld1 = NULL, .comment = c("a", "b")),
                cls4 = list(NULL, fld1 = "a", fld2 = 2L, fld3 = NULL, "a", 1L, .comment = c("a", "b")),
                cls5 := list(.comment = c("a", "b")),
                c("cls6", "cls7") := list(..1 = NULL, ..3 = NULL, fld1 = NULL, .comment = c("a", "b")),
                x,
                .empty = TRUE
            )
        },
        list(
            object = data.table(
                rleid = c(1:5, rep(6L, 2), 7), each_rleid = c(rep(1L, 6), 2L, 1L),
                id = NA_integer_,
                name = paste0("cls", 1:8),
                comment = c(list(NULL), rep(list(c("a", "b")), 7L)),
                is_ref = c(rep(FALSE, 4), rep(TRUE, 3), FALSE),
                lhs_sgl = c(rep(FALSE, 4), TRUE, rep(FALSE, 3)),
                rhs_sgl = TRUE,
                is_empty = c(rep(TRUE, 2), rep(FALSE, 2), TRUE, rep(FALSE, 3))
            ),
            value = data.table(
                rleid = c(1L, 2L, rep(3L, 3), rep(4L, 6), 5L, rep(6L, 2*3), rep(7L, 5)),
                each_rleid = c(rep(1L, 15), rep(2L, 3), rep(1L, 5)),
                id = NA_integer_,
                name = c("cls1", "cls2", rep("cls3", 3), rep("cls4", 6), "cls5", rep(c("cls6", "cls7"), each = 3), rep("cls8", 5)),
                field_index = c(rep(NA_integer_, 12), rep(c(1L, 3L, NA_integer_), 2), rep(NA_integer_, 5)),
                field_name = c(rep(NA_character_, 4), "fld1", NA_character_, paste0("fld", 1:3), rep(NA_character_, 5),
                    "fld1", rep(NA_character_, 2), paste0("fld", c(1, 1, 2)), rep(NA_character_, 2), "fld3"),
                value_chr = c(rep(NA_character_, 6), "a", "2", NA_character_, "a", "1", rep(NA_character_, 8), "a", NA_character_, "2", NA_character_),
                value_num = c(rep(NA_real_, 7), 2, rep(NA_real_, 2), 1, rep(NA_real_, 10), 2, NA_real_)
            )
        )
    )
    # }}}

    # expand_idf_dots_value {{{
    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()
    cls_id <- function() get_idd_class(idd_env, class_name)$class_id
    fld_id <- function(ind) get_idd_field(idd_env, class_name, ind)$field_id
    output_var_ids <- get_idf_object(idd_env, idf_env, "Output:Variable")$object_id
    n_output_var <- length(output_var_ids)
    first_output_var_id <- output_var_ids[[1L]]
    output_var_pair_ids <- output_var_ids[1:2]
    output_var_values <- get_idf_value(idd_env, idf_env, "Output:Variable")

    # can stop if duplicated class names are given
    expect_error(expand_idf_dots_value(idd_env, idf_env, Site_Location = list(), `Site:Location` = list(), .unique = TRUE))

    # match by class {{{
    expect_error(res <- expand_idf_dots_value(idd_env, idf_env, c(1) := list(..1 = LATEST_EPLUS_VER, 'Version Identifier' = LATEST_EPLUS_VER)), class = "eplusr_error_dots_multi_match")

    # only class id
    class_name <- "Version"
    expect_type(res <- expand_idf_dots_value(idd_env, idf_env, c(1) := list(LATEST_EPLUS_VER), .empty = FALSE), "list")
    expect_equal(names(res), c("object", "value"))
    expect_equal(res$object,
        data.table(rleid = 1L, class_id = cls_id(), class_name = "Version",
            object_id = NA_integer_, object_name = NA_character_,
            object_name_lower = NA_character_, comment = list()
        )
    )
    expect_equal(res$value,
        data.table(rleid = 1L, class_id = cls_id(), class_name = "Version",
            object_id = NA_integer_, object_name = NA_character_, field_id = fld_id(1L),
            field_index = 1L, field_name = "Version Identifier", value_id = NA_integer_,
            value_chr = LATEST_EPLUS_VER, value_num = NA_real_)
    )

    expect_type(
        res <- expand_idf_dots_value(idd_env, idf_env,
            RunPeriod = list("Test1", ..2 = 1, 1, End_Month = 2, 1, "Monday", Apply_Weekend_Holiday_Rule = "No"),
            RunPeriod = list("Test2", 1, 1, 2, 1),
            Material = list("Mat"),
            Construction = list("TestConst", "R13LAYER"),
            SimulationControl = list(),
            SimulationControl = list(..7 = "yes"),
            .empty = TRUE, .unique = FALSE, .default = TRUE
        ), "list"
    )
    expect_equal(names(res), c("object", "value"))
    class_name <- c("RunPeriod", "RunPeriod", "Material", "Construction", "SimulationControl", "SimulationControl")
    expect_equal(res$object,
        data.table(rleid = 1:6, class_id = cls_id(),
            class_name = class_name,
            object_id = NA_integer_, object_name = NA_character_,
            object_name_lower = NA_character_, comment = list()
        )
    )

    class_name <- c(rep("RunPeriod", 18), rep("Material", 6), rep("Construction", 2), rep("SimulationControl", 14))
    expect_equal(
        ignore_attr = TRUE,
        res$value[, -"field_name"],
        data.table(
            rleid = c(rep(1L, 11), rep(2L, 7), rep(3L, 6), rep(4L, 2), rep(5L, 7), rep(6L, 7)),
            class_id = cls_id(),
            class_name = class_name,
            object_id = NA_integer_, object_name = NA_character_,
            field_id = fld_id(c(1:11, 1:7, 1:6, 1:2, 1:7, 1:7)),
            field_index = c(1:11, 1:7, 1:6, 1:2, 1:7, 1:7),
            value_id = NA_integer_,
            value_chr = c(
                "Test1", "1", "1", "1", "2", "Monday", NA, NA, "Yes", "Yes", "No",
                "Test2", "1", "1", "2", "1", NA, NA,
                "Mat", NA, NA, NA, NA, NA,
                "TestConst", "R13LAYER",
                "No", "No", "No", "Yes", "Yes", "No",
                "1", "No", "No", "No", "Yes", "Yes", "No", "yes"
            ),
            value_num = c(
                NA, 1, 1, 1, 2, NA, NA, NA, NA, NA, NA,
                NA, 1, 1, 2, 1, NA, NA,
                NA, NA, NA, NA, NA, NA,
                NA, NA,
                NA, NA, NA, NA, NA, NA,
                1,  NA, NA, NA, NA, NA, NA, NA
            )
        )
    )
    # }}}

    # match by object {{{
    # can stop if value number is not the same as object number in that class
    expect_error(expand_idf_dots_value(idd_env, idf_env, Output_Variable := list(key_value = c("*", "*")),
            .type = "object", .scalar = FALSE, .pair = TRUE, .unique = FALSE),
        class = "eplusr_error_dots_pair_length"
    )

    # can work for empty objects
    expect_type(res <- expand_idf_dots_value(idd_env, idf_env, Output_Variable := list(), .type = "object"), "list")
    expect_equal(names(res), c("object", "value"))
    class_name <- "Output:Variable"
    expect_equal(
        ignore_attr = TRUE,
        res$object,
        data.table(rleid = 1L, class_id = cls_id(), class_name = "Output:Variable",
            object_id = output_var_ids, object_name = NA_character_,
            object_name_lower = NA_character_, comment = list()
        )
    )
    expect_equal(
        ignore_attr = TRUE,
        res$value[, -"value_chr"],
        data.table(rleid = 1L, class_id = cls_id(), class_name = "Output:Variable",
            object_id = rep(output_var_ids, each = 3), object_name = NA_character_,
            field_id = fld_id(rep(1:3, n_output_var)), field_index = rep(1:3, n_output_var),
            field_name = rep(c("Key Value", "Variable Name", "Reporting Frequency"), n_output_var),
            value_id = output_var_values$value_id, value_num = NA_real_
        )
    )

    ## Class := list()
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            Output_Variable := list(),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, output_var_ids)
    expect_equal(res$value$field_index, rep(1:3, n_output_var))
    cls <- "Output_Variable"
    expect_type(type = "list",
        res1 <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            ..(cls) := list(),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res, res1)
    ## Class := list(), dup
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            Output_Variable := list(), Output_Variable := list(),
            .scalar = FALSE, .pair = TRUE, .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, rep(output_var_ids, 2))
    expect_equal(res$value$field_index, rep(1:3, n_output_var * 2))

    ## Class := list(Fld = Val)
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            Output_Variable := list(key_value = "*"),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, output_var_ids)
    expect_equal(res$value$field_index, rep(1L, n_output_var))
    ## Class := list(Fld = Val), dup
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            Output_Variable := list(key_value = "*"), Output_Variable := list(key_value = "*"),
            .scalar = FALSE, .pair = TRUE, .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, rep(output_var_ids, 2))
    expect_equal(res$value$field_index, rep(1, n_output_var * 2))

    ## Class := list(Fld1 = Val1, Fld = Val2)
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            Output_Variable := list(key_value = "*", variable_name = NULL),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, output_var_ids)
    expect_equal(res$value$field_index, rep(1:2, n_output_var))

    ## Class := list(Val1, Val2)
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env,
            SimulationControl := list("No", "No", "No", "No", "Yes"),
            .type = "object", .complete = TRUE, .all = FALSE,
            .scalar = FALSE, .pair = TRUE, .ref_assign = TRUE,
            .unique = TRUE, .empty  = TRUE, .default = TRUE
        )
    )
    expect_equal(res$value$field_index, 1:7)
    expect_equal(res$value$value_chr, c("No", "No", "No", "No", "Yes", "No", "1"))

    ## Class := list(Fld2 = Val2, Val1)
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env,
            SimulationControl := list(do_zone_sizing_calculation = "No", "No", "No", "No", "Yes"),
            .type = "object", .complete = TRUE, .all = FALSE,
            .scalar = FALSE, .pair = TRUE, .ref_assign = TRUE,
            .unique = TRUE, .empty  = TRUE, .default = TRUE
        )
    )
    expect_equal(res$value$field_index, 1:7)
    expect_equal(res$value$value_chr, c("No", "No", "No", "No", "Yes", "No", "1"))

    ## Class := list(Fld1 = Val1, Fld = Val2), dup
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            Output_Variable := list(key_value = "*", variable_name = NULL),
            Output_Variable := list(key_value = "*", variable_name = NULL),
            .scalar = FALSE, .pair = TRUE, .unique = FALSE, .empty = FALSE
        )
    )
    expect_equal(res$object$object_id, rep(output_var_ids, 2))
    expect_equal(res$value$field_index, rep(1:2, n_output_var * 2))

    ## Class := list(Fld1 = c(Val1, Val2, Val3, ...))
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            Output_Variable := list(key_value = rep("*", n_output_var)),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, output_var_ids)
    expect_equal(res$value$field_index, rep(1, n_output_var))
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            Output_Variable := list(rep("*", n_output_var), "Temp"),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, output_var_ids)
    expect_equal(res$value$field_index, rep(1:2, n_output_var))
    ## Class := list(Fld1 = c(Val1, Val2, Val3, ...)), dup
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            Output_Variable := list(key_value = rep("*", n_output_var)),
            Output_Variable := list(key_value = rep("*", n_output_var)),
            .scalar = FALSE, .pair = TRUE, .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, rep(output_var_ids, 2))
    expect_equal(res$value$field_index, rep(1, n_output_var * 2))

    ## Class := list(Fld1 = c(Val1, Val2, Val3, ...), Fld2 = c(Val4, Val5, Val6, ...))
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            Output_Variable := list(key_value = rep("*", n_output_var), variable_name = rep("", n_output_var)),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, output_var_ids)
    expect_equal(res$value$field_index, rep(1:2, n_output_var))
    ## Class := list(Fld1 = c(Val1, Val2, Val3, ...), Fld2 = c(Val4, Val5, Val6, ...)), dup
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            Output_Variable := list(key_value = rep("*", n_output_var), variable_name = rep("", n_output_var)),
            Output_Variable := list(key_value = rep("*", n_output_var), variable_name = rep("", n_output_var)),
            .scalar = FALSE, .pair = TRUE, .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, rep(output_var_ids, 2))
    expect_equal(res$value$field_index, rep(1:2, n_output_var * 2))

    ## Obj = list()
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(first_output_var_id) := list(),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, first_output_var_id)
    expect_equal(res$value$field_index, 1:3)
    ## Obj = list(), dup
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(first_output_var_id) := list(), .(first_output_var_id) := list(),
            .scalar = FALSE, .pair = TRUE, .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, rep(first_output_var_id, 2))
    expect_equal(res$value$field_index, rep(1:3, 2))

    ## Obj = list(Fld = Val)
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(first_output_var_id) := list(key_value = "*"),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, first_output_var_id)
    expect_equal(res$value$field_index, 1)
    ## Obj = list(Fld = Val), dup
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(first_output_var_id) := list(key_value = "*"), .(first_output_var_id) := list(key_value = "*"),
            .scalar = FALSE, .pair = TRUE, .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, rep(first_output_var_id, 2))
    expect_equal(res$value$field_index, rep(1, 2))

    ## Obj = list(Fld1 = Val1, Fld2 = Val2)
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(first_output_var_id) := list(key_value = "*", variable_name = NULL),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, first_output_var_id)
    expect_equal(res$value$field_index, 1:2)
    ## Obj = list(Fld1 = Val1, Fld2 = Val2), dup
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(first_output_var_id) := list(key_value = "*", variable_name = NULL),
            .(first_output_var_id) := list(key_value = "*", variable_name = NULL),
            .scalar = FALSE, .pair = TRUE, .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, rep(first_output_var_id, 2))
    expect_equal(res$value$field_index, rep(1:2, 2))

    ## c(Obj1, Obj2) := list(Fld = Val)
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(output_var_pair_ids) := list(key_value = "*"),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, output_var_pair_ids)
    expect_equal(res$value$field_index, rep(1, 2))
    ## c(Obj1, Obj2) := list(Fld = Val), dup
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(output_var_pair_ids) := list(key_value = "*"), .(output_var_pair_ids) := list(key_value = "*"),
            .scalar = FALSE, .pair = TRUE, .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, rep(output_var_pair_ids, 2))
    expect_equal(res$value$field_index, rep(1, 2 * 2))

    ## c(Obj1, Obj2) := list(Fld1 = Val1, Fld2 = Val2)
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(output_var_pair_ids) := list(key_value = "*", variable_name = NULL),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, output_var_pair_ids)
    expect_equal(res$value$field_index, rep(1:2, 2))
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(output_var_pair_ids) := list(key_value = rep("*", 3), variable_name = NULL),
            .scalar = FALSE, .pair = FALSE
        )
    )
    expect_equal(res$object$object_id, output_var_pair_ids)
    expect_equal(res$value$field_index, rep(1:2, 2))
    expect_equal(res$value$value_chr, list(rep("*", 3), NA_character_, rep("*", 3), NA_character_))
    ## c(Obj1, Obj2) := list(Fld1 = Val1, Fld2 = Val2), dup
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(output_var_pair_ids) := list(key_value = "*", variable_name = NULL),
            .(output_var_pair_ids) := list(key_value = "*", variable_name = NULL),
            .scalar = FALSE, .pair = TRUE, .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, rep(output_var_pair_ids, 2))
    expect_equal(res$value$field_index, rep(1:2, 2 * 2))

    ## c(Obj1, Obj2) := list(Fld1 = c(Val1, Val2), Fld2 = c(Val3, Val4))
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(output_var_pair_ids) := list(key_value = c("*", "*"), variable_name = c("", "")),
            .scalar = FALSE, .pair = TRUE
        )
    )
    expect_equal(res$object$object_id, output_var_pair_ids)
    expect_equal(res$value$field_index, rep(1:2, 2))
    ## c(Obj1, Obj2) := list(Fld1 = c(Val1, Val2), Fld2 = c(Val3, Val4)), dup
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env, .type = "object", .complete = FALSE,
            .(output_var_pair_ids) := list(key_value = c("*", "*"), variable_name = c("", ""), "hourly"),
            .(output_var_pair_ids) := list(key_value = c("*", "*"), variable_name = c("", "")),
            .scalar = FALSE, .pair = TRUE, .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, rep(output_var_pair_ids, 2))
    expect_equal(res$value$field_index, c(rep(1:3, 2), rep(1:2, 2)))

    # whole game
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env,
            # Class := list() # extract all data from a class
            BuildingSurface_Detailed := list(),
            # Class := list(Fld = Val) # set field values in all class objects
            Material_NoMass := list(roughness = "smooth", thermal_absorptance = 0.8),
            # Class := list(Fld = c(Val1, Val2, Val3)) # set field values individually in a class
            BuildingSurface_Detailed := list(outside_boundary_condition = rep("Adiabatic", 6)),
            # Object = list() # extract object data with new comments
            R13LAYER = list(.comment = c("new", "comment")),
            # object = list(Fld1 = Val1, Fld2 = Val2) # set object field values
            ..8 = list(name = "name", end_year = NULL),
            # .(Obj1, Obj2, Obj3) := list(Fld = c(Val1, Val2, Val3)) # set field values individually
            c("r13wall", "floor", "roof31") := list(paste("Const", 1:3), "r13layer", c("r13layer", "r31layer", "r13layer")),
            .type = "object", .complete = TRUE, .scalar = FALSE, .pair = FALSE, .empty = TRUE,
            .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, c(21:26, 12:13, 21:26, 12, 8, 15:17))
    expect_equal(nrow(res$value), 288)
    expect_type(res$value$value_chr, "list")
    expect_type(res$value$value_num, "list")
    expect_equal(res$value$value_chr[c(287:288)], list("r13layer", c("r13layer", "r31layer", "r13layer")))

    # whole game
    expect_type(type = "list",
        res <- expand_idf_dots_value(idd_env, idf_env,
            # Class := list() # extract all data from a class
            BuildingSurface_Detailed := list(),
            # Class := list(Fld = Val) # set field values in all class objects
            Material_NoMass := list(roughness = "smooth", thermal_absorptance = 0.8),
            # Class := list(Fld = c(Val1, Val2, Val3)) # set field values individually in a class
            BuildingSurface_Detailed := list(outside_boundary_condition = rep("Adiabatic", 6)),
            # Object = list() # extract object data with new comments
            R13LAYER = list(.comment = c("new", "comment")),
            # object = list(Fld1 = Val1, Fld2 = Val2) # set object field values
            ..8 = list(name = "name", end_year = NULL),
            # .(Obj1, Obj2, Obj3) := list(Fld = c(Val1, Val2, Val3)) # set field values individually
            c("r13wall", "floor", "roof31") := list(paste("Const", 1:3), "r13layer", c("r13layer", "r31layer", "r13layer")),
            .type = "object", .complete = TRUE, .scalar = FALSE, .pair = TRUE, .empty = TRUE,
            .unique = FALSE
        )
    )
    expect_equal(res$object$object_id, c(21:26, 12:13, 21:26, 12, 8, 15:17))
    expect_equal(nrow(res$value), 288)

    # cannot modify same object multiple times at the same time
    expect_error(expand_idf_dots_value(idd_env, idf_env, Construction := list(), Floor = list(), .type = "object"))
    # }}}
    # }}}
})
# }}}

# OBJECT DOTS {{{
test_that("OBJECT DOTS", {
    skip_on_cran()

    # read idf
    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idf_env <- get_priv_env(idf)$idf_env()
    idd_env <- get_priv_env(idf)$idd_env()

    # can stop if empty input
    expect_error(expand_idf_dots_object(idd_env, idf_env), class = "eplusr_error_dots_empty")
    # can stop if NULL
    expect_error(expand_idf_dots_object(idd_env, idf_env, NULL), class = "eplusr_error_dots_format")
    # can stop if duplicates
    expect_error(expand_idf_dots_object(idd_env, idf_env, idf, idf), class = "eplusr_error_dots_format")
    expect_error(expand_idf_dots_object(idd_env, idf_env, idf, list(idf)), class = "eplusr_error_dots_format")
    expect_error(expand_idf_dots_object(idd_env, idf_env, list(idf), list(idf)), class = "eplusr_error_dots_format")
    expect_error(expand_idf_dots_object(idd_env, idf_env, idf$Version, idf$Version), class = "eplusr_error_dots_format")
    expect_error(expand_idf_dots_object(idd_env, idf_env, idf$Version, list(idf$Version)), class = "eplusr_error_dots_format")
    expect_error(expand_idf_dots_object(idd_env, idf_env, list(idf$Version), list(idf$Version)), class = "eplusr_error_dots_format")

    # can remove duplicates
    expect_type(l <- expand_idf_dots_object(idd_env, idf_env, list(idf$Version), list(idf$Version), .unique = NULL), "list")
    expect_equal(names(l), c("meta", "object", "value"))
    expect_equal(names(l$meta), c("rleid", "version", "uuid", "object_id", "idd_env", "idf_env"))
    expect_equal(names(l$object), c("rleid", "class_id", "class_name", "object_id", "object_name", "object_name_lower", "comment"))
    expect_equal(names(l$value),
        c("rleid", "class_id", "class_name", "object_id", "object_name",
          "field_id", "field_index", "field_name", "value_id", "value_chr", "value_num")
    )
    expect_equal(nrow(l$meta), 1L)
    expect_equal(nrow(l$object), 1L)
    expect_equal(nrow(l$value), 1L)

    # can keep duplicates
    expect_type(l <- expand_idf_dots_object(idd_env, idf_env, list(idf$Version), list(idf$Version), .unique = FALSE), "list")
    expect_equal(names(l), c("meta", "object", "value"))
    expect_equal(names(l$meta), c("rleid", "version", "uuid", "object_id", "idd_env", "idf_env"))
    expect_equal(names(l$object), c("rleid", "class_id", "class_name", "object_id", "object_name", "object_name_lower", "comment"))
    expect_equal(names(l$value),
        c("rleid", "class_id", "class_name", "object_id", "object_name",
          "field_id", "field_index", "field_name", "value_id", "value_chr", "value_num")
    )
    expect_equal(nrow(l$meta), 2L)
    expect_equal(nrow(l$object), 2L)
    expect_equal(nrow(l$value), 2L)

    # can stop if version is not the same
    skip_on_cran()

    other_ver <- as.integer(strsplit(as.character(idf$version()), ".", fixed = TRUE)[[1L]][1:2])
    other_ver[[2L]] <- if (other_ver[[2L]] > 0L) other_ver[[2L]] - 1L else other_ver[[2L]] + 1L
    other_idf <- empty_idf(LATEST_EPLUS_VER)
    other_priv <- get_priv_env(other_idf)
    other_priv$m_version <- numeric_version(paste(other_ver, collapse = "."))

    expect_error(expand_idf_dots_object(idd_env, idf_env, other_idf), class = "eplusr_error_dots_format")

    # can proceed if version is not the same
    expect_type(expand_idf_dots_object(idd_env, idf_env, other_idf, .strict = FALSE), "list")

    expect_silent(expand_idf_dots_value(idd_env, idf_env, ..53 = list("sch"), .type = "object", .empty = FALSE))
})

test_that("expand_idf_dots_value handles extensible cache invalidation and duplicate objects", {
    skip_on_cran()

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idf_env <- get_priv_env(idf)$idf_env()
    idd_env <- list2env(copy_list(as.list(get_priv_env(idf)$idd_env())), parent = emptyenv())

    # 1. Extensible expansion appends to tail of idd_env$field (non-contiguous class_id)
    nf_surf <- idd_env$class[class_name == "BuildingSurface:Detailed", num_fields]
    target_idx <- nf_surf + 7L
    ext_input <- setNames(
        list("BigSurf", "Wall", "R13WALL", "ZONE ONE", "Outdoors", "SunExposed", "WindExposed", 12.5),
        c("Name", "Surface_Type", "Construction_Name", "Zone_Name", "Outside_Boundary_Condition",
          "Sun_Exposure", "Wind_Exposure", paste0("..", target_idx))
    )
    res_ext1 <- expand_idf_dots_value(idd_env, idf_env,
        BuildingSurface_Detailed = ext_input,
        .type = "class", .complete = TRUE, .all = FALSE,
        .scalar = FALSE, .pair = TRUE, .unique = FALSE, .default = TRUE
    )
    expect_true(is.unsorted(idd_env$field$class_id))
    v_ext <- res_ext1$value[field_index == target_idx]
    expect_equal(v_ext$value_num, 12.5)

    # Matching newly appended extensible field by name still works
    res_ext2 <- expand_idf_dots_value(idd_env, idf_env,
        BuildingSurface_Detailed = setNames(list("BigSurf2", 99.5), c("Name", v_ext$field_name)),
        .type = "class", .complete = TRUE, .all = FALSE,
        .scalar = FALSE, .pair = TRUE, .unique = FALSE, .default = TRUE
    )
    expect_equal(res_ext2$value[field_index == target_idx]$value_num, 99.5)

    # Deleting extensible group in an earlier class creates non-sequential field_id
    idd_env <- del_idd_extensible_group(idd_env, "ZoneList", 1L)
    expect_false(identical(idd_env$field$field_id, seq_len(nrow(idd_env$field))))
    res_ext3 <- expand_idf_dots_value(idd_env, idf_env,
        BuildingSurface_Detailed = setNames(list("AfterDel", 77.7), c("Name", paste0("..", target_idx))),
        .type = "class", .complete = TRUE, .all = FALSE,
        .scalar = FALSE, .pair = TRUE, .unique = FALSE, .default = TRUE
    )
    expect_equal(res_ext3$value[field_index == target_idx]$value_num, 77.7)

    # 2. Duplicate object_id under .unique = FALSE with differing field depths
    surf_id <- idf$object_id("BuildingSurface:Detailed", simplify = TRUE)[[1L]]
    dup_list <- setNames(list(
        list(Outside_Boundary_Condition = "Adiabatic"),
        list(..26 = 42.0)
    ), c(paste0("..", surf_id), paste0("..", surf_id)))
    res_dup <- expand_idf_dots_value(idd_env, idf_env,
        dup_list,
        .type = "object", .complete = TRUE, .all = FALSE,
        .scalar = FALSE, .pair = TRUE, .unique = FALSE, .default = TRUE
    )
    expect_equal(nrow(res_dup$object), 2L)
    r1 <- res_dup$value[rleid == 1L]
    r2 <- res_dup$value[rleid == 2L]
    expect_false(is.na(r1[field_index == 1L]$value_chr))
    expect_equal(r1[field_index == 1L]$value_chr, r2[field_index == 1L]$value_chr)
    expect_equal(r1[field_name == "Outside Boundary Condition"]$value_chr, "Adiabatic")
    expect_true(r2[field_name == "Outside Boundary Condition"]$value_chr != "Adiabatic")
    expect_equal(r2[field_index == 26L]$value_num, 42.0)
    expect_gt(nrow(r2), nrow(r1))

    # 3. parse_dots_value fast path respects .empty = FALSE for all-NULL lists
    expect_error(
        expand_idf_dots_value(idd_env, idf_env,
            Material = list(Name = NULL),
            .type = "class", .empty = FALSE, .scalar = FALSE, .pair = TRUE
        )
    )

    # 4. parse_dots_value fast path preserves integer string formatting (no scientific notation)
    res_int <- expand_idf_dots_value(idd_env, idf_env,
        Material = list(Name = "M_int", Roughness = "Smooth", Thickness = 100000L),
        .type = "class", .complete = FALSE, .scalar = FALSE, .pair = TRUE, .default = FALSE
    )
    expect_equal(res_int$value[field_index == 3L]$value_chr, "100000")
    expect_equal(res_int$value[field_index == 3L]$value_num, 100000)

    # 5. match_idd_field_rows handles 0-field classes without out-of-range slicing
    idd_zero <- list2env(copy_list(as.list(idd_env)), parent = emptyenv())
    cid_mat <- idd_zero$class[class_name == "Material", class_id]
    idd_zero$field <- idd_zero$field[class_id != cid_mat]
    idd_zero$class[class_id == cid_mat, num_fields := 0L]
    invalidate_idd_cache(idd_zero)
    expect_null(match_idd_field_rows(idd_zero, cid_mat, "Name"))

    # 6. expand_idd_fields gracefully handles non-sequential class_id in custom idd_env
    idd_nonseq <- list2env(copy_list(as.list(idd_env)), parent = emptyenv())
    idd_nonseq$class[, class_id := class_id + 10L]
    idd_nonseq$field[, class_id := class_id + 10L]
    invalidate_idd_cache(idd_nonseq)
    res_nonseq <- expand_idf_dots_value(idd_nonseq, idf_env,
        Material = list(Name = "M_ns", Roughness = "Smooth"),
        .type = "class", .complete = TRUE, .scalar = FALSE, .pair = TRUE, .default = FALSE
    )
    expect_equal(res_nonseq$value[field_index == 1L]$value_chr, "M_ns")

    # 7. parse_dots_value fast path handles .comment (multi-line & comment-only) and mixed empty list()
    mixed_cmt_emp <- list(
        Material = list(.comment = c("line1", "line2"), Name = "M_cmt", Roughness = "Smooth"),
        Material = list(),
        Material = list(.comment = "only_cmt")
    )
    res_ce <- expand_idf_dots_value(idd_env, idf_env,
        mixed_cmt_emp,
        .type = "class", .complete = TRUE, .scalar = FALSE, .pair = TRUE, .unique = FALSE, .empty = TRUE, .default = TRUE
    )
    expect_equal(nrow(res_ce$object), 3L)
    expect_equal(res_ce$object$comment[[1L]], c("line1", "line2"))
    expect_null(res_ce$object$comment[[2L]])
    expect_equal(res_ce$object$comment[[3L]], "only_cmt")
    expect_equal(res_ce$value[rleid == 1L & field_index == 1L]$value_chr, "M_cmt")
    expect_equal(res_ce$value[rleid == 2L, unique(class_name)], "Material")
    expect_equal(res_ce$value[rleid == 3L, unique(class_name)], "Material")
    emp_mix <- list(Material = list(), Material = list(Name = "M2"))
    expect_error(
        expand_idf_dots_value(idd_env, idf_env,
            emp_mix,
            .type = "class", .empty = FALSE, .scalar = FALSE, .pair = TRUE, .unique = FALSE
        ),
        "missing values"
    )

    # 8. S3 objects (Date, factor) fall back safely from vtypes fast path
    d <- as.Date("2026-01-15")
    res_date <- parse_dots_value(
        Material = list(Name = d),
        .scalar = FALSE, .pair = TRUE, .empty = TRUE
    )
    expect_equal(res_date$value$value_chr, "2026-01-15")
    expect_error(
        parse_dots_value(Material = list(Name = factor("a")), .scalar = FALSE, .pair = TRUE, .empty = TRUE)
    )

    # 9. Non-prefix mixed named + positional fields (including out-of-range ..N)
    np_list <- list(
        Material = list("M_np1", Thickness = 0.15, "Smooth", 0.5, 1000, 1000),
        Material = list("M_np2", ..6 = 900, "Rough")
    )
    res_np <- expand_idf_dots_value(idd_env, idf_env,
        np_list,
        .type = "class", .complete = FALSE, .scalar = FALSE, .pair = TRUE, .unique = FALSE, .default = FALSE
    )
    r_np1 <- res_np$value[rleid == 1L]
    expect_equal(r_np1$field_index, c(1L, 3L, 2L, 4L, 5L, 6L))
    expect_equal(r_np1[field_index == 2L]$value_chr, "Smooth")
    expect_equal(r_np1[field_index == 3L]$value_num, 0.15)
    r_np2 <- res_np$value[rleid == 2L]
    expect_equal(r_np2$field_index, c(1L, 6L, 2L))
    expect_equal(r_np2[field_index == 2L]$value_chr, "Rough")
    expect_equal(r_np2[field_index == 6L]$value_num, 900)

    # 10. Multi-class named field matching (GRP + gsplit path)
    mc_list <- list(
        Material = list(Name = "M_mc", Roughness = "Smooth"),
        Construction = list(Name = "C_mc", Outside_Layer = "M_mc"),
        Zone = list(Name = "Z_mc", Direction_of_Relative_North = 0)
    )
    res_mc <- expand_idf_dots_value(idd_env, idf_env,
        mc_list,
        .type = "class", .complete = FALSE, .scalar = FALSE, .pair = TRUE, .unique = FALSE, .default = FALSE
    )
    expect_equal(res_mc$value$field_name,
        c("Name", "Roughness", "Name", "Outside Layer", "Name", "Direction of Relative North")
    )

    # 11. Class := in .type = "object" (fast lookup, errors, functional update) & cross-class :=
    res_cls_upd <- expand_idf_dots_value(idd_env, idf_env,
        BuildingSurface_Detailed := list(View_Factor_to_Ground = ~ . * 2),
        .type = "object", .complete = TRUE, .scalar = FALSE, .pair = TRUE, .default = TRUE
    )
    orig_vf <- get_idf_value(idd_env, idf_env, "BuildingSurface:Detailed", field = "View Factor to Ground")$value_num
    expect_equal(
        res_cls_upd$value[field_name == "View Factor to Ground"]$value_num,
        orig_vf * 2
    )
    expect_error(
        expand_idf_dots_value(idd_env, idf_env,
            ZoneList := list(Name = "ZL"),
            .type = "object", .complete = TRUE, .scalar = FALSE, .pair = TRUE
        ),
        class = "eplusr_error_invalid_class_name"
    )
    res_xcls_add <- expand_idf_dots_value(idd_env, idf_env,
        c("Material", "Material:NoMass") := list(Name = c("XMat", "XNoMass"), Roughness = "Smooth"),
        .type = "class", .complete = FALSE, .scalar = FALSE, .pair = TRUE, .unique = FALSE, .default = FALSE
    )
    expect_equal(res_xcls_add$value$class_name, c("Material", "Material", "Material:NoMass", "Material:NoMass"))
    expect_equal(length(unique(res_xcls_add$value$field_id)), 4L)

    mat_oid <- idf$object_id("Material", simplify = TRUE)[[1L]]
    nomass_oid <- idf$object_id("Material:NoMass", simplify = TRUE)[[1L]]
    res_xcls_set <- expand_idf_dots_value(idd_env, idf_env,
        c(mat_oid, nomass_oid) := list(Roughness = "VerySmooth"),
        .type = "object", .complete = FALSE, .scalar = FALSE, .pair = TRUE, .default = FALSE
    )
    expect_equal(res_xcls_set$value$class_name, c("Material", "Material:NoMass"))
    expect_equal(length(unique(res_xcls_set$value$field_id)), 2L)
})

test_that("Phase 2 optimizations preserve IdfObject R6 parity, set/add references, and validation", {
    skip_on_cran()

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)

    # 1. new_idf_objects() matches IdfObject$new() in bindings, locks, clone, and equality
    mat_id <- idf$object_id("Material", simplify = TRUE)[[1L]]
    cid_mat <- idf$definition("Material")$class_index()
    o_ref <- IdfObject$new(mat_id, cid_mat, parent = idf)
    o_batch <- new_idf_objects(idf, c(mat_id, mat_id), c(cid_mat, cid_mat))
    o_fast <- o_batch[[2L]]
    expect_identical(sort(ls(o_fast, all.names = TRUE)), sort(ls(o_ref, all.names = TRUE)))
    expect_identical(sort(ls(get_priv_env(o_fast), all.names = TRUE)), sort(ls(get_priv_env(o_ref), all.names = TRUE)))
    expect_true(environmentIsLocked(o_fast))
    expect_true(environmentIsLocked(get_priv_env(o_fast)))
    expect_true(bindingIsLocked("id", o_fast))
    expect_true(bindingIsLocked("idf_env", get_priv_env(o_fast)))
    expect_false(bindingIsLocked("m_object_id", get_priv_env(o_fast)))
    expect_true(identical(environment(.IDFOBJ_R6_CACHE$meta$pub_m$clone), emptyenv()))
    expect_true(o_fast == o_ref)
    expect_true(new_idf_objects(idf, as.double(mat_id), as.double(cid_mat))[[1L]] == o_ref)
    expect_true(o_fast$clone()$id() == o_ref$id())
    expect_true(o_fast$clone(deep = TRUE)$id() == o_ref$id())
    expect_error(o_fast$NonExistentBinding <- 1, "cannot add bindings to a locked environment")

    # Logical NA and fractional double guard in add_field_property / add_class_name
    idd_env <- get_priv_env(idf)$idd_env()
    dt_lgl_na <- data.table(field_id = NA)
    add_field_property(idd_env, dt_lgl_na, "is_name")
    expect_equal(nrow(dt_lgl_na), 1L)
    expect_true(is.na(dt_lgl_na$is_name))
    dt_frac <- data.table(class_id = 1.5)
    add_class_name(idd_env, dt_frac)
    expect_true(is.na(dt_frac$class_name))

    # 2. idf$add() and idf$set() preserve references, sorting, comments, and trailing field removal
    added <- idf$add(
        Material = list(.comment = "c1", Name = "P2_Mat", Roughness = "Smooth",
            Thickness = 0.1, Conductivity = 0.5, Density = 1000, Specific_Heat = 1000),
        Construction = list(Name = "P2_Const", Outside_Layer = "P2_Mat")
    )
    expect_equal(length(added), 2L)
    expect_equal(names(added), c("P2_Mat", "P2_Const"))
    expect_equal(added$P2_Mat$comment(), "c1")

    # Rename referenced Material via set() -> Construction reference updates automatically
    updated <- idf$set(P2_Mat = list(.comment = c("c2a", "c2b"), Name = "P2_Mat_Renamed", Thickness = 0.2))
    expect_equal(updated[[1L]]$name(), "P2_Mat_Renamed")
    expect_equal(updated[[1L]]$comment(), c("c2a", "c2b"))
    expect_equal(idf$Construction$P2_Const$Outside_Layer, "P2_Mat_Renamed")
    expect_false(is.unsorted(get_priv_env(idf)$idf_env()$object$object_id))
    expect_false(is.unsorted(get_priv_env(idf)$idf_env()$value$object_id))

    # Clear comment on 1-row set() and mixed multi-object set()
    cleared <- idf$set(P2_Mat_Renamed = list(.comment = NULL, Thickness = 0.25))
    expect_null(cleared[[1L]]$comment())
    mixed_set <- idf$set(
        P2_Mat_Renamed = list(.comment = "m1", Thickness = 0.3),
        P2_Const = list(.comment = c("m2a", "m2b"))
    )
    expect_equal(mixed_set$P2_Mat_Renamed$comment(), "m1")
    expect_equal(mixed_set$P2_Const$comment(), c("m2a", "m2b"))

    # 3. Vectorized validation catches all error classes cleanly
    expect_error(
        idf$add(Material = list(Name = "P2_Mat_Renamed", Roughness = "Smooth",
            Thickness = 0.1, Conductivity = 0.5, Density = 1000, Specific_Heat = 1000)),
        class = "eplusr_error_validity_check"
    )
    expect_error(
        idf$add(Material = list(Name = "BadChoice", Roughness = "NotARoughness",
            Thickness = 0.1, Conductivity = 0.5, Density = 1000, Specific_Heat = 1000)),
        class = "eplusr_error_validity_check"
    )
    expect_error(
        idf$add(Material = list(Name = "BadRange", Roughness = "Smooth",
            Thickness = -1, Conductivity = 0.5, Density = 1000, Specific_Heat = 1000)),
        class = "eplusr_error_validity_check"
    )
    expect_error(
        idf$add(Construction = list(Name = "BadRef", Outside_Layer = "DoesNotExist")),
        class = "eplusr_error_validity_check"
    )
})
# }}}

# LITERAL DOTS {{{
test_that("LITERAL DOTS", {
    skip_on_cran()

    # read idf
    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idf_env <- get_priv_env(idf)$idf_env()
    idd_env <- get_priv_env(idf)$idd_env()
    cls_id <- function() get_idd_class(idd_env, class_name)$class_id
    fld_id <- function(ind) get_idd_field(idd_env, class_name, ind)$field_id

    expect_error(expand_idf_dots_literal(idd_env, idf_env))
    expect_error(expand_idf_dots_literal(idd_env, idf_env, NULL))
    expect_error(expand_idf_dots_literal(idd_env, idf_env, list()))
    expect_error(expand_idf_dots_literal(idd_env, idf_env, c("a", NA_character_)))
    expect_error(expand_idf_dots_literal(idd_env, idf_env, data.table()))
    expect_error(expand_idf_dots_literal(idd_env, idf_env, data.table(id = NA, index = NA, value = NA)))

    # can stop if trying to add Version
    expect_error(expand_idf_dots_literal(idd_env, idf_env, "Version,8.7;\n"))

    # can stop if trying to match objects without name
    expect_error(expand_idf_dots_literal(idd_env, idf_env, "SimulationControl,no;\n", .exact = TRUE))

    # can stop if concatenated line
    expect_error(expand_idf_dots_literal(idd_env, idf_env, "Construction, const1, mat; Construction, const2;\n"), class = "eplusr_error_parse_idf_line")

    # can stop if invalid object names
    expect_error(expand_idf_dots_literal(idd_env, idf_env, .exact = TRUE, "Construction, const, mat;\n"), class = "eplusr_error_dots_format")

    mat <- get_idd_table(idd_env, "Material")
    mat1 <- set(copy(mat), NULL, "value", c("", " ", "  ", rep(NA_character_, 3)))
    mat2 <- set(copy(mat), NULL, "value", list(list(" ")))
    mat3 <- get_idf_table(idd_env, idf_env, "Material:NoMass")

    # can stop if duplicates in combinations of class, index and field
    expect_error(expand_idf_dots_literal(idd_env, idf_env, rbindlist(list(mat1, mat1))))

    # can stop if missing id column
    expect_error(expand_idf_dots_literal(idd_env, idf_env, copy(mat3)[, id := NULL], .exact = TRUE))

    # can stop if duplicates in combinations of id, class, index and field
    expect_error(expand_idf_dots_literal(idd_env, idf_env, rbindlist(list(mat1, mat1))[, id := 1L]))
    expect_error(expand_idf_dots_literal(idd_env, idf_env, copy(mat3)[, id := 1L], .exact = TRUE))

    # can stop if invalid class name
    expect_error(expand_idf_dots_literal(idd_env, idf_env, copy(mat1)[, class := "mat"]))
    expect_error(expand_idf_dots_literal(idd_env, idf_env, copy(mat3)[, class := "mat"], .exact = TRUE))

    # can stop if invalid object id
    expect_error(expand_idf_dots_literal(idd_env, idf_env, copy(mat1)[, id := 1e5L], .exact = TRUE))

    # can stop if invalid field index
    expect_error(expand_idf_dots_literal(idd_env, idf_env, copy(mat1)[, index := 10000L]))
    expect_error(expand_idf_dots_literal(idd_env, idf_env, copy(mat3)[, index := 10000L], .exact = TRUE))

    # whole game
    expect_type(type = "list",
        l <- expand_idf_dots_literal(idd_env, idf_env, mat1, mat2,
            c("! some comments;",
              "Material,",
              "    mat,                     !- Name",
              "    MediumSmooth,            !- Roughness",
              "    0.667;                   !- Thickness {m}",
              "Construction, const, mat;"
            ), mat3
        )
    )
    expect_equal(names(l), c("object", "value"))
    class_name <- c("Material", "Construction", "Material", "Material", "Material:NoMass", "Material:NoMass")
    expect_equal(l$object,
        data.table(
            rleid = 1:6, class_id = cls_id(),
            class_name = class_name,
            object_id = NA_integer_, object_name = NA_character_, object_name_lower = NA_character_,
            comment = c(list(" some comments;"), rep(list(NULL), 5L))
        )
    )
    class_name <- c(rep("Material", 6), rep("Construction", 2), rep("Material", 12), rep("Material:NoMass", 12))
    expect_equal(l$value$rleid, c(rep(1L, 6), rep(2L, 2), rep(3:6, each = 6)))
    expect_equal(l$value$class_id, cls_id())
    expect_equal(l$value$object_id, rep(NA_integer_, 32))
    expect_equal(l$value$object_name, rep(NA_character_, 32))
    expect_equal(l$value$value_id, rep(NA_integer_, 32))
    expect_equal(l$value$value_num, c(NA, NA, 0.667, rep(NA, 19), 2.290965, 0.9, 0.75, 0.75, NA, NA, 5.456, 0.9, 0.75, 0.75))

    # whole game
    expect_type(type = "list",
        l <- expand_idf_dots_literal(idd_env, idf_env, .exact = TRUE, mat3,
            c("! some comments;",
              "Material,",
              "    C5 - 4 IN HW CONCRETE,   !- Name",
              "    MediumSmooth,            !- Roughness",
              "    0.20;                    !- Thickness {m}"
            ), mat3,
            c("Material,",
              "    C5 - 4 IN HW CONCRETE,   !- Name",
              "    MediumSmooth,            !- Roughness",
              "    0.20;                    !- Thickness {m}"
            )
        )
    )

    expect_equal(names(l), c("object", "value"))
    class_name <- c(rep("Material", 2), rep("Material:NoMass", 4))
    expect_equal(l$object,
        data.table(
            rleid = 1:6, class_id = cls_id(),
            class_name = class_name,
            object_id = c(rep(14L, 2), 12L, 13L, 12L, 13L),
            object_name = c(rep("C5 - 4 IN HW CONCRETE", 2), rep(c("R13LAYER", "R31LAYER"), 2)),
            object_name_lower = c(rep("c5 - 4 in hw concrete", 2), rep(c("r13layer", "r31layer"), 2)),
            comment = c(list(" some comments;"), rep(list(NULL), 5L))
        )
    )
    expect_equal(l$value$rleid, c(rep(1L, 6), rep(2:6, each = 6)))
    class_name <- c(rep("Material", 12), rep("Material:NoMass", 24))
    expect_equal(l$value$class_id, cls_id())
    expect_equal(l$value$object_id, c(rep(14L, 12), rep(c(12L, 13L, 12L, 13L), each = 6)))
    expect_equal(l$value$object_name, c(rep("C5 - 4 IN HW CONCRETE", 12), rep(rep(c("R13LAYER", "R31LAYER"), 2), each = 6)))
    expect_equal(l$value$value_id, c(rep(103:108, 2), rep(91:102, 2)))
    expect_equal(l$value$value_num, c(rep(c(NA, NA, 0.2, NA, NA, NA), 2), rep(c(NA, NA, 2.290965, 0.9, 0.75, 0.75, NA, NA, 5.456, 0.9, 0.75, 0.75), 2)))
})
# }}}

# REGEX {{{
test_that("regex", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    # can stop if class contains duplications
    expect_error(expand_idf_regex(idd_env, idf_env, "", class = c("a", "a")))

    expect_type(l <- expand_idf_regex(idd_env, idf_env, "ABC"), "list")
    expect_equal(nrow(l$object), 0L)
    expect_equal(nrow(l$value), 0L)

    expect_type(l <- expand_idf_regex(idd_env, idf_env, "zn", "Zone", ignore.case = TRUE), "list")
    expect_equal(nrow(l$object), 6)
    expect_equal(nrow(l$value), 138)
    expect_equal(l$value$value_id, 134:271)
})
# }}}

# NEW OBJECT NAME {{{
test_that("make_idf_object_name", {
    skip_on_cran()

    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()
    cls_id <- function() get_idd_class(idd_env, class_name)$class_id
    fld_id <- function(ind) get_idd_field(idd_env, class_name, ind)$field_id
    new_obj_2 <- next_ids(idf_env$object, 2L)
    new_obj_4 <- next_ids(idf_env$object, 4L)

    # can stop if trying to assign names to objects that do not have name attribute
    expect_error(
        make_idf_object_name(idd_env, idf_env, expand_idf_dots_name(idd_env, idf_env, a = 4)),
        class = "eplusr_error_cannot_name"
    )

    # can stop if there are duplications in new names
    expect_error(
        make_idf_object_name(idd_env, idf_env, expand_idf_dots_name(idd_env, idf_env, rp = 8, rp = 8)),
        class = "eplusr_error_duplicated_name"
    )

    # can stop if input new names are the same as existing ones
    expect_error(
        make_idf_object_name(idd_env, idf_env, expand_idf_dots_name(idd_env, idf_env, "floor" = "floor")),
        class = "eplusr_error_conflict_name"
    )

    # can use additional columns as prefixes
    class_name <- "Construction"
    expect_equal(
        {
            obj <- init_idf_object(idd_env, idf_env, rep("Construction", 2), name = FALSE)
            set(obj, 1L, "object_name", "Construction")
            set(obj, 1L, "object_name_lower", "construction")
            set(obj, NULL, "prefix1", "Con")
            set(obj, NULL, "prefix2", "Const")
            make_idf_object_name(idd_env, idf_env, obj, prefix_col = c("prefix1", "prefix2"), prefix_sep = "-", keep_na = FALSE)[]
        },
        data.table(rleid = 1:2, class_id = cls_id(), class_name = "Construction",
            group_id = 5L, object_id = new_obj_2,
            object_name = c("Construction", NA), object_name_lower = c("construction", NA),
            comment = list(),
            prefix1 = "Con", prefix2 = "Const",
            new_object_name = paste0("Con-Const-Construction", c("", " 1")),
            new_object_name_lower = paste0("con-const-construction", c("", " 1"))
        )
    )

    # can use additional columns as prefixes and keep empty names
    expect_equal(
        {
            obj <- init_idf_object(idd_env, idf_env, rep("Construction", 2), name = FALSE)
            set(obj, 1L, "object_name", "Construction")
            set(obj, 1L, "object_name_lower", "construction")
            set(obj, NULL, "prefix1", "Con")
            set(obj, NULL, "prefix2", "Const")
            make_idf_object_name(idd_env, idf_env, obj, prefix_col = c("prefix1", "prefix2"), prefix_sep = "-", keep_na = TRUE)[]
        },
        data.table(rleid = 1:2, class_id = cls_id(), class_name = "Construction",
            group_id = 5L, object_id = new_obj_2,
            object_name = c("Construction", NA), object_name_lower = c("construction", NA),
            comment = list(),
            prefix1 = "Con", prefix2 = "Const",
            new_object_name = c("Con-Const-Construction", NA),
            new_object_name_lower = c("con-const-construction", NA)
        )
    )

    # can use additional columns as prefixes and keep empty names
    expect_equal(
        {
            obj <- init_idf_object(idd_env, idf_env, rep("Construction", 2), name = FALSE)
            set(obj, NULL, "prefix1", "1")
            set(obj, NULL, "prefix2", "2")
            make_idf_object_name(idd_env, idf_env, obj, prefix_col = c("prefix1", "prefix2"), prefix_sep = "-", use_old = FALSE)
        },
        data.table(rleid = 1:2, class_id = cls_id(), class_name = "Construction",
            group_id = 5L, object_id = new_obj_2,
            object_name = NA_character_, object_name_lower = NA_character_,
            comment = list(), prefix1 = "1", prefix2 = "2",
            new_object_name = c("1-2-Construction", "1-2-Construction 1"),
            new_object_name_lower = c("1-2-construction", "1-2-construction 1")
        )
    )

    # can keep existing new names
    expect_equal(
        {
            obj <- init_idf_object(idd_env, idf_env, rep("Construction", 2), name = FALSE)
            set(obj, 1L, "object_name", "Construction")
            set(obj, 1L, "object_name_lower", "construction")
            set(obj, 1L, "new_object_name", "Const")
            set(obj, 1L, "new_object_name_lower", "const")
            make_idf_object_name(idd_env, idf_env, obj, include_ori = FALSE)
        },
        data.table(rleid = 1:2, class_id = cls_id(), class_name = "Construction",
            group_id = 5L, object_id = new_obj_2,
            object_name = c("Construction", NA), object_name_lower = c("construction", NA),
            comment = list(),
            new_object_name = c("Const", NA),
            new_object_name_lower = c("const", NA)
        )
    )

    # can auto name and keep empty name
    class_name <- c(rep("Construction", 3), "Coil:Cooling:Water")
    expect_equal(
        {
            obj <- init_idf_object(idd_env, idf_env, c(rep("Construction", 3), "Coil:Cooling:Water"), name = FALSE)
            set(obj, 1L, "object_name", "Const")
            set(obj, 1L, "object_name_lower", "const")
            make_idf_object_name(idd_env, idf_env, obj, keep_na = FALSE)
        },
        data.table(rleid = 1:4, class_id = cls_id(),
            class_name = class_name,
            group_id = c(rep(5L, 3), 23L), object_id = new_obj_4,
            object_name = c("Const", rep(NA_character_, 3)),
            object_name_lower = c("const", rep(NA_character_, 3)),
            comment = list(),
            new_object_name = c("Const", "Construction", "Construction 1", "Coil"),
            new_object_name_lower = c("const", "construction", "construction 1", "coil")
        )
    )
})
# }}}

# DUP {{{
test_that("Dup", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()
    cls_id <- function() get_idd_class(idd_env, class_name)$class_id
    fld_id <- function(ind) get_idd_field(idd_env, class_name, ind)$field_id
    new_obj <- next_ids(idf_env$object, 4L)
    new_val <- next_ids(idf_env$value, 38L)

    # can stop if version object
    expect_error(dup_idf_object(idd_env, idf_env, expand_idf_dots_name(idd_env, idf_env, 1)), class = "eplusr_error_dup_version")
    # can stop if duplicate unique object
    expect_error(dup_idf_object(idd_env, idf_env, expand_idf_dots_name(idd_env, idf_env, 3)), class = "eplusr_error_dup_unique")

    class_name <- c(rep("RunPeriod", 2), rep("Material:NoMass", 2))
    expect_message(with_verbose(
        dup <- dup_idf_object(idd_env, idf_env, expand_idf_dots_name(idd_env, idf_env, 8, Annual = 8, nomass = 13, 13))),
        "RunPeriod.*R31LAYER 1"
    )
    expect_type(dup, "list")
    expect_equal(names(dup), c("object", "value", "reference", "modified"))
    expect_equal(nrow(dup$object), nrow(idf_env$object) + 4L)
    expect_equal(
        ignore_attr = TRUE,
        dup$object[object_id %in% new_obj],
        data.table(
            object_id = new_obj,
            object_name = c("Run Period 1 1", "Annual", "nomass", "R31LAYER 1"),
            object_name_lower = c("run period 1 1", "annual", "nomass", "r31layer 1"),
            comment = list(),
            class_id = cls_id()
        )
    )
    expect_equal(nrow(dup$value), nrow(idf_env$value) + 38L)
    class_name <- c(rep("RunPeriod", 26), rep("Material:NoMass", 12))
    expect_equal(
        ignore_attr = TRUE,
        dup$value[value_id %in% new_val],
        data.table(
          value_id = new_val,
          value_chr = c(
              "Run Period 1 1", "1", "1", NA, "12", "31", NA, "Tuesday", "Yes", "Yes", "No", "Yes", "Yes",
              "Annual",         "1", "1", NA, "12", "31", NA, "Tuesday", "Yes", "Yes", "No", "Yes", "Yes",
              "nomass", "Rough", "5.456", "0.9", "0.75", "0.75",
              "R31LAYER 1", "Rough", "5.456", "0.9", "0.75", "0.75"),
          value_num = c(
              NA, 1, 1, NA, 12, 31, NA, NA, NA, NA, NA, NA, NA,
              NA, 1, 1, NA, 12, 31, NA, NA, NA, NA, NA, NA, NA,
              NA, NA, 5.456, 0.9, 0.75, 0.75,
              NA, NA, 5.456, 0.9, 0.75, 0.75),
            object_id = c(rep(new_obj[1L], 13), rep(new_obj[2L], 13), rep(new_obj[3L], 6), rep(new_obj[4L], 6)),
            field_id = fld_id(c(1:13, 1:13, 1:6, 1:6))
        )
    )
    expect_equal(nrow(dup$reference), 21)
    expect_equal(dup$modified, new_obj)
})
# }}}

# ADD {{{
test_that("Add", {
    skip_on_cran()

    # read idf
    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idf_env <- get_priv_env(idf)$m_idf_env
    idd_env <- get_priv_env(idf)$idd_env()
    cls_id <- function() get_idd_class(idd_env, class_name)$class_id
    fld_id <- function(ind) get_idd_field(idd_env, class_name, ind)$field_id
    n_obj <- nrow(idf_env$object)
    n_val <- nrow(idf_env$value)
    n_ref <- nrow(idf_env$reference)

    # can stop if adding version
    expect_error(
        {
            l <- expand_idf_dots_value(idd_env, idf_env, Version = list())
            add_idf_object(idd_env, idf_env, l$object, l$value)
        }, class = "eplusr_error_add_version")

    # can stop if adding existing unique object
    expect_error(
        {
            l <- expand_idf_dots_value(idd_env, idf_env, Building = list())
            add_idf_object(idd_env, idf_env, l$object, l$value)
        }, class = "eplusr_error_add_unique")

    # can stop if adding existing unique object
    expect_error(
        {
            l <- expand_idf_dots_value(idd_env, idf_env, c(rep("Output:SQLite", 2)) := list(), .unique = FALSE)
            add_idf_object(idd_env, idf_env, l$object, l$value)
        }, class = "eplusr_error_add_unique")

    # can stop if malformed field values
    expect_error(
        {
            l <- expand_idf_dots_value(idd_env, idf_env, Material := list(1), .unique = FALSE)
            add_idf_object(idd_env, idf_env, l$object, l$value)
        }, class = "eplusr_error_validity_check")

    # can remove input objects that are the same as existing ones
    expect_type(type = "list",
        {
            l <- expand_idf_dots_value(idd_env, idf_env, floor = list(), .type = "object")
            l <- add_idf_object(idd_env, idf_env, l$object, l$value, level = "none", unique = TRUE)
        }
    )
    expect_equal(nrow(l$object), n_obj)
    expect_equal(nrow(l$value), n_val)
    expect_equal(nrow(l$reference), n_ref)
    expect_equal(l$modified, integer())

    # can handle references
    expect_equal(
        {
            l <- expand_idf_dots_value(idd_env, idf_env,
                Construction = list("ROOF13", "R13LAYER"),
                Construction = list("NewConst", "NewMat"),
                Material = list("NewMat"), .unique = FALSE
            )
            add_idf_object(idd_env, idf_env, l$object, l$value, level = custom_validate(reference = TRUE))$reference[(n_ref + 1L):(n_ref + 2L)]
        },
        data.table(
            object_id = next_ids(idf_env$object, 3L)[1:2],
            value_id = next_ids(idf_env$value, 5L)[c(2L, 4L)],
            src_object_id = c(12L, next_ids(idf_env$object, 3L)[3L]),
            src_value_id = c(91L, next_ids(idf_env$value, 5L)[5L]),
            src_enum = 2L
        )
    )

    # whole game
    expect_type(type = "list",
        {
            l <- expand_idf_dots_value(idd_env, idf_env,
                Material := list(paste("Mat", 1:3)),
                Construction = list("Const", "Mat1", "Mat2", "Mat3"),
                BuildingSurface_Detailed = list("Surf", "Floor", "Const", "Zone"),
                Zone = list("Zone"),
                .scalar = FALSE, .pair = TRUE, .empty = TRUE, .unique = FALSE
            )
            l <- add_idf_object(idd_env, idf_env, l$object, l$value, level = "none", unique = TRUE)
        }
    )
    class_name <- c(rep("Material", 3), "Construction", "BuildingSurface:Detailed", "Zone")
    new_obj <- next_ids(idf_env$object, 6L)
    new_val <- next_ids(idf_env$value, 43L)
    expect_equal(l$object[object_id %in% new_obj],
        object = data.table(
            object_id = new_obj,
            object_name = c("Mat 1", "Mat 2", "Mat 3", "Const", "Surf", "Zone"),
            object_name_lower = c("mat 1", "mat 2", "mat 3", "const", "surf", "zone"),
            comment = list(),
            class_id = cls_id()
        )
    )
    class_name <- c(rep("Material", 18), rep("Construction", 4), rep("BuildingSurface:Detailed", 20), "Zone")
    expect_equal(l$value[value_id %in% new_val],
        data.table(
            value_id = new_val,
            value_chr = c(
                "Mat 1", NA, NA, NA, NA, NA,
                "Mat 2", NA, NA, NA, NA, NA,
                "Mat 3", NA, NA, NA, NA, NA,
                "Const", "Mat1", "Mat2", "Mat3",
                "Surf", "Floor", "Const", "Zone", NA, NA, NA, "SunExposed",
                "WindExposed", "autocalculate", "autocalculate",
                NA, NA, NA, NA, NA, NA, NA, NA, NA, "Zone"),
            value_num = NA_real_,
            object_id = c(rep(new_obj[1L], 6), rep(new_obj[2L], 6), rep(new_obj[3L], 6), rep(new_obj[4L], 4), rep(new_obj[5L], 20), new_obj[6L]),
            field_id = fld_id(c(rep(1:6, 3), 1:4, 1:20, 1))
        )
    )
    expect_equal(l$reference[(n_ref + 1L):(n_ref + 5L)],
        data.table(
            object_id = c(new_obj[4L], new_obj[4L], new_obj[4L], new_obj[5L], new_obj[5L]),
            value_id = new_val[c(20L, 21L, 22L, 25L, 26L)],
            src_object_id = c(NA, NA, NA, new_obj[4L], new_obj[6L]),
            src_value_id = c(NA, NA, NA, new_val[19L], new_val[43L]),
            src_enum = c(NA, NA, NA, 2L, 2L)
        )
    )
    expect_equal(l$modified, new_obj)
})
# }}}

# SET {{{
test_that("Set", {
    skip_on_cran()

    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()
    n_obj <- nrow(idf_env$object)
    n_val <- nrow(idf_env$value)
    n_ref <- nrow(idf_env$reference)

    # can stop if modifying version
    expect_error(
        {
            l <- expand_idf_dots_value(idd_env, idf_env, ..1 = list(), .type = "object")
            set_idf_object(idd_env, idf_env, l$object, l$value)
        },
        class = "eplusr_error_set_version"
    )

    # can stop if modifying multiple times
    expect_error(
        {
            l <- expand_idf_dots_value(idd_env, idf_env, Zone := list(), `zone one` = list(), .type = "object", .unique = FALSE)
            set_idf_object(idd_env, idf_env, l$object, l$value)
        },
        class = "eplusr_error_set_same"
    )

    expect_type(type = "list",
        {
            l <- expand_idf_dots_value(idd_env, idf_env, ..8 = list(Name = "Test"), .type = "object")
            rp <- set_idf_object(idd_env, idf_env, l$object, l$value)
        }
    )
    expect_equal(nrow(rp$object), n_obj)
    expect_equal(rp$object$object_id[8], 8L)
    expect_equal(rp$object$object_name[8], "Test")
    expect_equal(rp$object$object_name_lower[8], "test")
    expect_equal(nrow(rp$value), n_val)
    expect_equal(rp$value$value_chr[21L], "Test")
    expect_equal(nrow(rp$reference), n_ref)
    expect_equal(rp$modified, 8L)

    expect_type(type = "list",
        {
            l <- expand_idf_dots_value(idd_env, idf_env, FLOOR = list(Name = "Flr"), .type = "object")
            floor <- set_idf_object(idd_env, idf_env, l$object, l$value)
        }
    )
    expect_equal(nrow(floor$object), n_obj)
    expect_equal(floor$object$object_id[16], 16)
    expect_equal(floor$object$object_name[16], "Flr")
    expect_equal(floor$object$object_name_lower[16], "flr")
    expect_equal(nrow(floor$value), n_val)
    expect_equal(floor$value$value_chr[114], "Flr")
    expect_equal(floor$reference[J(c(115L, 228L)), on = "value_id"],
        data.table(object_id = c(16L, 25L), value_id = c(115L, 228L),
            src_object_id = c(14L, 16L), src_value_id = c(103L, 114L),
            src_enum = 2L
        )
    )
    expect_equal(floor$modified, c(16L, 25L))

    # delete fields
    expect_type(type = "list",
        {
            l <- expand_idf_dots_value(idd_env, idf_env, ..8 = list(name = "name", begin_year = NULL), .type = "object", .default = FALSE)
            rp <- set_idf_object(idd_env, idf_env, l$object, l$value)
        }
    )
    expect_equal(nrow(rp$object), n_obj)
    expect_equal(rp$object$object_id[8], 8L)
    expect_equal(rp$object$object_name[8], "name")
    expect_equal(rp$object$object_name_lower[8], "name")
    expect_equal(nrow(rp$value), n_val)
    expect_equal(rp$value$value_chr[21L], "name")
    expect_equal(nrow(rp$reference), n_ref)
    expect_equal(rp$modified, 8L)

    expect_type(type = "list",
        {
            l <- expand_idf_dots_value(idd_env, idf_env, ..14 = list(visible_absorptance = NULL), .type = "object", .default = FALSE)
            mat <- set_idf_object(idd_env, idf_env, l$object, l$value)
        }
    )
    expect_equal(nrow(get_idf_value(idd_env, mat, object = 14)), 8)

    # can set whole class
    expect_type(type = "list",
        {
            l <- expand_idf_dots_value(idd_env, idf_env, .type = "object",
                Material_NoMass := list(roughness = "smooth", thermal_absorptance = 0.8)
            )
            mat <- set_idf_object(idd_env, idf_env, l$object, l$value)
        }
    )
    expect_equal(nrow(mat$object), n_obj)
    expect_equal(mat$object$object_id[12:13], 12:13)
    expect_equal(mat$object$object_name[12:13], c("R13LAYER", "R31LAYER"))
    expect_equal(mat$object$object_name_lower[12:13], c("r13layer", "r31layer"))
    expect_equal(get_idf_value(idd_env, mat, "Material:NoMass", field = "roughness")$value_chr, rep("smooth", 2))
    expect_equal(get_idf_value(idd_env, mat, "Material:NoMass", field = "thermal_absorptance")$value_num, rep(0.8, 2))
    expect_equal(mat$reference[J(c(113L, 117L)), on = "value_id"],
        data.table(object_id = c(15L, 17L), value_id = c(113L, 117L),
            src_object_id = c(12L, 13L), src_value_id = c(91L, 97L),
            src_enum = 2L
        )
    )
    expect_equal(mat$modified, 12:13)

    # can handle references
    expect_type(type = "list",
        {
            l <- expand_idf_dots_value(idd_env, idf_env, .type = "object",
                ROOF31 = list(outside_layer = "R13LAYER"),
                FLOOR = list(outside_layer = "NoSuchMaterial")
            )
            l <- set_idf_object(idd_env, idf_env, l$object, l$value, level = "none")
        }
    )
    expect_equal(l$reference[J(c(117L, 115L, 251L)), on = "value_id"],
        data.table(
            object_id = c(17L, 16L, 26L),
            value_id = c(117L, 115L, 251L),
            src_object_id = c(12L, NA, 17L),
            src_value_id = c(91L, NA, 116L),
            src_enum = c(2L, NA, 2L)
        )
    )
    expect_equal(l$modified, c(17L, 16L))
})
# }}}

# DEL {{{
test_that("Del", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    expect_error(del_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env, "Version")), class = "eplusr_error_del_version")
    expect_error(del_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env, object = 3)), class = "eplusr_error_del_required")
    expect_error(del_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env, object = 7)), class = "eplusr_error_del_unique")
    expect_error(del_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env, object = rep(53, 2))), class = "eplusr_error_del_same")
    expect_error(del_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env, object = c("R13WALL", "FLOOR", "ROOF31"))), class = "eplusr_error_del_referenced")
    expect_message({del <- with_verbose(del_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env, object = c(21:26, 14)), ref_to = TRUE, ref_by = TRUE, recursive = TRUE))}, "relation")
    expect_equal(setdiff(idf_env$object$object_id, del$object$object_id), c(14:17, 21:26))
    expect_equal(del$modified, c(21:26, 14:17))

    expect_message({
        obj <- get_idf_object(idd_env, idf_env, object = "R13LAYER")
        with_verbose(del_idf_object(idd_env, idf_env, obj, ref_by = TRUE))
    }, "Skipping")

    expect_message({
        env <- list2env(idf_env)
        l <- expand_idf_dots_value(idd_env, env, Construction = list("Const", "R13LAYER"))
        add <- add_idf_object(idd_env, env, l$object, l$value, level = "final")
        obj <- get_idf_object(idd_env, add, object = "R13LAYER")
        with_verbose(del_idf_object(idd_env, add, obj, ref_by = TRUE))
    }, "Including")

    expect_message({
        env <- list2env(idf_env)
        l <- expand_idf_dots_value(idd_env, env, Construction = list("Const", "R13LAYER"))
        add <- add_idf_object(idd_env, env, l$object, l$value, level = "final")
        obj <- get_idf_object(idd_env, add, object = "R13LAYER")
        with_verbose(del_idf_object(idd_env, add, obj, ref_by = TRUE, force = TRUE))
    }, "Including")

    expect_message({
        obj <- expand_idf_dots_name(idd_env, env, mat = "R13LAYER")
        dup <- list2env(dup_idf_object(idd_env, idf_env, obj, "final"))
        l <- expand_idf_dots_value(idd_env, dup, Construction = list("Const", "mat"))
        add <- add_idf_object(idd_env, dup, l$object, l$value, level = "final")
        obj <- get_idf_object(idd_env, add, object = "Const")
        with_verbose(del_idf_object(idd_env, add, obj, ref_to = TRUE))
    }, "Including")

    expect_message({
        obj <- expand_idf_dots_name(idd_env, env, mat = "R13LAYER")
        dup <- list2env(dup_idf_object(idd_env, env, obj, "final"))
        l <- expand_idf_dots_value(idd_env, dup, Construction = list("Const", "mat"))
        add <- add_idf_object(idd_env, dup, l$object, l$value, level = "final")
        obj <- get_idf_object(idd_env, add, object = "Const")
        with_verbose(del_idf_object(idd_env, add, obj, ref_to = TRUE, force = TRUE))
    }, "Including")
})
# }}}

# PURGE {{{
test_that("Purge", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    expect_message(pu <- with_verbose(purge_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env, "SimulationControl"))), "ignored")
    expect_equal(pu$object, idf_env$object)
    expect_equal(pu$value, idf_env$value)
    expect_equal(pu$reference, idf_env$reference)
    expect_equal(pu$modified, integer())

    expect_type(pu <- purge_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env, "Material:NoMass")), "list")
    expect_equal(pu$object, idf_env$object)
    expect_equal(pu$value, idf_env$value)
    expect_equal(pu$reference, idf_env$reference)
    expect_equal(pu$modified, integer())

    expect_type(pu <- purge_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env, "RunPeriod")), "list")
    expect_equal(setdiff(idf_env$object$object_id, pu$object$object_id), 8L)
    expect_equal(nrow(pu$value), nrow(idf_env$value) - nrow(get_idf_value(idd_env, idf_env, object = 8L)))
    expect_equal(pu$reference, idf_env$reference)
    expect_equal(pu$modified, 8L)
})
# }}}

# DUPLICATED {{{
test_that("Duplicated", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    l <- dup_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env, "SimulationControl"), "none")
    expect_equal(duplicated_idf_object(idd_env, l, get_idf_object(idd_env, l))$unique_object_id, c(rep(NA, nrow(idf_env$object)), 7L))
})
# }}}

# UNIQUE {{{
test_that("Unique", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    expect_message(with_verbose(unique_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env))), "Skip")

    # change references from the original ones to duplicated ones
    ori_obj <- get_idf_object(idd_env, idf_env, "Material:NoMass")
    ori_val <- get_idf_value(idd_env, idf_env, "Material:NoMass")
    l <- dup_idf_object(idd_env, idf_env, ori_obj)
    new_val <- data.table::fsetdiff(l$value, idf_env$value)
    ref <- set(ori_val[, list(object_id, value_id)], NULL,
        c("new_object_id", "new_value_id"), new_val[, list(object_id, value_id)]
    )
    l$reference <- data.table::copy(l$reference)
    l$reference[ref, on = c("src_value_id" = "value_id"),
        `:=`(src_object_id = i.new_object_id, src_value_id = i.new_value_id)]

    # When referencing objects' value_chr already matches the kept unique object,
    # only the deleted duplicate objects are in `modified`
    expect_message(l_same <- with_verbose(unique_idf_object(idd_env, l, get_idf_object(idd_env, l))),
        "have been removed"
    )
    expect_equal(l_same$object, idf_env$object)
    expect_equal(l_same$value, idf_env$value)
    expect_equal(l_same$reference, idf_env$reference)
    expect_equal(l_same$modified, next_ids(idf_env$object, 2L))

    # When referencing objects actually pointed to the duplicate names, rewriting
    # their value_chr includes them in `modified`
    l$value <- data.table::copy(l$value)
    l$value[J(c(113L, 117L)), on = "value_id", value_chr := c("R13LAYER_1", "R31LAYER_1")]
    expect_message(l_chg <- with_verbose(unique_idf_object(idd_env, l, get_idf_object(idd_env, l))),
        "have been removed"
    )
    expect_equal(l_chg$object, idf_env$object)
    expect_equal(l_chg$value, idf_env$value)
    expect_equal(l_chg$reference, idf_env$reference)
    expect_equal(l_chg$modified, c(next_ids(idf_env$object, 2L), 15L, 17L))
})
# }}}

# RENAME {{{
test_that("Rename", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    # can stop if try to rename same object multiple times
    expect_error(
        {
            obj <- expand_idf_dots_name(idd_env, idf_env, Floor = "floor", Floo1 = "floor")
            rename_idf_object(idd_env, idf_env, obj)
        },
        class = "eplusr_error_rename_same"
    )

    # can stop if no new names are given
    expect_error(
        {
            obj <- expand_idf_dots_name(idd_env, idf_env, "floor", "zone one", .keep_name = FALSE)
            rename_idf_object(idd_env, idf_env, obj)
        },
        class = "eplusr_error_rename_no_new_name"
    )
    expect_error(
        {
            obj <- expand_idf_dots_name(idd_env, idf_env, "floor", "zone one")
            rename_idf_object(idd_env, idf_env, obj)
        },
        class = "eplusr_error_rename_no_new_name"
    )

    # can stop if try to assign names to objects without name attribute
    expect_error(
        {
            obj <- expand_idf_dots_name(idd_env, idf_env, version = 1)
            rename_idf_object(idd_env, idf_env, obj)
        },
        class = "eplusr_error_cannot_name"
    )

    # can stop if new name has been used by other objects in the same class
    expect_error(
        {
            obj <- expand_idf_dots_name(idd_env, idf_env, Floor = "floor")
            rename_idf_object(idd_env, idf_env, obj)
        },
        class = "eplusr_error_conflict_name"
    )

    expect_type(type = "list",
        {
            obj <- expand_idf_dots_name(idd_env, idf_env, r13 = "R13WALL", flr = "FLOOR", roof = "ROOF31", r31 = "R31LAYER")
            l <- rename_idf_object(idd_env, idf_env, obj)
        }
    )
    expect_s3_class(get_idf_object(idd_env, l, object = c("r13", "flr", "roof", "r31")), "data.table")
    expect_equal(get_idf_value(idd_env, l, object = c("r13", "flr", "roof", "r31"), field = rep(1, 4))$value_chr,
        c("r13", "flr", "roof", "r31"))
    expect_equal(nrow(data.table::fsetdiff(l$reference, idf_env$reference)), 0)
    expect_equal(
        {
            id <- get_idf_value(idd_env, l, object = c("r13", "flr", "roof", "r31"), field = rep(1, 4))$value_id
            id <- l$reference[J(id), on = "src_value_id", value_id]
            idf_env$value[J(id), on = "value_id", value_chr]
        },
        c(rep("r13", 4), "flr", "roof", "r31")
    )
    expect_equal(l$modified, c(15:17, 13L, 21:26))
})
# }}}

# REMOVE {{{
test_that("Remove", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    # REMOVE FIELDS
    # can work if no trailing empty fields are found
    expect_equal(nrow(remove_empty_fields(idd_env, idf_env, get_idf_value(idd_env, idf_env, "SimulationControl"))), 7L)
    # can work for non-extensible fields
    val <- get_idf_value(idd_env, idf_env, "Material")[field_index > 7L,
        `:=`(value_chr = NA_character_, value_num = NA_real_)]
    expect_equal(nrow(remove_empty_fields(idd_env, idf_env, val)), 7L)
    # can work for extensible fields
    val <- get_idf_value(idd_env, idf_env, object = "Zn001:Wall001", field = 24, complete = TRUE)
    ## (a) can skip if extensible group is incomplete
    expect_equal(nrow(remove_empty_fields(idd_env, idf_env, val[field_index <= 24L])), 24L)
    ## (b) can remove if all extensible fields in a extensible group are empty
    expect_equal(nrow(remove_empty_fields(idd_env, idf_env, val)), 23L)
    ## (c) can skip if not all extensible fields in a group are empty
    expect_equal(nrow(remove_empty_fields(idd_env, idf_env, val[field_index == 24L, value_chr := "1"])), 26L)

    # REMOVE OBJECTS
    l <- list()
    l1 <- expand_idf_dots_value(idd_env, idf_env, "Site:WeatherStation" = list())
    expect_type(rev <- remove_duplicated_objects(idd_env, idf_env, l1$object, l1$value), "list")
    expect_equal(l1$object, rev$object)
    expect_equal(l1$value, rev$value)
    l2 <- dup_idf_object(idd_env, idf_env, get_idf_object(idd_env, idf_env, object = rep("Zn001:Wall001", 2L)))
    l$object <- rbindlist(list(
        l1$object,
        get_idf_object(idd_env, l2, object = next_ids(idf_env$object, 2L))[
            ,
            `:=`(object_name = stri_sub(object_name, to = -3),
                 object_name_lower = stri_sub(object_name_lower, to = -3))]
    ))
    l$value <- rbindlist(list(
        l1$value,
        get_idf_value(idd_env, l2, object = next_ids(idf_env$object, 2L))[
            ,
            `:=`(object_name = stri_sub(object_name, to = -3))][
            field_index == 1L, value_chr := stri_sub(value_chr, to = -3)]
    ))
    expect_message(with_verbose(rev <- remove_duplicated_objects(idd_env, idf_env, l$object, l$value)), "removed")
    expect_equal(rev$object$class_name, "Site:WeatherStation")
    expect_equal(nrow(rev$value), 4L)
})
# }}}

# IDF EDITOR {{{
test_that("Parsing IDF EDITOR Copy Contents", {
    skip_on_cran()
    skip_if_not(is_windows())

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()
    cls_id <- function() get_idd_class(idd_env, class_name)$class_id
    fld_id <- function(ind) get_idd_field(idd_env, class_name, ind)$field_id

    text <- "IDF,BuildingSurface:Detailed,Surface,Wall,R13WALL,ZONE ONE,,Outdoors,,SunExposed,WindExposed,0.5000000,4,0,0,4.572000,0,0,0,15.24000,0,0,15.24000,0,4.572000,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,;"
    writeClipboard(text)
    expect_type(l <- read_idfeditor_copy(idd_env, idf_env), "list")
    class_name <- "BuildingSurface:Detailed"
    expect_equal(l$object,
        data.table(rleid = 1L, class_id = cls_id(), class_name = "BuildingSurface:Detailed",
            object_id = 1L, object_name = "Surface", object_name_lower = "surface",
            comment = list(NULL)
        )
    )
    expect_equal(l$value,
        data.table(
            rleid = 1L, class_id = cls_id(), class_name = "BuildingSurface:Detailed",
            object_id = 1L, object_name = "Surface", field_id = fld_id(1:23),
            field_index = 1:23,
            field_name = c("Name", "Surface Type", "Construction Name", "Zone Name",
                "Space Name", "Outside Boundary Condition", "Outside Boundary Condition Object",
                "Sun Exposure", "Wind Exposure", "View Factor to Ground", "Number of Vertices",
                "Vertex 1 X-coordinate", "Vertex 1 Y-coordinate", "Vertex 1 Z-coordinate",
                "Vertex 2 X-coordinate", "Vertex 2 Y-coordinate", "Vertex 2 Z-coordinate",
                "Vertex 3 X-coordinate", "Vertex 3 Y-coordinate", "Vertex 3 Z-coordinate",
                "Vertex 4 X-coordinate", "Vertex 4 Y-coordinate", "Vertex 4 Z-coordinate"),
            value_id = 1:23,
            value_chr = c("Surface", "Wall", "R13WALL", "ZONE ONE", NA, "Outdoors",
                NA, "SunExposed", "WindExposed", "0.5", "4", "0", "0", "4.572",
                "0", "0", "0", "15.24", "0", "0", "15.24", "0", "4.572"),
            value_num = c(NA, NA, NA, NA, NA, NA, NA, NA, NA, 0.5, 4, 0, 0, 4.572,
                0, 0, 0, 15.24, 0, 0, 15.24, 0, 4.572)
        )
    )
    expect_equal(l$reference, idf_env$reference[0L])
})
# }}}

# TO_TABLE {{{
test_that("to_table", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    expect_equal(get_idf_table(idd_env, idf_env, "Material"),
        data.table(id = 14L, name = "C5 - 4 IN HW CONCRETE", class = "Material",
            index = 1:9,
            field = c(
                "Name", "Roughness", "Thickness", "Conductivity", "Density",
                "Specific Heat", "Thermal Absorptance", "Solar Absorptance",
                "Visible Absorptance"
            ),
            value = c(
                "C5 - 4 IN HW CONCRETE", "MediumRough", "0.1014984", "1.729577",
                "2242.585", "836.8", "0.9", "0.65", "0.65"
            )
        )
    )
    expect_equal(get_idf_table(idd_env, idf_env, "Material", string_value = FALSE),
        data.table(id = 14L, name = "C5 - 4 IN HW CONCRETE", class = "Material",
            index = 1:9,
            field = c(
                "Name", "Roughness", "Thickness", "Conductivity", "Density",
                "Specific Heat", "Thermal Absorptance", "Solar Absorptance",
                "Visible Absorptance"
            ),
            value = list(
                "C5 - 4 IN HW CONCRETE", "MediumRough", 0.1014984, 1.729577,
                2242.585, 836.8, 0.9, 0.65, 0.65
            )
        ), tolerance = 1e-5
    )
    expect_equal(get_idf_table(idd_env, idf_env, "Material", string_value = FALSE, unit = TRUE),
        data.table(id = 14L, name = "C5 - 4 IN HW CONCRETE", class = "Material",
            index = 1:9,
            field = c(
                "Name", "Roughness", "Thickness", "Conductivity", "Density",
                "Specific Heat", "Thermal Absorptance", "Solar Absorptance",
                "Visible Absorptance"
            ),
            value = list(
                "C5 - 4 IN HW CONCRETE", "MediumRough",
                units::set_units(0.1014984, "m"),
                units::set_units(1.729577, "W/m/K"),
                units::set_units(2242.585, "kg/m^3"),
                units::set_units(836.8, "J/kg/K"),
                0.9, 0.65, 0.65
            )
        ), tolerance = 1e-5
    )
    expect_equal(get_idf_table(idd_env, idf_env, "Material", string_value = FALSE, unit = TRUE, wide = TRUE),
        data.table(id = 14L, name = "C5 - 4 IN HW CONCRETE", class = "Material",
            "Name" = "C5 - 4 IN HW CONCRETE",
            "Roughness" = "MediumRough",
            "Thickness" = units::set_units(0.1014984, "m"),
            "Conductivity" = units::set_units(1.729577, "W/m/K"),
            "Density" = units::set_units(2242.585, "kg/m^3"),
            "Specific Heat" = units::set_units(836.8, "J/kg/K"),
            "Thermal Absorptance" = 0.9,
            "Solar Absorptance" = 0.65,
            "Visible Absorptance" = 0.65
        ), tolerance = 1e-5
    )
    expect_equal(get_idf_table(idd_env, idf_env, "Material", string_value = FALSE, unit = TRUE, wide = TRUE, group_ext = "group"),
        data.table(id = 14L, name = "C5 - 4 IN HW CONCRETE", class = "Material",
            "Name" = "C5 - 4 IN HW CONCRETE",
            "Roughness" = "MediumRough",
            "Thickness" = units::set_units(0.1014984, "m"),
            "Conductivity" = units::set_units(1.729577, "W/m/K"),
            "Density" = units::set_units(2242.585, "kg/m^3"),
            "Specific Heat" = units::set_units(836.8, "J/kg/K"),
            "Thermal Absorptance" = 0.9,
            "Solar Absorptance" = 0.65,
            "Visible Absorptance" = 0.65
        ), tolerance = 1e-5
    )

    expect_error(get_idf_table(idd_env, idf_env, wide = TRUE), class = "eplusr_error")
    expect_error(get_idf_table(idd_env, idf_env, idf_env$object[, unique(class_id)][1:4], wide = TRUE), class = "eplusr_error")
    expect_equal(get_idf_table(idd_env, idf_env, 1, string_value = FALSE)$value, list(stri_sub(LATEST_EPLUS_VER, to = -3L)))

    expect_s3_class(val <- get_idf_table(idd_env, idf_env, object = get_idf_object(idd_env, idf_env, "BuildingSurface:Detailed")$object_id[1:2],
            string_value = FALSE, wide = TRUE, group_ext = "group"),
        "data.table"
    )
    expect_equal(names(val)[15:ncol(val)], sprintf("Vrtx%sX-crd|Vrtx%sY-crd|Vrtx%sZ-crd", 1:4, 1:4, 1:4))
    expect_equal(val[["Vrtx3X-crd|Vrtx3Y-crd|Vrtx3Z-crd"]], list(list(15.24, 0., 0.), list(15.24, 15.24, 0.)))

    expect_s3_class(val <- get_idf_table(idd_env, idf_env, object = get_idf_object(idd_env, idf_env, "BuildingSurface:Detailed")$object_id[1:2],
            string_value = FALSE, wide = TRUE, group_ext = "index"),
        "data.table"
    )
    expect_equal(names(val)[15:ncol(val)], sprintf("Vertex %s-coordinate", c("X", "Y", "Z")))
    expect_equal(val[["Vertex X-coordinate"]], list(c(0., 0., 15.24, 15.24), c(15.24, 15.24, 15.24, 15.24)))

    # can init object value table
    expect_s3_class(val <- get_idf_table(idd_env, idf_env, "Material", init = TRUE, all = TRUE), "data.table")
    expect_equal(nrow(val), 12)
    expect_equal(val$value, c(rep(NA, 6), ".9", ".7", ".7", rep(NA, 3)))
})
# }}}

# DT_TO_LOAD {{{
test_that("dt_to_load", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    dt_long <- get_idf_table(idd_env, idf_env, "Material")
    dt_wide <- get_idf_table(idd_env, idf_env, "Material", wide = TRUE)
    expect_equal(dt_to_load(dt_wide), dt_long)

    dt_long <- get_idf_table(idd_env, idf_env, "Material", string_value = FALSE)
    dt_wide <- get_idf_table(idd_env, idf_env, "Material", string_value = FALSE, wide = TRUE)
    expect_equal(dt_to_load(dt_wide, FALSE), dt_long)
})
# }}}

# TO_STRING {{{
test_that("to_string", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    expect_equal(length(get_idf_string(idd_env, idf_env)), 820)
    expect_equal(length(get_idf_string(idd_env, idf_env, comment = FALSE)), 727)

    expect_equal(length(get_idf_string(idd_env, idf_env, idf_env$object[0, list(object_id, object_order = integer())], format = "new_top")), 736)
    expect_equal(length(get_idf_string(idd_env, idf_env, idf_env$object[0, list(object_id, object_order = integer())], format = "new_top", comment = FALSE)), 643)

    expect_equal(length(get_idf_string(idd_env, idf_env, class = "Version")), 97)
    expect_equal(length(get_idf_string(idd_env, idf_env, class = "Version", comment = FALSE)), 12)
    expect_equal(length(get_idf_string(idd_env, idf_env, class = "Version", comment = FALSE, header = FALSE)), 5)
    expect_equal(length(get_idf_string(idd_env, idf_env, class = "Material", header = FALSE, in_ip = TRUE)), 13L)
    expect_equal(length(get_idf_string(idd_env, idf_env, idf_env$object[0, list(object_id, object_order = integer())], class = "Material", header = FALSE, format = "new_top")), 11)
})
# }}}

# SAVE {{{
test_that("Save", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    expect_error(class = "eplusr_error_idf_save_ext",
        save_idf(idd_env, idf_env, idf_env$object[, list(object_id, object_order = 0)],
            tempfile(fileext = ".txt")
        )
    )
    f <- tempfile(fileext = ".idf")
    expect_silent(
        save_idf(idd_env, idf_env, idf_env$object[, list(object_id, object_order = 0)],
            f, format = "sorted"
        )
    )
    expect_error(class = "eplusr_error_idf_save_exist",
        save_idf(idd_env, idf_env, idf_env$object[, list(object_id, object_order = 0)],
            f, format = "sorted"
        )
    )
    expect_message(
        with_verbose(save_idf(idd_env, idf_env,
            idf_env$object[, list(object_id, object_order = 0)],
            f, format = "sorted", overwrite = TRUE
        )),
        "Replace the existing"
    )
    expect_silent(
        save_idf(idd_env, idf_env, idf_env$object[, list(object_id, object_order = 0)],
            file.path(tempdir(), basename(tempfile()), basename(tempfile(fileext = ".idf"))), format = "new_top"
        )
    )
    expect_silent(
        save_idf(idd_env, idf_env, idf_env$object[, list(object_id, object_order = 0)],
            tempfile(fileext = ".idf"), format = "new_top"
        )
    )
    expect_silent(
        save_idf(idd_env, idf_env, idf_env$object[, list(object_id, object_order = 0)],
            tempfile(fileext = ".idf"), format = "new_bot"
        )
    )
})
# }}}

# RESOLVE_EXTERNAL {{{
test_that("resolve external link", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()
    cls_id <- function() get_idd_class(idd_env, class_name)$class_id
    fld_id <- function(ind) get_idd_field(idd_env, class_name, ind)$field_id

    class_name <- "Schedule:File"

    expect_false(resolve_idf_external_link(idd_env, idf_env))

    # add a Schedule:File object
    f <- tempfile(fileext = ".csv")
    l <- expand_idf_dots_value(idd_env, idf_env, `Schedule:File` = list("sch_file", NULL, f, 1, 0))
    l <- add_idf_object(idd_env, idf_env, l$object, l$value)

    # can give warnings if links are broken
    dir <- tempfile()
    dir.create(dir, FALSE)
    path <- file.path(dir, "test.idf")
    empty_idf(LATEST_EPLUS_VER)$save(path)
    expect_warning(flg <- resolve_idf_external_link(idd_env, l, path, tempfile(fileext = ".idf")), "Broken")
    expect_false(flg)

    # can keep the original link if copy is not required
    writeLines(",\n", f)
    expect_type(resolve_idf_external_link(idd_env, l, tempfile(fileext = ".idf"), path, copy = FALSE), "logical")

    expect_equal(l$value[field_id == fld_id(3), normalizePath(value_chr)], normalizePath(f))

    expect_true(resolve_idf_external_link(idd_env, l, tempfile(fileext = ".idf"), path, copy = TRUE))
    expect_true(file.exists(file.path(dir, basename(f))))
    expect_equal(l$value[field_id == fld_id(3), value_chr], basename(f))

    unlink(file.path(dir, basename(f)), force = TRUE)
})
# }}}

# UTILITIES {{{
test_that("utilities", {
    skip_on_cran()

    # read idf
    idf_env <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idd_env <- get_priv_env(use_idd(LATEST_EPLUS_VER))$idd_env()

    l <- expand_idf_dots_value(idd_env, idf_env, Building := list())
    obj <- l$object
    val <- l$value
    obj[1, object_id := 1L]
    val[3:4, value_id := 1:2]

    expect_equal(assign_new_id(idf_env, obj, "object", keep = TRUE)$object_id, 1L)
    expect_equal(assign_new_id(idf_env, obj, "object", keep = FALSE)$object_id, next_ids(idf_env$object, 1L))

    expect_equal(assign_new_id(idf_env, val, "value", keep = TRUE)$value_id, c(next_ids(idf_env$value, 2L), 1:2, next_ids(idf_env$value, 6L)[3:6]))
    expect_equal(assign_new_id(idf_env, val, "value", keep = FALSE)$value_id, next_ids(idf_env$value, 8L))

    expect_s3_class(class = "data.table",
        def <- with_option(
            list(view_in_ip = TRUE),
            assign_idf_value_default(idd_env, idf_env,
                l$value[, `:=`(value_chr = NA_character_, value_num = NA_real_)]
            )
        )
    )
    expect_true(all(!is.na(def$value_chr)))
    expect_equal(sum(!is.na(def$value_num)), 5)

    id_ref <- get_idf_value(idd_env, idf_env, "Construction", field = 2)$value_id
    idf_env$value[J(id_ref), on = "value_id", value_chr := tolower(value_chr)]
    id_choice <- get_idf_value(idd_env, idf_env, "Material", field = "Roughness")$value_id
    idf_env$value[J(id_choice), on = "value_id", value_chr := tolower(value_chr)]

    val <- get_idf_value(idd_env, idf_env, "Construction", field = 2, property = "type_enum")
    expect_equal(standardize_idf_value(idd_env, idf_env, val)$value_chr, c("R13LAYER", "C5 - 4 IN HW CONCRETE", "R31LAYER"))

    val <- get_idf_value(idd_env, idf_env, "Material", field = 2)
    expect_equal(standardize_idf_value(idd_env, idf_env, val, type = "choice")$value_chr, "MediumRough")
})
# }}}

# READ-ONLY INVARIANTS & PARITY (Tickets 03 & 05) {{{
test_that("get_idf_object, get_idf_value, get_idf_table, and multi_scope are strictly read-only", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idd_env <- get_priv_env(idf)$idd_env()
    idf_env <- get_priv_env(idf)$idf_env()

    reset_idx <- function() {
        data.table::setattr(idf_env$object, "index", NULL)
        data.table::setattr(idf_env$value, "index", NULL)
        data.table::setattr(idf_env$reference, "index", NULL)
    }
    orig_obj_nms <- copy(names(idf_env$object))
    orig_val_nms <- copy(names(idf_env$value))
    orig_ref_nms <- copy(names(idf_env$reference))

    assert_read_only <- function() {
        expect_identical(names(idf_env$object), orig_obj_nms)
        expect_identical(names(idf_env$value), orig_val_nms)
        expect_identical(names(idf_env$reference), orig_ref_nms)
        expect_null(attr(idf_env$object, "index", exact = TRUE))
        expect_null(attr(idf_env$value, "index", exact = TRUE))
        expect_null(attr(idf_env$reference, "index", exact = TRUE))
    }

    reset_idx()

    # get_idf_object: all 4 branches + error paths
    expect_equal(nrow(get_idf_object(idd_env, idf_env)), nrow(idf_env$object))
    expect_equal(get_idf_object(idd_env, idf_env, class = c("Material", "Material"))$rleid,
        rep(1:2, each = nrow(get_idf_object(idd_env, idf_env, class = "Material"))))
    expect_equal(get_idf_object(idd_env, idf_env, object = c(15L, 12L, 15L))$object_id, c(15L, 12L, 15L))
    expect_equal(get_idf_object(idd_env, idf_env, object = "r13layer", ignore_case = TRUE)$object_id, 12L)
    expect_equal(get_idf_object(idd_env, idf_env, class = "Material:NoMass", object = "R13LAYER")$object_id, 12L)
    expect_equal(get_idf_object(idd_env, idf_env, class = "Material:NoMass", object = 12L)$object_id, 12L)
    expect_error(get_idf_object(idd_env, idf_env, class = "Material:NoMass", object = "NONEXISTENT"),
        class = "eplusr_error_invalid_object_name")
    expect_error(get_idf_object(idd_env, idf_env, class = "Material:NoMass", object = 99999L),
        class = "eplusr_error_invalid_object_id")
    expect_error(get_idf_object(idd_env, idf_env, class = "Branch"),
        class = "eplusr_error_invalid_class_name")
    assert_read_only()

    # get_idf_object_multi_scope (including invalid group error path!)
    ms <- get_idf_object_multi_scope(idd_env, idf_env, object = 12L, class = "Construction", group = "Thermal Zones and Surfaces")
    expect_true(nrow(ms) > 0L)
    expect_error(get_idf_object_multi_scope(idd_env, idf_env, group = "NoSuchGroup"),
        class = "eplusr_error_invalid_group_name")
    expect_true(length(get_idf_object_num(idd_env, idf_env, c("Material", "Construction", "Branch"))) == 3L)
    assert_read_only()

    # get_idf_value across all modes + unsorted value parity
    v_full <- get_idf_value(idd_env, idf_env)
    v_cls <- get_idf_value(idd_env, idf_env, class = "Material")
    v_align <- get_idf_value(idd_env, idf_env, class = "Construction", align = TRUE)
    v_comp <- get_idf_value(idd_env, idf_env, class = "Construction", complete = TRUE)
    v_all <- get_idf_value(idd_env, idf_env, class = "Material", all = TRUE)
    v_fld <- get_idf_value(idd_env, idf_env, class = "Material", field = c("Name", "Thickness"))
    v_fld_a <- get_idf_value(idd_env, idf_env, class = "Construction", field = c(1L, 4L), align = TRUE)
    v_fld_c <- get_idf_value(idd_env, idf_env, class = "Construction", field = c(2L, 3L), complete = TRUE)
    assert_read_only()

    # Unsorted value table parity
    idf_unsorted <- idf$clone(deep = TRUE)
    u_env <- get_priv_env(idf_unsorted)$idf_env()
    u_env$value <- u_env$value[rev(seq_len(nrow(u_env$value)))]
    data.table::setattr(u_env$value, "index", NULL)
    expect_equal(get_idf_value(idd_env, u_env, class = "Construction", align = TRUE), v_align)
    expect_equal(get_idf_value(idd_env, u_env, class = "Construction", complete = TRUE), v_comp)
    expect_equal(get_idf_value(idd_env, u_env, class = "Material", all = TRUE), v_all)
    expect_equal(get_idf_value(idd_env, u_env, class = "Material", field = c("Name", "Thickness")), v_fld)
    expect_equal(get_idf_value(idd_env, u_env, class = "Construction", field = c(1L, 4L), align = TRUE), v_fld_a)
    expect_null(attr(u_env$value, "index", exact = TRUE))

    # get_idf_table (filtered & full, string_value = TRUE/FALSE, wide, all, group_ext)
    expect_true(nrow(get_idf_table(idd_env, idf_env, class = "Material")) > 0L)
    expect_true(nrow(get_idf_table(idd_env, idf_env, object = 12:15, string_value = FALSE, unit = TRUE)) > 0L)
    expect_true(nrow(get_idf_table(idd_env, idf_env, class = "Material", wide = TRUE)) > 0L)
    expect_true(nrow(get_idf_table(idd_env, idf_env, class = "BuildingSurface:Detailed", group_ext = "group")) > 0L)
    expect_true(nrow(get_idf_table(idd_env, idf_env, class = "BuildingSurface:Detailed", group_ext = "index")) > 0L)
    expect_true(length(get_idf_string(idd_env, idf_env, class = "Material")) > 0L)
    expect_s3_class(get_idf_external_deps(idd_env, idf_env), "data.table")
    assert_read_only()

    # remove_duplicated_objects read-only & parity
    dup_obj <- get_idf_object(idd_env, idf_env, class = "Material")[1L]
    dup_val <- get_idf_value(idd_env, idf_env, object = dup_obj$object_id)
    set(dup_obj, NULL, "object_id", 10000L)
    set(dup_val, NULL, "object_id", 10000L)
    dedup <- remove_duplicated_objects(idd_env, idf_env, dup_obj, dup_val)
    expect_identical(nrow(dedup$object), 0L)
    expect_identical(nrow(dedup$value), 0L)
    assert_read_only()
})

test_that("get_idf_relation, get_idf_node_relation, and add_idf_relation_format_cols are read-only with exact parity", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf"))
    idd_env <- get_priv_env(idf)$idd_env()
    idf_env <- get_priv_env(idf)$idf_env()

    data.table::setattr(idf_env$object, "index", NULL)
    data.table::setattr(idf_env$value, "index", NULL)
    data.table::setattr(idf_env$reference, "index", NULL)
    orig_obj_nms <- copy(names(idf_env$object))
    orig_val_nms <- copy(names(idf_env$value))
    orig_ref_nms <- copy(names(idf_env$reference))

    assert_read_only <- function() {
        expect_identical(names(idf_env$object), orig_obj_nms)
        expect_identical(names(idf_env$value), orig_val_nms)
        expect_identical(names(idf_env$reference), orig_ref_nms)
        expect_null(attr(idf_env$object, "index", exact = TRUE))
        expect_null(attr(idf_env$value, "index", exact = TRUE))
        expect_null(attr(idf_env$reference, "index", exact = TRUE))
    }

    # Test class_ref = "both", "none", "all" and multi-hop depth > 0
    br_id <- get_idf_object(idd_env, idf_env, class = "Branch")$object_id[[1L]]
    rel_both <- get_idf_relation(idd_env, idf_env, object_id = br_id, direction = "ref_to",
        depth = 1L, name = TRUE, class_ref = "both")
    rel_none <- get_idf_relation(idd_env, idf_env, object_id = br_id, direction = "ref_to",
        depth = 1L, name = TRUE, class_ref = "none")
    rel_all <- get_idf_relation(idd_env, idf_env, object_id = br_id, direction = "ref_to",
        depth = 1L, name = TRUE, class_ref = "all")

    expect_s3_class(rel_both, "IdfRelationTo")
    expect_identical(names(rel_both), c(
        "class_id", "class_name",
        "object_id", "object_name",
        "field_id", "field_index", "field_name",
        "value_id", "value_chr", "value_num", "type_enum",
        "src_class_id", "src_class_name",
        "src_object_id", "src_object_name",
        "src_field_id", "src_field_index", "src_field_name",
        "src_value_id", "src_value_chr", "src_value_num", "src_type_enum",
        "src_enum", "dep"
    ))
    expect_true(nrow(rel_none) <= nrow(rel_both))
    expect_true(nrow(rel_both) <= nrow(rel_all))
    expect_false(any(rel_none$src_enum == IDDFIELD_SOURCE$class))
    assert_read_only()

    # keep_all = TRUE with unmatched NA rows formatted cleanly via batched add_idf_relation_format_cols
    rel_keep <- get_idf_relation(idd_env, idf_env, object_id = br_id, direction = "ref_to",
        keep_all = TRUE, name = TRUE)
    expect_true(any(is.na(rel_keep$src_object_id)))
    expect_true(all(!is.na(rel_keep$class_name)))
    expect_true(all(!is.na(rel_keep$field_name)))
    expect_true(all(is.na(rel_keep$src_class_name[is.na(rel_keep$src_object_id)])))
    expect_true(all(is.na(rel_keep$src_field_name[is.na(rel_keep$src_value_id)])))

    # ref_by + class filter + depth = NULL
    rel_by <- get_idf_relation(idd_env, idf_env, object_id = br_id, direction = "ref_by",
        depth = NULL, name = TRUE, keep_all = TRUE)
    expect_s3_class(rel_by, "IdfRelationBy")
    assert_read_only()

    # Node relations (depth = 0, depth = 1, keep_all, name = TRUE)
    nl_id <- get_idf_object(idd_env, idf_env, class = "NodeList")$object_id[[1L]]
    nrel <- get_idf_node_relation(idd_env, idf_env, object_id = nl_id, depth = 1L, name = TRUE, keep_all = TRUE)
    expect_s3_class(nrel, "IdfRelationNode")
    expect_identical(names(nrel), names(rel_both))
    assert_read_only()

    # Non-sequential value_id fallback in add_idf_relation_format_cols()
    idf_gap <- idf$clone(deep = TRUE)
    without_checking(idf_gap$del(idf_gap$object_id("Timestep")[[1L]]))
    gap_env <- get_priv_env(idf_gap)$idf_env()
    data.table::setattr(gap_env$object, "index", NULL)
    data.table::setattr(gap_env$value, "index", NULL)
    data.table::setattr(gap_env$reference, "index", NULL)
    rel_gap <- get_idf_relation(idd_env, gap_env, object_id = br_id, direction = "ref_to",
        depth = 1L, name = TRUE, class_ref = "both")
    expect_equal(rel_gap, rel_both)
    expect_null(attr(gap_env$object, "index", exact = TRUE))
    expect_null(attr(gap_env$value, "index", exact = TRUE))
    expect_null(attr(gap_env$reference, "index", exact = TRUE))

    # get_idf_object() preserves explicitly requested property = "group_id" when both class & object are given
    mat_id <- get_idf_object(idd_env, idf_env, class = "Material")$object_id[[1L]]
    obj_grp <- get_idf_object(idd_env, idf_env, class = "Material", object = mat_id, property = c("group_id", "min_fields"))
    expect_true(all(c("group_id", "min_fields") %chin% names(obj_grp)))
    expect_equal(obj_grp$group_id, idd_env$class$group_id[idd_env$class$class_name == "Material"])
    obj_nogrp <- get_idf_object(idd_env, idf_env, class = "Material", object = mat_id, property = "min_fields")
    expect_false("group_id" %chin% names(obj_nogrp))
    assert_read_only()
})

test_that("dirty_idx tracking, incremental reference updates, and in-place commits are exact", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idd_env <- get_priv_env(idf)$idd_env()
    idf_env <- get_priv_env(idf)$idf_env()

    # 1. expand_idf_dots_value(.type = "object") marks only edited & newly added slots dirty
    l_obj <- expand_idf_dots_value(idd_env, idf_env,
        `C5 - 4 IN HW CONCRETE` = list(Thickness = 0.25),
        .type = "object", .complete = TRUE, .all = FALSE
    )
    d_obj <- attr(l_obj$value, "dirty_idx", exact = TRUE)
    expect_identical(l_obj$value$field_index[d_obj], 3L)

    # New trailing fields beyond existing object values (value_id < 0L) are also marked dirty
    l_ext <- expand_idf_dots_value(idd_env, idf_env,
        R13WALL = list(layer_4 = "R31LAYER"),
        .type = "object", .complete = TRUE, .all = FALSE
    )
    d_ext <- attr(l_ext$value, "dirty_idx", exact = TRUE)
    expect_identical(l_ext$value$field_index[d_ext], c(3L, 4L, 5L))
    expect_false(any(c(1L, 2L) %in% l_ext$value$field_index[d_ext]))

    # Class-ref broadcast marks only targeted fields across all class objects
    l_cls_ref <- expand_idf_dots_value(idd_env, idf_env,
        Material_NoMass := list(thermal_absorptance = 0.85),
        .type = "object", .complete = TRUE, .all = FALSE
    )
    d_cls_ref <- attr(l_cls_ref$value, "dirty_idx", exact = TRUE)
    expect_identical(unique(l_cls_ref$value$field_index[d_cls_ref]), 4L)
    expect_identical(length(d_cls_ref), 2L)

    # .type = "class" does not attach dirty_idx
    l_add <- expand_idf_dots_value(idd_env, idf_env, Material = list("NewMat", "Rough", 0.1, 0.2, 500, 1000))
    expect_null(attr(l_add$value, "dirty_idx", exact = TRUE))

    # 2. expand_idf_dots_literal(.exact = TRUE) marks only input rows dirty
    dt_lit <- data.table::data.table(id = 14L, class = "Material", index = 3L, value = 0.25)
    l_lit <- expand_idf_dots_literal(idd_env, idf_env, dt_lit, .exact = TRUE)
    d_lit <- attr(l_lit$value, "dirty_idx", exact = TRUE)
    expect_identical(l_lit$value$field_index[d_lit], 3L)

    # .exact = FALSE does not attach dirty_idx
    l_lit_add <- expand_idf_dots_literal(idd_env, idf_env,
        data.table::data.table(class = "Material", index = 1:6, value = c("M1", "Rough", "0.1", "0.2", "500", "1000")),
        .exact = FALSE
    )
    expect_null(attr(l_lit_add$value, "dirty_idx", exact = TRUE))

    # 3. expand_idf_regex(replacement != NULL) marks only matched rows dirty
    l_rx <- expand_idf_regex(idd_env, idf_env, "zn", "Zone", ignore.case = TRUE)
    expect_identical(attr(l_rx$value, "dirty_idx", exact = TRUE), which(l_rx$value$matched))

    # 4. Numeric $set() on referenced Material keeps reference table untouched and skips reverse-ref scan
    idf_num <- idf$clone(deep = TRUE)
    num_env <- get_priv_env(idf_num)$idf_env()
    invalidate_idf_cache(num_env)
    ref_addr0 <- data.table::address(num_env$reference)
    l_num <- expand_idf_dots_value(idd_env, num_env,
        `C5 - 4 IN HW CONCRETE` = list(Thickness = 0.22),
        .type = "object", .complete = TRUE, .all = FALSE
    )
    res_num <- set_idf_object(idd_env, num_env, l_num$object, l_num$value)
    expect_identical(res_num$modified, 14L)
    expect_identical(data.table::address(res_num$reference), ref_addr0)
    expect_null(num_env$.idf_cache$ref_by_src_oid)

    # 5. True Name rename via $set() cascades to referencing Construction and includes referrer in modified
    idf_ren <- idf$clone(deep = TRUE)
    ren_env <- get_priv_env(idf_ren)$idf_env()
    l_ren <- expand_idf_dots_value(idd_env, ren_env,
        `C5 - 4 IN HW CONCRETE` = list(Name = "CONC_NEW"),
        .type = "object", .complete = TRUE, .all = FALSE
    )
    res_ren <- set_idf_object(idd_env, ren_env, l_ren$object, l_ren$value)
    idf_state_commit(ren_env, object = res_ren$object, value = res_ren$value, reference = res_ren$reference)
    expect_setequal(res_ren$modified, c(14L, 16L))
    expect_identical(idf_ren$object(16L)$value(2L)[[1L]], "CONC_NEW")

    # Case-only Name rename also cascades
    idf_ren$set(CONC_NEW = list(Name = "Conc_New"))
    expect_identical(idf_ren$object(16L)$value(2L)[[1L]], "Conc_New")

    # 6. Changing object_list field updates reference (both normal & validate_level = "none"),
    # and setting object_list field to NULL drops its reference
    idf_ol <- idf$clone(deep = TRUE)
    ol_env <- get_priv_env(idf_ol)$idf_env()
    idf_ol$set(FLOOR = list(outside_layer = "R31LAYER"))
    expect_identical(
        ol_env$reference[object_id == 16L, src_object_id],
        13L
    )
    without_checking(idf_ol$set(FLOOR = list(outside_layer = "R13LAYER")))
    expect_identical(
        ol_env$reference[object_id == 16L, src_object_id],
        12L
    )
    without_checking(idf_ol$set(FLOOR = list(outside_layer = NULL), .default = FALSE))
    expect_equal(nrow(ol_env$reference[object_id == 16L]), 0L)

    # Setting a numeric field to NULL does not drop unrelated references
    idf_na <- idf$clone(deep = TRUE)
    na_env <- get_priv_env(idf_na)$idf_env()
    n_ref0 <- nrow(na_env$reference)
    without_checking(idf_na$set(`C5 - 4 IN HW CONCRETE` = list(Thickness = NULL), .default = FALSE))
    expect_identical(nrow(na_env$reference), n_ref0)

    # 7. Unmanaged bare list/env set_idf_object() remains pure copy-on-return
    bare <- parse_idf_file(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER)
    bare_chr_before <- data.table::copy(bare$value$value_chr)
    l_bare <- expand_idf_dots_value(idd_env, bare,
        `C5 - 4 IN HW CONCRETE` = list(Thickness = 0.33),
        .type = "object", .complete = TRUE, .all = FALSE
    )
    res_bare <- set_idf_object(idd_env, bare, l_bare$object, l_bare$value)
    expect_identical(bare$value$value_chr, bare_chr_before)
    expect_identical(res_bare$value[object_id == 14L & field_id == l_bare$value$field_id[[3L]], value_num], 0.33)
})

test_that("50 sequential numeric $set() calls on HospitalLowEnergy.idf stay in-place with stable cache", {
    skip_on_cran()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))
    path <- path_eplus_example(LATEST_EPLUS_VER, "HospitalLowEnergy.idf")
    skip_if_not(file.exists(path))

    eplusr_option(verbose_info = FALSE)
    idf <- read_idf(path)
    mat_id <- idf$object_id("Material", simplify = TRUE)[[1L]]
    obj <- idf$object(mat_id)
    idf_env <- get_priv_env(idf)$idf_env()

    # Warm up cache & perform 1st set
    obj$set(Thickness = 0.05)
    data.table::setattr(idf_env$object, "index", NULL)
    data.table::setattr(idf_env$value, "index", NULL)
    data.table::setattr(idf_env$reference, "index", NULL)
    addr1 <- data.table::address(idf_env$value)
    ref_addr1 <- data.table::address(idf_env$reference)
    cache1 <- idf_env$.idf_cache
    gen1 <- idf_state_get(idf_env)$generation

    for (i in seq_len(50L)) {
        obj$set(Thickness = 0.05 + i * 0.001)
    }

    expect_identical(data.table::address(idf_env$value), addr1)
    expect_identical(data.table::address(idf_env$reference), ref_addr1)
    expect_identical(idf_env$.idf_cache, cache1)
    expect_identical(idf_state_get(idf_env)$generation, gen1 + 50L)
    expect_equal(obj$Thickness, 0.10)
    expect_null(attr(idf_env$object, "index", exact = TRUE))
    expect_null(attr(idf_env$value, "index", exact = TRUE))
    expect_null(attr(idf_env$reference, "index", exact = TRUE))
})

test_that("batched drop_idf_fields() and internal with_idf_batch() preserve atomicity and CoW rollback", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    # 1. Batched drop_idf_fields() across multiple Construction & BuildingSurface:Detailed objects
    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idf$set(
        R13WALL = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER"),
        FLOOR = list(layer_2 = "R13LAYER", layer_3 = "R31LAYER")
    )
    surfs <- idf$object_id("BuildingSurface:Detailed", simplify = TRUE)[1:2]
    idf$object(surfs[[1L]])$set(vertex_5_x_coordinate = 1, vertex_5_y_coordinate = 2, vertex_5_z_coordinate = 3)
    idf$object(surfs[[2L]])$set(vertex_5_x_coordinate = 4, vertex_5_y_coordinate = 5, vertex_5_z_coordinate = 6)

    # Drop numbered fields on two Construction objects in one batched call
    idf$drop(R13WALL = "Layer 2", FLOOR = "Layer 2")
    expect_equal(idf$object("R13WALL")$value(), list(Name = "R13WALL", `Outside Layer` = "R13LAYER", `Layer 2` = "R31LAYER"))
    expect_equal(idf$object("FLOOR")$value(), list(Name = "FLOOR", `Outside Layer` = "C5 - 4 IN HW CONCRETE", `Layer 2` = "R31LAYER"))
    expect_true(idf$is_valid())

    # Drop extensible vertex groups on two surfaces in one batched call (and .empty = TRUE in-place path)
    idf$drop(
        ..21 = c("Vertex 4 X-coordinate", "Vertex 4 Y-coordinate", "Vertex 4 Z-coordinate"),
        ..22 = c("Vertex 4 X-coordinate", "Vertex 4 Y-coordinate", "Vertex 4 Z-coordinate")
    )
    expect_equal(length(idf$object(surfs[[1L]])$value()), 23L)
    expect_equal(length(idf$object(surfs[[2L]])$value()), 23L)
    expect_equal(unname(unlist(idf$object(surfs[[1L]])$value()[21:23])), c(1, 2, 3))
    expect_equal(unname(unlist(idf$object(surfs[[2L]])$value()[21:23])), c(4, 5, 6))
    expect_true(idf$is_valid())

    # Error checks remain exact
    expect_error(idf$drop(R13WALL = "Name"), class = "eplusr_error_drop_non_extensible")
    expect_error(idf$drop(..21 = "Vertex 4 X-coordinate"), class = "eplusr_error_drop_incomplete_extensible")

    # 2. Internal with_idf_batch(): single generation bump, mid-batch validation freshness, and CoW rollback
    idf_b <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    b_env <- get_priv_env(idf_b)$idf_env()
    b_log <- get_priv_env(idf_b)$m_log
    mat <- idf_b$object(14L)

    # Warm caches first
    expect_true(idf_b$is_valid())
    c0 <- get_idf_cache(b_env)
    gen0 <- idf_state_get(b_env)$generation
    val_before <- data.table::copy(b_env$value)
    ord_before <- b_log$order
    uuid_before <- b_log$uuid

    # Mid-batch failure after an in-place mutation rolls back everything atomically!
    expect_error(
        with_idf_batch(b_env, b_log, {
            mat$set(Thickness = 0.42)
            expect_identical(mat$Thickness, 0.42)
            # Mid-batch whole-model validate() must not see stale cache if an invalid edit occurred
            without_checking(mat$set(Thickness = -5))
            expect_false(idf_b$is_valid())
            stop("abort batch!")
        }),
        "abort batch!"
    )
    expect_equal(b_env$value, val_before)
    expect_identical(mat$Thickness, 0.1014984)
    expect_identical(idf_state_get(b_env)$generation, gen0)
    expect_identical(b_log$order, ord_before)
    expect_identical(b_log$uuid, uuid_before)
    expect_true(idf_b$is_valid())

    # Successful multi-step batch bumps generation ONCE and releases temporary snapshot sharing
    gen_pre <- idf_state_get(b_env)$generation
    with_idf_batch(b_env, b_log, {
        mat$set(Thickness = 0.25)
        mat$set(Conductivity = 1.6)
    })
    expect_identical(idf_state_get(b_env)$generation, gen_pre + 1L)
    expect_identical(mat$Thickness, 0.25)
    expect_identical(mat$Conductivity, 1.6)
    expect_false(idf_state_get(b_env)$shared_val)

    # Subsequent $set() after batch stays in-place with constant value address
    addr_post <- data.table::address(b_env$value)
    mat$set(Thickness = 0.26)
    expect_identical(data.table::address(b_env$value), addr_post)
})
# }}}

# TICKET 06: INDEXED PUSHDOWN & DEDUP PARITY {{{
test_that("Ticket 06: node relation short-circuit, regex pushdown, wide table typing, and tuple dedup parity", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5ZoneAirCooled.idf"))
    idd_env <- get_priv_env(idf)$idd_env()
    idf_env <- get_priv_env(idf)$idf_env()

    # 1. get_idf_node_relation O(1) short-circuit for non-node classes & parity for HVAC nodes
    mat_id <- idf$object_id("Material")[[1L]][1L]
    nrel_non <- get_idf_node_relation(idd_env, idf_env, object_id = mat_id, name = TRUE)
    expect_s3_class(nrel_non, "IdfRelationNode")
    expect_identical(nrow(nrel_non), 0L)
    nrel_keep <- get_idf_node_relation(idd_env, idf_env, object_id = mat_id, name = TRUE, keep_all = TRUE)
    expect_s3_class(nrel_keep, "IdfRelationNode")
    expect_true(nrow(nrel_keep) > 0L)
    expect_true(all(is.na(nrel_keep$object_id)))
    expect_error(get_idf_node_relation(idd_env, idf_env, object_id = mat_id, class = "NoSuchClass"))

    # Node-bearing object still resolves full HVAC node graph
    br_ids <- idf$object_id("Branch")[[1L]]
    nrel_hvac <- get_idf_node_relation(idd_env, idf_env, object_id = br_ids[1L], depth = 1L, name = TRUE)
    expect_s3_class(nrel_hvac, "IdfRelationNode")
    expect_true(nrow(nrel_hvac) > 0L)
    expect_true("node_class_ids" %chin% names(idd_env$.idd_cache))

    # 2. expand_idf_regex pushdown with/without class, flags, and replacement
    rx_all <- expand_idf_regex(idd_env, idf_env, "SPACE1-1", ignore.case = FALSE)
    expect_true(nrow(rx_all$object) > 0L)
    expect_true(all(rx_all$object$object_id %in% rx_all$value$object_id))
    expect_true(all(grepl("SPACE1-1", rx_all$value$value_chr[rx_all$value$matched])))

    rx_cls <- expand_idf_regex(idd_env, idf_env, "space1-1", class = c("Zone", "BuildingSurface:Detailed"), ignore.case = TRUE)
    expect_true(all(rx_cls$object$class_name %chin% c("Zone", "BuildingSurface:Detailed")))
    expect_identical(rx_cls$object$class_name[1L], "Zone")
    expect_error(expand_idf_regex(idd_env, idf_env, "x", class = "NotAClass"))

    rx_rep <- expand_idf_regex(idd_env, idf_env, "SPACE1-1", replacement = "ROOM1-1", class = "Zone")
    expect_identical(nrow(rx_rep$object), 1L)
    expect_true(length(attr(rx_rep$value, "dirty_idx")) >= 1L)
    expect_true(any(rx_rep$value$value_chr == "ROOM1-1", na.rm = TRUE))

    rx_empty <- expand_idf_regex(idd_env, idf_env, "NEVER_MATCHES_XYZ", replacement = "Y")
    expect_identical(nrow(rx_empty$object), 0L)
    expect_identical(nrow(rx_empty$value), 0L)
    expect_identical(attr(rx_empty$value, "dirty_idx"), integer(0L))

    # 3. get_idf_table(wide = TRUE, string_value = FALSE) direct column typing parity
    tbl_mat <- get_idf_table(idd_env, idf_env, "Material", string_value = FALSE, wide = TRUE)
    expect_type(tbl_mat$Name, "character")
    expect_type(tbl_mat$Thickness, "double")
    expect_identical(nrow(tbl_mat), idf$object_num("Material"))

    tbl_mat_u <- get_idf_table(idd_env, idf_env, "Material", string_value = FALSE, unit = TRUE, wide = TRUE)
    expect_s3_class(tbl_mat_u$Thickness, "units")
    expect_type(tbl_mat_u$Name, "character")

    # Mixed Autosize + numeric column coerces to character just like unlist()
    idf_mix <- idf$clone(deep = TRUE)
    sz_ids <- idf_mix$object_id("Sizing:Zone")[[1L]]
    if (length(sz_ids) >= 2L) {
        idf_mix$object(sz_ids[1L])$set("Zone Cooling Sizing Factor" = 1.15)
        tbl_sz <- idf_mix$to_table(class = "Sizing:Zone", string_value = FALSE, wide = TRUE)
        expect_s3_class(tbl_sz, "data.table")
        expect_identical(nrow(tbl_sz), length(sz_ids))
    }

    # Integer truncation warning preserved on wide typed path
    idf_tr <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    without_checking(idf_tr$Timestep$set(Number_of_Timesteps_per_Hour = 4.5))
    expect_warning(
        tbl_ts <- idf_tr$to_table(class = "Timestep", string_value = FALSE, wide = TRUE),
        class = "eplusr_warning_warning_value_int_trunc"
    )
    expect_identical(tbl_ts[[4L]], 4L)
    idf_tr$Timestep$set(Number_of_Timesteps_per_Hour = 4L)

    # force = TRUE across heterogeneous classes
    tbl_force <- idf_tr$to_table(class = c("Version", "Timestep"), string_value = FALSE, wide = TRUE, force = TRUE)
    expect_identical(nrow(tbl_force), 2L)
    expect_true("Version Identifier" %chin% names(tbl_force))
    expect_true("Number of Timesteps per Hour" %chin% names(tbl_force))

    # 4. remove_duplicated_objects canonical tuple hashing: case-insensitive, trailing/interior NAs, extensible
    idf_dup <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    n_mat_before <- idf_dup$object_num("Material")
    mat_tbl <- idf_dup$to_table(class = "Material")
    # Duplicate existing material with different case + a genuinely new material
    mat_case <- data.table::copy(mat_tbl)
    mat_case[, value := tolower(value)]
    mat_new <- data.table::copy(mat_tbl)
    mat_new[, id := max(id) + 1L]
    mat_new[index == 1L, value := "BRAND_NEW_MAT"]
    # Also duplicate the new material inside the same input batch (different case)
    mat_new_dup <- data.table::copy(mat_new)
    mat_new_dup[, id := max(id) + 1L]
    mat_new_dup[index == 1L, value := "brand_new_mat"]

    loaded <- idf_dup$load(rbind(mat_case, mat_new, mat_new_dup), .unique = TRUE)
    expect_identical(length(loaded), 1L)
    expect_identical(idf_dup$object_num("Material"), n_mat_before + 1L)

    # Trailing NA parity: same object with vs without trailing NA field is still detected as duplicate
    n_surf_before <- idf_dup$object_num("BuildingSurface:Detailed")
    surf1 <- idf_dup$to_table(which = idf_dup$object_id("BuildingSurface:Detailed")[[1L]][1L])
    loaded_surf <- idf_dup$load(surf1, .unique = TRUE)
    expect_identical(length(loaded_surf), 0L)
    expect_identical(idf_dup$object_num("BuildingSurface:Detailed"), n_surf_before)
})

test_that("linear-time recursive relations and del_recursive_relation parity across all directions and depths", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf"))
    idd_env <- get_priv_env(idf)$idd_env()
    idf_env <- get_priv_env(idf)$idf_env()
    data.table::setattr(idf_env$reference, "index", NULL)

    # 1. All directions (ref_to, ref_by, node) across depths 0, 1, 2, NULL with include filters and match_all
    br_id <- idf$object_id("Branch")[[1L]][[1L]]
    sch_id <- idf$object_id("Schedule:Compact")[[1L]][[1L]]
    for (d in list(0L, 1L, 2L, NULL)) {
        r_to <- get_idf_relation(idd_env, idf_env, object_id = br_id, direction = "ref_to", depth = d)
        expect_s3_class(r_to, "data.table")
        if (nrow(r_to)) expect_false(is.unsorted(r_to$dep))
        r_by <- get_idf_relation(idd_env, idf_env, object_id = sch_id, direction = "ref_by", depth = d)
        expect_s3_class(r_by, "data.table")
        if (nrow(r_by)) expect_false(is.unsorted(r_by$dep))
    }

    # Filtered recursive traversal (exercises del_recursive_relation on pre-split layers)
    r_filt_f <- get_idf_relation(idd_env, idf_env, object_id = br_id, direction = "ref_to",
        depth = NULL, class = "Schedule:Compact", match_all = FALSE)
    r_filt_t <- get_idf_relation(idd_env, idf_env, object_id = br_id, direction = "ref_to",
        depth = NULL, class = "Schedule:Compact", match_all = TRUE)
    expect_true(nrow(r_filt_f) > 0L)
    expect_identical(nrow(r_filt_t), 0L)
    # Match-all parity at finite depth = 1 where Schedule:Compact is reached directly
    r_d1_f <- get_idf_relation(idd_env, idf_env, object_id = br_id, direction = "ref_to",
        depth = 1L, class = "Schedule:Compact", match_all = FALSE)
    r_d1_t <- get_idf_relation(idd_env, idf_env, object_id = br_id, direction = "ref_to",
        depth = 1L, class = "Schedule:Compact", match_all = TRUE)
    expect_identical(r_d1_f, r_d1_t)

    # Node relation recursive traversal across finite depths (0, 1, 2) and infinite (NULL) + class filter
    fan_id <- idf$object_id("Fan:VariableVolume")[[1L]][[1L]]
    rn_d0 <- get_idf_node_relation(idd_env, idf_env, object_id = fan_id, depth = 0L)
    rn_d1 <- get_idf_node_relation(idd_env, idf_env, object_id = fan_id, depth = 1L)
    rn_d2 <- get_idf_node_relation(idd_env, idf_env, object_id = fan_id, depth = 2L)
    rn_all <- get_idf_node_relation(idd_env, idf_env, object_id = fan_id, depth = NULL)
    expect_s3_class(rn_all, "data.table")
    expect_true(nrow(rn_d0) > 0L)
    expect_identical(rn_d1, rn_d0)
    expect_true(all(rn_d1$dep == 0L))
    expect_true(all(rn_d2$dep <= 1L))
    expect_identical(rn_d2[dep == 0L], rn_d1)
    expect_identical(rn_all[dep <= 1L], rn_d2)
    expect_false(is.unsorted(rn_all$dep))
    coil_ids <- idf$object_id("Coil:Cooling:Water", simplify = TRUE)
    rn_filt <- get_idf_node_relation(idd_env, idf_env, object_id = fan_id,
        depth = NULL, class = "Coil:Cooling:Water")
    expect_s3_class(rn_filt, "data.table")
    expect_true(nrow(rn_filt) > 0L)
    expect_true(any(rn_filt$object_id %in% coil_ids))

    # direction = "all" parity across depths 0, 1, 2, NULL via Idf$object_relation()
    for (d in list(0L, 1L, 2L, NULL)) {
        r_all <- idf$object_relation(fan_id, direction = "all", depth = d)
        expect_identical(names(r_all), c("ref_to", "ref_by", "node"))
        expect_identical(r_all$ref_to, idf$object_relation(fan_id, direction = "ref_to", depth = d)$ref_to)
        expect_identical(r_all$ref_by, idf$object_relation(fan_id, direction = "ref_by", depth = d)$ref_by)
        expect_identical(r_all$node, idf$object_relation(fan_id, direction = "node", depth = d)$node)
    }

    # IDD recursive relation with include filter (exercises R/impl-idd.R layers + del_recursive_relation)
    idd_rel <- get_idd_relation(idd_env, class_id = idd_env$class[class_name == "Branch", class_id],
        direction = "ref_to", depth = 2L, class = "Schedule:Compact")
    expect_s3_class(idd_rel, "data.table")

    # 2. Synthetic multi-depth chain (depth 0 -> 1 -> 2 -> 3) verifying exact backward pruning & ordering
    syn_ref <- data.table::data.table(
        object_id =     c(1L, 1L, 2L, 3L, 4L, 5L),
        value_id =      c(1L, 2L, 3L, 4L, 5L, 6L),
        src_object_id = c(2L, 3L, 4L, 5L, 6L, 7L),
        src_value_id =  c(10L, 11L, 12L, 13L, 14L, 15L),
        src_enum =      rep(IDDFIELD_SOURCE$field, 6L)
    )
    syn_env <- list(
        object = data.table::data.table(object_id = 1:7, class_id = rep(1L, 7L)),
        value = data.table::data.table(value_id = 1:15, object_id = c(1L, 1L, 2L, 3L, 4L, 5L, 1L, 1L, 1L, 2L, 3L, 4L, 5L, 6L, 7L),
            field_id = rep(1L, 15L), value_chr = rep("x", 15L), value_num = rep(NA_real_, 15L)),
        reference = syn_ref
    )
    # Path 1->2->4->6 reaches target 6; dead-end branch 1->3->5->7 must be pruned completely
    init0 <- syn_ref[object_id == 1L][, dep := 0L]
    res_chain <- idf_recursive_relation(syn_env, init0, 0L, Inf, "src_object_id", "object_id", include = 6L)
    expect_identical(res_chain$object_id, c(1L, 2L, 4L))
    expect_identical(res_chain$src_object_id, c(2L, 4L, 6L))
    expect_identical(res_chain$dep, c(0L, 1L, 2L))

    # Direct del_recursive_relation() with data.table input (including empty) and list with empty layer
    dt_full <- data.table::rbindlist(list(
        syn_ref[object_id == 1L][, dep := 0L],
        syn_ref[object_id %in% c(2L, 3L)][, dep := 1L],
        syn_ref[object_id %in% c(4L, 5L)][, dep := 2L]
    ))
    expect_identical(
        del_recursive_relation(dt_full, list(integer(0L), integer(0L)), 6L, "src_object_id", "object_id"),
        res_chain
    )
    expect_identical(nrow(del_recursive_relation(dt_full[0L], list(), 6L, "src_object_id", "object_id")), 0L)
    expect_identical(
        del_recursive_relation(list(dt_full[dep == 0L], dt_full[0L], dt_full[dep == 1L], dt_full[dep == 2L]),
            list(integer(0L), integer(0L)), 6L, "src_object_id", "object_id"),
        res_chain
    )
    expect_identical(nrow(del_recursive_relation(list(dt_full[0L]), list(), 6L, "src_object_id", "object_id")), 0L)
    expect_null(attr(idf_env$reference, "index", exact = TRUE))
})

test_that("get_idf_table() direct string-wide scatter, in-place long drop, and cached group_ext='group' parity", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf"))
    idd_env <- get_priv_env(idf)$idd_env()
    idf_env <- get_priv_env(idf)$idf_env()

    # 1. string_value = TRUE, wide = TRUE direct GRP scatter parity against dcast()
    for (cls in c("Material", "BuildingSurface:Detailed", "Schedule:Compact")) {
        got_w <- get_idf_table(idd_env, idf_env, class = cls, string_value = TRUE, wide = TRUE)
        long_w <- get_idf_table(idd_env, idf_env, class = cls, string_value = TRUE, wide = FALSE)
        long_w[, rleid := data.table::rleid(id)]
        exp_w <- data.table::setcolorder(
            data.table::dcast(long_w, rleid + id + name + class ~ field, value.var = "value"),
            c("id", "name", "class", unique(long_w$field))
        )
        data.table::set(exp_w, NULL, "rleid", NULL)
        expect_identical(got_w, exp_w)
    }

    # force = TRUE heterogeneous classes with string_value = TRUE, wide = TRUE
    got_f <- get_idf_table(idd_env, idf_env, class = c("Version", "Timestep", "Material"),
        string_value = TRUE, wide = TRUE, force = TRUE)
    expect_identical(nrow(got_f), 1L + 1L + idf$object_num("Material"))
    expect_true(all(c("id", "name", "class", "Version Identifier", "Number of Timesteps per Hour", "Thickness") %chin% names(got_f)))
    expect_true(all(vapply(got_f[, -c(1:3)], is.character, logical(1L))))

    # Empty result for string_value = TRUE, wide = TRUE (no matching objects)
    idf_emp <- empty_idf(LATEST_EPLUS_VER)
    got_emp_w <- get_idf_table(get_priv_env(idf_emp)$idd_env(), get_priv_env(idf_emp)$idf_env(),
        class = "Version", string_value = TRUE, wide = TRUE)
    expect_identical(nrow(got_emp_w), 1L)

    # 2. wide = FALSE (string_value = TRUE and FALSE) exact schema and column order (in-place rleid drop)
    t_str_l <- get_idf_table(idd_env, idf_env, class = "Material", string_value = TRUE, wide = FALSE)
    expect_identical(names(t_str_l), c("id", "name", "class", "index", "field", "value"))
    expect_type(t_str_l$value, "character")
    t_val_l <- get_idf_table(idd_env, idf_env, class = "Material", string_value = FALSE, wide = FALSE)
    expect_identical(names(t_val_l), c("id", "name", "class", "index", "field", "value"))
    expect_type(t_val_l$value, "list")

    # 3. group_ext = "group" cached abbreviate() parity across string_value TRUE/FALSE and wide TRUE/FALSE
    ref_group_ext_fields <- function(idd_env, idf_env, cls) {
        v <- get_idf_value(idd_env, idf_env, class = cls, property = "extensible_group", complete = TRUE)
        v_ext <- v[extensible_group > 0L]
        if (!nrow(v_ext)) return(character(0L))
        v_ext[, list(field = paste(abbreviate(field_name, 10L), collapse = "|")),
            by = c("rleid", "object_id", "extensible_group")]$field
    }

    for (sv in c(TRUE, FALSE)) {
        for (wd in c(FALSE, TRUE)) {
            got_ge <- get_idf_table(idd_env, idf_env, class = "BuildingSurface:Detailed",
                string_value = sv, wide = wd, group_ext = "group")
            expect_s3_class(got_ge, "data.table")
            if (!wd) {
                expect_identical(names(got_ge), c("id", "name", "class", "index", "field", "value"))
                ext_got <- got_ge[grepl("|", field, fixed = TRUE), field]
                expect_identical(ext_got, ref_group_ext_fields(idd_env, idf_env, "BuildingSurface:Detailed"))
            }
        }
    }

    # Class with zero extensible fields under group_ext = "group"
    got_no_ext <- get_idf_table(idd_env, idf_env, class = "Material", string_value = TRUE, wide = FALSE, group_ext = "group")
    expect_identical(names(got_no_ext), c("id", "name", "class", "index", "field", "value"))
    expect_identical(nrow(got_no_ext), nrow(t_str_l))
})
# }}}

# vim: set fdm=marker:
