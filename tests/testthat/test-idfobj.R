# NEW {{{
test_that("$new()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")

    expect_error(IdfObject$new(1))
    expect_error(IdfObject$new(1, class = "Material", parent = idf))

    expect_s3_class(mat <- IdfObject$new(1, parent = idf), "IdfObject")
    expect_equal(get_priv_env(mat)$m_object_id, 1L)
    expect_equal(get_priv_env(mat)$m_class_id, 58L)

    expect_s3_class(mat <- IdfObject$new(1, 58, parent = idf), "IdfObject")
    expect_equal(get_priv_env(mat)$m_object_id, 1L)
    expect_equal(get_priv_env(mat)$m_class_id, 58L)
})
# }}}

# VERSION {{{
test_that("$version()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(obj <- IdfObject$new(5, parent = idf), "IdfObject")
    expect_equal(obj$version(), numeric_version(LATEST_EPLUS_VER))
})
# }}}

# PARENT {{{
test_that("$parent()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(obj <- IdfObject$new(5, parent = idf), "IdfObject")
    expect_s3_class(obj$parent(), "Idf")
})
# }}}

# ID {{{
test_that("$id()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(obj <- IdfObject$new(1, parent = idf), "IdfObject")
    expect_equal(obj$id(), 1L)
})
# }}}

# NAME {{{
test_that("$name()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(obj <- IdfObject$new(1, parent = idf), "IdfObject")
    expect_equal(obj$name(), "WD01")
})
# }}}

# GROUP_NAME {{{
test_that("$group_name()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(obj <- IdfObject$new(2, parent = idf), "IdfObject")
    expect_equal(obj$group_name(), "Surface Construction Elements")
})
# }}}

# CLASS_NAME {{{
test_that("$class_name()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(obj <- IdfObject$new(2, parent = idf), "IdfObject")
    expect_equal(obj$class_name(), "Construction")
})
# }}}

# DEFINITION {{{
test_that("$definition()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(obj <- IdfObject$new(1, parent = idf), "IdfObject")
    expect_s3_class(obj$definition(), "IddObject")
})
# }}}

# COMMENT {{{
test_that("$comment()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(mat <- IdfObject$new(1, parent = idf), "IdfObject")

    expect_equal(mat$comment(), " this is a test comment for WD01")

    # can handle invalid input types of comment
    expect_error(mat$comment(comment = list("a")))

    # can delete comments
    expect_equal(mat$comment(comment = NULL)$comment(), NULL)

    # can add comments when comment is NA before
    expect_equal(mat$comment(comment = c("a"))$comment(), "a")

    # can append comments
    expect_equal(mat$comment(comment = c("b"))$comment(), c("a", "b"))

    # can prepend comments
    expect_equal(mat$comment(comment = c("c"), append = FALSE)$comment(), c("c", "a", "b"))

    # can reset comments
    expect_equal(mat$comment(comment = c("d"), append = NULL)$comment(), "d")

    # can detect invalid `append` value
    expect_error(mat$comment(comment = c("b"), append = 1:2), class = "eplusr_error")

    # can wrap comment at specified `width`
    expect_equal(mat$comment(comment = c("a", "bb ccc"), append = NULL, width = 1L)$comment(), c("a", "bb", "ccc"))

    # can detect invalid `width` value
    expect_error(mat$comment(comment = c("a"), append = NULL, width = "a"))
})
# }}}

# VALUE {{{
test_that("$value()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(mat <- IdfObject$new(1, parent = idf), "IdfObject")

    # can handle cases when both `index` and `name` are NULL
    expect_equal(
        ignore_attr = TRUE, tolerance = 1e-5,
        mat$value(),
        list(Name = "WD01",
             Roughness = "MediumSmooth",
             Thickness = 0.0191,
             Conductivity = 0.115,
             Density = 513,
             `Specific Heat` = 1381,
             `Thermal Absorptance` = 0.9,
             `Solar Absorptance` = 0.78,
             `Visible Absorptance` = 0.78
        )
    )

    expect_equal(
        ignore_attr = TRUE, tolerance = 1e-5,
        mat$value(unit = TRUE),
        list(Name = "WD01",
             Roughness = "MediumSmooth",
             Thickness = units::set_units(0.0191, "m"),
             Conductivity = units::set_units(0.115, "W/K/m"),
             Density = units::set_units(513, "kg/m^3"),
             `Specific Heat` = units::set_units(1381, "J/K/kg"),
             `Thermal Absorptance` = 0.9,
             `Solar Absorptance` = 0.78,
             `Visible Absorptance` = 0.78
        )
    )

    expect_equal(mat$value(simplify = TRUE),
        c("WD01", "MediumSmooth", "0.019099999", "0.115", "513", "1381", "0.9", "0.78", "0.78")
    )

    # can detect invalid `index` values
    expect_error(mat$value("1"), class = "eplusr_error_invalid_field_name")
    expect_error(
        mat$value(c(1, 13:14)),
        class = "eplusr_error_invalid_field_index"
    )

    # can return subset of values in a object using `index`
    expect_equal(
        ignore_attr = TRUE, tolerance = 1e-5,
        mat$value(c(3, 1, 5)),
        list(Thickness = 0.0191, Name = "WD01", Density = 513)
    )
    expect_equal(mat[[2]], "MediumSmooth")
    expect_equal(mat[["Roughness"]], "MediumSmooth")
    expect_equal(mat[c(2,1)], list(Roughness = "MediumSmooth", Name = "WD01"))

    # can return subset of values in a object using `name`
    expect_equal(ignore_attr = TRUE, mat$value("Roughness"), list(Roughness = "MediumSmooth"))
    expect_equal(ignore_attr = TRUE, mat$value("Roughness", simplify = TRUE), "MediumSmooth")
    expect_equal(mat$Roughness, "MediumSmooth")

    # can detect invalid `name` values
    expect_error(mat$value(c("Thickness", "Wrong", "Name")), class = "eplusr_error_invalid_field_name")
})
# }}}

# IS_VALID_FIELD {{{
test_that("$is_valid_field()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")

    expect_equal(
        con$is_valid_field(c("Name", "Layer 4", "Layer 5", "Wrong")),
        c(TRUE, TRUE, FALSE, FALSE)
    )
    expect_equal(con$is_valid_field(c(1L, 5L, 6L)), c(TRUE, TRUE, FALSE))

    expect_true(con$is_valid_field("layer_4"))
    expect_true(con$is_valid_field("layer 4"))
    expect_false(con$is_valid_field("layer_5"))

    expect_silent(without_checking(con$set(`Layer 5` = "", .empty = TRUE)))
    expect_true(con$is_valid_field("Layer 5"))
})
# }}}

# SET {{{
test_that("$set()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(ver <- IdfObject$new(5, parent = idf), "IdfObject")
    expect_s3_class(mat <- IdfObject$new(1, parent = idf), "IdfObject")
    expect_s3_class(surf <- IdfObject$new(3, parent = idf), "IdfObject")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")

    # can stop when trying to directly modify `Version` object
    expect_error(ver$set(LATEST_EPLUS_VER), class = "eplusr_error_set_version")

    # can stop when no values are given
    expect_error(con$set(), class = "eplusr_error_validity_check")

    expect_error(con$set(name = "named", "unnamed"), class = "eplusr_error_validity_check")

    # can stop when duplicated names are given
    expect_error(con$set(name = "first", name = "second"))

    # can stop when invalid names are given for a non-extensible class
    expect_error(mat$set(wrong = "something"), class = "eplusr_error_invalid_field_name")

    # can stop when character fields contain IDF delimiters
    expect_s3_class(err <- catch_cnd(mat$set(name = "Bad;Name")), "eplusr_error_validity_check")
    expect_equal(err$data$invalid_character$value_chr, "Bad;Name")

    # can stop when invalid names are given for an extensible class
    expect_error(con$set(name = "first", wrong = "second"), class = "eplusr_error_invalid_field_name")

    # can stop when valid names are given, but total field values are not accepatable for an extensible class
    idf$add(Zone = list("PLENUM-1"))
    expect_error(surf$set(vertex_5_x_coordinate = 1, vertex_5_y_coordinate = 2), class = "eplusr_error_validity_check")

    # can stop when total field values are acceptable but invalid names are given for an extensible class
    expect_error(
        surf$set(vertex_5_x_coordinate = 1, vertex_5_y_coordinate = 2, vertex_5_z_wrong = 3),
        class = "eplusr_error_invalid_field_name"
    )

    # can add new values for extensible fields
    expect_silent(surf$set(vertex_5_x_coordinate = 1, vertex_5_y_coordinate = 2, vertex_5_z_coordinate = 3))
    expect_equal(surf$value()[24:26],
        list(`Vertex 5 X-coordinate` = 1, `Vertex 5 Y-coordinate` = 2, `Vertex 5 Z-coordinate` = 3)
    )
    # can update fields using formulas and functions
    cond <- mat$Conductivity
    expect_equal(mat$set(Conductivity = ~ . * 0.5)$Conductivity, cond * 0.5)
    expect_equal(mat$set(Conductivity = function(x) x * 2)$Conductivity, cond)

    # can change referenced values accordingly
    expect_equal(mat$set(name = "NewMaterialName")$value("Name")[[1]], "NewMaterialName")
    expect_equal(con$value("Outside Layer")[[1]], "NewMaterialName")

    # can stop when there are invalid references in the input
    expect_error(con$set(layer_2 = "missing"), class = "eplusr_error_validity_check")

    # works using `[[<-.IdfObject`
    expect_silent(mat$Name <- "NewMaterial")
    expect_equal(mat$name(), "NewMaterial")
    expect_silent(mat[["Name"]] <- "NewMaterialName1")
    expect_equal(mat$name(), "NewMaterialName1")
    expect_silent(mat[[1]] <- "NewMaterialName")
    expect_equal(mat$name(), "NewMaterialName")
})
# }}}

# DROP {{{
test_that("$drop()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")), "Idf")

    con <- idf$Construction$R13WALL
    expect_error(con$drop(), class = "eplusr_error_drop_no_field")

    con$set(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER")
    expect_s3_class(con$drop("Layer 2"), "IdfObject")
    expect_equal(con$value(),
        list(Name = "R13WALL", `Outside Layer` = "R13LAYER", `Layer 2` = "R31LAYER")
    )

    con$set(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER")
    expect_s3_class(con$drop(list("Layer 2")), "IdfObject")
    expect_equal(con$value(),
        list(Name = "R13WALL", `Outside Layer` = "R13LAYER", `Layer 2` = "R31LAYER")
    )

    surf <- idf$BuildingSurface_Detailed[[1L]]
    expect_silent(surf$set(vertex_5_x_coordinate = 1, vertex_5_y_coordinate = 2, vertex_5_z_coordinate = 3))
    expect_error(surf$drop("Vertex 5 X-coordinate"), class = "eplusr_error_drop_incomplete_extensible")
    expect_s3_class(surf$drop(c("Vertex 5 X-coordinate", "Vertex 5 Y-coordinate", "Vertex 5 Z-coordinate")), "IdfObject")
    expect_equal(length(surf$value()), 23L)
})
# }}}

# VALUE_POSSIBLE {{{
test_that("$value_possible()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")
    idd_env <- get_priv_env(idf$definition())$idd_env()
    cls_id <- idd_env$class[class_name == "Construction", class_id]
    fld_id <- idd_env$field[class_id == cls_id, field_id]

    expect_equal(
        ignore_attr = TRUE,
        con$value_possible(),
        data.table(class_id = cls_id, class_name = "Construction", object_id = 2L,
            object_name = "WALL-1", field_id = fld_id[1:5], field_index = 1:5,
            field_name = c("Name", "Outside Layer", paste("Layer", 2:4)),
            value_id = 10:14, value_chr = c("WALL-1", "WD01", "PW03", "IN02", "GP01"),
            value_num = rep(NA_real_, 5),
            auto = NA_character_, default = rep(list(NA_character_), 5),
            choice = list(), range = rep(list(ranger(NA_real_, FALSE, NA_real_, FALSE)), 5),
            source = c(list(NULL), rep(list(c("WD01", "WD02")), 4))
        )
    )
    expect_equal(
        ignore_attr = TRUE,
        con$value_possible(6),
        data.table(class_id = cls_id, class_name = "Construction", object_id = 2L,
            object_name = "WALL-1", field_id = fld_id[6], field_index = 6L,
            field_name = "Layer 5", value_id = -1L, value_chr = NA_character_, value_num = NA_real_,
            auto = NA_character_, default = list(NA_character_),
            choice = list(), range = list(ranger(NA_real_, FALSE, NA_real_, FALSE)),
            source = list(c("WD01", "WD02"))
        )
    )
})
# }}}

# VALIDATE {{{
test_that("$validate()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")
    idd_env <- get_priv_env(idf$definition())$idd_env()
    cls_id <- idd_env$class[class_name == "Construction", class_id]
    fld_id <- idd_env$field[class_id == cls_id, field_id]

    expect_equal(con$validate()$invalid_reference,
        data.table(object_id = 2L, object_name = "WALL-1", class_id = cls_id,
            class_name = "Construction", field_id = fld_id[3:5],
            field_index = 3:5, field_name = paste("Layer", 2:4),
            units = rep(NA_character_, 3L), ip_units = rep(NA_character_, 3L),
            type_enum = 5L, value_id = 12:14,
            value_chr = c("PW03", "IN02", "GP01"),
            value_num = rep(NA_real_, 3L)
        )
    )

    skip_on_cran()

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf"))
    idf$dup(c(my_roof = "ROOF-1", "ROOF-1", "WALL-1"))
    expect_equal(nrow(idf$validate()$invalid_reference), 0L)
})
# }}}

# IS_VALID {{{
test_that("$is_valid()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(ver <- IdfObject$new(5, parent = idf), "IdfObject")
    expect_s3_class(mat <- IdfObject$new(1, parent = idf), "IdfObject")
    expect_s3_class(surf <- IdfObject$new(3, parent = idf), "IdfObject")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")

    expect_true(ver$is_valid())
    expect_true(mat$is_valid())
    expect_false(con$is_valid())
    expect_false(surf$is_valid())
})
# }}}

# VALUE_RELATION {{{
test_that("$value_relation()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")
    idd_env <- get_priv_env(idf$definition())$idd_env()
    src_cls_id <- idd_env$class[class_name == "Construction", class_id]
    src_fld_id <- idd_env$field[class_id == src_cls_id, field_id][1]
    cls_id <- idd_env$class[class_name == "BuildingSurface:Detailed", class_id]
    fld_id <- idd_env$field[class_id == cls_id, field_id][3]

    expect_equal(
        ignore_attr = TRUE,
        con$value_relation(1),
        list(
            ref_to = data.table(
                class_id = integer(), class_name = character(),
                object_id = integer(), object_name = character(),
                field_id = integer(), field_index = integer(), field_name = character(),
                value_id = integer(), value_chr = character(), value_num = double(), type_enum = integer(),
                src_class_id = integer(), src_class_name = character(),
                src_object_id = integer(), src_object_name = character(),
                src_field_id = integer(), src_field_index = integer(), src_field_name = character(),
                src_value_id = integer(), src_value_chr = character(), src_value_num = double(), src_type_enum = integer(),
                src_enum = integer(), dep = integer()
            ),
            ref_by = data.table(
                class_id = cls_id, class_name = "BuildingSurface:Detailed",
                object_id = 3L, object_name = "WALL-1PF",
                field_id = fld_id, field_index = 3L, field_name = "Construction Name",
                value_id = 17L, value_chr = "WALL-1", value_num = NA_integer_, type_enum = 5L,
                src_class_id = src_cls_id, src_class_name = "Construction",
                src_object_id = 2L, src_object_name = "WALL-1",
                src_field_id = src_fld_id, src_field_index = 1L, src_field_name = "Name",
                src_value_id = 10L, src_value_chr = "WALL-1", src_value_num = NA_integer_, src_type_enum = 4L,
                src_enum = 2L, dep = 0L
            ),
            node = data.table(
                class_id = integer(), class_name = character(),
                object_id = integer(), object_name = character(),
                field_id = integer(), field_index = integer(), field_name = character(),
                value_id = integer(), value_chr = character(), value_num = double(), type_enum = integer(),
                src_class_id = integer(), src_class_name = character(),
                src_object_id = integer(), src_object_name = character(),
                src_field_id = integer(), src_field_index = integer(), src_field_name = character(),
                src_value_id = integer(), src_value_chr = character(), src_value_num = double(), src_type_enum = integer(),
                src_enum = integer(), dep = integer()
            )
        )
    )
    expect_equal(
        ignore_attr = TRUE,
        con$value_relation(1, keep = TRUE),
        list(
            ref_to = data.table(
                class_id = src_cls_id, class_name = "Construction",
                object_id = 2L, object_name = "WALL-1",
                field_id = src_fld_id, field_index = 1L, field_name = "Name",
                value_id = 10L, value_chr = "WALL-1", value_num = NA_real_, type_enum = 4L,
                src_class_id = NA_integer_, src_class_name = NA_character_,
                src_object_id = NA_integer_, src_object_name = NA_character_,
                src_field_id = NA_integer_, src_field_index = NA_integer_, src_field_name = NA_character_,
                src_value_id = NA_integer_, src_value_chr = NA_character_, src_value_num = NA_real_, src_type_enum = NA_integer_,
                src_enum = NA_integer_, dep = 0L
            ),
            ref_by = data.table(
                class_id = cls_id, class_name = "BuildingSurface:Detailed",
                object_id = 3L, object_name = "WALL-1PF",
                field_id = fld_id, field_index = 3L, field_name = "Construction Name",
                value_id = 17L, value_chr = "WALL-1", value_num = NA_integer_, type_enum = 5L,
                src_class_id = src_cls_id, src_class_name = "Construction",
                src_object_id = 2L, src_object_name = "WALL-1",
                src_field_id = src_fld_id, src_field_index = 1L, src_field_name = "Name",
                src_value_id = 10L, src_value_chr = "WALL-1", src_value_num = NA_integer_, src_type_enum = 4L,
                src_enum = 2L, dep = 0L
            ),
            node = data.table(
                class_id = NA_integer_, class_name = NA_character_,
                object_id = NA_integer_, object_name = NA_character_,
                field_id = NA_integer_, field_index = NA_integer_, field_name = NA_character_,
                value_id = NA_integer_, value_chr = NA_character_, value_num = NA_real_, type_enum = NA_integer_,
                src_class_id = src_cls_id, src_class_name = "Construction",
                src_object_id = 2L, src_object_name = "WALL-1",
                src_field_id = src_fld_id, src_field_index = 1L, src_field_name = "Name",
                src_value_id = 10L, src_value_chr = "WALL-1", src_value_num = NA_real_, src_type_enum = 4L,
                src_enum = NA_integer_, dep = 0L
            )
        )
    )
})
# }}}

# REF {{{
test_that("$ref_to_object()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")
    expect_s3_class(ver <- IdfObject$new(5, parent = idf), "IdfObject")

    expect_message(with_verbose(ver$ref_to_object()), "does not refer")
    expect_message(with_verbose(ver$ref_to_object(class = "Material")), "does not refer")
    expect_s3_class(ref_to <- con$ref_to_object(), "IdfObjects")
    expect_equal(names(ref_to), "WD01")

    expect_message(with_verbose(ver$ref_by_object()), "is not referred")
    expect_message(with_verbose(ver$ref_by_object(class = "Material")), "is not referred")
    expect_s3_class(ref_by <- con$ref_by_object(), "IdfObjects")
    expect_equal(names(ref_by), "WALL-1PF")

    expect_message(with_verbose(ver$ref_to_node()), "has no node")
    expect_message(with_verbose(ver$ref_to_node(class = "Material")), "has no node")

    skip_on_cran()

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf"))
    expect_s3_class(loop <- IdfObject$new(278, parent = idf), "IdfObject")
    expect_s3_class(nodes <- loop$ref_to_node(), "IdfObjects")
    expect_equal(length(nodes), 9)

    expect_equal(con$has_ref(), c(TRUE, TRUE, FALSE, FALSE, FALSE))
    expect_true(con$has_ref(1))
    expect_equal(con$has_ref_to(), c(FALSE, TRUE, FALSE, FALSE, FALSE))
    expect_false(con$has_ref_to(1))
    expect_true(con$has_ref_to(2))
    expect_equal(con$has_ref_by(), c(TRUE, rep(FALSE, 4)))
    expect_true(con$has_ref_by(1))
    expect_false(con$has_ref_by(2))
    expect_false(con$has_ref_node(2))
})
# }}}

# TO_TABLE {{{
test_that("$to_table()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(mat <- IdfObject$new(1, parent = idf), "IdfObject")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")

    expect_equal(
        con$to_table(all = FALSE, unit = TRUE, wide = FALSE, string_value = TRUE),
        data.table(id = 2L, name = "WALL-1", class = "Construction", index = 1:5,
            field = c("Name", "Outside Layer", paste("Layer", 2:4)),
            value = c("WALL-1", "WD01", "PW03", "IN02", "GP01")
        )
    )
    expect_equal(
        con$to_table(all = TRUE, unit = TRUE, wide = FALSE, string_value = TRUE),
        data.table(id = 2L, name = "WALL-1", class = "Construction", index = 1:11,
            field = c("Name", "Outside Layer", paste("Layer", 2:10)),
            value = c("WALL-1", "WD01", "PW03", "IN02", "GP01", rep(NA_character_, 6))
        )
    )
    expect_equal(
        con$to_table(all = TRUE, unit = FALSE, wide = FALSE, string_value = FALSE),
        data.table(id = 2L, name = "WALL-1", class = "Construction", index = 1:11,
            field = c("Name", "Outside Layer", paste("Layer", 2:10)),
            value = as.list(c("WALL-1", "WD01", "PW03", "IN02", "GP01", rep(NA_character_, 6)))
        )
    )
    expect_equal(
        ignore_attr = TRUE,
        con$to_table(all = TRUE, unit = TRUE, wide = TRUE, string_value = FALSE),
        data.table(id = 2L, name = "WALL-1", class = "Construction",
            Name = "WALL-1", `Outside Layer` = "WD01", `Layer 2` = "PW03",
            `Layer 3` = "IN02", `Layer 4` = "GP01", `Layer 5` = NA_character_,
            `Layer 6` = NA_character_, `Layer 7` = NA_character_, `Layer 8` = NA_character_,
            `Layer 9` = NA_character_, `Layer 10` = NA_character_
        )
    )
    expect_equal(
        ignore_attr = TRUE, tolerance = 1e-5,
        mat$to_table(string_value = FALSE),
        data.table(id = 1L, name = "WD01", class = "Material", index = 1:9,
            field = mat$definition()$field_name()[1:9],
            value = list("WD01", "MediumSmooth", units::set_units(0.0191, m),
                units::set_units(0.115, W/K/m), units::set_units(513, kg/m^3),
                units::set_units(1381, J/K/kg), 0.9, 0.78, 0.78
            )
        )
    )
    expect_equal(
        ignore_attr = TRUE, tolerance = 1e-5,
        mat$to_table(wide = TRUE, string_value = FALSE),
        data.table(id = 1L, name = "WD01", class = "Material", Name = "WD01",
            `Roughness` = "MediumSmooth",
            `Thickness` = units::set_units(0.0191, m),
            `Conductivity` = units::set_units(0.115, W/K/m),
            `Density` = units::set_units(513, kg/m^3),
            `Specific Heat` = units::set_units(1381, J/K/kg),
            `Thermal Absorptance` = 0.9, `Solar Absorptance` = 0.78,
            `Visible Absorptance` = 0.78
        )
    )
})
# }}}

# TO_STRING {{{
test_that("$to_string()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")

    expect_equal(con$to_string(leading = 0, sep_at = 10),
        c("Construction,",
          "WALL-1,   !- Name",
          "WD01,     !- Outside Layer",
          "PW03,     !- Layer 2",
          "IN02,     !- Layer 3",
          "GP01;     !- Layer 4")
    )
    expect_equal(con$to_string(leading = 0, sep_at = 10, field = FALSE),
        c("Construction,",
          "WALL-1,",
          "WD01,",
          "PW03,",
          "IN02,",
          "GP01;")
    )
    expect_equal(con$to_string(leading = 0, sep_at = 10, all = TRUE),
        c("Construction,",
          "WALL-1,   !- Name",
          "WD01,     !- Outside Layer",
          "PW03,     !- Layer 2",
          "IN02,     !- Layer 3",
          "GP01,     !- Layer 4",
          ",         !- Layer 5",
          ",         !- Layer 6",
          ",         !- Layer 7",
          ",         !- Layer 8",
          ",         !- Layer 9",
          ";         !- Layer 10"
        )
    )
})
# }}}

# PRINT {{{
test_that("$print()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(ver <- IdfObject$new(5, parent = idf), "IdfObject")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")

    expect_output(ver$print())
    expect_output(ver$print(brief = TRUE))
    expect_output(con$print())
    expect_output(con$print(all = TRUE), "11 :")
    expect_output(con$print(auto_sep = FALSE))

    expect_s3_class(idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"), LATEST_EPLUS_VER), "Idf")
    expect_s3_class(ver <- IdfObject$new(1, parent = idf), "IdfObject")
    expect_s3_class(out <- IdfObject$new(40, parent = idf), "IdfObject")
    expect_output(ver$print())
    expect_output(out$print())
})
# }}}

# S3 FORMAT {{{
test_that("format.IdfObject, as.character.IdfObject, etc", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")

    expect_type(format(con), "character")
    expect_equal(as.character(con), con$to_string())
    expect_equal(format(con, field = FALSE),
        paste0(con$to_string(field = FALSE), collapse = "\n")
    )
    expect_equal(as.character(con, field = FALSE), con$to_string(field = FALSE))
    expect_output(str(con))
    expect_output(print(con))
})
# }}}

# S3 SUBSET {{{
test_that("$.IdfObject and [[.IdfObject", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(mat <- IdfObject$new(1, parent = idf), "IdfObject")

    expect_error(mat[1, 2])
    expect_equal(mat[1:2], list(Name = "WD01", Roughness = "MediumSmooth"))

    expect_equal(mat$Roughness, "MediumSmooth")
    expect_null(mat$rOuGhness)

    expect_equal(mat[["Roughness"]], "MediumSmooth")
    expect_null(mat[["roughness"]])
    expect_error(mat[[1:2]])

    expect_type(mat[["version"]], "closure")
})
# }}}

# S3 ASSIGN {{{
test_that("$<-.IdfObject and [[<-.IdfObject", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(mat <- IdfObject$new(1, parent = idf), "IdfObject")

    expect_error(mat$name <- "Smooth")
    expect_silent(mat$Roughness <- "Smooth")
    expect_equal(mat$Roughness, "Smooth")
    expect_silent(mat[["Roughness"]] <- "MediumSmooth")
    expect_equal(mat[["Roughness"]], "MediumSmooth")
    expect_silent(mat[[2]] <- "Rough")
    expect_equal(mat[[2]], "Rough")

    expect_error(mat$roughness <- "Smooth", "cannot add bindings to")
    expect_error(mat[["roughness"]] <- "Smooth", "cannot add bindings to")
    expect_equal(mat$Visible_Absorptance, 0.78, tolerance = 1e-5)
    expect_silent(mat$Visible_Absorptance <- 0.8)
    expect_equal(mat$Visible_Absorptance, 0.8, tolerance = 1e-5)
    expect_silent(mat[["Visible Absorptance"]] <- 0.8)
    expect_equal(mat[["Visible Absorptance"]], 0.8, tolerance = 1e-5)
    expect_error(mat[["Visible_Absorptance"]] <- 0.8, "cannot add bindings to")
    expect_silent(mat[["Visible Absorptance"]] <- NULL)
    expect_error(mat[[1:2]] <- 0.8)
    expect_error(mat[["name"]] <- 0.8)
})
# }}}

# S3 EQUITY {{{
test_that("==.IdfObject and !=.IdfObject", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_s3_class(mat <- IdfObject$new(1, parent = idf), "IdfObject")
    expect_s3_class(con <- IdfObject$new(2, parent = idf), "IdfObject")

    expect_false(con == TRUE)
    expect_true(con == con)
    expect_false(con == mat)
    expect_false(con != con)
    expect_true(con != mat)
})
# }}}

# IDF_OBJECT {{{
test_that("idf_object()", {
    skip_on_cran()
    expect_error(idf_object())

    idf <- read_idf(idftext("idf"))

    expect_error(idf_object(parent = idf))

    expect_error(idf_object(idf, class = "Construction"))
    expect_s3_class(obj <- without_checking(idf_object(idf, class = "Construction")), "IdfObject")
    expect_equal(obj$class_name(), "Construction")

    expect_s3_class(idf_object(idf, 5), "IdfObject")
})
# }}}

# AUTOCOMPLETE {{{
test_that(".DollarNames.Idf", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf")), "Idf")
    expect_equal(.DollarNames.Idf(idf, "Ma"), "Material")
})

test_that("direct non-NSE IdfObject$set(), $<-, and [[<- preserve exact semantics", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    mat <- idf$object(14L)
    priv_idf <- get_priv_env(idf)

    # Returns self directly and updates UUID, unsaved, and order log
    uuid0 <- priv_idf$uuid()
    ret <- mat$set(Thickness = 0.25)
    expect_identical(ret, mat)
    expect_false(identical(priv_idf$uuid(), uuid0))
    expect_true(priv_idf$m_log$unsaved)
    expect_identical(mat$Thickness, 0.25)
    expect_true(14L %in% priv_idf$m_log$order$order_ids)

    # List input, ..N index, underscore name, and positional mix
    mat$set(list(..3 = 0.22, specific_heat = 900))
    expect_identical(mat$Thickness, 0.22)
    expect_identical(mat$Specific_Heat, 900)

    # .comment set, cleared, and omitted parity
    mat$set(.comment = c("line 1", "line 2"), Thickness = 0.21)
    expect_identical(mat$comment(), c("line 1", "line 2"))
    mat$set(.comment = NULL, Thickness = 0.20)
    expect_null(mat$comment())
    mat$comment("temp comment")
    mat$set(Thickness = 0.19)
    expect_null(mat$comment())

    # .default = TRUE resets NULL to IDD default; .default = FALSE + .empty = FALSE trims trailing empty
    mat$set(visible_absorptance = NULL, .default = TRUE)
    expect_equal(mat$Visible_Absorptance, 0.7)
    mat$set(visible_absorptance = NULL, .default = FALSE, .empty = FALSE)
    expect_equal(length(mat$value()), 8L)
    mat$set(visible_absorptance = NULL, .default = FALSE, .empty = TRUE)
    expect_equal(length(mat$value()), 9L)
    expect_true(is.na(mat$Visible_Absorptance))

    # Logical Yes/No choice coercion
    sim <- idf$SimulationControl
    sim$set(do_zone_sizing_calculation = TRUE)
    expect_identical(sim$Do_Zone_Sizing_Calculation, "Yes")
    sim$Do_Zone_Sizing_Calculation <- FALSE
    expect_identical(sim$Do_Zone_Sizing_Calculation, "No")

    # Formula & function updaters on direct path
    mat$set(Thickness = ~ . * 2)
    expect_equal(mat$Thickness, 0.38)
    mat$set(Thickness = function(x) x / 2)
    expect_equal(mat$Thickness, 0.19)

    # $<- and [[<- shortcuts (named, underscore, integer, NULL)
    mat$Conductivity <- 1.5
    expect_equal(mat$Conductivity, 1.5)
    mat[["Density"]] <- 2100
    expect_equal(mat$Density, 2100)
    mat[[3L]] <- 0.24
    expect_equal(mat$Thickness, 0.24)
    mat[[9L]] <- NULL
    expect_equal(length(mat$value()), 8L)

    # Error parity: Version prohibition, duplicate names, invalid field name, out-of-range [[<-, invalid logical
    ver <- idf$Version
    expect_error(ver$set(LATEST_EPLUS_VER), class = "eplusr_error_set_version")
    expect_error(mat$set(Thickness = 0.1, Thickness = 0.2), "Contains duplicated values")
    expect_error(mat$set(no_such_field = 1), class = "eplusr_error_invalid_field_name")
    expect_error(mat[[999L]] <- 1, class = "eplusr_error_invalid_field_index")
    expect_error(mat$set(Thickness = TRUE), class = "eplusr_error_dots_logical_choice")
    expect_error(mat$Thickness <- TRUE, class = "eplusr_error_dots_logical_choice")
})
# }}}

# vim: set fdm=marker:
