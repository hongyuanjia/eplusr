# NEW {{{
test_that("$new()", {
    skip_on_cran()
    # can create new Idf object from string
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    priv <- get_priv_env(idf)

    expect_null(priv$m_path)
    expect_s3_class(priv$m_version, "numeric_version")
    expect_s3_class(priv$m_idd, "Idd")
    expect_type(priv$m_idf_env, "environment")
    expect_type(priv$m_log, "environment")

    expect_type(priv$m_log$uuid, "character")
    expect_false(priv$m_log$unsaved)
    expect_false(priv$m_log$view_in_ip)
    expect_equal(priv$m_log$save_format, "sorted")
})
# }}}

# VERSION {{{
test_that("$version()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    expect_equal(idf$version(), numeric_version(LATEST_EPLUS_VER))
})
# }}}

# PATH {{{
test_that("$path()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")
    expect_equal(idf$path(), NULL)

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    expect_equal(basename(idf$path()), "1ZoneUncontrolled.idf")
})
# }}}

# GROUP_NAME {{{
test_that("$group_name()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can get group names in Idf
    expect_equal(
        idf$group_name(),
        c(
            "Simulation Parameters",
            "Surface Construction Elements",
            "Thermal Zones and Surfaces"
        )
    )

    # can get group names in Idd
    expect_equal(
        idf$group_name(sorted = FALSE),
        c(
            "Surface Construction Elements",
            "Surface Construction Elements",
            "Thermal Zones and Surfaces",
            "Surface Construction Elements",
            "Simulation Parameters"
        )
    )

    # can get group names in Idd
    expect_equal(
        idf$group_name(all = TRUE),
        use_idd(LATEST_EPLUS_VER)$group_name()
    )
})
# }}}

# CLASS_NAME {{{
test_that("$class_name()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can get class names in Idf
    expect_equal(
        idf$class_name(sorted = FALSE),
        c(
            "Material",
            "Construction",
            "BuildingSurface:Detailed",
            "Material",
            "Version"
        )
    )

    # can get class names in Idf
    expect_equal(
        idf$class_name(sorted = TRUE),
        c("Version", "Material", "Construction", "BuildingSurface:Detailed")
    )

    # can get class names in Idd
    expect_equal(
        idf$class_name(all = TRUE),
        use_idd(LATEST_EPLUS_VER)$class_name()
    )

    # can get class names by group
    expect_equal(length(idf$class_name(all = TRUE, by_group = TRUE)), 59)

    # can get class names by group
    expect_equal(
        idf$class_name(by_group = TRUE),
        list(
            `Simulation Parameters` = "Version",
            `Surface Construction Elements` = c("Material", "Construction"),
            `Thermal Zones and Surfaces` = "BuildingSurface:Detailed"
        )
    )

    # by_group only works when sorted is TRUE
    expect_equal(
        idf$class_name(sorted = FALSE, by_group = TRUE),
        c(
            "Material",
            "Construction",
            "BuildingSurface:Detailed",
            "Material",
            "Version"
        )
    )
})
# }}}

# OBJECT_ID {{{
test_that("$object_id()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can get all object ids
    expect_equal(
        idf$object_id(),
        list(
            Version = 5L,
            Material = c(1L, 4L),
            Construction = 2L,
            `BuildingSurface:Detailed` = 3L
        )
    )
    expect_equal(idf$object_id(simplify = TRUE), 1L:5L)

    # can get all object ids of a single class
    expect_equal(idf$object_id("Version"), list(Version = 5L))
    expect_equal(idf$object_id("Version", simplify = TRUE), 5L)
})
# }}}

# OBJECT_NAME {{{
test_that("$object_name()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can get object names
    expect_equal(
        idf$object_name(),
        list(
            Version = NA_character_,
            Material = c("WD01", "WD02"),
            Construction = "WALL-1",
            `BuildingSurface:Detailed` = "WALL-1PF"
        )
    )
    expect_equal(
        idf$object_name(simplify = TRUE),
        c("WD01", "WALL-1", "WALL-1PF", "WD02", NA_character_)
    )
    expect_equal(
        idf$object_name(c("Material", "Construction")),
        list(Material = c("WD01", "WD02"), Construction = "WALL-1")
    )
    expect_equal(
        idf$object_name(c("Material", "Construction"), simplify = TRUE),
        c("WD01", "WD02", "WALL-1")
    )
})
# }}}

# OBJECT_NUM {{{
test_that("$object_num()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can get object num
    expect_equal(idf$object_num(), 5L)
    expect_equal(idf$object_num(c("Version", "Construction")), c(1L, 1L))
    expect_equal(idf$object_num(1), 1L)
})
# }}}

# IS_VALID_GROUP {{{
test_that("$is_valid_group()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can check invalid group name
    expect_true(idf$is_valid_group("Simulation Parameters"))
    expect_false(idf$is_valid_group("Simulation_Parameters"))
})
# }}}

# IS_VALID_CLASS {{{
test_that("$is_valid_class()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can check invalid class name
    expect_true(idf$is_valid_class("Version"))
    expect_true(idf$is_valid_class("version"))
    expect_true(idf$is_valid_class("simulationcontrol", all = TRUE))
    expect_false(idf$is_valid_class("wrongclass"))
    expect_s3_class(idf$definition("version"), "IddObject")
})
# }}}

# IS_VALID_ID {{{
test_that("$is_valid_id()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can check invalid object ID
    expect_true(idf$is_valid_id(1L))
    expect_false(idf$is_valid_id(6L))
    expect_equal(idf$is_valid_id(1L:4L), rep(TRUE, times = 4L))
    expect_error(idf$is_valid_id("1"))

    # can check inside a specific class
    expect_false(idf$is_valid_id(1L, "Version"))
    expect_true(idf$is_valid_id(1L, "Material"))
})
# }}}

# IS_VALID_NAME {{{
test_that("$is_valid_name()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can check invalid object name
    expect_true(idf$is_valid_name("WD01"))
    expect_true(idf$is_valid_name("wd01"))
    expect_error(idf$is_valid_name(NA_character_))
    expect_equal(idf$is_valid_name(c("wd01", "WALL-1")), c(TRUE, TRUE))

    # can check inside a specific class
    expect_false(idf$is_valid_name("WD01", "Version"))
    expect_true(idf$is_valid_name("WD01", "Material"))
})
# }}}

# EXTERNAL_DEPS {{{
test_that("$external_deps()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    sch <- file.path(tempdir(), "schedule_file.csv")
    write_lines("index, value\n1, 1\n", sch)
    idf$add(Schedule_File = list("Schedule", NULL, sch, 2, 1))

    expect_equal(idf$external_deps(), normalizePath(sch))
    expect_null(attr(idf$external_deps(), "extra"))

    expect_equal(
        ignore_attr = TRUE,
        idf$external_deps(full = TRUE),
        data.table(
            id = 6L,
            name = "Schedule",
            class = "Schedule:File",
            index = 3L,
            field = "File Name",
            value = sch,
            path = normalizePath(sch),
            exist = TRUE
        )
    )

    # PythonPlugin:Instance (local .py via SearchPaths + stdlib exclusion + copy_external)
    py_root <- tempfile("eplusr-py-deps-")
    py_dir <- file.path(py_root, "src", "plugins")
    py_out <- file.path(py_root, "out")
    dir.create(py_dir, recursive = TRUE)
    dir.create(py_out, recursive = TRUE)
    on.exit(unlink(py_root, recursive = TRUE), add = TRUE)

    py_file <- file.path(py_dir, "my_plugin.py")
    writeLines("class MyPlugin:\n    pass\n", py_file)
    idf_py <- empty_idf()
    idf_py$add(
        PythonPlugin_SearchPaths = list(
            "Paths",
            "Yes",
            "Yes",
            "Yes",
            "plugins"
        ),
        PythonPlugin_Instance = list(
            "LocalPlug",
            "No",
            "my_plugin",
            "MyPlugin"
        ),
        PythonPlugin_Instance = list("StdlibPlug", "No", "json", "JSONDecoder")
    )
    idf_py$save(file.path(py_root, "src", "model.idf"), copy_external = FALSE)
    expect_identical(idf_py$external_deps(), normalizePath(py_file))
    expect_silent(idf_py$save(
        file.path(py_out, "model.idf"),
        copy_external = TRUE
    ))
    expect_true(file.exists(file.path(py_out, "my_plugin.py")))
    expect_identical(
        read_idf(file.path(py_out, "model.idf"))$object("LocalPlug")$value(
            "Python Module Name"
        )[[1L]],
        "my_plugin"
    )
})
# }}}

# IS_UNSAVED {{{
test_that("$is_unsaved()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can check if model has been changed since read
    expect_false(idf$is_unsaved())
})
# }}}

# DEFINITION {{{
test_that("$definition()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can get Idd
    expect_s3_class(idf$definition(), "Idd")

    # can get IddObject
    expect_s3_class(idf$definition("Version"), "IddObject")
})
# }}}

# OBJECT {{{
test_that("$object()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can get IdfObject
    expect_s3_class(idf$object(1), "IdfObject")

    # can stop if multiple inputs
    expect_error(idf$object(1:2), "Assertion")
})
# }}}

# OBJECT_UNIQUE {{{
test_that("$object_unique()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can stop if not a unique-class name
    expect_error(idf$object_unique("Material"))

    # can stop if multiple objects in unique class found
    expect_silent(
        idf <- with_option(
            list(validate_level = "none", verbose_info = FALSE),
            {
                idf <- empty_idf(LATEST_EPLUS_VER)
                idf$add(Building = list(), Building = list())
                idf
            }
        )
    )
    expect_error(idf$object_unique("Building"), class = "eplusr_error")
})
# }}}

# OBJECTS {{{
test_that("$objects()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    expect_equal(names(idf$objects("WD01")), "WD01")

    # can ignore cases
    expect_equal(names(idf$objects("wall-1")), "WALL-1")

    expect_s3_class(idf$objects(1:2), "IdfObjects")
    expect_error(idf$objects("a"), class = "eplusr_error_invalid_object_name")
    expect_error(idf$objects(1:6), class = "eplusr_error_invalid_object_id")
})
# }}}

# OBJECTS_IN_CLASS {{{
test_that("$objects_in_class()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can get all objects in a class
    expect_s3_class(idf$objects_in_class("version"), "IdfObjects")
    expect_s3_class(idf$objects_in_class("Version"), "IdfObjects")
})
# }}}

# REORDER {{{
test_that("$reorder()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    mat <- idf$object("WD01")
    uuid <- get_priv_env(idf)$m_log$uuid
    expect_false(idf$is_unsaved())

    expect_silent(noop <- idf$reorder("Material", c("WD01", "WD02")))
    expect_identical(noop, idf)
    expect_false(idf$is_unsaved())
    expect_equal(get_priv_env(idf)$m_log$uuid, uuid)

    expect_silent(idf$reorder("Material", c("WD02", "WD01")))
    expect_true(idf$is_unsaved())
    expect_false(identical(get_priv_env(idf)$m_log$uuid, uuid))
    expect_equal(idf$object_id("Material", simplify = TRUE), c(4L, 1L))
    expect_equal(
        idf$object_name("Material", simplify = TRUE),
        c("WD02", "WD01")
    )
    expect_equal(names(idf$objects_in_class("Material")), c("WD02", "WD01"))
    expect_equal(
        unique(idf$to_table(class = "Material")$name),
        c("WD02", "WD01")
    )

    str <- idf$to_string(class = "Material", comment = FALSE, header = FALSE)
    expect_lt(
        grep("WD02", str, fixed = TRUE)[[1L]],
        grep("WD01", str, fixed = TRUE)[[1L]]
    )

    expect_equal(mat$id(), 1L)
    expect_equal(mat$name(), "WD01")

    expect_silent(idf$reorder("Material", c(1L, 4L)))
    expect_equal(
        idf$object_name("Material", simplify = TRUE),
        c("WD01", "WD02")
    )

    expect_error(idf$reorder("Material", "WD01"), "must include all objects")
    expect_error(
        idf$reorder("Material", c("WD01", "WD01")),
        "duplicated objects"
    )
    expect_error(
        idf$reorder("Construction", c("WD02", "WD01")),
        class = "eplusr_error"
    )
})
# }}}

# OBJECTS_IN_GROUP {{{
test_that("$objects_in_group()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can get all objects in a group
    expect_error(
        idf$objects_in_group("Schedules"),
        class = "eplusr_error_invalid_group_name"
    )
    expect_s3_class(idf$objects_in_group("Simulation Parameters"), "IdfObjects")
})
# }}}

# OBJECT_RELATION {{{
test_that("$object_relation()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")
    expect_s3_class(idf$object_relation(2), "IdfRelation")

    idf_1 <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "5Zone_Transformer.idf"
    ))

    # default only include both objects that are both referenced by their field
    # value and class names
    ref <- idf_1$object_relation(idf_1$Branch[[1]]$id(), direction = "ref_to")
    expect_equal(nrow(ref$ref_to), 8L)
    expect_equal(
        unique(ref$ref_to$src_object_name),
        c(
            "OA Sys 1",
            "Main Cooling Coil 1",
            "Main Heating Coil 1",
            "Supply Fan 1"
        )
    )

    # can exclude all class-name-reference
    ref <- idf_1$object_relation(
        idf_1$Branch[[1]]$id(),
        direction = "ref_to",
        class_ref = "none"
    )
    expect_equal(nrow(ref$ref_to), 4L)
    expect_equal(
        unique(ref$ref_to$src_object_name),
        c(
            "OA Sys 1",
            "Main Cooling Coil 1",
            "Main Heating Coil 1",
            "Supply Fan 1"
        )
    )

    # can include all possible objects that are class-name-referenced
    ref <- idf_1$object_relation(
        idf_1$Branch[[1]]$id(),
        direction = "ref_to",
        class_ref = "all"
    )
    expect_equal(nrow(ref$ref_to), 15L)
    expect_equal(
        unique(ref$ref_to$src_object_name),
        c(
            "OA Sys 1",
            "OA Cooling Coil 1",
            "Main Cooling Coil 1",
            "SPACE1-1 Zone Coil",
            "SPACE2-1 Zone Coil",
            "SPACE3-1 Zone Coil",
            "SPACE4-1 Zone Coil",
            "SPACE5-1 Zone Coil",
            "OA Heating Coil 1",
            "Main Heating Coil 1",
            "Supply Fan 1"
        )
    )
})
# }}}

# OBJECTS_IN_RELATION {{{
test_that("$objects_in_relation()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    expect_s3_class(obj <- idf$objects_in_relation(2), "IdfObjects")
    expect_equal(length(obj), 2L)
    expect_equal(names(obj), c("WALL-1", "WD01"))

    expect_message(
        with_verbose(obj <- idf$objects_in_relation(1)),
        "does not refer to"
    )
    expect_message(
        with_verbose(obj <- idf$objects_in_relation(1, class = "Material")),
        "does not refer to"
    )
    expect_equal(length(obj), 1L)
    expect_equal(names(obj), "WD01")

    expect_s3_class(
        obj <- idf$objects_in_relation("WALL-1", "ref_by"),
        "IdfObjects"
    )
    expect_equal(names(obj), c("WALL-1", "WALL-1PF"))
})
# }}}

# SEARCH_OBJECT {{{
test_that("$search_object()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    expect_error(idf$search_object("W", class = rep("Version", 2)))

    expect_s3_class(obj <- idf$search_object("W"), "IdfObjects")
    expect_equal(names(obj), c("WD01", "WALL-1", "WALL-1PF", "WD02"))

    expect_equal(
        names(idf$search_object("W", class = "Material")),
        c("WD01", "WD02")
    )

    expect_equal(idf$search_object("AAA"), NULL)
})
# }}}

# DUP {{{
test_that("$dup()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can duplicate objects and assign new names
    expect_equal(names(idf$dup("WD01-DUP" = "WD01")), "WD01-DUP")
    expect_equal(idf$object(6)$name(), "WD01-DUP")
    expect_equal(
        idf$object("WD01-DUP")$value(2:5),
        idf$object("WD01")$value(2:5)
    )
    expect_equal(idf$dup("WD01")[[1L]]$name(), "WD01 1")
    expect_error(
        idf$dup("WD01" = "WD01-DUP"),
        class = "eplusr_error_conflict_name"
    )
    expect_equal(
        names(idf$dup(rep("WD01", times = 10L))),
        paste0("WD01 ", 2:11)
    )
})
# }}}

# ADD {{{
test_that("$add()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # invalid value input format
    expect_error(idf$add("Material" = list(name = "mat"), "Construction"))
    expect_error(idf$add("Material" = character(0)))
    expect_error(idf$add("Material" = list()))
    expect_error(idf$add(Material = list(list())))
    expect_error(idf$add("Material" = list(list(name = "mat"))))
    expect_error(idf$add(list("Material" = list(), Construction = NULL)))
    expect_error(idf$add("Material" = character(), "Construction" = list()))
    expect_error(idf$add("Material" = list(list(1))))
    # invalid comment input format
    expect_error(idf$add("Material" = list(.comment = "a")))
    expect_error(idf$add("Material" = list(.comment = character(0))))
    # mixed named and unnamed
    expect_error(idf$add("Material" = list(name = "rough", "rough")))
    # duplicated field names
    expect_error(idf$add("Material" = list(name = "a", name = "a")))
    # adding existing unique
    expect_error(idf$add("Version" = list(8)))
    expect_silent(
        idf_full <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        ))
    )
    expect_error(idf_full$add("Building" = list()))

    expect_s3_class(
        err <- catch_cnd(idf$add("Building" = list("Bad,Name"))),
        "eplusr_error_validity_check"
    )
    expect_equal(err$data$invalid_character$value_chr, "Bad,Name")
    expect_s3_class(
        err <- catch_cnd(idf$add("Building" = list("Bad;Name"))),
        "eplusr_error_validity_check"
    )
    expect_equal(err$data$invalid_character$value_chr, "Bad;Name")

    # adding empty object
    expect_s3_class(idf$add("Building" = list())[[1L]], "IdfObject")

    # invalid field number
    expect_error(
        idf$add("Output:Variable" = list("a", "b", "c", "d", "e")),
        class = "eplusr_error_invalid_field_index"
    )

    # invalid field names
    # (a) non-extensible classes
    expect_error(
        idf$add("Material" = list(wrong = "Rough")),
        class = "eplusr_error_invalid_field_name"
    )

    # (b) extensible classes
    expect_error(
        idf$add("Schedule:Week:Compact" = list(DayType_List_6 = "day6")),
        class = "eplusr_error_validity_check"
    )
    expect_error(
        idf$add(
            "SurfaceProperty:HeatTransferAlgorithm:SurfaceList" = list(
                Name = "algo",
                Wrong = "Rough"
            )
        ),
        class = "eplusr_error_invalid_field_name"
    )
    expect_error(
        idf$add(
            "SurfaceProperty:HeatTransferAlgorithm:SurfaceList" = list(
                Name = "algo",
                Surface_Name_8 = "Rough"
            )
        ),
        class = "eplusr_error_invalid_field_name"
    )
    expect_error(
        idf$add(
            "Schedule:Week:Compact" = list(
                DayType_List_7 = "day7",
                Schedule_Day_Name_6 = "sch6"
            )
        ),
        class = "eplusr_error_validity_check"
    )
    expect_error(
        idf$add(
            "SurfaceProperty:HeatTransferAlgorithm:SurfaceList" = list(
                Surface_Name_8 = "surf8",
                Surface_Name_20 = "surf20"
            )
        ),
        class = "eplusr_error_invalid_field_name"
    )
    expect_error(
        idf$add(
            "Schedule:Week:Compact" = list(
                DayType_List_8 = "day8",
                Schedule_Day_Name_8 = "sch8"
            )
        ),
        class = "eplusr_error_validity_check"
    )
    expect_equal(
        use_idd(
            LATEST_EPLUS_VER
        )$SurfaceProperty_HeatTransferAlgorithm_SurfaceList$num_fields(),
        8L
    )
    expect_equal(
        use_idd(LATEST_EPLUS_VER)$Schedule_Week_Compact$num_fields(),
        17L
    )

    # incomplete extensible group
    # add all fields with defaults
    expect_equal(
        idf$add(
            "RunPeriod" = list("rp_test_1", 1, 1, NULL, 2, 1),
            .default = TRUE,
            .all = TRUE
        )$rp_test_1$value(),
        list(
            Name = "rp_test_1",
            `Begin Month` = 1L,
            `Begin Day of Month` = 1L,
            `Begin Year` = NA_real_,
            `End Month` = 2L,
            `End Day of Month` = 1L,
            `End Year` = NA_real_,
            `Day of Week for Start Day` = NA_character_,
            `Use Weather File Holidays and Special Days` = "Yes",
            `Use Weather File Daylight Saving Period` = "Yes",
            `Apply Weekend Holiday Rule` = "No",
            `Use Weather File Rain Indicators` = "Yes",
            `Use Weather File Snow Indicators` = "Yes",
            `Treat Weather as Actual` = "No",
            `First Hour Interpolation Starting Values` = "Hour24"
        )
    )
    expect_silent(
        idf$add(
            RunPeriod = list(
                "rp_test_2",
                1,
                1,
                NULL,
                2,
                1,
                .comment = c("Comment for new object 1", "Another comment")
            ),
            RunPeriod = list(
                name = "rp_test_3",
                begin_month = 3,
                begin_day_of_month = 1,
                end_month = 4,
                end_day_of_month = 1,
                .comment = c("Comment for new object 2")
            )
        )
    )
    expect_equal(
        idf$object("rp_test_2")$value(simplify = TRUE),
        c("rp_test_2", "1", "1", NA, "2", "1", NA)
    )
    expect_equal(
        idf$objects("rp_test_3")[[1]]$value(simplify = TRUE),
        c("rp_test_3", "3", "1", NA, "4", "1", NA)
    )
    expect_silent(idf$add(
        runperiod = list(
            name = "rp_test_4",
            begin_month = 5,
            begin_day_of_month = 1,
            end_month = 5,
            end_day_of_month = 31
        )
    ))
    expect_equal(idf$object("rp_test_4")$class_name(), "RunPeriod")

    expect_silent(idf$add(
        runperiod = list(
            name = "rp_test_5",
            begin_month = 6,
            begin_day_of_month = 1,
            end_month = 6,
            end_day_of_month = 30,
            use_weather_file_rain_indicators = TRUE,
            use_weather_file_snow_indicators = FALSE
        )
    ))
    expect_equal(
        idf$object("rp_test_5")$Use_Weather_File_Rain_Indicators,
        "Yes"
    )
    expect_equal(idf$object("rp_test_5")$Use_Weather_File_Snow_Indicators, "No")

    # can stop adding objects if trying to add a object with same name
    expect_error(
        idf$add(RunPeriod = list("rp_test_1", 1, 1, 2, 1)),
        class = "eplusr_error_validity_check"
    )
})
# }}}

# SET {{{
test_that("$set()", {
    skip_on_cran()
    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )

    expect_s3_class(
        err <- catch_cnd(idf$set(..8 = list(name = "rp,test"))),
        "eplusr_error_validity_check"
    )
    expect_equal(err$data$invalid_character$value_chr, "rp,test")

    # set new values and comments
    expect_s3_class(
        idf$set(
            ..8 = list(
                name = "rp_test",
                begin_day_of_month = 2,
                use_weather_file_rain_indicators = "no",
                .comment = c("begin day has been changed.")
            )
        ),
        "IdfObjects"
    )
    expect_equal(idf$RunPeriod$rp_test$Begin_Day_of_Month, 2L)
    expect_equal(idf$RunPeriod$rp_test$Use_Weather_File_Rain_Indicators, "no")
    expect_equal(idf$RunPeriod$rp_test$comment(), "begin day has been changed.")

    # can set default values
    expect_s3_class(
        idf$set(
            rp_test = list(
                use_weather_file_rain_indicators = NULL,
                use_weather_file_snow_indicators = NULL
            )
        ),
        "IdfObjects"
    )
    expect_equal(length(idf$RunPeriod$rp_test$value()), 13)
    expect_equal(idf$RunPeriod$rp_test$Use_Weather_File_Rain_Indicators, "Yes")

    expect_s3_class(
        idf$set(
            rp_test = list(
                use_weather_file_rain_indicators = TRUE,
                use_weather_file_snow_indicators = FALSE
            )
        ),
        "IdfObjects"
    )
    expect_equal(idf$RunPeriod$rp_test$Use_Weather_File_Rain_Indicators, "Yes")
    expect_equal(idf$RunPeriod$rp_test$Use_Weather_File_Snow_Indicators, "No")
    expect_error(
        idf$set(R13LAYER = list(roughness = TRUE)),
        class = "eplusr_error_dots_logical_choice"
    )
    expect_error(
        idf$set(rp_test = list(begin_month = TRUE)),
        class = "eplusr_error_dots_logical_choice"
    )

    expect_silent(idf$add(
        runperiod = list(
            name = "rp_test_vec",
            begin_month = 7,
            begin_day_of_month = 1,
            end_month = 7,
            end_day_of_month = 31
        )
    ))
    expect_s3_class(
        idf$set(
            RunPeriod := list(use_weather_file_rain_indicators = c(TRUE, FALSE))
        ),
        "IdfObjects"
    )
    expect_equal(idf$RunPeriod$rp_test$Use_Weather_File_Rain_Indicators, "Yes")
    expect_equal(
        idf$RunPeriod$rp_test_vec$Use_Weather_File_Rain_Indicators,
        "No"
    )

    expect_s3_class(
        idf$set(
            c("rp_test", "rp_test_vec") := list(
                use_weather_file_rain_indicators = c(FALSE, TRUE)
            )
        ),
        "IdfObjects"
    )
    expect_equal(idf$RunPeriod$rp_test$Use_Weather_File_Rain_Indicators, "No")
    expect_equal(
        idf$RunPeriod$rp_test_vec$Use_Weather_File_Rain_Indicators,
        "Yes"
    )

    # can remove trailing empty fields
    expect_s3_class(
        idf$set(
            rp_test = list(
                use_weather_file_rain_indicators = NULL,
                use_weather_file_snow_indicators = NULL
            ),
            .default = FALSE
        ),
        "IdfObjects"
    )
    expect_equal(length(idf$RunPeriod$rp_test$value()), 11)

    # can keep trailing empty fields
    expect_s3_class(
        idf$set(
            rp_test = list(treat_weather_as_actual = NULL),
            .default = FALSE,
            .empty = TRUE
        ),
        "IdfObjects"
    )
    expect_equal(length(idf$RunPeriod$rp_test$value()), 14)

    # can set all values in a class
    expect_s3_class(
        idf$set(
            runperiod := list(treat_weather_as_actual = NULL),
            material_nomass := list(roughness = "Rough")
        ),
        "IdfObjects"
    )
    expect_equal(idf$Material_NoMass$R13LAYER$Roughness, "Rough")
    expect_equal(idf$Material_NoMass$R31LAYER$Roughness, "Rough")

    # can set multiple objects
    expect_s3_class(
        idf$set(c(12, 13) := list(roughness = c("VeryRough", "Smooth"))),
        "IdfObjects"
    )
    expect_equal(idf$Material_NoMass$R13LAYER$Roughness, "VeryRough")
    expect_equal(idf$Material_NoMass$R31LAYER$Roughness, "Smooth")

    # can update fields using a formula
    res <- c(
        idf$Material_NoMass$R13LAYER$Thermal_Resistance,
        idf$Material_NoMass$R31LAYER$Thermal_Resistance
    )
    expect_s3_class(
        idf$set(Material_NoMass := list(thermal_resistance = ~ . * c(0.5, 2))),
        "IdfObjects"
    )
    expect_equal(
        idf$Material_NoMass$R13LAYER$Thermal_Resistance,
        res[[1L]] * 0.5
    )
    expect_equal(idf$Material_NoMass$R31LAYER$Thermal_Resistance, res[[2L]] * 2)

    therm_abs <- c(
        idf$Material_NoMass$R13LAYER$Thermal_Absorptance,
        idf$Material_NoMass$R31LAYER$Thermal_Absorptance
    )
    solar_abs <- c(
        idf$Material_NoMass$R13LAYER$Solar_Absorptance,
        idf$Material_NoMass$R31LAYER$Solar_Absorptance
    )
    expect_s3_class(
        idf$set(
            Material_NoMass := list(
                thermal_absorptance = ~ . * c(0.5, 1),
                solar_absorptance = ~ . * c(1, 0.5)
            )
        ),
        "IdfObjects"
    )
    expect_equal(
        idf$Material_NoMass$R13LAYER$Thermal_Absorptance,
        therm_abs[[1L]] * 0.5
    )
    expect_equal(
        idf$Material_NoMass$R31LAYER$Thermal_Absorptance,
        therm_abs[[2L]]
    )
    expect_equal(
        idf$Material_NoMass$R13LAYER$Solar_Absorptance,
        solar_abs[[1L]]
    )
    expect_equal(
        idf$Material_NoMass$R31LAYER$Solar_Absorptance,
        solar_abs[[2L]] * 0.5
    )

    # can update fields using a function
    half <- function(x, frac = 0.5) x * frac
    expect_s3_class(
        idf$set(Material_NoMass := list(thermal_resistance = half)),
        "IdfObjects"
    )
    expect_equal(
        idf$Material_NoMass$R13LAYER$Thermal_Resistance,
        res[[1L]] * 0.25
    )
    expect_equal(idf$Material_NoMass$R31LAYER$Thermal_Resistance, res[[2L]])

    expect_error(
        idf$set(Material_NoMass := list(thermal_resistance = ~ . > 0)),
        class = "eplusr_error_dots_update"
    )
    expect_error(
        idf$set(Material_NoMass := list(thermal_resistance = function(x) NULL)),
        class = "eplusr_error_dots_update"
    )
    expect_error(
        idf$set(
            Material_NoMass := list(thermal_resistance = function(x, frac) {
                x * frac
            })
        ),
        class = "eplusr_error_dots_update"
    )
    expect_error(
        idf$set(
            Material_NoMass := list(thermal_resistance = function(x) c(1, 2, 3))
        ),
        class = "eplusr_error_dots_pair_length"
    )
    expect_s3_class(
        idf$set(
            Material_NoMass := list(visible_absorptance = ~NA_real_),
            .default = FALSE,
            .empty = TRUE
        ),
        "IdfObjects"
    )
    expect_true(is.na(idf$Material_NoMass$R13LAYER$Visible_Absorptance))
    expect_true(is.na(idf$Material_NoMass$R31LAYER$Visible_Absorptance))
    expect_error(
        idf$set(Material_NoMass := list(visible_absorptance = ~NA)),
        class = "eplusr_error_dots_update"
    )

    # can handle references
    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "5Zone_Transformer.idf"
        )),
        "Idf"
    )
    expect_s3_class(
        idf$set("Pump:VariableSpeed" := list(c("pump1", "pump2"))),
        "IdfObjects"
    )
    expect_equal(
        idf$"Pump:VariableSpeed"[[1]]$ref_by_object(class = "Branch")[[
            1L
        ]]$Component_1_Object_Type,
        "Pump:VariableSpeed"
    )
})
# }}}

# DROP {{{
test_that("$drop()", {
    skip_on_cran()
    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )

    idf$set(
        R13WALL = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER")
    )
    expect_s3_class(idf$drop(R13WALL = "Layer 2"), "IdfObjects")
    expect_equal(
        idf$Construction$R13WALL$value(),
        list(
            Name = "R13WALL",
            `Outside Layer` = "R13LAYER",
            `Layer 2` = "R31LAYER"
        )
    )

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    idf$set(
        R13WALL = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER")
    )
    expect_s3_class(idf$drop(R13WALL = 3L), "IdfObjects")
    expect_equal(idf$Construction$R13WALL$Layer_2, "R31LAYER")

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    idf$set(
        R13WALL = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER")
    )
    field <- "Layer 2"
    expect_s3_class(idf$drop(R13WALL = field), "IdfObjects")
    expect_equal(idf$Construction$R13WALL$Layer_2, "R31LAYER")

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    idf$set(
        R13WALL = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER")
    )
    expect_s3_class(idf$drop(R13WALL = paste("Layer", 2L)), "IdfObjects")
    expect_equal(idf$Construction$R13WALL$Layer_2, "R31LAYER")

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    idf$set(
        R13WALL = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER")
    )
    expect_s3_class(idf$drop(R13WALL = list("Layer 2")), "IdfObjects")
    expect_equal(idf$Construction$R13WALL$Layer_2, "R31LAYER")

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    idf$set(
        R13WALL = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER")
    )
    expect_s3_class(idf$drop(R13WALL = "Layer 2", .empty = TRUE), "IdfObjects")
    expect_equal(length(idf$Construction$R13WALL$value()), 4L)
    expect_equal(idf$Construction$R13WALL$Layer_2, "R31LAYER")
    expect_true(is.na(idf$Construction$R13WALL$Layer_3))

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    idf$set(
        R13WALL = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER")
    )
    fields <- list(R13WALL = "Layer 2")
    expect_s3_class(idf$drop(fields), "IdfObjects")
    expect_equal(idf$Construction$R13WALL$Layer_2, "R31LAYER")

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    idf$set(
        R13WALL = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER")
    )
    oid <- idf$Construction$R13WALL$id()
    expect_s3_class(
        do.call(idf$drop, setNames(list("Layer 2"), paste0("..", oid))),
        "IdfObjects"
    )
    expect_equal(idf$Construction$R13WALL$Layer_2, "R31LAYER")

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    idf$set(
        R13WALL = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER"),
        ROOF31 = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R13LAYER")
    )
    expect_s3_class(idf$drop(.("R13WALL", "ROOF31") := "Layer 2"), "IdfObjects")
    expect_equal(idf$Construction$R13WALL$Layer_2, "R31LAYER")
    expect_equal(idf$Construction$ROOF31$Layer_2, "R13LAYER")

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    idf$set(
        Construction := list(
            layer_2 = "C5 - 4 IN HW CONCRETE",
            layer_3 = "R31LAYER"
        )
    )
    expect_s3_class(idf$drop(Construction := "Layer 2"), "IdfObjects")
    expect_equal(
        unname(vapply(idf$Construction, function(x) x$Layer_2, character(1L))),
        rep("R31LAYER", 3L)
    )

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    idf$set(
        Construction := list(
            layer_2 = "C5 - 4 IN HW CONCRETE",
            layer_3 = "R31LAYER"
        )
    )
    expect_s3_class(idf$drop(..("Construction") := "Layer 2"), "IdfObjects")
    expect_equal(
        unname(vapply(idf$Construction, function(x) x$Layer_2, character(1L))),
        rep("R31LAYER", 3L)
    )

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    fields <- list(R13WALL = "Layer 2", "Layer 3")
    expect_error(idf$drop(fields), class = "eplusr_error_drop_no_name")
    expect_error(
        idf$drop(MISSING = "Layer 2"),
        class = "eplusr_error_invalid_object_name"
    )
    expect_error(
        idf$drop((1 + 1) := "Layer 2"),
        class = "eplusr_error_drop_ref_lhs"
    )
    expect_error(
        idf$drop(R13WALL = "Layer 2"),
        class = "eplusr_error_drop_missing_field"
    )
    expect_error(
        idf$drop(R13WALL = "Name"),
        class = "eplusr_error_drop_non_extensible"
    )

    idf$set(
        R13WALL = list(layer_2 = "C5 - 4 IN HW CONCRETE", layer_3 = "R31LAYER")
    )
    idd_env <- get_priv_env(idf$definition())$idd_env()
    idf_env <- get_priv_env(idf)$idf_env()
    obj <- get_idf_object(
        idd_env,
        idf_env,
        object = "R13WALL",
        ignore_case = TRUE
    )
    empty_field <- data.table(
        rleid = integer(),
        class_id = integer(),
        class_name = character(),
        object_id = integer(),
        field_id = integer(),
        field_index = integer(),
        field_name = character()
    )
    expect_error(
        drop_idf_fields(idd_env, idf_env, obj, empty_field),
        class = "eplusr_error_drop_no_field"
    )

    field <- get_idf_value(idd_env, idf_env, object = obj$object_id, field = 3L)
    if (has_names(field, "extensible_group")) {
        field[, extensible_group := NULL]
    }
    drop <- drop_idf_fields(idd_env, idf_env, obj, field)
    expect_equal(
        drop$value[object_id == obj$object_id, value_chr],
        c("R13WALL", "R13LAYER", "R31LAYER")
    )
})
# }}}

# DEL {{{
test_that("$del()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    expect_error(idf$del(5L), class = "eplusr_error_del_version")
    expect_error(idf$del(c(1, 2, 1)), class = "eplusr_error_del_same")

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    expect_error(
        idf$del(idf$Material_NoMass[[1]]$id()),
        class = "eplusr_error_del_referenced"
    )
    expect_error(
        idf$del(idf$Building$id()),
        class = "eplusr_error_del_required"
    )

    expect_s3_class(without_checking(idf$del(12, .ref_by = TRUE)), "Idf")
    expect_equal(idf$is_valid_id(c(12, 15)), c(FALSE, TRUE))
    expect_false(idf$object("R13WALL")$is_valid())

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    expect_s3_class(idf$del(12, .ref_by = TRUE, .force = TRUE), "Idf")
    expect_equal(idf$is_valid_id(c(12, 15)), c(FALSE, FALSE))
})
# }}}

# PURGE {{{
test_that("$purge()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    expect_error(idf$purge(1000), class = "eplusr_error_invalid_object_id")
    expect_error(
        idf$purge(class = "AirLoopHVAC"),
        class = "eplusr_error_invalid_class_name"
    )
    expect_error(
        idf$purge(group = "Schedules"),
        class = "eplusr_error_invalid_group_name"
    )

    # can skip non-resource object
    expect_true(idf$purge(5)$is_valid_id(5))

    # can purge not used resource object
    expect_false(idf$purge(4)$is_valid_id(4))

    # can skip if object is still referenced by others
    expect_true(idf$purge(1)$is_valid_id(1))
    expect_true(idf$purge(2)$is_valid_id(2))
    expect_true(all(idf$purge(c(1, 2))$is_valid_id(c(1, 2))))

    # can purge considering input relations
    expect_false(all(idf$purge(c(1, 2, 3))$is_valid_id(c(1, 2, 3))))

    # can purge using input class names
    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    expect_equal(
        idf$purge(class = "Material")$is_valid_id(c(1, 4)),
        c(TRUE, FALSE)
    )
    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    expect_equal(
        idf$purge(class = c("Material", "Construction"))$is_valid_id(c(1, 4)),
        c(TRUE, FALSE)
    )

    # can purge using input class names
    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    expect_equal(
        idf$purge(group = "Surface Construction Elements")$is_valid_id(c(1, 4)),
        c(TRUE, FALSE)
    )

    # can purge using various specifications
    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    expect_equal(
        idf$purge(
            1:5,
            c("Material", "Construction"),
            idf$group_name()
        )$is_valid_id(1:5),
        c(rep(FALSE, 4), TRUE)
    )
})
# }}}

# DUPLICATED {{{
test_that("$duplicated()", {
    skip_on_cran()
    idf_1 <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "5Zone_Transformer.idf"
    ))
    expect_silent(dup <- idf_1$duplicated())
    expect_equal(nrow(dup), 322)
    expect_equal(names(dup), c("class", "id", "name", "duplicate"))
    expect_equal(dup$class, idf_1$class_name(sorted = FALSE))
    expect_equal(dup$id, 1:322)
    expect_equal(dup$name, idf_1$object_name(simplify = TRUE))
    expect_equal(
        dup[!is.na(duplicate), id],
        c(35L, 38L, 42L, 77L, 78L, 152L, 154L, 156L, 158L)
    )
    expect_equal(
        idf_1$duplicated(class = "Schedule:Compact")[!is.na(duplicate), id],
        c(35L, 38L, 42L)
    )
    expect_equal(
        idf_1$duplicated(group = "Schedules")[!is.na(duplicate), id],
        c(35L, 38L, 42L)
    )
})
# }}}

# UNIQUE {{{
test_that("$unique()", {
    skip_on_cran()
    idf_1 <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "5Zone_Transformer.idf"
    ))
    expect_s3_class(idf_1$unique(1, group = "Schedules"), "Idf")
    expect_false(all(idf_1$is_valid_id(c(35, 38, 42))))

    id <- idf_1$object_id(c("Material", "Output:Meter:MeterFileOnly"))
    expect_s3_class(
        idf_1$unique(class = c("Material", "Output:Meter:MeterFileOnly")),
        "Idf"
    )
    expect_equal(
        idf_1$object_id(c("Material", "Output:Meter:MeterFileOnly")),
        id
    )
})
# }}}

# RENAME {{{
test_that("$rename()", {
    skip_on_cran()
    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    expect_s3_class(idf$rename(test = "C5 - 4 IN HW CONCRETE"), "IdfObjects")
    expect_equal(idf$object_name("Material"), list(Material = "test"))
    expect_equal(idf$Construction$FLOOR$Outside_Layer, "test")
})
# }}}

# INSERT {{{
test_that("$insert()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")
    expect_s3_class(
        idf_full <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )

    expect_error(idf$insert(list()), class = "eplusr_error_dots_format")

    expect_s3_class(idf$insert(idf_full$Material_NoMass$R13LAYER), "IdfObjects")
    expect_equal(
        idf$object_name("Material:NoMass", simplify = TRUE),
        "R13LAYER"
    )
    expect_equal(
        idf_full$Material_NoMass$R13LAYER$value(simplify = TRUE),
        c("R13LAYER", "Rough", "2.290965", "0.9", "0.75", "0.75")
    )

    # can skip Version object
    expect_message(with_verbose(idf$insert(idf_full$Version)), "skipped")

    # can remove same object
    expect_error(
        idf$insert(idf$Material_NoMass$R13LAYER, .unique = FALSE),
        class = "eplusr_error_validity_check"
    )
    expect_null(idf$insert(idf$Material_NoMass$R13LAYER))
    expect_null(idf$insert(
        idf$Material_NoMass$R13LAYER,
        idf$Material_NoMass$R13LAYER
    ))

    idf1 <- empty_idf(LATEST_EPLUS_VER)
    idf2 <- empty_idf(LATEST_EPLUS_VER)
    expect_s3_class(
        idf1$add(ScheduleTypeLimits = list("Fraction", 0, 1, "continuous")),
        "IdfObjects"
    )
    expect_s3_class(
        idf2$add(ScheduleTypeLimits = list("Fraction", 0, 1, "Continuous")),
        "IdfObjects"
    )
    expect_null(idf1$insert(idf2$ScheduleTypeLimits$Fraction))
    expect_equal(idf1$object_id()$ScheduleTypeLimits, 2L)
    # can directly insert an Idf
    expect_null(idf1$insert(idf2))
    expect_equal(idf1$object_id(), list(Version = 1L, ScheduleTypeLimits = 2L))
})
# }}}

# SEARCH_VALUE {{{
test_that("$search_value()", {
    skip_on_cran()
    # can create new Idf object from string
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    expect_null(idf$search_value("AAA"))
    expect_equal(
        vapply(idf$search_value("WALL"), function(x) x$id(), integer(1)),
        c(`WALL-1` = 2L, `WALL-1PF` = 3L)
    )
    # Valid IDD class absent from IDF must still abort with invalid_class_name
    expect_error(
        idf$search_value("WALL", class = "Shading:Site:Detailed"),
        class = "eplusr_error_invalid_class_name"
    )
})
# }}}

# REPLACE_VALUE {{{
test_that("$replace_value()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    expect_equal(
        without_checking(vapply(
            idf$replace_value("WALL-1", "WALL-2"),
            function(x) x$id(),
            integer(1)
        )),
        c(`WALL-2` = 2L, `WALL-2PF` = 3L)
    )
})
# }}}

# PASTE {{{
test_that("$paste()", {
    skip_on_cran()
    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    if (!is_windows()) {
        expect_error(idf$paste())
    }

    skip_if_not(is_windows())
    text <- "IDF,BuildingSurface:Detailed,Surface,Wall,R13WALL,ZONE ONE,,Outdoors,,SunExposed,WindExposed,0.5000000,4,0,0,4.572000,0,0,0,15.24000,0,0,15.24000,0,4.572000,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,;"
    writeClipboard(text)
    expect_s3_class(idf$paste()[[1L]], "IdfObject")
    writeClipboard(text)
    expect_null(idf$paste())
})
# }}}

# LOAD {{{
test_that("$load()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can error if trying to add Version
    expect_error(idf$load("Version,8.7;\n"))

    expect_s3_class(idf$load("SimulationControl,no;\n"), "IdfObjects")
    expect_s3_class(idf$SimulationControl, "IdfObject")

    expect_s3_class(
        idf$load(
            c(
                "! some comments;",
                "Material,",
                "    mat,                     !- Name",
                "    MediumSmooth,            !- Roughness",
                "    0.667,                   !- Thickness {m}",
                "    0.5,",
                "    800,",
                "    300;",
                "Construction, const, mat;"
            )
        ),
        "IdfObjects"
    )
    expect_s3_class(idf$Material$mat, "IdfObject")

    expect_s3_class(
        {
            dt <- idf$to_table(class = rep("Material:NoMass", 2), init = TRUE)[,
                by = "id",
                value := c("mat", "Smooth", "0.5")
            ][index == 1L, value := paste(value, 1:2, sep = "_")]
            obj <- idf$load(dt)
        },
        "IdfObjects"
    )
    expect_equal(idf$Material_NoMass$mat_1$Roughness, "Smooth")
    expect_equal(idf$Material_NoMass$mat_2$Roughness, "Smooth")
})
# }}}

# UPDATE {{{
test_that("$update()", {
    skip_on_cran()
    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )

    # can stop if trying to update non-named objects using string
    expect_error(idf$update("SimulationControl, no;\n"))

    expect_s3_class(
        idf$update("Material:NoMass, R13LAYER, Smooth, 2;\n"),
        "IdfObjects"
    )
    expect_equal(idf$Material_NoMass$R13LAYER$Roughness, "Smooth")

    expect_s3_class(
        {
            idf$update(idf$to_table("r13layer")[2][, value := "Rough"])
        },
        "IdfObjects"
    )
    expect_equal(idf$Material_NoMass$R13LAYER$Roughness, "Rough")

    tbl <- idf$SimulationControl$to_table(string_value = FALSE)
    tbl[index == 5L, value := TRUE]
    expect_s3_class(idf$update(tbl[index == 5L]), "IdfObjects")
    expect_equal(
        idf$SimulationControl$Run_Simulation_for_Weather_File_Run_Periods,
        "Yes"
    )
})
# }}}

# VALIDATE {{{
test_that("$validate()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")
    idd_parsed <- get_priv_env(idf$definition())$idd_env()
    cls_id <- idd_parsed$class[
        J(c(
            "Construction",
            "Construction",
            "Construction",
            "BuildingSurface:Detailed"
        )),
        on = "class_name",
        class_id
    ]
    fld_id <- idd_parsed$field[
        data.table(class_id = cls_id, field_index = c(3L, 4L, 5L, 4L)),
        on = c("class_id", "field_index"),
        field_id
    ]

    expect_s3_class(val <- idf$validate(), "IdfValidity")
    expect_equal(val$missing_object, c("Building", "GlobalGeometryRules"))
    expect_equal(nrow(val$duplicate_object), 0)
    expect_equal(nrow(val$conflict_name), 0)
    expect_equal(nrow(val$incomplete_extensible), 0)
    expect_equal(nrow(val$missing_value), 2)
    expect_equal(nrow(val$invalid_autosize), 0)
    expect_equal(nrow(val$invalid_autocalculate), 0)
    expect_equal(nrow(val$invalid_character), 0)
    expect_equal(nrow(val$invalid_numeric), 0)
    expect_equal(nrow(val$invalid_integer), 0)
    expect_equal(nrow(val$invalid_choice), 0)
    expect_equal(nrow(val$invalid_range), 0)
    expect_equal(nrow(val$invalid_reference), 4)
    expect_equal(
        val$invalid_reference,
        data.table(
            object_id = c(2L, 2L, 2L, 3L),
            object_name = c("WALL-1", "WALL-1", "WALL-1", "WALL-1PF"),
            class_id = cls_id,
            class_name = c(
                "Construction",
                "Construction",
                "Construction",
                "BuildingSurface:Detailed"
            ),
            field_id = fld_id,
            field_index = c(3L, 4L, 5L, 4L),
            field_name = c("Layer 2", "Layer 3", "Layer 4", "Zone Name"),
            units = c(
                NA_character_,
                NA_character_,
                NA_character_,
                NA_character_
            ),
            ip_units = c(
                NA_character_,
                NA_character_,
                NA_character_,
                NA_character_
            ),
            type_enum = c(5L, 5L, 5L, 5L),
            value_id = c(12L, 13L, 14L, 18L),
            value_chr = c("PW03", "IN02", "GP01", "PLENUM-1"),
            value_num = c(NA_real_, NA_real_, NA_real_, NA_real_)
        )
    )
})
# }}}

# IS_VALID {{{
test_that("$is_valid()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    expect_false(idf$is_valid())
})
# }}}

# TO_STRING {{{
test_that("$to_string()", {
    skip_on_cran()
    # can get idf in string format
    idf_string <- c(
        "!-Generator eplusr",
        "!-Option OriginalOrderTop",
        "",
        "!-NOTE: All comments with '!-' are ignored by the IDFEditor and are generated automatically.",
        "!-      Use '!' comments if they need to be retained when using the IDFEditor.",
        "",
        "Construction,",
        "    WALL-1,                  !- Name",
        "    WD01;                    !- Outside Layer",
        "",
        "Version,",
        sprintf(
            "    %s;                  !- Version Identifier",
            LATEST_EPLUS_VER
        ),
        ""
    )
    expect_silent(idf_1 <- read_idf(paste0(idf_string, collapse = "\n")))
    expect_equal(idf_1$to_string(format = "new_top"), idf_string)
    expect_equal(
        idf_1$to_string(format = "new_top", field = FALSE),
        c(
            "!-Generator eplusr",
            "!-Option OriginalOrderTop",
            "",
            "!-NOTE: All comments with '!-' are ignored by the IDFEditor and are generated automatically.",
            "!-      Use '!' comments if they need to be retained when using the IDFEditor.",
            "",
            "Construction,",
            "    WALL-1,",
            "    WD01;",
            "",
            "Version,",
            sprintf("    %s;", LATEST_EPLUS_VER),
            ""
        )
    )

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    expect_equal(idf$to_string()[2], "!-Option OriginalOrderTop")
})
# }}}

# TO_TABLE {{{
test_that("$to_table()", {
    skip_on_cran()
    # can get idf in table format
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")
    expect_s3_class(idf$to_table(), "data.table")
    expect_type(idf$to_string(), "character")
    expect_equal(
        idf$to_table(2, unit = TRUE, string_value = TRUE),
        data.table(
            id = 2L,
            name = "WALL-1",
            class = "Construction",
            index = 1:5,
            field = c("Name", "Outside Layer", paste("Layer", 2:4)),
            value = c("WALL-1", "WD01", "PW03", "IN02", "GP01")
        )
    )
    expect_equal(
        idf$to_table(2, unit = FALSE, string_value = FALSE),
        data.table(
            id = 2L,
            name = "WALL-1",
            class = "Construction",
            index = 1:5,
            field = c("Name", "Outside Layer", paste("Layer", 2:4)),
            value = as.list(c("WALL-1", "WD01", "PW03", "IN02", "GP01"))
        )
    )
    set_units <- units::set_units

    expect_equal(
        ignore_attr = TRUE,
        tolerance = 1e-5,
        idf$to_table(1, unit = TRUE, string_value = FALSE),
        data.table(
            id = 1L,
            name = "WD01",
            class = "Material",
            index = 1:9,
            field = idf$definition("Material")$field_name()[1:9],
            value = list(
                "WD01",
                "MediumSmooth",
                set_units(0.0191, m),
                set_units(0.115, W / K / m),
                set_units(513, kg / m^3),
                set_units(1381, J / K / kg),
                0.9,
                0.78,
                0.78
            )
        )
    )
    expect_equal(
        idf$to_table(3, unit = TRUE, string_value = TRUE, group_ext = "group"),
        data.table(
            id = 3L,
            name = "WALL-1PF",
            class = "BuildingSurface:Detailed",
            index = 1:16,
            field = c(
                "Name",
                "Surface Type",
                "Construction Name",
                "Zone Name",
                "Space Name",
                "Outside Boundary Condition",
                "Outside Boundary Condition Object",
                "Sun Exposure",
                "Wind Exposure",
                "View Factor to Ground",
                "Number of Vertices",
                "Vrtx1X-crd|Vrtx1Y-crd|Vrtx1Z-crd",
                "Vrtx2X-crd|Vrtx2Y-crd|Vrtx2Z-crd",
                "Vrtx3X-crd|Vrtx3Y-crd|Vrtx3Z-crd",
                "Vrtx4X-crd|Vrtx4Y-crd|Vrtx4Z-crd",
                "Vrtx5X-crd|Vrtx5Y-crd|Vrtx5Z-crd"
            ),
            value = list(
                "WALL-1PF",
                "WALL",
                "WALL-1",
                "PLENUM-1",
                NA_character_,
                "Outdoors",
                NA_character_,
                "SunExposed",
                "WindExposed",
                "0.5",
                "4",
                c("0", "0", "3"),
                c("0", "0", "2.4"),
                c("30.5", "0", "2.4"),
                c("30.5", "0", "3"),
                rep(NA_character_, 3L)
            )
        )
    )
    expect_equal(
        idf$to_table(3, unit = TRUE, string_value = TRUE, group_ext = "index"),
        data.table(
            id = 3L,
            name = "WALL-1PF",
            class = "BuildingSurface:Detailed",
            index = 1:14,
            field = c(
                "Name",
                "Surface Type",
                "Construction Name",
                "Zone Name",
                "Space Name",
                "Outside Boundary Condition",
                "Outside Boundary Condition Object",
                "Sun Exposure",
                "Wind Exposure",
                "View Factor to Ground",
                "Number of Vertices",
                "Vertex X-coordinate",
                "Vertex Y-coordinate",
                "Vertex Z-coordinate"
            ),
            value = list(
                "WALL-1PF",
                "WALL",
                "WALL-1",
                "PLENUM-1",
                NA_character_,
                "Outdoors",
                NA_character_,
                "SunExposed",
                "WindExposed",
                "0.5",
                "4",
                c("0", "0", "30.5", "30.5", NA_character_),
                c("0", "0", "0", "0", NA_character_),
                c("3", "2.4", "2.4", "3", NA_character_)
            )
        )
    )
    expect_equal(
        ignore_attr = TRUE,
        tolerance = 1e-5,
        idf$to_table(3, unit = TRUE, string_value = FALSE, group_ext = "group"),
        data.table(
            id = 3L,
            name = "WALL-1PF",
            class = "BuildingSurface:Detailed",
            index = 1:16,
            field = c(
                "Name",
                "Surface Type",
                "Construction Name",
                "Zone Name",
                "Space Name",
                "Outside Boundary Condition",
                "Outside Boundary Condition Object",
                "Sun Exposure",
                "Wind Exposure",
                "View Factor to Ground",
                "Number of Vertices",
                "Vrtx1X-crd|Vrtx1Y-crd|Vrtx1Z-crd",
                "Vrtx2X-crd|Vrtx2Y-crd|Vrtx2Z-crd",
                "Vrtx3X-crd|Vrtx3Y-crd|Vrtx3Z-crd",
                "Vrtx4X-crd|Vrtx4Y-crd|Vrtx4Z-crd",
                "Vrtx5X-crd|Vrtx5Y-crd|Vrtx5Z-crd"
            ),
            value = list(
                "WALL-1PF",
                "WALL",
                "WALL-1",
                "PLENUM-1",
                NA_character_,
                "Outdoors",
                NA_character_,
                "SunExposed",
                "WindExposed",
                0.5,
                4,
                list(
                    set_units(0., "m"),
                    set_units(0., "m"),
                    set_units(3., "m")
                ),
                list(
                    set_units(0., "m"),
                    set_units(0., "m"),
                    set_units(2.4, "m")
                ),
                list(
                    set_units(30.5, "m"),
                    set_units(0., "m"),
                    set_units(2.4, "m")
                ),
                list(
                    set_units(30.5, "m"),
                    set_units(0., "m"),
                    set_units(3., "m")
                ),
                rep(list(set_units(NA_real_, "m")), 3L)
            )
        )
    )
    expect_equal(
        ignore_attr = TRUE,
        tolerance = 1e-5,
        idf$to_table(3, unit = TRUE, string_value = FALSE, group_ext = "index"),
        data.table(
            id = 3L,
            name = "WALL-1PF",
            class = "BuildingSurface:Detailed",
            index = 1:14,
            field = c(
                "Name",
                "Surface Type",
                "Construction Name",
                "Zone Name",
                "Space Name",
                "Outside Boundary Condition",
                "Outside Boundary Condition Object",
                "Sun Exposure",
                "Wind Exposure",
                "View Factor to Ground",
                "Number of Vertices",
                "Vertex X-coordinate",
                "Vertex Y-coordinate",
                "Vertex Z-coordinate"
            ),
            value = list(
                "WALL-1PF",
                "WALL",
                "WALL-1",
                "PLENUM-1",
                NA_character_,
                "Outdoors",
                NA_character_,
                "SunExposed",
                "WindExposed",
                0.5,
                4,
                set_units(c(0., 0., 30.5, 30.5, NA_real_), "m"),
                set_units(c(0., 0., 0., 0., NA_real_), "m"),
                set_units(c(3., 2.4, 2.4, 3., NA_real_), "m")
            )
        )
    )
    expect_equal(
        ignore_attr = TRUE,
        tolerance = 1e-5,
        idf$to_table(
            3,
            unit = TRUE,
            string_value = FALSE,
            group_ext = "group",
            wide = TRUE
        ),
        data.table(
            id = 3L,
            name = "WALL-1PF",
            class = "BuildingSurface:Detailed",
            "Name" = "WALL-1PF",
            "Surface Type" = "WALL",
            "Construction Name" = "WALL-1",
            "Zone Name" = "PLENUM-1",
            "Space Name" = NA_character_,
            "Outside Boundary Condition" = "Outdoors",
            "Outside Boundary Condition Object" = NA_character_,
            "Sun Exposure" = "SunExposed",
            "Wind Exposure" = "WindExposed",
            "View Factor to Ground" = 0.5,
            "Number of Vertices" = 4.,
            "Vrtx1X-crd|Vrtx1Y-crd|Vrtx1Z-crd" = list(list(
                set_units(0., "m"),
                set_units(0., "m"),
                set_units(3., "m")
            )),
            "Vrtx2X-crd|Vrtx2Y-crd|Vrtx2Z-crd" = list(list(
                set_units(0., "m"),
                set_units(0., "m"),
                set_units(2.4, "m")
            )),
            "Vrtx3X-crd|Vrtx3Y-crd|Vrtx3Z-crd" = list(list(
                set_units(30.5, "m"),
                set_units(0., "m"),
                set_units(2.4, "m")
            )),
            "Vrtx4X-crd|Vrtx4Y-crd|Vrtx4Z-crd" = list(list(
                set_units(30.5, "m"),
                set_units(0., "m"),
                set_units(3., "m")
            )),
            "Vrtx5X-crd|Vrtx5Y-crd|Vrtx5Z-crd" = list(rep(
                list(set_units(NA_real_, "m")),
                3L
            ))
        )
    )
    expect_equal(
        ignore_attr = TRUE,
        tolerance = 1e-5,
        idf$to_table(
            3,
            unit = TRUE,
            string_value = FALSE,
            group_ext = "index",
            wide = TRUE
        ),
        data.table(
            id = 3L,
            name = "WALL-1PF",
            class = "BuildingSurface:Detailed",
            "Name" = "WALL-1PF",
            "Surface Type" = "WALL",
            "Construction Name" = "WALL-1",
            "Zone Name" = "PLENUM-1",
            "Space Name" = NA_character_,
            "Outside Boundary Condition" = "Outdoors",
            "Outside Boundary Condition Object" = NA_character_,
            "Sun Exposure" = "SunExposed",
            "Wind Exposure" = "WindExposed",
            "View Factor to Ground" = 0.5,
            "Number of Vertices" = 4.,
            "Vertex X-coordinate" = list(set_units(
                c(0., 0., 30.5, 30.5, NA_real_),
                "m"
            )),
            "Vertex Y-coordinate" = list(set_units(
                c(0., 0., 0., 0., NA_real_),
                "m"
            )),
            "Vertex Z-coordinate" = list(set_units(
                c(3., 2.4, 2.4, 3., NA_real_),
                "m"
            ))
        )
    )
})
# }}}

# SAVE {{{
test_that("$save()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")
    expect_error(idf$save(), "not created from local", "eplusr_error")

    unlink(file.path(tempdir(), "test_save.idf"), force = TRUE)
    expect_silent(idf$save(file.path(tempdir(), "test_save.idf")))
    expect_error(idf$save(file.path(tempdir(), "test_save.idf")))
    expect_type(idf$save(overwrite = TRUE), "character")
})
# }}}

# RUN {{{
test_that("$run()", {
    skip_on_cran()
    skip_if_not_integration()
    expect_error(
        read_idf(idftext("idf", LATEST_EPLUS_VER))$save(),
        class = "eplusr_error"
    )
    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    expect_s3_class(job <- idf$run(NULL, tempdir(), echo = FALSE), "EplusJob")

    expect_silent(idf$set(..12 = list(roughness = "smooth")))
    expect_error(idf$run())
    expect_error({
        idf$save(tempfile(fileext = ".idf"))
        idf$run(echo = FALSE)
    })
})
# }}}

# LAST_JOB {{{
test_that("$last_job()", {
    skip_on_cran()
    skip_if_not_integration()
    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    expect_null(idf$last_job())
    expect_s3_class(
        {
            idf$run(NULL, tempdir(), echo = FALSE)
            idf$last_job()
        },
        "EplusJob"
    )
})
# }}}

# GEOMETRY {{{
test_that("$geometry()", {
    skip_on_cran()
    expect_warning(expect_warning(empty_idf(LATEST_EPLUS_VER)$geometry()))
    expect_s3_class(
        read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        ))$geometry(),
        "IdfGeometry"
    )
})
# }}}

# VIEW {{{
test_that("$view()", {
    skip_on_cran()
    skip_on_os("mac")
    expect_warning(
        expect_warning(
            expect_warning(
                v <- empty_idf(LATEST_EPLUS_VER)$view(),
                class = "eplusr_warning_deprecated_fun"
            )
        )
    )
    v$close()

    expect_warning(
        expect_s3_class(
            v <- read_idf(path_eplus_example(
                LATEST_EPLUS_VER,
                "1ZoneUncontrolled.idf"
            ))$view(),
            "IdfViewer"
        ),
        class = "eplusr_warning_deprecated_fun"
    )
    v$close()

    expect_warning(
        expect_s3_class(
            v <- plot(read_idf(path_eplus_example(
                LATEST_EPLUS_VER,
                "1ZoneUncontrolled.idf"
            ))),
            "IdfViewer"
        ),
        class = "eplusr_warning_deprecated_fun"
    )
    v$close()
})
# }}}

# CLONE {{{
test_that("$clone()", {
    skip_on_cran()
    idf1 <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    idf2 <- idf1$clone()
    idf1$set(c(idf1$Zone[[1]]$name()) := list(name = "zone"))
    expect_equal(idf1$Zone[[1]]$Name, "zone")
    expect_equal(idf2$Zone[[1]]$Name, "ZONE ONE")
})
# }}}

# PRINT {{{
test_that("$print()", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")
    expect_output(idf$print())

    # only test on UTF-8 supported platform
    local_reproducible_output(unicode = TRUE)
    skip_if_not(cli::is_utf8_output())
    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    expect_output(idf$print("group"))
    expect_output(idf$print("group", order = FALSE))
    expect_output(idf$print("class"))
    expect_output(idf$print("class", order = FALSE))
    expect_output(idf$print("object"))
    expect_output(idf$print("object", order = FALSE))
    expect_output(idf$print("field"))
    expect_output(idf$print("field", order = FALSE))
})
# }}}

# ADD_OUTPUT {{{
test_that("idf_add_output_*", {
    skip_on_cran()
    expect_true(idf_add_output_sqlite(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    )))

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    expect_true(idf_add_output_sqlite(idf))
    expect_s3_class(idf$set(`Output:SQLite` := list("Simple")), "IdfObjects")
    expect_true(idf_add_output_sqlite(idf))

    idf1 <- idf$clone()
    idf$set(c(idf$Zone[[1]]$name()) := list(name = "zone"))
    expect_equal(idf$Zone[[1]]$Name, "zone")
    expect_equal(idf1$Zone[[1]]$Name, "ZONE ONE")

    expect_false(idf_add_output_vardict(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    )))

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )
    expect_silent(without_checking(
        idf$Output_VariableDictionary[[1L]]$Key_Field <- "wrong"
    ))
    expect_true(idf_add_output_vardict(idf))
    expect_null(idf$Output_VariableDictionary <- NULL)
    expect_true(idf_add_output_vardict(idf))
})
# }}}

# EMPTY IDF {{{
test_that("empty_idf()", {
    skip_on_cran()
    expect_s3_class(idf <- empty_idf(LATEST_EPLUS_VER), "Idf")
})
# }}}

# S3 FORMATTING {{{
test_that("format.Idf, as.character.Idf and etc", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    expect_output(print(idf))

    expect_output(str(idf))

    expect_equal(
        format(idf, comment = FALSE, header = FALSE),
        paste0(idf$to_string(comment = FALSE, header = FALSE), collapse = "\n")
    )

    expect_equal(
        as.character(idf, comment = FALSE, header = FALSE),
        idf$to_string(comment = FALSE, header = FALSE)
    )
})
# }}}

# S3 EQUALITY {{{
test_that("==.Idf and !=.Idf", {
    skip_on_cran()
    expect_s3_class(idf_1 <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")
    expect_s3_class(idf_2 <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    # can check equality
    expect_false(idf_1 == TRUE)
    expect_true(idf_1 == idf_1)
    expect_false(idf_1 == idf_2)
    expect_false(idf_1 != idf_1)
    expect_true(idf_1 != idf_2)
})
# }}}

# S3 SUBSET {{{
test_that("[[.Idf and $.Idf", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")

    expect_s3_class(idf$Version, "IdfObject")

    expect_equal(names(idf[["Material"]]), c("WD01", "WD02"))
    expect_equal(names(idf$Material), c("WD01", "WD02"))
    expect_equal(names(idf[["material"]]), c("WD01", "WD02"))
    expect_equal(names(idf$material), c("WD01", "WD02"))

    expect_null(idf$Wrong)
    expect_null(idf[["Wrong"]])
    expect_error(idf[[1:2]])
    expect_null(idf$Timestep)
    expect_null(idf[["Timestep"]])
})
# }}}

# S3 ASSIGN {{{
test_that("[[<-.Idf and $<-.Idf", {
    skip_on_cran()
    expect_s3_class(idf <- read_idf(idftext("idf", LATEST_EPLUS_VER)), "Idf")
    expect_error(idf$version() <- NULL)
    expect_error(idf$VERSION <- NULL)
    expect_error(idf[[1:2]] <- NULL)
    expect_error(idf[["VERSION"]] <- NULL)

    expect_s3_class(
        idf_1 <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "5Zone_Transformer.idf"
        )),
        "Idf"
    )
    expect_s3_class(idf_2 <- read_idf(idf_1$path()), "Idf")
    expect_silent(without_checking(
        idf_1$BuildingSurface_Detailed <- idf_2$BuildingSurface_Detailed
    ))
    expect_silent(without_checking(
        idf_1[["BuildingSurface:Detailed"]] <- idf_2[[
            "BuildingSurface:Detailed"
        ]]
    ))

    expect_null(without_checking(idf_1$BuildingSurface_Detailed <- NULL))
    expect_silent(without_checking(
        idf_1$BuildingSurface_Detailed <- idf_2$BuildingSurface_Detailed
    ))
    expect_silent(without_checking(idf_1[["BuildingSurface:Detailed"]] <- NULL))
    expect_silent(without_checking(
        idf_1[["BuildingSurface:Detailed"]] <- idf_2[[
            "BuildingSurface:Detailed"
        ]]
    ))

    expect_s3_class(
        idf <- read_idf(path_eplus_example(
            LATEST_EPLUS_VER,
            "1ZoneUncontrolled.idf"
        )),
        "Idf"
    )

    expect_error(idf$SimulationControl <- idf$Timestep)
    expect_error(idf$SimulationControl <- "Timestep, 6;\n")
    expect_error(idf$SimulationControl <- FALSE)

    # UNIQUE-OBJECT CLASS {{{
    expect_silent(idf$Material_NoMass$R13LAYER$Thermal_Absorptance <- 0.5)
    expect_equal(idf$Material_NoMass$R13LAYER$Thermal_Absorptance, 0.5)
    expect_silent(idf$Material_NoMass$R13LAYER[["Thermal Absorptance"]] <- 0.6)
    expect_equal(idf$Material_NoMass$R13LAYER[["Thermal Absorptance"]], 0.6)
    expect_silent(idf$SimulationControl$Do_Zone_Sizing_Calculation <- TRUE)
    expect_equal(idf$SimulationControl$Do_Zone_Sizing_Calculation, "Yes")
    expect_silent(
        idf$SimulationControl[["Do Zone Sizing Calculation"]] <- FALSE
    )
    expect_equal(idf$SimulationControl[["Do Zone Sizing Calculation"]], "No")

    # get data.frame input
    tbl <- idf$SimulationControl$to_table()
    # get string input
    str <- idf$SimulationControl$to_string()
    tbl[5, value := "No"]

    # can replace unique-object class
    expect_s3_class(idf$SimulationControl <- idf$SimulationControl, "IdfObject")
    expect_s3_class(idf$SimulationControl <- tbl, "data.table")
    expect_equal(idf$SimulationControl$to_table()$value[[5]], "No")
    expect_type(idf$SimulationControl <- str, "character")
    expect_equal(idf$SimulationControl$to_table()$value[[5]], "Yes")

    # can remove unique-object class
    expect_error(idf$SimulationControl <- NULL)
    expect_null(without_checking(idf$SimulationControl <- NULL))
    expect_false(idf$is_valid_class("SimulationControl"))
    expect_null(idf$SimulationControl)

    # can insert unique-object class
    expect_silent(idf$SimulationControl <- tbl)
    expect_true(idf$is_valid_class("SimulationControl"))
    expect_silent(idf$SimulationControl <- str)
    expect_true(idf$is_valid_class("SimulationControl"))
    # }}}

    # NORMAL CLASS {{{
    # get data.frame input
    tbl <- idf$to_table(class = "Material")
    tbl[3, value := "0.2"]
    # get string input
    str <- idf$to_string(class = "Material", header = FALSE)

    # can replace class
    expect_silent(idf$Material <- tbl)
    expect_equal(idf$to_table(class = "Material")$value[[3]], "0.2")
    expect_silent(idf$Material <- str)
    expect_equal(idf$to_table(class = "Material")$value[[3]], "0.1014984")

    # can remove class
    expect_error(idf$Material <- NULL, class = "eplusr_error_del_referenced")
    eplusr_option(validate_level = {
        chk <- level_checks("final")
        chk$reference <- FALSE
        chk
    })
    expect_silent(idf$Material <- NULL)
    expect_false(idf$is_valid_class("Material"))
    expect_null(idf$Material)

    # can insert class
    expect_silent(idf$Material <- tbl)
    expect_true(idf$is_valid_class("Material"))
    expect_silent(idf$Material <- NULL)
    expect_silent(idf$Material <- str)
    eplusr_option(validate_level = "final")

    # can directly insert objects from other idf
    idf_1 <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "5Zone_Transformer.idf"
    ))
    expect_silent(without_checking(
        idf$BuildingSurface_Detailed <- idf_1$BuildingSurface_Detailed
    ))
    idf_1 <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "5Zone_Transformer.idf"
    ))
    idf_2 <- read_idf(idf_1$path())
    expect_silent(without_checking(
        idf_1$BuildingSurface_Detailed <- idf_2$BuildingSurface_Detailed
    ))
    # }}}
})
# }}}

# READ-ONLY INSPECTION INVARIANTS {{{
test_that("Idf inspection and print helpers are strictly read-only on core tables", {
    skip_on_cran()
    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    priv <- get_priv_env(idf)
    idf_env <- priv$idf_env()
    idd_env <- priv$idd_env()

    setattr(idf_env$object, "index", NULL)
    setattr(idf_env$value, "index", NULL)
    setattr(idf_env$reference, "index", NULL)
    setattr(idd_env$class, "index", NULL)
    setattr(idd_env$group, "index", NULL)

    obj_names0 <- copy(names(idf_env$object))
    val_names0 <- copy(names(idf_env$value))
    ref_names0 <- copy(names(idf_env$reference))
    obj_ids0 <- copy(idf_env$object$object_id)
    val_ids0 <- copy(idf_env$value$value_id)
    val_chr0 <- copy(idf_env$value$value_chr)

    # Group & class name inspection
    expect_type(idf$group_name(all = FALSE, sorted = TRUE), "character")
    expect_type(idf$group_name(all = FALSE, sorted = FALSE), "character")
    expect_type(idf$group_name(all = TRUE), "character")
    expect_type(
        idf$class_name(all = FALSE, sorted = TRUE, by_group = FALSE),
        "character"
    )
    expect_type(
        idf$class_name(all = FALSE, sorted = TRUE, by_group = TRUE),
        "list"
    )
    expect_type(idf$class_name(all = FALSE, sorted = FALSE), "character")
    expect_type(idf$class_name(all = TRUE, by_group = TRUE), "list")
    expect_equal(length(idf$class_name(sorted = FALSE)), nrow(idf_env$object))

    # Validation & unique/group object getters (both success and error paths)
    expect_true(idf$is_valid_group("Simulation Parameters"))
    expect_true(idf$is_valid_class("Building"))
    expect_true(idf$is_valid_name("ZONE ONE"))
    expect_s3_class(idf$object_unique("Building"), "IdfObject")
    expect_error(idf$object_unique("Material"))
    grp_objs <- idf$objects_in_group("Simulation Parameters")
    expect_true(length(grp_objs) > 0L)
    expect_error(
        idf$objects_in_group("NotAGroup"),
        class = "eplusr_error_invalid_group_name"
    )
    expect_error(
        idf$objects_in_group("Compliance Objects"),
        class = "eplusr_error_invalid_group_name"
    )

    # Print across all 4 zoom modes (group, class, object, field) & order flags
    for (zm in c("group", "class", "object", "field")) {
        expect_output(idf$print(zoom = zm, order = FALSE))
        expect_output(idf$print(zoom = zm, order = TRUE))
    }

    # Strictly read-only: schemas, indices, row order, and values untouched
    expect_identical(names(idf_env$object), obj_names0)
    expect_identical(names(idf_env$value), val_names0)
    expect_identical(names(idf_env$reference), ref_names0)
    expect_identical(idf_env$object$object_id, obj_ids0)
    expect_identical(idf_env$value$value_id, val_ids0)
    expect_identical(idf_env$value$value_chr, val_chr0)
    expect_null(attr(idf_env$object, "index"))
    expect_null(attr(idf_env$value, "index"))
    expect_null(attr(idf_env$reference, "index"))
    expect_null(attr(idd_env$class, "index"))
    expect_null(attr(idd_env$group, "index"))
})

test_that("CoW $clone(deep = TRUE) shares tables and isolates bidirectional mutations", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    src <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    src_env <- get_priv_env(src)$idf_env()
    # Warm cache before cloning so .idf_cache is shared too
    c_src <- get_idf_cache(src_env)

    cl <- src$clone(deep = TRUE)
    cl_env <- get_priv_env(cl)$idf_env()

    # Tables and cache are shared immediately after deep clone
    expect_identical(
        data.table::address(cl_env$object),
        data.table::address(src_env$object)
    )
    expect_identical(
        data.table::address(cl_env$value),
        data.table::address(src_env$value)
    )
    expect_identical(
        data.table::address(cl_env$reference),
        data.table::address(src_env$reference)
    )
    expect_true(isTRUE(idf_state_get(src_env)$shared_obj))
    expect_true(isTRUE(idf_state_get(cl_env)$shared_obj))
    expect_identical(get_idf_cache(cl_env), c_src)

    # 1. $comment() on clone detaches ONLY object table; value & reference stay shared
    cl_cmt <- src$clone(deep = TRUE)
    cl_cmt_env <- get_priv_env(cl_cmt)$idf_env()
    cl_cmt$object("R13LAYER")$comment("clone only comment")
    expect_false(identical(
        data.table::address(cl_cmt_env$object),
        data.table::address(src_env$object)
    ))
    expect_identical(
        data.table::address(cl_cmt_env$value),
        data.table::address(src_env$value)
    )
    expect_identical(
        data.table::address(cl_cmt_env$reference),
        data.table::address(src_env$reference)
    )
    expect_identical(cl_cmt$object("R13LAYER")$comment(), "clone only comment")
    expect_null(src$object("R13LAYER")$comment())

    # 2. Numeric $set() on clone detaches ONLY value table; object & reference stay shared
    cl_set <- src$clone(deep = TRUE)
    cl_set_env <- get_priv_env(cl_set)$idf_env()
    orig_r <- src$object("R13LAYER")$Thermal_Resistance
    cl_set$set(R13LAYER = list(Thermal_Resistance = 3.5))
    expect_identical(
        data.table::address(cl_set_env$object),
        data.table::address(src_env$object)
    )
    expect_false(identical(
        data.table::address(cl_set_env$value),
        data.table::address(src_env$value)
    ))
    expect_identical(
        data.table::address(cl_set_env$reference),
        data.table::address(src_env$reference)
    )
    expect_equal(cl_set$object("R13LAYER")$Thermal_Resistance, 3.5)
    expect_equal(src$object("R13LAYER")$Thermal_Resistance, orig_r)

    # 3. $rename() on clone detaches object & value, keeps reference shared, never affects source
    cl_ren <- src$clone(deep = TRUE)
    cl_ren_env <- get_priv_env(cl_ren)$idf_env()
    cl_ren$rename(R13_CLONE = "R13LAYER")
    expect_false(identical(
        data.table::address(cl_ren_env$object),
        data.table::address(src_env$object)
    ))
    expect_false(identical(
        data.table::address(cl_ren_env$value),
        data.table::address(src_env$value)
    ))
    expect_identical(
        data.table::address(cl_ren_env$reference),
        data.table::address(src_env$reference)
    )
    expect_true(cl_ren$is_valid_name("R13_CLONE"))
    expect_false(src$is_valid_name("R13_CLONE"))
    expect_true(src$is_valid_name("R13LAYER"))
    expect_identical(cl_ren$object("R13WALL")$Outside_Layer, "R13_CLONE")
    expect_identical(src$object("R13WALL")$Outside_Layer, "R13LAYER")

    # 4. $add(), $dup(), $del(), $update(), $load() on clone never mutate source
    n_src0 <- src$object_num()
    cl_ops <- src$clone(deep = TRUE)
    cl_ops$add(Material_NoMass = list("MAT_ADD", "Rough", 1.5))
    cl_ops$dup(MAT_DUP = "MAT_ADD")
    cl_ops$update(data.table::data.table(
        id = cl_ops$object("MAT_ADD")$id(),
        class = "Material:NoMass",
        index = 3L,
        value = "2.5"
    ))
    cl_ops$load("Material:NoMass, MAT_LOAD, Smooth, 1.8;")
    cl_ops$del("MAT_DUP")
    expect_identical(src$object_num(), n_src0)
    expect_false(src$is_valid_name("MAT_ADD"))
    expect_false(src$is_valid_name("MAT_LOAD"))
    expect_equal(cl_ops$object("MAT_ADD")$Thermal_Resistance, 2.5)
    expect_true(cl_ops$is_valid_name("MAT_LOAD"))

    # 5. Bidirectional: mutating SOURCE after clone NEVER mutates clone
    src2 <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    cl2 <- src2$clone(deep = TRUE)
    src2$set(R13LAYER = list(Thermal_Resistance = 9.9))
    src2$rename(FLOOR_SRC = "FLOOR")
    src2$object("R13LAYER")$comment("src mutated")
    src2$add(Material_NoMass = list("SRC_ONLY", "Rough", 1.1))
    expect_equal(cl2$object("R13LAYER")$Thermal_Resistance, orig_r)
    expect_true(cl2$is_valid_name("FLOOR"))
    expect_false(cl2$is_valid_name("FLOOR_SRC"))
    expect_null(cl2$object("R13LAYER")$comment())
    expect_false(cl2$is_valid_name("SRC_ONLY"))

    # 6. IdfScheduleCompact mutation on clone does not affect source
    sch_src <- empty_idf(LATEST_EPLUS_VER)
    sch_src$add(ScheduleTypeLimits = list("Any"))
    s0 <- schedule_compact(sch_src, "SchA", new = TRUE)
    s0$type_limits("Any")
    s0$set(alldays = list(..24 = 1.0))
    sch_cl <- sch_src$clone(deep = TRUE)
    s1 <- schedule_compact(sch_cl, "SchA")
    s1$set(alldays = list(..24 = 0.25))
    expect_equal(schedule_compact(sch_src, "SchA")$extract()$value, 1.0)
    expect_equal(schedule_compact(sch_cl, "SchA")$extract()$value, 0.25)

    # 7. ParametricJob$apply_measure() leaves seed untouched with CoW clones
    f_seed <- tempfile(fileext = ".idf")
    on.exit(unlink(f_seed), add = TRUE)
    src$save(f_seed, overwrite = TRUE, copy_external = FALSE)
    param <- param_job(f_seed, NULL)
    set_r <- function(idf, r) {
        idf$set(R13LAYER = list(Thermal_Resistance = r))
        idf
    }
    param$apply_measure(set_r, r = c(2.0, 4.0))
    expect_equal(param$seed()$object("R13LAYER")$Thermal_Resistance, orig_r)
    models <- param$models()
    expect_equal(models[[1L]]$object("R13LAYER")$Thermal_Resistance, 2.0)
    expect_equal(models[[2L]]$object("R13LAYER")$Thermal_Resistance, 4.0)
})

test_that("get_idf_table(wide = TRUE, string_value = FALSE) preserves distinct objects and types", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    # 1. Multiple objects sharing rleid (dt_order = NULL) across same or different classes never collapse into 1 row
    idd_env <- get_priv_env(idf)$idd_env()
    idf_env <- get_priv_env(idf)$idf_env()
    w_cls_typed <- get_idf_table(
        idd_env,
        idf_env,
        class = "Material:NoMass",
        wide = TRUE,
        string_value = FALSE
    )
    w_cls_str <- get_idf_table(
        idd_env,
        idf_env,
        class = "Material:NoMass",
        wide = TRUE,
        string_value = TRUE
    )
    expect_equal(nrow(w_cls_typed), 2L)
    expect_equal(w_cls_typed$id, w_cls_str$id)

    w_multi_typed <- idf$to_table(
        class = c("Material:NoMass", "Zone"),
        force = TRUE,
        wide = TRUE,
        string_value = FALSE
    )
    w_multi_str <- idf$to_table(
        class = c("Material:NoMass", "Zone"),
        force = TRUE,
        wide = TRUE,
        string_value = TRUE
    )
    expect_equal(nrow(w_multi_typed), nrow(w_multi_str))
    expect_equal(w_multi_typed$id, w_multi_str$id)
    expect_equal(w_multi_typed$class, w_multi_str$class)

    # 2. SI and IP unit wide conversion + init = TRUE wide
    w_si <- idf$to_table(
        class = "Material:NoMass",
        wide = TRUE,
        string_value = FALSE,
        unit = TRUE
    )
    expect_s3_class(w_si[["Thermal Resistance"]], "units")
    w_ip <- with_option(
        list(view_in_ip = TRUE),
        idf$to_table(
            class = "Material:NoMass",
            wide = TRUE,
            string_value = FALSE,
            unit = TRUE
        )
    )
    expect_s3_class(w_ip[["Thermal Resistance"]], "units")
    w_init <- idf$to_table(
        class = c("Material:NoMass", "Material:NoMass"),
        init = TRUE,
        wide = TRUE,
        string_value = FALSE
    )
    expect_equal(nrow(w_init), 2L)

    # 3. Mixed numeric + autosize column (with and without unit = TRUE) and integer truncation warning
    idf_mix <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    idf_mix$Zone[[1L]]$Ceiling_Height <- 3.0
    idf_mix$add(Zone = list("Z2", 0, 0, 0, 0, 1, 1, "autocalculate"))
    w_mix <- idf_mix$to_table(class = "Zone", wide = TRUE, string_value = FALSE)
    expect_equal(nrow(w_mix), 2L)
    expect_identical(w_mix[["Ceiling Height"]], c("3", "autocalculate"))
    w_mix_u <- idf_mix$to_table(
        class = "Zone",
        wide = TRUE,
        string_value = FALSE,
        unit = TRUE
    )
    expect_s3_class(w_mix_u[["Ceiling Height"]], "units")
    without_checking(idf_mix$Timestep$set(number_of_timesteps_per_hour = 4.5))
    expect_warning(
        idf_mix$to_table(class = "Timestep", wide = TRUE, string_value = FALSE),
        class = "eplusr_warning_warning_value_int_trunc"
    )
})

test_that("idf$set() fast multi-object/broadcast paths and idf$update() data.frame fast path parity", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    id_r13 <- idf$object("R13LAYER")$id()
    id_r31 <- idf$object("R31LAYER")$id()
    id_sc <- idf$SimulationControl$id()

    # 1. Multi-object idf$set() with named, ..N, positional, .comment, logical, integer, NULL, formula updater, and .()
    do.call(
        idf$set,
        stats::setNames(
            list(
                list(
                    .comment = "cmt_r13",
                    Roughness = "Smooth",
                    ..3 = ~ . * 2,
                    Thermal_Absorptance = NULL
                ),
                list(.comment = "cmt_r31", "R31LAYER", "Rough", 6L)
            ),
            c("R13LAYER", paste0("..", id_r31))
        )
    )
    expect_identical(idf$object(id_r13)$comment(), "cmt_r13")
    expect_identical(idf$object(id_r13)$Roughness, "Smooth")
    expect_equal(
        idf$object(id_r13)$Thermal_Resistance,
        2.290965 * 2,
        tolerance = 1e-5
    )
    expect_identical(idf$object(id_r31)$comment(), "cmt_r31")
    expect_equal(idf$object(id_r31)$Thermal_Resistance, 6)

    # Logical scalar in multi-object idf$set() and class broadcast with .()
    do.call(
        idf$set,
        stats::setNames(
            list(
                list(do_zone_sizing_calculation = TRUE),
                list(Thermal_Resistance = 3.25)
            ),
            c(paste0("..", id_sc), "R13LAYER")
        )
    )
    expect_identical(idf$SimulationControl$Do_Zone_Sizing_Calculation, "Yes")
    expect_equal(idf$object(id_r13)$Thermal_Resistance, 3.25)
    idf$set(Material_NoMass := .(Roughness = "VeryRough"))
    expect_identical(
        idf$Material_NoMass$value("Roughness", simplify = TRUE),
        c(R13LAYER = "VeryRough", R31LAYER = "VeryRough")
    )

    # 2. idf$update() with multiple data.frames, list value column (NULL, logical, numeric, blank), and error paths
    dt1 <- data.table::data.table(
        id = c(id_r13, id_r31),
        class = c("Material:NoMass", "Material:NoMass"),
        index = c(3L, 4L),
        value = c("4.5", " ")
    )
    dt2 <- data.table::data.table(
        id = c(id_sc, id_sc),
        class = c("SimulationControl", "SimulationControl"),
        index = c(1L, 2L),
        value = list(FALSE, NULL)
    )
    idf$update(dt1, dt2)
    expect_equal(idf$object(id_r13)$Thermal_Resistance, 4.5)
    expect_identical(idf$SimulationControl$Do_Zone_Sizing_Calculation, "No")

    # idf$update() error checks on patch_idf_update_df()
    expect_error(
        idf$update(data.table::data.table(
            id = c(id_r13, id_r13),
            class = "Material:NoMass",
            index = c(3L, 3L),
            value = c("1", "2")
        )),
        class = "eplusr_error_dots_format"
    )
    expect_error(
        idf$update(data.table::data.table(
            id = id_r13,
            class = "NoSuchClass",
            index = 3L,
            value = "1"
        )),
        class = "eplusr_error_dots_format"
    )
    expect_error(
        idf$update(data.table::data.table(
            id = 99999L,
            class = "Material:NoMass",
            index = 3L,
            value = "1"
        )),
        class = "eplusr_error_dots_format"
    )
    expect_error(
        idf$update(data.table::data.table(
            id = id_r13,
            class = "Material",
            index = 3L,
            value = "1"
        )),
        class = "eplusr_error_dots_format"
    )
    expect_error(
        idf$update(data.table::data.table(
            id = id_r13,
            class = "Material:NoMass",
            index = 0L,
            value = "1"
        )),
        class = "eplusr_error_dots_format"
    )
    expect_error(
        idf$update(data.table::data.table(
            id = id_r13,
            class = "Material:NoMass",
            index = 99L,
            value = "1"
        )),
        class = "eplusr_error_dots_format"
    )
})

test_that("$duplicated() shared canonical tuple hashing parity and edge cases", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    # Helper matching legacy dcast() behavior for strict parity verification
    legacy_duplicated_idf_object <- function(idd_env, idf_env, dt_object) {
        out <- data.table::copy(dt_object)
        if (!nrow(out)) {
            data.table::set(out, NULL, "unique_object_id", integer(0L))
            return(out)
        }
        dt_value <- data.table::copy(idf_env$value)[
            data.table::J(out$object_id),
            on = "object_id"
        ]
        add_field_property(idd_env, dt_value, c("field_index", "src_enum"))
        add_joined_cols(out, dt_value, "object_id", "class_id")
        data.table::set(
            dt_value,
            NULL,
            "value_chr_lower",
            tolower(dt_value$value_chr)
        )
        data.table::set(dt_value, NULL, "is_resource", FALSE)
        cls_rsrc <- dt_value[
            field_index == 1L & src_enum > IDDFIELD_SOURCE$none,
            unique(class_id)
        ]
        if (length(cls_rsrc)) {
            dt_value[
                data.table::J(cls_rsrc),
                on = "class_id",
                is_resource := TRUE
            ]
        }
        dup <- data.table::rbindlist(lapply(
            split(
                dt_value[,
                    .SD,
                    .SDcols = c(
                        "class_id",
                        "object_id",
                        "field_index",
                        "value_chr_lower",
                        "is_resource"
                    )
                ],
                by = "class_id"
            ),
            function(d) {
                dd <- data.table::dcast(
                    d,
                    class_id + object_id ~ field_index,
                    value.var = "value_chr_lower"
                )
                dd[,
                    list(
                        class_id = class_id[[1L]],
                        object_id = object_id[[1L]],
                        object_id_dup = list(object_id[-1L])
                    ),
                    by = c(setdiff(
                        names(dd),
                        c("class_id", "object_id", "1"[d$is_resource[[1L]]])
                    ))
                ][,
                    list(class_id, object_id, object_id_dup)
                ]
            }
        ))[, lapply(.SD, unlist), by = c("class_id", "object_id")]
        data.table::set(out, NULL, "unique_object_id", NA_integer_)
        out[
            dup,
            on = c("object_id" = "object_id_dup"),
            unique_object_id := i.object_id
        ]
        out
    }

    # 1. Exact parity on 5Zone_Transformer.idf + zero secondary index mutation
    idf_5z <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "5Zone_Transformer.idf"
    ))
    idd_5z <- get_priv_env(idf_5z)$idd_env()
    env_5z <- get_priv_env(idf_5z)$idf_env()
    data.table::setattr(env_5z$value, "index", NULL)
    obj_5z <- get_idf_object(idd_5z, env_5z)
    got_5z <- duplicated_idf_object(idd_5z, env_5z, data.table::copy(obj_5z))
    exp_5z <- legacy_duplicated_idf_object(idd_5z, env_5z, obj_5z)
    expect_identical(got_5z, exp_5z)
    expect_null(attr(env_5z$value, "index", exact = TRUE))

    # 2. Edge cases: case-insensitivity, numeric equivalence (via R numeric canonicalization),
    #    trailing defaults/NAs, 3+ duplicates in one group, resource vs non-resource, empty/single object
    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    # Add two resource duplicates of R13LAYER with different case, numeric 2.290965 vs 2.2909650, and trailing NA vs omitted
    m1 <- idf$add(
        Material_NoMass = list(
            Name = "R13_CASE_DUP",
            Roughness = "rough",
            Thermal_Resistance = 2.290965,
            Thermal_Absorptance = 0.9,
            Solar_Absorptance = 0.75,
            Visible_Absorptance = 0.75
        )
    )
    m2 <- idf$add(
        Material_NoMass = list(
            Name = "R13_TRAIL_NA",
            Roughness = "ROUGH",
            Thermal_Resistance = 2.2909650,
            Thermal_Absorptance = 0.90,
            Solar_Absorptance = 0.750,
            Visible_Absorptance = 0.75
        ),
        .all = TRUE
    )
    id_orig <- idf$object("R13LAYER")$id()
    dup_mat <- idf$duplicated(class = "Material:NoMass")
    expect_identical(
        dup_mat[id %in% c(id_orig, m1[[1L]]$id(), m2[[1L]]$id()), duplicate],
        c(NA_integer_, id_orig, id_orig)
    )

    # Non-resource class: differing field 1 is NOT a duplicate; identical case-insensitive fields ARE duplicates
    ov1 <- idf$add(
        Output_Variable = list("*", "Custom Unique Output Variable", "Hourly")
    )
    ov2 <- idf$add(
        Output_Variable = list("*", "custom unique output variable", "hourly")
    )
    ov3 <- idf$add(
        Output_Variable = list(
            "ZONE ONE",
            "Custom Unique Output Variable",
            "Hourly"
        )
    )
    dup_ov <- idf$duplicated(class = "Output:Variable")
    expect_identical(dup_ov[id == ov2[[1L]]$id(), duplicate], ov1[[1L]]$id())
    expect_true(is.na(dup_ov[id == ov3[[1L]]$id(), duplicate]))

    # Empty and single-object dt_object edge cases + duplicate object_id in dt_object
    idd_e <- get_priv_env(idf)$idd_env()
    idf_e <- get_priv_env(idf)$idf_env()
    emp_obj <- get_idf_object(idd_e, idf_e)[0L]
    expect_identical(
        duplicated_idf_object(idd_e, idf_e, emp_obj)$unique_object_id,
        integer(0L)
    )
    one_obj <- get_idf_object(idd_e, idf_e)[1L]
    expect_identical(
        duplicated_idf_object(idd_e, idf_e, one_obj)$unique_object_id,
        NA_integer_
    )
    dup_in <- get_idf_object(
        idd_e,
        idf_e,
        object = c(id_orig, m1[[1L]]$id(), m1[[1L]]$id())
    )
    expect_identical(
        duplicated_idf_object(idd_e, idf_e, dup_in)$unique_object_id,
        c(NA_integer_, id_orig, id_orig)
    )

    # Empty-value synthetic objects in same class (all NA values -> match on empty signature)
    syn_env <- list(
        object = data.table::data.table(
            object_id = c(1L, 2L),
            class_id = c(2L, 2L)
        ),
        value = idf_e$value[0L],
        reference = idf_e$reference[0L]
    )
    syn_res <- duplicated_idf_object(
        idd_e,
        syn_env,
        data.table::copy(syn_env$object)
    )
    expect_identical(syn_res$unique_object_id, c(NA_integer_, 1L))

    # Full parity on HospitalLowEnergy.idf when available
    hosp <- path_eplus_example(LATEST_EPLUS_VER, "HospitalLowEnergy.idf")
    if (file.exists(hosp)) {
        idf_h <- read_idf(hosp)
        idd_h <- get_priv_env(idf_h)$idd_env()
        env_h <- get_priv_env(idf_h)$idf_env()
        obj_h <- get_idf_object(idd_h, env_h)
        expect_identical(
            duplicated_idf_object(idd_h, env_h, data.table::copy(obj_h)),
            legacy_duplicated_idf_object(idd_h, env_h, obj_h)
        )
    }
})

test_that("unified idf_set_fast() handles multi-broadcast, mixed, extensible, comment-only, and comment semantics", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    idd_env <- get_priv_env(idf)$idd_env()
    idf_env <- get_priv_env(idf)$idf_env()
    id_r13 <- idf$object("R13LAYER")$id()
    id_r31 <- idf$object("R31LAYER")$id()
    id_sc <- idf$SimulationControl$id()

    # 1. Multiple Class := list(...) broadcasts run directly through idf_set_fast() (non-NULL)
    expr_multi_cls <- quote(alist(
        Material_NoMass := list(
            Roughness = c("Smooth", "Rough"),
            Thermal_Resistance = ~ . * c(1.5, 0.5)
        ),
        SimulationControl := .(do_zone_sizing_calculation = TRUE)
    ))
    fast_mc <- idf_set_fast(idd_env, idf_env, eval(expr_multi_cls))
    expect_false(is.null(fast_mc))
    r13_before <- idf$object(id_r13)$Thermal_Resistance
    r31_before <- idf$object(id_r31)$Thermal_Resistance
    idf$set(
        Material_NoMass := list(
            Roughness = c("Smooth", "Rough"),
            Thermal_Resistance = ~ . * c(1.5, 0.5)
        ),
        SimulationControl := .(do_zone_sizing_calculation = TRUE)
    )
    expect_identical(idf$object(id_r13)$Roughness, "Smooth")
    expect_identical(idf$object(id_r31)$Roughness, "Rough")
    expect_equal(
        idf$object(id_r13)$Thermal_Resistance,
        r13_before * 1.5,
        tolerance = 1e-6
    )
    expect_equal(
        idf$object(id_r31)$Thermal_Resistance,
        r31_before * 0.5,
        tolerance = 1e-6
    )
    expect_identical(idf$SimulationControl$Do_Zone_Sizing_Calculation, "Yes")

    # 2. Mixed Class := list(...) + named object + comment-only edit in a single idf$set() fast call
    bldg_id <- idf$Building$id()
    bldg_key <- paste0("..", bldg_id)
    expr_mixed <- c(
        as.list(quote(alist(
            Material_NoMass := list(.comment = c("mat line 1", "mat line 2"))
        ))[-1L]),
        stats::setNames(
            list(quote(list(.comment = "bldg cmt", North_Axis = 15))),
            bldg_key
        )
    )
    expect_false(is.null(idf_set_fast(
        idd_env,
        get_priv_env(idf)$idf_env(),
        expr_mixed
    )))
    do.call(
        idf$set,
        c(
            list(quote(
                Material_NoMass := list(
                    .comment = c("mat line 1", "mat line 2")
                )
            )),
            stats::setNames(
                list(list(.comment = "bldg cmt", North_Axis = 15)),
                bldg_key
            )
        )
    )
    expect_identical(
        idf$object(id_r13)$comment(),
        c("mat line 1", "mat line 2")
    )
    expect_identical(
        idf$object(id_r31)$comment(),
        c("mat line 1", "mat line 2")
    )
    expect_identical(idf$Building$comment(), "bldg cmt")
    expect_equal(idf$Building$North_Axis, 15)

    # Single comment-only edit and comment-clearing semantics of Idf$set() vs IdfObjects$set()
    expect_false(is.null(idf_set_fast(
        idd_env,
        get_priv_env(idf)$idf_env(),
        quote(alist(R13LAYER = list(.comment = "only cmt")))[-1L]
    )))
    idf$set(R13LAYER = list(.comment = "only cmt"))
    expect_identical(idf$object(id_r13)$comment(), "only cmt")
    expect_identical(idf$object(id_r13)$Roughness, "Smooth")
    # Omitting .comment in Idf$set() clears existing comment (clear_comment = TRUE)
    idf$set(R13LAYER = list(Roughness = "MediumSmooth"))
    expect_null(idf$object(id_r13)$comment())
    # Multi-object Idf$set() where one has .comment and one omits it: omitted one is cleared
    idf$set(
        R13LAYER = list(.comment = "keep_me"),
        R31LAYER = list(.comment = "clear_me")
    )
    idf$set(
        R13LAYER = list(.comment = "still_here"),
        R31LAYER = list(Roughness = "Smooth")
    )
    expect_identical(idf$object(id_r13)$comment(), "still_here")
    expect_null(idf$object(id_r31)$comment())
    # IdfObjects$set() preserves existing comments when .comment is omitted (clear_comment = FALSE)
    mats <- idf$objects_in_class("Material:NoMass")
    mats$set(.comment = "preserved_cmt")
    mats$set(Roughness = "Rough")
    expect_identical(idf$object(id_r13)$comment(), "preserved_cmt")
    expect_identical(idf$object(id_r31)$comment(), "preserved_cmt")

    # Comment-only / empty Idf$set(..., .default = TRUE) fills existing blank fields with IDD defaults
    idf_def <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    m_def1 <- idf_def$add(
        Material_NoMass = list("DEF_MAT_1", "Rough", 1.5, NULL, 0.7),
        .default = FALSE
    )[[1L]]
    m_def2 <- idf_def$add(
        Material_NoMass = list("DEF_MAT_2", "Rough", 1.5, NULL, 0.7),
        .default = FALSE
    )[[1L]]
    expect_true(is.na(m_def1$value(4L)[[1L]]))
    expect_true(is.na(m_def2$value(4L)[[1L]]))
    # With .default = FALSE, comment-only keeps blank field NA
    idf_def$set(DEF_MAT_1 = list(.comment = "no default"), .default = FALSE)
    expect_identical(idf_def$object(m_def1$id())$comment(), "no default")
    expect_true(is.na(idf_def$object(m_def1$id())$value(4L)[[1L]]))
    # With .default = TRUE, single comment-only edit fills blank Thermal Absorptance with IDD default (0.9)
    idf_def$set(DEF_MAT_1 = list(.comment = "with default"), .default = TRUE)
    expect_identical(idf_def$object(m_def1$id())$comment(), "with default")
    expect_equal(idf_def$object(m_def1$id())$value(4L)[[1L]], 0.9)
    # Multi-object Idf$set(): comment-only entry fills blanks while non-empty entry keeps untouched blanks NA
    m_def3 <- idf_def$add(
        Material_NoMass = list("DEF_MAT_3", "Rough", 1.5, NULL, 0.7),
        .default = FALSE
    )[[1L]]
    idf_def$set(
        DEF_MAT_2 = list(.comment = "multi cmt only"),
        DEF_MAT_3 = list(Roughness = "Smooth"),
        .default = TRUE
    )
    expect_identical(idf_def$object(m_def2$id())$comment(), "multi cmt only")
    expect_equal(idf_def$object(m_def2$id())$value(4L)[[1L]], 0.9)
    expect_identical(idf_def$object(m_def3$id())$Roughness, "Smooth")
    expect_true(is.na(idf_def$object(m_def3$id())$value(4L)[[1L]]))
    # Empty list() in Idf$set(..., .default = TRUE) clears comment and fills blanks
    idf_def$set(DEF_MAT_3 = list(.comment = "to clear"), .default = FALSE)
    idf_def$set(DEF_MAT_3 = list(), .default = TRUE)
    expect_null(idf_def$object(m_def3$id())$comment())
    expect_equal(idf_def$object(m_def3$id())$value(4L)[[1L]], 0.9)

    # 3. Extensible fields beyond current num_fields run through idf_set_fast() without fallback
    surf_id <- idf$object_id("BuildingSurface:Detailed")[[1L]][[1L]]
    surf_nm <- idf$object(surf_id)$name()
    cur_nf <- idd_env$class[
        class_name == "BuildingSurface:Detailed",
        num_fields
    ]
    next_v <- ((cur_nf - 10L) %/% 3L) + 2L
    vx_nm <- paste0("vertex_", next_v, "_x_coordinate")
    vz_idx <- 10L + next_v * 3L
    args_ext_fast <- stats::setNames(
        list(stats::setNames(list(1.25, 3.75), c(vx_nm, paste0("..", vz_idx)))),
        surf_nm
    )
    dots_ext <- as.pairlist(lapply(args_ext_fast, function(x) x))
    fast_ext <- idf_set_fast(
        idd_env,
        get_priv_env(idf)$idf_env(),
        as.list(dots_ext),
        level = "none"
    )
    expect_false(is.null(fast_ext))
    without_checking(
        do.call(
            idf$set,
            stats::setNames(
                list(stats::setNames(
                    list(1.25, 3.75),
                    c(vx_nm, paste0("..", vz_idx))
                )),
                surf_nm
            )
        )
    )
    expect_equal(idf$object(surf_id)$value(vx_nm)[[1L]], 1.25)
    expect_equal(idf$object(surf_id)[[vz_idx]], 3.75)

    # 4. Fallback & error paths preserve exact legacy errors
    expect_null(idf_set_fast(idd_env, get_priv_env(idf)$idf_env(), list()))
    expect_error(
        idf$set(
            Material_NoMass := list(
                Roughness = c("Rough", "Smooth", "VeryRough")
            )
        ),
        class = "eplusr_error_dots_pair_length"
    )
    expect_error(
        idf$set(
            Material_NoMass := list(Roughness = "Rough"),
            R13LAYER = list(Roughness = "Smooth")
        ),
        class = "eplusr_error_dots_dup_name"
    )
    expect_error(idf$set(R13LAYER = list(.comment = list("nested"))))
    expect_silent(idf$set(R13LAYER = list(.comment = character(0))))
    expect_error(
        idf$set(R13LAYER = list(not_a_real_field = 1)),
        class = "eplusr_error_invalid_field_name"
    )
    expect_error(
        idf$set(Material_NoMass := list(Thermal_Resistance = c(1.0, NA_real_))),
        "missing values"
    )
    expect_error(
        idf$set(ZoneInfiltration_DesignFlowRate := list(Name = "x")),
        class = "eplusr_error"
    )
})
# }}}

# vim: set fdm=marker:
