test_that("IdfObjects construction and assertion", {
    skip_on_cran()
    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))

    # missing or invalid parent
    expect_error(IdfObjects$new(1L))
    expect_error(IdfObjects$new(1L, parent = list()))

    # infer class when NULL
    objs <- IdfObjects$new(c(1L, 4L), parent = idf)
    expect_s3_class(objs, "IdfObjects")
    expect_true(is_idfobjects(objs))
    expect_false(is_idfobjects(idf))
    expect_false(is_idfobjects(idf$Version))
    expect_false(is_idfobjects(list()))

    expect_equal(objs$version(), idf$version())
    expect_identical(objs$parent(), idf)
    expect_equal(objs$length(), 2L)
    expect_equal(length(objs), 2L)
    expect_equal(objs$id(), c(1L, 4L))
    expect_equal(objs$object_id(), c(1L, 4L))
    expect_equal(objs$name(), c("WD01", "WD02"))
    expect_equal(objs$object_name(), c("WD01", "WD02"))
    expect_equal(names(objs), c("WD01", "WD02"))
    expect_equal(objs$class_name(), c("Material", "Material"))
    expect_equal(objs$group_name(), c("Surface Construction Elements", "Surface Construction Elements"))

    # empty collection
    empty <- IdfObjects$new(integer(), parent = idf)
    expect_true(is_idfobjects(empty))
    expect_equal(length(empty), 0L)
    expect_equal(empty$id(), integer())
    expect_equal(empty$name(), character())
    expect_equal(empty$class_name(), character())
    expect_equal(empty$group_name(), character())

    # double coercion, named integer stripping, and validation errors
    expect_equal(IdfObjects$new(c(1, 4), parent = idf)$id(), c(1L, 4L))
    expect_true(IdfObjects$new(c(a = 1L, b = 4L), parent = idf) == objs)
    expect_error(IdfObjects$new(c(1L, 4L), class = 1L, parent = idf))
    expect_error(IdfObjects$new(9999L, parent = idf), class = "eplusr_error_invalid_object_id")
})

test_that("IdfObjects indexing, slicing, materialization, and S3 methods", {
    skip_on_cran()
    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    objs <- idf$objects(c("WD01", "WD02"))

    # single extraction via $object(), [[, $
    o1 <- objs$object(1L)
    expect_s3_class(o1, "IdfObject")
    expect_equal(o1$id(), 1L)
    expect_true(objs$object("WD01") == o1)
    expect_true(objs[[1L]] == o1)
    expect_true(objs[["WD01"]] == o1)
    expect_true(objs$WD01 == o1)

    # missing, empty, or NA name returns NULL for $ and [[, errors for $object()
    expect_null(objs$NotExist)
    expect_null(objs[["NotExist"]])
    expect_null(objs[[NA_character_]])
    expect_null(objs[[""]])
    expect_error(objs$object("NotExist"), "Unknown object name")
    expect_error(objs$object(NULL), "exactly one object")
    expect_error(objs$object(), "exactly one object")

    # R6 method lookup still works via $ and [[
    expect_true(is.function(objs$to_table))
    expect_true(is.function(objs[["to_table"]]))

    # slicing via $slice() and [
    s1 <- objs$slice(1L)
    expect_s3_class(s1, "IdfObjects")
    expect_equal(s1$id(), 1L)
    expect_true(objs[1L] == s1)
    expect_true(objs[-2L] == s1)
    expect_true(objs[c(TRUE, FALSE)] == s1)
    expect_true(objs["WD01"] == s1)
    expect_true(objs[] == objs)
    expect_equal(length(objs[integer()]), 0L)
    expect_equal(length(objs[NULL]), 0L)
    expect_equal(length(objs$slice(NULL)), 0L)
    expect_equal(length(objs[FALSE]), 0L)
    expect_true(objs[TRUE] == objs)
    expect_error(objs$slice(), "must be integer, logical, or character")

    # index error handling
    expect_error(objs$object(0L), "Invalid object index")
    expect_error(objs$object(3L), "Invalid object index")
    expect_error(objs$object(1:2), "Invalid object index")
    expect_error(objs[[0L]], "Invalid object index")
    expect_error(objs[[3L]], "Invalid object index")
    expect_error(objs$slice(c(TRUE, FALSE, TRUE)), "Logical index")
    expect_error(objs$slice(NA_character_), "missing values")
    expect_error(objs$slice(NA), "Invalid object index")
    expect_error(objs$slice(list()), "must be integer, logical, or character")
    expect_error(objs[1L, 1L], "incorrect number of dimensions")

    # materialization via $objects(), as.list(), lapply(), vapply(), sapply()
    lst <- objs$objects()
    expect_type(lst, "list")
    expect_equal(names(lst), c("WD01", "WD02"))
    expect_true(all(vlapply(lst, is_idfobject)))
    expect_equal(names(as.list(objs)), c("WD01", "WD02"))
    expect_equal(names(objs$objects(1L)), "WD01")
    expect_equal(objs$objects(integer()), stats::setNames(list(), character()))

    expect_equal(unlist(lapply(objs, function(x) x$id())), c(WD01 = 1L, WD02 = 4L))
    expect_equal(vapply(objs, function(x) x$id(), integer(1)), c(WD01 = 1L, WD02 = 4L))
    expect_equal(sapply(objs, function(x) x$name()), c(WD01 = "WD01", WD02 = "WD02"))

    # equality and inequality
    objs_same <- idf$objects(c("WD01", "WD02"))
    expect_true(objs == objs_same)
    expect_false(objs != objs_same)
    expect_false(objs == s1)
    expect_true(objs != s1)
    expect_false(objs == list())
    expect_false(list() == objs)
    expect_true(list() != objs)
    idf_clone <- idf$clone()
    expect_true(objs == idf_clone$objects(c("WD01", "WD02")))
    idf_clone$set(WD01 = list(thickness = 0.1))
    expect_false(objs == idf_clone$objects(c("WD01", "WD02")))

    # .DollarNames autocomplete
    expect_equal(.DollarNames.IdfObjects(objs, "^WD"), c("WD01", "WD02"))
    expect_true("to_table" %in% .DollarNames.IdfObjects(objs, "^to_"))

    # unnamed object (Version): NA_character_ must NOT match NA object name
    ver_objs <- idf$objects_in_class("Version")
    expect_equal(names(ver_objs), NA_character_)
    expect_null(ver_objs[[NA_character_]])
    expect_false(anyNA(.DollarNames.IdfObjects(ver_objs, "")))

    # object name colliding with R6 method name
    idf_col <- empty_idf(LATEST_EPLUS_VER)
    idf_col$add(Material = list("length", "Rough", 0.1, 1, 1000, 1000))
    m_col <- idf_col$Material
    expect_true(is.function(m_col$length))
    expect_s3_class(m_col$object("length"), "IdfObject")
    expect_equal(m_col$object("length")$name(), "length")
})

test_that("IdfObjects dynamic sync and in-place subassignment", {
    skip_on_cran()
    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    mats <- idf$Material

    # chained field modification via $ and [[ works in place
    idf$Material$WD01$Thickness <- 0.25
    expect_equal(idf$Material$WD01$Thickness, 0.25)

    idf$Material[[1L]]$Thickness <- 0.35
    expect_equal(idf$Material[[1L]]$Thickness, 0.35)

    mats[["WD01"]]$Thickness <- 0.45
    expect_equal(idf$Material$WD01$Thickness, 0.45)

    # chained rename via $, [[, and idf$Class$Obj$Name <- ...
    expect_silent(mats$WD01$Name <- "WD01_A")
    expect_equal(mats$name(), c("WD01_A", "WD02"))
    expect_silent(mats[["WD01_A"]]$Name <- "WD01_B")
    expect_equal(mats$name(), c("WD01_B", "WD02"))
    expect_silent(idf$Material$WD01_B$Name <- "WD01")
    expect_equal(mats$name(), c("WD01", "WD02"))

    # replacing elements directly in IdfObjects is disallowed
    expect_error(mats$WD01 <- mats$WD02, "Cannot modify an IdfObjects")
    expect_error(mats$NotExist <- mats$WD01, "Cannot modify an IdfObjects")
    expect_error(mats[[1L]] <- mats$WD02, "Cannot modify an IdfObjects")
    expect_error(mats[[1:2]] <- mats$WD02, "Cannot modify an IdfObjects")

    # dynamic sync after rename
    idf$rename(WD01_RENAMED = "WD01")
    expect_equal(mats$name(), c("WD01_RENAMED", "WD02"))
    expect_equal(names(mats), c("WD01_RENAMED", "WD02"))
    expect_null(mats$WD01)
    expect_equal(mats$WD01_RENAMED$id(), 1L)

    # deleted object detection
    without_checking(idf$del("WD02"))
    expect_equal(mats$name(), c("WD01_RENAMED", NA_character_))
    expect_null(mats[[NA_character_]])
    expect_error(mats$object(2L), class = "eplusr_error_invalid_object_id")
    expect_error(mats[[2L]], class = "eplusr_error_invalid_object_id")
    expect_error(mats$objects(), class = "eplusr_error_invalid_object_id")

    # print truncation footer preserved even if shown leading objects were deleted
    mats_rev <- mats[c(2L, 1L)]
    out_del_trunc <- capture.output(mats_rev$print(n = 1L))
    expect_true(any(grepl("1 more object", out_del_trunc)))
})

test_that("IdfObjects collection helpers: to_table, to_string, validate, print", {
    skip_on_cran()
    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    objs <- idf$objects(c("WD01", "WD02"))
    empty <- IdfObjects$new(integer(), parent = idf)

    # to_table (including multi-class wide/force)
    tbl <- objs$to_table()
    expect_s3_class(tbl, "data.table")
    expect_equal(unique(tbl$id), c(1L, 4L))
    expect_s3_class(objs$to_table(wide = TRUE), "data.table")
    expect_s3_class(objs$to_table(string_value = FALSE, unit = FALSE), "data.table")
    multi <- idf$objects(1:2)
    expect_error(multi$to_table(wide = TRUE, force = FALSE), "Multiple classes")
    expect_s3_class(multi$to_table(wide = TRUE, force = TRUE), "data.table")
    expect_equal(nrow(empty$to_table()), 0L)
    expect_equal(names(empty$to_table()), c("id", "name", "class", "index", "field", "value"))
    expect_equal(nrow(empty$to_table(wide = TRUE)), 0L)
    expect_equal(names(empty$to_table(wide = TRUE)), c("id", "name", "class"))

    # to_string, format, as.character
    s <- objs$to_string()
    expect_type(s, "character")
    expect_true(any(grepl("WD01", s)))
    expect_equal(as.character(objs), s)
    expect_equal(format(objs), paste0(s, collapse = "\n"))
    expect_equal(empty$to_string(), character())

    # validate and is_valid (WD01 is valid; WD02 intentionally lacks required fields)
    val <- objs$validate()
    expect_s3_class(val, "IdfValidity")
    expect_false(objs$is_valid())
    expect_true(objs[1L]$is_valid())
    expect_true(objs[c(1L, 1L)]$is_valid())
    expect_false(objs[2L]$is_valid())
    expect_s3_class(empty$validate(), "IdfValidity")
    expect_true(empty$is_valid())
    expect_error(empty$validate(level = "invalid"))

    # print and str (including nested str and duplicate IDs)
    out_obj <- capture.output(ret <- print(objs))
    expect_identical(ret, objs)
    expect_true(any(grepl("Objects: 2", out_obj)))
    expect_true(any(grepl("WD01", out_obj)))

    val_cols_before <- copy(names(get_priv_env(idf)$idf_env()$value))
    out_fld <- capture.output(objs$print(zoom = "field", order = FALSE))
    expect_true(any(grepl("Thickness", out_fld)))
    # ensure print(zoom = "field") does not mutate parent idf_env$value
    expect_equal(names(get_priv_env(idf)$idf_env()$value), val_cols_before)

    out_dup_fld <- capture.output(objs[c(1L, 1L)]$print(zoom = "field"))
    expect_true(any(grepl("WD01", out_dup_fld)))

    out_trunc <- capture.output(objs$print(n = 1L))
    expect_true(any(grepl("1 more object", out_trunc)))

    out_zero <- capture.output(objs$print(n = 0L))
    expect_true(any(grepl("2 more object", out_zero)))

    out_empty <- capture.output(print(empty))
    expect_true(any(grepl("Objects: 0", out_empty)))

    out_str <- capture.output(str(objs))
    expect_true(any(grepl("EnergyPlus IDF Objects", out_str)))
    out_nested_str <- capture.output(str(list(a = objs)))
    expect_true(any(grepl("EnergyPlus IDF Objects", out_nested_str)))
})

test_that("IdfObjects integration with Idf$insert and class replacement", {
    skip_on_cran()
    idf1 <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idf2 <- empty_idf(LATEST_EPLUS_VER)

    # insert IdfObjects directly without materializing
    ins <- idf2$insert(idf1$Material_NoMass)
    expect_s3_class(ins, "IdfObjects")
    expect_equal(ins$name(), c("R13LAYER", "R31LAYER"))

    # insert list containing IdfObjects
    idf3 <- empty_idf(LATEST_EPLUS_VER)
    ins3 <- idf3$insert(list(idf1$Material_NoMass[1L], idf1$Material))
    expect_s3_class(ins3, "IdfObjects")
    expect_equal(ins3$name(), c("R13LAYER", "C5 - 4 IN HW CONCRETE"))

    # empty IdfObjects in insert errors cleanly
    expect_error(idf2$insert(idf1$Material_NoMass[integer()]), class = "eplusr_error_dots_format")
    expect_error(idf2$insert(list(idf1$Material_NoMass[integer()])), class = "eplusr_error_dots_format")

    # class replacement with IdfObjects (no-op fast path, cross-model replace, class mismatch)
    expect_identical(idf1$Material_NoMass <- idf1$Material_NoMass, idf1$Material_NoMass)
    expect_equal(idf1$Material_NoMass$name(), c("R13LAYER", "R31LAYER"))

    idf4 <- empty_idf(LATEST_EPLUS_VER)
    idf4$Material_NoMass <- idf1$Material_NoMass
    expect_equal(idf4$Material_NoMass$name(), c("R13LAYER", "R31LAYER"))
    expect_error(idf4$Material_NoMass <- idf1$Material, "Input IdfObjects should from class")
})

test_that("S7_on_build keeps base generics out of eplusr namespace for S3 dispatch", {
    ns <- asNamespace("eplusr")
    expect_false(exists("as.list", envir = ns, inherits = FALSE))
    expect_false(exists("print", envir = ns, inherits = FALSE))

    base_s3 <- ls(base::.__S3MethodsTable__.)
    expect_true("as.list.IdfObjects" %in% base_s3)
    expect_true("print.IdfObjects" %in% base_s3)
    expect_true("print.IdfValidity" %in% base_s3)
})

test_that("IdfObjects mutable batch methods ($set, $rename, $dup, $del) and $value()", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)
    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))

    mats <- idf$Material_NoMass
    expect_equal(length(mats), 2L)

    # 1. $value(): single indexed lookup matching IdfObject$value()
    v_all <- mats$value()
    expect_equal(v_all, lapply(mats, function(o) o$value()))
    v_sub <- mats$value(c("Name", "Thermal_Resistance"))
    expect_equal(v_sub, lapply(mats, function(o) o$value(c("Name", "Thermal_Resistance"))))
    v_s1 <- mats$value("Thermal_Resistance", simplify = TRUE)
    expect_identical(v_s1, c(R13LAYER = "2.290965", R31LAYER = "5.456"))
    v_sm <- mats$value(c("Name", "Roughness"), simplify = TRUE)
    expect_equal(v_sm, lapply(mats, function(o) o$value(c("Name", "Roughness"), simplify = TRUE)))
    v_full <- mats$value(all = TRUE)
    expect_equal(v_full, lapply(mats, function(o) o$value(all = TRUE)))

    # 2. $set(): scalar broadcast, length-matched vector, updater formula/fn, .default, .comment, chaining
    ret <- mats$set(Roughness = "Smooth", Thermal_Resistance = c(3.0, 6.0))
    expect_identical(ret, mats)
    expect_identical(mats$value("Roughness", simplify = TRUE), c(R13LAYER = "Smooth", R31LAYER = "Smooth"))
    expect_equal(unname(unlist(lapply(mats$value("Thermal_Resistance"), `[[`, 1L))), c(3.0, 6.0))

    # Formula updater and chaining
    mats$set(Thermal_Resistance = ~ . * 2)$set(.comment = c("batch comment"))
    expect_equal(unname(unlist(lapply(mats$value("Thermal_Resistance"), `[[`, 1L))), c(6.0, 12.0))
    expect_identical(mats[[1L]]$comment(), "batch comment")
    expect_identical(mats[[2L]]$comment(), "batch comment")

    # Per-object .comment list and clearing with .default = TRUE
    mats$set(.comment = list("c1", "c2"), Thermal_Absorptance = NULL, .default = TRUE)
    expect_identical(mats[[1L]]$comment(), "c1")
    expect_identical(mats[[2L]]$comment(), "c2")
    expect_equal(mats[[1L]]$Thermal_Absorptance, 0.9)

    # Length mismatch errors cleanly
    expect_error(mats$set(Thermal_Resistance = c(1.0, 2.0, 3.0)), "length 1 or 2")

    # 3. Multi-class slice: shared field works; missing field strictly errors
    multi <- idf$objects(c("R13LAYER", "C5 - 4 IN HW CONCRETE"))
    expect_equal(multi$class_name(), c("Material:NoMass", "Material"))
    multi$set(Roughness = "VeryRough")
    expect_identical(multi$value("Roughness", simplify = TRUE),
        c(R13LAYER = "VeryRough", `C5 - 4 IN HW CONCRETE` = "VeryRough"))
    expect_error(multi$set(Thickness = 0.1), class = "eplusr_error_invalid_field_name")
    expect_error(multi$value("Thickness"), class = "eplusr_error_invalid_field_name")

    # 4. $dup(): returns new IdfObjects collection; auto-named & explicit names
    duped <- mats$dup()
    expect_s3_class(duped, "IdfObjects")
    expect_equal(length(duped), 2L)
    expect_equal(duped$name(), c("R13LAYER 1", "R31LAYER 1"))

    duped2 <- mats$dup(c("R13_COPY", "R31_COPY"))
    expect_equal(duped2$name(), c("R13_COPY", "R31_COPY"))

    # 5. $rename(): vector and function, returns self for chaining
    ret_ren <- duped2$rename(c("R13_REN", "R31_REN"))
    expect_identical(ret_ren, duped2)
    expect_equal(duped2$name(), c("R13_REN", "R31_REN"))
    duped2$rename(function(x) paste0(x, "_2"))
    expect_equal(duped2$name(), c("R13_REN_2", "R31_REN_2"))

    # O(1) single-name lookup reflects renamed & missing names accurately
    expect_equal(duped2$R13_REN_2$id(), duped2$id()[[1L]])
    expect_null(duped2$R13_REN)

    # 6. $del(): deletes all objects in collection in one batch
    n_before <- idf$object_num("Material:NoMass")
    duped$del(.force = TRUE)
    duped2$del(.force = TRUE)
    expect_equal(idf$object_num("Material:NoMass"), n_before - 4L)
    expect_error(duped$value(), class = "eplusr_error_invalid_object_id")

    # 7. Empty collection edge cases
    empty <- mats[integer()]
    expect_identical(empty$set(Roughness = "Smooth"), empty)
    expect_identical(empty$rename(character()), empty)
    expect_equal(length(empty$dup()), 0L)
    expect_identical(empty$del(), empty)
    expect_identical(empty$value(), stats::setNames(list(), character()))
    expect_identical(empty$value("Roughness", simplify = TRUE), stats::setNames(character(), character()))

    # 8. Extensible fields beyond current IDD num_fields in $set() and $value()
    idf_ext <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    surfs <- idf_ext$objects_in_class("BuildingSurface:Detailed")[1:2]
    # Compute vertex indices guaranteed to exceed current IDD num_fields even in a warm session
    cur_nf <- idf_ext$definition("BuildingSurface:Detailed")$num_fields()
    next_v <- (cur_nf - 11L) %/% 3L + 1L
    vx_nm <- paste0("vertex_", next_v, "_x_coordinate")
    vy_nm <- paste0("vertex_", next_v, "_y_coordinate")
    vz_idx <- 11L + next_v * 3L
    args_ext <- stats::setNames(list(c(1.0, 2.0), c(3.0, 4.0), c(5.0, 6.0)),
        c(vx_nm, vy_nm, paste0("..", vz_idx)))
    without_checking(surfs$set(args_ext))
    expect_equal(unname(unlist(lapply(surfs$value(vx_nm), `[[`, 1L))), c(1.0, 2.0))
    expect_equal(unname(unlist(lapply(surfs$value(vy_nm), `[[`, 1L))), c(3.0, 4.0))
    expect_equal(unname(unlist(lapply(surfs$value(vz_idx), `[[`, 1L))), c(5.0, 6.0))
    # Unexpanded vertex beyond cur_nf via $value() (character and numeric index)
    v_next_nm <- paste0("vertex_", next_v + 1L, "_x_coordinate")
    v_next_idx <- 11L + (next_v + 1L) * 3L + 1L
    v_chr <- surfs$value(v_next_nm)
    expect_equal(length(v_chr), 2L)
    expect_true(all(vapply(v_chr, function(x) is.na(x[[1L]]), logical(1L))))
    v_num <- surfs$value(v_next_idx)
    expect_equal(length(v_num), 2L)
    expect_true(all(vapply(v_num, function(x) is.na(x[[1L]]), logical(1L))))

    # 9. $value() and $set() edge cases: unit=TRUE, empty which, invalid which, list/integer/logical values, errors
    expect_equal(mats$value(character()), stats::setNames(list(stats::setNames(list(), character()), stats::setNames(list(), character())), mats$name()))
    expect_equal(mats$value(character(), simplify = TRUE), stats::setNames(list(character(), character()), mats$name()))
    expect_error(mats$value(NA_character_), "missing values")
    expect_error(mats$value(TRUE), "integer vector")
    expect_error(mats$value(999L), class = "eplusr_error_invalid_field_index")
    v_u <- mats$value("Thermal_Resistance", unit = TRUE)
    expect_s3_class(v_u[[1L]][[1L]], "units")
    # Single-list form, positional, integer, logical, per-object list with NULL & updater
    mats$set(list(Roughness = c("Rough", "Smooth"), Thermal_Resistance = list(2.5, ~ . + 1)))
    expect_equal(unname(unlist(lapply(mats$value("Thermal_Resistance"), `[[`, 1L))), c(2.5, 13.0))
    sc <- idf$objects_in_class("SimulationControl")
    sc$set(list(TRUE, FALSE))
    expect_identical(sc$value(1:2, simplify = TRUE)[[1L]], c("Yes", "No"))
    # Error paths: Version, NA value, NA in vector, invalid list element, invalid comment, duplicate field
    expect_error(idf$objects_in_class("Version")$set(version_identifier = "9.0"), class = "eplusr_error_set_version")
    expect_error(mats$set(Thermal_Resistance = NA_real_), "cannot be NA")
    expect_error(mats$set(Thermal_Resistance = c(1.0, NA_real_)), "cannot contain NA")
    expect_error(mats$set(Thermal_Resistance = list(1.0, c(2.0, 3.0))), "Invalid element")
    expect_error(mats$set(Thermal_Resistance = new.env()), "Invalid value")
    expect_error(mats$set(.comment = list("ok", 123)), "character vector without NAs")
    expect_error(mats$set(.comment = 123), "character vector without NAs")
    expect_error(mats$set(Roughness = "Rough", Roughness = "Smooth"), class = "eplusr_error_dots_dup_name")
    expect_error(mats$set(..999 = 1), class = "eplusr_error_invalid_field_index")
    expect_error(mats$set(list("a", "b", "c", "d", "e", "f", "g", "h", "i", "j")), class = "eplusr_error_invalid_field_index")
    expect_error(mats$set(list(Roughness = "Rough", ..2 = "Smooth")), class = "eplusr_error_dots_dup_name")
    # Empty $set() returns self unchanged
    expect_identical(mats$set(), mats)

    # 10. IdfObjects$set() comment preservation & resolve_patch_specs() direct error/edge coverage
    mats$set(.comment = c("keep_l1", "keep_l2"))
    mats$set(Roughness = "MediumSmooth")
    expect_identical(mats[[1L]]$comment(), c("keep_l1", "keep_l2"))
    expect_identical(mats[[2L]]$comment(), c("keep_l1", "keep_l2"))
    mats$set(.comment = NULL)
    expect_null(mats[[1L]]$comment())
    expect_null(mats[[2L]]$comment())

    # Direct patch_idf_objects() edge & error paths (strict_fallback = FALSE)
    idd_e <- get_priv_env(idf)$idd_env()
    idf_e <- get_priv_env(idf)$idf_env()
    m_ids <- mats$id()
    expect_error(patch_idf_objects(idd_e, idf_e, m_ids, 123), "Field specifications")
    expect_error(patch_idf_objects(idd_e, idf_e, c(m_ids[1L], m_ids[1L]), list(Roughness = "Rough")), class = "eplusr_error_set_same")
    expect_error(patch_idf_objects(idd_e, idf_e, 999999L, list(Roughness = "Rough")), class = "eplusr_error")
    expect_error(patch_idf_objects(idd_e, idf_e, m_ids, list(.comment = "x"), allow_comment = FALSE), "not allowed")
    expect_error(patch_idf_objects(idd_e, idf_e, m_ids, list(Roughness = "Rough", ..2 = "Smooth", "extra")), class = "eplusr_error_dots_dup_name")
    expect_error(patch_idf_objects(idd_e, idf_e, m_ids, list(NoSuchField = 1)), class = "eplusr_error_invalid_field_name")
    expect_error(patch_idf_objects(idd_e, idf_e, m_ids, list("a", "b", "c", "d", "e", "f", "g", "h", "i", Roughness = "Rough")), class = "eplusr_error_invalid_field_index")
    # Positional extensible expansion via patch_idf_objects()
    s_id <- idf$object_id("BuildingSurface:Detailed")[[1L]][[1L]]
    cur_nf2 <- idd_e$class[class_name == "BuildingSurface:Detailed", num_fields]
    pos_vals <- c(as.list(rep(list(NULL), cur_nf2)), list(9.5))
    res_pos_ext <- patch_idf_objects(idd_e, idf_e, s_id, pos_vals, .default = FALSE, level = "none")
    expect_identical(res_pos_ext$modified, s_id)
})
