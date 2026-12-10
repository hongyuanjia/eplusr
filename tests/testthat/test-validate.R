# VALIDTATE {{{
test_that("Validate method", {
    skip_on_cran()

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idf_env <- get_priv_env(idf)$m_idf_env
    idd_env <- get_priv_env(idf)$idd_env()

    expect_s3_class(empty_validity(), "IdfValidity")
    expect_equal(names(empty_validity()),
        c("missing_object",
          "duplicate_object",
          "conflict_name",
          "incomplete_extensible",
          "missing_value",
          "invalid_autosize",
          "invalid_autocalculate",
          "invalid_character",
          "invalid_numeric",
          "invalid_integer",
          "invalid_choice",
          "invalid_range",
          "invalid_reference"
        )
    )

    expect_error(level_checks(1))

    expect_type(format_validity(empty_validity()), "character")
    expect_output(print.IdfValidity(empty_validity()))
    expect_output(print.EpwValidity(empty_validity()))

    # MISSING OBJECT {{{
    env_in <- parse_idf_file(idftext("idf"))
    expect_equal(
        check_missing_object(idd_env, idf_env, env_in)$validity$missing_object,
        c("Building", "GlobalGeometryRules")
    )
    ids <- get_idd_class(idd_env, c("Building", "GlobalGeometryRules"))$class_id
    expect_equal(
        check_missing_object(idd_env, idf_env, list(object = list(class_id = ids)))$validity$missing_object,
        character(0)
    )
    # }}}

    # DUPLICATE OBJECT {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    expect_equal(nrow(check_duplicate_object(idd_env, idf_env, env_in)$validity$duplicate_object), 0L)
    env_in$object <- rbindlist(list(
        env_in$object,
        data.table(
            object_id = 6:7, object_name = c("Bld", "Bld"),
            object_name_lower = c("bld", "bld"),
            class_id = get_idd_class(idd_env, "Building")$class_id,
            comment = list(NULL, NULL)
        )
    ), use.names = TRUE)
    env_in$value <- rbindlist(list(
        env_in$value,
        data.table(
            object_id = 6:7,
            object_name = "Bld",
            class_id = get_idd_class(idd_env, "Building")$class_id,
            class_name = "Building",
            field_id = get_idd_field(idd_env, "Building", "Name")$field_id,
            field_index = 1L,
            field_name = "Name",
            units = NA_character_,
            ip_units = NA_character_,
            type_enum = IDDFIELD_TYPE$alpha,
            value_id = 45:46,
            value_chr = "Bld",
            value_num = NA_real_
        )
    ), fill = TRUE)
    expect_equal(check_duplicate_object(idd_env, idf_env, env_in)$validity$duplicate_object$object_id,
        c(6L, 7L)
    )
    # }}}

    # CONFLICT NAME {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    env_in$check_whole <- TRUE
    expect_equal(nrow(check_conflict_name(idd_env, idf_env, env_in)$validity$conflict_name), 0L)
    env_in$object <- rbindlist(list(
        env_in$object,
        data.table(
            object_id = 6:7, object_name = "Bld",
            object_name_lower = "bld",
            class_id = get_idd_class(idd_env, "Building")$class_id,
            comment = list(NULL, NULL)
        )
    ), use.names = TRUE)
    env_in$value <- rbindlist(list(
        env_in$value,
        data.table(
            object_id = 6:7,
            object_name = c("Bld", "Bld"),
            class_id = rep(get_idd_class(idd_env, "Building")$class_id, 2),
            class_name = rep("Building", 2),
            field_id = rep(get_idd_field(idd_env, "Building", "Name")$field_id, 2),
            field_index = rep(1L, 2),
            field_name = rep("Name", 2),
            units = rep(NA_character_, 2),
            ip_units = rep(NA_character_, 2),
            type_enum = rep(IDDFIELD_TYPE$alpha, 2),
            value_id = 45:46,
            value_chr = c("Bld", "Bld"),
            value_num = rep(NA_real_, 2)
        )
    ), fill = TRUE)
    expect_equal(check_conflict_name(idd_env, idf_env, env_in)$validity$conflict_name$object_id,
        c(6L, 7L)
    )
    # }}}

    # INCOMPLETE EXTENSIBLE {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
    add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
    add_field_property(idd_env, env_in$value, c(
        "extensible_group", "field_index", "field_name", "units", "ip_units",
        "type_enum"
    ))
    expect_equal(nrow(check_incomplete_extensible(idd_env, idf_env, env_in)$validity$incomplete_extensible), 0L)
    invisible(env_in$value[extensible_group == 3L, value_chr := NA_character_])
    expect_silent({err <- check_incomplete_extensible(idd_env, idf_env, env_in)$validity$incomplete_extensible})
    expect_equal(err$object_id, rep(3L, 3))
    expect_equal(err$field_index, 18:20)
    expect_equal(err$value_id, 32:34)

    # Optional fields without defaults are valid in active groups, while a
    # required field in a later group still follows the first-group template.
    hospital <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER, "RefBldgHospitalNew2004_Chicago.idf"
    ))
    expect_equal(nrow(hospital$validate()$incomplete_extensible), 0L)
    equipment <- hospital$ZoneHVAC_EquipmentList[["Dining_Flr_5 Equipment"]]
    expect_s3_class(err <- catch_cnd(equipment$set(
        `Zone Equipment 2 Name` = NULL, .default = FALSE
    )), "eplusr_error_validity_check")
    expect_equal(err$data$incomplete_extensible$field_index, 10L)
    # }}}

    # MISSING VALUE {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
    add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
    add_field_property(idd_env, env_in$value, c("required_field", "field_index", "field_name", "units", "ip_units", "type_enum"))
    invisible(env_in$value[J(c(1L, 10L, 15L)), on = "value_id", value_chr := NA_character_])

    expect_silent({mis <- check_missing_value(idd_env, idf_env, env_in)$validity$missing_value})
    expect_equal(mis$object_id, c(1:3, 4, 4))
    expect_equal(mis$value_id, c(1L, 10L, 15L, 46L, 47L))
    # }}}

    # INVALID AUTOSIZE {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
    add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
    add_field_property(idd_env, env_in$value, c("autosizable", "field_index", "field_name", "units", "ip_units", "type_enum"))
    invisible(env_in$value[field_name == "Name", value_chr := "autosize"])
    set(env_in$value, NULL, "value_lower", stri_trans_tolower(env_in$value$value_chr))

    expect_silent({autosize <- check_invalid_autosize(idd_env, idf_env, env_in)$validity$invalid_autosize})
    expect_equal(autosize$object_id, 1:4)
    expect_equal(autosize$field_index, rep(1L, 4L))
    expect_equal(autosize$value_id, c(1L, 10L, 15L, 41L))
    # }}}

    # INVALID AUTOCALCULATE {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
    add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
    add_field_property(idd_env, env_in$value, c("autocalculatable", "field_index", "field_name", "units", "ip_units", "type_enum"))
    invisible(env_in$value[field_name == "Name", value_chr := "autocalculate"])
    set(env_in$value, NULL, "value_lower", stri_trans_tolower(env_in$value$value_chr))

    expect_silent({autocal <- check_invalid_autocalculate(idd_env, idf_env, env_in)$validity$invalid_autocalculate})
    expect_equal(autocal$object_id, 1:4)
    expect_equal(autocal$field_index, rep(1L, 4L))
    expect_equal(autocal$value_id, c(1L, 10L, 15L, 41L))
    # }}}

    # INVALID CHARACTER {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
    add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
    add_field_property(idd_env, env_in$value, c("field_index", "field_name", "units", "ip_units", "type_enum"))
    invisible(env_in$value[field_name == "Name", `:=`(value_chr = "1", value_num = 1L)])

    expect_silent({chr <- check_invalid_character(idd_env, idf_env, env_in)$validity$invalid_character})
    expect_equal(chr$object_id, 1:4)
    expect_equal(chr$field_index, rep(1L, 4L))
    expect_equal(chr$value_id, c(1L, 10L, 15L, 41L))

    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
    add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
    add_field_property(idd_env, env_in$value, c("field_index", "field_name", "units", "ip_units", "type_enum"))
    invisible(env_in$value[value_id %in% c(1L, 10L), value_chr := c("Building,One", "Construction;One")])

    expect_silent({chr <- check_invalid_character(idd_env, idf_env, env_in)$validity$invalid_character})
    expect_equal(chr$object_id, 1:2)
    expect_equal(chr$field_index, rep(1L, 2L))
    expect_equal(chr$value_id, c(1L, 10L))
    expect_equal(chr$value_chr, c("Building,One", "Construction;One"))
    # }}}

    # INVALID NUMERIC {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
    add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
    add_field_property(idd_env, env_in$value, c("field_index", "field_name", "units", "ip_units", "type_enum"))
    invisible(env_in$value[object_id == 1L & type_enum <= IDDFIELD_TYPE$real, `:=`(value_num = NA_real_)])

    expect_silent({num <- check_invalid_numeric(idd_env, idf_env, env_in)$validity$invalid_numeric})
    expect_equal(num$object_id, c(rep(1L, 7), rep(3L, 3), rep(4L, 2)))
    expect_equal(num$value_id, c(3:9, 38:40, 46:47))
    # }}}

    # INVALID INTEGER {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
    add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
    add_field_property(idd_env, env_in$value, c("field_index", "field_name", "units", "ip_units", "type_enum"))

    invisible(env_in$value[object_id == 1L & type_enum == IDDFIELD_TYPE$real, `:=`(type_enum = IDDFIELD_TYPE$integer)])
    expect_silent({int <- check_invalid_integer(idd_env, idf_env, env_in)$validity$invalid_integer})
    expect_equal(int$object_id, rep(1L, 5))
    expect_equal(int$value_id, c(3L, 4L, 7:9))
    # }}}

    # INVALID CHOICE {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
    add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
    add_field_property(idd_env, env_in$value, c("choice", "field_index", "field_name", "units", "ip_units", "type_enum"))
    invisible(env_in$value[object_id == 1L & type_enum == IDDFIELD_TYPE$choice, value_chr := "wrong"])
    set(env_in$value, NULL, "value_lower", stri_trans_tolower(env_in$value$value_chr))

    expect_silent({cho <- check_invalid_choice(idd_env, idf_env, env_in)$validity$invalid_choice})
    expect_equal(cho$object_id, 1L)
    expect_equal(cho$value_id, 2L)
    # }}}

    # INVALID RANGE {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
    add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
    add_field_property(idd_env, env_in$value,
        c("has_range", "maximum", "minimum", "lower_incbounds", "upper_incbounds",
          "field_index", "field_name", "units", "ip_units", "type_enum")
    )
    invisible(env_in$value[value_id == 3L, value_num := -1])

    expect_silent({ran <- check_invalid_range(idd_env, idf_env, env_in)$validity$invalid_range})
    expect_equal(ran$object_id, 1L)
    expect_equal(ran$value_id, 3L)
    # }}}

    # INVALID REFERENCE {{{
    env_in <- list2env(parse_idf_file(idftext("idf")))
    env_in$validity <- empty_validity()
    env_in$check_whole <- TRUE
    add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
    add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
    add_field_property(idd_env, env_in$value,
        c("src_enum", "field_index", "field_name", "units", "ip_units", "type_enum")
    )

    expect_silent(ref <- check_invalid_reference(idd_env, env_in, env_in)$validity$invalid_reference)
    expect_equal(ref$object_id, c(rep(2L, 3), rep(3L, 3)))
    expect_equal(ref$value_id, c(12:14, 18L, 19L, 21L))
    # }}}
})

test_that("validate_objects() is strictly read-only on idf_env and idd_env", {
    skip_on_cran()

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idf_env <- get_priv_env(idf)$idf_env()
    idd_env <- get_priv_env(idf)$idd_env()

    # Introduce errors across multiple categories without repairing idf_env
    idf_bad <- idf$clone(deep = TRUE)
    with_option(list(validate_level = "none"), {
        idf_bad$add(
            Building = list("DupBuilding"),
            Material = list(
                Name = "MatBad",
                Roughness = "NotARoughness",
                Thickness = -1,
                Conductivity = "autosize",
                Density = "autocalculate",
                Specific_Heat = "not_a_number"
            ),
            Construction = list(
                Name = "ConstBad",
                Outside_Layer = "NoSuchMaterial"
            ),
            Material = list(Name = "MatBad", Roughness = "Smooth", Thickness = 0.1,
                Conductivity = 0.5, Density = 500, Specific_Heat = 1000)
        )
    })

    bad_env <- get_priv_env(idf_bad)$idf_env()
    bad_idd <- get_priv_env(idf_bad)$idd_env()

    # Clear any pre-existing secondary indexes so we strictly verify validate()
    setattr(bad_env$object, "index", NULL)
    setattr(bad_env$value, "index", NULL)
    setattr(bad_env$reference, "index", NULL)
    setattr(bad_idd$class, "index", NULL)
    setattr(bad_idd$field, "index", NULL)

    orig_obj_names <- copy(names(bad_env$object))
    orig_val_names <- copy(names(bad_env$value))
    orig_ref_names <- copy(names(bad_env$reference))
    orig_cls_names <- copy(names(bad_idd$class))
    orig_fld_names <- copy(names(bad_idd$field))

    for (lvl in list("none", "draft", "final", custom_validate(unique_object = TRUE, unique_name = TRUE, reference = TRUE))) {
        v <- idf_bad$validate(level = lvl)
        expect_s3_class(v, "IdfValidity")
        expect_identical(names(bad_env$object), orig_obj_names)
        expect_identical(names(bad_env$value), orig_val_names)
        expect_identical(names(bad_env$reference), orig_ref_names)
        expect_identical(names(bad_idd$class), orig_cls_names)
        expect_identical(names(bad_idd$field), orig_fld_names)
        expect_null(attr(bad_env$object, "index"))
        expect_null(attr(bad_env$value, "index"))
        expect_null(attr(bad_env$reference, "index"))
        expect_null(attr(bad_idd$class, "index"))
        expect_null(attr(bad_idd$field, "index"))
    }

    v_final <- idf_bad$validate(level = "final")
    expect_gt(nrow(v_final$duplicate_object), 0L)
    expect_gt(nrow(v_final$conflict_name), 0L)
    expect_gt(nrow(v_final$invalid_autosize), 0L)
    expect_gt(nrow(v_final$invalid_autocalculate), 0L)
    expect_gt(nrow(v_final$invalid_numeric), 0L)
    expect_gt(nrow(v_final$invalid_choice), 0L)
    expect_gt(nrow(v_final$invalid_range), 0L)
    expect_gt(nrow(v_final$invalid_reference), 0L)
    expect_identical(
        names(v_final$invalid_reference),
        names(empty_validity()$invalid_reference)
    )
    expect_type(format_validity(v_final), "character")

    # Whole-model check with empty reference table catches unmatched object-list refs
    empty_ref_idf <- idf_bad$clone(deep = TRUE)
    empty_ref_env <- get_priv_env(empty_ref_idf)$idf_env()
    empty_ref_env$reference <- empty_ref_env$reference[0L]
    setattr(empty_ref_env$reference, "index", NULL)
    v_empty_ref <- empty_ref_idf$validate(level = custom_validate(reference = TRUE))
    expect_gt(nrow(v_empty_ref$invalid_reference), 0L)
    expect_equal(nrow(empty_ref_env$reference), 0L)
    expect_null(attr(empty_ref_env$reference, "index"))

    # Partial validation: newly added mutually referencing objects succeed and update refs
    idf_add_ref <- idf$clone(deep = TRUE)
    add_env <- get_priv_env(idf_add_ref)$idf_env()
    setattr(add_env$object, "index", NULL)
    setattr(add_env$value, "index", NULL)
    expect_silent(idf_add_ref$add(
        Material = list(
            Name = "MutualMat", Roughness = "Smooth", Thickness = 0.05,
            Conductivity = 0.5, Density = 500, Specific_Heat = 1000
        ),
        Construction = list(Name = "MutualConst", Outside_Layer = "MutualMat")
    ))
    expect_equal(count_check_error(idf_add_ref$validate(level = "final")), 0L)

    # Partial validation: conflict_name reports both new and existing objects without indexing idf_env$value
    idf_conf <- idf$clone(deep = TRUE)
    conf_env <- get_priv_env(idf_conf)$idf_env()
    setattr(conf_env$value, "index", NULL)
    existing_mat <- idf_conf$object_name("Material")[[1L]][[1L]]
    err_conf <- catch_cnd(idf_conf$add(
        Material = list(
            Name = existing_mat, Roughness = "Smooth", Thickness = 0.05,
            Conductivity = 0.5, Density = 500, Specific_Heat = 1000
        )
    ))
    expect_s3_class(err_conf, "eplusr_error_validity_check")
    expect_equal(length(unique(err_conf$data$conflict_name$object_id)), 2L)
    expect_true(all(err_conf$data$conflict_name$field_index <= 3L))
    expect_null(attr(conf_env$value, "index"))

    # Schedule:Week:Compact "For:" choice prefix handling
    idf_swc <- empty_idf(LATEST_EPLUS_VER)
    with_option(list(validate_level = "none"), {
        idf_swc$add(
            Schedule_Day_Hourly = list("DaySch"),
            Schedule_Week_Compact = list("WeekSch", "For: AllDays", "DaySch")
        )
    })
    v_swc <- idf_swc$validate(level = custom_validate(choice = TRUE))
    expect_equal(nrow(v_swc$invalid_choice), 0L)
})

test_that("validate_objects() and check_invalid_reference() return pure ref_delta without mutating idf_env$reference", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idf_env <- get_priv_env(idf)$idf_env()
    idd_env <- get_priv_env(idf)$idd_env()

    ref_addr0 <- data.table::address(idf_env$reference)
    ref_snap0 <- data.table::copy(idf_env$reference)

    # Valid new referencing object: standalone validate_objects() exposes ref_delta
    # and leaves idf_env$reference 100% untouched (same pointer & identical rows)
    l <- expand_idf_dots_value(idd_env, idf_env, Construction = list("PureConst", "R13LAYER"))
    l$object <- assign_new_id(idf_env, l$object, "object")
    data.table::set(l$value, NULL, "object_id", l$object$object_id[l$value$rleid])
    l$value <- assign_new_id(idf_env, l$value, "value")

    v_ok <- validate_objects(idd_env, idf_env, l$object, l$value, reference = TRUE)
    expect_equal(count_check_error(v_ok), 0L)
    expect_identical(data.table::address(idf_env$reference), ref_addr0)
    expect_identical(idf_env$reference, ref_snap0)

    rd <- attr(v_ok, "ref_delta", exact = TRUE)
    expect_s3_class(rd, "data.table")
    expect_equal(nrow(rd), 1L)
    expect_identical(rd$object_id, l$object$object_id)
    expect_identical(rd$src_object_id, 12L)

    # Invalid reference: no ref_delta attached and idf_env$reference untouched
    l_bad <- expand_idf_dots_value(idd_env, idf_env, Construction = list("BadConst", "NoSuchMat"))
    l_bad$object <- assign_new_id(idf_env, l_bad$object, "object")
    data.table::set(l_bad$value, NULL, "object_id", l_bad$object$object_id[l_bad$value$rleid])
    l_bad$value <- assign_new_id(idf_env, l_bad$value, "value")

    v_bad <- validate_objects(idd_env, idf_env, l_bad$object, l_bad$value, reference = TRUE)
    expect_equal(nrow(v_bad$invalid_reference), 1L)
    expect_null(attr(v_bad, "ref_delta", exact = TRUE))
    expect_identical(data.table::address(idf_env$reference), ref_addr0)
    expect_identical(idf_env$reference, ref_snap0)
})

test_that("check_incomplete_extensible() handles all extensible group edge cases without mutation", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idd_env <- get_priv_env(idf)$idd_env()

    # Non-extensible classes only -> fast exit, 0 errors
    idf_nonext <- empty_idf(LATEST_EPLUS_VER)
    with_option(list(validate_level = "none"), {
        idf_nonext$add(
            Material = list("Mat1", "Smooth", 0.1, 0.5, 500, 1000)
        )
    })
    v_nonext <- idf_nonext$validate(level = custom_validate(extensible = TRUE))
    expect_equal(nrow(v_nonext$incomplete_extensible), 0L)

    # Helper to construct a standalone BuildingSurface:Detailed env with 4 vertex groups
    make_ext_env <- function() {
        env_in <- list2env(parse_idf_file(idftext("idf")))
        env_in$validity <- empty_validity()
        add_joined_cols(env_in$object, env_in$value, "object_id", c("class_id", "object_name"))
        add_class_property(idd_env, env_in$value, c("class_id", "class_name"))
        add_field_property(idd_env, env_in$value, c(
            "extensible_group", "field_index", "field_name", "units", "ip_units",
            "type_enum"
        ))
        env_in
    }

    # 1. Complete groups -> 0 errors
    env1 <- make_ext_env()
    expect_equal(nrow(check_incomplete_extensible(idd_env, env1, env1)$validity$incomplete_extensible), 0L)

    # 2. Trailing all-NA extensible groups (group 4 all NA) -> 0 errors
    env2 <- make_ext_env()
    invisible(env2$value[extensible_group == 4L, value_chr := NA_character_])
    expect_equal(nrow(check_incomplete_extensible(idd_env, env2, env2)$validity$incomplete_extensible), 0L)

    # 3. Trailing two all-NA extensible groups (groups 3 and 4 all NA) -> 0 errors
    env3 <- make_ext_env()
    invisible(env3$value[extensible_group >= 3L, value_chr := NA_character_])
    expect_equal(nrow(check_incomplete_extensible(idd_env, env3, env3)$validity$incomplete_extensible), 0L)

    # 4. All extensible groups NA for an object -> 0 errors in incomplete_extensible
    env4 <- make_ext_env()
    invisible(env4$value[extensible_group > 0L, value_chr := NA_character_])
    expect_equal(nrow(check_incomplete_extensible(idd_env, env4, env4)$validity$incomplete_extensible), 0L)

    # 5. Partial final active group (group 4 has 1 NA, 2 non-NA) -> only that NA flagged
    env5 <- make_ext_env()
    g4_rows <- which(env5$value$extensible_group == 4L)
    invisible(env5$value[g4_rows[[2L]], value_chr := NA_character_])
    res5 <- check_incomplete_extensible(idd_env, env5, env5)$validity$incomplete_extensible
    expect_equal(nrow(res5), 1L)
    expect_equal(res5$value_id, env5$value$value_id[g4_rows[[2L]]])

    # 6. Earlier gap (group 2 all NA, group 3 partial NA, group 4 filled) with unsorted value_id
    env6 <- make_ext_env()
    invisible(env6$value[extensible_group == 2L, value_chr := NA_character_])
    g3_rows <- which(env6$value$extensible_group == 3L)
    invisible(env6$value[g3_rows[[1L]], value_chr := NA_character_])
    # Reverse value table row order to ensure output is still sorted ascending by value_id
    env6$value <- env6$value[rev(seq_len(nrow(env6$value)))]
    res6 <- check_incomplete_extensible(idd_env, env6, env6)$validity$incomplete_extensible
    expect_equal(nrow(res6), 4L)
    expect_false(is.unsorted(res6$value_id))
    expect_equal(res6$field_index, c(15L, 16L, 17L, 18L))

    # 7. Fallback path (can_index_field == FALSE) produces exact parity with fast indexed path
    env7_fast <- make_ext_env()
    invisible(env7_fast$value[extensible_group == 3L, value_chr := NA_character_])
    res7_fast <- check_incomplete_extensible(idd_env, env7_fast, env7_fast)$validity$incomplete_extensible

    env7_slow <- make_ext_env()
    invisible(env7_slow$value[extensible_group == 3L, value_chr := NA_character_])
    slow_cache <- get_idd_cache(idd_env)
    slow_cache$can_index_field <- FALSE
    env7_slow$idd_cache <- slow_cache
    res7_slow <- check_incomplete_extensible(idd_env, env7_slow, env7_slow)$validity$incomplete_extensible
    expect_identical(res7_slow, res7_fast)

    # 8. Core tables are strictly read-only with zero secondary index attachment
    idf_chk <- idf$clone(deep = TRUE)
    chk_env <- get_priv_env(idf_chk)$idf_env()
    chk_idd <- get_priv_env(idf_chk)$idd_env()
    setattr(chk_env$object, "index", NULL)
    setattr(chk_env$value, "index", NULL)
    setattr(chk_env$reference, "index", NULL)
    setattr(chk_idd$class, "index", NULL)
    setattr(chk_idd$field, "index", NULL)
    obj_cols <- copy(names(chk_env$object))
    val_cols <- copy(names(chk_env$value))
    v_ext <- idf_chk$validate(level = custom_validate(extensible = TRUE))
    expect_equal(nrow(v_ext$incomplete_extensible), 0L)
    expect_identical(names(chk_env$object), obj_cols)
    expect_identical(names(chk_env$value), val_cols)
    expect_null(attr(chk_env$object, "index"))
    expect_null(attr(chk_env$value, "index"))
    expect_null(attr(chk_env$reference, "index"))
    expect_null(attr(chk_idd$class, "index"))
    expect_null(attr(chk_idd$field, "index"))
})

test_that("idf$validate() generation-keyed cache hits, isolates copies, invalidates on mutations, and bypasses bare envs", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idf_env <- get_priv_env(idf)$idf_env()
    idd_env <- get_priv_env(idf)$idd_env()

    expect_false(exists(".idf_validate_cache", envir = idf_env, inherits = FALSE))

    # Cold validate populates .idf_validate_cache on managed State-Store env
    v_final1 <- idf$validate("final")
    expect_true(exists(".idf_validate_cache", envir = idf_env, inherits = FALSE))
    cache1 <- idf_env$.idf_validate_cache
    expect_identical(cache1$generation, idf_state_get(idf_env)$generation)
    expect_true(exists("1111111111", envir = cache1$entries, inherits = FALSE))

    # Warm validate returns exact equal result
    v_final2 <- idf$validate("final")
    expect_identical(v_final2, v_final1)

    # Canonical level key: custom list with permuted names hits same cache entry as "draft"
    v_draft1 <- idf$validate("draft")
    expect_true(exists("0010011110", envir = idf_env$.idf_validate_cache$entries, inherits = FALSE))
    perm_draft <- list(
        reference = FALSE, range = TRUE, choice = TRUE, type = TRUE,
        auto_field = TRUE, required_field = FALSE, extensible = FALSE,
        unique_name = TRUE, unique_object = FALSE, required_object = FALSE
    )
    n_entries_before <- length(ls(idf_env$.idf_validate_cache$entries))
    v_draft2 <- idf$validate(perm_draft)
    expect_identical(v_draft2, v_draft1)
    expect_identical(length(ls(idf_env$.idf_validate_cache$entries)), n_entries_before)

    # "none" level also caches and matches empty_validity()
    v_none1 <- idf$validate("none")
    v_none2 <- idf$validate("none")
    expect_identical(v_none1, v_none2)
    expect_equal(count_check_error(v_none1), 0L)

    # Deep copy safety: mutating returned tables (cold or warm) never corrupts cache
    v_mut <- idf$validate("final")
    v_mut$missing_object <- c("FakeMissing")
    data.table::set(v_mut$invalid_numeric, NULL, "extra_col", integer(0L))
    v_mut$invalid_range <- rbindlist(list(v_mut$invalid_range, list(
        object_id = 999L, object_name = "Fake", class_id = 1L, class_name = "Fake",
        field_id = 1L, field_index = 1L, field_name = "Fake", units = NA_character_,
        ip_units = NA_character_, type_enum = 1L, value_id = "1",
        value_chr = "1", value_num = "1"
    )))
    v_after_mut <- idf$validate("final")
    expect_identical(v_after_mut$missing_object, character(0L))
    expect_false("extra_col" %in% names(v_after_mut$invalid_numeric))
    expect_equal(nrow(v_after_mut$invalid_range), 0L)

    # Mutation invalidation: $add() with invalid field advances generation & invalidates cache
    gen0 <- idf_state_get(idf_env)$generation
    with_option(list(validate_level = "none"), {
        idf$add(Material = list(
            Name = "BadMat", Roughness = "NotRough", Thickness = -1,
            Conductivity = 0.5, Density = 500, Specific_Heat = 1000
        ))
    })
    expect_gt(idf_state_get(idf_env)$generation, gen0)
    v_after_add <- idf$validate("final")
    expect_gt(nrow(v_after_add$invalid_choice), 0L)
    expect_gt(nrow(v_after_add$invalid_range), 0L)
    expect_identical(idf_env$.idf_validate_cache$generation, idf_state_get(idf_env)$generation)

    # $set() fixing those fields invalidates cache again
    gen1 <- idf_state_get(idf_env)$generation
    idf$set(BadMat = list(Roughness = "Smooth", Thickness = 0.1))
    expect_gt(idf_state_get(idf_env)$generation, gen1)
    v_after_set <- idf$validate("final")
    expect_equal(nrow(v_after_set$invalid_choice), 0L)
    expect_equal(nrow(v_after_set$invalid_range), 0L)

    # IdfObject$set(), $rename(), $dup(), $del(), $replace_value(), $update(), $purge()
    gen_prev <- idf_state_get(idf_env)$generation
    with_option(list(validate_level = "none"), {
        idf$Material$BadMat$set(Thickness = -5)
    })
    expect_gt(idf_state_get(idf_env)$generation, gen_prev)
    expect_equal(nrow(idf$validate("final")$invalid_range), 1L)

    gen_prev <- idf_state_get(idf_env)$generation
    idf$update(data.table(id = idf$Material$BadMat$id(), class = "Material", index = 3L, value = "0.2"))
    expect_gt(idf_state_get(idf_env)$generation, gen_prev)
    expect_equal(nrow(idf$validate("final")$invalid_range), 0L)

    gen_prev <- idf_state_get(idf_env)$generation
    idf$rename(BadMatRenamed = "BadMat")
    expect_gt(idf_state_get(idf_env)$generation, gen_prev)
    expect_equal(count_check_error(idf$validate("final")), 0L)

    gen_prev <- idf_state_get(idf_env)$generation
    idf$dup(BadMatDup = "BadMatRenamed")
    expect_gt(idf_state_get(idf_env)$generation, gen_prev)
    expect_equal(count_check_error(idf$validate("final")), 0L)

    gen_prev <- idf_state_get(idf_env)$generation
    with_option(list(validate_level = "none"), {
        idf$replace_value("^0\\.2$", "-9", class = "Material")
    })
    expect_gt(idf_state_get(idf_env)$generation, gen_prev)
    expect_gt(nrow(idf$validate("final")$invalid_range), 0L)

    gen_prev <- idf_state_get(idf_env)$generation
    idf$del("BadMatRenamed")
    expect_gt(idf_state_get(idf_env)$generation, gen_prev)

    gen_prev <- idf_state_get(idf_env)$generation
    idf$purge("BadMatDup")
    expect_gt(idf_state_get(idf_env)$generation, gen_prev)
    expect_equal(count_check_error(idf$validate("final")), 0L)

    # CoW clone isolation: mutating clone invalidates only clone's cache
    idf_clone <- idf$clone(deep = TRUE)
    expect_equal(count_check_error(idf$validate("final")), 0L)
    expect_equal(count_check_error(idf_clone$validate("final")), 0L)
    with_option(list(validate_level = "none"), {
        idf_clone$add(Building = list("DupBld"))
    })
    expect_gt(nrow(idf_clone$validate("final")$duplicate_object), 0L)
    expect_equal(nrow(idf$validate("final")$duplicate_object), 0L)

    # Direct table pointer / nrow replacement without bumping generation still invalidates cache
    idf_ptr <- idf$clone(deep = TRUE)
    expect_equal(nrow(idf_ptr$validate("final")$invalid_reference), 0L)
    ptr_env <- get_priv_env(idf_ptr)$idf_env()
    ptr_env$reference <- ptr_env$reference[0L]
    expect_gt(nrow(idf_ptr$validate("final")$invalid_reference), 0L)

    # Unmanaged bare environment bypasses cache completely and always computes fresh
    bare_env <- new.env(parent = emptyenv())
    bare_env$object <- copy(idf_env$object)
    bare_env$value <- copy(idf_env$value)
    bare_env$reference <- copy(idf_env$reference)
    expect_null(idf_state_get(bare_env))

    v_bare1 <- validate_on_level(idd_env, bare_env, level = "final")
    expect_false(exists(".idf_validate_cache", envir = bare_env, inherits = FALSE))
    expect_equal(nrow(v_bare1$invalid_range), 0L)

    # Mutate bare_env$value in place (same table address & nrow, no state store)
    r_mat_thk <- which(bare_env$value$field_id == get_idd_field(idd_env, "Material", "Thickness")$field_id)[[1L]]
    set(bare_env$value, r_mat_thk, "value_chr", "-10")
    set(bare_env$value, r_mat_thk, "value_num", -10)
    v_bare2 <- validate_on_level(idd_env, bare_env, level = "final")
    expect_false(exists(".idf_validate_cache", envir = bare_env, inherits = FALSE))
    expect_equal(nrow(v_bare2$invalid_range), 1L)
})

test_that("validate_objects() and validate_on_level() dirty_idx seam restricts field checks and keeps coupled checks exact", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idf_env <- get_priv_env(idf)$idf_env()
    idd_env <- get_priv_env(idf)$idd_env()

    # Build a partial Material + Construction edit table with multiple deliberate errors
    mat_id <- idf$object_id("Material")[[1L]][[1L]]
    con_id <- idf$object_id("Construction")[[1L]][[1L]]
    dt_obj <- copy(get_idf_object(idd_env, idf_env, object = c(mat_id, con_id)))
    dt_val <- copy(get_idf_value(idd_env, idf_env, object = c(mat_id, con_id)))

    # Introduce errors across distinct rows of dt_val:
    # row_rough: invalid choice, row_thk: invalid range, row_cond: invalid autosize,
    # row_dens: invalid numeric, row_layer: invalid reference
    row_name <- which(dt_val$object_id == mat_id & dt_val$field_index == 1L)
    row_rough <- which(dt_val$object_id == mat_id & dt_val$field_index == 2L)
    row_thk <- which(dt_val$object_id == mat_id & dt_val$field_index == 3L)
    row_cond <- which(dt_val$object_id == mat_id & dt_val$field_index == 4L)
    row_dens <- which(dt_val$object_id == mat_id & dt_val$field_index == 5L)
    row_layer <- which(dt_val$object_id == con_id & dt_val$field_index == 2L)

    set(dt_val, row_rough, "value_chr", "BadRoughness")
    set(dt_val, row_thk, c("value_chr", "value_num"), list("-5", -5))
    set(dt_val, row_cond, c("value_chr", "value_num"), list("autosize", NA_real_))
    set(dt_val, row_dens, c("value_chr", "value_num"), list("not_a_num", NA_real_))
    set(dt_val, row_layer, "value_chr", "NoSuchMat")

    # 1. dirty_idx = NULL checks all rows (existing behavior)
    v_all <- validate_on_level(idd_env, idf_env, dt_obj, dt_val, level = "final", dirty_idx = NULL)
    expect_equal(nrow(v_all$invalid_choice), 1L)
    expect_equal(nrow(v_all$invalid_range), 1L)
    expect_equal(nrow(v_all$invalid_autosize), 1L)
    expect_equal(nrow(v_all$invalid_numeric), 1L)
    expect_equal(nrow(v_all$invalid_reference), 1L)

    # 2. dirty_idx = integer(0L) skips all field checks and produces NULL ref_delta
    v_empty <- validate_on_level(idd_env, idf_env, dt_obj, dt_val, level = "final", dirty_idx = integer(0L))
    expect_equal(count_check_error(v_empty), 0L)
    expect_null(attr(v_empty, "ref_delta", exact = TRUE))

    # 3. dirty_idx restricted to row_thk catches ONLY invalid_range (and leaves ref_delta NULL)
    v_thk <- validate_on_level(idd_env, idf_env, dt_obj, dt_val, level = "final", dirty_idx = row_thk)
    expect_equal(nrow(v_thk$invalid_range), 1L)
    expect_equal(v_thk$invalid_range$value_id, dt_val$value_id[row_thk])
    expect_equal(nrow(v_thk$invalid_choice), 0L)
    expect_equal(nrow(v_thk$invalid_autosize), 0L)
    expect_equal(nrow(v_thk$invalid_numeric), 0L)
    expect_equal(nrow(v_thk$invalid_reference), 0L)
    expect_null(attr(v_thk, "ref_delta", exact = TRUE))

    # 4. Unsorted / duplicated dirty_idx is normalized cleanly and preserves row order
    v_multi <- validate_objects(
        idd_env, idf_env, dt_obj, dt_val,
        choice = TRUE, range = TRUE, auto_field = TRUE, type = TRUE, reference = TRUE,
        dirty_idx = c(row_dens, row_rough, row_dens, row_thk)
    )
    expect_equal(nrow(v_multi$invalid_choice), 1L)
    expect_equal(nrow(v_multi$invalid_range), 1L)
    expect_equal(nrow(v_multi$invalid_numeric), 1L)
    expect_equal(nrow(v_multi$invalid_autosize), 0L)
    expect_equal(nrow(v_multi$invalid_reference), 0L)

    # 5. ref_delta resolved ONLY for dirty valid object_list rows; NULL when non-object_list dirty
    ref_addr0 <- data.table::address(idf_env$reference)
    set(dt_val, row_layer, "value_chr", "R13LAYER")
    v_ref_dirty <- validate_on_level(idd_env, idf_env, dt_obj, dt_val, level = "final", dirty_idx = row_layer)
    expect_equal(count_check_error(v_ref_dirty), 0L)
    rd <- attr(v_ref_dirty, "ref_delta", exact = TRUE)
    expect_s3_class(rd, "data.table")
    expect_equal(nrow(rd), 1L)
    expect_identical(rd$value_id, dt_val$value_id[row_layer])
    expect_identical(data.table::address(idf_env$reference), ref_addr0)

    # 6. Coupled conflict_name: runs when is_name row is dirty OR dt_object name changed,
    #    skipped when non-name row is dirty and dt_object name unchanged
    mat_ids <- idf$object_id("Material")[[1L]]
    if (length(mat_ids) >= 2L) {
        m1_id <- mat_ids[[1L]]
        m2_nm <- idf$object_name("Material")[[1L]][[2L]]
        o1 <- copy(get_idf_object(idd_env, idf_env, object = m1_id))
        v1 <- copy(get_idf_value(idd_env, idf_env, object = m1_id))
        r1_name <- which(v1$field_index == 1L)
        r1_thk <- which(v1$field_index == 3L)

        # Rename object in o1 + v1 to conflict with m2_nm
        set(o1, 1L, c("object_name", "object_name_lower"), list(m2_nm, tolower(m2_nm)))
        set(v1, r1_name, "value_chr", m2_nm)

        # Dirty name field -> catches conflict_name
        v_cn1 <- validate_on_level(idd_env, idf_env, o1, v1, level = custom_validate(unique_name = TRUE), dirty_idx = r1_name)
        expect_gt(nrow(v_cn1$conflict_name), 0L)

        # Even if dirty_idx only lists r1_thk, dt_object name change still triggers conflict_name
        v_cn2 <- validate_on_level(idd_env, idf_env, o1, v1, level = custom_validate(unique_name = TRUE), dirty_idx = r1_thk)
        expect_gt(nrow(v_cn2$conflict_name), 0L)

        # Unchanged object name + non-name dirty_idx -> skips conflict_name cleanly
        o1_orig <- copy(get_idf_object(idd_env, idf_env, object = m1_id))
        v1_orig <- copy(get_idf_value(idd_env, idf_env, object = m1_id))
        v_cn0 <- validate_on_level(idd_env, idf_env, o1_orig, v1_orig, level = custom_validate(unique_name = TRUE), dirty_idx = r1_thk)
        expect_equal(nrow(v_cn0$conflict_name), 0L)
    }

    # 7. Coupled incomplete_extensible: checks ALL fields of objects with a dirty extensible field,
    #    skips completely when only non-extensible fields are dirty
    srf_ids <- idf$object_id("BuildingSurface:Detailed")[[1L]]
    srf_obj <- copy(get_idf_object(idd_env, idf_env, object = srf_ids[1:2]))
    srf_val <- copy(get_idf_value(idd_env, idf_env, object = srf_ids[1:2]))
    add_field_property(idd_env, srf_val, "extensible_group")

    # Introduce an NA gap in extensible_group == 2 of BOTH surfaces
    s1_g2 <- which(srf_val$object_id == srf_ids[[1L]] & srf_val$extensible_group == 2L)
    s2_g2 <- which(srf_val$object_id == srf_ids[[2L]] & srf_val$extensible_group == 2L)
    set(srf_val, c(s1_g2[[1L]], s2_g2[[1L]]), c("value_chr", "value_num"), list(NA_character_, NA_real_))

    # Only a non-extensible field of surface 1 is dirty -> incomplete_extensible skipped
    s1_nonext <- which(srf_val$object_id == srf_ids[[1L]] & srf_val$extensible_group == 0L)[[1L]]
    v_ext_skip <- validate_objects(idd_env, idf_env, srf_obj, srf_val, extensible = TRUE, dirty_idx = s1_nonext)
    expect_equal(nrow(v_ext_skip$incomplete_extensible), 0L)

    # A later extensible field (group 4) of surface 1 is dirty -> catches surface 1's group 2 NA,
    # while leaving untouched surface 2 alone!
    s1_g4 <- which(srf_val$object_id == srf_ids[[1L]] & srf_val$extensible_group == 4L)[[1L]]
    v_ext_hit <- validate_objects(idd_env, idf_env, srf_obj, srf_val, extensible = TRUE, dirty_idx = s1_g4)
    expect_equal(nrow(v_ext_hit$incomplete_extensible), 1L)
    expect_identical(v_ext_hit$incomplete_extensible$object_id, srf_ids[[1L]])
    expect_identical(v_ext_hit$incomplete_extensible$value_id, srf_val$value_id[s1_g2[[1L]]])
})
# }}}

# INCREMENTAL WHOLE-MODEL VALIDATION & CHOICE CACHE {{{
test_that("incremental whole-model validate() matches fresh full validation bit-for-bit", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)
    on.exit(eplusr_option(validate_level = "final"), add = TRUE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idf_env <- get_priv_env(idf)$idf_env()
    idd_env <- get_priv_env(idf)$idd_env()

    fresh_full <- function(model, level = "final") {
        cl <- model$clone(deep = TRUE)
        cl_env <- get_priv_env(cl)$idf_env()
        if (exists(".idf_validate_cache", envir = cl_env, inherits = FALSE)) {
            rm(".idf_validate_cache", envir = cl_env)
        }
        cl$validate(level)
    }

    assert_inc_parity <- function(model, level = "final") {
        got <- model$validate(level)
        exp <- fresh_full(model, level)
        expect_equal(got, exp)
        expect_identical(model$is_valid(level), count_check_error(exp) == 0L)
    }

    # Initial warm validation populates cache + IDD lowercase choice cache
    assert_inc_parity(idf, "final")
    expect_false(is.null(get_idd_cache(idd_env)$choice_lower))
    expect_true(exists(".idf_validate_cache", envir = idf_env, inherits = FALSE))

    # 1. Valid numeric edit -> incremental path, exact parity
    mat <- idf$Material[[1L]]
    mat$Thickness <- 0.25
    assert_inc_parity(idf, "final")

    # 2. Invalid range edit (with validate_level = "none")
    without_checking(mat$Thickness <- -5)
    assert_inc_parity(idf, "final")
    assert_inc_parity(idf, "draft")

    # 3. Invalid choice edit
    without_checking(mat$Roughness <- "NotARoughness")
    assert_inc_parity(idf, "final")

    # 4. Invalid autosize and autocalculate
    without_checking(mat$Conductivity <- "autosize")
    assert_inc_parity(idf, "final")
    without_checking(mat$Density <- "autocalculate")
    assert_inc_parity(idf, "final")

    # 5. Invalid numeric (string in numeric field) and invalid character (comma)
    without_checking(mat$Specific_Heat <- "bad_number")
    assert_inc_parity(idf, "final")
    without_checking(idf$Building$Terrain <- "City,Invalid")
    assert_inc_parity(idf, "final")

    # 6. Invalid reference edit on Construction
    con <- idf$Construction[[1L]]
    without_checking(con$Outside_Layer <- "NON_EXISTENT_MAT")
    assert_inc_parity(idf, "final")

    # 7. Fix errors back to valid state and verify incremental splice clears them
    without_checking({
        mat$set(Roughness = "MediumRough", Thickness = 0.1, Conductivity = 1.7,
            Density = 2240, Specific_Heat = 836.8)
        idf$Building$Terrain <- "Suburbs"
        con$Outside_Layer <- "R13LAYER"
    })
    assert_inc_parity(idf, "final")

    # 8. Extensible group break on BuildingSurface:Detailed
    srf <- idf$BuildingSurface_Detailed[[1L]]
    without_checking(srf$set(Vertex_1_X_coordinate = NULL, .default = FALSE, .empty = TRUE))
    assert_inc_parity(idf, "final")
    without_checking(srf$set(Vertex_1_X_coordinate = 0))
    assert_inc_parity(idf, "final")

    # 9. Name change falls back to full validation cleanly
    idf$rename(R13_RENAMED = "R13LAYER")
    assert_inc_parity(idf, "final")

    # 10. Structural add / dup / del fall back to full validation cleanly
    added <- idf$add(Material_NoMass = list("ExtraMat", "Rough", 2.0))
    assert_inc_parity(idf, "final")
    duped <- idf$dup(added[[1L]]$id())
    assert_inc_parity(idf, "final")
    idf$del(duped[[1L]]$id(), .force = TRUE)
    assert_inc_parity(idf, "final")

    # 11. CoW clone isolation: editing clone does not corrupt parent's cached validity
    idf_cl <- idf$clone(deep = TRUE)
    expect_true(idf$is_valid("final"))
    expect_true(idf_cl$is_valid("final"))
    without_checking(idf_cl$Material[[1L]]$Thickness <- -1)
    expect_false(idf_cl$is_valid("final"))
    expect_true(idf$is_valid("final"))
    assert_inc_parity(idf_cl, "final")
    assert_inc_parity(idf, "final")

    # 12. Comment-only edit hits zero-dirty-oid fast path; multiple errors splice & sort accurately
    idf_cm <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    v_cm0 <- idf_cm$validate("final")
    idf_cm$object(14L)$comment("comment only", append = NULL)
    expect_identical(idf_cm$validate("final"), v_cm0)

    # Multiple errors across two objects (comb splice + radixorder sorting + partial removal)
    without_checking(idf_cm$Material_NoMass$R31LAYER$Thermal_Resistance <- -5)
    assert_inc_parity(idf_cm, "final")
    without_checking(idf_cm$Material_NoMass$R13LAYER$Thermal_Resistance <- -2)
    assert_inc_parity(idf_cm, "final")
    without_checking(idf_cm$Material_NoMass$R31LAYER$Thermal_Resistance <- 5.456)
    assert_inc_parity(idf_cm, "final")

    # Fallback when editing an already-duplicated unique object or already-conflicting named object
    without_checking(idf_cm$add(Building = list("DupBldg")))
    v_dup <- idf_cm$validate("final")
    expect_gt(nrow(v_dup$duplicate_object), 0L)
    bldg1 <- idf_cm$objects_in_class("Building")[[1L]]
    without_checking(bldg1$Terrain <- "City")
    assert_inc_parity(idf_cm, "final")

    idf_cn <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    without_checking(idf_cn$add(Material_NoMass = list("R13LAYER", "Rough", 2.0)))
    v_cn <- idf_cn$validate("final")
    expect_gt(nrow(v_cn$conflict_name), 0L)
    without_checking(idf_cn$Material_NoMass[[1L]]$Thermal_Resistance <- 3.0)
    assert_inc_parity(idf_cn, "final")
})
# }}}

# vim: set fdm=marker:
