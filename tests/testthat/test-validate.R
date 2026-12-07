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
# }}}

# vim: set fdm=marker:
