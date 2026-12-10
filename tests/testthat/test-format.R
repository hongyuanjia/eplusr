test_that("Formatting", {
    skip_on_cran()

    local_reproducible_output(unicode = TRUE)
    # only test on UTF-8 supported platform
    skip_if_not(cli::is_utf8_output())

    # IDD {{{
    idd_parsed <- parse_idd_file(idftext("idd", "9.9.9"))

    expect_equal(format_name(idd_parsed$field),
        c("!- Test Field",
          "!- Test Character Field 1",
          "!- Test Numeric Field 1 {m}",
          "!- Test Numeric Field 2",
          "!- Test Character Field 2"
        )
    )

    expect_equal(format_index(idd_parsed$field), as.character(c(1, 1:4)))

    expect_equal(format_index(idd_parsed$field, required = TRUE),
        c("1 ", "1*", "2 ", "3 ", "4 ")
    )

    expect_equal(format_field(idd_parsed$field, leading = 2),
        c("  !- Test Field",
          "  !- Test Character Field 1",
          "  !- Test Numeric Field 1 {m}",
          "  !- Test Numeric Field 2",
          "  !- Test Character Field 2"
        )
    )

    expect_equal(format_field(idd_parsed$field, leading = 2, prefix = FALSE),
        c("  Test Field",
          "  Test Character Field 1",
          "  Test Numeric Field 1 {m}",
          "  Test Numeric Field 2",
          "  Test Character Field 2"
        )
    )

    expect_equal(
        format_field(
            copy(idd_parsed$field[1:2])[, value_chr := c("Alpha", "Beta")],
            leading = 2, sep_at = 10, field = FALSE
        ),
        c("  Alpha,", "  Beta;")
    )
    expect_equal(format_objects(idd_parsed$group, component = "group")$out,
        c("Group: <TestGroup1>", "Group: <TestGroup2>")
    )
    expect_error(format_objects(idd_parsed$group, component = c("group", "class"))$out)
    expect_equal(format_objects(idd_parsed$class, component = "class")$out,
        c("Class: <TestSimple>", "Class: <TestSlash>")
    )
    expect_equal(
        format_objects(idd_parsed$group[idd_parsed$class, on = "group_id"],
            component = c("group", "class"), brief = TRUE)$out,
        c("[1<C>] Group: <TestGroup1>", "[1<C>] Group: <TestGroup2>")
    )
    expect_equal(
        format_objects(idd_parsed$group[idd_parsed$class, on = "group_id"],
            component = c("group", "class"), brief = FALSE)$out,
        list(
            c("Group: <TestGroup1>", "└─ Class: <TestSimple>", ""),
            c("Group: <TestGroup2>", "└─ Class: <TestSlash>", "")
        )
    )
    expect_equal(format_objects(idd_parsed$field, component = "field")$out,
        c("Field: <1: Test Field>",
          "Field: <1: Test Character Field 1>",
          "Field: <2: Test Numeric Field 1 {m}>",
          "Field: <3: Test Numeric Field 2>",
          "Field: <4: Test Character Field 2>"
        )
    )
    expect_equal(
        format_objects(
            idd_parsed$class[, .(group_id, class_id, class_name)][
            idd_parsed$field[, .(class_id, field_id, field_index, field_name, units, ip_units)], on = "class_id"],
            c("class", "field"), brief = FALSE)$out,
        list(
            c("Class: <TestSimple>",
              "└─ Field: <1: Test Field>", ""
            ),
            c("Class: <TestSlash>",
              "├─ Field: <1: Test Character Field 1>",
              "│─ Field: <2: Test Numeric Field 1 {m}>",
              "│─ Field: <3: Test Numeric Field 2>",
              "└─ Field: <4: Test Character Field 2>",
              ""
            )
        )
    )
    expect_equal(
        format_objects(
            idd_parsed$group[
            idd_parsed$class[, .(group_id, class_id, class_name)], on = "group_id"][
            idd_parsed$field[, .(class_id, field_id, field_index, field_name, units, ip_units)], on = "class_id"],
            c("group", "class", "field"))$out,
        list(
            c("Group: <TestGroup1>",
              "└─ [1<F>] Class: <TestSimple>",
              ""
            ),
            c("Group: <TestGroup2>",
              "└─ [4<F>] Class: <TestSlash>",
              ""
            )
        )
    )
    expect_equal(
        format_objects(
            idd_parsed$group[
            idd_parsed$class[, .(group_id, class_id, class_name)], on = "group_id"][
            idd_parsed$field[, .(class_id, field_id, field_index, field_name, units, ip_units)], on = "class_id"],
            c("group", "class", "field"), brief = FALSE)$out,
        list(
            list( "Group: <TestGroup1>",
                c("└─ Class: <TestSimple>",
                  "   └─ Field: <1: Test Field>",
                  "   ")
            ),
            list( "Group: <TestGroup2>",
                c("└─ Class: <TestSlash>",
                  "   ├─ Field: <1: Test Character Field 1>",
                  "   │─ Field: <2: Test Numeric Field 1 {m}>",
                  "   │─ Field: <3: Test Numeric Field 2>",
                  "   └─ Field: <4: Test Character Field 2>",
                  "   ")
            )
        )
    )

    expect_equal(
        format_objects(
            idd_parsed$group[
            idd_parsed$class[, .(group_id, class_id, class_name)], on = "group_id"][
            idd_parsed$field[, .(class_id, field_id, field_index, field_name, units, ip_units)], on = "class_id"],
            c("field", "class"), brief = FALSE)$out,
        list(
            c("Class: <TestSimple>",
              "└─ Field: <1: Test Field>",
              ""
            ),
            c("Class: <TestSlash>",
              "├─ Field: <1: Test Character Field 1>",
              "│─ Field: <2: Test Numeric Field 1 {m}>",
              "│─ Field: <3: Test Numeric Field 2>",
              "└─ Field: <4: Test Character Field 2>",
              ""
            )
        )
    )

    expect_equal(
        format_objects(
            idd_parsed$group[
            idd_parsed$class[, .(group_id, class_id, class_name)], on = "group_id"][
            idd_parsed$field[, .(class_id, field_id, field_index, field_name, units, ip_units)], on = "class_id"],
            c("field", "group"), brief = FALSE)$out,
        list(
            c("Group: <TestGroup1>",
              "└─ Field: <1: Test Field>",
              ""
            ),
            c("Group: <TestGroup2>",
              "├─ Field: <1: Test Character Field 1>",
              "│─ Field: <2: Test Numeric Field 1 {m}>",
              "│─ Field: <3: Test Numeric Field 2>",
              "└─ Field: <4: Test Character Field 2>",
              ""
            )
        )
    )

    # Relation
    expect_equal(format_idd_relation(data.table()), data.table(class_id = integer(), fmt = list()))
    expect_equal(
        format_idd_relation(get_idd_relation(idd_parsed, direction = "ref_by", name = TRUE), "ref_by")$fmt,
        c("Class: <TestSimple>",
          "└─ Field: <1: Test Field>",
          "   ^~~~~~~~~~~~~~~~~~~~~~",
          "   └─ Class: <TestSlash>",
          "      └─ Field: <1: Test Character Field 1>",
          ""
        )
    )
    expect_equal(
        format_idd_relation(get_idd_relation(idd_parsed, direction = "ref_to", name = TRUE), "ref_to")$fmt,
        c("Class: <TestSlash>",
          "└─ Field: <1: Test Character Field 1>",
          "   v~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~",
          "   └─ Class: <TestSimple>",
          "      └─ Field: <1: Test Field>",
          ""
        )
    )

    expect_type(idd_latest <- parse_idd_file(find_idd_from_updater(LATEST_EPLUS_VER)), "list")
    expect_equal(format_idd_relation(get_idd_relation(
        idd_latest, NULL,
        field_id = idd_latest$field[
            class_id == idd_latest$class[class_name == "AirLoopHVAC:OutdoorAirSystem:EquipmentList", class_id] &
            field_name == "Component 1 Object Type",
            field_id
        ],
        name = TRUE, class_ref = "all")[1:2])$fmt,
        c("Class: <AirLoopHVAC:OutdoorAirSystem:EquipmentList>",
          "└─ Field: <2: Component 1 Object Type>",
          "   p~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~",
          "   ├─ Class: <ZoneHVAC:TerminalUnit:VariableRefrigerantFlow>",
          "   │  └─ Field: <1: Zone Terminal Unit Name>",
          "   │  ",
          "   └─ Class: <Fan:SystemModel>",
          "      └─ Field: <1: Name>",
          "      "
        )
    )

    expect_s3_class(
        pos <- format_possible(get_iddobj_possible(idd_latest, 4)),
        "IddFieldPossible"
    )
    expect_equal(
        pos$fmt_auto,
        c(
            "* Auto value: <NA>",
            "* Auto value: <NA>",
            "* Auto value: <NA>",
            "* Auto value: <NA>",
            "* Auto value: <NA>",
            "* Auto value: <NA>",
            "* Auto value: <NA>",
            "* Auto value: <NA>",
            "* Auto value: <NA>"
        )
    )
    expect_equal(
        pos$fmt_default,
        c(
            "* Default: \"NONE\"",
            "* Default: 0",
            "* Default: \"Suburbs\"",
            "* Default: 0.04",
            "* Default: 0.4",
            "* Default: \"FullExterior\"",
            "* Default: 25",
            "* Default: 1",
            "* Default: <NA>"
        )
    )
    expect_equal(
        pos$fmt_choice,
        c(
            "* Choice: <NA>",
            "* Choice: <NA>",
            "* Choice:\n  - \"Country\"\n  - \"Suburbs\"\n  - \"City\"\n  - \"Ocean\"\n  - \"Urban\"",
            "* Choice: <NA>",
            "* Choice: <NA>",
            "* Choice:\n  - \"MinimalShadowing\"\n  - \"FullExterior\"\n  - \"FullInteriorAndExterior\"\n  - \"FullExteriorWithReflections\"\n  - \"FullInteriorAndExteriorWithReflections\"",
            "* Choice: <NA>",
            "* Choice: <NA>",
            "* Choice: <NA>"
        )
    )
    # }}}
    # IDF {{{
    expect_warning(format_header(special_format = TRUE))
    expect_equal(format_header(view_in_ip = TRUE)[2], "!-Option SortedOrder ViewInIPunits")

    idd_parsed <- get_priv_env(use_idd(LATEST_EPLUS_VER, "auto"))$m_idd_env
    idf_parsed <- parse_idf_file(idftext("idf", LATEST_EPLUS_VER))
    add_joined_cols(idd_parsed$field, idf_parsed$value, "field_id", c("field_index", "type_enum", "units", "ip_units"))
    # object
    expect_equal(format_objects(idf_parsed$object, component = "object")$out,
        c("Object [ID:1] <WD01>",
          "Object [ID:2] <WALL-1>",
          "Object [ID:3] <WALL-1PF>",
          "Object [ID:4] <WD02>",
          "Object [ID:5]"
        )
    )
    # value
    expect_equal(
        format_objects(get_idf_value(idd_parsed, idf_parsed, property = c("type_enum", "units", "ip_units")),
            component = "value", merge = FALSE)$out[c(1, 2, 4, 5)],
        c('Value: <"WD01">',
          'Value: <"MediumSmooth">',
          "Value: <0.115>",
          "Value: <513>")
    )
    expect_equal(
        format_objects(get_idf_value(idd_parsed, idf_parsed),
            component = "value", merge = TRUE)$out[c(1, 2, 4, 5)],
        c("1: \"WD01\",        !- Name",
          "2: \"MediumSmooth\",!- Roughness",
          "4: 0.115,         !- Conductivity {W/m-K}",
          "5: 513,           !- Density {kg/m3}"
        )
    )
    expect_equal(
        format_objects(get_idf_value(idd_parsed, idf_parsed, property = c("units", "ip_units", "type_enum")),
            component = c("object", "value"))$out[c(1, 2, 4, 5)],
        c("[09<V>] Object [ID:1] <WD01>",
          "[05<V>] Object [ID:2] <WALL-1>",
          "[06<V>] Object [ID:4] <WD02>",
          "[01<V>] Object [ID:5]"
        )
    )
    expect_equal(
        format_objects(get_idf_value(idd_parsed, idf_parsed),
            component = c("object", "value"),
            brief = FALSE)$out[[1L]],
        c("Object [ID:1] <WD01>",
          "├─ 1: \"WD01\",        !- Name",
          "│─ 2: \"MediumSmooth\",!- Roughness",
          "│─ 3: 0.019099999,   !- Thickness {m}",
          "│─ 4: 0.115,         !- Conductivity {W/m-K}",
          "│─ 5: 513,           !- Density {kg/m3}",
          "│─ 6: 1381,          !- Specific Heat {J/kg-K}",
          "│─ 7: 0.9,           !- Thermal Absorptance",
          "│─ 8: 0.78,          !- Solar Absorptance",
          "└─ 9: 0.78;          !- Visible Absorptance",
          ""
        )
    )
    expect_equal(
        format_objects(get_idf_value(idd_parsed, idf_parsed),
            component = c("object", "value"),
            brief = FALSE, merge = FALSE)$out[[1L]],
        c("Object [ID:1] <WD01>",
          "├─ Value: <\"WD01\">",
          "│─ Value: <\"MediumSmooth\">",
          "│─ Value: <0.019099999>",
          "│─ Value: <0.115>",
          "│─ Value: <513>",
          "│─ Value: <1381>",
          "│─ Value: <0.9>",
          "│─ Value: <0.78>",
          "└─ Value: <0.78>",
          ""
        )
    )
    expect_equal(
        unlist(format_objects(get_idf_value(idd_parsed, idf_parsed),
            component = c("object", "field", "value"),
            brief = FALSE, merge = FALSE)$out[[1L]]),
        c("Object [ID:1] <WD01>",
          "├─ Field: <1: Name>",
          "│  └─ Value: <\"WD01\">",
          "│  ",
          "│─ Field: <2: Roughness>",
          "│  └─ Value: <\"MediumSmooth\">",
          "│  ",
          "│─ Field: <3: Thickness {m}>",
          "│  └─ Value: <0.019099999>",
          "│  ",
          "│─ Field: <4: Conductivity {W/m-K}>",
          "│  └─ Value: <0.115>",
          "│  ",
          "│─ Field: <5: Density {kg/m3}>",
          "│  └─ Value: <513>",
          "│  ",
          "│─ Field: <6: Specific Heat {J/kg-K}>",
          "│  └─ Value: <1381>",
          "│  ",
          "│─ Field: <7: Thermal Absorptance>",
          "│  └─ Value: <0.9>",
          "│  ",
          "│─ Field: <8: Solar Absorptance>",
          "│  └─ Value: <0.78>",
          "│  ",
          "└─ Field: <9: Visible Absorptance>",
          "   └─ Value: <0.78>",
          "   "
        )
    )
    expect_equal(
        unlist(with_nocolor(format_objects(get_idf_value(idd_parsed, idf_parsed),
                    component = c("class", "object", "value"),
                    brief = FALSE)$out[[1L]])),
        c("Class: <Material>",
          "├─ Object [ID:1] <WD01>",
          "│  ├─ 1: \"WD01\",        !- Name",
          "│  │─ 2: \"MediumSmooth\",!- Roughness",
          "│  │─ 3: 0.019099999,   !- Thickness {m}",
          "│  │─ 4: 0.115,         !- Conductivity {W/m-K}",
          "│  │─ 5: 513,           !- Density {kg/m3}",
          "│  │─ 6: 1381,          !- Specific Heat {J/kg-K}",
          "│  │─ 7: 0.9,           !- Thermal Absorptance",
          "│  │─ 8: 0.78,          !- Solar Absorptance",
          "│  └─ 9: 0.78;          !- Visible Absorptance",
          "│  ",
          "└─ Object [ID:4] <WD02>",
          "   ├─ 1: \"WD02\",        !- Name",
          "   │─ 2: \"MediumSmooth\",!- Roughness",
          "   │─ 3: 0.019099999,   !- Thickness {m}",
          "   │─ 4: 0.115,         !- Conductivity {W/m-K}",
          "   │─ 5: <Blank>,       !- Density {kg/m3}",
          "   └─ 6: <Blank>;       !- Specific Heat {J/kg-K}",
          "   "
          )
    )
    expect_equal(
        unlist(with_nocolor(format_objects(get_idf_value(idd_parsed, idf_parsed),
            component = c("class", "object", "field", "value"),
            brief = FALSE, merge = FALSE)$out[[1L]])),
        c("Class: <Material>",
          "├─ Object [ID:1] <WD01>",
          "│  ├─ Field: <1: Name>",
          "│  │  └─ Value: <\"WD01\">",
          "│  │  ",
          "│  │─ Field: <2: Roughness>",
          "│  │  └─ Value: <\"MediumSmooth\">",
          "│  │  ",
          "│  │─ Field: <3: Thickness {m}>",
          "│  │  └─ Value: <0.019099999>",
          "│  │  ",
          "│  │─ Field: <4: Conductivity {W/m-K}>",
          "│  │  └─ Value: <0.115>",
          "│  │  ",
          "│  │─ Field: <5: Density {kg/m3}>",
          "│  │  └─ Value: <513>",
          "│  │  ",
          "│  │─ Field: <6: Specific Heat {J/kg-K}>",
          "│  │  └─ Value: <1381>",
          "│  │  ",
          "│  │─ Field: <7: Thermal Absorptance>",
          "│  │  └─ Value: <0.9>",
          "│  │  ",
          "│  │─ Field: <8: Solar Absorptance>",
          "│  │  └─ Value: <0.78>",
          "│  │  ",
          "│  └─ Field: <9: Visible Absorptance>",
          "│     └─ Value: <0.78>",
          "│     ",
          "└─ Object [ID:4] <WD02>",
          "   ├─ Field: <1: Name>",
          "   │  └─ Value: <\"WD02\">",
          "   │  ",
          "   │─ Field: <2: Roughness>",
          "   │  └─ Value: <\"MediumSmooth\">",
          "   │  ",
          "   │─ Field: <3: Thickness {m}>",
          "   │  └─ Value: <0.019099999>",
          "   │  ",
          "   │─ Field: <4: Conductivity {W/m-K}>",
          "   │  └─ Value: <0.115>",
          "   │  ",
          "   │─ Field: <5: Density {kg/m3}>",
          "   │  └─ Value: <<Blank>>",
          "   │  ",
          "   └─ Field: <6: Specific Heat {J/kg-K}>",
          "      └─ Value: <<Blank>>",
          "      "
          )
    )

    # Format IDF
    # add field index, class id and class name
    add_joined_cols(idf_parsed$object, idf_parsed$value, "object_id", "class_id")
    add_joined_cols(idd_parsed$class, idf_parsed$value, "class_id", "class_name")
    add_joined_cols(idd_parsed$field, idf_parsed$value, "field_id", c("field_index", "units", "ip_units", "field_name"))
    expect_silent({fmt <- format_idf(idf_parsed$value, idf_parsed$object)})
    expect_equal(names(fmt), c("header", "format"))
    expect_equal(fmt$header,
        c("!-Generator eplusr",
          "!-Option SortedOrder",
          "",
          "!-NOTE: All comments with '!-' are ignored by the IDFEditor and are generated automatically.",
          "!-      Use '!' comments if they need to be retained when using the IDFEditor."
        )
    )
    expect_equal(fmt$format$class_id, c(1L, 58L, 94L, 114L))
    expect_equal(fmt$format$fmt[[2L]],
        list("!-   ===========  ALL OBJECTS IN CLASS: MATERIAL ===========",
             list(c("! this is a test comment for WD01"),
                  c("Material,",
                    "    WD01,                    !- Name",
                    "    MediumSmooth,            !- Roughness",
                    "    0.019099999,             !- Thickness {m}",
                    "    0.115,                   !- Conductivity {W/m-K}",
                    "    513,                     !- Density {kg/m3}",
                    "    1381,                    !- Specific Heat {J/kg-K}",
                    "    0.9,                     !- Thermal Absorptance",
                    "    0.78,                    !- Solar Absorptance",
                    "    0.78;                    !- Visible Absorptance")
            ),
            list(NULL,
                 c("Material,",
                   "    WD02,                    !- Name",
                   "    MediumSmooth,            !- Roughness",
                   "    0.019099999,             !- Thickness {m}",
                   "    0.115,                   !- Conductivity {W/m-K}",
                   "    ,                        !- Density {kg/m3}",
                   "    ;                        !- Specific Heat {J/kg-K}"
                 )
            )
        )
    )

    expect_null(format_idf(idf_parsed$value, idf_parsed$object, header = FALSE)$header)
    expect_null(format_idf(idf_parsed$value, idf_parsed$object, comment = FALSE)$format$fmt[[2L]][[2L]][[1L]])
    expect_silent({fmt <- format_idf(idf_parsed$value, idf_parsed$object,
        dt_order = data.table(
            object_id = 1:5,
            object_order = 0L,
            object_rank = c(4L, 2L, 3L, 1L, 5L)
        ))})
    mat <- fmt$format[class_name == "Material", fmt][[1L]]
    expect_match(mat[[2L]][[2L]][2L], "WD02", fixed = TRUE)
    expect_match(mat[[3L]][[2L]][2L], "WD01", fixed = TRUE)

    expect_silent({fmt <- format_idf(idf_parsed$value, idf_parsed$object,
        dt_order = data.table(object_id = 1:5, object_order = 0L),
        save_format = "new_top")})
    expect_equal(fmt$format$object_id, 1:5)
    expect_equal(fmt$format$fmt[[1L]],
         list(c("! this is a test comment for WD01"),
              c("Material,",
                "    WD01,                    !- Name",
                "    MediumSmooth,            !- Roughness",
                "    0.019099999,             !- Thickness {m}",
                "    0.115,                   !- Conductivity {W/m-K}",
                "    513,                     !- Density {kg/m3}",
                "    1381,                    !- Specific Heat {J/kg-K}",
                "    0.9,                     !- Thermal Absorptance",
                "    0.78,                    !- Solar Absorptance",
                "    0.78;                    !- Visible Absorptance")
        )
    )

    expect_s3_class(pos <- format_possible(get_idfobj_possible(idd_parsed, idf_parsed, 2, 2)), "IdfValuePossible")
    expect_equal(pos$fmt_auto, "* Auto value: <NA>")
    expect_equal(pos$fmt_default, "* Default: <NA>")
    expect_equal(pos$fmt_choice, "* Choice: <NA>")
    expect_equal(pos$fmt_source, "* Source: \n  - \"WD01\"\n  - \"WD02\"")

    expect_equal(format_comment(data.table(comment = list("a", NULL))), c("!a", NA))
    # }}}
})

test_that("format_idf_values_fast, format_idf_lines, and format_idf_object_blocks parity and edge cases", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    # 1. format_idf_values_fast(): <= 64 and > 64 numeric values, canonical & non-canonical,
    #    direct value_num mutation, blank value_chr, UTF-8 multibyte width, ASCII tab, sep_at/field modes
    ref_fmt_values <- function(value_chr, value_num, is_end, field_label,
                               leading = 4L, sep_at = 29L, field = TRUE) {
        n <- length(value_chr)
        if (!n) return(character())
        val <- value_chr
        if (!is.null(value_num)) {
            is_num <- !is.na(value_num)
            if (any(is_num)) val[is_num] <- as.character(value_num[is_num])
        }
        val[is.na(val)] <- ""
        sep_chr <- rep.int(",", n)
        if (length(is_end)) sep_chr[is_end] <- ";"
        lead_str <- if (leading > 0L) strrep(" ", leading) else ""
        if (!(field && sep_at >= 0L)) return(stringi::stri_join(lead_str, val, sep_chr))
        if (sep_at <= 0L) return(stringi::stri_join(lead_str, val, sep_chr, field_label))
        pad_len <- sep_at - (leading + nchar(val, "width") + 1L)
        pad_len[pad_len < 0L] <- 2L
        spaces <- strrep(" ", seq.int(0L, max(pad_len)))
        stringi::stri_join(lead_str, val, sep_chr, spaces[pad_len + 1L], field_label)
    }

    # Empty input
    expect_identical(format_idf_values_fast(character(), numeric(), integer(), character()), character())

    # Small vector (<= 64 numeric): non-canonical strings, NA value_chr with numeric, direct mutation, ASCII tab
    vc_small <- c("Mat1", "0.0500", NA_character_, "stale_val", "a\tb", NA_character_, "1.5")
    vn_small <- c(NA_real_, 0.05, 12.5, 99.25, NA_real_, NA_real_, 1.5)
    lbl_small <- paste0("!- F", seq_along(vc_small))
    expect_identical(
        format_idf_values_fast(vc_small, vn_small, is_end = 7L, field_label = lbl_small),
        ref_fmt_values(vc_small, vn_small, is_end = 7L, field_label = lbl_small)
    )
    expect_identical(
        format_idf_values_fast(vc_small, vn_small, is_end = 7L, field_label = lbl_small, field = FALSE),
        ref_fmt_values(vc_small, vn_small, is_end = 7L, field_label = lbl_small, field = FALSE)
    )
    expect_identical(
        format_idf_values_fast(vc_small, vn_small, is_end = 7L, field_label = lbl_small, sep_at = 0L),
        ref_fmt_values(vc_small, vn_small, is_end = 7L, field_label = lbl_small, sep_at = 0L)
    )
    expect_identical(
        format_idf_values_fast(vc_small, NULL, is_end = 7L, field_label = lbl_small, leading = 0L),
        ref_fmt_values(vc_small, NULL, is_end = 7L, field_label = lbl_small, leading = 0L)
    )

    # Large vector (> 64 numeric): exercises GRP deduplication path (both all-canonical and mutated)
    vn_big <- c(seq_len(80L) / 4, NA_real_, 0, 1e-5, 1e6)
    vc_big_canon <- ifelse(is.na(vn_big), "Alpha", as.character(vn_big))
    lbl_big <- paste0("!- F", seq_along(vn_big))
    expect_identical(
        format_idf_values_fast(vc_big_canon, vn_big, is_end = length(vn_big), field_label = lbl_big),
        ref_fmt_values(vc_big_canon, vn_big, is_end = length(vn_big), field_label = lbl_big)
    )
    vc_big_mut <- vc_big_canon
    vc_big_mut[c(1L, 5L, 82L)] <- c("0.2500", NA_character_, "0.0")
    vn_big_mut <- vn_big
    vn_big_mut[10L] <- 777.125
    expect_identical(
        format_idf_values_fast(vc_big_mut, vn_big_mut, is_end = length(vn_big), field_label = lbl_big),
        ref_fmt_values(vc_big_mut, vn_big_mut, is_end = length(vn_big), field_label = lbl_big)
    )

    # Multibyte UTF-8 values (wide CJK + accented chars) fall back to display width
    vc_utf8 <- c("Zone_\u4e2d\u6587", "Caf\u00e9", "0.5", "VeryLongASCIIValueExceedingColumn29Limit")
    vn_utf8 <- c(NA_real_, NA_real_, 0.5, NA_real_)
    lbl_utf8 <- paste0("!- F", seq_along(vc_utf8))
    expect_identical(
        format_idf_values_fast(vc_utf8, vn_utf8, is_end = 4L, field_label = lbl_utf8),
        ref_fmt_values(vc_utf8, vn_utf8, is_end = 4L, field_label = lbl_utf8)
    )

    # 2. End-to-end cold to_string() / format_idf_lines() / format_idf_object_blocks() parity
    #    on pure-ASCII, UTF-8 comments/values, direct internal value_num mutation, and ordered/unsorted dt_value
    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idf$object("R13LAYER")$comment("UTF-8 comment: \u4e2d\u6587 / caf\u00e9", append = NULL)
    idf$set(R13LAYER = list(Name = "R13_\u6d4b\u8bd5"))
    env <- get_priv_env(idf)$idf_env()
    idd_env <- get_priv_env(idf)$idd_env()

    # Direct internal value_num mutation without touching value_chr
    num_row <- which(!is.na(env$value$value_num))[[1L]]
    env$value[num_row, value_num := 123.456]

    ref_combine <- function(fmt, format, header) {
        if (format == "sorted") {
            combine_fmt <- function(lst) {
                head <- if (is.null(lst[[1L]])) "" else c("", lst[[1L]], "")
                c(head, unlist(lapply(lst[-1L], function(x) c(unlist(x, use.names = FALSE), "")), use.names = FALSE))
            }
        } else {
            combine_fmt <- function(lst) c(unlist(lst, use.names = FALSE), "")
        }
        body <- unlist(lapply(fmt$format$fmt, combine_fmt), use.names = FALSE)
        if (header) c(fmt$header, "", body) else if (format == "sorted") body[-1L] else body
    }

    priv <- get_priv_env(idf)
    for (fmt_mode in c("sorted", "new_top", "new_bot")) {
        s_flat <- idf$to_string(format = fmt_mode)
        s_leg_obj <- get_idf_string(idd_env, env, priv$m_log$order, format = fmt_mode, flat = FALSE)
        s_legacy <- ref_combine(s_leg_obj, fmt_mode, TRUE)
        expect_identical(s_flat, s_legacy)
        expect_true(any(grepl("123.456", s_flat, fixed = TRUE)))
    }

    # Already-ordered vs reversed dt_value produces identical format_idf_lines() and format_idf_object_blocks()
    val_ord <- data.table::copy(env$value)
    val_rev <- val_ord[rev(seq_len(nrow(val_ord)))]
    expect_identical(
        format_idf_lines(idd_env, env$object, val_ord, save_format = "new_top"),
        format_idf_lines(idd_env, env$object, val_rev, save_format = "new_top")
    )
    blk_ord <- format_idf_object_blocks(idd_env, env$object, val_ord)
    blk_rev <- format_idf_object_blocks(idd_env, env$object, val_rev)
    m_blk <- match(blk_ord$object_id, blk_rev$object_id)
    expect_identical(blk_ord$blocks, blk_rev$blocks[m_blk])

    # Non-template save() byte-for-byte parity
    f_save <- tempfile(fileext = ".idf")
    on.exit(unlink(f_save), add = TRUE)
    idf$save(f_save, format = "sorted", overwrite = TRUE, copy_external = FALSE)
    expect_identical(readLines(f_save, encoding = "UTF-8"), idf$to_string(format = "sorted"))
})

# vim: set fdm=marker:
