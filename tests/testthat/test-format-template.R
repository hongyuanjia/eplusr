test_that("flat vectorized get_idf_string() matches nested format_idf() byte-for-byte", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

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

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf"))
    idf$set("Supply Fan 1" = list(fan_total_efficiency = 0.65))
    idf$add(Material = list("NEW_MAT", "Rough", 0.2, 0.5, 1000, 900,
        .comment = c("added comment line 1", "added comment line 2")))
    idf$object("WD01")$comment(c("updated comment"))
    idf$del(idf$object_id("Output:Variable")[[1L]][[1L]])
    idf$rename(WD01_RENAMED = "WD01")
    mat_ids <- idf$object_id("Material")[[1L]]
    idf$reorder("Material", rev(mat_ids))
    priv <- get_priv_env(idf)

    for (fmt_opt in c("sorted", "new_top", "new_bot")) {
        for (hdr in c(TRUE, FALSE)) {
            for (cmt in c(TRUE, FALSE)) {
                for (fld in c(TRUE, FALSE)) {
                    for (ip in c(FALSE, TRUE)) {
                        got <- get_idf_string(
                            priv$idd_env(), priv$idf_env(), priv$m_log$order,
                            format = fmt_opt, header = hdr, comment = cmt,
                            field = fld, in_ip = ip, flat = TRUE
                        )
                        raw <- get_idf_string(
                            priv$idd_env(), priv$idf_env(), priv$m_log$order,
                            format = fmt_opt, header = hdr, comment = cmt,
                            field = fld, in_ip = ip, flat = FALSE
                        )
                        exp <- ref_combine(raw, fmt_opt, hdr)
                        expect_identical(got, exp)
                    }
                }
            }
        }
    }

    # Edge cases: sep_at = 0, sep_at = -1, leading = 0, subset class/object, empty dt_order
    for (sa in c(-1L, 0L, 15L)) {
        for (ld in c(0L, 2L)) {
            got <- get_idf_string(
                priv$idd_env(), priv$idf_env(), priv$m_log$order,
                class = "Material", leading = ld, sep_at = sa, flat = TRUE
            )
            raw <- get_idf_string(
                priv$idd_env(), priv$idf_env(), priv$m_log$order,
                class = "Material", leading = ld, sep_at = sa, flat = FALSE
            )
            expect_identical(got, ref_combine(raw, "sorted", TRUE))
        }
    }

    empty_ord <- priv$idf_env()$object[0, list(object_id, object_order = integer())]
    for (fmt_opt in c("sorted", "new_top", "new_bot")) {
        got <- get_idf_string(priv$idd_env(), priv$idf_env(), empty_ord, format = fmt_opt, flat = TRUE)
        raw <- get_idf_string(priv$idd_env(), priv$idf_env(), empty_ord, format = fmt_opt, flat = FALSE)
        expect_identical(got, ref_combine(raw, fmt_opt, TRUE))
    }

    # Zero-object idf_env handled cleanly
    e_zero <- list2env(list(
        object = priv$idf_env()$object[0],
        value = priv$idf_env()$value[0],
        reference = priv$idf_env()$reference[0]
    ), parent = emptyenv())
    expect_identical(get_idf_string(priv$idd_env(), e_zero, header = FALSE), character())
    expect_equal(length(get_idf_string(priv$idd_env(), e_zero, header = TRUE)), 6L)
})

test_that("Seed-Delta save_idf_from_template() matches idf$save() byte-for-byte across all formats and branches", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    read_bytes <- function(path) readBin(path, "raw", n = file.info(path)$size + 16L)

    seed_path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    other_path <- copy_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf")
    seed <- read_idf(seed_path)
    tpl <- idf_format_template(seed)

    # Branch 1: unchanged clone (no-op / baseline case) across all save_format options
    for (fmt_opt in c("sorted", "new_top", "new_bot", "asis")) {
        cl_tpl <- stamp_idf_lineage(seed$clone(deep = TRUE), tpl)
        cl_ref <- seed$clone(deep = TRUE)
        f_tpl <- tempfile(fileext = ".idf")
        f_ref <- tempfile(fileext = ".idf")
        on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)

        save_idf_from_template(cl_tpl, tpl, f_tpl, format = fmt_opt, overwrite = TRUE)
        cl_ref$save(f_ref, format = fmt_opt, overwrite = TRUE, copy_external = FALSE)
        expect_identical(read_bytes(f_tpl), read_bytes(f_ref))
        expect_false(cl_tpl$is_unsaved())
    }

    # Branch 2: mutated descendant (set + add + comment + del + rename + reorder + max-ID delete/re-add)
    mutate_model <- function(idf) {
        idf$set("Supply Fan 1" = list(fan_total_efficiency = 0.72))
        idf$add(Material = list("DELTA_MAT", "Rough", 0.15, 0.4, 900, 850,
            .comment = c("delta comment 1", "delta comment 2")))
        idf$object("WD01")$comment(c("modified comment"))
        idf$rename(WD01_REN = "WD01")
        # Delete max-id object (just added) and add another to test ID reuse
        max_id <- max(idf$object_id("Material")[[1L]])
        idf$del(max_id)
        idf$add(Material = list("REUSED_ID_MAT", "Smooth", 0.25, 0.6, 1100, 950))
        idf$del(idf$object_id("Output:Variable")[[1L]][[1L]])
        mat_ids <- idf$object_id("Material")[[1L]]
        idf$reorder("Material", rev(mat_ids))
        idf
    }

    for (fmt_opt in c("sorted", "new_top", "new_bot", "asis")) {
        cl_tpl <- mutate_model(stamp_idf_lineage(seed$clone(deep = TRUE), tpl))
        cl_ref <- mutate_model(seed$clone(deep = TRUE))
        f_tpl <- tempfile(fileext = ".idf")
        f_ref <- tempfile(fileext = ".idf")
        on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)

        save_idf_from_template(cl_tpl, tpl, f_tpl, format = fmt_opt, overwrite = TRUE)
        cl_ref$save(f_ref, format = fmt_opt, overwrite = TRUE, copy_external = FALSE)
        expect_identical(read_bytes(f_tpl), read_bytes(f_ref))

        # Verify modified/added objects are genuinely at top (new_top) or bottom (new_bot)
        if (fmt_opt == "new_top") {
            lines <- read_lines(f_tpl)$string
            pos_mod <- grep("REUSED_ID_MAT", lines, fixed = TRUE)[[1L]]
            pos_orig <- grep("1Zone|Building,|Version,", lines)[[1L]]
            expect_lt(pos_mod, pos_orig)
        } else if (fmt_opt == "new_bot") {
            lines <- read_lines(f_tpl)$string
            pos_mod <- grep("REUSED_ID_MAT", lines, fixed = TRUE)[[1L]]
            pos_ver <- grep("^Version,$", lines)[[1L]]
            expect_gt(pos_mod, pos_ver)
        }
    }

    # Branch 2 with nested deep clone inside measure (lineage token preserved)
    cl_nested <- stamp_idf_lineage(seed$clone(deep = TRUE), tpl)$clone(deep = TRUE)
    expect_identical(get_priv_env(cl_nested)$m_log$seed_lineage, tpl$lineage_id)
    cl_nested$set("Supply Fan 1" = list(fan_total_efficiency = 0.55))
    cl_ref <- seed$clone(deep = TRUE)
    cl_ref$set("Supply Fan 1" = list(fan_total_efficiency = 0.55))
    f_tpl <- tempfile(fileext = ".idf")
    f_ref <- tempfile(fileext = ".idf")
    on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)
    save_idf_from_template(cl_nested, tpl, f_tpl, format = "new_top", overwrite = TRUE)
    cl_ref$save(f_ref, format = "new_top", overwrite = TRUE, copy_external = FALSE)
    expect_identical(read_bytes(f_tpl), read_bytes(f_ref))

    # Branch 2 after idf$unique() deletes a referenced duplicate object
    seed_dup <- empty_idf(LATEST_EPLUS_VER)
    seed_dup$add(
        Material = list("DUP_A", "Rough", 0.1, 0.5, 1000, 900),
        Material = list("DUP_B", "Rough", 0.1, 0.5, 1000, 900),
        Construction = list("CONS_DUP", "DUP_B")
    )
    f_seed_dup <- tempfile(fileext = ".idf")
    seed_dup$save(f_seed_dup, overwrite = TRUE)
    seed_dup <- read_idf(f_seed_dup)
    tpl_dup <- idf_format_template(seed_dup)
    cl_tpl <- stamp_idf_lineage(seed_dup$clone(deep = TRUE), tpl_dup)
    cl_tpl$unique(class = "Material")
    cl_ref <- seed_dup$clone(deep = TRUE)
    cl_ref$unique(class = "Material")
    f_tpl <- tempfile(fileext = ".idf")
    f_ref <- tempfile(fileext = ".idf")
    on.exit(unlink(c(f_seed_dup, f_tpl, f_ref)), add = TRUE)
    save_idf_from_template(cl_tpl, tpl_dup, f_tpl, format = "sorted", overwrite = TRUE)
    cl_ref$save(f_ref, format = "sorted", overwrite = TRUE, copy_external = FALSE)
    expect_identical(read_bytes(f_tpl), read_bytes(f_ref))

    # Branch 2 with seed natively saved in new_top and new_bot ("asis" preservation)
    for (native_fmt in c("new_top", "new_bot")) {
        f_seed_nat <- tempfile(fileext = ".idf")
        on.exit(unlink(f_seed_nat), add = TRUE)
        seed$clone(deep = TRUE)$save(f_seed_nat, format = native_fmt, overwrite = TRUE, copy_external = FALSE)
        seed_nat <- read_idf(f_seed_nat)
        tpl_nat <- idf_format_template(seed_nat, format = "asis")

        cl_tpl <- stamp_idf_lineage(seed_nat$clone(deep = TRUE), tpl_nat)
        cl_tpl$set("Supply Fan 1" = list(fan_total_efficiency = 0.81))
        cl_ref <- seed_nat$clone(deep = TRUE)
        cl_ref$set("Supply Fan 1" = list(fan_total_efficiency = 0.81))

        f_tpl <- tempfile(fileext = ".idf")
        f_ref <- tempfile(fileext = ".idf")
        on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)
        save_idf_from_template(cl_tpl, tpl_nat, f_tpl, format = "asis", overwrite = TRUE)
        cl_ref$save(f_ref, format = "asis", overwrite = TRUE, copy_external = FALSE)
        expect_identical(read_bytes(f_tpl), read_bytes(f_ref))
    }

    # Branch 3: foreign Idf read from disk (no lineage token -> must NOT splice seed blocks)
    foreign <- read_idf(other_path)
    foreign_ref <- read_idf(other_path)
    f_tpl <- tempfile(fileext = ".idf")
    f_ref <- tempfile(fileext = ".idf")
    on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)
    save_idf_from_template(foreign, tpl, f_tpl, format = "sorted", overwrite = TRUE)
    foreign_ref$save(f_ref, format = "sorted", overwrite = TRUE, copy_external = FALSE)
    expect_identical(read_bytes(f_tpl), read_bytes(f_ref))

    # Branch 3: empty_idf() returned by measure
    emp <- empty_idf(LATEST_EPLUS_VER)
    emp_ref <- empty_idf(LATEST_EPLUS_VER)
    f_tpl <- tempfile(fileext = ".idf")
    f_ref <- tempfile(fileext = ".idf")
    on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)
    save_idf_from_template(emp, tpl, f_tpl, format = "new_top", overwrite = TRUE)
    emp_ref$save(f_ref, format = "new_top", overwrite = TRUE, copy_external = FALSE)
    expect_identical(read_bytes(f_tpl), read_bytes(f_ref))

    # Branch 3: measure calls idf$save(other_tmp) internally (m_path changed)
    cl_saved <- stamp_idf_lineage(seed$clone(deep = TRUE), tpl)
    cl_saved$set("Supply Fan 1" = list(fan_total_efficiency = 0.62))
    f_mid <- tempfile(fileext = ".idf")
    cl_saved$save(f_mid, overwrite = TRUE, copy_external = FALSE)
    cl_ref <- seed$clone(deep = TRUE)
    cl_ref$set("Supply Fan 1" = list(fan_total_efficiency = 0.62))
    f_tpl <- tempfile(fileext = ".idf")
    f_ref <- tempfile(fileext = ".idf")
    on.exit(unlink(c(f_mid, f_tpl, f_ref)), add = TRUE)
    save_idf_from_template(cl_saved, tpl, f_tpl, format = "new_bot", overwrite = TRUE)
    cl_ref$save(f_ref, format = "new_bot", overwrite = TRUE, copy_external = FALSE)
    expect_identical(read_bytes(f_tpl), read_bytes(f_ref))

    # Branch 3: view_in_ip = TRUE falls back cleanly to SI output
    with_option(list(view_in_ip = TRUE), {
        seed_ip <- read_idf(seed_path)
        tpl_ip <- idf_format_template(seed_ip)
        cl_tpl <- stamp_idf_lineage(seed_ip$clone(deep = TRUE), tpl_ip)
        cl_tpl$set("Supply Fan 1" = list(fan_total_efficiency = 0.77))
        cl_ref <- seed_ip$clone(deep = TRUE)
        cl_ref$set("Supply Fan 1" = list(fan_total_efficiency = 0.77))
        f_tpl <- tempfile(fileext = ".idf")
        f_ref <- tempfile(fileext = ".idf")
        on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)
        save_idf_from_template(cl_tpl, tpl_ip, f_tpl, format = "sorted", overwrite = TRUE)
        cl_ref$save(f_ref, format = "sorted", overwrite = TRUE, copy_external = FALSE)
        expect_identical(read_bytes(f_tpl), read_bytes(f_ref))
    })
})

test_that("Seed-Delta save_idf_patch_from_template() matches idf$update() + idf$save() byte-for-byte", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    read_bytes <- function(path) readBin(path, "raw", n = file.info(path)$size + 16L)

    seed_path <- copy_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf")
    seed <- read_idf(seed_path)
    tpl <- idf_format_template(seed)

    fan_id <- seed$object("Supply Fan 1")$id()
    mat_ids <- c(seed$object("GP01")$id(), seed$object("GP02")$id())

    # Patch existing numeric + character fields across multiple classes
    dt_patch <- data.table(
        object_id = c(fan_id, fan_id, mat_ids[[1L]], mat_ids[[2L]]),
        class_name = c("Fan:VariableVolume", "Fan:VariableVolume", "Material", "Material"),
        field_index = c(3L, 2L, 3L, 3L),
        value_chr = c("0.75", "Always On", "0.025", "0.035"),
        value_num = c(0.75, NA_real_, 0.025, 0.035)
    )
    dt_upd <- data.table(
        id = dt_patch$object_id,
        class = dt_patch$class_name,
        index = dt_patch$field_index,
        value = dt_patch$value_chr
    )

    for (fmt_opt in c("sorted", "new_top", "new_bot", "asis")) {
        f_tpl <- tempfile(fileext = ".idf")
        f_ref <- tempfile(fileext = ".idf")
        on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)

        save_idf_patch_from_template(tpl, seed, dt_patch, f_tpl, format = fmt_opt, overwrite = TRUE)
        cl_ref <- seed$clone(deep = TRUE)
        cl_ref$update(dt_upd)
        cl_ref$save(f_ref, format = fmt_opt, overwrite = TRUE, copy_external = FALSE)
        expect_identical(read_bytes(f_tpl), read_bytes(f_ref))
    }

    # Patch an unmaterialized optional field beyond current max field_index
    # Create a seed with a 6-field Material (fields 7-9 omitted), then patch field 9
    seed_opt <- empty_idf(LATEST_EPLUS_VER)
    seed_opt$add(Material = list("SHORT_MAT", "Rough", 0.1, 0.5, 1000, 900))
    f_seed_opt <- tempfile(fileext = ".idf")
    seed_opt$save(f_seed_opt, overwrite = TRUE)
    seed_opt <- read_idf(f_seed_opt)
    tpl_opt <- idf_format_template(seed_opt)
    mat_id <- seed_opt$object("SHORT_MAT")$id()

    dt_patch_opt <- data.table(
        object_id = mat_id,
        class_name = "Material",
        field_index = 9L,
        value_chr = "0.65",
        value_num = 0.65
    )
    dt_upd_opt <- data.table(id = mat_id, class = "Material", index = 9L, value = "0.65")
    f_tpl <- tempfile(fileext = ".idf")
    f_ref <- tempfile(fileext = ".idf")
    on.exit(unlink(c(f_seed_opt, f_tpl, f_ref)), add = TRUE)
    save_idf_patch_from_template(tpl_opt, seed_opt, dt_patch_opt, f_tpl, format = "new_top", overwrite = TRUE)
    cl_ref <- seed_opt$clone(deep = TRUE)
    cl_ref$update(dt_upd_opt)
    cl_ref$save(f_ref, format = "new_top", overwrite = TRUE, copy_external = FALSE)
    expect_identical(read_bytes(f_tpl), read_bytes(f_ref))

    # Fallback parity: Name field change updates referencing objects
    dt_patch_nm <- data.table(
        object_id = mat_ids[[1L]],
        field_index = 1L,
        value_chr = "GP01_RENAMED",
        value_num = NA_real_
    )
    dt_upd_nm <- data.table(id = mat_ids[[1L]], class = "Material", index = 1L, value = "GP01_RENAMED")
    f_tpl <- tempfile(fileext = ".idf")
    f_ref <- tempfile(fileext = ".idf")
    on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)
    save_idf_patch_from_template(tpl, seed, dt_patch_nm, f_tpl, format = "new_top", overwrite = TRUE)
    cl_ref <- seed$clone(deep = TRUE)
    cl_ref$update(dt_upd_nm)
    cl_ref$save(f_ref, format = "new_top", overwrite = TRUE, copy_external = FALSE)
    expect_identical(read_bytes(f_tpl), read_bytes(f_ref))

    # Fallback parity: omitted value_num column and NA value_chr
    dt_patch_nonum <- data.table(
        object_id = fan_id,
        field_index = 3L,
        value_chr = "0.62"
    )
    dt_upd_nonum <- data.table(id = fan_id, class = "Fan:VariableVolume", index = 3L, value = "0.62")
    f_tpl <- tempfile(fileext = ".idf")
    f_ref <- tempfile(fileext = ".idf")
    on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)
    save_idf_patch_from_template(tpl, seed, dt_patch_nonum, f_tpl, format = "sorted", overwrite = TRUE)
    cl_ref <- seed$clone(deep = TRUE)
    cl_ref$update(dt_upd_nonum)
    cl_ref$save(f_ref, format = "sorted", overwrite = TRUE, copy_external = FALSE)
    expect_identical(read_bytes(f_tpl), read_bytes(f_ref))

    # Error contracts match save_idf()
    expect_error(
        save_idf_patch_from_template(tpl, seed, dt_patch[0], tempfile(fileext = ".txt")),
        class = "eplusr_error_idf_save_ext"
    )
    f_exist <- tempfile(fileext = ".idf")
    file.create(f_exist)
    on.exit(unlink(f_exist), add = TRUE)
    expect_error(
        save_idf_patch_from_template(tpl, seed, dt_patch[0], f_exist, overwrite = FALSE),
        class = "eplusr_error_idf_save_exist"
    )

    # Verify non-name patch on a referenced material bumps ONLY the patched material
    # (never untouched referencing Construction objects) across new_top/new_bot/sorted
    mat_ref_id <- seed$object("WD01")$id()
    dt_patch_mat <- data.table(
        object_id = mat_ref_id,
        class_name = "Material",
        field_index = 3L,
        value_chr = "0.022",
        value_num = 0.022
    )
    dt_upd_mat <- data.table(id = mat_ref_id, class = "Material", index = 3L, value = "0.022")
    cl_check <- seed$clone(deep = TRUE)
    cl_check$update(dt_upd_mat)
    ord_check <- get_priv_env(cl_check)$m_log$order
    expect_identical(ord_check$order_ids, mat_ref_id)
    expect_identical(ord_check$order_val, 1L)
    for (fmt_opt in c("sorted", "new_top", "new_bot")) {
        f_tpl <- tempfile(fileext = ".idf")
        f_ref <- tempfile(fileext = ".idf")
        on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)
        save_idf_patch_from_template(tpl, seed, dt_patch_mat, f_tpl, format = fmt_opt, overwrite = TRUE)
        cl_check$save(f_ref, format = fmt_opt, overwrite = TRUE, copy_external = FALSE)
        expect_identical(read_bytes(f_tpl), read_bytes(f_ref))
    }
})

test_that("plan_idf_direct_patch() unifies eligibility, optional-field padding, and plan reuse", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)
    read_bytes <- function(p) readBin(p, "raw", n = file.info(p)$size + 16L)

    seed <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    tpl <- idf_format_template(seed)
    idd_env <- get_priv_env(seed)$idd_env()
    idf_env <- get_priv_env(seed)$idf_env()

    # Unmaterialized non-extensible optional field (HeatBalanceAlgorithm: cur=1, target=3 -> pads field 2)
    dt_hba <- data.table(
        case_index = c(1L, 2L),
        object_id = c(4L, 4L),
        class_name = c("HeatBalanceAlgorithm", "HeatBalanceAlgorithm"),
        field_index = c(3L, 3L),
        value_chr = c("0.15", "0.25"),
        value_num = c(0.15, 0.25)
    )
    plan <- plan_idf_direct_patch(idd_env, idf_env, dt_hba, tpl, check_case = TRUE)
    expect_true(isTRUE(plan$eligible))
    expect_false(isTRUE(plan$empty))
    expect_true(!is.null(plan$pad_val) && nrow(plan$pad_val) == 1L)
    expect_identical(plan$pad_val$field_index, 2L)

    # Reusing plan across multiple cases does not mutate plan$sub_val_base and matches clone+$update() byte-for-byte
    base_chr_snap <- copy(plan$sub_val_base$value_chr)
    for (i in 1:2) {
        f_tpl <- tempfile(fileext = ".idf")
        f_ref <- tempfile(fileext = ".idf")
        on.exit(unlink(c(f_tpl, f_ref)), add = TRUE)
        save_idf_patch_from_template(tpl, seed, dt_hba[i], f_tpl, format = "new_top", overwrite = TRUE, plan = plan)
        cl <- seed$clone(deep = TRUE)
        cl$update(data.table(id = 4L, class = "HeatBalanceAlgorithm", index = 3L, value = dt_hba$value_chr[[i]]))
        cl$save(f_ref, format = "new_top", overwrite = TRUE, copy_external = FALSE)
        expect_identical(read_bytes(f_tpl), read_bytes(f_ref))
    }
    expect_identical(plan$sub_val_base$value_chr, base_chr_snap)

    # Ineligible cases: extensible unmaterialized field, Name field, NA value, Version, duplicate key, IP mode
    surf_id <- seed$object_id("BuildingSurface:Detailed", simplify = TRUE)[[1L]]
    dt_ext <- data.table(case_index = 1L, object_id = surf_id, class_name = "BuildingSurface:Detailed", field_index = 24L, value_chr = "1", value_num = 1)
    expect_false(plan_idf_direct_patch(idd_env, idf_env, dt_ext, tpl, check_case = TRUE)$eligible)

    dt_nm <- data.table(case_index = 1L, object_id = 14L, class_name = "Material", field_index = 1L, value_chr = "NewName", value_num = NA_real_)
    expect_false(plan_idf_direct_patch(idd_env, idf_env, dt_nm, tpl, check_case = TRUE)$eligible)

    dt_na <- data.table(case_index = 1L, object_id = 14L, class_name = "Material", field_index = 3L, value_chr = NA_character_, value_num = NA_real_)
    expect_false(plan_idf_direct_patch(idd_env, idf_env, dt_na, tpl, check_case = TRUE)$eligible)

    ver_id <- seed$object_id("Version", simplify = TRUE)[[1L]]
    dt_ver <- data.table(case_index = 1L, object_id = ver_id, class_name = "Version", field_index = 1L, value_chr = as.character(LATEST_EPLUS_VER), value_num = NA_real_)
    expect_false(plan_idf_direct_patch(idd_env, idf_env, dt_ver, tpl, check_case = TRUE)$eligible)

    dt_dup <- rbindlist(list(dt_hba[1L], dt_hba[1L]))
    expect_false(plan_idf_direct_patch(idd_env, idf_env, dt_dup, tpl, check_case = TRUE)$eligible)

    with_option(list(view_in_ip = TRUE), {
        expect_false(plan_idf_direct_patch(idd_env, idf_env, dt_hba, tpl, check_case = TRUE)$eligible)
    })
})

test_that("Seed-Delta and direct-patch handle Table:Lookup, Table:IndependentVariable, Schedule:File and slot splicing", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)
    read_bytes <- function(p) readBin(p, "raw", n = file.info(p)$size + 16L)

    root <- tempfile("eplusr-tpl-ext-")
    dir.create(root, recursive = TRUE)
    on.exit(unlink(root, recursive = TRUE), add = TRUE)

    # 1. Model with Table:IndependentVariable + Table:Lookup (no external file)
    seed_tbl_path <- file.path(root, "seed_lookup.idf")
    idf_tbl <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf"))
    idf_tbl$add(
        Table_IndependentVariable = list(
            name = "IndVar1",
            interpolation_method = "Linear",
            extrapolation_method = "Constant",
            minimum_value = 0,
            maximum_value = 100,
            unit_type = "Dimensionless",
            value_1 = 0,
            value_2 = 100
        ),
        Table_IndependentVariableList = list(
            name = "IndVarList1",
            independent_variable_1_name = "IndVar1"
        ),
        Table_Lookup = list(
            name = "Lookup1",
            independent_variable_list_name = "IndVarList1",
            normalization_method = "None",
            output_value_1 = 1.0,
            output_value_2 = 2.0
        )
    )
    idf_tbl$save(seed_tbl_path, overwrite = TRUE, copy_external = FALSE)
    seed_tbl <- read_idf(seed_tbl_path)
    tpl_tbl <- idf_format_template(seed_tbl)
    expect_true(tpl_tbl$seed_has_ext_class)
    expect_false(tpl_tbl$seed_has_external)
    expect_false(tpl_tbl$seed_ext_needs_resolve)

    fan_id <- seed_tbl$object("Supply Fan 1")$id()
    dt_fan <- data.table(
        case_index = 1L,
        object_id = fan_id,
        class_name = "Fan:VariableVolume",
        field_index = 3L,
        value_chr = "0.73",
        value_num = 0.73
    )
    plan_tbl <- plan_idf_direct_patch(
        get_priv_env(seed_tbl)$idd_env(), get_priv_env(seed_tbl)$idf_env(),
        dt_fan, tpl_tbl, check_case = TRUE
    )
    expect_true(plan_tbl$eligible)

    for (fmt_opt in c("sorted", "new_top", "new_bot")) {
        f_tpl <- file.path(root, paste0("tbl_tpl_", fmt_opt, ".idf"))
        f_ref <- file.path(root, paste0("tbl_ref_", fmt_opt, ".idf"))
        save_idf_patch_from_template(tpl_tbl, seed_tbl, dt_fan, f_tpl, format = fmt_opt, overwrite = TRUE)
        cl_ref <- seed_tbl$clone(deep = TRUE)
        cl_ref$update(data.table(id = fan_id, class = "Fan:VariableVolume", index = 3L, value = "0.73"))
        cl_ref$save(f_ref, format = fmt_opt, overwrite = TRUE, copy_external = FALSE)
        expect_identical(read_bytes(f_tpl), read_bytes(f_ref))
    }

    # 2. Model with Schedule:File (absolute resolved path): untouched external dep uses Seed-Delta & direct-patch
    csv_1 <- file.path(root, "sched_tpl.csv")
    writeLines(c("Header", rep("1.0", 24L)), csv_1)
    seed_sf_path <- file.path(root, "seed_sf.idf")
    idf_sf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "5Zone_Transformer.idf"))
    idf_sf$add(Schedule_File = list(
        name = "ExtSchedTpl",
        schedule_type_limits_name = "Fraction",
        file_name = normalizePath(csv_1),
        column_number = 1L,
        rows_to_skip_at_top = 1L
    ))
    idf_sf$save(seed_sf_path, overwrite = TRUE, copy_external = FALSE)
    seed_sf <- read_idf(seed_sf_path)
    tpl_sf <- idf_format_template(seed_sf)
    expect_true(tpl_sf$seed_has_external)
    expect_false(tpl_sf$seed_ext_needs_resolve)

    fan_sf_id <- seed_sf$object("Supply Fan 1")$id()
    dt_sf_fan <- data.table(
        case_index = 1L,
        object_id = fan_sf_id,
        class_name = "Fan:VariableVolume",
        field_index = 3L,
        value_chr = "0.68",
        value_num = 0.68
    )
    expect_true(plan_idf_direct_patch(
        get_priv_env(seed_sf)$idd_env(), get_priv_env(seed_sf)$idf_env(),
        dt_sf_fan, tpl_sf, check_case = TRUE
    )$eligible)

    # Patching the Schedule:File object itself is NOT direct-patch eligible (falls back cleanly)
    sf_id <- seed_sf$object("ExtSchedTpl")$id()
    dt_sf_self <- data.table(
        case_index = 1L,
        object_id = sf_id,
        class_name = "Schedule:File",
        field_index = 4L,
        value_chr = "2",
        value_num = 2
    )
    expect_false(plan_idf_direct_patch(
        get_priv_env(seed_sf)$idd_env(), get_priv_env(seed_sf)$idf_env(),
        dt_sf_self, tpl_sf, check_case = TRUE
    )$eligible)

    # Multi-order slot splicing (different object_order values 2L vs 1L) matches idf$save() byte-for-byte
    for (fmt_opt in c("sorted", "new_top", "new_bot")) {
        cl_tpl <- stamp_idf_lineage(seed_sf$clone(deep = TRUE), tpl_sf)
        cl_tpl$set("Supply Fan 1" = list(fan_total_efficiency = 0.61))
        cl_tpl$set("Supply Fan 1" = list(fan_total_efficiency = 0.69))
        cl_tpl$set("GP01" = list(thickness = 0.025))
        cl_ref <- seed_sf$clone(deep = TRUE)
        cl_ref$set("Supply Fan 1" = list(fan_total_efficiency = 0.61))
        cl_ref$set("Supply Fan 1" = list(fan_total_efficiency = 0.69))
        cl_ref$set("GP01" = list(thickness = 0.025))

        f_tpl <- file.path(root, paste0("sf_tpl_", fmt_opt, ".idf"))
        f_ref <- file.path(root, paste0("sf_ref_", fmt_opt, ".idf"))
        save_idf_from_template(cl_tpl, tpl_sf, f_tpl, format = fmt_opt, overwrite = TRUE, copy_external = FALSE)
        cl_ref$save(f_ref, format = fmt_opt, overwrite = TRUE, copy_external = FALSE)
        expect_identical(read_bytes(f_tpl), read_bytes(f_ref))
    }

    # copy_external = TRUE with active Schedule:File falls back to copy CSV and rewrite path
    out_ext_dir <- file.path(root, "copy_ext_out")
    dir.create(out_ext_dir)
    f_ext <- file.path(out_ext_dir, "copied.idf")
    cl_ext <- stamp_idf_lineage(seed_sf$clone(deep = TRUE), tpl_sf)
    cl_ext$set("Supply Fan 1" = list(fan_total_efficiency = 0.66))
    save_idf_from_template(cl_ext, tpl_sf, f_ext, format = "sorted", overwrite = TRUE, copy_external = TRUE)
    expect_true(file.exists(file.path(out_ext_dir, basename(csv_1))))
    expect_equal(read_idf(f_ext)$object("ExtSchedTpl")$File_Name, basename(csv_1))
})
