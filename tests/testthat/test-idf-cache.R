# IDF CACHE {{{
test_that("idf-cache O(1) object/value/ref slice parity and edge cases", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    idf_env <- get_priv_env(idf)$idf_env()

    # Ensure no secondary indices exist initially
    data.table::setattr(idf_env$object, "index", NULL)
    data.table::setattr(idf_env$value, "index", NULL)
    data.table::setattr(idf_env$reference, "index", NULL)

    cache <- get_idf_cache(idf_env)
    expect_true(cache$obj_id_seq)
    expect_true(cache$val_sorted)
    expect_true(cache$val_id_seq)
    expect_true(exists(".idf_cache", envir = idf_env, inherits = FALSE))

    # 1. idf_object_rows parity: scalar, vector, order, duplicates, missing, empty, fractional
    expect_identical(idf_object_rows(idf_env, integer(0L)), integer(0L))
    expect_identical(idf_object_rows(idf_env, 2L), 2L)
    expect_identical(idf_object_rows(idf_env, 2), 2L)
    expect_identical(idf_object_rows(idf_env, 2.5), NA_integer_)
    expect_identical(idf_object_rows(idf_env, NA_integer_), NA_integer_)
    expect_identical(idf_object_rows(idf_env, 999L), NA_integer_)
    expect_identical(
        idf_object_rows(idf_env, c(3L, 1L, 3L, 999L, 0L, -1L, NA_integer_)),
        c(3L, 1L, 3L, NA_integer_, NA_integer_, NA_integer_, NA_integer_)
    )

    # 2. idf_value_slice parity against reference data.table copy (so we never mutate idf_env$value index)
    val_ref <- data.table::copy(idf_env$value)

    check_val_parity <- function(ids, nomatch = 0L) {
        got <- idf_value_slice(idf_env, ids, nomatch = nomatch)
        dt_nom <- if (is.null(nomatch) || identical(nomatch, 0L)) 0L else NA
        exp <- val_ref[
            data.table::J(ids),
            on = "object_id",
            nomatch = dt_nom,
            allow.cartesian = TRUE
        ]
        data.table::setcolorder(exp, names(val_ref))
        expect_equal(got, exp, ignore_attr = TRUE)
        expect_identical(names(got), names(val_ref))
        expect_true(data.table::truelength(got) > ncol(got))
    }

    # Empty, scalar, reversed, duplicates, missing
    check_val_parity(integer(0L), nomatch = 0L)
    check_val_parity(integer(0L), nomatch = NULL)
    check_val_parity(integer(0L), nomatch = NA)
    check_val_parity(2L, nomatch = 0L)
    check_val_parity(2L, nomatch = NA)
    check_val_parity(999L, nomatch = 0L)
    check_val_parity(999L, nomatch = NA)
    check_val_parity(c(3L, 1L, 3L), nomatch = 0L)
    check_val_parity(c(3L, 1L, 3L), nomatch = NA)
    check_val_parity(c(3L, 999L, 1L, 999L, 3L), nomatch = 0L)
    check_val_parity(c(3L, 999L, 1L, 999L, 3L), nomatch = NA)
    check_val_parity(c(888L, 999L), nomatch = 0L)
    check_val_parity(c(888L, 999L), nomatch = NA)

    # 3. idf_ref_slice parity across all key columns
    ref_copy <- data.table::copy(idf_env$reference)
    check_ref_parity <- function(ids, by, nomatch = 0L) {
        got <- idf_ref_slice(idf_env, ids, by = by, nomatch = nomatch)
        dt_nom <- if (is.null(nomatch) || identical(nomatch, 0L)) 0L else NA
        exp <- ref_copy[
            data.table::J(ids),
            on = by,
            nomatch = dt_nom,
            allow.cartesian = TRUE
        ]
        data.table::setcolorder(exp, names(ref_copy))
        expect_equal(got, exp, ignore_attr = TRUE)
        expect_identical(names(got), names(ref_copy))
    }

    for (col in c("object_id", "src_object_id", "value_id", "src_value_id")) {
        u_vals <- unique(ref_copy[[col]])
        if (length(u_vals)) {
            check_ref_parity(integer(0L), col, 0L)
            check_ref_parity(u_vals[[1L]], col, 0L)
            check_ref_parity(u_vals[[1L]], col, NA)
            check_ref_parity(999999L, col, 0L)
            check_ref_parity(999999L, col, NA)
            probe <- c(rev(u_vals), 999999L, u_vals[[1L]])
            check_ref_parity(probe, col, 0L)
            check_ref_parity(probe, col, NA)
        }
    }

    # 4. Zero attr(dt, "index") mutation across all read-only helpers and IdfObject methods
    obj <- idf$object(1L)
    expect_identical(obj$name(), "WD01")
    expect_identical(obj$class_name(), "Material")
    expect_identical(obj$group_name(), "Surface Construction Elements")
    expect_identical(obj$comment(), " this is a test comment for WD01")
    expect_equal(
        obj$value(1:3),
        list(
            Name = "WD01",
            Roughness = "MediumSmooth",
            Thickness = 0.019099999
        ),
        tolerance = 1e-6
    )
    val_all <- obj$value(all = TRUE)
    val_cur <- obj$value()
    expect_true(length(val_all) >= length(val_cur))
    expect_equal(val_all[seq_along(val_cur)], val_cur)
    expect_identical(obj$value("roughness", simplify = TRUE), "MediumSmooth")
    expect_identical(obj$Roughness, "MediumSmooth")
    expect_identical(obj[["Roughness"]], "MediumSmooth")
    expect_identical(
        obj$is_valid_field(c("Name", "Roughness", "Nope")),
        c(TRUE, TRUE, FALSE)
    )
    expect_true("Roughness" %in% utils::.DollarNames(obj))

    expect_null(attr(idf_env$object, "index", exact = TRUE))
    expect_null(attr(idf_env$value, "index", exact = TRUE))
    expect_null(attr(idf_env$reference, "index", exact = TRUE))
})

test_that("idf-cache survives saveRDS()/readRDS()/reload() cleanly", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    idf_env <- get_priv_env(idf)$idf_env()

    # Warm cache
    expect_identical(idf$object(1L)$name(), "WD01")
    expect_true(exists(".idf_cache", envir = idf_env, inherits = FALSE))

    f <- tempfile(fileext = ".rds")
    on.exit(unlink(f), add = TRUE)
    saveRDS(idf, f)

    idf2 <- readRDS(f)
    idf2_env <- get_priv_env(idf2)$idf_env()
    expect_true(exists(".idf_cache", envir = idf2_env, inherits = FALSE))

    reload(idf2)
    # reload_idf_env() explicitly invalidates .idf_cache
    expect_false(exists(".idf_cache", envir = idf2_env, inherits = FALSE))

    # Subsequent reads rebuild cache cleanly and stay accurate after mutations
    obj <- idf2$object(1L)
    expect_identical(obj$name(), "WD01")
    expect_true(exists(".idf_cache", envir = idf2_env, inherits = FALSE))
    expect_equal(
        obj$value(1:2),
        list(Name = "WD01", Roughness = "MediumSmooth")
    )

    obj$comment("added after reload", append = NULL)
    expect_identical(obj$comment(), "added after reload")

    without_checking(idf2$del(2L))
    expect_identical(idf_object_rows(idf2_env, 2L), NA_integer_)
    expect_identical(idf2$object(1L)$name(), "WD01")
})

test_that("IdfObjects field print and template save do not mutate core table indices", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    idf_env <- get_priv_env(idf)$idf_env()
    data.table::setattr(idf_env$object, "index", NULL)
    data.table::setattr(idf_env$value, "index", NULL)

    objs <- idf$objects(c(1L, 2L))
    expect_output(objs$print(zoom = "field"))
    expect_null(attr(idf_env$object, "index", exact = TRUE))
    expect_null(attr(idf_env$value, "index", exact = TRUE))

    # Template save & patch save
    tpl <- idf_format_template(idf)
    idf_mod <- idf$clone(deep = TRUE)
    stamp_idf_lineage(idf_mod, tpl)
    obj_mod <- idf_mod$object(1L)
    obj_mod$Thickness <- 0.05
    mod_env <- get_priv_env(idf_mod)$idf_env()
    data.table::setattr(mod_env$object, "index", NULL)
    data.table::setattr(mod_env$value, "index", NULL)

    p1 <- tempfile(fileext = ".idf")
    p1_ref <- tempfile(fileext = ".idf")
    p2 <- tempfile(fileext = ".idf")
    p2_ref <- tempfile(fileext = ".idf")
    on.exit(unlink(c(p1, p1_ref, p2, p2_ref)), add = TRUE)
    save_idf_from_template(idf_mod, tpl, p1, overwrite = TRUE)
    expect_null(attr(mod_env$object, "index", exact = TRUE))
    expect_null(attr(mod_env$value, "index", exact = TRUE))
    idf_mod$save(p1_ref, overwrite = TRUE)
    expect_identical(readLines(p1), readLines(p1_ref))

    dt_patch <- data.table::data.table(
        object_id = 1L,
        field_index = 3L,
        value_chr = "0.05",
        value_num = 0.05
    )
    save_idf_patch_from_template(tpl, idf, dt_patch, p2, overwrite = TRUE)
    expect_null(attr(idf_env$object, "index", exact = TRUE))
    expect_null(attr(idf_env$value, "index", exact = TRUE))
    idf_upd <- idf$clone(deep = TRUE)
    idf_upd$update(data.table::data.table(
        id = 1L,
        class = "Material",
        index = 3L,
        value = "0.05"
    ))
    idf_upd$save(p2_ref, overwrite = TRUE)
    expect_identical(readLines(p2), readLines(p2_ref))
})

test_that("non-structural state bump preserves cache, isolates CoW clones, and caches object names", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    idf_env <- get_priv_env(idf)$idf_env()

    # Build cache before cloning so .idf_cache is shared via CoW
    c0 <- get_idf_cache(idf_env)
    val_starts_ref <- c0$val_starts
    gen0 <- idf_state_get(idf_env)$generation

    # Clone shares tables and .idf_cache
    idf_clone <- idf$clone(deep = TRUE)
    clone_env <- get_priv_env(idf_clone)$idf_env()
    expect_true(isTRUE(idf_state_get(idf_env)$cache_shared))
    expect_true(isTRUE(idf_state_get(clone_env)$cache_shared))
    expect_identical(idf_env$.idf_cache, clone_env$.idf_cache)

    # First numeric $set() on clone detaches clone's value & shallow-clones .idf_cache
    orig_val_addr <- data.table::address(idf_env$value)
    orig_thickness <- idf$object(14L)$Thickness
    idf_clone$set(`C5 - 4 IN HW CONCRETE` = list(Thickness = 0.25))

    expect_identical(idf$object(14L)$Thickness, orig_thickness)
    expect_identical(idf_clone$object(14L)$Thickness, 0.25)
    expect_identical(data.table::address(idf_env$value), orig_val_addr)
    expect_false(identical(data.table::address(clone_env$value), orig_val_addr))
    expect_false(identical(idf_env$.idf_cache, clone_env$.idf_cache))
    expect_identical(idf_state_get(idf_env)$generation, gen0)
    expect_identical(idf_env$.idf_cache$generation, gen0)
    expect_gt(idf_state_get(clone_env)$generation, gen0)
    expect_identical(
        clone_env$.idf_cache$generation,
        idf_state_get(clone_env)$generation
    )
    expect_identical(clone_env$.idf_cache$val_starts, val_starts_ref)

    # Second+ numeric $set() on clone mutates in place with constant value address and same cache env
    clone_val_addr <- data.table::address(clone_env$value)
    clone_cache_env <- clone_env$.idf_cache
    gen1 <- idf_state_get(clone_env)$generation
    data.table::setattr(clone_env$object, "index", NULL)
    data.table::setattr(clone_env$value, "index", NULL)
    data.table::setattr(clone_env$reference, "index", NULL)
    idf_clone$set(`C5 - 4 IN HW CONCRETE` = list(Thickness = 0.30))

    expect_identical(data.table::address(clone_env$value), clone_val_addr)
    expect_identical(clone_env$.idf_cache, clone_cache_env)
    expect_identical(idf_state_get(clone_env)$generation, gen1 + 1L)
    expect_identical(clone_env$.idf_cache$generation, gen1 + 1L)
    expect_null(attr(clone_env$object, "index", exact = TRUE))
    expect_null(attr(clone_env$value, "index", exact = TRUE))
    expect_null(attr(clone_env$reference, "index", exact = TRUE))

    # Mutating original after clone also detaches cleanly without affecting clone
    idf$set(`C5 - 4 IN HW CONCRETE` = list(Thickness = 0.15))
    expect_identical(idf$object(14L)$Thickness, 0.15)
    expect_identical(idf_clone$object(14L)$Thickness, 0.30)

    # Changing an object_list field invalidates lazy ref indices while preserving val_starts
    # Populate ref_by_oid and ref_by_src_oid first
    r_before <- idf_ref_slice(clone_env, 16L, by = "object_id", nomatch = 0L)
    expect_false(is.null(clone_env$.idf_cache$ref_by_oid))
    expect_true(14L %in% r_before$src_object_id)

    idf_clone$set(FLOOR = list(outside_layer = "R13LAYER"))
    expect_null(clone_env$.idf_cache$ref_by_oid)
    expect_null(clone_env$.idf_cache$ref_by_src_oid)
    expect_identical(clone_env$.idf_cache$val_starts, val_starts_ref)
    r_after <- idf_ref_slice(clone_env, 16L, by = "object_id", nomatch = 0L)
    expect_true(12L %in% r_after$src_object_id)
    expect_false(14L %in% r_after$src_object_id)

    # Lazy O(1) object-name lookup handles duplicate names elsewhere & invalidates on rename
    expect_identical(
        idf_object_name_rows(
            clone_env,
            c("r13layer", "c5 - 4 in hw concrete", "no_such", NA_character_, "")
        ),
        c(12L, 14L, NA_integer_, NA_integer_, NA_integer_)
    )
    expect_false(is.null(clone_env$.idf_cache$obj_name_env))
    # Rename via $rename() updates obj_name_env incrementally so new name resolves and old name returns NA
    idf_clone$rename(R13_RENAMED = "R13LAYER")
    expect_false(is.null(clone_env$.idf_cache$obj_name_env))
    expect_identical(
        idf_object_name_rows(clone_env, c("r13_renamed", "r13layer")),
        c(12L, NA_integer_)
    )

    # Duplicate names in OTHER classes do not break unique name lookup
    idf_dup <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    idf_dup$add(Zone = list("R13LAYER"))
    dup_env <- get_priv_env(idf_dup)$idf_env()
    expect_identical(
        idf_object_name_rows(dup_env, c("r13layer", "r31layer")),
        c(NA_integer_, 13L)
    )

    # 1. $update() on an unshared model mutates in place (zero full value table copy)
    idf_upd <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    upd_env <- get_priv_env(idf_upd)$idf_env()
    addr_before <- data.table::address(upd_env$value)
    dt_u <- idf_upd$to_table(class = "Material")[index == 3L]
    dt_u[, value := "0.15"]
    idf_upd$update(dt_u)
    expect_identical(data.table::address(upd_env$value), addr_before)
    expect_equal(idf_upd$object(dt_u$id[[1L]])$Thickness, 0.15)

    # 2. Mid-batch $clone(deep = TRUE) keeps CoW isolation after with_idf_batch() exits
    idf_b <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    b_env <- get_priv_env(idf_b)$idf_env()
    mid_clone <- with_idf_batch(b_env, get_priv_env(idf_b)$m_log, {
        idf_b$clone(deep = TRUE)
    })
    expect_true(idf_state_get(b_env)$shared_val)
    orig_thk <- mid_clone$object(14L)$Thickness
    idf_b$object(14L)$set(Thickness = orig_thk + 0.05)
    expect_identical(mid_clone$object(14L)$Thickness, orig_thk)

    # 3. replace_objects_in_class() keeps obj_name_env accurate even on rollback
    idf_rep <- read_idf(path_eplus_example(
        LATEST_EPLUS_VER,
        "1ZoneUncontrolled.idf"
    ))
    rep_env <- get_priv_env(idf_rep)$idf_env()
    expect_identical(
        idf_object_name_rows(rep_env, "c5 - 4 in hw concrete"),
        14L
    )
    expect_error(idf_rep$Material <- "Zone, BadZone;")
    expect_identical(
        idf_object_name_rows(rep_env, "c5 - 4 in hw concrete"),
        14L
    )
})

# }}}

# vim: set fdm=marker:
