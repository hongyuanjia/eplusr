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
    expect_identical(idf_object_rows(idf_env, c(3L, 1L, 3L, 999L, 0L, -1L, NA_integer_)),
        c(3L, 1L, 3L, NA_integer_, NA_integer_, NA_integer_, NA_integer_)
    )

    # 2. idf_value_slice parity against reference data.table copy (so we never mutate idf_env$value index)
    val_ref <- data.table::copy(idf_env$value)

    check_val_parity <- function(ids, nomatch = 0L) {
        got <- idf_value_slice(idf_env, ids, nomatch = nomatch)
        dt_nom <- if (is.null(nomatch) || identical(nomatch, 0L)) 0L else NA
        exp <- val_ref[data.table::J(ids), on = "object_id", nomatch = dt_nom, allow.cartesian = TRUE]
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
        exp <- ref_copy[data.table::J(ids), on = by, nomatch = dt_nom, allow.cartesian = TRUE]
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
    expect_equal(obj$value(1:3), list(Name = "WD01", Roughness = "MediumSmooth", Thickness = 0.019099999), tolerance = 1e-6)
    val_all <- obj$value(all = TRUE)
    val_cur <- obj$value()
    expect_true(length(val_all) >= length(val_cur))
    expect_equal(val_all[seq_along(val_cur)], val_cur)
    expect_identical(obj$value("roughness", simplify = TRUE), "MediumSmooth")
    expect_identical(obj$Roughness, "MediumSmooth")
    expect_identical(obj[["Roughness"]], "MediumSmooth")
    expect_identical(obj$is_valid_field(c("Name", "Roughness", "Nope")), c(TRUE, TRUE, FALSE))
    expect_true("Roughness" %in% utils::.DollarNames(obj))

    expect_null(attr(idf_env$object, "index", exact = TRUE))
    expect_null(attr(idf_env$value, "index", exact = TRUE))
    expect_null(attr(idf_env$reference, "index", exact = TRUE))
})

test_that("idf-cache handles deleted objects, sparse IDs, unsorted value, and empty tables", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    idf_env <- get_priv_env(idf)$idf_env()

    # Warm cache before deleting an object
    c1 <- get_idf_cache(idf_env)
    expect_true(c1$obj_id_seq)

    # Delete object 2 (Construction WALL-1) so object_id has a gap
    without_checking(idf$del(2L))
    c2 <- get_idf_cache(idf_env)
    expect_false(c2$obj_id_seq)
    expect_true(c2$val_sorted)
    expect_false(c2$val_id_seq)
    expect_false(is.null(c2$oid_to_row))
    expect_false(is.null(c2$val_oid_to_grp))

    expect_identical(idf_object_rows(idf_env, c(1L, 2L, 3L)), c(1L, NA_integer_, 2L))
    expect_identical(nrow(idf_value_slice(idf_env, 2L, nomatch = 0L)), 0L)
    na_slice <- idf_value_slice(idf_env, c(3L, 2L, 1L), nomatch = NA)
    expect_true(any(na_slice$object_id == 2L & is.na(na_slice$value_id)))
    expect_equal(
        na_slice,
        data.table::copy(idf_env$value)[data.table::J(c(3L, 2L, 1L)), on = "object_id", nomatch = NA],
        ignore_attr = TRUE
    )

    # Unsorted value table fallback + automatic cache invalidation
    perm <- rev(seq_len(nrow(idf_env$value)))
    idf_env$value <- idf_env$value[perm]
    c3 <- get_idf_cache(idf_env)
    expect_false(c3$val_sorted)

    val_unsorted_ref <- data.table::copy(idf_env$value)
    for (ids in list(integer(0L), 1L, 2L, c(3L, 1L, 3L), c(3L, 2L, 1L, 2L), c(2L, 999L))) {
        for (nm in list(0L, NA)) {
            got <- idf_value_slice(idf_env, ids, nomatch = nm)
            exp <- val_unsorted_ref[data.table::J(ids), on = "object_id", nomatch = nm, allow.cartesian = TRUE]
            data.table::setcolorder(exp, names(val_unsorted_ref))
            expect_equal(got, exp, ignore_attr = TRUE)
        }
    }
    expect_null(attr(idf_env$value, "index", exact = TRUE))

    # Sparse large object IDs (beyond dense_cap) & list-based idf_env
    sparse_env <- list(
        object = data.table::data.table(
            object_id = c(100000L, 500000L),
            object_name = c("A", "B"),
            object_name_lower = c("a", "b"),
            comment = list(NULL, NULL),
            class_id = c(1L, 1L)
        ),
        value = data.table::data.table(
            value_id = 1:3,
            value_chr = c("A", "B", "x"),
            value_num = c(NA_real_, NA_real_, 1),
            object_id = c(100000L, 500000L, 500000L),
            field_id = c(1L, 1L, 2L)
        ),
        reference = data.table::data.table(
            object_id = integer(), value_id = integer(),
            src_object_id = integer(), src_value_id = integer(), src_enum = integer()
        )
    )
    cs <- get_idf_cache(sparse_env)
    expect_false(cs$obj_id_seq)
    expect_null(cs$oid_to_row)
    expect_true(cs$val_sorted)
    expect_null(cs$val_oid_to_grp)
    expect_identical(idf_object_rows(sparse_env, c(500000L, 1L, 100000L)), c(2L, NA_integer_, 1L))
    expect_identical(idf_value_slice(sparse_env, c(500000L, 1L, 100000L), nomatch = 0L)$value_id, c(2L, 3L, 1L))
    expect_identical(idf_value_slice(sparse_env, c(500000L, 1L), nomatch = NA)$object_id, c(500000L, 500000L, 1L))

    # Empty tables
    empty_env <- list2env(list(
        object = sparse_env$object[0L],
        value = sparse_env$value[0L],
        reference = sparse_env$reference[0L]
    ), parent = emptyenv())
    expect_identical(idf_object_rows(empty_env, 1:2), c(NA_integer_, NA_integer_))
    expect_identical(nrow(idf_value_slice(empty_env, 1:2, nomatch = 0L)), 0L)
    emp_na <- idf_value_slice(empty_env, 1:2, nomatch = NA)
    expect_identical(emp_na$object_id, 1:2)
    expect_true(all(is.na(emp_na$value_id)))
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
    expect_equal(obj$value(1:2), list(Name = "WD01", Roughness = "MediumSmooth"))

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
        object_id = 1L, field_index = 3L,
        value_chr = "0.05", value_num = 0.05
    )
    save_idf_patch_from_template(tpl, idf, dt_patch, p2, overwrite = TRUE)
    expect_null(attr(idf_env$object, "index", exact = TRUE))
    expect_null(attr(idf_env$value, "index", exact = TRUE))
    idf_upd <- idf$clone(deep = TRUE)
    idf_upd$update(data.table::data.table(id = 1L, class = "Material", index = 3L, value = "0.05"))
    idf_upd$save(p2_ref, overwrite = TRUE)
    expect_identical(readLines(p2), readLines(p2_ref))
})

test_that("idf-cache scales cleanly on HospitalLowEnergy.idf with zero index mutation", {
    skip_on_cran()
    skip_if_not(is_avail_eplus(LATEST_EPLUS_VER))
    path <- path_eplus_example(LATEST_EPLUS_VER, "HospitalLowEnergy.idf")
    skip_if_not(file.exists(path))

    eplusr_option(verbose_info = FALSE)
    idf <- read_idf(path)
    idf_env <- get_priv_env(idf)$idf_env()
    data.table::setattr(idf_env$object, "index", NULL)
    data.table::setattr(idf_env$value, "index", NULL)
    data.table::setattr(idf_env$reference, "index", NULL)

    cache <- get_idf_cache(idf_env)
    expect_true(cache$obj_id_seq)
    expect_true(cache$val_sorted)
    expect_true(cache$n_val > 50000L)

    obj <- idf$object(100L)
    nm_ref <- idf_env$object$object_name[[100L]]
    val_ref <- obj$value()
    for (i in seq_len(100L)) {
        expect_identical(obj$name(), nm_ref)
    }
    for (i in seq_len(100L)) {
        expect_identical(obj$value(), val_ref)
    }
    expect_null(attr(idf_env$object, "index", exact = TRUE))
    expect_null(attr(idf_env$value, "index", exact = TRUE))
    expect_null(attr(idf_env$reference, "index", exact = TRUE))
})

test_that("idf-cache detects interior edits/reorders and supports table ordering", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)
    idf <- read_idf(idftext("idf", LATEST_EPLUS_VER))
    idf_env <- get_priv_env(idf)$idf_env()

    # Build cache and verify update_idf_env() invalidates explicitly
    cache0 <- get_idf_cache(idf_env)
    expect_true(exists(".idf_cache", envir = idf_env, inherits = FALSE))
    get_priv_env(idf)$update_idf_env(list(
        object = idf_env$object,
        value = idf_env$value,
        reference = idf_env$reference
    ))
    expect_false(exists(".idf_cache", envir = idf_env, inherits = FALSE))

    # Interior row swap on object/value with unchanged nrow and first/mid/last IDs
    env_swap <- new.env(parent = emptyenv())
    env_swap$object <- data.table::data.table(
        object_id = 1:7,
        class_id = rep(1L, 7L),
        object_name = paste0("o", 1:7),
        object_name_lower = paste0("o", 1:7),
        comment = rep(list(NULL), 7L)
    )
    env_swap$value <- data.table::data.table(
        value_id = 1:7,
        object_id = 1:7,
        field_id = rep(1L, 7L),
        value_chr = paste0("v", 1:7),
        value_num = as.numeric(1:7)
    )
    env_swap$reference <- data.table::data.table(
        object_id = integer(0L), value_id = integer(0L),
        src_object_id = integer(0L), src_value_id = integer(0L),
        src_enum = integer(0L)
    )

    c1 <- get_idf_cache(env_swap)
    expect_true(c1$obj_id_seq)
    expect_true(c1$val_sorted)
    expect_identical(idf_object_rows(env_swap, c(2L, 3L)), c(2L, 3L))
    expect_identical(idf_value_slice(env_swap, 2L)$value_chr, "v2")

    # Mutate ONLY interior positions 2 and 3 in place (first=1, mid=4, last=7 unchanged!)
    data.table::set(env_swap$object, c(2L, 3L), "object_id", c(3L, 2L))
    data.table::set(env_swap$value, c(2L, 3L), "object_id", c(3L, 2L))
    data.table::set(env_swap$value, c(2L, 3L), "value_id", c(3L, 2L))

    c2 <- get_idf_cache(env_swap)
    expect_false(c2$obj_id_seq)
    expect_false(c2$val_sorted)
    expect_false(c2$val_vid_seq)
    expect_identical(idf_object_rows(env_swap, c(2L, 3L)), c(3L, 2L))
    expect_identical(idf_value_slice(env_swap, 2L)$value_chr, "v3")
    expect_identical(idf_value_id_rows(env_swap, c(2L, 3L, 99L, NA_integer_)), c(3L, 2L, NA_integer_, NA_integer_))

    # order = "table" vs order = "input" across sorted and unsorted tables
    expect_identical(idf_object_rows(idf_env, c(4L, 2L, 4L, 999L), order = "input"), c(4L, 2L, 4L, NA_integer_))
    expect_identical(idf_object_rows(idf_env, c(4L, 2L, 4L, 999L), order = "table"), c(2L, 4L))
    expect_identical(
        idf_value_rows(idf_env, c(4L, 2L, 4L, 999L), order = "table"),
        which(idf_env$value$object_id %in% c(2L, 4L))
    )
    expect_identical(
        idf_value_slice(idf_env, c(4L, 2L, 4L), nomatch = 0L, order = "table"),
        idf_env$value[object_id %in% c(2L, 4L)]
    )
    sl_na <- idf_value_slice(idf_env, c(4L, 999L, 2L, 999L), nomatch = NA, order = "table")
    expect_identical(
        sl_na$object_id,
        c(idf_env$value$object_id[idf_env$value$object_id %in% c(2L, 4L)], 999L)
    )
    expect_true(is.na(sl_na$value_id[nrow(sl_na)]))

    # Unsorted table order
    expect_identical(
        idf_value_rows(env_swap, c(5L, 2L, 5L), order = "table"),
        c(3L, 5L)
    )
    expect_identical(
        idf_value_counts(idf_env, c(2L, 999L, 4L), nomatch = 0L),
        c(sum(idf_env$value$object_id == 2L), 0L, sum(idf_env$value$object_id == 4L))
    )
    expect_identical(
        idf_value_counts(env_swap, c(2L, 999L, 3L), nomatch = 1L),
        c(1L, 1L, 1L)
    )

    # idf_ref_slice table order
    expect_identical(
        idf_ref_slice(idf_env, c(4L, 2L, 4L), by = "object_id", nomatch = 0L, order = "table"),
        idf_env$reference[object_id %in% c(2L, 4L)]
    )
})

test_that("managed O(1) generation cache and lazy reference slice indices", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idf_env <- get_priv_env(idf)$idf_env()

    # Managed state-store metadata initialized on Idf$new()
    st <- idf_state_get(idf_env)
    expect_true(is.environment(st))
    expect_true(isTRUE(st$managed))
    expect_identical(st$generation, 1L)
    expect_false(st$shared_obj)
    expect_false(st$shared_val)
    expect_false(st$shared_ref)

    # Managed cache uses O(1) generation/address validation without vector snapshots
    c1 <- get_idf_cache(idf_env)
    expect_true(isTRUE(c1$managed))
    expect_identical(c1$generation, 1L)
    expect_null(c1$obj_ids_snap)
    expect_null(c1$val_ids_snap)
    expect_null(c1$val_oids_snap)
    expect_identical(get_idf_cache(idf_env), c1)

    # Lazy reference indices are NULL until queried
    expect_null(c1$ref_by_oid)
    expect_null(c1$ref_by_src_oid)

    # Querying by object_id populates only ref_by_oid; zero secondary index
    data.table::setattr(idf_env$reference, "index", NULL)
    r_oid <- idf_ref_slice(idf_env, c(25L, 16L, 999L, 25L), by = "object_id", nomatch = 0L, order = "input")
    expect_false(is.null(c1$ref_by_oid))
    expect_null(c1$ref_by_src_oid)
    expect_null(attr(idf_env$reference, "index", exact = TRUE))

    ref_copy <- data.table::copy(idf_env$reference)
    expect_equal(
        r_oid,
        ref_copy[data.table::J(c(25L, 16L, 999L, 25L)), on = "object_id", nomatch = 0L, allow.cartesian = TRUE],
        ignore_attr = TRUE
    )

    # Querying by src_object_id populates ref_by_src_oid; handles NA src_object_id
    r_src <- idf_ref_slice(idf_env, c(16L, 12L, 999L), by = "src_object_id", nomatch = NA, order = "input")
    expect_false(is.null(c1$ref_by_src_oid))
    expect_null(attr(idf_env$reference, "index", exact = TRUE))
    expect_equal(
        r_src,
        ref_copy[data.table::J(c(16L, 12L, 999L)), on = "src_object_id", nomatch = NA, allow.cartesian = TRUE],
        ignore_attr = TRUE
    )

    # Unmanaged bare env with NA src_object_id, unsorted rows, and in-place mutation invalidation
    bare <- new.env(parent = emptyenv())
    bare$object <- data.table::data.table(
        object_id = 1:4, class_id = rep(1L, 4L),
        object_name = paste0("o", 1:4), object_name_lower = paste0("o", 1:4),
        comment = rep(list(NULL), 4L)
    )
    bare$value <- data.table::data.table(
        value_id = 1:4, value_chr = paste0("v", 1:4), value_num = NA_real_,
        object_id = 1:4, field_id = rep(1L, 4L)
    )
    bare$reference <- data.table::data.table(
        object_id = c(3L, 1L, 3L, 2L),
        value_id = c(30L, 10L, 31L, 20L),
        src_object_id = c(2L, NA_integer_, 1L, NA_integer_),
        src_value_id = c(2L, NA_integer_, 1L, NA_integer_),
        src_enum = c(2L, NA_integer_, 2L, NA_integer_)
    )
    cb <- get_idf_cache(bare)
    expect_false(isTRUE(cb$managed))
    expect_false(is.null(cb$obj_ids_snap))

    for (col in c("object_id", "src_object_id")) {
        ref_b <- data.table::copy(bare$reference)
        for (probe in list(integer(0L), 3L, NA_integer_, 99L, c(3L, NA_integer_, 1L, 99L, 3L))) {
            for (nm in list(0L, NA)) {
                got_in <- idf_ref_slice(bare, probe, by = col, nomatch = nm, order = "input")
                exp_in <- ref_b[data.table::J(probe), on = col, nomatch = nm, allow.cartesian = TRUE]
                data.table::setcolorder(exp_in, names(ref_b))
                expect_equal(got_in, exp_in, ignore_attr = TRUE)
            }
        }
        got_tbl <- idf_ref_slice(bare, c(3L, 1L, 3L), by = col, nomatch = 0L, order = "table")
        expect_equal(got_tbl, ref_b[ref_b[[col]] %in% c(1L, 3L)], ignore_attr = TRUE)
    }

    # In-place interior mutation of bare$reference auto-invalidates lazy ref index
    data.table::set(bare$reference, 2L, "src_object_id", 4L)
    expect_identical(idf_ref_slice(bare, 4L, by = "src_object_id", nomatch = 0L)$value_id, 10L)
    expect_identical(idf_ref_slice(bare, NA_integer_, by = "src_object_id", nomatch = 0L)$value_id, 20L)
    expect_null(attr(bare$reference, "index", exact = TRUE))
})

test_that("non-structural state bump preserves cache, isolates CoW clones, and caches object names", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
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
    expect_identical(clone_env$.idf_cache$generation, idf_state_get(clone_env)$generation)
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
        idf_object_name_rows(clone_env, c("r13layer", "c5 - 4 in hw concrete", "no_such", NA_character_, "")),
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
    idf_dup <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    idf_dup$add(Zone = list("R13LAYER"))
    dup_env <- get_priv_env(idf_dup)$idf_env()
    expect_identical(
        idf_object_name_rows(dup_env, c("r13layer", "r31layer")),
        c(NA_integer_, 13L)
    )

    # 1. $update() on an unshared model mutates in place (zero full value table copy)
    idf_upd <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    upd_env <- get_priv_env(idf_upd)$idf_env()
    addr_before <- data.table::address(upd_env$value)
    dt_u <- idf_upd$to_table(class = "Material")[index == 3L]
    dt_u[, value := "0.15"]
    idf_upd$update(dt_u)
    expect_identical(data.table::address(upd_env$value), addr_before)
    expect_equal(idf_upd$object(dt_u$id[[1L]])$Thickness, 0.15)

    # 2. Mid-batch $clone(deep = TRUE) keeps CoW isolation after with_idf_batch() exits
    idf_b <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    b_env <- get_priv_env(idf_b)$idf_env()
    mid_clone <- with_idf_batch(b_env, get_priv_env(idf_b)$m_log, {
        idf_b$clone(deep = TRUE)
    })
    expect_true(idf_state_get(b_env)$shared_val)
    orig_thk <- mid_clone$object(14L)$Thickness
    idf_b$object(14L)$set(Thickness = orig_thk + 0.05)
    expect_identical(mid_clone$object(14L)$Thickness, orig_thk)

    # 3. replace_objects_in_class() keeps obj_name_env accurate even on rollback
    idf_rep <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    rep_env <- get_priv_env(idf_rep)$idf_env()
    expect_identical(idf_object_name_rows(rep_env, "c5 - 4 in hw concrete"), 14L)
    expect_error(idf_rep$Material <- "Zone, BadZone;")
    expect_identical(idf_object_name_rows(rep_env, "c5 - 4 in hw concrete"), 14L)
})

test_that("atomic state store: IdfScheduleCompact Seed-Delta log fix and non-structural cache preservation", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    sch0 <- schedule_compact(idf, "SeedSch", new = TRUE)
    sch0$set(allday = list(..24 = 1.0), .check_range = FALSE)
    sch_nm <- "SeedSch"

    # 1. IdfScheduleCompact$set() updates m_log (uuid, order, unsaved) so Seed-Delta writes edited schedule
    p_base <- tempfile(fileext = ".idf")
    p_tpl <- tempfile(fileext = ".idf")
    p_ref <- tempfile(fileext = ".idf")
    on.exit(unlink(c(p_base, p_tpl, p_ref)), add = TRUE)
    idf$save(p_base, overwrite = TRUE)

    tpl <- idf_format_template(idf)
    idf_mod <- idf$clone(deep = TRUE)
    stamp_idf_lineage(idf_mod, tpl)
    uuid_before <- get_priv_env(idf_mod)$uuid()
    expect_false(idf_mod$is_unsaved())

    sch <- schedule_compact(idf_mod, sch_nm)
    sch$set(allday = list(..12 = 0.25, ..24 = 0.75), .check_range = FALSE)

    expect_true(idf_mod$is_unsaved())
    expect_false(identical(get_priv_env(idf_mod)$uuid(), uuid_before))

    save_idf_from_template(idf_mod, tpl, p_tpl, overwrite = TRUE)
    idf_mod$save(p_ref, overwrite = TRUE)
    expect_identical(readLines(p_tpl), readLines(p_ref))
    expect_true(any(grepl("0.25", readLines(p_tpl), fixed = TRUE)))

    # 2. idfobj_comment(), set_geom_vertices(), idfgeom_coord_system() preserve .idf_cache
    idf2 <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    env2 <- get_priv_env(idf2)$idf_env()
    data.table::setattr(env2$object, "index", NULL)
    data.table::setattr(env2$value, "index", NULL)
    data.table::setattr(env2$reference, "index", NULL)
    c_before <- get_idf_cache(env2)
    invisible(get_idf_obj_name_index(env2, cache = c_before))
    val_starts_orig <- c_before$val_starts

    idf2$object(14L)$comment("non-structural comment", append = NULL)
    expect_identical(env2$.idf_cache, c_before)
    expect_identical(env2$.idf_cache$val_starts, val_starts_orig)
    expect_false(is.null(env2$.idf_cache$obj_name_env))

    geom <- idf2$geometry()
    geom$round_digits(3L)
    expect_identical(env2$.idf_cache, c_before)
    expect_identical(env2$.idf_cache$val_starts, val_starts_orig)
    expect_null(attr(env2$value, "index", exact = TRUE))

    # 3. Incremental cache maintenance across add -> dup -> rename -> del
    idf3 <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    env3 <- get_priv_env(idf3)$idf_env()
    c3 <- get_idf_cache(env3)
    invisible(get_idf_obj_name_index(env3, cache = c3))

    added <- idf3$add(Schedule_Constant = list("IncSch1", "Fraction", 0.5))
    expect_identical(env3$.idf_cache, c3)
    expect_identical(idf_object_name_rows(env3, "incsch1"), nrow(env3$object))
    expect_identical(idf_object_rows(env3, added[[1L]]$id()), nrow(env3$object))

    duped <- idf3$dup(added[[1L]]$id())
    dup_id <- duped[[1L]]$id()
    expect_identical(env3$.idf_cache, c3)
    expect_identical(idf_object_rows(env3, dup_id), nrow(env3$object))
    expect_identical(idf_object_name_rows(env3, "incsch1 1"), nrow(env3$object))

    idf3$rename(IncSch1_Ren = dup_id)
    expect_identical(env3$.idf_cache, c3)
    expect_identical(idf_object_name_rows(env3, c("incsch1_ren", "incsch1 1")), c(nrow(env3$object), NA_integer_))

    idf3$del(dup_id, .force = TRUE)
    expect_identical(env3$.idf_cache, c3)
    expect_identical(idf_object_rows(env3, dup_id), NA_integer_)
    expect_identical(idf_object_name_rows(env3, "incsch1_ren"), NA_integer_)
    expect_identical(idf_object_rows(env3, added[[1L]]$id()), nrow(env3$object))

    # 4. End-to-end ParametricJob$apply_measure() with IdfScheduleCompact writes edited schedule
    f_seed_sch <- tempfile(fileext = ".idf")
    dir_param_sch <- tempfile("param_sch_")
    on.exit(unlink(c(f_seed_sch, dir_param_sch), recursive = TRUE), add = TRUE)
    idf$save(f_seed_sch, overwrite = TRUE, copy_external = FALSE)
    pj <- param_job(f_seed_sch, NULL)
    mod_sch <- function(idf, val) {
        sch <- schedule_compact(idf, sch_nm)
        sch$set(allday = list(..12 = val, ..24 = 1.0), .check_range = FALSE)
        idf
    }
    pj$apply_measure(mod_sch, val = c(0.15, 0.35))
    saved_paths <- pj$save(dir = dir_param_sch, separate = TRUE)
    lines_case1 <- readLines(saved_paths$model[[1L]])
    lines_case2 <- readLines(saved_paths$model[[2L]])
    expect_true(any(grepl("0.15", lines_case1, fixed = TRUE)))
    expect_true(any(grepl("0.35", lines_case2, fixed = TRUE)))

    # 5. CoW obj_name_env isolation when non-name mutation precedes rename/add on clone
    idf_cow1 <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    env_cow1 <- get_priv_env(idf_cow1)$idf_env()
    invisible(get_idf_obj_name_index(env_cow1))
    expect_identical(idf_object_name_rows(env_cow1, "r13layer"), 12L)

    idf_cow2 <- idf_cow1$clone(deep = TRUE)
    env_cow2 <- get_priv_env(idf_cow2)$idf_env()
    # Non-name mutation clones cache with clone_names = FALSE, keeping obj_name_env shared
    idf_cow2$object(14L)$comment("clone comment only", append = NULL)
    expect_true(idf_state_get(env_cow2)$obj_name_shared)
    # Subsequent rename and add on clone MUST clone obj_name_env rather than mutating parent's
    idf_cow2$rename(R13_COW_RENAMED = "R13LAYER")
    idf_cow2$add(Material_NoMass = list("COW_ONLY_MAT", "Rough", 1.25))
    expect_identical(idf_object_name_rows(env_cow1, c("r13layer", "r13_cow_renamed", "cow_only_mat")),
        c(12L, NA_integer_, NA_integer_))
    expect_identical(idf_cow1$object("R13LAYER")$id(), 12L)
    expect_false(idf_cow1$is_valid_name("R13_COW_RENAMED"))
    expect_false(idf_cow1$is_valid_name("COW_ONLY_MAT"))
    expect_identical(idf_cow2$object("R13_COW_RENAMED")$id(), 12L)
    expect_true(idf_cow2$is_valid_name("COW_ONLY_MAT"))

    # 6. with_idf_batch() rollback after comment + rename restores parent obj_name_env
    idf_rb <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    env_rb <- get_priv_env(idf_rb)$idf_env()
    invisible(get_idf_obj_name_index(env_rb))
    expect_error(
        with_idf_batch(env_rb, get_priv_env(idf_rb)$m_log, {
            idf_rb$object(14L)$comment("temp batch comment", append = NULL)
            idf_rb$rename(R13_TEMP_RB = "R13LAYER")
            stop("forced rollback")
        }),
        "forced rollback"
    )
    expect_identical(idf_object_name_rows(env_rb, c("r13layer", "r13_temp_rb")), c(12L, NA_integer_))
    expect_identical(idf_rb$object("R13LAYER")$id(), 12L)
    expect_false(idf_rb$is_valid_name("R13_TEMP_RB"))

    # 7. Duplicate-name recount on delete and rename (n_rem > 1, n_rem == 1, n_rem == 0)
    idf_dn <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    env_dn <- get_priv_env(idf_dn)$idf_env()
    invisible(get_idf_obj_name_index(env_dn))
    a1 <- idf_dn$add(Zone = list("R13LAYER"))
    a2 <- idf_dn$add(Schedule_Constant = list("R13LAYER", "Fraction", 0.5))
    expect_identical(idf_object_name_rows(env_dn, "r13layer"), NA_integer_)
    # Delete one duplicate (tail): still 2 remaining -> still ambiguous (-1L)
    idf_dn$del(a2[[1L]]$id(), .force = TRUE)
    expect_identical(idf_object_name_rows(env_dn, "r13layer"), NA_integer_)
    # Rename second duplicate -> only original R13LAYER left -> unique row restored!
    idf_dn$rename(ZONE_R13_UNIQ = a1[[1L]]$id())
    expect_identical(idf_object_name_rows(env_dn, c("r13layer", "zone_r13_uniq")), c(12L, nrow(env_dn$object)))
    # Non-tail delete clears obj_name_env safely and rebuilds on demand
    idf_dn$del(14L, .force = TRUE)
    expect_null(env_dn$.idf_cache$obj_name_env)
    expect_identical(idf_object_name_rows(env_dn, "r13layer"), 12L)
})

test_that("conservative ref_by_src_oid maintenance, extra-tail lookups, CoW isolation, and batch rollback", {
    skip_on_cran()
    eplusr_option(verbose_info = FALSE)

    check_src_ref_parity <- function(env, probe_ids) {
        ref_copy <- data.table::copy(env$reference)
        for (ord in c("input", "table")) {
            for (nm in list(0L, NA)) {
                got <- idf_ref_slice(env, probe_ids, by = "src_object_id", nomatch = nm, order = ord)
                if (identical(ord, "input")) {
                    dt_nom <- if (identical(nm, 0L)) 0L else NA
                    exp <- ref_copy[data.table::J(probe_ids), on = "src_object_id", nomatch = dt_nom, allow.cartesian = TRUE]
                    data.table::setcolorder(exp, names(ref_copy))
                    expect_equal(got, exp, ignore_attr = TRUE)
                } else {
                    hit <- which(ref_copy$src_object_id %in% probe_ids)
                    exp_hit <- ref_copy[hit]
                    if (identical(nm, 0L)) {
                        expect_equal(got, exp_hit, ignore_attr = TRUE)
                    } else {
                        u_p <- unique(probe_ids)
                        miss <- u_p[!(u_p %in% ref_copy$src_object_id)]
                        expect_identical(nrow(got), nrow(exp_hit) + length(miss))
                        if (nrow(exp_hit)) expect_equal(got[seq_len(nrow(exp_hit))], exp_hit, ignore_attr = TRUE)
                    }
                }
            }
        }
        # Single-ID lookups via idf_ref_rows and idf_ref_slice
        for (pid in unique(probe_ids)) {
            got_r <- idf_ref_rows(env, pid, by = "src_object_id")
            exp_r <- if (is.na(pid)) which(is.na(ref_copy$src_object_id)) else which(ref_copy$src_object_id == pid)
            expect_identical(got_r, exp_r)
        }
        expect_null(attr(env$reference, "index", exact = TRUE))
    }

    # 1. Preservation on non-reference mutations + conservative append update (extra tail)
    idf <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    env <- get_priv_env(idf)$idf_env()
    data.table::setattr(env$reference, "index", NULL)

    # Warm ref_by_src_oid
    idx0 <- get_idf_ref_index(env, by = "src_object_id")
    expect_false(is.null(env$.idf_cache$ref_by_src_oid))
    n_ref0 <- nrow(env$reference)
    id_r13 <- idf$object("R13LAYER")$id()
    id_r31 <- idf$object("R31LAYER")$id()

    # Non-reference mutations preserve ref_by_src_oid untouched
    idf$object(id_r13)$set(Thermal_Resistance = 2.5)
    expect_false(is.null(env$.idf_cache$ref_by_src_oid))
    expect_identical(env$.idf_cache$ref_by_src_oid$n_ref, n_ref0)
    expect_null(env$.idf_cache$ref_by_src_oid$extra_rows)

    # Adding an object with 0 outgoing references preserves ref_by_src_oid untouched
    m_new <- idf$add(Material_NoMass = list("NO_REF_MAT", "Rough", 1.5))
    id_mnew <- m_new[[1L]]$id()
    expect_false(is.null(env$.idf_cache$ref_by_src_oid))
    expect_identical(env$.idf_cache$ref_by_src_oid$n_ref, n_ref0)

    # Pure reference append (Construction referencing existing R13LAYER and new NO_REF_MAT)
    c1 <- idf$add(Construction = list("NEW_CONST_1", "R13LAYER", "NO_REF_MAT"))
    expect_false(is.null(env$.idf_cache$ref_by_src_oid))
    expect_identical(env$.idf_cache$ref_by_src_oid$n_ref, nrow(env$reference))
    expect_true(length(env$.idf_cache$ref_by_src_oid$extra_rows) == 2L)

    # Second pure append (dup Construction) accumulates onto extra tail
    c2 <- idf$dup(c1[[1L]]$id())
    expect_false(is.null(env$.idf_cache$ref_by_src_oid))
    expect_identical(env$.idf_cache$ref_by_src_oid$n_ref, nrow(env$reference))
    expect_true(length(env$.idf_cache$ref_by_src_oid$extra_rows) == 4L)

    # Verify full lookup parity (base+extra, extra-only, base-only, missing, duplicate, NA)
    check_src_ref_parity(env, c(id_r13, id_mnew, id_r31, 99999L, id_r13, NA_integer_))
    expect_identical(idf_ref_rows(env, id_mnew, by = "src_object_id"), which(env$reference$src_object_id == id_mnew))
    expect_identical(idf_ref_rows(env, c(id_mnew, id_r13, 99999L), by = "src_object_id", order = "table"),
        which(env$reference$src_object_id %in% c(id_mnew, id_r13)))

    # Pure append containing an unresolved (NA src_object_id) reference in extra_ids/extra_rows
    # must match NA once without duplicating rows in either input or table order
    without_checking(idf$add(Construction = list("NEW_CONST_UNRES", "NO_SUCH_MAT_XYZ")))
    expect_false(is.null(env$.idf_cache$ref_by_src_oid))
    expect_true(anyNA(env$.idf_cache$ref_by_src_oid$extra_ids))
    expect_identical(idf_ref_rows(env, NA_integer_, by = "src_object_id"),
        which(is.na(env$reference$src_object_id)))
    expect_identical(idf_ref_rows(env, c(id_r13, NA_integer_), by = "src_object_id", order = "table"),
        which(env$reference$src_object_id %in% c(id_r13, NA_integer_)))
    check_src_ref_parity(env, c(id_r13, NA_integer_, id_mnew, 99999L, NA_integer_))

    # 2. Sorted append fast path (starting from empty reference table)
    idf_emp <- empty_idf(LATEST_EPLUS_VER)
    env_emp <- get_priv_env(idf_emp)$idf_env()
    invisible(get_idf_ref_index(env_emp, by = "src_object_id"))
    expect_true(env_emp$.idf_cache$ref_by_src_oid$is_sorted)
    idf_emp$add(Material_NoMass = list("M1", "Rough", 1.0))
    idf_emp$add(Construction = list("C1", "M1"))
    expect_false(is.null(env_emp$.idf_cache$ref_by_src_oid))
    expect_true(env_emp$.idf_cache$ref_by_src_oid$is_sorted)
    expect_null(env_emp$.idf_cache$ref_by_src_oid$extra_rows)
    check_src_ref_parity(env_emp, c(idf_emp$object("M1")$id(), 999L))

    # 3. CoW isolation across clones when parent has warm ref_by_src_oid
    idf_p <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    env_p <- get_priv_env(idf_p)$idf_env()
    invisible(get_idf_ref_index(env_p, by = "src_object_id"))
    p_rows_before <- idf_ref_rows(env_p, id_r13, by = "src_object_id")
    p_nref_before <- nrow(env_p$reference)

    idf_c <- idf_p$clone(deep = TRUE)
    env_c <- get_priv_env(idf_c)$idf_env()
    idf_c$add(Construction = list("CLONE_CONST", "R13LAYER"))
    # Clone updated its own cache copy; parent's cache & results are completely unaffected
    expect_identical(env_p$.idf_cache$ref_by_src_oid$n_ref, p_nref_before)
    expect_null(env_p$.idf_cache$ref_by_src_oid$extra_rows)
    expect_identical(idf_ref_rows(env_p, id_r13, by = "src_object_id"), p_rows_before)
    expect_identical(length(idf_ref_rows(env_c, id_r13, by = "src_object_id")), length(p_rows_before) + 1L)
    check_src_ref_parity(env_c, c(id_r13, id_r31, 99999L))

    # 4. with_idf_batch() rollback restores ref_by_src_oid cleanly
    expect_error(
        with_idf_batch(env_p, get_priv_env(idf_p)$m_log, {
            idf_p$add(Construction = list("BATCH_CONST", "R13LAYER"))
            expect_identical(length(idf_ref_rows(env_p, id_r13, by = "src_object_id")), length(p_rows_before) + 1L)
            stop("rollback ref_by_src_oid")
        }),
        "rollback ref_by_src_oid"
    )
    expect_identical(env_p$.idf_cache$ref_by_src_oid$n_ref, p_nref_before)
    expect_null(env_p$.idf_cache$ref_by_src_oid$extra_rows)
    expect_identical(idf_ref_rows(env_p, id_r13, by = "src_object_id"), p_rows_before)

    # 5. Complex reference edit & delete safely invalidate and rebuild on demand
    idf_c$set(CLONE_CONST = list(Outside_Layer = "R31LAYER"))
    expect_null(env_c$.idf_cache$ref_by_src_oid)
    check_src_ref_parity(env_c, c(id_r13, id_r31))
    expect_false(is.null(env_c$.idf_cache$ref_by_src_oid))

    idf_c$del("CLONE_CONST", .force = TRUE)
    expect_null(env_c$.idf_cache$ref_by_src_oid)
    check_src_ref_parity(env_c, c(id_r13, id_r31))

    # 6. Regression: del_idf_object(.ref_by = TRUE, .force = FALSE) MUST detect incoming refs in ref_by_src_oid$extra_ids
    idf_del <- read_idf(path_eplus_example(LATEST_EPLUS_VER, "1ZoneUncontrolled.idf"))
    env_del <- get_priv_env(idf_del)$idf_env()
    m_tgt <- idf_del$add(Material_NoMass = list("DEL_TGT_MAT", "Rough", 1.5))[[1L]]
    c_mid <- idf_del$add(Construction = list("DEL_MID_CONST", "DEL_TGT_MAT"))[[1L]]
    # Warm ref_by_src_oid BEFORE S_TOP is added so c_mid is absent from base grp_ids
    invisible(get_idf_ref_index(env_del, by = "src_object_id"))
    expect_true(is.na(idf_ref_grp_idx(env_del$.idf_cache$ref_by_src_oid, c_mid$id())))
    # Pure reference append: BuildingSurface:Detailed referencing DEL_MID_CONST goes into extra_ids
    idf_del$add(BuildingSurface_Detailed = list(
        "DEL_TOP_SURF", "Wall", "DEL_MID_CONST", "ZONE ONE", NULL, "Outdoors",
        NULL, "SunExposed", "WindExposed", 0.5, 4,
        0, 0, 0, 1, 0, 0, 1, 1, 0, 0, 1, 0
    ))
    expect_false(is.null(env_del$.idf_cache$ref_by_src_oid$extra_ids))
    expect_true(c_mid$id() %in% env_del$.idf_cache$ref_by_src_oid$extra_ids)
    # Deleting m_tgt with .ref_by = TRUE, .force = FALSE MUST skip c_mid (since DEL_TOP_SURF refers to it)
    idf_del$del(m_tgt$id(), .ref_by = TRUE, .force = FALSE)
    expect_false(idf_del$is_valid_id(m_tgt$id()))
    expect_true(idf_del$is_valid_id(c_mid$id()))
    expect_true(idf_del$is_valid_name("DEL_TOP_SURF"))
})
# }}}

# vim: set fdm=marker:
