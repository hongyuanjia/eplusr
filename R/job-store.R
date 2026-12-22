#' @importFrom R6 R6Class
#' @importFrom data.table data.table rbindlist set setDT
NULL

JobModelStore <- R6::R6Class(
    classname = "JobModelStore",
    cloneable = FALSE,
    public = list(
        initialize = function(
            root = NULL,
            models = NULL,
            cases = NULL,
            seed_model_id = NULL,
            cases_valid = TRUE,
            invalid_reason = NULL,
            from_manifest = FALSE,
            model_status = NULL,
            ext_deps = NULL,
            untrusted_ids = NULL
        ) {
            private$m_root <- normalizePath(
                root %||% tempfile("eplusr-job-model-store-"),
                mustWork = FALSE
            )
            private$m_model_dir <- file.path(private$m_root, "models")
            if (!dir.exists(private$m_model_dir)) {
                dir.create(
                    private$m_model_dir,
                    recursive = TRUE,
                    showWarnings = FALSE
                )
            }

            private$m_models <- job_model_store_models(models)
            private$m_cases <- job_model_store_cases(cases)
            private$m_seed_model_id <- seed_model_id
            private$m_cases_valid <- isTRUE(cases_valid)
            private$m_invalid_reason <- invalid_reason
            private$m_ext_deps <- ext_deps

            n_mod <- nrow(private$m_models)
            private$m_ext_resolved <- rep.int(FALSE, n_mod)
            private$m_snap_ext_resolved <- rep.int(FALSE, n_mod)
            private$m_has_rel_ext <- rep.int(FALSE, n_mod)
            if (n_mod) {
                private$m_next_model_id <- max(private$m_models$model_id) + 1L
                # Snapshot immutable manifest-origin identity before
                # prepare_source_models() or ensure_signatures() can mutate
                # prepared_path or populate lazy MD5 hashes.
                if (isTRUE(from_manifest)) {
                    m_ids <- as.integer(private$m_models$model_id)
                    m_paths <- as.character(private$m_models$prepared_path)
                    m_sigs <- as.character(private$m_models$signature)
                    m_sizes <- as.numeric(private$m_models$size)
                    m_mtimes <- private$m_models$mtime
                    if (!is.null(model_status)) {
                        # Reuse per-model verification evidence already computed
                        # during read_job() to avoid hashing models twice.
                        st <- unname(model_status[as.character(m_ids)])
                        st[is.na(st)] <- "tampered"
                    } else {
                        has_sig <- !is.na(m_sigs) & nzchar(m_sigs)
                        exists_f <- !is.na(m_paths) &
                            nzchar(m_paths) &
                            utils::file_test("-f", m_paths)
                        st <- rep.int("tampered", n_mod)
                        chk_sig <- which(exists_f & has_sig)
                        if (length(chk_sig)) {
                            actual <- unname(tools::md5sum(m_paths[chk_sig]))
                            st[chk_sig] <- data.table::fifelse(
                                !is.na(actual) & actual == m_sigs[chk_sig],
                                "trusted",
                                "tampered"
                            )
                            if (length(untrusted_ids)) {
                                demote <- chk_sig[
                                    st[chk_sig] == "trusted" &
                                        (m_ids[chk_sig] %in% untrusted_ids)
                                ]
                                if (length(demote)) st[demote] <- "unsigned"
                            }
                        }
                        chk_meta <- which(exists_f & !has_sig)
                        if (length(chk_meta)) {
                            info <- file.info(m_paths[chk_meta])
                            exp_sz <- m_sizes[chk_meta]
                            act_sz <- as.numeric(info$size)
                            sz_chg <- !is.na(exp_sz) &
                                (is.na(act_sz) | exp_sz != act_sz)
                            exp_mt <- m_mtimes[chk_meta]
                            act_mt <- info$mtime
                            mt_chg <- !is.na(exp_mt) &
                                (is.na(act_mt) |
                                    abs(as.numeric(difftime(
                                        act_mt,
                                        exp_mt,
                                        units = "secs"
                                    ))) >
                                        1)
                            st[chk_meta] <- data.table::fifelse(
                                sz_chg | mt_chg,
                                "tampered",
                                "unsigned"
                            )
                        }
                    }
                    private$m_manifest_origin <- data.table(
                        model_id = m_ids,
                        path = m_paths,
                        sig = m_sigs,
                        size = m_sizes,
                        mtime = m_mtimes,
                        status = st
                    )
                }
            }
        },

        add_input_model = function(
            idf,
            role = "input",
            name = NULL,
            sql = TRUE,
            dict = TRUE
        ) {
            idf <- get_init_idf(idf, sql = sql, dict = dict)
            self$add_model(
                idf,
                role = role,
                name = name,
                source_path = idf$path(),
                sql = isTRUE(attr(idf, "sql")),
                dict = isTRUE(attr(idf, "dict"))
            )
        },

        add_model = function(
            idf,
            role = "input",
            name = NULL,
            source_path = NULL,
            sql = FALSE,
            dict = FALSE
        ) {
            if (!is_idf(idf)) {
                abort("'idf' must be an Idf object.", "job_model_store")
            }

            slots <- self$reserve_models(
                names = job_model_store_scalar(name),
                role = role,
                source_paths = job_model_store_scalar(source_path),
                idf_paths = job_model_store_scalar(idf$path()),
                sql = isTRUE(sql),
                dict = isTRUE(dict)
            )
            committed <- FALSE
            dir_created <- !dir.exists(slots$model_dir[[1L]])
            if (dir_created) {
                dir.create(
                    slots$model_dir[[1L]],
                    recursive = TRUE,
                    showWarnings = FALSE
                )
            }
            on.exit(
                if (!committed && dir_created) {
                    unlink(
                        slots$model_dir[[1L]],
                        recursive = TRUE,
                        expand = FALSE
                    )
                },
                add = TRUE
            )

            ext_det <- job_model_store_detect_ext(
                idf,
                if (!is.null(idf$path())) dirname(idf$path()) else NULL
            )
            has_ext <- ext_det$has_external
            has_rel_ext <- ext_det$has_rel_external

            prepared_path <- idf$save(
                slots$prepared_path[[1L]],
                overwrite = TRUE,
                copy_external = FALSE
            )
            slots$prepared_path[[1L]] <- prepared_path
            id <- self$commit_models(
                slots,
                versions = as.character(idf$version()),
                has_external = has_ext
            )[[1L]]
            private$m_has_rel_ext[[nrow(private$m_models)]] <- has_rel_ext
            committed <- TRUE
            id
        },

        reserve_models = function(
            names,
            role = "case",
            source_paths = NULL,
            idf_paths = NULL,
            sql = TRUE,
            dict = TRUE
        ) {
            n <- length(names)
            if (!n) {
                return(list(
                    model_id = integer(),
                    role = character(),
                    name = character(),
                    source_path = character(),
                    model_dir = character(),
                    prepared_path = character(),
                    sql = logical(),
                    dict = logical()
                ))
            }

            model_ids <- seq.int(private$m_next_model_id, length.out = n)
            nms <- as.character(names)
            src <- if (is.null(source_paths)) {
                rep.int(NA_character_, n)
            } else {
                vcapply(source_paths, job_model_store_path)
            }
            ipaths <- if (is.null(idf_paths)) {
                rep.int(NA_character_, n)
            } else {
                vcapply(idf_paths, job_model_store_path)
            }

            fnames <- vcapply(seq_len(n), function(i) {
                job_model_store_filename(
                    nms[[i]],
                    src[[i]],
                    ipaths[[i]],
                    model_ids[[i]]
                )
            })
            model_dirs <- file.path(
                private$m_model_dir,
                sprintf("%04d", model_ids)
            )
            prepared_paths <- normalizePath(
                file.path(model_dirs, fnames),
                mustWork = FALSE
            )

            list(
                model_id = model_ids,
                role = rep.int(as.character(role[[1L]]), n),
                name = nms,
                source_path = src,
                model_dir = model_dirs,
                prepared_path = prepared_paths,
                sql = rep.int(isTRUE(sql), n),
                dict = rep.int(isTRUE(dict), n)
            )
        },

        commit_models = function(slots, versions, has_external = NULL) {
            n <- length(slots$model_id)
            if (!n) {
                return(integer())
            }

            ver <- if (length(versions) == 1L && n > 1L) {
                rep.int(as.character(versions), n)
            } else {
                as.character(versions)
            }
            assert_same_len(slots$model_id, ver)

            has_ext <- if (is.null(has_external)) {
                rep.int(NA, n)
            } else if (length(has_external) == 1L && n > 1L) {
                rep.int(as.logical(has_external), n)
            } else {
                as.logical(has_external)
            }
            assert_same_len(slots$model_id, has_ext)

            na_time <- as.POSIXct(
                rep.int(NA_real_, n),
                origin = "1970-01-01",
                tz = "UTC"
            )
            rows <- data.table(
                model_id = as.integer(slots$model_id),
                role = slots$role,
                name = slots$name,
                source_path = slots$source_path,
                prepared_path = slots$prepared_path,
                version = ver,
                sql = slots$sql,
                dict = slots$dict,
                has_external = has_ext,
                signature = rep.int(NA_character_, n),
                size = rep.int(NA_real_, n),
                mtime = na_time
            )

            n_prev <- nrow(private$m_models)
            private$ensure_ext_resolved()
            private$m_models <- if (n_prev) {
                rbindlist(list(private$m_models, rows), fill = TRUE)
            } else {
                rows
            }
            private$m_ext_resolved <- c(
                private$m_ext_resolved,
                rep.int(TRUE, n)
            )
            private$m_snap_ext_resolved <- c(
                private$m_snap_ext_resolved,
                !is.na(has_ext) & !has_ext
            )
            private$m_has_rel_ext <- c(private$m_has_rel_ext, rep.int(FALSE, n))
            private$m_next_model_id <- max(
                private$m_next_model_id,
                max(slots$model_id) + 1L
            )
            slots$model_id
        },

        set_seed = function(idf) {
            had_cases <- nrow(private$m_cases) > 0L
            idf_init <- get_init_idf(idf, sql = TRUE, dict = TRUE)
            src_path <- idf_init$path()
            sql_added <- isTRUE(attr(idf_init, "sql"))
            dict_added <- isTRUE(attr(idf_init, "dict"))

            priv <- get_priv_env(idf_init)
            saved_fmt <- eplusr_option("save_format")
            if (identical(saved_fmt, "asis")) {
                saved_fmt <- priv$m_log$save_format
            }

            private$m_seed_model_id <- self$add_model(
                idf_init,
                role = "seed",
                name = NULL,
                source_path = src_path,
                sql = sql_added,
                dict = dict_added
            )

            # Normalize cached seed's object_order to match the saved file on disk
            # so Seed-Delta Branch 2 has a clean all-zero baseline without re-parsing.
            job_model_store_normalize_seed_order(idf_init, saved_fmt)
            private$m_seed_cache <- idf_init
            private$m_seed_template <- NULL
            private$m_seed_template_key <- NULL

            if (had_cases) {
                self$invalidate_cases(
                    "The seed model has been replaced. Regenerate parametric models before running or saving them."
                )
            }
            invisible(private$m_seed_model_id)
        },

        seed_model_id = function() {
            private$m_seed_model_id
        },

        set_cases = function(model_ids, names = NULL) {
            model_ids <- as.integer(model_ids)
            if (!length(model_ids)) {
                private$m_cases <- job_model_store_cases()
                private$m_cases_valid <- TRUE
                private$m_invalid_reason <- NULL
                return(invisible(self))
            }

            if (any(!model_ids %in% private$m_models$model_id)) {
                abort(
                    "Unknown model id found when setting job cases.",
                    "job_model_store"
                )
            }

            if (!is.null(names)) {
                assert_character(names, any.missing = FALSE)
                assert_same_len(model_ids, names)
                names <- as.character(names)
            } else {
                names <- rep(NA_character_, length(model_ids))
            }

            private$m_cases <- data.table(
                case_index = seq_along(model_ids),
                model_id = model_ids,
                name = names,
                run_path = rep(NA_character_, length(model_ids))
            )
            private$m_cases_valid <- TRUE
            private$m_invalid_reason <- NULL
            invisible(self)
        },

        # Restore or update persisted on-disk run paths for active cases.
        set_case_run_paths = function(paths) {
            assert_character(paths)
            assert_same_len(paths, private$m_cases$model_id)
            set(private$m_cases, NULL, "run_path", as.character(paths))
            invisible(self)
        },

        # Return TRUE when this store was restored from a manifest and retains
        # origin tracking rows (O(1) FALSE for all ordinary non-manifest jobs).
        has_manifest_origin = function() {
            origin <- private$m_manifest_origin
            !is.null(origin) && nrow(origin) > 0L
        },

        # Return TRUE when any manifest-origin model is still unsigned or
        # tampered and therefore eligible for a trust transition after a fresh
        # successful simulation run.
        has_untrusted_origin = function() {
            origin <- private$m_manifest_origin
            !is.null(origin) &&
                nrow(origin) > 0L &&
                any(origin$status != "trusted")
        },

        # Establish or refresh manifest-origin trust for executed models after a
        # confirmed successful simulation run. Untrusted rows transition to
        # "trusted" in place (never deleted, so post-rerun tampering remains
        # detectable by both snapshot() and reference()). Already-trusted rows
        # are refreshed only when an in-place run replaced origin$path (e.g.,
        # output preparation updating a source-backed IDF). Ordinary non-manifest
        # jobs return immediately with zero filesystem stat or MD5 work.
        trust_models = function(model_ids) {
            origin <- private$m_manifest_origin
            if (is.null(origin) || !nrow(origin)) {
                return(invisible(self))
            }

            ids <- unique(as.integer(model_ids))
            ids <- ids[!is.na(ids)]
            if (!length(ids)) {
                return(invisible(self))
            }

            o_pos <- collapse::fmatch(ids, origin$model_id)
            o_pos <- o_pos[!is.na(o_pos)]
            if (!length(o_pos)) {
                return(invisible(self))
            }

            cases <- private$m_cases
            has_cases <- nrow(cases) > 0L
            n_o <- length(o_pos)
            m_idx <- collapse::fmatch(
                origin$model_id[o_pos],
                private$m_models$model_id
            )
            upd_o <- logical(n_o)
            target_paths <- rep.int(NA_character_, n_o)

            for (k in seq_len(n_o)) {
                op <- o_pos[[k]]
                mid <- origin$model_id[[op]]
                st <- origin$status[[op]]
                orig_p <- origin$path[[op]]
                mi <- m_idx[[k]]
                prep_p <- if (!is.na(mi)) {
                    private$m_models$prepared_path[[mi]]
                } else {
                    NA_character_
                }

                run_p <- character()
                if (has_cases) {
                    c_rows <- collapse::whichv(cases$model_id, mid)
                    if (length(c_rows)) {
                        rp <- cases$run_path[c_rows]
                        run_p <- rp[!is.na(rp) & nzchar(rp)]
                    }
                }
                replaced_origin <- length(run_p) > 0L &&
                    any(job_model_store_same_path(run_p, orig_p))

                if (!identical(st, "trusted") || replaced_origin) {
                    upd_o[[k]] <- TRUE
                    target_paths[[k]] <- if (replaced_origin) {
                        orig_p
                    } else if (
                        !is.na(prep_p) &&
                            nzchar(prep_p) &&
                            !job_model_store_is_temp_store_path(
                                prep_p,
                                private$m_root
                            )
                    ) {
                        prep_p
                    } else if (length(run_p)) {
                        run_p[[1L]]
                    } else {
                        prep_p
                    }
                }
            }

            if (!any(upd_o)) {
                return(invisible(self))
            }

            hash_cache <- new.env(hash = TRUE, parent = emptyenv())
            u_k <- which(upd_o)
            t_paths <- target_paths[u_k]
            t_ok <- !is.na(t_paths) &
                nzchar(t_paths) &
                utils::file_test("-f", t_paths)
            if (any(t_ok)) {
                ok_op <- o_pos[u_k[t_ok]]
                ok_tp <- t_paths[t_ok]
                info_o <- file.info(ok_tp)
                md5_o <- job_model_store_batch_md5(ok_tp, hash_cache)
                set(origin, ok_op, "path", ok_tp)
                set(origin, ok_op, "sig", md5_o)
                set(origin, ok_op, "size", as.numeric(info_o$size))
                set(
                    origin,
                    ok_op,
                    "mtime",
                    as.POSIXct(info_o$mtime, tz = "UTC")
                )
                set(origin, ok_op, "status", rep.int("trusted", length(ok_op)))
            }

            u_mi <- unique(m_idx[u_k][!is.na(m_idx[u_k])])
            if (length(u_mi)) {
                p_paths <- private$m_models$prepared_path[u_mi]
                p_ok <- !is.na(p_paths) &
                    nzchar(p_paths) &
                    utils::file_test("-f", p_paths)
                if (any(p_ok)) {
                    rows <- u_mi[p_ok]
                    ok_pp <- p_paths[p_ok]
                    info_p <- file.info(ok_pp)
                    set(
                        private$m_models,
                        rows,
                        "signature",
                        job_model_store_batch_md5(ok_pp, hash_cache)
                    )
                    set(private$m_models, rows, "size", as.numeric(info_p$size))
                    set(
                        private$m_models,
                        rows,
                        "mtime",
                        as.POSIXct(info_p$mtime, tz = "UTC")
                    )
                }
            }

            invisible(self)
        },

        # Re-apply get_init_idf() output settings and external dependency
        # resolution to source-backed input/seed models restored from
        # snapshot = FALSE manifests, storing prepared copies in the temporary
        # store while keeping immutable manifest identity evidence intact.
        prepare_source_models = function() {
            n_mod <- nrow(private$m_models)
            if (!n_mod) {
                return(invisible(self))
            }

            private$ensure_ext_resolved()

            roles <- private$m_models$role
            src_paths <- private$m_models$source_path
            prep_paths <- private$m_models$prepared_path

            for (r in seq_len(n_mod)) {
                if (!roles[[r]] %chin% c("input", "seed")) {
                    next
                }

                sp <- src_paths[[r]]
                pp <- prep_paths[[r]]
                if (!job_model_store_same_path(pp, sp)) {
                    next
                }
                if (!utils::file_test("-f", pp)) {
                    next
                }

                mid <- as.integer(private$m_models$model_id[[r]])
                idf_init <- with_silent(get_init_idf(
                    pp,
                    sql = TRUE,
                    dict = TRUE
                ))
                sql_mod <- isTRUE(attr(idf_init, "sql"))
                dict_mod <- isTRUE(attr(idf_init, "dict"))

                # Apply relocation mappings before saving prepared copies or
                # populating m_ext_resolved so fast-path materialization emits
                # relocated absolute dependencies and plugin search paths.
                reloc <- private$model_ext_reloc(mid)
                reloc_applied <- if (!is.null(reloc)) {
                    job_model_store_apply_ext_reloc(idf_init, reloc)
                } else {
                    FALSE
                }

                ext_det <- job_model_store_detect_ext(idf_init, dirname(pp))
                has_ext <- ext_det$has_external
                has_rel_ext <- ext_det$has_rel_external

                set(private$m_models, r, "has_external", has_ext)
                if (!sql_mod && !dict_mod && !has_ext && !reloc_applied) {
                    next
                }

                model_dir <- file.path(
                    private$m_model_dir,
                    sprintf("%04d", mid)
                )
                if (!dir.exists(model_dir)) {
                    dir.create(
                        model_dir,
                        recursive = TRUE,
                        showWarnings = FALSE
                    )
                }
                dest <- normalizePath(
                    file.path(model_dir, basename(pp)),
                    mustWork = FALSE
                )

                priv_idf <- get_priv_env(idf_init)
                saved_fmt <- eplusr_option("save_format")
                if (identical(saved_fmt, "asis")) {
                    saved_fmt <- priv_idf$m_log$save_format
                }

                new_prep <- idf_init$save(
                    dest,
                    overwrite = TRUE,
                    copy_external = FALSE
                )
                new_prep <- normalizePath(new_prep, mustWork = TRUE)

                set(private$m_models, r, "prepared_path", new_prep)
                set(private$m_models, r, "sql", sql_mod)
                set(private$m_models, r, "dict", dict_mod)
                set(private$m_models, r, "has_external", has_ext)
                set(private$m_models, r, "signature", NA_character_)
                set(private$m_models, r, "size", NA_real_)
                set(
                    private$m_models,
                    r,
                    "mtime",
                    as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC")
                )
                private$m_ext_resolved[[r]] <- TRUE
                private$m_snap_ext_resolved[[r]] <- isFALSE(has_ext) &&
                    !reloc_applied
                private$m_has_rel_ext[[r]] <- has_rel_ext

                if (
                    !is.null(private$m_seed_model_id) &&
                        identical(mid, as.integer(private$m_seed_model_id))
                ) {
                    job_model_store_normalize_seed_order(idf_init, saved_fmt)
                    private$m_seed_cache <- idf_init
                    private$m_seed_template <- NULL
                    private$m_seed_template_key <- NULL
                }
            }
            invisible(self)
        },

        invalidate_cases = function(reason) {
            private$m_cases_valid <- FALSE
            private$m_invalid_reason <- reason
            invisible(self)
        },

        assert_cases_valid = function() {
            if (!private$m_cases_valid) {
                abort(
                    private$m_invalid_reason %||%
                        "Parametric models are stale. Regenerate them before running or saving.",
                    "param_models_stale"
                )
            }
            invisible(TRUE)
        },

        cases_valid = function() {
            private$m_cases_valid
        },

        invalid_reason = function() {
            private$m_invalid_reason
        },

        has_cases = function() {
            nrow(private$m_cases) > 0L
        },

        case_count = function() {
            nrow(private$m_cases)
        },

        case_has_names = function() {
            nrow(private$m_cases) &&
                all(!is.na(private$m_cases$name) & nzchar(private$m_cases$name))
        },

        case_names = function() {
            if (!nrow(private$m_cases)) {
                return(character())
            }
            nms <- private$m_cases$name
            miss <- is.na(nms) | !nzchar(nms)
            if (any(miss)) {
                paths <- self$case_source_paths()
                paths[is.na(paths)] <- self$case_model_paths()[is.na(paths)]
                nms[miss] <- tools::file_path_sans_ext(basename(paths[miss]))
            }
            nms
        },

        load_model = function(model_id) {
            row <- private$model_row(model_id)
            idf <- read_idf(row$prepared_path)
            reloc <- private$model_ext_reloc(model_id)
            if (!is.null(reloc)) {
                job_model_store_apply_ext_reloc(idf, reloc)
            }
            idf
        },

        seed_idf = function() {
            if (is.null(private$m_seed_model_id)) {
                abort("No seed model has been stored.", "job_model_store")
            }
            want_ip <- isTRUE(eplusr_option("view_in_ip"))
            if (
                !is.null(private$m_seed_cache) &&
                    !identical(
                        isTRUE(
                            get_priv_env(private$m_seed_cache)$m_log$view_in_ip
                        ),
                        want_ip
                    )
            ) {
                private$m_seed_cache <- NULL
                private$m_seed_template <- NULL
                private$m_seed_template_key <- NULL
            }
            if (is.null(private$m_seed_cache)) {
                private$m_seed_cache <- self$load_model(private$m_seed_model_id)
            }
            private$m_seed_cache
        },

        seed_template = function(format = eplusr_option("save_format")) {
            seed <- self$seed_idf()
            priv <- get_priv_env(seed)
            resolved_fmt <- if (identical(format, "asis")) {
                priv$m_log$save_format
            } else {
                match.arg(format, c("sorted", "new_top", "new_bot"))
            }
            key <- paste(
                priv$m_log$uuid,
                resolved_fmt,
                isTRUE(eplusr_option("view_in_ip")),
                sep = "|"
            )
            if (
                !is.null(private$m_seed_template) &&
                    identical(private$m_seed_template_key, key)
            ) {
                return(private$m_seed_template)
            }
            private$m_seed_template <- idf_format_template(
                seed,
                format = format
            )
            private$m_seed_template_key <- key
            private$m_seed_template
        },

        load_seed = function() {
            self$seed_idf()$clone(deep = TRUE)
        },

        load_cases = function() {
            self$assert_cases_valid()
            if (!nrow(private$m_cases)) {
                return(NULL)
            }

            out <- lapply(private$m_cases$model_id, self$load_model)
            names(out) <- self$case_names()
            out
        },

        model_source_path = function(model_id) {
            private$model_row(model_id)$source_path
        },

        model_prepared_path = function(model_id) {
            private$model_row(model_id)$prepared_path
        },

        model_version = function(model_id) {
            numeric_version(private$model_row(model_id)$version)
        },

        model_signature = function(model_id, ensure = TRUE, hash_cache = NULL) {
            if (isTRUE(ensure)) {
                private$ensure_signatures(model_id, hash_cache = hash_cache)
            }
            private$model_row(model_id)$signature
        },

        model_has_design_day = function(model_id) {
            if (
                !is.null(private$m_seed_model_id) &&
                    identical(
                        as.integer(model_id),
                        as.integer(private$m_seed_model_id)
                    )
            ) {
                return(self$seed_idf()$is_valid_class("SizingPeriod:DesignDay"))
            }
            self$load_model(model_id)$is_valid_class("SizingPeriod:DesignDay")
        },

        case_model_ids = function() {
            private$m_cases$model_id
        },

        case_source_paths = function() {
            private$case_model_field("source_path")
        },

        case_model_paths = function() {
            private$case_model_field("prepared_path")
        },

        case_versions = function() {
            private$case_model_field("version")
        },

        case_signatures = function(ensure = TRUE, hash_cache = NULL) {
            if (!nrow(private$m_cases)) {
                return(character())
            }
            if (isTRUE(ensure)) {
                private$ensure_signatures(
                    private$m_cases$model_id,
                    hash_cache = hash_cache
                )
            }
            sig <- private$case_model_field("signature")
            names(sig) <- self$case_names()
            sig
        },

        case_run_paths = function() {
            private$m_cases$run_path
        },

        default_dir = function(seed = FALSE) {
            if (seed && !is.null(private$m_seed_model_id)) {
                path <- self$model_source_path(private$m_seed_model_id)
                if (is.na(path)) {
                    path <- self$model_prepared_path(private$m_seed_model_id)
                }
                return(dirname(path))
            }

            if (nrow(private$m_cases)) {
                paths <- self$case_source_paths()
                paths[is.na(paths)] <- self$case_model_paths()[is.na(paths)]
                return(dirname(paths[[1L]]))
            }

            if (!is.null(private$m_seed_model_id)) {
                path <- self$model_source_path(private$m_seed_model_id)
                if (is.na(path)) {
                    path <- self$model_prepared_path(private$m_seed_model_id)
                }
                return(dirname(path))
            }

            private$m_root
        },

        materialize_cases = function(
            paths,
            copy_external = FALSE,
            skip = NULL,
            protected_dests = character()
        ) {
            self$assert_cases_valid()
            assert_character(paths, any.missing = FALSE)
            assert_same_len(paths, private$m_cases$model_id)
            assert_character(protected_dests, any.missing = FALSE)

            # Normalize only parent directories with native separators so
            # pre-existing destination symlinks are detected before any write.
            paths <- run__unresolved_path(paths)
            prot_dests <- protected_dests[nzchar(protected_dests)]
            prot_keys <- if (length(prot_dests)) {
                run__path_key(prot_dests)
            } else {
                character()
            }
            n <- length(paths)
            if (is.null(skip)) {
                skip <- rep.int(FALSE, n)
            } else {
                assert_logical(skip, len = n, any.missing = FALSE)
            }
            resources <- vector("list", n)
            if (!n) {
                set(private$m_cases, NULL, "run_path", paths)
                return(list(paths = paths, resources = resources))
            }

            active_idx <- which(!skip)
            if (!length(active_idx)) {
                set(private$m_cases, NULL, "run_path", paths)
                return(list(paths = paths, resources = resources))
            }

            model_ids <- private$m_cases$model_id
            prepared_paths <- self$case_model_paths()

            # Validate active source -> destination model mappings before
            # deduplicating or writing any files on disk.
            run__assert_safe_copy(
                prepared_paths[active_idx],
                paths[active_idx],
                "input model"
            )
            if (length(prot_keys)) {
                hit_m <- run__path_key(paths[active_idx]) %chin% prot_keys
                if (any(hit_m)) {
                    abort(
                        sprintf(
                            "Input model destination %s conflicts with existing skipped-case output file(s).",
                            collapse_chr(unique(basename(paths[active_idx[
                                hit_m
                            ]])))
                        ),
                        "output_file_collision"
                    )
                }
            }

            keep <- active_idx[!duplicated(run__path_key(paths[active_idx]))]
            if (!length(keep)) {
                set(private$m_cases, NULL, "run_path", paths)
                return(list(paths = paths, resources = resources))
            }

            if (!"has_external" %in% names(private$m_models)) {
                set(private$m_models, NULL, "has_external", NA)
            }
            m_rows <- collapse::fmatch(
                model_ids[keep],
                private$m_models$model_id
            )
            has_ext_keep <- private$m_models$has_external[m_rows]

            # One-time fast fixed-string backfill for legacy reloaded stores
            if (anyNA(has_ext_keep)) {
                miss_rows <- collapse::funique(m_rows[is.na(has_ext_keep)])
                for (r in miss_rows) {
                    val_ext <- job_model_store_file_has_ext_class(private$m_models$prepared_path[[
                        r
                    ]])
                    set(private$m_models, r, "has_external", val_ext)
                }
                has_ext_keep <- private$m_models$has_external[m_rows]
            }

            no_ext <- keep[!has_ext_keep]
            yes_ext <- keep[has_ext_keep]
            yes_rows <- m_rows[has_ext_keep]
            hash_cache <- new.env(hash = TRUE, parent = emptyenv())
            if (!copy_external) {
                dirs <- unique(dirname(paths[keep]))
                miss_dirs <- dirs[!dir.exists(dirs)]
                for (d in miss_dirs) {
                    dir.create(d, recursive = TRUE, showWarnings = FALSE)
                }

                private$ensure_ext_resolved()
                ext_res_keep <- private$m_ext_resolved[m_rows]

                # Models without external dependencies or already saved with
                # resolved absolute external paths copy directly without parsing.
                fast_copy <- keep[!has_ext_keep | ext_res_keep]
                if (length(fast_copy)) {
                    job_model_store_copy_if_changed(
                        prepared_paths[fast_copy],
                        paths[fast_copy],
                        hash_cache = hash_cache
                    )
                }

                need_ext <- keep[has_ext_keep & !ext_res_keep]
                if (length(need_ext)) {
                    model_written <- new.env(hash = TRUE, parent = emptyenv())
                    need_rows <- m_rows[has_ext_keep & !ext_res_keep]
                    for (idx_y in seq_along(need_ext)) {
                        i <- need_ext[[idx_y]]
                        r_mod <- need_rows[[idx_y]]
                        mid <- model_ids[[i]]
                        mid_key <- as.character(mid)
                        prep_path <- prepared_paths[[i]]
                        dest_path <- paths[[i]]
                        new_dir <- normalizePath(
                            dirname(dest_path),
                            mustWork = FALSE
                        )

                        has_reloc <- !is.null(private$model_ext_reloc(mid))
                        if (
                            isFALSE(private$m_models$has_external[[r_mod]]) ||
                                (!has_reloc &&
                                    (isTRUE(private$m_ext_resolved[[r_mod]]) ||
                                        job_model_store_same_path(
                                            dirname(prep_path),
                                            dirname(dest_path)
                                        )))
                        ) {
                            job_model_store_copy_if_changed(
                                prep_path,
                                dest_path,
                                hash_cache = hash_cache
                            )
                            next
                        }

                        # Reuse rewritten IDF across weather cases sharing the same model_id.
                        mw <- model_written[[mid_key]]
                        if (!is.null(mw) && !any(mw$dep_dirs == new_dir)) {
                            job_model_store_copy_if_changed(
                                mw$written_path,
                                dest_path,
                                hash_cache = hash_cache
                            )
                            next
                        }

                        res <- private$rewrite_external_idf(
                            r_mod,
                            prep_path,
                            dest_path,
                            copy_external = FALSE,
                            hash_cache = hash_cache
                        )
                        if (
                            isTRUE(res$rewritten) &&
                                !is.null(res$dep_dirs) &&
                                !any(res$dep_dirs == new_dir)
                        ) {
                            model_written[[mid_key]] <- list(
                                written_path = dest_path,
                                dep_dirs = res$dep_dirs
                            )
                        }
                    }
                }
            } else {
                # Validate original resource source -> destination pairs across
                # active cases, existing on-disk skipped siblings sharing a
                # directory, and protected destinations before writing or
                # copying any case, collecting only lightweight dependency paths
                # so parsed Idf objects are never retained in memory.
                if (length(yes_ext)) {
                    all_dir_keys <- run__path_key(dirname(paths))
                    dup_dir_keys <- if (n > 1L && anyDuplicated(all_dir_keys)) {
                        unique(all_dir_keys[duplicated(all_dir_keys)])
                    } else {
                        character()
                    }
                    prot_dir_keys <- if (length(prot_dests)) {
                        unique(run__path_key(dirname(prot_dests)))
                    } else {
                        character()
                    }
                    check_dir_keys <- unique(c(dup_dir_keys, prot_dir_keys))
                    if (length(check_dir_keys)) {
                        yes_dir_keys <- run__path_key(dirname(paths[yes_ext]))
                        shared_yes_pos <- which(
                            yes_dir_keys %chin% check_dir_keys
                        )
                        if (length(shared_yes_pos)) {
                            shared_dirs <- unique(yes_dir_keys[shared_yes_pos])
                            keep_dir_keys <- run__path_key(dirname(paths[keep]))
                            shared_keep <- keep[
                                keep_dir_keys %chin% shared_dirs
                            ]
                            skip_idx <- which(skip)
                            shared_skip <- if (length(skip_idx)) {
                                skip_idx[
                                    all_dir_keys[skip_idx] %chin% shared_dirs
                                ]
                            } else {
                                integer()
                            }

                            # Backfill has_external for skipped siblings sharing shared_dirs
                            shared_skip_yes <- integer()
                            shared_skip_yes_rows <- integer()
                            if (length(shared_skip)) {
                                s_rows <- collapse::fmatch(
                                    model_ids[shared_skip],
                                    private$m_models$model_id
                                )
                                s_has_ext <- private$m_models$has_external[
                                    s_rows
                                ]
                                if (anyNA(s_has_ext)) {
                                    miss_s <- collapse::funique(s_rows[is.na(
                                        s_has_ext
                                    )])
                                    for (r in miss_s) {
                                        val_ext <- job_model_store_file_has_ext_class(
                                            private$m_models$prepared_path[[r]]
                                        )
                                        set(
                                            private$m_models,
                                            r,
                                            "has_external",
                                            val_ext
                                        )
                                    }
                                    s_has_ext <- private$m_models$has_external[
                                        s_rows
                                    ]
                                }
                                shared_skip_yes <- shared_skip[s_has_ext]
                                shared_skip_yes_rows <- s_rows[s_has_ext]
                            }

                            check_cases <- c(
                                yes_ext[shared_yes_pos],
                                shared_skip_yes
                            )
                            check_rows <- c(
                                yes_rows[shared_yes_pos],
                                shared_skip_yes_rows
                            )
                            check_is_skip <- c(
                                rep.int(FALSE, length(shared_yes_pos)),
                                rep.int(TRUE, length(shared_skip_yes))
                            )

                            src_chunks <- vector(
                                "list",
                                length(check_cases) + 2L
                            )
                            dst_chunks <- vector(
                                "list",
                                length(check_cases) + 2L
                            )
                            src_chunks[[1L]] <- prepared_paths[shared_keep]
                            dst_chunks[[1L]] <- paths[shared_keep]
                            if (length(shared_skip)) {
                                ex_skip_m <- file.exists(paths[shared_skip])
                                if (any(ex_skip_m)) {
                                    s_ex_idx <- shared_skip[ex_skip_m]
                                    src_chunks[[2L]] <- paths[s_ex_idx]
                                    dst_chunks[[2L]] <- paths[s_ex_idx]
                                }
                            }
                            dep_cache <- new.env(
                                hash = TRUE,
                                parent = emptyenv()
                            )
                            for (k in seq_along(check_cases)) {
                                i <- check_cases[[k]]
                                r_mod <- check_rows[[k]]
                                is_sk <- check_is_skip[[k]]
                                mid <- model_ids[[i]]
                                prep_path <- prepared_paths[[i]]
                                new_dir <- dirname(paths[[i]])

                                lines <- read_lines(
                                    prep_path,
                                    trim = FALSE
                                )$string
                                ext_info <- job_model_store_extract_ext_blocks(
                                    lines
                                )
                                if (ext_info$ok && !length(ext_info$starts)) {
                                    set(
                                        private$m_models,
                                        r_mod,
                                        "has_external",
                                        FALSE
                                    )
                                    next
                                }
                                bkey <- if (ext_info$ok) {
                                    paste(ext_info$blocks, collapse = "\n\n")
                                } else {
                                    NULL
                                }
                                cached <- if (!is.null(bkey)) {
                                    job_model_store_block_cache_get(
                                        dep_cache,
                                        bkey
                                    )
                                } else {
                                    NULL
                                }
                                if (!is.null(cached)) {
                                    if (isTRUE(cached$empty)) {
                                        if (!is_sk) {
                                            set(
                                                private$m_models,
                                                r_mod,
                                                "has_external",
                                                FALSE
                                            )
                                        }
                                        next
                                    }
                                    dep_src <- cached$dep_src
                                    cand_paths <- cached$dep_src
                                } else {
                                    idf <- self$load_model(mid)
                                    priv_idf <- get_priv_env(idf)
                                    val <- get_idf_external_deps(
                                        priv_idf$idd_env(),
                                        priv_idf$idf_env(),
                                        dirname(prep_path)
                                    )
                                    if (
                                        !is_sk &&
                                            job_model_store_is_temp_store_path(
                                                prep_path,
                                                private$m_root
                                            )
                                    ) {
                                        fb_paths <- private$model_fallback_paths(
                                            mid
                                        )
                                        if (
                                            length(fb_paths) &&
                                                (!nrow(val) ||
                                                    !all(val$exist) ||
                                                    (!any(
                                                        val$class_name ==
                                                            "PythonPlugin:Instance" &
                                                            val$exist
                                                    ) &&
                                                        idf$is_valid_class(
                                                            "PythonPlugin:Instance"
                                                        )))
                                        ) {
                                            for (fbp in fb_paths) {
                                                val_fb <- get_idf_external_deps(
                                                    priv_idf$idd_env(),
                                                    priv_idf$idf_env(),
                                                    dirname(fbp)
                                                )
                                                if (
                                                    nrow(val_fb) > nrow(val) ||
                                                        sum(val_fb$exist) >
                                                            sum(val$exist)
                                                ) {
                                                    val <- val_fb
                                                }
                                            }
                                        }
                                    }
                                    if (!is_sk && !nrow(val)) {
                                        set(
                                            private$m_models,
                                            r_mod,
                                            "has_external",
                                            FALSE
                                        )
                                        if (!is.null(bkey)) {
                                            job_model_store_block_cache_set(
                                                dep_cache,
                                                bkey,
                                                list(empty = TRUE)
                                            )
                                        }
                                        next
                                    }
                                    if (is_sk) {
                                        # Protect existing destinations matching
                                        # any skipped dependency basename even
                                        # when its original source was moved or
                                        # deleted.
                                        cand_paths <- c(
                                            if (nrow(val)) val$path,
                                            unlist(
                                                attr(val, "extra"),
                                                use.names = FALSE
                                            )
                                        )
                                        if (
                                            dir.exists(new_dir) &&
                                                (!nrow(val) ||
                                                    !all(val$exist) ||
                                                    idf$is_valid_class(
                                                        "PythonPlugin:Instance"
                                                    ))
                                        ) {
                                            val_dir <- get_idf_external_deps(
                                                priv_idf$idd_env(),
                                                priv_idf$idf_env(),
                                                new_dir
                                            )
                                            if (nrow(val_dir)) {
                                                cand_paths <- c(
                                                    cand_paths,
                                                    val_dir$path,
                                                    unlist(
                                                        attr(val_dir, "extra"),
                                                        use.names = FALSE
                                                    )
                                                )
                                            }
                                        }
                                        cand_paths <- unique(cand_paths[
                                            !is.na(cand_paths) &
                                                nzchar(cand_paths)
                                        ])
                                        dep_src <- character()
                                    } else {
                                        dep_src <- unique(c(
                                            val$path[val$exist],
                                            unlist(
                                                attr(val, "extra"),
                                                use.names = FALSE
                                            )
                                        ))
                                        dep_src <- dep_src[
                                            !is.na(dep_src) &
                                                nzchar(dep_src) &
                                                file.exists(dep_src)
                                        ]
                                        cand_paths <- dep_src
                                        if (
                                            !is.null(bkey) &&
                                                all(val$exist) &&
                                                !any(
                                                    tolower(tools::file_ext(
                                                        val$path
                                                    )) ==
                                                        "fmu"
                                                ) &&
                                                all(job_model_store_is_abs_path(
                                                    val$value_chr
                                                ))
                                        ) {
                                            job_model_store_block_cache_set(
                                                dep_cache,
                                                bkey,
                                                list(
                                                    empty = FALSE,
                                                    dep_src = dep_src
                                                )
                                            )
                                        }
                                    }
                                }
                                if (is_sk) {
                                    if (length(cand_paths)) {
                                        dep_dst <- unique(file.path(
                                            new_dir,
                                            basename(cand_paths)
                                        ))
                                        dep_dst <- dep_dst[file.exists(dep_dst)]
                                        if (length(dep_dst)) {
                                            src_chunks[[k + 2L]] <- dep_dst
                                            dst_chunks[[k + 2L]] <- dep_dst
                                        }
                                    }
                                } else if (length(dep_src)) {
                                    dep_dst <- file.path(
                                        new_dir,
                                        basename(dep_src)
                                    )
                                    if (length(prot_keys)) {
                                        hit_p <- run__path_key(dep_dst) %chin%
                                            prot_keys
                                        if (any(hit_p)) {
                                            abort(
                                                sprintf(
                                                    "External resource destination %s conflicts with existing skipped-case output file(s).",
                                                    collapse_chr(unique(basename(
                                                        dep_dst[hit_p]
                                                    )))
                                                ),
                                                "output_file_collision"
                                            )
                                        }
                                    }
                                    src_chunks[[k + 2L]] <- dep_src
                                    dst_chunks[[k + 2L]] <- dep_dst
                                }
                            }
                            all_src <- unlist(src_chunks, use.names = FALSE)
                            all_dst <- unlist(dst_chunks, use.names = FALSE)
                            if (length(all_src)) {
                                run__assert_safe_copy(
                                    all_src,
                                    all_dst,
                                    "input or resource"
                                )
                            }
                        }
                    }
                }

                dirs <- unique(dirname(paths[keep]))
                miss_dirs <- dirs[!dir.exists(dirs)]
                for (d in miss_dirs) {
                    dir.create(d, recursive = TRUE, showWarnings = FALSE)
                }

                if (length(no_ext)) {
                    job_model_store_copy_if_changed(
                        prepared_paths[no_ext],
                        paths[no_ext],
                        hash_cache = hash_cache
                    )
                }
                if (length(yes_ext)) {
                    block_cache <- new.env(hash = TRUE, parent = emptyenv())
                    model_written <- new.env(hash = TRUE, parent = emptyenv())

                    for (idx_y in seq_along(yes_ext)) {
                        i <- yes_ext[[idx_y]]
                        r_mod <- yes_rows[[idx_y]]
                        mid <- model_ids[[i]]
                        mid_key <- as.character(mid)
                        prep_path <- prepared_paths[[i]]
                        dest_path <- paths[[i]]
                        new_dir <- normalizePath(
                            dirname(dest_path),
                            mustWork = FALSE
                        )

                        # Re-check in case an earlier case with the same model_id cleared it
                        if (isFALSE(private$m_models$has_external[[r_mod]])) {
                            job_model_store_copy_if_changed(
                                prep_path,
                                dest_path,
                                hash_cache = hash_cache
                            )
                            next
                        }

                        mw <- model_written[[mid_key]]
                        if (!is.null(mw) && !any(mw$dep_dirs == new_dir)) {
                            if (length(mw$to_copy)) {
                                job_model_store_copy_ext_files(
                                    mw$to_copy,
                                    new_dir
                                )
                            }
                            job_model_store_copy_if_changed(
                                mw$written_path,
                                dest_path,
                                hash_cache = hash_cache
                            )
                            resources[
                                i
                            ] <- list(job_model_store_copied_resources(
                                new_dir,
                                mw$to_copy
                            ))
                            next
                        }

                        has_reloc <- !is.null(private$model_ext_reloc(mid))
                        bkey <- NULL
                        ext_info <- NULL
                        if (!has_reloc) {
                            lines <- read_lines(prep_path, trim = FALSE)$string
                            ext_info <- job_model_store_extract_ext_blocks(
                                lines
                            )

                            if (ext_info$ok && !length(ext_info$starts)) {
                                set(
                                    private$m_models,
                                    r_mod,
                                    "has_external",
                                    FALSE
                                )
                                job_model_store_copy_if_changed(
                                    prep_path,
                                    dest_path,
                                    hash_cache = hash_cache
                                )
                                next
                            }

                            bkey <- if (ext_info$ok) {
                                paste(ext_info$blocks, collapse = "\n\n")
                            } else {
                                NULL
                            }
                        }

                        if (!is.null(bkey)) {
                            entry <- job_model_store_block_cache_get(
                                block_cache,
                                bkey
                            )

                            if (!is.null(entry)) {
                                if (isTRUE(entry$empty)) {
                                    set(
                                        private$m_models,
                                        r_mod,
                                        "has_external",
                                        FALSE
                                    )
                                    job_model_store_copy_if_changed(
                                        prep_path,
                                        dest_path,
                                        hash_cache = hash_cache
                                    )
                                    next
                                }
                                if (
                                    !is.null(entry$new_blocks) &&
                                        !any(entry$dep_dirs == new_dir) &&
                                        length(ext_info$starts) ==
                                            length(entry$new_blocks)
                                ) {
                                    job_model_store_copy_ext_files(
                                        entry$to_copy,
                                        new_dir
                                    )
                                    patched <- job_model_store_replace_blocks(
                                        lines,
                                        ext_info$starts,
                                        ext_info$ends,
                                        entry$new_blocks
                                    )
                                    job_model_store_write_if_changed(
                                        dest_path,
                                        function(target) {
                                            write_lines(patched, target)
                                        },
                                        hash_cache = hash_cache
                                    )
                                    resources[
                                        i
                                    ] <- list(job_model_store_copied_resources(
                                        new_dir,
                                        entry$to_copy
                                    ))
                                    if (is.null(model_written[[mid_key]])) {
                                        model_written[[mid_key]] <- list(
                                            written_path = dest_path,
                                            dep_dirs = entry$dep_dirs,
                                            to_copy = entry$to_copy
                                        )
                                    }
                                    next
                                }
                            }
                        }

                        idf <- self$load_model(mid)
                        priv_idf <- get_priv_env(idf)
                        val <- get_idf_external_deps(
                            priv_idf$idd_env(),
                            priv_idf$idf_env(),
                            dirname(prep_path)
                        )
                        old_path <- prep_path
                        if (
                            job_model_store_is_temp_store_path(
                                prep_path,
                                private$m_root
                            )
                        ) {
                            fb_paths <- private$model_fallback_paths(mid)
                            if (
                                length(fb_paths) &&
                                    (!nrow(val) ||
                                        !all(val$exist) ||
                                        (!any(
                                            val$class_name ==
                                                "PythonPlugin:Instance" &
                                                val$exist
                                        ) &&
                                            idf$is_valid_class(
                                                "PythonPlugin:Instance"
                                            )))
                            ) {
                                for (fbp in fb_paths) {
                                    val_fb <- get_idf_external_deps(
                                        priv_idf$idd_env(),
                                        priv_idf$idf_env(),
                                        dirname(fbp)
                                    )
                                    if (
                                        nrow(val_fb) > nrow(val) ||
                                            sum(val_fb$exist) > sum(val$exist)
                                    ) {
                                        val <- val_fb
                                        old_path <- fbp
                                    }
                                }
                            }
                        }
                        if (job_model_store_same_path(old_path, prep_path)) {
                            job_model_store_write_if_changed(
                                dest_path,
                                function(target) {
                                    idf$save(
                                        target,
                                        overwrite = TRUE,
                                        copy_external = TRUE
                                    )
                                },
                                hash_cache = hash_cache
                            )
                            deps <- idf$external_deps()
                        } else {
                            fmt <- eplusr_option("save_format")
                            if (identical(fmt, "asis")) {
                                fmt <- priv_idf$m_log$save_format
                            }
                            job_model_store_write_if_changed(
                                dest_path,
                                function(target) {
                                    save_idf(
                                        priv_idf$idd_env(),
                                        priv_idf$idf_env(),
                                        priv_idf$m_log$order,
                                        path = target,
                                        in_ip = priv_idf$m_log$view_in_ip,
                                        format = fmt,
                                        overwrite = TRUE,
                                        copy_external = TRUE,
                                        oldpath = old_path
                                    )
                                },
                                hash_cache = hash_cache
                            )
                            val_after <- get_idf_external_deps(
                                priv_idf$idd_env(),
                                priv_idf$idf_env(),
                                new_dir
                            )
                            deps <- if (nrow(val_after)) {
                                unique(val_after$path[val_after$exist])
                            } else {
                                NULL
                            }
                        }
                        # Keep one resource entry per case; assigning NULL with [[ would delete it.
                        resources[i] <- list(if (length(deps)) deps else NULL)

                        if (!is.null(bkey)) {
                            if (!nrow(val)) {
                                set(
                                    private$m_models,
                                    r_mod,
                                    "has_external",
                                    FALSE
                                )
                                job_model_store_block_cache_set(
                                    block_cache,
                                    bkey,
                                    list(empty = TRUE)
                                )
                            } else if (
                                all(val$exist) &&
                                    !any(
                                        tolower(tools::file_ext(val$path)) ==
                                            "fmu"
                                    ) &&
                                    all(job_model_store_is_abs_path(
                                        val$value_chr
                                    )) &&
                                    !anyDuplicated(tolower(basename(unique(
                                        val$path
                                    ))))
                            ) {
                                dep_dirs <- unique(normalizePath(
                                    dirname(val$path),
                                    mustWork = FALSE
                                ))
                                to_copy <- unique(val$path)
                                if (!any(dep_dirs == new_dir)) {
                                    saved_lines <- read_lines(
                                        dest_path,
                                        trim = FALSE
                                    )$string
                                    saved_ext <- job_model_store_extract_ext_blocks(
                                        saved_lines
                                    )
                                    if (
                                        saved_ext$ok &&
                                            length(saved_ext$starts) ==
                                                length(ext_info$starts)
                                    ) {
                                        new_blocks <- lapply(
                                            seq_along(saved_ext$starts),
                                            function(k) {
                                                saved_lines[
                                                    saved_ext$starts[[
                                                        k
                                                    ]]:saved_ext$ends[[k]]
                                                ]
                                            }
                                        )
                                        job_model_store_block_cache_set(
                                            block_cache,
                                            bkey,
                                            list(
                                                empty = FALSE,
                                                dep_dirs = dep_dirs,
                                                to_copy = to_copy,
                                                new_blocks = new_blocks
                                            )
                                        )
                                        model_written[[mid_key]] <- list(
                                            written_path = dest_path,
                                            dep_dirs = dep_dirs,
                                            to_copy = to_copy
                                        )
                                    }
                                }
                            }
                        }
                    }
                }
            }

            ex_act <- active_idx[file.exists(paths[active_idx])]
            if (length(ex_act)) {
                paths[ex_act] <- normalizePath(paths[ex_act], mustWork = FALSE)
            }
            set(private$m_cases, NULL, "run_path", paths)
            list(paths = paths, resources = resources)
        },

        snapshot = function(
            dir,
            overwrite = FALSE,
            hash = TRUE,
            model_ids = NULL,
            collect_external_deps = FALSE,
            hash_cache = NULL
        ) {
            assert_flag(hash)
            if (is.null(hash_cache)) {
                hash_cache <- new.env(hash = TRUE, parent = emptyenv())
            }
            private$assert_no_tampered_models(
                model_ids = model_ids,
                hash_cache = hash_cache
            )

            dir <- normalizePath(dir, mustWork = FALSE)
            if (
                dir.exists(dir) &&
                    length(list.files(dir, all.files = TRUE, no.. = TRUE)) &&
                    !overwrite
            ) {
                abort(
                    sprintf(
                        "Job model snapshot directory already exists: %s",
                        surround(dir)
                    ),
                    "job_json_file_exists"
                )
            }
            if (
                !dir.exists(dir) &&
                    !dir.create(dir, recursive = TRUE, showWarnings = FALSE)
            ) {
                abort(
                    sprintf(
                        "Failed to create job model snapshot directory: %s",
                        surround(dir)
                    ),
                    "job_json_dir"
                )
            }

            models <- data.table::copy(private$m_models)
            n_mod <- nrow(models)
            dests <- NULL
            srcs <- NULL
            rewritten <- logical(n_mod)
            if (n_mod) {
                private$ensure_ext_resolved()
                srcs <- models$prepared_path
                dest_dirs <- file.path(
                    dir,
                    "models",
                    sprintf("%04d", models$model_id)
                )
                u_dirs <- unique(dest_dirs)
                miss_dirs <- u_dirs[!dir.exists(u_dirs)]
                for (d in miss_dirs) {
                    dir.create(d, recursive = TRUE, showWarnings = FALSE)
                }
                dests <- normalizePath(
                    file.path(dest_dirs, basename(srcs)),
                    mustWork = FALSE
                )

                same <- job_model_store_same_path(srcs, dests)
                has_ext <- if ("has_external" %in% names(models)) {
                    models$has_external
                } else {
                    rep.int(NA, n_mod)
                }
                has_reloc <- vlapply(models$model_id, function(mid) {
                    !is.null(private$model_ext_reloc(mid))
                })
                # Self-contained snapshots require a separate cache from no-copy
                # materialization so local Python plugins, original relative
                # deps, and relocated absolute paths are never skipped.
                is_fast <- !has_reloc &
                    ((!is.na(has_ext) & !has_ext) | private$m_snap_ext_resolved)

                fast_idx <- which(!same & is_fast)
                if (length(fast_idx)) {
                    file_copy(srcs[fast_idx], dests[fast_idx])
                    # Propagate any already-verified source MD5 to verbatim copies
                    # and clear any stale hash at overwritten destinations.
                    for (fi in fast_idx) {
                        src_key <- job_model_store_norm_path(srcs[[fi]])
                        dest_key <- job_model_store_norm_path(dests[[fi]])
                        if (
                            exists(
                                src_key,
                                envir = hash_cache,
                                inherits = FALSE
                            )
                        ) {
                            hash_cache[[dest_key]] <- hash_cache[[src_key]]
                        } else {
                            job_model_store_invalidate_md5(
                                dests[[fi]],
                                hash_cache
                            )
                        }
                    }
                }

                # For models with relative external dependencies, local Python
                # plugins, or relocated absolute paths, resolve and copy
                # dependencies alongside the snapshotted IDF so the snapshot is
                # self-contained.
                check_idx <- which((!same & !is_fast) | has_reloc)
                for (i in check_idx) {
                    src <- srcs[[i]]
                    dest <- dests[[i]]
                    if (
                        !has_reloc[[i]] &&
                            is.na(has_ext[[i]]) &&
                            !job_model_store_file_has_ext_class(src)
                    ) {
                        set(private$m_models, i, "has_external", FALSE)
                        set(models, i, "has_external", FALSE)
                        private$m_ext_resolved[[i]] <- TRUE
                        private$m_snap_ext_resolved[[i]] <- TRUE
                        if (!same[[i]]) {
                            file_copy(src, dest)
                            src_key <- job_model_store_norm_path(src)
                            if (
                                exists(
                                    src_key,
                                    envir = hash_cache,
                                    inherits = FALSE
                                )
                            ) {
                                hash_cache[[job_model_store_norm_path(
                                    dest
                                )]] <- hash_cache[[src_key]]
                            } else {
                                job_model_store_invalidate_md5(dest, hash_cache)
                            }
                        }
                        next
                    }

                    res <- private$rewrite_external_idf(
                        i,
                        src,
                        dest,
                        copy_external = TRUE
                    )
                    if (isFALSE(res$has_external)) {
                        set(models, i, "has_external", FALSE)
                    }
                    if (isTRUE(res$rewritten)) {
                        rewritten[[i]] <- TRUE
                        # Invalidate cached MD5 whenever a model IDF is rewritten
                        # (including in-place overwrites where src == dest).
                        job_model_store_invalidate_md5(dest, hash_cache)
                    } else if (!same[[i]]) {
                        src_key <- job_model_store_norm_path(src)
                        if (
                            exists(
                                src_key,
                                envir = hash_cache,
                                inherits = FALSE
                            )
                        ) {
                            hash_cache[[job_model_store_norm_path(
                                dest
                            )]] <- hash_cache[[src_key]]
                        } else {
                            job_model_store_invalidate_md5(dest, hash_cache)
                        }
                    }
                }
            }

            out <- private$finalize_export(
                models,
                data.table::copy(private$m_cases),
                dests,
                hash = hash,
                hash_cache = hash_cache,
                collect_external_deps = collect_external_deps
            )
            # Propagate verbatim-copy MD5s back to their prepared_path keys so
            # subsequent group/parametric log signature collection reuses them.
            if (isTRUE(hash) && n_mod) {
                verbatim <- which(!rewritten)
                if (length(verbatim)) {
                    sigs <- out$models$signature
                    for (vi in verbatim) {
                        sig_v <- sigs[[vi]]
                        if (!is.na(sig_v) && nzchar(sig_v)) {
                            hash_cache[[job_model_store_norm_path(srcs[[
                                vi
                            ]])]] <- sig_v
                        }
                    }
                }
            }
            out
        },

        # Resolve persistent on-disk file references for active models without
        # copying prepared models into a snapshot directory.
        reference = function(
            hash = TRUE,
            model_ids = NULL,
            result_runs = NULL,
            collect_external_deps = FALSE,
            hash_cache = NULL
        ) {
            assert_flag(hash)
            cases <- data.table::copy(private$m_cases)

            # Subset active models before copying so superseded models are never duplicated.
            keep_ids <- unique(c(
                private$m_seed_model_id,
                cases$model_id,
                if (!is.null(model_ids)) as.integer(model_ids)
            ))
            keep_ids <- keep_ids[!is.na(keep_ids)]
            models <- if (length(keep_ids) && nrow(private$m_models)) {
                keep_rows <- which(private$m_models$model_id %in% keep_ids)
                setDT(collapse::ss(private$m_models, keep_rows, check = FALSE))
            } else {
                data.table::copy(private$m_models)
            }

            if (is.null(hash_cache)) {
                hash_cache <- new.env(hash = TRUE, parent = emptyenv())
            }
            n_mod <- nrow(models)
            dests <- NULL
            if (n_mod) {
                dests <- rep.int(NA_character_, n_mod)

                # Vectorized manifest-identity lookup for all exported models.
                origin <- private$m_manifest_origin
                manifest_idx <- if (!is.null(origin) && nrow(origin)) {
                    collapse::fmatch(models$model_id, origin$model_id)
                } else {
                    rep.int(NA_integer_, n_mod)
                }

                # Group result-associated run IDF paths by model row index so every
                # materialized case paired with saved results is validated.
                req_by_pos <- vector("list", n_mod)
                if (!is.null(result_runs) && nrow(result_runs)) {
                    pos_r <- collapse::fmatch(
                        result_runs$model_id,
                        models$model_id
                    )
                    ok_r <- !is.na(pos_r)
                    if (any(ok_r)) {
                        g_r <- collapse::GRP(
                            pos_r[ok_r],
                            sort = FALSE,
                            return.groups = TRUE
                        )
                        req_by_pos[g_r$groups[[1L]]] <- collapse::gsplit(
                            result_runs$path[ok_r],
                            g_r
                        )
                    }
                }

                # Group materialized run paths by model row index once for O(1) lookup.
                run_by_pos <- vector("list", n_mod)
                if (nrow(cases)) {
                    valid_rp <- !is.na(cases$run_path) & nzchar(cases$run_path)
                    if (any(valid_rp)) {
                        pos <- collapse::fmatch(
                            cases$model_id[valid_rp],
                            models$model_id
                        )
                        ok_pos <- !is.na(pos)
                        if (any(ok_pos)) {
                            pos_ok <- pos[ok_pos]
                            rp_ok <- cases$run_path[valid_rp][ok_pos]
                            g <- collapse::GRP(
                                pos_ok,
                                sort = FALSE,
                                return.groups = TRUE
                            )
                            run_by_pos[g$groups[[1L]]] <- collapse::gsplit(
                                rp_ok,
                                g
                            )
                        }
                    }
                }

                # Precedence: validate all result-associated run paths first (never
                # falling back to source_path on conflict), then unrun run_path, then
                # source_path for input/seed models. Prefer portable relative
                # source_path over absolute-dep run_path when both are verified.
                for (i in seq_len(n_mod)) {
                    idx_m <- manifest_idx[[i]]
                    from_manifest <- !is.na(idx_m)
                    if (
                        from_manifest &&
                            !identical(origin$status[[idx_m]], "trusted")
                    ) {
                        next
                    }

                    mid <- models$model_id[[i]]
                    role <- models$role[[i]]
                    prep_path <- models$prepared_path[[i]]
                    sp_i <- models$source_path[[i]]
                    has_ext <- if ("has_external" %in% names(models)) {
                        models$has_external[[i]]
                    } else {
                        NA
                    }
                    prep_reloc <- private$model_ext_reloc(mid)
                    prep_fb_dir <- if (
                        job_model_store_is_temp_store_path(
                            prep_path,
                            private$m_root
                        )
                    ) {
                        fbp <- private$model_fallback_paths(mid)
                        if (length(fbp)) dirname(fbp) else NULL
                    } else {
                        NULL
                    }

                    orig_manifest_path <- if (from_manifest) {
                        origin$path[[idx_m]]
                    } else {
                        NA_character_
                    }
                    orig_manifest_sig <- if (from_manifest) {
                        origin$sig[[idx_m]]
                    } else {
                        NA_character_
                    }
                    prep_sig <- if (from_manifest) {
                        if (
                            job_model_store_same_path(
                                prep_path,
                                orig_manifest_path
                            )
                        ) {
                            orig_manifest_sig
                        } else {
                            NA_character_
                        }
                    } else {
                        models$signature[[i]]
                    }

                    check_cand <- function(cand, is_source) {
                        if (
                            is.na(cand) ||
                                !nzchar(cand) ||
                                !utils::file_test("-f", cand)
                        ) {
                            return(FALSE)
                        }
                        if (
                            job_model_store_is_temp_store_path(
                                cand,
                                private$m_root
                            )
                        ) {
                            return(FALSE)
                        }
                        if (
                            from_manifest &&
                                job_model_store_same_path(
                                    cand,
                                    orig_manifest_path
                                )
                        ) {
                            if (
                                !identical(
                                    job_model_store_cached_md5(
                                        cand,
                                        hash_cache
                                    ),
                                    orig_manifest_sig
                                )
                            ) {
                                return(FALSE)
                            }
                        }
                        job_model_store_candidate_matches(
                            cand,
                            prep_path,
                            is_source = is_source,
                            has_external = has_ext,
                            stored_sig = prep_sig,
                            hash_cache = hash_cache,
                            prep_reloc = prep_reloc,
                            prep_fallback_dir = prep_fb_dir
                        )
                    }

                    chosen <- NA_character_
                    req_rp <- req_by_pos[[i]]
                    if (length(req_rp)) {
                        req_rp <- unique(req_rp)
                        req_ok <- TRUE
                        for (cand in req_rp) {
                            if (!check_cand(cand, is_source = FALSE)) {
                                req_ok <- FALSE
                                break
                            }
                            if (is.na(chosen)) chosen <- cand
                        }
                        if (!req_ok) next
                    }

                    if (is.na(chosen)) {
                        rp <- run_by_pos[[i]]
                        if (length(rp)) {
                            rp <- unique(rp)
                            for (cand in rp) {
                                if (check_cand(cand, is_source = FALSE)) {
                                    chosen <- cand
                                    break
                                }
                            }
                        }
                    }

                    if (role %chin% c("input", "seed")) {
                        if (is.na(chosen)) {
                            if (check_cand(sp_i, is_source = TRUE)) {
                                chosen <- sp_i
                            }
                        } else if (
                            !isFALSE(has_ext) &&
                                !is.na(sp_i) &&
                                nzchar(sp_i) &&
                                !job_model_store_same_path(chosen, sp_i) &&
                                check_cand(sp_i, is_source = TRUE) &&
                                job_model_store_prefer_source_for_ext(
                                    chosen,
                                    sp_i
                                )
                        ) {
                            chosen <- sp_i
                        }
                    }

                    dests[[i]] <- chosen
                }

                missing_idx <- collapse::whichNA(dests)
                if (length(missing_idx)) {
                    labels <- models$name[missing_idx]
                    no_nm <- is.na(labels) | !nzchar(labels)
                    if (any(no_nm)) {
                        labels[no_nm] <- sprintf(
                            "model #%d (%s)",
                            models$model_id[missing_idx[no_nm]],
                            models$role[missing_idx[no_nm]]
                        )
                    }
                    abort(
                        paste0(
                            "Cannot save job with `snapshot = FALSE` because ",
                            length(missing_idx),
                            " model(s) have no trustworthy persistent on-disk ",
                            "file matching the stored model: ",
                            collapse_chr(labels),
                            ".\n",
                            "Run or save the job models to disk first, or use `snapshot = TRUE`."
                        ),
                        "job_json_snapshot_required"
                    )
                }
            }

            private$finalize_export(
                models,
                cases,
                dests,
                hash = hash,
                hash_cache = hash_cache,
                collect_external_deps = collect_external_deps
            )
        },

        first_prepared_path = function() {
            if (nrow(private$m_cases)) {
                return(self$case_model_paths()[[1L]])
            }
            if (!is.null(private$m_seed_model_id)) {
                return(self$model_prepared_path(private$m_seed_model_id))
            }
            private$m_models$prepared_path[[1L]]
        },

        models_table = function() {
            private$ensure_signatures()
            data.table::copy(private$m_models)
        },

        cases_table = function() {
            data.table::copy(private$m_cases)
        },

        reload = function() {
            if (inherits(private$m_models, "data.table")) {
                private$m_models <- setDT(private$m_models)
                if (!"has_external" %in% names(private$m_models)) {
                    set(private$m_models, NULL, "has_external", NA)
                }
                private$ensure_ext_resolved()
            }
            if (inherits(private$m_cases, "data.table")) {
                private$m_cases <- setDT(private$m_cases)
            }
            if (inherits(private$m_manifest_origin, "data.table")) {
                private$m_manifest_origin <- setDT(private$m_manifest_origin)
            }
            if (!is.null(private$m_seed_cache)) {
                reload(private$m_seed_cache)
            }
            private$m_seed_template <- NULL
            private$m_seed_template_key <- NULL
            invisible(self)
        }
    ),

    private = list(
        m_root = NULL,
        m_model_dir = NULL,
        m_next_model_id = 1L,
        m_models = NULL,
        m_cases = NULL,
        m_seed_model_id = NULL,
        m_seed_cache = NULL,
        m_seed_template = NULL,
        m_seed_template_key = NULL,
        m_cases_valid = TRUE,
        m_invalid_reason = NULL,
        m_ext_resolved = logical(),
        m_snap_ext_resolved = logical(),
        m_has_rel_ext = logical(),
        m_ext_deps = NULL,
        m_manifest_origin = NULL,

        # Keep external-dependency cache vectors aligned with m_models after
        # deserialization or legacy loads.
        ensure_ext_resolved = function() {
            n_mod <- nrow(private$m_models)
            if (length(private$m_ext_resolved) != n_mod) {
                private$m_ext_resolved <- rep.int(FALSE, n_mod)
            }
            if (length(private$m_snap_ext_resolved) != n_mod) {
                private$m_snap_ext_resolved <- rep.int(FALSE, n_mod)
            }
            if (length(private$m_has_rel_ext) != n_mod) {
                private$m_has_rel_ext <- rep.int(FALSE, n_mod)
            }
            invisible(private$m_ext_resolved)
        },

        # Return relocated external dependency mappings (raw -> existing decoded
        # file or plugin search directory) for a model when the project moved.
        model_ext_reloc = function(model_id) {
            if (is.null(private$m_ext_deps)) {
                return(NULL)
            }
            dt <- private$m_ext_deps[[as.character(as.integer(model_id))]]
            if (is.null(dt) || !nrow(dt)) {
                return(NULL)
            }
            moved <- !job_model_store_same_path(dt$raw, dt$path) &
                (utils::file_test("-f", dt$path) | dir.exists(dt$path))
            if (!any(moved)) {
                return(NULL)
            }
            dt[moved]
        },

        # Return ordered existing fallback IDF paths (model source_path, then
        # seed source_path / prepared_path for generated parametric cases) so
        # implicit local dependencies beside the seed IDF remain discoverable.
        model_fallback_paths = function(model_id) {
            r_mod <- collapse::fmatch(
                as.integer(model_id),
                private$m_models$model_id
            )
            if (is.na(r_mod)) {
                return(character())
            }

            cands <- character(3L)
            n <- 0L
            sp <- private$m_models$source_path[[r_mod]]
            if (!is.na(sp) && nzchar(sp) && dir.exists(dirname(sp))) {
                n <- n + 1L
                cands[[n]] <- sp
            }
            seed_id <- private$m_seed_model_id
            if (
                !is.null(seed_id) &&
                    identical(private$m_models$role[[r_mod]], "case")
            ) {
                s_row <- collapse::fmatch(
                    as.integer(seed_id),
                    private$m_models$model_id
                )
                if (!is.na(s_row)) {
                    seed_sp <- private$m_models$source_path[[s_row]]
                    if (
                        !is.na(seed_sp) &&
                            nzchar(seed_sp) &&
                            dir.exists(dirname(seed_sp))
                    ) {
                        n <- n + 1L
                        cands[[n]] <- seed_sp
                    }
                    seed_pp <- private$m_models$prepared_path[[s_row]]
                    if (
                        !is.na(seed_pp) &&
                            nzchar(seed_pp) &&
                            dir.exists(dirname(seed_pp))
                    ) {
                        n <- n + 1L
                        cands[[n]] <- seed_pp
                    }
                }
            }
            if (!n) {
                return(character())
            }
            cands <- cands[seq_len(n)]
            cands[!duplicated(job_model_store_norm_path(dirname(cands)))]
        },

        # Refuse to re-snapshot and re-sign active models whose manifest
        # identity was broken at load time (verify = "warn" / "ignore") or
        # mutated on disk after read_job(), closing snapshot-laundering chains.
        assert_no_tampered_models = function(
            model_ids = NULL,
            hash_cache = NULL
        ) {
            origin <- private$m_manifest_origin
            if (is.null(origin) || !nrow(origin) || !nrow(private$m_models)) {
                return(invisible(NULL))
            }

            active_ids <- unique(c(
                private$m_seed_model_id,
                private$m_cases$model_id,
                if (!is.null(model_ids)) as.integer(model_ids)
            ))
            active_ids <- active_ids[!is.na(active_ids)]
            mod_rows <- if (length(active_ids)) {
                which(private$m_models$model_id %in% active_ids)
            } else {
                seq_len(nrow(private$m_models))
            }
            if (!length(mod_rows)) {
                return(invisible(NULL))
            }

            o_pos <- collapse::fmatch(
                private$m_models$model_id[mod_rows],
                origin$model_id
            )
            is_bad <- logical(length(mod_rows))
            for (k in seq_along(mod_rows)) {
                idx_o <- o_pos[[k]]
                if (is.na(idx_o)) {
                    next
                }

                r <- mod_rows[[k]]
                st <- origin$status[[idx_o]]
                if (identical(st, "tampered")) {
                    is_bad[[k]] <- TRUE
                    next
                }

                prep_path <- private$m_models$prepared_path[[r]]
                orig_path <- origin$path[[idx_o]]
                if (!job_model_store_same_path(prep_path, orig_path)) {
                    next
                }

                if (!utils::file_test("-f", prep_path)) {
                    is_bad[[k]] <- TRUE
                    next
                }

                orig_sig <- origin$sig[[idx_o]]
                has_sig <- !is.na(orig_sig) && nzchar(orig_sig)
                if (
                    identical(st, "trusted") ||
                        (identical(st, "unsigned") && has_sig)
                ) {
                    actual <- job_model_store_cached_md5(prep_path, hash_cache)
                    if (!identical(actual, orig_sig)) {
                        is_bad[[k]] <- TRUE
                    }
                } else if (identical(st, "unsigned")) {
                    info <- file.info(prep_path)
                    exp_sz <- origin$size[[idx_o]]
                    act_sz <- as.numeric(info$size)
                    sz_chg <- !is.na(exp_sz) &
                        (is.na(act_sz) | exp_sz != act_sz)
                    exp_mt <- origin$mtime[[idx_o]]
                    act_mt <- info$mtime
                    mt_chg <- !is.na(exp_mt) &
                        (is.na(act_mt) |
                            abs(as.numeric(difftime(
                                act_mt,
                                exp_mt,
                                units = "secs"
                            ))) >
                                1)
                    if (isTRUE(sz_chg) || isTRUE(mt_chg)) {
                        is_bad[[k]] <- TRUE
                    }
                }
            }
            bad_rows <- mod_rows[is_bad]

            if (length(bad_rows)) {
                labels <- private$m_models$name[bad_rows]
                no_nm <- is.na(labels) | !nzchar(labels)
                if (any(no_nm)) {
                    labels[no_nm] <- sprintf(
                        "model #%d (%s)",
                        private$m_models$model_id[bad_rows[no_nm]],
                        private$m_models$role[bad_rows[no_nm]]
                    )
                }
                abort(
                    paste0(
                        "Cannot save job snapshot because ",
                        length(bad_rows),
                        " active model(s) no longer match the manifest identity: ",
                        collapse_chr(labels),
                        ".\n",
                        "Re-run the simulation or restore the original model files before saving."
                    ),
                    "job_json_file_changed"
                )
            }

            invisible(NULL)
        },

        # Inspect external dependencies for a prepared IDF and either copy it
        # directly when already resolved or rewrite it via save_idf() with
        # relocation and temp-store source_path fallback.
        rewrite_external_idf = function(
            r_mod,
            src,
            dest,
            copy_external,
            hash_cache = NULL
        ) {
            idf <- with_silent(read_idf(src))
            mid <- private$m_models$model_id[[r_mod]]
            reloc <- private$model_ext_reloc(mid)
            reloc_applied <- if (!is.null(reloc)) {
                job_model_store_apply_ext_reloc(idf, reloc)
            } else {
                FALSE
            }

            priv_idf <- get_priv_env(idf)
            val <- get_idf_external_deps(
                priv_idf$idd_env(),
                priv_idf$idf_env(),
                dirname(src)
            )
            old_path <- src
            in_temp <- job_model_store_is_temp_store_path(src, private$m_root)
            if (in_temp) {
                fb_paths <- private$model_fallback_paths(mid)
                if (length(fb_paths)) {
                    std_cur <- which(val$class_name != "PythonPlugin:Instance")
                    miss_std <- length(std_cur) > 0L && !all(val$exist[std_cur])
                    need_py <- !any(
                        val$class_name == "PythonPlugin:Instance" & val$exist
                    ) &&
                        idf$is_valid_class("PythonPlugin:Instance")
                    if (!nrow(val) || miss_std || need_py) {
                        for (fbp in fb_paths) {
                            val_fb <- get_idf_external_deps(
                                priv_idf$idd_env(),
                                priv_idf$idf_env(),
                                dirname(fbp)
                            )
                            if (
                                nrow(val_fb) > nrow(val) ||
                                    sum(val_fb$exist) > sum(val$exist)
                            ) {
                                val <- val_fb
                                old_path <- fbp
                            }
                        }
                    }
                }
            }

            if (!nrow(val)) {
                set(private$m_models, r_mod, "has_external", FALSE)
                private$m_ext_resolved[[r_mod]] <- TRUE
                private$m_snap_ext_resolved[[r_mod]] <- TRUE
                job_model_store_copy_if_changed(
                    src,
                    dest,
                    hash_cache = hash_cache
                )
                return(list(
                    rewritten = FALSE,
                    has_external = FALSE,
                    dep_dirs = NULL
                ))
            }

            std_idx <- which(val$class_name != "PythonPlugin:Instance")
            has_rel_std <- length(std_idx) > 0L &&
                !all(job_model_store_is_abs_path(val$value_chr[std_idx]))
            has_orig_rel <- isTRUE(private$m_has_rel_ext[[r_mod]])
            has_local_py <- any(
                val$class_name == "PythonPlugin:Instance" & val$exist
            )
            has_reloc_dep <- !is.null(reloc)

            if (!has_rel_std && !reloc_applied) {
                private$m_ext_resolved[[r_mod]] <- TRUE
            }
            if (
                !has_rel_std &&
                    !reloc_applied &&
                    !has_reloc_dep &&
                    !has_orig_rel &&
                    !has_local_py
            ) {
                private$m_snap_ext_resolved[[r_mod]] <- TRUE
            }

            if (
                !reloc_applied &&
                    !has_rel_std &&
                    (!isTRUE(copy_external) ||
                        (!has_reloc_dep && !has_orig_rel && !has_local_py))
            ) {
                job_model_store_copy_if_changed(
                    src,
                    dest,
                    hash_cache = hash_cache
                )
                return(list(
                    rewritten = FALSE,
                    has_external = TRUE,
                    dep_dirs = NULL
                ))
            }

            fmt <- eplusr_option("save_format")
            if (identical(fmt, "asis")) {
                fmt <- priv_idf$m_log$save_format
            }
            job_model_store_write_if_changed(
                dest,
                function(target) {
                    suppressMessages(save_idf(
                        priv_idf$idd_env(),
                        priv_idf$idf_env(),
                        priv_idf$m_log$order,
                        path = target,
                        in_ip = priv_idf$m_log$view_in_ip,
                        format = fmt,
                        overwrite = TRUE,
                        copy_external = isTRUE(copy_external),
                        oldpath = old_path
                    ))
                },
                hash_cache = hash_cache
            )

            dep_dirs <- if (length(std_idx) && all(val$exist[std_idx])) {
                unique(normalizePath(
                    dirname(val$path[std_idx]),
                    mustWork = FALSE
                ))
            } else {
                NULL
            }
            list(rewritten = TRUE, has_external = TRUE, dep_dirs = dep_dirs)
        },

        # Compute normalized file metadata, strip package-managed temporary store
        # paths from exported metadata, and assemble the export payload shared by
        # snapshot() and reference().
        finalize_export = function(
            models,
            cases,
            dests = NULL,
            hash = TRUE,
            hash_cache = NULL,
            collect_external_deps = FALSE
        ) {
            n_mod <- nrow(models)
            ext_deps_out <- NULL
            if (n_mod) {
                dests <- normalizePath(dests, mustWork = TRUE)
                info <- file.info(dests)
                sigs <- if (isTRUE(hash)) {
                    job_model_store_batch_md5(dests, hash_cache)
                } else {
                    rep.int(NA_character_, n_mod)
                }
                if (isTRUE(collect_external_deps)) {
                    has_ext_col <- if ("has_external" %in% names(models)) {
                        models$has_external
                    } else {
                        rep.int(NA, n_mod)
                    }
                    ext_rows <- which(
                        !isFALSE(has_ext_col) &
                            (is.na(has_ext_col) | has_ext_col)
                    )
                    if (length(ext_rows)) {
                        ext_deps_out <- vector("list", n_mod)
                        any_dep <- FALSE
                        for (r in ext_rows) {
                            mid_key <- as.character(models$model_id[[r]])
                            prev_dep <- if (!is.null(private$m_ext_deps)) {
                                private$m_ext_deps[[mid_key]]
                            } else {
                                NULL
                            }
                            dep_dt <- job_model_store_extract_abs_ext_deps(
                                dests[[r]],
                                prev_dep
                            )
                            if (!is.null(dep_dt) && nrow(dep_dt)) {
                                ext_deps_out[[r]] <- dep_dt
                                any_dep <- TRUE
                            }
                        }
                        if (!any_dep) ext_deps_out <- NULL
                    }
                }
                if ("source_path" %in% names(models)) {
                    bad_src <- which(job_model_store_is_temp_store_path(
                        models$source_path,
                        private$m_root
                    ))
                    if (length(bad_src)) {
                        set(models, bad_src, "source_path", NA_character_)
                    }
                }
                set(models, NULL, "prepared_path", dests)
                set(models, NULL, "signature", sigs)
                set(models, NULL, "size", as.numeric(info$size))
                set(models, NULL, "mtime", as.POSIXct(info$mtime, tz = "UTC"))
            }

            if (nrow(cases) && "run_path" %in% names(cases)) {
                bad_rp <- which(job_model_store_is_temp_store_path(
                    cases$run_path,
                    private$m_root
                ))
                if (length(bad_rp)) {
                    set(cases, bad_rp, "run_path", NA_character_)
                }
            }

            # Carry forward untrusted provenance so snapshot conversion cannot
            # silently upgrade an unsigned manifest into a trusted one without
            # a fresh simulation run.
            model_trusted <- NULL
            origin <- private$m_manifest_origin
            if (n_mod && !is.null(origin) && nrow(origin)) {
                o_pos <- collapse::fmatch(models$model_id, origin$model_id)
                untrusted <- !is.na(o_pos) & origin$status[o_pos] != "trusted"
                if (any(untrusted)) {
                    model_trusted <- !untrusted
                }
            }

            list(
                seed_model_id = private$m_seed_model_id,
                cases_valid = private$m_cases_valid,
                invalid_reason = private$m_invalid_reason,
                models = models,
                cases = cases,
                external_deps = ext_deps_out,
                model_trusted = model_trusted
            )
        },

        ensure_signatures = function(model_ids = NULL, hash_cache = NULL) {
            if (!nrow(private$m_models)) {
                return(invisible(NULL))
            }
            rows <- if (is.null(model_ids)) {
                which(is.na(private$m_models$signature))
            } else {
                idx <- collapse::fmatch(
                    unique(as.integer(model_ids)),
                    private$m_models$model_id
                )
                idx <- idx[!is.na(idx)]
                idx[is.na(private$m_models$signature[idx])]
            }
            if (!length(rows)) {
                return(invisible(NULL))
            }

            paths <- private$m_models$prepared_path[rows]
            info <- file.info(paths)
            hashes <- job_model_store_batch_md5(paths, hash_cache)
            set(private$m_models, rows, "signature", hashes)
            set(private$m_models, rows, "size", as.numeric(info$size))
            set(
                private$m_models,
                rows,
                "mtime",
                as.POSIXct(info$mtime, tz = "UTC")
            )
            invisible(NULL)
        },

        model_row = function(model_id) {
            id <- as.integer(model_id)
            row <- private$m_models[private$m_models$model_id == id]
            if (!nrow(row)) {
                abort("Unknown model id.", "job_model_store")
            }
            row[1L]
        },

        case_model_field = function(field) {
            if (!nrow(private$m_cases)) {
                return(character())
            }
            idx <- collapse::fmatch(
                private$m_cases$model_id,
                private$m_models$model_id
            )
            private$m_models[[field]][idx]
        }
    )
)

job_model_store_models <- function(x = NULL) {
    if (is.null(x)) {
        return(data.table(
            model_id = integer(),
            role = character(),
            name = character(),
            source_path = character(),
            prepared_path = character(),
            version = character(),
            sql = logical(),
            dict = logical(),
            has_external = logical(),
            signature = character(),
            size = numeric(),
            mtime = as.POSIXct(character(), tz = "UTC")
        ))
    }

    x <- setDT(x)
    if (!"has_external" %in% names(x)) {
        set(x, NULL, "has_external", NA)
    }
    if (!"signature" %in% names(x)) {
        set(x, NULL, "signature", NA_character_)
    } else if (!is.character(x$signature)) {
        set(x, NULL, "signature", as.character(x$signature))
    }
    if ("name" %in% names(x) && !is.character(x$name)) {
        set(x, NULL, "name", as.character(x$name))
    }
    if (!"mtime" %in% names(x)) {
        set(x, NULL, "mtime", as.POSIXct(NA))
    }
    x
}

# Normalize a JobModelStore cases table, returning a typed empty table when
# absent or zero-row so adding columns never creates a phantom row.
job_model_store_cases <- function(x = NULL) {
    if (is.null(x) || !nrow(x <- setDT(x))) {
        return(data.table(
            case_index = integer(),
            model_id = integer(),
            name = character(),
            run_path = character()
        ))
    }

    if (!"run_path" %in% names(x)) {
        set(x, NULL, "run_path", NA_character_)
    }
    x
}

job_model_store_path <- function(path) {
    if (is.null(path) || is.na(path)) {
        return(NA_character_)
    }
    normalizePath(path, mustWork = FALSE)
}

job_model_store_scalar <- function(x) {
    if (is.null(x) || !length(x) || is.na(x[[1L]])) {
        return(NA_character_)
    }
    as.character(x[[1L]])
}

job_model_store_filename <- function(name, source_path, idf_path, model_id) {
    if (
        !is.null(name) &&
            length(name) &&
            !is.na(name[[1L]]) &&
            nzchar(name[[1L]])
    ) {
        stem <- make_filename(as.character(name[[1L]]), unique = FALSE)
        return(paste0(stem, ".idf"))
    }

    path <- source_path
    if (is.na(path)) {
        path <- job_model_store_path(idf_path)
    }
    if (!is.na(path)) {
        return(basename(path))
    }

    sprintf("model_%s.idf", lpad(model_id, "0"))
}

job_model_store_file_signature <- function(path) {
    info <- file.info(path)
    list(
        hash = unname(tools::md5sum(path)),
        size = as.numeric(info$size),
        mtime = as.POSIXct(info$mtime, tz = "UTC")
    )
}

job_model_store_normalize_seed_order <- function(idf, save_format) {
    priv <- get_priv_env(idf)
    dt_obj <- priv$idf_env()$object
    dt_ord <- priv$m_log$order
    if (nrow(dt_obj)) {
        p <- resolve_idf_object_order(
            dt_obj$object_id,
            dt_obj$class_id,
            dt_order = dt_ord,
            save_format = save_format
        )
        priv$m_log$order <- log_init_order(dt_obj$object_id[p])
    } else {
        priv$m_log$order <- log_init_order()
    }
    priv$m_log$save_format <- save_format
    invisible(idf)
}

job_model_store_copied_resources <- function(new_dir, to_copy) {
    if (!length(to_copy)) {
        return(NULL)
    }
    unique(normalizePath(
        file.path(new_dir, basename(to_copy)),
        mustWork = FALSE
    ))
}

job_model_store_block_bucket_key <- function(bkey) {
    if (exists("hash_md5", envir = asNamespace("cli"), inherits = FALSE)) {
        return(cli::hash_md5(bkey))
    }
    n_bytes <- nchar(bkey, type = "bytes")
    n_chars <- nchar(bkey)
    if (n_bytes <= 256L) {
        return(sprintf("%d:%s", n_bytes, bkey))
    }
    sprintf(
        "%d:%s:%s",
        n_bytes,
        substr(bkey, 1L, 64L),
        substr(bkey, n_chars - 63L, n_chars)
    )
}

job_model_store_block_cache_get <- function(cache, bkey) {
    h <- job_model_store_block_bucket_key(bkey)
    bucket <- cache[[h]]
    if (is.null(bucket)) {
        return(NULL)
    }
    for (item in bucket) {
        if (identical(item$key, bkey)) return(item$value)
    }
    NULL
}

job_model_store_block_cache_set <- function(cache, bkey, value) {
    h <- job_model_store_block_bucket_key(bkey)
    bucket <- cache[[h]]
    if (is.null(bucket)) {
        cache[[h]] <- list(list(key = bkey, value = value))
        return(invisible(cache))
    }
    for (idx in seq_along(bucket)) {
        if (identical(bucket[[idx]]$key, bkey)) {
            bucket[[idx]]$value <- value
            cache[[h]] <- bucket
            return(invisible(cache))
        }
    }
    bucket[[length(bucket) + 1L]] <- list(key = bkey, value = value)
    cache[[h]] <- bucket
    invisible(cache)
}

job_model_store_ext_class_regex <- function() {
    cls <- IDF_EXTERNAL_DEP_CLASSES[order(
        nchar(IDF_EXTERNAL_DEP_CLASSES),
        decreasing = TRUE
    )]
    paste0("(?:", paste(cls, collapse = "|"), ")")
}

job_model_store_is_abs_path <- function(path) {
    grepl("^(/|[A-Za-z]:[/\\\\]|\\\\\\\\)", path)
}

# Normalize a path for case-aware identity comparisons.
job_model_store_norm_path <- function(path) {
    p <- normalizePath(path, winslash = "/", mustWork = FALSE)
    if (is_windows()) {
        p <- tolower(p)
    }
    p
}

# Compare two paths after canonical slash and platform case normalization.
job_model_store_same_path <- function(a, b) {
    if (!length(a) || !length(b)) {
        return(logical())
    }
    pa <- job_model_store_norm_path(a)
    pb <- job_model_store_norm_path(b)
    !is.na(a) & !is.na(b) & nzchar(a) & nzchar(b) & pa == pb
}

# Check whether paths reside inside a given root directory.
job_model_store_is_under <- function(path, root) {
    if (is.null(root) || is.na(root) || !nzchar(root)) {
        return(rep.int(FALSE, length(path)))
    }
    r <- sub("/+$", "", job_model_store_norm_path(root))
    p <- job_model_store_norm_path(path)
    !is.na(path) & (p == r | startsWith(p, paste0(r, "/")))
}

# Detect paths inside this store's root or any package-managed temporary model
# store (eplusr-job-model-store-* directory segment anywhere in the path, across
# sessions/processes), while allowing independent caller-created fixtures under
# tempdir().
job_model_store_is_temp_store_path <- function(path, own_root = NULL) {
    if (!length(path)) {
        return(logical())
    }
    in_own <- job_model_store_is_under(path, own_root)
    p <- job_model_store_norm_path(path)
    in_any_store <- grepl("(^|/)eplusr-job-model-store-[^/]+(/|$)", p)
    !is.na(path) & (in_own | in_any_store)
}

# Compute or retrieve a cached MD5 hash for a single file path within one
# export operation so candidate verification and finalization never hash the
# same file more than once.
job_model_store_cached_md5 <- function(path, hash_cache = NULL) {
    if (is.null(hash_cache)) {
        return(unname(tools::md5sum(path)))
    }
    key <- job_model_store_norm_path(path)
    if (exists(key, envir = hash_cache, inherits = FALSE)) {
        return(hash_cache[[key]])
    }
    h <- unname(tools::md5sum(path))
    hash_cache[[key]] <- h
    h
}

# Compute MD5 hashes for a vector of paths, reusing any entries already in
# hash_cache and hashing remaining unique paths in a single batch.
job_model_store_batch_md5 <- function(paths, hash_cache = NULL) {
    n <- length(paths)
    if (!n) {
        return(character())
    }
    if (is.null(hash_cache)) {
        return(unname(tools::md5sum(paths)))
    }

    keys <- job_model_store_norm_path(paths)
    out <- rep.int(NA_character_, n)
    miss <- logical(n)
    for (i in seq_len(n)) {
        k <- keys[[i]]
        if (exists(k, envir = hash_cache, inherits = FALSE)) {
            out[[i]] <- hash_cache[[k]]
        } else {
            miss[[i]] <- TRUE
        }
    }
    if (any(miss)) {
        m_idx <- which(miss)
        u_pos <- m_idx[!duplicated(keys[m_idx])]
        u_hashes <- unname(tools::md5sum(paths[u_pos]))
        u_keys <- keys[u_pos]
        for (j in seq_along(u_pos)) {
            hash_cache[[u_keys[[j]]]] <- u_hashes[[j]]
        }
        out[m_idx] <- u_hashes[collapse::fmatch(keys[m_idx], u_keys)]
    }
    out
}

# Detect whether an Idf has any external dependencies and whether any standard
# file-path dependency is written as a relative path.
job_model_store_detect_ext <- function(idf, orig_dir = NULL) {
    priv_idf <- get_priv_env(idf)
    has_ext <- idf_has_external_dep(priv_idf$idd_env(), priv_idf$idf_env())
    has_rel_ext <- FALSE
    if (isTRUE(has_ext)) {
        val_orig <- get_idf_external_deps(
            priv_idf$idd_env(),
            priv_idf$idf_env(),
            orig_dir
        )
        if (nrow(val_orig)) {
            std_o <- val_orig$class_name != "PythonPlugin:Instance"
            has_rel_ext <- any(
                std_o & !job_model_store_is_abs_path(val_orig$value_chr)
            )
        }
    }
    list(has_external = has_ext, has_rel_external = has_rel_ext)
}

# Remove cached MD5 entries for paths that have been overwritten on disk.
job_model_store_invalidate_md5 <- function(paths, hash_cache = NULL) {
    if (is.null(hash_cache) || !length(paths)) {
        return(invisible(NULL))
    }
    keys <- unique(job_model_store_norm_path(paths))
    for (k in keys) {
        if (exists(k, envir = hash_cache, inherits = FALSE)) {
            rm(list = k, envir = hash_cache)
        }
    }
    invisible(NULL)
}

# Copy files from `from` to `to` only when the destination is missing, is a
# symlink, or differs in byte size or MD5 digest from the source.
job_model_store_copy_if_changed <- function(from, to, hash_cache = NULL) {
    if (!length(from)) {
        return(invisible(FALSE))
    }

    same <- job_model_store_same_path(from, to)
    cand <- which(!same)
    if (!length(cand)) {
        return(invisible(FALSE))
    }

    to_cand <- to[cand]
    links <- Sys.readlink(to_cand)
    is_reg <- utils::file_test("-f", to_cand) & (is.na(links) | !nzchar(links))

    need <- rep.int(TRUE, length(cand))
    reg_pos <- which(is_reg)
    if (length(reg_pos)) {
        reg_idx <- cand[reg_pos]
        sz_from <- file.info(from[reg_idx])$size
        sz_to <- file.info(to[reg_idx])$size
        same_sz <- !is.na(sz_from) & !is.na(sz_to) & sz_from == sz_to
        if (any(same_sz)) {
            sz_pos <- reg_pos[same_sz]
            sz_idx <- cand[sz_pos]
            md5_from <- job_model_store_batch_md5(from[sz_idx], hash_cache)
            md5_to <- job_model_store_batch_md5(to[sz_idx], hash_cache)
            same_md5 <- !is.na(md5_from) & !is.na(md5_to) & md5_from == md5_to
            if (any(same_md5)) {
                need[sz_pos[same_md5]] <- FALSE
            }
        }
    }

    copy_idx <- cand[need]
    if (!length(copy_idx)) {
        return(invisible(FALSE))
    }

    file_copy(from[copy_idx], to[copy_idx], copy.date = FALSE)
    if (!is.null(hash_cache)) {
        for (ci in copy_idx) {
            src_key <- job_model_store_norm_path(from[[ci]])
            dest_key <- job_model_store_norm_path(to[[ci]])
            if (exists(src_key, envir = hash_cache, inherits = FALSE)) {
                hash_cache[[dest_key]] <- hash_cache[[src_key]]
            } else {
                job_model_store_invalidate_md5(to[[ci]], hash_cache)
            }
        }
    }
    invisible(TRUE)
}

# Run `writer(target)` and replace `dest` only when `dest` does not exist as a
# regular file or the newly written bytes differ in size or MD5 digest.
job_model_store_write_if_changed <- function(dest, writer, hash_cache = NULL) {
    links <- Sys.readlink(dest)
    is_reg <- utils::file_test("-f", dest) && (is.na(links) || !nzchar(links))

    if (!is_reg) {
        writer(dest)
        job_model_store_invalidate_md5(dest, hash_cache)
        return(invisible(TRUE))
    }

    # Stage inside dirname(dest) so copy_external = TRUE writes external
    # resources into the destination directory and rename stays on the same
    # filesystem.
    tmp <- tempfile(".eplusr-mat-", tmpdir = dirname(dest), fileext = ".idf")
    on.exit(if (file.exists(tmp)) unlink(tmp, expand = FALSE), add = TRUE)

    writer(tmp)

    sz_tmp <- file.info(tmp)$size
    sz_dst <- file.info(dest)$size
    same_sz <- !is.na(sz_tmp) && !is.na(sz_dst) && sz_tmp == sz_dst
    md5_tmp <- NA_character_
    same_content <- FALSE
    if (same_sz) {
        md5_tmp <- unname(tools::md5sum(tmp))
        md5_dst <- job_model_store_cached_md5(dest, hash_cache)
        same_content <- !is.na(md5_tmp) && !is.na(md5_dst) && md5_tmp == md5_dst
    }

    if (same_content) {
        unlink(tmp, expand = FALSE)
        return(invisible(FALSE))
    }

    if (!isTRUE(suppressWarnings(file.rename(tmp, dest)))) {
        file_copy(tmp, dest, copy.date = FALSE)
        unlink(tmp, expand = FALSE)
    }

    if (!is.null(hash_cache)) {
        if (!is.na(md5_tmp)) {
            hash_cache[[job_model_store_norm_path(dest)]] <- md5_tmp
        } else {
            job_model_store_invalidate_md5(dest, hash_cache)
        }
    }
    invisible(TRUE)
}

# Return extensible directory value rows from PythonPlugin:SearchPaths objects.
job_model_store_py_search_path_values <- function(idd_env, idf_env) {
    cid_row <- collapse::fmatch(
        "PythonPlugin:SearchPaths",
        idd_env$class$class_name
    )
    if (is.na(cid_row)) {
        return(data.table())
    }
    cid <- idd_env$class$class_id[[cid_row]]
    if (!length(collapse::whichv(idf_env$object$class_id, cid))) {
        return(data.table())
    }
    first_ext <- idd_env$class$first_extensible[[cid_row]]
    if (is.na(first_ext) || first_ext <= 0L) {
        first_ext <- 5L
    }
    sp_val <- get_idf_value(
        idd_env,
        idf_env,
        class = "PythonPlugin:SearchPaths",
        all = FALSE
    )
    if (!nrow(sp_val)) {
        return(data.table())
    }
    p_rows <- collapse::whichv(sp_val$field_index >= first_ext, TRUE)
    if (!length(p_rows)) {
        return(data.table())
    }
    sp_p <- collapse::ss(sp_val, p_rows, check = FALSE)
    keep <- !is.na(sp_p$value_chr) & nzchar(trimws(sp_p$value_chr))
    if (!any(keep)) {
        return(data.table())
    }
    collapse::ss(sp_p, which(keep), check = FALSE)
}

# Rewrite relocated absolute external dependency paths and PythonPlugin
# search directories inside an in-memory Idf using the decoded (raw -> path)
# mapping from a moved manifest.
job_model_store_apply_ext_reloc <- function(idf, reloc) {
    if (is.null(reloc) || !nrow(reloc)) {
        return(FALSE)
    }
    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()

    reloc_norm <- job_model_store_norm_path(reloc$raw)
    upd_vid <- integer()
    upd_oid <- integer()
    upd_val <- character()

    val <- get_idf_external_deps(idd_env, idf_env, base_dir = NULL)
    if (nrow(val)) {
        std_idx <- which(val$class_name != "PythonPlugin:Instance")
        if (length(std_idx)) {
            val_std <- collapse::ss(val, std_idx, check = FALSE)
            m <- collapse::fmatch(
                job_model_store_norm_path(val_std$value_chr),
                reloc_norm
            )
            hit_m <- which(!is.na(m))
            if (length(hit_m)) {
                hit <- hit_m[utils::file_test("-f", reloc$path[m[hit_m]])]
                if (length(hit)) {
                    upd_vid <- c(upd_vid, val_std$value_id[hit])
                    upd_oid <- c(upd_oid, val_std$object_id[hit])
                    upd_val <- c(upd_val, reloc$path[m[hit]])
                }
            }
        }
    }

    sp_val <- job_model_store_py_search_path_values(idd_env, idf_env)
    if (nrow(sp_val)) {
        m_sp <- collapse::fmatch(
            job_model_store_norm_path(trimws(sp_val$value_chr)),
            reloc_norm
        )
        hit_m_sp <- which(!is.na(m_sp))
        if (length(hit_m_sp)) {
            hit_sp <- hit_m_sp[dir.exists(reloc$path[m_sp[hit_m_sp]])]
            if (length(hit_sp)) {
                upd_vid <- c(upd_vid, sp_val$value_id[hit_sp])
                upd_oid <- c(upd_oid, sp_val$object_id[hit_sp])
                upd_val <- c(upd_val, reloc$path[m_sp[hit_sp]])
            }
        }
    }

    if (!length(upd_vid)) {
        return(FALSE)
    }

    idf_state_detach(idf_env, "value", preserve_cache = TRUE)
    m_v <- idf_value_id_rows(idf_env, upd_vid)
    ok_v <- collapse::whichNA(m_v, invert = TRUE)
    if (!length(ok_v)) {
        return(FALSE)
    }

    set(idf_env$value, m_v[ok_v], "value_chr", upd_val[ok_v])
    idf_state_commit(
        idf_env,
        structural = FALSE,
        name_changed = FALSE,
        dirty_oids = collapse::funique(upd_oid[ok_v])
    )
    TRUE
}

# Collect embedded absolute standard external file paths and absolute
# PythonPlugin:SearchPaths directories from a saved IDF so relative manifests
# retain portable relocation mappings across project moves.
job_model_store_extract_abs_ext_deps <- function(path, prev_deps = NULL) {
    tryCatch(
        {
            idf <- with_silent(read_idf(path))
            priv <- get_priv_env(idf)
            idd_env <- priv$idd_env()
            idf_env <- priv$idf_env()

            raw_parts <- vector("list", 2L)
            path_parts <- vector("list", 2L)
            n_parts <- 0L

            ext <- get_idf_external_deps(idd_env, idf_env, dirname(path))
            if (nrow(ext)) {
                keep <- which(
                    ext$class_name != "PythonPlugin:Instance" &
                        job_model_store_is_abs_path(ext$value_chr)
                )
                if (length(keep)) {
                    ext_k <- collapse::ss(ext, keep, check = FALSE)
                    u_idx <- which(!duplicated(ext_k$value_chr))
                    raw_v <- ext_k$value_chr[u_idx]
                    path_v <- ext_k$path[u_idx]
                    exist_v <- ext_k$exist[u_idx]

                    # When re-exporting an already-relocated reference IDF without
                    # rewriting it, carry forward the resolved target path.
                    if (
                        any(!exist_v) && !is.null(prev_deps) && nrow(prev_deps)
                    ) {
                        miss <- which(!exist_v)
                        m <- collapse::fmatch(
                            job_model_store_norm_path(raw_v[miss]),
                            job_model_store_norm_path(prev_deps$raw)
                        )
                        hit <- which(!is.na(m))
                        if (length(hit)) {
                            cand_p <- prev_deps$path[m[hit]]
                            ok_p <- utils::file_test("-f", cand_p)
                            if (any(ok_p)) {
                                path_v[miss[hit[ok_p]]] <- cand_p[ok_p]
                                exist_v[miss[hit[ok_p]]] <- TRUE
                            }
                        }
                    }

                    ok <- which(exist_v)
                    if (length(ok)) {
                        n_parts <- n_parts + 1L
                        raw_parts[[n_parts]] <- raw_v[ok]
                        path_parts[[n_parts]] <- path_v[ok]
                    }
                }
            }

            sp_val <- job_model_store_py_search_path_values(idd_env, idf_env)
            if (nrow(sp_val)) {
                sp_chr <- trimws(sp_val$value_chr)
                keep_sp <- which(job_model_store_is_abs_path(sp_chr))
                if (length(keep_sp)) {
                    raw_d <- unique(sp_chr[keep_sp])
                    path_d <- normalizePath(
                        path.expand(raw_d),
                        mustWork = FALSE
                    )
                    exist_d <- dir.exists(path_d)
                    if (
                        any(!exist_d) && !is.null(prev_deps) && nrow(prev_deps)
                    ) {
                        miss_d <- which(!exist_d)
                        m_d <- collapse::fmatch(
                            job_model_store_norm_path(raw_d[miss_d]),
                            job_model_store_norm_path(prev_deps$raw)
                        )
                        hit_d <- which(!is.na(m_d))
                        if (length(hit_d)) {
                            cand_d <- prev_deps$path[m_d[hit_d]]
                            ok_d <- dir.exists(cand_d)
                            if (any(ok_d)) {
                                path_d[miss_d[hit_d[ok_d]]] <- cand_d[ok_d]
                                exist_d[miss_d[hit_d[ok_d]]] <- TRUE
                            }
                        }
                    }
                    ok_d <- which(exist_d)
                    if (length(ok_d)) {
                        n_parts <- n_parts + 1L
                        raw_parts[[n_parts]] <- raw_d[ok_d]
                        path_parts[[n_parts]] <- path_d[ok_d]
                    }
                }
            }

            if (!n_parts) {
                return(NULL)
            }
            all_raw <- unlist(raw_parts[seq_len(n_parts)], use.names = FALSE)
            all_path <- unlist(path_parts[seq_len(n_parts)], use.names = FALSE)
            u_all <- which(!duplicated(all_raw))
            data.table(raw = all_raw[u_all], path = all_path[u_all])
        },
        error = function(e) NULL
    )
}

# Verify that an on-disk candidate IDF still represents the stored model,
# accounting for get_init_idf() output additions on source_path and
# copy_external path rewrites on materialized run_path.
job_model_store_candidate_matches <- function(
    cand,
    prep_path,
    is_source = FALSE,
    has_external = NA,
    stored_sig = NA_character_,
    hash_cache = NULL,
    prep_reloc = NULL,
    prep_fallback_dir = NULL
) {
    has_prep <- !is.null(prep_path) && !is.na(prep_path) && nzchar(prep_path)
    has_sig <- !is.null(stored_sig) && !is.na(stored_sig) && nzchar(stored_sig)

    if (has_prep && job_model_store_same_path(cand, prep_path)) {
        if (has_sig) {
            return(identical(
                job_model_store_cached_md5(cand, hash_cache),
                stored_sig
            ))
        }
        # Never trust an unhashed file against itself solely by size/mtime.
        return(FALSE)
    }

    cand_sig <- job_model_store_cached_md5(cand, hash_cache)
    if (has_prep && utils::file_test("-f", prep_path)) {
        prep_actual_sig <- job_model_store_cached_md5(prep_path, hash_cache)
        if (has_sig && !identical(prep_actual_sig, stored_sig)) {
            return(FALSE)
        }
        # Byte-identical IDFs in different directories may resolve relative
        # external dependencies to different files; require canonical validation
        # whenever external dependencies may exist across differing directories.
        if (
            identical(cand_sig, prep_actual_sig) &&
                (isFALSE(has_external) ||
                    job_model_store_same_path(
                        dirname(cand),
                        dirname(prep_path)
                    ))
        ) {
            return(TRUE)
        }

        if (isTRUE(is_source)) {
            return(job_model_store_idf_matches(
                prep_path,
                cand,
                prepare_cand = TRUE,
                hash_cache = hash_cache,
                prep_reloc = prep_reloc,
                prep_fallback_dir = prep_fallback_dir
            ))
        }
        if (!isFALSE(has_external)) {
            return(job_model_store_idf_matches(
                prep_path,
                cand,
                prepare_cand = FALSE,
                hash_cache = hash_cache,
                prep_reloc = prep_reloc,
                prep_fallback_dir = prep_fallback_dir
            ))
        }
        return(FALSE)
    }

    if (has_sig) {
        return(identical(cand_sig, stored_sig))
    }
    FALSE
}

# Decide whether a verified source_path should be preferred over a verified
# run_path for snapshot = FALSE portability when the run IDF embeds absolute
# external dependency paths (or unresolved local modules) that break on move
# while source_path preserves relative links.
job_model_store_prefer_source_for_ext <- function(run_path, source_path) {
    tryCatch(
        {
            run_idf <- with_silent(read_idf(run_path))
            src_idf <- with_silent(read_idf(source_path))
            run_priv <- get_priv_env(run_idf)
            src_priv <- get_priv_env(src_idf)

            run_ext <- get_idf_external_deps(
                run_priv$idd_env(),
                run_priv$idf_env(),
                dirname(run_path)
            )
            src_ext <- get_idf_external_deps(
                src_priv$idd_env(),
                src_priv$idf_env(),
                dirname(source_path)
            )
            if (!nrow(run_ext) || !nrow(src_ext)) {
                return(FALSE)
            }

            run_std <- run_ext[run_ext$class_name != "PythonPlugin:Instance"]
            src_std <- src_ext[src_ext$class_name != "PythonPlugin:Instance"]
            if (
                nrow(run_std) &&
                    nrow(src_std) &&
                    any(job_model_store_is_abs_path(run_std$value_chr)) &&
                    any(!job_model_store_is_abs_path(src_std$value_chr))
            ) {
                return(TRUE)
            }

            any(!run_ext$exist) && all(src_ext$exist)
        },
        error = function(e) FALSE
    )
}

# Compare a candidate IDF semantically against the stored prepared IDF.
job_model_store_idf_matches <- function(
    prep_path,
    cand_path,
    prepare_cand = FALSE,
    hash_cache = NULL,
    prep_reloc = NULL,
    prep_fallback_dir = NULL
) {
    tryCatch(
        {
            prep_idf <- with_silent(read_idf(prep_path))
            if (!is.null(prep_reloc)) {
                job_model_store_apply_ext_reloc(prep_idf, prep_reloc)
            }
            cand_idf <- if (isTRUE(prepare_cand)) {
                with_silent(get_init_idf(cand_path, sql = TRUE, dict = TRUE))
            } else {
                with_silent(read_idf(cand_path))
            }
            if (isTRUE(prepare_cand) && !is.null(prep_reloc)) {
                job_model_store_apply_ext_reloc(cand_idf, prep_reloc)
            }
            if (!identical(prep_idf$version(), cand_idf$version())) {
                return(FALSE)
            }

            prep_dir <- dirname(prep_path)
            cand_dir <- dirname(cand_path)

            # First require exact resolved external-dependency paths (following symlinks).
            canon_prep <- job_model_store_canonical_objects(
                prep_idf,
                prep_dir,
                ext_mode = "path",
                hash_cache = hash_cache,
                fallback_dir = prep_fallback_dir
            )
            canon_cand <- job_model_store_canonical_objects(
                cand_idf,
                cand_dir,
                ext_mode = "path",
                hash_cache = hash_cache
            )
            if (identical(canon_prep, canon_cand)) {
                return(TRUE)
            }

            # For materialized run_path candidates (not source_path), allow files copied
            # directly into cand_dir by copy_external = TRUE when basename and MD5 match.
            if (!isTRUE(prepare_cand)) {
                canon_prep_copy <- job_model_store_canonical_objects(
                    prep_idf,
                    prep_dir,
                    ext_mode = "copy",
                    is_cand = FALSE,
                    hash_cache = hash_cache,
                    fallback_dir = prep_fallback_dir
                )
                canon_cand_copy <- job_model_store_canonical_objects(
                    cand_idf,
                    cand_dir,
                    ext_mode = "copy",
                    is_cand = TRUE,
                    hash_cache = hash_cache
                )
                if (identical(canon_prep_copy, canon_cand_copy)) return(TRUE)
            }

            FALSE
        },
        error = function(e) FALSE
    )
}

# Build an order- and formatting-independent canonical vector of IDF objects,
# preserving case on string values and resolving external-dependency identities
# (including locally resolved PythonPlugin:Instance modules while excluding
# unresolved stdlib modules) according to ext_mode ("path" or "copy").
job_model_store_canonical_objects <- function(
    idf,
    base_dir,
    ext_mode = c("path", "copy"),
    is_cand = FALSE,
    hash_cache = NULL,
    fallback_dir = NULL
) {
    ext_mode <- match.arg(ext_mode)
    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()
    obj <- idf_env$object
    val <- idf_env$value

    v <- trimws(val$value_chr)
    is_num <- !is.na(val$value_num)
    if (any(is_num)) {
        v[is_num] <- sprintf("%.15g", val$value_num[is_num])
    }
    na_v <- collapse::whichNA(v)
    if (length(na_v)) {
        v[na_v] <- ""
    }

    ext <- get_idf_external_deps(idd_env, idf_env, base_dir)
    if (
        !is.null(fallback_dir) &&
            length(fallback_dir) &&
            idf$is_valid_class("PythonPlugin:Instance")
    ) {
        for (fbd in fallback_dir) {
            if (
                is.na(fbd) ||
                    !nzchar(fbd) ||
                    !dir.exists(fbd) ||
                    job_model_store_same_path(base_dir, fbd)
            ) {
                next
            }
            ext_fb <- get_idf_external_deps(idd_env, idf_env, fbd)
            if (nrow(ext_fb)) {
                fb_py <- ext_fb[
                    ext_fb$class_name == "PythonPlugin:Instance" &
                        !is.na(ext_fb$exist) &
                        ext_fb$exist
                ]
                if (nrow(fb_py)) {
                    cur_ids <- if (nrow(ext)) ext$value_id else integer()
                    add_py <- fb_py[!fb_py$value_id %in% cur_ids]
                    if (nrow(add_py)) {
                        ext <- if (nrow(ext)) {
                            rbindlist(
                                list(ext, add_py),
                                use.names = TRUE,
                                fill = TRUE
                            )
                        } else {
                            add_py
                        }
                    }
                }
            }
        }
    }

    if (nrow(ext)) {
        resolved <- !is.na(ext$exist) & ext$exist
        if (any(resolved)) {
            ext_res <- ext[resolved]
            idx <- collapse::fmatch(ext_res$value_id, val$value_id)
            ok <- !is.na(idx)
            if (any(ok)) {
                idx <- idx[ok]
                paths <- ext_res$path[ok]
                norm_paths <- job_model_store_norm_path(paths)

                if (identical(ext_mode, "path")) {
                    v[idx] <- paste0("ext:path:", norm_paths)
                } else {
                    bnames <- basename(norm_paths)
                    hashes <- job_model_store_batch_md5(paths, hash_cache)
                    is_py_ok <- ext_res$class_name[ok] ==
                        "PythonPlugin:Instance"
                    copy_tok <- data.table::fifelse(
                        is_py_ok,
                        paste0("ext:copy:", bnames, ":", hashes),
                        paste0("ext:copy:file:", hashes)
                    )
                    if (isTRUE(is_cand)) {
                        in_cand_dir <- job_model_store_same_path(
                            dirname(paths),
                            base_dir
                        )
                        v[idx] <- data.table::fifelse(
                            in_cand_dir,
                            copy_tok,
                            paste0("ext:path:", norm_paths)
                        )
                    } else {
                        v[idx] <- copy_tok
                    }
                }
            }
        }
    }

    n_obj <- nrow(obj)
    obj_vals <- character(n_obj)
    if (nrow(val)) {
        idx_obj <- collapse::fmatch(val$object_id, obj$object_id)
        valid_v <- !is.na(idx_obj)
        if (any(valid_v)) {
            kv <- paste(val$field_id[valid_v], v[valid_v], sep = "=")
            g <- collapse::GRP(
                idx_obj[valid_v],
                sort = FALSE,
                return.groups = TRUE
            )
            grp <- collapse::gsplit(kv, g)
            obj_vals[g$groups[[1L]]] <- vcapply(
                grp,
                paste,
                collapse = "\x1f",
                use.names = FALSE
            )
        }
    }
    obj_nm <- data.table::fifelse(
        is.na(obj$object_name),
        "",
        trimws(obj$object_name)
    )
    sort(paste(obj$class_id, obj_nm, obj_vals, sep = "\x1e"))
}

job_model_store_ext_fixed_pats <- function() {
    cls <- IDF_EXTERNAL_DEP_CLASSES[order(nchar(IDF_EXTERNAL_DEP_CLASSES))]
    keep <- logical(length(cls))
    for (i in seq_along(cls)) {
        prev <- cls[keep]
        if (!length(prev) || !any(startsWith(cls[[i]], prev))) keep[[i]] <- TRUE
    }
    cls[keep]
}

job_model_store_file_has_ext_class <- function(path) {
    sz <- file.info(path)$size
    if (is.na(sz) || sz <= 0) {
        return(FALSE)
    }
    txt <- readChar(path, nchars = sz, useBytes = TRUE)
    opts <- stringi::stri_opts_fixed(case_insensitive = TRUE)
    for (pat in job_model_store_ext_fixed_pats()) {
        if (stringi::stri_detect_fixed(txt, pat, opts_fixed = opts)) {
            return(TRUE)
        }
    }
    FALSE
}

job_model_store_extract_ext_blocks <- function(lines) {
    if (!length(lines)) {
        return(list(
            ok = TRUE,
            starts = integer(),
            ends = integer(),
            blocks = character()
        ))
    }
    # Bypass raw block caching when PythonPlugin:Instance is present because
    # module resolution depends on PythonPlugin:SearchPaths outside the block.
    if (
        any(stringi::stri_detect_regex(
            lines,
            "^[ \\t]*PythonPlugin:Instance[ \\t]*[,;]",
            case_insensitive = TRUE
        ))
    ) {
        return(list(
            ok = FALSE,
            starts = integer(),
            ends = integer(),
            blocks = character()
        ))
    }
    ext_start_pat <- paste0(
        "^[ \\t]*",
        job_model_store_ext_class_regex(),
        "[ \\t]*[,;]"
    )
    starts <- which(stringi::stri_detect_regex(
        lines,
        ext_start_pat,
        case_insensitive = TRUE
    ))
    if (!length(starts)) {
        return(list(
            ok = TRUE,
            starts = integer(),
            ends = integer(),
            blocks = character()
        ))
    }

    n_lines <- length(lines)
    n_starts <- length(starts)
    ends <- integer(n_starts)
    blocks <- character(n_starts)

    for (m in seq_len(n_starts)) {
        s <- starts[[m]]
        next_s <- if (m < n_starts) starts[[m + 1L]] else n_lines + 1L
        k <- s
        found <- FALSE
        while (k < next_s) {
            code <- sub("!.*$", "", lines[[k]], perl = TRUE)
            if (grepl(";", code, fixed = TRUE)) {
                after <- sub("^[^;]*;", "", code, perl = TRUE)
                if (nzchar(trimws(after))) {
                    return(list(
                        ok = FALSE,
                        starts = integer(),
                        ends = integer(),
                        blocks = character()
                    ))
                }
                found <- TRUE
                break
            }
            k <- k + 1L
        }
        if (!found) {
            return(list(
                ok = FALSE,
                starts = integer(),
                ends = integer(),
                blocks = character()
            ))
        }
        ends[[m]] <- k
        blocks[[m]] <- paste(lines[s:k], collapse = "\n")
    }

    list(ok = TRUE, starts = starts, ends = ends, blocks = blocks)
}

job_model_store_replace_blocks <- function(lines, starts, ends, new_blocks) {
    if (all(lengths(new_blocks) == (ends - starts + 1L))) {
        for (m in seq_along(starts)) {
            lines[starts[[m]]:ends[[m]]] <- new_blocks[[m]]
        }
        return(lines)
    }

    out <- vector("list", 2L * length(starts) + 1L)
    pos <- 1L
    k <- 1L
    for (m in seq_along(starts)) {
        if (starts[[m]] > pos) {
            out[[k]] <- lines[pos:(starts[[m]] - 1L)]
            k <- k + 1L
        }
        out[[k]] <- new_blocks[[m]]
        k <- k + 1L
        pos <- ends[[m]] + 1L
    }
    if (pos <= length(lines)) {
        out[[k]] <- lines[pos:length(lines)]
    }
    unlist(out, use.names = FALSE)
}

job_model_store_copy_ext_files <- function(to_copy, new_dir) {
    run__assert_safe_dir_copy(to_copy, new_dir, "external resource")
    flag <- file.copy(to_copy, new_dir, copy.date = TRUE, overwrite = TRUE)
    if (any(!flag)) {
        abort(paste0(
            "Failed to copy external file into the output directory ",
            surround(new_dir),
            ":\n",
            paste0("  ", to_copy[!flag], collapse = "\n")
        ))
    }
    invisible(TRUE)
}
