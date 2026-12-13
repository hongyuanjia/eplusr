#' @importFrom R6 R6Class
#' @importFrom data.table data.table rbindlist set setDT
NULL

JobModelStore <- R6::R6Class(classname = "JobModelStore", cloneable = FALSE,
    public = list(
        initialize = function(root = NULL, models = NULL, cases = NULL,
                              seed_model_id = NULL, cases_valid = TRUE,
                              invalid_reason = NULL, from_manifest = FALSE) {
            private$m_root <- normalizePath(root %||% tempfile("eplusr-job-model-store-"),
                mustWork = FALSE)
            private$m_model_dir <- file.path(private$m_root, "models")
            if (!dir.exists(private$m_model_dir)) {
                dir.create(private$m_model_dir, recursive = TRUE, showWarnings = FALSE)
            }

            private$m_models <- job_model_store_models(models)
            private$m_cases <- job_model_store_cases(cases)
            private$m_seed_model_id <- seed_model_id
            private$m_cases_valid <- isTRUE(cases_valid)
            private$m_invalid_reason <- invalid_reason

            n_mod <- nrow(private$m_models)
            private$m_ext_resolved <- rep.int(FALSE, n_mod)
            if (n_mod) {
                private$m_next_model_id <- max(private$m_models$model_id) + 1L
                # Snapshot immutable manifest-origin identity before
                # prepare_source_models() or ensure_signatures() can mutate
                # prepared_path or populate lazy MD5 hashes.
                if (isTRUE(from_manifest)) {
                    m_ids <- as.integer(private$m_models$model_id)
                    m_paths <- as.character(private$m_models$prepared_path)
                    m_sigs <- as.character(private$m_models$signature)
                    has_sig <- !is.na(m_sigs) & nzchar(m_sigs)
                    trusted <- logical(n_mod)
                    chk <- which(has_sig & !is.na(m_paths) & nzchar(m_paths) &
                        utils::file_test("-f", m_paths))
                    if (length(chk)) {
                        actual <- unname(tools::md5sum(m_paths[chk]))
                        trusted[chk] <- !is.na(actual) & actual == m_sigs[chk]
                    }
                    private$m_manifest_ids <- m_ids
                    private$m_manifest_paths <- m_paths
                    private$m_manifest_sigs <- m_sigs
                    private$m_manifest_trusted <- trusted
                }
            }
        },

        add_input_model = function(idf, role = "input", name = NULL, sql = TRUE, dict = TRUE) {
            idf <- get_init_idf(idf, sql = sql, dict = dict)
            self$add_model(idf, role = role, name = name, source_path = idf$path(),
                sql = isTRUE(attr(idf, "sql")), dict = isTRUE(attr(idf, "dict")))
        },

        add_model = function(idf, role = "input", name = NULL, source_path = NULL,
                             sql = FALSE, dict = FALSE) {
            if (!is_idf(idf)) abort("'idf' must be an Idf object.", "job_model_store")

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
                dir.create(slots$model_dir[[1L]], recursive = TRUE, showWarnings = FALSE)
            }
            on.exit(if (!committed && dir_created) unlink(slots$model_dir[[1L]], recursive = TRUE), add = TRUE)

            prepared_path <- idf$save(slots$prepared_path[[1L]], overwrite = TRUE, copy_external = FALSE)
            slots$prepared_path[[1L]] <- prepared_path
            priv_idf <- get_priv_env(idf)
            has_ext <- idf_has_external_dep(priv_idf$idd_env(), priv_idf$idf_env())
            id <- self$commit_models(
                slots,
                versions = as.character(idf$version()),
                has_external = has_ext
            )[[1L]]
            committed <- TRUE
            id
        },

        reserve_models = function(names, role = "case", source_paths = NULL,
                                  idf_paths = NULL, sql = TRUE, dict = TRUE) {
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
                job_model_store_filename(nms[[i]], src[[i]], ipaths[[i]], model_ids[[i]])
            })
            model_dirs <- file.path(private$m_model_dir, sprintf("%04d", model_ids))
            prepared_paths <- normalizePath(file.path(model_dirs, fnames), mustWork = FALSE)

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

        commit_models = function(slots, versions, has_external = NULL,
                                 external_resolved = TRUE) {
            n <- length(slots$model_id)
            if (!n) return(integer())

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

            ext_res <- if (length(external_resolved) == 1L && n > 1L) {
                rep.int(isTRUE(external_resolved), n)
            } else {
                as.logical(external_resolved)
            }
            assert_same_len(slots$model_id, ext_res)

            na_time <- as.POSIXct(rep.int(NA_real_, n), origin = "1970-01-01", tz = "UTC")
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
            if (length(private$m_ext_resolved) != n_prev) {
                private$m_ext_resolved <- rep.int(FALSE, n_prev)
            }
            private$m_models <- if (n_prev) {
                rbindlist(list(private$m_models, rows), fill = TRUE)
            } else {
                rows
            }
            private$m_ext_resolved <- c(private$m_ext_resolved, ext_res)
            private$m_next_model_id <- max(private$m_next_model_id, max(slots$model_id) + 1L)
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
            if (identical(saved_fmt, "asis")) saved_fmt <- priv$m_log$save_format

            private$m_seed_model_id <- self$add_model(
                idf_init, role = "seed", name = NULL, source_path = src_path,
                sql = sql_added, dict = dict_added
            )

            # Normalize cached seed's object_order to match the saved file on disk
            # so Seed-Delta Branch 2 has a clean all-zero baseline without re-parsing.
            job_model_store_normalize_seed_order(idf_init, saved_fmt)
            private$m_seed_cache <- idf_init
            private$m_seed_template <- NULL
            private$m_seed_template_key <- NULL

            if (had_cases) {
                self$invalidate_cases("The seed model has been replaced. Regenerate parametric models before running or saving them.")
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
                abort("Unknown model id found when setting job cases.", "job_model_store")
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

        # Re-apply get_init_idf() output settings and external dependency
        # resolution to source-backed input/seed models restored from
        # snapshot = FALSE manifests, storing prepared copies in the temporary
        # store while keeping immutable manifest identity evidence intact.
        prepare_source_models = function() {
            n_mod <- nrow(private$m_models)
            if (!n_mod) return(invisible(self))

            if (length(private$m_ext_resolved) != n_mod) {
                private$m_ext_resolved <- rep.int(FALSE, n_mod)
            }

            roles <- private$m_models$role
            src_paths <- private$m_models$source_path
            prep_paths <- private$m_models$prepared_path

            for (r in seq_len(n_mod)) {
                if (!roles[[r]] %chin% c("input", "seed")) next

                sp <- src_paths[[r]]
                pp <- prep_paths[[r]]
                if (!job_model_store_same_path(pp, sp)) next
                if (!utils::file_test("-f", pp)) next

                mid <- as.integer(private$m_models$model_id[[r]])
                idf_init <- with_silent(get_init_idf(pp, sql = TRUE, dict = TRUE))
                sql_mod <- isTRUE(attr(idf_init, "sql"))
                dict_mod <- isTRUE(attr(idf_init, "dict"))
                priv_idf <- get_priv_env(idf_init)
                has_ext <- idf_has_external_dep(priv_idf$idd_env(), priv_idf$idf_env())

                set(private$m_models, r, "has_external", has_ext)
                if (!sql_mod && !dict_mod && !has_ext) next

                model_dir <- file.path(private$m_model_dir, sprintf("%04d", mid))
                if (!dir.exists(model_dir)) {
                    dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)
                }
                dest <- normalizePath(file.path(model_dir, basename(pp)), mustWork = FALSE)

                saved_fmt <- eplusr_option("save_format")
                if (identical(saved_fmt, "asis")) saved_fmt <- priv_idf$m_log$save_format

                new_prep <- idf_init$save(dest, overwrite = TRUE, copy_external = FALSE)
                new_prep <- normalizePath(new_prep, mustWork = TRUE)

                set(private$m_models, r, "prepared_path", new_prep)
                set(private$m_models, r, "sql", sql_mod)
                set(private$m_models, r, "dict", dict_mod)
                set(private$m_models, r, "has_external", has_ext)
                set(private$m_models, r, "signature", NA_character_)
                set(private$m_models, r, "size", NA_real_)
                set(private$m_models, r, "mtime", as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"))
                private$m_ext_resolved[[r]] <- TRUE

                if (!is.null(private$m_seed_model_id) &&
                    identical(mid, as.integer(private$m_seed_model_id))) {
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
                abort(private$m_invalid_reason %||%
                    "Parametric models are stale. Regenerate them before running or saving.",
                    "param_models_stale")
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
            nrow(private$m_cases) && all(!is.na(private$m_cases$name) & nzchar(private$m_cases$name))
        },

        case_names = function() {
            if (!nrow(private$m_cases)) return(character())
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
            read_idf(row$prepared_path)
        },

        seed_idf = function() {
            if (is.null(private$m_seed_model_id)) {
                abort("No seed model has been stored.", "job_model_store")
            }
            want_ip <- isTRUE(eplusr_option("view_in_ip"))
            if (!is.null(private$m_seed_cache) &&
                !identical(isTRUE(get_priv_env(private$m_seed_cache)$m_log$view_in_ip), want_ip)) {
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
            key <- paste(priv$m_log$uuid, resolved_fmt, isTRUE(eplusr_option("view_in_ip")), sep = "|")
            if (!is.null(private$m_seed_template) && identical(private$m_seed_template_key, key)) {
                return(private$m_seed_template)
            }
            private$m_seed_template <- idf_format_template(seed, format = format)
            private$m_seed_template_key <- key
            private$m_seed_template
        },

        load_seed = function() {
            self$seed_idf()$clone(deep = TRUE)
        },

        load_cases = function() {
            self$assert_cases_valid()
            if (!nrow(private$m_cases)) return(NULL)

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

        model_signature = function(model_id, ensure = TRUE) {
            if (isTRUE(ensure)) private$ensure_signatures(model_id)
            private$model_row(model_id)$signature
        },

        model_has_design_day = function(model_id) {
            if (!is.null(private$m_seed_model_id) &&
                identical(as.integer(model_id), as.integer(private$m_seed_model_id))) {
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

        case_signatures = function(ensure = TRUE) {
            if (!nrow(private$m_cases)) return(character())
            if (isTRUE(ensure)) private$ensure_signatures(private$m_cases$model_id)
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
                if (is.na(path)) path <- self$model_prepared_path(private$m_seed_model_id)
                return(dirname(path))
            }

            if (nrow(private$m_cases)) {
                paths <- self$case_source_paths()
                paths[is.na(paths)] <- self$case_model_paths()[is.na(paths)]
                return(dirname(paths[[1L]]))
            }

            if (!is.null(private$m_seed_model_id)) {
                path <- self$model_source_path(private$m_seed_model_id)
                if (is.na(path)) path <- self$model_prepared_path(private$m_seed_model_id)
                return(dirname(path))
            }

            private$m_root
        },

        materialize_cases = function(paths, copy_external = FALSE) {
            self$assert_cases_valid()
            assert_character(paths, any.missing = FALSE)
            assert_same_len(paths, private$m_cases$model_id)

            paths <- normalizePath(paths, mustWork = FALSE)
            n <- length(paths)
            resources <- vector("list", n)
            if (!n) {
                set(private$m_cases, NULL, "run_path", paths)
                return(list(paths = paths, resources = resources))
            }

            dirs <- unique(dirname(paths))
            miss_dirs <- dirs[!dir.exists(dirs)]
            for (d in miss_dirs) {
                dir.create(d, recursive = TRUE, showWarnings = FALSE)
            }

            keep <- which(!duplicated(paths))
            if (!length(keep)) {
                set(private$m_cases, NULL, "run_path", paths)
                return(list(paths = paths, resources = resources))
            }

            model_ids <- private$m_cases$model_id
            prepared_paths <- self$case_model_paths()

            if (!"has_external" %in% names(private$m_models)) {
                set(private$m_models, NULL, "has_external", NA)
            }
            m_rows <- collapse::fmatch(model_ids[keep], private$m_models$model_id)
            has_ext_keep <- private$m_models$has_external[m_rows]

            # One-time fast fixed-string backfill for legacy reloaded stores
            if (anyNA(has_ext_keep)) {
                miss_rows <- collapse::funique(m_rows[is.na(has_ext_keep)])
                for (r in miss_rows) {
                    val_ext <- job_model_store_file_has_ext_class(private$m_models$prepared_path[[r]])
                    set(private$m_models, r, "has_external", val_ext)
                }
                has_ext_keep <- private$m_models$has_external[m_rows]
            }

            no_ext <- keep[!has_ext_keep]
            yes_ext <- keep[has_ext_keep]
            if (!copy_external) {
                n_mod <- nrow(private$m_models)
                if (length(private$m_ext_resolved) != n_mod) {
                    private$m_ext_resolved <- rep.int(FALSE, n_mod)
                }
                ext_res_keep <- private$m_ext_resolved[m_rows]

                # Models without external dependencies or already saved with
                # resolved absolute external paths copy directly without parsing.
                fast_copy <- keep[!has_ext_keep | ext_res_keep]
                if (length(fast_copy)) {
                    file_copy(prepared_paths[fast_copy], paths[fast_copy])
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
                        new_dir <- normalizePath(dirname(dest_path), mustWork = FALSE)

                        if (isFALSE(private$m_models$has_external[[r_mod]]) ||
                            isTRUE(private$m_ext_resolved[[r_mod]]) ||
                            job_model_store_same_path(dirname(prep_path), dirname(dest_path))) {
                            file_copy(prep_path, dest_path)
                            next
                        }

                        # Reuse rewritten IDF across weather cases sharing the same model_id.
                        mw <- model_written[[mid_key]]
                        if (!is.null(mw) && !any(mw$dep_dirs == new_dir)) {
                            file_copy(mw$written_path, dest_path)
                            next
                        }

                        idf <- self$load_model(mid)
                        priv_idf <- get_priv_env(idf)
                        val <- get_idf_external_deps(priv_idf$idd_env(), priv_idf$idf_env(), dirname(prep_path))
                        if (!nrow(val)) {
                            set(private$m_models, r_mod, "has_external", FALSE)
                            private$m_ext_resolved[[r_mod]] <- TRUE
                            file_copy(prep_path, dest_path)
                            next
                        }

                        std_idx <- which(val$class_name != "PythonPlugin:Instance")
                        if (!length(std_idx) || all(job_model_store_is_abs_path(val$value_chr[std_idx]))) {
                            private$m_ext_resolved[[r_mod]] <- TRUE
                            file_copy(prep_path, dest_path)
                            next
                        }

                        # Resolve relative external dependencies against source_path's
                        # directory when prepared_path lives in a temp store and the
                        # relative file was not resolved into the temp store directory.
                        old_path <- prep_path
                        src_path <- private$m_models$source_path[[r_mod]]
                        if (!all(val$exist[std_idx]) &&
                            !is.na(src_path) && nzchar(src_path) &&
                            dir.exists(dirname(src_path)) &&
                            job_model_store_is_temp_store_path(prep_path, private$m_root)) {
                            old_path <- src_path
                        }
                        fmt <- eplusr_option("save_format")
                        if (identical(fmt, "asis")) fmt <- priv_idf$m_log$save_format
                        save_idf(
                            priv_idf$idd_env(), priv_idf$idf_env(), priv_idf$m_log$order,
                            path = dest_path, in_ip = priv_idf$m_log$view_in_ip,
                            format = fmt, overwrite = TRUE, copy_external = FALSE,
                            oldpath = old_path
                        )
                        if (all(val$exist[std_idx])) {
                            dep_dirs <- unique(normalizePath(dirname(val$path[std_idx]), mustWork = FALSE))
                            if (!any(dep_dirs == new_dir)) {
                                model_written[[mid_key]] <- list(
                                    written_path = dest_path,
                                    dep_dirs = dep_dirs
                                )
                            }
                        }
                    }
                }
            } else {
                if (length(no_ext)) {
                    file_copy(prepared_paths[no_ext], paths[no_ext])
                }
                if (length(yes_ext)) {
                    block_cache <- new.env(hash = TRUE, parent = emptyenv())
                    model_written <- new.env(hash = TRUE, parent = emptyenv())
                    yes_rows <- m_rows[has_ext_keep]

                    for (idx_y in seq_along(yes_ext)) {
                        i <- yes_ext[[idx_y]]
                        r_mod <- yes_rows[[idx_y]]
                        mid <- model_ids[[i]]
                        mid_key <- as.character(mid)
                        prep_path <- prepared_paths[[i]]
                        dest_path <- paths[[i]]
                        new_dir <- normalizePath(dirname(dest_path), mustWork = FALSE)

                        # Re-check in case an earlier case with the same model_id cleared it
                        if (isFALSE(private$m_models$has_external[[r_mod]])) {
                            file_copy(prep_path, dest_path)
                            next
                        }

                        mw <- model_written[[mid_key]]
                        if (!is.null(mw) && !any(mw$dep_dirs == new_dir)) {
                            if (length(mw$to_copy)) {
                                job_model_store_copy_ext_files(mw$to_copy, new_dir)
                            }
                            file_copy(mw$written_path, dest_path)
                            resources[i] <- list(job_model_store_copied_resources(new_dir, mw$to_copy))
                            next
                        }

                        lines <- read_lines(prep_path, trim = FALSE)$string
                        ext_info <- job_model_store_extract_ext_blocks(lines)

                        if (ext_info$ok && !length(ext_info$starts)) {
                            set(private$m_models, r_mod, "has_external", FALSE)
                            file_copy(prep_path, dest_path)
                            next
                        }

                        bkey <- if (ext_info$ok) paste(ext_info$blocks, collapse = "\n\n") else NULL

                        if (!is.null(bkey)) {
                            entry <- job_model_store_block_cache_get(block_cache, bkey)

                            if (!is.null(entry)) {
                                if (isTRUE(entry$empty)) {
                                    set(private$m_models, r_mod, "has_external", FALSE)
                                    file_copy(prep_path, dest_path)
                                    next
                                }
                                if (!is.null(entry$new_blocks) && !any(entry$dep_dirs == new_dir) &&
                                    length(ext_info$starts) == length(entry$new_blocks)) {
                                    job_model_store_copy_ext_files(entry$to_copy, new_dir)
                                    patched <- job_model_store_replace_blocks(
                                        lines, ext_info$starts, ext_info$ends, entry$new_blocks
                                    )
                                    write_lines(patched, dest_path)
                                    resources[i] <- list(job_model_store_copied_resources(new_dir, entry$to_copy))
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
                        val <- get_idf_external_deps(priv_idf$idd_env(), priv_idf$idf_env(), dirname(prep_path))
                        idf$save(dest_path, overwrite = TRUE, copy_external = TRUE)
                        deps <- idf$external_deps()
                        # Keep one resource entry per case; assigning NULL with [[ would delete it.
                        resources[i] <- list(if (length(deps)) deps else NULL)

                        if (!is.null(bkey)) {
                            if (!nrow(val)) {
                                set(private$m_models, r_mod, "has_external", FALSE)
                                job_model_store_block_cache_set(block_cache, bkey, list(empty = TRUE))
                            } else if (all(val$exist) &&
                                       !any(tolower(tools::file_ext(val$path)) == "fmu") &&
                                       all(job_model_store_is_abs_path(val$value_chr))) {
                                dep_dirs <- unique(normalizePath(dirname(val$path), mustWork = FALSE))
                                to_copy <- unique(val$path)
                                if (!any(dep_dirs == new_dir)) {
                                    saved_lines <- read_lines(dest_path, trim = FALSE)$string
                                    saved_ext <- job_model_store_extract_ext_blocks(saved_lines)
                                    if (saved_ext$ok && length(saved_ext$starts) == length(ext_info$starts)) {
                                        new_blocks <- lapply(seq_along(saved_ext$starts), function(k) {
                                            saved_lines[saved_ext$starts[[k]]:saved_ext$ends[[k]]]
                                        })
                                        job_model_store_block_cache_set(block_cache, bkey, list(
                                            empty = FALSE,
                                            dep_dirs = dep_dirs,
                                            to_copy = to_copy,
                                            new_blocks = new_blocks
                                        ))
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

            paths <- normalizePath(paths, mustWork = TRUE)
            set(private$m_cases, NULL, "run_path", paths)
            list(paths = paths, resources = resources)
        },

        snapshot = function(dir, overwrite = FALSE, hash = TRUE) {
            assert_flag(hash)
            dir <- normalizePath(dir, mustWork = FALSE)
            if (dir.exists(dir) && length(list.files(dir, all.files = TRUE, no.. = TRUE)) && !overwrite) {
                abort(sprintf("Job model snapshot directory already exists: %s", surround(dir)),
                    "job_json_file_exists")
            }
            if (!dir.exists(dir) && !dir.create(dir, recursive = TRUE, showWarnings = FALSE)) {
                abort(sprintf("Failed to create job model snapshot directory: %s", surround(dir)),
                    "job_json_dir")
            }

            models <- data.table::copy(private$m_models)
            n_mod <- nrow(models)
            dests <- NULL
            if (n_mod) {
                if (length(private$m_ext_resolved) != n_mod) {
                    private$m_ext_resolved <- rep.int(FALSE, n_mod)
                }
                srcs <- models$prepared_path
                dest_dirs <- file.path(dir, "models", sprintf("%04d", models$model_id))
                u_dirs <- unique(dest_dirs)
                miss_dirs <- u_dirs[!dir.exists(u_dirs)]
                for (d in miss_dirs) {
                    dir.create(d, recursive = TRUE, showWarnings = FALSE)
                }
                dests <- normalizePath(file.path(dest_dirs, basename(srcs)), mustWork = FALSE)

                same <- job_model_store_same_path(srcs, dests)
                has_ext <- if ("has_external" %in% names(models)) models$has_external else rep.int(NA, n_mod)
                is_fast <- (!is.na(has_ext) & !has_ext) | private$m_ext_resolved

                fast_idx <- which(!same & is_fast)
                if (length(fast_idx)) {
                    file_copy(srcs[fast_idx], dests[fast_idx])
                }

                # For models restored from external/run directories that may contain
                # relative external dependencies, resolve and copy those dependencies
                # alongside the snapshotted IDF so the snapshot remains self-contained.
                check_idx <- which(!same & !is_fast)
                for (i in check_idx) {
                    src <- srcs[[i]]
                    dest <- dests[[i]]
                    if (is.na(has_ext[[i]]) && !job_model_store_file_has_ext_class(src)) {
                        set(private$m_models, i, "has_external", FALSE)
                        set(models, i, "has_external", FALSE)
                        private$m_ext_resolved[[i]] <- TRUE
                        file_copy(src, dest)
                        next
                    }

                    idf <- with_silent(read_idf(src))
                    priv_idf <- get_priv_env(idf)
                    val <- get_idf_external_deps(priv_idf$idd_env(), priv_idf$idf_env(), dirname(src))
                    if (!nrow(val)) {
                        set(private$m_models, i, "has_external", FALSE)
                        set(models, i, "has_external", FALSE)
                        private$m_ext_resolved[[i]] <- TRUE
                        file_copy(src, dest)
                        next
                    }

                    std_idx <- which(val$class_name != "PythonPlugin:Instance")
                    has_rel_std <- length(std_idx) > 0L && !all(job_model_store_is_abs_path(val$value_chr[std_idx]))
                    has_local_py <- any(val$class_name == "PythonPlugin:Instance" & val$exist)
                    if (!has_rel_std && !has_local_py) {
                        private$m_ext_resolved[[i]] <- TRUE
                        file_copy(src, dest)
                        next
                    }

                    old_path <- src
                    src_path <- models$source_path[[i]]
                    if (length(std_idx) && !all(val$exist[std_idx]) &&
                        !is.na(src_path) && nzchar(src_path) &&
                        dir.exists(dirname(src_path)) &&
                        job_model_store_is_temp_store_path(src, private$m_root)) {
                        old_path <- src_path
                    }
                    fmt <- eplusr_option("save_format")
                    if (identical(fmt, "asis")) fmt <- priv_idf$m_log$save_format
                    save_idf(
                        priv_idf$idd_env(), priv_idf$idf_env(), priv_idf$m_log$order,
                        path = dest, in_ip = priv_idf$m_log$view_in_ip,
                        format = fmt, overwrite = TRUE, copy_external = TRUE,
                        oldpath = old_path
                    )
                }
            }

            private$finalize_export(models, data.table::copy(private$m_cases), dests, hash = hash)
        },

        # Resolve persistent on-disk file references for active models without
        # copying prepared models into a snapshot directory.
        reference = function(hash = TRUE, model_ids = NULL, result_runs = NULL) {
            assert_flag(hash)
            models <- data.table::copy(private$m_models)
            cases <- data.table::copy(private$m_cases)

            # Retain only active models (seed, active cases, and caller-specified IDs).
            keep_ids <- unique(c(
                private$m_seed_model_id,
                cases$model_id,
                if (!is.null(model_ids)) as.integer(model_ids)
            ))
            keep_ids <- keep_ids[!is.na(keep_ids)]
            if (length(keep_ids)) {
                models <- models[models$model_id %in% keep_ids]
            }

            n_mod <- nrow(models)
            dests <- NULL
            if (n_mod) {
                dests <- rep.int(NA_character_, n_mod)

                # Vectorized manifest-identity lookup for all exported models.
                manifest_idx <- if (length(private$m_manifest_ids)) {
                    collapse::fmatch(models$model_id, private$m_manifest_ids)
                } else {
                    rep.int(NA_integer_, n_mod)
                }

                # Group result-associated run IDF paths by model row index so every
                # materialized case paired with saved results is validated.
                req_by_pos <- vector("list", n_mod)
                if (!is.null(result_runs) && nrow(result_runs)) {
                    pos_r <- collapse::fmatch(result_runs$model_id, models$model_id)
                    ok_r <- !is.na(pos_r)
                    if (any(ok_r)) {
                        g_r <- collapse::GRP(pos_r[ok_r], sort = FALSE, return.groups = TRUE)
                        req_by_pos[g_r$groups[[1L]]] <- collapse::gsplit(result_runs$path[ok_r], g_r)
                    }
                }

                # Group materialized run paths by model row index once for O(1) lookup.
                run_by_pos <- vector("list", n_mod)
                if (nrow(cases)) {
                    valid_rp <- !is.na(cases$run_path) & nzchar(cases$run_path)
                    if (any(valid_rp)) {
                        pos <- collapse::fmatch(cases$model_id[valid_rp], models$model_id)
                        ok_pos <- !is.na(pos)
                        if (any(ok_pos)) {
                            pos_ok <- pos[ok_pos]
                            rp_ok <- cases$run_path[valid_rp][ok_pos]
                            g <- collapse::GRP(pos_ok, sort = FALSE, return.groups = TRUE)
                            run_by_pos[g$groups[[1L]]] <- collapse::gsplit(rp_ok, g)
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
                    if (from_manifest && !isTRUE(private$m_manifest_trusted[[idx_m]])) {
                        next
                    }

                    role <- models$role[[i]]
                    prep_path <- models$prepared_path[[i]]
                    has_ext <- if ("has_external" %in% names(models)) models$has_external[[i]] else NA

                    orig_manifest_path <- if (from_manifest) private$m_manifest_paths[[idx_m]] else NA_character_
                    orig_manifest_sig <- if (from_manifest) private$m_manifest_sigs[[idx_m]] else NA_character_
                    prep_sig <- if (from_manifest) {
                        if (job_model_store_same_path(prep_path, orig_manifest_path)) {
                            orig_manifest_sig
                        } else {
                            NA_character_
                        }
                    } else {
                        models$signature[[i]]
                    }

                    check_cand <- function(cand, is_source) {
                        if (is.na(cand) || !nzchar(cand) || !utils::file_test("-f", cand)) {
                            return(FALSE)
                        }
                        if (job_model_store_is_temp_store_path(cand, private$m_root)) {
                            return(FALSE)
                        }
                        if (from_manifest && job_model_store_same_path(cand, orig_manifest_path)) {
                            if (!identical(unname(tools::md5sum(cand)), orig_manifest_sig)) {
                                return(FALSE)
                            }
                        }
                        job_model_store_candidate_matches(
                            cand, prep_path,
                            is_source = is_source,
                            has_external = has_ext,
                            stored_sig = prep_sig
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
                        sp <- models$source_path[[i]]
                        if (is.na(chosen)) {
                            if (check_cand(sp, is_source = TRUE)) {
                                chosen <- sp
                            }
                        } else if (!isFALSE(has_ext) &&
                                   !is.na(sp) && nzchar(sp) &&
                                   !job_model_store_same_path(chosen, sp) &&
                                   check_cand(sp, is_source = TRUE) &&
                                   job_model_store_prefer_source_for_ext(chosen, sp)) {
                            chosen <- sp
                        }
                    }

                    dests[[i]] <- chosen
                }

                missing_idx <- which(is.na(dests))
                if (length(missing_idx)) {
                    labels <- models$name[missing_idx]
                    no_nm <- is.na(labels) | !nzchar(labels)
                    if (any(no_nm)) {
                        labels[no_nm] <- sprintf("model #%d (%s)",
                            models$model_id[missing_idx[no_nm]],
                            models$role[missing_idx[no_nm]])
                    }
                    abort(paste0(
                        "Cannot save job with `snapshot = FALSE` because ",
                        length(missing_idx), " model(s) have no trustworthy persistent on-disk ",
                        "file matching the stored model: ",
                        collapse_chr(labels), ".\n",
                        "Run or save the job models to disk first, or use `snapshot = TRUE`."
                    ), "job_json_snapshot_required")
                }
            }

            private$finalize_export(models, cases, dests, hash = hash)
        },

        first_prepared_path = function() {
            if (nrow(private$m_cases)) return(self$case_model_paths()[[1L]])
            if (!is.null(private$m_seed_model_id)) return(self$model_prepared_path(private$m_seed_model_id))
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
                if (length(private$m_ext_resolved) != nrow(private$m_models)) {
                    private$m_ext_resolved <- rep.int(FALSE, nrow(private$m_models))
                }
            }
            if (inherits(private$m_cases, "data.table")) {
                private$m_cases <- setDT(private$m_cases)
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
        m_manifest_ids = integer(),
        m_manifest_paths = character(),
        m_manifest_sigs = character(),
        m_manifest_trusted = logical(),

        # Compute normalized file metadata, strip package-managed temporary store
        # paths from exported metadata, and assemble the export payload shared by
        # snapshot() and reference().
        finalize_export = function(models, cases, dests = NULL, hash = TRUE) {
            n_mod <- nrow(models)
            if (n_mod) {
                dests <- normalizePath(dests, mustWork = TRUE)
                info <- file.info(dests)
                sigs <- if (isTRUE(hash)) unname(tools::md5sum(dests)) else rep.int(NA_character_, n_mod)
                if ("source_path" %in% names(models)) {
                    bad_src <- which(job_model_store_is_temp_store_path(models$source_path, private$m_root))
                    if (length(bad_src)) set(models, bad_src, "source_path", NA_character_)
                }
                set(models, NULL, "prepared_path", dests)
                set(models, NULL, "signature", sigs)
                set(models, NULL, "size", as.numeric(info$size))
                set(models, NULL, "mtime", as.POSIXct(info$mtime, tz = "UTC"))
            }

            if (nrow(cases) && "run_path" %in% names(cases)) {
                bad_rp <- which(job_model_store_is_temp_store_path(cases$run_path, private$m_root))
                if (length(bad_rp)) set(cases, bad_rp, "run_path", NA_character_)
            }

            list(
                seed_model_id = private$m_seed_model_id,
                cases_valid = private$m_cases_valid,
                invalid_reason = private$m_invalid_reason,
                models = models,
                cases = cases
            )
        },

        ensure_signatures = function(model_ids = NULL) {
            if (!nrow(private$m_models)) return(invisible(NULL))
            rows <- if (is.null(model_ids)) {
                which(is.na(private$m_models$signature))
            } else {
                idx <- collapse::fmatch(unique(as.integer(model_ids)), private$m_models$model_id)
                idx <- idx[!is.na(idx)]
                idx[is.na(private$m_models$signature[idx])]
            }
            if (!length(rows)) return(invisible(NULL))

            paths <- private$m_models$prepared_path[rows]
            info <- file.info(paths)
            hashes <- unname(tools::md5sum(paths))
            set(private$m_models, rows, "signature", hashes)
            set(private$m_models, rows, "size", as.numeric(info$size))
            set(private$m_models, rows, "mtime", as.POSIXct(info$mtime, tz = "UTC"))
            invisible(NULL)
        },

        model_row = function(model_id) {
            id <- as.integer(model_id)
            row <- private$m_models[private$m_models$model_id == id]
            if (!nrow(row)) abort("Unknown model id.", "job_model_store")
            row[1L]
        },

        case_model_field = function(field) {
            if (!nrow(private$m_cases)) return(character())
            idx <- collapse::fmatch(private$m_cases$model_id, private$m_models$model_id)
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
    if (!"has_external" %in% names(x)) set(x, NULL, "has_external", NA)
    if (!"signature" %in% names(x)) {
        set(x, NULL, "signature", NA_character_)
    } else if (!is.character(x$signature)) {
        set(x, NULL, "signature", as.character(x$signature))
    }
    if ("name" %in% names(x) && !is.character(x$name)) {
        set(x, NULL, "name", as.character(x$name))
    }
    if (!"mtime" %in% names(x)) set(x, NULL, "mtime", as.POSIXct(NA))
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

    if (!"run_path" %in% names(x)) set(x, NULL, "run_path", NA_character_)
    x
}

job_model_store_path <- function(path) {
    if (is.null(path) || is.na(path)) return(NA_character_)
    normalizePath(path, mustWork = FALSE)
}

job_model_store_scalar <- function(x) {
    if (is.null(x) || !length(x) || is.na(x[[1L]])) return(NA_character_)
    as.character(x[[1L]])
}

job_model_store_filename <- function(name, source_path, idf_path, model_id) {
    if (!is.null(name) && length(name) && !is.na(name[[1L]]) && nzchar(name[[1L]])) {
        stem <- make_filename(as.character(name[[1L]]), unique = FALSE)
        return(paste0(stem, ".idf"))
    }

    path <- source_path
    if (is.na(path)) path <- job_model_store_path(idf_path)
    if (!is.na(path)) return(basename(path))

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
            dt_obj$object_id, dt_obj$class_id,
            dt_order = dt_ord, save_format = save_format
        )
        priv$m_log$order <- log_init_order(dt_obj$object_id[p])
    } else {
        priv$m_log$order <- log_init_order()
    }
    priv$m_log$save_format <- save_format
    invisible(idf)
}

job_model_store_copied_resources <- function(new_dir, to_copy) {
    if (!length(to_copy)) return(NULL)
    unique(normalizePath(file.path(new_dir, basename(to_copy)), mustWork = FALSE))
}

job_model_store_block_bucket_key <- function(bkey) {
    if (exists("hash_md5", envir = asNamespace("cli"), inherits = FALSE)) {
        return(cli::hash_md5(bkey))
    }
    n_bytes <- nchar(bkey, type = "bytes")
    n_chars <- nchar(bkey)
    if (n_bytes <= 256L) return(sprintf("%d:%s", n_bytes, bkey))
    sprintf("%d:%s:%s", n_bytes, substr(bkey, 1L, 64L), substr(bkey, n_chars - 63L, n_chars))
}

job_model_store_block_cache_get <- function(cache, bkey) {
    h <- job_model_store_block_bucket_key(bkey)
    bucket <- cache[[h]]
    if (is.null(bucket)) return(NULL)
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
    cls <- IDF_EXTERNAL_DEP_CLASSES[order(nchar(IDF_EXTERNAL_DEP_CLASSES), decreasing = TRUE)]
    paste0("(?:", paste(cls, collapse = "|"), ")")
}

job_model_store_is_abs_path <- function(path) {
    grepl("^(/|[A-Za-z]:[/\\\\]|\\\\\\\\)", path)
}

# Compare two paths after canonical slash and platform case normalization.
job_model_store_same_path <- function(a, b) {
    if (!length(a) || !length(b)) return(logical())
    pa <- normalizePath(a, winslash = "/", mustWork = FALSE)
    pb <- normalizePath(b, winslash = "/", mustWork = FALSE)
    if (is_windows()) {
        pa <- tolower(pa)
        pb <- tolower(pb)
    }
    !is.na(a) & !is.na(b) & nzchar(a) & nzchar(b) & pa == pb
}

# Check whether paths reside inside a given root directory.
job_model_store_is_under <- function(path, root) {
    if (is.null(root) || is.na(root) || !nzchar(root)) {
        return(rep.int(FALSE, length(path)))
    }
    r <- normalizePath(root, winslash = "/", mustWork = FALSE)
    r <- sub("/+$", "", r)
    p <- normalizePath(path, winslash = "/", mustWork = FALSE)
    if (is_windows()) {
        r <- tolower(r)
        p <- tolower(p)
    }
    !is.na(path) & (p == r | startsWith(p, paste0(r, "/")))
}

# Detect paths inside this store's root or any package-managed temporary model
# store (eplusr-job-model-store-* directory segment anywhere in the path, across
# sessions/processes), while allowing independent caller-created fixtures under
# tempdir().
job_model_store_is_temp_store_path <- function(path, own_root = NULL) {
    if (!length(path)) return(logical())
    in_own <- job_model_store_is_under(path, own_root)

    p <- normalizePath(path, winslash = "/", mustWork = FALSE)
    if (is_windows()) {
        p <- tolower(p)
    }

    in_any_store <- grepl("(^|/)eplusr-job-model-store-[^/]+(/|$)", p)
    !is.na(path) & (in_own | in_any_store)
}

# Normalize a path for case-aware identity comparisons.
job_model_store_norm_path <- function(path) {
    p <- normalizePath(path, winslash = "/", mustWork = FALSE)
    if (is_windows()) p <- tolower(p)
    p
}

# Verify that an on-disk candidate IDF still represents the stored model,
# accounting for get_init_idf() output additions on source_path and
# copy_external path rewrites on materialized run_path.
job_model_store_candidate_matches <- function(cand, prep_path, is_source = FALSE,
                                              has_external = NA,
                                              stored_sig = NA_character_) {
    has_prep <- !is.null(prep_path) && !is.na(prep_path) && nzchar(prep_path)
    has_sig <- !is.null(stored_sig) && !is.na(stored_sig) && nzchar(stored_sig)

    if (has_prep && job_model_store_same_path(cand, prep_path)) {
        if (has_sig) return(identical(unname(tools::md5sum(cand)), stored_sig))
        # Never trust an unhashed file against itself solely by size/mtime.
        return(FALSE)
    }

    cand_sig <- unname(tools::md5sum(cand))
    if (has_prep && utils::file_test("-f", prep_path)) {
        prep_actual_sig <- unname(tools::md5sum(prep_path))
        if (has_sig && !identical(prep_actual_sig, stored_sig)) return(FALSE)
        # Byte-identical IDFs in different directories may resolve relative
        # external dependencies to different files; require canonical validation
        # whenever external dependencies may exist across differing directories.
        if (identical(cand_sig, prep_actual_sig) &&
            (isFALSE(has_external) || job_model_store_same_path(dirname(cand), dirname(prep_path)))) {
            return(TRUE)
        }

        if (isTRUE(is_source)) {
            return(job_model_store_idf_matches(prep_path, cand, prepare_cand = TRUE))
        }
        if (!isFALSE(has_external)) {
            return(job_model_store_idf_matches(prep_path, cand, prepare_cand = FALSE))
        }
        return(FALSE)
    }

    if (has_sig) return(identical(cand_sig, stored_sig))
    FALSE
}

# Decide whether a verified source_path should be preferred over a verified
# run_path for snapshot = FALSE portability when the run IDF embeds absolute
# external dependency paths (or unresolved local modules) that break on move
# while source_path preserves relative links.
job_model_store_prefer_source_for_ext <- function(run_path, source_path) {
    tryCatch({
        run_idf <- with_silent(read_idf(run_path))
        src_idf <- with_silent(read_idf(source_path))
        run_priv <- get_priv_env(run_idf)
        src_priv <- get_priv_env(src_idf)

        run_ext <- get_idf_external_deps(run_priv$idd_env(), run_priv$idf_env(), dirname(run_path))
        src_ext <- get_idf_external_deps(src_priv$idd_env(), src_priv$idf_env(), dirname(source_path))
        if (!nrow(run_ext) || !nrow(src_ext)) return(FALSE)

        run_std <- run_ext[class_name != "PythonPlugin:Instance"]
        src_std <- src_ext[class_name != "PythonPlugin:Instance"]
        if (nrow(run_std) && nrow(src_std) &&
            any(job_model_store_is_abs_path(run_std$value_chr)) &&
            any(!job_model_store_is_abs_path(src_std$value_chr))) {
            return(TRUE)
        }

        any(!run_ext$exist) && all(src_ext$exist)
    }, error = function(e) FALSE)
}

# Compare a candidate IDF semantically against the stored prepared IDF.
job_model_store_idf_matches <- function(prep_path, cand_path,
                                        prepare_cand = FALSE) {
    tryCatch({
        prep_idf <- with_silent(read_idf(prep_path))
        cand_idf <- if (isTRUE(prepare_cand)) {
            with_silent(get_init_idf(cand_path, sql = TRUE, dict = TRUE))
        } else {
            with_silent(read_idf(cand_path))
        }
        if (!identical(prep_idf$version(), cand_idf$version())) return(FALSE)

        prep_dir <- dirname(prep_path)
        cand_dir <- dirname(cand_path)

        # First require exact resolved external-dependency paths (following symlinks).
        canon_prep <- job_model_store_canonical_objects(prep_idf, prep_dir, ext_mode = "path")
        canon_cand <- job_model_store_canonical_objects(cand_idf, cand_dir, ext_mode = "path")
        if (identical(canon_prep, canon_cand)) return(TRUE)

        # For materialized run_path candidates (not source_path), allow files copied
        # directly into cand_dir by copy_external = TRUE when basename and MD5 match.
        if (!isTRUE(prepare_cand)) {
            canon_prep_copy <- job_model_store_canonical_objects(
                prep_idf, prep_dir, ext_mode = "copy", is_cand = FALSE
            )
            canon_cand_copy <- job_model_store_canonical_objects(
                cand_idf, cand_dir, ext_mode = "copy", is_cand = TRUE
            )
            if (identical(canon_prep_copy, canon_cand_copy)) return(TRUE)
        }

        FALSE
    }, error = function(e) FALSE)
}

# Build an order- and formatting-independent canonical vector of IDF objects,
# preserving case on string values and resolving external-dependency identities
# according to ext_mode ("path" or "copy").
job_model_store_canonical_objects <- function(idf, base_dir,
                                              ext_mode = c("path", "copy"),
                                              is_cand = FALSE) {
    ext_mode <- match.arg(ext_mode)
    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()
    obj <- idf_env$object
    val <- idf_env$value

    v <- data.table::fifelse(
        !is.na(val$value_num),
        sprintf("%.15g", val$value_num),
        trimws(val$value_chr)
    )
    v[is.na(v)] <- ""

    ext <- get_idf_external_deps(idd_env, idf_env, base_dir)
    if (nrow(ext)) {
        std <- ext$class_name != "PythonPlugin:Instance" & !is.na(ext$exist) & ext$exist
        if (any(std)) {
            ext_std <- ext[std]
            idx <- collapse::fmatch(ext_std$value_id, val$value_id)
            ok <- !is.na(idx)
            if (any(ok)) {
                idx <- idx[ok]
                paths <- ext_std$path[ok]
                norm_paths <- job_model_store_norm_path(paths)

                if (identical(ext_mode, "path")) {
                    v[idx] <- paste0("ext:path:", norm_paths)
                } else {
                    bnames <- basename(norm_paths)
                    hashes <- unname(tools::md5sum(paths))
                    copy_tok <- paste0("ext:copy:", bnames, ":", hashes)
                    if (isTRUE(is_cand)) {
                        in_cand_dir <- job_model_store_same_path(dirname(paths), base_dir)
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
            g <- collapse::GRP(idx_obj[valid_v], sort = FALSE, return.groups = TRUE)
            grp <- collapse::gsplit(kv, g)
            obj_vals[g$groups[[1L]]] <- vcapply(grp, paste, collapse = "\x1f", use.names = FALSE)
        }
    }
    obj_nm <- data.table::fifelse(is.na(obj$object_name), "", trimws(obj$object_name))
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
    if (is.na(sz) || sz <= 0) return(FALSE)
    txt <- readChar(path, nchars = sz, useBytes = TRUE)
    opts <- stringi::stri_opts_fixed(case_insensitive = TRUE)
    for (pat in job_model_store_ext_fixed_pats()) {
        if (stringi::stri_detect_fixed(txt, pat, opts_fixed = opts)) return(TRUE)
    }
    FALSE
}

job_model_store_extract_ext_blocks <- function(lines) {
    if (!length(lines)) {
        return(list(ok = TRUE, starts = integer(), ends = integer(), blocks = character()))
    }
    # Bypass raw block caching when PythonPlugin:Instance is present because
    # module resolution depends on PythonPlugin:SearchPaths outside the block.
    if (any(stringi::stri_detect_regex(lines, "^[ \\t]*PythonPlugin:Instance[ \\t]*[,;]", case_insensitive = TRUE))) {
        return(list(ok = FALSE, starts = integer(), ends = integer(), blocks = character()))
    }
    ext_start_pat <- paste0("^[ \\t]*", job_model_store_ext_class_regex(), "[ \\t]*[,;]")
    starts <- which(stringi::stri_detect_regex(lines, ext_start_pat, case_insensitive = TRUE))
    if (!length(starts)) {
        return(list(ok = TRUE, starts = integer(), ends = integer(), blocks = character()))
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
                    return(list(ok = FALSE, starts = integer(), ends = integer(), blocks = character()))
                }
                found <- TRUE
                break
            }
            k <- k + 1L
        }
        if (!found) {
            return(list(ok = FALSE, starts = integer(), ends = integer(), blocks = character()))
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
    flag <- file.copy(to_copy, new_dir, copy.date = TRUE, overwrite = TRUE)
    if (any(!flag)) {
        abort(paste0("Failed to copy external file into the output directory ",
            surround(new_dir), ":\n",
            paste0("  ", to_copy[!flag], collapse = "\n")
        ))
    }
    invisible(TRUE)
}
