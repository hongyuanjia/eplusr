#' @importFrom R6 R6Class
#' @importFrom data.table data.table rbindlist set setDT
NULL

JobModelStore <- R6::R6Class(classname = "JobModelStore", cloneable = FALSE,
    public = list(
        initialize = function(root = NULL, models = NULL, cases = NULL,
                              seed_model_id = NULL, cases_valid = TRUE,
                              invalid_reason = NULL) {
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

            if (nrow(private$m_models)) {
                private$m_next_model_id <- max(private$m_models$model_id) + 1L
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

        commit_models = function(slots, versions, has_external = NULL) {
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

            private$m_models <- if (nrow(private$m_models)) {
                rbindlist(list(private$m_models, rows), fill = TRUE)
            } else {
                rows
            }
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

            # Normalize only parent directories with native separators so
            # pre-existing destination symlinks are detected before any write.
            paths <- run__unresolved_path(paths)
            n <- length(paths)
            resources <- vector("list", n)
            if (!n) {
                set(private$m_cases, NULL, "run_path", paths)
                return(list(paths = paths, resources = resources))
            }

            model_ids <- private$m_cases$model_id
            prepared_paths <- self$case_model_paths()

            # Validate all source -> destination model mappings before
            # deduplicating or writing any files on disk.
            run__assert_safe_copy(prepared_paths, paths, "input model")

            keep <- which(!duplicated(run__path_key(paths)))
            if (!length(keep)) {
                paths <- normalizePath(paths, mustWork = FALSE)
                set(private$m_cases, NULL, "run_path", paths)
                return(list(paths = paths, resources = resources))
            }

            if (!copy_external) {
                dirs <- unique(dirname(paths))
                miss_dirs <- dirs[!dir.exists(dirs)]
                for (d in miss_dirs) {
                    dir.create(d, recursive = TRUE, showWarnings = FALSE)
                }
                file_copy(prepared_paths[keep], paths[keep])
            } else {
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
                yes_rows <- m_rows[has_ext_keep]

                # Validate original resource source -> destination pairs across
                # cases sharing a directory before writing or copying any case,
                # collecting only lightweight dependency paths so parsed Idf
                # objects are never retained in memory.
                if (length(yes_ext) && length(keep) > 1L) {
                    keep_dir_keys <- run__path_key(dirname(paths[keep]))
                    if (anyDuplicated(keep_dir_keys)) {
                        dup_dir_keys <- unique(keep_dir_keys[duplicated(keep_dir_keys)])
                        yes_dir_keys <- run__path_key(dirname(paths[yes_ext]))
                        shared_yes_pos <- which(yes_dir_keys %chin% dup_dir_keys)
                        if (length(shared_yes_pos)) {
                            shared_dirs <- unique(yes_dir_keys[shared_yes_pos])
                            shared_keep <- keep[keep_dir_keys %chin% shared_dirs]
                            src_chunks <- vector("list", length(shared_yes_pos) + 1L)
                            dst_chunks <- vector("list", length(shared_yes_pos) + 1L)
                            src_chunks[[1L]] <- prepared_paths[shared_keep]
                            dst_chunks[[1L]] <- paths[shared_keep]
                            dep_cache <- new.env(hash = TRUE, parent = emptyenv())
                            for (k in seq_along(shared_yes_pos)) {
                                idx_y <- shared_yes_pos[[k]]
                                i <- yes_ext[[idx_y]]
                                r_mod <- yes_rows[[idx_y]]
                                mid <- model_ids[[i]]
                                prep_path <- prepared_paths[[i]]
                                new_dir <- dirname(paths[[i]])

                                lines <- read_lines(prep_path, trim = FALSE)$string
                                ext_info <- job_model_store_extract_ext_blocks(lines)
                                if (ext_info$ok && !length(ext_info$starts)) {
                                    set(private$m_models, r_mod, "has_external", FALSE)
                                    next
                                }
                                bkey <- if (ext_info$ok) paste(ext_info$blocks, collapse = "\n\n") else NULL
                                cached <- if (!is.null(bkey)) job_model_store_block_cache_get(dep_cache, bkey) else NULL
                                if (!is.null(cached)) {
                                    if (isTRUE(cached$empty)) {
                                        set(private$m_models, r_mod, "has_external", FALSE)
                                        next
                                    }
                                    dep_src <- cached$dep_src
                                } else {
                                    idf <- self$load_model(mid)
                                    priv_idf <- get_priv_env(idf)
                                    val <- get_idf_external_deps(
                                        priv_idf$idd_env(),
                                        priv_idf$idf_env(),
                                        dirname(prep_path)
                                    )
                                    if (!nrow(val)) {
                                        set(private$m_models, r_mod, "has_external", FALSE)
                                        if (!is.null(bkey)) {
                                            job_model_store_block_cache_set(dep_cache, bkey, list(empty = TRUE))
                                        }
                                        next
                                    }
                                    dep_src <- unique(c(
                                        val$path[val$exist],
                                        unlist(attr(val, "extra"), use.names = FALSE)
                                    ))
                                    dep_src <- dep_src[
                                        !is.na(dep_src) & nzchar(dep_src) & file.exists(dep_src)
                                    ]
                                    if (!is.null(bkey) &&
                                        all(val$exist) &&
                                        !any(tolower(tools::file_ext(val$path)) == "fmu") &&
                                        all(job_model_store_is_abs_path(val$value_chr))) {
                                        job_model_store_block_cache_set(dep_cache, bkey, list(
                                            empty = FALSE,
                                            dep_src = dep_src
                                        ))
                                    }
                                }
                                if (length(dep_src)) {
                                    src_chunks[[k + 1L]] <- dep_src
                                    dst_chunks[[k + 1L]] <- file.path(new_dir, basename(dep_src))
                                }
                            }
                            all_src <- unlist(src_chunks, use.names = FALSE)
                            all_dst <- unlist(dst_chunks, use.names = FALSE)
                            if (length(all_src)) {
                                run__assert_safe_copy(all_src, all_dst, "input or resource")
                            }
                        }
                    }
                }

                dirs <- unique(dirname(paths))
                miss_dirs <- dirs[!dir.exists(dirs)]
                for (d in miss_dirs) {
                    dir.create(d, recursive = TRUE, showWarnings = FALSE)
                }

                if (length(no_ext)) {
                    file_copy(prepared_paths[no_ext], paths[no_ext])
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

            paths <- normalizePath(paths, mustWork = FALSE)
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
            if (n_mod) {
                srcs <- models$prepared_path
                dest_dirs <- file.path(dir, "models", sprintf("%04d", models$model_id))
                u_dirs <- unique(dest_dirs)
                miss_dirs <- u_dirs[!dir.exists(u_dirs)]
                for (d in miss_dirs) {
                    dir.create(d, recursive = TRUE, showWarnings = FALSE)
                }
                dests <- normalizePath(file.path(dest_dirs, basename(srcs)), mustWork = FALSE)
                file_copy(srcs, dests)
                info <- file.info(dests)
                sigs <- if (isTRUE(hash)) unname(tools::md5sum(dests)) else rep.int(NA_character_, n_mod)
                set(models, NULL, "prepared_path", dests)
                set(models, NULL, "signature", sigs)
                set(models, NULL, "size", as.numeric(info$size))
                set(models, NULL, "mtime", as.POSIXct(info$mtime, tz = "UTC"))
            }

            list(
                seed_model_id = private$m_seed_model_id,
                cases_valid = private$m_cases_valid,
                invalid_reason = private$m_invalid_reason,
                models = models,
                cases = data.table::copy(private$m_cases)
            )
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

job_model_store_cases <- function(x = NULL) {
    if (is.null(x)) {
        return(data.table(
            case_index = integer(),
            model_id = integer(),
            name = character(),
            run_path = character()
        ))
    }

    x <- setDT(x)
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
    run__assert_safe_dir_copy(to_copy, new_dir, "external resource")
    flag <- file.copy(to_copy, new_dir, copy.date = TRUE, overwrite = TRUE)
    if (any(!flag)) {
        abort(paste0("Failed to copy external file into the output directory ",
            surround(new_dir), ":\n",
            paste0("  ", to_copy[!flag], collapse = "\n")
        ))
    }
    invisible(TRUE)
}
