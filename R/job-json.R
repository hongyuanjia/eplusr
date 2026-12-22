#' @include standalone-schema.R
NULL

#' Save and Read EnergyPlus Job Manifests
#'
#' `save_job()` writes a JSON manifest for an [EplusJob], [EplusGroupJob], or
#' [ParametricJob]. `read_job()` reads that manifest, validates its structure,
#' verifies saved output file metadata, and restores the job object so existing
#' simulation outputs can be collected.
#'
#' The JSON manifest stores references to input and output files instead of
#' embedding EnergyPlus files. By default, paths sharing a filesystem root with
#' the manifest directory are stored as portable relative paths using `/`
#' separators so a project directory can be moved together, while host-local
#' EnergyPlus executable paths are omitted.
#' EnergyPlus result files are also recorded with file size, modification time,
#' and a checksum when available. These file metadata are informational and do
#' not prevent `read_job()` from restoring the job object if files have been
#' removed.
#'
#' @section Model snapshots:
#' By default (`snapshot = TRUE`), the manifest copies prepared models from the
#' internal model store into a `<stem>_files/model_store/` directory beside the
#' manifest for [EplusJob], [EplusGroupJob], and [ParametricJob]. When
#' `snapshot = FALSE`, no snapshot directory is created and the manifest instead
#' references only persistent on-disk model paths (`run_path` or `source_path`),
#' avoiding redundant IDF copies when external workflows already track the input
#' or materialized models. Candidate files are validated against the stored
#' model before being referenced; package-managed temporary model stores
#' (including those of other jobs or processes) are never referenced, and
#' unmaterialized parametric cases restored from a prior `snapshot = TRUE`
#' manifest cannot be re-saved with `snapshot = FALSE` until materialized on
#' disk (whereas an existing on-disk IDF explicitly supplied as an input or seed
#' `source_path` may be referenced). Overwriting a prior `snapshot = TRUE`
#' manifest with `snapshot = FALSE` leaves any existing `<stem>_files/`
#' directory untouched.
#' For [ParametricJob], arbitrary R measure functions passed to
#' `$apply_measure()` are not serialized; the restored job uses the stored or
#' referenced model files and case data.
#'
#' @param x An [EplusJob], [EplusGroupJob], or [ParametricJob].
#' @param path A JSON file path. If `NULL`, a default file name is used in the
#'   input model directory.
#' @param overwrite Whether an existing manifest, and any generated
#'   [ParametricJob] model snapshots, may be overwritten.
#' @param relative Whether paths sharing a filesystem root with the manifest
#'   directory (or `root`, when supplied) should be written as relative paths
#'   using `/` separators (and host-local EnergyPlus executable paths omitted
#'   for portability).
#' @param hash Whether to compute checksums for saved model files (model
#'   signatures) and existing EnergyPlus result files. When `FALSE`, file size
#'   and modification time are still recorded so `read_job()` falls back to
#'   metadata-only verification, and restored jobs cannot subsequently be
#'   re-saved with `snapshot = FALSE` until freshly re-run because
#'   cryptographic model identity signatures are unavailable.
#' @param snapshot Whether to copy prepared models into a
#'   `<stem>_files/model_store/` directory beside the manifest. When `FALSE`,
#'   the manifest references verified persistent on-disk model paths (`run_path`
#'   or `source_path`) instead of creating a snapshot directory, and errors if
#'   any active model lacks a trustworthy persistent on-disk file (for example,
#'   unmaterialized parametric models, models from temporary stores, or
#'   overwritten output directories). Overwriting an earlier snapshot manifest
#'   with `snapshot = FALSE` does not delete existing `<stem>_files/`
#'   directories.
#' @param root Optional directory path used as the base directory for relative
#'   paths when `relative = TRUE`. When `NULL` (default), paths are encoded
#'   relative to the manifest directory (`dirname(path)`). When supplied, `root`
#'   must exist and paths in the manifest are encoded relative to `root`, while
#'   `paths_relative_to` stores the relative offset from `dirname(path)` to
#'   `root` so relocating the project tree still resolves every path cleanly.
#'   Ignored when `relative = FALSE`.
#' @param validate Whether to validate the JSON manifest against eplusr's job
#'   manifest schema before restoring the object.
#' @param verify How to handle saved model or EnergyPlus result files whose
#'   current checksum or metadata no longer match the manifest. `"warn"`
#'   restores the job and emits a warning, `"error"` stops, and `"ignore"` skips
#'   the check.
#'
#' @return `save_job()` invisibly returns the manifest path. `read_job()` returns
#'   an [EplusJob], [EplusGroupJob], or [ParametricJob].
#'
#' @examples
#' \dontrun{
#' job <- eplus_job(path_idf, path_epw)
#' job$run(echo = FALSE)
#'
#' path <- save_job(job, tempfile(fileext = ".json"))
#' restored <- read_job(path)
#' restored$status()
#' }
#'
#' @export
save_job <- function(
    x,
    path = NULL,
    overwrite = FALSE,
    relative = TRUE,
    hash = TRUE,
    snapshot = TRUE,
    root = NULL
) {
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(relative)
    checkmate::assert_flag(hash)
    checkmate::assert_flag(snapshot)
    checkmate::assert_string(root, min.chars = 1L, null.ok = TRUE)
    if (!is.null(root) && isTRUE(relative)) {
        checkmate::assert_directory_exists(root, "r")
    }

    if (!job_json_is_supported_job(x)) {
        abort(
            "'x' must be an EplusJob, EplusGroupJob, or ParametricJob object.",
            "job_json_invalid_object"
        )
    }

    status <- x$status()
    if (isTRUE(status$alive)) {
        abort(
            "Cannot save a job while its simulation is still running.",
            "job_json_running"
        )
    }

    priv <- get_priv_env(x)
    if (inherits(priv$m_job, "process") || inherits(priv$m_job, "r_process")) {
        abort(
            "Cannot save unretrieved background process state. Please call `$status()` after it finishes and try again.",
            "job_json_process"
        )
    }

    if (is.null(path)) {
        path <- job_json_default_path(x)
    } else {
        checkmate::assert_string(path, min.chars = 1L)
        path <- normalizePath(path, mustWork = FALSE)
    }

    if (file.exists(path) && !overwrite) {
        abort(
            sprintf("File already exists: %s", surround(path)),
            "job_json_file_exists"
        )
    }

    dir <- dirname(path)
    if (
        !dir.exists(dir) &&
            !dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    ) {
        abort(
            sprintf("Failed to create output directory: %s", surround(dir)),
            "job_json_dir"
        )
    }

    manifest <- job_json_manifest(
        x,
        path,
        overwrite = overwrite,
        relative = relative,
        hash = hash,
        snapshot = snapshot,
        root = root
    )
    job_json_validate_manifest(manifest)

    jsonlite::write_json(
        manifest,
        path,
        pretty = TRUE,
        auto_unbox = TRUE,
        null = "null",
        na = "null"
    )

    invisible(path)
}

#' @rdname save_job
#' @export
read_job <- function(
    path,
    validate = TRUE,
    verify = c("warn", "error", "ignore")
) {
    checkmate::assert_file_exists(path, "r", "json")
    checkmate::assert_flag(validate)
    verify <- match.arg(verify)

    path <- normalizePath(path, mustWork = TRUE)
    manifest <- jsonlite::fromJSON(
        path,
        simplifyVector = FALSE,
        simplifyDataFrame = FALSE,
        simplifyMatrix = FALSE
    )

    if (validate) {
        job_json_validate_manifest(manifest)
    }

    base <- dirname(path)
    rel <- job_json_get(manifest, "paths_relative_to")
    if (!is.null(rel)) {
        base <- job_json_decode_path(rel, base)
    }

    model_status <- job_json_verify_files(manifest, base, verify)

    kind <- job_json_scalar_character(manifest$kind)
    switch(
        kind,
        EplusJob = job_json_restore_eplus_job(
            manifest,
            base,
            model_status = model_status
        ),
        EplusGroupJob = job_json_restore_group_job(
            manifest,
            base,
            model_status = model_status
        ),
        ParametricJob = job_json_restore_parametric_job(
            manifest,
            base,
            model_status = model_status
        ),
        abort(
            sprintf("Unsupported job manifest kind: %s", surround(kind)),
            "job_json_kind"
        )
    )
}

JOB_JSON_FORMAT <- "eplusr-job"
JOB_JSON_MANIFEST_VERSION <- 2L

job_json_schema <- function(root) {
    schema_flatten(schema_read(paste0(
        '{"version":"1.0.0","$defs":',
        JOB_JSON_SCHEMA_DEFS,
        ',',
        root,
        '}'
    )))
}

JOB_JSON_SCHEMA_DEFS <- '{
  "nullable_string": {
    "check": { "kind": "string", "min.chars": 1, "null.ok": true, "na.ok": true }
  },
  "string_vector": {
    "any": [
      { "check": { "kind": "character", "any.missing": true, "null.ok": true } },
      {
        "check": { "kind": "list", "null.ok": true },
        "keys": { "type": "unnamed" },
        "rest": { "$ref": "#/$defs/nullable_string" }
      }
    ]
  },
  "flag_or_null": {
    "check": { "kind": "flag", "null.ok": true }
  },
  "logical_vector": {
    "any": [
      { "check": { "kind": "logical", "null.ok": true } },
      {
        "check": { "kind": "list", "null.ok": true },
        "keys": { "type": "unnamed" },
        "rest": { "$ref": "#/$defs/flag_or_null" }
      }
    ]
  },
  "text_or_array": {
    "any": [
      { "check": { "kind": "character", "any.missing": true, "null.ok": true } },
      { "check": { "kind": "list", "null.ok": true } }
    ]
  },
  "generic_rows": {
    "check": { "kind": "list", "null.ok": true }
  },
  "weather_case_row": {
    "check": { "kind": "list" },
    "keys": {
      "type": "unique",
      "must.include": ["weather_index", "weather_case", "epw"],
      "subset.of": ["weather_index", "weather_case", "epw"]
    },
    "fields": {
      "weather_index": { "check": { "kind": "int", "lower": 1 } },
      "weather_case": { "check": { "kind": "string", "min.chars": 1 } },
      "epw": { "$ref": "#/$defs/nullable_string" }
    }
  },
  "weather_cases": {
    "check": { "kind": "list", "null.ok": true },
    "keys": { "type": "unnamed" },
    "rest": { "$ref": "#/$defs/weather_case_row" }
  },
  "parametric_model_case_row": {
    "check": { "kind": "list" },
    "keys": {
      "type": "unique",
      "must.include": ["model_index", "model_id", "model_case"],
      "subset.of": ["model_index", "model_id", "model_case"]
    },
    "fields": {
      "model_index": { "check": { "kind": "int", "lower": 1 } },
      "model_id": { "check": { "kind": "int", "lower": 1 } },
      "model_case": { "check": { "kind": "string", "min.chars": 1 } }
    }
  },
  "parametric_model_cases": {
    "check": { "kind": "list", "null.ok": true },
    "keys": { "type": "unnamed" },
    "rest": { "$ref": "#/$defs/parametric_model_case_row" }
  },
  "parametric_run_case_row": {
    "check": { "kind": "list" },
    "keys": {
      "type": "unique",
      "must.include": [
        "index", "case", "model_index", "model_case",
        "weather_index", "weather_case", "epw"
      ]
    },
    "fields": {
      "index": { "check": { "kind": "int", "lower": 1 } },
      "case": { "check": { "kind": "string", "min.chars": 1 } },
      "model_index": { "check": { "kind": "int", "lower": 1 } },
      "model_case": { "check": { "kind": "string", "min.chars": 1 } },
      "weather_index": { "check": { "kind": "int", "lower": 1 } },
      "weather_case": { "check": { "kind": "string", "min.chars": 1 } },
      "epw": { "$ref": "#/$defs/nullable_string" }
    }
  },
  "parametric_run_cases": {
    "check": { "kind": "list", "null.ok": true },
    "keys": { "type": "unnamed" },
    "rest": { "$ref": "#/$defs/parametric_run_case_row" }
  },
  "result_file": {
    "check": { "kind": "list", "null.ok": true },
    "rest": { "$ref": "#/$defs/text_or_array" }
  },
  "model_external_dep": {
    "check": { "kind": "list" },
    "keys": {
      "type": "unique",
      "must.include": ["raw", "path"],
      "subset.of": ["raw", "path"]
    },
    "fields": {
      "raw": { "check": { "kind": "string", "min.chars": 1 } },
      "path": { "check": { "kind": "string", "min.chars": 1 } }
    }
  },
  "model_external_deps": {
    "check": { "kind": "list", "null.ok": true },
    "keys": { "type": "unnamed" },
    "rest": { "$ref": "#/$defs/model_external_dep" }
  },
  "model_store_model": {
    "check": { "kind": "list" },
    "keys": {
      "type": "unique",
      "must.include": [
        "model_id", "role", "name", "source_path", "prepared_path",
        "version", "sql", "dict", "signature", "size", "mtime"
      ],
      "subset.of": [
        "model_id", "role", "name", "source_path", "prepared_path",
        "version", "sql", "dict", "has_external", "external_deps",
        "trusted", "signature", "size", "mtime"
      ]
    },
    "fields": {
      "model_id": { "check": { "kind": "int", "lower": 1 } },
      "role": {
        "check": {
          "kind": "choice",
          "choices": ["input", "seed", "case"]
        }
      },
      "name": { "$ref": "#/$defs/nullable_string" },
      "source_path": { "$ref": "#/$defs/nullable_string" },
      "prepared_path": { "check": { "kind": "string", "min.chars": 1 } },
      "version": { "check": { "kind": "string", "min.chars": 1 } },
      "sql": { "check": { "kind": "flag" } },
      "dict": { "check": { "kind": "flag" } },
      "has_external": { "$ref": "#/$defs/flag_or_null" },
      "external_deps": { "$ref": "#/$defs/model_external_deps" },
      "trusted": { "$ref": "#/$defs/flag_or_null" },
      "signature": { "$ref": "#/$defs/nullable_string" },
      "size": { "check": { "kind": "number", "lower": 0 } },
      "mtime": { "$ref": "#/$defs/nullable_string" }
    }
  },
  "model_store_case": {
    "check": { "kind": "list" },
    "keys": {
      "type": "unique",
      "must.include": ["case_index", "model_id", "name", "run_path"],
      "subset.of": ["case_index", "model_id", "name", "run_path"]
    },
    "fields": {
      "case_index": { "check": { "kind": "int", "lower": 1 } },
      "model_id": { "check": { "kind": "int", "lower": 1 } },
      "name": { "$ref": "#/$defs/nullable_string" },
      "run_path": { "$ref": "#/$defs/nullable_string" }
    }
  },
  "model_store": {
    "check": { "kind": "list" },
    "keys": {
      "type": "unique",
      "must.include": [
        "version", "seed_model_id", "cases_valid", "invalid_reason",
        "models", "cases"
      ],
      "subset.of": [
        "version", "seed_model_id", "cases_valid", "invalid_reason",
        "models", "cases"
      ]
    },
    "fields": {
      "version": { "check": { "kind": "int", "lower": 1, "upper": 1 } },
      "seed_model_id": { "check": { "kind": "int", "lower": 1, "null.ok": true } },
      "cases_valid": { "check": { "kind": "flag" } },
      "invalid_reason": { "$ref": "#/$defs/nullable_string" },
      "models": {
        "check": { "kind": "list", "min.len": 1 },
        "keys": { "type": "unnamed" },
        "rest": { "$ref": "#/$defs/model_store_model" }
      },
      "cases": {
        "check": { "kind": "list" },
        "keys": { "type": "unnamed" },
        "rest": { "$ref": "#/$defs/model_store_case" }
      }
    }
  },
  "model_store_with_cases": {
    "all": [
      { "$ref": "#/$defs/model_store" },
      {
        "check": { "kind": "list" },
        "fields": {
          "cases": {
            "check": { "kind": "list", "min.len": 1 },
            "keys": { "type": "unnamed" },
            "rest": { "$ref": "#/$defs/model_store_case" }
          }
        }
      }
    ]
  },
  "model_store_seeded": {
    "all": [
      { "$ref": "#/$defs/model_store" },
      {
        "check": { "kind": "list" },
        "fields": {
          "seed_model_id": { "check": { "kind": "int", "lower": 1 } }
        }
      }
    ]
  },
  "result_file_record": {
    "check": { "kind": "list" },
    "keys": {
      "type": "unique",
      "must.include": [
        "type", "index", "path", "exists", "size", "mtime",
        "hash_algorithm", "hash"
      ],
      "subset.of": [
        "type", "index", "path", "exists", "size", "mtime",
        "hash_algorithm", "hash"
      ]
    },
    "fields": {
      "type": { "$ref": "#/$defs/nullable_string" },
      "index": { "check": { "kind": "int", "lower": 1, "null.ok": true } },
      "path": { "$ref": "#/$defs/nullable_string" },
      "exists": { "check": { "kind": "flag" } },
      "size": { "check": { "kind": "number", "lower": 0, "null.ok": true } },
      "mtime": { "$ref": "#/$defs/nullable_string" },
      "hash_algorithm": { "$ref": "#/$defs/nullable_string" },
      "hash": { "$ref": "#/$defs/nullable_string" }
    }
  },
  "result_file_info": {
    "check": { "kind": "list", "null.ok": true },
    "keys": { "type": "unnamed" },
    "rest": { "$ref": "#/$defs/result_file_record" }
  },
  "energyplus_result": {
    "check": { "kind": "list" },
    "keys": {
      "type": "unique",
      "must.include": [
        "version", "energyplus", "start_time", "end_time",
        "exit_status", "output_dir", "file", "file_info", "run"
      ],
      "subset.of": [
        "version", "energyplus", "start_time", "end_time",
        "exit_status", "output_dir", "file", "file_info", "run"
      ]
    },
    "fields": {
      "version": { "$ref": "#/$defs/nullable_string" },
      "energyplus": { "$ref": "#/$defs/nullable_string" },
      "start_time": { "$ref": "#/$defs/nullable_string" },
      "end_time": { "$ref": "#/$defs/nullable_string" },
      "exit_status": { "check": { "kind": "int", "null.ok": true } },
      "output_dir": { "$ref": "#/$defs/nullable_string" },
      "file": { "$ref": "#/$defs/result_file" },
      "file_info": { "$ref": "#/$defs/result_file_info" },
      "run": { "$ref": "#/$defs/generic_rows" }
    }
  },
  "energyplus_result_nullable": {
    "any": [
      { "check": { "kind": "null" } },
      { "$ref": "#/$defs/energyplus_result" }
    ]
  },
  "job_row": {
    "check": { "kind": "list" },
    "keys": {
      "type": "unique",
      "must.include": [
        "index", "status", "model", "weather", "output_dir",
        "energyplus_exe", "annual", "design_day", "resources",
        "exit_status", "start_time", "end_time", "stdout", "stderr",
        "result"
      ],
      "subset.of": [
        "index", "status", "model", "weather", "output_dir",
        "energyplus_exe", "annual", "design_day", "resources",
        "exit_status", "start_time", "end_time", "stdout", "stderr",
        "result", "callback_error"
      ]
    },
    "fields": {
      "index": { "check": { "kind": "int", "lower": 1 } },
      "status": { "$ref": "#/$defs/nullable_string" },
      "model": { "$ref": "#/$defs/nullable_string" },
      "weather": { "$ref": "#/$defs/nullable_string" },
      "output_dir": { "$ref": "#/$defs/nullable_string" },
      "energyplus_exe": { "$ref": "#/$defs/nullable_string" },
      "annual": { "check": { "kind": "flag" } },
      "design_day": { "check": { "kind": "flag" } },
      "resources": { "$ref": "#/$defs/string_vector" },
      "exit_status": { "check": { "kind": "int", "null.ok": true } },
      "start_time": { "$ref": "#/$defs/nullable_string" },
      "end_time": { "$ref": "#/$defs/nullable_string" },
      "stdout": { "$ref": "#/$defs/text_or_array" },
      "stderr": { "$ref": "#/$defs/text_or_array" },
      "result": { "$ref": "#/$defs/energyplus_result_nullable" },
      "callback_error": { "$ref": "#/$defs/nullable_string" }
    }
  },
  "group_run": {
    "any": [
      { "check": { "kind": "null" } },
      {
        "check": { "kind": "list" },
        "keys": {
          "type": "unique",
          "must.include": ["options", "jobs"],
          "subset.of": ["options", "jobs"]
        },
        "fields": {
          "options": { "check": { "kind": "list", "null.ok": true } },
          "jobs": {
            "check": { "kind": "list", "null.ok": true },
            "keys": { "type": "unnamed" },
            "rest": { "$ref": "#/$defs/job_row" }
          }
        }
      }
    ]
  }
}'

SCHEMA_EPLUS_JOB_MANIFEST <- job_json_schema(
    '
  "check": { "kind": "list" },
  "keys": {
    "type": "unique",
    "must.include": [
      "format", "manifest_version", "kind", "package_version",
      "created_at", "paths_relative_to", "inputs", "log", "run"
    ],
    "subset.of": [
      "format", "manifest_version", "kind", "package_version",
      "created_at", "paths_relative_to", "inputs", "log", "run",
      "parametric"
    ]
  },
  "fields": {
    "format": {
      "check": { "kind": "choice", "choices": ["eplusr-job"] }
    },
    "manifest_version": {
      "check": { "kind": "int", "lower": 1 }
    },
    "kind": {
      "check": {
        "kind": "choice",
        "choices": ["EplusJob", "EplusGroupJob", "ParametricJob"]
      }
    },
    "package_version": {
      "check": { "kind": "string", "min.chars": 1 }
    },
    "created_at": {
      "check": { "kind": "string", "min.chars": 1 }
    },
    "paths_relative_to": {
      "check": { "kind": "string", "min.chars": 1, "null.ok": true }
    },
    "inputs": { "check": { "kind": "list" } },
    "log": { "check": { "kind": "list" } },
    "run": {
      "any": [
        { "check": { "kind": "null" } },
        { "check": { "kind": "list" } }
      ]
    },
    "parametric": { "check": { "kind": "list", "null.ok": true } }
  }
'
)

SCHEMA_EPLUS_JOB_MANIFEST_EPLUS <- job_json_schema(
    '
  "check": { "kind": "list" },
  "keys": {
    "type": "unique",
    "must.include": [
      "format", "manifest_version", "kind", "package_version",
      "created_at", "paths_relative_to", "inputs", "log", "run"
    ],
    "subset.of": [
      "format", "manifest_version", "kind", "package_version",
      "created_at", "paths_relative_to", "inputs", "log", "run"
    ]
  },
  "fields": {
    "kind": { "check": { "kind": "choice", "choices": ["EplusJob"] } },
    "inputs": {
      "check": { "kind": "list" },
      "keys": {
        "type": "unique",
        "must.include": ["model_store", "epw"],
        "subset.of": ["model_store", "epw"]
      },
      "fields": {
        "model_store": { "$ref": "#/$defs/model_store_with_cases" },
        "epw": { "$ref": "#/$defs/nullable_string" }
      }
    },
    "log": {
      "check": { "kind": "list" },
      "keys": {
        "type": "unique",
        "must.include": [
          "uuid", "seed_uuid", "unsaved", "start_time", "end_time", "killed"
        ],
        "subset.of": [
          "uuid", "seed_uuid", "unsaved", "start_time", "end_time", "killed"
        ]
      },
      "fields": {
        "uuid": { "$ref": "#/$defs/nullable_string" },
        "seed_uuid": { "$ref": "#/$defs/nullable_string" },
        "unsaved": { "$ref": "#/$defs/logical_vector" },
        "start_time": { "$ref": "#/$defs/nullable_string" },
        "end_time": { "$ref": "#/$defs/nullable_string" },
        "killed": { "$ref": "#/$defs/flag_or_null" }
      }
    },
    "run": { "$ref": "#/$defs/energyplus_result_nullable" }
  }
'
)

SCHEMA_EPLUS_JOB_MANIFEST_GROUP <- job_json_schema(
    '
  "check": { "kind": "list" },
  "keys": {
    "type": "unique",
    "must.include": [
      "format", "manifest_version", "kind", "package_version",
      "created_at", "paths_relative_to", "inputs", "log", "run"
    ],
    "subset.of": [
      "format", "manifest_version", "kind", "package_version",
      "created_at", "paths_relative_to", "inputs", "log", "run"
    ]
  },
  "fields": {
    "kind": { "check": { "kind": "choice", "choices": ["EplusGroupJob"] } },
    "inputs": {
      "check": { "kind": "list" },
      "keys": {
        "type": "unique",
        "must.include": ["model_store", "epws"],
        "subset.of": ["model_store", "epws"]
      },
      "fields": {
        "model_store": { "$ref": "#/$defs/model_store_with_cases" },
        "epws": { "$ref": "#/$defs/string_vector" }
      }
    },
    "log": {
      "check": { "kind": "list" },
      "keys": {
        "type": "unique",
        "must.include": [
          "uuid", "idf_uuid", "unsaved", "start_time", "end_time", "killed"
        ],
        "subset.of": [
          "uuid", "idf_uuid", "unsaved", "start_time", "end_time", "killed"
        ]
      },
      "fields": {
        "uuid": { "$ref": "#/$defs/nullable_string" },
        "idf_uuid": { "$ref": "#/$defs/string_vector" },
        "unsaved": { "$ref": "#/$defs/logical_vector" },
        "start_time": { "$ref": "#/$defs/nullable_string" },
        "end_time": { "$ref": "#/$defs/nullable_string" },
        "killed": { "$ref": "#/$defs/flag_or_null" }
      }
    },
    "run": { "$ref": "#/$defs/group_run" }
  }
'
)

SCHEMA_EPLUS_JOB_MANIFEST_PARAMETRIC <- job_json_schema(
    '
  "check": { "kind": "list" },
  "keys": {
    "type": "unique",
    "must.include": [
      "format", "manifest_version", "kind", "package_version",
      "created_at", "paths_relative_to", "inputs", "log", "run",
      "parametric"
    ],
    "subset.of": [
      "format", "manifest_version", "kind", "package_version",
      "created_at", "paths_relative_to", "inputs", "log", "run",
      "parametric"
    ]
  },
  "fields": {
    "kind": { "check": { "kind": "choice", "choices": ["ParametricJob"] } },
    "inputs": {
      "check": { "kind": "list" },
      "keys": {
        "type": "unique",
        "must.include": ["model_store", "weather"],
        "subset.of": ["model_store", "weather", "weather_cases"]
      },
      "fields": {
        "model_store": { "$ref": "#/$defs/model_store_seeded" },
        "weather": { "$ref": "#/$defs/nullable_string" },
        "weather_cases": { "$ref": "#/$defs/weather_cases" }
      }
    },
    "log": {
      "check": { "kind": "list" },
      "keys": {
        "type": "unique",
        "must.include": [
          "uuid", "idf_uuid", "seed_uuid", "unsaved", "start_time",
          "end_time", "killed"
        ],
        "subset.of": [
          "uuid", "idf_uuid", "seed_uuid", "unsaved", "start_time",
          "end_time", "killed"
        ]
      },
      "fields": {
        "uuid": { "$ref": "#/$defs/nullable_string" },
        "idf_uuid": { "$ref": "#/$defs/string_vector" },
        "seed_uuid": { "$ref": "#/$defs/nullable_string" },
        "unsaved": { "$ref": "#/$defs/logical_vector" },
        "start_time": { "$ref": "#/$defs/nullable_string" },
        "end_time": { "$ref": "#/$defs/nullable_string" },
        "killed": { "$ref": "#/$defs/flag_or_null" }
      }
    },
    "run": { "$ref": "#/$defs/group_run" },
    "parametric": {
      "check": { "kind": "list" },
      "keys": {
        "type": "unique",
        "must.include": [
          "applied", "simple", "replayable", "measure_name",
          "bare", "params", "cases"
        ],
        "subset.of": [
          "applied", "simple", "replayable", "measure_name",
          "bare", "params", "cases", "model_cases", "run_cases"
        ]
      },
      "fields": {
        "applied": { "check": { "kind": "flag" } },
        "simple": { "$ref": "#/$defs/flag_or_null" },
        "replayable": { "check": { "kind": "flag" } },
        "measure_name": { "$ref": "#/$defs/nullable_string" },
        "bare": { "$ref": "#/$defs/flag_or_null" },
        "params": { "$ref": "#/$defs/generic_rows" },
        "cases": { "$ref": "#/$defs/generic_rows" },
        "model_cases": { "$ref": "#/$defs/parametric_model_cases" },
        "run_cases": { "$ref": "#/$defs/parametric_run_cases" }
      }
    }
  }
'
)

job_json_validate_manifest <- function(x) {
    schema_validate(
        SCHEMA_EPLUS_JOB_MANIFEST,
        x,
        mode = "assert",
        name = "job manifest"
    )

    if (!identical(job_json_scalar_character(x$format), JOB_JSON_FORMAT)) {
        abort("Invalid eplusr job manifest format.", "job_json_format")
    }

    ver <- job_json_scalar_integer(x$manifest_version)
    if (is.na(ver) || ver > JOB_JSON_MANIFEST_VERSION) {
        abort(
            sprintf(
                "Unsupported eplusr job manifest version: %s.",
                surround(job_json_scalar_character(x$manifest_version))
            ),
            "job_json_version"
        )
    }

    job_json_validate_manifest_object(x)
    job_json_validate_manifest_model_store(x)

    invisible(x)
}

job_json_validate_manifest_object <- function(x) {
    kind <- job_json_scalar_character(x$kind)
    schema <- switch(
        kind,
        EplusJob = SCHEMA_EPLUS_JOB_MANIFEST_EPLUS,
        EplusGroupJob = SCHEMA_EPLUS_JOB_MANIFEST_GROUP,
        ParametricJob = SCHEMA_EPLUS_JOB_MANIFEST_PARAMETRIC,
        abort(
            sprintf("Unsupported job manifest kind: %s", surround(kind)),
            "job_json_kind"
        )
    )

    tryCatch(
        schema_validate(schema, x, mode = "assert", name = "job manifest"),
        error = function(e) abort(conditionMessage(e), "job_json_kind")
    )

    invisible(x)
}

job_json_validate_manifest_model_store <- function(x) {
    kind <- job_json_scalar_character(x$kind)
    store <- x$inputs$model_store
    models <- store$models

    if (is.null(models) || !length(models)) {
        abort(
            "Job manifest model store must contain at least one model.",
            "job_json_model_store"
        )
    }

    model_ids <- viapply(models, function(row) {
        job_json_scalar_integer(row$model_id)
    })
    if (anyDuplicated(model_ids)) {
        abort(
            "Job manifest model store contains duplicate model ids.",
            "job_json_model_store"
        )
    }

    seed_id <- job_json_scalar_integer(store$seed_model_id, default = NULL)
    if (identical(kind, "ParametricJob") && is.null(seed_id)) {
        abort(
            "ParametricJob manifest model store must include a seed model id.",
            "job_json_model_store"
        )
    }
    if (!is.null(seed_id) && !(seed_id %in% model_ids)) {
        abort(
            "Job manifest model store seed model id does not match any stored model.",
            "job_json_model_store"
        )
    }

    cases <- store$cases
    if (
        kind %in%
            c("EplusJob", "EplusGroupJob") &&
            (is.null(cases) || !length(cases))
    ) {
        abort(
            sprintf(
                "%s manifest model store must contain at least one case.",
                kind
            ),
            "job_json_model_store"
        )
    }

    if (is.null(cases) || !length(cases)) {
        return(invisible(x))
    }

    case_indices <- viapply(cases, function(row) {
        job_json_scalar_integer(row$case_index)
    })
    if (anyDuplicated(case_indices)) {
        abort(
            "Job manifest model store contains duplicate case indices.",
            "job_json_model_store"
        )
    }

    case_model_ids <- viapply(cases, function(row) {
        job_json_scalar_integer(row$model_id)
    })
    missing <- setdiff(case_model_ids, model_ids)
    if (length(missing)) {
        abort(
            "Job manifest model store cases reference unknown model ids.",
            "job_json_model_store"
        )
    }

    invisible(x)
}

job_json_verify_files <- function(manifest, base, action) {
    if (identical(action, "ignore")) {
        return(NULL)
    }

    insp <- job_json_inspect_files(manifest, base)
    changes <- insp$changes
    if (!nrow(changes)) {
        return(insp$model_status)
    }

    msg <- paste0(
        "Saved job model or EnergyPlus result files may have changed since the job manifest was written.\n",
        job_json_file_change_summary(changes),
        "\n",
        "Re-run the simulation or restore the files from a trusted copy before using these results for analysis.\n",
        "Use `read_job(..., verify = \"ignore\")` to skip this check, or `verify = \"error\"` to fail instead.\n\n",
        "Affected files:\n",
        job_json_file_change_bullets(changes)
    )

    if (identical(action, "error")) {
        abort(msg, "job_json_file_changed", changes = changes)
    }

    warn(msg, "job_json_file_changed", changes = changes)
    insp$model_status
}

# Verify all manifest file records in a single stat/hash pass and return both
# change diagnostics and per-model trust statuses ("trusted", "unsigned",
# "tampered") so JobModelStore initialization reuses verification hashes.
job_json_inspect_files <- function(manifest, base) {
    records <- job_json_file_records(manifest)
    if (!length(records)) {
        return(list(changes = data.table(), model_status = NULL))
    }

    keep_rec <- vlapply(records, function(r) {
        isTRUE(job_json_scalar_logical(r$exists, default = FALSE))
    })
    records <- records[keep_rec]
    n <- length(records)
    if (!n) {
        return(list(changes = data.table(), model_status = NULL))
    }

    paths <- vcapply(records, function(r) {
        p <- job_json_decode_path_nullable(r$path, base)
        if (is.null(p)) NA_character_ else p
    })
    types <- vcapply(records, function(r) {
        job_json_scalar_character(r$type) %||% NA_character_
    })
    indices <- viapply(records, function(r) {
        job_json_scalar_integer(r$index, default = NA_integer_)
    })
    expected_hashes <- vcapply(records, function(r) {
        job_json_scalar_character(r$hash) %||% NA_character_
    })
    algorithms <- vcapply(records, function(r) {
        job_json_scalar_character(r$hash_algorithm) %||% NA_character_
    })
    expected_sizes <- vapply(
        records,
        function(r) {
            s <- job_json_scalar_numeric(r$size)
            if (is.null(s)) NA_real_ else s
        },
        numeric(1L)
    )
    expected_mtimes <- job_json_parse_time(lapply(records, "[[", "mtime"))
    trusted_vec <- vlapply(records, function(r) {
        !isFALSE(job_json_scalar_logical(
            job_json_get(r, "trusted"),
            default = TRUE
        ))
    })

    exists_vec <- logical(n)
    has_path <- which(!is.na(paths))
    if (length(has_path)) {
        exists_vec[has_path] <- file.exists(paths[has_path])
    }

    problem <- rep.int(NA_character_, n)
    actual_hashes <- rep.int(NA_character_, n)
    actual_sizes <- rep.int(NA_real_, n)
    has_expected_hash <- !is.na(algorithms) &
        !is.na(expected_hashes) &
        nzchar(expected_hashes)

    miss_idx <- which(!exists_vec)
    if (length(miss_idx)) {
        problem[miss_idx] <- "missing"
    }

    ex_idx <- which(exists_vec)
    if (length(ex_idx)) {
        info <- file.info(paths[ex_idx])
        ex_sizes <- as.numeric(info$size)
        ex_mtimes <- info$mtime
        actual_sizes[ex_idx] <- ex_sizes

        use_hash <- has_expected_hash[ex_idx]
        hash_pos <- which(use_hash)
        if (length(hash_pos)) {
            h_idx <- ex_idx[hash_pos]
            u_algs <- unique(algorithms[h_idx])
            for (alg in u_algs) {
                sub_pos <- h_idx[algorithms[h_idx] == alg]
                act <- job_json_file_hash(paths[sub_pos], alg)$value
                actual_hashes[sub_pos] <- act
                changed <- is.na(act) | act != expected_hashes[sub_pos]
                if (any(changed)) problem[sub_pos[changed]] <- "modified"
            }
        }

        meta_pos <- which(!use_hash)
        if (length(meta_pos)) {
            m_idx <- ex_idx[meta_pos]
            exp_sz <- expected_sizes[m_idx]
            act_sz <- ex_sizes[meta_pos]
            size_changed <- !is.na(exp_sz) & (is.na(act_sz) | exp_sz != act_sz)
            exp_mt <- expected_mtimes[m_idx]
            act_mt <- ex_mtimes[meta_pos]
            time_changed <- !is.na(exp_mt) &
                (is.na(act_mt) |
                    abs(as.numeric(difftime(act_mt, exp_mt, units = "secs"))) >
                        1)
            changed <- size_changed | time_changed
            if (any(changed)) problem[m_idx[changed]] <- "metadata_changed"
        }
    }

    model_status <- NULL
    mod_idx <- which(
        !is.na(types) & startsWith(types, "model:") & !is.na(indices)
    )
    if (length(mod_idx)) {
        ms <- data.table::fifelse(
            !is.na(problem[mod_idx]),
            "tampered",
            data.table::fifelse(
                has_expected_hash[mod_idx] & trusted_vec[mod_idx],
                "trusted",
                "unsigned"
            )
        )
        names(ms) <- as.character(indices[mod_idx])
        model_status <- ms
    }

    chg <- which(!is.na(problem))
    if (!length(chg)) {
        return(list(changes = data.table(), model_status = model_status))
    }

    exp_hash_out <- expected_hashes[chg]
    exp_hash_out[problem[chg] == "metadata_changed"] <- NA_character_

    changes <- data.table(
        problem = problem[chg],
        type = types[chg],
        index = indices[chg],
        path = paths[chg],
        expected_hash = exp_hash_out,
        actual_hash = actual_hashes[chg],
        expected_size = expected_sizes[chg],
        actual_size = actual_sizes[chg]
    )
    list(changes = changes, model_status = model_status)
}

job_json_file_records <- function(manifest) {
    records <- list()

    add_records <- function(info) {
        if (is.null(info)) {
            return()
        }
        records <<- c(records, info)
    }

    models <- job_json_get(
        job_json_get(job_json_get(manifest, "inputs"), "model_store"),
        "models"
    )
    if (length(models)) {
        model_recs <- lapply(models, function(m) {
            sig <- job_json_scalar_character(job_json_get(m, "signature"))
            has_sig <- !is.null(sig) && !is.na(sig) && nzchar(sig)
            role <- job_json_scalar_character(job_json_get(m, "role")) %||%
                "model"
            trusted_flag <- job_json_scalar_logical(
                job_json_get(m, "trusted"),
                default = TRUE
            )
            list(
                type = paste0("model:", role),
                index = job_json_scalar_integer(
                    job_json_get(m, "model_id"),
                    default = NA_integer_
                ),
                path = job_json_get(m, "prepared_path"),
                exists = TRUE,
                size = job_json_get(m, "size"),
                mtime = job_json_get(m, "mtime"),
                trusted = !isFALSE(trusted_flag),
                hash_algorithm = if (has_sig) "md5" else NULL,
                hash = if (has_sig) sig else NULL
            )
        })
        add_records(model_recs)
    }

    run <- job_json_get(manifest, "run")
    add_records(job_json_get(run, "file_info"))
    jobs <- job_json_get(run, "jobs")
    if (!is.null(jobs)) {
        for (job in jobs) {
            add_records(job_json_get(job_json_get(job, "result"), "file_info"))
        }
    }

    records
}

job_json_file_change_summary <- function(changes) {
    tab <- table(changes[["problem"]])
    parts <- sprintf("%i %s", as.integer(tab), names(tab))
    paste0("Detected ", collapse_chr(parts), ".")
}

job_json_file_change_bullets <- function(changes, n = 5L) {
    shown <- utils::head(changes, n)
    bullets <- vcapply(seq_len(nrow(shown)), function(i) {
        type <- shown$type[[i]]
        label <- if (is.na(type)) "<unknown>" else type
        sprintf("- [%s] %s: %s", shown$problem[[i]], label, shown$path[[i]])
    })

    extra <- nrow(changes) - length(bullets)
    if (extra > 0L) {
        bullets <- c(bullets, sprintf("- ... and %i more", extra))
    }

    paste(bullets, collapse = "\n")
}

job_json_is_supported_job <- function(x) {
    inherits(x, "EplusJob") ||
        inherits(x, "EplusGroupJob") ||
        inherits(x, "ParametricJob")
}

job_json_kind <- function(x) {
    if (inherits(x, "ParametricJob")) {
        "ParametricJob"
    } else if (inherits(x, "EplusGroupJob")) {
        "EplusGroupJob"
    } else {
        "EplusJob"
    }
}

job_json_default_path <- function(x) {
    priv <- get_priv_env(x)
    kind <- job_json_kind(x)

    dir <- switch(
        kind,
        EplusJob = priv$m_model_store$default_dir(),
        EplusGroupJob = priv$m_model_store$default_dir(),
        ParametricJob = priv$m_model_store$default_dir(seed = TRUE)
    )

    file <- switch(
        kind,
        EplusJob = "eplusr-job.json",
        EplusGroupJob = "eplusr-group-job.json",
        ParametricJob = "eplusr-parametric-job.json"
    )

    normalizePath(file.path(dir, file), mustWork = FALSE)
}

job_json_manifest <- function(
    x,
    path,
    overwrite,
    relative,
    hash = TRUE,
    snapshot = TRUE,
    root = NULL
) {
    priv <- get_priv_env(x)
    manifest_dir <- normalizePath(dirname(path), mustWork = TRUE)
    if (isTRUE(relative) && !is.null(root)) {
        base <- normalizePath(root, winslash = "/", mustWork = TRUE)
        paths_relative_to <- job_json_relative_path(
            base,
            job_json_split_path(manifest_dir)
        )
    } else {
        base <- manifest_dir
        paths_relative_to <- if (relative) "." else NULL
    }
    kind <- job_json_kind(x)
    # Share one MD5 cache across model export and log signature collection so
    # prepared models are hashed at most once per save_job() call.
    hash_cache <- new.env(hash = TRUE, parent = emptyenv())

    out <- list(
        format = JOB_JSON_FORMAT,
        manifest_version = JOB_JSON_MANIFEST_VERSION,
        kind = kind,
        package_version = as.character(utils::packageVersion("eplusr")),
        created_at = job_json_format_time(current()),
        paths_relative_to = paths_relative_to,
        inputs = switch(
            kind,
            EplusJob = job_json_eplus_inputs(
                priv,
                path,
                base,
                overwrite,
                relative,
                hash = hash,
                snapshot = snapshot,
                hash_cache = hash_cache
            ),
            EplusGroupJob = job_json_group_inputs(
                priv,
                path,
                base,
                overwrite,
                relative,
                hash = hash,
                snapshot = snapshot,
                hash_cache = hash_cache
            ),
            ParametricJob = job_json_parametric_inputs(
                priv,
                path,
                base,
                overwrite,
                relative,
                hash = hash,
                snapshot = snapshot,
                hash_cache = hash_cache
            )
        ),
        log = switch(
            kind,
            EplusJob = job_json_eplus_log(priv),
            EplusGroupJob = job_json_group_log(
                priv,
                hash = hash,
                hash_cache = hash_cache
            ),
            ParametricJob = job_json_parametric_log(
                priv,
                hash = hash,
                hash_cache = hash_cache
            )
        ),
        run = switch(
            kind,
            EplusJob = job_json_encode_energyplus_result(
                priv$m_job,
                base,
                relative,
                hash
            ),
            EplusGroupJob = job_json_encode_group_run(
                priv$m_job,
                base,
                relative,
                hash
            ),
            ParametricJob = job_json_encode_group_run(
                priv$m_job,
                base,
                relative,
                hash
            )
        )
    )

    if (identical(kind, "ParametricJob")) {
        out$parametric <- job_json_parametric_state(priv, base, relative)
    }

    out
}

job_json_eplus_inputs <- function(
    private,
    path,
    base,
    overwrite,
    relative,
    hash = TRUE,
    snapshot = TRUE,
    hash_cache = NULL
) {
    result_runs <- if (!isTRUE(snapshot)) {
        job_json_result_run_paths(private, "EplusJob")
    } else {
        NULL
    }
    list(
        model_store = job_json_encode_model_store(
            private$m_model_store,
            base,
            relative,
            path = path,
            overwrite = overwrite,
            hash = hash,
            snapshot = snapshot,
            result_runs = result_runs,
            hash_cache = hash_cache
        ),
        epw = job_json_encode_path(private$m_epw_path, base, relative)
    )
}

job_json_group_inputs <- function(
    private,
    path,
    base,
    overwrite,
    relative,
    hash = TRUE,
    snapshot = TRUE,
    hash_cache = NULL
) {
    result_runs <- if (!isTRUE(snapshot)) {
        job_json_result_run_paths(private, "EplusGroupJob")
    } else {
        NULL
    }
    list(
        model_store = job_json_encode_model_store(
            private$m_model_store,
            base,
            relative,
            path = path,
            overwrite = overwrite,
            hash = hash,
            snapshot = snapshot,
            result_runs = result_runs,
            hash_cache = hash_cache
        ),
        epws = job_json_encode_path(private$m_epws_path, base, relative)
    )
}

job_json_parametric_inputs <- function(
    private,
    path,
    base,
    overwrite,
    relative,
    hash = TRUE,
    snapshot = TRUE,
    hash_cache = NULL
) {
    weather_tbl <- private$m_case_state$weather_cases_table()
    weather_cases <- job_json_encode_weather_cases(weather_tbl, base, relative)
    legacy_weather <- NULL
    if (
        !is.null(weather_tbl) &&
            nrow(weather_tbl) == 1L &&
            !is.na(weather_tbl$epw[[1L]])
    ) {
        legacy_weather <- weather_tbl$epw[[1L]]
    }
    result_runs <- if (!isTRUE(snapshot)) {
        job_json_result_run_paths(private, "ParametricJob")
    } else {
        NULL
    }

    list(
        model_store = job_json_encode_model_store(
            private$m_model_store,
            base,
            relative,
            path = path,
            overwrite = overwrite,
            hash = hash,
            snapshot = snapshot,
            model_ids = private$m_case_state$model_ids(),
            result_runs = result_runs,
            hash_cache = hash_cache
        ),
        weather = job_json_encode_path(legacy_weather, base, relative),
        weather_cases = weather_cases
    )
}

# Collect (model_id, path) pairs for all materialized run IDFs associated with
# saved simulation results so reference() validates every result-bearing case
# before allowing export.
job_json_result_run_paths <- function(private, kind) {
    if (is.null(private$m_job)) {
        return(NULL)
    }
    store <- private$m_model_store

    if (identical(kind, "EplusJob")) {
        mids <- store$case_model_ids()
        if (!length(mids)) {
            return(NULL)
        }
        mid <- as.integer(mids[[1L]])
        rp <- store$case_run_paths()[[1L]]
        res_idf <- NA_character_
        od <- job_json_scalar_character(private$m_job$output_dir)
        f_idf <- if (!is.null(private$m_job$file)) {
            job_json_scalar_character(private$m_job$file$idf)
        } else {
            NULL
        }
        if (
            !is.null(od) &&
                !is.na(od) &&
                nzchar(od) &&
                !is.null(f_idf) &&
                !is.na(f_idf) &&
                nzchar(f_idf)
        ) {
            res_idf <- job_json_norm_path(file.path(od, f_idf))
        }
        paths <- c(res_idf, rp)
        paths <- paths[!is.na(paths) & nzchar(paths)]
        paths <- if (length(paths)) unique(paths) else NA_character_
        return(data.table(model_id = rep.int(mid, length(paths)), path = paths))
    }

    jobs <- private$m_job$jobs
    if (is.null(jobs) || !nrow(jobs)) {
        return(NULL)
    }
    has_res <- !vlapply(jobs$result, is.null)
    if (!any(has_res)) {
        return(NULL)
    }

    cases <- store$cases_table()
    if (!nrow(cases)) {
        return(NULL)
    }

    res_idx <- which(has_res)
    c_pos <- collapse::fmatch(jobs$index[res_idx], cases$case_index)
    ok <- !is.na(c_pos)
    if (!any(ok)) {
        return(NULL)
    }

    res_idx <- res_idx[ok]
    c_pos <- c_pos[ok]
    j_mod <- as.character(jobs$model[res_idx])
    c_rp <- as.character(cases$run_path[c_pos])
    use_path <- data.table::fifelse(!is.na(j_mod) & nzchar(j_mod), j_mod, c_rp)

    # Skipped cases bypass materialization so their target run_path may not
    # exist on disk; exclude unmaterialized skipped rows so snapshot = FALSE
    # can still reference verified source_path files.
    unmat_skip <- jobs$status[res_idx] == "skipped" &
        (is.na(use_path) |
            !nzchar(use_path) |
            !utils::file_test("-f", use_path))
    if (any(unmat_skip)) {
        keep_r <- !unmat_skip
        if (!any(keep_r)) {
            return(NULL)
        }
        c_pos <- c_pos[keep_r]
        use_path <- use_path[keep_r]
    }

    data.table(
        model_id = as.integer(cases$model_id[c_pos]),
        path = use_path
    )
}

job_json_encode_weather_cases <- function(weather, base, relative) {
    if (is.null(weather)) {
        return(NULL)
    }
    weather <- data.table::copy(weather)
    if (nrow(weather)) {
        set(
            weather,
            NULL,
            "epw",
            job_json_encode_path(weather$epw, base, relative)
        )
    }
    job_json_encode_table(weather)
}

job_json_encode_model_store <- function(
    store,
    base,
    relative,
    path,
    overwrite,
    hash = TRUE,
    snapshot = TRUE,
    model_ids = NULL,
    result_runs = NULL,
    hash_cache = NULL
) {
    if (isTRUE(snapshot)) {
        stem <- tools::file_path_sans_ext(basename(path))
        dir <- normalizePath(
            file.path(dirname(path), paste0(stem, "_files"), "model_store"),
            mustWork = FALSE
        )
        snap <- store$snapshot(
            dir,
            overwrite = overwrite,
            hash = hash,
            model_ids = model_ids,
            collect_external_deps = isTRUE(relative),
            hash_cache = hash_cache
        )
    } else {
        snap <- store$reference(
            hash = hash,
            model_ids = model_ids,
            result_runs = result_runs,
            collect_external_deps = isTRUE(relative),
            hash_cache = hash_cache
        )
    }

    models <- snap$models
    if (nrow(models)) {
        set(
            models,
            NULL,
            "source_path",
            job_json_encode_path(models$source_path, base, relative)
        )
        set(
            models,
            NULL,
            "prepared_path",
            job_json_encode_path(models$prepared_path, base, relative)
        )
        set(models, NULL, "mtime", job_json_format_time(models$mtime))
    }

    model_rows <- job_json_encode_table(models)
    ext_deps <- snap$external_deps
    if (length(model_rows) && !is.null(ext_deps)) {
        for (i in seq_along(model_rows)) {
            dep_i <- ext_deps[[i]]
            if (!is.null(dep_i) && nrow(dep_i)) {
                dep_enc <- data.table(
                    raw = as.character(dep_i$raw),
                    path = job_json_encode_path(dep_i$path, base, relative)
                )
                model_rows[[i]]$external_deps <- job_json_encode_table(dep_enc)
            }
        }
    }
    model_trusted <- snap$model_trusted
    if (length(model_rows) && !is.null(model_trusted)) {
        for (i in which(!model_trusted)) {
            model_rows[[i]]$trusted <- FALSE
        }
    }

    cases <- snap$cases
    if (nrow(cases)) {
        set(
            cases,
            NULL,
            "run_path",
            job_json_encode_path(cases$run_path, base, relative)
        )
    }

    list(
        version = 1L,
        seed_model_id = job_json_scalar_or_null(snap$seed_model_id),
        cases_valid = isTRUE(snap$cases_valid),
        invalid_reason = snap$invalid_reason,
        models = model_rows,
        cases = job_json_encode_table(cases)
    )
}

job_json_eplus_log <- function(private) {
    log <- private$m_log
    list(
        uuid = job_json_env_get(log, "uuid"),
        seed_uuid = job_json_env_get(log, "seed_uuid"),
        unsaved = job_json_env_get(log, "unsaved", FALSE),
        start_time = job_json_format_time(job_json_env_get(log, "start_time")),
        end_time = job_json_format_time(job_json_env_get(log, "end_time")),
        killed = job_json_env_get(log, "killed")
    )
}

job_json_group_log <- function(private, hash = TRUE, hash_cache = NULL) {
    log <- private$m_log
    store <- private$m_model_store
    idf_uuid <- if (!is.null(store) && store$has_cases()) {
        unname(store$case_signatures(
            ensure = isTRUE(hash),
            hash_cache = hash_cache
        ))
    } else {
        character()
    }
    unsaved <- if (!is.null(store)) {
        rep(FALSE, store$case_count())
    } else {
        logical()
    }
    list(
        uuid = job_json_env_get(log, "uuid"),
        idf_uuid = idf_uuid,
        unsaved = unsaved,
        start_time = job_json_format_time(job_json_env_get(log, "start_time")),
        end_time = job_json_format_time(job_json_env_get(log, "end_time")),
        killed = job_json_env_get(log, "killed")
    )
}

job_json_parametric_log <- function(private, hash = TRUE, hash_cache = NULL) {
    store <- private$m_model_store
    seed_uuid <- if (!is.null(store) && !is.null(store$seed_model_id())) {
        job_json_scalar_or_null(store$model_signature(
            store$seed_model_id(),
            ensure = isTRUE(hash),
            hash_cache = hash_cache
        ))
    } else {
        NULL
    }
    utils::modifyList(
        job_json_group_log(private, hash = hash, hash_cache = hash_cache),
        list(
            seed_uuid = seed_uuid
        ),
        keep.null = TRUE
    )
}

job_json_parametric_state <- function(private, base, relative) {
    log <- private$m_log
    params <- job_json_env_get(log, "params")

    list(
        applied = private$m_model_store$has_cases(),
        simple = job_json_env_get(log, "simple"),
        replayable = isTRUE(job_json_env_get(log, "simple")),
        measure_name = job_json_env_get(log, "measure_name"),
        bare = job_json_env_get(log, "bare"),
        params = job_json_encode_table(params),
        cases = if (is.null(params) || !private$m_model_store$cases_valid()) {
            NULL
        } else {
            job_json_encode_table(param_cases(NULL, private, "model"))
        },
        model_cases = job_json_encode_table(private$m_case_state$model_cases_table()),
        run_cases = job_json_encode_weather_cases(
            private$m_case_state$run_cases_table(),
            base,
            relative
        )
    )
}

job_json_encode_options <- function(x, is_root = TRUE) {
    if (is.null(x)) {
        return(list())
    }
    if (!is.list(x)) {
        return(job_json_encode_value(x))
    }

    # Strip non-JSON-serializable runtime objects (closures, environments,
    # calls, external pointers) and top-level `env` overrides (which may carry
    # host-local or sensitive values) before encoding into a shareable manifest.
    n <- length(x)
    out <- vector("list", n)
    out_nms <- character(n)
    k <- 0L
    nms <- names(x)
    has_nms <- !is.null(nms)
    for (i in seq_len(n)) {
        nm_i <- if (has_nms) nms[[i]] else NA_character_
        has_nm_i <- !is.na(nm_i) && nzchar(nm_i)
        if (isTRUE(is_root) && has_nm_i && identical(nm_i, "env")) {
            next
        }
        val <- x[[i]]
        if (
            is.function(val) ||
                is.environment(val) ||
                is.call(val) ||
                is.expression(val) ||
                typeof(val) %in%
                    c("externalptr", "weakref", "bytecode", "promise")
        ) {
            next
        }
        enc <- if (is.atomic(val) && !is.null(names(val))) {
            lapply(as.list(val), function(v) {
                if (length(v) == 1L && is.na(v)) {
                    NULL
                } else {
                    job_json_encode_value(v)
                }
            })
        } else if (is.list(val) && !inherits(val, "data.frame")) {
            job_json_encode_options(val, is_root = FALSE)
        } else {
            job_json_encode_value(val)
        }
        k <- k + 1L
        out[[k]] <- enc
        if (has_nm_i) {
            out_nms[[k]] <- nm_i
        }
    }
    if (k == 0L) {
        return(list())
    }
    out <- out[seq_len(k)]
    if (any(nzchar(out_nms[seq_len(k)]))) {
        names(out) <- out_nms[seq_len(k)]
    }
    out
}

job_json_encode_group_run <- function(x, base, relative, hash) {
    if (is.null(x)) {
        return(NULL)
    }
    if (inherits(x, "r_process")) {
        abort(
            "Cannot save unretrieved background group job state.",
            "job_json_process"
        )
    }

    list(
        options = job_json_encode_options(x$options %||% list()),
        jobs = job_json_encode_group_jobs(x$jobs, base, relative, hash)
    )
}

job_json_encode_group_jobs <- function(jobs, base, relative, hash) {
    if (is.null(jobs)) {
        return(NULL)
    }
    n_jobs <- nrow(jobs)
    if (!n_jobs) {
        return(list())
    }

    # Pre-encode all result file_info entries in one vectorized filesystem + hash pass
    file_infos <- job_json_encode_group_file_infos(
        jobs$result,
        base,
        relative,
        hash
    )

    rows <- vector("list", n_jobs)
    has_resrc <- "resources" %in% names(jobs)
    has_cb_err <- "callback_error" %in% names(jobs)
    for (i in seq_len(n_jobs)) {
        res_i <- jobs$result[[i]]
        row <- list(
            index = as.integer(jobs$index[[i]]),
            status = jobs$status[[i]],
            model = job_json_encode_path(jobs$model[[i]], base, relative),
            weather = job_json_encode_path(jobs$weather[[i]], base, relative),
            output_dir = job_json_encode_path(
                jobs$output_dir[[i]],
                base,
                relative
            ),
            energyplus_exe = if (relative) {
                NULL
            } else {
                job_json_encode_path(jobs$energyplus_exe[[i]], base, FALSE)
            },
            annual = as.logical(jobs$annual[[i]]),
            design_day = as.logical(jobs$design_day[[i]]),
            resources = if (has_resrc) {
                job_json_encode_path(jobs$resources[[i]], base, relative)
            } else {
                NULL
            },
            exit_status = job_json_scalar_or_null(jobs$exit_status[[i]]),
            start_time = job_json_format_time(jobs$start_time[[i]]),
            end_time = job_json_format_time(jobs$end_time[[i]]),
            stdout = job_json_encode_value(jobs$stdout[[i]]),
            stderr = job_json_encode_value(jobs$stderr[[i]]),
            result = job_json_encode_energyplus_result(
                res_i,
                base,
                relative,
                hash,
                file_info = file_infos[[i]]
            )
        )
        if (has_cb_err) {
            row[
                "callback_error"
            ] <- list(job_json_scalar_or_null(jobs$callback_error[[i]]))
        }
        rows[[i]] <- row
    }

    rows
}

job_json_encode_energyplus_result <- function(
    x,
    base,
    relative,
    hash,
    file_info = NULL
) {
    if (is.null(x)) {
        return(NULL)
    }
    if (inherits(x, "process")) {
        abort(
            "Cannot save unretrieved background EnergyPlus process state.",
            "job_json_process"
        )
    }

    list(
        version = job_json_scalar_or_null(
            if (is.null(x$version) || !length(x$version)) {
                NULL
            } else {
                as.character(x$version)[[1L]]
            }
        ),
        energyplus = if (relative) {
            NULL
        } else {
            job_json_encode_path(x$energyplus, base, FALSE)
        },
        start_time = job_json_format_time(x$start_time),
        end_time = job_json_format_time(x$end_time),
        exit_status = job_json_scalar_or_null(x$exit_status),
        output_dir = job_json_encode_path(x$output_dir, base, relative),
        file = job_json_encode_value(x$file),
        file_info = if (!is.null(file_info)) {
            file_info
        } else {
            job_json_encode_file_info(
                x$file,
                x$output_dir,
                base,
                relative,
                hash
            )
        },
        run = job_json_encode_table(x$run)
    )
}

job_json_collect_file_entries <- function(files, output_dir) {
    if (is.null(files)) {
        return(NULL)
    }

    types <- names(files)
    if (is.null(types)) {
        types <- rep.int(NA_character_, length(files))
    }

    val_list <- lapply(files, job_json_file_values)
    lens <- lengths(val_list)
    keep <- which(lens > 0L)
    if (!length(keep)) {
        return(list(
            type = character(),
            index = integer(),
            raw_path = character(),
            output_dir = character()
        ))
    }

    lens_k <- lens[keep]
    idx_vec <- integer(sum(lens_k))
    pos <- 1L
    for (k in seq_along(keep)) {
        lk <- lens_k[[k]]
        idx_vec[pos:(pos + lk - 1L)] <- if (lk > 1L) {
            seq_len(lk)
        } else {
            NA_integer_
        }
        pos <- pos + lk
    }

    out_dir_chr <- job_json_scalar_character(output_dir) %||% NA_character_
    list(
        type = rep.int(types[keep], lens_k),
        index = idx_vec,
        raw_path = unlist(val_list[keep], use.names = FALSE),
        output_dir = rep.int(out_dir_chr, sum(lens_k))
    )
}

job_json_build_file_records <- function(
    types,
    indices,
    raw_paths,
    output_dirs,
    base,
    relative,
    hash
) {
    n <- length(raw_paths)
    if (!n) {
        return(list())
    }

    valid <- !is.na(raw_paths) & nzchar(raw_paths)
    resolved <- rep.int(NA_character_, n)
    if (any(valid)) {
        v_idx <- which(valid)
        rp <- raw_paths[v_idx]
        od <- output_dirs[v_idx]
        need_dir <- !job_json_is_abs_path(rp) & !is.na(od) & nzchar(od)
        if (any(need_dir)) {
            rp[need_dir] <- file.path(od[need_dir], rp[need_dir])
        }
        resolved[v_idx] <- job_json_norm_path(rp)
    }

    exists_vec <- logical(n)
    v_idx <- which(valid)
    if (length(v_idx)) {
        exists_vec[v_idx] <- file.exists(resolved[v_idx])
    }

    sizes <- rep.int(NA_real_, n)
    mtimes <- rep.int(NA_character_, n)
    hash_alg <- NULL
    hashes <- rep.int(NA_character_, n)

    ex_idx <- which(exists_vec)
    if (length(ex_idx)) {
        ex_paths <- resolved[ex_idx]
        info <- file.info(ex_paths)
        sizes[ex_idx] <- as.numeric(info$size)
        mtimes[ex_idx] <- job_json_format_time(info$mtime)
        if (isTRUE(hash)) {
            digest <- job_json_file_hash(ex_paths)
            hash_alg <- digest$algorithm
            hashes[ex_idx] <- digest$value
        }
    }

    enc_paths <- rep.int(NA_character_, n)
    if (length(v_idx)) {
        enc_paths[v_idx] <- job_json_encode_path(
            resolved[v_idx],
            base,
            relative
        )
    }

    out <- vector("list", n)
    for (k in seq_len(n)) {
        ex <- exists_vec[[k]]
        out[[k]] <- list(
            type = if (is.na(types[[k]])) NULL else types[[k]],
            index = if (is.na(indices[[k]])) NULL else indices[[k]],
            path = if (is.na(enc_paths[[k]])) NULL else enc_paths[[k]],
            exists = ex,
            size = if (ex) sizes[[k]] else NULL,
            mtime = if (ex) mtimes[[k]] else NULL,
            hash_algorithm = if (ex && !is.null(hash_alg)) hash_alg else NULL,
            hash = if (ex && !is.null(hash_alg)) hashes[[k]] else NULL
        )
    }
    out
}

job_json_encode_file_info <- function(files, output_dir, base, relative, hash) {
    if (is.null(files)) {
        return(NULL)
    }
    entries <- job_json_collect_file_entries(files, output_dir)
    if (!length(entries$raw_path)) {
        return(list())
    }
    job_json_build_file_records(
        entries$type,
        entries$index,
        entries$raw_path,
        entries$output_dir,
        base = base,
        relative = relative,
        hash = hash
    )
}

job_json_encode_group_file_infos <- function(results, base, relative, hash) {
    n <- length(results)
    out <- vector("list", n)
    collected <- vector("list", n)
    counts <- integer(n)

    for (i in seq_len(n)) {
        res_i <- results[[i]]
        if (
            is.null(res_i) || inherits(res_i, "process") || is.null(res_i$file)
        ) {
            next
        }
        ent <- job_json_collect_file_entries(res_i$file, res_i$output_dir)
        collected[[i]] <- ent
        counts[[i]] <- length(ent$raw_path)
    }

    tot <- sum(counts)
    if (!tot) {
        for (i in seq_len(n)) {
            if (!is.null(collected[[i]])) out[[i]] <- list()
        }
        return(out)
    }

    has_c <- which(counts > 0L)
    all_types <- unlist(
        lapply(collected[has_c], `[[`, "type"),
        use.names = FALSE
    )
    all_indices <- unlist(
        lapply(collected[has_c], `[[`, "index"),
        use.names = FALSE
    )
    all_paths <- unlist(
        lapply(collected[has_c], `[[`, "raw_path"),
        use.names = FALSE
    )
    all_dirs <- unlist(
        lapply(collected[has_c], `[[`, "output_dir"),
        use.names = FALSE
    )

    all_records <- job_json_build_file_records(
        all_types,
        all_indices,
        all_paths,
        all_dirs,
        base = base,
        relative = relative,
        hash = hash
    )

    pos <- 1L
    for (i in seq_len(n)) {
        if (is.null(collected[[i]])) {
            next
        }
        ci <- counts[[i]]
        if (!ci) {
            out[[i]] <- list()
        } else {
            out[[i]] <- all_records[pos:(pos + ci - 1L)]
            pos <- pos + ci
        }
    }
    out
}

job_json_file_values <- function(x) {
    if (is.null(x)) {
        return(character())
    }
    if (is.list(x) && !is.data.frame(x)) {
        return(unlist(x, use.names = FALSE))
    }
    as.character(x)
}

job_json_file_hash <- function(path, algorithm = NULL) {
    if (is.null(algorithm)) {
        algorithm <- if (
            exists("sha256sum", envir = asNamespace("tools"), inherits = FALSE)
        ) {
            "sha256"
        } else {
            "md5"
        }
    }

    if (identical(algorithm, "sha256")) {
        return(list(
            algorithm = "sha256",
            value = unname(tools::sha256sum(path))
        ))
    }

    list(algorithm = "md5", value = unname(tools::md5sum(path)))
}

job_json_encode_table <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (!inherits(x, "data.table")) {
        x <- as.data.table(x)
    }
    if (!nrow(x)) {
        return(list())
    }

    rows <- vector("list", nrow(x))
    for (i in seq_len(nrow(x))) {
        row <- vector("list", length(x))
        names(row) <- names(x)
        for (nm in names(x)) {
            col <- x[[nm]]
            if (is.list(col) && !inherits(col, "POSIXt")) {
                row[[nm]] <- job_json_encode_value(col[[i]])
            } else {
                row[[nm]] <- job_json_encode_value(col[i])
            }
        }
        rows[[i]] <- row
    }

    rows
}

job_json_encode_value <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (inherits(x, "POSIXt")) {
        return(job_json_format_time(x))
    }
    if (inherits(x, "numeric_version")) {
        return(as.character(x))
    }
    if (inherits(x, "data.table") || inherits(x, "data.frame")) {
        return(job_json_encode_table(x))
    }
    if (is.list(x)) {
        return(lapply(x, job_json_encode_value))
    }
    if (is.character(x)) {
        return(enc2utf8(x))
    }
    if (is.integer(x)) {
        return(as.integer(x))
    }
    if (is.numeric(x)) {
        return(as.numeric(x))
    }
    if (is.logical(x)) {
        return(as.logical(x))
    }
    x
}

job_json_decode_model_store <- function(x, base, model_status = NULL) {
    raw_models <- x$models
    n_raw <- length(raw_models)
    ext_vals <- vector("list", n_raw)
    ext_keys <- character(n_raw)
    n_ext <- 0L
    untrusted_buf <- integer(n_raw)
    n_untrusted <- 0L
    if (n_raw) {
        for (i in seq_len(n_raw)) {
            mid <- job_json_scalar_integer(raw_models[[i]]$model_id)
            dep_rows <- job_json_get(raw_models[[i]], "external_deps")
            if (!is.null(dep_rows) && length(dep_rows) && !is.na(mid)) {
                raw_v <- vcapply(dep_rows, function(d) {
                    job_json_scalar_character(d$raw) %||% NA_character_
                })
                path_v <- vcapply(dep_rows, function(d) {
                    job_json_decode_path(d$path, base)
                })
                ok_d <- !is.na(raw_v) &
                    nzchar(raw_v) &
                    !is.na(path_v) &
                    nzchar(path_v)
                if (any(ok_d)) {
                    n_ext <- n_ext + 1L
                    ext_keys[[n_ext]] <- as.character(mid)
                    ext_vals[[n_ext]] <- data.table(
                        raw = raw_v[ok_d],
                        path = path_v[ok_d]
                    )
                }
            }
            if (
                isFALSE(job_json_scalar_logical(
                    job_json_get(raw_models[[i]], "trusted"),
                    default = TRUE
                )) &&
                    !is.na(mid)
            ) {
                n_untrusted <- n_untrusted + 1L
                untrusted_buf[[n_untrusted]] <- mid
            }
            if ("external_deps" %in% names(raw_models[[i]])) {
                raw_models[[i]]$external_deps <- NULL
            }
            if ("trusted" %in% names(raw_models[[i]])) {
                raw_models[[i]]$trusted <- NULL
            }
        }
    }
    ext_deps <- if (n_ext > 0L) {
        out_ext <- ext_vals[seq_len(n_ext)]
        names(out_ext) <- ext_keys[seq_len(n_ext)]
        out_ext
    } else {
        NULL
    }
    untrusted_ids <- if (n_untrusted > 0L) {
        untrusted_buf[seq_len(n_untrusted)]
    } else {
        NULL
    }

    models <- job_json_decode_table(raw_models)
    if (nrow(models)) {
        set(models, NULL, "model_id", as.integer(models$model_id))
        set(models, NULL, "role", as.character(models$role))
        set(models, NULL, "name", as.character(models$name))
        set(
            models,
            NULL,
            "source_path",
            job_json_decode_path_vector(models$source_path, base)
        )
        set(
            models,
            NULL,
            "prepared_path",
            job_json_decode_path_vector(models$prepared_path, base)
        )
        set(models, NULL, "version", as.character(models$version))
        set(models, NULL, "sql", as.logical(models$sql))
        set(models, NULL, "dict", as.logical(models$dict))
        if ("has_external" %in% names(models)) {
            set(models, NULL, "has_external", as.logical(models$has_external))
        }
        set(models, NULL, "signature", as.character(models$signature))
        set(models, NULL, "size", as.numeric(models$size))
        set(models, NULL, "mtime", job_json_parse_time(models$mtime))
    }

    cases <- job_json_decode_table(x$cases)
    if (nrow(cases)) {
        set(cases, NULL, "case_index", as.integer(cases$case_index))
        set(cases, NULL, "model_id", as.integer(cases$model_id))
        set(cases, NULL, "name", as.character(cases$name))
        set(
            cases,
            NULL,
            "run_path",
            job_json_decode_path_vector(cases$run_path, base)
        )
    }

    store <- JobModelStore$new(
        models = models,
        cases = cases,
        seed_model_id = job_json_scalar_integer(
            x$seed_model_id,
            default = NULL
        ),
        cases_valid = job_json_scalar_logical(x$cases_valid, default = TRUE),
        invalid_reason = job_json_scalar_character(x$invalid_reason),
        from_manifest = TRUE,
        model_status = model_status,
        ext_deps = ext_deps,
        untrusted_ids = untrusted_ids
    )
    # Re-apply get_init_idf() output preparation to source-backed input/seed
    # models restored from snapshot = FALSE manifests so running or regenerating
    # cases still produces SQLite and variable dictionary outputs.
    store$prepare_source_models()
    store
}

job_json_decode_weather_cases <- function(rows, legacy_weather = NULL, base) {
    if (is.null(rows)) {
        return(param_weather_cases(job_json_decode_path_nullable(
            legacy_weather,
            base
        )))
    }

    weather <- job_json_decode_table(rows)
    if (!nrow(weather)) {
        return(param_weather_cases(NULL))
    }

    set(weather, NULL, "weather_index", as.integer(weather$weather_index))
    set(weather, NULL, "epw", job_json_decode_path_vector(weather$epw, base))
    weather[]
}

job_json_decode_model_cases <- function(rows) {
    cases <- job_json_decode_table(rows)
    if (!nrow(cases)) {
        return(data.table(
            model_index = integer(),
            model_id = integer(),
            model_case = character()
        ))
    }

    set(cases, NULL, "model_index", as.integer(cases$model_index))
    set(cases, NULL, "model_id", as.integer(cases$model_id))
    cases[]
}

job_json_decode_param_run_cases <- function(rows, base) {
    cases <- job_json_decode_table(rows)
    if (!nrow(cases)) {
        return(data.table())
    }

    int_cols <- c("index", "model_index", "weather_index")
    for (col in intersect(int_cols, names(cases))) {
        set(cases, NULL, col, as.integer(cases[[col]]))
    }
    if ("epw" %in% names(cases)) {
        set(cases, NULL, "epw", job_json_decode_path_vector(cases$epw, base))
    }
    cases[]
}

job_json_restore_eplus_job <- function(manifest, base, model_status = NULL) {
    inputs <- manifest$inputs
    store <- job_json_decode_model_store(
        inputs$model_store,
        base,
        model_status = model_status
    )
    epw <- job_json_decode_path_nullable(inputs$epw, base)
    job <- eplus_job(
        store$first_prepared_path(),
        epw
    )

    private <- get_priv_env(job)
    private$m_model_store <- store
    private$m_epw_path <- epw
    job_json_restore_eplus_log(private, manifest$log)
    private$m_job <- job_json_decode_energyplus_result(manifest$run, base)

    job
}

job_json_restore_group_job <- function(manifest, base, model_status = NULL) {
    inputs <- manifest$inputs
    epws <- job_json_decode_epws(inputs$epws, base)
    store <- job_json_decode_model_store(
        inputs$model_store,
        base,
        model_status = model_status
    )

    first_epw <- if (length(epws)) epws[[1L]] else NULL
    job <- group_job(store$first_prepared_path(), first_epw)
    private <- get_priv_env(job)
    private$m_model_store <- store
    private$m_epws_path <- if (length(epws)) {
        vcapply(epws, function(epw) epw %||% NA_character_)
    } else {
        NULL
    }

    job_json_restore_group_log(private, manifest$log)
    private$m_job <- job_json_decode_group_run(manifest$run, base)

    job
}

job_json_restore_parametric_job <- function(
    manifest,
    base,
    model_status = NULL
) {
    inputs <- manifest$inputs
    store <- job_json_decode_model_store(
        inputs$model_store,
        base,
        model_status = model_status
    )
    cases_before <- store$cases_table()
    job <- param_job(
        store$model_prepared_path(store$seed_model_id()),
        NULL
    )

    private <- get_priv_env(job)
    private$m_model_store <- store
    weather_cases <- job_json_decode_weather_cases(
        inputs$weather_cases,
        inputs$weather,
        base
    )

    model_cases <- job_json_decode_model_cases(manifest$parametric$model_cases)
    # Reconstruct legacy model_cases only when the field is absent; preserve an
    # explicitly empty array (e.g., seed-only multi-weather parametric jobs).
    if (is.null(manifest$parametric$model_cases) && store$has_cases()) {
        model_cases <- data.table(
            model_index = seq_len(store$case_count()),
            model_id = store$case_model_ids(),
            model_case = store$case_names()
        )
    }
    run_cases <- if (!store$cases_valid()) {
        job_json_decode_param_run_cases(manifest$parametric$run_cases, base)
    } else {
        NULL
    }
    private$m_case_state <- ParametricCaseState$new(
        store,
        weather_cases = weather_cases,
        model_cases = model_cases,
        run_cases = run_cases
    )
    # ParametricCaseState$new() refreshes the store via set_cases(), which
    # resets cases$run_path to NA; restore matching persisted run paths so
    # subsequent save_job(..., snapshot = FALSE) calls retain them.
    if (
        nrow(cases_before) &&
            store$case_count() == nrow(cases_before) &&
            identical(
                as.integer(store$case_model_ids()),
                as.integer(cases_before$model_id)
            ) &&
            identical(store$cases_table()$name, cases_before$name)
    ) {
        store$set_case_run_paths(cases_before$run_path)
    }
    private$m_epws_path <- private$m_case_state$epws_path()
    job_json_restore_parametric_log(private, manifest$log, manifest$parametric)
    private$m_job <- job_json_decode_group_run(manifest$run, base)

    job
}

job_json_restore_eplus_log <- function(private, log) {
    job_json_restore_common_log(private$m_log, log)
    if (!is.null(log$seed_uuid)) {
        private$m_log$seed_uuid <- job_json_scalar_character(log$seed_uuid)
    } else {
        private$log_seed_uuid()
    }
    if (!is.null(log$unsaved)) {
        private$m_log$unsaved <- job_json_decode_value(log$unsaved)
    }
}

job_json_restore_group_log <- function(private, log) {
    job_json_restore_common_log(private$m_log, log)
}

job_json_restore_parametric_log <- function(private, log, parametric) {
    job_json_restore_common_log(private$m_log, log)

    if (!is.null(parametric)) {
        private$m_log$simple <- job_json_scalar_logical(
            parametric$simple,
            default = NULL
        )
        private$m_log$measure_name <- job_json_scalar_character(
            parametric$measure_name
        )
        private$m_log$bare <- job_json_scalar_logical(
            parametric$bare,
            default = NULL
        )
        private$m_log$params <- job_json_decode_param_table(parametric$params)
    }
}

job_json_restore_common_log <- function(log_env, log) {
    if (!is.null(log$uuid)) {
        log_env$uuid <- job_json_scalar_character(log$uuid)
    }

    start <- job_json_parse_time(log$start_time)
    end <- job_json_parse_time(log$end_time)
    if (!is.null(start)) {
        log_env$start_time <- start
    }
    if (!is.null(end)) {
        log_env$end_time <- end
    }
    if (!is.null(log$killed)) {
        log_env$killed <- job_json_scalar_logical(log$killed)
    }
}

job_json_decode_group_run <- function(x, base) {
    if (is.null(x)) {
        return(NULL)
    }
    list(
        jobs = job_json_decode_group_jobs(x$jobs, base),
        options = x$options %||% list()
    )
}

job_json_decode_group_jobs <- function(rows, base) {
    if (is.null(rows) || !length(rows)) {
        return(data.table())
    }

    n <- length(rows)
    dt <- data.table(
        index = viapply(rows, function(row) job_json_scalar_integer(row$index)),
        status = vcapply(rows, function(row) {
            job_json_scalar_character(row$status) %||% NA_character_
        }),
        model = vcapply(rows, function(row) {
            job_json_decode_path(row$model, base)
        }),
        output_dir = vcapply(rows, function(row) {
            job_json_decode_path(row$output_dir, base)
        }),
        energyplus_exe = vcapply(rows, function(row) {
            job_json_decode_path(row$energyplus_exe, base)
        }),
        annual = vlapply(rows, function(row) {
            job_json_scalar_logical(row$annual, default = FALSE)
        }),
        design_day = vlapply(rows, function(row) {
            job_json_scalar_logical(row$design_day, default = FALSE)
        }),
        exit_status = viapply(rows, function(row) {
            job_json_scalar_integer(row$exit_status, default = NA_integer_)
        }),
        start_time = job_json_parse_time(lapply(rows, "[[", "start_time")),
        end_time = job_json_parse_time(lapply(rows, "[[", "end_time"))
    )

    weather <- lapply(rows, function(row) {
        job_json_decode_path_nullable(row$weather, base)
    })
    resources <- lapply(rows, function(row) {
        job_json_decode_path_vector(row$resources, base, null.ok = TRUE)
    })
    process <- replicate(n, NULL, simplify = FALSE)
    stdout <- lapply(rows, function(row) {
        job_json_decode_character_vector(row$stdout)
    })
    stderr <- lapply(rows, function(row) {
        job_json_decode_character_vector(row$stderr)
    })
    result <- lapply(rows, function(row) {
        job_json_decode_energyplus_result(row$result, base)
    })

    dt[, weather := list(weather)]
    dt[, resources := list(resources)]
    dt[, process := list(process)]
    dt[, stdout := list(stdout)]
    dt[, stderr := list(stderr)]
    dt[, result := list(result)]

    cols <- c(
        "index",
        "status",
        "model",
        "weather",
        "output_dir",
        "energyplus_exe",
        "annual",
        "design_day",
        "resources",
        "process",
        "exit_status",
        "result",
        "start_time",
        "end_time",
        "stdout",
        "stderr"
    )
    if (any(vlapply(rows, function(row) "callback_error" %in% names(row)))) {
        callback_error <- vcapply(rows, function(row) {
            job_json_scalar_character(job_json_get(row, "callback_error")) %||%
                NA_character_
        })
        set(dt, NULL, "callback_error", callback_error)
        cols <- c(cols, "callback_error")
    }

    setcolorder(dt, cols)

    dt
}

job_json_decode_energyplus_result <- function(x, base) {
    if (is.null(x)) {
        return(NULL)
    }
    ver_chr <- job_json_scalar_character(x$version)
    list(
        version = if (is.null(ver_chr)) NULL else numeric_version(ver_chr),
        energyplus = job_json_decode_path(x$energyplus, base),
        start_time = job_json_parse_time(x$start_time),
        end_time = job_json_parse_time(x$end_time),
        exit_status = job_json_scalar_integer(
            x$exit_status,
            default = NA_integer_
        ),
        output_dir = job_json_decode_path(x$output_dir, base),
        file = job_json_decode_file_list(x$file),
        file_info = job_json_decode_file_info(x$file_info, base),
        run = job_json_decode_run_table(x$run)
    )
}

job_json_decode_file_list <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    lapply(x, function(value) {
        if (is.null(value)) {
            return(NA_character_)
        }
        if (is.list(value) && !is.data.frame(value)) {
            if (!length(value)) {
                return(character())
            }
            return(vcapply(value, function(i) {
                job_json_scalar_character(i) %||% NA_character_
            }))
        }
        as.character(value)
    })
}

job_json_decode_file_info <- function(rows, base) {
    if (is.null(rows)) {
        return(NULL)
    }

    lapply(rows, function(row) {
        list(
            type = job_json_scalar_character(row$type),
            index = job_json_scalar_integer(row$index, default = NA_integer_),
            path = job_json_decode_path_nullable(row$path, base),
            exists = job_json_scalar_logical(row$exists, default = FALSE),
            size = job_json_scalar_numeric(row$size),
            mtime = job_json_parse_time(row$mtime),
            hash_algorithm = job_json_scalar_character(row$hash_algorithm),
            hash = job_json_scalar_character(row$hash)
        )
    })
}

job_json_decode_run_table <- function(rows) {
    dt <- job_json_decode_table(rows)
    for (col in c("start_time", "end_time")) {
        if (col %in% names(dt)) {
            set(dt, NULL, col, job_json_parse_time(dt[[col]]))
        }
    }
    dt
}

job_json_decode_param_table <- function(rows) {
    dt <- job_json_decode_table(rows)
    if (!nrow(dt)) {
        return(dt)
    }

    int_cols <- c(
        "param_index",
        "case_index",
        "object_id",
        "field_id",
        "field_index",
        "value_id",
        "index"
    )
    for (col in intersect(int_cols, names(dt))) {
        set(dt, NULL, col, as.integer(dt[[col]]))
    }

    if ("value_num" %in% names(dt)) {
        set(dt, NULL, "value_num", as.numeric(dt$value_num))
    }

    dt
}

job_json_decode_table <- function(rows) {
    if (is.null(rows) || !length(rows)) {
        return(data.table())
    }

    rows <- lapply(rows, as.list)
    cols <- unique(unlist(lapply(rows, names), use.names = FALSE))
    out <- data.table(.job_json_row = seq_along(rows))

    for (col in cols) {
        vals <- lapply(rows, function(row) {
            if (col %in% names(row)) row[[col]] else NA
        })

        scalar <- vlapply(vals, job_json_is_scalar)
        if (all(scalar)) {
            vec <- unlist(
                lapply(vals, function(x) if (is.null(x)) NA else x),
                use.names = FALSE
            )
            if (length(vec) == length(rows)) {
                set(out, NULL, col, vec)
            } else {
                set(out, NULL, col, vals)
            }
        } else {
            set(out, NULL, col, vals)
        }
    }

    set(out, NULL, ".job_json_row", NULL)
    out
}

job_json_is_scalar <- function(x) {
    is.null(x) || (is.atomic(x) && length(x) <= 1L)
}

# Parse an absolute Unix, Windows drive, or UNC path into its root and
# lexically normalized components, converting backslashes only for Windows
# paths so literal backslashes in Unix filenames remain intact.
job_json_split_path <- function(path) {
    is_win_path <- is_windows() || grepl("^[A-Za-z]:[/\\\\]|^\\\\\\\\", path)
    p <- if (is_win_path) gsub("\\\\", "/", path) else path
    if (grepl("^//[^/]+/[^/]+", p)) {
        m <- regmatches(p, regexpr("^//[^/]+/[^/]+", p))
        root <- m
        rest <- substring(p, nchar(m) + 1L)
    } else if (grepl("^[A-Za-z]:(/|$)", p)) {
        root <- substring(p, 1L, 2L)
        rest <- substring(p, 3L)
    } else if (startsWith(p, "/")) {
        root <- "/"
        rest <- p
    } else {
        return(NULL)
    }

    parts <- strsplit(rest, "/", fixed = TRUE)[[1L]]
    parts <- parts[nzchar(parts)]
    clean <- character(length(parts))
    n_clean <- 0L
    for (seg in parts) {
        if (seg == ".") {
            next
        } else if (seg == "..") {
            if (n_clean > 0L) n_clean <- n_clean - 1L
        } else {
            n_clean <- n_clean + 1L
            clean[[n_clean]] <- seg
        }
    }

    list(root = root, parts = clean[seq_len(n_clean)])
}

# Reassemble a split path using the current platform separator.
job_json_join_path <- function(sp) {
    if (identical(sp$root, "/")) {
        return(
            if (length(sp$parts)) {
                paste0("/", paste(sp$parts, collapse = "/"))
            } else {
                "/"
            }
        )
    }
    sep <- if (is_windows()) "\\" else "/"
    if (grepl("^[A-Za-z]:$", sp$root)) {
        if (length(sp$parts)) {
            paste0(sp$root, sep, paste(sp$parts, collapse = sep))
        } else {
            paste0(sp$root, sep)
        }
    } else {
        root_out <- if (sep == "\\") {
            gsub("/", "\\\\", sp$root, fixed = TRUE)
        } else {
            sp$root
        }
        if (length(sp$parts)) {
            paste0(root_out, sep, paste(sp$parts, collapse = sep))
        } else {
            root_out
        }
    }
}

# Compute a '/' relative path from base to target when both share the same
# filesystem root (case-insensitive for Windows drive/UNC roots, exact for
# path components); otherwise return target unchanged.
job_json_relative_path <- function(target, b_split) {
    t_split <- job_json_split_path(target)
    if (
        is.null(t_split) ||
            is.null(b_split) ||
            !identical(tolower(t_split$root), tolower(b_split$root))
    ) {
        return(target)
    }

    t_parts <- t_split$parts
    b_parts <- b_split$parts

    n_min <- min(length(t_parts), length(b_parts))
    common <- 0L
    if (n_min > 0L) {
        diff_idx <- which(t_parts[seq_len(n_min)] != b_parts[seq_len(n_min)])
        common <- if (length(diff_idx)) diff_idx[[1L]] - 1L else n_min
    }

    up <- length(b_parts) - common
    down <- if (length(t_parts) > common) {
        t_parts[(common + 1L):length(t_parts)]
    } else {
        character()
    }
    rel_parts <- c(rep.int("..", up), down)
    if (!length(rel_parts)) "." else paste(rel_parts, collapse = "/")
}

# Normalize existing directories directly (resolving OS aliases like /tmp ->
# /private/tmp) while keeping file leaves unresolved so destination symlinks
# preserve their intended identity across save_job() / read_job() round-trips.
job_json_norm_path <- function(path) {
    if (!length(path)) {
        return(character())
    }
    is_dir <- dir.exists(path)
    out <- character(length(path))
    if (any(is_dir)) {
        out[is_dir] <- normalizePath(path[is_dir], mustWork = FALSE)
    }
    if (any(!is_dir)) {
        out[!is_dir] <- run__unresolved_path(path[!is_dir])
    }
    out
}

job_json_encode_path <- function(path, base, relative) {
    if (is.null(path)) {
        return(NULL)
    }
    path <- as.character(path)
    out <- rep.int(NA_character_, length(path))
    ok <- !is.na(path)
    if (any(ok)) {
        norm_p <- job_json_norm_path(path[ok])
        if (relative) {
            base_norm <- normalizePath(base, mustWork = FALSE)
            b_split <- job_json_split_path(base_norm)
            norm_p <- vcapply(
                norm_p,
                job_json_relative_path,
                b_split = b_split,
                use.names = FALSE
            )
        }
        out[ok] <- norm_p
    }

    if (length(out) == 1L) out[[1L]] else out
}

job_json_decode_path <- function(path, base) {
    path <- job_json_scalar_character(path)
    if (is.null(path) || is.na(path)) {
        return(NA_character_)
    }
    if (!job_json_is_abs_path(path)) {
        joined <- file.path(base, path)
        # Preserve literal Unix filenames containing '\' while still restoring
        # legacy v2 manifests written with Windows relative backslashes.
        if (
            !is_windows() &&
                !file.exists(joined) &&
                grepl("\\\\", path, fixed = TRUE)
        ) {
            alt <- file.path(base, gsub("\\\\", "/", path))
            if (file.exists(alt)) joined <- alt
        }
        path <- joined
    }
    norm <- job_json_norm_path(path)
    dot_re <- if (is_windows()) {
        "(^|[/\\\\])\\.\\.?([/\\\\]|$)"
    } else {
        "(^|/)\\.\\.?(/|$)"
    }
    if (grepl(dot_re, norm)) {
        sp <- job_json_split_path(norm)
        if (!is.null(sp)) norm <- job_json_join_path(sp)
    }
    norm
}

job_json_decode_path_nullable <- function(path, base) {
    if (is.null(path)) {
        return(NULL)
    }
    out <- job_json_decode_path(path, base)
    if (is.na(out)) NULL else out
}

job_json_decode_path_vector <- function(path, base, null.ok = FALSE) {
    if (is.null(path)) {
        if (null.ok) {
            return(NULL)
        }
        return(character())
    }

    if (is.list(path) && !is.data.frame(path)) {
        return(vcapply(path, function(p) {
            out <- job_json_decode_path(p, base)
            if (is.na(out)) NA_character_ else out
        }))
    }

    vcapply(as.character(path), job_json_decode_path, base = base)
}

job_json_decode_epws <- function(path, base) {
    if (is.null(path)) {
        return(NULL)
    }
    if (!is.list(path) || is.data.frame(path)) {
        path <- as.list(path)
    }

    lapply(path, job_json_decode_path_nullable, base = base)
}

job_json_is_abs_path <- function(path) {
    grepl("^(/|[A-Za-z]:[/\\\\]|[/\\\\]{2})", path)
}

job_json_format_time <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    x <- as.POSIXct(x, origin = "1970-01-01")
    out <- rep(NA_character_, length(x))
    ok <- !is.na(x)
    out[ok] <- format(x[ok], "%Y-%m-%dT%H:%M:%OS3%z")
    if (length(out) == 1L) out[[1L]] else out
}

job_json_parse_time <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (inherits(x, "POSIXt")) {
        return(as.POSIXct(x))
    }
    if (is.list(x)) {
        x <- vcapply(x, function(i) {
            job_json_scalar_character(i) %||% NA_character_
        })
    }
    x <- as.character(x)
    out <- as.POSIXct(rep(NA_real_, length(x)), origin = "1970-01-01")
    ok <- !is.na(x) & nzchar(x)
    if (any(ok)) {
        out[ok] <- as.POSIXct(strptime(x[ok], "%Y-%m-%dT%H:%M:%OS%z", tz = ""))
    }
    if (length(out) == 1L) out[[1L]] else out
}

job_json_decode_value <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (!is.list(x) || is.data.frame(x)) {
        return(x)
    }
    lapply(x, job_json_decode_value)
}

job_json_decode_character_vector <- function(x) {
    if (is.null(x)) {
        return(character())
    }
    if (is.list(x)) {
        return(vcapply(x, function(i) {
            job_json_scalar_character(i) %||% NA_character_
        }))
    }
    as.character(x)
}

job_json_decode_optional_character <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (is.list(x)) {
        return(vcapply(x, function(i) {
            job_json_scalar_character(i) %||% NA_character_
        }))
    }
    as.character(x)
}

job_json_scalar_character <- function(x) {
    if (is.null(x)) {
        return(NULL)
    }
    if (is.list(x)) {
        if (!length(x)) {
            return(NULL)
        }
        x <- x[[1L]]
    }
    as.character(x)[[1L]]
}

job_json_scalar_integer <- function(x, default = NA_integer_) {
    if (is.null(x)) {
        return(default)
    }
    suppressWarnings(as.integer(job_json_scalar_character(x)))
}

job_json_scalar_numeric <- function(x, default = NULL) {
    if (is.null(x)) {
        return(default)
    }
    suppressWarnings(as.numeric(job_json_scalar_character(x)))
}

job_json_scalar_logical <- function(x, default = NA) {
    if (is.null(x)) {
        return(default)
    }
    as.logical(x)[[1L]]
}

job_json_scalar_or_null <- function(x) {
    if (length(x) == 0L || is.null(x) || (length(x) == 1L && is.na(x))) {
        NULL
    } else {
        x
    }
}

job_json_env_get <- function(env, name, default = NULL) {
    if (exists(name, envir = env, inherits = FALSE)) {
        get(name, envir = env, inherits = FALSE)
    } else {
        default
    }
}

job_json_get <- function(x, name, default = NULL) {
    if (!is.null(x) && name %in% names(x)) x[[name]] else default
}

# vim: set fdm=marker:
