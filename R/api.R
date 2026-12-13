#' Access the EnergyPlus library API
#'
#' Create a managed interface to a stock EnergyPlus 9.5 through 26.2 installation
#' directly (or 9.4 through 26.2 via package-owned workers in `backend = "api"`
#' and [eplus_session()]). The four
#' groups use the same method names as the bundled Python API, with an explicit
#' managed `state` argument. This experimental interface does not change CLI jobs.
#'
#' @param eplus EnergyPlus version or installation directory. Releases 9.5, 9.6,
#'   22.1, 22.2, 23.1, 23.2, 24.1, 24.2, 25.1, 25.2, 26.1 and 26.2 can be opened
#'   directly with `eplus_api()`; release 9.4 is supported only inside isolated
#'   workers via `backend = "api"` and [eplus_session()].
#' @return An environment with `state_manager`, `functional`, `runtime`, and
#'   `exchange` groups, and `info()`, `methods()`, and `close()` methods.
#' @details
#' `state_manager$new_state()` returns an opaque state. Use `reset_state(state)`
#' before re-running a completed state, and `delete_state(state)` when finished.
#' Reset invalidates callbacks, requests, functional objects, and data handles.
#' `state_manager$status(state)` reports the phase, generation, and stop reason.
#'
#' `functional$psychrometrics(state)`, `glycol(state, name)`, and
#' `refrigerant(state, name)` create state-bound objects with Python-compatible
#' methods. Each property method still takes its owning state. Public resource
#' deletion invalidates the R object; stock 25.1 and later may retain native allocations.
#' Standalone factories support water and steam, matching the stock Python SDK.
#' `functional$ep_version()` returns the full version string as an R character.
#' On 9.4/9.5, which lack a native version getter, `info()$identity_source` records
#' identification from matching SDK version/build constants, library generation
#' symbols and the selected CLI build. The library is never replaced by discovery.
#' The 9.4/9.5 runtime cannot suppress console output: enabling output is a managed
#' no-op, while requesting suppression reports a capability error. The selected
#' IDD is supplied explicitly; native helper flags require prior external preparation.
#' On Linux 9.6, the reviewed bundled CPython 3.7 dependency needs a valid native
#' wide program name before each interpreter initialization. The host supplies
#' this through its public dependency API, after checking the selected library,
#' ABI and inactive interpreter. `info()$python_runtime` reports the copied
#' dependency version, path and wide-character size after this check. An already
#' initialized or conflicting Python runtime is rejected before native execution.
#' `current_sim_time()` on 9.4/9.5 requires an owned, observed running lifecycle;
#' protected environment/zone hooks supply relative elapsed hours, resetting after
#' warmup. It is unavailable on borrowed states or before a run. Calendar years
#' are not inferred. On 9.4/9.5/9.6, `minutes()` uses the modern rounded convention.
#'
#' On 9.4/9.5/9.6/22.1, early stop requests are deferred until a completed formal weather
#' zone boundary, because earlier report finalization can dereference uninitialized
#' stock resilience tables. After callback failure, user delivery stays disabled
#' and the original condition is rethrown after native return. A design-only run
#' without weather completes its configured finite run before that rethrow.
#' Mandatory external HVAC calculation callbacks are unavailable on these releases
#' because deferred failure cannot safely supply their missing calculations.
#' Standalone functional files are isolated in a temporary state-owned directory.

#' Property objects are invalidated when a simulation begins.
#'
#' Register callbacks through `runtime$callback_*(state, f)`, then call
#' `runtime$run_energyplus(state, command_line_args)`. The program name is added
#' automatically. Prepared IDF and epJSON input must declare the selected engine
#' version; a mismatch fails before starting the native run. State callbacks receive
#' the managed state; progress/message
#' callbacks receive their native payload, and the functional error callback
#' receives severity and message. Callbacks run synchronously on the R thread.
#' A native proxy blocks foreign-thread delivery and reports failure after return.
#' Up to 256 callbacks may be retained in one R process across all states.
#' Errors and interrupts are saved inside the callback, request an orderly stop,
#' and are rethrown only after native return and state deletion. `stop_simulation`
#' is a user stop, distinct from complete simulation. The return value is the
#' native integer exit code; inspect state status to distinguish completion.
#'
#' Exchange handles are numeric objects bound to state, generation, and kind.
#' Queries and actions requiring initialized data must run in a ready callback.
#' Passing a handle from another state, kind, or reset generation is rejected
#' before calling C. Invalid native exchange values are checked with the API
#' error flag. `get_api_data(state)` copies a data frame and uses `freeAPIData()`.
#' Releases before 23.2 have no safely releasable discovery array, so discovery
#' reports a capability error. In 23.2/24.1 the common data frame has `unit = NA`;
#' the reconstructed CSV uses an empty unit field for unavailable unit metadata.
#' The 23.2 key/type field semantics are normalized to later releases.
#' `calendar_year()` is unavailable before 23.2; `year()` remains the EPW year.
#' On 24.2, bracketed native units such as `[C]` are normalized to `C`.
#' `methods()` lists exact bindings, arguments, ownership, and unsupported methods.
#' Its `implementation` and `provenance` columns distinguish native operations,
#' reviewed managed adapters, and unavailable operations for the selected release.
#'
#' `list_available_api_data_csv()` returns a character string reconstructed from
#' that safely released data, without calling the unfreeable native CSV allocator.
#' The `plugin_only` column identifies global/trend methods available only to
#' executable-hosted R plugins. For rows with `managed_plugin_trend = TRUE`,
#' `status` and `plugin_only` describe the native binding; declared host R trends
#' provide separate conditional managed support. Their handles remain state-
#' and kind-bound.
#' Missing globals return a negative handle without entering the native fatal path;
#' negative plugin handles cannot be used for reading or writing. Native trend
#' aggregates require `count >= 2` across the reviewed releases. For native plugin handles,
#' `get_trend_value()` remains disabled:
#' the native upper index check permits an out-of-bounds read. Separately,
#' [eplus_plugin()] can declare bounded R-managed trends with safe lookup and
#' indexed reads and aggregates through these same method names, without PythonPlugin
#' objects. Managed average/minimum/maximum/sum accept any positive count within
#' valid history, including one. Managed direction requires at least two samples
#' and returns a least-squares slope in source-value units per elapsed simulation
#' hour, positive for values increasing chronologically; see [eplus_plugin()].
#'
#' Supported releases are 9.4, 9.5, 9.6, 22.1, 22.2, 23.1, 23.2, 24.1,
#' 24.2, 25.1, 25.2, 26.1 and 26.2. R and the selected native library must both
#' be 64-bit and have matching architectures; an x86-64 installation cannot load
#' in arm64 R. The 9.4 library is available only through fresh job/session workers.
#' Compatibility preserves R contracts, not identical numerical physics across releases.
#' Acceptance covers one selected stock installation in a fresh matching-architecture
#' R process, including its sequential owned lifecycles. High-level jobs and sessions
#' provide that worker isolation. Mixing different EnergyPlus installations or
#' bundled Python runtimes in one low-level R process has not been validated.
#' `close()` releases owned loader references; the operating system may retain
#' dependency libraries and their globals after those references are released.

#' The maintained CI matrix checks every release on Linux x86-64, reviewed older
#' ABI representatives on matching 64-bit macOS and Windows, and the full 26.1/26.2
#' regression on all three platforms. Other OS/release combinations are not
#' established by those representative cells.
#'
#' The main capability differences are:
#' \tabular{lll}{
#' Releases \tab API discovery / calendar year \tab API data units \cr
#' 9.4--23.1 \tab unavailable / unavailable \tab unavailable \cr
#' 23.2--24.1 \tab managed normalized copy / native \tab missing (`NA`) \cr
#' 24.2--26.2 \tab managed normalized copy / native \tab native normalized units \cr
#' }
#' Prepared-input object names are managed from the model rather than the native
#' getter whose allocated strings cannot all be released. Host-managed trend
#' samples and aggregates work independently of native PythonPlugin declarations
#' across the supported range. The unsafe native individual trend reader remains
#' unavailable. Executable plugin export is separately restricted to 26.1/26.2
#' and rejects host-managed trends; see [export_eplus_plugin()].
#'
#' `callback_register_external_hvac_manager()` uses the same callback safety
#' boundary as other runtime hooks, but replaces the native HVAC manager entirely.
#' This is an experimental engine interface, not a general HVAC control hook;
#' the caller must supply its HVAC calculations. Native initialization is limited.
#'
#' EnergyPlus 9.4 runs only in a fresh package-owned job or session worker.
#' Use `backend = "api"`, a backend initialization function, or [eplus_session()].
#' Direct `eplus_api("9.4")` calls are rejected because its state handles do not
#' isolate native globals and invalid command-line arguments can exit the host.
#' A 9.4 worker owns one API and one state lifetime; resetting, replacing the state,
#' or opening another API is unavailable. Its native library and callback proxies
#' remain pinned until worker exit because `stateDelete()` leaves global callback
#' pointers alive. Functional, runtime and exchange calls use the same method names
#' inside the worker, with unavailable operations reported as capability errors.
#'
#' Each group's `clear_callbacks()` detaches its user functions across this API's
#' states, including during a callback. Native proxies remain pinned until reset
#' or delete, so clearing does not recover callback capacity. Host session/plugin
#' callbacks and callbacks supplying external HVAC/component calculations remain
#' active. Other API objects and the other callback group are unaffected.
#'
#' Input/weather path queries read captured run metadata. Object-name queries
#' lazily convert a frozen copy of the prepared IDF with stock `--convert-only`,
#' then cache epJSON keys (epJSON input needs no conversion). Names retain snapshot
#' key order; this interface does not promise native ordering. No allocating native
#' getter is called. Queries require a ready callback. Low-level runs requesting
#' EPMacro, ExpandObjects or a custom IDD cannot supply this metadata; prepare the
#' input first. Executable-hosted plugins lack this R launch context and report
#' metadata unavailable. Reset discards metadata; source edits after run entry do
#' not change the captured object names.
#'
#' `rdyncall` is optional and is loaded only here. A build containing its native
#' callback-boundary fix (PR 75), existing-handle dynport loading and signature
#' metadata are required. A quarantined R process checks error,
#' interrupt and return-conversion behavior; package version alone is insufficient
#' until the fix has an official release. Start a fresh R process if rdyncall
#' was already loaded by other code. EnergyPlus is loaded lazily and its
#' version/API identity is checked. Do not serialize live API objects to workers.
#'
#' `close()` deletes states and resources before unloading the library (9.4 retains
#' the library and callbacks until its worker exits). A
#' finalizer is a fallback. Close/reset/delete and nested runs are rejected during
#' simulation. Original library leaks are not repaired: use a fresh R process
#' for each long-lived simulation lifecycle. PythonPlugin models and clone are outside this scope. Job integration uses
#' `backend = "api"`; [eplus_session()] provides live worker stepping and pause.
#' @examples
#' \dontrun{
#' api <- eplus_api("26.1")
#' state <- api$state_manager$new_state()
#' psych <- api$functional$psychrometrics(state)
#' psych$relative_humidity_b(state, 24, 0.009, 101325)
#' api$state_manager$delete_state(state)
#' api$close()
#'
#' # Feedback control requires a prepared model with ZONE ONE and a constant
#' # HEATING SETPOINT schedule connected to that zone's heating thermostat.
#' api <- eplus_api("26.1")
#' state <- api$state_manager$new_state()
#' exchange <- api$exchange
#' control <- new.env(parent = emptyenv())
#' control$handles <- NULL
#' control$previous_temperature <- NULL
#' exchange$request_variable(state, "Zone Mean Air Temperature", "ZONE ONE")
#'
#' # Write before the predictor reads the thermostat schedule. The first step
#' # keeps native control because no completed zone measurement exists yet.
#' api$runtime$callback_begin_system_timestep_before_predictor(state, function(s) {
#'     if (!exchange$api_data_fully_ready(s) || exchange$warmup_flag(s) ||
#'         exchange$kind_of_sim(s) != 3L) return(invisible(NULL))
#'     if (is.null(control$handles)) {
#'         control$handles <- list(
#'             temperature = exchange$get_variable_handle(
#'                 s, "Zone Mean Air Temperature", "ZONE ONE"
#'             ),
#'             heating = exchange$get_actuator_handle(
#'                 s, "Schedule:Constant", "Schedule Value", "HEATING SETPOINT"
#'             )
#'         )
#'     }
#'     if (!is.null(control$previous_temperature)) {
#'         # Bound the proportional control result to 18–23 degrees Celsius.
#'         heating <- max(18, min(23, 21 + 0.8 * (21 - control$previous_temperature)))
#'         exchange$set_actuator_value(s, control$handles$heating, heating)
#'     }
#' })
#'
#' # Save the completed zone measurement for the following control step.
#' api$runtime$callback_end_zone_timestep_after_zone_reporting(state, function(s) {
#'     if (!exchange$api_data_fully_ready(s) || exchange$warmup_flag(s) ||
#'         exchange$kind_of_sim(s) != 3L) return(invisible(NULL))
#'     control$previous_temperature <- exchange$get_variable_value(
#'         s, control$handles$temperature
#'     )
#' })
#' # Explicit cleanup also runs if the controller or simulation raises an error.
#' tryCatch(
#'     api$runtime$run_energyplus(state, c(
#'         "-w", "weather.epw", "-d", "api-output", "prepared-model.idf"
#'     )),
#'     finally = api$close()
#' )
#' }
#' @useDynLib eplusr, .registration = TRUE
#' @export
eplus_api <- function(eplus = "26.1") {
    config <- if (
        is.character(eplus) && length(eplus) == 1L && is_eplus_path(eplus)
    ) {
        resolve_eplus_dir_config(eplus)
    } else {
        suppressMessages(eplus_config(eplus))
    }
    api94__check_constructor(as.character(config$version))
    api_profile__select(config$version)
    api__check_bridge()
    api__load(config$dir, as.character(config$version))
}

# Track the one active native simulation in this R process, across API objects.
api__running <- new.env(parent = emptyenv())
api__running$state <- NULL
api__running$plugin_depth <- 0L
api__bridge_cache <- new.env(parent = emptyenv())

# Restrict the global-state 9.4 library to one package-owned disposable worker lifecycle.
api94__check_constructor <- function(version) {
    if (isTRUE(api__running$legacy94_claimed)) {
        api__error(
            "EnergyPlus 9.4 owns this fresh worker; create another job or session for another API lifecycle."
        )
    }
    if (!identical(version, "9.4.0")) {
        return(invisible(NULL))
    }
    if (!identical(api__running$worker_pid, Sys.getpid())) {
        api__error(
            "EnergyPlus 9.4 requires a package-owned fresh worker; use backend = 'api', a backend initialization function, or eplus_session()."
        )
    }
    # Native state deletion does not retire global runtime and functional error callbacks.
    api__running$legacy94_claimed <- TRUE
    invisible(NULL)
}

# Throw a conventional R condition before an invalid request can reach native code.
api__error <- function(message) {
    stop(structure(
        list(message = message, call = NULL),
        class = c("eplusr_api_error", "error", "condition")
    ))
}

# Probe only rdyncall in a child: an unfixed bridge must never enter EnergyPlus.
api__probe_bridge <- function() {
    previous <- options(warn = 2)
    on.exit(options(previous), add = TRUE)
    checks <- list(
        list(fun = function() stop("callback probe"), reason = "r_error"),
        list(fun = function() new.env(), reason = "boundary_error"),
        list(
            fun = function() {
                stop(structure(
                    list(message = "callback interrupt", call = NULL),
                    class = c("interrupt", "condition")
                ))
            },
            reason = "r_interrupt"
        )
    )
    vapply(
        checks,
        function(check) {
            callback <- rdyncall::ccallback(")i", check$fun)
            result <- tryCatch(
                rdyncall::dyncall(callback, ")i"),
                error = identity,
                interrupt = identity
            )
            status <- rdyncall::callback_status(callback)
            identical(result, 0L) &&
                isTRUE(status$disabled) &&
                identical(status$disable_reason, check$reason) &&
                status$error_invocations == 1
        },
        logical(1)
    )
}

# Cache capability proof by package location and PID, rather than an unreleased version label.
api__check_bridge <- function() {
    was_loaded <- isNamespaceLoaded("rdyncall")
    if (!requireNamespace("rdyncall", quietly = TRUE)) {
        api__error(
            "Install a rdyncall build containing the PR #75 callback-boundary fix to use eplus_api()."
        )
    }
    if (!"libhandle" %in% names(formals(rdyncall::dynport_load_into))) {
        api__error(
            "Install a rdyncall build supporting existing-handle dynport loading."
        )
    }
    location <- normalizePath(system.file(package = "rdyncall"))
    key <- paste(
        Sys.getpid(),
        location,
        file.info(file.path(location, "DESCRIPTION"))$mtime
    )
    namespace <- asNamespace("rdyncall")
    proof <- api__bridge_cache[[key]]
    # Reloading a namespace ends the prior native capability proof, even at the same version.
    if (is.list(proof) && identical(proof$namespace, namespace)) {
        return(invisible(NULL))
    }
    if (was_loaded) {
        api__error(
            "Restart R before enabling the library API: rdyncall was already loaded without an API safety check."
        )
    }
    probe <- api__probe_bridge
    environment(probe) <- baseenv()
    safe <- tryCatch(
        # Coverage-instrumented cold startup needs more time than the callback checks.
        callr::r(probe, libpath = .libPaths(), timeout = 120),
        error = function(e) {
            api__error(paste0(
                "rdyncall safety probe failed: ",
                conditionMessage(e)
            ))
        }
    )
    if (!all(safe)) {
        api__error(
            "This rdyncall build does not contain the complete callback-boundary fix (PR #75)."
        )
    }
    api__bridge_cache[[key]] <- list(namespace = namespace)
    invisible(NULL)
}

# Resolve the stock library basename for each supported installation layout.
api__library_name <- function(
    os = .Platform$OS.type,
    sysname = Sys.info()[["sysname"]]
) {
    if (os == "windows") {
        "EnergyPlusAPI.dll"
    } else if (sysname == "Darwin") {
        "libenergyplusapi.dylib"
    } else {
        "libenergyplusapi.so"
    }
}

# Pre-parse native signature argument codes once per method instead of per invocation.
api__parse_signature_types <- function(signature) {
    if (!nzchar(signature)) {
        return(character())
    }
    arguments <- strsplit(signature, ")", fixed = TRUE)[[1L]][1L]
    arguments <- gsub("\\*<[^>]+>|\\*[A-Za-z]", "p", arguments)
    strsplit(arguments, "", fixed = TRUE)[[1L]]
}

# Construct managed groups above the real/fake native-call seam used by lifecycle tests.
api__construct <- function(ctx) {
    # Attach ABI metadata from generated wrappers without storing another signature table.
    ctx$manifest$methods <- lapply(ctx$manifest$methods, function(spec) {
        spec$signature <- if (nzchar(spec$symbol)) {
            ctx$signatures[[spec$symbol]]
        } else {
            ""
        }
        if (is.null(spec$signature)) {
            spec$signature <- ""
        }
        # Report whether a method enters C or supplies reviewed R behavior instead.
        spec$implementation <- if (spec$status != "supported") {
            "unsupported"
        } else if (!nzchar(spec$symbol) || spec$kind == "api_data_csv") {
            "managed"
        } else {
            "native"
        }
        spec$provenance <- paste0(
            "EnergyPlus ",
            ctx$manifest$energyplus,
            ": ",
            if (spec$implementation == "native") spec$symbol else spec$kind
        )
        if (
            spec$kind %in%
                c("api_data", "api_data_csv") &&
                ctx$manifest$energyplus %in% c("23.2.0", "24.1.0")
        ) {
            spec$provenance <- paste0(
                spec$provenance,
                "; generated four-pointer layout; units unavailable (NA in data, empty in CSV)"
            )
        }
        spec
    })
    ctx$legacy94 <- identical(ctx$manifest$energyplus, "9.4.0")
    ctx$defer_early_stop <- numeric_version(ctx$manifest$energyplus) <= "22.1"
    ctx$pid <- Sys.getpid()
    ctx$closed <- FALSE
    ctx$next_id <- 0L
    ctx$states <- new.env(parent = emptyenv())
    ctx$quarantined <- FALSE
    ctx$native_depth <- 0L
    ctx$plugin_depth <- 0L
    ctx$plugin_mode <- FALSE
    native <- ctx$call
    # Native callbacks also occur in standalone functional calls; guard their teardown.
    ctx$call <- function(symbol, arguments = list()) {
        ctx$native_depth <- ctx$native_depth + 1L
        on.exit(
            {
                ctx$native_depth <- ctx$native_depth - 1L
            },
            add = TRUE
        )
        native(symbol, arguments)
    }
    api <- new.env(parent = emptyenv())
    ctx$api <- api
    for (group in c("state_manager", "functional", "runtime", "exchange")) {
        api[[group]] <- api__group(ctx, group)
    }
    # Inspect lifecycle metadata without exposing the native state pointer.
    api$state_manager$status <- function(state) {
        entry <- api__entry(ctx, state, allow_closed = TRUE)
        status <- list(
            phase = entry$phase,
            generation = entry$generation,
            stop_reason = entry$stop_reason,
            exit_code = entry$exit_code
        )
        if (length(entry$plugins)) {
            status$plugins <- plugin__status(entry)
        }
        status
    }
    # Identify the library and process associated with this managed API.
    api$info <- function() {
        list(
            version = ctx$version,
            identity_source = ctx$identity_source %||%
                "selected library native version getter",
            api_version = ctx$api_version,
            abi = ctx$manifest$abi,
            library = ctx$library,
            python_runtime = ctx$python_runtime,
            pid = ctx$pid,
            closed = ctx$closed
        )
    }
    # Expose the versioned signature, support, and ownership contract for every method.
    api$methods <- function() {
        rows <- lapply(ctx$manifest$methods, function(x) {
            # Native method status remains independent of conditional R-managed trend support.
            x$managed_plugin_trend <- x$group == "exchange" &&
                x$method %in%
                    c(
                        "get_trend_handle",
                        "get_trend_value",
                        "get_trend_average",
                        "get_trend_min",
                        "get_trend_max",
                        "get_trend_sum",
                        "get_trend_direction"
                    )
            x$parameters <- paste(unlist(x$parameters), collapse = ", ")
            as.data.frame(x, stringsAsFactors = FALSE)
        })
        do.call(rbind, rows)
    }
    # Drain owned states before releasing the optional native library.
    api$close <- function() api__close(ctx)
    reg.finalizer(
        api,
        function(object) {
            if (
                !ctx$closed &&
                    !ctx$quarantined &&
                    ctx$pid == Sys.getpid() &&
                    ctx$native_depth == 0L &&
                    is.null(api__running$state) &&
                    api__running$plugin_depth == 0L
            ) {
                api__close(ctx)
            }
        },
        onexit = TRUE
    )
    class(api) <- "EnergyPlusAPI"
    lockEnvironment(api, bindings = TRUE)
    api
}

# Create callable group methods from a fixed manifest, including explicit unsupported entries.
api__group <- function(ctx, group, resource = NULL) {
    output <- new.env(parent = emptyenv())
    entries <- Filter(function(x) x$group == group, ctx$manifest$methods)
    for (spec in entries) {
        output[[spec$method]] <- api__method(ctx, spec, resource)
    }
    output
}

# Preserve Python argument names without a separate hand-written wrapper for each scalar call.
api__method <- function(ctx, spec, resource) {
    arg_types <- api__parse_signature_types(spec$signature)
    returns_void <- endsWith(spec$signature, ")v")
    method <- function() {
        api__invoke(
            ctx,
            spec,
            as.list(environment()),
            resource,
            arg_types = arg_types,
            returns_void = returns_void
        )
    }
    parameters <- unlist(spec$parameters)
    formals(method) <- as.pairlist(stats::setNames(
        rep(list(quote(expr = )), length(parameters)),
        parameters
    ))
    method
}

# Check state identity, process, and lifecycle before a native pointer is retrieved.
api__entry <- function(ctx, state, allow_closed = FALSE) {
    if (
        !inherits(state, "EnergyPlusState") ||
            !identical(attr(state, "owner"), ctx)
    ) {
        api__error(
            "State belongs to a different API or is not a managed EnergyPlus state."
        )
    }
    if (ctx$pid != Sys.getpid()) {
        api__error(
            "Live EnergyPlus objects cannot be used in another R process."
        )
    }
    entry <- attr(state, "entry")
    if (!allow_closed && (ctx$closed || entry$closed)) {
        api__error("EnergyPlus state or API is closed.")
    }
    if (!allow_closed && ctx$ffi$null(entry$pointer)) {
        api__error(
            "A live state pointer cannot be serialized or restored from an R object."
        )
    }
    entry
}

# Keep only records in the registry; an unused state can still reach its finalizer.
api__new_state <- function(ctx) {
    if (ctx$closed) {
        api__error("EnergyPlus API is closed.")
    }
    if (ctx$native_depth > 0L || !is.null(api__running$state)) {
        api__error("Cannot create a state inside an active native callback.")
    }
    if (ctx$pid != Sys.getpid()) {
        api__error("Create EnergyPlus states in their owning R process.")
    }
    if (isTRUE(ctx$legacy94) && ctx$next_id > 0L) {
        api__error(
            "EnergyPlus 9.4 permits one state lifetime per fresh worker; start another job or session."
        )
    }
    pointer <- ctx$call("stateNew")
    if (ctx$ffi$null(pointer)) {
        api__error("EnergyPlus could not allocate a state.")
    }
    ctx$next_id <- ctx$next_id + 1L
    entry <- new.env(parent = emptyenv())
    entry$id <- as.character(ctx$next_id)
    entry$pointer <- pointer
    entry$generation <- 0L
    entry$phase <- "created"
    entry$closed <- FALSE
    entry$running <- FALSE
    entry$initialized <- FALSE
    entry$stop_reason <- NULL
    entry$exit_code <- NULL
    entry$condition <- NULL
    entry$callbacks <- list()
    entry$callback_records <- list()
    entry$resources <- list()
    entry$plugins <- list()
    entry$trend_lifecycle <- FALSE
    entry$functional_directory <- NULL
    entry$callback_directory <- NULL
    entry$input_metadata <- NULL
    ctx$states[[entry$id]] <- entry
    state <- new.env(parent = emptyenv())
    class(state) <- "EnergyPlusState"
    attr(state, "owner") <- ctx
    attr(state, "entry") <- entry
    reg.finalizer(
        state,
        function(object) {
            if (
                !entry$closed &&
                    !entry$running &&
                    !ctx$quarantined &&
                    ctx$pid == Sys.getpid() &&
                    ctx$native_depth == 0L &&
                    api__running$plugin_depth == 0L
            ) {
                api__dispose(ctx, entry)
            }
        },
        onexit = TRUE
    )
    lockEnvironment(state, bindings = TRUE)
    api_legacy__prepare(ctx, entry, state)
    state
}

# Release public resources before the native state; keep callback references until deletion returns.
api__dispose <- function(ctx, entry) {
    if (entry$closed) {
        return(invisible(NULL))
    }
    if (
        entry$running ||
            ctx$native_depth > 0L ||
            ctx$plugin_depth > 0L ||
            api__running$plugin_depth > 0L ||
            !is.null(api__running$state)
    ) {
        api__error(
            "Cannot delete a state while EnergyPlus or an R plugin is running."
        )
    }
    # User finalizers run only at an R boundary, before native resources disappear.
    plugin__finish(ctx, entry)
    for (resource in entry$resources) {
        api__delete_resource(ctx, entry, resource)
    }
    ctx$call("stateDelete", list(entry$pointer))
    if (!is.null(entry$functional_directory)) {
        unlink(entry$functional_directory, recursive = TRUE)
    }
    entry$closed <- TRUE
    entry$phase <- "closed"
    entry$pointer <- NULL
    entry$input_metadata <- NULL
    # 9.4 stateDelete leaves global callback pointers alive; their trampolines live until worker exit.
    if (!isTRUE(ctx$legacy94)) {
        for (callback in entry$callbacks) {
            ctx$ffi$release(callback)
        }
        entry$callbacks <- list()
        entry$callback_records <- list()
    }
    entry$resources <- list()
    # Closed 9.4 entries keep their callback closures reachable from the process-pinned context.
    if (!isTRUE(ctx$legacy94)) {
        rm(list = entry$id, envir = ctx$states)
    }
    invisible(NULL)
}

# Reset ends all prior native registrations and invalidates every typed child handle.
api__reset <- function(ctx, entry) {
    if (
        entry$running ||
            ctx$native_depth > 0L ||
            ctx$plugin_depth > 0L ||
            api__running$plugin_depth > 0L ||
            !is.null(api__running$state)
    ) {
        api__error(
            "Cannot reset a state while EnergyPlus or an R plugin is running."
        )
    }
    plugin__finish(ctx, entry)
    # The public invocation boundary reports this once after retiring the failed state.
    if (!is.null(entry$condition)) {
        return(invisible(NULL))
    }
    entry$plugins <- list()
    entry$trend_lifecycle <- FALSE
    for (resource in entry$resources) {
        api__delete_resource(ctx, entry, resource)
    }
    ctx$call("stateReset", list(entry$pointer))
    entry$generation <- entry$generation + 1L
    entry$input_metadata <- NULL
    entry$phase <- "created"
    entry$initialized <- FALSE
    entry$condition <- NULL
    entry$stop_reason <- NULL
    entry$exit_code <- NULL
    for (callback in entry$callbacks) {
        ctx$ffi$release(callback)
    }
    entry$callbacks <- list()
    entry$callback_records <- list()
    entry$resources <- list()
    invisible(NULL)
}

# An explicit API close drains all owned states before its library reference is released.
api__close <- function(ctx) {
    if (ctx$pid != Sys.getpid()) {
        api__error(
            "Live EnergyPlus objects cannot be closed in another R process."
        )
    }
    if (ctx$quarantined) {
        api__error(
            "An unexpected native unwind quarantined this API; exit this R process."
        )
    }
    if (ctx$closed) {
        return(invisible(NULL))
    }
    if (!ctx$ffi$live()) {
        api__error(
            "The native library reference is no longer live; do not serialize API objects."
        )
    }
    entries <- as.list(ctx$states)
    if (
        ctx$native_depth > 0L ||
            ctx$plugin_depth > 0L ||
            api__running$plugin_depth > 0L ||
            !is.null(api__running$state) ||
            any(vapply(entries, function(x) x$running, logical(1)))
    ) {
        api__error("Cannot close an API while EnergyPlus is running.")
    }
    condition <- NULL
    for (entry in entries) {
        # Pinned retired states keep callbacks alive, but their run condition was already delivered.
        was_open <- !entry$closed
        api__dispose(ctx, entry)
        if (was_open && is.null(condition)) condition <- entry$condition
    }
    if (isTRUE(ctx$legacy94)) {
        # Neither public deletion nor reset provides a reviewed global callback retirement contract.
        api__running$legacy94_retained <- ctx
    } else {
        ctx$ffi$unload()
    }
    ctx$closed <- TRUE
    # Report cleanup failure only after every state and the library have been drained.
    if (!is.null(condition)) {
        stop(condition)
    }
    invisible(NULL)
}

# Give standalone functional initialization its own files, restoring the user's working directory.
api__functional_directory <- function(entry) {
    if (is.null(entry$functional_directory)) {
        entry$functional_directory <- tempfile("eplusr-functional-")
        dir.create(entry$functional_directory)
    }
    entry$functional_directory
}

# Initialize tables once for standalone functional calls; a running engine owns its initialization.
api__initialize <- function(ctx, entry) {
    if (!entry$initialized) {
        if (!entry$running) {
            ctx$call("initializeFunctionalAPI", list(entry$pointer))
        }
        entry$initialized <- TRUE
    }
    invisible(NULL)
}

# Retain state/generation ownership for resource pointers and pure psychrometric views.
api__resource <- function(ctx, entry, state, kind, arguments) {
    api__initialize(ctx, entry)
    resource <- new.env(parent = emptyenv())
    resource$kind <- kind
    resource$state_id <- entry$id
    resource$generation <- entry$generation
    resource$closed <- FALSE
    resource$pointer <- NULL
    if (kind != "psychrometrics") {
        symbol <- if (kind == "glycol") "glycolNew" else "refrigerantNew"
        resource$pointer <- ctx$call(symbol, c(list(entry$pointer), arguments))
        if (ctx$ffi$null(resource$pointer)) {
            api__error(paste("Unknown EnergyPlus", kind, "name."))
        }
    }
    entry$resources[[length(entry$resources) + 1L]] <- resource
    output <- api__group(ctx, kind, resource)
    # The view pins its state and API until all property-method closures are released.
    attr(output, "state") <- state
    class(output) <- "EnergyPlusFunctional"
    lockEnvironment(output, bindings = TRUE)
    output
}

# Stock public deleters can be no-ops; R validity ends regardless of native reclamation.
api__delete_resource <- function(ctx, entry, resource) {
    if (resource$closed) {
        return(invisible(NULL))
    }
    if (resource$kind != "psychrometrics") {
        symbol <- if (resource$kind == "glycol") {
            "glycolDelete"
        } else {
            "refrigerantDelete"
        }
        ctx$call(symbol, list(entry$pointer, resource$pointer))
    }
    resource$closed <- TRUE
    resource$pointer <- NULL
    invisible(NULL)
}

# Validate ordinary scalar arguments against the native signature, never coercing arbitrary objects.
api__arguments <- function(signature, values, parameters, types = NULL) {
    # Typed pointers occupy one native argument, including pointers to named structs.
    if (is.null(types)) {
        types <- api__parse_signature_types(signature)
    }
    for (i in seq_along(values)) {
        type <- types[i]
        value <- values[[i]]
        if (type == "Z") {
            if (!is.character(value) || length(value) != 1L || is.na(value)) {
                api__error("Expected one non-missing string.")
            }
            values[[i]] <- enc2utf8(value)
        } else if (type %in% c("i", "I", "d")) {
            if (
                (!is.numeric(value) && !is.logical(value)) ||
                    length(value) != 1L ||
                    !is.finite(value)
            ) {
                api__error("Expected one finite numeric or logical scalar.")
            }
            if (
                type != "d" &&
                    (value != trunc(value) ||
                        abs(value) > .Machine$integer.max ||
                        (type == "I" && value < 0))
            ) {
                api__error("Expected a representable C integer.")
            }
            values[[i]] <- if (type == "d") {
                as.double(value)
            } else {
                as.integer(value)
            }
        }
    }
    # Native forecast tables index a 24-hour day and the configured zone-step interval.
    hour_index <- match("hour", parameters)
    if (
        !is.na(hour_index) &&
            (values[[hour_index]] < 0 || values[[hour_index]] > 23)
    ) {
        api__error("Forecast hour must be between 0 and 23.")
    }
    values
}

# Typed numeric handles prevent stale or cross-kind C array indices after a reset.
api__handle <- function(value, ctx, entry, kind) {
    structure(
        as.integer(value),
        class = c("EnergyPlusHandle", "integer"),
        owner = ctx,
        state_id = entry$id,
        generation = entry$generation,
        kind = kind
    )
}

# Accept only the handle kind expected by its getter/setter before discarding R metadata.
api__check_handle <- function(value, ctx, entry, kind) {
    if (
        !inherits(value, "EnergyPlusHandle") ||
            !identical(attr(value, "owner"), ctx) ||
            !identical(attr(value, "state_id"), entry$id) ||
            !identical(attr(value, "generation"), entry$generation) ||
            !identical(attr(value, "kind"), kind)
    ) {
        api__error(
            "Handle belongs to another state, reset generation, or data kind."
        )
    }
    if (
        kind %in% c("plugin_global", "plugin_trend") && as.integer(value) < 0L
    ) {
        api__error(
            "Plugin variable was not found; cannot use a negative handle."
        )
    }
    as.integer(value)
}

# Retain the first callback condition and its stop category at every safe return boundary.
api__retain_callback_failure <- function(entry, condition) {
    if (is.null(condition)) {
        return(invisible(NULL))
    }
    entry$condition <- entry$condition %||% condition
    entry$stop_reason <- if (inherits(entry$condition, "interrupt")) {
        "interrupt"
    } else {
        "callback_error"
    }
    invisible(NULL)
}

# Diagnose foreign-thread delivery and bridge-level marshalling failures on the R thread.
api__callback_failure <- function(ctx, entry) {
    for (callback in entry$callbacks) {
        diagnostic <- ctx$ffi$diagnostic(callback)
        if (diagnostic$foreign > 0 || diagnostic$bridge$error_invocations > 0) {
            message <- if (diagnostic$foreign > 0) {
                "EnergyPlus attempted an R callback on a foreign thread."
            } else {
                paste(
                    "The native callback bridge disabled a callback:",
                    diagnostic$bridge$disable_reason
                )
            }
            if (
                diagnostic$foreign == 0 &&
                    identical(diagnostic$bridge$disable_reason, "r_interrupt")
            ) {
                return(structure(
                    list(message = message, call = NULL),
                    class = c("interrupt", "condition")
                ))
            }
            return(simpleError(message))
        }
    }
    NULL
}

# Catch the original condition in R before it can unwind any EnergyPlus C++ frame.
api__callback <- function(ctx, entry, state, spec, fun, extra) {
    if (!is.function(fun)) {
        api__error("A callback must be an R function.")
    }
    if (entry$running || entry$phase != "created" || ctx$native_depth > 0L) {
        api__error("Register callbacks before starting a fresh or reset state.")
    }
    record <- new.env(parent = emptyenv())
    record$group <- spec$group
    record$fun <- fun
    # These callbacks supply engine calculations and cannot be safely made inert.
    record$protected <- spec$method %in%
        c(
            "callback_register_external_hvac_manager",
            "callback_user_defined_component_model"
        )
    rm(fun)
    # Return normally from the R callback so no condition unwinds an active C++ frame.
    guarded <- function(...) {
        if (!entry$running && !is.null(entry$callback_directory)) {
            native_directory <- getwd()
            setwd(entry$callback_directory)
            on.exit(setwd(native_directory), add = TRUE)
        }
        api_legacy__stop_tick(ctx, entry, spec$method)
        if (!is.null(entry$condition) || is.null(record$fun)) {
            return(invisible(NULL))
        }
        payload <- if (spec$callback == "p)v") list(state) else list(...)
        # Retain the first condition and request a native stop without deleting the running state.
        capture <- function(condition) {
            api__retain_callback_failure(entry, condition)
            if (entry$running) {
                api_legacy__stop(ctx, entry)
            }
            invisible(NULL)
        }
        failure <- api__callback_failure(ctx, entry)
        if (!is.null(failure)) {
            capture(failure)
            return(invisible(NULL))
        }
        tryCatch(
            do.call(record$fun, payload),
            error = capture,
            interrupt = capture
        )
        invisible(NULL)
    }
    if (length(extra)) {
        extra <- api__arguments("Z)v", extra, names(extra))
    }
    callback <- ctx$ffi$callback(spec$callback, guarded)
    entry$callbacks[[length(entry$callbacks) + 1L]] <- callback
    entry$callback_records[[length(entry$callback_records) + 1L]] <- record
    ctx$call(spec$symbol, c(list(entry$pointer, callback), extra))
    invisible(NULL)
}

# Copy the generated APIDataEntry stride, then always invoke its matching native deleter.
api__data <- function(ctx, entry) {
    count <- integer(1L)
    pointer <- ctx$call(
        "getAPIData",
        list(entry$pointer, ctx$ffi$pointer(count))
    )
    if (ctx$ffi$null(pointer)) {
        api__error("EnergyPlus returned a null API data array.")
    }
    on.exit(ctx$call("freeAPIData", list(pointer, count[1L])), add = TRUE)
    fields <- ctx$api_data$fields$name
    rows <- lapply(seq_len(count[1L]), function(i) {
        vapply(
            seq_along(fields),
            function(j) {
                offset <- as.integer(
                    (i - 1L) * ctx$api_data$size + ctx$api_data$fields$offset[j]
                )
                value <- ctx$ffi$unpack(pointer, offset, "p")
                if (ctx$ffi$null(value)) "" else ctx$ffi$string(value)
            },
            character(1)
        )
    })
    matrix <- if (length(rows)) {
        do.call(rbind, rows)
    } else {
        matrix(character(), 0L, length(fields))
    }
    data <- stats::setNames(
        as.data.frame(matrix, stringsAsFactors = FALSE),
        fields
    )
    # 23.2 stores control types in key and instance names in type despite its header field names.
    if (isTRUE(ctx$manifest$data_key_type_swapped)) {
        data[c("key", "type")] <- data[c("type", "key")]
    }
    # Four-pointer arrays contain no units. Preserve the common schema with explicit missing metadata.
    if (!"unit" %in% names(data)) {
        data$unit <- rep(NA_character_, nrow(data))
    }
    if (ctx$manifest$energyplus == "24.2.0") {
        # 24.2 unitToString wraps standard units in brackets; 25.1+ returns bare units.
        data$unit <- sub("^\\[(.*)\\]$", "\\1", data$unit)
    }
    data
}

# Reconstruct the stock CSV from safely copied APIDataEntry rows, avoiding its unfreeable char[].
api__data_csv <- function(data) {
    # An empty CSV unit means unavailable metadata; the data-frame form preserves NA.
    data$unit[is.na(data$unit)] <- ""
    sections <- list(
        ACTUATORS = c("Actuator", "name", "type", "key", "unit"),
        INTERNAL_VARIABLES = c("InternalVariable", "name", "key", "unit"),
        PLUGIN_GLOBAL_VARIABLES = c("PluginGlobalVariable", "key"),
        TRENDS = c("PluginTrendVariable", "key"),
        METERS = c("OutputMeter", "key", "unit"),
        VARIABLES = c("OutputVariable", "name", "key", "unit")
    )
    # Stock 26.1 appends a comma to trend entry kinds; its CSV spells the kind normally.
    kinds <- sub(",$", "", data$what)
    lines <- unlist(
        lapply(names(sections), function(name) {
            spec <- sections[[name]]
            rows <- data[kinds == spec[[1L]], spec[-1L], drop = FALSE]
            values <- if (nrow(rows)) {
                vapply(
                    seq_len(nrow(rows)),
                    function(i) {
                        paste(
                            c(
                                spec[[1L]],
                                unlist(
                                    rows[i, , drop = FALSE],
                                    use.names = FALSE
                                )
                            ),
                            collapse = ","
                        )
                    },
                    character(1L)
                )
            } else {
                character()
            }
            c(paste0("**", name, "**"), values)
        }),
        use.names = FALSE
    )
    paste0(paste(lines, collapse = "\n"), "\n")
}

# Detach only user callbacks in this group; native proxies and host hooks stay alive.
api__clear_callbacks <- function(ctx, group) {
    for (entry in as.list(ctx$states)) {
        for (record in entry$callback_records) {
            if (record$group == group && !record$protected) {
                record$fun <- NULL
            }
        }
    }
    invisible(NULL)
}

# Register a host lifecycle hook that logical user clearing must never disable.
api__host_callback <- function(api, state, method, fun) {
    api$runtime[[method]](state, fun)
    entry <- attr(state, "entry")
    entry$callback_records[[length(entry$callback_records)]]$protected <- TRUE
    invisible(NULL)
}

# Resolve even missing default weather files without adding a filesystem dependency.
api__absolute_path <- function(path) {
    path <- normalizePath(path.expand(path), winslash = "/", mustWork = FALSE)
    if (!grepl("^(/|[A-Za-z]:/)", path)) {
        path <- file.path(getwd(), path)
    }
    path
}

# Freeze prepared input contents and explicit/default weather paths before native entry.
api__capture_input <- function(args, model, source) {
    metadata <- new.env(parent = emptyenv())
    metadata$input <- api__absolute_path(model)
    metadata$weather <- api__absolute_path("in.epw")
    metadata$source <- source
    metadata$objects <- NULL
    metadata$reason <- NULL
    # Only prepared runs have an unambiguous correspondence with this captured input.
    i <- 1L
    while (i <= length(args)) {
        arg <- args[[i]]
        if (arg == "--") {
            break
        }
        if (arg %in% c("-w", "--weather")) {
            i <- i + 1L
            if (i > length(args) || !nzchar(args[[i]])) {
                metadata$reason <- "Missing weather path in run arguments."
                break
            }
            metadata$weather <- api__absolute_path(args[[i]])
        } else if (grepl("^(--weather=|-w.)", arg)) {
            value <- sub("^(--weather=|-w)", "", arg)
            if (!nzchar(value)) {
                metadata$reason <- "Missing weather path in run arguments."
                break
            }
            metadata$weather <- api__absolute_path(value)
        } else if (
            arg %in%
                c(
                    "-d",
                    "--output-directory",
                    "-p",
                    "--output-prefix",
                    "-s",
                    "--output-suffix",
                    "-j",
                    "--jobs"
                )
        ) {
            i <- i + 1L
        } else if (
            arg %in%
                c(
                    "-a",
                    "--annual",
                    "-D",
                    "--design-day",
                    "-r",
                    "--readvars",
                    "-c",
                    "--convert",
                    "--convert-only",
                    model
                ) ||
                grepl(
                    "^(--(output-directory|output-prefix|output-suffix|jobs)=|-[dpsj].)",
                    arg
                )
        ) {
            # These options do not change the prepared input or selected weather.
        } else {
            metadata$reason <- "Run metadata requires prepared input and standard IDD; unsupported run options were supplied."
            break
        }
        i <- i + 1L
    }
    metadata
}

# Convert only a frozen IDF copy, in an isolated process/directory, on the first name query.
api__convert_input <- function(directory, source) {
    temporary <- tempfile("eplusr-api-input-")
    dir.create(temporary)
    on.exit(unlink(temporary, recursive = TRUE), add = TRUE)
    input <- file.path(temporary, "input.idf")
    writeLines(enc2utf8(source), input, useBytes = TRUE)
    executable <- file.path(
        directory,
        if (is_windows()) "energyplus.exe" else "energyplus"
    )
    result <- processx::run(
        executable,
        c("--convert-only", "-d", temporary, input),
        error_on_status = FALSE,
        timeout = 60
    )
    output <- file.path(temporary, "input.epJSON")
    if (result$status != 0L || !file.exists(output)) {
        api__error(
            "Cannot derive object names: stock EnergyPlus input conversion failed."
        )
    }
    jsonlite::read_json(output, simplifyVector = FALSE)
}

# Serve ready-state queries from R-owned metadata, never the leaking native getters.
api__input_metadata <- function(ctx, entry, method, values) {
    metadata <- entry$input_metadata
    if (is.null(metadata)) {
        api__error(
            "Input metadata unavailable: this state has no R-managed run context."
        )
    }
    if (!is.null(metadata$reason)) {
        api__error(metadata$reason)
    }
    if (method == "get_input_file_path") {
        return(metadata$input)
    }
    if (method == "get_weather_file_path") {
        return(metadata$weather)
    }
    kind <- values$object_type_name
    if (
        !is.character(kind) ||
            length(kind) != 1L ||
            is.na(kind) ||
            !nzchar(kind)
    ) {
        api__error("object_type_name must be one nonempty character string.")
    }
    if (is.null(metadata$objects)) {
        objects <- if (
            grepl("[.]epjson$", metadata$input, ignore.case = TRUE)
        ) {
            jsonlite::fromJSON(metadata$source, simplifyVector = FALSE)
        } else {
            api__convert_input(ctx$directory, metadata$source)
        }
        # An epJSON object maps canonical class names to named instance objects.
        if (!is.list(objects) || is.null(names(objects))) {
            api__error("Cannot derive object names from invalid epJSON input.")
        }
        metadata$objects <- lapply(objects, function(instances) {
            enc2utf8(names(instances) %||% character())
        })
        metadata$source <- NULL
    }
    metadata$objects[[kind]] %||% character()
}

# Check the frozen prepared input identity before entering or mutating native simulation state.
api__validate_input_version <- function(model, source, version) {
    if (grepl("[.]epjson$", model, ignore.case = TRUE)) {
        input <- tryCatch(
            jsonlite::fromJSON(source, simplifyVector = FALSE),
            error = function(e) {
                api__error("Cannot identify model version: invalid epJSON.")
            }
        )
        versions <- vapply(
            input[["Version"]],
            function(object) {
                object[["version_identifier"]] %||% NA_character_
            },
            character(1L)
        )
    } else {
        # Semicolon-delimited objects allow comments and multiple objects on one line.
        objects <- strsplit(gsub("![^\n]*", "", source), ";", fixed = TRUE)[[
            1L
        ]]
        objects <- objects[grepl(
            "^[[:space:]]*Version[[:space:]]*,",
            objects,
            ignore.case = TRUE
        )]
        versions <- trimws(sub(
            "^[[:space:]]*Version[[:space:]]*,[[:space:]]*",
            "",
            objects,
            ignore.case = TRUE
        ))
    }
    if (
        length(versions) != 1L ||
            is.na(versions) ||
            is.na(standardize_ver(versions, strict = TRUE))
    ) {
        api__error(
            "Prepared input must declare exactly one valid model version."
        )
    }
    if (standardize_ver(versions, strict = TRUE) != standardize_ver(version)) {
        api__error(paste0(
            "Prepared model version must match EnergyPlus ",
            version,
            "; input declares ",
            versions,
            "."
        ))
    }
    invisible(NULL)
}

# Execute one native lifecycle, retaining argv/callbacks and reporting failures only after cleanup.
api__run <- function(ctx, entry, args) {
    if (!is.character(args) || anyNA(args) || !length(args)) {
        api__error("command_line_args must be a non-missing character vector.")
    }
    if (
        !is.null(api__running$state) ||
            api__running$plugin_depth > 0L ||
            entry$phase != "created" ||
            ctx$native_depth > 0L ||
            ctx$plugin_depth > 0L
    ) {
        api__error(
            "EnergyPlus cannot run recursively or reuse a state without reset."
        )
    }
    models <- args[grepl("[.](idf|epjson)$", args, ignore.case = TRUE)]
    if (length(models) != 1L || !file.exists(models)) {
        api__error("Provide one existing prepared IDF or epJSON model.")
    }
    source <- paste(
        readLines(models, warn = FALSE, encoding = "UTF-8"),
        collapse = "\n"
    )
    # IDF names are case-insensitive and comments may precede a plugin object.
    idf_source <- gsub("![^\n]*", "", source)
    if (
        grepl(
            "(^|;)\\s*PythonPlugin:",
            idf_source,
            perl = TRUE,
            ignore.case = TRUE
        ) ||
            grepl('"PythonPlugin:', source, fixed = TRUE)
    ) {
        api__error(
            "PythonPlugin models are outside this R library workflow."
        )
    }
    api__validate_input_version(models, source, ctx$manifest$energyplus)
    plugin__prepare(ctx, entry)
    entry$input_metadata <- api__capture_input(args, models, source)
    args <- api_legacy__run_args(ctx, entry, args)
    api_legacy__python(ctx)
    argv <- ctx$ffi$argv(enc2utf8(c("energyplus", args)))
    for (resource in entry$resources) {
        api__delete_resource(ctx, entry, resource)
    }
    entry$resources <- list()
    entry$generation <- entry$generation + 1L
    entry$running <- TRUE
    entry$initialized <- TRUE
    entry$phase <- "running"
    api__running$state <- entry
    # Clear the process lock even if the bridge unexpectedly raises at the outer call.
    on.exit(
        {
            entry$running <- FALSE
            api__running$state <- NULL
        },
        add = TRUE
    )
    code <- tryCatch(
        ctx$call(
            "energyplus",
            list(entry$pointer, as.integer(length(args) + 1L), argv)
        ),
        error = function(condition) {
            # Unknown unwinds must not be followed by native deletion or library unload.
            ctx$quarantined <- TRUE
            entry$phase <- "quarantined"
            stop(condition)
        },
        interrupt = function(condition) {
            ctx$quarantined <- TRUE
            entry$phase <- "quarantined"
            stop(condition)
        }
    )
    entry$running <- FALSE
    api__running$state <- NULL
    entry$exit_code <- code
    if (is.null(entry$condition)) {
        api__retain_callback_failure(entry, api__callback_failure(ctx, entry))
    }
    entry$phase <- if (!is.null(entry$stop_reason)) {
        "stopped"
    } else if (code == 0L) {
        "completed"
    } else {
        "failed"
    }
    if (code != 0L && is.null(entry$stop_reason)) {
        entry$stop_reason <- "engine_error"
    }
    if (!is.null(entry$condition)) {
        entry$phase <- "failed"
    }
    plugin__finish(ctx, entry)
    if (!is.null(entry$condition)) {
        condition <- entry$condition
        api__dispose(ctx, entry)
        stop(condition)
    }
    code
}

# Normalize the inverted readiness result in stock releases before 23.2.
api__ready <- function(ctx, entry) {
    identical(
        as.integer(ctx$call("apiDataFullyReady", list(entry$pointer))),
        ctx$manifest$ready_value %||% 1L
    )
}

# Dispatch group operations through one lifecycle/ownership gate before the typed native call.
api__invoke <- function(
    ctx,
    spec,
    values,
    resource,
    arg_types = NULL,
    returns_void = NULL
) {
    if (ctx$pid != Sys.getpid()) {
        api__error(
            "Live EnergyPlus objects cannot be used in another R process."
        )
    }
    if (ctx$quarantined) {
        api__error(
            "This API is quarantined after an unexpected native unwind; exit this R process."
        )
    }
    # Managed histories have their own safe implementation, including on native-disabled readers.
    if (plugin__trend_operation(ctx, spec, values)) {
        return(plugin__trend_invoke(ctx, spec$method, values))
    }
    if (spec$status != "supported") {
        api__error(paste0(
            spec$group,
            "$",
            spec$method,
            " is unavailable for EnergyPlus ",
            ctx$manifest$energyplus,
            ": ",
            spec$reason
        ))
    }
    if (spec$plugin_only && !ctx$plugin_mode) {
        api__error("This method requires an executable-hosted R plugin state.")
    }
    if (ctx$closed) {
        api__error("EnergyPlus API is closed.")
    }
    if (!ctx$ffi$live()) {
        api__error(
            "The native library reference is no longer live; do not serialize API objects."
        )
    }
    if (spec$kind == "new_state") {
        return(api__new_state(ctx))
    }
    if (spec$method == "ep_version") {
        return(ctx$version)
    }
    if (spec$kind == "clear_callbacks") {
        return(api__clear_callbacks(ctx, spec$group))
    }
    state <- values$state
    entry <- api__entry(ctx, state, allow_closed = spec$kind == "delete_state")
    # Functional error callbacks need the same deferred-condition contract as simulation callbacks.
    on.exit(
        {
            if (
                !entry$running &&
                    !entry$closed &&
                    !ctx$quarantined &&
                    ctx$native_depth == 0L
            ) {
                if (is.null(entry$condition)) {
                    api__retain_callback_failure(
                        entry,
                        api__callback_failure(ctx, entry)
                    )
                }
            }
            if (
                !entry$running &&
                    !entry$closed &&
                    !ctx$quarantined &&
                    ctx$native_depth == 0L &&
                    !is.null(entry$condition)
            ) {
                condition <- entry$condition
                if (ctx$plugin_depth == 0L) {
                    api__dispose(ctx, entry)
                }
                stop(condition)
            }
        },
        add = TRUE
    )
    if (
        spec$group %in%
            c("functional", "glycol", "refrigerant", "psychrometrics") &&
            !entry$running
    ) {
        original_directory <- getwd()
        entry$callback_directory <- original_directory
        setwd(api__functional_directory(entry))
        # Restore cwd before deferred-condition cleanup removes the owned directory.
        on.exit(setwd(original_directory), add = TRUE, after = FALSE)
    }
    if (spec$kind == "delete_state") {
        api__dispose(ctx, entry)
        if (!is.null(entry$condition)) {
            stop(entry$condition)
        }
        return(invisible(NULL))
    }
    if (spec$kind == "reset_state") {
        api__reset(ctx, entry)
        api_legacy__prepare(ctx, entry, state)
        return(invisible(NULL))
    }
    if (spec$kind == "initialize") {
        return(api__initialize(ctx, entry))
    }
    if (spec$kind == "run") {
        return(api__run(ctx, entry, values$command_line_args))
    }
    if (spec$kind == "callback") {
        extra <- values[setdiff(names(values), c("state", "f"))]
        return(api__callback(ctx, entry, state, spec, values$f, extra))
    }
    if (spec$kind == "legacy_minutes") {
        # Mirror the 22.1+ native rounding formula while preserving end-of-hour minute 60.
        fractional <- ctx$call("currentTime", list(entry$pointer)) -
            ctx$call("hour", list(entry$pointer))
        return(as.integer(floor(fractional * 60 + 0.5)))
    }
    if (spec$kind == "legacy_current_sim_time") {
        return(api_legacy__current_sim_time(ctx, entry))
    }
    if (spec$kind == "legacy_set_console_output_status") {
        if (
            !is.logical(values$print_output) ||
                length(values$print_output) != 1L ||
                is.na(values$print_output)
        ) {
            api__error("print_output must be one non-missing logical value.")
        }
        if (!values$print_output) {
            api__error(paste0(
                "EnergyPlus ",
                ctx$manifest$energyplus,
                " cannot suppress native console output through its API."
            ))
        }
        return(invisible(NULL))
    }
    values <- values[setdiff(names(values), "state")]

    if (spec$kind == "factory") {
        if (nzchar(spec$signature)) {
            values <- api__arguments(
                spec$signature,
                c(list(entry$pointer), values),
                c("state", names(values))
            )[-1L]
        }
        return(api__resource(ctx, entry, state, spec$method, values))
    }
    if (!is.null(resource)) {
        if (
            resource$closed ||
                resource$generation != entry$generation ||
                resource$state_id != entry$id
        ) {
            api__error(
                "Functional object is closed or belongs to a previous reset generation."
            )
        }
        if (spec$kind == "delete_resource") {
            return(api__delete_resource(ctx, entry, resource))
        }
    }
    if (
        spec$requires_ready &&
            (!entry$running ||
                !api__ready(ctx, entry))
    ) {
        api__error(
            "Exchange data is only available in an initialized simulation callback."
        )
    }
    if (spec$method == "api_data_fully_ready") {
        return(api__ready(ctx, entry))
    }
    if (spec$kind == "input_metadata") {
        return(api__input_metadata(ctx, entry, spec$method, values))
    }
    if (spec$kind == "api_data") {
        return(api__data(ctx, entry))
    }
    if (spec$kind == "api_data_csv") {
        return(api__data_csv(api__data(ctx, entry)))
    }
    if (spec$method == "request_variable" && entry$phase != "created") {
        api__error("Request variables before running a fresh or reset state.")
    }
    if (spec$method == "stop_simulation" && !entry$running) {
        api__error("Stop a simulation only from its active runtime callback.")
    }
    handle_name <- character()
    if (nzchar(spec$input_handle_kind)) {
        handle_name <- names(values)[1L]
        values[[handle_name]] <- api__check_handle(
            values[[handle_name]],
            ctx,
            entry,
            spec$input_handle_kind
        )
    }
    if ("time_step_number" %in% names(values)) {
        steps <- values$time_step_number
        max_steps <- ctx$call("numTimeStepsInHour", list(entry$pointer))
        if (
            length(steps) != 1L ||
                !is.numeric(steps) ||
                is.na(steps) ||
                steps < 1 ||
                steps > max_steps
        ) {
            api__error(
                "Forecast time_step_number is outside the configured interval."
            )
        }
    }
    arguments <- c(
        list(entry$pointer),
        if (!is.null(resource) && resource$kind != "psychrometrics") {
            list(resource$pointer)
        },
        values
    )
    parameters <- c(
        "state",
        if (!is.null(resource) && resource$kind != "psychrometrics") "resource",
        names(values)
    )
    arguments <- api__arguments(
        spec$signature,
        arguments,
        parameters,
        types = arg_types
    )
    # Reject missing globals before the native lookup, which fatally terminates stock 26.1.
    if (spec$method == "get_global_handle") {
        data <- api__data(ctx, entry)
        names <- data$key[data$what == "PluginGlobalVariable"]
        # The engine folds bytes, not Unicode case; pass its exact stored spelling to the fatal lookup.
        lower <- "abcdefghijklmnopqrstuvwxyz"
        upper <- "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
        index <- match(
            chartr(lower, upper, arguments[[2L]]),
            chartr(lower, upper, names)
        )
        if (is.na(index)) {
            return(api__handle(-1L, ctx, entry, spec$handle_kind))
        }
        arguments[[2L]] <- names[[index]]
    }
    # Stock aggregate functions require at least two historical values, including min/max/sum.
    if (spec$input_handle_kind == "plugin_trend" && arguments[[3L]] < 2L) {
        api__error("Stock EnergyPlus trend aggregates require count >= 2.")
    }
    check_flag <- spec$group == "exchange" &&
        (length(handle_name) || nzchar(spec$handle_kind))
    if (check_flag) {
        ctx$call("resetErrorFlag", list(entry$pointer))
    }
    result <- if (spec$method == "stop_simulation") {
        api_legacy__stop(ctx, entry)
    } else {
        ctx$call(spec$symbol, arguments)
    }

    if (check_flag && ctx$call("apiErrorFlag", list(entry$pointer))) {
        api__error("EnergyPlus reported an invalid exchange handle or value.")
    }
    if (spec$method == "stop_simulation") {
        entry$stop_reason <- "user_stop"
    }
    if (nzchar(spec$handle_kind)) {
        return(api__handle(result, ctx, entry, spec$handle_kind))
    }
    if (spec$boolean) {
        return(isTRUE(result != 0L))
    }
    if (if (is.null(returns_void)) endsWith(spec$signature, ")v") else isTRUE(returns_void)) {
        return(invisible(NULL))
    }
    result
}

#' Control a live EnergyPlus simulation
#'
#' Create an experimental session proxy for stock EnergyPlus 9.4/9.5/9.6/22.1/22.2/23.1/23.2/24.1/24.2/25.1/25.2/26.1/26.2. Native state,
#' handles and callbacks stay in one fresh engine worker. Pausing preserves that
#' worker and the current native call; it is not a checkpoint or state copy.
#'
#' @param model An IDF path or [Idf] object, as accepted by [eplus_job()].
#' @param weather An EPW path or [Epw] object. Sessions control weather run periods.
#' @param eplus EnergyPlus version or installation directory. Only 9.4, 9.5, 9.6, 22.1, 22.2, 23.1, 23.2, 24.1, 24.2, 25.1, 25.2, 26.1 and 26.2
#'   are supported. The selected installation must match the model version.
#' @param variables Named list of character pairs `c(variable_name, key)`.
#' @param actuators Named list of character triples `c(component_type, control_type, key)`.
#' @param initial_action Optional named numeric actuator values for the first
#'   weather step. Without it, the first step retains the model's native control.
#' @param controller Optional `function(observation, controller_state)` or path to
#'   an R script defining `controller`. It must return `list(action = ..., state = ...)`.
#'   Scripts are sourced once in the engine worker; this is a library-hosted
#'   controller, not an EnergyPlus executable plugin loader.
#' @param controller_state Initial serializable controller state.
#' @param dir Output directory. A new temporary directory is used by default.
#' @param timeout Maximum seconds to wait for a command or worker startup.
#'   Expiry terminates the session; it never advances a waiting simulation.
#' @param record Retain immutable input copies and a disk journal of completed
#'   observations and effective actuator actions for replay prediction. Default FALSE.
#' @param sample_every Positive number of completed zone timesteps between
#'   published snapshots during continuous running. Default 1. Controllers and
#'   replay recording still collect every step; publication follows this interval.
#' @param backend `"api"` or an initialization function `function(api, state)`,
#'   including an [eplus_plugin()] factory. CLI execution cannot provide a live session.
#' @return An `EnergyPlusSession` environment with the following methods:
#'   * `$initialize(timeout = ...)`: run through the first completed weather zone
#'     step and return its observation while paused. Initialization happens once.
#'   * `$observe(timeout = ..., wait = TRUE)`: with `wait = TRUE`, return the paused
#'     observation or request the next completed running boundary. With `wait = FALSE`,
#'     read the latest published snapshot immediately without sending a worker command.
#'     Return NULL before initialization; repeated reads can return the same step.
#'   * `$step(action = NULL, n = 1L, timeout = ...)`: advance a paused session by
#'     `n` zone steps, then pause. Named numeric actions take effect before the
#'     next predictor; `NA_real_` releases the named actuator to native control.
#'   * `$pause(timeout = ...)`: wait until the next completed zone boundary and pause.
#'   * `$resume(action = NULL, timeout = ...)`: continue asynchronously until
#'     completion or a pause request. An installed controller runs at each boundary.
#'   * `$predict(branches, horizon, tolerance = 1e-8, timeout = ...,
#'     history_limit = 128 * 1024^2, dir = NULL)`: from a recorded paused session,
#'     replay history in independent workers and predict future zone steps.
#'     `branches` is a uniquely named list whose elements are either action lists
#'     of exact length `horizon`, a constant-action shorthand applied to every
#'     future step (a named numeric action vector, including `NA_real_` to
#'     release actuators, or `NULL` to hold prior claims), or
#'     `function(observation, controller_state)` controllers.
#'   * `$status()`: inspect phase, worker identity, last observation and final outcome.
#'   * `$result(timeout = ...)`: wait for a running session's final [EplusJob].
#'     A paused session must first be resumed or closed.
#'   * `$close(timeout = 10)`: request an orderly native stop and reap the pipeline.
#'     A finalizer terminates the process tree as a fallback.
#' @details
#' Observations contain named `values`, explicit `controller_state`, completed
#' weather `step`, `environment`, `kind_of_sim`, calendar fields, zone-step index
#' and the interval `[time_start, time_end]` in hours. `year` is the simulation
#' calendar year captured at the start of that zone interval (before yearly
#' reporting advances the native getter), or `NA_integer_` when
#' `calendar_year_available` is false
#' (before 23.2); `weather_year` retains the separate EPW year. `callback` identifies the
#' sampling point. Output-variable averaging follows EnergyPlus's variable
#' definition: for example, Zone Mean Air Temperature is a zone-step average,
#' not an instantaneous endpoint measurement. Warmup and sizing are excluded.
#'
#' Host plugins and user end-zone hooks supplied through `backend` run before the
#' session boundary. Managed trend history commits after those hooks and before
#' observation publication, pausing, or the next controller decision. Reads inside
#' an end-zone hook see the previously committed history. Observations expose
#' `plugins`, a list of bindings with `id` and named `trends`; each trend includes
#' capacity, valid count, total samples, latest boundary metadata, and bounded
#' newest-first numeric `values` and elapsed-environment-hour `times`. Native
#' handles and plugin contexts stay in the worker. Trends advance on every eligible
#' completed zone step independently of `sample_every`, observation reads and
#' replay recording. Published snapshots contain only that boundary's bounded
#' history; they do not accumulate the full run. Final Job plugin summaries retain
#' ordinary metadata after the live trend buffers retire.
#'
#' The first returned observation already represents one completed zone step.
#' A multi-step action is held until the next action or release. With a controller,
#' each subsequent step computes its action from the last completed observation
#' and explicit state; manual actions and controller operation cannot be mixed.
#' Publication retains at most two complete snapshots, independently of replay
#' recording. A slow or absent reader never holds up the worker; if an open file
#' prevents rotation, that publication is skipped. Snapshot `step`
#' and simulation interval identify freshness; intermediate unpublished steps are
#' not retained. Sampling and file publication have a cost, even though reading
#' requires no engine acknowledgement. Explicit control commands
#' retain their exact boundary, regardless of `sample_every`. At natural completion,
#' the latest sample can precede the last step; normal sampling lags by fewer
#' than `sample_every` steps, while skipped publications can lag further;
#' final outcome `completed_steps` records the actual number of completed steps.
#' The finalized Job's configured output reports are separate from this cache.
#' By default no unbounded per-step history is retained. On natural completion the last collected
#' observation and finalized Job remain available. Errors, caller interrupts,
#' timeout and disconnection stop or terminate the worker; a failed native state
#' cannot be resumed. Closing early is distinct from completing the run period.
#'
#' With `record = TRUE`, historical observations, explicit controller state and
#' effective actions are journaled to disk; no native pointers are saved. Prediction
#' freezes a prefix ending at the paused boundary, replays its actions without
#' re-running the original controller, and checks every registered observation
#' and calendar field before applying future branch controls. Plugin bindings are
#' rebuilt independently from the frozen `backend` initializer in every branch;
#' their buffers and live handles are never transferred. Bounded history values,
#' valid counts and environment/time keys are checked at each prefix boundary.
#' A trend declared with `replay = FALSE` rejects prediction before any branch
#' starts. Reconstructible sources and hooks must be deterministic under the
#' recorded inputs; unrecorded differences can still fail prefix comparison.
#' Future function
#' controllers start with the original boundary's explicit controller state.
#' A NULL future action holds prior actuator claims; NA releases them.
#' Each branch uses a fresh worker, executes sequentially and is closed before
#' the next branch. Results contain ordinary observations, worker identity,
#' elapsed time, replay/future step counts and `method = "replay"`.
#' `tolerance` is an absolute bound for each registered numeric value and managed
#' trend sample. Trend configuration, counts, environment/time keys and restored
#' explicit controller state must match exactly.
#' An early natural end returns a shorter horizon with `complete = FALSE`.
#' Each branch reports `status = "success"`, `"incomplete"` (natural end before
#' the requested horizon), or `"failed"`, with a textual `reason` for non-success.
#' Ordinary branch errors and timeouts return a failed entry with ordinary error
#' class/message metadata and elapsed time, without a partial trajectory. Earlier
#' results are retained and later candidates still run. Caller or worker interrupts
#' abort prediction and close the active worker; invalid shared inputs or history abort
#' the prediction too. The original session remains paused and can be resumed.
#' A single timeout budget covers each branch.
#' Input and library fingerprints are rechecked; journal loading is bounded by
#' `history_limit`. Journaling consumes disk and replay cost grows with history.
#' Matching exposed observations does not establish equality of hidden native
#' state. Randomness, external side effects and unrecorded inputs can diverge.
#' This is deterministic-input replay, not clone, checkpoint or saved native state.
#'
#' Models, external resources and SQL outputs use the existing Job pipeline.
#' PythonPlugin models and persistent restart/state cloning are outside this scope.
#' Live sessions cannot be captured by another worker controller or serialized
#' as a way of resuming a simulation in a different process.
#' @examples
#' \dontrun{
#' session <- eplus_session(
#'     "model.idf", "weather.epw",
#'     variables = list(temperature = c("Zone Mean Air Temperature", "ZONE ONE"))
#' )
#' observation <- session$initialize()
#' observation <- session$step(n = 4L)
#' session$resume()
#' job <- session$result()
#' session$close()
#'
#' # With a prepared model whose heating schedule is named Heating:
#' session <- eplus_session(
#'     "model.idf", "weather.epw", record = TRUE,
#'     variables = list(temperature = c("Zone Mean Air Temperature", "ZONE ONE")),
#'     actuators = list(heating = c("Schedule:Constant", "Schedule Value", "Heating"))
#' )
#' session$initialize()
#' session$step(c(heating = 21), n = 4L)
#' prediction <- session$predict(
#'     list(
#'         hold = NULL,
#'         warm = c(heating = 23),
#'         ramp = list(c(heating = 22), c(heating = 23), c(heating = 23), c(heating = 24))
#'     ),
#'     horizon = 4L
#' )
#' # The original is still paused; apply a chosen action independently.
#' session$step(c(heating = 23))
#' session$close()
#' }
#' @export
eplus_session <- function(
    model,
    weather,
    eplus = "26.1",
    variables = list(),
    actuators = list(),
    initial_action = NULL,
    controller = NULL,
    controller_state = NULL,
    dir = NULL,
    timeout = 120,
    record = FALSE,
    sample_every = 1L,
    backend = "api"
) {
    # Sessions retain the existing API initializer convention while excluding CLI execution.
    backend <- run__backend(backend)
    if (backend$engine != "api") {
        api_session__error("A live session requires the API backend.")
    }
    checkmate::assert_flag(record)
    checkmate::assert_int(sample_every, lower = 1L)
    config <- if (
        is.character(eplus) && length(eplus) == 1L && is_eplus_path(eplus)
    ) {
        resolve_eplus_dir_config(eplus)
    } else {
        suppressMessages(eplus_config(eplus))
    }
    run__api_version(config$version)
    api_session__timeout(timeout)
    variables <- api_session__definitions(variables, 2L, "variables")
    actuators <- api_session__definitions(actuators, 3L, "actuators")
    initial_action <- api_session__action(initial_action, names(actuators))
    api_session__plain(controller_state)
    # Snapshot ordinary state so its caller environment cannot retain the public proxy.
    controller_state <- unserialize(serialize(controller_state, NULL))
    if (is.character(controller)) {
        controller <- normalizePath(checkmate::assert_file_exists(
            controller,
            "r"
        ))
    } else if (!is.null(controller)) {
        checkmate::assert_function(controller, nargs = 2L)
        run__check_setup(controller)
        controller <- run__prepare_setup(controller)
    }
    if (is.null(weather)) {
        api_session__error("A session requires weather run periods.")
    }
    job <- eplus_job(model, weather)
    run__api_version(job$version())
    # Keep dispatch and replay provenance bound to the constructor's selected installation.
    if (standardize_ver(job$version()) != standardize_ver(config$version)) {
        api_session__error(
            "Session model version must match the selected EnergyPlus installation."
        )
    }
    ctx <- new.env(parent = emptyenv())
    ctx$config <- list(
        installation = normalizePath(config$dir),
        setup = backend$setup,
        variables = variables,
        actuators = actuators,
        initial_action = initial_action,
        controller = controller,
        controller_state = controller_state,
        timeout = timeout,
        record = record,
        sample_every = as.integer(sample_every),
        snapshot_dir = tempfile("eplusr-snapshots-"),
        directory = normalizePath(
            dir %||% tempfile("eplusr-session-"),
            mustWork = FALSE
        )
    )
    ctx$job <- job
    ctx$id <- basename(tempfile("session-proxy-"))
    ctx$owner_pid <- Sys.getpid()
    ctx$phase <- "created"
    ctx$outcome <- NULL
    ctx$error <- NULL
    ctx$observation <- NULL
    ctx$identity <- NULL
    ctx$process <- NULL
    ctx$server <- NULL
    ctx$connection <- NULL
    ctx$request <- 0L
    ctx$terminal <- FALSE
    ctx$replay <- NULL
    ctx$journal_hash <- NULL
    if (record) {
        api_replay__freeze(ctx)
    }
    api_session__construct(ctx)
}

# Keep process-local proxy identities so deserialization cannot acquire an existing live session.
api_session__registry <- new.env(parent = emptyenv())

# Reject copied or cross-process proxies before touching process handles or connection numbers.
api_session__owner <- function(ctx) {
    if (!api_session__is_owner(ctx)) {
        api_session__error(
            "A live session proxy belongs to its original R process and cannot be restored from serialization."
        )
    }
    invisible(NULL)
}

# Share one ownership predicate between rejecting operations and the silent GC fallback.
api_session__is_owner <- function(ctx) {
    identical(ctx$owner_pid, Sys.getpid()) &&
        exists(ctx$id, api_session__registry, inherits = FALSE) &&
        identical(get(ctx$id, api_session__registry, inherits = FALSE), ctx)
}

# Use ordinary R conditions so caller-side failures never enter a native callback stack.
api_session__error <- function(message) {
    stop(structure(
        list(message = message, call = NULL),
        class = c(
            "eplusr_session_error",
            "eplusr_api_error",
            "error",
            "condition"
        )
    ))
}

# Validate budgets before launching or sending a request, leaving invalid calls recoverable.
api_session__timeout <- function(timeout) {
    checkmate::assert_number(timeout, lower = 0, finite = TRUE)
    if (timeout == 0) {
        api_session__error("'timeout' must be positive.")
    }
    invisible(NULL)
}

# Validate names and positional SDK identifiers before starting any worker.
api_session__definitions <- function(definitions, size, argument) {
    checkmate::assert_list(definitions)
    if (!length(definitions)) {
        return(definitions)
    }
    if (
        is.null(names(definitions)) ||
            anyNA(names(definitions)) ||
            any(!nzchar(names(definitions))) ||
            anyDuplicated(names(definitions))
    ) {
        api_session__error(paste0(
            "'",
            argument,
            "' requires unique nonempty names."
        ))
    }
    for (value in definitions) {
        checkmate::assert_character(
            value,
            len = size,
            any.missing = FALSE,
            min.chars = 1L
        )
    }
    definitions
}

# Require finite named actions; NA explicitly releases a previously claimed actuator.
api_session__action <- function(action, names) {
    api_session__plain(action)
    if (is.null(action)) {
        return(NULL)
    }
    checkmate::assert_numeric(action, any.missing = TRUE)
    if (
        is.null(names(action)) ||
            anyNA(names(action)) ||
            any(!nzchar(names(action))) ||
            anyDuplicated(names(action)) ||
            any(!names(action) %in% names) ||
            any(is.infinite(action)) ||
            any(is.nan(action))
    ) {
        api_session__error(
            "Actions require known, unique actuator names and finite values or NA."
        )
    }
    action
}

# Reuse the native-resource exclusion when serializing explicit controller state.
api_session__plain <- function(value) {
    run__check_setup(value)
    invisible(NULL)
}

# Bind one private context without retaining the public proxy through a finalizer closure.
api_session__bind <- function(fun, ctx) {
    environment(fun) <- list2env(list(ctx = ctx), parent = environment(fun))
    formals(fun) <- formals(fun)[-1L]
    fun
}

# Build the session proxy; native objects remain inaccessible to the caller.
api_session__construct <- function(ctx) {
    assign(ctx$id, ctx, envir = api_session__registry)
    session <- new.env(parent = emptyenv())
    class(session) <- "EnergyPlusSession"
    methods <- list(
        initialize = api_session__initialize,
        observe = api_session__observe,
        step = api_session__step,
        pause = api_session__pause,
        resume = api_session__resume,
        status = api_session__status,
        result = api_session__result,
        close = api_session__close,
        predict = api_replay__predict
    )
    for (name in names(methods)) {
        session[[name]] <- api_session__bind(methods[[name]], ctx)
    }
    reg.finalizer(
        session,
        api_session__bind(api_session__finalize, ctx),
        onexit = TRUE
    )
    lockEnvironment(session, bindings = TRUE)
    session
}

# Frame small ordinary R messages so a socket never transfers native handles or pointers.
api_session__send <- function(connection, message) {
    payload <- serialize(message, NULL, xdr = TRUE)
    if (length(payload) > 8L * 1024L * 1024L) {
        api_session__error("Session message exceeds 8 MiB.")
    }
    writeBin(as.integer(length(payload)), connection, endian = "big")
    writeBin(payload, connection)
    flush(connection)
    invisible(NULL)
}

# Read a complete bounded frame; an empty header means the peer has disconnected.
api_session__receive <- function(connection) {
    size <- readBin(connection, integer(), n = 1L, endian = "big")
    if (!length(size)) {
        return(NULL)
    }
    if (size < 1L || size > 8L * 1024L * 1024L) {
        api_session__error("Invalid session message size.")
    }
    payload <- readBin(connection, raw(), n = size)
    if (length(payload) != size) {
        api_session__error("Incomplete session message.")
    }
    message <- unserialize(payload)
    if (!is.list(message)) {
        api_session__error("Invalid session message.")
    }
    message
}

# A writable sentinel bypasses Windows R's 200 ms empty-select floor without treating writability as input.
api_session__readable <- function(connection) {
    socketSelect(
        list(connection, connection),
        write = c(FALSE, TRUE),
        timeout = 0
    )[[1L]]
}

# Reserve a listening socket atomically rather than choosing an already-used free port.
api_session__listen <- function() {
    # Transport bookkeeping must not perturb a caller's controller RNG stream.
    start <- (Sys.getpid() +
        as.integer((as.numeric(Sys.time()) %% 1) * 100000)) %%
        50000L
    last_error <- NULL
    for (offset in seq_len(20L)) {
        # Spread the bounded candidates across the range so one reserved block cannot exhaust them.
        port <- 10000L + (start + (offset - 1L) * 2500L) %% 50000L
        server <- tryCatch(serverSocket(port), error = function(e) {
            last_error <<- e
            NULL
        })
        if (!is.null(server)) return(list(server = server, port = port))
    }
    api_session__error(paste0(
        "Unable to reserve a local session socket: ",
        conditionMessage(last_error)
    ))
}

# Materialize and launch the existing Job pipeline, then wait for its first completed weather step.
api_session__initialize <- function(ctx, timeout = ctx$config$timeout) {
    api_session__owner(ctx)
    api_session__timeout(timeout)
    if (ctx$phase != "created") {
        api_session__error("A session can only be initialized once.")
    }
    dir.create(ctx$config$snapshot_dir, mode = "0700")
    listener <- api_session__listen()
    ctx$server <- listener$server
    settings <- ctx$config
    settings$port <- listener$port
    settings$token <- paste0(
        basename(tempfile("session-")),
        basename(tempfile("session-"))
    )
    setup <- function(api, state) api_session__setup(api, state, settings)
    environment(setup) <- list2env(
        list(settings = settings),
        parent = asNamespace("eplusr")
    )
    ctx$phase <- "initializing"
    api_session__guard(ctx, {
        # Scope the constructor's frozen installation to job dispatch so
        # automatic or strict-hidden installations are never promoted to explicit.
        with_eplus_dir_config(ctx$config$installation, {
            ctx$job$run(
                dir = ctx$config$directory,
                wait = FALSE,
                echo = FALSE,
                copy_external = TRUE,
                readvars = FALSE,
                backend = setup
            )
        })
        ctx$process <- get_priv_env(ctx$job)$m_job
        deadline <- Sys.time() + timeout
        while (
            is.null(ctx$connection) &&
                ctx$process$is_alive() &&
                Sys.time() < deadline
        ) {
            if (socketSelect(list(ctx$server), timeout = 0.05)) {
                connection <- socketAccept(
                    ctx$server,
                    blocking = TRUE,
                    open = "a+b",
                    timeout = 2
                )
                # Authenticate bounded raw bytes before decoding an R object from the accepted socket.
                expected <- charToRaw(settings$token)
                preface <- readBin(connection, raw(), n = length(expected))
                if (!identical(preface, expected)) {
                    close(connection)
                    next
                }
                hello <- api_session__receive(connection)
                if (!is.null(hello) && identical(hello$type, "hello")) {
                    ctx$connection <- connection
                    ctx$identity <- hello$identity
                    ctx$identity$pipeline_pid <- ctx$process$get_pid()
                } else {
                    close(connection)
                }
            }
        }
        if (is.null(ctx$connection)) {
            if (!ctx$process$is_alive()) {
                api_session__collect(ctx)
            }
            api_session__error(
                api_session__diagnostic(
                    ctx,
                    "Session worker startup timed out."
                )
            )
        }
        close(ctx$server)
        ctx$server <- NULL
        api_session__wait(
            ctx,
            0L,
            max(
                0.01,
                as.numeric(difftime(deadline, Sys.time(), units = "secs"))
            )
        )
    })
}

# Validate and issue a serialized command, then await its boundary acknowledgement.
api_session__command <- function(
    ctx,
    operation,
    timeout,
    action = NULL,
    n = NULL
) {
    api_session__timeout(timeout)
    ctx$request <- ctx$request + 1L
    api_session__guard(ctx, {
        # Natural completion can race with a running observe/pause/close request.
        # A readable terminal/EOF lets the regular wait path collect the finalized Job.
        send <- function() {
            api_session__send(
                ctx$connection,
                list(
                    id = ctx$request,
                    operation = operation,
                    action = action,
                    n = n
                )
            )
        }
        if (
            !ctx$terminal && !is.null(ctx$connection) && ctx$process$is_alive()
        ) {
            tryCatch(suppressWarnings(send()), error = function(condition) {
                if (
                    ctx$process$is_alive() &&
                        !api_session__readable(ctx$connection)
                ) {
                    stop(condition)
                }
            })
        }
        api_session__wait(ctx, ctx$request, timeout)
    })
}

# Any caller interrupt or protocol failure reaps the whole pipeline before rethrowing its condition.
api_session__guard <- function(ctx, expression) {
    tryCatch(
        expression,
        error = function(condition) {
            api_session__fail(ctx, condition)
            stop(condition)
        },
        interrupt = function(condition) {
            api_session__fail(ctx, condition)
            stop(condition)
        }
    )
}

# Wait only for the requested acknowledgement, retaining the same worker during a pause.
api_session__wait <- function(ctx, id, timeout) {
    deadline <- Sys.time() + timeout
    while (Sys.time() < deadline) {
        if (
            !is.null(ctx$connection) &&
                socketSelect(list(ctx$connection), timeout = 0.05)
        ) {
            message <- api_session__receive(ctx$connection)
            if (is.null(message)) {
                close(ctx$connection)
                ctx$connection <- NULL
            } else if (identical(message$type, "terminal")) {
                ctx$observation <- message$observation
                ctx$journal_hash <- message$journal_hash
                ctx$terminal <- TRUE
            } else if (
                identical(message$id, id) && identical(message$type, "boundary")
            ) {
                ctx$phase <- message$phase
                ctx$observation <- message$observation
                ctx$journal_hash <- message$journal_hash
                return(ctx$observation)
            } else {
                api_session__error("Unexpected session response.")
            }
        }
        if (!ctx$process$is_alive()) {
            api_session__collect(ctx)
            if (ctx$phase == "failed") {
                api_session__error(
                    api_session__diagnostic(ctx, "Session simulation failed.")
                )
            }
            return(ctx$observation)
        }
        if (is.null(ctx$connection)) Sys.sleep(0.05)
    }
    api_session__error(
        "Session command timed out; the worker will be terminated."
    )
}

# Collect finalized pipeline diagnostics without inventing native cleanup on an abrupt process exit.
api_session__collect <- function(ctx) {
    # Natural completion may precede a caller query; wait briefly for any in-flight
    # loopback terminal frame and peer EOF before closing out the completed worker.
    while (
        !is.null(ctx$connection) &&
            isTRUE(socketSelect(list(ctx$connection), write = FALSE, timeout = 0.5))
    ) {
        message <- api_session__receive(ctx$connection)
        if (is.null(message)) {
            close(ctx$connection)
            ctx$connection <- NULL
            break
        }
        if (!identical(message$type, "terminal")) {
            api_session__error("Unexpected final session response.")
        }
        ctx$observation <- message$observation
        ctx$journal_hash <- message$journal_hash
        ctx$terminal <- TRUE
    }
    status <- ctx$job$status()
    ctx$outcome <- status$api
    ctx$error <- status$api$error
    ctx$phase <- if (isTRUE(status$successful)) {
        "completed"
    } else if (identical(status$api$phase, "stopped")) {
        "stopped"
    } else {
        "failed"
    }
    invisible(NULL)
}

# Retain last completed measurements while reporting abrupt caller-side termination honestly.
api_session__fail <- function(ctx, condition) {
    if (!is.null(ctx$process) && ctx$process$is_alive()) {
        # Use Job cancellation so its final public result records termination too.
        try(ctx$job$kill(), silent = TRUE)
        if (ctx$process$is_alive()) run__api_kill(ctx$process)
    }
    message <- conditionMessage(condition)
    if (
        !is.character(message) ||
            length(message) != 1L ||
            is.na(message) ||
            !nzchar(message)
    ) {
        message <- if (inherits(condition, "interrupt")) {
            "Session interrupted."
        } else {
            "Session protocol failed."
        }
    }
    if (ctx$phase != "failed" || is.null(ctx$error)) {
        ctx$error <- list(class = class(condition), message = message)
    } else if (!nzchar(ctx$error$message %||% "")) {
        # Keep the native condition class while adding a usable transport-side diagnostic.
        ctx$error$message <- message
    }
    if (!ctx$phase %in% c("failed", "completed", "stopped")) {
        ctx$phase <- "terminated"
    }
    api_session__disconnect(ctx)
    invisible(NULL)
}

# Close only R IPC resources; native cleanup belongs to the engine worker.
api_session__disconnect <- function(ctx) {
    for (field in c("connection", "server")) {
        if (!is.null(ctx[[field]])) {
            try(close(ctx[[field]]), silent = TRUE)
        }
        ctx[[field]] <- NULL
    }
    invisible(NULL)
}

# Inspect completion locally; this method never advances a paused native simulation.
api_session__status <- function(ctx) {
    api_session__owner(ctx)
    if (
        !is.null(ctx$process) &&
            !ctx$process$is_alive() &&
            !ctx$phase %in%
                c("closed", "terminated", "completed", "failed", "stopped")
    ) {
        api_session__collect(ctx)
    }
    list(
        phase = ctx$phase,
        alive = !is.null(ctx$process) && ctx$process$is_alive(),
        identity = ctx$identity,
        observation = ctx$observation,
        outcome = ctx$outcome,
        error = ctx$error
    )
}

# Publish immutable files with unique step names; rotation never waits for a reader.
api_session__publish <- function(settings, control) {
    directory <- settings$snapshot_dir
    path <- file.path(directory, sprintf("%010d.rds", control$observation$step))
    if (file.exists(path)) {
        return(invisible(NULL))
    }
    # Rotate before writing, retaining two slots even when Windows cannot remove an open file.
    previous <- control$snapshot_files
    retired <- utils::tail(previous, -1L)
    unlink(retired)
    if (any(file.exists(retired))) {
        return(invisible(NULL))
    }
    temporary <- file.path(directory, "pending")
    saveRDS(control$observation, temporary, compress = FALSE)
    if (!file.rename(temporary, path)) {
        api_session__error("Cannot publish session snapshot.")
    }
    # Retain a previous complete file while a reader races with publication/rotation.
    control$snapshot_files <- c(path, utils::head(previous, 1L))
    invisible(NULL)
}

# Read only complete published files; a rotation race falls back to the caller's last snapshot.
api_session__latest <- function(ctx) {
    if (!ctx$phase %in% c("running", "terminated", "failed")) {
        return(ctx$observation)
    }
    paths <- sort(
        list.files(
            ctx$config$snapshot_dir,
            pattern = "^[0-9]{10}\\.rds$",
            full.names = TRUE
        ),
        decreasing = TRUE
    )
    for (path in paths) {
        observation <- tryCatch(
            suppressWarnings(readRDS(path)),
            error = function(e) NULL
        )
        if (
            !is.null(observation) &&
                (is.null(ctx$observation) ||
                    observation$step >= ctx$observation$step)
        ) {
            ctx$observation <- observation
            break
        }
    }
    ctx$observation
}

# Return a stable paused observation, or sample the next completed running boundary.
api_session__observe <- function(
    ctx,
    timeout = ctx$config$timeout,
    wait = TRUE
) {
    api_session__owner(ctx)
    checkmate::assert_flag(wait)
    if (!wait) {
        return(api_session__latest(ctx))
    }
    phase <- api_session__status(ctx)$phase
    if (phase == "running") {
        return(api_session__command(ctx, "observe", timeout))
    }
    if (phase %in% c("paused", "completed", "stopped", "closed")) {
        return(ctx$observation)
    }
    api_session__error("The session has no available observation.")
}

# Advance an exact positive number of weather zone steps from a paused boundary.
api_session__step <- function(
    ctx,
    action = NULL,
    n = 1L,
    timeout = ctx$config$timeout
) {
    if (api_session__status(ctx)$phase != "paused") {
        api_session__error("Stepping requires a paused session.")
    }
    checkmate::assert_int(n, lower = 1L)
    action <- api_session__action(action, names(ctx$config$actuators))
    if (!is.null(action) && !is.null(ctx$config$controller)) {
        api_session__error(
            "Manual actions cannot be combined with a controller."
        )
    }
    api_session__command(ctx, "step", timeout, action, as.integer(n))
}

# Pause a running simulation at its next completed zone boundary; repeated pause is harmless.
api_session__pause <- function(ctx, timeout = ctx$config$timeout) {
    phase <- api_session__status(ctx)$phase
    if (phase %in% c("paused", "completed", "stopped")) {
        return(ctx$observation)
    }
    if (phase != "running") {
        api_session__error("Pausing requires a running session.")
    }
    api_session__command(ctx, "pause", timeout)
}

# Release a paused boundary without resetting native state, then return immediately after acknowledgement.
api_session__resume <- function(
    ctx,
    action = NULL,
    timeout = ctx$config$timeout
) {
    if (api_session__status(ctx)$phase != "paused") {
        api_session__error("Resuming requires a paused session.")
    }
    action <- api_session__action(action, names(ctx$config$actuators))
    if (!is.null(action) && !is.null(ctx$config$controller)) {
        api_session__error(
            "Manual actions cannot be combined with a controller."
        )
    }
    api_session__command(ctx, "resume", timeout, action)
}

# Expose the existing finalized Job only after the live session has left its native call.
api_session__result <- function(ctx, timeout = ctx$config$timeout) {
    api_session__timeout(timeout)
    phase <- api_session__status(ctx)$phase
    if (phase %in% c("paused", "created", "initializing")) {
        api_session__error(
            "Resume or close the session before collecting its result."
        )
    }
    if (phase == "running") {
        api_session__guard(ctx, api_session__wait(ctx, -1L, timeout))
    }
    ctx$job
}

# Stop at a control boundary and wait for cleanup, falling back to bounded process-tree termination.
api_session__close <- function(ctx, timeout = 10) {
    api_session__owner(ctx)
    if (ctx$phase == "closed") {
        return(invisible(TRUE))
    }
    if (!is.null(ctx$process) && ctx$process$is_alive()) {
        api_session__command(ctx, "close", timeout)
        api_session__guard(ctx, api_session__wait(ctx, -1L, timeout))
    }
    api_session__disconnect(ctx)
    unlink(ctx$config$snapshot_dir, recursive = TRUE)
    if (!is.null(ctx$config$journal)) {
        unlink(ctx$config$journal, recursive = TRUE)
    }
    ctx$phase <- "closed"
    invisible(TRUE)
}

# A collected or exiting proxy cannot leave its paused engine or descendants behind.
api_session__finalize <- function(ctx, session) {
    # A copied proxy has no authority over the original process or its R connection identifiers.
    if (!api_session__is_owner(ctx)) {
        return(invisible(NULL))
    }
    rm(list = ctx$id, envir = api_session__registry)
    if (!is.null(ctx$process) && ctx$process$is_alive()) {
        try(run__api_kill(ctx$process), silent = TRUE)
    }
    api_session__disconnect(ctx)
    unlink(ctx$config$snapshot_dir, recursive = TRUE)
    if (!is.null(ctx$config$journal)) {
        unlink(ctx$config$journal, recursive = TRUE)
    }
    invisible(NULL)
}

# Reconstruct the controller once in the engine process and retain the authenticated IPC connection.
api_session__setup <- function(api, state, settings) {
    control <- new.env(parent = emptyenv())
    control$connection <- socketConnection(
        "127.0.0.1",
        settings$port,
        blocking = TRUE,
        open = "a+b",
        timeout = 2
    )
    # Prove this is the private worker before the owner deserializes any IPC payload.
    writeBin(charToRaw(settings$token), control$connection)
    flush(control$connection)
    api_session__send(
        control$connection,
        list(
            type = "hello",
            identity = c(
                api$info()[c("version", "api_version", "library", "pid")],
                list(generation = api$state_manager$status(state)$generation)
            )
        )
    )
    # Resolve immutable release capabilities once, outside the per-zone observation path.
    methods <- api$methods()
    control$calendar_year_available <- methods$status[
        methods$method == "calendar_year"
    ] ==
        "supported"
    control$mode <- "initializing"
    control$step <- 0L
    control$remaining <- 0L
    control$need_control <- FALSE
    control$id <- 0L
    control$observation <- NULL
    control$snapshot_files <- character()
    control$action <- settings$initial_action
    control$journal_hash <- NULL
    control$controller_state <- settings$controller_state
    control$controller <- settings$controller
    control$variable_handles <- NULL
    control$actuator_handles <- NULL
    control$calendar_year <- NA_integer_
    if (is.character(control$controller)) {
        scope <- new.env(parent = globalenv())
        sys.source(control$controller, envir = scope)
        if (!exists("controller", scope, inherits = FALSE)) {
            api_session__error("Controller script must define 'controller'.")
        }
        control$controller <- get("controller", scope, inherits = FALSE)
        checkmate::assert_function(control$controller, nargs = 2L)
    }
    for (definition in settings$variables) {
        api$exchange$request_variable(state, definition[1L], definition[2L])
    }
    # Bind user plugins and end-zone hooks before installing the session boundary callback.
    if (!is.null(settings$setup)) {
        settings$setup(api, state)
    }
    # Reporting can increment native CalendarYear before the completed-zone callback.
    # Capture it before calculation so the observation describes the interval just completed.
    if (control$calendar_year_available) {
        api__host_callback(
            api,
            state,
            "callback_begin_zone_timestep_after_init_heat_balance",
            function(s) {
                if (api_session__weather(api, s)) {
                    control$calendar_year <- api$exchange$calendar_year(s)
                }
                invisible(NULL)
            }
        )
    }
    # Apply controls before predictor reads schedules, repeating through system substeps of a zone step.
    if (length(settings$actuators) || !is.null(control$controller)) {
        api__host_callback(
            api,
            state,
            "callback_begin_system_timestep_before_predictor",
            function(s) {
                if (!api_session__weather(api, s)) {
                    return(invisible(NULL))
                }
                api_session__handles(api, s, settings, control)
                # Compute a controller action only when a new zone step actually reaches its predictor.
                # This avoids advancing controller memory after the final simulated step.
                if (control$need_control && !is.null(control$observation)) {
                    api_session__control(settings, control)
                    control$need_control <- FALSE
                }
                for (name in names(control$action)) {
                    handle <- control$actuator_handles[[name]]
                    if (is.na(control$action[[name]])) {
                        api$exchange$reset_actuator(s, handle)
                    } else {
                        api$exchange$set_actuator_value(
                            s,
                            handle,
                            control$action[[name]]
                        )
                    }
                }
                invisible(NULL)
            }
        )
    }
    # Each completed weather zone step is a safe waiting point within the same native run.
    api__host_callback(
        api,
        state,
        "callback_end_zone_timestep_after_zone_reporting",
        function(s) {
            if (!api_session__weather(api, s)) {
                return(invisible(NULL))
            }
            api_session__handles(api, s, settings, control)
            # Commit after user end-zone hooks and before publication, pause or the next policy.
            # The final protected plugin callback deduplicates this same completed boundary.
            entry <- attr(s, "entry")
            if (length(entry$plugins)) {
                plugin__commit(attr(s, "owner"), entry, s)
            }
            control$step <- control$step + 1L
            # Sparse running skips variable reads and calendar construction, but never control or replay.
            due <- control$step %% settings$sample_every == 0L
            if (
                control$mode != "running" ||
                    due ||
                    !is.null(control$controller) ||
                    isTRUE(settings$record)
            ) {
                control$observation <- api_session__snapshot(
                    api,
                    s,
                    settings,
                    control
                )
            }
            if (due) {
                api_session__publish(settings, control)
            }
            if (isTRUE(settings$record)) {
                # Commit the actual held action before exposing its completed boundary.
                control$journal_hash <- api_replay__write(
                    settings$journal,
                    control$observation,
                    control$action,
                    control$journal_hash
                )
            }
            if (control$mode == "stepping") {
                control$remaining <- control$remaining - 1L
            }
            if (
                control$mode == "initializing" ||
                    (control$mode == "stepping" && control$remaining == 0L)
            ) {
                control$mode <- "paused"
                api_session__publish(settings, control)
                api_session__reply(control, control$id)
            }
            repeat {
                ready <- if (control$mode == "paused") {
                    socketSelect(list(control$connection), timeout = 0.05)
                } else {
                    api_session__readable(control$connection)
                }
                if (ready) {
                    command <- api_session__receive(control$connection)
                    if (is.null(command)) {
                        api$runtime$stop_simulation(s)
                        control$mode <- "disconnected"
                        break
                    }
                    # A command arriving after the initial poll still gets this exact boundary.
                    if (control$observation$step != control$step) {
                        control$observation <- api_session__snapshot(
                            api,
                            s,
                            settings,
                            control
                        )
                    }
                    api_session__dispatch(api, s, settings, control, command)
                }
                if (control$mode != "paused") break
            }
            if (control$mode %in% c("running", "stepping")) {
                control$need_control <- TRUE
            }
            invisible(NULL)
        }
    )
    # The package engine calls this only after native return and its public cleanup.
    finish <- function(metadata) {
        try(
            api_session__send(
                control$connection,
                list(
                    type = "terminal",
                    observation = control$observation,
                    journal_hash = control$journal_hash,
                    metadata = metadata
                )
            ),
            silent = TRUE
        )
        try(close(control$connection), silent = TRUE)
        invisible(NULL)
    }
    # Distinguish a deliberate close and a lost client without rewriting the native stop classification.
    metadata <- function(value) {
        value$completed_steps <- control$step
        value$session_reason <- switch(
            control$mode,
            closing = "user_close",
            disconnected = "connection_lost",
            value$stop_reason %||% value$phase
        )
        value
    }
    structure(
        list(finish = finish, metadata = metadata),
        class = "EnergyPlusSessionBridge"
    )
}

# Sessions participate only after API readiness in non-warmup weather simulations.
api_session__weather <- function(api, state) {
    api$exchange$api_data_fully_ready(state) &&
        !api$exchange$warmup_flag(state) &&
        api$exchange$kind_of_sim(state) == 3L
}

# Resolve typed handles once per engine lifecycle, entirely inside its worker.
api_session__handles <- function(api, state, settings, control) {
    if (!is.null(control$variable_handles)) {
        return(invisible(NULL))
    }
    control$variable_handles <- lapply(settings$variables, function(d) {
        api$exchange$get_variable_handle(state, d[1L], d[2L])
    })
    control$actuator_handles <- lapply(settings$actuators, function(d) {
        api$exchange$get_actuator_handle(state, d[1L], d[2L], d[3L])
    })
    # SDK handle lookup returns -1 for an unknown binding, even before the first write.
    if (any(vapply(control$variable_handles, as.integer, integer(1L)) < 0L)) {
        api_session__error("Unknown session output variable or key.")
    }
    if (any(vapply(control$actuator_handles, as.integer, integer(1L)) < 0L)) {
        api_session__error("Unknown session actuator or key.")
    }
    invisible(NULL)
}

# Report explicit completed-zone metadata without representing an average as an instantaneous sample.
api_session__snapshot <- function(api, state, settings, control) {
    exchange <- api$exchange
    # current_time() can retain an HVAC substep offset after zone reporting.
    # The hour and zone index identify the completed zone boundary itself.
    hour <- exchange$hour(state)
    zone_step <- exchange$zone_time_step_number(state)
    end <- hour + zone_step / exchange$num_time_steps_in_hour(state)
    # Calendar metadata is explicitly unavailable before the public calendarYear API.
    calendar <- control$calendar_year_available
    list(
        step = control$step,
        environment = exchange$current_environment_num(state),
        kind_of_sim = exchange$kind_of_sim(state),
        year = control$calendar_year,
        calendar_year_available = calendar,
        weather_year = exchange$year(state),
        month = exchange$month(state),
        day = exchange$day_of_month(state),
        hour = hour,
        zone_time_step_number = zone_step,
        time_start = end - exchange$zone_time_step(state),
        time_end = end,
        callback = "end_zone_timestep_after_zone_reporting",
        values = vapply(
            control$variable_handles,
            function(handle) exchange$get_variable_value(state, handle),
            numeric(1L)
        ),
        variables = settings$variables,
        plugins = plugin__history(attr(state, "entry")),
        controller_state = control$controller_state
    )
}

# Acknowledge a control boundary with ordinary data; no native state crosses IPC.
api_session__reply <- function(control, id) {
    api_session__send(
        control$connection,
        list(
            type = "boundary",
            id = id,
            phase = if (control$mode == "paused") "paused" else "running",
            observation = control$observation,
            journal_hash = control$journal_hash
        )
    )
}

# Interpret one validated request at a zone boundary, holding the native stack while paused.
api_session__dispatch <- function(api, state, settings, control, command) {
    if (
        !is.numeric(command$id) ||
            length(command$id) != 1L ||
            !command$operation %in%
                c("step", "resume", "pause", "observe", "close")
    ) {
        api_session__error("Invalid session command.")
    }
    if (command$operation %in% c("step", "resume")) {
        if (control$mode != "paused") {
            api_session__error("The engine is not paused.")
        }
        action <- api_session__action(command$action, names(settings$actuators))
        if (!is.null(action)) {
            control$action <- api_session__merge_action(control$action, action)
        }
        control$id <- command$id
        control$mode <- if (command$operation == "step") {
            "stepping"
        } else {
            "running"
        }
        if (command$operation == "step") {
            checkmate::assert_int(command$n, lower = 1L)
            control$remaining <- command$n
        } else {
            api_session__reply(control, command$id)
        }
    } else if (command$operation == "pause") {
        control$mode <- "paused"
        api_session__reply(control, command$id)
    } else if (command$operation == "observe") {
        api_session__reply(control, command$id)
    } else {
        api$runtime$stop_simulation(state)
        control$mode <- "closing"
        api_session__reply(control, command$id)
    }
    invisible(NULL)
}

# Advance explicit controller memory only when the next simulation step is authorized.
api_session__control <- function(settings, control) {
    if (is.null(control$controller)) {
        return(invisible(NULL))
    }
    result <- control$controller(control$observation, control$controller_state)
    if (!is.list(result) || !all(c("action", "state") %in% names(result))) {
        api_session__error(
            "A controller must return list(action = ..., state = ...)."
        )
    }
    api_session__plain(result$state)
    action <- api_session__action(result$action, names(settings$actuators))
    if (!is.null(action)) {
        control$action <- api_session__merge_action(control$action, action)
    }
    control$controller_state <- result$state
    invisible(NULL)
}

# Keep unspecified actuator claims while replacing only the explicitly supplied values or releases.
api_session__merge_action <- function(current, action) {
    c(current[setdiff(names(current), names(action))], action)
}

# Use meaningful diagnostics for native interrupts whose R condition message is empty.
api_session__diagnostic <- function(ctx, fallback) {
    message <- ctx$error$message
    if (
        is.character(message) &&
            length(message) == 1L &&
            !is.na(message) &&
            nzchar(message)
    ) {
        return(message)
    }
    if (identical(ctx$outcome$stop_reason, "interrupt")) {
        return("EnergyPlus worker interrupted.")
    }
    fallback
}

# Preserve the exact model, weather and external resources before the first native run.
api_replay__freeze <- function(ctx) {
    root <- tempfile("eplusr-replay-")
    inputs <- file.path(root, "inputs")
    dir.create(inputs, recursive = TRUE)
    private <- get_priv_env(ctx$job)
    source <- private$m_model_store$load_model(private$m_model_store$case_model_ids()[[
        1L
    ]])
    dependencies <- as.character(source$external_deps())
    if (any(!file.exists(dependencies))) {
        api_session__error(
            "Replay requires all declared external resources to exist."
        )
    }
    dependencies <- unique(normalizePath(dependencies, mustWork = TRUE))
    reserved <- tolower(basename(dependencies))
    if (anyDuplicated(reserved)) {
        api_session__error(
            "Replay resources must have distinct basenames before copying."
        )
    }
    # Reserve a model name which cannot overwrite a declared copied resource.
    candidates <- sprintf("replay-%d.idf", seq_len(length(reserved) + 1L))
    model <- file.path(
        inputs,
        candidates[which(!candidates %in% reserved)[[1L]]]
    )
    private$m_model_store$materialize_cases(model, copy_external = TRUE)
    # Keep weather separate even if a schedule happens to be named weather.epw.
    weather_directory <- file.path(root, "weather")
    dir.create(weather_directory)
    # The Job pipeline later flattens weather and resources, so reserve its basename too.
    weather_candidates <- sprintf(
        "replay-weather-%d.epw",
        seq_len(length(reserved) + 1L)
    )
    weather <- file.path(
        weather_directory,
        weather_candidates[which(!weather_candidates %in% reserved)[[1L]]]
    )
    file_copy(private$m_epw_path, weather)
    ctx$job <- eplus_job(model, weather)
    library <- file.path(ctx$config$installation, api__library_name())
    input_files <- list.files(
        root,
        recursive = TRUE,
        full.names = TRUE,
        all.files = TRUE,
        no.. = TRUE
    )
    engine_files <- c(
        library,
        file.path(
            ctx$config$installation,
            c(
                "Energy+.idd",
                "Energy+.schema.epJSON",
                "ExpandObjects",
                "ExpandObjects.exe",
                "epmacro",
                "EPMacro.exe"
            )
        )
    )
    input_files <- input_files[file.exists(input_files)]
    engine_files <- engine_files[file.exists(engine_files)]
    files <- c(input_files, engine_files)
    engine_info <- file.info(engine_files)
    ctx$replay <- list(
        root = root,
        model = model,
        weather = weather,
        files = files,
        input_files = input_files,
        engine_files = engine_files,
        engine_size = engine_info$size,
        engine_mtime = engine_info$mtime,
        fingerprint = tools::md5sum(files)
    )
    ctx$config$journal <- file.path(root, "history")
    dir.create(ctx$config$journal)
    invisible(NULL)
}

# Atomically journal ordinary observations and effective actions, including held claims and releases.
api_replay__write <- function(directory, observation, action, previous_hash) {
    entry <- list(
        observation = observation,
        action = action,
        previous_hash = previous_hash
    )
    path <- file.path(directory, sprintf("%010d.rds", observation$step))
    temporary <- paste0(path, ".writing")
    saveRDS(entry, temporary, compress = FALSE)
    if (!file.rename(temporary, path)) {
        api_session__error("Cannot commit replay journal.")
    }
    unname(tools::md5sum(path))
}

# Recheck immutable inputs before and after each worker so one policy cannot alter another branch.
api_replay__check_inputs <- function(ctx) {
    files <- ctx$replay$files
    if (any(!file.exists(files))) {
        api_session__error("Replay inputs or selected library have changed.")
    }
    engine_files <- ctx$replay$engine_files
    # Avoid re-hashing large immutable installation binaries on every branch when stat matches.
    if (length(engine_files)) {
        engine_info <- file.info(engine_files)
        if (
            identical(engine_info$size, ctx$replay$engine_size) &&
                identical(engine_info$mtime, ctx$replay$engine_mtime)
        ) {
            input_files <- ctx$replay$input_files
            if (
                length(input_files) &&
                    !identical(
                        tools::md5sum(input_files),
                        ctx$replay$fingerprint[input_files]
                    )
            ) {
                api_session__error(
                    "Replay inputs or selected library have changed."
                )
            }
            return(invisible(NULL))
        }
    }
    if (!identical(tools::md5sum(files), ctx$replay$fingerprint)) {
        api_session__error("Replay inputs or selected library have changed.")
    }
    invisible(NULL)
}

# Validate and bound one immutable prefix before launching a prediction worker.
api_replay__history <- function(ctx, limit) {
    checkmate::assert_number(limit, lower = 1, finite = TRUE)
    api_replay__check_inputs(ctx)
    paths <- file.path(
        ctx$config$journal,
        sprintf("%010d.rds", seq_len(ctx$observation$step))
    )
    sizes <- file.info(paths)$size
    if (anyNA(sizes) || sum(sizes) > limit) {
        api_session__error(
            "Replay history is missing or exceeds history_limit."
        )
    }
    history <- lapply(paths, readRDS)
    previous_hash <- NULL
    for (index in seq_along(history)) {
        entry <- history[[index]]
        if (!identical(entry$previous_hash, previous_hash)) {
            api_session__error("Replay journal integrity check failed.")
        }
        previous_hash <- unname(tools::md5sum(paths[[index]]))
        api_session__plain(entry)
        if (
            !is.list(entry) ||
                !identical(entry$observation$step, as.integer(index))
        ) {
            api_session__error("Invalid replay history sequence.")
        }
        api_session__action(entry$action, names(ctx$config$actuators))
    }
    if (!identical(previous_hash, ctx$journal_hash)) {
        api_session__error("Replay journal integrity check failed.")
    }
    if (!identical(history[[length(history)]]$observation, ctx$observation)) {
        api_session__error(
            "Replay journal does not match the original paused boundary."
        )
    }
    history
}

# Compare registered outputs and exact boundary semantics without claiming hidden-state equivalence.
api_replay__match <- function(actual, expected, tolerance) {
    exact <- setdiff(names(expected), c("values", "plugins"))
    # Numeric samples use a per-value absolute bound, preserving names and missing-value positions.
    equal_values <- function(values, reference) {
        identical(names(values), names(reference)) &&
            length(values) == length(reference) &&
            identical(is.na(values), is.na(reference)) &&
            isTRUE(all(
                is.na(reference) |
                    values == reference |
                    (is.finite(values) &
                        is.finite(reference) &
                        abs(values - reference) <= tolerance)
            ))
    }
    actual_plugins <- actual$plugins
    expected_plugins <- expected$plugins
    histories_equal <- length(actual_plugins) == length(expected_plugins) &&
        identical(names(actual_plugins), names(expected_plugins))
    if (histories_equal) {
        for (index in seq_along(expected_plugins)) {
            actual_trends <- actual_plugins[[index]]$trends
            expected_trends <- expected_plugins[[index]]$trends
            if (!identical(names(actual_trends), names(expected_trends))) {
                histories_equal <- FALSE
                break
            }
            for (name in names(expected_trends)) {
                if (
                    !equal_values(
                        actual_trends[[name]]$values,
                        expected_trends[[name]]$values
                    )
                ) {
                    histories_equal <- FALSE
                }
                # Only values are approximate; ownership, counts, capacity and environment/time keys are exact.
                actual_plugins[[index]]$trends[[name]]$values <- NULL
                expected_plugins[[index]]$trends[[name]]$values <- NULL
            }
        }
    }
    # Explicit controller memory is restored from the journal, so its complete ordinary value must match exactly.
    if (
        !identical(actual[exact], expected[exact]) ||
            !equal_values(actual$values, expected$values) ||
            !histories_equal ||
            !identical(actual_plugins, expected_plugins)
    ) {
        api_session__error(paste(
            "Replay diverged at completed step",
            expected$step
        ))
    }
    invisible(NULL)
}

# Produce recorded actions during the prefix and execute only future branch policy thereafter.
api_replay__controller <- function(history, future, tolerance) {
    count <- length(history)
    # Select recorded prefix controls before advancing the chosen future policy.
    controller <- function(observation, state) {
        # Verify each prefix boundary inside the worker, avoiding an IPC round trip per past step.
        if (observation$step <= count) {
            api_replay__match(
                observation,
                history[[observation$step]]$observation,
                tolerance
            )
        }
        next_step <- observation$step + 1L
        if (next_step <= count) {
            entry <- history[[next_step]]
            return(list(
                action = entry$action,
                state = entry$observation$controller_state
            ))
        }
        if (is.function(future)) {
            return(future(observation, state))
        }
        list(action = future[[next_step - count]], state = state)
    }
    # Freeze only ordinary recorded data and the selected future policy.
    run__prepare_setup(controller)
}

# Replay and predict sequentially with one fresh worker per branch, leaving the original untouched.
api_replay__predict <- function(
    ctx,
    branches,
    horizon,
    tolerance = 1e-8,
    timeout = ctx$config$timeout,
    history_limit = 128 * 1024^2,
    dir = NULL
) {
    api_session__owner(ctx)
    if (
        !isTRUE(ctx$config$record) || api_session__status(ctx)$phase != "paused"
    ) {
        api_session__error(
            "Prediction requires a recorded paused session (record = TRUE)."
        )
    }
    checkmate::assert_int(horizon, lower = 1L)
    checkmate::assert_number(tolerance, lower = 0, finite = TRUE)
    api_session__timeout(timeout)
    checkmate::assert_list(branches, min.len = 1L, names = "unique")
    actuator_names <- names(ctx$config$actuators)
    for (i in seq_along(branches)) {
        future <- branches[[i]]
        if (is.function(future)) {
            checkmate::assert_function(future, nargs = 2L)
            run__check_setup(future)
        } else if (is.list(future)) {
            checkmate::assert_list(future, len = horizon)
            for (action in future) {
                api_session__action(action, actuator_names)
            }
        } else if (is.null(future) || is.numeric(future)) {
            action <- api_session__action(future, actuator_names)
            branches[[i]] <- rep(list(action), horizon)
        } else {
            api_session__error(paste0(
                "Each prediction branch must be a 2-argument function, ",
                "a list of length `horizon`, a named numeric action vector, or NULL."
            ))
        }
    }
    history <- api_replay__history(ctx, history_limit)
    # Reject declared external or otherwise unreconstructible sources before creating any branch.
    for (binding in ctx$observation$plugins) {
        for (name in names(binding$trends)) {
            if (identical(binding$trends[[name]]$replay, FALSE)) {
                api_session__error(sprintf(
                    "Managed trend '%s' in binding '%s' cannot be reconstructed for replay (replay = FALSE).",
                    name,
                    binding$id
                ))
            }
        }
    }
    origin <- list(
        identity = ctx$identity,
        observation = ctx$observation,
        step = length(history),
        history_hash = ctx$journal_hash,
        input_fingerprint = ctx$replay$fingerprint
    )
    directory <- dir %||% tempfile("eplusr-prediction-")
    checkmate::assert_string(directory)
    if (
        dir.exists(directory) &&
            length(list.files(directory, all.files = TRUE, no.. = TRUE))
    ) {
        api_session__error("Prediction output directory must be empty or new.")
    }
    results <- vector("list", length(branches))
    names(results) <- names(branches)
    for (index in seq_along(branches)) {
        started <- Sys.time()
        # A candidate failure is data; an interrupt still unwinds the active worker.
        results[[index]] <- tryCatch(
            api_replay__branch(
                ctx,
                history,
                branches[[index]],
                horizon,
                tolerance,
                timeout,
                file.path(directory, sprintf("branch-%03d", index))
            ),
            interrupt = function(condition) stop(condition),
            error = function(condition) {
                # Conditions may inherit both classes; never turn an interrupt into a candidate result.
                if (inherits(condition, "interrupt")) {
                    stop(condition)
                }
                # Branch cleanup has run before this handler. Shared input damage is fatal.
                api_replay__check_inputs(ctx)
                reason <- conditionMessage(condition)
                if (!nzchar(reason)) {
                    reason <- "Prediction branch failed."
                }
                list(
                    method = "replay",
                    status = "failed",
                    reason = reason,
                    error = list(class = class(condition), message = reason),
                    complete = FALSE,
                    elapsed = as.numeric(difftime(
                        Sys.time(),
                        started,
                        units = "secs"
                    ))
                )
            }
        )
    }
    # Recheck identity and observation without sending a command to the original engine.
    if (
        !identical(ctx$identity, origin$identity) ||
            !identical(ctx$observation, origin$observation) ||
            api_session__status(ctx)$phase != "paused"
    ) {
        api_session__error("Original session changed during prediction.")
    }
    structure(
        list(
            method = "replay",
            origin = origin,
            branches = results,
            tolerance = tolerance
        ),
        class = "EnergyPlusPrediction"
    )
}

# Restore worker-side interrupt semantics after the session transport reports a failed command.
api_replay__advance <- function(branch, expression) {
    tryCatch(
        expression,
        error = function(condition) {
            # Session diagnostics retain the native stop reason even when IPC wraps its condition.
            if (identical(branch$status()$outcome$stop_reason, "interrupt")) {
                stop(structure(
                    list(message = conditionMessage(condition), call = NULL),
                    class = c("interrupt", "condition")
                ))
            }
            stop(condition)
        }
    )
}

# Close the branch on every exit, including history mismatch, policy error and caller interrupt.
api_replay__branch <- function(
    ctx,
    history,
    future,
    horizon,
    tolerance,
    timeout,
    directory
) {
    started <- Sys.time()
    api_replay__check_inputs(ctx)
    # Share one deadline across startup, replay and every future step.
    budget <- function() {
        remaining <- timeout -
            as.numeric(difftime(Sys.time(), started, units = "secs"))
        if (remaining <= 0) {
            api_session__error("Prediction branch timed out.")
        }
        remaining
    }
    # Scope the frozen installation directory during replay branch construction
    # so a strict-hidden default installation is never promoted to "explicit"
    # and a different explicit installation of the same version is never
    # overwritten. Non-directory placeholders (e.g. version strings in unit
    # tests mocking eplus_session) delegate directly to eplus_session().
    build_branch <- function() {
        eplus_session(
            ctx$replay$model,
            ctx$replay$weather,
            eplus = ctx$config$installation,
            variables = ctx$config$variables,
            actuators = ctx$config$actuators,
            initial_action = history[[1L]]$action,
            controller = api_replay__controller(history, future, tolerance),
            controller_state = history[[1L]]$observation$controller_state,
            dir = directory,
            # Recreate each binding from the frozen initializer; never transfer its live context.
            backend = ctx$config$setup %||% "api"
        )
    }
    inst <- ctx$config$installation
    branch <- if (
        is.character(inst) && length(inst) == 1L && !is.na(inst) && dir.exists(inst)
    ) {
        with_eplus_dir_config(inst, build_branch())
    } else {
        build_branch()
    }
    on.exit(try(branch$close(), silent = TRUE), add = TRUE)
    observation <- api_replay__advance(
        branch,
        branch$initialize(timeout = budget())
    )
    identity <- branch$status()$identity
    api_replay__match(observation, history[[1L]]$observation, tolerance)
    if (length(history) > 1L) {
        # The worker checks intermediate observations; the owner verifies the final fork itself.
        observation <- api_replay__advance(
            branch,
            branch$step(
                n = as.integer(length(history) - 1L),
                timeout = budget()
            )
        )
        api_replay__match(
            observation,
            history[[length(history)]]$observation,
            tolerance
        )
    }
    boundary <- observation
    observations <- list()
    for (step in seq_len(horizon)) {
        if (branch$status()$phase != "paused") {
            break
        }
        next_observation <- api_replay__advance(
            branch,
            branch$step(timeout = budget())
        )
        # Completion can return the same final snapshot without advancing another zone.
        if (next_observation$step == observation$step) {
            break
        }
        observations[[length(observations) + 1L]] <- next_observation
        observation <- next_observation
    }
    complete <- length(observations) == horizon
    branch$close()
    api_replay__check_inputs(ctx)
    list(
        method = "replay",
        identity = identity,
        boundary = boundary,
        observations = observations,
        replay_steps = length(history),
        future_steps = length(observations),
        complete = complete,
        status = if (complete) "success" else "incomplete",
        reason = if (complete) {
            NULL
        } else {
            "Simulation ended before the requested horizon."
        },
        outcome = branch$status()$outcome,
        elapsed = as.numeric(difftime(Sys.time(), started, units = "secs"))
    )
}
