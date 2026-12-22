#' @importFrom R6 R6Class
#' @importFrom cli cat_boxx cat_line cat_rule
#' @importFrom data.table rbindlist set setattr setcolorder
#' @importFrom tools file_path_sans_ext
NULL

#' Create and Run Parametric Analysis, and Collect Results
#'
#' `EplusGroupJob` class is a wrapper of [run_multi()] and provides an interface
#' to group multiple EnergyPlus simulations together for running and collecting
#' outputs.
#'
#' @docType class
#' @name EplusGroupJob
#' @author Hongyuan Jia
NULL

#' @export
# EplusGroupJob {{{
EplusGroupJob <- R6::R6Class(
    classname = "EplusGroupJob",
    cloneable = FALSE,
    public = list(
        # INITIALIZE {{{
        #' @description
        #' Create an `EplusGroupJob` object
        #'
        #' @param idfs Paths to EnergyPlus IDF files or a list of IDF files and
        #'        [Idf] objects. If only one IDF supplied, it will be used for
        #'        simulations with all EPWs.
        #' @param epws Paths to EnergyPlus EPW files or a list of EPW files and
        #'        [Epw] objects. Each element in the list can be `NULL`, which
        #'        will force design-day-only simulation. Note this needs at
        #'        least one `Sizing:DesignDay` object exists in that [Idf]. If
        #'        `epws` is `NULL`, design-day-only simulation will be conducted
        #'        for all input models. If only one EPW supplied, it will be
        #'        used for simulations with all IDFs.
        #'
        #' @return An `EplusGroupJob` object.
        #'
        #' @examples
        #' \dontrun{
        #' if (is_avail_eplus(8.8)) {
        #'     dir <- eplus_config(8.8)$dir
        #'     path_idfs <- list.files(file.path(dir, "ExampleFiles"), "\\.idf",
        #'         full.names = TRUE)[1:5]
        #'     path_epws <- list.files(file.path(dir, "WeatherData"), "\\.epw",
        #'         full.names = TRUE)[1:5]
        #'
        #'     # create from local files
        #'     group <- group_job(path_idfs, path_epws)
        #'
        #'     # create from Idfs and Epws object
        #'     group_job(lapply(path_idfs, read_idf), lapply(path_epws, read_epw))
        #' }
        #' }
        #'
        initialize = function(idfs, epws) {
            # add Output:SQLite and Output:VariableDictionary if necessary
            input <- get_epgroup_input(idfs, epws, sql = TRUE, dict = TRUE)

            private$m_model_store <- input$store
            private$m_epws_path <- input$epws
            private$m_log <- new.env(hash = FALSE, parent = emptyenv())

            # save uuid
            private$log_new_uuid()
        },
        # }}}

        # PUBLIC FUNCTIONS {{{
        # run {{{
        #' @description
        #' Run grouped simulations
        #'
        #' @details
        #' `$run()` runs all grouped simulations in parallel. The number of
        #' parallel EnergyPlus process can be controlled by
        #' `eplusr_option("num_parallel")`. If `wait` is FALSE, then the job
        #' will be run in the background. You can get updated job status by just
        #' printing the `EplusGroupJob` object.
        #'
        #' @param dir The parent output directory for specified simulations.
        #'        Outputs of each simulation are placed in a separate folder
        #'        under the parent directory.
        #' @param wait If `TRUE`, R will hang on and wait all EnergyPlus
        #'        simulations finish. If `FALSE`, all EnergyPlus simulations are
        #'        run in the background.  Default: `TRUE`.
        #' @param force Only applicable when the last simulation runs with
        #'        `wait` equals to `FALSE` and is still running. If `TRUE`,
        #'        current running job is forced to stop and a new one will
        #'        start. Default: `FALSE`.
        #' @param copy_external If `TRUE`, the external files that current `Idf`
        #'        object depends on will also be copied into the simulation
        #'        output directory. The values of file paths in the Idf will be
        #'        changed automatically. This ensures that the output directory
        #'        will have all files needed for the model to run. Default is
        #'        `FALSE`.
        #' @param echo Only applicable when `wait` is `TRUE`. Whether to
        #'        simulation status. Default: same as `wait`.
        #' @param separate If `TRUE`, all models are saved in a separate folder
        #'        with each model's name under `dir` when simulation. If `FALSE`,
        #'        all models are saved in `dir` when simulation. Default:
        #'        `TRUE`.
        #' @param readvars If `TRUE`, the `ReadVarsESO` post-processor will run
        #'        to generate CSV files from the ESO output. Since those CSV
        #'        files are never used when extracting simulation data in eplusr,
        #'        setting it to `FALSE` can speed up the simulation if there are
        #'        hundreds of output variables or meters. When omitted, the
        #'        effective default follows `output`: `TRUE` for `"default"` and
        #'        custom profiles requesting `"csv"`, `"variable"`, `"meter"`,
        #'        or `"rvaudit"`, and `FALSE` for `"minimal"`, `"bare"`, and
        #'        other custom profiles. Passing `TRUE` or `FALSE` explicitly
        #'        overrides whether `ReadVarsESO` runs without changing which
        #'        output file types `output` retains.
        #'
        #' @return The `EplusGroupJob` object itself, invisibly.
        #'
        #' @examples
        #' \dontrun{
        #' # only run design day
        #' group$run(NULL)
        #'
        #' # do not show anything in the console
        #' group$run(echo = FALSE)
        #'
        #' # specify output directory
        #' group$run(tempdir(), echo = FALSE)
        #'
        #' # run in the background
        #' group$run(wait = TRUE, echo = FALSE)
        #' # see group job status
        #' group$status()
        #'
        #' # force to kill background group job before running the new one
        #' group$run(force = TRUE, echo = FALSE)
        #'
        #' # copy external files used in the model to simulation output directory
        #' group$run(copy_external = TRUE, echo = FALSE)
        #' }
        #'
        #' @param backend Simulation engine: `"cli"` (default), experimental `"api"`,
        #'   or an initialization `function(api, state)` which selects the API engine.
        #'   The API backend supports stock EnergyPlus 9.4 through 26.2 and creates a fresh R process
        #'   for each engine run. Preprocessing and result collection use the same pipeline.
        #'   A function is executed once in the engine worker
        #'   before simulation. Register requests and callbacks using the supplied managed
        #'   objects. Capture serializable lexical configuration in a self-contained closure;
        #'   Live API objects and native pointers cannot be transferred. The return value is ignored.
        #'   Controller failures and worker interrupts yield failed
        #'   results with condition metadata; an explicit stop yields a stopped result.
        #'   Inspect API identity and stop metadata with `$status()` (the `job_status`
        #'   table for group jobs). Job orchestration may use additional R processes.
        #'   Foreground caller conditions update the job status before being rethrown.
        #' @param output Simulation output profile controlling which EnergyPlus
        #'   output files are moved from the temporary simulation directory into
        #'   `dir` and which post-processors run: `"default"` (all native
        #'   outputs, backward-compatible default), `"minimal"` (`c("sql", "err",
        #'   "rdd", "mdd")`, defaulting `readvars` to `FALSE` unless explicitly
        #'   supplied and skipping `HVAC_Diagram`), `"bare"` (`c("sql", "err")`,
        #'   defaulting `readvars` to `FALSE` unless explicitly supplied and
        #'   skipping `HVAC_Diagram`), or a non-empty character vector of output
        #'   types (e.g. `c("sql", "err", "eio")`; see [energyplus()] for all
        #'   supported types and aliases). On EnergyPlus v9.4+,
        #'   `OutputControl:Files` is configured in the temporary simulation
        #'   copy of each IDF; for non-default profiles, pre-existing files in
        #'   `dir` are not speculatively cleaned before running, only requested
        #'   outputs produced in the temporary simulation directory are moved
        #'   into `dir` (overwriting matching non-protected outputs), and
        #'   execution aborts before overwriting protected input models,
        #'   weather files, or external dependencies. Default: `"default"`.
        #'   Existing non-symlink destination `.idf` files whose size and MD5
        #'   content already match the prepared model are left untouched across
        #'   re-runs (preserving their `mtime`).
        #' @param on_finish Optional per-case completion hook (`NULL` or a
        #'   `function(case)`). Invoked synchronously in the event-loop process
        #'   right after each case reaches a natural terminal status
        #'   (`"completed"`, `"failed"`, or `"stopped"`), before scheduling the
        #'   next queued case; never called for `"skipped"`, `"terminated"`, or
        #'   `"cancelled"` cases. `case` is a plain named list containing
        #'   `index`, `name`, `status`, `exit_status`, `idf`, `epw`,
        #'   `output_dir`, `files`, `version`, `energyplus`, `start_time`,
        #'   `end_time`, `stdout`, `stderr`, `backend`, plus `api` when
        #'   `backend == "api"`. `case$files` holds only that case's existing
        #'   output files as full normalized paths keyed identically to
        #'   `$list_files()$type` (excluding input `idf`, `epw`, `imf`, and
        #'   `resource` keys), so pruning inside `on_finish` cannot delete
        #'   inputs or sibling cases' outputs even when `separate = FALSE`. On
        #'   Windows, pass `expand = FALSE` to `unlink()` (for example,
        #'   `unlink(case$files$sqlite, expand = FALSE)` or
        #'   `unlink(unlist(case$files), expand = FALSE)`). Return values are
        #'   discarded by default; errors are isolated without aborting other
        #'   cases, preserving the simulation's `status`, `exit_status`, and
        #'   disk outputs while recording the error in a trailing
        #'   `callback_error` column and setting `$status()$successful` to
        #'   `FALSE`. Immediately after `on_finish` returns, `eplusr` resyncs
        #'   the case's recorded file inventory against disk so `$list_files()`,
        #'   `$locate_output()`, `$report_data()`, and
        #'   `save_job()`/`read_job(verify = "error")` remain consistent.
        #'   Supported for both `wait = TRUE` and `wait = FALSE`; when
        #'   `wait = FALSE`, the closure is validated and frozen upfront
        #'   (`mirai`-style: use explicit `pkg::fn()` calls for non-base
        #'   packages and do not capture live connections, external pointers,
        #'   or EnergyPlus handles). Default: `NULL`.
        #' @param skip Optional explicit selector of cases to skip before
        #'   materialization and execution: `NULL` (skip nothing), a length-`N`
        #'   logical vector with no `NA`, an integer vector of 1-based case
        #'   indices, a case-insensitive character vector of case names, or a
        #'   predicate `function(case)` returning a single non-`NA` logical
        #'   (`TRUE` to skip) given `list(index, name, idf, epw, output_dir,
        #'   output_prefix)`. Evaluated upfront in the caller process before
        #'   model materialization and `wait = FALSE` background spawning, so
        #'   predicates have no closure-serialization constraints and skipped
        #'   cases do not write `.idf` files. Skipped cases record
        #'   `status = "skipped"`, `exit_status = NA_integer_`, do not trigger
        #'   `on_finish`, count as successful alongside `"completed"` in
        #'   `$status()$successful`, and either reuse matching prior run
        #'   metadata refreshed against disk (enabling
        #'   `save_job()` -> `read_job()` -> `$run(..., skip = ...)`
        #'   continuation) or scan existing on-disk outputs. `eplusr` does not
        #'   implement implicit content-hash dependency invalidation; use
        #'   `eplustar` with `targets` for automatic content-hash DAG caching.
        #'   Default: `NULL`.
        #' @param env Optional named character vector of per-call environment
        #'   variable overrides forwarded to spawned EnergyPlus CLI processes
        #'   (including pre- and post-processors) and `callr` background or API
        #'   workers (for example, `c(OMP_NUM_THREADS = "1")`). Merged over the
        #'   inherited environment (preserving `PATH`, `R_LIBS`, and
        #'   `EPLUSR_*`); `NA_character_` unsets the variable in the subprocess.
        #'   Default: `NULL`.
        #'
        run = function(
            dir = NULL,
            wait = TRUE,
            force = FALSE,
            copy_external = FALSE,
            echo = wait,
            separate = TRUE,
            readvars = TRUE,
            backend = "cli",
            output = "default",
            on_finish = NULL,
            skip = NULL,
            env = NULL
        ) {
            if (!missing(readvars)) {
                assert_flag(readvars)
            }
            epgroup_run(
                self,
                private,
                output_dir = dir,
                wait = wait,
                force = force,
                copy_external = copy_external,
                echo = echo,
                separate = separate,
                readvars = if (missing(readvars)) NULL else readvars,
                backend = backend,
                output = output,
                on_finish = on_finish,
                skip = skip,
                env = env
            )
        },
        # }}}

        # kill {{{
        #' @description
        #' Kill current running jobs
        #'
        #' @details
        #' `$kill()` kills all background EnergyPlus processes that are current
        #' running if possible. It only works when simulations run in
        #' non-waiting mode.
        #'
        #' @return A single logical value of `TRUE` or `FALSE`, invisibly.
        #'
        #' @examples
        #' \dontrun{
        #' group$kill()
        #' }
        #'
        kill = function() {
            epgroup_kill(self, private)
        },
        # }}}

        # status {{{
        #' @description
        #' Get the group job status
        #'
        #' @details
        #' `$status()` returns a named list of values indicates the status of the job:
        #'
        #'   * `run_before`: `TRUE` if the job has been run before. `FALSE` otherwise.
        #'   * `alive`: `TRUE` if the job is still running in the background. `FALSE`
        #'     otherwise.
        #'   * `terminated`: `TRUE` if the job was terminated during last
        #'      simulation. `FALSE` otherwise. `NA` if the job has not been run yet.
        #'   * `successful`: `TRUE` if all non-skipped simulations ended
        #'     successfully with no `on_finish` callback errors. `FALSE` if any
        #'     simulation or `on_finish` callback failed. `NA` if the job has
        #'     not been run yet.
        #'   * `changed_after`: `TRUE` if the models has been modified since last
        #'      simulation. `FALSE` otherwise.
        #'   * `job_status`: A [data.table::data.table()] contains meta data
        #'     for each simulation job. For details, please see [run_multi()]. If the
        #'     job has not been run before, a [data.table::data.table()]
        #'     with 4 columns is returned:
        #'     - `index`: The index of simulation
        #'     - `status`: The status of simulation. As the simulation has not been run,
        #'       `status` will always be "idle".
        #'     - `idf`: The path of input IDF file.
        #'     - `epw`: The path of input EPW file. If not provided, `NA` will be
        #'       assigned.
        #'
        #' @return A named list of 6 elements.
        #'
        #' @examples
        #' \dontrun{
        #' group$status()
        #' }
        #'
        status = function() {
            epgroup_status(self, private)
        },
        # }}}

        # errors {{{
        #' @description
        #' Read group simulation errors
        #'
        #' @details
        #' $errors() returns a list of [ErrFile][read_err()] objects which
        #' contain all contents of the simulation error files (`.err`). If
        #' `info` is `FALSE`, only warnings and errors are printed.
        #'
        #' @param which An integer vector of the indexes or a character vector
        #'        or names of parametric simulations. If `NULL`, results of all
        #'        parametric simulations are returned. Default: `NULL`.
        #' @param info If `FALSE`, only warnings and errors are printed.
        #'        Default: `FALSE`.
        #'
        #' @return A list of [ErrFile][read_err()] objects.
        #'
        #' @examples
        #' \dontrun{
        #' group$errors()
        #'
        #' # show all information
        #' group$errors(info = TRUE)
        #' }
        #'
        errors = function(which = NULL, info = FALSE) {
            epgroup_output_errors(self, private, which, info)
        },
        # }}}

        # output_dir {{{
        #' @description
        #' Get simulation output directory
        #'
        #' @details
        #' `$output_dir()` returns the output directory of simulation results.
        #'
        #' @param which An integer vector of the indexes or a character vector
        #'        or names of parametric simulations. If `NULL`, results of all
        #'        parametric simulations are returned. Default: `NULL`.
        #'
        #' @return A character vector.
        #'
        #' @examples
        #' \dontrun{
        #' # get output directories of all simulations
        #' group$output_dir()
        #'
        #' # get output directories of specified simulations
        #' group$output_dir(c(1, 4))
        #' }
        #'
        output_dir = function(which = NULL) {
            epgroup_output_dir(self, private, which)
        },
        # }}}

        # list_files {{{
        #' @description
        #' List all output files in simulations
        #'
        #' @details
        #' `$list_files()` returns all input and output files for the grouped
        #' EnergyPlus simulations.
        #'
        #' Description of all possible outputs from EnergyPlus can be found in
        #' EnergyPlus documentation "Output Details and Examples".
        #'
        #' Below gives a brief summary on the meaning of elements in the
        #' returned list.
        #'
        #' | #   | Element      | Description                                                           |
        #' | --- | ---          | ---                                                                   |
        #' | 1   | `ads`        | EnergyPlus AirflowNetwork related output                              |
        #' | 2   | `audit`      | EnergyPlus inputs echo                                                |
        #' | 3   | `bnd`        | EnergyPlus branch node details                                        |
        #' | 4   | `bsmt_audit` | Basement input Echo                                                   |
        #' | 5   | `bsmt_csv`   | Basement CSV output                                                   |
        #' | 6   | `bsmt_idf`   | Basement IDF output                                                   |
        #' | 7   | `bsmt_out`   | Basement Output                                                       |
        #' | 8   | `cbor`       | Energyplus CBOR binary output introduced since v9.5                   |
        #' | 9   | `dbg`        | Energyplus debug output                                               |
        #' | 10  | `delight`    | EnergyPlus DElight simulation inputs and outputs                      |
        #' | 11  | `dfs`        | EnergyPlus daylighting factor for exterior windows                    |
        #' | 12  | `dxf`        | EnergyPlus surface drawing output                                     |
        #' | 13  | `edd`        | EnergyPlus EMS report                                                 |
        #' | 14  | `eio`        | EnergyPlus standard and optional reports                              |
        #' | 15  | `end`        | EnergyPlus simulation status in one line                              |
        #' | 16  | `epjson`     | EnergyPlus epJSON input converted from IDF                            |
        #' | 17  | `epmdet`     | EPMacro inputs echo                                                   |
        #' | 18  | `epmidf`     | EPMacro IDF output                                                    |
        #' | 19  | `epw`        | EnergyPlus Weather File input                                         |
        #' | 20  | `err`        | EnergyPlus error summary                                             |
        #' | 21  | `eso`        | EnergyPlus standard output                                            |
        #' | 22  | `experr`     | ExpandObjects error summary                                           |
        #' | 23  | `expidf`     | ExpandObjects IDF output                                              |
        #' | 24  | `glhe`       | EnergyPlus ground heat exchange file                                  |
        #' | 25  | `idf`        | EnergyPlus IDF input                                                  |
        #' | 26  | `imf`        | EPMacro IMF input                                                     |
        #' | 27  | `iperr`      | convertESOMTR error summary                                           |
        #' | 28  | `ipeso`      | convertESOMTR standard output in IP units                             |
        #' | 29  | `ipmtr`      | convertESOMTR meter output in IP units                                |
        #' | 30  | `json`       | EnergyPlus JSON time series output introduced since v9.5              |
        #' | 31  | `log`        | EnergyPlus log output                                                 |
        #' | 32  | `map`        | EnergyPlus daylighting intensity map output                           |
        #' | 33  | `mdd`        | EnergyPlus meter list                                                 |
        #' | 34  | `meter`      | EnergyPlus meter CSV output                                           |
        #' | 35  | `msgpack`    | EnergyPlus MessagePack binary output introduced since v9.5            |
        #' | 36  | `mtd`        | EnergyPlus meter details                                              |
        #' | 37  | `mtr`        | EnergyPlus meter output                                               |
        #' | 38  | `perflog`    | EnergyPlus log for `PerformancePrecisionTradeoffs                     |
        #' | 39  | `psz`        | EnergyPlus plant component sizing outputs in CSV, TAB or TXT format   |
        #' | 40  | `rdd`        | EnergyPlus report variable names                                      |
        #' | 41  | `rvaudit`    | ReadVarsESO input echo                                                |
        #' | 42  | `sci`        | EnergyPlus cost benefit calculation information                       |
        #' | 43  | `screen`     | EnergyPlus window screen transmittance map output                     |
        #' | 44  | `shading`    | EnergyPlus surface shading CSV output                                 |
        #' | 45  | `shd`        | EnergyPlus surface shading combination report                         |
        #' | 46  | `slab_ger`   | Slab error summary                                                    |
        #' | 47  | `slab_gtp`   | Slab ground temperature output                                        |
        #' | 48  | `slab_out`   | Slab IDF output                                                       |
        #' | 49  | `sln`        | EnergyPlus `Output:Surfaces:List, Lines` output                       |
        #' | 50  | `spsz`       | EnergyPlus space sizing outputs in CSV, TAB or TXT format             |
        #' | 51  | `sqlite`     | EnergyPlus SQLite output                                              |
        #' | 52  | `sqlite_err` | EnergyPlus SQLite error summary                                       |
        #' | 53  | `ssz`        | EnergyPlus system sizing outputs in CSV, TAB or TXT format            |
        #' | 54  | `svg`        | HVAC-Diagram HVAC diagram output                                      |
        #' | 55  | `table`      | EnergyPlus tabular outputs in CSV, TAB, TXT, HTM, or XML format       |
        #' | 56  | `variable`   | EnergyPlus report variable CSV output                                 |
        #' | 57  | `wrl`        | EnergyPlus `Output:Surfaces:List, VRML` output                        |
        #' | 58  | `zsz`        | EnergyPlus zone sizing outputs in CSV, TAB or TXT format              |
        #' | 59  | `resource`   | External file resources used for the simulation, e.g. `Schedule:File` |
        #'
        #' @param which An integer vector of the indexes or a character vector
        #' or names of parametric simulations. If `NULL`, results of all
        #' parametric simulations are returned. Default: `NULL`.
        #'
        #' @param simplify If `TRUE`, a list of character vectors of EnergyPlus
        #' input and output file names in the output directory for each
        #' simulation is given. If `FALSE`, a
        #' [data.table][data.table::data.table()] giving all possible input and
        #' output types is given. `NA` is returned if no input or output files
        #' are found for that type. Default: `FALSE`.
        #'
        #' @param full If `TRUE`, the full file paths in the output directory
        #' are returned. Otherwise, only the file names are returned. Default:
        #' `FALSE`.
        #'
        #' @return If simplify is `TRUE`, a list. Otherwise, a
        #' [data.table][data.table::data.table()] of 3 columns:
        #'
        #' * `index`: Integer type. Simulation indices.
        #' * `type`: Character type. Input or output types. See table above for
        #'   the meaning
        #' * `file`: List type. File names if `full` is `FALSE`. Full file paths
        #'   if `full` is `TRUE`
        #'
        #' @examples
        #' \dontrun{
        #' # list all files in the output directory
        #' group$list_files(simplify = TRUE)
        #'
        #' # get a data.table that contains a full list of all possible inputs
        #' # and outputs even though they may not exist for current simulation
        #' group$list_files()
        #'
        #' # return the full paths instead of just file names
        #' group$locate_output(full = TRUE)
        #' }
        #'
        list_files = function(which = NULL, simplify = FALSE, full = FALSE) {
            epgroup_list_files(self, private, which, simplify, full)
        },
        # }}}

        # locate_output {{{
        #' @description
        #' Get paths of output file
        #'
        #' @details
        #' `$locate_output()` returns the path of a single output file of specified
        #' simulations.
        #'
        #' @param which An integer vector of the indexes or a character vector
        #'        or names of parametric simulations. If `NULL`, results of all
        #'        parametric simulations are returned. Default: `NULL`.
        #' @param suffix A string that indicates the file extension of
        #'        simulation output. Default: `".err"`.
        #' @param strict If `TRUE`, it will check if the simulation was
        #'        terminated, is still running or the file exists or not.
        #'        Default: `TRUE`.
        #'
        #' @return A character vector.
        #'
        #' @examples
        #' \dontrun{
        #' # get the file path of the error file
        #' group$locate_output(c(1, 4), ".err", strict = FALSE)
        #'
        #' # can detect if certain output file exists
        #' group$locate_output(c(1, 4), ".expidf", strict = TRUE)
        #' }
        #'
        locate_output = function(which = NULL, suffix = ".err", strict = TRUE) {
            epgroup_locate_output(self, private, which, suffix, strict)
        },
        # }}}

        # list_table {{{
        #' @description
        #' List all table names in EnergyPlus SQL outputs
        #'
        #' @details
        #' `$list_table()` returns a list of character vectors that contain all
        #' available table and view names in the EnergyPlus SQLite files for
        #' group simulations. The list is named using IDF names.
        #'
        #' @param which An integer vector of the indexes or a character vector
        #'        or names of parametric simulations. If `NULL`, results of all
        #'        parametric simulations are returned. Default: `NULL`.
        #'
        #' @return A named list of character vectors.
        #'
        #' @examples
        #' \dontrun{
        #' group$list_table(c(1, 4))
        #' }
        #'
        list_table = function(which = NULL) {
            epgroup_list_table(self, private, which)
        },
        # }}}

        # read_table {{{
        #' @description
        #' Read the same table from EnergyPlus SQL outputs
        #'
        #' @details
        #' `$read_table()` takes a simulation index and a valid table `name` of
        #' those from
        #' \href{../../eplusr/html/EplusGroupJob.html#method-list_table}{\code{$list_table()}}
        #' and returns that table data in a [data.table::data.table()] format.
        #' The two column will always be `index` and `case` which can be used to
        #' distinguish output from different simulations. `index` contains the
        #' indices of simulated models and `case` contains the model names
        #' without extensions.
        #'
        #' @param which An integer vector of the indexes or a character vector
        #'        or names of parametric simulations. If `NULL`, results of all
        #'        parametric simulations are returned. Default: `NULL`.
        #' @param name A single string specifying the name of table to read.
        #'
        #' @return A [data.table::data.table()].
        #'
        #' @examples
        #' \dontrun{
        #' # read a specific table
        #' group$read_table(c(1, 4), "Zones")
        #' }
        #'
        read_table = function(which = NULL, name) {
            epgroup_read_table(self, private, which, name)
        },
        # }}}

        # read_rdd {{{
        #' @description
        #' Read Report Data Dictionary (RDD) files
        #'
        #' @details
        #' `$read_rdd()` return the core data of Report Data Dictionary (RDD)
        #' files. For details, please see [read_rdd()].
        #' The two column will always be `index` and `case` which can be used to
        #' distinguish output from different simulations. `index` contains the
        #' indices of simulated models and `case` contains the model names
        #' without extensions.
        #'
        #' @param which An integer vector of the indexes or a character vector
        #'        or names of parametric simulations. If `NULL`, results of all
        #'        parametric simulations are returned. Default: `NULL`.
        #'
        #' @return A [data.table::data.table()].
        #'
        #' @examples
        #' \dontrun{
        #' group$read_rdd(c(1, 4))
        #' }
        #'
        read_rdd = function(which = NULL) {
            epgroup_read_rdd(self, private, which)
        },
        # }}}

        # read_mdd {{{
        #' @description
        #' Read Meter Data Dictionary (MDD) files
        #'
        #' @details
        #' `$read_mdd()` return the core data of Meter Data Dictionary (MDD)
        #' files. For details, please see [read_mdd()].
        #' The two column will always be `index` and `case` which can be used to
        #' distinguish output from different simulations. `index` contains the
        #' indices of simulated models and `case` contains the model names
        #' without extensions.
        #'
        #' @param which An integer vector of the indexes or a character vector
        #'        or names of parametric simulations. If `NULL`, results of all
        #'        parametric simulations are returned. Default: `NULL`.
        #'
        #' @return A [data.table::data.table()].
        #'
        #' @examples
        #' \dontrun{
        #' group$read_mdd(c(1, 4))
        #' }
        #'
        read_mdd = function(which = NULL) {
            epgroup_read_mdd(self, private, which)
        },
        # }}}

        # report_data_dict {{{
        #' @description
        #' Read report data dictionary from EnergyPlus SQL outputs
        #'
        #' @details
        #' `$report_data_dict()` returns a [data.table::data.table()] which
        #' contains all information about report data.
        #'
        #' For details on the meaning of each columns, please see "2.20.2.1
        #' ReportDataDictionary Table" in EnergyPlus "Output Details and
        #' Examples" documentation.
        #'
        #' @param which An integer vector of the indexes or a character vector
        #'        or names of parametric simulations. If `NULL`, results of all
        #'        parametric simulations are returned. Default: `NULL`.
        #'
        #' @return A [data.table::data.table()] of 10 columns:
        #'
        #' * `index`: The index of simulated model. This column can be used
        #'   to distinguish output from different simulations
        #' * `case`: The model name without extension. This column can be used
        #'   to distinguish output from different simulations
        #' * `report_data_dictionary_index`: The integer used to link the
        #'   dictionary data to the variable data. Mainly useful when joining
        #'   different tables
        #' * `is_meter`: Whether report data is a meter data. Possible values:
        #'   `0` and `1`
        #' * `timestep_type`: Type of data timestep. Possible values: `Zone` and
        #'   `HVAC System`
        #' * `key_value`: Key name of the data
        #' * `name`: Actual report data name
        #' * `reporting_frequency`:
        #' * `schedule_name`: Name of the the schedule that controls reporting
        #'     frequency.
        #' * `units`: The data units
        #'
        #' @examples
        #' \dontrun{
        #' group$report_data_dict(c(1, 4))
        #' }
        #'
        report_data_dict = function(which = NULL) {
            epgroup_report_data_dict(self, private, which)
        },
        # }}}

        # report_data {{{
        #' @description
        #' Read report data
        #'
        #' @details
        #' `$report_data()` extracts the report data in a
        #' [data.table::data.table()] using key values, variable names and other
        #' specifications.
        #'
        #' `$report_data()` can also directly take all or subset output from
        #' `$report_data_dict()` as input, and extract all data specified.
        #'
        #' The returned column numbers varies depending on `all` argument.
        #'
        #' * `all` is `FALSE`, the returned [data.table::data.table()] has 6 columns:
        #'   * `index`: The index of simulated model. This column can be used
        #'     to distinguish output from different simulations
        #'   * `case`: The model name. This column can be used to distinguish
        #'     output from different simulations
        #'   * `datetime`: The date time of simulation result
        #'   * `key_value`: Key name of the data
        #'   * `name`: Actual report data name
        #'   * `units`: The data units
        #'   * `value`: The data value
        #' * `all` is `TRUE`, besides columns described above, extra columns are also
        #'   included:
        #'   * `month`: The month of reported date time
        #'   * `day`: The day of month of reported date time
        #'   * `hour`: The hour of reported date time
        #'   * `minute`: The minute of reported date time
        #'   * `dst`: Daylight saving time indicator. Possible values: `0` and `1`
        #'   * `interval`: Length of reporting interval
        #'   * `simulation_days`: Day of simulation
        #'   * `day_type`: The type of day, e.g. `Monday`, `Tuesday` and etc.
        #'   * `environment_period_index`: The indices of environment.
        #'   * `environment_name`: A text string identifying the environment.
        #'   * `is_meter`: Whether report data is a meter data. Possible values: `0` and
        #'     `1`
        #'   * `type`: Nature of data type with respect to state. Possible values: `Sum`
        #'     and `Avg`
        #'   * `index_group`: The report group, e.g. `Zone`, `System`
        #'   * `timestep_type`: Type of data timestep. Possible values: `Zone` and `HVAC
        #'     System`
        #'   * `reporting_frequency`: The reporting frequency of the variable, e.g.
        #'   `HVAC System Timestep`, `Zone Timestep`.
        #'   * `schedule_name`: Name of the the schedule that controls reporting
        #'     frequency.
        #'
        #' With the `datetime` column, it is quite straightforward to apply time-series
        #' analysis on the simulation output. However, another painful thing is that
        #' every simulation run period has its own `Day of Week for Start Day`. Randomly
        #' setting the `year` may result in a date time series that does not have
        #' the same start day of week as specified in the RunPeriod objects.
        #'
        #' eplusr provides a simple solution for this. By setting `year` to `NULL`,
        #' which is the default behavior, eplusr will calculate a year value (from
        #' year 2017 backwards) for each run period that compliances with the start
        #' day of week restriction.
        #'
        #' It is worth noting that EnergyPlus uses 24-hour clock system where 24 is only
        #' used to denote midnight at the end of a calendar day. In EnergyPlus output,
        #' "00:24:00" with a time interval being 15 mins represents a time period from
        #' "00:23:45" to "00:24:00", and similarly "00:15:00" represents a time period
        #' from "00:24:00" to "00:15:00" of the next day. This means that if current day
        #' is Friday, day of week rule applied in schedule time period "00:23:45" to
        #' "00:24:00" (presented as "00:24:00" in the output) is also Friday, but not
        #' Saturday. However, if you try to get the day of week of time "00:24:00" in R,
        #' you will get Saturday, but not Friday. This introduces inconsistency and may
        #' cause problems when doing data analysis considering day of week value.
        #'
        #' With `wide` equals `TRUE`, `$report_data()` will format the simulation output
        #' in the same way as standard EnergyPlus csv output file. Sometimes this can be
        #' useful as there may be existing tools/workflows that depend on this format.
        #' When both `wide` and `all` are `TRUE`, columns of runperiod environment names
        #' and date time components are also returned, including:
        #' `environment_period_index", "environment_name`, `simulation_days`,
        #' `datetime`, `month`, `day`, `hour`, `minute`, `day_type`.
        #'
        #' For convenience, input character arguments matching in
        #' `$report_data()` are **case-insensitive**.
        #'
        #' @param which An integer vector of the indexes or a character vector
        #'        or names of parametric simulations. If `NULL`, results of all
        #'        parametric simulations are returned. Default: `NULL`.
        #'
        #' @param key_value A character vector to identify key values of the
        #'        data. If `NULL`, all keys of that variable will be returned.
        #'        `key_value` can also be data.frame that contains `key_value`
        #'        and `name` columns. In this case, `name` argument in
        #'        `$report_data()` is ignored. All available `key_value` for
        #'        current simulation output can be obtained using
        #'        \href{../../eplusr/html/EplusGroupJob.html#method-report_data_dict}{\code{$report_data_dict()}}.
        #'        Default: `NULL`.
        #'
        #' @param name A character vector to identify names of the data. If
        #'        `NULL`, all names of that variable will be returned. If
        #'        `key_value` is a data.frame, `name` is ignored. All available
        #'        `name` for current simulation output can be obtained using
        #'        \href{../../eplusr/html/EplusGroupJob.html#method-report_data_dict}{\code{$report_data_dict()}}.
        #'        Default: `NULL`.
        #'
        #' @param year Year of the date time in column `datetime`. If `NULL`, it
        #'        will calculate a year value that meets the start day of week
        #'        restriction for each environment. Default: `NULL`.
        #'
        #' @param tz Time zone of date time in column `datetime`. Default:
        #'        `"UTC"`.
        #'
        #' @param case If not `NULL`, a character column will be added indicates
        #'        the case of this simulation. If `"auto"`, the name of the IDF
        #'        file without extension is used.
        #'
        #' @param all If `TRUE`, extra columns are also included in the returned
        #'        [data.table::data.table()].
        #'
        #' @param wide If `TRUE`, the output is formatted in the same way as
        #'        standard EnergyPlus csv output file.
        #'
        #' @param period A Date or POSIXt vector used to specify which time
        #'        period to return. The year value does not matter and only
        #'        month, day, hour and minute value will be used when
        #'        subsetting. If `NULL`, all time period of data is returned.
        #'        Default: `NULL`.
        #'
        #' @param month,day,hour,minute Each is an integer vector for month,
        #'        day, hour, minute subsetting of `datetime` column when
        #'        querying on the SQL database. If `NULL`, no subsetting is
        #'        performed on those components. All possible `month`, `day`,
        #'        `hour` and `minute` can be obtained using
        #'        \href{../../eplusr/html/EplusGroupJob.html#method-read_table}{\code{$read_table(NULL, "Time")}}.
        #'        Default: `NULL`.
        #'
        #' @param interval An integer vector used to specify which interval
        #'        length of report to extract. If `NULL`, all interval will be
        #'        used. Default: `NULL`.
        #'
        #' @param simulation_days An integer vector to specify which simulation
        #'        day data to extract. Note that this number resets after warmup
        #'        and at the beginning of an environment period. All possible
        #'        `simulation_days` can be obtained using
        #'        \href{../../eplusr/html/EplusGroupJob.html#method-read_table}{\code{$read_table(NULL, "Time")}}.
        #'        If `NULL`, all simulation days will be used. Default: `NULL`.
        #'
        #' @param day_type A character vector to specify which day type of data
        #'        to extract. All possible day types are: `Sunday`, `Monday`,
        #'        `Tuesday`, `Wednesday`, `Thursday`, `Friday`, `Saturday`,
        #'        `Holiday`, `SummerDesignDay`, `WinterDesignDay`, `CustomDay1`,
        #'        and `CustomDay2`. All possible values for current simulation
        #'        output can be obtained using
        #'        \href{../../eplusr/html/EplusGroupJob.html#method-read_table}{\code{$read_table(NULL, "Time")}}.
        #'        A few grouped options are also provided:
        #'
        #' - `"Weekday"`: All working days, i.e. from Monday to Friday
        #' - `"Weekend"`: Saturday and Sunday
        #' - `"DesignDay"`: Equivalent to `"SummerDesignDay"` plus `"WinterDesignDay"`
        #' - `"CustomDay"`: CustomDay1 and CustomDay2
        #' - `"SpecialDay"`: Equivalent to `"DesignDay"` plus `"CustomDay"`
        #' - `"NormalDay"`: Equivalent to `"Weekday"` and `"Weekend"` plus `"Holiday"`
        #'
        #' @param environment_name A character vector to specify which
        #'        environment data to extract. If `NULL`, all environment data
        #'        are returned. Default: `NULL`. All possible
        #'        `environment_name` for current simulation output can be
        #'        obtained using:
        #' ```
        #' $read_table(NULL, "EnvironmentPeriods")
        #' ```
        #'
        #' @return A [data.table::data.table()].
        #'
        #' @examples
        #' \dontrun{
        #' # read report data
        #' group$report_data(c(1, 4))
        #'
        #' # specify output variables using report data dictionary
        #' dict <- group$report_data_dict(1)
        #' group$report_data(c(1, 4), dict[units == "C"])
        #'
        #' # specify output variables using 'key_value' and 'name'
        #' group$report_data(c(1, 4), "environment", "site outdoor air drybulb temperature")
        #'
        #' # explicitly specify year value and time zone
        #' group$report_data(c(1, 4), dict[1], year = 2020, tz = "Etc/GMT+8")
        #'
        #' # get all possible columns
        #' group$report_data(c(1, 4), dict[1], all = TRUE)
        #'
        #' # return in a format that is similar as EnergyPlus CSV output
        #' group$report_data(c(1, 4), dict[1], wide = TRUE)
        #'
        #' # return in a format that is similar as EnergyPlus CSV output with
        #' # extra columns
        #' group$report_data(c(1, 4), dict[1], wide = TRUE, all = TRUE)
        #'
        #' # only get data at the working hour on the first Monday
        #' group$report_data(c(1, 4), dict[1], hour = 8:18, day_type = "monday", simulation_days = 1:7)
        #' }
        #'
        report_data = function(
            which = NULL,
            key_value = NULL,
            name = NULL,
            year = NULL,
            tz = "UTC",
            all = FALSE,
            wide = FALSE,
            period = NULL,
            month = NULL,
            day = NULL,
            hour = NULL,
            minute = NULL,
            interval = NULL,
            simulation_days = NULL,
            day_type = NULL,
            environment_name = NULL
        ) {
            epgroup_report_data(
                self,
                private,
                which,
                key_value = key_value,
                name = name,
                year = year,
                tz = tz,
                all = all,
                wide = wide,
                period = period,
                month = month,
                day = day,
                hour = hour,
                minute = minute,
                interval = interval,
                simulation_days = simulation_days,
                day_type = day_type,
                environment_name = environment_name
            )
        },
        # }}}

        # tabular_data {{{
        #' @description
        #' Read tabular data
        #'
        #' @details
        #' `$tabular_data()` extracts the tabular data in a
        #' [data.table::data.table()] using report, table, column and row name
        #' specifications. The returned [data.table::data.table()] has
        #' 9 columns:
        #'
        #' * `index`: The index of simulated model. This column can be used
        #'   to distinguish output from different simulations
        #' * `case`: The model name. This column can be used to distinguish
        #'   output from different simulations
        #' * `index`: Tabular data index
        #' * `report_name`: The name of the report that the record belongs to
        #' * `report_for`: The `For` text that is associated with the record
        #' * `table_name`: The name of the table that the record belongs to
        #' * `column_name`: The name of the column that the record belongs to
        #' * `row_name`: The name of the row that the record belongs to
        #' * `units`: The units of the record
        #' * `value`: The value of the record **in string format** by default
        #'
        #' For convenience, input character arguments matching in
        #' `$tabular_data()` are **case-insensitive**.
        #'
        #' @param which An integer vector of the indexes or a character vector
        #'        or names of parametric simulations. If `NULL`, results of all
        #'        parametric simulations are returned. Default: `NULL`.
        #'
        #' @param report_name,report_for,table_name,column_name,row_name Each is
        #'        a character vector for subsetting when querying the SQL
        #'        database.  For the meaning of each argument, please see the
        #'        description above.
        #'
        #' @param wide If `TRUE`, each table will be converted into the similar
        #'        format as it is shown in EnergyPlus HTML output file. Default:
        #'        `FALSE`.
        #'
        #' @param string_value Only applicable when `wide` is `TRUE`. If
        #'        `string_value` is `FALSE`, instead of keeping all values as
        #'        characters, values in possible numeric columns are converted
        #'        into numbers. Default: the opposite of `wide`. Possible
        #'        numeric columns indicate column that:
        #' * columns that have associated units
        #' * columns that contents numbers
        #'
        #' @return A [data.table::data.table()] with 9 columns (when `wide` is
        #' `FALSE`) or a named list of [data.table::data.table()]s where the
        #' names are the combination of `report_name`, `report_for` and
        #' `table_name`.
        #'
        #' @examples
        #' \dontrun{
        #' # read all tabular data
        #' group$tabular_data(c(1, 4))
        #'
        #' # explicitly specify data you want
        #' str(group$tabular_data(c(1, 4),
        #'     report_name = "AnnualBuildingUtilityPerformanceSummary",
        #'     table_name = "Site and Source Energy",
        #'     column_name = "Total Energy",
        #'     row_name = "Total Site Energy"
        #' ))
        #'
        #' # get tabular data in wide format and coerce numeric values
        #' str(group$tabular_data(c(1, 4),
        #'     report_name = "AnnualBuildingUtilityPerformanceSummary",
        #'     table_name = "Site and Source Energy",
        #'     column_name = "Total Energy",
        #'     row_name = "Total Site Energy",
        #'     wide = TRUE, string_value = FALSE
        #' ))
        #' }
        #'
        tabular_data = function(
            which = NULL,
            report_name = NULL,
            report_for = NULL,
            table_name = NULL,
            column_name = NULL,
            row_name = NULL,
            wide = FALSE,
            string_value = !wide
        ) {
            epgroup_tabular_data(
                self,
                private,
                which,
                report_name = report_name,
                report_for = report_for,
                table_name = table_name,
                column_name = column_name,
                row_name = row_name,
                wide = wide,
                string_value = string_value
            )
        },
        # }}}

        # print {{{
        #' @description
        #' Print `EplusGroupJob` object
        #'
        #' @details
        #' `$print()` shows the core information of this `EplusGroupJob`, including the
        #' path of IDFs and EPWs and also the simulation job status.
        #'
        #' `$print()` is quite useful to get the simulation status, especially when
        #' `wait` is `FALSE` in `$run()`. The job status will be updated and printed
        #' whenever `$print()` is called.
        #'
        #' @return The `EplusGroupJob` object itself, invisibly.
        #'
        #' @examples
        #' \dontrun{
        #' group$print()
        #' }
        #'
        print = function() {
            epgroup_print(self, private)
        }
        # }}}
        # }}}
    ),

    private = list(
        # PRIVATE FIELDS {{{
        m_model_store = NULL,
        m_epws_path = NULL,
        m_job = NULL,
        m_log = NULL,
        # }}}
        # PRIVATE FUNCTIONS {{{
        uuid = function() private$m_log$uuid,
        log_new_uuid = function() log_new_uuid(private$m_log)
        # }}}
    )
)
# }}}

#' Create An EnergyPlus Parametric Simulation Job
#'
#' `group_job()` takes IDFs and EPWs as input and returns a `EplusGroupJob`.
#'
#' @param idfs Paths to EnergyPlus IDF files or a list of IDF files and [Idf]
#'        objects.
#' @param epws Paths to EnergyPlus EPW files or a list of EPW files and [Epw]
#'        objects. Each element in the list can be `NULL`, which will force
#'        design-day-only simulation when [`$run()`][EplusGroupJob] method is
#'        called. Note this needs at least one `Sizing:DesignDay` object exists
#'        in that [Idf]. If `epws` is `NULL`, design-day-only simulation will be
#'        conducted for all input models.
#' @return A `EplusGroupJob` object.
#' @seealso [eplus_job()] for creating an EnergyPlus single simulation job.
#' @export
#' @name EplusGroupJob
# group_job {{{
group_job <- function(idfs, epws) {
    EplusGroupJob$new(idfs, epws)
}
# }}}

# epgroup_run {{{
epgroup_run <- function(
    self,
    private,
    output_dir = NULL,
    wait = TRUE,
    force = FALSE,
    copy_external = FALSE,
    echo = wait,
    separate = TRUE,
    readvars = NULL,
    backend = "cli",
    output = "default",
    on_finish = NULL,
    skip = NULL,
    env = NULL
) {
    private$m_model_store$assert_cases_valid()
    private$log_new_uuid()

    epgroup_run_models(
        self,
        private,
        output_dir = output_dir,
        wait = wait,
        force = force,
        copy_external = copy_external,
        echo = echo,
        separate = separate,
        readvars = readvars,
        backend = backend,
        output = output,
        on_finish = on_finish,
        skip = skip,
        env = env
    )
}
# }}}
# epgroup_run_models {{{
#' @importFrom checkmate test_names
epgroup_run_models <- function(
    self,
    private,
    output_dir = NULL,
    wait = TRUE,
    force = FALSE,
    copy_external = FALSE,
    echo = wait,
    separate = TRUE,
    readvars = NULL,
    backend = "cli",
    output = "default",
    on_finish = NULL,
    skip = NULL,
    env = NULL
) {
    env <- run__validate_env(env)
    configuration <- run__backend(backend)
    backend <- configuration$engine
    api_setup <- configuration$setup
    assert_flag(wait)
    assert_flag(echo)
    assert_flag(separate)
    assert_flag(readvars, null.ok = TRUE)
    profile <- run__output_profile(output, readvars = readvars)
    on_finish <- run__validate_on_finish(on_finish, wait = wait)

    store <- private$m_model_store
    store$assert_cases_valid()

    path_idf <- store$case_source_paths()
    path_idf[is.na(path_idf)] <- store$case_model_paths()[is.na(path_idf)]

    if (store$case_has_names()) {
        # for parametric job
        nms <- paste0(make_filename(store$case_names()), ".idf")
    } else {
        nms <- basename(path_idf)
    }

    if (is.null(private$m_epws_path)) {
        path_epw <- NULL
        design_day <- TRUE
    } else {
        path_epw <- private$m_epws_path
        if (length(path_epw) == 1L) {
            path_epw <- rep(path_epw, length(path_idf))
        }
        design_day <- is.na(path_epw)
    }

    if (is.null(output_dir)) {
        output_dir <- dirname(path_idf)
    } else if (length(output_dir) == 1L) {
        output_dir <- rep(output_dir, length(path_idf))
    } else {
        assert_same_len(path_idf, output_dir)
    }
    output_dir <- run__normalize_existing_paths(output_dir, is_dir = TRUE)

    # Preserve unresolved destination basenames so pre-existing symlinks and
    # duplicate model destinations are rejected before materializing any file.
    if (separate) {
        path_group <- file.path(output_dir, tools::file_path_sans_ext(nms), nms)
    } else {
        path_group <- file.path(output_dir, nms)
    }
    path_group <- run__unresolved_path(path_group)

    # Evaluate `skip` once upfront in the caller process before directory
    # creation, model materialization, or background process spawning.
    skip_mask <- run__resolve_skip(
        skip = skip,
        models = path_group,
        weathers = path_epw,
        output_dirs = dirname(path_group),
        case_names = store$case_names(),
        allow_names = TRUE,
        resolve_names = function(x) {
            epgroup_resolve_which(self, private, x)$index
        }
    )

    # check if the model is still running
    proc <- private$m_job
    if (!is.null(proc)) {
        # check if running in non-waiting mode
        if (inherits(proc, "process") && proc$is_alive()) {
            pid <- proc$get_pid()
            if (force) {
                verbose_info(
                    "Force to kill all current running parametric simulations (",
                    "Parent R Process PID: ",
                    pid,
                    ") and restart..."
                )
                suppressMessages(self$kill())
            } else {
                abort(paste0(
                    "Current parametric simulations are still running (Parent R Process PID: ",
                    pid,
                    "). Please set `force` to TRUE if you want ",
                    "to kill the running process and restart."
                ))
            }
        }
    }

    # Capture any completed prior job (including a finished background r_process)
    # before resetting `private$m_job` so skipped cases can reuse prior metadata
    # and unreported background callback warnings are emitted once.
    prior_job <- if (any(skip_mask) || inherits(private$m_job, "r_process")) {
        epgroup_collect_prior_job(self, private)
    } else {
        NULL
    }

    if (anyDuplicated(run__path_key(path_group))) {
        run__assert_safe_copy(
            store$case_model_paths(),
            path_group,
            "input model"
        )
        abort(
            paste0(
                "Duplication found in the combination of 'model' and 'output_dir'. ",
                "One model could not be run in the same output directory multiple times simultaneously."
            ),
            "duplicated_sim"
        )
    }

    prior_results <- epgroup_match_prior_results(
        prior_job = prior_job,
        skip_mask = skip_mask,
        models = path_group,
        output_dirs = dirname(path_group)
    )

    protected_dests <- epgroup_skipped_output_paths(
        models = path_group,
        weathers = path_epw,
        skip_mask = skip_mask,
        prior_results = prior_results
    )

    if (any(!skip_mask)) {
        uniq_dir <- unique(output_dir[!skip_mask])
        if (any(!dir.exists(uniq_dir))) {
            dir_to_create <- uniq_dir[!dir.exists(uniq_dir)]
            create_dir <- vlapply(
                dir_to_create,
                dir.create,
                showWarnings = FALSE,
                recursive = TRUE
            )
            # nocov start
            if (any(!create_dir)) {
                abort(paste0(
                    "Failed to create output directory: ",
                    collapse_chr(dir_to_create)[!create_dir]
                ))
            }
            # nocov end
        }
    }

    materialized <- store$materialize_cases(
        path_group,
        copy_external = copy_external,
        skip = skip_mask,
        protected_dests = protected_dests
    )
    path_group <- materialized$paths

    # reset status and release any previous background stream files
    epgroup_cleanup_bg_streams(private)
    private$m_log$start_time <- current()
    private$m_log$end_time <- NULL
    private$m_log$killed <- NULL
    private$m_log$stdout <- NULL
    private$m_log$stderr <- NULL
    private$m_job <- NULL

    ver <- store$case_versions()

    # init job table
    jobs <- pre_job_inputs(
        path_group,
        path_epw,
        NULL,
        design_day,
        FALSE,
        ver,
        skip = skip_mask
    )
    set(jobs, NULL, "case_name", store$case_names())
    if (!copy_external) {
        set(jobs, NULL, "resources", list())
    } else {
        # check if external file dependencies are found
        set(jobs, NULL, "resources", materialized$resources)
    }

    options <- list(
        num_parallel = eplusr_option("num_parallel"),
        echo = echo,
        expand_obj = TRUE,
        readvars = profile$readvars,
        output = profile,
        backend = backend,
        api_setup = api_setup,
        on_finish = on_finish,
        skip = skip_mask,
        env = env
    )
    state <- list(
        jobs = jobs,
        options = options,
        prior_results = prior_results
    )
    # Keep input metadata for a background orchestration process that exits without a result.
    private$m_log$api_state <- if (backend == "api") state else NULL

    failure <- NULL
    if (wait) {
        # Keep case inputs and failure metadata with empty output inventories
        # whenever the foreground event loop aborts before returning.
        capture <- function(condition) {
            failure <<- condition
            interrupted <- inherits(condition, "interrupt")
            private$m_log$killed <- interrupted
            run__failed_state(
                state,
                condition,
                function(cond, dir, weather, term, ep_exe = NULL) {
                    run__capture_failure(
                        backend,
                        cond,
                        dir,
                        weather,
                        term,
                        eplus = ep_exe
                    )
                },
                terminated = interrupted,
                exit_code = if (interrupted) 130L else 1L
            )
        }
        private$m_job <- tryCatch(
            run_sim_event_loop(state),
            error = capture,
            interrupt = capture
        )
    } else {
        state <- run__prepare_multi_protection(state)
        # Redirect background stdout/stderr to temp files (or discard when
        # echo = FALSE) so large batches never block on unread OS pipes.
        out_file <- if (isTRUE(echo)) tempfile("eplusr-grp-out-") else NULL
        err_file <- if (isTRUE(echo)) tempfile("eplusr-grp-err-") else NULL
        private$m_log$bg_stdout_file <- out_file
        private$m_log$bg_stderr_file <- err_file
        private$m_job <- callr::r_bg(
            function(state) run_sim_event_loop(state),
            args = list(state = state),
            stdout = out_file,
            stderr = err_file,
            package = TRUE,
            cleanup = TRUE,
            cleanup_tree = TRUE,
            supervise = backend == "api",
            env = run__callr_env(env)
        )
    }

    private$log_new_uuid()
    if (wait) {
        private$m_log$end_time <- current()
    }

    # Preserve the original condition after the failed run has a stable status record.
    if (!is.null(failure)) {
        stop(failure)
    }
    # Establish manifest-origin trust only after synchronous execution confirms
    # successful case completion; background runs defer until collection in
    # epgroup_status(), and the unexecuted ParametricJob seed is never unlocked.
    if (isTRUE(wait)) {
        epgroup_trust_completed_models(private)
    }
    self
}
# }}}
# epgroup_trust_completed_models {{{
# Unlock or refresh manifest-origin trust only for executed case models whose
# simulation runs completed with exit_status == 0 (never the unexecuted
# ParametricJob seed, never failed or killed runs, and zero overhead for
# non-manifest jobs).
epgroup_trust_completed_models <- function(private) {
    if (isTRUE(private$m_log$killed)) {
        return(invisible(NULL))
    }
    store <- private$m_model_store
    if (is.null(store) || !store$has_manifest_origin()) {
        return(invisible(NULL))
    }

    res <- private$m_job
    if (
        !is.list(res) ||
            is.data.frame(res) ||
            !inherits(res$jobs, "data.table") ||
            !nrow(res$jobs)
    ) {
        return(invisible(NULL))
    }

    cases <- store$cases_table()
    if (!nrow(cases)) {
        return(invisible(NULL))
    }

    jobs <- res$jobs
    c_pos <- collapse::fmatch(jobs$index, cases$case_index)
    valid <- !is.na(c_pos)
    if (!any(valid)) {
        return(invisible(NULL))
    }

    mids <- as.integer(cases$model_id[c_pos[valid]])
    ok <- jobs$status[valid] != "skipped" &
        !is.na(jobs$exit_status[valid]) &
        jobs$exit_status[valid] == 0L
    # A model shared across multiple weather cases is trusted only if every run
    # referencing that model succeeded.
    failed_mids <- unique(mids[!ok])
    passed_mids <- setdiff(unique(mids[ok]), failed_mids)
    if (length(passed_mids)) {
        store$trust_models(passed_mids)
    }
    invisible(NULL)
}
# }}}
# epgroup_kill {{{
epgroup_kill <- function(self, private) {
    if (is.null(private$m_job)) {
        verbose_info("The parametric job is not running.")
        return(invisible(FALSE))
    }

    if (!inherits(private$m_job, "process")) {
        verbose_info("The parametric job is not running.")
        return(invisible(FALSE))
    }

    proc <- private$m_job

    if (!proc$is_alive()) {
        verbose_info("The parametric job is not running.")
        return(invisible(FALSE))
    }

    # Killing API orchestration must also reap each native engine worker.
    k <- if (!is.null(private$m_log$api_state)) {
        run__api_kill(proc)
    } else {
        sim_proc_kill(proc)
    }

    if (isTRUE(k)) {
        epgroup_cleanup_eptemp(private$m_model_store)
        epgroup_cleanup_bg_streams(private)
        verbose_info("The parametric job has been successfully killed.")
        private$m_log$killed <- TRUE
        return(invisible(TRUE))
    } else {
        verbose_info(
            "Failed to kill parametric job, because it was already finished/dead."
        )
        return(invisible(FALSE))
    }
}
# }}}
# epgroup_cleanup_eptemp {{{
epgroup_cleanup_eptemp <- function(store) {
    if (is.null(store)) {
        return(invisible(NULL))
    }
    run_paths <- store$case_run_paths()
    run_paths <- run_paths[!is.na(run_paths) & nzchar(run_paths)]
    if (!length(run_paths)) {
        return(invisible(NULL))
    }

    out_dirs <- unique(dirname(run_paths))
    out_dirs <- out_dirs[dir.exists(out_dirs)]
    for (d in out_dirs) {
        eptemps <- list.dirs(d, full.names = TRUE, recursive = FALSE)
        eptemps <- eptemps[startsWith(basename(eptemps), "EPTEMP-")]
        if (length(eptemps)) {
            unlink(eptemps, recursive = TRUE, force = TRUE)
        }
    }
    invisible(NULL)
}
# }}}
# epgroup_status {{{
epgroup_status <- function(self, private, include_job_status = TRUE) {
    status <- list(
        run_before = FALSE, # if the model has been run before
        alive = FALSE, # if simulation is still running
        terminated = NA, # if last simulation was terminated
        successful = NA, # if last simulation was successful
        changed_after = NA, # if the seed model has been changed after last simulation
        job_status = data.table() # if no simulation has been run
    )

    proc <- private$m_job

    if (is.null(private$m_job)) {
        if (
            include_job_status &&
                !is.null(private$m_model_store) &&
                private$m_model_store$case_count()
        ) {
            status$job_status <- data.table(
                index = seq_len(private$m_model_store$case_count()),
                status = "idle",
                idf = {
                    paths <- private$m_model_store$case_source_paths()
                    paths[is.na(
                        paths
                    )] <- private$m_model_store$case_model_paths()[is.na(paths)]
                    paths
                }
            )
            if (is.null(private$m_epws_path)) {
                epw <- NA_character_
            } else {
                epw <- vcapply(private$m_epws_path, function(epw) {
                    if (is.null(epw)) NA_character_ else epw
                })
            }
            set(status$job_status, NULL, "epw", epw)
        }

        return(status)
    }

    status$run_before <- TRUE

    if (isTRUE(private$m_log$killed)) {
        status$terminated <- TRUE
    } else {
        status$terminated <- FALSE
    }

    status$changed_after <- !private$m_model_store$cases_valid()

    if (inherits(proc, "r_process")) {
        if (proc$is_alive()) {
            status$alive <- TRUE
        } else {
            status$alive <- FALSE

            proc$wait()
            exit_status <- proc$get_exit_status()
            epgroup_read_bg_streams(private, cleanup = TRUE)

            # retrieve results
            res <- tryCatch(proc$get_result(), error = function(e) {
                # Retain the existing empty CLI result; API failures carry every case input.
                if (!is.null(private$m_log$api_state)) {
                    run__api_failed_state(
                        private$m_log$api_state,
                        e,
                        status$terminated
                    )
                } else {
                    data.table()
                }
            })

            has_jobs <- is.list(res) &&
                !is.data.frame(res) &&
                inherits(res$jobs, "data.table") &&
                nrow(res$jobs) > 0L

            if (!is.null(res)) {
                # update job
                private$m_job <- res

                if (has_jobs) {
                    epgroup_emit_callback_warnings(res)
                }

                # process the raw table
                if (include_job_status) {
                    status$job_status <- if (has_jobs) {
                        post_process_sim_state(res)
                    } else {
                        data.table()
                    }
                }
            }

            # only if all simulation ran successfully
            if (
                !is.na(exit_status) &&
                    exit_status == 0L &&
                    has_jobs &&
                    epgroup_jobs_successful(res$jobs)
            ) {
                status$successful <- TRUE
            } else {
                status$successful <- FALSE
            }

            # Background runs defer manifest-origin trust establishment until
            # collection confirms which executed case models completed with
            # exit_status == 0 (never unlocking failed runs or unexecuted seeds).
            if (
                !isTRUE(status$terminated) &&
                    !is.na(exit_status) &&
                    exit_status == 0L &&
                    has_jobs
            ) {
                epgroup_trust_completed_models(private)
            }
        }
    } else {
        status$alive <- FALSE
        status$successful <- epgroup_jobs_successful(proc$jobs)
        if (include_job_status) {
            status$job_status <- post_process_sim_state(proc)
        }
    }

    status
}
# }}}
# epgroup_collect_prior_job {{{
epgroup_collect_prior_job <- function(self, private) {
    proc <- private$m_job
    if (is.null(proc)) {
        return(NULL)
    }
    if (inherits(proc, "r_process")) {
        if (proc$is_alive()) {
            return(NULL)
        }
        proc$wait()
        epgroup_read_bg_streams(private, cleanup = TRUE)
        res <- tryCatch(proc$get_result(), error = function(e) NULL)
        if (
            is.list(res) &&
                !is.data.frame(res) &&
                inherits(res$jobs, "data.table") &&
                nrow(res$jobs) > 0L
        ) {
            private$m_job <- res
            epgroup_emit_callback_warnings(res)
            return(res)
        }
        return(NULL)
    }
    if (
        is.list(proc) &&
            !is.data.frame(proc) &&
            inherits(proc$jobs, "data.table") &&
            nrow(proc$jobs) > 0L
    ) {
        return(proc)
    }
    NULL
}
# }}}
# epgroup_skipped_output_paths {{{
epgroup_skipped_output_paths <- function(
    models,
    weathers,
    skip_mask,
    prior_results = NULL
) {
    if (!any(skip_mask) || !any(!skip_mask)) {
        return(character())
    }
    dir_keys <- run__path_key(dirname(models))
    active_dirs <- unique(dir_keys[!skip_mask])
    skip_idx <- which(skip_mask)
    shared_skip <- skip_idx[dir_keys[skip_idx] %chin% active_dirs]
    if (!length(shared_skip)) {
        return(character())
    }

    chunks <- vector("list", length(shared_skip))
    for (k in seq_along(shared_skip)) {
        i <- shared_skip[[k]]
        out_dir <- dirname(models[[i]])
        if (!dir.exists(out_dir)) {
            next
        }
        prior <- if (!is.null(prior_results) && length(prior_results) >= i) {
            prior_results[[i]]
        } else {
            NULL
        }
        res <- if (!is.null(prior) && is.list(prior$result)) {
            prior$result
        } else {
            w_i <- if (!is.null(weathers) && length(weathers) >= i) {
                weathers[[i]]
            } else {
                NA_character_
            }
            run__scan_skipped_result(
                model = models[[i]],
                weather = w_i,
                output_dir = out_dir
            )
        }
        if (is.list(res) && is.list(res$file) && length(res$file)) {
            res_dir <- res$output_dir %||% out_dir
            nms <- names(res$file)
            keep_keys <- if (!is.null(nms)) {
                nms[!(nms %chin% RUN__CASE_INPUT_FILE_KEYS)]
            } else {
                character()
            }
            if (length(keep_keys)) {
                vals <- unlist(res$file[keep_keys], use.names = FALSE)
                vals <- as.character(vals)
                vals <- vals[!is.na(vals) & nzchar(vals)]
                if (length(vals)) {
                    full <- run__unresolved_path(file.path(res_dir, vals))
                    ex <- file.exists(full)
                    if (any(ex)) {
                        chunks[[k]] <- full[ex]
                    }
                }
            }
        }
    }
    out <- unlist(chunks, use.names = FALSE)
    if (length(out)) unique(out) else character()
}
# }}}
# epgroup_match_prior_results {{{
epgroup_match_prior_results <- function(
    prior_job,
    skip_mask,
    models,
    output_dirs
) {
    n <- length(skip_mask)
    matched <- vector("list", n)
    if (
        !any(skip_mask) ||
            is.null(prior_job) ||
            !is.list(prior_job) ||
            !inherits(prior_job$jobs, "data.table") ||
            !nrow(prior_job$jobs)
    ) {
        return(matched)
    }

    pjobs <- prior_job$jobs
    has_ep_col <- "energyplus_exe" %in% names(pjobs)

    for (i in which(skip_mask)) {
        p_row <- collapse::fmatch(i, pjobs$index)
        if (is.na(p_row)) {
            next
        }
        if (!(pjobs$status[[p_row]] %chin% c("completed", "skipped"))) {
            next
        }
        res <- pjobs$result[[p_row]]
        if (is.null(res) || !is.list(res)) {
            next
        }
        p_dir <- res$output_dir %||% pjobs$output_dir[[p_row]]
        p_mod <- pjobs$model[[p_row]]
        if (
            is.null(p_dir) ||
                is.na(p_dir[[1L]]) ||
                is.null(p_mod) ||
                is.na(p_mod[[1L]])
        ) {
            next
        }
        if (
            !identical(
                run__path_key(p_dir[[1L]]),
                run__path_key(output_dirs[[i]])
            ) ||
                !identical(
                    run__path_key(p_mod[[1L]]),
                    run__path_key(models[[i]])
                )
        ) {
            next
        }

        matched[[i]] <- list(
            result = res,
            start_time = pjobs$start_time[[p_row]],
            end_time = pjobs$end_time[[p_row]],
            energyplus_exe = if (has_ep_col) {
                pjobs$energyplus_exe[[p_row]]
            } else {
                NA_character_
            }
        )
    }

    matched
}
# }}}
# epgroup_emit_callback_warnings {{{
epgroup_emit_callback_warnings <- function(res) {
    if (
        !is.list(res) ||
            is.data.frame(res) ||
            !inherits(res$jobs, "data.table") ||
            !"callback_error" %in% names(res$jobs)
    ) {
        return(invisible(NULL))
    }
    jobs <- res$jobs
    err_idx <- collapse::whichNA(jobs$callback_error, invert = TRUE)
    if (!length(err_idx)) {
        return(invisible(NULL))
    }
    has_name <- "case_name" %in% names(jobs)
    for (i in err_idx) {
        nm <- if (
            has_name &&
                !is.na(jobs$case_name[[i]]) &&
                nzchar(jobs$case_name[[i]])
        ) {
            jobs$case_name[[i]]
        } else {
            tools::file_path_sans_ext(basename(jobs$model[[i]]))
        }
        run__warn_on_finish_error(
            jobs$index[[i]],
            nm,
            jobs$callback_error[[i]]
        )
    }
    invisible(NULL)
}
# }}}
# epgroup_read_bg_streams {{{
epgroup_read_bg_streams <- function(private, cleanup = FALSE) {
    out_f <- private$m_log$bg_stdout_file
    err_f <- private$m_log$bg_stderr_file
    if (!is.null(out_f) && file.exists(out_f)) {
        private$m_log$stdout <- suppressWarnings(readLines(out_f, warn = FALSE))
    }
    if (!is.null(err_f) && file.exists(err_f)) {
        private$m_log$stderr <- suppressWarnings(readLines(err_f, warn = FALSE))
    }
    if (isTRUE(cleanup)) {
        epgroup_cleanup_bg_streams(private)
    }
    invisible(NULL)
}

epgroup_cleanup_bg_streams <- function(private) {
    files <- c(private$m_log$bg_stdout_file, private$m_log$bg_stderr_file)
    if (length(files)) {
        files <- files[!is.na(files) & nzchar(files)]
        files <- files[file.exists(files)]
        if (length(files)) {
            unlink(files, expand = FALSE)
        }
    }
    private$m_log$bg_stdout_file <- NULL
    private$m_log$bg_stderr_file <- NULL
    invisible(NULL)
}
# }}}
# epgroup_jobs_successful {{{
epgroup_jobs_successful <- function(jobs) {
    if (!inherits(jobs, "data.table") || !nrow(jobs)) {
        return(FALSE)
    }
    ok <- jobs$status == "skipped" |
        (!is.na(jobs$exit_status) & jobs$exit_status == 0L)
    if (!all(ok)) {
        return(FALSE)
    }
    if (
        "callback_error" %in%
            names(jobs) &&
            !collapse::allNA(jobs$callback_error)
    ) {
        return(FALSE)
    }
    TRUE
}
# }}}
# epgroup_output_dir {{{
epgroup_output_dir <- function(self, private, which = NULL) {
    epgroup_resolve_outputs(
        self,
        private,
        which,
        keep_unsucess = TRUE
    )$jobs$output_dir
}
# }}}
# epgroup_list_files {{{
epgroup_list_files <- function(
    self,
    private,
    which = NULL,
    simplify = FALSE,
    full = FALSE
) {
    assert_flag(simplify)
    assert_flag(full)

    out <- epgroup_resolve_outputs(self, private, which, keep_unsucess = TRUE)
    jobs <- out$jobs
    res_files <- lapply(jobs$result, `[[`, "file")
    out_dirs <- jobs$output_dir

    if (simplify) {
        files <- lapply(res_files, function(f) {
            v <- unlist(f, recursive = FALSE, use.names = FALSE)
            if (!length(v)) {
                return(character(0L))
            }
            v[collapse::whichNA(v, invert = TRUE)]
        })

        if (full) {
            lens <- lengths(files)
            if (sum(lens)) {
                all_paths <- normalizePath(
                    file.path(
                        rep.int(out_dirs, lens),
                        unlist(files, recursive = FALSE, use.names = FALSE)
                    ),
                    mustWork = FALSE
                )
                ends <- cumsum(lens)
                starts <- ends - lens + 1L
                for (i in collapse::whichv(lens > 0L, TRUE)) {
                    files[[i]] <- all_paths[starts[[i]]:ends[[i]]]
                }
            }
        }

        return(files)
    }

    job_idx <- jobs$index
    if (length(job_idx) > 1L && collapse::any_duplicated(job_idx)) {
        keep_u <- collapse::whichv(collapse::fduplicated(job_idx), FALSE)
        job_idx <- job_idx[keep_u]
        res_files <- res_files[keep_u]
        out_dirs <- out_dirs[keep_u]
    }

    n_per <- lengths(res_files)
    if (!sum(n_per)) {
        return(data.table(index = integer(), type = character(), file = list()))
    }

    index_col <- rep.int(job_idx, n_per)
    type_col <- unlist(
        lapply(res_files, names),
        recursive = FALSE,
        use.names = FALSE
    )
    file_col <- unlist(res_files, recursive = FALSE, use.names = FALSE)

    if (full) {
        dir_col <- rep.int(out_dirs, n_per)
        elem_lens <- lengths(file_col)
        if (sum(elem_lens)) {
            flat_f <- unlist(file_col, recursive = FALSE, use.names = FALSE)
            non_na <- collapse::whichNA(flat_f, invert = TRUE)
            if (length(non_na)) {
                flat_dir <- rep.int(dir_col, elem_lens)
                flat_f[non_na] <- run__unresolved_path(
                    file.path(flat_dir[non_na], flat_f[non_na])
                )
                flat_slot <- rep.int(seq_along(file_col), elem_lens)
                hit_slots <- collapse::funique(flat_slot[non_na])
                is_single <- elem_lens[hit_slots] == 1L
                single_slots <- hit_slots[is_single]
                ends <- cumsum(elem_lens)
                if (length(single_slots)) {
                    file_col[single_slots] <- as.list(flat_f[ends[
                        single_slots
                    ]])
                }
                multi_slots <- hit_slots[!is_single]
                if (length(multi_slots)) {
                    starts <- ends - elem_lens + 1L
                    for (s in multi_slots) {
                        file_col[[s]] <- flat_f[starts[[s]]:ends[[s]]]
                    }
                }
            }
        }
    }

    data.table(index = index_col, type = type_col, file = file_col)
}
# }}}
# epgroup_locate_output {{{
epgroup_locate_output <- function(
    self,
    private,
    which = NULL,
    suffix = ".err",
    strict = TRUE,
    keep_unsucess = FALSE
) {
    epgroup_resolve_outputs(
        self,
        private,
        which,
        suffix = suffix,
        strict = strict,
        keep_unsucess = keep_unsucess
    )$paths
}
# }}}
# epgroup_output_errors {{{
epgroup_output_errors <- function(self, private, which, info = FALSE) {
    assert_flag(info)
    # continue to parse err file for jobs having non-zero exits (#24)
    out <- epgroup_resolve_outputs(
        self,
        private,
        which,
        suffix = ".err",
        keep_unsucess = TRUE
    )

    err <- lapply(out$paths, parse_err_file, info = info)

    setattr(err, "names", out$case)
}
# }}}
# epgroup_list_table {{{
epgroup_list_table <- function(self, private, which = NULL) {
    out <- epgroup_resolve_outputs(self, private, which, suffix = ".sql")
    lists <- sql_batch_list_table(out$paths)
    setattr(lists, "names", out$case)[]
}
# }}}
# epgroup_read_table {{{
epgroup_read_table <- function(self, private, which = NULL, table) {
    out <- epgroup_resolve_outputs(self, private, which, suffix = ".sql")
    tables <- sql_batch_read_table(out$paths, table)
    epgroup_bind_case_tables(tables, out$index, out$case)[]
}
# }}}
# epgroup_read_rdd {{{
epgroup_read_rdd <- function(self, private, which = NULL) {
    out <- epgroup_resolve_outputs(self, private, which, suffix = ".rdd")
    rdds <- read_rdd_batch(out$paths, mdd = FALSE, copy = FALSE)
    epgroup_bind_case_tables(rdds, out$index, out$case)[]
}
# }}}
# epgroup_read_mdd {{{
epgroup_read_mdd <- function(self, private, which = NULL) {
    out <- epgroup_resolve_outputs(self, private, which, suffix = ".mdd")
    mdds <- read_mdd_batch(out$paths, copy = FALSE)
    epgroup_bind_case_tables(mdds, out$index, out$case)[]
}
# }}}
# epgroup_report_data_dict {{{
epgroup_report_data_dict <- function(self, private, which) {
    out <- epgroup_resolve_outputs(self, private, which, suffix = ".sql")
    dicts <- sql_batch_report_data_dict(out$paths)
    epgroup_bind_case_tables(dicts, out$index, out$case)[]
}
# }}}
# epgroup_report_data {{{
epgroup_report_data <- function(
    self,
    private,
    which = NULL,
    key_value = NULL,
    name = NULL,
    year = NULL,
    tz = "GMT",
    all = FALSE,
    wide = FALSE,
    period = NULL,
    month = NULL,
    day = NULL,
    hour = NULL,
    minute = NULL,
    interval = NULL,
    simulation_days = NULL,
    day_type = NULL,
    environment_name = NULL
) {
    out <- epgroup_resolve_outputs(self, private, which, suffix = ".sql")
    sql_batch_report_data(
        sqls = out$paths,
        index = out$index,
        case = out$case,
        key_value = key_value,
        name = name,
        year = year,
        tz = tz,
        all = all,
        wide = wide,
        period = period,
        month = month,
        day = day,
        hour = hour,
        minute = minute,
        interval = interval,
        simulation_days = simulation_days,
        day_type = day_type,
        environment_name = environment_name
    )
}
# }}}
# epgroup_tabular_data {{{
epgroup_tabular_data <- function(
    self,
    private,
    which = NULL,
    report_name = NULL,
    report_for = NULL,
    table_name = NULL,
    column_name = NULL,
    row_name = NULL,
    wide = FALSE,
    string_value = !wide
) {
    out <- epgroup_resolve_outputs(self, private, which, suffix = ".sql")
    sql_batch_tabular_data(
        sqls = out$paths,
        index = out$index,
        case = out$case,
        report_name = report_name,
        report_for = report_for,
        table_name = table_name,
        column_name = column_name,
        row_name = row_name,
        wide = wide,
        string_value = string_value
    )
}
# }}}
# epgroup_print {{{
epgroup_print <- function(self, private) {
    cli::cat_rule("EnergPlus Group Simulation Job", col = "green")
    cli::cat_line(paste0(
        "Grouped Jobs [",
        private$m_model_store$case_count(),
        "]: "
    ))

    epgroup_print_status(self, private)
}
# }}}

# helper
# get_epgroup_input {{{
get_epgroup_input <- function(idfs, epws, sql = TRUE, dict = TRUE) {
    # check idf {{{
    store <- JobModelStore$new()
    if (is_idf(idfs)) {
        idfs <- list(idfs)
    } else {
        idfs <- as.list(idfs)
    }

    init_idf <- function(idf) {
        tryCatch(
            store$add_input_model(idf, role = "input", sql = sql, dict = dict),
            eplusr_error_idf_not_local = function(e) e,
            eplusr_error_idf_path_not_exist = function(e) e,
            eplusr_error_idf_not_saved = function(e) e
        )
    }
    model_ids <- lapply(idfs, init_idf)

    err <- c(
        "eplusr_error_idf_not_local",
        "eplusr_error_idf_path_not_exist",
        "eplusr_error_idf_not_saved"
    )
    if (any(invld <- vlapply(model_ids, inherits, err))) {
        abort(paste0(
            "Invalid IDF input found:\n",
            paste0(
                lpad(paste0("  #", which(invld))),
                ": ",
                vcapply(model_ids[invld], conditionMessage),
                collapse = "\n"
            )
        ))
    }

    model_ids <- as.integer(unlist(model_ids, use.names = FALSE))
    case_names <- names(idfs)
    if (!checkmate::test_names(case_names)) {
        case_names <- NULL
    }
    # }}}

    # check epw paths {{{
    get_epw <- function(epw) {
        if (is.null(epw)) NA_character_ else get_init_epw(epw)
    }

    epws <- lapply(epws, function(x) {
        tryCatch(
            get_epw(x),
            eplusr_error_epw_not_local = function(e) e,
            eplusr_error_epw_path_not_exist = function(e) e,
            eplusr_error_epw_not_saved = function(e) e
        )
    })

    err <- c(
        "eplusr_error_epw_not_local",
        "eplusr_error_epw_path_not_exist",
        "eplusr_error_epw_not_saved"
    )
    if (any(invld <- vlapply(epws, inherits, err))) {
        abort(paste0(
            "Invalid EPW input found:\n",
            paste0(
                lpad(paste0("  #", which(invld))),
                ": ",
                vcapply(epws[invld], conditionMessage),
                collapse = "\n"
            )
        ))
    }

    if (!length(epws)) {
        epws <- NULL
    }
    # }}}

    # check length
    if (!is.null(epws)) {
        epws <- vcapply(epws, `%||%`, NA_character_)
        if (length(epws) == 1L) {
            epws <- replicate(length(idfs), epws)
        }
        if (length(idfs) == 1L) {
            model_ids <- rep(model_ids, length(epws))
            case_names <- NULL
        }
        assert_same_len(model_ids, epws)
    }

    store$set_cases(model_ids, case_names)

    list(store = store, epws = epws)
}
# }}}
# epgroup_retrieve_data {{{
epgroup_retrieve_data <- function(self, private, status) {
    if (!status$run_before) {
        return(invisible())
    }

    if (status$alive) {
        if (
            !is.null(private$m_log$bg_stdout_file) ||
                !is.null(private$m_log$bg_stderr_file)
        ) {
            epgroup_read_bg_streams(private, cleanup = FALSE)
        } else if (inherits(private$m_job, "r_process")) {
            if (isTRUE(private$m_job$has_output_connection())) {
                private$m_log$stdout <- c(
                    private$m_log$stdout,
                    private$m_job$read_output_lines(10000)
                )
            }
            if (isTRUE(private$m_job$has_error_connection())) {
                private$m_log$stderr <- c(
                    private$m_log$stderr,
                    private$m_job$read_error_lines(10000)
                )
            }
        }
    } else {
        if (inherits(private$m_job, "r_process") && !status$terminated) {
            if (
                !is.null(private$m_log$bg_stdout_file) ||
                    !is.null(private$m_log$bg_stderr_file)
            ) {
                epgroup_read_bg_streams(private, cleanup = TRUE)
            } else {
                if (isTRUE(private$m_job$has_output_connection())) {
                    private$m_log$stdout <- c(
                        private$m_log$stdout,
                        private$m_job$read_all_output_lines()
                    )
                }
                if (isTRUE(private$m_job$has_error_connection())) {
                    private$m_log$stderr <- c(
                        private$m_log$stderr,
                        private$m_job$read_all_error_lines()
                    )
                }
            }
        }
        if (status$successful) {
            if (inherits(private$m_job, "r_process")) {
                private$m_job <- tryCatch(
                    private$m_job$get_result(),
                    error = function(e) {
                        stop(
                            "Failed to retrieve output of parametric job. ",
                            e,
                            "\n",
                            private$m_log$stderr,
                            call. = FALSE
                        )
                    }
                )
                epgroup_emit_callback_warnings(private$m_job)
                # Mirror epgroup_status() when a finished background process is
                # collected directly through output retrieval.
                epgroup_trust_completed_models(private)
            }
            if (is.null(private$m_log$end_time)) {
                jobs_dt <- if (
                    is.list(private$m_job) && !is.data.frame(private$m_job)
                ) {
                    private$m_job$jobs
                } else {
                    private$m_job
                }
                if (
                    inherits(jobs_dt, "data.table") &&
                        has_names(jobs_dt, "end_time")
                ) {
                    # Exclude reused historical timestamps from skipped cases so
                    # background continuations never report a negative duration.
                    is_active <- if (has_names(jobs_dt, "status")) {
                        jobs_dt$status != "skipped"
                    } else {
                        rep.int(TRUE, nrow(jobs_dt))
                    }
                    end_times <- jobs_dt$end_time[
                        is_active & !is.na(jobs_dt$end_time)
                    ]
                    if (length(end_times)) {
                        max_end <- max(end_times)
                        if (
                            is.null(private$m_log$start_time) ||
                                max_end >= private$m_log$start_time
                        ) {
                            private$m_log$end_time <- max_end
                        }
                    }
                }
            }
        }
    }
}
# }}}
# epgroup_resolve_which {{{
epgroup_resolve_which <- function(self, private, which = NULL) {
    nms <- private$m_model_store$case_names()
    n <- length(nms)

    if (is.null(which)) {
        return(list(index = seq_len(n), case = nms))
    }

    if (is.character(which)) {
        valid <- collapse::fmatch(
            stri_trans_tolower(which),
            stri_trans_tolower(nms)
        )
        if (anyNA(valid)) {
            stop(
                "Invalid job name found: ",
                collapse_chr(which[is.na(valid)]),
                ".",
                call. = FALSE
            )
        }
        idx <- valid
    } else if (
        checkmate::test_integerish(which, lower = 1L, any.missing = FALSE)
    ) {
        idx <- as.integer(which)
        valid <- idx <= n
        if (any(!valid)) {
            stop(
                "Invalid job index found for current parametric job: ",
                collapse_chr(which[!valid]),
                ".",
                call. = FALSE
            )
        }
    } else {
        stop(
            "'which' should either be a character or an integer vector.",
            call. = FALSE
        )
    }

    list(index = idx, case = nms[idx])
}
# }}}
# epgroup_resolve_outputs {{{
epgroup_resolve_outputs <- function(
    self,
    private,
    which = NULL,
    suffix = NULL,
    strict = TRUE,
    keep_unsucess = FALSE
) {
    status <- epgroup_status(self, private, include_job_status = FALSE)

    if (!isTRUE(status$run_before)) {
        stop(
            "Parametric job did not run before. Please run it using `$run()` ",
            "before collect output",
            call. = FALSE
        )
    }

    if (isTRUE(status$terminated)) {
        stop(
            "Parametric job was terminated before. Please solve ",
            "the problems and re-run it before collect output.",
            call. = FALSE
        )
    }

    if (isTRUE(status$alive)) {
        stop(
            "Parametric job is still running. Please wait it ",
            "to finish before collecting results.",
            call. = FALSE
        )
    }

    if (isTRUE(status$changed_after)) {
        warning(
            "The seed model has been changed since last run. ",
            "The job output may not be correct.",
            call. = FALSE
        )
    }

    # if success, retrieve data
    epgroup_retrieve_data(self, private, status)

    resolved <- epgroup_resolve_which(self, private, which)
    jobs <- collapse::ss(private$m_job$jobs, resolved$index, check = FALSE)

    # setting `keep_unsucess` to TRUE makes it possible to continue to parse
    # some output files such like .err files. (#24)
    # API jobs with status == "stopped" were stopped intentionally with partial
    # finalized outputs; warn and allow reading them (matching EplusJob).
    failed <- which(!jobs$status %chin% c("completed", "stopped", "skipped"))
    if (length(failed)) {
        incomplete <- collapse::ss(jobs, failed, check = FALSE)
        msg <- incomplete[, get_sim_status_string(
            rpad(toupper(status)),
            index,
            model,
            weather
        )]
        if (keep_unsucess) {
            warn(
                paste0(
                    "Some of jobs failed to complete. ",
                    "Simulation results may not be correct:\n",
                    paste0(msg, collapse = "\n")
                ),
                "job_error"
            )
        } else {
            abort(
                paste0(
                    "Some of jobs failed to complete. ",
                    "Please fix the problems and re-run it before collecting output:\n",
                    paste0(msg, collapse = "\n")
                ),
                "job_error"
            )
        }
    } else {
        stopped <- collapse::whichv(jobs$status, "stopped")
        if (length(stopped)) {
            partial <- collapse::ss(jobs, stopped, check = FALSE)
            msg <- partial[, get_sim_status_string(
                rpad(toupper(status)),
                index,
                model,
                weather
            )]
            warn(
                paste0(
                    "Some of jobs were stopped before completion. ",
                    "Simulation results may be partial:\n",
                    paste0(msg, collapse = "\n")
                ),
                "job_stopped"
            )
        }
    }

    paths <- NULL
    if (!is.null(suffix)) {
        paths <- if (length(jobs$model)) {
            paste0(tools::file_path_sans_ext(jobs$model), suffix)
        } else {
            character(0L)
        }

        if (strict && length(paths)) {
            # Verify both disk existence and the latest run's per-case file
            # inventory so stale files from an earlier run in the same dir are rejected.
            res_list <- jobs$result
            in_inv <- vlapply(seq_along(paths), function(i) {
                res_i <- if (is.null(res_list)) NULL else res_list[[i]]
                run__inventory_has_output(res_i, paths[[i]])
            })
            miss <- collapse::whichv(in_inv & file.exists(paths), FALSE)
            if (length(miss)) {
                msg <- collapse::ss(jobs, miss, check = FALSE)[,
                    get_sim_status_string("MISSING", index, model, weather)
                ]
                stop(
                    "Path does not exist for job:\n",
                    paste0(msg, collapse = "\n"),
                    call. = FALSE
                )
            }
        }
    }

    list(
        index = resolved$index,
        case = resolved$case,
        jobs = jobs,
        paths = paths
    )
}
# }}}
# epgroup_bind_case_tables {{{
epgroup_bind_case_tables <- function(data, index, case, fill = TRUE) {
    if (!length(data)) {
        return(data.table())
    }

    index <- as.integer(index)
    case <- as.character(case)

    res <- rbindlist(unname(data), idcol = ".eplusr_case_id", fill = fill)
    if (!ncol(res)) {
        return(data.table(index = integer(), case = character()))
    }

    cid <- res[[".eplusr_case_id"]]
    set(res, NULL, "index", index[cid])
    set(res, NULL, "case", case[cid])
    set(res, NULL, ".eplusr_case_id", NULL)
    setcolorder(res, c("index", "case"))

    res
}
# }}}

# epgroup_print helpers {{{
epgroup_print_max_cases <- function() 20L

epgroup_more_cases <- function(
    n,
    max = epgroup_print_max_cases(),
    inspect = "$cases()"
) {
    paste0(
        "... and ",
        n - max,
        " more. Use ",
        inspect,
        " to inspect all cases."
    )
}

epgroup_status_summary <- function(status) {
    status <- tolower(as.character(status))
    status[is.na(status) | !nzchar(status)] <- "unknown"

    order <- unique(c(
        "failed",
        "callback_failed",
        "stopped",
        "completed",
        "skipped",
        "succeeded",
        "running",
        "idle",
        "terminated",
        "cancelled",
        "unknown",
        sort(unique(status))
    ))
    count <- table(factor(status, levels = order))
    count <- count[count > 0L]

    c(
        "Simulation Status Summary:",
        paste0("  * ", names(count), ": ", as.integer(count))
    )
}

epgroup_status_from_line <- function(x) {
    status <- tolower(trimws(sub("\\s*-->.*$", "", x)))
    status[is.na(status) | !nzchar(status)] <- "unknown"
    status
}

epgroup_print_case_lines <- function(
    lines,
    max = epgroup_print_max_cases(),
    more = NULL,
    ...
) {
    lines <- format_truncated_lines(
        cli::ansi_strtrim(lines),
        max = max,
        more = more
    )
    cli::cat_line(paste0(lines, collapse = "\n"), ...)
}
# }}}

# epgroup_print_status {{{
epgroup_print_status <- function(self, private, epw = TRUE) {
    status <- epgroup_status(self, private, include_job_status = FALSE)
    epgroup_retrieve_data(self, private, status)

    n_case <- private$m_model_store$case_count()
    max_print <- epgroup_print_max_cases()
    if (private$m_model_store$case_has_names()) {
        nm_idf <- paste0(private$m_model_store$case_names(), ".idf")
    } else {
        paths <- private$m_model_store$case_source_paths()
        paths[is.na(paths)] <- private$m_model_store$case_model_paths()[is.na(
            paths
        )]
        nm_idf <- basename(paths)
    }
    if (!epw) {
        nm <- cli::ansi_strtrim(paste0(
            "[",
            lpad(seq_len(n_case), 0),
            "]: ",
            surround(nm_idf)
        ))
    } else {
        nm_idf <- cli::ansi_strtrim(paste0(
            "[",
            lpad(seq_len(n_case), 0),
            "]: ",
            paste0("[IDF] ", surround(nm_idf))
        ))

        if (is.null(private$m_epws_path)) {
            nm_epw <- "[EPW] << Not specified >>"
        } else {
            nm_epw <- basename(private$m_epws_path)
            nm_epw[!is.na(nm_epw)] <- surround(nm_epw[!is.na(nm_epw)])
            nm_epw[is.na(nm_epw)] <- "<< Not specified >>"
            nm_epw <- paste0("[EPW] ", nm_epw)
        }

        nm <- paste0(rpad(nm_idf), " + ", nm_epw)
    }

    if (!status$run_before) {
        if (n_case > max_print) {
            cli::cat_line(epgroup_status_summary(rep("idle", n_case)))
        }
        epgroup_print_case_lines(
            nm,
            max = max_print,
            more = epgroup_more_cases(n_case, max_print)
        )
        cli::cat_line(
            "<< Job has not been run before >>",
            col = "white",
            background_col = "blue"
        )
        return(invisible())
    }

    # each job status {{{
    if (status$alive) {
        if (length(private$m_log$stderr)) {
            stderr <- private$m_log$stderr
            # keep the latest status
            job_status <- as.data.table(stri_split_fixed(
                stderr,
                "|",
                n = 2L,
                simplify = TRUE
            ))
            job_status <- unique(job_status, fromLast = TRUE, by = "V1")
            # get index
            set(job_status, NULL, "index", as.integer(job_status$V1))
            # order by index
            setorder(job_status, "index")
            # make sure all models are included
            job_status <- job_status[J(seq_along(nm)), on = "index"]
            # for models that are idle
            job_status[
                J(NA_character_),
                on = "V2",
                V2 := paste0(
                    "IDLE       --> [IDF]",
                    surround(private$m_model_store$case_names()[index])
                )
            ]
            if (n_case > max_print) {
                cli::cat_line(epgroup_status_summary(epgroup_status_from_line(
                    job_status$V2
                )))
            }
            stderr <- paste0(lpad(job_status$index, "0"), "|", job_status$V2)
            safe_width <- getOption("width") - 2L
            stderr_trunc <- vcapply(stderr, function(l) {
                if (nchar(l) > safe_width) {
                    paste0(substr(l, 1, safe_width), "...")
                } else {
                    l
                }
            })
            if (n_case > max_print) {
                stderr_trunc <- format_truncated_lines(
                    stderr_trunc,
                    max_print,
                    epgroup_more_cases(
                        n_case,
                        max_print,
                        "$status()$job_status"
                    )
                )
            }

            cli::cat_boxx(
                stderr_trunc,
                col = "green",
                border_col = "green",
                padding = 0
            )
        }
    } else {
        if (isTRUE(status$terminated)) {
            if (n_case > max_print) {
                cli::cat_line(epgroup_status_summary(rep("terminated", n_case)))
            }
            epgroup_print_case_lines(
                paste0(
                    cli::ansi_strtrim(
                        rpad(nm),
                        width = cli::console_width() - 15L
                    ),
                    " <-- TERMINATED"
                ),
                max = max_print,
                more = epgroup_more_cases(
                    n_case,
                    max_print,
                    "$status()$job_status"
                )
            )
        } else {
            raw_status <- private$m_job$jobs$status
            has_cb_err <- "callback_error" %in% names(private$m_job$jobs)
            cb_failed <- if (has_cb_err) {
                !is.na(private$m_job$jobs$callback_error)
            } else {
                rep.int(FALSE, length(raw_status))
            }
            sim_ok <- !is.na(private$m_job$jobs$exit_status) &
                private$m_job$jobs$exit_status == 0L
            job_status <- data.table::fcase(
                raw_status == "skipped"                        ,
                "skipped"                                      ,
                cb_failed & (raw_status == "stopped" | sim_ok) ,
                "callback_failed"                              ,
                raw_status == "stopped"                        ,
                "stopped"                                      ,
                sim_ok                                         ,
                "completed"                                    ,
                default = "failed"
            )
            labels <- data.table::fcase(
                job_status == "completed"       ,
                " <-- SUCCEEDED"                ,
                job_status == "callback_failed" ,
                " <-- CALLBACK FAILED"          ,
                job_status == "stopped"         ,
                " <-- STOPPED"                  ,
                job_status == "skipped"         ,
                " <-- SKIPPED"                  ,
                default = " <-- FAILED"
            )
            nm <- cli::ansi_strtrim(paste0(rpad(nm), labels))
            if (n_case > max_print) {
                cli::cat_line(epgroup_status_summary(job_status))
                bad_mask <- job_status %chin% c("failed", "callback_failed")
                if (any(bad_mask)) {
                    failed <- nm[bad_mask]
                    epgroup_print_case_lines(
                        failed,
                        max = max_print,
                        more = paste0(
                            "... and ",
                            max(length(failed) - max_print, 0L),
                            " more failed cases. Use $status()$job_status ",
                            "to inspect all cases."
                        )
                    )
                } else {
                    epgroup_print_case_lines(
                        nm,
                        max = max_print,
                        more = epgroup_more_cases(
                            n_case,
                            max_print,
                            "$status()$job_status"
                        )
                    )
                }
            } else {
                cli::cat_line(paste0(nm, collapse = "\n"))
            }
        }
    }
    # }}}

    # print summary status {{{
    if (isTRUE(status$terminated)) {
        cli::cat_line(
            " Job was terminated before.",
            col = "white",
            background_col = "red"
        )
    } else if (status$alive) {
        cli::cat_line(
            " Job started at ",
            surround(private$m_log$start_time),
            " and is still running...",
            col = "black",
            background_col = "green"
        )
    } else if (!isTRUE(status$successful)) {
        cli::cat_line(
            " Job started at ",
            surround(private$m_log$start_time),
            " and ended unsuccessfully...",
            col = "white",
            background_col = "red"
        )
    } else {
        if (!is.null(private$m_log$end_time)) {
            run_time <- format(round(
                difftime(
                    private$m_log$end_time,
                    private$m_log$start_time
                ),
                digits = 2L
            ))
            cli::cat_line(
                " Simulation started at ",
                surround(private$m_log$start_time),
                " and completed successfully after ",
                run_time,
                ".",
                col = "black",
                background_col = "green"
            )
        } else {
            cli::cat_line(
                " Simulation started at ",
                surround(private$m_log$start_time),
                " and completed successfully.",
                col = "black",
                background_col = "green"
            )
        }
    }
    # }}}
}
# }}}

# S3 EplusGroupJob methods {{{
#' @export
str.EplusGroupJob <- function(object, ...) {
    object$print()
}

#' @export
format.EplusGroupJob <- function(x, ...) {
    paste0(utils::capture.output(x$print()), collapse = "\n")
}

#' @export
`==.EplusGroupJob` <- function(e1, e2) {
    if (!inherits(e2, "EplusGroupJob")) {
        return(FALSE)
    }
    identical(get_priv_env(e1)$uuid(), get_priv_env(e2)$uuid())
}

#' @export
`!=.EplusGroupJob` <- function(e1, e2) {
    Negate(`==.EplusGroupJob`)(e1, e2)
}
# }}}

# vim: set fdm=marker:
