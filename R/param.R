#' @importFrom R6 R6Class
#' @importFrom cli cat_boxx cat_line cat_rule
#' @importFrom data.table rbindlist set setattr setcolorder
#' @importFrom tools file_path_sans_ext
NULL

#' Create and Run Parametric Analysis, and Collect Results
#'
#' `ParametricJob` class provides a prototype of conducting parametric analysis
#' of EnergyPlus simulations.
#'
#' Basically, it is a collection of multiple `EplusJob` objects. The seed model
#' and generated models are stored internally as prepared model snapshots and
#' parsed as [Idf] objects only when needed. Also, an object in `Output:SQLite`
#' with `Option Type` value of `SimpleAndTabular` will be automatically created
#' if it does not exists, like [Idf] class does.
#'
#' @docType class
#' @name ParametricJob
#' @author Hongyuan Jia
NULL

#' @export
# ParametricJob {{{
ParametricJob <- R6::R6Class(
    classname = "ParametricJob",
    cloneable = FALSE,
    inherit = EplusGroupJob,
    public = list(
        # INITIALIZE {{{
        #' @description
        #' Create a `ParametricJob` object
        #'
        #' @param idf Path to EnergyPlus IDF file or an `Idf` object.
        #' @param epw Path to EnergyPlus EPW file or an `Epw` object. `epw` can
        #'        also be `NULL` which will force design-day-only simulation
        #'        when `$run()` method is called. Note this needs at least one
        #'        `Sizing:DesignDay` object exists in the [Idf].
        #'
        #' @return A `ParametricJob` object.
        #'
        #' @examples
        #' \dontrun{
        #' if (is_avail_eplus("8.8")) {
        #'      path_idf <- path_eplus_example("8.8", "5Zone_Transformer.idf")
        #'      path_epw <- path_eplus_weather("8.8", "USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw")
        #'
        #'     # create from an IDF and an EPW
        #'     param <- param_job(path_idf, path_epw)
        #'     param <- ParametricJob$new(path_idf, path_epw)
        #'
        #'     # create from an Idf and an Epw object
        #'     param_job(read_idf(path_idf), read_epw(path_epw))
        #' }
        #' }
        #'
        initialize = function(idf, epw) {
            private$m_model_store <- JobModelStore$new()
            private$m_model_store$set_seed(idf)

            private$m_log <- new.env(hash = FALSE, parent = emptyenv())
            private$m_case_state <- ParametricCaseState$new(
                private$m_model_store,
                epws = epw
            )
            private$m_epws_path <- private$m_case_state$epws_path()

            # save uuid
            private$log_new_uuid()
        },
        # }}}

        # PUBLIC FUNCTIONS {{{
        # version {{{
        #' @description
        #' Get the version of seed IDF
        #'
        #' @details
        #' `$version()` returns the version of input seed [Idf] object.
        #'
        #' @return A [base::numeric_version()] object.
        #'
        #' @examples
        #' \dontrun{
        #' param$version()
        #' }
        #'
        version = function() {
            param_version(self, private)
        },
        # }}}

        # seed {{{
        #' @description
        #' Get or replace the seed [Idf] object
        #'
        #' @details
        #' `$seed()` returns the parsed input seed [Idf] object. `$seed(new)`
        #' replaces the seed model. If parametric models have already been
        #' generated, they become stale and cannot be run or saved until
        #' `$param()` or `$apply_measure()` is called again.
        #'
        #' @param new A path to an EnergyPlus IDF file or an [Idf] object used
        #'   to replace the current seed. If missing, the current seed is
        #'   returned.
        #'
        #' @examples
        #' \dontrun{
        #' param$seed()
        #' }
        #'
        seed = function(new) {
            param_seed(self, private, new)
        },
        # }}}

        # weather {{{
        #' @description
        #' Get the [Epw] object
        #'
        #' @details
        #' `$weather()` returns the input [Epw] object. If no [Epw] is provided
        #' when creating the `ParametricJob` object, `NULL` is returned.
        #'
        #' @examples
        #' \dontrun{
        #' param$weather()
        #' }
        #'
        weather = function() {
            param_weather(self, private)
        },
        # }}}

        # weathers {{{
        #' @description
        #' Get, set, or rename weather cases
        #'
        #' @details
        #' `$weathers()` returns the current weather case table. `$weathers(epws)`
        #' replaces the weather cases and rebuilds the actual run cases used by
        #' `$run()`, `$save()` and `$cases(type = "run")`. Calling
        #' `$weathers(names = ...)` without `epws` renames the existing weather
        #' cases in place and rebuilds run-case names. Existing generated
        #' parametric models are kept.
        #'
        #' @param epws A path, a character vector of paths, an [Epw] object, or a
        #'   list of paths and [Epw] objects. `NULL` or `NA` entries indicate
        #'   design-day-only weather cases. If missing and `names` is `NULL`,
        #'   the current weather case table is returned. If missing and `names`
        #'   is supplied, the existing weather cases are renamed in place.
        #' @param names Optional weather case names. When replacing `epws`, if
        #'   `NULL`, names are taken from `epws`, file names, or `"design_day"`.
        #'   When renaming existing weather cases without `epws`, a single
        #'   string is used as a prefix (`<prefix>_X`) when multiple weather
        #'   cases exist.
        #'
        #' @return If `epws` is missing and `names` is `NULL`, a
        #'   [data.table::data.table()]. Otherwise, the modified
        #'   `ParametricJob` object invisibly.
        #'
        #' @examples
        #' \dontrun{
        #' param$weathers()
        #' param$weathers(c(sf = "USA_CA_San.Francisco.epw", golden = "USA_CO_Golden.epw"))
        #' param$weathers(names = c("san_francisco", "golden_co"))
        #' }
        #'
        weathers = function(epws, names = NULL) {
            param_weathers(self, private, epws, names)
        },
        # }}}

        # param {{{
        #' @description
        #' Set parameters for parametric simulations
        #'
        #' @details
        #' `$param()` takes parameter definitions in list format, which is
        #' similar to [Idf$set()][Idf] except that each field is not assigned
        #' with a single value, but a vector of any length, indicating the
        #' levels of each parameter.
        #'
        #' Similar like the way of modifying object field values in
        #' [Idf$set()][Idf], there are 3 different ways of defining a parameter
        #' in epluspar:
        #'
        #' * `object = list(field = c(value1, value2, ...))`: Where `object` is
        #'   a valid object ID or name. Note object ID should be denoted with
        #'   two periods `..`, e.g. `..10` indicates the object with ID `10`, It
        #'   will set that specific field in that object as one parameter.
        #' * `.(object, object) := list(field = c(value1, value2, ...))`:
        #'   Similar like above, but note the use of `.()` in the left hand
        #'   side.  You can put multiple object ID or names in `.()`. It will
        #'   set the field of all specified objects as one parameter.
        #' * `class := list(field = c(value1, value2, ...))`: Note the use of
        #'   `:=` instead of `=`. The main difference is that, unlike `=`, the
        #'   left hand side of `:=` should be a valid class name in current
        #'   [Idf]. It will set that field of all objects in specified
        #'   class as one parameter.
        #'
        #' For example, the code block below defines 3 parameters:
        #'
        #' * Field `Fan Total Efficiency` in object named `Supply Fan 1` in class
        #'   `Fan:VariableVolume` class, with 10 levels being 0.1 to 1.0 with a
        #'   0.1 step.
        #' * Field `Thickness` in all objects in class `Material`, with 10
        #'   levels being 0.01 to 0.1 m with a 0.1 m step.
        #' * Field `Conductivity` in all objects in class `Material`, with 10
        #'  levels being 0.1 to 1.0 W/m-K with a 0.1 W/m-K step.
        #'
        #' ```
        #' param$param(
        #'     `Supply Fan 1` = list(Fan_Total_Efficiency = seq(0.1, 1.0, 0.1)),
        #'     Material := list(
        #'         Thickness = seq(0.01, 0.1, 0.1),
        #'         Conductivity = seq(0.1, 1.0, 0.1)
        #'     )
        #' )
        #' ```
        #'
        #' @param ... Lists of parameter definitions. Please see above on the
        #'        syntax.
        #'
        #' @param .names A character vector of **parameter** names (column names
        #'        in `$cases()`). Its length must match the number of parameters
        #'        defined in `...`, not the number of model cases. If `NULL`,
        #'        parameters are named `param_X`, where `X` is the parameter
        #'        index. Default: `NULL`.
        #'
        #' @param .case_names A character vector of **parametric model case**
        #'        names (row names in `$cases()` and `names($models())`). If a
        #'        single string and more than one case is created, it is used as
        #'        a prefix and cases are named `<prefix>_X`, where `X` is the
        #'        zero-padded case index. If `NULL`, cases are named `case_X`.
        #'        Default: `NULL`.
        #'
        #' @param .cross If `TRUE`, all combinations of parameter values will be
        #'        used to create models. If `FALSE`, each parameter should have
        #'        the same length of values. Default: `FALSE`.
        #'
        #' @return The modified `ParametricJob` object invisibly.
        #'
        #' @examples
        #' \dontrun{
        #'
        #' param$param(
        #'     Material := .(
        #'         Thickness = seq(0.1, 1, length.out = 3),
        #'         Conductivity = seq(0.1, 0.6, length.out = 3)
        #'     ),
        #'    "Supply Fan 1" = .(fan_total_efficiency = c(0.1, 0.5, 0.8))
        #' )
        #'
        #' # specify parameter names and model case names
        #' param$param(
        #'     Material := .(
        #'         Thickness = seq(0.1, 1, length.out = 3),
        #'         Conductivity = seq(0.1, 0.6, length.out = 3)
        #'      ),
        #'     "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8)),
        #'     .names = c("thickness", "conduct", "fan_eff"),
        #'     .case_names = c("low", "mid", "high")
        #' )
        #'
        #' # each parameter should have the same length of values
        #' try(
        #' param$param(
        #'     Material := list(Thickness = c(0.1, 0.2)),
        #'     "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8))
        #' )
        #' )
        #'
        #' # use all combinations of parameters
        #' param$param(
        #'     Material := list(
        #'         Thickness = seq(0.1, 1, length.out = 3),
        #'         Conductivity = seq(0.1, 0.6, length.out = 3)
        #'     ),
        #'     "Supply Fan 1" = list(fan_total_efficiency = c(0.1, 0.5, 0.8)),
        #'     .cross = TRUE
        #' )
        #' }
        #'
        param = function(
            ...,
            .names = NULL,
            .case_names = NULL,
            .cross = FALSE
        ) {
            param_param(
                self,
                private,
                ...,
                .names = .names,
                .case_names = .case_names,
                .cross = .cross
            )
        },
        # }}}

        # apply_measure {{{
        #' @description
        #' Create parametric models
        #'
        #' @details
        #' `$apply_measure()` allows to apply a measure to an [Idf] and creates
        #' parametric models for analysis. Basically, a measure is just a
        #' function that takes an [Idf] object and other argument input, argument
        #' returns a modified [Idf] object as output. Use `...` to supply
        #' different arguments, **except for the first `Idf` argument**, to that
        #' measure. Under the hook, [base::mapply()] is used to create multiple
        #' [Idf]s according to the input values.
        #'
        #' @param measure A function that takes an `Idf` and other arguments as
        #'        input and returns an [Idf] object as output.
        #' @param ... Arguments **except first `Idf` argument** that are passed
        #'        to that `measure`.
        #' @param .names A character vector of the names of parametric `Idf`s.
        #'        If `NULL`, the new `Idf`s will be named in format
        #'        `measure_name + number`.
        #'
        #' @return The modified `ParametricJob` object itself, invisibly.
        #' @examples
        #' \dontrun{
        #' # create a measure to change the orientation of the building
        #' rotate_building <- function(idf, degree = 0L) {
        #'     if (!idf$is_valid_class("Building")) {
        #'        stop("Input model does not have a Building object")
        #'     }
        #'
        #'     if (degree > 360 || degree < -360 ) {
        #'         stop("Input degree should in range [-360, 360]")
        #'     }
        #'
        #'     cur <- idf$Building$North_Axis
        #'
        #'     new <- cur + degree
        #'
        #'     if (new > 360) {
        #'         new <- new %% 360
        #'         warning("Calculated new north axis is greater than 360. ",
        #'             "Final north axis will be ", new
        #'         )
        #'     } else if (new < -360) {
        #'         new <- new %% -360
        #'         warning("Calculated new north axis is smaller than -360. ",
        #'             "Final north axis will be ", new
        #'         )
        #'     }
        #'
        #'     idf$Building$North_Axis <- new
        #'
        #'     idf
        #' }
        #'
        #' # apply measure
        #' # this will create 12 models
        #' param$apply_measure(rotate_building, degree = seq(30, 360, 30))
        #'
        #' # apply measure with new names specified
        #' param$apply_measure(rotate_building, degree = seq(30, 360, 30),
        #'     .names = paste0("rotate_", seq(30, 360, 30))
        #' )
        #' }
        #'
        apply_measure = function(measure, ..., .names = NULL) {
            param_apply_measure(self, private, measure, ..., .names = .names)
        },
        # }}}

        # models {{{
        #' @description
        #' Get or rename created parametric [Idf] objects
        #'
        #' @details
        #' `$models()` returns a named list of parametric [Idf] models generated
        #' using `$param()` or `$apply_measure()`. If no parametric models have
        #' been created, `NULL` is returned. Returned [Idf] objects are detached
        #' copies of the internally stored prepared snapshots. Modifying them
        #' will not change the models that are used for `$run()` or `$save()`.
        #'
        #' When `names` is supplied, `$models(names = ...)` renames the
        #' parametric model cases in place without loading any prepared [Idf]
        #' snapshots from disk, clears prior run state, rebuilds run-case names,
        #' and returns `self` invisibly (mirroring `$weathers(names = ...)` and
        #' `$seed(new = ...)`).
        #'
        #' @param names A character vector of new names for parametric models.
        #'        If a single string and more than one model exists, it is used
        #'        as a prefix and models are named `names_X`, where `X` is the
        #'        zero-padded model index. If `NULL`, existing parametric models
        #'        are loaded and returned. Default: `NULL`.
        #'
        #' @return If `names` is `NULL`, a named list of [Idf] objects (or
        #'   `NULL` if no models exist). Otherwise, the modified
        #'   `ParametricJob` object invisibly.
        #'
        #' @examples
        #' \dontrun{
        #' param$models()
        #' param$models(names = c("low", "mid", "high"))
        #' }
        #'
        models = function(names = NULL) {
            param_models(self, private, names)
        },
        # }}}

        # cases {{{
        #' @description
        #' Get a summary of parametric or run cases
        #'
        #' @details
        #' `$cases()` returns a [data.table][data.table::data.table()] giving a
        #' summary of parametric models and parameter values. With
        #' `type = "run"`, it returns the actual simulation case table created
        #' from parametric model cases and weather cases.
        #'
        #' The model case `data.table` has the following columns:
        #'
        #' * `index`: Integer type. The indices of parameter models
        #' * `case`: Character type. The names of parameter models
        #' * Parameters: Type depends on the parameter values. Each parameter
        #'   stands in a separate column. For parametric models created using
        #'   `ParametricJob$param()`, the column names will be the same as what
        #'   you specified in `.names`. For the case of
        #'   `ParametricJob$apply_measure()`, this will be the argument names of
        #'   the measure functions.
        #'
        #' The run case `data.table` has the following columns:
        #'
        #' * `index`: Integer type. The indices of actual simulations
        #' * `case`: Character type. The names of actual simulations
        #' * `model_index`: Integer type. The indices of parameter models
        #' * `model_case`: Character type. The names of parameter models
        #' * `weather_index`: Integer type. The indices of weather cases
        #' * `weather_case`: Character type. The names of weather cases
        #' * `epw`: Character type. The paths of weather files. `NA` means
        #'   design-day-only simulation.
        #'
        #' @param type `"model"` returns parameter model cases and preserves the
        #'   historical `$cases()` behavior. `"run"` returns the actual simulation
        #'   cases. Default: `"model"`.
        #'
        #' @return If no corresponding cases exist, `NULL` is returned.
        #'   Otherwise, a [data.table][data.table::data.table()].
        #'
        #' @examples
        #' \dontrun{
        #' param$cases()
        #' }
        #'
        cases = function(type = c("model", "run")) {
            param_cases(self, private, type)
        },
        # }}}

        # save {{{
        #' @description
        #' Save parametric models
        #'
        #' @details
        #' `$save()` saves all parametric models in specified folder. An error
        #' will be issued if no measure has been applied.
        #'
        #' @param dir The parent output directory for models to be saved. If
        #'        `NULL`, the directory of the seed model will be used. Default:
        #'        `NULL`.
        #' @param separate If `TRUE`, all models are saved in a separate folder
        #'        with each model's name under specified directory. If `FALSE`,
        #'        all models are saved in the specified directory. Default:
        #'        `TRUE`.
        #' @param copy_external Only applicable when `separate` is `TRUE`. If
        #'        `TRUE`, the external files that every `Idf` object depends on
        #'        will also be copied into the saving directory. The values of
        #'        file paths in the Idf will be changed automatically.
        #         This ensures that the output directory will have all files
        #         needed for the model to run. Default: `FALSE`.
        #'
        #' @return A [data.table::data.table()] with two columns:
        #'
        #' * model: The path of saved parametric model files.
        #' * weather: The path of saved weather files.
        #'
        #' @examples
        #' \dontrun{
        #' # save all parametric models with each model in a separate folder
        #' param$save(tempdir())
        #'
        #' # save all parametric models with all models in the same folder
        #' param$save(tempdir(), separate = FALSE)
        #' }
        #'
        save = function(dir = NULL, separate = TRUE, copy_external = FALSE) {
            param_save(self, private, dir, separate, copy_external)
        },
        # }}}

        # run {{{
        #' @description
        #' Run parametric simulations
        #'
        #' @details
        #' `$run()` runs all parametric simulations in parallel. The number of
        #' parallel EnergyPlus process can be controlled by
        #' `eplusr_option("num_parallel")`. If `wait` is FALSE, then the job
        #' will be run in the background. You can get updated job status by just
        #' printing the `ParametricJob` object.
        #'
        #' @param dir The parent output directory for specified simulations.
        #'        Outputs of each simulation are placed in a separate folder
        #'        under the parent directory. If `NULL`, the directory of the
        #'        seed model will be used. Default: `NULL`.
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
        #'        changed automatically. Currently, only `Schedule:File` class
        #'        is supported.  This ensures that the output directory will
        #'        have all files needed for the model to run. Default is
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
        #' @return The `ParametricJob` object itself, invisibly.
        #'
        #' @examples
        #' \dontrun{
        #' # run parametric simulations
        #' param$run(wait = TRUE, echo = FALSE)
        #'
        #' # run in background
        #' param$run(wait = FALSE)
        #' # get detailed job status by printing
        #' print(param)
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
            param_run(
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

        # print {{{
        #' @description
        #' Print `ParametricJob` object
        #'
        #' @details
        #' `$print()` shows the core information of this `ParametricJob`,
        #' including the path of IDFs and EPWs and also the simulation job
        #' status.
        #'
        #' `$print()` is quite useful to get the simulation status, especially
        #' when `wait` is `FALSE` in `$run()`. The job status will be updated
        #' and printed whenever `$print()` is called.
        #'
        #' @return The `ParametricJob` object itself, invisibly.
        #'
        #' @examples
        #' \dontrun{
        #' param$print()
        #'
        #' Sys.sleep(10)
        #' param$print()
        #' }
        #'
        print = function() {
            param_print(self, private)
        }
        # }}}
        # }}}
    ),

    private = list(
        # PRIVATE FIELDS {{{
        m_case_state = NULL
        # }}}
    )
)
# }}}

#' Create An EnergyPlus Parametric Simulation Job
#'
#' `param_job()` takes an IDF and EPW as input and returns a `ParametricJob`.
#' For details on `ParametricJob`, please see [ParametricJob] class.
#'
#' @param idf A path to EnergyPlus IDF or IMF file or an `Idf` object.
#' @param epw A path to EnergyPlus EPW file or an `Epw` object. `epw` can also
#'        be `NULL` which will force design-day-only simulation when
#'        [`$run()`][ParametricJob] method is called. Note this needs at least
#'        one `Sizing:DesignDay` object exists in the [Idf].
#' @return A `ParametricJob` object.
#' @seealso [eplus_job()] for creating an EnergyPlus single simulation job.
#' @name ParametricJob
#' @export
# param_job {{{
param_job <- function(idf, epw) {
    ParametricJob$new(idf, epw)
}
# }}}

# param_version {{{
param_version <- function(self, private) {
    private$m_model_store$model_version(private$m_model_store$seed_model_id())
}
# }}}
# param_seed {{{
param_seed <- function(self, private, new) {
    if (missing(new)) {
        return(private$m_model_store$load_seed())
    }

    param_assert_not_running(private)
    private$m_model_store$set_seed(new)
    private$m_case_state$on_seed_replaced()
    private$m_epws_path <- private$m_case_state$epws_path()
    param_clear_run_state(private, new_uuid = TRUE)
    invisible(self)
}
# }}}
# param_models {{{
param_models <- function(self, private, names = NULL) {
    assert_character(names, any.missing = FALSE, null.ok = TRUE, min.len = 1L)
    if (!is.null(names)) {
        param_assert_not_running(private)
        if (!private$m_case_state$has_model_cases()) {
            verbose_info("No parametric models have been created.")
            verbose_info("Nothing to rename.")
            return(invisible(self))
        }
        private$m_case_state$rename_model_cases(names)
        private$m_epws_path <- private$m_case_state$epws_path()
        param_clear_run_state(private)
        return(invisible(self))
    }

    if (!private$m_case_state$has_model_cases()) {
        verbose_info("No parametric models have been created.")
        return(NULL)
    }
    private$m_model_store$assert_cases_valid()

    out <- lapply(
        private$m_case_state$model_ids(),
        private$m_model_store$load_model
    )
    names(out) <- private$m_case_state$model_names()
    out
}
# }}}
# param_weather {{{
param_weather <- function(self, private) {
    weather <- private$m_case_state$weather_cases_table()
    if (is.null(weather) || !nrow(weather)) {
        return(NULL)
    }
    has_epw <- !is.na(weather$epw)
    if (!any(has_epw)) {
        return(NULL)
    }

    paths <- weather$epw[has_epw]
    if (length(paths) == 1L && nrow(weather) == 1L) {
        return(read_epw(paths[[1L]]))
    }

    out <- lapply(weather$epw, function(path) {
        if (is.na(path)) NULL else read_epw(path)
    })
    names(out) <- weather$weather_case
    out
}
# }}}
# param_weathers {{{
param_weathers <- function(self, private, epws, names = NULL) {
    assert_character(names, any.missing = FALSE, null.ok = TRUE, min.len = 1L)
    if (missing(epws) && is.null(names)) {
        return(private$m_case_state$weather_cases_table())
    }

    param_assert_not_running(private)
    if (missing(epws)) {
        private$m_case_state$rename_weather_cases(names)
    } else {
        private$m_case_state$set_weather_cases(epws, names)
    }
    private$m_epws_path <- private$m_case_state$epws_path()
    param_clear_run_state(private)

    invisible(self)
}
# }}}
# param_cases {{{
param_cases <- function(self, private, type = c("model", "run")) {
    type <- match.arg(type)

    if (identical(type, "run")) {
        return(param_run_cases(self, private))
    }

    param_model_cases(self, private)
}
# }}}
# param_model_cases {{{
param_model_cases <- function(self, private) {
    if (!private$m_case_state$has_model_cases()) {
        verbose_info("No parametric models have been created.")
        return(NULL)
    }
    private$m_model_store$assert_cases_valid()

    cases <- copy(private$m_log$params)
    model_names <- private$m_case_state$model_names()

    if (!private$m_log$simple) {
        if ("case" %in% names(cases)) {
            set(cases, NULL, "case", model_names)
        }
        return(cases)
    }

    # remove duplicates
    cases <- unique(cases, by = c("case_index", "param_index"))
    # add field type using cached seed IDD (no disk re-parse)
    seed <- private$m_model_store$seed_idf()
    add_field_property(get_priv_env(seed)$idd_env(), cases, "type_enum")
    # get value list
    set(cases, NULL, "value", get_value_list(cases))
    # change to wide
    cases <- data.table::dcast.data.table(
        cases,
        case_index ~ param_name,
        value.var = "value"
    )
    for (col in setdiff(names(cases), "case_index")) {
        set(cases, NULL, col, unlist(cases[[col]], FALSE, FALSE))
    }
    setnames(cases, "case_index", "index")
    set(cases, NULL, "case", model_names)
    setcolorder(cases, c("index", "case"))

    cases[]
}
# }}}
# param_run_cases {{{
param_run_cases <- function(self, private) {
    run <- private$m_case_state$run_cases_table()
    if (is.null(run) || !nrow(run)) {
        verbose_info("No run cases have been created.")
        return(NULL)
    }
    private$m_model_store$assert_cases_valid()

    out <- run
    model <- suppressMessages(param_model_cases(self, private))
    if (!is.null(model)) {
        setnames(model, c("index", "case"), c("model_index", "model_case"))
        out <- model[out, on = c("model_index", "model_case")]
        setcolorder(
            out,
            c(
                "index",
                "case",
                "model_index",
                "model_case",
                "weather_index",
                "weather_case",
                "epw"
            )
        )
    }

    out[]
}
# }}}
# param_param {{{
param_param <- function(
    self,
    private,
    ...,
    .names = NULL,
    .case_names = NULL,
    .cross = FALSE,
    .env = parent.frame()
) {
    param_assert_not_running(private)
    assert_flag(.cross)
    assert_character(.names, null.ok = TRUE, any.missing = FALSE)
    assert_character(
        .case_names,
        null.ok = TRUE,
        any.missing = FALSE,
        min.len = 1L
    )

    seed <- private$m_model_store$seed_idf()
    seed_priv <- get_priv_env(seed)
    idd_env <- seed_priv$idd_env()
    idf_env <- seed_priv$idf_env()

    l <- expand_idf_dots_value(
        idd_env,
        idf_env,
        ...,
        .type = "object",
        .complete = FALSE,
        .unique = TRUE,
        .empty = FALSE,
        .default = FALSE,
        .scalar = FALSE,
        .pair = FALSE,
        .env = .env
    )

    # extract parameters
    has_lgl <- has_names(l$value, "value_lgl")
    params <- unique(l$value, by = c("rleid", "class_id", "field_id"))
    # if no duplicates, param and l$value is the same
    if (nrow(params) == nrow(l$value)) {
        params <- copy(params)
    }
    # remove object scope data
    set(params, NULL, c("object_name", "object_id", "value_id"), NULL)

    # set parameter index
    set(params, NULL, "param_index", seq_len(nrow(params)))

    if (!.cross) {
        # all parameters should have the same length
        len <- viapply(params$value_chr, length)

        if (length(unique(len)) > 1L) {
            abort(paste0(
                "When '.cross' is 'FALSE', all input parameter values should have the same length. ",
                "But different value lengths were detected:\n",
                params[, paste(
                    sprintf(
                        " #%s| Parameter '%s' in class '%s' --> Length: %i",
                        lpad(param_index, "0"),
                        field_name,
                        class_name,
                        len
                    ),
                    collapse = "\n"
                )]
            ))
        }
    } else {
        set(
            params,
            NULL,
            "value_chr",
            as.list(do.call(data.table::CJ, params$value_chr))
        )
        set(
            params,
            NULL,
            "value_num",
            as.list(do.call(data.table::CJ, params$value_num))
        )
        if (has_lgl) {
            set(
                params,
                NULL,
                "value_lgl",
                as.list(do.call(data.table::CJ, params$value_lgl))
            )
        }
    }

    # add object and value mapping
    params[
        l$value[,
            by = c("rleid", "class_id", "field_id"),
            list(
                param_index = .GRP,
                object_id = list(object_id),
                object_name = list(object_name),
                value_id = list(value_id)
            )
        ],
        on = "param_index",
        `:=`(
            object_id = i.object_id,
            object_name = i.object_name,
            value_id = i.value_id
        )
    ]

    # get full parameter table
    params <- params[,
        by = c(
            "param_index",
            "rleid",
            "class_id",
            "class_name",
            "field_id",
            "field_index",
            "field_name"
        ),
        {
            len_obj <- length(object_id[[1L]])
            len_val <- length(value_chr[[1L]])

            object_id <- rep(object_id[[1L]], each = len_val)
            object_name <- rep(object_name[[1L]], each = len_val)
            case_index <- rep(seq.int(len_val), len_obj)
            value_id <- rep(value_id[[1L]], each = len_val)
            value_chr <- rep(value_chr[[1L]], len_obj)
            value_num <- rep(value_num[[1L]], len_obj)
            res <- list(
                case_index = case_index,
                object_id = object_id,
                object_name = object_name,
                value_id = value_id,
                value_chr = value_chr,
                value_num = value_num
            )
            if (has_lgl) {
                res$value_lgl <- rep(value_lgl[[1L]], len_obj)
            }
            res
        }
    ]

    # validate parameter names
    if (is.null(.names)) {
        set(
            params,
            NULL,
            "param_name",
            sprintf("param_%s", lpad(params$param_index, "0"))
        )
    } else {
        if (length(.names) != max(params$param_index)) {
            abort(
                sprintf(
                    paste(
                        "Invalid parameter names found.",
                        "%s parameters specified but %i parameter names have been specified."
                    ),
                    max(params$param_index),
                    length(.names)
                ),
                "param_name"
            )
        }
        nms <- make.unique(.names, sep = "_")
        set(params, NULL, "param_name", nms[params$param_index])
    }

    # normalize model case names upfront before touching model store
    n_cases <- max(params$case_index)
    if (is.null(.case_names)) {
        case_names <- paste0("case_", seq_len(n_cases))
    } else {
        case_names <- param_normalize_case_names(
            .case_names,
            n_cases,
            "parametric model"
        )
    }

    # Keep canonical m_log$params columns for $cases()
    keep_cols <- c(
        "param_index",
        "case_index",
        "object_id",
        "class_name",
        "field_id",
        "field_index",
        "field_name",
        "value_chr",
        "value_num",
        "param_name"
    )
    params_log <- params[, .SD, .SDcols = keep_cols]

    # Try direct Seed-Delta batch-patch path via authoritative direct-patch planner
    tpl <- private$m_model_store$seed_template()
    plan <- plan_idf_direct_patch(
        idd_env,
        idf_env,
        params,
        tpl,
        check_case = TRUE
    )
    if (isTRUE(plan$eligible) && !isTRUE(plan$empty)) {
        param_apply_direct_patch(
            self,
            private,
            seed,
            tpl,
            params,
            params_log,
            case_names = case_names,
            plan = plan
        )
        return(invisible(self))
    }

    # Fallback path for Name/referenced fields, NA resets, extensible expansion,
    # IP mode, or models with external file dependencies
    dt <- copy(params_log)
    setnames(
        dt,
        c("object_id", "class_name", "field_index", "value_chr"),
        c("id", "class", "index", "value")
    )
    set(
        dt,
        NULL,
        c("param_index", "field_name", "value_num", "param_name"),
        NULL
    )

    measure <- function(idf, dt) {
        idf$update(dt)
        idf
    }
    param_apply_measure(
        self,
        private,
        measure,
        split(dt, by = "case_index", keep.by = FALSE),
        .names = case_names
    )

    private$m_log$params <- params_log
    private$m_log$simple <- TRUE

    invisible(self)
}
# }}}
# param_can_direct_patch {{{
param_can_direct_patch <- function(idd_env, idf_env, params, tpl) {
    plan <- plan_idf_direct_patch(
        idd_env,
        idf_env,
        params,
        tpl,
        check_case = TRUE
    )
    isTRUE(plan$eligible) && !isTRUE(plan$empty)
}
# }}}
# param_apply_direct_patch {{{
param_apply_direct_patch <- function(
    self,
    private,
    seed,
    tpl,
    params,
    params_log,
    case_names,
    plan = NULL
) {
    seed_priv <- get_priv_env(seed)
    idd_env <- seed_priv$idd_env()
    idf_env <- seed_priv$idf_env()

    if (is.null(plan)) {
        plan <- plan_idf_direct_patch(
            idd_env,
            idf_env,
            params,
            tpl,
            check_case = TRUE
        )
    }

    # Standardize logical choices (e.g. TRUE/FALSE -> "Yes"/"No") identically to set_idf_object()
    patch_dt <- copy(params)
    patch_dt <- standardize_idf_logical_choice(idd_env, patch_dt)

    # Coerce stringified numeric values in mixed vectors (e.g. c("autosize", 1.5, 2.0))
    # so numeric fields carry value_num just like expand_idf_dots_literal() in idf$update()
    cache <- get_idd_cache(idd_env)
    fld_dt <- idd_env$field
    f_types <- fld_dt$type_enum[idd_field_id_rows(
        cache,
        fld_dt,
        patch_dt$field_id
    )]
    coerce_idx <- which(
        f_types <= IDDFIELD_TYPE$real &
            is.na(patch_dt$value_num) &
            !is.na(patch_dt$value_chr)
    )
    if (length(coerce_idx)) {
        set(
            patch_dt,
            coerce_idx,
            "value_num",
            suppressWarnings(as.double(patch_dt$value_chr[coerce_idx]))
        )
    }

    # One-shot vectorized fail-fast validation BEFORE writing any files
    level <- eplusr_option("validate_level")
    chk <- level_checks(level)
    if (any(vlapply(chk, isTRUE))) {
        val_chk <- unique(patch_dt[, list(
            class_id,
            class_name,
            object_id,
            object_name,
            field_id,
            field_index,
            field_name,
            value_chr,
            value_num
        )])
        if (!is.null(plan$pad_val) && nrow(plan$pad_val)) {
            val_chk <- rbindlist(list(val_chk, plan$pad_val), use.names = TRUE)
        }
        set(val_chk, NULL, "rleid", seq_len(nrow(val_chk)))
        set(val_chk, NULL, "value_id", -seq_len(nrow(val_chk)))

        obj_chk <- unique(val_chk[, list(
            class_id,
            class_name,
            object_id,
            object_name
        )])
        set(obj_chk, NULL, "rleid", seq_len(nrow(obj_chk)))
        set(
            obj_chk,
            NULL,
            "object_name_lower",
            stri_trans_tolower(obj_chk$object_name)
        )

        # validate_on_level() is read-only (pure ref_delta) and reuses idf_env's cache
        validity <- validate_on_level(
            idd_env,
            idf_env,
            obj_chk,
            val_chk,
            level = chk
        )
        assert_valid(validity, "set")
    }

    n_cases <- max(patch_dt$case_index)
    nms <- case_names

    slots <- private$m_model_store$reserve_models(
        nms,
        role = "case",
        sql = TRUE,
        dict = TRUE
    )
    committed <- FALSE
    on.exit(
        if (!committed) {
            unlink(slots$model_dir, recursive = TRUE, expand = FALSE)
        },
        add = TRUE
    )

    progress_bar <- cli::cli_progress_bar(
        total = n_cases,
        clear = TRUE,
        format = "[{cli::pb_current}/{cli::pb_total}] | {cli::pb_percent} {cli::pb_bar} [Elapsed: {cli::pb_elapsed}]"
    )

    case_rows <- collapse::gsplit(seq_len(nrow(patch_dt)), patch_dt$case_index)
    all_oid <- patch_dt$object_id
    all_cls <- patch_dt$class_name
    all_fidx <- patch_dt$field_index
    all_chr <- patch_dt$value_chr
    all_num <- patch_dt$value_num

    for (i in seq_len(n_cases)) {
        cli::cli_progress_update(id = progress_bar)
        idx <- case_rows[[i]]
        dt_i <- list(
            object_id = all_oid[idx],
            class_name = all_cls[idx],
            field_index = all_fidx[idx],
            value_chr = all_chr[idx],
            value_num = all_num[idx]
        )
        setDT(dt_i)
        save_idf_patch_from_template(
            tpl,
            seed,
            dt_i,
            slots$prepared_path[[i]],
            overwrite = TRUE,
            plan = plan
        )
    }

    model_ids <- private$m_model_store$commit_models(
        slots,
        versions = as.character(seed$version()),
        has_external = isTRUE(tpl$seed_has_external)
    )
    committed <- TRUE

    private$m_log$measure_name <- "case"
    private$m_log$bare <- TRUE
    private$m_log$params <- params_log
    private$m_log$simple <- TRUE

    private$m_case_state$set_model_cases(model_ids, nms)
    private$m_epws_path <- private$m_case_state$epws_path()
    private$log_new_uuid()

    verbose_info(
        "Measure function has been applied with ",
        n_cases,
        " new models created:\n",
        paste0(
            format_indexed_lines(
                nms,
                more = paste0(
                    "... and ",
                    max(n_cases - 20L, 0L),
                    " more. Use $cases() to inspect all cases."
                )
            ),
            collapse = "\n"
        ),
        class = "param_measure"
    )
    invisible(self)
}
# }}}
# param_apply_measure {{{
#' @importFrom checkmate assert_function
param_apply_measure <- function(
    self,
    private,
    measure,
    ...,
    .names = NULL,
    .env = parent.frame()
) {
    param_assert_not_running(private)
    checkmate::assert_function(measure)
    assert_character(.names, any.missing = FALSE, null.ok = TRUE, min.len = 1L)

    if (length(formals(measure)) < 2L) {
        abort(
            "'measure' function must have at least two argument",
            "param_measure"
        )
    }

    # in case 'function(idf, ...)' is specified as a measure
    if (is.name(substitute(measure, .env))) {
        bare <- FALSE
        mea_nm <- deparse(substitute(measure, .env))
    } else {
        bare <- TRUE
        mea_nm <- "case"
    }

    dots <- list(...)
    lens <- lengths(dots)
    if (!length(dots) || any(lens == 0L)) {
        abort("No arguments have been given to the input measure.")
    }
    n_cases <- max(lens)
    if (any(n_cases %% lens != 0L)) {
        warning(
            "longer argument not a multiple of length of shorter",
            call. = FALSE
        )
    }

    # Validate parametric model names upfront before running any measure
    if (is.null(.names)) {
        nms <- paste0(mea_nm, "_", seq_len(n_cases))
    } else {
        if (length(.names) == 1L && n_cases > 1L) {
            .names <- paste(.names, lpad(seq_len(n_cases), "0"), sep = "_")
        }
        if (n_cases != length(.names)) {
            abort(
                paste(
                    "Invalid parametric model names found.",
                    n_cases,
                    "models created but",
                    length(.names),
                    "names given"
                ),
                "param_names"
            )
        }
        nms <- make.unique(.names, sep = "_")
    }

    # construct parameter table
    cl <- as.call(c(measure, list(quote(idf)), dots))
    cases <- as.data.table(as.list(match.call(measure, cl)[-c(1:2)]))
    set(cases, NULL, "index", seq_len(n_cases))
    set(cases, NULL, "case", nms)
    setcolorder(cases, c("index", "case"))

    seed <- private$m_model_store$seed_idf()
    tpl <- private$m_model_store$seed_template()

    slots <- private$m_model_store$reserve_models(
        nms,
        role = "case",
        sql = TRUE,
        dict = TRUE
    )
    committed <- FALSE
    on.exit(
        if (!committed) {
            unlink(slots$model_dir, recursive = TRUE, expand = FALSE)
        },
        add = TRUE
    )

    # progress bar
    progress_bar <- cli::cli_progress_bar(
        total = n_cases,
        clear = TRUE,
        format = "[{cli::pb_current}/{cli::pb_total}] | {cli::pb_percent} {cli::pb_bar} [Elapsed: {cli::pb_elapsed}]"
    )

    # Stream one model at a time to disk (O(1) peak memory) using Seed-Delta
    dot_nms <- names(dots)
    n_dots <- length(dots)
    versions <- character(n_cases)
    has_externals <- logical(n_cases)

    for (i in seq_len(n_cases)) {
        cli::cli_progress_update(id = progress_bar)
        idf <- stamp_idf_lineage(seed$clone(deep = TRUE), tpl)

        args_i <- vector("list", n_dots)
        for (j in seq_len(n_dots)) {
            idx_j <- ((i - 1L) %% lens[[j]]) + 1L
            args_i[j] <- list(dots[[j]][[idx_j]])
        }
        if (!is.null(dot_nms)) {
            names(args_i) <- dot_nms
        }

        res <- do.call(measure, c(list(idf), args_i))
        if (!is_idf(res)) {
            stop(
                "Measure should return an 'Idf' object, not '",
                class(res)[[1]],
                "'"
            )
        }

        save_idf_from_template(
            res,
            tpl,
            slots$prepared_path[[i]],
            overwrite = TRUE,
            copy_external = FALSE
        )
        versions[[i]] <- as.character(res$version())
        res_priv <- get_priv_env(res)
        has_externals[[i]] <- idf_has_external_dep(
            res_priv$idd_env(),
            res_priv$idf_env()
        )
    }

    model_ids <- private$m_model_store$commit_models(
        slots,
        versions = versions,
        has_external = has_externals
    )
    committed <- TRUE

    private$m_log$measure_name <- mea_nm
    private$m_log$bare <- bare
    private$m_log$params <- cases
    private$m_log$simple <- FALSE

    private$m_case_state$set_model_cases(model_ids, nms)
    private$m_epws_path <- private$m_case_state$epws_path()
    private$log_new_uuid()

    if (bare) {
        mea_nm <- "function"
    } else {
        mea_nm <- surround(mea_nm)
    }
    verbose_info(
        "Measure ",
        mea_nm,
        " has been applied with ",
        n_cases,
        " new models created:\n",
        paste0(
            format_indexed_lines(
                nms,
                more = paste0(
                    "... and ",
                    max(n_cases - 20L, 0L),
                    " more. Use $cases() to inspect all cases."
                )
            ),
            collapse = "\n"
        ),
        class = "param_measure"
    )

    invisible(self)
}
# }}}
# param_run {{{
param_run <- function(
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
    if (!private$m_model_store$has_cases()) {
        abort("No measure has been applied.")
    }
    private$m_model_store$assert_cases_valid()

    private$log_new_uuid()
    if (is.null(output_dir)) {
        output_dir <- private$m_model_store$default_dir(seed = TRUE)
    }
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
# param_save {{{
#' @importFrom checkmate assert_string
param_save <- function(
    self,
    private,
    dir = NULL,
    separate = TRUE,
    copy_external = FALSE
) {
    assert_string(dir, null.ok = TRUE)
    if (!private$m_model_store$has_cases()) {
        abort("No parametric models found since no measure has been applied.")
    }
    private$m_model_store$assert_cases_valid()

    if (is.null(dir)) {
        dir <- private$m_model_store$default_dir(seed = TRUE)
    }

    if (!dir.exists(dir)) {
        # nocov start
        tryCatch(dir.create(dir, recursive = TRUE), warning = function(w) {
            stop(
                "Failed to create output directory: ",
                surround(dir),
                call. = FALSE
            )
        })
        # nocov end
    }

    filename <- make_filename(private$m_model_store$case_names())

    if (separate) {
        path_param <- file.path(dir, filename, paste0(filename, ".idf"))
    } else {
        copy_external <- FALSE
        path_param <- file.path(dir, paste0(filename, ".idf"))
    }

    # save model
    path_param <- private$m_model_store$materialize_cases(
        path_param,
        copy_external = copy_external
    )$paths
    path_epw <- param_copy_weather_files(
        private$m_epws_path,
        dirname(path_param)
    )

    data.table(model = path_param, weather = path_epw)
}
# }}}
# param_print {{{
param_print <- function(self, private) {
    path_idf <- private$m_model_store$model_source_path(private$m_model_store$seed_model_id())
    if (is.na(path_idf)) {
        path_idf <- private$m_model_store$model_prepared_path(private$m_model_store$seed_model_id())
    }
    param_print_header(private, path_idf)

    if (!private$m_model_store$has_cases()) {
        cli::cat_line(
            "<< No measure has been applied >>",
            col = "white",
            background_col = "blue"
        )
        return(invisible(self))
    }

    if (!private$m_model_store$cases_valid()) {
        cli::cat_line(
            "<< Parametric models are stale. Regenerate them before running or saving. >>",
            col = "white",
            background_col = "red"
        )
        return(invisible(self))
    }

    if (!private$m_log$simple && !private$m_log$bare) {
        cli::cat_line(paste0(
            "Applied Measure: ",
            surround(private$m_log$measure_name)
        ))
    }

    cli::cat_line(paste0(
        "Parametric Models [",
        private$m_case_state$model_count(),
        "]: "
    ))
    if (private$m_case_state$weather_count() > 1L) {
        cli::cat_line(paste0(
            "Weather Cases [",
            private$m_case_state$weather_count(),
            "]: "
        ))
    }

    epgroup_print_status(
        self,
        private,
        epw = private$m_case_state$weather_count() > 1L
    )
}
# }}}

# ParametricCaseState {{{
# Single-owner state module for ParametricJob model cases, weather cases, and
# their derived Cartesian run cases. Keeps JobModelStore active cases and
# derived weather paths synchronized across all transitions and manifest I/O.
ParametricCaseState <- R6::R6Class(
    classname = "ParametricCaseState",
    cloneable = FALSE,
    public = list(
        initialize = function(
            store,
            epws = NULL,
            weather_cases = NULL,
            model_cases = NULL,
            run_cases = NULL
        ) {
            private$m_store <- store
            private$m_weather_cases <- if (!is.null(weather_cases)) {
                data.table::copy(weather_cases)
            } else {
                param_weather_cases(epws)
            }
            private$m_model_cases <- if (
                !is.null(model_cases) && nrow(model_cases)
            ) {
                data.table::copy(model_cases)
            } else {
                data.table(
                    model_index = integer(),
                    model_id = integer(),
                    model_case = character()
                )
            }

            if (private$m_store$cases_valid()) {
                self$refresh()
            } else {
                private$m_run_cases <- if (is.null(run_cases)) {
                    NULL
                } else {
                    data.table::copy(run_cases)
                }
                private$m_epws_path <- if (
                    !is.null(private$m_run_cases) &&
                        nrow(private$m_run_cases) &&
                        !all(is.na(private$m_run_cases$epw))
                ) {
                    private$m_run_cases$epw
                } else {
                    NULL
                }
            }
        },

        has_model_cases = function() nrow(private$m_model_cases) > 0L,
        model_count = function() nrow(private$m_model_cases),
        model_ids = function() private$m_model_cases$model_id,
        model_names = function() private$m_model_cases$model_case,
        model_cases_table = function() data.table::copy(private$m_model_cases),

        weather_count = function() nrow(private$m_weather_cases),
        weather_cases_table = function() {
            data.table::copy(private$m_weather_cases)
        },
        run_cases_table = function() {
            if (is.null(private$m_run_cases)) {
                NULL
            } else {
                data.table::copy(private$m_run_cases)
            }
        },
        epws_path = function() private$m_epws_path,

        set_model_cases = function(model_ids, names) {
            model_ids <- as.integer(model_ids)
            names <- as.character(names)
            private$m_model_cases <- data.table(
                model_index = seq_along(model_ids),
                model_id = model_ids,
                model_case = names
            )
            # Clear any stale flag from a prior seed replacement before rebuilding
            private$m_store$set_cases(integer())
            self$refresh()
            invisible(self)
        },

        rename_model_cases = function(names) {
            private$m_store$assert_cases_valid()
            nms <- param_normalize_case_names(
                names,
                nrow(private$m_model_cases),
                "parametric model"
            )
            set(private$m_model_cases, NULL, "model_case", nms)
            self$refresh()
            invisible(self)
        },

        set_weather_cases = function(epws, names = NULL) {
            private$m_weather_cases <- param_weather_cases(epws, names)
            self$refresh()
            invisible(self)
        },

        rename_weather_cases = function(names) {
            if (
                is.null(private$m_weather_cases) ||
                    !nrow(private$m_weather_cases)
            ) {
                private$m_weather_cases <- param_weather_cases(NULL)
            }
            nms <- param_normalize_case_names(
                names,
                nrow(private$m_weather_cases),
                "weather"
            )
            set(private$m_weather_cases, NULL, "weather_case", nms)
            self$refresh()
            invisible(self)
        },

        on_seed_replaced = function() {
            if (!self$has_model_cases()) {
                self$refresh()
            } else {
                private$m_run_cases <- NULL
            }
            invisible(self)
        },

        refresh = function() {
            weather <- private$m_weather_cases
            if (is.null(weather) || !nrow(weather)) {
                weather <- param_weather_cases(NULL)
                private$m_weather_cases <- weather
            }

            has_model_cases <- self$has_model_cases()
            if (has_model_cases && !private$m_store$cases_valid()) {
                private$m_run_cases <- NULL
                return(invisible(FALSE))
            }

            if (has_model_cases) {
                model_ids <- private$m_model_cases$model_id
                model_names <- private$m_model_cases$model_case
            } else if (nrow(weather) > 1L) {
                model_ids <- private$m_store$seed_model_id()
                model_names <- "seed"
            } else {
                private$m_store$set_cases(integer())
                private$m_run_cases <- NULL
                private$m_epws_path <- if (is.na(weather$epw[[1L]])) {
                    NULL
                } else {
                    weather$epw[[1L]]
                }
                return(invisible(FALSE))
            }

            run <- data.table(
                model_index = rep(seq_along(model_ids), each = nrow(weather)),
                model_case = rep(model_names, each = nrow(weather)),
                model_id = rep(model_ids, each = nrow(weather)),
                weather_index = rep(
                    weather$weather_index,
                    times = length(model_ids)
                ),
                weather_case = rep(
                    weather$weather_case,
                    times = length(model_ids)
                ),
                epw = rep(weather$epw, times = length(model_ids))
            )

            if (nrow(weather) == 1L && has_model_cases) {
                case <- model_names
            } else if (!has_model_cases) {
                case <- weather$weather_case
            } else {
                case <- paste(run$model_case, run$weather_case, sep = "__")
            }
            set(run, NULL, "index", seq_len(nrow(run)))
            set(run, NULL, "case", make.unique(case, sep = "_"))
            setcolorder(
                run,
                c(
                    "index",
                    "case",
                    "model_index",
                    "model_case",
                    "model_id",
                    "weather_index",
                    "weather_case",
                    "epw"
                )
            )

            private$m_run_cases <- data.table::copy(run[,
                setdiff(names(run), "model_id"),
                with = FALSE
            ])
            private$m_store$set_cases(run$model_id, run$case)
            private$m_epws_path <- if (all(is.na(run$epw))) NULL else run$epw

            invisible(TRUE)
        },

        reload = function() {
            if (inherits(private$m_model_cases, "data.table")) {
                private$m_model_cases <- setDT(private$m_model_cases)
            }
            if (inherits(private$m_weather_cases, "data.table")) {
                private$m_weather_cases <- setDT(private$m_weather_cases)
            }
            if (inherits(private$m_run_cases, "data.table")) {
                private$m_run_cases <- setDT(private$m_run_cases)
            }
            invisible(self)
        }
    ),

    private = list(
        m_store = NULL,
        m_model_cases = NULL,
        m_weather_cases = NULL,
        m_run_cases = NULL,
        m_epws_path = NULL
    )
)
# }}}

# param_weather_cases {{{
param_weather_cases <- function(epws = NULL, names = NULL) {
    assert_character(names, null.ok = TRUE, any.missing = FALSE)

    if (is.null(epws)) {
        epws <- list(NULL)
    } else if (is_epw(epws) || checkmate::test_string(epws)) {
        epws <- list(epws)
    } else {
        epws <- as.list(epws)
    }

    if (!length(epws)) {
        epws <- list(NULL)
    }

    paths <- vcapply(epws, function(epw) {
        if (is.null(epw)) {
            return(NA_character_)
        }
        if (length(epw) == 1L && is.na(epw)) {
            return(NA_character_)
        }
        get_init_epw(epw)
    })

    if (!is.null(names)) {
        assert_same_len(paths, names)
        weather_names <- names
    } else if (checkmate::test_names(names(epws))) {
        weather_names <- names(epws)
    } else {
        weather_names <- tools::file_path_sans_ext(basename(paths))
        weather_names[is.na(paths)] <- "design_day"
    }

    weather_names <- make.unique(as.character(weather_names), sep = "_")

    data.table(
        weather_index = seq_along(paths),
        weather_case = weather_names,
        epw = paths
    )
}
# }}}
# param_normalize_case_names {{{
param_normalize_case_names <- function(names, n, type) {
    if (length(names) == 1L && n > 1L) {
        names <- paste(names, lpad(seq_len(n), "0"), sep = "_")
    } else if (length(names) != n) {
        abort(
            paste(
                "Invalid",
                type,
                "names found.",
                n,
                "cases exist but",
                length(names),
                "names given"
            ),
            "param_names"
        )
    }

    make.unique(names, sep = "_")
}
# }}}
# param_assert_not_running {{{
param_assert_not_running <- function(private) {
    proc <- private$m_job
    if (
        (inherits(proc, "process") || inherits(proc, "r_process")) &&
            proc$is_alive()
    ) {
        abort(
            paste0(
                "Cannot change ParametricJob inputs while simulations are still running. ",
                "Please call `$kill()` first."
            ),
            "param_running"
        )
    }
    invisible(TRUE)
}
# }}}
# param_clear_run_state {{{
param_clear_run_state <- function(private, new_uuid = TRUE) {
    private$m_job <- NULL
    private$m_log$start_time <- NULL
    private$m_log$end_time <- NULL
    private$m_log$killed <- NULL
    private$m_log$stdout <- NULL
    private$m_log$stderr <- NULL
    if (isTRUE(new_uuid)) {
        private$log_new_uuid()
    }
    invisible(TRUE)
}
# }}}
# param_copy_weather_files {{{
param_copy_weather_files <- function(epws, dirs) {
    out <- rep(NA_character_, length(dirs))
    if (is.null(epws)) {
        return(out)
    }

    if (length(epws) == 1L) {
        epws <- rep(epws, length(dirs))
    }
    assert_same_len(epws, dirs)

    has_epw <- !is.na(epws)
    if (any(has_epw)) {
        out[has_epw] <- file_copy(
            epws[has_epw],
            file.path(dirs[has_epw], basename(epws[has_epw]))
        )
    }
    out
}
# }}}
# param_print_header {{{
param_print_header <- function(private, path_idf) {
    weather <- private$m_case_state$weather_cases_table()
    if (is.null(weather) || !nrow(weather) || all(is.na(weather$epw))) {
        path_epw <- NULL
    } else if (nrow(weather) == 1L) {
        path_epw <- weather$epw[[1L]]
    } else {
        path_epw <- NULL
    }

    print_job_header(
        title = "EnergPlus Parametric Simulation Job",
        path_idf = path_idf,
        path_epw = path_epw,
        eplus_ver = private$m_model_store$model_version(private$m_model_store$seed_model_id()),
        name_idf = "Seed",
        name_epw = "Weather"
    )
}
# }}}

#' @export
`==.ParametricJob` <- function(e1, e2) {
    if (!inherits(e2, "ParametricJob")) {
        return(FALSE)
    }
    identical(get_priv_env(e1)$uuid(), get_priv_env(e2)$uuid())
}

#' @export
`!=.ParametricJob` <- function(e1, e2) {
    Negate(`==.ParametricJob`)(e1, e2)
}

# vim: set fdm=marker:
