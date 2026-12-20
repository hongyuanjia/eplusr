# CLASS_DEL_COMMON {{{
CLASS_DEL_COMMON <- c(
    "PROGRAMCONTROL",
    "SKY RADIANCE DISTRIBUTION",
    "AIRFLOW MODEL",
    "GENERATOR:FC:BATTERY DATA",
    "AIRFLOWNETWORK:MULTIZONE:SITEWINDCONDITIONS",
    "WATER HEATER:SIMPLE"
)
# }}}

#' Perform version transition of EnergyPlus model
#'
#' `transition()` takes an [Idf] object or a path of IDF file and a target
#' version, performs version transitions and returns an [Idf] object of
#' specified version.
#'
#' @param idf An [Idf] object or a path of IDF file.
#' @param ver A valid EnergyPlus IDD version, e.g. `"9"`, `"8.8"`, or `"8.8.0"`.
#' @param save If `TRUE`, the models will be saved into specified directory.
#' Default: `FALSE`.
#' @param dir Only applicable when `save` is `TRUE`. The directory to save the
#' new IDF files. If the directory does not exist, it will be created before
#' save. If `NULL`, the directory of input [Idf] object or IDF file will be
#' used. Default: `NULL`.
#' @param keep_all If `TRUE`, a list will be return which contains all
#' [Idf] objects of intermediate versions. The list will be named using first
#' two number of that version, e.g. `8.1`, `8.2`. If `FALSE`, only the [Idf]
#' object of the version specified by `ver` will be returned. Default: `FALSE`.
#' @return An [Idf] object if `keep_all` is `FALSE` or a list of [Idf] objects
#' if `keep_all` is `TRUE`.
#' @seealso See [version_updater()] which directly call EnergyPlus preprocessor
#' `IDFVersionUpdater` to perform the version transitions.
#' @author Hongyuan Jia
#' @examples
#' \dontrun{
#' if (any(avail_eplus()) > "7.2") {
#'     # create an empty IDF
#'     idf <- empty_idf("7.2")
#'
#'     # convert it from v7.2 to the latest EnergyPlus installed
#'     transition(idf, max(avail_eplus()))
#'
#'     # convert it from v7.2 to the latest EnergyPlus installed and keep all
#'     # intermediate versions
#'     transition(idf, max(avail_eplus()), keep_all = TRUE)
#'
#'     # convert it from v7.2 to the latest EnergyPlus installed and keep all
#'     # intermediate versions and save all them
#'     idf$save(tempfile(fileext = ".idf"))
#'     transition(idf, max(avail_eplus()), keep_all = TRUE,
#'         save = TRUE, dir = tempdir()
#'     )
#' }
#' }
#' @export
# transition {{{
#' @importFrom checkmate assert_vector
# TODO: how to give the names of saved files
transition <- function(idf, ver, keep_all = FALSE, save = FALSE, dir = NULL) {
    if (!is_idf(idf)) {
        idf <- read_idf(idf)
    }

    if (length(ver) != 1L || is.na(ver <- convert_to_idd_ver(ver))) {
        abort("'ver' must be a valid EnergyPlus IDD version")
    }
    ver <- ver[, 1:2]

    if (idf$version() < "7.2") {
        abort(paste0(
            "Input IDF has version ",
            surround(idf$version()),
            ". ",
            "Currently only EnergyPlus v7.2 and above are suppored."
        ))
    }

    # only compare Major and Mversioninor version, skip patch version
    if (idf$version()[, 1L:2L] == ver) {
        verbose_info(
            "IDF is already at latest version ",
            ver,
            ". No transition is needed."
        )
        if (keep_all) {
            res <- list(idf)
            setattr(res, "names", as.character(idf$version()[, 1L:2L]))
            return(res)
        } else {
            return(idf)
        }
        # cannot go reverse
    } else if (idf$version()[, 1L:2L] > ver) {
        abort(
            "Only version updating is supported. Downgrading is not supported."
        )
    }

    # stop if unsaved
    if (idf$is_unsaved()) {
        abort(
            "Idf has been modified since read or last saved. Please save Idf using '$save()' before transition."
        )
    }

    # capture original path before in-place transition clears m_path
    orig_path <- idf$path()

    # clone original input once so caller's Idf is never mutated
    idf <- idf$clone(TRUE)

    # perform transition
    res <- trans_apply(idf, ver, keep_all)

    # directly return if no saving is required
    if (!save) {
        return(res)
    }

    # check if original file exists
    if (is.null(orig_path)) {
        abort(
            "The Idf object is not created from local file. Please save Idf using '$save()' before transition.",
            "idf_not_local"
        )
    }

    if (is.null(dir)) {
        dir <- dirname(orig_path)
    } else if (!dir.exists(dir)) {
        dir.create(dir, recursive = TRUE)
    }

    save_new <- function(idf, dir, path) {
        nm <- paste0(
            tools::file_path_sans_ext(basename(path)),
            "V",
            idf$version()[, 1L],
            idf$version()[, 2L],
            "0.idf"
        )
        idf$save(file.path(dir, nm), overwrite = TRUE)
    }

    if (!keep_all) {
        save_new(res, dir, path = orig_path)
    } else {
        lapply(res, save_new, dir = dir, path = orig_path)
    }

    res
}
# }}}

# trans_apply {{{
trans_apply <- function(idf, ver, keep_all) {
    # get all versions needed to handle
    vers <- trans_upper_versions(idf, ver)

    # get corresponding transition function names
    funs <- trans_fun_names(vers)

    # apply transition functions
    if (!keep_all) {
        for (i in seq_along(funs)) {
            verbose_info(
                " From  Ver: ",
                vers[i],
                "\n",
                "Toward Ver: ",
                vers[i + 1L]
            )
            idf <- without_checking(trans_funs[[funs[i]]](
                idf,
                in_place = TRUE,
                defer_ref = TRUE
            ))
            verbose_info("[", vers[i], " --> ", vers[i + 1L], "] SUCCEEDED.\n")
        }
        trans_ensure_reference(idf)
        idf
    } else {
        res <- vector("list", length(funs) + 1L)
        res[[1L]] <- idf

        for (i in seq_along(funs)) {
            verbose_info(
                " From  Ver: ",
                vers[i],
                "\n",
                "Toward Ver: ",
                vers[i + 1L]
            )
            work <- res[[i]]$clone(deep = TRUE)
            res[[i + 1L]] <- without_checking(trans_funs[[funs[[i]]]](
                work,
                in_place = TRUE,
                defer_ref = TRUE
            ))
            trans_ensure_reference(res[[i + 1L]])
            verbose_info("[", vers[i], " --> ", vers[i + 1L], "] SUCCEEDED.\n")
        }
        nms <- vcapply(res, function(x) as.character(x$version()[, 1L:2L]))
        setattr(res, "names", nms)

        res
    }
}
# }}}

trans_funs <- new.env(parent = emptyenv())
# trans_720_800 {{{
#' @importFrom checkmate assert_true
trans_funs$f720t800 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "7.2")

    target_cls <- c(
        "ShadowCalculation", # 1
        "Coil:Heating:DX:MultiSpeed", # 2
        "EnergyManagementSystem:OutputVariable", # 3
        "EnergyManagementSystem:MeteredOutputVariable", # 4
        "Branch", # 5
        "PlantEquipmentList", # 6
        "CondenserEquipmentList", # 7
        "HeatExchanger:WatersideEconomizer", # 8
        "HeatExchanger:Hydronic", # 9
        "HeatExchanger:Plate", # 10
        "BuildingSurface:Detailed", # 11
        "Wall:Detailed", # 12
        "RoofCeiling:Detailed", # 13
        "Floor:Detailed", # 14
        "FenestrationSurface:Detailed", # 15
        "Shading:Site:Detailed", # 16
        "Shading:Building:Detailed", # 17
        "Shading:Zone:Detailed", # 18
        "AirflowNetwork:Distribution:Component:ConstantVolumeFan", # 19
        "ZoneHVAC:HighTemperatureRadiant", # 20
        "AirConditioner:VariableRefrigerantFlow", # 21
        "ZoneHVAC:WaterToAirHeatPump", # 22
        "AirLoopHVAC:UnitaryHeatPump:WaterToAir", # 23
        "Boiler:HotWater", # 24
        "Chiller:Electric", # 25
        "Chiller:ConstantCOP", # 26
        "Chiller:EngineDriven", # 27
        "Chiller:CombustionTurbine", # 28
        "Chiller:Electric:EIR", # 29
        "Chiller:Electric:ReformulatedEIR", # 30
        "Chiller:Absorption", # 31
        "Chiller:Absorption:Indirect" # 32
    )

    dt9_spm <- data.table()

    # 1: ShadowCalculation {{{
    dt1 <- trans_action(
        idf,
        "ShadowCalculation",
        insert = list(1L, "AverageOverDaysInFrequency")
    )
    # }}}
    # 2: Coil:Heating:DX:MultiSpeed {{{
    dt2 <- trans_action(
        idf,
        class = "Coil:Heating:DX:MultiSpeed",
        insert = list(6L),
        insert = list(17L),
        insert = list(22L),
        insert = list(33L),
        insert = list(44L),
        insert = list(55L)
    )
    # }}}
    # 3: EnergyManagementSystem:OutputVariable {{{
    dt3 <- trans_action(
        idf,
        "EnergyManagementSystem:OutputVariable",
        add = list(6L)
    )
    if (nrow(dt3)) {
        # add unit if applicable
        units <- dt3[collapse::whichv(dt3$index, 1L)][,
            c("value", "unit") := {
                as.data.table(stri_match_first_regex(
                    value,
                    "^(.+)\\s+\\[(.*)\\]$"
                ))[, 2:3]
            }
        ][!is.na(value)]

        # update key value
        dt3[units, on = c("id", "index"), value := i.value]
        # update unit
        set(units, NULL, "index", 6L)
        dt3[units, on = c("id", "index"), value := i.unit]
    }
    # }}}
    # 4: EnergyManagementSystem:MeteredOutputVariable {{{
    dt4 <- trans_action(
        idf,
        "EnergyManagementSystem:MeteredOutputVariable",
        add = list(9L)
    )
    if (nrow(dt4)) {
        # add unit if applicable
        units <- dt4[collapse::whichv(dt4$index, 1L)][,
            c("value", "unit") := {
                as.data.table(stri_match_first_regex(
                    value,
                    "^(.+)\\s+\\[(.*)\\]$"
                ))[, 2:3]
            }
        ][!is.na(value)]

        # update key value
        dt4[units, on = c("id", "index"), value := i.value]
        # update unit
        set(units, NULL, "index", 9L)
        dt4[units, on = c("id", "index"), value := i.unit]
    }
    # }}}
    # 5: Branch {{{
    dt5 <- trans_action(idf, "Branch")
    if (nrow(dt5)) {
        dt5[
            (index - 4L) %% 5L == 0L &
                stri_trans_tolower(value) %in%
                    paste0(
                        "heatexchanger:",
                        c("watersideeconomizer", "hydronic", "plate")
                    ),
            value := "HeatExchanger:FluidToFluid"
        ]
    }
    # }}}
    # 6: PlantEquipmentList {{{
    dt6 <- trans_action(idf, "PlantEquipmentList")
    if (nrow(dt6)) {
        dt6[
            (index - 2L) %% 2L == 0L &
                stri_trans_tolower(value) %in%
                    paste0(
                        "heatexchanger:",
                        c("watersideeconomizer", "hydronic", "plate")
                    ),
            value := "HeatExchanger:FluidToFluid"
        ]
    }
    # }}}
    # 7: CondenserEquipmentList {{{
    dt7 <- trans_action(idf, "CondenserEquipmentList")
    if (nrow(dt7)) {
        dt7[
            (index - 2L) %% 2L == 0L &
                stri_trans_tolower(value) %in%
                    paste0(
                        "heatexchanger:",
                        c("watersideeconomizer", "hydronic", "plate")
                    ),
            value := "HeatExchanger:FluidToFluid"
        ]
    }
    # }}}
    # 8: HeatExchanger:WatersideEconomizer {{{
    dt8 <- trans_action(
        idf,
        c("HeatExchanger:FluidToFluid" = "HeatExchanger:WatersideEconomizer"),
        all = TRUE,
        offset = list(
            c(3L, 6L, 7L, 9L, 4L, 5L, 8L, 2L),
            c(2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L)
        ),
        reset = list(9L, "PlateFrame", "CrossFlowBothUnMixed"),
        insert = list(11L, "CoolingDifferentialOnOff"),
        insert = list(12L),
        add = list(14L, "FreeCooling")
    )
    # }}}
    # 9: HeatExchanger:Hydronic {{{
    dt9 <- trans_action(
        idf,
        c("HeatExchanger:FluidToFluid" = "HeatExchanger:Hydronic"),
        all = TRUE,
        delete = list(18L),
        offset = list(
            c(5L, 6L, 13L, 7L, 8L, 14L, 11L, 12L, 17L, 15L, 9L),
            c(3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, 15L, 16L, 17L)
        ),
        reset = list(2L, NA_character_),
        reset = list(
            9L,
            "UFactorTimesAreaEffectiveness",
            "CrossFlowBothUnMixed"
        ),
        add = list(11L, "CoolingSetpointOnOffWithComponentOverride"),
        add = list(12L),
        add = list(13L, "0.0"),
        add = list(14L, "FreeCooling")
    )
    if (nrow(dt9)) {
        dt9[,
            value := {
                value[12L] <- value[7L]
                value
            },
            by = "id"
        ]

        # create corresponding SetpointManager:Schedule objects
        dt9_spm <- trans_action(
            idf,
            c("SetpointManager:Scheduled" = "HeatExchanger:Hydronic"),
            min_fields = 8L
        )
        dt9_spm <- dt9_spm[dt9_spm$index %iin% c(1L, 2L, 4L, 8L)]
        i1 <- collapse::whichv(dt9_spm$index, 1L)
        if (length(i1)) {
            v <- dt9_spm$value[i1]
            ok <- collapse::whichNA(v, invert = TRUE)
            if (length(ok)) {
                v[ok] <- paste0(v[ok], " Setpoint Manager")
            }
            set(dt9_spm, i1, "value", v)
        }
        i2 <- collapse::whichv(dt9_spm$index, 2L)
        if (length(i2)) {
            set(dt9_spm, i2, "value", "Temperature")
        }
        dt9_spm[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 10: HeatExchanger:Plate {{{
    dt10 <- trans_action(
        idf,
        c("HeatExchanger:FluidToFluid" = "HeatExchanger:Plate"),
        all = TRUE,
        offset = list(
            c(4L, 5L, 10L, 11L, 8L, 9L),
            c(3L, 4L, 5L, 8L, 9L, 10L)
        ),
        reset = list(2L, NA_character_),
        reset = list(
            9L,
            "UFactorTimesAreaEffectiveness",
            "CrossFlowBothUnMixed"
        ),
        add = list(11L, "UncontrolledOn"),
        add = list(12L:13L),
        add = list(14L, "LoopToLoop"),
        add = list(15L:17L)
    )
    # }}}

    # standardize_vertices {{{
    standardize_vertices <- function(idf, class, start) {
        dt <- trans_action(idf, class)
        if (nrow(dt)) {
            dt[index >= start & is.na(value), value := "0.0"]
        }
        dt
    }
    # }}}
    # 11: BuildingSurface:Detailed {{{
    dt11 <- standardize_vertices(idf, "BuildingSurface:Detailed", 11L)
    # }}}
    # 12: Wall:Detailed {{{
    dt12 <- standardize_vertices(idf, "Wall:Detailed", 10L)
    # }}}
    # 13: RoofCeiling:Detailed {{{
    dt13 <- standardize_vertices(idf, "RoofCeiling:Detailed", 10L)
    # }}}
    # 14: Floor:Detailed {{{
    dt14 <- standardize_vertices(idf, "Floor:Detailed", 10L)
    # }}}
    # 15: FenestrationSurface:Detailed {{{
    dt15 <- standardize_vertices(idf, "FenestrationSurface:Detailed", 11L)
    # }}}
    # 16: Shading:Site:Detailed {{{
    dt16 <- standardize_vertices(idf, "Shading:Site:Detailed", 4L)
    # }}}
    # 17: Shading:Building:Detailed {{{
    dt17 <- standardize_vertices(idf, "Shading:Building:Detailed", 4L)
    # }}}
    # 18: Shading:Zone:Detailed {{{
    dt18 <- standardize_vertices(idf, "Shading:Zone:Detailed", 5L)
    # }}}
    # 19: AirflowNetwork:Distribution:Component:ConstantVolumeFan {{{
    dt19 <- trans_action(
        idf,
        c(
            "AirflowNetwork:Distribution:Component:Fan" = "AirflowNetwork:Distribution:Component:ConstantVolumeFan"
        )
    )
    # }}}
    # 20: ZoneHVAC:HighTemperatureRadiant {{{
    dt20 <- trans_action(
        idf,
        "ZoneHVAC:HighTemperatureRadiant",
        reset = list(5L, "electric", "Electricity"),
        reset = list(5L, "gas", "NaturalGas")
    )
    # }}}
    # 21: AirConditioner:VariableRefrigerantFlow {{{
    dt21 <- trans_action(
        idf,
        "AirConditioner:VariableRefrigerantFlow",
        reset = list(67L, "electric", "Electricity")
    )
    # }}}

    # warning_reset {{{
    warning_reset <- function(
        idf,
        class,
        index = NULL,
        old = NULL,
        new = NULL
    ) {
        if (is.null(index)) {
            return(trans_action(idf, class))
        }

        dt <- trans_action(idf, class, reset = list(index, old, new))

        if (nrow(dt)) {
            warn(
                paste0(
                    "Default values for some fields in class ",
                    surround(class),
                    " have been changed from v7.2 to v8.0. ",
                    "Results may be different than previous. ",
                    "See InputOutputReference document for details."
                ),
                "trans_720_800"
            )
        }

        dt
    }
    # }}}
    # 22: ZoneHVAC:WaterToAirHeatPump {{{
    dt22 <- warning_reset(idf, "ZoneHVAC:WaterToAirHeatPump")
    # }}}
    # 23: AirLoopHVAC:UnitaryHeatPump:WaterToAir {{{
    dt23 <- warning_reset(idf, "AirLoopHVAC:UnitaryHeatPump:WaterToAir")
    # }}}
    # 24: Boiler:HotWater {{{
    dt24 <- warning_reset(
        idf,
        "Boiler:HotWater",
        15L,
        "VariableFlow",
        "LeavingSetpointModulated"
    )
    # }}}
    # 25: Chiller:Electric {{{
    dt25 <- warning_reset(
        idf,
        "Chiller:Electric",
        27L,
        "VariableFlow",
        "LeavingSetpointModulated"
    )
    # }}}
    # 26: Chiller:ConstantCOP {{{
    dt26 <- warning_reset(
        idf,
        "Chiller:ConstantCOP",
        11L,
        "VariableFlow",
        "LeavingSetpointModulated"
    )
    # }}}
    # 27: Chiller:EngineDriven {{{
    dt27 <- warning_reset(
        idf,
        "Chiller:EngineDriven",
        41L,
        "VariableFlow",
        "LeavingSetpointModulated"
    )
    # }}}
    # 28: Chiller:CombustionTurbine {{{
    dt28 <- warning_reset(
        idf,
        "Chiller:CombustionTurbine",
        54L,
        "VariableFlow",
        "LeavingSetpointModulated"
    )
    # }}}
    # 29: Chiller:Electric:EIR {{{
    dt29 <- warning_reset(
        idf,
        "Chiller:Electric:EIR",
        23L,
        "VariableFlow",
        "LeavingSetpointModulated"
    )
    # }}}
    # 30: Chiller:Electric:ReformulatedEIR {{{
    dt30 <- warning_reset(
        idf,
        "Chiller:Electric:ReformulatedEIR",
        21L,
        "VariableFlow",
        "LeavingSetpointModulated"
    )
    # }}}
    # 31: Chiller:Absorption {{{
    dt31 <- warning_reset(
        idf,
        "Chiller:Absorption",
        23L,
        "VariableFlow",
        "LeavingSetpointModulated"
    )
    # }}}
    # 32: Chiller:Absorption:Indirect {{{
    dt32 <- warning_reset(
        idf,
        "Chiller:Absorption:Indirect",
        16L,
        "VariableFlow",
        "LeavingSetpointModulated"
    )
    # }}}

    trans_commit_hop(
        idf,
        "8.0",
        target_cls,
        rbindlist(mget(paste0("dt", 1:32))),
        in_place = in_place,
        defer_ref = defer_ref,
        before_process = if (nrow(dt9_spm)) {
            function(new_idf) {
                trans_load_objects(
                    new_idf,
                    dt9_spm,
                    default = FALSE,
                    empty = FALSE,
                    defer_ref = defer_ref
                )
            }
        }
    )
}
# }}}
# trans_800_810 {{{
#' @importFrom checkmate assert_true
trans_funs$f800t810 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "8.0")

    target_cls <- c(
        "People", # 1
        "CoolingTower:SingleSpeed", # 2
        "CoolingTower:TwoSpeed", # 3
        "EvaporativeFluidCooler:SingleSpeed", # 4
        "EvaporativeFluidCooler:TwoSpeed", # 5
        "FluidCooler:TwoSpeed", # 6
        "HeatPump:WaterToWater:EquationFit:Heating", # 7
        "HeatPump:WaterToWater:EquationFit:Cooling", # 8
        "HeatPump:WaterToWater:ParameterEstimation:Heating", # 9
        "HeatPump:WaterToWater:ParameterEstimation:Cooling", # 10
        "HVACTemplate:Zone:PTAC", # 11
        "HVACTemplate:Zone:PTHP", # 12
        "HVACTemplate:Zone:WaterToAirHeatPump", # 13
        "HVACTemplate:System:Unitary", # 14
        "HVACTemplate:System:UnitaryHeatPump:AirToAir" # 15
    )

    # 1: People {{{
    dt1 <- trans_action(
        idf,
        "People",
        insert = list(16L, "ClothingInsulationSchedule"),
        insert = list(17L)
    )
    # }}}
    # 2: CoolingTower:SingleSpeed {{{
    dt2 <- trans_action(
        idf,
        class = "CoolingTower:SingleSpeed",
        min_fields = 12L,
        reset = list(8L, "autosize", "Autocalculate"),
        insert = list(9L),
        reset = list(10L, "autosize", "Autocalculate"),
        insert = list(11L),
        insert = list(13L),
        insert = list(16L)
    )
    # }}}
    # 3: CoolingTower:TwoSpeed {{{
    dt3 <- trans_action(
        idf,
        "CoolingTower:TwoSpeed",
        min_fields = 16L,
        reset = list(8L, "autosize", "Autocalculate"),
        insert = list(9L),
        reset = list(10L, "autosize", "Autocalculate"),
        insert = list(11L),
        insert = list(13L),
        reset = list(14L, "autosize", "Autocalculate"),
        insert = list(15L),
        reset = list(16L, "autosize", "Autocalculate"),
        insert = list(17L),
        insert = list(19L),
        insert = list(22L),
        insert = list(24L)
    )
    # }}}
    # 4: EvaporativeFluidCooler:SingleSpeed {{{
    dt4 <- trans_action(
        idf,
        "EvaporativeFluidCooler:SingleSpeed",
        min_fields = 9L,
        insert = list(9L)
    )
    # }}}
    # 5: EvaporativeFluidCooler:TwoSpeed {{{
    dt5 <- trans_action(
        idf,
        "EvaporativeFluidCooler:TwoSpeed",
        min_fields = 17L,
        reset = list(6L, "autosize", "Autocalculate"),
        insert = list(7L),
        reset = list(8L, "autosize", "Autocalculate"),
        insert = list(9L),
        insert = list(13L),
        insert = list(16L),
        reset = list(18L, "autosize", "Autocalculate"),
        insert = list(19L),
        insert = list(23L)
    )
    # }}}
    # 6: FluidCooler:TwoSpeed {{{
    dt6 <- trans_action(
        idf,
        "FluidCooler:TwoSpeed",
        min_fields = 16L,
        reset = list(6L, "autosize", "Autocalculate"),
        insert = list(7L),
        insert = list(10L),
        reset = list(17L, "autosize", "Autocalculate"),
        insert = list(18L),
        reset = list(19L, "autosize", "Autocalculate"),
        insert = list(20L)
    )
    # }}}
    # 7: HeatPump:WaterToWater:EquationFit:Heating {{{
    dt7 <- trans_action(
        idf,
        "HeatPump:WaterToWater:EquationFit:Heating",
        min_fields = 19L,
        delete = list(20L)
    )
    # }}}
    # 8: HeatPump:WaterToWater:EquationFit:Cooling {{{
    dt8 <- trans_action(
        idf,
        "HeatPump:WaterToWater:EquationFit:Cooling",
        min_fields = 19L,
        delete = list(20L)
    )
    # }}}
    # 9: HeatPump:WaterToWater:ParameterEstimation:Heating {{{
    dt9 <- trans_action(
        idf,
        "HeatPump:WaterToWater:ParameterEstimation:Heating",
        min_fields = 20L,
        delete = list(23L)
    )
    # }}}
    # 10: HeatPump:WaterToWater:ParameterEstimation:Cooling {{{
    dt10 <- trans_action(
        idf,
        "HeatPump:WaterToWater:ParameterEstimation:Cooling",
        min_fields = 20L,
        delete = list(23L)
    )
    # }}}

    # Batch ScheduleTypeLimits + Schedule:Constant additions for HVACTemplate:* {{{
    add_list <- vector("list", 6L)
    n_add <- 0L
    next_add_id <- 0L
    if (
        any(idf$is_valid_class(c(
            "HVACTemplate:Zone:PTAC",
            "HVACTemplate:Zone:PTHP",
            "HVACTemplate:Zone:WaterToAirHeatPump",
            "HVACTemplate:System:Unitary",
            "HVACTemplate:System:UnitaryHeatPump:AirToAir"
        )))
    ) {
        # check if there are any `Any Number` ScheduleTypeLimits objects
        need_stl <- if (idf$is_valid_class("ScheduleTypeLimits")) {
            nm_schtype <- idf$object_name(
                class = "ScheduleTypeLimits",
                simplify = TRUE
            )
            !any(stri_trans_tolower(nm_schtype) == "any number")
        } else {
            TRUE
        }
        if (need_stl) {
            next_add_id <- next_add_id + 1L
            n_add <- n_add + 1L
            add_list[[n_add]] <- data.table(
                id = next_add_id,
                class = "ScheduleTypeLimits",
                index = 1L,
                value = "Any Number"
            )
        }
    }
    # }}}
    # update_hvactemplate_fan {{{
    update_hvactemplate_fan <- function(idf, class, min_fields) {
        dt <- trans_action(idf, class = class, min_fields = min_fields)

        if (!nrow(dt)) {
            return(dt)
        }

        i_tgt <- collapse::whichv(dt$index, as.integer(min_fields))
        if (!length(i_tgt)) {
            return(dt)
        }

        val_low <- stri_trans_tolower(dt$value[i_tgt])
        is_cyc <- !is.na(val_low) & val_low == "cycling"
        is_cnt <- !is.na(val_low) & val_low == "continuous"
        hit <- which(is_cyc | is_cnt)
        if (!length(hit)) {
            return(dt)
        }

        i1 <- collapse::whichv(dt$index, 1L)
        nm1 <- dt$value[i1[collapse::fmatch(dt$id[i_tgt[hit]], dt$id[i1])]]
        is_cyc_hit <- is_cyc[hit]
        sch_suffix <- ifelse(
            is_cyc_hit,
            "CyclingFanSchedule",
            "ContinuousFanSchedule"
        )
        len <- 100L - nchar(paste0(class, sch_suffix)) - 1L
        nm <- stri_sub(nm1, to = len)
        nm[is.na(nm)] <- ""
        new_nm <- paste0(class, nm, sch_suffix)

        set(dt, i_tgt[hit], "value", new_nm)

        n_hit <- length(hit)
        sch_val <- ifelse(is_cyc_hit, "0", "1")
        n_add <<- n_add + 1L
        add_list[[n_add]] <<- data.table(
            id = rep(seq.int(next_add_id + 1L, length.out = n_hit), each = 3L),
            class = rep("Schedule:Constant", n_hit * 3L),
            index = rep(1:3, n_hit),
            value = as.character(rbind(new_nm, "Any Number", sch_val))
        )
        next_add_id <<- next_add_id + n_hit

        dt
    }
    # }}}
    # 11: HVACTemplate:Zone:PTAC {{{
    dt11 <- update_hvactemplate_fan(
        idf,
        "HVACTemplate:Zone:PTAC",
        min_fields = 13L
    )
    # }}}
    # 12: HVACTemplate:Zone:PTHP {{{
    dt12 <- update_hvactemplate_fan(
        idf,
        "HVACTemplate:Zone:PTHP",
        min_fields = 13L
    )
    # }}}
    # 13: HVACTemplate:Zone:WaterToAirHeatPump {{{
    dt13 <- update_hvactemplate_fan(
        idf,
        "HVACTemplate:Zone:WaterToAirHeatPump",
        min_fields = 13L
    )
    # }}}
    # 14: HVACTemplate:System:Unitary {{{
    dt14 <- update_hvactemplate_fan(
        idf,
        "HVACTemplate:System:Unitary",
        min_fields = 5L
    )
    # }}}
    # 15: HVACTemplate:System:UnitaryHeatPump:AirToAir {{{
    dt15 <- update_hvactemplate_fan(
        idf,
        "HVACTemplate:System:UnitaryHeatPump:AirToAir",
        min_fields = 7L
    )
    # }}}

    dt_add <- if (n_add) {
        rbindlist(add_list[seq_len(n_add)], use.names = TRUE)
    } else {
        data.table()
    }

    trans_commit_hop(
        idf,
        "8.1",
        target_cls,
        rbindlist(mget(paste0("dt", 1:15))),
        in_place = in_place,
        defer_ref = defer_ref,
        before_process = if (nrow(dt_add)) {
            function(new_idf) {
                trans_load_objects(
                    new_idf,
                    dt_add,
                    default = TRUE,
                    empty = FALSE,
                    defer_ref = defer_ref
                )
            }
        }
    )
}
# }}}
# trans_810_820 {{{
#' @importFrom checkmate assert_true
trans_funs$f810t820 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "8.1")

    target_cls <- c(
        "ZoneHVAC:UnitVentilator", # 1
        "ZoneHVAC:UnitHeater", # 2
        "PlantLoop", # 3
        "CondenserLoop", # 4
        "HVACTemplate:Plant:ChilledWaterLoop", # 5
        "HVACTemplate:Plant:HotWaterLoop", # 6
        "HVACTemplate:Plant:MixedWaterLoop", # 7
        "Sizing:System", # 8
        "ZoneHVAC:Baseboard:RadiantConvective:Water", # 9
        "ZoneHVAC:HighTemperatureRadiant", # 10
        "ZoneHVAC:Baseboard:RadiantConvective:Steam", # 11
        "ZoneHVAC:Baseboard:RadiantConvective:Electric", # 12
        "ZoneHVAC:Baseboard:Convective:Water", # 13
        "ZoneHVAC:Baseboard:Convective:Electric", # 14
        "ZoneHVAC:LowTemperatureRadiant:VariableFlow", # 15
        "ZoneHVAC:LowTemperatureRadiant:Electric" # 16
    )

    # 1: ZoneHVAC:UnitVentilator {{{
    dt1 <- trans_action(
        idf,
        "ZoneHVAC:UnitVentilator",
        min_fields = 16L,
        insert = list(17L)
    )
    # }}}
    # 2: ZoneHVAC:UnitHeater {{{
    dt2 <- trans_action(
        idf,
        class = "ZoneHVAC:UnitHeater",
        all = TRUE,
        add = list(15L)
    )
    if (nrow(dt2)) {
        dt2[,
            by = "id",
            value := {
                fantype <- value[[8L]]
                fantype[stri_trans_tolower(fantype) == "onoff"] <- "No"
                fantype[stri_trans_tolower(fantype) == "continuous"] <- "Yes"
                if (any(!fantype %in% c("No", "Yes"))) {
                    warn(
                        paste0(
                            "Invalid 'Fan Control Type' value for object [ID:",
                            id,
                            "] ",
                            "in class 'ZoneHVAC:UnitHeater' in original v8.1 IDF. ",
                            "Expected 'OnOff' or 'Continuous'. Assuming 'OnOff'..."
                        ),
                        "trans_810_820"
                    )
                    fantype[!fantype %in% c("No", "Yes")] <- "No"
                }
                c(value[c(1:7, 9:10)], value[15], fantype, value[11:14])
            }
        ]
    }
    # }}}
    # 3: PlantLoop {{{
    dt3 <- trans_action(
        idf,
        "PlantLoop",
        min_fields = 19L,
        reset = list(19L, "Sequential", "SequentialLoad"),
        reset = list(19L, "Uniform", "UniformLoad")
    )
    # }}}
    # 4: CondenserLoop {{{
    dt4 <- trans_action(
        idf,
        "CondenserLoop",
        min_fields = 19L,
        reset = list(19L, "Sequential", "SequentialLoad"),
        reset = list(19L, "Uniform", "UniformLoad")
    )
    # }}}
    # 5: HVACTemplate:Plant:ChilledWaterLoop {{{
    dt5 <- trans_action(
        idf,
        "HVACTemplate:Plant:ChilledWaterLoop",
        min_fields = 33L,
        reset = list(32L, "Sequential", "SequentialLoad"),
        reset = list(32L, "Uniform", "UniformLoad"),
        reset = list(33L, "Sequential", "SequentialLoad"),
        reset = list(33L, "Uniform", "UniformLoad")
    )
    # }}}
    # 6: HVACTemplate:Plant:HotWaterLoop {{{
    dt6 <- trans_action(
        idf,
        "HVACTemplate:Plant:HotWaterLoop",
        min_fields = 21L,
        reset = list(21L, "Sequential", "SequentialLoad"),
        reset = list(21L, "Uniform", "UniformLoad")
    )
    # }}}
    # 7: HVACTemplate:Plant:MixedWaterLoop {{{
    dt7 <- trans_action(
        idf,
        "HVACTemplate:Plant:MixedWaterLoop",
        min_fields = 17L,
        reset = list(17L, "Sequential", "SequentialLoad"),
        reset = list(17L, "Uniform", "UniformLoad")
    )
    # }}}
    # 8: Sizing:System {{{
    dt8 <- trans_action(
        idf,
        "Sizing:System",
        min_fields = 21L,
        insert = list(18:20),
        insert = list(23:26)
    )
    # }}}
    # 9: ZoneHVAC:Baseboard:RadiantConvective:Water {{{
    dt9 <- trans_action(
        idf,
        "ZoneHVAC:Baseboard:RadiantConvective:Water",
        min_fields = 8L,
        insert = list(7L, "HeatingDesignCapacity"),
        insert = list(9:10)
    )
    # }}}
    # 10: ZoneHVAC:HighTemperatureRadiant {{{
    dt10 <- trans_action(
        idf,
        "ZoneHVAC:HighTemperatureRadiant",
        min_fields = 4L,
        insert = list(4L, "HeatingDesignCapacity"),
        insert = list(6:7)
    )
    # }}}
    # 11: ZoneHVAC:Baseboard:RadiantConvective:Steam {{{
    dt11 <- trans_action(
        idf,
        "ZoneHVAC:Baseboard:RadiantConvective:Steam",
        min_fields = 4L,
        insert = list(5L, "HeatingDesignCapacity"),
        insert = list(6L, "Autosize"),
        insert = list(7:8)
    )
    # }}}
    # 12: ZoneHVAC:Baseboard:RadiantConvective:Electric {{{
    dt12 <- trans_action(
        idf,
        "ZoneHVAC:Baseboard:RadiantConvective:Electric",
        min_fields = 3L,
        insert = list(3L, "HeatingDesignCapacity"),
        insert = list(5:6)
    )
    # }}}
    # 13: ZoneHVAC:Baseboard:Convective:Water {{{
    dt13 <- trans_action(
        idf,
        "ZoneHVAC:Baseboard:Convective:Water",
        min_fields = 4L,
        insert = list(5L, "HeatingDesignCapacity"),
        insert = list(6L, "Autosize"),
        insert = list(7:8)
    )
    # }}}
    # 14: ZoneHVAC:Baseboard:Convective:Electric {{{
    dt14 <- trans_action(
        idf,
        "ZoneHVAC:Baseboard:Convective:Electric",
        min_fields = 4L,
        insert = list(3L, "HeatingDesignCapacity"),
        insert = list(5:6)
    )
    # }}}
    # 15: ZoneHVAC:LowTemperatureRadiant:VariableFlow {{{
    dt15 <- trans_action(
        idf,
        "ZoneHVAC:LowTemperatureRadiant:VariableFlow",
        min_fields = 12L,
        insert = list(8L, "HeatingDesignCapacity"),
        insert = list(9L, "Autosize"),
        insert = list(10:11),
        insert = list(17L, "CoolingDesignCapacity"),
        insert = list(18L, "Autosize"),
        insert = list(19:20)
    )
    # }}}
    # 16: ZoneHVAC:LowTemperatureRadiant:Electric {{{
    dt16 <- trans_action(
        idf,
        "ZoneHVAC:LowTemperatureRadiant:Electric",
        min_fields = 5L,
        insert = list(5L, "HeatingDesignCapacity"),
        insert = list(7:8)
    )
    # }}}

    trans_commit_hop(
        idf,
        "8.2",
        target_cls,
        rbindlist(mget(paste0("dt", 1:16))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_820_830 {{{
#' @importFrom checkmate assert_true
trans_funs$f820t830 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "8.2")

    target_cls <- c(
        "Chiller:Electric:ReformulatedEIR", # 1
        "Site:GroundDomain", # 2
        "GroundHeatExchanger:Vertical", # 3
        "EvaporativeCooler:Indirect:ResearchSpecial", # 4
        "EvaporativeCooler:Direct:ResearchSpecial" # 5
    )

    # 1: Chiller:Electric:ReformulatedEIR {{{
    dt1 <- trans_action(
        idf,
        "Chiller:Electric:ReformulatedEIR",
        min_fields = 10L,
        insert = list(10L, "LeavingCondenserWaterTemperature")
    )
    # }}}
    # 2: Site:GroundDomain {{{
    dt2 <- trans_action(
        idf,
        class = c("Site:GroundDomain:Slab" = "Site:GroundDomain")
    )
    # }}}
    # 3: GroundHeatExchanger:Vertical {{{
    dt3 <- trans_action(
        idf,
        "GroundHeatExchanger:Vertical",
        offset = list(11L, 4L)
    )
    if (nrow(dt3)) {
        dt3[index > 10L, index := index - 1L]
    }
    # }}}
    # 4: EvaporativeCooler:Indirect:ResearchSpecial {{{
    dt4 <- trans_action(
        idf,
        "EvaporativeCooler:Indirect:ResearchSpecial",
        all = TRUE,
        reset = list(4L, NA_character_),
        insert = list(5L:6L),
        insert = list(8L:9L),
        insert = list(11L, "1.0"),
        insert = list(12L, "Autosize"),
        reset = list(17L, "Autosize"),
        insert = list(20L)
    )
    if (nrow(dt4)) {
        dt4[
            dt4$index %iin% 13L:14L,
            value := {
                val <- suppressWarnings(as.double(value))
                value[1L] <- sprintf("%.5f", val[[2L]] / val[[1L]])
                value[2L] <- NA_character_
                value
            },
            by = "id"
        ]
    }
    # }}}
    # 5: EvaporativeCooler:Direct:ResearchSpecial {{{
    dt5 <- trans_action(
        idf,
        "EvaporativeCooler:Direct:ResearchSpecial",
        insert = list(4L),
        insert = list(6L:7L)
    )
    # }}}

    trans_commit_hop(
        idf,
        "8.3",
        target_cls,
        rbindlist(mget(paste0("dt", 1:5))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_830_840 {{{
#' @importFrom checkmate assert_true
trans_funs$f830t840 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "8.3")

    target_cls <- c(
        "Coil:WaterHeating:AirToWaterHeatPump", # 1
        "WaterHeater:Stratified", # 2
        "WaterHeater:HeatPump", # 3
        "Branch", # 4
        "ZoneHVAC:EquipmentList", # 5
        "PlantEquipmentList", # 6
        "EvaporativeCooler:Direct:ResearchSpecial", # 7
        "Controller:MechanicalVentilation", # 8
        "Site:GroundDomain:Slab", # 9
        "Site:GroundDomain:Basement", # 10
        "PipingSystem:Underground:Domain", # 11
        "Pipe:Underground", # 12
        "GroundHeatExchanger:HorizontalTrench", # 13
        "GroundHeatExchanger:Slinky", # 14
        "HVACTemplate:Plant:ChilledWaterLoop", # 15
        "HVACTemplate:Plant:HotWaterLoop", # 16
        "HVACTemplate:Plant:MixedWaterLoop", # 17
        "ZoneAirMassFlowConservation" # 18
    )

    # 1: Coil:WaterHeating:AirToWaterHeatPump {{{
    dt1 <- trans_action(
        idf,
        class = c(
            "Coil:WaterHeating:AirToWaterHeatPump:Pumped" = "Coil:WaterHeating:AirToWaterHeatPump"
        )
    )
    # }}}
    # 2: WaterHeater:Stratified {{{
    dt2 <- trans_action(
        idf,
        "WaterHeater:Stratified",
        all = TRUE,
        insert = list(64L:65L)
    )
    # }}}
    # 3: WaterHeater:HeatPump {{{
    dt3 <- trans_action(
        idf,
        all = TRUE,
        class = c(
            "WaterHeater:HeatPump:PumpedCondenser" = "WaterHeater:HeatPump"
        ),
        reset = list(
            21L,
            "Coil:WaterHeating:AirToWaterHeatPump",
            "Coil:WaterHeating:AirToWaterHeatPump:Pumped"
        ),
        insert = list(24L),
        add = list(37L:39L)
    )
    if (nrow(dt3)) {
        trans_ensure_reference(idf)
        dt3[,
            value := {
                if (is.na(value[17L])) {
                    heater_num <- 0L
                } else if (
                    stri_trans_tolower(value[17L]) == "waterheater:stratified"
                ) {
                    heater_num <- 0L
                } else if (stri_trans_tolower(value[36L]) == "heater1") {
                    heater_num <- 1L
                } else if (stri_trans_tolower(value[36L]) == "heater2") {
                    heater_num <- 2L
                } else {
                    heater_num <- 0L
                }
                value[36L] <- NA_character_

                if (heater_num > 0L) {
                    tank <- with_silent(idf$object(.BY$id)$ref_to_object(18L)[[
                        1L
                    ]])
                    if (length(tank)) {
                        if (
                            stri_trans_tolower(tank$class_name()) ==
                                "waterheater:stratified"
                        ) {
                            if (heater_num == 1L) {
                                value[37L] <- as.character(tank$Heater_1_Height)
                            } else {
                                value[37L] <- as.character(tank$Heater_2_Height)
                            }
                        }
                    }
                }
                value
            },
            by = "id"
        ]
    }
    # }}}
    # 4: Branch {{{
    dt4 <- trans_action(idf, "Branch")
    if (nrow(dt4)) {
        dt4[
            (index - 4L) %% 5L == 0L &
                stri_trans_tolower(value) == "waterheater:heatpump",
            value := "WaterHeater:HeatPump:PumpedCondenser"
        ]
    }
    # }}}
    # 5: ZoneHVAC:EquipmentList {{{
    dt5 <- trans_action(idf, "ZoneHVAC:EquipmentList")
    if (nrow(dt5)) {
        dt5[
            (index - 2L) %% 4L == 0L &
                stri_trans_tolower(value) == "waterheater:heatpump",
            value := "WaterHeater:HeatPump:PumpedCondenser"
        ]
    }
    # }}}
    # 6: PlantEquipmentList {{{
    dt6 <- trans_action(idf, "PlantEquipmentList")
    if (nrow(dt6)) {
        dt6[
            (index - 2L) %% 2L == 0L &
                stri_trans_tolower(value) == "waterheater:heatpump",
            value := "WaterHeater:HeatPump:PumpedCondenser"
        ]
    }
    # }}}
    # 7: EvaporativeCooler:Direct:ResearchSpecial {{{
    dt7 <- trans_action(
        idf,
        "EvaporativeCooler:Direct:ResearchSpecial",
        min_fields = 5L,
        insert = list(5L, "Autosize")
    )
    # }}}
    # 8: Controller:MechanicalVentilation {{{
    dt8 <- trans_action(
        idf,
        "Controller:MechanicalVentilation",
        reset = list(
            4L,
            "ProportionalControl",
            "ProportionalControlBasedonOccupancySchedule"
        )
    )
    # }}}
    ka_num <- 0L
    # 9: Site:GroundDomain:Slab {{{
    dt9 <- trans_action(idf, "Site:GroundDomain:Slab", all = TRUE)
    if (nrow(dt9)) {
        dt9_2 <- dt9[dt9$index %iin% c(1L, 5L:7L, 10L:12L)]
        set(dt9_2, NULL, "index", rowidv(dt9_2, "id"))
        set(
            dt9_2,
            NULL,
            "class",
            "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
        )
        i1 <- collapse::whichv(dt9_2$index, 1L)
        if (length(i1)) {
            set(dt9_2, i1, "value", paste("KATemp", seq_along(i1) + ka_num))
        }

        dt9_1 <- dt9[collapse::whichv(dt9$index, 12L, invert = TRUE)]
        i10 <- collapse::whichv(dt9_1$index, 10L)
        if (length(i10)) {
            set(
                dt9_1,
                i10,
                "value",
                "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
            )
        }
        i11 <- collapse::whichv(dt9_1$index, 11L)
        if (length(i11)) {
            set(dt9_1, i11, "value", paste("KATemp", seq_along(i11) + ka_num))
        }
        set(dt9_1, NULL, "index", rowidv(dt9_1, "id"))

        dt9 <- rbindlist(list(dt9_1, dt9_2))
        ka_num <- ka_num + length(unique(dt9_1$id))
    }
    # }}}
    # 10: Site:GroundDomain:Basement {{{
    dt10 <- trans_action(idf, "Site:GroundDomain:Basement", all = TRUE)
    if (nrow(dt10)) {
        dt10_2 <- dt10[dt10$index %iin% c(1L, 5L:7L, 10L:12L)]
        set(dt10_2, NULL, "index", rowidv(dt10_2, "id"))
        set(
            dt10_2,
            NULL,
            "class",
            "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
        )
        i1 <- collapse::whichv(dt10_2$index, 1L)
        if (length(i1)) {
            set(dt10_2, i1, "value", paste("KATemp", seq_along(i1) + ka_num))
        }

        dt10_1 <- dt10[collapse::whichv(dt10$index, 12L, invert = TRUE)]
        i10 <- collapse::whichv(dt10_1$index, 10L)
        if (length(i10)) {
            set(
                dt10_1,
                i10,
                "value",
                "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
            )
        }
        i11 <- collapse::whichv(dt10_1$index, 11L)
        if (length(i11)) {
            set(dt10_1, i11, "value", paste("KATemp", seq_along(i11) + ka_num))
        }
        set(dt10_1, NULL, "index", rowidv(dt10_1, "id"))

        dt10 <- rbindlist(list(dt10_1, dt10_2))
        ka_num <- ka_num + length(unique(dt10_1$id))
    }
    # }}}
    # 11: PipingSystem:Underground:Domain {{{
    dt11 <- trans_action(idf, "PipingSystem:Underground:Domain", all = TRUE)
    if (nrow(dt11)) {
        dt11_2 <- dt11[dt11$index %iin% c(1L, 14L:16L, 19L:21L)]
        set(dt11_2, NULL, "index", rowidv(dt11_2, "id"))
        set(
            dt11_2,
            NULL,
            "class",
            "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
        )
        i1 <- collapse::whichv(dt11_2$index, 1L)
        if (length(i1)) {
            set(dt11_2, i1, "value", paste("KATemp", seq_along(i1) + ka_num))
        }

        dt11_1 <- dt11[collapse::whichv(dt11$index, 21L, invert = TRUE)]
        i19 <- collapse::whichv(dt11_1$index, 19L)
        if (length(i19)) {
            set(
                dt11_1,
                i19,
                "value",
                "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
            )
        }
        i20 <- collapse::whichv(dt11_1$index, 20L)
        if (length(i20)) {
            set(dt11_1, i20, "value", paste("KATemp", seq_along(i20) + ka_num))
        }
        set(dt11_1, NULL, "index", rowidv(dt11_1, "id"))

        dt11 <- rbindlist(list(dt11_1, dt11_2))
        ka_num <- ka_num + length(unique(dt11_1$id))
    }
    # }}}
    # 12: Pipe:Underground {{{
    dt12 <- trans_action(idf, "Pipe:Underground", all = TRUE)
    if (nrow(dt12)) {
        trans_ensure_reference(idf)
        dt12_2 <- dt12[dt12$index %iin% c(1L:3L, 8L:11L)]
        set(dt12_2, NULL, "index", rowidv(dt12_2, "id"))
        set(
            dt12_2,
            NULL,
            "class",
            "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
        )
        i1 <- collapse::whichv(dt12_2$index, 1L)
        if (length(i1)) {
            set(dt12_2, i1, "value", paste("KATemp", seq_along(i1) + ka_num))
        }
        dt12_2[
            dt12_2$index %iin% 2L:4L,
            value := {
                # get material properties
                mat <- with_silent(idf$object(.BY$id)$ref_to_object(
                    8L,
                    "Material"
                )[[1L]])
                if (length(mat)) {
                    value <- mat$value(simplify = TRUE)[2L:4L]
                }
                value
            },
            by = "id"
        ]

        dt12_1 <- dt12[collapse::whichv(dt12$index, 11L, invert = TRUE)]
        i9 <- collapse::whichv(dt12_1$index, 9L)
        if (length(i9)) {
            set(
                dt12_1,
                i9,
                "value",
                "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
            )
        }
        i10 <- collapse::whichv(dt12_1$index, 10L)
        if (length(i10)) {
            set(dt12_1, i10, "value", paste("KATemp", seq_along(i10) + ka_num))
        }
        set(dt12_1, NULL, "index", rowidv(dt12_1, "id"))

        dt12 <- rbindlist(list(dt12_1, dt12_2))
        ka_num <- ka_num + length(unique(dt12_1$id))
    }
    # }}}
    # 13: GroundHeatExchanger:HorizontalTrench {{{
    dt13 <- trans_action(
        idf,
        "GroundHeatExchanger:HorizontalTrench",
        all = TRUE
    )
    if (nrow(dt13)) {
        dt13_2 <- dt13[dt13$index %iin% c(1L, 11L:13L, 19L:21L)]
        set(dt13_2, NULL, "index", rowidv(dt13_2, "id"))
        set(
            dt13_2,
            NULL,
            "class",
            "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
        )
        i1 <- collapse::whichv(dt13_2$index, 1L)
        if (length(i1)) {
            set(dt13_2, i1, "value", paste("KATemp", seq_along(i1) + ka_num))
        }

        dt13_1 <- dt13[collapse::whichv(dt13$index, 21L, invert = TRUE)]
        i19 <- collapse::whichv(dt13_1$index, 19L)
        if (length(i19)) {
            set(
                dt13_1,
                i19,
                "value",
                "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
            )
        }
        i20 <- collapse::whichv(dt13_1$index, 20L)
        if (length(i20)) {
            set(dt13_1, i20, "value", paste("KATemp", seq_along(i20) + ka_num))
        }
        set(dt13_1, NULL, "index", rowidv(dt13_1, "id"))

        dt13 <- rbindlist(list(dt13_1, dt13_2))
        ka_num <- ka_num + length(unique(dt13_1$id))
    }
    # }}}
    # 14: GroundHeatExchanger:Slinky {{{
    dt14 <- trans_action(idf, "GroundHeatExchanger:Slinky", all = TRUE)
    if (nrow(dt14)) {
        dt14_2 <- dt14[dt14$index %iin% c(1L, 5L:7L, 20L:22L)]
        set(dt14_2, NULL, "index", rowidv(dt14_2, "id"))
        set(
            dt14_2,
            NULL,
            "class",
            "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
        )
        i1 <- collapse::whichv(dt14_2$index, 1L)
        if (length(i1)) {
            set(dt14_2, i1, "value", paste("KATemp", seq_along(i1) + ka_num))
        }

        dt14_1 <- dt14[collapse::whichv(dt14$index, 22L, invert = TRUE)]
        i20 <- collapse::whichv(dt14_1$index, 20L)
        if (length(i20)) {
            set(
                dt14_1,
                i20,
                "value",
                "Site:GroundTemperature:Undisturbed:KusudaAchenbach"
            )
        }
        i21 <- collapse::whichv(dt14_1$index, 21L)
        if (length(i21)) {
            set(dt14_1, i21, "value", paste("KATemp", seq_along(i21) + ka_num))
        }
        set(dt14_1, NULL, "index", rowidv(dt14_1, "id"))

        dt14 <- rbindlist(list(dt14_1, dt14_2))
        ka_num <- ka_num + length(unique(dt14_1$id))
    }
    # }}}
    # 15: HVACTemplate:Plant:ChilledWaterLoop {{{
    dt15 <- trans_action(
        idf,
        "HVACTemplate:Plant:ChilledWaterLoop",
        reset = list(32L, "Sequential", "SequentialLoad"),
        reset = list(32L, "Uniform", "UniformLoad"),
        reset = list(33L, "Sequential", "SequentialLoad"),
        reset = list(33L, "Uniform", "UniformLoad")
    )
    # }}}
    # 16: HVACTemplate:Plant:HotWaterLoop {{{
    dt16 <- trans_action(
        idf,
        "HVACTemplate:Plant:HotWaterLoop",
        reset = list(21L, "Sequential", "SequentialLoad"),
        reset = list(21L, "Uniform", "UniformLoad")
    )
    # }}}
    # 17: HVACTemplate:Plant:MixedWaterLoop {{{
    dt17 <- trans_action(
        idf,
        "HVACTemplate:Plant:MixedWaterLoop",
        reset = list(17L, "Sequential", "SequentialLoad"),
        reset = list(17L, "Uniform", "UniformLoad")
    )
    # }}}
    # 18: ZoneAirMassFlowConservation {{{
    dt18 <- trans_action(
        idf,
        "ZoneAirMassFlowConservation",
        add = list(3L, "MixingSourceZonesOnly")
    )
    if (nrow(dt18)) {
        dt18[,
            value := {
                if (stri_trans_tolower(value[1L]) != "yes") {
                    value[2L] <- "None"
                }
                value
            },
            by = "id"
        ]
    }
    # }}}

    trans_commit_hop(
        idf,
        "8.4",
        target_cls,
        rbindlist(mget(paste0("dt", 1:18))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_840_850 {{{
#' @importFrom checkmate assert_true
trans_funs$f840t850 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "8.4")

    target_cls <- c(
        "EnergyManagementSystem:Actuator" # 1
    )

    # 1: EnergyManagementSystem:Actuator {{{
    dt <- trans_action(
        idf,
        "EnergyManagementSystem:Actuator",
        reset = list(
            4L,
            "outdoor air dryblub temperature",
            "Outdoor Air Drybulb Temperature"
        ),
        reset = list(
            4L,
            "outdoor air wetblub temperature",
            "Outdoor Air Wetbulb Temperature"
        )
    )
    # }}}

    trans_commit_hop(
        idf,
        "8.5",
        target_cls,
        dt,
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_850_860 {{{
#' @importFrom checkmate assert_true
trans_funs$f850t860 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "8.5")

    target_cls <- c(
        "Exterior:FuelEquipment", # 1
        "HVACTemplate:System:UnitarySystem", # 2
        "HVACTemplate:System:Unitary", # 3
        "ChillerHeater:Absorption:DirectFired", # 4
        "SetpointManager:SingleZone:Humidity:Minimum", # 5
        "SetpointManager:SingleZone:Humidity:Maximum", # 6
        "AirTerminal:SingleDuct:VAV:Reheat", # 7
        "Branch", # 8
        "AirTerminal:SingleDuct:InletSideMixer", # 9
        "AirTerminal:SingleDuct:SupplySideMixer", # 10
        "ZoneHVAC:AirDistributionUnit", # 11
        "OtherEquipment", # 12
        "Coil:Heating:Gas", # 13
        "Daylighting:Controls", # 14
        "Daylighting:DELight:ReferencePoint", # 15
        "Daylighting:DELight:Controls", # 16
        "MaterialProperty:MoisturePenetrationDepth:Settings", # 17
        "EnergyManagementSystem:Actuator" # 18
    )

    # SPECIAL
    # replace all "Coil:Heating:Gas" with "Coil:Heating:Fuel"
    idf_env <- get_priv_env(idf)$idf_env()
    i_chg <- collapse::whichv(
        stri_detect_fixed(
            .subset2(idf_env$value, "value_chr"),
            "coil:heating:gas",
            case_insensitive = TRUE
        ),
        TRUE
    )
    if (length(i_chg)) {
        idf_state_detach(idf_env, "value")
        set(idf_env$value, i_chg, "value_chr", "Coil:Heating:Fuel")
        idf_state_bump(idf_env)
    }

    # 1: Exterior:FuelEquipment {{{
    dt1 <- trans_action(
        idf,
        "Exterior:FuelEquipment",
        reset = list(2L, "Gas", "NaturalGas"),
        reset = list(2L, "LPG", "PropaneGas")
    )
    # }}}
    # 2: HVACTemplate:System:UnitarySystem {{{
    dt2 <- trans_action(
        idf,
        "HVACTemplate:System:UnitarySystem",
        all = TRUE,
        delete = list(57)
    )
    if (nrow(dt2)) {
        dt2[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 3: HVACTemplate:System:Unitary {{{
    dt3 <- trans_action(
        idf,
        "HVACTemplate:System:Unitary",
        all = TRUE,
        delete = list(40L)
    )
    if (nrow(dt3)) {
        dt3[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 4: ChillerHeater:Absorption:DirectFired {{{
    dt4 <- trans_action(
        idf,
        "ChillerHeater:Absorption:DirectFired",
        delete = list(33L)
    )
    if (nrow(dt4)) {
        dt4[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 5: SetpointManager:SingleZone:Humidity:Minimum {{{
    dt5 <- trans_action(
        idf,
        "SetpointManager:SingleZone:Humidity:Minimum",
        delete = list(2:3)
    )
    if (nrow(dt5)) {
        dt5[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 6: SetpointManager:SingleZone:Humidity:Maximum {{{
    dt6 <- trans_action(
        idf,
        "SetpointManager:SingleZone:Humidity:Maximum",
        delete = list(2:3)
    )
    if (nrow(dt2)) {
        dt6[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 7: AirTerminal:SingleDuct:VAV:Reheat {{{
    dt7 <- trans_action(idf, "AirTerminal:SingleDuct:VAV:Reheat", all = TRUE)
    if (nrow(dt7)) {
        dt7[,
            value := {
                if (
                    !anyNA(value[16L:18L]) &
                        stri_trans_tolower(value[16]) == "reverse"
                ) {
                    value[16] <- "ReverseWithLimits"
                }
                value
            },
            by = "id"
        ]
    }
    # }}}
    # 8: Branch {{{
    dt8 <- trans_action(
        idf,
        "Branch",
        delete = list(2),
        delete = list(8, step = 5)
    )
    if (nrow(dt8)) {
        dt8[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 9: AirTerminal:SingleDuct:InletSideMixer {{{
    dt9 <- trans_action(
        idf,
        all = TRUE,
        class = c(
            "AirTerminal:SingleDuct:Mixer" = "AirTerminal:SingleDuct:InletSideMixer"
        ),
        add = list(7L, "InletSide")
    )
    # }}}
    # 10: AirTerminal:SingleDuct:SupplySideMixer {{{
    dt10 <- trans_action(
        idf,
        all = TRUE,
        class = c(
            "AirTerminal:SingleDuct:Mixer" = "AirTerminal:SingleDuct:SupplySideMixer"
        ),
        add = list(7L, "SupplySide")
    )
    # }}}
    # 11: ZoneHVAC:AirDistributionUnit {{{
    dt11 <- trans_action(
        idf,
        "ZoneHVAC:AirDistributionUnit",
        all = TRUE,
        reset = list(
            3L,
            "AirTerminal:SingleDuct:InletSideMixer",
            "AirTerminal:SingleDuct:InletSideMixer"
        ),
        reset = list(
            3L,
            "AirTerminal:SingleDuct:SupplySideMixer",
            "AirTerminal:SingleDuct:InletSideMixer"
        )
    )
    # }}}
    # 12: OtherEquipment {{{
    dt12 <- trans_action(idf, "OtherEquipment", insert = list(2L, "None"))
    # }}}
    # 13: Coil:Heating:Gas {{{
    dt13 <- trans_action(
        idf,
        min_fields = 2L,
        class = c("Coil:Heating:Fuel" = "Coil:Heating:Gas"),
        insert = list(3L, "NaturalGas")
    )
    # }}}
    # 14: Daylighting:Controls {{{
    dt14_1 <- trans_action(
        idf,
        "Daylighting:Controls",
        all = TRUE,
        offset = list(
            c(20L, 16:19, 13L, 14:15, 9L, 11L, 10L, 12L),
            c(4L, 6:9, 5L, 11:12, 15L, 16L, 18L, 19L)
        ),
        add = list(c(10L, 13L, 14L, 17L)),
        reset = list(3L, "SplitFlux"),
        reset = list(8L, "0", NA_character_),
        reset = list(13L, NA_character_)
    )

    if (!nrow(dt14_1)) {
        dt14_2 <- data.table()
        dt14_3 <- data.table()
    } else {
        dt14_1[,
            value := {
                nm <- if (is.na(value[1L])) "" else value[1L]
                value[10L] <- paste0(nm, "_DaylRefPt1")
                value[14L] <- paste0(nm, "_DaylRefPt1")
                if (value[2L] == "2") {
                    value[17L] <- paste0(nm, "_DaylRefPt2")
                } else {
                    value[17L:19L] <- NA_character_
                }
                value[2L] <- value[1L]
                value[1L] <- paste0(nm, "_DaylCtrl")

                value
            },
            by = "id"
        ]

        # remove #2 ref point if applicable
        obj_id <- dt14_1[
            dt14_1$index %iin% 17L:19L,
            list(all(is.na(value))),
            by = "id"
        ][V1 == TRUE, id]
        if (length(obj_id)) {
            dt14_1 <- dt14_1[
                !data.table::CJ(id = obj_id, index = 17L:19L),
                on = c("id", "index")
            ]
        }

        i5 <- collapse::whichv(dt14_1$index, 5L)
        if (length(i5)) {
            v5 <- dt14_1$value[i5]
            new_v5 <- rep("Continuous", length(v5))
            new_v5[collapse::whichv(v5, "2")] <- "Stepped"
            new_v5[collapse::whichv(v5, "3")] <- "ContinuousOff"
            set(dt14_1, i5, "value", new_v5)
        }

        # add reference points
        dt14_2 <- trans_action(
            idf,
            all = TRUE,
            class = c("Daylighting:ReferencePoint" = "Daylighting:Controls")
        )
        dt14_3 <- dt14_2[dt14_2$index %iin% c(1L, 2L, 6L:8L)]

        dt14_2 <- dt14_2[index <= 5L]
        dt14_2[,
            value := {
                value[2L] <- value[1L]
                value[1L] <- if (is.na(value[1L])) {
                    "_DaylRefPt1"
                } else {
                    paste0(value[1L], "_DaylRefPt1")
                }
                value
            },
            by = "id"
        ]

        obj_id <- dt14_3$id[intersect(
            collapse::whichv(dt14_3$index, 2L),
            collapse::whichv(dt14_3$value, "2")
        )]
        if (!length(obj_id)) {
            dt14_3 <- data.table()
        } else {
            dt14_3 <- dt14_3[dt14_3$id %iin% obj_id]
            dt14_3[dt14_3$index %iin% 6L:8L, index := c(3L:5L), by = "id"]
            dt14_3[,
                value := {
                    value[2L] <- value[1L]
                    value[1L] <- if (is.na(value[1L])) {
                        "_DaylRefPt2"
                    } else {
                        paste0(value[1L], "_DaylRefPt2")
                    }
                    value
                },
                by = "id"
            ]
            # in order to distinguish from first ref point's id
            dt14_3[, id := -id]
        }
    }
    dt14 <- rbindlist(list(dt14_1, dt14_2, dt14_3))
    # }}}
    # 15: Daylighting:DELight:ReferencePoint {{{
    dt15 <- trans_action(
        idf,
        all = TRUE,
        class = c(
            "Daylighting:ReferencePoint" = "Daylighting:DELight:ReferencePoint"
        )
    )
    if (nrow(dt15)) {
        trans_ensure_reference(idf)
        dt15 <- dt15[index <= 5L]
        nm_zone <- vcapply(unique(dt15$id), function(id) {
            zone <- with_silent(idf$object(id)$ref_to_object(
                2L,
                class = "Zone",
                depth = NULL
            )[[1L]])
            if (!length(zone)) NA_character_ else zone$value(2)[[1L]]
        })
        i2 <- collapse::whichv(dt15$index, 2L)
        if (length(i2)) set(dt15, i2, "value", nm_zone)
    }
    # }}}
    # 16: Daylighting:DElight:Controls {{{
    dt16 <- trans_action(
        idf,
        all = TRUE,
        class = c("Daylighting:Controls" = "Daylighting:DELight:Controls"),
        insert = list(3L, "DElight"),
        insert = list(4L, NA_character_),
        add = list(11L:13L, c("0", NA_character_, NA_character_))
    )
    if (nrow(dt16)) {
        dt16_1 <- dt16[index <= 13L][,
            value := {
                if (is.na(value[5L])) {
                    value[5L] <- "Continuous"
                } else if (value[5L] == "1") {
                    value[5L] <- "Continuous"
                } else if (value[5L] == "2") {
                    value[5L] <- "Stepped"
                } else if (value[5L] == "3") {
                    value[5L] <- "ContinuousOff"
                } else {
                    value[5L] <- "Continuous"
                }

                val <- value[8L]
                if (!is.na(value[8L]) && value[8L] == "0") {
                    value[8L] <- NA_character_
                }
                value[13L] <- value[10L]
                value[10L] <- NA_character_

                value
            },
            by = "id"
        ]

        # extract reference point name, zone name, and illuminance setpoint
        trans_ensure_reference(idf)
        dt16_2 <- lapply(unique(dt16_1$id), function(id) {
            refp <- with_silent(idf$object(id)$ref_by_object(
                1L,
                class = "Daylighting:DELight:ReferencePoint"
            ))
            if (!length(refp)) {
                data.table()
            } else {
                dt <- refp$to_table(all = TRUE)[index %in% c(1L, 6L, 7L)]
                # update object id
                set(dt, NULL, "id", id)
                set(dt, NULL, "class", "Daylighting:Controls")
                set(dt, NULL, "index", seq.int(nrow(dt)) + 13L)
            }
        })

        dt16 <- rbindlist(c(list(dt16_1), dt16_2))
        setorderv(dt16, c("id", "index"))
    }
    # }}}
    # 17: MaterialProperty:MoisturePenetrationDepth:Settings {{{
    dt17 <- trans_action(
        idf,
        all = TRUE,
        class = "MaterialProperty:MoisturePenetrationDepth:Settings",
        add = list(7L:10L, "0")
    )
    if (nrow(dt17)) {
        # cal_mu_empd {{{
        # reference: CalculateMuEMPD() in UtilityRoutines.f90 under Transition
        cal_mu_empd <- function(a, b, c, d, d_empd, density) {
            TEMP <- 24
            RH <- 0.45
            P_ambient <- 101325
            Seconds <- 24L * 60L * 60L

            slope_MC <- a * b * RH**(b - 1) + c * d * RH**(d - 1)
            PV_sat <- psat_fn_tdb(TEMP) * 1000
            diffusivity_EMPD <- d_empd**2 *
                3.1415926535 *
                slope_MC *
                density /
                (Seconds * PV_sat)
            diffusivity_air <- 2.0e-7 * (TEMP + 273.15)**0.81 / P_ambient
            diffusivity_air / diffusivity_EMPD
        }
        # }}}
        # psat_fn_tdb {{{
        # reference: GetSatVapPressFromDryBulb() in UtilityRoutines.f90 under Transition
        psat_fn_tdb <- function(tdb) {
            tk <- tdb + 273.15
            C1 <- -5674.5359
            C2 <- 6.3925247
            C3 <- -0.009677843
            C4 <- 0.00000062215701
            C5 <- 2.0747825E-09
            C6 <- -9.484024E-13
            C7 <- 4.1635019
            C8 <- -5800.2206
            C9 <- 1.3914993
            C10 <- -0.048640239
            C11 <- 0.000041764768
            C12 <- -0.000000014452093
            C13 <- 6.5459673
            psat <- rep(NA_real_, length(tdb))
            psat[tdb <= 0] <- exp(
                C1 /
                    tk +
                    C2 +
                    C3 * tk +
                    C4 * tk**2 +
                    C5 * tk**3 +
                    C6 * tk**4 +
                    C7 * log(tk)
            ) /
                1000
            psat[tdb > 0] <- exp(
                C8 /
                    tk +
                    C9 +
                    C10 * tk +
                    C11 * tk**2 +
                    C12 * tk**3 +
                    C13 * log(tk)
            ) /
                1000
            psat
        }
        # }}}
        trans_ensure_reference(idf)
        dt17 <- dt17[,
            by = "id",
            value := {
                value[7L] <- value[2L]

                # get material density
                mat <- with_silent(idf$object(.BY$id)$ref_to_object(
                    1L,
                    "Material"
                )[[1L]])
                if (length(mat)) {
                    den <- mat$Density
                } else {
                    warn(
                        paste0(
                            "Material match issue:\n",
                            "Did not find a matched material component for name '",
                            value[[1L]],
                            "' referenced in class ",
                            "'MaterialProperty:MoisturePenetrationDepth:Settings'."
                        ),
                        "tran_850_860"
                    )
                    den <- NA_real_
                }

                # calculate
                coeffs <- suppressWarnings(as.double(value[3L:6L]))
                d_empd <- suppressWarnings(as.double(value[2L]))
                mu <- cal_mu_empd(
                    coeffs[1L],
                    coeffs[2L],
                    coeffs[3L],
                    coeffs[4L],
                    d_empd,
                    den
                )
                if (is.na(mu)) {
                    value[2L] <- paste0(
                        "Could not find Material Match for ",
                        if (is.na(value[1L])) "" else value[1L]
                    )
                } else {
                    value[2L] <- sprintf("%.7f", mu)
                }
                value
            }
        ]
    }
    # }}}
    # 18: EnergyManagementSystem:Actuator {{{
    dt18 <- trans_action(
        idf,
        "EnergyManagementSystem:Actuator",
        reset = list(
            4L,
            "outdoor air dryblub temperature",
            "Outdoor Air Drybulb Temperature"
        ),
        reset = list(
            4L,
            "outdoor air wetblub temperature",
            "Outdoor Air Wetbulb Temperature"
        )
    )
    # }}}
    # 19: Output:Variable (DIRECTLY UPDATE) {{{
    # For Output:Variable that reference a specific Daylighting:Controls object
    # need update to the new reference point name
    dt19 <- data.table()
    if (idf$is_valid_class("Output:Variable")) {
        dt19 <- idf$to_table(class = "Output:Variable", wide = TRUE)
        set(
            dt19,
            NULL,
            "key_value",
            stri_trans_tolower(stri_trim_both(dt19$`Key Value`))
        )
        set(
            dt19,
            NULL,
            "variable_name",
            stri_trans_tolower(stri_trim_both(dt19$`Variable Name`))
        )

        dt19_1 <- dt19[
            key_value != "*" &
                stri_sub(variable_name, to = 27L) ==
                    "daylighting reference point"
        ]
        if (nrow(dt19_1)) {
            # DELight Reference Point
            if (nrow(dt15)) {
                refpt <- dt15[
                    index == 1L,
                    list(
                        id,
                        key_value = stri_trans_tolower(stri_trim_both(value))
                    )
                ]
                dt19_1[
                    !refpt,
                    on = "key_value",
                    list(
                        id,
                        class,
                        index = 1L,
                        value = paste0(stri_trim_both(`Key Value`), "_DaylCtrl")
                    )
                ]
            } else {
                dt19_1 <- dt19_1[, list(
                    id,
                    class = class,
                    index = 1L,
                    value = paste0(stri_trim_both(`Key Value`), "_DaylCtrl")
                )]
            }
            set(dt19_1, NULL, c("key_value", "variable_name"), NULL)
            dt19_1 <- dt_to_load(dt19_1)
        } else {
            dt19_1 <- data.table()
        }

        dt19_2 <- dt19[
            key_value != "*" &
                variable_name == "daylighting lighting power multiplier"
        ]
        if (nrow(dt19_2)) {
            # DELight Reference Point
            if (nrow(dt15)) {
                refpt <- dcast.data.table(
                    dt15[dt15$index %iin% 1:2],
                    id + class ~ field,
                    value.var = "value"
                )
                # add control name
                refpt[,
                    `:=`(ctrlname = idf$object(id[[1L]])$value(2L)[[1L]]),
                    by = "id"
                ]
                dt19_2 <- dt19_2[
                    refpt,
                    on = c("key_value" = "DElight Name"),
                    list(id, class, index = 1L, value = ctrlname),
                    nomatch = 0L
                ]
            } else {
                dt19_2 <- dt19_2[, list(
                    id,
                    class = class,
                    index = 1L,
                    value = paste0(stri_trim_both(`Key Value`), "_DaylCtrl")
                )]
            }
        } else {
            dt19_2 <- data.table()
        }

        dt19 <- rbindlist(list(dt19_1, dt19_2), fill = TRUE)
    }
    # }}}

    trans_commit_hop(
        idf,
        "8.6",
        target_cls,
        rbindlist(mget(paste0("dt", 1:18))),
        in_place = in_place,
        defer_ref = defer_ref,
        before_process = if (nrow(dt19)) {
            function(new_idf) new_idf$update(dt19, .default = FALSE)
        }
    )
}
# }}}
# trans_860_870 {{{
#' @importFrom checkmate assert_true
trans_funs$f860t870 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "8.6")

    target_cls <- c(
        "Coil:Cooling:DX:MultiSpeed", # 1
        "Coil:Heating:DX:MultiSpeed", # 2
        "CoolingTower:SingleSpeed", # 3
        "CoolingTower:TwoSpeed", # 4
        "CoolingTower:VariableSpeed:Merkel", # 5
        "AirflowNetwork:SimulationControl", # 6
        "ZoneCapacitanceMultiplier:ResearchSpecial", # 7
        "WaterHeater:HeatPump:WrappedCondenser", # 8
        "AirflowNetwork:Distribution:Component:Duct" # 9
    )

    # 1: Coil:Cooling:DX:MultiSpeed {{{
    dt1 <- trans_action(
        idf,
        "Coil:Cooling:DX:MultiSpeed",
        reset = list(16, NA_character_, "NaturalGas"),
        reset = list(16, "PropaneGas", "Propane")
    )
    # }}}
    # 2: Coil:Heating:DX:MultiSpeed {{{
    dt2 <- trans_action(
        idf,
        "Coil:Heating:DX:MultiSpeed",
        reset = list(16, NA_character_, "NaturalGas"),
        reset = list(16, "PropaneGas", "Propane")
    )
    # }}}
    # 3: CoolingTower:SingleSpeed {{{
    dt3 <- trans_action(idf, "CoolingTower:SingleSpeed", insert = list(17:20))
    # }}}
    # 4: CoolingTower:TwoSpeed {{{
    dt4 <- trans_action(idf, "CoolingTower:TwoSpeed", insert = list(25:28))
    # }}}
    # 5: CoolingTower:VariableSpeed:Merkel {{{
    dt5 <- trans_action(
        idf,
        "CoolingTower:VariableSpeed:Merkel",
        insert = list(25:28)
    )
    # }}}
    # 6: AirflowNetwork:SimulationControl {{{
    dt6 <- trans_action(
        idf,
        "AirflowNetwork:SimulationControl",
        delete = list(4L)
    )
    if (nrow(dt6)) {
        dt6[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 7: ZoneCapacitanceMultiplier:ResearchSpecial {{{
    dt7 <- trans_action(
        idf,
        "ZoneCapacitanceMultiplier:ResearchSpecial",
        insert = list(1:2, c("Multiplier", NA_character_))
    )
    # }}}
    # 8: WaterHeater:HeatPump:WrappedCondenser {{{
    dt8 <- trans_action(
        idf,
        "WaterHeater:HeatPump:WrappedCondenser",
        reset = list(35, "MutuallyExlcusive", "MutuallyExclusive")
    )
    # }}}
    # 9: AirflowNetwork:Distribution:Component:Duct {{{
    dt9 <- trans_action(
        idf,
        "AirflowNetwork:Distribution:Component:Duct",
        all = TRUE,
        add = list(9:10)
    )
    if (nrow(dt9)) {
        dt9[
            index >= 7L,
            value := {
                AFNDuctFracRcond <- 0.815384615
                AFNDuctFracRout <- 0.153846154
                AFNDuctFracRin <- 0.030769231

                val <- suppressWarnings(as.double(value))
                # 7
                value[1L] <- sprintf("%.6f", val[1L] / AFNDuctFracRcond)
                # 9
                value[3L] <- sprintf("%.6f", val[1L] / AFNDuctFracRout)
                # 10
                value[4L] <- sprintf("%.6f", val[1L] / AFNDuctFracRin)

                value
            },
            by = "id"
        ]
    }
    # }}}

    trans_commit_hop(
        idf,
        "8.7",
        target_cls,
        rbindlist(mget(paste0("dt", 1:9))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_870_880 {{{
#' @importFrom checkmate assert_true
trans_funs$f870t880 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "8.7")

    target_cls <- c(
        "Output:Surfaces:List", # 1
        "Table:TwoIndependentVariables", # 2
        # Only used to check corresponding perimeter object
        #"BuildingSurface:Detailed",                        # 3
        # Only used to check corresponding perimeter object
        #"Floor:Detailed",                                  # 4
        "SurfaceProperty:ExposedFoundationPerimeter", # 5
        "Foundation:Kiva:Settings", # 6
        "UnitarySystemPerformance:Multispeed", # 7
        "Coil:Cooling:DX:SingleSpeed", # 8
        "Coil:Cooling:DX:TwoSpeed", # 9
        "Coil:Cooling:DX:MultiSpeed", # 10
        "Coil:Cooling:DX:VariableSpeed", # 11
        "Coil:Cooling:DX:TwoStageWithHumidityControlMode", # 12
        "ZoneHVAC:PackagedTerminalHeatPump", # 13
        "ZoneHVAC:IdealLoadsAirSystem", # 14
        "ZoneControl:ContaminantController", # 15
        "AvailabilityManager:NightCycle" # 16
    )

    # 1: Output:Surfaces:List {{{
    dt1 <- trans_action(
        idf,
        "Output:Surfaces:List",
        reset = list(
            1,
            "DecayCurvesfromZoneComponentLoads",
            "DecayCurvesFromComponentLoadsSummary"
        )
    )
    # }}}
    # 2: Table:TwoIndependentVariables {{{
    dt2 <- trans_action(idf, "Table:TwoIndependentVariables", insert = list(14))
    # }}}
    # 3: BuildingSurface:Detailed {{{
    dt3 <- trans_action(idf, "BuildingSurface:Detailed", min_fields = 5L)
    if (nrow(dt3)) {
        targets <- dt3[
            index == 5L,
            !is.na(value) & tolower(value) == "foundation"
        ] &
            dt3[index == 2L, !is.na(value) & tolower(value) == "floor"]
        obj_id <- dt3[index == 1L, id][targets]

        if (!length(obj_id)) {
            dt3 <- data.table()
        } else {
            # check if surface has a corresponding perimeter object
            # if not, give a warning and add one
            trans_ensure_reference(idf)
            dt3 <- rbindlist(lapply(
                split_trans_by_id(dt3[dt3$id %iin% obj_id]),
                function(dt) {
                    i <- dt$id[[1L]]
                    perim <- with_silent(idf$object(i)$ref_by_object(
                        1L,
                        class = "SurfaceProperty:ExposedFoundationPerimeter"
                    )[[1L]])

                    if (length(perim)) {
                        return(data.table())
                    }

                    n <- ceiling((nrow(dt) - 10L) / 3L)
                    dt <- dt[index <= 4L + n]
                    set(
                        dt,
                        NULL,
                        "class",
                        "SurfaceProperty:ExposedFoundationPerimeter"
                    )

                    i2 <- collapse::whichv(dt$index, 2L)
                    if (length(i2)) {
                        set(dt, i2, "value", "BySegment")
                    }
                    i34 <- dt$index %iin% c(3L, 4L)
                    if (length(i34)) {
                        set(dt, i34, "value", NA_character_)
                    }
                    dt[index > 4L, value := "Yes"]

                    warn(
                        paste0(
                            "Foundation floors now require a ",
                            "'SurfaceProperty:ExposedFoundationPerimeter' ",
                            "object. One was added with each segment of the ",
                            "floor surface exposed (",
                            surround(idf$object(i)$name()),
                            "). ",
                            "Please check your inputs to make sure this ",
                            "reflects your foundation."
                        ),
                        "trans_870_880"
                    )

                    dt
                }
            ))
        }
    }
    # }}}
    # 4: Floor:Detailed {{{
    dt4 <- trans_action(idf, "Floor:Detailed", min_fields = 4L)
    if (nrow(dt4)) {
        targets <- dt4[
            index == 4L,
            !is.na(value) & tolower(value) == "foundation"
        ]
        obj_id <- dt4[index == 1L, id][targets]

        if (!length(obj_id)) {
            dt4 <- data.table()
        } else {
            # check if surface has a corresponding perimeter object
            # if not, give a warning and add one
            trans_ensure_reference(idf)
            dt4 <- rbindlist(lapply(
                split_trans_by_id(dt4[dt4$id %iin% obj_id]),
                function(dt) {
                    i <- dt$id[[1L]]
                    perim <- with_silent(idf$object(i)$ref_by_object(
                        1L,
                        class = "SurfaceProperty:ExposedFoundationPerimeter"
                    )[[1L]])

                    if (length(perim)) {
                        return(data.table())
                    }
                    n <- ceiling((nrow(dt) - 9L) / 3L)
                    dt <- dt[index <= 4L + n]

                    set(
                        dt,
                        NULL,
                        "class",
                        "SurfaceProperty:ExposedFoundationPerimeter"
                    )

                    i2 <- collapse::whichv(dt$index, 2L)
                    if (length(i2)) {
                        set(dt, i2, "value", "BySegment")
                    }
                    i34 <- dt$index %iin% c(3L, 4L)
                    if (length(i34)) {
                        set(dt, i34, "value", NA_character_)
                    }
                    dt[index > 4L, value := "Yes"]
                    warn(
                        paste0(
                            "Foundation floors now require a ",
                            "'SurfaceProperty:ExposedFoundationPerimeter' ",
                            "object. One was added with each segment of the ",
                            "floor surface exposed (",
                            surround(idf$object(i)$name()),
                            "). ",
                            "Please check your inputs to make sure this ",
                            "reflects your foundation."
                        ),
                        "trans_870_880"
                    )

                    dt
                }
            ))
        }
    }
    # }}}
    # 5: SurfaceProperty:ExposedFoundationPerimeter {{{
    dt5 <- trans_action(
        idf,
        "SurfaceProperty:ExposedFoundationPerimeter",
        insert = list(2L, "BySegment")
    )
    # }}}
    # 6: Foundation:Kiva:Settings {{{
    dt6 <- trans_action(
        idf,
        "Foundation:Kiva:Settings",
        reset = list(8L, "autocalculate", "autoselect")
    )
    # }}}
    # 7: UnitarySystemPerformance:Multispeed {{{
    dt7 <- trans_action(
        idf,
        "UnitarySystemPerformance:Multispeed",
        insert = list(5)
    )
    # }}}
    # 8: Coil:Cooling:DX:SingleSpeed {{{
    dt8 <- trans_action(idf, "Coil:Cooling:DX:SingleSpeed", insert = list(15))
    # }}}
    # 9: Coil:Cooling:DX:TwoSpeed {{{
    dt9 <- trans_action(idf, "Coil:Cooling:DX:TwoSpeed", insert = list(23))
    # }}}
    # 10: Coil:Cooling:DX:MultiSpeed {{{
    dt10 <- trans_action(idf, "Coil:Cooling:DX:MultiSpeed", insert = list(7))
    # }}}
    # 11: Coil:Cooling:DX:VariableSpeed {{{
    dt11 <- trans_action(
        idf,
        "Coil:Cooling:DX:VariableSpeed",
        insert = list(16)
    )
    # }}}
    # 12: Coil:Cooling:DX:TwoStageWithHumidityControlMode {{{
    dt12 <- trans_action(
        idf,
        "Coil:Cooling:DX:TwoStageWithHumidityControlMode",
        insert = list(19)
    )
    # }}}
    # 13: ZoneHVAC:PackagedTerminalHeatPump {{{
    dt13 <- trans_action(
        idf,
        "ZoneHVAC:PackagedTerminalHeatPump",
        delete = list(18)
    )
    if (nrow(dt13)) {
        dt13[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 14: ZoneHVAC:IdealLoadsAirSystem {{{
    dt14 <- trans_action(idf, "ZoneHVAC:IdealLoadsAirSystem", insert = list(5))
    # }}}
    # 15: ZoneControl:ContaminantController{{{
    dt15 <- trans_action(
        idf,
        "ZoneControl:ContaminantController",
        insert = list(6)
    )
    # }}}
    # 16: AvailabilityManager:NightCycle {{{
    dt16 <- trans_action(
        idf,
        "AvailabilityManager:NightCycle",
        insert = list(6, "FixedRunTime")
    )
    # }}}

    trans_commit_hop(
        idf,
        "8.8",
        target_cls,
        rbindlist(mget(paste0("dt", 1:16))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_880_890 {{{
#' @importFrom checkmate assert_true
trans_funs$f880t890 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "8.8")

    target_cls <- c(
        "ZoneHVAC:EquipmentList", # 1
        "GroundHeatExchanger:Vertical", # 2
        "Branch", # 3
        "CondenserEquipmentList", # 4
        "ElectricEquipment:ITE:AirCooled", # 5
        "Schedule:Day:Interval", # 6
        "Schedule:Day:List", # 7
        "Schedule:Compact" # 8
    )

    # 1: ZoneHVAC:EquipmentList {{{
    dt1 <- trans_action(
        idf,
        "ZoneHVAC:EquipmentList",
        insert = list(2, "SequentialLoad")
    )
    # }}}
    # 2: GroundHeatExchanger:Vertical {{{
    # GroundHeatExchanger:System {{{
    dt2_1 <- trans_action(
        idf,
        min_fields = 9,
        class = c(
            "GroundHeatExchanger:System" = "GroundHeatExchanger:Vertical"
        ),
        # this will remove #9
        offset = list(8:9, 7:8),
        reset = list(5L, "Site:GroundTemperature:Undisturbed:KusudaAchenbach"),
        add = list(9L)
    )
    if (nrow(dt2_1)) {
        dt2_1 <- dt2_1[index <= 9L]
        dt2_1[,
            value := {
                name <- if (is.na(value[1L])) "" else value[1L]
                value[6L] <- paste(name, "Ground Temps")
                value[9L] <- paste(name, "Response Factors")
                value
            },
            by = "id"
        ]
    }
    # }}}
    # GroundHeatExchanger:Vertical:Properties {{{
    dt2_2 <- trans_action(
        idf,
        min_fields = 15L,
        class = c(
            "GroundHeatExchanger:Vertical:Properties" = "GroundHeatExchanger:Vertical"
        ),
        offset = list(
            c(6L, 7L, 11L, 12L, 13L, 15L, 14L),
            c(3L, 4L, 5L, 7L, 9L, 10L, 11L)
        ),
        reset = list(2L, "1"),
        add = list(6L, "3.90e+6"),
        reset = list(8L, "1.77e+6")
    )

    if (nrow(dt2_2)) {
        dt2_2 <- dt2_2[index <= 11L]
        i1 <- collapse::whichv(dt2_2$index, 1L)
        if (length(i1)) {
            v <- dt2_2$value[i1]
            v[collapse::whichNA(v)] <- ""
            set(dt2_2, i1, "value", paste(v, "Properties"))
        }
        i4 <- collapse::whichv(dt2_2$index, 4L)
        if (length(i4)) {
            set(
                dt2_2,
                i4,
                "value",
                as.character(as.double(dt2_2$value[i4]) * 2)
            )
        }
    }
    # }}}
    # Site:GroundTemperature:Undisturbed:KusudaAchenbach {{{
    dt2_3 <- trans_action(
        idf,
        min_fields = 10L,
        class = c(
            "Site:GroundTemperature:Undisturbed:KusudaAchenbach" = "GroundHeatExchanger:Vertical"
        ),
        offset = list(c(8L, 9L, 10L), c(2L, 4L, 5L)),
        reset = list(3L, "920"),
        reset = list(6L, "3.2"),
        reset = list(7L, "8")
    )
    if (nrow(dt2_3)) {
        dt2_3 <- dt2_3[index <= 7L]
        i1 <- collapse::whichv(dt2_3$index, 1L)
        if (length(i1)) {
            v <- dt2_3$value[i1]
            ok <- collapse::whichNA(v, invert = TRUE)
            if (length(ok)) {
                v[ok] <- paste(v[ok], "Ground Temps")
            }
            set(dt2_3, i1, "value", v)
        }
        i4 <- collapse::whichv(dt2_3$index, 4L)
        if (length(i4)) {
            val <- suppressWarnings(as.double(dt2_3$value[i4]))
            val[collapse::whichNA(val)] <- 0.0
            set(dt2_3, i4, "value", sprintf("%.5f", val / 920))
        }
    }
    # }}}
    # GroundHeatExchanger:ResponseFactors {{{
    dt2_4 <- trans_action(
        idf,
        min_fields = 17L,
        class = c(
            "GroundHeatExchanger:ResponseFactors" = "GroundHeatExchanger:Vertical"
        ),
        offset = list(c(5L, 17L), c(3L, 4L)),
        delete = list(c(6:18))
    )
    if (nrow(dt2_4)) {
        dt2_4[index >= 19L, index := index - 14L]
        dt2_4[
            dt2_4$index %iin% c(1L, 2L),
            value := {
                nm <- if (is.na(value[1L])) "" else value[1L]
                value[1L] <- paste(nm, "Response Factors")
                value[2L] <- paste(nm, "Properties")
                value
            },
            by = "id"
        ]
    }
    # }}}
    dt2 <- rbindlist(list(dt2_1, dt2_2, dt2_3, dt2_4))
    # }}}
    # 3: Branch {{{
    dt3 <- trans_action(idf, "Branch")
    if (nrow(dt3)) {
        dt3[
            (index - 2L) %% 4L == 1,
            value := gsub(
                "GroundHeatExchanger:Vertical",
                "GroundHeatExchanger:System",
                value,
                ignore.case = TRUE
            )
        ]
    }
    # }}}
    # 4: CondenserEquipmentList {{{
    dt4 <- trans_action(idf, "CondenserEquipmentList")
    if (nrow(dt4)) {
        dt4[
            (index - 2L) %% 2L == 0L,
            value := gsub(
                "GroundHeatExchanger:Vertical",
                "GroundHeatExchanger:System",
                value,
                ignore.case = TRUE
            )
        ]
    }
    # }}}
    # 5: ElectricEquipment:ITE:AirCooled {{{
    dt5 <- trans_action(
        idf,
        "ElectricEquipment:ITE:AirCooled",
        insert = list(3L, "FlowFromSystem")
    )
    # }}}
    # 6: Schedule:Day:Interval {{{
    dt6 <- trans_action(
        idf,
        "Schedule:Day:Interval",
        reset = list(3L, "yes", "Average")
    )
    # }}}
    # 7: Schedule:Day:List {{{
    dt7 <- trans_action(
        idf,
        "Schedule:Day:List",
        reset = list(3L, "yes", "Average")
    )
    # }}}
    # 8: Schedule:Compact {{{
    dt8 <- trans_action(idf, "Schedule:Compact")
    if (nrow(dt8)) {
        dt8[
            index >= 3L & grepl("interpolate.+yes", value, ignore.case = TRUE),
            value := "Interpolate:Average"
        ]
    }
    # }}}

    trans_commit_hop(
        idf,
        "8.9",
        target_cls,
        rbindlist(mget(paste0("dt", 1:8))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_890_900 {{{
#' @importFrom checkmate assert_true
trans_funs$f890t900 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "8.9")

    target_cls <- c(
        "AirflowNetwork:Distribution:Component:OutdoorAirFlow", # 1
        "AirflowNetwork:Distribution:Component:ReliefAirFlow", # 2
        "Boiler:HotWater", # 3
        "FenestrationSurface:Detailed", # 4
        "GlazedDoor", # 5
        "RunPeriod:CustomRange", # 6
        "RunPeriod", # 7
        "Table:OneIndependentVariable", # 8
        "WindowMaterial:ComplexShade", # 9
        "Window", # 10
        "WindowProperty:ShadingControl" # 11
    )

    # 1: AirflowNetwork:Distribution:Component:OutdoorAirFlow {{{
    dt1 <- trans_action(
        idf,
        class = "AirflowNetwork:Distribution:Component:OutdoorAirFlow",
        insert = list(
            2,
            tryCatch(
                idf$object_name("OutdoorAir:Mixer", simplify = TRUE)[[1L]],
                eplusr_error_invalid_class_name = function(e) NA_character_
            )
        )
    )
    if (nrow(dt1) && idf$object_num("OutdoorAir:Mixer") > 1L) {
        warn("Multiple 'OutdoorAir:Mixer' object found.", "trans_890_900")
    }
    # }}}
    # 2: AirflowNetwork:Distribution:Component:ReliefAirFlow {{{
    dt2 <- trans_action(
        idf,
        "AirflowNetwork:Distribution:Component:ReliefAirFlow",
        insert = list(
            2,
            tryCatch(
                idf$object_name("OutdoorAir:Mixer", simplify = TRUE)[[1L]],
                eplusr_error_invalid_class_name = function(e) NA_character_
            )
        )
    )
    if (nrow(dt2) && idf$object_num("OutdoorAir:Mixer") > 1L) {
        warn("Multiple 'OutdoorAir:Mixer' object found.", "trans_890_900")
    }
    # }}}
    # 3: Boiler:HotWater {{{
    dt3 <- trans_action(idf, "Boiler:HotWater", delete = list(7L))
    if (nrow(dt3)) {
        dt3[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 4: FenestrationSurface:Detailed {{{
    dt4 <- trans_action(idf, "FenestrationSurface:Detailed", delete = list(7L))
    if (nrow(dt4)) {
        dt4[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 5: GlazedDoor {{{
    dt5 <- trans_action(idf, "GlazedDoor", delete = list(4L))
    if (nrow(dt5)) {
        dt5[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 6: RunPeriod:CustomRange {{{
    dt6 <- trans_action(idf, c("RunPeriod" = "RunPeriod:CustomRange"))
    if (nrow(dt6)) {
        dt6[
            index == 8L,
            value := {
                if (any(usewthrfile <- tolower(value) == "useweatherfile")) {
                    warn(
                        paste0(
                            "For 'RunPeriod:CustomRange' ",
                            surround(name[[1L]]),
                            " [ID:",
                            id[[1L]],
                            "]:\n",
                            "Option 'UseWeatherFile' for 'Start Day of Week' has been removed, ",
                            "start week day is set by the input start date."
                        ),
                        "trans_890_900"
                    )
                    value[usewthrfile] <- NA_character_
                }
                value
            }
        ]
    }
    # }}}
    # 7: RunPeriod {{{
    dt7 <- trans_action(
        idf,
        "RunPeriod",
        all = TRUE,
        insert = list(c(`Begin Year` = 4L)),
        insert = list(c(`End Year` = 7L))
    )

    # calculate start year and do some checkings
    if (nrow(dt7)) {
        dt7[,
            value := {
                start_year <- value[14L + 2L]
                num_rep <- value[12L + 2L]

                if (!is.na(start_year)) {
                    if (!checkmate::test_count(as.numeric(start_year))) {
                        abort(paste0(
                            "For 'RunPeriod' ",
                            surround(name[[1L]]),
                            " [ID:",
                            id[[1L]],
                            "]:\n",
                            "Invalid 'Start Year' value (",
                            surround(start_year),
                            ") found."
                        ))
                    }
                    # if start year is set in the old run period, use it
                    value[4L] <- start_year
                }
                start_year <- as.integer(start_year)

                # convert num of repeats to integer
                if (!is.na(num_rep)) {
                    if (!checkmate::test_count(as.numeric(num_rep))) {
                        abort(paste0(
                            "For 'RunPeriod' ",
                            surround(name[[1L]]),
                            " [ID:",
                            id[[1L]],
                            "]:\n",
                            "Invalid 'Number of Times Runperiod to be Repeated' value (",
                            surround(num_rep),
                            ") found."
                        ))
                    }

                    if (
                        !is.na(value[8L]) &&
                            tolower(value[8L]) == "useweatherfile"
                    ) {
                        warn(
                            paste0(
                                "For 'RunPeriod' ",
                                surround(name[[1L]]),
                                " [ID:",
                                id[[1L]],
                                "]:\n",
                                "Option 'UseWeatherFile' for 'Start Day of Week' has been removed, ",
                                "start week day is set by the input start date."
                            ),
                            "trans_890_900"
                        )
                        value[8L] <- NA_character_
                    }

                    num_rep <- as.integer(num_rep)
                } else {
                    num_rep <- 0L
                    if (
                        !is.na(value[8L]) &&
                            tolower(value[8L]) == "useweatherfile"
                    ) {
                        warn(
                            paste0(
                                "For 'RunPeriod' ",
                                surround(name[[1L]]),
                                " [ID:",
                                id[[1L]],
                                "]:\n",
                                "Option 'UseWeatherFile' for 'Start Day of Week' has been removed, ",
                                "start week day is set by the input start date."
                            ),
                            "trans_890_900"
                        )
                        value[8L] <- NA_character_
                    }
                }

                if (num_rep > 1L) {
                    # for case when start year is given
                    if (!is.na(start_year)) {
                        if (
                            !is.na(value[8L]) &&
                                tolower(value[8L]) == "useweatherfile"
                        ) {
                            warn(
                                paste0(
                                    "For 'RunPeriod' ",
                                    surround(name[[1L]]),
                                    " [ID:",
                                    id[[1L]],
                                    "]:\n",
                                    "Option 'UseWeatherFile' for 'Start Day of Week' has been removed, ",
                                    "start week day is set by the input start date."
                                ),
                                "trans_890_900"
                            )
                            value[8L] <- NA_character_
                        }
                        # if start year is not set but repeat times larger than 1
                        # need to calculate start year
                    } else {
                        # in case of leap year
                        start_date <- lubridate::make_date(
                            year = 2016L,
                            month = value[2L],
                            day = value[3L]
                        )
                        # validate start month and day
                        if (is.na(start_date)) {
                            abort(paste0(
                                "For 'RunPeriod' ",
                                surround(name[[1L]]),
                                " [ID:",
                                id[[1L]],
                                "]:\n",
                                "Invalid 'Start Month' (",
                                surround(value[2]),
                                ") or ",
                                "'Start Day of Month' (",
                                surround(value[3]),
                                ") found."
                            ))
                        }

                        # validate day of week
                        if (is.na(value[8L])) {
                            # Sunday
                            weekday <- 1L
                        } else if (tolower(value[8L]) == "useweatherfile") {
                            warn(
                                paste0(
                                    "For 'RunPeriod' ",
                                    surround(name[[1L]]),
                                    " [ID:",
                                    id[[1L]],
                                    "]:\n",
                                    "Option 'UseWeatherFile' for 'Start Day of Week' has been removed, ",
                                    "start week day is set by the input start date."
                                ),
                                "trans_890_900"
                            )
                            value[8L] <- NA_character_
                            # Sunday
                            weekday <- 0L
                        } else {
                            weekday <- get_epw_wday(
                                value[8L],
                                monday_start = FALSE
                            )
                            if (is.na(weekday)) {
                                warn(
                                    paste0(
                                        "For 'RunPeriod' ",
                                        surround(name[[1L]]),
                                        " [ID:",
                                        id[[1L]],
                                        "]:\n",
                                        "Invalid 'Start Day of Week' (",
                                        surround(value[8L]),
                                        ") found. ",
                                        "Assuming 'Sunday'."
                                    ),
                                    "trans_890_900"
                                )
                            }
                        }

                        # NOTE: just to make sure the year calculation results are
                        # the same as VersionUpdater
                        YEARS <- c(
                            2013,
                            2014,
                            2015,
                            2010,
                            2011,
                            2017,
                            2007,
                            2013,
                            2014,
                            2015,
                            2010,
                            2011,
                            2017
                        )
                        LYEARS <- c(
                            2008,
                            1992,
                            2004,
                            2016,
                            2000,
                            2012,
                            1996,
                            2008,
                            1992,
                            2004,
                            2016,
                            2000,
                            2012
                        )

                        if (
                            lubridate::month(start_date) == 2 &&
                                lubridate::mday(start_date) == 29
                        ) {
                            leap <- TRUE
                        } else {
                            leap <- FALSE
                            lubridate::year(start_date) <- 2017L
                        }
                        ord <- lubridate::yday(start_date)
                        rem <- ord %% 7L

                        # start year
                        if (leap) {
                            start_year <- LYEARS[weekday - rem + 6]
                        } else {
                            start_year <- YEARS[weekday - rem + 6]
                        }
                        value[4L] <- as.character(start_year)
                    }

                    # end year
                    end_year <- start_year + num_rep
                    value[7L] <- as.character(end_year)

                    end_month <- assert_integerish(
                        as.numeric(value[5L]),
                        len = 1L,
                        lower = 1L,
                        upper = 12L,
                        any.missing = FALSE,
                        coerce = TRUE,
                        .var.name = "End Month"
                    )
                    end_day <- assert_integerish(
                        as.numeric(value[6L]),
                        len = 1L,
                        lower = 1L,
                        upper = 31L,
                        any.missing = FALSE,
                        coerce = TRUE,
                        .var.name = "End Day of Month"
                    )

                    # check if leap day of end date is specified in an non-leap year
                    if (
                        (!leap_year(end_year)) &&
                            end_month == 2L &&
                            end_day == 29L
                    ) {
                        warn(
                            paste0(
                                "For 'RunPeriod' ",
                                surround(name[[1L]]),
                                " [ID:",
                                id[[1L]],
                                "]:\n",
                                "With 'Number of Times Runperiod to be Repeated' being ",
                                num_rep,
                                "the end year will be ",
                                end_year,
                                ", which is not a leap year. ",
                                "The end date will be reset to Feb 28th."
                            ),
                            "trans_890_900"
                        )
                        value[6L] <- "28"
                    }

                    # validate end month and day
                    end_date <- lubridate::make_date(
                        year = end_year,
                        month = end_month,
                        day = end_day
                    )
                    # validate start month and day
                    if (is.na(end_date)) {
                        abort(paste0(
                            "For 'RunPeriod' ",
                            surround(name[[1L]]),
                            " [ID:",
                            id[[1L]],
                            "]:\n",
                            "Invalid 'End Month' (",
                            surround(value[2]),
                            ") or ",
                            "'End Day of Month' (",
                            surround(value[3]),
                            ") found."
                        ))
                    }
                }
                value
            },
            by = "id"
        ]
        drop <- dt7$index %iin% 15L:16L
        if (length(drop)) {
            dt7 <- dt7[-drop]
        }
        i14 <- collapse::whichv(dt7$index, 14L)
        if (length(i14)) set(dt7, i14, "value", NA_character_)
    }
    # }}}
    # 8: Table:OneIndependentVariable {{{
    dt8 <- trans_action(
        idf,
        "Table:OneIndependentVariable",
        reset = list(2L, "exponent", NA_character_)
    )
    # }}}
    # 9: WindowMaterial:ComplexShade {{{
    dt9 <- trans_action(
        idf,
        "WindowMaterial:ComplexShade",
        reset = list(2L, "venetian", "VenetianHorizontal")
    )
    # }}}
    # 10: Window {{{
    dt10 <- trans_action(idf, "Window", delete = list(4L))
    if (nrow(dt10)) {
        dt10[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 11: WindowProperty:ShadingControl {{{
    if (!idf$is_valid_class("WindowProperty:ShadingControl")) {
        dt11 <- data.table()
    } else {
        trans_ensure_reference(idf)
        # get all old shading control objects
        shadctrl <- idf$objects_in_class("WindowProperty:ShadingControl")

        # get zone that is being controled {{{
        fene_daylight_zone <- lapply(shadctrl, function(ctrl) {
            # get all fenestrations that uses this control
            fene <- with_silent(ctrl$ref_by_object(
                "Name",
                class = c(
                    "FenestrationSurface:Detailed",
                    "Window",
                    "GlazedDoor"
                )
            ))

            if (!length(fene)) {
                data.table(
                    id_ctrl = ctrl$id(),
                    name_ctrl = ctrl$name(),
                    id_fene = NA_integer_,
                    name_fene = NA_character_,
                    id_zone = NA_integer_,
                    name_zone = NA_character_,
                    id_daylgt = NA_integer_,
                    name_daylgt = NA_character_
                )
            } else {
                # use low-level API to speed up
                fene <- data.table(id_fene = fene$id(), name_fene = fene$name())

                surf <- get_idf_value(
                    get_priv_env(idf)$idd_env(),
                    get_priv_env(idf)$idf_env(),
                    object = fene$id_fene,
                    field = rep("Building Surface Name", nrow(fene)),
                    align = TRUE
                )
                # combine
                fene[
                    surf,
                    on = c("id_fene" = "object_id"),
                    `:=`(id_surf = i.value_id, name_surf = i.value_chr)
                ]

                # get zone name this fenestration belongs to
                zone <- get_idf_relation(
                    get_priv_env(idf)$idd_env(),
                    get_priv_env(idf)$idf_env(),
                    value_id = unique(fene$id_surf),
                    name = TRUE,
                    direction = "ref_to",
                    keep_all = TRUE,
                    depth = 1
                )
                # get surface name
                surf <- zone[
                    dep == 0L,
                    list(id_surf = src_object_id, name_surf = value_chr)
                ]
                # get zone name
                zone <- zone[intersect(
                    collapse::whichv(zone$dep, 1L),
                    collapse::whichv(zone$src_class_name, "Zone")
                )][
                    surf,
                    on = c("object_id" = "id_surf"),
                    list(id_zone = src_object_id, name_zone = value_chr)
                ]

                # combine
                set(fene, NULL, c("id_zone", "name_zone"), zone)

                # get daylighting control for each zone
                daylgt <- get_idf_relation(
                    get_priv_env(idf)$idd_env(),
                    get_priv_env(idf)$idf_env(),
                    object_id = unique(zone$id_zone),
                    name = TRUE,
                    direction = "ref_by",
                    keep_all = TRUE
                )[
                    class_name == "Daylighting:Controls",
                    list(id_zone = src_object_id, id_daylgt = object_id)
                ]
                # get daylighting control name
                if (!nrow(daylgt)) {
                    set(daylgt, NULL, "name_daylgt", character())
                } else {
                    daylgt[
                        get_priv_env(idf)$idf_env()$object,
                        on = c("id_daylgt" = "object_id"),
                        name_daylgt := i.object_name
                    ]
                }

                # combine
                fene[
                    daylgt,
                    on = "id_zone",
                    `:=`(id_daylgt = i.id_daylgt, name_daylgt = i.name_daylgt)
                ]

                # add control id and name
                set(
                    fene,
                    NULL,
                    c("id_ctrl", "name_ctrl"),
                    list(ctrl$id(), ctrl$name())
                )

                # clean
                set(fene, NULL, c("id_surf", "name_surf"), NULL)
            }
        })
        # }}}
        fene_daylight_zone <- rbindlist(fene_daylight_zone, use.names = TRUE)[,
            list(rleid = .GRP, name_fene = list(name_fene)),
            by = c(
                "id_ctrl",
                "id_zone",
                "name_ctrl",
                "name_zone",
                "name_daylgt"
            )
        ]

        dt11 <- trans_action(
            idf,
            all = TRUE,
            class = c("WindowShadingControl" = "WindowProperty:ShadingControl"),
            insert = list(c(
                `Zone Name` = 2L,
                `Shading Control Sequence Number` = 3L
            )),
            add = list(c(
                `Daylighting Control Object Name` = 15L,
                `Multiple Surface Control Type` = 16L
            ))
        )

        # duplicate
        dt11 <- rbindlist(lapply(
            seq.int(nrow(fene_daylight_zone)),
            function(i) {
                set(copy(dt11), NULL, "rleid", i)
            }
        ))

        # update name with zone name suffix
        set(fene_daylight_zone, NULL, "index", 1L)
        dt11[
            fene_daylight_zone,
            on = c("rleid", "id" = "id_ctrl", "index"),
            value := {
                found <- !is.na(value) & !is.na(i.name_zone)
                value[found] <- paste0(value[found], "-", i.name_zone[found])
                value
            }
        ]

        # update zone name
        set(fene_daylight_zone, NULL, "index", 2L)
        dt11[
            fene_daylight_zone,
            on = c("rleid", "id" = "id_ctrl", "index"),
            value := i.name_zone
        ]

        # assign new object ID
        fene_daylight_zone[,
            id_ctrl := new_id(
                get_priv_env(idf)$idf_env()$object,
                "object_id",
                .N
            )
        ]
        # update dt
        dt11[fene_daylight_zone, on = "rleid", id := i.id_ctrl]

        # if unused, remove and throw a warning
        empty_i <- intersect(
            collapse::whichv(dt11$index, 2L),
            collapse::whichNA(dt11$value)
        )
        if (length(empty_i)) {
            empty <- dt11[empty_i]
            warn(
                paste0(
                    "WindowProperty:ShadingControl = ",
                    collapse_chr(unique(empty[, {
                        ifelse(is.na(name), "", (name))
                    }])),
                    " was not used by any surfaces, so it has been deleted.",
                    collpase = "\n"
                ),
                "trans_890_900"
            )
            dt11 <- dt11[!empty, on = c("id", "name")]
            fene_daylight_zone <- fene_daylight_zone[
                !empty,
                on = c("id_ctrl" = "id", "name_ctrl" = "name")
            ]
        }

        if (!nrow(dt11)) {
            dt11 <- data.table()
        } else {
            # update control sequence
            set(fene_daylight_zone, NULL, "index", 3L)
            fene_daylight_zone[, ctrl_seq := seq_along(.N), by = "id_zone"]
            dt11[
                fene_daylight_zone,
                on = c("rleid", "id" = "id_ctrl", "index"),
                value := as.character(ctrl_seq)
            ]

            # update multiple surface control type name
            dt11[,
                value := {
                    if (
                        !is.na(value[[4L]]) &
                            tolower(value[[4L]]) == "switchableglazing" &&
                            !is.na(value[[6L]]) &
                            tolower(value[[6L]]) ==
                                "meetdaylightilluminancesetpoint"
                    ) {
                        value[[16]] <- "Group"
                    } else {
                        value[[16]] <- "Sequential"
                    }
                    value
                },
                by = "id"
            ]

            # update daylighting control name
            set(fene_daylight_zone, NULL, "index", 15L)
            dt11[
                fene_daylight_zone,
                on = c("rleid", "id" = "id_ctrl", "index"),
                value := i.name_daylgt
            ]

            # add fenestration surface names
            fene_fld <- fene_daylight_zone[,
                list(
                    name = NA_character_,
                    class = "WindowShadingControl",
                    index = seq_along(unlist(name_fene)) + 16L,
                    field = NA_character_,
                    value = unlist(name_fene)
                ),
                by = "rleid"
            ]
            fene_fld[dt11, on = "rleid", id := i.id]

            dt11 <- rbindlist(list(dt11, fene_fld), use.names = TRUE)
            setorderv(dt11, c("id", "index"))
            set(dt11, NULL, "rleid", NULL)
        }
    }
    # }}}

    trans_commit_hop(
        idf,
        "9.0",
        target_cls,
        rbindlist(mget(paste0("dt", 1:11))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_900_910 {{{
#' @importFrom checkmate assert_true
trans_funs$f900t910 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "9.0")

    target_cls <- c(
        "HybridModel:Zone", # 1
        "ZoneHVAC:EquipmentList" # 2
    )

    # 1: HybridModel:Zone {{{
    dt1 <- trans_action(
        idf,
        "HybridModel:Zone",
        all = 9L,
        # Old [6:9] --> New [17:20]
        offset = list(6:9, 17:20),
        # Old NA    --> New [7:16]
        add = list(7:16),
        # Old [5]   --> New [6]
        offset = list(5L, 6L),
        # Old NA    --> New [5]
        add = list(5L, "No")
    )
    # }}}
    # 2: ZoneHVAC:EquipmentList {{{
    dt2 <- trans_action(
        idf,
        "ZoneHVAC:EquipmentList",
        min_fields = 6L,
        # Old NA    --> New [7:8] with step 4
        insert = list(7:8, NA, 4L)
    )
    # }}}

    trans_commit_hop(
        idf,
        "9.1",
        target_cls,
        rbindlist(mget(paste0("dt", 1:2))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_910_920 {{{
#' @importFrom checkmate assert_true
trans_funs$f910t920 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "9.1")

    target_cls <- c(
        "Foundation:Kiva", # 1
        "RunPeriod", # 2
        "Schedule:File", # 3
        "Table:OneIndependentVariable", # 4
        "Table:TwoIndependentVariables", # 5
        "Table:MultiVariableLookup", # 6
        "ThermalStorage:Ice:Detailed", # 7
        "ZoneHVAC:EquipmentList" # 8
    )

    add_zone_eq_stl <- FALSE

    # 1: Foundation:Kiva {{{
    dt1 <- trans_action(idf, "Foundation:Kiva", insert = list(2L))
    # }}}
    # 2: RunPeriod {{{
    dt2 <- trans_action(idf, "RunPeriod")
    if (nrow(dt2)) {
        i1 <- collapse::whichv(dt2$index, 1L)
        if (length(i1)) {
            value <- dt2$value[i1]
            # get exiting run period number
            existing <- stri_match_first_regex(
                stri_trans_tolower(value),
                "^runperiod (\\d+)$"
            )[, 2L]
            existing <- as.integer(existing)
            # get number of run period without names
            na_i <- collapse::whichNA(value)
            n <- length(na_i)
            if (n) {
                # valid index left
                valid <- setdiff(seq_along(value), existing)
                if (n >= length(valid)) {
                    new <- c(
                        valid,
                        seq(max(valid) + 1L, length.out = n - length(valid))
                    )
                } else {
                    new <- valid[seq_len(n)]
                }
                value[na_i] <- paste("RUNPERIOD", new)
                set(dt2, i1, "value", value)
            }
        }
    }
    # }}}
    # 3: Schedule:File {{{
    dt3 <- trans_action(idf, "Schedule:File", reset = list(7, "fixed", "SPACE"))
    # }}}

    id_max <- 0L
    # init_var_dt {{{
    init_var_dt <- function(dt, i_expr = NULL, min_max, type) {
        dt <- if (is.null(i_expr)) copy(dt) else dt[eval(i_expr)]

        # calculate fields should be added
        to_add <- setdiff(c(min_max, type), c(4L:5L, 7L))
        # only add fields with index no more than 10
        if (length(to_add)) {
            to_add <- to_add[to_add <= 10L]
        }

        trans_action_dt(
            dt,
            offset = list(min_max, 4L:5L),
            offset = list(type, 7L),
            add = list(to_add, NA_character_),
            reset = list(6L, NA_character_),
            reset = list(8L:10L, NA_character_)
        )
    }
    # }}}
    # init_var_type {{{
    init_var_type <- function(dt, index_cond = 3L) {
        set(dt, NULL, "value_lower", stri_trans_tolower(dt$value))
        id_const <- dt[
            index == index_cond & value_lower == "linearinterpolationoftable",
            id
        ]
        id_linear <- dt[
            index == index_cond &
                value_lower == "lagrangeinterpolationlinearextrapolation",
            id
        ]
        set(dt, NULL, "value_lower", NULL)
        dt[
            J(id_const),
            on = "id",
            value := {
                value[2] <- "Linear"
                value[3] <- "Constant"
                value
            },
            by = "id"
        ]
        dt[
            J(id_linear),
            on = "id",
            value := {
                value[2] <- "Cubic"
                value[3] <- "Linear"
                value
            },
            by = "id"
        ]
        dt[
            !J(c(id_const, id_linear)),
            on = "id",
            value := {
                value[2] <- "Cubic"
                value[3] <- "Constant"
                value
            },
            by = "id"
        ]
        i1_na <- intersect(
            collapse::whichv(dt$index, 1L),
            collapse::whichNA(dt$value)
        )
        if (length(i1_na)) {
            set(dt, i1_na, "value", "")
        }
        dt[, index := seq.int(.N), by = "id"]
    }
    # }}}
    # init_list_dt {{{
    init_list_dt <- function(dt, num) {
        if (is.integer(num)) {
            dt <- dt[J(rep(1L, num + 1L)), on = "index"]
        } else if (is.data.frame(num)) {
            dt <- dt[num, on = c("id", "index")]
            dt[dt[collapse::whichv(dt$index, 1L)], on = "id", value := i.value]
        }
        dt[, index := seq.int(.N), by = "id"]

        set(dt, NULL, "class", "Table:IndependentVariableList")
        i_na <- collapse::whichNA(dt$value)
        if (length(i_na)) {
            set(dt, i_na, "value", "")
        }
        i1 <- collapse::whichv(dt$index, 1L)
        if (length(i1)) {
            set(
                dt,
                i1,
                "value",
                paste0(dt$value[i1], "_IndependentVariableList")
            )
        }

        dt[
            index > 1L,
            value := paste0(value, "_IndependentVariable", seq.int(.N)),
            by = "id"
        ]
        setorderv(dt, "id")

        dt
    }
    # }}}
    # init_lookup_dt {{{
    init_lookup_dt <- function(
        dt,
        i_expr = NULL,
        ref = 10L,
        min_max = 6L:7L,
        type = 9L,
        del = NULL
    ) {
        dt <- if (is.null(i_expr)) copy(dt) else dt[eval(i_expr)]
        dt[, class := "Table:Lookup"]

        i1_na <- intersect(
            collapse::whichv(dt$index, 1L),
            collapse::whichNA(dt$value)
        )
        if (length(i1_na)) {
            set(dt, i1_na, "value", "")
        }
        dt[
            dt$index %iin% 1L:2L,
            value := {
                value[2L] <- paste0(value[1L], "_IndependentVariableList")
                value
            },
            by = "id"
        ]

        # calculate fields should be added
        to_add <- setdiff(c(ref, min_max, type), c(4L:7L))
        # only add fields with index no more than 10
        if (length(to_add)) {
            to_add <- to_add[to_add <= 10L]
        }

        dt <- trans_action_dt(
            dt,
            offset = list(ref, 4L),
            offset = list(min_max, 5L:6L),
            offset = list(type, 7L),
            add = list(to_add),
            reset = list(8L:10L, NA_character_)
        )

        if (!is.null(del)) {
            drop <- dt$index %iin% del
            if (length(drop)) dt <- dt[-drop]
        }

        dt[
            dt$index %iin% c(3L, 4L),
            value := {
                value[[1L]] <- if (is.na(value[[2L]])) {
                    NA_character_
                } else {
                    "DivisorOnly"
                }
                value
            },
            by = "id"
        ]

        dt[, index := seq.int(.N), by = "id"]
        dt
    }
    # }}}
    # warn_removed_as_comment {{{
    warn_removed_as_comment <- function(idf, class) {
        warn(
            paste0(
                "Class '",
                class,
                "' has been removed in EnergyPlus v9.2. ",
                "Objects in that class will be listed as comments in the new output file."
            ),
            "trans_910_920"
        )

        # separate by objects
        cmt <- idf$to_string(class = class, header = FALSE, format = "new_top")
        sep <- which(stri_isempty(cmt))
        cmt <- apply2(
            c(1L, sep[-length(sep)] + 1L),
            sep - 1L,
            function(start, end) cmt[start:end]
        )

        # assign to object table
        ids <- idf$object_id(class = class, simplify = TRUE)
        obj_tbl <- get_priv_env(idf)$idf_env()$object
        m <- collapse::fmatch(ids, obj_tbl$object_id)
        ok <- collapse::whichNA(m, invert = TRUE)
        if (length(ok)) set(obj_tbl, m[ok], "comment", list(cmt[ok]))
    }
    # }}}
    # warn_table_convert {{{
    warn_table_convert <- function(dt, class, idx, ascending = NULL) {
        dt_file <- dt[index == idx & !is.na(value)]
        if (!nrow(dt_file)) {
            return(dt)
        }

        # rename column for formatting object info
        setnames(
            dt_file,
            c("id", "name", "class"),
            c("object_id", "object_name", "class_name")
        )
        obj <- get_object_info(dt_file, c("name", "id"), numbered = TRUE)

        # get file path
        files <- dt_file$value
        warn(
            paste0(
                "Objects in Class '",
                class,
                "' references external ",
                "file. External files must be converted to the new format and saved ",
                "to CSV with a name suffix '-New':\n",
                paste0(obj, ": ", surround(files))
            ),
            "trans_910_920"
        )

        # convert
        if (is.null(ascending)) {
            tables <- lapply(files, trans_table_convert)
        } else {
            assert_same_len(files, ascending)
            tables <- apply2(files, ascending, trans_table_convert)
        }

        # save
        files <- paste0(tools::file_path_sans_ext(basename(files)), "-New.csv")
        apply2(tables, files, function(x, file) fwrite(x, file))

        # update field value
        dt[index == idx & !is.na(value), value := normalizePath(files)]

        dt
    }
    # }}}
    # assert_integer {{{
    assert_integer <- function(dt, idx = NULL, col = "value", name) {
        if (!is.null(idx)) {
            dt <- dt[dt$index %iin% idx]
        }

        set(dt, NULL, col, suppressWarnings(as.integer(dt[[col]])))

        if (!anyNA(dt[[col]])) {
            return(dt)
        }

        abort(paste0("Failed to get ", name, "objects below:\n", obj_info(dt)))
    }
    # }}}
    # obj_info {{{
    obj_info <- function(dt, numbered = TRUE, collapse = "\n") {
        setnames(
            dt,
            c("id", "name", "class"),
            c("object_id", "object_name", "class_name")
        )
        get_object_info(
            dt,
            c("name", "id"),
            numbered = numbered,
            collapse = collapse
        )
    }
    # }}}
    # 4: Table:OneIndependentVariable {{{
    dt4 <- trans_action(
        idf,
        min_fields = 10L,
        c("Table:IndependentVariable" = "Table:OneIndependentVariable")
    )
    if (nrow(dt4)) {
        warn_removed_as_comment(idf, "Table:OneIndependentVariable")

        # independent variable
        dt4_1 <- init_var_dt(
            dt4,
            quote(index <= 10L | (index > 10L & (index - 11) %% 2 == 0)),
            min_max = 4L:5L,
            type = 8L
        )
        dt4_1 <- init_var_type(dt4_1, 3L)
        i1 <- collapse::whichv(dt4_1$index, 1L)
        if (length(i1)) {
            set(
                dt4_1,
                i1,
                "value",
                paste0(dt4_1$value[i1], "_IndependentVariable1")
            )
        }

        # variable list
        dt4_2 <- init_list_dt(dt4, 1L)
        dt4_2[, id := -.GRP + id_max, by = "id"]
        id_max <- min(dt4_2$id)

        # lookup
        dt4_3 <- init_lookup_dt(
            dt4,
            quote(index <= 10L | (index > 10L & (index - 12) %% 2 == 0)),
            ref = 10L,
            min_max = 6L:7L,
            type = 9L
        )
        dt4_3[, id := -.GRP + id_max, by = "id"]
        id_max <- min(dt4_3$id)

        dt4 <- rbindlist(list(dt4_1, dt4_2, dt4_3))
    }
    # }}}
    # 5: Table:TwoIndependentVariables {{{
    dt5 <- trans_action(
        idf,
        min_fields = 14L,
        align = FALSE,
        c("Table:IndependentVariable" = "Table:TwoIndependentVariables")
    )
    if (nrow(dt5)) {
        warn_removed_as_comment(idf, "Table:TwoIndependentVariables")
        dt5 <- warn_table_convert(dt5, "Table:TwoIndependentVariables", 14L)

        val <- dt5[index > 14, by = "id", {
            val <- matrix(
                suppressWarnings(as.numeric(value)),
                ncol = 3L,
                byrow = TRUE
            )
            val <- setnames(as.data.table(val), c("x", "y", "out"))
            setorderv(val, c("x", "y"))
            list(
                x = list(unique(val$x)),
                y = list(unique(val$y)),
                out = list(val$out)
            )
        }]

        # independent variable
        ## X
        dt5_11 <- init_var_dt(
            dt5,
            quote(index <= 10L),
            min_max = 4L:5L,
            type = 10L
        )
        dt5_11 <- init_var_type(dt5_11, 3L)
        i1 <- collapse::whichv(dt5_11$index, 1L)
        if (length(i1)) {
            set(
                dt5_11,
                i1,
                "value",
                paste0(dt5_11$value[i1], "_IndependentVariable1")
            )
        }
        dt5_11 <- rbindlist(
            fill = TRUE,
            list(
                dt5_11,
                val[,
                    by = "id",
                    list(
                        class = "Table:IndependentVariable",
                        index = 10L + seq_along((x[[1L]])),
                        value = as.character(x[[1L]])
                    )
                ]
            )
        )

        ## Y
        dt5_12 <- init_var_dt(
            dt5,
            quote(index <= 11L),
            min_max = 6L:7L,
            type = 11L
        )
        dt5_12 <- init_var_type(dt5_12, 3L)
        i1 <- collapse::whichv(dt5_12$index, 1L)
        if (length(i1)) {
            set(
                dt5_12,
                i1,
                "value",
                paste0(dt5_12$value[i1], "_IndependentVariable2")
            )
        }
        dt5_12 <- rbindlist(
            fill = TRUE,
            list(
                dt5_12,
                val[,
                    by = "id",
                    list(
                        class = "Table:IndependentVariable",
                        index = 10L + seq_along((y[[1L]])),
                        value = as.character(y[[1L]])
                    )
                ]
            )
        )
        dt5_12[, id := -.GRP + id_max, by = "id"]
        id_max <- min(dt5_12$id)

        ## merge
        dt5_1 <- rbindlist(list(dt5_11, dt5_12))

        # variable list
        dt5_2 <- init_list_dt(dt5, 2L)
        dt5_2[, id := -.GRP + id_max, by = "id"]
        id_max <- min(dt5_2$id)

        # lookup
        dt5_3 <- init_lookup_dt(
            dt5,
            quote(index <= 13L),
            ref = 13L,
            min_max = 8L:9L,
            type = 12L,
            del = 11L
        )
        dt5_3 <- rbindlist(
            fill = TRUE,
            list(
                dt5_3,
                val[,
                    by = "id",
                    list(
                        class = "Table:Lookup",
                        index = 10L + seq_along((out[[1L]])),
                        value = as.character(out[[1L]])
                    )
                ]
            )
        )
        dt5_3[, id := -.GRP + id_max, by = "id"]
        id_max <- min(dt5_3$id)

        dt5 <- rbindlist(list(dt5_1, dt5_2, dt5_3))
        setorderv(dt5, c("id", "index"))
    }
    # }}}
    # 6: Table:MultiVariableLookup {{{
    dt6 <- trans_action(
        idf,
        min_fields = 31L,
        align = FALSE,
        c("Table:IndependentVariable" = "Table:MultiVariableLookup")
    )
    if (nrow(dt6)) {
        warn_removed_as_comment(idf, "Table:MultiVariableLookup")

        # get sort order
        asc <- dt6[
            dt6$index %iin% c(7L, 8L),
            list(
                asc = list(
                    is.na(value) |
                        stri_trans_tolower(value) == c("ascending", "ascending")
                )
            ),
            by = "id"
        ]$asc

        # convert external file if possible
        dt6 <- warn_table_convert(dt6, "Table:MultiVariableLookup", 6L, asc)

        # independent variable {{{
        # get independent variable number
        num_vars <- dt6[collapse::whichv(dt6$index, 31L)]
        set(
            num_vars,
            NULL,
            "value",
            suppressWarnings(as.integer(num_vars$value))
        )
        if (anyNA(num_vars$value)) {
            abort(paste0(
                "Failed to get number of independent variables for 'Table:MultiVariableLookup' objects ",
                "objects below:\n",
                obj_info(num_vars[is.na(value)])
            ))
        }

        # get indices for different fields
        meta <- num_vars[,
            {
                idx <- seq.int(value)
                list(
                    idx_var = idx,
                    min = as.integer(10L + 2 * (idx - 1L)),
                    max = as.integer(11L + 2 * (idx - 1L)),
                    type = 23L + idx,
                    number = 31L + idx
                )
            },
            by = "id"
        ]

        # get value number
        meta[
            dt6,
            on = c("id", "number" = "index"),
            val_number := suppressWarnings(as.integer(i.value))
        ]
        if (anyNA(meta$val_number)) {
            invld <- meta[is.na(val_number), list(id, idx_var)]
            invld <- num_vars[invld, on = "id"]
            obj <- obj_info(invld, collapse = NULL)
            mes <- paste0(obj, " for independent variable #", invld$idx_var)

            abort(paste0(
                "Failed to get value number of independent variables for 'Table:MultiVariableLookup' objects below:\n",
                mes
            ))
        }

        meta[,
            cum := cumsum(data.table::shift(val_number, fill = 0L)),
            by = "id"
        ]
        meta[,
            c("start", "end") := {
                start <- number + max(idx_var) - idx_var + 1L + cum
                list(start = start, end = start + val_number - 1L)
            },
            by = "id"
        ]

        # assign id
        meta[, object_id := id]
        meta[idx_var > 1L, object_id := -.I + id_max]
        id_max <- min(meta$object_id)

        # reusable fields
        dt6_1 <- init_var_type(dt6[index <= 10L], 2L)
        meta_1 <- data.table::CJ(
            object_id = meta$object_id,
            index = c(1L:3L, 6L, 8L:10L)
        )[
            meta[, list(id, object_id)],
            on = "object_id"
        ]
        dt6_11 <- dt6_1[meta_1, on = c("id", "index")][
            index %in% 8L:10L,
            value := NA_character_
        ]
        dt6_11[
            collapse::whichv(dt6_11$index, 1L),
            value := paste0(value, "_IndependentVariable", seq.int(.N)),
            by = "id"
        ]

        # melt
        meta_2 <- melt.data.table(
            meta,
            id.vars = c("id", "idx_var", "object_id"),
            measure.vars = c("min", "max", "type"),
            value.name = "index"
        )
        set(meta_2, NULL, "field_index", NA_integer_)
        i <- collapse::whichv(meta_2$variable, "min")
        if (length(i)) {
            set(meta_2, i, "field_index", 4L)
        }
        i <- collapse::whichv(meta_2$variable, "max")
        if (length(i)) {
            set(meta_2, i, "field_index", 5L)
        }
        i <- collapse::whichv(meta_2$variable, "type")
        if (length(i)) {
            set(meta_2, i, "field_index", 7L)
        }
        dt6_12 <- dt6[
            meta_2[, list(id, index, object_id, field_index)],
            on = c("id", "index")
        ]
        set(dt6_12, NULL, "index", NULL)
        setnames(dt6_12, "field_index", "index")

        # variable values
        meta_3 <- meta[,
            list(
                id = rep(id, val_number),
                index = seq(start, end),
                field_index = seq.int(val_number) + 10L
            ),
            by = "object_id"
        ]
        dt6_13 <- dt6[meta_3, on = c("id", "index")]
        set(dt6_13, NULL, "index", NULL)
        setnames(dt6_13, "field_index", "index")

        dt6_1 <- rbindlist(list(dt6_11, dt6_12, dt6_13), use.names = TRUE)
        # retain object order
        setorderv(dt6_1, c("id", "index"))
        dt6_1 <- dt6_1[J(meta$object_id), on = "object_id"]

        # update object id
        set(dt6_1, NULL, "id", NULL)
        setnames(dt6_1, "object_id", "id")
        setcolorder(dt6_1, "id")
        # }}}

        # variable list
        dt6_2 <- init_list_dt(
            dt6,
            rbindlist(list(
                num_vars[, list(id, index = 1L)],
                meta[, list(id, index = idx_var)]
            ))
        )
        dt6_2[, id := -.GRP + id_max, by = "id"]
        id_max <- min(dt6_2$id)

        # lookup object {{{
        dt6_31 <- init_lookup_dt(
            dt6,
            quote(index <= 30L),
            ref = 9L,
            min_max = 22L:23L,
            type = 30L
        )[index <= 10L]

        meta_out <- meta[,
            list(
                # where to start
                start = max(end) + 1L,
                # variable #3 above should be listed before output data
                step = if (.N <= 2L) 0L else .N - 2L,
                # number of output data per variable #1
                num = if (.N <= 2L) 0L else val_number[[1L]] * val_number[[2L]]
            ),
            by = "id"
        ][
            dt6[, list(end = max(which(!is.na(value)))), by = "id"],
            on = "id"
        ]

        # get exact field index for each value
        meta_out <- meta_out[,
            list(index = {
                # for case when variable number no more than 2
                if (step == 0L) {
                    seq(start, end)
                } else {
                    # for case when variable number more than 2
                    unlist(lapply(
                        seq(start + step, end, by = step + num),
                        seq,
                        length.out = num
                    ))
                }
            }),
            by = "id"
        ]

        dt6_32 <- dt6[meta_out, on = c("id", "index")]
        dt6_32[, index := seq.int(.N) + 10L, by = "id"]
        dt6_32[, class := "Table:Lookup"]

        # split by independent variables in each object
        vars <- split(
            dt6_13[, list(
                id,
                object_id,
                value = suppressWarnings(as.numeric(value))
            )],
            by = c("id", "object_id"),
            flatten = FALSE,
            keep.by = FALSE
        )
        # reverse the order of independent variables and unlist
        vars <- apply2(vars, asc, function(var, ascending) {
            var <- lapply(var, unlist, use.names = FALSE)
            if (!ascending[1L] && length(var) >= 1L) {
                var[[1L]] <- rev(var[[1L]])
            }
            if (!ascending[2L] && length(var) >= 2L) {
                var[[2L]] <- rev(var[[2L]])
            }
            var
        })
        vars <- lapply(vars, rev)

        # get combination
        cj <- function(...) data.table::CJ(..., sorted = FALSE, unique = FALSE)
        vars <- lapply(vars, function(x) do.call(cj, x))

        # get output
        outs <- split(dt6_32[, list(id, value)], by = "id", keep.by = FALSE)
        outs <- lapply(outs, unlist, use.names = FALSE)

        # combine value and output
        vals <- apply2(vars, outs, function(var, out) {
            set(var, NULL, "value", out)
        })
        # change order
        vals <- lapply(vals, function(dt) {
            setorderv(dt, rev(setdiff(names(dt), "value")))
        })
        # replace with ordered values
        set(
            dt6_32,
            NULL,
            "value",
            as.character(unlist(lapply(vals, "[[", "value")))
        )
        dt6_3 <- rbindlist(list(dt6_31, dt6_32))
        dt6_3[, id := -.GRP + id_max, by = "id"]
        # }}}

        dt6 <- rbindlist(list(dt6_1, dt6_2, dt6_3))
        setorderv(dt6, c("id", "index"))
    }
    # }}}

    # 7: ThermalStorage:Ice:Detailed {{{
    dt7 <- trans_action(
        idf,
        "ThermalStorage:Ice:Detailed",
        reset = list(6L, "quadraticlinear", "FractionDischargedLMTD"),
        reset = list(6L, "cubiclinear", "LMTDMassFlow"),
        reset = list(8L, "quadraticlinear", "FractionChargedLMTD"),
        reset = list(8L, "cubiclinear", "LMTDMassFlow")
    )
    # }}}
    # 8: ZoneHVAC:EquipmentList {{{
    dt8 <- trans_action(idf, "ZoneHVAC:EquipmentList")
    if (nrow(dt8)) {
        clg <- dt8[index > 2L & ((index - 2L) - 5L) %% 6 == 0L & !is.na(value)]
        if (!nrow(clg)) {
            dt8_1 <- data.table()
        } else {
            clg[, object_id := -.I + id_max]
            clg[is.na(name), name := ""]
            dt8_1 <- clg[,
                list(
                    id,
                    class = "Schedule:Constant",
                    index = 1L:3L,
                    value = c(
                        paste0(
                            name,
                            " CoolingFrac",
                            as.integer((index - 3L) / 6L + 1L)
                        ),
                        "ZoneEqList ScheduleTypeLimits",
                        value
                    )
                ),
                by = "object_id"
            ]
            id_max <- min(clg$object_id)

            # update value
            set(clg, NULL, "value", dt8_1[index == 1L, value])
            dt8[clg, on = c("id", "index"), value := i.value]

            # clean
            set(dt8_1, NULL, "id", NULL)
            setnames(dt8_1, "object_id", "id")
        }

        htg <- dt8[index > 2L & ((index - 2L) - 6L) %% 6 == 0L & !is.na(value)]
        if (!nrow(htg)) {
            dt8_2 <- data.table()
        } else {
            htg[, object_id := -.I + id_max]
            htg[is.na(name), name := ""]
            dt8_2 <- htg[,
                list(
                    id,
                    class = "Schedule:Constant",
                    index = 1L:3L,
                    value = c(
                        paste0(
                            name,
                            " HeatingFrac",
                            as.integer((index - 3L) / 6L + 1L)
                        ),
                        "ZoneEqList ScheduleTypeLimits",
                        value
                    )
                ),
                by = "object_id"
            ]
            id_max <- min(htg$object_id)

            # update value
            set(htg, NULL, "value", dt8_2[index == 1L, value])
            dt8[htg, on = c("id", "index"), value := i.value]

            # clean
            set(dt8_2, NULL, "id", NULL)
            setnames(dt8_2, "object_id", "id")
        }

        # add a schedule type object for sequential clg/htg fraction
        if (
            (nrow(dt8_1) || nrow(dt8_2)) &&
                (!idf$is_valid_class("ScheduleTypeLimits") ||
                    !idf$is_valid_name("ZoneEqList ScheduleTypeLimits"))
        ) {
            add_zone_eq_stl <- TRUE
        }

        dt8 <- rbindlist(list(dt8, dt8_1, dt8_2), fill = TRUE)
    }
    # }}}

    trans_commit_hop(
        idf,
        "9.2",
        target_cls,
        rbindlist(mget(paste0("dt", 1:8))),
        in_place = in_place,
        defer_ref = defer_ref,
        before_process = if (add_zone_eq_stl) {
            function(new_idf) {
                dt_stl <- data.table(
                    id = 1L,
                    class = "ScheduleTypeLimits",
                    index = 1:4,
                    value = c(
                        "ZoneEqList ScheduleTypeLimits",
                        "0",
                        "1",
                        "Continuous"
                    )
                )
                trans_load_objects(
                    new_idf,
                    dt_stl,
                    default = TRUE,
                    empty = FALSE,
                    defer_ref = defer_ref
                )
            }
        }
    )
}
# }}}
# trans_920_930 {{{
#' @importFrom checkmate assert_true
trans_funs$f920t930 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "9.2")

    target_cls <- c(
        "AirConditioner:VariableRefrigerantFlow", # 1
        "AirTerminal:SingleDuct:Uncontrolled", # 2
        "ZoneHVAC:EquipmentList", # 3
        "AirLoopHVAC:ZoneSplitter", # 4
        "AirLoopHVAC:SupplyPlenum", # 5
        "AirLoopHVAC", # 6
        "RoomAir:Node:AirflowNetwork:HVACEquipment", # 7
        "AirflowNetwork:Distribution:Node", # 8
        "AirflowNetwork:Distribution:Linkage", # 9
        "Boiler:HotWater", # 10
        "Boiler:Steam", # 11
        "Chiller:EngineDriven", # 12
        "Chiller:CombustionTurbine", # 13
        "ChillerHeater:Absorption:DirectFired", # 14
        "Coil:Cooling:DX:MultiSpeed", # 15
        "Coil:Heating:Fuel", # 16
        "Coil:Heating:DX:MultiSpeed", # 17
        "EnergyManagementSystem:Program", # 18
        "EnergyManagementSystem:Subroutine", # 19
        "EnergyManagementSystem:MeteredOutputVariable", # 20
        "Exterior:FuelEquipment", # 21
        "FuelFactors", # 22
        "Generator:CombustionTurbine", # 23
        "Generator:InternalCombustionEngine", # 24
        "Generator:MicroTurbine", # 25
        "GlobalGeometryRules", # 26
        "HeatPump:WaterToWater:EIR:Heating", # 27
        "HeatPump:WaterToWater:EIR:Cooling", # 28
        "HVACTemplate:System:VRF", # 29
        "HVACTemplate:Plant:Boiler", # 30
        "LifeCycleCost:UsePriceEscalation", # 31
        "LifeCycleCost:UseAdjustment", # 32
        "OtherEquipment", # 33
        "Output:Table:SummaryReports", # 34
        "ShadowCalculation", # 35
        "WaterHeater:Mixed", # 36
        "WaterHeater:Stratified", # 37
        "ZoneHVAC:HybridUnitaryHVAC" # 38
    )

    # fix_fuel_types {{{
    fix_fuel_types <- function(dt, idx) {
        if (!nrow(dt)) {
            return(dt)
        }

        input <- dt[dt$index %iin% idx]
        if (!nrow(input)) {
            return(dt)
        }

        set(input, NULL, "value", stri_trans_tolower(input$value))

        map <- data.table(
            old = c(
                "electricity",
                "electric",
                "elec",
                "gas",
                "naturalgas",
                "natural gas",
                "propane",
                "propanegas",
                "lpg",
                "propane gas",
                "fueloil#1",
                "fuel oil #1",
                "fuel oil",
                "distillate oil",
                "distillateoil",
                "fueloil#2",
                "fuel oil #2",
                "residual oil",
                "residualoil"
            ),
            new = c(
                "Electricity",
                "Electricity",
                "Electricity",
                "NaturalGas",
                "NaturalGas",
                "NaturalGas",
                "Propane",
                "Propane",
                "Propane",
                "Propane",
                "FuelOilNo1",
                "FuelOilNo1",
                "FuelOilNo1",
                "FuelOilNo1",
                "FuelOilNo1",
                "FuelOilNo2",
                "FuelOilNo2",
                "FuelOilNo2",
                "FuelOilNo2"
            )
        )

        input[map, on = c("value" = "old"), value := i.new]
        dt[input, on = c("id", "index"), value := i.value]
    }
    # }}}

    # 1: AirConditioner:VariableRefrigerantFlow {{{
    dt1 <- trans_action(idf, "AirConditioner:VariableRefrigerantFlow")
    dt1 <- fix_fuel_types(dt1, 67L)
    # }}}
    # 2: AirTerminal:SingleDuct:Uncontrolled {{{
    dt2_adu <- data.table()
    dt2 <- trans_action(
        idf,
        c(
            "AirTerminal:SingleDuct:ConstantVolume:NoReheat" = "AirTerminal:SingleDuct:Uncontrolled"
        ),
        insert = list(3L, " ATInlet")
    )
    if (nrow(dt2)) {
        # create a nwe inlet node name using the original zone supply air node
        dt2[
            dt2$index %iin% c(3L, 4L),
            by = "id",
            value := {
                pre <- if (is.na(value[2L])) "" else value[2L]
                value[1L] <- paste0(pre, value[1L])
                value
            }
        ]

        # create one air distribution unit for each terminal
        dt2_adu <- get_idf_table(
            get_priv_env(use_idd("9.3", "auto"))$idd_env(),
            get_priv_env(idf)$idf_env(),
            class = rep("ZoneHVAC:AirDistributionUnit", length(unique(dt2$id))),
            all = TRUE,
            init = TRUE
        )
        i1 <- collapse::whichv(dt2$index, 1L)
        nm <- dt2$value[i1]
        ok <- collapse::whichNA(nm, invert = TRUE)
        if (length(ok)) {
            nm[ok] <- paste(nm[ok], "ADU")
        }
        set(dt2_adu, collapse::whichv(dt2_adu$index, 1L), "value", nm)
        set(
            dt2_adu,
            collapse::whichv(dt2_adu$index, 2L),
            "value",
            dt2$value[collapse::whichv(dt2$index, 4L)]
        )
        set(
            dt2_adu,
            collapse::whichv(dt2_adu$index, 3L),
            "value",
            "AirTerminal:SingleDuct:ConstantVolume:NoReheat"
        )
        set(
            dt2_adu,
            collapse::whichv(dt2_adu$index, 4L),
            "value",
            dt2$value[i1]
        )
        set(dt2_adu, dt2_adu$index %iin% 5:6, "value", NA_character_)
        i8 <- collapse::whichv(dt2$index, 8L)
        set(
            dt2_adu,
            collapse::whichv(dt2_adu$index, 7L),
            "value",
            if (length(i8)) dt2$value[i8] else NA_character_
        )

        # after creating ADU, remove the 7th field, i.e. design specification
        # sizing object
        dt2 <- dt2[index < 7L]

        # all outlet nodes
        nodes <- dt2[collapse::whichv(dt2$index, 4L)]
        set(nodes, NULL, "value_lower", stri_trans_tolower(nodes$value))

        # all nodelists
        nodelists <- idf$to_table(class = "NodeList")
        set(nodelists, NULL, "value_lower", stri_trans_tolower(nodelists$value))
        set(nodelists, NULL, "matched", FALSE)
    }
    # }}}
    # 3: ZoneHVAC:EquipmentList {{{
    dt3 <- trans_action(idf, "ZoneHVAC:EquipmentList")
    # replace object types and names accordingly
    if (nrow(dt2) && nrow(dt3)) {
        set(dt3, NULL, "value_lower", stri_trans_tolower(dt3$value))
        # calculate extensible group
        dt3[,
            by = "id",
            extensible_field_index := (index - 2L) %/%
                6L *
                6L +
                (index - 2L) %% 6L
        ]
        i12 <- dt3$index %iin% 1:2
        if (length(i12)) {
            set(dt3, i12, "extensible_field_index", 0L)
        }

        i_m <- intersect(
            collapse::whichv(dt3$extensible_field_index, 1L),
            collapse::whichv(
                dt3$value_lower,
                "airterminal:singleduct:uncontrolled"
            )
        )
        m <- dt3[i_m, list(id, index)]
        dt3[m, on = c("id", "index"), value := "ZoneHVAC:AirDistributionUnit"]
        dt3[
            m[, index := index + 1L],
            on = c("id", "index"),
            value := {
                value[!is.na(value)] <- paste(value[!is.na(value)], "ADU")
                value
            }
        ]

        set(dt3, NULL, c("value_lower", "extensible_field_index"), NULL)
    }
    # }}}

    # replace_node {{{
    replace_node <- function(dt, nodes, nodelists = NULL, index_exclude) {
        set(dt, NULL, "value_lower", stri_trans_tolower(dt$value))

        # check if the node is referenced directly
        set(dt, NULL, "matched", FALSE)
        dt[nodes, on = "value_lower", matched := TRUE]
        # exclude specified fields
        i_ex <- dt$index %iin% index_exclude
        if (length(i_ex)) {
            set(dt, i_ex, "matched", FALSE)
        }
        # exclude empty fields
        i_na <- collapse::whichNA(dt$value_lower)
        if (length(i_na)) {
            set(dt, i_na, "matched", FALSE)
        }
        i_m <- collapse::whichv(dt$matched, TRUE)
        if (length(i_m)) {
            set(dt, i_m, "value", paste(dt$value[i_m], "ATInlet"))
        }

        # check if the node is referenced by a node list
        if (!is.null(nodelists)) {
            # get matched node list id
            dt[
                nodelists[collapse::whichv(nodelists$index, 1L)],
                on = "value_lower",
                id_list := i.id
            ]
            # exclude specified fields
            if (length(i_ex)) {
                set(dt, i_ex, "id_list", NA_integer_)
            }
            # exclude empty fields
            if (length(i_na)) {
                set(dt, i_na, "id_list", NA_integer_)
            }

            # extract all matched node lists that contain target nodes
            nl <- nodelists[J(dt[!is.na(id_list), id_list]), on = "id"][
                nodes,
                on = "value_lower",
                matched := TRUE
            ]
            nl <- nl[collapse::whichv(nl$matched, TRUE)]

            # tag matched field in the whole nodelist table
            nodelists[nl, on = c("id", "index"), matched := TRUE]

            # append name suffix
            i_nl <- dt$id_list %iin% nl$id
            if (length(i_nl)) {
                set(dt, i_nl, "value", paste(dt$value[i_nl], "ATInlet"))
            }

            set(dt, NULL, "id_list", NULL)
        }

        # clean up columns
        set(dt, NULL, c("value_lower", "matched"), NULL)
    }
    # }}}
    # 4: AirLoopHVAC:ZoneSplitter {{{
    dt4 <- trans_action(idf, "AirLoopHVAC:ZoneSplitter")
    if (nrow(dt2) && nrow(dt4)) {
        dt4 <- replace_node(dt4, nodes, nodelists, 1:2)
    }
    # }}}
    # 5: AirLoopHVAC:SupplyPlenum {{{
    dt5 <- trans_action(idf, "AirLoopHVAC:SupplyPlenum")
    if (nrow(dt2) && nrow(dt5)) {
        dt5 <- replace_node(dt5, nodes, nodelists, 1:4)
    }
    # }}}
    # 6: AirLoopHVAC {{{
    dt6 <- trans_action(idf, "AirLoopHVAC")
    if (nrow(dt2) && nrow(dt6)) {
        dt6 <- replace_node(dt6, nodes, nodelists, setdiff(1:11, 9L))
    } # 9
    # }}}
    # 7: RoomAir:Node:AirflowNetwork:HVACEquipment {{{
    dt7 <- trans_action(idf, "RoomAir:Node:AirflowNetwork:HVACEquipment")
    # replace object types and names accordingly
    if (nrow(dt2) && nrow(dt7)) {
        set(dt7, NULL, "value_lower", stri_trans_tolower(dt7$value))
        # calculate extensible group
        dt7[,
            by = "id",
            extensible_field_index := (index - 1L) %/%
                4L *
                4L +
                (index - 1L) %% 4L
        ]
        i1 <- collapse::whichv(dt7$index, 1L)
        if (length(i1)) {
            set(dt7, i1, "extensible_field_index", 0L)
        }

        i_m <- intersect(
            collapse::whichv(dt7$extensible_field_index, 1L),
            collapse::whichv(
                dt7$value_lower,
                "airterminal:singleduct:uncontrolled"
            )
        )
        m <- dt7[i_m, list(id, index)]
        dt7[m, on = c("id", "index"), value := "ZoneHVAC:AirDistributionUnit"]
        dt7[
            m[, index := index + 1L],
            on = c("id", "index"),
            value := {
                value[!is.na(value)] <- paste(value[!is.na(value)], "ADU")
                value
            }
        ]

        set(dt7, NULL, c("value_lower", "extensible_field_index"), NULL)
    }
    # }}}
    # 8: AirflowNetwork:Distribution:Node {{{
    dt8 <- trans_action(idf, "AirflowNetwork:Distribution:Node")
    if (nrow(dt2) && nrow(dt8)) {
        # store original node name
        i2 <- collapse::whichv(dt8$index, 2L)
        val <- dt8$value[i2]
        # store original data
        ori <- copy(dt8)

        dt8 <- replace_node(dt8, nodes, NULL, setdiff(1:4, 2L))

        # get matched object id
        id_m <- dt8$id[i2][which(dt8$value[i2] != val)]

        if (length(id_m)) {
            dt8 <- dt8[id %in% id_m]
            i1 <- collapse::whichv(dt8$index, 1L)
            if (length(i1)) {
                v1 <- dt8$value[i1]
                v1[collapse::whichNA(v1)] <- ""
                set(dt8, i1, "value", paste(v1, "ATInlet"))
            }
            set(dt8, NULL, "id", -dt8$id)
            dt8 <- rbindlist(list(ori, dt8))
        }
    }
    # }}}
    # 9: AirflowNetwork:Distribution:Linkage {{{
    dt9 <- trans_action(idf, "AirflowNetwork:Distribution:Linkage")
    if (nrow(dt2) && nrow(dt8) && any(dt8$id < 0) && nrow(dt9)) {
        # store original node name
        i3 <- collapse::whichv(dt9$index, 3L)
        val <- dt9$value[i3]
        # store original data
        ori <- copy(dt9)

        # get matched nodes
        dt9 <- replace_node(
            dt9,
            # use the original matched node names
            nodes = dt8[
                id %in% dt8[id < 0, -id] & index == 1L,
                list(value_lower = stri_trans_tolower(value))
            ],
            NULL,
            setdiff(1:5, 3L)
        )

        # get matched object id
        m <- dt9$value[i3] != val

        if (any(m)) {
            # create new linkage
            dt9_1 <- dt9[id %in% unique(id)[m]]

            # assume component is a duct
            trans_ensure_reference(idf)
            rel <- idf$object_relation(
                unique(dt9_1$id),
                "ref_to",
                class = "AirflowNetwork:Distribution:Component:Duct"
            )$ref_to

            # get id of objects that reference ducts
            id_m <- unique(rel$object_id)

            # update data for linkage
            dt9_1[,
                by = "id",
                value := {
                    val <- value
                    val[1L] <- paste(value[1L], "ATInlet")
                    val[2L] <- value[3L]
                    # remove suffix
                    val[3L] <- stri_sub(value[3L], to = -9L)
                    # give a warning if the referenced duct is not found
                    if (.BY$id %in% id_m) {
                        val[4L] <- paste(val[1L], "Duct")
                    } else {
                        warn(
                            sprintf(
                                paste0(
                                    "Linkage component '%s' in '%s'[id:%s] in class 'AirflowNetwork:Distribution:Linkage' ",
                                    "is not an 'AirflowNetwork:Distribution:Component:Duct' object. ",
                                    "No new duct will be added."
                                ),
                                value[4L],
                                name[1L],
                                .BY$id
                            ),
                            "trans_920_930"
                        )
                    }
                    val
                }
            ]

            # create a matching new duct for the new linkage
            dt9_2 <- idf$to_table(rel$src_object_id)
            i <- collapse::whichv(dt9_2$index, 1L)
            if (length(i)) {
                set(
                    dt9_2,
                    i,
                    "value",
                    dt9_1[J(id_m, 4L), on = c("id", "index"), value]
                )
            }
            i <- collapse::whichv(dt9_2$index, 2L)
            if (length(i)) {
                set(dt9_2, i, "value", "0.0001")
            }
            i <- collapse::whichv(dt9_2$index, 6L)
            if (length(i)) {
                set(dt9_2, i, "value", "0.0")
            }
            i <- collapse::whichv(dt9_2$index, 7L)
            if (length(i)) {
                set(dt9_2, i, "value", "0.0000001")
            }
            i <- collapse::whichv(dt9_2$index, 8L)
            if (length(i)) {
                set(dt9_2, i, "value", "0.0000001")
            }

            # update object id
            set(dt9_1, NULL, "id", -dt9_1$id)
            dt9 <- rbindlist(list(dt9, dt9_1, dt9_2))
        }
    }
    # }}}
    # 10: Boiler:HotWater {{{
    dt10 <- trans_action(idf, "Boiler:HotWater")
    dt10 <- fix_fuel_types(dt10, 2L)
    # }}}
    # 11: Boiler:Steam {{{
    dt11 <- trans_action(idf, "Boiler:Steam")
    dt11 <- fix_fuel_types(dt11, 2L)
    # }}}
    # 12: Chiller:EngineDriven {{{
    dt12 <- trans_action(idf, "Chiller:EngineDriven")
    dt12 <- fix_fuel_types(dt12, 36L)
    # }}}
    # 13: Chiller:CombustionTurbine {{{
    dt13 <- trans_action(idf, "Chiller:CombustionTurbine")
    dt13 <- fix_fuel_types(dt13, 55L)
    # }}}
    # 14: ChillerHeater:Absorption:DirectFired {{{
    dt14 <- trans_action(idf, "ChillerHeater:Absorption:DirectFired")
    dt14 <- fix_fuel_types(dt14, 33L)
    # }}}
    # 15: Coil:Cooling:DX:MultiSpeed {{{
    dt15 <- trans_action(idf, "Coil:Cooling:DX:MultiSpeed")
    dt15 <- fix_fuel_types(dt15, 17L)
    # }}}
    # 16: Coil:Heating:Fuel {{{
    dt16 <- trans_action(idf, "Coil:Heating:Fuel")
    dt16 <- fix_fuel_types(dt16, 3L)
    # }}}
    # 17: Coil:Heating:DX:MultiSpeed {{{
    dt17 <- trans_action(idf, "Coil:Heating:DX:MultiSpeed")
    dt17 <- fix_fuel_types(dt17, 16L)
    # }}}
    # 18: EnergyManagementSystem:Program {{{
    dt18 <- trans_action(idf, "EnergyManagementSystem:Program", aling = FALSE)
    # change function '@CpAirFnWTdb' to '@CpAirFnW' and remove the 2nd argument
    if (nrow(dt18)) {
        dt18[
            index > 1L &
                stri_detect_fixed(
                    value,
                    "@CpAirFnWTdb",
                    case_insensitive = TRUE
                ),
            value := {
                stri_replace_first_regex(
                    value,
                    "@CpAirFnWTdb\\s+(.+)\\s+.+",
                    "@CpAirFnW $1",
                    case_insensitive = TRUE
                )
            }
        ]
    }
    # }}}
    # 19: EnergyManagementSystem:Subroutine {{{
    dt19 <- trans_action(idf, "EnergyManagementSystem:Subroutine")
    # change function '@CpAirFnWTdb' to '@CpAirFnW' and remove the 2nd argument
    if (nrow(dt19)) {
        dt19[
            index > 1L &
                stri_detect_fixed(
                    value,
                    "@CpAirFnWTdb",
                    case_insensitive = TRUE
                ),
            value := {
                stri_replace_first_regex(
                    value,
                    "@CpAirFnWTdb\\s+(.+)\\s+.+",
                    "@CpAirFnW $1",
                    case_insensitive = TRUE
                )
            }
        ]
    }
    # }}}
    # 20: EnergyManagementSystem:MeteredOutputVariable {{{
    dt20 <- trans_action(idf, "EnergyManagementSystem:MeteredOutputVariable")
    dt20 <- fix_fuel_types(dt20, 5L)
    # }}}
    # 21: Exterior:FuelEquipment {{{
    dt21 <- trans_action(idf, "Exterior:FuelEquipment")
    dt21 <- fix_fuel_types(dt21, 2L)
    # }}}
    # 22: FuelFactors {{{
    dt22 <- trans_action(idf, "FuelFactors")
    dt22 <- fix_fuel_types(dt22, 1L)
    # }}}
    # 23: Generator:CombustionTurbine {{{
    dt23 <- trans_action(idf, "Generator:CombustionTurbine")
    dt23 <- fix_fuel_types(dt23, 22L)
    # }}}
    # 24: Generator:InternalCombustionEngine {{{
    dt24 <- trans_action(idf, "Generator:InternalCombustionEngine")
    dt24 <- fix_fuel_types(dt24, 20L)
    # }}}
    # 25: Generator:MicroTurbine {{{
    dt25 <- trans_action(idf, "Generator:MicroTurbine")
    dt25 <- fix_fuel_types(dt25, 12L)
    # }}}
    # 26: GlobalGeometryRules {{{
    dt26 <- trans_action(
        idf,
        "GlobalGeometryRules",
        reset = list(1L, "ULC", "UpperLeftCorner"),
        reset = list(1L, "LLC", "LowerLeftCorner"),
        reset = list(1L, "LRC", "LowerRightCorner"),
        reset = list(1L, "URC", "UpperRightCorner"),
        reset = list(2L, "CCW", "Counterclockwise"),
        reset = list(2L, "CW", "Clockwise"),
        reset = list(
            3L,
            c("WCS", "WorldCoordinateSystem", "Absolute"),
            "World"
        ),
        reset = list(3L, c("Local", "Rel"), "Relative"),
        reset = list(
            4L,
            c("WCS", "WorldCoordinateSystem", "Absolute"),
            "World"
        ),
        reset = list(4L, c("Local", "Rel"), "Relative"),
        reset = list(
            5L,
            c("WCS", "WorldCoordinateSystem", "Absolute"),
            "World"
        ),
        reset = list(5L, c("Local", "Rel"), "Relative")
    )
    # }}}
    # 27: HeatPump:WaterToWater:EIR:Heating {{{
    dt27 <- trans_action(
        idf,
        c(
            "HeatPump:PlantLoop:EIR:Heating" = "HeatPump:WaterToWater:EIR:Heating"
        ),
        insert = list(4L)
    )
    # }}}
    # 28: HeatPump:WaterToWater:EIR:Cooling {{{
    dt28 <- trans_action(
        idf,
        c(
            "HeatPump:PlantLoop:EIR:Cooling" = "HeatPump:WaterToWater:EIR:Cooling"
        ),
        insert = list(4L)
    )
    # }}}
    # 29: HVACTemplate:System:VRF {{{
    dt29 <- trans_action(idf, "HVACTemplate:System:VRF")
    dt29 <- fix_fuel_types(dt29, 37L)
    # }}}
    # 30: HVACTemplate:Plant:Boiler {{{
    dt30 <- trans_action(idf, "HVACTemplate:Plant:Boiler")
    dt30 <- fix_fuel_types(dt30, 5L)
    # }}}
    # 31: LifeCycleCost:UsePriceEscalation {{{
    dt31 <- trans_action(idf, "LifeCycleCost:UsePriceEscalation")
    dt31 <- fix_fuel_types(dt31, 2L)
    # }}}
    # 32: LifeCycleCost:UseAdjustment {{{
    dt32 <- trans_action(idf, "LifeCycleCost:UseAdjustment")
    dt32 <- fix_fuel_types(dt32, 2L)
    # }}}
    # 33: OtherEquipment {{{
    dt33 <- trans_action(idf, "OtherEquipment")
    dt33 <- fix_fuel_types(dt33, 2L)
    # }}}
    # 34: Output:Table:SummaryReports {{{
    dt34 <- trans_action(idf, "Output:Table:SummaryReports")
    if (nrow(dt34)) {
        vl <- stri_trans_tolower(dt34$value)
        i <- vl %iin% c("abups", "beps")
        if (length(i)) {
            set(dt34, i, "value", "AnnualBuildingUtilityPerformanceSummary")
        }
        i <- collapse::whichv(vl, "ivrs")
        if (length(i)) {
            set(dt34, i, "value", "InputVerificationandResultsSummary")
        }
        i <- collapse::whichv(vl, "css")
        if (length(i)) {
            set(dt34, i, "value", "ComponentSizingSummary")
        }
        i <- collapse::whichv(vl, "shad")
        if (length(i)) {
            set(dt34, i, "value", "SurfaceShadowingSummary")
        }
        i <- collapse::whichv(vl, "eio")
        if (length(i)) set(dt34, i, "value", "InitializationSummary")
    }
    # }}}
    # 35: ShadowCalculation {{{
    dt35 <- trans_action(
        idf,
        "ShadowCalculation",
        all = TRUE,
        insert = list(7L)
    )
    if (nrow(dt35)) {
        dt35[,
            by = "id",
            value := {
                val <- value
                value_lower <- stri_trans_tolower(value)
                val[1L] <- switch(
                    value_lower[6L],
                    scheduledshading = "Scheduled",
                    importedshading = "Imported",
                    "PolygonClipping"
                )
                val[2L] <- switch(
                    value_lower[1L],
                    averageoverdaysinfrequency = "Periodic",
                    timestepfrequency = "Timestep",
                    ""
                )
                val[3:5] <- value[2:4]
                val[6L] <- ""
                val[7L] <- value[5L]
                val
            }
        ]
    }
    # }}}
    # 36: WaterHeater:Mixed {{{
    dt36 <- trans_action(idf, "WaterHeater:Mixed")
    dt36 <- fix_fuel_types(dt36, c(11L, 15L, 18L))
    # }}}
    # 37: WaterHeater:Stratified {{{
    dt37 <- trans_action(idf, "WaterHeater:Stratified")
    dt37 <- fix_fuel_types(dt37, c(17L, 20L, 24L))
    # }}}
    # 38: ZoneHVAC:HybridUnitaryHVAC {{{
    dt38 <- trans_action(idf, "ZoneHVAC:HybridUnitaryHVAC")
    dt38 <- fix_fuel_types(dt37, 18:20)
    # }}}

    # create new NodeList if necessary {{{
    if (nrow(dt2) && any(nodelists$matched)) {
        i_m <- collapse::whichv(nodelists$matched, TRUE)
        set(nodelists, i_m, "value", paste(nodelists$value[i_m], "ATInlet"))
        nodelists <- nodelists[nodelists$id %iin% nodelists$id[i_m]]
        i1 <- collapse::whichv(nodelists$index, 1L)
        if (length(i1)) {
            set(nodelists, i1, "value", paste(nodelists$value[i1], "ATInlet"))
        }
        set(nodelists, NULL, c("matched", "value_lower"), NULL)
        dt2 <- rbindlist(list(dt2, nodelists))
    }
    # }}}

    trans_commit_hop(
        idf,
        "9.3",
        target_cls,
        rbindlist(mget(paste0("dt", 1:38))),
        in_place = in_place,
        defer_ref = defer_ref,
        after_process = if (nrow(dt2_adu)) {
            function(new_idf) {
                trans_load_objects(
                    new_idf,
                    dt2_adu,
                    default = FALSE,
                    empty = TRUE,
                    defer_ref = defer_ref
                )
            }
        }
    )
}
# }}}
# trans_930_940 {{{
#' @importFrom checkmate assert_true
trans_funs$f930t940 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "9.3")

    target_cls <- c(
        "Construction:InternalSource", # 1
        "EnergyManagementSystem:Actuator", # 2
        "Output:DebuggingData", # 3
        "Output:Diagnostics", # 4
        "PerformancePrecisionTradeoffs", # 5
        # only issue warning
        # "PythonPlugin:Instance",
        "ZoneHVAC:LowTemperatureRadiant:VariableFlow", # 6
        "ZoneHVAC:LowTemperatureRadiant:Electric", # 7
        "ZoneHVAC:LowTemperatureRadiant:ConstantFlow", # 8
        "ZoneHVAC:HybridUnitaryHVAC" # 9
    )

    # 1: Construction:InternalSource {{{
    dt1 <- trans_action(
        idf,
        "Construction:InternalSource",
        insert = list(6, "0.0")
    )
    # }}}
    # 2: EnergyManagementSystem:Actuator {{{
    dt2 <- trans_action(
        idf,
        "EnergyManagementSystem:Actuator",
        reset = list(4L, "Electric Power Level", "Electricity Rate"),
        reset = list(4L, "Gas Power Level", "NaturalGas Rate")
    )
    # }}}
    # 3: Output:DebuggingData {{{
    dt3 <- trans_action(idf, "Output:DebuggingData")
    if (nrow(dt3)) {
        # convert 1 & 0 to Yes and No and warning if non-numeric values found
        set(dt3, NULL, "value_num", suppressWarnings(as.numeric(dt3$value)))
        set(dt3, NULL, "value", "No")

        dt3[
            is.na(value_num),
            by = c("id", "index"),
            c("value", "value_num") := {
                warn(
                    sprintf(
                        paste0(
                            "Field '%s' for object [id:%s] in class 'Output:DebuggingData' ",
                            "is not a number, defaulting to 'No'."
                        ),
                        field[1L],
                        .BY$id
                    ),
                    "trans_930_940"
                )
                list("No", 0.0)
            }
        ]

        dt3[as.integer(value_num) == 1L, value := "Yes"]
        set(dt3, NULL, "value_num", NULL)
    }
    # }}}
    # 4: Output:Diagnostics {{{
    dt4 <- trans_action(idf, "Output:Diagnostics")
    if (nrow(dt4)) {
        if (length(unique(dt4$id)) > 1L) {
            # consolidate all into one
            warn(
                paste0(
                    "'Output:Diagnostics' has become an unique-object class in EnergyPlus v9.4. ",
                    "All other objects except the first one found will be listed as comments and ",
                    "their keys will be all consolidated into the first one."
                ),
                "trans_930_940"
            )
            id_cmt <- unique(dt4$id)[-1L]
            id_left <- dt4$id[1L]
            cmt <- idf$to_string(id_cmt, header = FALSE, format = "new_bot")
            idf$object(id_left)$comment(cmt)

            dt4 <- unique(dt4, by = "value")
            set(dt4, NULL, "id", id_left)
            set(dt4, NULL, "index", seq_len(nrow(dt4)))
        }
    }
    # }}}
    # 5: PerformancePrecisionTradeoffs {{{
    dt5 <- trans_action(
        idf,
        "PerformancePrecisionTradeoffs",
        reset = list(3L, "Mode05", "Mode06")
    )
    # }}}
    # 6: ZoneHVAC:LowTemperatureRadiant:VariableFlow {{{
    dt6 <- trans_action(
        idf,
        "ZoneHVAC:LowTemperatureRadiant:VariableFlow",
        insert = list(5L, "ConvectionOnly"),
        insert = list(7L, "0.016"),
        insert = list(9L, "0.35"),
        insert = list(11L, "HalfFlowPower")
    )
    # }}}
    # 7: ZoneHVAC:LowTemperatureRadiant:Electric {{{
    dt7 <- trans_action(
        idf,
        "ZoneHVAC:LowTemperatureRadiant:Electric",
        insert = list(10L, "HalfFlowPower")
    )
    # }}}
    # 8: ZoneHVAC:LowTemperatureRadiant:ConstantFlow {{{
    dt8 <- trans_action(
        idf,
        "ZoneHVAC:LowTemperatureRadiant:ConstantFlow",
        insert = list(5L, "ConvectionOnly"),
        insert = list(7L, "0.016"),
        insert = list(9L, "0.35"),
        insert = list(11L, "0.8")
    )
    # }}}
    # 9: ZoneHVAC:HybridUnitaryHVAC {{{
    dt9 <- trans_action(
        idf,
        "ZoneHVAC:HybridUnitaryHVAC",
        insert = list(15L, "Yes"),
        insert = list(16L),
        insert = list(17L),
        delete = list(19L)
    )
    if (nrow(dt9)) {
        dt9[, by = "id", index := seq_len(.N)]
    }
    # }}}

    # Warning for PythonPlugin:Instance {{{
    if (idf$is_valid_class("PythonPlugin:Instance")) {
        warn(
            paste0(
                "Objects in class 'PythonPlugin:Instance' found. ",
                "Note that the API has been changed from v9.3 and v9.4. ",
                "Please check the docs and update with new state argument."
            ),
            "trans_930_940"
        )
    }
    # }}}

    trans_commit_hop(
        idf,
        "9.4",
        target_cls,
        rbindlist(mget(paste0("dt", 1:9))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_940_950 {{{
#' @importFrom checkmate assert_true
trans_funs$f940t950 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "9.4")

    target_cls <- c(
        "Construction:AirBoundary", # 1
        "Coil:Cooling:WaterToAirHeatPump:EquationFit", # 2
        "Coil:Heating:WaterToAirHeatPump:EquationFit", # 3
        "Construction:InternalSource", # 4
        "HeatPump:WaterToWater:EquationFit:Cooling", # 5
        "HeatPump:WaterToWater:EquationFit:Heating", # 6
        "ZoneAirMassFlowConservation", # 7
        "ZoneHVAC:LowTemperatureRadiant:VariableFlow", # 8
        "ZoneHVAC:LowTemperatureRadiant:ConstantFlow", # 9
        "ZoneHVAC:Baseboard:RadiantConvective:Water", # 10
        "ZoneHVAC:Baseboard:RadiantConvective:Steam" # 11
    )

    NUM_ADDED <- 0L

    # 1: Construction:AirBoundary {{{
    dt1 <- trans_action(idf, "Construction:AirBoundary", min_fields = 6)
    if (nrow(dt1)) {
        dt1[index == 2L & stri_trans_tolower(value) %chin% "interiorwindow", {
            warn(
                sprintf(
                    paste0(
                        "Option 'InteriorWindow' for field 'Solar and Daylighting Method' ",
                        "in class 'Construction:AirBoundary' is no loger valid in Energyplus v9.5. ",
                        "All air boundaries will be modelled using the 'GroupedZones' method. Object(s) below were affected:\n%s"
                    ),
                    paste(
                        sprintf(
                            " #%s| Object '%s' [ID: %i]",
                            lpad(seq_along(index), "0"),
                            name,
                            id
                        ),
                        collapse = "\n"
                    )
                ),
                "trans_940_950"
            )
        }]
        dt1[index == 3L & stri_trans_tolower(value) %chin% "irtsurface", {
            warn(
                sprintf(
                    paste0(
                        "Option 'IRTSurface' for field 'Radiant Exchange Method' ",
                        "in class 'Construction:AirBoundary' is no loger valid in Energyplus v9.5. ",
                        "All air boundaries will be modelled using the 'GroupedZones' method. Object(s) below were affected:\n%s"
                    ),
                    paste(
                        sprintf(
                            " #%s| Object '%s' [ID: %i]",
                            lpad(seq_along(index), "0"),
                            name,
                            id
                        ),
                        collapse = "\n"
                    )
                ),
                "trans_940_950"
            )
        }]

        dt1 <- dt1[!index %in% c(2L, 3L)]
        dt1[, index := seq_len(.N), by = "id"]
    }
    # }}}

    split_curves <- function(dt, pos, name) {
        if (!nrow(dt)) {
            return(dt)
        }

        num_objs <- length(unique(dt$id))
        num <- viapply(pos, length)
        rng <- range(unlist(pos, use.names = FALSE))

        # fields that are retained
        dt_remain <- dt[index < rng[1L] | index > rng[2L]]
        # update field index
        dt_remain[
            index > rng[2L],
            index := seq(rng[1L] + length(pos), length.out = .N),
            by = "id"
        ]

        # curve fields
        dt_name <- dt[
            J(viapply(pos, "[[", 1L, use.names = FALSE)),
            on = "index"
        ]
        set(
            dt_name,
            NULL,
            "value",
            paste(
                rep(name, each = num_objs),
                rep(seq.int(num_objs), length(pos))
            )
        )
        set(
            dt_name,
            NULL,
            "index",
            rep(seq(min(pos[[1L]]), length.out = length(pos)), each = num_objs)
        )

        # curve objects
        ind_curve <- unlist(
            lapply(pos, function(x) c(1L, x)),
            use.names = FALSE
        )
        dt_curve <- dt[J(ind_curve), on = "index"]
        i1 <- collapse::whichv(dt_curve$index, 1L)
        if (length(i1)) {
            set(dt_curve, i1, "value", dt_name$value)
        }

        # update curve object IDs
        set(
            dt_curve,
            NULL,
            "id",
            rep(
                NUM_ADDED - seq.int(num_objs * length(pos)),
                rep(num + 1L, num_objs)
            )
        )
        # update curve object classes
        set(dt_curve, NULL, "class", rep(rep(names(pos), num + 1L), num_objs))
        # update curve object indices
        set(
            dt_curve,
            NULL,
            "index",
            rep(unlist(lapply(num + 1L, seq.int), use.names = FALSE), num_objs)
        )
        # create min max table
        dt_rng <- dt_curve[, by = "id", {
            class <- class[1L]
            num <- data.table::fcase(
                class[1L] == "Curve:QuadLinear"  ,  8L ,
                class[1L] == "Curve:QuintLinear" , 10L
            )
            index <- seq.int(num)
            value <- rep(c("-100", "100"), num / 2L)
            list(
                name = NA_character_,
                class,
                index,
                field = NA_character_,
                value
            )
        }]
        dt_curve <- rbindlist(list(dt_curve, dt_rng))
        dt_curve[, by = "id", index := seq.int(.N)]
        # update num of new objects added
        NUM_ADDED <<- min(dt_curve$id)

        rbindlist(list(dt_remain, dt_name, dt_curve))
    }

    # 2: Coil:Cooling:WaterToAirHeatPump:EquationFit {{{
    dt2 <- trans_action(
        idf,
        "Coil:Cooling:WaterToAirHeatPump:EquationFit",
        all = TRUE
    )
    dt2 <- split_curves(
        dt2,
        list(
            "Curve:QuadLinear" = 11:15,
            "Curve:QuintLinear" = 16:21,
            "Curve:QuadLinear" = 22:26
        ),
        c("WAHPCoolCapCurveTot", "WAHPCoolCapCurveSens", "WAHPCoolPowCurve")
    )
    # }}}
    # 3: Coil:Heating:WaterToAirHeatPump:EquationFit {{{
    dt3 <- trans_action(
        idf,
        "Coil:Heating:WaterToAirHeatPump:EquationFit",
        all = TRUE
    )
    dt3 <- split_curves(
        dt3,
        list("Curve:QuadLinear" = 10:14, "Curve:QuadLinear" = 15:19),
        c("WAHPHeatCapCurve", "WAHPHeatPowCurve")
    )
    # }}}
    # 4: Construction:InternalSource {{{
    dt4 <- trans_action(
        idf,
        c(
            "ConstructionProperty:InternalHeatSource" = "Construction:InternalSource"
        ),
        insert = list(1)
    )
    if (nrow(dt4)) {
        i1 <- collapse::whichv(dt4$index, 1L)
        if (length(i1)) {
            set(dt4, i1, "value", paste(dt4$name[i1], "Heat Source"))
        }
        # new construction
        dt41 <- dt4[index == 2L | index >= 8L]
        set(dt41, NULL, "class", "Construction")
        dt41[, index := seq.int(.N), by = "id"]
        set(dt41, NULL, "id", -rleid(dt41$id) + NUM_ADDED)
        NUM_ADDED <- min(dt41$id)

        dt4 <- rbindlist(list(dt4[index <= 7L], dt41))
    }
    # }}}
    # 5: HeatPump:WaterToWater:EquationFit:Cooling {{{
    dt5 <- trans_action(
        idf,
        "HeatPump:WaterToWater:EquationFit:Cooling",
        all = TRUE
    )
    dt5 <- split_curves(
        dt5,
        list("Curve:QuadLinear" = 10:14, "Curve:QuadLinear" = 15:19),
        c("WWHPCoolCapCurve", "WWHPCoolPowCurve")
    )
    # }}}
    # 6: HeatPump:WaterToWater:EquationFit:Heating {{{
    dt6 <- trans_action(
        idf,
        "HeatPump:WaterToWater:EquationFit:Heating",
        all = TRUE
    )
    dt6 <- split_curves(
        dt6,
        list("Curve:QuadLinear" = 10:14, "Curve:QuadLinear" = 15:19),
        c("WWHPHeatCapCurve", "WWHPHeatPowCurve")
    )
    # }}}
    # 7: ZoneAirMassFlowConservation {{{
    dt7 <- trans_action(
        idf,
        "ZoneAirMassFlowConservation",
        reset = list(1L, "Yes", "AdjustMixingOnly"),
        reset = list(1L, "No", "None")
    )
    # }}}

    split_radiant <- function(dt, remain, new, remain_since = NULL) {
        if (!nrow(dt)) {
            return(dt)
        }
        dt1 <- dt[J(c(remain)), on = "index", nomatch = NULL]
        if (!is.null(remain_since)) {
            dt1 <- rbindlist(list(dt1, dt[index >= remain_since]))
        }
        dt2 <- dt[J(c(new)), on = "index", nomatch = NULL]

        # construct design name
        dt1[, index := seq.int(.N), by = "id"]
        i2 <- collapse::whichv(dt1$index, 2L)
        if (length(i2)) {
            set(dt1, i2, "value", paste(dt1$value[i2], "Design Object"))
        }

        # construct design object
        set(dt2, NULL, "class", paste0(dt2$class, ":Design"))
        dt2[, index := seq.int(.N), by = "id"]
        i1 <- collapse::whichv(dt2$index, 1L)
        if (length(i1)) {
            set(dt2, i1, "value", paste(dt2$value[i1], "Design Object"))
        }
        dt2[, by = "id", id := NUM_ADDED - .GRP]
        NUM_ADDED <<- min(dt2$id)

        dt <- rbindlist(list(dt1, dt2))
    }

    # 8: ZoneHVAC:LowTemperatureRadiant:VariableFlow {{{
    dt8 <- trans_action(idf, "ZoneHVAC:LowTemperatureRadiant:VariableFlow")
    dt8 <- split_radiant(
        dt8,
        c(1L, 1L, 2:4, 8, 13L, 16:18, 22L, 25:27, 32:33),
        c(1L, 5:7, 9:12, 14:15, 19:24, 28:31, 34L)
    )
    # }}}
    # 9: ZoneHVAC:LowTemperatureRadiant:ConstantFlow {{{
    dt9 <- trans_action(idf, "ZoneHVAC:LowTemperatureRadiant:ConstantFlow")
    dt9 <- split_radiant(
        dt9,
        c(1L, 1L, 2:4, 8, 12:15, 18:29, 32:33),
        c(1L, 5:7, 9:11, 16:17, 30:31)
    )
    # }}}
    # 10: ZoneHVAC:Baseboard:RadiantConvective:Water {{{
    dt10 <- trans_action(idf, "ZoneHVAC:Baseboard:RadiantConvective:Water")
    dt10 <- split_radiant(
        dt10,
        c(1L, 1L, 2:6, 8, 11),
        c(1L, 7L, 9:10, 12:14),
        15L
    )
    # }}}
    # 11: ZoneHVAC:Baseboard:RadiantConvective:Steam {{{
    dt11 <- trans_action(idf, "ZoneHVAC:Baseboard:RadiantConvective:Steam")
    dt11 <- split_radiant(
        dt11,
        c(1L, 1L, 2:4, 6L, 9:10),
        c(1L, 5L, 7:8, 11:13),
        14L
    )
    # }}}

    trans_commit_hop(
        idf,
        "9.5",
        target_cls,
        rbindlist(mget(paste0("dt", 1:11))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_950_960 {{{
trans_funs$f950t960 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "9.5")

    target_cls <- c(
        "AirflowNetwork:MultiZone:ReferenceCrackConditions", # 1
        "AirLoopHVAC:OutdoorAirSystem", # 2
        "BuildingSurface:Detailed", # 3
        "Ceiling:Adiabatic", # 4
        "Ceiling:Interzone", # 5
        "Controller:MechanicalVentilation", # 6
        "Floor:Detailed", # 7
        "Floor:GroundContact", # 8
        "Floor:Adiabatic", # 9
        "Floor:Interzone", # 10
        "GroundHeatExchanger:System", # 11
        "InternalMass", # 12
        "RoofCeiling:Detailed", # 13
        "Sizing:System", # 14
        "Roof", # 15
        "PerformancePrecisionTradeoffs", # 16
        "Wall:Detailed", # 17
        "Wall:Exterior", # 18
        "Wall:Adiabatic", # 19
        "Wall:Underground", # 20
        "Wall:Interzone" # 21
    )

    # 1: AirflowNetwork:MultiZone:ReferenceCrackConditions {{{
    dt1 <- trans_action(
        idf,
        "AirflowNetwork:MultiZone:ReferenceCrackConditions",
        reset = list(2, NA_character_, "20.0")
    )
    # }}}
    # 2: AirLoopHVAC:OutdoorAirSystem {{{
    dt2 <- trans_action(idf, "AirLoopHVAC:OutdoorAirSystem", delete = list(4L))
    # }}}
    # 3:BuildingSurface:Detailed {{{
    dt3 <- trans_action(idf, "BuildingSurface:Detailed", insert = list(5L))
    # }}}
    # 4: Construction:InternalSource {{{
    dt4 <- trans_action(idf, "Ceiling:Adiabatic", insert = list(4L))
    # }}}
    # 5: Ceiling:Interzone {{{
    dt5 <- trans_action(idf, "Ceiling:Interzone", insert = list(4L))
    # }}}
    # 6: Controller:MechanicalVentilation {{{
    dt6 <- trans_action(
        idf,
        "Controller:MechanicalVentilation",
        reset = list(
            4L,
            "VentilationRateProcedure",
            "Standard62.1VentilationRateProcedure"
        )
    )
    # }}}
    # 7: Floor:Detailed {{{
    dt7 <- trans_action(idf, "Floor:Detailed", insert = list(4L))
    # }}}
    # 8: Floor:GroundContact {{{
    dt8 <- trans_action(idf, "Floor:GroundContact", insert = list(4L))
    # }}}
    # 9: Floor:Adiabatic {{{
    dt9 <- trans_action(idf, "Floor:Adiabatic", insert = list(4L))
    # }}}
    # 10: Floor:Interzone {{{
    dt10 <- trans_action(idf, "Floor:Interzone", insert = list(4L))
    # }}}
    # 11: GroundHeatExchanger:System {{{
    dt11 <- trans_action(idf, "GroundHeatExchanger:System", insert = list(10L))
    if (nrow(dt11)) {
        id_target <- dt11[index == 9L & is.na(value), id]
        if (length(id_target)) {
            i_hit <- intersect(
                dt11$id %iin% id_target,
                collapse::whichv(dt11$index, 10L)
            )
            if (length(i_hit)) set(dt11, i_hit, "value", "UHFCalc")
        }
    }
    # }}}
    # 12: InternalMass {{{
    dt12 <- trans_action(idf, "InternalMass", insert = list(4L))
    # }}}
    # 13: RoofCeiling:Detailed {{{
    dt13 <- trans_action(idf, "RoofCeiling:Detailed", insert = list(4L))
    # }}}
    # 14: Sizing:System {{{
    dt14 <- trans_action(
        idf,
        "Sizing:System",
        reset = list(
            27L,
            "VentilationRateProcedure",
            "Standard62.1VentilationRateProcedure"
        )
    )
    # }}}
    # 15: Roof {{{
    dt15 <- trans_action(idf, "Roof", insert = list(4L))
    # }}}
    # 16: PerformancePrecisionTradeoffs {{{
    dt16 <- trans_action(
        idf,
        "PerformancePrecisionTradeoffs",
        reset = list(3L, "Mode07", "Mode08"),
        reset = list(3L, "Mode06", "Mode07")
    )
    # }}}
    # 17: Wall:Detailed {{{
    dt17 <- trans_action(idf, "Wall:Detailed", insert = list(4L))
    # }}}
    # 18: Wall:Exterior {{{
    dt18 <- trans_action(idf, "Wall:Exterior", insert = list(4L))
    # }}}
    # 19: Wall:Adiabatic {{{
    dt19 <- trans_action(idf, "Wall:Adiabatic", insert = list(4L))
    # }}}
    # 20: Wall:Underground {{{
    dt20 <- trans_action(idf, "Wall:Underground", insert = list(4L))
    # }}}
    # 21: Wall:Interzone {{{
    dt21 <- trans_action(idf, "Wall:Interzone", insert = list(4L))
    # }}}

    trans_commit_hop(
        idf,
        "9.6",
        target_cls,
        rbindlist(mget(paste0("dt", 1:21))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_960_2210 {{{
trans_funs$f960t2210 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "9.6")

    target_cls <- c(
        "PythonPlugin:SearchPaths" # 1
    )

    # 1: PythonPlugin:SearchPaths {{{
    dt1 <- trans_action(
        idf,
        "PythonPlugin:SearchPaths",
        insert = list(4, "Yes")
    )
    # }}}

    trans_commit_hop(
        idf,
        "22.1",
        target_cls,
        dt1,
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_2210_2220 {{{
trans_funs$f2210t2220 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "22.1")

    target_cls <- c(
        "Coil:Cooling:DX:CurveFit:Speed", # 1
        "Coil:Cooling:DX:SingleSpeed", # 2
        "Coil:Cooling:DX:MultiSpeed", # 3
        "Coil:Heating:DX:SingleSpeed", # 4
        "Coil:Heating:DX:MultiSpeed", # 5
        "FuelFactors", # 6
        "Space", # 7
        "Coil:Cooling:WaterToAirHeatPump:EquationFit", # 8
        "Coil:Heating:WaterToAirHeatPump:EquationFit" # 9
    )

    # 1: Coil:Cooling:DX:CurveFit:Speed {{{
    dt1 <- trans_action(
        idf,
        "Coil:Cooling:DX:CurveFit:Speed",
        insert = list(9L)
    )
    # }}}
    # 2: Coil:Cooling:DX:SingleSpeed {{{
    dt2 <- trans_action(idf, "Coil:Cooling:DX:SingleSpeed", insert = list(8L))
    # }}}
    # 3: Coil:Cooling:DX:MultiSpeed {{{
    dt3 <- trans_action(
        idf,
        "Coil:Cooling:DX:MultiSpeed",
        insert = list(24L),
        insert = list(44L),
        insert = list(64L),
        insert = list(84L)
    )
    # }}}
    # 4: Coil:Heating:DX:SingleSpeed {{{
    dt4 <- trans_action(idf, "Coil:Heating:DX:SingleSpeed", insert = list(6L))
    # }}}
    # 5: Coil:Heating:DX:MultiSpeed {{{
    dt5 <- trans_action(
        idf,
        "Coil:Heating:DX:MultiSpeed",
        insert = list(23L),
        insert = list(35L),
        insert = list(47L),
        insert = list(59L)
    )
    # }}}
    # 6: FuelFactors {{{
    dt6 <- trans_action(idf, "FuelFactors", delete = list(2:3))
    if (nrow(dt6)) {
        dt6[, index := seq_len(.N), by = "id"]
    }
    # }}}
    # 7: Space {{{
    dt7 <- trans_action(
        idf,
        "Space",
        insert = list(3, "autocalculate"),
        insert = list(4, "autocalculate")
    )
    # }}}

    warn_temp <- function(class, dt) {
        warn(
            paste0(
                "When transitioning to EnergyPlus v22.2.0, rated temperature ",
                "from ISO 13256-1:1988 for water loop application are used ",
                "for objects below in class '",
                class,
                "'. ",
                "Make sure that they align with your application.\n",
                get_object_info(dt, c("name", "id"), collapse = "\n")
            ),
            "trans_2210_2220"
        )
    }

    # 8: Coil:Cooling:WaterToAirHeatPump:EquationFit {{{
    dt8 <- trans_action(
        idf,
        "Coil:Cooling:WaterToAirHeatPump:EquationFit",
        insert = list(11, "30.0"),
        insert = list(12, "27.0"),
        insert = list(13, "19.0")
    )
    if (nrow(dt8)) {
        dt <- unique(dt8[, .SD, .SDcols = c("id", "name", "class")])
        setnames(
            dt,
            c("id", "name", "class"),
            c("object_id", "object_name", "class_name")
        )
        warn_temp("Coil:Cooling:WaterToAirHeatPump:EquationFit", dt)
    }
    # }}}
    # 9: Coil:Heating:WaterToAirHeatPump:EquationFit {{{
    dt9 <- trans_action(
        idf,
        "Coil:Heating:WaterToAirHeatPump:EquationFit",
        insert = list(10, "20.0"),
        insert = list(11, "20.0"),
        insert = list(12, "1.0")
    )
    if (nrow(dt9)) {
        dt <- unique(dt9[, .SD, .SDcols = c("id", "name", "class")])
        setnames(
            dt,
            c("id", "name", "class"),
            c("object_id", "object_name", "class_name")
        )
        warn_temp("Coil:Heating:WaterToAirHeatPump:EquationFit", dt)
    }
    # }}}
    trans_commit_hop(
        idf,
        "22.2",
        target_cls,
        rbindlist(mget(paste0("dt", 1:9))),
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_2220_2310 {{{
trans_funs$f2220t2310 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "22.2")

    trans_commit_hop(idf, "23.1", in_place = in_place, defer_ref = defer_ref)
}
# }}}
# trans_2310_2320 {{{
trans_funs$f2310t2320 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "23.1")

    target_cls <- c(
        "Coil:Cooling:DX:TwoSpeed", # 1
        "Coil:Cooling:DX:CurveFit:Performance", # 2
        "Coil:Cooling:DX:SingleSpeed", # 3
        "Coil:Cooling:DX:MultiSpeed", # 4
        "Coil:Cooling:DX:VariableSpeed", # 5
        "Coil:Cooling:DX:TwoStageWithHumidityControlMode", # 6
        "Coil:Heating:DX:SingleSpeed", # 7
        "Coil:Heating:DX:MultiSpeed", # 8
        "Coil:Heating:DX:VariableSpeed", # 9
        "Coil:WaterHeating:AirToWaterHeatPump:Pumped", # 10
        "Coil:WaterHeating:AirToWaterHeatPump:Wrapped", # 11
        "Coil:WaterHeating:AirToWaterHeatPump:VariableSpeed", # 12
        "DistrictHeating", # 13
        "Branch", # 14
        "PlantEquipmentList", # 15
        "PlantEquipmentOperation:ComponentSetpoint", # 16
        "EnergyManagementSystem:MeteredOutputVariable", # 17
        "Exterior:FuelEquipment", # 18
        "OtherEquipment", # 19
        "PythonPlugin:OutputVariable", # 20
        "WaterHeater:Mixed", # 21
        "WaterHeater:Stratified", # 22
        "ZoneHVAC:HybridUnitaryHVAC", # 23
        "Meter:Custom", # 24
        "Meter:CustomDecrement", # 25
        "LifeCycleCost:UsePriceEscalation", # 26
        "LifeCycleCost:UseAdjustment", # 27
        "HVACTemplate:Zone:WaterToAirHeatPump", # 28
        "AirLoopHVAC:UnitarySystem", # 29
        "AirLoopHVAC:UnitaryHeatPump:WaterToAir", # 30
        "ZoneHVAC:WaterToAirHeatPump", # 31
        "Coil:Cooling:WaterToAirHeatPump:ParameterEstimation", # 32
        "Coil:Heating:WaterToAirHeatPump:ParameterEstimation", # 33
        "Coil:Cooling:WaterToAirHeatPump:EquationFit", # 34
        "Coil:Heating:WaterToAirHeatPump:EquationFit", # 35
        "Coil:Cooling:WaterToAirHeatPump:VariableSpeedEquationFit" # 36
    )

    value_at <- function(dt, field_index) {
        i <- collapse::whichv(dt$index, as.integer(field_index))
        if (!length(i)) NA_character_ else dt$value[[i[[1L]]]]
    }

    value_lower <- function(value) {
        stri_trans_tolower(stri_trim_both(value))
    }

    replace_value <- function(dt, field_index, old, new) {
        if (!nrow(dt)) {
            return(dt)
        }
        field_index <- as.integer(field_index[field_index <= max(dt$index)])
        if (!length(field_index)) {
            return(dt)
        }

        i_idx <- dt$index %iin% field_index
        if (!length(i_idx)) {
            return(dt)
        }
        i_hit <- i_idx[value_lower(dt$value[i_idx]) %iin% value_lower(old)]
        if (length(i_hit)) {
            set(dt, i_hit, "value", new)
        }
        dt
    }

    replace_resource <- function(dt, field_index, district = TRUE) {
        if (district) {
            dt <- replace_value(
                dt,
                field_index,
                "DistrictHeating",
                "DistrictHeatingWater"
            )
        }
        replace_value(dt, field_index, "Steam", "DistrictHeatingSteam")
    }

    replace_component <- function(dt, field_index) {
        replace_value(
            dt,
            field_index,
            "DistrictHeating",
            "DistrictHeating:Water"
        )
    }

    field_seq <- function(dt, start, step) {
        if (!nrow(dt) || start > max(dt$index)) {
            return(integer())
        }
        seq.int(start, max(dt$index), by = step)
    }

    remap_object <- function(
        obj,
        old_index,
        new_index,
        blank_index = integer(),
        blank_value = rep(NA_character_, length(blank_index)),
        max_index = NULL
    ) {
        rows <- list()

        old_index <- as.integer(old_index)
        new_index <- as.integer(new_index)
        use <- old_index <= max(obj$index)
        if (length(old_index) && any(use)) {
            old_index_use <- old_index[use]
            new_index_use <- new_index[use]
            i_src <- obj$index %iin% old_index_use
            if (length(i_src)) {
                src <- collapse::ss(obj, i_src, check = FALSE)
                set(
                    src,
                    NULL,
                    "index",
                    new_index_use[collapse::fmatch(src$index, old_index_use)]
                )
                rows[[length(rows) + 1L]] <- src
            }
        }

        if (length(blank_index)) {
            blank <- obj[rep(1L, length(blank_index))]
            set(blank, NULL, "index", as.integer(blank_index))
            set(blank, NULL, "field", NA_character_)
            set(
                blank,
                NULL,
                "value",
                rep(blank_value, length.out = length(blank_index))
            )
            rows[[length(rows) + 1L]] <- blank
        }

        if (!length(rows)) {
            return(obj)
        }

        out <- rbindlist(rows, use.names = TRUE)
        if (!is.null(max_index)) {
            out <- out[index <= max_index]
        }
        setorderv(out, c("id", "index"))
        out <- out[!duplicated(out, by = c("id", "index"), fromLast = TRUE)]
        out
    }

    remap_dt <- function(
        dt,
        old_index,
        new_index,
        blank_index = integer(),
        blank_value = rep(NA_character_, length(blank_index)),
        max_index = NULL
    ) {
        if (!nrow(dt)) {
            return(dt)
        }
        rbindlist(
            lapply(split_trans_by_id(dt), function(obj) {
                remap_object(
                    obj,
                    old_index,
                    new_index,
                    blank_index,
                    blank_value,
                    max_index
                )
            }),
            use.names = TRUE
        )
    }

    parent_delete_shift_dt <- function(
        dt,
        keep_to,
        delete,
        reduce_if_gt = NULL
    ) {
        if (!nrow(dt)) {
            return(dt)
        }

        rbindlist(
            lapply(split_trans_by_id(dt), function(obj) {
                cur_args <- max(obj$index)

                if (is.null(reduce_if_gt) || cur_args > reduce_if_gt) {
                    new_args <- cur_args - length(delete)
                } else {
                    new_args <- cur_args
                }
                if (new_args < 1L) {
                    return(obj[0L])
                }

                old_index <- c(
                    seq_len(min(keep_to, cur_args)),
                    if (cur_args > max(delete)) {
                        seq.int(max(delete) + 1L, cur_args)
                    } else {
                        integer()
                    }
                )
                new_index <- c(
                    seq_len(min(keep_to, cur_args)),
                    if (cur_args > max(delete)) {
                        seq.int(min(delete), cur_args - length(delete))
                    } else {
                        integer()
                    }
                )

                blank_index <- setdiff(seq_len(new_args), new_index)
                out <- remap_object(
                    obj,
                    old_index,
                    new_index,
                    blank_index = blank_index,
                    blank_value = "",
                    max_index = new_args
                )
                out[index <= new_args & is.na(value), value := ""]
                out
            }),
            use.names = TRUE
        )
    }

    make_latent_info <- function() {
        info <- list()

        add_info <- function(
            dt,
            parent_type,
            h_type,
            h_name,
            c_type,
            c_name,
            max_cycling,
            heat_pump_time,
            fraction,
            delay,
            create_h,
            create_c
        ) {
            if (!nrow(dt)) {
                return(NULL)
            }
            lapply(split_trans_by_id(dt), function(obj) {
                obj_id <- obj$id[[1L]]
                heating_type <- value_at(obj, h_type)
                cooling_type <- value_at(obj, c_type)
                data.table(
                    parent_id = obj_id,
                    parent_type = parent_type,
                    parent_name = value_at(obj, 1L),
                    parent_name_lower = value_lower(value_at(obj, 1L)),
                    curve_name = paste0(
                        value_at(obj, 1L),
                        "-AutogeneratedPLFCurve"
                    ),
                    heating_type_lower = value_lower(heating_type),
                    heating_name_lower = value_lower(value_at(obj, h_name)),
                    cooling_type_lower = value_lower(cooling_type),
                    cooling_name_lower = value_lower(value_at(obj, c_name)),
                    max_cycling = value_at(obj, max_cycling),
                    heat_pump_time = value_at(obj, heat_pump_time),
                    fraction = value_at(obj, fraction),
                    delay = value_at(obj, delay),
                    create_curve = heating_type %chin%
                        create_h ||
                        cooling_type %chin% create_c ||
                        value_lower(heating_type) %chin%
                            value_lower(create_h) ||
                        value_lower(cooling_type) %chin% value_lower(create_c)
                )
            })
        }

        info <- c(
            info,
            add_info(
                trans_action(
                    idf,
                    "AirLoopHVAC:UnitarySystem",
                    min_fields = 45L
                ),
                "AirLoopHVAC:UnitarySystem",
                12L,
                13L,
                15L,
                16L,
                42L,
                43L,
                44L,
                45L,
                c(
                    "Coil:Heating:WaterToAirHeatPump:ParameterEstimation",
                    "Coil:Heating:WaterToAirHeatPump:EquationFit"
                ),
                c(
                    "Coil:Cooling:WaterToAirHeatPump:ParameterEstimation",
                    "Coil:Cooling:WaterToAirHeatPump:EquationFit"
                )
            )
        )

        info <- c(
            info,
            add_info(
                trans_action(
                    idf,
                    "AirLoopHVAC:UnitaryHeatPump:WaterToAir",
                    min_fields = 18L
                ),
                "AirLoopHVAC:UnitaryHeatPump:WaterToAir",
                9L,
                10L,
                12L,
                13L,
                15L,
                16L,
                17L,
                18L,
                c(
                    "Coil:Heating:WaterToAirHeatPump:ParameterEstimation",
                    "Coil:Heating:WaterToAirHeatPump:EquationFit"
                ),
                c(
                    "Coil:Cooling:WaterToAirHeatPump:ParameterEstimation",
                    "Coil:Cooling:WaterToAirHeatPump:EquationFit"
                )
            )
        )

        info <- c(
            info,
            add_info(
                trans_action(
                    idf,
                    "ZoneHVAC:WaterToAirHeatPump",
                    min_fields = 22L
                ),
                "ZoneHVAC:WaterToAirHeatPump",
                15L,
                16L,
                17L,
                18L,
                19L,
                20L,
                21L,
                22L,
                "Coil:Heating:WaterToAirHeatPump:EquationFit",
                "Coil:Cooling:WaterToAirHeatPump:EquationFit"
            )
        )

        if (!length(info)) {
            return(data.table())
        }
        rbindlist(info, use.names = TRUE)
    }

    trim_sig_digits <- function(value, digits = 5L) {
        value <- as.numeric(value)
        if (is.na(value)) {
            return(NA_character_)
        }

        scale <- 10^digits
        truncated <- sign(value) * floor(abs(value) * scale) / scale
        sprintf(paste0("%.", digits, "f"), truncated)
    }

    make_latent_curves <- function(latent) {
        if (!nrow(latent)) {
            return(data.table())
        }
        latent <- latent[create_curve %in% TRUE]
        if (!nrow(latent)) {
            return(data.table())
        }

        rbindlist(
            lapply(seq_len(nrow(latent)), function(i) {
                tau <- suppressWarnings(as.numeric(latent$heat_pump_time[[i]]))
                nmax <- suppressWarnings(as.numeric(latent$max_cycling[[i]]))
                if (is.na(tau)) {
                    tau <- 60
                }
                if (is.na(nmax)) {
                    nmax <- 2.5
                }

                latent_a <- 4 * tau * (nmax / 3600.0)
                latent_cd <- latent_a * (1 - exp(-1 / latent_a))

                data.table(
                    id = -latent$parent_id[[i]],
                    name = latent$curve_name[[i]],
                    class = "Curve:Linear",
                    index = 1:9,
                    field = NA_character_,
                    value = c(
                        latent$curve_name[[i]],
                        trim_sig_digits(1 - latent_cd),
                        trim_sig_digits(latent_cd),
                        "0.0",
                        "1.0",
                        "0.0",
                        "1.0",
                        "Dimensionless",
                        "Dimensionless"
                    )
                )
            }),
            use.names = TRUE
        )
    }

    find_latent <- function(
        latent,
        coil_type,
        coil_name,
        side = c("cooling", "heating")
    ) {
        side <- match.arg(side)
        if (!nrow(latent)) {
            return(latent[0L])
        }
        type_col <- paste0(side, "_type_lower")
        name_col <- paste0(side, "_name_lower")
        latent[
            get(type_col) == value_lower(coil_type) &
                get(name_col) == value_lower(coil_name)
        ][1L]
    }

    dx_cooling_variable_speed <- function(dt, latent) {
        if (!nrow(dt)) {
            return(dt)
        }

        old_index <- c(1:9, 10:14, 15:25)
        new_index <- c(1:9, 13:17, 19:29)
        for (i in 0:9) {
            old_index <- c(old_index, seq.int(26L + i * 10L, 35L + i * 10L))
            new_index <- c(new_index, seq.int(32L + i * 12L, 41L + i * 12L))
        }

        rbindlist(
            lapply(split_trans_by_id(dt), function(obj) {
                cur_args <- max(obj$index)
                new_args <- 4L +
                    sum(cur_args >= seq.int(25L, 115L, by = 10L)) * 2L
                max_index <- cur_args + new_args
                blank_index <- c(10:12, 18L)
                for (i in which(cur_args >= seq.int(25L, 115L, by = 10L))) {
                    blank_index <- c(
                        blank_index,
                        30L + (i - 1L) * 12L,
                        31L + (i - 1L) * 12L
                    )
                }
                blank_index <- blank_index[blank_index <= max_index]
                blank_value <- rep(NA_character_, length(blank_index))

                latent_match <- find_latent(
                    latent,
                    "Coil:Cooling:DX:VariableSpeed",
                    value_at(obj, 1L),
                    "cooling"
                )
                if (nrow(latent_match)) {
                    j <- match(c(10L, 11L, 12L), blank_index)
                    if (!is.na(j[[1L]])) {
                        blank_value[[j[[1L]]]] <- latent_match$max_cycling
                    }
                    if (!is.na(j[[2L]])) {
                        blank_value[[j[[2L]]]] <- latent_match$heat_pump_time
                    }
                    if (!is.na(j[[3L]])) {
                        blank_value[[j[[3L]]]] <- latent_match$delay
                    }
                }

                remap_object(
                    obj,
                    old_index,
                    new_index,
                    blank_index,
                    blank_value,
                    max_index
                )
            }),
            use.names = TRUE
        )
    }

    dx_heating_variable_speed <- function(dt) {
        if (!nrow(dt)) {
            return(dt)
        }

        old_index <- c(1:13, 14:21)
        new_index <- c(1:13, 15:22)
        for (i in 0:9) {
            old_index <- c(old_index, seq.int(22L + i * 7L, 28L + i * 7L))
            new_index <- c(new_index, seq.int(25L + i * 9L, 31L + i * 9L))
        }

        rbindlist(
            lapply(split_trans_by_id(dt), function(obj) {
                cur_args <- max(obj$index)
                new_args <- 1L +
                    sum(cur_args >= seq.int(21L, 84L, by = 7L)) * 2L
                max_index <- cur_args + new_args
                blank_index <- 14L
                for (i in which(cur_args >= seq.int(21L, 84L, by = 7L))) {
                    blank_index <- c(
                        blank_index,
                        23L + (i - 1L) * 9L,
                        24L + (i - 1L) * 9L
                    )
                }
                blank_index <- blank_index[blank_index <= max_index]

                remap_object(
                    obj,
                    old_index,
                    new_index,
                    blank_index,
                    max_index = max_index
                )
            }),
            use.names = TRUE
        )
    }

    latent_child <- function(
        dt,
        latent,
        coil_type,
        side,
        old_index,
        new_index,
        blank_index,
        value_index,
        max_index_fun
    ) {
        if (!nrow(dt)) {
            return(dt)
        }

        rbindlist(
            lapply(split_trans_by_id(dt), function(obj) {
                latent_match <- find_latent(
                    latent,
                    coil_type,
                    value_at(obj, 1L),
                    side
                )
                if (!nrow(latent_match)) {
                    return(obj)
                }

                cur_args <- max(obj$index)
                max_index <- max_index_fun(cur_args)
                mapped_index <- new_index[old_index <= cur_args]
                blank_index_obj <- setdiff(
                    blank_index[blank_index <= max_index],
                    mapped_index
                )
                blank_value <- rep(NA_character_, length(blank_index_obj))

                for (i in seq_along(value_index)) {
                    value_name <- names(value_index)[[i]]
                    j <- match(unname(value_index[[i]]), blank_index_obj)
                    if (!is.na(j)) {
                        blank_value[[j]] <- latent_match[[value_name]]
                    }
                }

                remap_object(
                    obj,
                    old_index,
                    new_index,
                    blank_index_obj,
                    blank_value,
                    max_index
                )
            }),
            use.names = TRUE
        )
    }

    latent <- make_latent_info()
    dt_curve <- make_latent_curves(latent)

    # 1-12: DX and water-heating coil crankcase heater / rating metric fields {{{
    dt1 <- trans_action(
        idf,
        "Coil:Cooling:DX:TwoSpeed",
        insert = list(7:8),
        insert = list(21:22)
    )
    dt2 <- trans_action(
        idf,
        "Coil:Cooling:DX:CurveFit:Performance",
        insert = list(3L)
    )
    dt3 <- trans_action(idf, "Coil:Cooling:DX:SingleSpeed", insert = list(27L))
    dt4 <- trans_action(idf, "Coil:Cooling:DX:MultiSpeed", insert = list(13L))
    dt5 <- dx_cooling_variable_speed(
        trans_action(idf, "Coil:Cooling:DX:VariableSpeed"),
        latent
    )
    dt6 <- trans_action(
        idf,
        "Coil:Cooling:DX:TwoStageWithHumidityControlMode",
        insert = list(6L)
    )
    dt7 <- trans_action(idf, "Coil:Heating:DX:SingleSpeed", insert = list(20L))
    dt8 <- trans_action(idf, "Coil:Heating:DX:MultiSpeed", insert = list(8L))
    dt9 <- dx_heating_variable_speed(trans_action(
        idf,
        "Coil:Heating:DX:VariableSpeed"
    ))
    dt10 <- trans_action(
        idf,
        "Coil:WaterHeating:AirToWaterHeatPump:Pumped",
        insert = list(20L)
    )
    dt11 <- trans_action(
        idf,
        "Coil:WaterHeating:AirToWaterHeatPump:Wrapped",
        insert = list(13L)
    )
    dt12 <- trans_action(
        idf,
        "Coil:WaterHeating:AirToWaterHeatPump:VariableSpeed",
        insert = list(19L)
    )
    # }}}

    # 13-16: DistrictHeating object and component type references {{{
    dt13 <- trans_action(idf, c("DistrictHeating:Water" = "DistrictHeating"))
    dt14 <- replace_component(
        trans_action(idf, "Branch"),
        field_seq(trans_action(idf, "Branch"), 3L, 4L)
    )
    dt15 <- replace_component(
        trans_action(idf, "PlantEquipmentList"),
        field_seq(trans_action(idf, "PlantEquipmentList"), 2L, 2L)
    )
    dt16 <- replace_component(
        trans_action(idf, "PlantEquipmentOperation:ComponentSetpoint"),
        field_seq(
            trans_action(idf, "PlantEquipmentOperation:ComponentSetpoint"),
            2L,
            6L
        )
    )
    # }}}

    # 17-27: resource type enum replacements {{{
    dt17 <- replace_resource(
        trans_action(idf, "EnergyManagementSystem:MeteredOutputVariable"),
        5L
    )
    dt18 <- replace_resource(trans_action(idf, "Exterior:FuelEquipment"), 2L)
    dt19 <- replace_resource(trans_action(idf, "OtherEquipment"), 2L)
    dt20 <- replace_resource(
        trans_action(idf, "PythonPlugin:OutputVariable"),
        6L
    )
    dt21 <- replace_resource(
        trans_action(idf, "WaterHeater:Mixed"),
        c(11L, 15L, 18L)
    )
    dt22 <- replace_resource(
        trans_action(idf, "WaterHeater:Stratified"),
        c(17L, 24L)
    )
    dt23 <- replace_resource(
        trans_action(idf, "ZoneHVAC:HybridUnitaryHVAC"),
        c(20L, 21L, 22L)
    )
    dt24 <- replace_resource(trans_action(idf, "Meter:Custom"), 2L)
    dt25 <- replace_resource(trans_action(idf, "Meter:CustomDecrement"), 2L)
    dt26 <- replace_resource(
        trans_action(idf, "LifeCycleCost:UsePriceEscalation"),
        2L,
        district = FALSE
    )
    dt27 <- replace_resource(
        trans_action(idf, "LifeCycleCost:UseAdjustment"),
        2L,
        district = FALSE
    )
    # }}}

    # 28-31: parent object latent field removal and PLF curve generation {{{
    dt28 <- trans_action(
        idf,
        "HVACTemplate:Zone:WaterToAirHeatPump",
        delete = list(29L)
    )
    dt29 <- parent_delete_shift_dt(
        trans_action(idf, "AirLoopHVAC:UnitarySystem"),
        41L,
        42:45,
        reduce_if_gt = 42L
    )
    dt30 <- parent_delete_shift_dt(
        trans_action(
            idf,
            "AirLoopHVAC:UnitaryHeatPump:WaterToAir",
            min_fields = 18L
        ),
        14L,
        15:18
    )
    dt31 <- parent_delete_shift_dt(
        trans_action(idf, "ZoneHVAC:WaterToAirHeatPump", min_fields = 22L),
        18L,
        19:22
    )
    # }}}

    # 32-36: child coils receive latent degradation fields from parent objects {{{
    dt32 <- latent_child(
        trans_action(
            idf,
            "Coil:Cooling:WaterToAirHeatPump:ParameterEstimation"
        ),
        latent,
        "Coil:Cooling:WaterToAirHeatPump:ParameterEstimation",
        "cooling",
        1:27,
        1:27,
        1:31,
        c(
            curve_name = 28L,
            max_cycling = 29L,
            heat_pump_time = 30L,
            delay = 31L
        ),
        function(cur_args) 31L
    )
    dt33 <- latent_child(
        trans_action(
            idf,
            "Coil:Heating:WaterToAirHeatPump:ParameterEstimation"
        ),
        latent,
        "Coil:Heating:WaterToAirHeatPump:ParameterEstimation",
        "heating",
        1:24,
        1:24,
        1:25,
        c(curve_name = 25L),
        function(cur_args) 25L
    )
    dt34 <- latent_child(
        trans_action(idf, "Coil:Cooling:WaterToAirHeatPump:EquationFit"),
        latent,
        "Coil:Cooling:WaterToAirHeatPump:EquationFit",
        "cooling",
        c(1:16, 17:18),
        c(1:16, 18:19),
        1:22,
        c(
            curve_name = 17L,
            max_cycling = 20L,
            heat_pump_time = 21L,
            delay = 22L
        ),
        function(cur_args) 22L
    )
    dt35 <- latent_child(
        trans_action(idf, "Coil:Heating:WaterToAirHeatPump:EquationFit"),
        latent,
        "Coil:Heating:WaterToAirHeatPump:EquationFit",
        "heating",
        1:14,
        1:14,
        1:15,
        c(curve_name = 15L),
        function(cur_args) 15L
    )
    dt36 <- latent_child(
        trans_action(
            idf,
            "Coil:Cooling:WaterToAirHeatPump:VariableSpeedEquationFit"
        ),
        latent,
        "Coil:Cooling:WaterToAirHeatPump:VariableSpeedEquationFit",
        "cooling",
        c(1:12, 13:144),
        c(1:12, 16:147),
        13:15,
        c(max_cycling = 13L, heat_pump_time = 14L, delay = 15L),
        function(cur_args) cur_args + 3L
    )
    # }}}

    dt <- rbindlist(
        c(mget(paste0("dt", 1:36)), list(dt_curve)),
        use.names = TRUE
    )

    trans_commit_hop(
        idf,
        "23.2",
        target_cls,
        dt,
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# f2320t2410 {{{
trans_funs$f2320t2410 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "23.2")

    target_cls <- c(
        "AirLoopHVAC:UnitarySystem",
        "ComfortViewFactorAngles",
        "HeatExchanger:AirToAir:SensibleAndLatent",
        "People",
        "ZoneHVAC:PackagedTerminalAirConditioner",
        "ZoneHVAC:PackagedTerminalHeatPump",
        "ZoneHVAC:WaterToAirHeatPump"
    )

    value_at <- function(dt, field_index) {
        i <- collapse::whichv(dt$index, as.integer(field_index))
        if (!length(i)) NA_character_ else dt$value[[i[[1L]]]]
    }

    value_lower <- function(value) {
        stri_trans_tolower(stri_trim_both(as.character(value)))
    }

    same_string <- function(value, target) {
        value <- value_lower(value)
        target <- value_lower(target)
        !is.na(value) && value == target
    }

    replace_value <- function(dt, field_index, old, new) {
        if (!nrow(dt)) {
            return(dt)
        }
        field_index <- as.integer(field_index[field_index <= max(dt$index)])
        if (!length(field_index)) {
            return(dt)
        }

        i_idx <- dt$index %iin% field_index
        if (!length(i_idx)) {
            return(dt)
        }
        i_hit <- i_idx[value_lower(dt$value[i_idx]) %iin% value_lower(old)]
        if (length(i_hit)) {
            set(dt, i_hit, "value", new)
        }
        dt
    }

    remap_object <- function(
        obj,
        old_index,
        new_index,
        blank_index = integer(),
        blank_value = rep(NA_character_, length(blank_index)),
        max_index = NULL
    ) {
        rows <- list()

        old_index <- as.integer(old_index)
        new_index <- as.integer(new_index)
        use <- old_index <= max(obj$index)
        if (length(old_index) && any(use)) {
            old_index_use <- old_index[use]
            new_index_use <- new_index[use]
            i_src <- obj$index %iin% old_index_use
            if (length(i_src)) {
                src <- collapse::ss(obj, i_src, check = FALSE)
                set(
                    src,
                    NULL,
                    "index",
                    new_index_use[collapse::fmatch(src$index, old_index_use)]
                )
                rows[[length(rows) + 1L]] <- src
            }
        }

        if (length(blank_index)) {
            blank <- obj[rep(1L, length(blank_index))]
            set(blank, NULL, "index", as.integer(blank_index))
            set(blank, NULL, "field", NA_character_)
            set(
                blank,
                NULL,
                "value",
                rep(blank_value, length.out = length(blank_index))
            )
            rows[[length(rows) + 1L]] <- blank
        }

        if (!length(rows)) {
            return(obj)
        }

        out <- rbindlist(rows, use.names = TRUE)
        if (!is.null(max_index)) {
            out <- out[index <= max_index]
        }
        setorderv(out, c("id", "index"))
        out <- out[!duplicated(out, by = c("id", "index"), fromLast = TRUE)]
        out
    }

    insert_field_dt <- function(
        dt,
        insert_at,
        value,
        do_insert = function(obj, cur_args) TRUE
    ) {
        if (!nrow(dt)) {
            return(dt)
        }

        rbindlist(
            lapply(split_trans_by_id(dt), function(obj) {
                cur_args <- max(obj$index)
                if (!do_insert(obj, cur_args)) {
                    return(obj)
                }

                old_index <- seq_len(cur_args)
                new_index <- old_index + as.integer(old_index >= insert_at)
                remap_object(
                    obj,
                    old_index,
                    new_index,
                    blank_index = insert_at,
                    blank_value = value(obj),
                    max_index = cur_args + 1L
                )
            }),
            use.names = TRUE
        )
    }

    delete_field_dt <- function(dt, delete_at) {
        if (!nrow(dt)) {
            return(dt)
        }

        rbindlist(
            lapply(split_trans_by_id(dt), function(obj) {
                cur_args <- max(obj$index)
                if (cur_args < delete_at) {
                    return(obj)
                }

                old_index <- setdiff(seq_len(cur_args), delete_at)
                new_index <- old_index - as.integer(old_index > delete_at)
                remap_object(
                    obj,
                    old_index,
                    new_index,
                    max_index = cur_args - 1L
                )
            }),
            use.names = TRUE
        )
    }

    next_generated_id <- local({
        i <- 0L
        function() {
            i <<- i + 1L
            -i
        }
    })

    old_field_default <- function(class, field_index) {
        idd_env <- get_priv_env(idf)$idd_env()
        class_id <- idd_env$class$class_id[collapse::fmatch(
            class,
            idd_env$class$class_name
        )]
        i_fld <- if (is.na(class_id)) {
            NA_integer_
        } else {
            idd_field_rows_by_pos(idd_env, class_id, field_index)
        }

        if (
            !is.na(i_fld) &&
                !is.na(.subset2(idd_env$field, "default_chr")[[i_fld]])
        ) {
            .subset2(idd_env$field, "default_chr")[[i_fld]]
        } else if (
            !is.na(i_fld) &&
                !is.na(.subset2(idd_env$field, "default_num")[[i_fld]])
        ) {
            as.character(.subset2(idd_env$field, "default_num")[[i_fld]])
        } else if (
            same_string(class, "HeatExchanger:AirToAir:SensibleAndLatent") &&
                field_index %in% 4:11
        ) {
            "0.0"
        } else {
            NA_character_
        }
    }

    field_or_default <- function(obj, class, field_index) {
        value <- value_at(obj, field_index)
        if (is.na(value) || !nzchar(stri_trim_both(as.character(value)))) {
            old_field_default(class, field_index)
        } else {
            as.character(value)
        }
    }

    no_load_control <- function(
        obj,
        heating_index = NULL,
        cooling_index = NULL
    ) {
        is_variable_speed <- FALSE
        if (!is.null(heating_index)) {
            is_variable_speed <- is_variable_speed ||
                same_string(
                    value_at(obj, heating_index),
                    "Coil:Heating:DX:VariableSpeed"
                )
        }
        if (!is.null(cooling_index)) {
            is_variable_speed <- is_variable_speed ||
                same_string(
                    value_at(obj, cooling_index),
                    "Coil:Cooling:DX:VariableSpeed"
                )
        }

        if (is_variable_speed) "Yes" else "No"
    }

    hx_air_to_air <- function(dt) {
        if (!nrow(dt)) {
            return(dt)
        }

        class <- "HeatExchanger:AirToAir:SensibleAndLatent"
        objs <- split_trans_by_id(dt)
        out <- vector("list", length(objs))
        tables <- vector("list", length(objs) * 4L + 2L)
        n_tbl <- 0L
        table_lookup_list <- "effectiveness_IndependentVariableList"
        table_variable <- "HxAirFlowRatio"

        for (k in seq_along(objs)) {
            obj <- objs[[k]]
            cur_args <- max(obj$index)

            effect_75 <- vapply(
                c(6L, 7L, 10L, 11L),
                function(field_index) {
                    field_or_default(obj, class, field_index)
                },
                character(1L)
            )
            effect_100 <- vapply(
                c(4L, 5L, 8L, 9L),
                function(field_index) {
                    field_or_default(obj, class, field_index)
                },
                character(1L)
            )
            effect_diff <- suppressWarnings(
                as.numeric(effect_75) != as.numeric(effect_100)
            )
            effect_diff[is.na(effect_diff)] <- FALSE

            hx_name <- as.character(value_at(obj, 1L))
            table_names <- rep("", 4L)
            table_names[effect_diff] <- paste0(hx_name, "_", which(effect_diff))

            old_cooling <- if (cur_args >= 8L) {
                seq.int(8L, min(9L, cur_args))
            } else {
                integer()
            }
            old_tail <- if (cur_args >= 12L) {
                seq.int(12L, cur_args)
            } else {
                integer()
            }
            old_index <- c(seq_len(min(5L, cur_args)), old_cooling, old_tail)
            new_index <- c(
                seq_len(min(5L, cur_args)),
                if (length(old_cooling)) {
                    seq.int(6L, 6L + length(old_cooling) - 1L)
                } else {
                    integer()
                },
                if (length(old_tail)) {
                    seq.int(8L, 8L + length(old_tail) - 1L)
                } else {
                    integer()
                }
            )

            table_index <- (20:23)[20:23 <= cur_args]
            out[[k]] <- remap_object(
                obj,
                old_index,
                new_index,
                blank_index = table_index,
                blank_value = table_names[table_index - 19L],
                max_index = cur_args
            )

            for (i in which(effect_diff)) {
                n_tbl <- n_tbl + 1L
                tables[[n_tbl]] <- data.table(
                    id = next_generated_id(),
                    name = table_names[[i]],
                    class = "Table:Lookup",
                    index = 1:12,
                    field = NA_character_,
                    value = c(
                        table_names[[i]],
                        table_lookup_list,
                        "DivisorOnly",
                        effect_100[[i]],
                        "0.0",
                        "10.0",
                        "Dimensionless",
                        "",
                        "",
                        "",
                        effect_75[[i]],
                        effect_100[[i]]
                    )
                )
            }
        }

        if (n_tbl) {
            n_tbl <- n_tbl + 1L
            tables[[n_tbl]] <- data.table(
                id = next_generated_id(),
                name = table_lookup_list,
                class = "Table:IndependentVariableList",
                index = 1:2,
                field = NA_character_,
                value = c(table_lookup_list, table_variable)
            )
            n_tbl <- n_tbl + 1L
            tables[[n_tbl]] <- data.table(
                id = next_generated_id(),
                name = table_variable,
                class = "Table:IndependentVariable",
                index = 1:12,
                field = NA_character_,
                value = c(
                    table_variable,
                    "Linear",
                    "Linear",
                    "0.0",
                    "10.0",
                    "",
                    "Dimensionless",
                    "",
                    "",
                    "",
                    "0.75",
                    "1.0"
                )
            )
        }

        rbindlist(
            if (n_tbl) c(out, tables[seq_len(n_tbl)]) else out,
            use.names = TRUE
        )
    }

    dt1 <- insert_field_dt(
        trans_action(idf, "AirLoopHVAC:UnitarySystem"),
        39L,
        function(obj) {
            no_load_control(obj, heating_index = 12L, cooling_index = 15L)
        },
        function(obj, cur_args) cur_args > 38L
    )
    dt2 <- delete_field_dt(trans_action(idf, "ComfortViewFactorAngles"), 2L)
    dt3 <- hx_air_to_air(trans_action(
        idf,
        "HeatExchanger:AirToAir:SensibleAndLatent"
    ))
    dt4 <- replace_value(
        trans_action(idf, "People"),
        13L,
        "ZoneAveraged",
        "EnclosureAveraged"
    )
    dt5 <- insert_field_dt(
        trans_action(idf, "ZoneHVAC:PackagedTerminalAirConditioner"),
        10L,
        function(obj) no_load_control(obj, cooling_index = 17L)
    )
    dt6 <- insert_field_dt(
        trans_action(idf, "ZoneHVAC:PackagedTerminalHeatPump"),
        10L,
        function(obj) {
            no_load_control(obj, heating_index = 15L, cooling_index = 18L)
        }
    )
    dt7 <- insert_field_dt(
        trans_action(idf, "ZoneHVAC:WaterToAirHeatPump"),
        10L,
        function(obj) "No"
    )

    dt <- rbindlist(mget(paste0("dt", 1:7)), use.names = TRUE)

    trans_commit_hop(
        idf,
        "24.1",
        target_cls,
        dt,
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# f2410t2420 {{{
trans_funs$f2410t2420 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "24.1")

    target_cls <- c(
        "HeatPump:PlantLoop:EIR:Cooling",
        "HeatPump:PlantLoop:EIR:Heating",
        "OutputControl:Files",
        "ZoneHVAC:TerminalUnit:VariableRefrigerantFlow"
    )

    value_at <- function(dt, field_index) {
        i <- collapse::whichv(dt$index, as.integer(field_index))
        if (!length(i)) NA_character_ else dt$value[[i[[1L]]]]
    }

    trim_value <- function(value) {
        if (length(value) == 0L || is.na(value)) {
            return("")
        }
        stri_trim_both(as.character(value))
    }

    same_string <- function(value, target) {
        value <- stri_trans_tolower(trim_value(value))
        target <- stri_trans_tolower(trim_value(target))
        nzchar(value) && value == target
    }

    make_obj_dt <- function(id, name, class, value) {
        data.table(
            id = id,
            name = name,
            class = class,
            index = seq_along(value),
            field = NA_character_,
            value = value
        )
    }

    next_generated_id <- local({
        i <- 0L
        function() {
            i <<- i + 1L
            -i
        }
    })

    duplicate_field <- function(dt, field_index) {
        if (!nrow(dt)) {
            return(dt)
        }

        out <- rbindlist(
            lapply(split_trans_by_id(dt), function(obj) {
                cur_args <- max(obj$index)
                if (cur_args < field_index) {
                    return(obj)
                }

                i_fld <- collapse::whichv(obj$index, as.integer(field_index))
                field <- if (length(i_fld)) {
                    collapse::ss(obj, i_fld[[1L]], check = FALSE)
                } else {
                    f <- collapse::ss(obj, 1L, check = FALSE)
                    set(
                        f,
                        NULL,
                        c("index", "value"),
                        list(as.integer(field_index), NA_character_)
                    )
                    f
                }
                set(field, NULL, "field", NA_character_)

                obj[index >= field_index, index := index + 1L]
                rbindlist(list(obj, field), use.names = TRUE)
            }),
            use.names = TRUE
        )

        setorderv(out, c("id", "index"))
        out
    }

    fixed_flow_fraction <- function(method, min_frac, min_flow, max_flow) {
        if (!same_string(method, "FixedFlowRate")) {
            return(min_frac)
        }
        if (same_string(max_flow, "autosize")) {
            return("0.0")
        }

        min_flow <- suppressWarnings(as.numeric(min_flow))
        max_flow <- suppressWarnings(as.numeric(max_flow))
        if (is.na(min_flow) || is.na(max_flow) || max_flow == 0) {
            return(NA_character_)
        }

        sprintf("%.5f", min_flow / max_flow)
    }

    fan_lookup <- function() {
        fans <- trans_action(idf, "Fan:VariableVolume")
        if (!nrow(fans)) {
            return(list())
        }

        objs <- split_trans_by_id(fans)
        names(objs) <- stri_trans_tolower(vapply(
            objs,
            function(obj) trim_value(value_at(obj, 1L)),
            character(1L)
        ))
        objs
    }

    vrf_terminal_unit <- function(dt) {
        if (!nrow(dt)) {
            return(list(dt = dt, fan_del_ids = integer()))
        }

        fans <- fan_lookup()
        objs <- split_trans_by_id(dt)
        out <- vector("list", length(objs) * 3L)
        n_out <- 0L
        fan_del_names <- character(length(objs))
        n_del_fan <- 0L

        for (obj in objs) {
            fan_type <- value_at(obj, 14L)
            fan_name <- trim_value(value_at(obj, 15L))

            if (!same_string(fan_type, "Fan:VariableVolume")) {
                n_out <- n_out + 1L
                out[[n_out]] <- obj
                next
            }

            i14 <- collapse::whichv(obj$index, 14L)
            if (length(i14)) {
                set(obj, i14, "value", "Fan:SystemModel")
            }
            n_out <- n_out + 1L
            out[[n_out]] <- obj

            fan <- fans[[stri_trans_tolower(fan_name)]]
            if (is.null(fan)) {
                next
            }

            n_del_fan <- n_del_fan + 1L
            fan_del_names[[n_del_fan]] <- fan_name

            fan_total_eff <- value_at(fan, 3L)
            pressure_rise <- value_at(fan, 4L)
            max_air_flow <- value_at(fan, 5L)
            min_flow_method <- value_at(fan, 6L)
            min_air_flow_frac <- value_at(fan, 7L)
            fan_power_min_air_flow <- value_at(fan, 8L)
            motor_eff <- value_at(fan, 9L)
            motor_in_air_stream <- value_at(fan, 10L)
            coeff <- vapply(
                11:15,
                function(i) as.character(value_at(fan, i)),
                character(1L)
            )
            inlet_node <- value_at(fan, 16L)
            outlet_node <- value_at(fan, 17L)
            end_use <- value_at(fan, 18L)

            curve_name <- paste0(fan_name, "_curve")

            n_out <- n_out + 1L
            out[[n_out]] <- make_obj_dt(
                next_generated_id(),
                fan_name,
                "Fan:SystemModel",
                c(
                    fan_name,
                    value_at(fan, 2L),
                    inlet_node,
                    outlet_node,
                    max_air_flow,
                    "Continuous",
                    fixed_flow_fraction(
                        min_flow_method,
                        min_air_flow_frac,
                        fan_power_min_air_flow,
                        max_air_flow
                    ),
                    pressure_rise,
                    motor_eff,
                    motor_in_air_stream,
                    "autosize",
                    "TotalEfficiencyAndPressure",
                    "",
                    "",
                    fan_total_eff,
                    curve_name,
                    "",
                    "",
                    "",
                    "",
                    end_use
                )
            )

            n_out <- n_out + 1L
            out[[n_out]] <- make_obj_dt(
                next_generated_id(),
                curve_name,
                "Curve:Quartic",
                c(
                    curve_name,
                    coeff,
                    "0.0",
                    "1.0",
                    "0.0",
                    "5.0",
                    "Dimensionless",
                    "Dimensionless"
                )
            )
        }

        res <- rbindlist(out[seq_len(n_out)], use.names = TRUE)
        setorderv(res, c("id", "index"))

        fan_del_ids <- integer()
        if (n_del_fan) {
            fan_del_names <- fan_del_names[seq_len(n_del_fan)]
            old_fans <- trans_action(idf, "Fan:VariableVolume")
            if (nrow(old_fans)) {
                old_fans[,
                    value_lower := stri_trans_tolower(stri_trim_both(as.character(
                        value
                    )))
                ]
                fan_del_ids <- old_fans[
                    J(1L, stri_trans_tolower(fan_del_names)),
                    on = c("index", "value_lower"),
                    unique(id)
                ]
            }
        }

        list(dt = res, fan_del_ids = fan_del_ids)
    }

    dt1 <- trans_action(
        idf,
        "HeatPump:PlantLoop:EIR:Cooling",
        insert = list(7:8),
        insert = list(12L)
    )
    dt2 <- trans_action(
        idf,
        "HeatPump:PlantLoop:EIR:Heating",
        insert = list(7:8),
        insert = list(12L)
    )
    dt3 <- duplicate_field(
        trans_action(idf, "OutputControl:Files", min_fields = 9L),
        9L
    )
    vrf <- vrf_terminal_unit(trans_action(
        idf,
        "ZoneHVAC:TerminalUnit:VariableRefrigerantFlow"
    ))
    dt4 <- vrf$dt

    dt <- rbindlist(mget(paste0("dt", 1:4)), use.names = TRUE)

    trans_commit_hop(
        idf,
        "24.2",
        target_cls,
        dt,
        in_place = in_place,
        defer_ref = defer_ref,
        before_process = if (length(vrf$fan_del_ids)) {
            function(new_idf) {
                trans_del_objects(
                    new_idf,
                    vrf$fan_del_ids,
                    defer_ref = defer_ref
                )
            }
        }
    )
}
# }}}
# f2420t2510 {{{
trans_funs$f2420t2510 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "24.2")

    trans_commit_hop(idf, "25.1", in_place = in_place, defer_ref = defer_ref)
}
# }}}
# f2510t2520 {{{
trans_funs$f2510t2520 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "25.1")

    coil <- c(
        "Coil:Cooling:WaterToAirHeatPump:VariableSpeedEquationFit",
        "Coil:Heating:WaterToAirHeatPump:VariableSpeedEquationFit",
        "Coil:Cooling:DX:VariableSpeed",
        "Coil:Heating:DX:VariableSpeed",
        "Coil:WaterHeating:AirToWaterHeatPump:VariableSpeed",
        "Coil:Cooling:WaterToAirHeatPump:EquationFit",
        "Coil:Heating:WaterToAirHeatPump:EquationFit",
        "Coil:Cooling:WaterToAirHeatPump:ParameterEstimation",
        "Coil:Heating:WaterToAirHeatPump:ParameterEstimation",
        "Coil:WaterHeating:AirToWaterHeatPump:Pumped",
        "Coil:WaterHeating:AirToWaterHeatPump:Wrapped"
    )
    target_cls <- c(
        coil,
        "AirLoopHVAC:UnitaryHeatPump:AirToAir:MultiSpeed",
        "GroundHeatExchanger:System"
    )

    dt1 <- rbindlist(
        lapply(coil, function(cls) {
            trans_action(idf, cls, min_fields = 2L, insert = list(2L))
        }),
        use.names = TRUE
    )

    dt2 <- trans_action(
        idf,
        "AirLoopHVAC:UnitaryHeatPump:AirToAir:MultiSpeed",
        min_fields = 12L,
        reset = list(12L, NA_character_)
    )

    dt3 <- trans_action(idf, "GroundHeatExchanger:System", insert = list(11:12))

    dt <- rbindlist(mget(paste0("dt", 1:3)), use.names = TRUE)

    trans_commit_hop(
        idf,
        "25.2",
        target_cls,
        dt,
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# f2520t2610 {{{
trans_funs$f2520t2610 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "25.2")

    target_cls <- c(
        "AirTerminal:SingleDuct:ParallelPIU:Reheat",
        "AirTerminal:SingleDuct:SeriesPIU:Reheat"
    )

    delete_shift <- function(dt, drop_index) {
        if (!nrow(dt)) {
            return(dt)
        }

        drop <- collapse::whichv(dt$index, as.integer(drop_index))
        if (length(drop)) {
            dt <- dt[-drop]
        }
        dt[index > drop_index, index := index - 1L]
        dt
    }

    dt1 <- delete_shift(
        trans_action(idf, "AirTerminal:SingleDuct:ParallelPIU:Reheat"),
        10L
    )
    dt2 <- delete_shift(
        trans_action(idf, "AirTerminal:SingleDuct:SeriesPIU:Reheat"),
        9L
    )

    dt <- rbindlist(mget(paste0("dt", 1:2)), use.names = TRUE)

    trans_commit_hop(
        idf,
        "26.1",
        target_cls,
        dt,
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}

# f2610t2620 {{{
# Apply all four class-specific rules from the official v26.2 updater.
trans_funs$f2610t2620 <- function(idf, in_place = FALSE, defer_ref = FALSE) {
    assert_true(idf$version()[, 1:2] == "26.1")

    target_cls <- c(
        "Coil:Cooling:DX:CurveFit:OperatingMode",
        "CentralHeatPumpSystem",
        "ChillerHeaterPerformance:Electric:EIR",
        "Space"
    )

    # The official updater leaves field 9 blank and shifts every speed name.
    dt1 <- trans_action(
        idf,
        target_cls[[1L]],
        min_fields = 8L,
        insert = list(9L)
    )

    # Delete Control Method and shift all remaining fields, including modules.
    dt2 <- trans_action(idf, target_cls[[2L]], delete = list(2L))
    if (nrow(dt2)) {
        dt2[index > 2L, index := index - 1L]
    }

    # Delete Condenser Type while preserving every subsequent curve and ratio.
    dt3 <- trans_action(idf, target_cls[[3L]], delete = list(18L))
    if (nrow(dt3)) {
        dt3[index > 18L, index := index - 1L]
    }

    # Insert field 7 only for tagged spaces; do not pad untagged spaces to match.
    dt4 <- trans_action(idf, target_cls[[4L]], align = FALSE, insert = list(7L))
    dt <- rbindlist(list(dt1, dt2, dt3, dt4), use.names = TRUE)

    trans_commit_hop(
        idf,
        "26.2",
        target_cls,
        dt,
        in_place = in_place,
        defer_ref = defer_ref
    )
}
# }}}
# trans_ensure_reference {{{
trans_ensure_reference <- function(idf) {
    idf_env <- get_priv_env(idf)$idf_env()
    if (
        !isTRUE(get0(".trans_ref_deferred", envir = idf_env, inherits = FALSE))
    ) {
        return(idf)
    }
    trans_rebuild_reference(idf)
}
# }}}
# trans_rebuild_reference {{{
trans_rebuild_reference <- function(idf) {
    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    idf_env <- priv$idf_env()
    idf_state_detach(idf_env, "reference")
    idf_env$reference <- get_value_reference_map(
        idd_env,
        idf_env$value,
        idf_env$value,
        all = TRUE,
        src_object = idf_env$object
    )
    if (exists(".trans_ref_deferred", envir = idf_env, inherits = FALSE)) {
        rm(".trans_ref_deferred", envir = idf_env)
    }
    idf_state_bump(idf_env, structural = FALSE, invalidate_cache = FALSE)
    idf
}
# }}}
# trans_capture_comments {{{
trans_capture_comments <- function(idf, dt) {
    if (!nrow(dt)) {
        return(NULL)
    }
    old_obj <- get_priv_env(idf)$idf_env()$object
    idx <- old_obj$object_id %iin% dt$id
    if (!length(idx)) {
        return(NULL)
    }
    cmts <- .subset2(old_obj, "comment")[idx]
    if (is.null(unlist(cmts, use.names = FALSE))) {
        return(NULL)
    }
    data.table(object_id = .subset2(old_obj, "object_id")[idx], comment = cmts)
}
# }}}
# trans_del_objects {{{
trans_del_objects <- function(idf, id_del, defer_ref = FALSE) {
    if (!length(id_del)) {
        return(idf)
    }
    if (!isTRUE(defer_ref)) {
        with_silent(idf$del(id_del, .force = TRUE))
        return(idf)
    }

    id_del <- collapse::funique(as.integer(id_del))
    id_del <- id_del[collapse::whichNA(id_del, invert = TRUE)]
    if (!length(id_del)) {
        return(idf)
    }

    priv <- get_priv_env(idf)
    idf_env <- priv$idf_env()
    idf_cache <- get_idf_cache(idf_env)
    drop_obj <- idf_object_rows(
        idf_env,
        id_del,
        order = "table",
        cache = idf_cache
    )
    if (!length(drop_obj)) {
        return(idf)
    }

    if (collapse::anyv(.subset2(idf_env$object, "class_id")[drop_obj], 1L)) {
        abort("Deleting 'Version' object is prohibited.", "del_version")
    }

    del_oids <- .subset2(idf_env$object, "object_id")[drop_obj]
    del_names <- .subset2(idf_env$object, "object_name_lower")[drop_obj]
    obj_out <- collapse::ss(
        idf_env$object,
        seq_len(nrow(idf_env$object))[-drop_obj],
        check = FALSE
    )
    drop_val <- idf_value_rows(
        idf_env,
        del_oids,
        order = "table",
        cache = idf_cache
    )
    val_out <- if (length(drop_val)) {
        collapse::ss(
            idf_env$value,
            seq_len(nrow(idf_env$value))[-drop_val],
            check = FALSE
        )
    } else {
        idf_env$value
    }
    ref_out <- if (nrow(idf_env$reference)) {
        idf_env$reference[0L]
    } else {
        idf_env$reference
    }

    res <- list(
        object = obj_out,
        value = val_out,
        reference = ref_out,
        modified = del_oids
    )
    setattr(
        res,
        "state_meta",
        list(
            structural = TRUE,
            name_changed = TRUE,
            cache_delta = list(
                op = "delete",
                drop_obj = drop_obj,
                del_oids = del_oids,
                del_names = del_names,
                drop_val = drop_val,
                drop_ref = integer(0L)
            )
        )
    )
    priv$commit_idf_env(res, action = "del")
    idf_env$.trans_ref_deferred <- TRUE
    idf
}
# }}}
# trans_load_objects {{{
trans_load_objects <- function(
    idf,
    dt,
    default = FALSE,
    empty = TRUE,
    defer_ref = FALSE
) {
    if (!nrow(dt)) {
        return(integer(0L))
    }
    priv <- get_priv_env(idf)
    idf_env <- priv$idf_env()
    if (!isTRUE(defer_ref)) {
        n_before <- nrow(idf_env$object)
        idf$load(dt, .unique = FALSE, .default = default, .empty = empty)
        n_after <- nrow(idf_env$object)
        return(
            if (n_after > n_before) {
                .subset2(idf_env$object, "object_id")[seq.int(
                    n_before + 1L,
                    n_after
                )]
            } else {
                integer(0L)
            }
        )
    }

    idd_env <- priv$idd_env()
    l <- expand_idf_dots_literal(
        idd_env,
        idf_env,
        dt,
        .default = default,
        .exact = FALSE
    )
    dt_object <- l$object
    dt_value <- l$value
    if (!nrow(dt_object)) {
        return(integer(0L))
    }

    if (collapse::anyv(dt_object$class_name, "Version")) {
        invld <- collapse::whichv(dt_object$class_name, "Version")
        abort(
            paste0(
                "Adding 'Version' object is prohibited. Invalid input:\n",
                paste0(
                    sprintf(
                        " #%s| Class 'Version'",
                        lpad(dt_object$rleid[invld], "0")
                    ),
                    collapse = "\n"
                )
            ),
            "add_version"
        )
    }

    cache <- get_idd_cache(idd_env)
    dt_object <- assign_new_id(idf_env, dt_object, "object")
    obj_pos <- if (identical(dt_object$rleid, seq_len(nrow(dt_object)))) {
        dt_value$rleid
    } else {
        collapse::fmatch(dt_value$rleid, dt_object$rleid)
    }
    set(dt_value, NULL, "object_id", dt_object$object_id[obj_pos])
    dt_value <- assign_new_id(idf_env, dt_value, "value")
    dt_value <- standardize_idf_logical_choice(idd_env, dt_value)

    is_nm <- if (has_names(dt_value, "is_name")) {
        dt_value$is_name
    } else {
        idd_env$field$is_name[idd_field_id_rows(
            cache,
            idd_env$field,
            dt_value$field_id
        )]
    }
    w_nm <- collapse::whichv(is_nm, TRUE)
    if (length(w_nm)) {
        set(dt_object, obj_pos[w_nm], "object_name", dt_value$value_chr[w_nm])
    }
    set(
        dt_object,
        NULL,
        "object_name_lower",
        stri_trans_tolower(dt_object$object_name)
    )
    if (has_names(dt_value, "is_name")) {
        set(dt_value, NULL, "is_name", NULL)
    }
    set(dt_value, NULL, "object_name", dt_object$object_name[obj_pos])

    if (!empty) {
        dt_value <- remove_empty_fields(idd_env, idf_env, dt_value)
    }

    ref_empty <- if (nrow(idf_env$reference)) {
        idf_env$reference[0L]
    } else {
        idf_env$reference
    }
    res <- list(
        object = append_dt(idf_env$object, dt_object),
        value = append_dt(idf_env$value, dt_value),
        reference = ref_empty,
        modified = dt_object$object_id
    )
    setattr(
        res,
        "state_meta",
        list(
            structural = TRUE,
            name_changed = TRUE,
            cache_delta = list(op = "append", ref_appended = FALSE)
        )
    )
    priv$commit_idf_env(res, action = "add")
    idf_env$.trans_ref_deferred <- TRUE
    dt_object$object_id
}
# }}}
# trans_commit_hop {{{
trans_commit_hop <- function(
    idf,
    version,
    target_cls = NULL,
    dt = data.table(),
    in_place = FALSE,
    defer_ref = FALSE,
    before_process = NULL,
    after_process = NULL
) {
    old_ver <- idf$version()
    old_comments <- trans_capture_comments(idf, dt)
    new_idf <- trans_preprocess(
        idf,
        version,
        target_cls,
        in_place = in_place,
        defer_ref = defer_ref
    )
    if (is.function(before_process)) {
        before_process(new_idf)
    }
    if (nrow(dt)) {
        trans_process(
            new_idf,
            dt = dt,
            defer_ref = defer_ref,
            old_comments = old_comments,
            old_ver = old_ver
        )
    }
    if (is.function(after_process)) {
        after_process(new_idf)
    }
    trans_postprocess(
        new_idf,
        old_ver,
        new_idf$version(),
        defer_ref = defer_ref
    )
}
# }}}
# trans_present_classes {{{
trans_present_classes <- function(idd_env, idf_env) {
    cids <- collapse::funique(.subset2(idf_env$object, "class_id"))
    if (!length(cids)) {
        return(list(cids = integer(0L), cnames = character(0L)))
    }
    cls_dt <- idd_env$class
    crows <- idd_class_id_rows(get_idd_cache(idd_env), cls_dt, cids)
    list(cids = cids, cnames = .subset2(cls_dt, "class_name")[crows])
}
# }}}
# trans_preprocess {{{
# 1. delete objects in deprecated class
# 2. delete all old objects
# 3. update IDD data
# 4. update version
# 5. assign new uuid
trans_preprocess <- function(
    idf,
    version,
    class = NULL,
    in_place = FALSE,
    defer_ref = FALSE
) {
    # clone old IDF only when caller requires preserving input
    new_idf <- if (isTRUE(in_place)) idf else idf$clone(deep = TRUE)
    # get new IDD
    new_idd <- use_idd(version, "auto")

    priv <- get_priv_env(new_idf)
    old_idd_env <- priv$idd_env()
    old_cls_dt <- old_idd_env$class
    new_cls_dt <- get_priv_env(new_idd)$idd_env()$class

    # delete deprecated classes
    class_del <- setdiff(
        .subset2(old_cls_dt, "class_name"),
        .subset2(new_cls_dt, "class_name")
    )

    # get all classes to be deleted
    class <- unique(c(CLASS_DEL_COMMON, class_del, class))

    # del all related classes currently present in model
    obj_dt <- priv$idf_env()$object
    present <- trans_present_classes(old_idd_env, priv$idf_env())
    if (length(present$cids) && length(class)) {
        m_del <- if (any(stri_detect_fixed(class, "_"))) {
            collapse::fmatch(lower_name(class), lower_name(present$cnames))
        } else {
            collapse::fmatch(
                stri_trans_tolower(class),
                stri_trans_tolower(present$cnames)
            )
        }
        hit_pos <- collapse::funique(m_del[collapse::whichNA(
            m_del,
            invert = TRUE
        )])
        if (length(hit_pos)) {
            hit_cids <- present$cids[hit_pos]
            id_del <- .subset2(obj_dt, "object_id")[
                .subset2(obj_dt, "class_id") %iin% hit_cids
            ]
            if (length(id_del)) {
                trans_del_objects(new_idf, id_del, defer_ref = defer_ref)
            }
        }
    }

    idf_env <- priv$idf_env()
    val_cache <- get_idf_cache(idf_env)
    val_fidx <- if (
        isTRUE(val_cache$val_sorted) &&
            identical(val_cache$n_val, nrow(idf_env$value))
    ) {
        sequence(val_cache$val_sizes)
    } else {
        rowidv(idf_env$value, "object_id")
    }
    val_orows <- idf_object_rows(
        idf_env,
        .subset2(idf_env$value, "object_id"),
        cache = val_cache
    )

    if (isTRUE(defer_ref)) {
        idf_state_detach(idf_env, c("object", "value"))
        if (nrow(idf_env$reference)) {
            idf_env$reference <- idf_env$reference[0L]
        }
        idf_env$.trans_ref_deferred <- TRUE
    } else {
        idf_state_detach(idf_env)
    }

    # map old class IDs to class names
    old_crows <- idd_class_id_rows(
        get_idd_cache(old_idd_env),
        old_cls_dt,
        .subset2(idf_env$object, "class_id")
    )
    old_cnames <- .subset2(old_cls_dt, "class_name")[old_crows]

    # update IDD
    priv$m_idd <- new_idd
    new_idd_env <- priv$idd_env()
    new_cls_dt <- new_idd_env$class

    # update class id in object table
    m_new_cls <- collapse::fmatch(
        old_cnames,
        .subset2(new_cls_dt, "class_name")
    )
    new_obj_cids <- .subset2(new_cls_dt, "class_id")[m_new_cls]
    set(idf_env$object, NULL, "class_id", new_obj_cids)

    # update field id in value table via indexed IDD seam
    val_cids <- new_obj_cids[val_orows]
    val_frows <- idd_field_rows_by_pos(new_idd_env, val_cids, val_fidx)
    val_fids <- .subset2(new_idd_env$field, "field_id")[val_frows]
    set(idf_env$value, NULL, "field_id", val_fids)

    # check if there are newly added extensible groups
    if (anyNA(val_fids)) {
        set(idf_env$value, NULL, "class_name", old_cnames[val_orows])
        # get id of object that has new extensible fields
        id_obj <- idf_env$value[is.na(field_id), unique(object_id)]
        # get field number per object
        dt_obj <- idf_env$value[
            idf_env$value$object_id %iin% id_obj,
            list(field_num = .N),
            by = c("class_name", "object_id")
        ]

        # merge with class table
        dt_cls <- new_cls_dt[dt_obj, on = "class_name"]
        # calculate num of group to add
        dt_cls[, `:=`(
            num = as.integer((field_num - num_fields) / num_extensible)
        )]
        # add extensible groups
        add_idd_extensible_group(new_idd_env, dt_cls)

        # update field id in value table
        val_frows <- idd_field_rows_by_pos(new_idd_env, val_cids, val_fidx)
        val_fids <- .subset2(new_idd_env$field, "field_id")[val_frows]
        set(idf_env$value, NULL, "field_id", val_fids)
        set(idf_env$value, NULL, "class_name", NULL)
    }

    # if min-fields increased, should add new fields
    old_mf <- .subset2(old_cls_dt, "min_fields")[old_crows]
    new_mf <- .subset2(new_cls_dt, "min_fields")[m_new_cls]
    i_mf <- collapse::whichv(new_mf > old_mf, TRUE)
    if (length(i_mf)) {
        cand_oids <- .subset2(idf_env$object, "object_id")[i_mf]
        cand_cids <- new_obj_cids[i_mf]
        cand_mf <- new_mf[i_mf]
        cand_fnum <- idf_value_counts(idf_env, cand_oids, nomatch = 0L)
        i_need <- collapse::whichv(cand_fnum < cand_mf, TRUE)

        # check if there is a need to insert new fields
        if (length(i_need)) {
            obj <- data.table(
                object_id = cand_oids[i_need],
                class_id = cand_cids[i_need],
                field_num = cand_fnum[i_need],
                min_fields = cand_mf[i_need]
            )
            obj <- obj[,
                list(
                    field_index = seq(field_num + 1L, min_fields, 1L),
                    class_id = class_id[[1L]]
                ),
                by = "object_id"
            ]

            add_rleid(obj)

            val <- get_idd_field(
                new_idd_env,
                obj$class_id,
                obj$field_index,
                property = c(
                    "units",
                    "ip_units",
                    "default_chr",
                    "default_num",
                    "required_field",
                    "src_enum",
                    "type_enum"
                )
            )
            # assign default values
            val <- assign_idf_value_default(new_idd_env, idf_env, val)

            # assign old object id
            val[obj, on = "rleid", object_id := i.object_id]

            # assign new value id
            set(
                val,
                NULL,
                "value_id",
                new_id(idf_env$value, "value_id", nrow(val))
            )

            # merge data
            idf_env$value <- append_dt(idf_env$value, val, "value_id")

            if (!isTRUE(defer_ref)) {
                idf_env$reference <- get_value_reference_map(
                    new_idd_env,
                    idf_env$value,
                    idf_env$value,
                    all = TRUE,
                    src_object = idf_env$object
                )
            }
        }
    }

    # update version
    priv$m_version <- priv$m_idd$version()
    i_ver <- collapse::whichv(.subset2(idf_env$value, "field_id"), 1L)
    if (length(i_ver)) {
        set(
            idf_env$value,
            i_ver,
            c("value_chr", "value_num"),
            list(
                as.character(priv$m_version[, 1:2]),
                NA_real_
            )
        )
    }
    idf_state_bump(idf_env)

    # remove path
    priv$m_path <- NULL

    # reset log
    priv$m_log$unsaved <- TRUE
    priv$m_log$uuid <- unique_id()
    priv$m_log$job <- NULL

    new_idf
}
# }}}
# trans_process {{{
trans_process <- function(
    new_idf,
    dt,
    defer_ref = FALSE,
    old_comments = NULL,
    old_ver = NULL
) {
    if (!nrow(dt)) {
        return(new_idf)
    }

    # remove redundant empty fields
    idd_env <- get_priv_env(new_idf)$idd_env()
    cls_dt <- idd_env$class
    fld_dt <- idd_env$field
    m_cls <- collapse::fmatch(
        .subset2(dt, "class"),
        .subset2(cls_dt, "class_name")
    )
    cids <- .subset2(cls_dt, "class_id")[m_cls]
    frows <- idd_field_rows_by_pos(idd_env, cids, .subset2(dt, "index"))
    set(
        dt,
        NULL,
        c(
            "class_id",
            "min_fields",
            "num_extensible",
            "extensible_group",
            "required_field"
        ),
        list(
            cids,
            .subset2(cls_dt, "min_fields")[m_cls],
            .subset2(cls_dt, "num_extensible")[m_cls],
            .subset2(fld_dt, "extensible_group")[frows],
            .subset2(fld_dt, "required_field")[frows]
        )
    )

    # check if there are newly added extensible groups
    # if detected, set extensible_group to a random number
    # since extensible_group is only used to detect if current field is
    # extensible, it will be enough to assign newly-added extensible fields with
    # a non-zero integer
    i_na <- collapse::whichNA(dt$extensible_group)
    if (length(i_na)) {
        set(dt, i_na, c("required_field", "extensible_group"), list(FALSE, -1L))
    }

    # add fake value id
    dt[, value_id := .I]
    setnames(
        dt,
        c("id", "index", "value"),
        c("object_id", "field_index", "value_chr")
    )
    dt <- remove_empty_fields(idd_env, get_priv_env(new_idf)$idf_env(), dt)
    setnames(
        dt,
        c("object_id", "field_index", "value_chr"),
        c("id", "index", "value")
    )

    trans_process_load(
        new_idf,
        dt,
        defer_ref = defer_ref,
        old_comments = old_comments,
        old_ver = old_ver
    )
}
# }}}
# trans_postprocess {{{
trans_postprocess <- function(idf, from, to, defer_ref = FALSE) {
    id_del <- NULL
    cls_changed <- FALSE

    # reset_key {{{
    reset_key <- function(dt, field_index = 1L) {
        if (!nrow(dt)) {
            return(dt)
        }
        i <- intersect(
            collapse::whichv(dt$index, as.integer(field_index)),
            collapse::whichNA(dt$value)
        )
        if (length(i)) {
            set(dt, i, "value", "*")
            cls_changed <<- TRUE
        }
        dt
    }
    # }}}
    # update_var {{{
    update_var <- function(
        dt,
        mapping,
        field_index,
        step = NULL,
        is_meter = FALSE,
        idf = NULL
    ) {
        if (!nrow(dt)) {
            return(dt)
        }
        if (!nrow(mapping)) {
            return(dt)
        }

        if (!has_names(dt, "value_lower")) {
            set(dt, NULL, "value_lower", stri_trans_tolower(dt$value))
        }

        # delete deprecated variable first
        del_idx <- collapse::whichNA(.subset2(mapping, "new"))
        if (length(del_idx)) {
            del_old <- .subset2(mapping, "old")[del_idx]
            del_old <- del_old[collapse::whichNA(del_old, invert = TRUE)]
            if (length(del_old)) {
                hit_del <- dt$value_lower %iin% del_old
                if (length(hit_del)) {
                    id_obj <- collapse::funique(dt$id[hit_del])
                    id_del <<- c(
                        id_del,
                        id_obj[collapse::whichNA(id_obj, invert = TRUE)]
                    )
                    drop <- dt$id %iin% id_obj
                    if (length(drop)) {
                        dt <- dt[-drop]
                        cls_changed <<- TRUE
                    }
                }
            }
            mapping <- collapse::ss(
                mapping,
                seq_len(nrow(mapping))[-del_idx],
                check = FALSE
            )
        }

        if (!nrow(dt) || !nrow(mapping)) {
            return(set(dt, NULL, "value_lower", NULL))
        }

        # calculate field index
        if (!is.null(step)) {
            n <- (nrow(dt) - field_index) %/% step
            field_index <- as.integer(c(
                field_index,
                seq.int(n) * step + field_index
            ))
        }

        # update variable names
        i_idx <- dt$index %iin% as.integer(field_index)
        if (length(i_idx)) {
            # from v7.2 to v8.0 there are duplicated old vars
            # use the first and then handle the other
            m <- collapse::fmatch(dt$value_lower[i_idx], mapping$old)
            ok <- collapse::whichNA(m, invert = TRUE)
            if (length(ok)) {
                set(dt, i_idx[ok], "value", mapping$new[m[ok]])
                cls_changed <<- TRUE
            }
        }

        # special case from v7.2 to v8.0 {{{
        if (nrow(mapping) && unique(mapping$from) == "7.2") {
            has_chiller <- any(idf$is_valid_class(c(
                "Chiller:Electric:EIR",
                "Chiller:Electric:ReformulatedEIR",
                "Chiller:Electric",
                "Chiller:Absorption:Indirect",
                "Chiller:Absorption",
                "Chiller:ConstantCOP",
                "Chiller:EngineDriven",
                "Chiller:CombustionTurbine"
            )))

            has_heater <- any(idf$is_valid_class(c(
                "ChillerHeater:Absorption:DirectFired",
                "ChillerHeater:Absorption:DoubleEffect"
            )))

            # there are duplicated old vars should add new rows {{{
            # remove the first case
            if (has_chiller && has_heater) {
                dup <- mapping[duplicated(old)]

                # update variable names
                sec <- dt[dt$index %iin% as.integer(field_index)]

                if (nrow(sec)) {
                    # in this case, no matched will return NA
                    set(
                        sec,
                        NULL,
                        "value",
                        dup$new[collapse::fmatch(sec$value_lower, dup$old)]
                    )
                    sec <- sec[!is.na(value)]

                    if (nrow(sec)) {
                        # get other fields
                        sec_1 <- dt[J(sec$id), on = "id"][
                            !J(sec$index),
                            on = "index"
                        ]
                        # combine and change old id to negative
                        sec <- rbindlist(list(sec, sec_1))[, id := -id]
                        setorderv(sec, c("id", "index"))

                        # combine them all
                        dt <- rbindlist(list(dt, sec))
                        cls_changed <<- TRUE
                    }
                }
            }
            # }}}
            # handle CondFD Nodal Temperature {{{
            if (!is_meter) {
                # can still use the old name as value_lower has not been changed
                nodal <- dt[
                    J(field_index, "condfd nodal temperature"),
                    on = c("index", "value_lower"),
                    nomatch = 0L
                ]

                if (nrow(nodal)) {
                    cls_changed <<- TRUE
                    key <- dt[
                        J(nodal$index - 1L, nodal$id),
                        on = c("index", "id")
                    ][,
                        value_lower := stri_trim_both(value_lower)
                    ][stri_isempty(value_lower), value_lower := NA_character_]

                    # if key value is "*" or NA
                    id_wild <- key[is.na(value_lower) | value_lower == "*", id]

                    # duplicate 10 times
                    if (length(id_wild)) {
                        obj_wild <- dt[dt$id %iin% id_wild]
                        # remove the original
                        id_del <<- c(id_del, id_wild[!is.na(id_wild)])
                        drop <- dt$id %iin% id_wild
                        if (length(drop)) {
                            dt <- dt[-drop]
                        }

                        # get the smallest negative id in case processes above
                        # also assign negative id for distinguishing purpose
                        id_ne <- if (!nrow(dt)) 0L else min(c(dt$id, 0L))
                        obj_wild <- rbindlist(lapply(
                            id_ne - (1L:10L),
                            function(dt, id) set(copy(dt), NULL, "id", id),
                            dt = obj_wild
                        ))

                        i_cond <- collapse::whichv(
                            obj_wild$value_lower,
                            "condfd nodal temperature"
                        )
                        if (length(i_cond)) {
                            set(
                                obj_wild,
                                i_cond,
                                "value",
                                paste0(
                                    "CondFD Surface Temperature Node ",
                                    rep(1L:10L, each = length(id_wild))
                                )
                            )
                        }

                        dt <- rbindlist(list(dt, obj_wild))
                    }

                    drop <- nodal$id %iin% id_wild
                    if (length(drop)) {
                        nodal <- nodal[-drop]
                    }
                    drop <- key$id %iin% id_wild
                    if (length(drop)) {
                        key <- key[-drop]
                    }

                    # use the key if given
                    key[,
                        c(
                            "key_value",
                            "variable"
                        ) := as.data.table(stri_match_first_regex(
                            value,
                            "(.*)#(.*)"
                        ))[, 1L:2L]
                    ]
                    key <- key[!is.na(key_value)][,
                        key_value := stri_sub(key_value, to = -5L)
                    ]
                    nodal <- nodal[J(key$id), on = "id"]

                    # update the original input
                    dt[key, on = c("id", "index"), value := i.key_value]
                    dt[nodal, on = c("id", "index"), value := i.value]
                }
            }
            # }}}
        }
        # }}}

        set(dt, NULL, "value_lower", NULL)
    }
    # }}}
    # reset_meter_resource {{{
    reset_meter_resource <- function(
        dt,
        mapping,
        field_index,
        step = NULL,
        exclude = character(),
        idf
    ) {
        if (to != "9.4") {
            return(dt)
        }
        if (!nrow(dt)) {
            return(dt)
        }
        if (!nrow(mapping)) {
            return(dt)
        }

        # calculate field index
        if (!is.null(step)) {
            n <- (nrow(dt) - field_index) %/% step
            field_index <- as.integer(c(
                field_index,
                seq.int(n) * step + field_index
            ))
        }

        meters <- dt[dt$index %iin% as.integer(field_index)]

        # only consider meters contain ":"
        set(meters, NULL, "num", stri_count_fixed(meters$value, ":") + 1L)
        meters <- meters[num > 1L]
        if (!nrow(meters)) {
            return(dt)
        }

        # exclude custom meters if necessary
        set(meters, NULL, "value_lower", stri_trans_tolower(meters$value))
        drop <- meters$value_lower %iin% exclude
        if (length(drop)) {
            meters <- meters[-drop]
        }
        if (!nrow(meters)) {
            return(dt)
        }

        # split by ":"
        set(
            meters,
            NULL,
            "value_lower",
            stri_split_fixed(meters$value_lower, ":", meters$num)
        )
        # since resource type is never in the middle, only consider the first and
        # last components
        set(
            meters,
            NULL,
            "value_lower_start",
            vcapply(meters$value_lower, .subset2, 1L)
        )
        set(
            meters,
            NULL,
            "value_lower_end",
            apply2_chr(meters$value_lower, meters$num, .subset2)
        )

        has_start <- any(meters$value_lower_start %chin% mapping$old)
        has_end <- any(meters$value_lower_end %chin% mapping$old)
        if (!has_start && !has_end) {
            return(dt)
        }

        if (has_start) {
            meters[
                mapping,
                on = c("value_lower_start" = "old"),
                c("value", "value_lower_end") := {
                    list(
                        paste0(
                            i.new,
                            stri_sub(value, stri_length(value_lower_start) + 1L)
                        ),
                        NA_character_
                    )
                }
            ]
        }
        if (has_end) {
            meters[
                mapping,
                on = c("value_lower_end" = "old"),
                "value" := {
                    paste0(
                        stri_sub(
                            value,
                            to = -stri_length(value_lower_start) - 1L
                        ),
                        i.new
                    )
                }
            ]
        }

        cls_changed <<- TRUE
        dt[meters, on = c("id", "index"), value := i.value]
    }
    # }}}
    # fast class presence set for current model
    priv <- get_priv_env(idf)
    present_cnames <- trans_present_classes(
        priv$idd_env(),
        priv$idf_env()
    )$cnames
    if (!length(present_cnames)) {
        return(idf)
    }

    # special case from v9.3 to v9.4 {{{
    mtr_custom <- character()
    map <- data.table()
    is_to_94 <- to == "9.4"
    if (is_to_94) {
        # extract names of Meter:Custom and Meter:CustomDecrement
        cls <- c("Meter:Custom", "Meter:CustomDecrement")
        cls <- cls[cls %chin% present_cnames]
        if (length(cls)) {
            mtr_custom <- stri_trans_tolower(unique(idf$object_name(
                cls,
                simplify = TRUE
            )))
        }

        map <- data.table(
            old = c("electric", "gas", "fueloil#1", "fueloil#2"),
            new = c("Electricity", "NaturalGas", "FuelOilNo1", "FuelOilNo2")
        )
    }
    # }}}

    f <- as.double(as.character(standardize_ver(from)[, 1:2]))
    t <- as.double(as.character(standardize_ver(to)[, 1:2]))
    rules_path <- system.file(
        "extdata/reportvar_rules.parquet",
        package = "eplusr"
    )
    con <- duckdb::dbConnect(
        suppressMessages(duckdb::duckdb()),
        dbdir = ":memory:"
    )
    rep_vars <- tryCatch(
        {
            path_q <- duckdb::dbQuoteLiteral(
                con,
                normalizePath(rules_path, winslash = "/", mustWork = TRUE)
            )
            duckdb::sql_query(
                paste0(
                    'SELECT "from", "to", old, new, special FROM read_parquet(',
                    path_q,
                    ') WHERE "from" = ',
                    duckdb::dbQuoteLiteral(con, f),
                    ' AND "to" = ',
                    duckdb::dbQuoteLiteral(con, t)
                ),
                conn = con
            )
        },
        finally = duckdb::dbDisconnect(con, shutdown = TRUE)
    )
    setDT(rep_vars)
    has_rules <- nrow(rep_vars) > 0L
    if (has_rules) {
        set(rep_vars, NULL, "old", stri_trans_tolower(rep_vars$old))
    }

    post_specs <- list(
        list(
            cls = "Output:Variable",
            key = 1L,
            fld = 2L,
            step = NULL,
            is_meter = FALSE,
            meter_res = FALSE,
            min_f = 1L,
            min_ver = NULL
        ),
        list(
            cls = c(
                "Output:Meter",
                "Output:Meter:MeterFileOnly",
                "Output:Meter:Cumulative",
                "Output:Meter:Cumulative:MeterFileOnly"
            ),
            key = NULL,
            fld = 1L,
            step = NULL,
            is_meter = TRUE,
            meter_res = TRUE,
            min_f = 1L,
            min_ver = NULL
        ),
        list(
            cls = "Output:Table:TimeBins",
            key = 1L,
            fld = 2L,
            step = NULL,
            is_meter = FALSE,
            meter_res = TRUE,
            min_f = 1L,
            min_ver = NULL
        ),
        list(
            cls = "Output:Table:Monthly",
            key = NULL,
            fld = 3L,
            step = 2L,
            is_meter = FALSE,
            meter_res = TRUE,
            min_f = 4L,
            min_ver = NULL
        ),
        list(
            cls = "Output:Table:Annual",
            key = NULL,
            fld = 4L,
            step = 3L,
            is_meter = FALSE,
            meter_res = TRUE,
            min_f = 6L,
            min_ver = "8.4"
        ),
        list(
            cls = "Meter:Custom",
            key = NULL,
            fld = 4L,
            step = 2L,
            is_meter = TRUE,
            meter_res = TRUE,
            min_f = 1L,
            min_ver = NULL
        ),
        list(
            cls = "Meter:CustomDecrement",
            key = NULL,
            fld = 3L,
            step = 2L,
            is_meter = TRUE,
            meter_res = TRUE,
            min_f = 1L,
            min_ver = NULL
        ),
        list(
            cls = c(
                "ExternalInterface:FunctionalMockupUnitImport:From:Variable",
                "ExternalInterface:FunctionalMockupUnitExport:From:Variable"
            ),
            key = 1L,
            fld = 2L,
            step = NULL,
            is_meter = FALSE,
            meter_res = FALSE,
            min_f = 1L,
            min_ver = NULL
        ),
        list(
            cls = "EnergyManagementSystem:Sensor",
            key = NULL,
            fld = 3L,
            step = NULL,
            is_meter = FALSE,
            meter_res = TRUE,
            min_f = 1L,
            min_ver = NULL
        ),
        list(
            cls = "DemandManagerAssignmentList",
            key = NULL,
            fld = 2L,
            step = NULL,
            is_meter = TRUE,
            meter_res = TRUE,
            min_f = 1L,
            min_ver = NULL
        ),
        list(
            cls = "UtilityCost:Tariff",
            key = NULL,
            fld = 2L,
            step = NULL,
            is_meter = TRUE,
            meter_res = TRUE,
            min_f = 1L,
            min_ver = NULL
        ),
        list(
            cls = "ElectricLoadCenter:Transformer",
            key = NULL,
            fld = 19L,
            step = 1L,
            is_meter = TRUE,
            meter_res = TRUE,
            min_f = 1L,
            min_ver = NULL
        ),
        list(
            cls = "ElectricLoadCenter:Distribution",
            key = NULL,
            fld = c(6L, 12L),
            step = NULL,
            is_meter = TRUE,
            meter_res = TRUE,
            min_f = 1L,
            min_ver = NULL
        )
    )

    changed_dts <- vector("list", length(post_specs))
    n_chg <- 0L
    for (sp in post_specs) {
        if (is.null(sp$key) && !has_rules && !(sp$meter_res && is_to_94)) {
            next
        }
        if (!is.null(sp$min_ver) && from < sp$min_ver) {
            next
        }
        hit_cls <- sp$cls[sp$cls %chin% present_cnames]
        if (!length(hit_cls)) {
            next
        }

        cls_changed <- FALSE
        dt_sp <- if (length(hit_cls) == 1L) {
            trans_action(idf, hit_cls, min_fields = sp$min_f)
        } else {
            rbindlist(lapply(
                hit_cls,
                trans_action,
                idf = idf,
                min_fields = sp$min_f
            ))
        }
        if (!is.null(sp$key)) {
            dt_sp <- reset_key(dt_sp, sp$key)
        }
        if (has_rules) {
            dt_sp <- update_var(
                dt_sp,
                rep_vars,
                sp$fld,
                step = sp$step,
                is_meter = sp$is_meter,
                idf = idf
            )
        }
        if (sp$meter_res && is_to_94) {
            dt_sp <- reset_meter_resource(
                dt_sp,
                map,
                sp$fld,
                step = sp$step,
                exclude = mtr_custom
            )
        }
        if (cls_changed && nrow(dt_sp)) {
            n_chg <- n_chg + 1L
            changed_dts[[n_chg]] <- dt_sp
        }
    }

    dt <- if (n_chg) rbindlist(changed_dts[seq_len(n_chg)]) else data.table()
    if (!nrow(dt) && !length(id_del)) {
        return(idf)
    }

    old_comments <- trans_capture_comments(idf, dt)
    id_del <- unique(c(id_del, if (nrow(dt)) dt[id > 0L, id] else integer(0L)))
    if (length(id_del)) {
        trans_del_objects(idf, id_del, defer_ref = defer_ref)
    }
    if (!nrow(dt)) {
        return(idf)
    }

    trans_process_load(
        idf,
        dt,
        empty = FALSE,
        defer_ref = defer_ref,
        old_comments = old_comments,
        old_ver = from
    )
}
# }}}

# split_trans_by_id {{{
split_trans_by_id <- function(dt) {
    if (!nrow(dt)) {
        return(list())
    }
    g <- collapse::GRP(
        dt$id,
        sort = FALSE,
        return.groups = FALSE,
        return.order = FALSE
    )
    lapply(collapse::gsplit(seq_len(nrow(dt)), g), function(rows) {
        collapse::ss(dt, rows, check = FALSE)
    })
}
# }}}
# trans_action {{{
#' @importFrom checkmate assert_true test_names
trans_action <- function(
    idf,
    class,
    min_fields = 1L,
    all = FALSE,
    align = TRUE,
    ...
) {
    priv <- get_priv_env(idf)
    idd_env <- priv$idd_env()
    cls_dt <- idd_env$class
    cls_in <- unname(class)
    m_cls <- collapse::fmatch(cls_in, .subset2(cls_dt, "class_name"))
    if (anyNA(m_cls)) {
        assert_true(idf$is_valid_class(class, all = TRUE))
        if (!idf$is_valid_class(class)) return(data.table())
    } else {
        cids <- .subset2(cls_dt, "class_id")[m_cls]
        obj_cids <- .subset2(priv$idf_env()$object, "class_id")
        if (length(cids) == 1L) {
            if (!collapse::anyv(obj_cids, cids)) return(data.table())
        } else if (!length(obj_cids %iin% cids)) {
            return(data.table())
        }
    }

    dt <- idf$to_table(class = class, align = align, all = all)

    # make sure min fields are returned
    if (!all && min_fields > max(dt$index)) {
        cur_max <- max(dt$index)
        miss <- dt[
            J(rep(1L, min_fields - cur_max)),
            on = "index",
            allow.cartesian = TRUE
        ][,
            index := seq(cur_max + 1L, min_fields),
            by = "id"
        ]
        set(miss, NULL, c("field", "value"), NA_character_)
        dt <- rbindlist(list(dt, miss))
    }

    if (!is.null(names(class))) {
        set(dt, NULL, "class", names(class))
    }

    trans_action_dt(dt, ...)
}
# }}}
# trans_action_dt {{{
trans_action_dt <- function(dt, ...) {
    act <- list(...)
    if (!length(act)) {
        return(dt)
    }

    new_list <- vector("list", length(act) + 1L)
    n_new <- 1L
    need_sort <- FALSE

    for (i in seq_along(act)) {
        action <- names(act)[[i]]
        content <- act[[i]]

        new1 <- NULL
        if (action == "reset") {
            if (length(content) == 2L) {
                i_idx <- dt$index %iin% as.integer(content[[1L]])
                if (length(i_idx)) set(dt, i_idx, "value", content[[2L]])
            } else if (length(content) >= 3L) {
                # step
                if (length(content) == 4L) {
                    n_grp <- (nrow(dt) - content[[1L]]) %/% content[[4L]]
                    content[[1L]] <- content[[1L]] +
                        c(0L, seq_len(n_grp) * content[[4L]])
                }
                i_idx <- dt$index %iin% as.integer(content[[1L]])
                if (length(i_idx)) {
                    vl <- stri_trans_tolower(dt$value[i_idx])
                    i_hit <- i_idx[vl %iin% stri_trans_tolower(content[[2L]])]
                    if (length(i_hit)) set(dt, i_hit, "value", content[[3L]])
                }
            }
        } else if (action == "offset") {
            # delete original first
            drop <- dt$index %iin%
                as.integer(setdiff(content[[2L]], content[[1L]]))
            if (length(drop)) {
                dt <- dt[-drop]
            }
            dt[
                J(content[[1L]]),
                on = "index",
                `:=`(index = content[[2L]]),
                by = "id"
            ]
            need_sort <- TRUE
        } else if (action == "add") {
            # if no new value is given, assign NA
            if (length(content) == 1L) {
                content[[2L]] <- rep(NA_character_, length(content[[1L]]))
            }
            content[[2L]] <- rep(
                content[[2L]],
                length.out = length(content[[1L]])
            )

            new1 <- dt[
                J(rep(1L, length(content[[1L]]))),
                on = "index",
                allow.cartesian = TRUE
            ][,
                `:=`(
                    index = content[[1L]],
                    field = names2(content[[1L]]),
                    value = content[[2L]]
                ),
                by = "id"
            ]
        } else if (action == "insert") {
            # if no new value is given, assign NA
            if (length(content) == 1L) {
                content[[2]] <- rep(NA_character_, length(content[[1L]]))
            }
            # if no step value is given, assign zero
            if (length(content) == 2L) {
                content[[3L]] <- 0L
            }

            # calculate new index of group rows to insert
            num_grp <- dt[
                index >= content[[1L]][[1L]],
                {
                    if (content[[3L]] == 0L) {
                        num <- 1L
                    } else {
                        num <- .N / content[[3L]] + 1L
                        assert_count(num, .var.name = "step for row insertion")
                    }
                    index <- content[[1L]] +
                        rep(
                            (length(content[[1L]]) + content[[3L]]) *
                                (seq_len(num) - 1L),
                            each = length(content[[1L]])
                        )
                    value <- rep(
                        rep(content[[2L]], length.out = length(content[[1L]])),
                        num
                    )
                    field <- rep(
                        rep(
                            names2(content[[1L]]),
                            length.out = length(content[[1L]])
                        ),
                        num
                    )

                    list(
                        index = 1L,
                        new_index = as.integer(index),
                        new_value = value,
                        new_field = field
                    )
                },
                by = "id"
            ]

            # extract group of groups
            new1 <- dt[num_grp, on = c("id", "index")]
            set(new1, NULL, c("index", "value", "field"), NULL)
            setnames(
                new1,
                c("new_index", "new_field", "new_value"),
                c("index", "field", "value")
            )

            # update index of field left
            dt[
                index >= content[[1L]][[1L]],
                index := {
                    if (content[[3L]] == 0L) {
                        num <- 1L
                    } else {
                        num <- .N / content[[3L]]
                    }

                    as.integer(
                        index +
                            length(content[[1L]]) *
                                rep(
                                    seq_len(num),
                                    each = if (content[[3L]]) {
                                        content[[3L]]
                                    } else {
                                        1L
                                    }
                                )
                    )
                },
                by = "id"
            ]
        } else if (action == "delete") {
            if (length(content) < 2L) {
                drop <- dt$index %iin% as.integer(content[[1L]])
                if (length(drop)) dt <- dt[-drop]
            } else {
                dt <- dt[
                    index < content[[1L]] |
                        (index - content[[1L]]) %% content[[2L]] != 0L
                ]
            }
        }

        if (!is.null(new1) && nrow(new1)) {
            n_new <- n_new + 1L
            new_list[[n_new]] <- new1
            need_sort <- TRUE
        }
    }

    if (n_new > 1L) {
        new_list[[1L]] <- dt
        dt <- rbindlist(new_list[seq_len(n_new)], use.names = TRUE)
    }
    if (need_sort) {
        setorderv(dt, c("id", "index"))
    }
    dt
}
# }}}
# trans_upper_versions {{{
trans_upper_versions <- function(idf, ver, patch = FALSE) {
    # get all versions needed to handle
    all_vers <- standardize_ver(ALL_IDD_VER)
    vers <- all_vers[
        all_vers >= idf$version() & all_vers <= standardize_ver(ver)
    ]

    # remove patch version
    if (length(vers) && !patch) {
        vers <- vers[!duplicated(as.character(vers[, 1:2]))]
    }

    vers
}
# }}}
# trans_fun_names {{{
trans_fun_names <- function(vers) {
    # get corresponding transition function names
    vers <- gsub(".", "", as.character(vers), fixed = TRUE)
    vers[vers == "901"] <- "900"
    vers <- unique(vers)
    funs <- paste0("f", vers[-length(vers)], "t", vers[-1L])
    # only include transition functions available
    funs[funs %in% names(trans_funs)]
}
# }}}
# trans_process_load {{{
trans_process_load <- function(
    new_idf,
    dt,
    empty = TRUE,
    defer_ref = FALSE,
    old_comments = NULL,
    old_ver = NULL
) {
    if (!nrow(dt)) {
        return(new_idf)
    }

    # insert new objects
    added_ids <- trans_load_objects(
        new_idf,
        dt,
        default = FALSE,
        empty = empty,
        defer_ref = defer_ref
    )

    if (is.null(old_comments) || !nrow(old_comments) || !length(added_ids)) {
        return(new_idf)
    }

    # update comments on newly inserted objects
    input <- dt[, list(rleid = .GRP), by = list(object_id = id, class)]
    input[old_comments, on = "object_id", comment := i.comment]

    new_idf_env <- get_priv_env(new_idf)$idf_env()
    idf_state_detach(new_idf_env, "object")
    add_rows <- idf_object_rows(new_idf_env, added_ids, order = "table")
    if (length(add_rows) == nrow(input)) {
        set(new_idf_env$object, add_rows, "comment", input$comment)
    } else {
        ver_from <- if (!is.null(old_ver)) old_ver else new_idf$version()
        warn(
            paste0(
                "Failed to preserve comments of objects involved during transition ",
                "from ",
                ver_from[, 1:2],
                " to ",
                new_idf$version()[, 1:2],
                ". ",
                "Comments of objects below will be removed:\n",
                get_object_info(
                    collapse::ss(new_idf_env$object, add_rows, check = FALSE),
                    c("name", "id"),
                    collapse = "\n"
                )
            ),
            paste0(
                "warning_trans_",
                gsub(".", "", as.character(ver_from), fixed = TRUE),
                "_",
                gsub(".", "", as.character(new_idf$version()), fixed = TRUE)
            )
        )
    }
    idf_state_bump(new_idf_env)

    new_idf
}
# }}}
# trans_table_convert {{{
trans_table_convert <- function(path, ascending = c(TRUE, TRUE)) {
    vars <- fread(path, nrows = 1, header = FALSE)
    val_vars <- lapply(seq.int(vars$V1), function(row) {
        unlist(fread(path, nrows = 1, skip = row))
    })

    # reorder if necessary
    if (any(!ascending) && vars$V1 >= 2L) {
        val_vars <- apply2(val_vars, ascending, function(val, asc) {
            if (!asc) rev(val) else val
        })
    }

    # check consistency between value number specified and found
    num_vals <- viapply(val_vars, length)
    if (any(mismatch <- (num_vals != unlist(vars[, -"V1"])))) {
        invld <- unlist(vars[,
            .SD,
            .SDcols = setdiff(names(vars), "V1")[mismatch]
        ])
        abort(paste0(
            "Number of independent variable values found mismatches with description in header:\n",
            "  #",
            which(mismatch),
            "| ",
            invld,
            " specified in header but ",
            num_vals[mismatch],
            " values found"
        ))
    }

    # get cross joined table
    dt_vars <- do.call(data.table::CJ, rev(val_vars))
    # change column order
    setcolorder(dt_vars, rev(names(dt_vars)))
    # rename columns
    setnames(dt_vars, paste0("var", seq.int(ncol(dt_vars))))

    # read tabular data and change it to one row matrix
    table <- matrix(
        t(as.matrix(fread(path, skip = 1 + num_vals, header = FALSE))),
        nrow = 1L
    )
    # add value column
    dt_vars[, value := as.vector(table)]

    # change row order
    setorderv(dt_vars, setdiff(names(dt_vars), "value"))
}
# }}}

#' Run IDFVersionUpdater to Update Model Versions
#'
#' `version_updater()` is a wrapper of IDFVersionUpdater preprocessor
#' distributed with EnergyPlus. It takes a path of IDF file or an [Idf] object,
#' a target version to update to and a directory to save the new models.
#'
#' An attribute named `errors` is attached which is a list of
#' [ErrFiles][read_err()] that contain all error messages from transition error
#' (.VCpErr) files.
#'
#' @inheritParams transition
#' @param dir The directory to save the new IDF files. If the directory does not
#' exist, it will be created before save. If `NULL`, the directory of input
#' [Idf] object or IDF file will be used. Default: `NULL`.
#' @return An [Idf] object if `keep_all` is `FALSE` or a list of [Idf] objects
#' if `keep_all` is `TRUE`. An attribute named `errors` is attached which
#' contains all error messages from transition error (.VCpErr) files.
#' @author Hongyuan Jia
#' @examples
#' \dontrun{
#' if (any(avail_eplus()) > "7.2") {
#'     # create an empty IDF
#'     idf <- empty_idf("7.2")
#'     idf$save(tempfile(fileext = ".idf"))
#'
#'     # convert it from v7.2 to the latest EnergyPlus installed
#'     updated <- version_updater(idf, max(avail_eplus()))
#'
#'     # convert it from v7.2 to the latest EnergyPlus installed and keep all
#'     # intermediate versions
#'     updated <- version_updater(idf, max(avail_eplus()), keep_all = TRUE)
#'
#'     # see transition error messages
#'     attr(updated, "errors")
#' }
#' }
#' @export
# version_updater {{{
version_updater <- function(idf, ver, dir = NULL, keep_all = FALSE) {
    # parse file
    if (!is_idf(idf)) {
        idf <- read_idf(idf)
    }

    if (length(ver) != 1L || is.na(ver <- convert_to_idd_ver(ver))) {
        abort("'ver' must be a valid EnergyPlus IDD version")
    }

    # save the model to the output dir if necessary
    if (is.null(idf$path()) || !utils::file_test("-f", idf$path())) {
        abort(
            paste0(
                "The Idf object is not created from local file or local file has ",
                "been deleted from disk. Please save Idf using '$save()' before transition."
            ),
            "idf_not_local"
        )
    }

    # stop if unsaved
    if (idf$is_unsaved()) {
        abort(
            "Idf has been modified since read or last saved. Please save Idf using '$save()' before transition."
        )
    }

    if (is.null(dir)) {
        dir <- dirname(idf$path())
    } else if (!dir.exists(dir)) {
        dir.create(dir, recursive = TRUE)
    }

    # skip if input is already at the specified version
    if (idf$version()[, 1:2] == ver[, 1:2]) {
        verbose_info(
            "IDF is already at latest version ",
            ver,
            ". No transition needed."
        )
        if (keep_all) {
            res <- list(idf)
            setattr(res, "names", as.character(idf$version()[, 1L:2L]))
            return(res)
        } else {
            return(idf)
        }
    }

    newer_ep <- avail_eplus()[avail_eplus()[, 1:2] >= ver[, 1:2]]
    if (!length(newer_ep)) {
        abort(paste0("EnergyPlus v", ver, " or newer are not installed."))
    }

    # save the original file with trailing version number
    original <- paste0(
        tools::file_path_sans_ext(basename(idf$path())),
        "V",
        idf$version()[, 1L],
        idf$version()[, 2L],
        "0.idf"
    )
    # clone original
    idf <- idf$clone(TRUE)
    idf$save(file.path(dir, original), overwrite = TRUE)

    # get upper versions toward target version
    vers <- trans_upper_versions(idf, ver)

    # get transition executable names
    exe <- if (is_windows()) ".exe" else NULL
    from <- vers[-length(vers)]
    to <- vers[-1L]
    trans_exe <- paste0(
        "Transition-",
        "V",
        from[, 1L],
        "-",
        from[, 2L],
        "-0",
        "-to-",
        "V",
        to[, 1L],
        "-",
        to[, 2L],
        "-0",
        exe
    )

    # results
    models <- vector("list", 1L + length(to))
    names(models) <- as.character(c(idf$version()[, 1:2], to[, 1:2]))

    # paths
    paths <- character(1L + length(to))
    names(paths) <- names(models)

    # errors
    errors <- vector("list", 1L + length(to))
    names(errors) <- names(models)

    # avoid to use IDFVersionUpdater v9.0 as there are fatal errors
    if (length(newer_ep[newer_ep[, 1:2] != "9.0"])) {
        newer_ep <- newer_ep[newer_ep[, 1:2] != "9.0"]
    }

    # NOTE: From EnergyPlus v23.1, the supported oldest version for transition
    # is v9.0. Should check if transitions below v9.0 are needed. If so, check
    # if there is an installed EnergyPlus version lower than v23.1 and use
    # transition executable from there when applicable.
    #
    # get the version updater from the latest version
    path_updater <- file.path(
        eplus_config(max(newer_ep))$dir,
        "PreProcess/IDFVersionUpdater"
    )
    path_updater <- rep(path_updater, length(trans_exe))

    # check if there are available EnergyPlus < v23.1
    if (
        any(vers < "9.0") &&
            max(newer_ep) >= "23.1" &&
            any(
                is_lower_ep <- avail_eplus() > max(vers[vers < "9.0"]) &
                    avail_eplus() < "23.1"
            )
    ) {
        lower_ep <- avail_eplus()[is_lower_ep]
        # avoid to use IDFVersionUpdater v9.0 as there are fatal errors
        if (length(lower_ep[lower_ep[, 1:2] != "9.0"])) {
            lower_ep <- lower_ep[lower_ep[, 1:2] != "9.0"]
        }

        path_updater[to <= "9.0"] <- file.path(
            eplus_config(max(lower_ep))$dir,
            "PreProcess/IDFVersionUpdater"
        )
    }
    names(path_updater) <- as.character(to)

    while (idf$version()[, 1:2] != max(to)[, 1:2]) {
        # restore paths
        paths[names(paths) == as.character(idf$version()[, 1:2])] <- idf$path()

        # restore models
        models[names(models) == as.character(idf$version()[, 1:2])] <- list(idf)

        current_exe <- trans_exe[from[, 1:2] == idf$version()[, 1:2]]
        toward <- to[from[, 1:2] == idf$version()[, 1:2]]
        updater <- path_updater[names(path_updater) == as.character(toward)]

        verbose_info(
            "IDFVersionUpdater: ",
            normalizePath(updater, mustWork = FALSE)
        )
        verbose_info(
            "Input file: ",
            idf$path(),
            "\n",
            " From  Ver: ",
            idf$version(),
            "\n",
            "Toward Ver: ",
            toward
        )

        trans_path <- file.path(updater, current_exe)

        if (!file.exists(trans_path)) {
            abort(paste0(
                "Transition executable ",
                surround(trans_path),
                " does not exist."
            ))
        }

        job <- tryCatch(
            processx::run(trans_path, idf$path(), wd = updater),
            error = function(e) {
                if (grepl("System command error", conditionMessage(e))) {
                    abort(paste0(
                        "Failed to update file ",
                        idf$path(),
                        " from V",
                        idf$version(),
                        " to V",
                        toward,
                        ":\n",
                        conditionMessage(e)
                    ))
                } else {
                    stop(e)
                }
            }
        )

        if (job$status != 0L) {
            abort(paste0(
                "Failed to update file ",
                idf$path(),
                " from V",
                idf$version(),
                " to V",
                toward,
                "."
            ))
        }

        verbose_info("[", idf$version(), " --> ", toward, "] SUCCEEDED.\n")

        # delete the new IDF file with old name since there is another new IDF file
        # with ".idfold" extenstion
        unlink(idf$path(), force = TRUE)

        # read error file
        path_err <- paste0(tools::file_path_sans_ext(idf$path()), ".VCpErr")
        # in case VersionUpdater crashed
        if (!file.exists(path_err)) {
            err <- data.table()
        } else {
            err <- read_err(path_err)
            # remove VCpErr file generated
            unlink(path_err, force = TRUE)
        }

        # rename the old file
        file.rename(
            paste0(tools::file_path_sans_ext(idf$path()), ".idfold"),
            idf$path()
        )

        # name of the new file
        path_new <- paste0(tools::file_path_sans_ext(idf$path()), ".idfnew")
        # replace the old Idf object
        idf <- read_idf(path_new)

        # resave using eplusr
        new_name <- paste0(
            stri_sub(tools::file_path_sans_ext(path_new), to = -4L),
            toward[, 1L],
            toward[, 2L],
            "0.idf"
        )
        idf$save(new_name, overwrite = TRUE)
        # rename the orignal new file
        unlink(path_new, force = TRUE)

        # remove log file generated
        unlink(
            file.path(
                path_updater,
                c("fort.6", "Energy+.ini", "Transition.audit")
            ),
            force = TRUE,
            expand = FALSE
        )

        # restore paths
        paths[names(paths) == as.character(idf$version()[, 1:2])] <- idf$path()

        # restore models
        models[names(models) == as.character(idf$version()[, 1:2])] <- list(idf)

        # restore errors
        errors[names(errors) == as.character(idf$version()[, 1:2])] <- list(err)
    }

    if (!keep_all) {
        unlink(paths[-length(paths)], force = TRUE)
        models <- models[[length(models)]]
    }

    attr(models, "errors") <- errors
    models
}
# }}}

# vim: set fdm=marker:
