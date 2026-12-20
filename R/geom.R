#' @importFrom R6 R6Class
#' @include impl-idf.R
NULL

#' Modify and Visualize an EnergyPlus Model Geometry
#'
#' `IdfGeometry` is an abstraction of a collection of geometry in an [Idf]. It
#' provides more detailed methods to query geometry properties and update
#' geometry vertices. The legacy [rgl](https://cran.r-project.org/package=rgl)-based
#' 3D `$view()` method is deprecated and will delegate to the standalone
#' companion package `eplusviz` in eplusr 0.20.0.
#'
#' @importFrom R6 R6Class
#' @docType class
#' @name IdfGeometry
#' @seealso [Idf] class
#' @author Hongyuan Jia
NULL

# idf_geometry {{{
#' Create an `IdfGeometry` object
#'
#' @param parent A path to an IDF file or an [Idf] object.
#'
#' @param object A character vector of valid names or an integer
#'        vector of valid IDs of objects to extract. If `NULL`, all
#'        objects in geometry classes will be extracted.
#'
#' @return An `IdfGeometry` object.
#'
#' @name IdfGeometry
#' @export
idf_geometry <- function(parent, object = NULL) {
    IdfGeometry$new(parent, object)
}
# }}}

# IdfGeometry {{{
#' @export
IdfGeometry <- R6Class(
    "IdfGeometry",
    cloneable = FALSE,
    public = list(
        # initialize {{{
        #' @description
        #' Create an `IdfGeometry` object
        #'
        #' @param parent A path to an IDF file or an [Idf] object.
        #'
        #' @param object A character vector of valid names or an integer
        #'        vector of valid IDs of objects to extract. If `NULL`, all
        #'        objects in geometry classes will be extracted.
        #'
        #' @return An `IdfGeometry` object.
        #'
        #' @examples
        #' \dontrun{
        #' # example model shipped with eplusr from EnergyPlus v8.8
        #' path_idf <- system.file("extdata/1ZoneUncontrolled.idf", package = "eplusr") # v8.8
        #'
        #' # create from an Idf object
        #' idf <- read_idf(path_idf, use_idd(8.8, "auto"))
        #' geom <- idf$geometry()
        #' geom <- IdfGeometry$new(idf)
        #'
        #' # create from an IDF file
        #' geom <- idf_geometry(path_idf)
        #' geom <- IdfGeometry$new(path_idf)
        #' }
        initialize = function(parent, object = NULL) {
            if (!is_idf(parent)) {
                parent <- read_idf(parent)
            }
            private$m_parent <- parent

            # resolve geom_class once when subsetting objects
            gc <- if (is.null(object)) {
                NULL
            } else {
                get_geom_class(private$m_parent, object)
            }

            # extract geometry surfaces
            private$m_geoms <- extract_geom(
                private$m_parent,
                object,
                geom_class = gc
            )

            # init log env
            private$m_log <- new.env(hash = FALSE, parent = emptyenv())

            # log input object
            if (!is.null(object)) {
                private$m_log$object <- gc$id
            }

            # add a uuid
            private$m_log$uuid <- unique_id()

            # log parent data
            private$log_parent_uuid()
            private$log_parent_order()
            private$log_geom_class()
            private$log_extra_geom_ids()
        },
        # }}}

        # parent {{{
        #' @description
        #' Get parent [Idf] object
        #'
        #' @details
        #' `$parent()` returns the parent [Idf] object of current `IdfGeometry`
        #' object.
        #'
        #' @return An [Idf] object.
        #'
        #' @examples
        #' \dontrun{
        #' geom$parent()
        #' }
        parent = function() {
            idfgeom_parent(self, private)
        },
        # }}}

        # rules {{{
        #' @description
        #' Get global geometry rules
        #'
        #' @details
        #' `$rules()` returns global geometry rules.
        #'
        #' @return An [Idf] object.
        #'
        #' @examples
        #' \dontrun{
        #' geom$rules()
        #' }
        rules = function() {
            idfgeom_rules(self, private)
        },
        # }}}

        # uuid {{{
        #' @description
        #' Get geometry revision UUID
        #'
        #' @details
        #' `$uuid()` returns a single string identifying the current revision of
        #' extracted geometry data. Before returning, it checks whether geometry
        #' objects in the parent [Idf] have changed and synchronizes the cached
        #' geometry accordingly:
        #'
        #' * Adding, modifying, or deleting geometry-related objects in the
        #'   parent [Idf] (including `Building`, `GlobalGeometryRules`, zones,
        #'   spaces, surfaces, subsurfaces, shadings, and daylighting reference
        #'   points) rotates `$uuid()`.
        #' * Editing non-geometry objects in the parent [Idf] (such as
        #'   `Material`, `Schedule`, or `Output:Variable`) leaves `$uuid()`
        #'   unchanged without triggering geometry re-extraction.
        #' * Calling geometry-mutating methods on `IdfGeometry` (`$coord_system()`,
        #'   `$convert()`, `$round_digits()`) also rotates `$uuid()`.
        #'
        #' @return A single string.
        #'
        #' @examples
        #' \dontrun{
        #' geom$uuid()
        #' }
        uuid = function() {
            idfgeom_uuid(self, private)
        },
        # }}}

        # as_list {{{
        #' @description
        #' Export geometry data as a read-only named list
        #'
        #' @details
        #' `$as_list()` synchronizes with the parent [Idf] and returns an
        #' isolated deep copy of all extracted geometry tables and metadata,
        #' optionally transformed to a requested coordinate system and filtered
        #' by component type, zone, space, or surface.
        #'
        #' `$as_list()` is strictly read-only: it never modifies the parent
        #' [Idf] (including `GlobalGeometryRules` or vertex fields) or internal
        #' `IdfGeometry` state, and mutating any returned `data.table` in place
        #' does not affect subsequent calls.
        #'
        #' @param coord_system A single string specifying the coordinate system
        #'        for exported vertices and `rules`, or `NULL` to keep the
        #'        model's current coordinate system unchanged. Possible values
        #'        are `"world"` (default), `"absolute"` (normalized to
        #'        `"world"`), `"relative"`, and `NULL`.
        #'
        #' @param type A character vector specifying which geometry components
        #'        to include. Possible values are `"all"` (default) or any
        #'        subset of `"floor"`, `"wall"`, `"roof"`, `"window"`,
        #'        `"door"`, `"shading"`, and `"daylighting"` (including
        #'        `character(0)`).
        #'
        #' @param zone A character vector of zone names (case-insensitive) or an
        #'        integer vector of zone IDs used to filter geometry. Default:
        #'        `NULL` (no filtering).
        #'
        #' @param space A character vector of space names (case-insensitive) or
        #'        an integer vector of space IDs used to filter geometry.
        #'        Default: `NULL` (no filtering).
        #'
        #' @param surface A character vector of surface, subsurface, or shading
        #'        names (case-insensitive) or an integer vector of their IDs
        #'        used to filter geometry. Default: `NULL` (no filtering).
        #'
        #' @return A named `list` of 9 elements:
        #'
        #' * `rules`: A named list of 5 global geometry rules matching the
        #'   exported coordinate system.
        #' * `building`: A named list of 3 elements (`id`, `name`, `north_axis`).
        #' * `zone`: A [data.table::data.table()] of zone transformations
        #'   (`id`, `name`, `x`, `y`, `z`, `dir_relative_north`).
        #' * `space`: A [data.table::data.table()] of spaces (`id`, `name`,
        #'   `type`, `zone`).
        #' * `surface`: A [data.table::data.table()] of building surfaces.
        #' * `subsurface`: A [data.table::data.table()] of fenestration
        #'   subsurfaces, always including normalized `zone_name` and
        #'   `space_name` columns.
        #' * `shading`: A [data.table::data.table()] of shading surfaces,
        #'   always including normalized `zone_name` and `space_name` columns
        #'   (`NA_character_` for standalone site or building shadings).
        #' * `daylighting_point`: A [data.table::data.table()] of daylighting
        #'   reference points (`id`, `name`, `class`, `zone_name`).
        #' * `vertices`: A [data.table::data.table()] of vertices (`id`,
        #'   `index`, `x`, `y`, `z`) aligned to `coord_system` and filtered to
        #'   the exported components.
        #'
        #' @examples
        #' \dontrun{
        #' geom$as_list()
        #' geom$as_list(coord_system = "relative", type = c("wall", "window"))
        #' }
        as_list = function(
            coord_system = "world",
            type = "all",
            zone = NULL,
            space = NULL,
            surface = NULL
        ) {
            idfgeom_as_list(
                self,
                private,
                coord_system = coord_system,
                type = type,
                zone = zone,
                space = space,
                surface = surface
            )
        },
        # }}}

        # convert {{{
        #' @description
        #' Convert simple geometry objects
        #'
        #' @details
        #' EnergyPlus provides several classes that allow for simplified entry
        #' of geometries, such as `Wall:Exterior`, `Window` and etc.
        #' `$convert()` will generate detailed vertices from simplified geometry
        #' specifications and replace the original object with its corresponding
        #' detailed class, including:
        #'
        #' * `BuildingSurface:Detailed`
        #' * `FenestrationSurface:Detailed`
        #' * `Shading:Site:Detailed`
        #' * `Shading:Building:Detailed`
        #' * `Shading:Zone:Detailed`
        #'
        #' @param type A character vector giving what types of simplified
        #'        geometries should be converted. Should be a subset of
        #'        `"surface"`, `"subsurface"` and `"shading"`. Default is set to
        #'        all of them.
        #'
        #' @return The modified [Idf] object.
        #'
        #' @examples
        #' \dontrun{
        #' geom$convert()
        #' }
        convert = function(type = c("surface", "subsurface", "shading")) {
            idfgeom_convert(self, private, type)
        },
        # }}}

        # coord_system {{{
        #' @description
        #' Convert vertices to specified coordinate systems
        #'
        #' @details
        #' `$coord_system()` converts all vertices of geometries into specified
        #' coordinate systems, e.g. from world to relative, and vice versa.
        #' Besides, it also updates the `GlobalGeometryRules` in parent [Idf]
        #' accordingly.
        #'
        #' @param detailed,simple,daylighting A string specifying the coordinate
        #'        system for detailed geometries, simple (rectangular surface)
        #'        geometries, and daylighting reference points. Should be one of
        #'        `"relative"`, `"world"` and `"absolute"`. `"absolute"` is the
        #'        same as `"world"` and converted to it.
        #'
        #' @return The modified [Idf] object.
        #'
        #' @examples
        #' \dontrun{
        #' geom$coord_system("world", "world", "world")
        #' }
        coord_system = function(
            detailed = NULL,
            simple = NULL,
            daylighting = NULL
        ) {
            idfgeom_coord_system(self, private, detailed, simple, daylighting)
        },
        # }}}

        # round_digits {{{
        #' @description
        #' Round digits on geometry vertices
        #'
        #' @details
        #' `$round_digits()` performs number rounding on vertices of detailed
        #' geometry object vertices, e.g. `BuildingSurface:Detailed`,
        #' `FenestrationSurface:Detailed` and etc.
        #'
        #' `$round_digits()` may be useful for clean up IDF files generated
        #' using OpenStudio which often gives vertices with long trailing
        #' digits.
        #'
        #' @param digits An integer giving the number of decimal places to be
        #'        used. Default: `4`.
        #'
        #' @return The modified [Idf] object.
        #'
        #' @examples
        #' \dontrun{
        #' geom$round_digits()
        #' }
        round_digits = function(digits = 4L) {
            idfgeom_round_digits(self, private, digits)
        },
        # }}}

        # area {{{
        #' @description
        #' Get area
        #'
        #' @details
        #' `$area()` returns the area of surfaces in square meters.
        #'
        #' @param class A character vector of valid geometry class names.
        #'        Default: `NULL`.
        #'
        #' @param object A character vector of valid names or an integer
        #'        vector of valid IDs of targeting objects.
        #'        Default: `NULL`.
        #'
        #' @param net If `TRUE`, the gross area is returned. If `FALSE`, the net
        #'        area is returned. Default: `FALSE`.
        #'
        #' @return A [data.table::data.table()] of 6 columns:
        #'
        #' * `id`: Integer type. Object IDs.
        #' * `name`: Character type. Object names.
        #' * `class`: Character type. Class names.
        #' * `zone`: Character type. Zone names that specified objects belong to.
        #' * `space`: Character type. Space names that specified objects belong to.
        #' * `type`: Character type. Surface types.
        #' * `area`: Numeric type. Surface Area in m2.
        #'
        #' @examples
        #' \dontrun{
        #' geom$area()
        #' }
        area = function(class = NULL, object = NULL, net = FALSE) {
            idfgeom_area(self, private, class, object, net)
        },
        # }}}

        # azimuth {{{
        #' @description
        #' Get azimuth
        #'
        #' @details
        #' `$azimuth()` returns the azimuth of surfaces in degree.
        #'
        #' @param class A character vector of valid geometry class names.
        #'        Default: `NULL`.
        #'
        #' @param object A character vector of valid names or an integer
        #'        vector of valid IDs of targeting objects.
        #'        Default: `NULL`.
        #'
        #' @return A [data.table::data.table()] of 6 columns:
        #'
        #' * `id`: Integer type. Object IDs.
        #' * `name`: Character type. Object names.
        #' * `class`: Character type. Class names.
        #' * `zone`: Character type. Zone names that specified objects belong to.
        #' * `space`: Character type. Space names that specified objects belong to.
        #' * `type`: Character type. Surface types.
        #' * `azimuth`: Numeric type. Azimuth in degree.
        #'
        #' @examples
        #' \dontrun{
        #' geom$azimuth()
        #' }
        azimuth = function(class = NULL, object = NULL) {
            idfgeom_azimuth(self, private, class, object)
        },
        # }}}

        # tilt {{{
        #' @description
        #' Get tilt
        #'
        #' @details
        #' `$tilt()` returns the tilt of surfaces in degree.
        #'
        #' @param class A character vector of valid geometry class names.
        #'        Default: `NULL`.
        #'
        #' @param object A character vector of valid names or an integer
        #'        vector of valid IDs of targeting objects.
        #'        Default: `NULL`.
        #'
        #' @return A [data.table::data.table()] of 6 columns:
        #'
        #' * `id`: Integer type. Object IDs.
        #' * `name`: Character type. Object names.
        #' * `class`: Character type. Class names.
        #' * `zone`: Character type. Zone names that specified objects belong to.
        #' * `space`: Character type. Space names that specified objects belong to.
        #' * `type`: Character type. Surface types.
        #' * `tilt`: Numeric type. Azimuth in degree.
        #'
        #' @examples
        #' \dontrun{
        #' geom$tilt()
        #' }
        tilt = function(class = NULL, object = NULL) {
            idfgeom_tilt(self, private, class, object)
        },
        # }}}

        # view {{{
        #' @description
        #' View 3D geometry (legacy `rgl` backend deprecated)
        #'
        #' @details
        #' **Deprecated legacy backend**: The current
        #' [rgl](https://cran.r-project.org/package=rgl)-based 3D viewer and
        #' [IdfViewer] are deprecated and will be removed in eplusr 0.20.0.
        #' Interactive 3D Geometry Inspection, Result Mapping, and Results
        #' Explorer are moving to the standalone companion package `eplusviz`,
        #' and `IdfGeometry$view()` will delegate to `eplusviz` in eplusr
        #' 0.20.0.
        #'
        #' In eplusr 0.19.0, `$view()` continues to use the
        #' [rgl](https://cran.r-project.org/package=rgl) package to visualize
        #' the IDF geometry in 3D in a similar way as
        #' [OpenStudio](https://openstudio.net/), and returns an [IdfViewer]
        #' object which can be used to further tweak the viewer scene.
        #'
        #' In the rgl window, you can control the view using your mouse:
        #'
        #' * Left button: Trackball
        #' * Right button: Pan
        #' * Middle button: Field-of-view (FOV). '0' means orthographic
        #'   projection.
        #' * Wheel: Zoom
        #'
        #' For more detailed control on the scene, see [IdfViewer].
        #'
        #' @param new If `TRUE`, a new rgl window will be open using
        #'        [rgl::open3d()]. If `FALSE`, existing rgl window will be
        #'        reused if possible. Default: `FALSE`.
        #'
        #' @param render_by A single string specifying the way of rendering the
        #'        geometry. Possible values are:
        #'
        #' * `"surface_type"`: Default. Render the model by surface type model.
        #'   Walls, roofs, windows, doors, floors, and shading surfaces will
        #'   have unique colors.
        #' * `"boundary"`: Render the model by outside boundary condition. Only
        #'   surfaces that have boundary conditions will be rendered with a
        #'   color. All other surfaces will be white.
        #' * `"construction"`: Render the model by surface constructions.
        #' * `"zone"`: Render the model by zones assigned.
        #' * `"space"`: Render the model by spaces assigned.
        #' * `"normal"`: Render the model by surface normal. The outside face of
        #'   a heat transfer face will be rendered as white and the inside face
        #'   will be rendered as red.
        #'
        #' @param axis If `TRUE`, the X, Y and Z axes will be drawn at the
        #'        global origin. Default: `TRUE`.
        #'
        #' @param wireframe If `TRUE`, the wireframe of each surface will be
        #'        shown. Default: `TRUE`.
        #'
        #' @param x_ray If `TRUE`, all surfaces will be rendered translucently.
        #'        Default: `FALSE`.
        #'
        #' @return An [IdfViewer] object
        #'
        #' @examples
        #' \dontrun{
        #' idf$view()
        #' idf$view(render_by = "zone")
        #' idf$view(new = TRUE, render_by = "construction")
        #' }
        view = function(
            new = FALSE,
            render_by = "surface_type",
            wireframe = TRUE,
            x_ray = FALSE,
            axis = TRUE
        ) {
            idfgeom_view(
                self,
                private,
                new = new,
                render_by = render_by,
                axis = axis,
                wireframe = wireframe,
                x_ray = x_ray
            )
        },
        # }}}

        # print {{{
        #' @description
        #' Print an `IdfGeometry` object
        #'
        #' @return The `IdfGeometry` itself, invisibly.
        #'
        #' @examples
        #' \dontrun{
        #' geom$print()
        #' }
        print = function() {
            idfgeom_print(self, private)
        }
        # }}}

        # TODO: set_wwr
        # TODO: rotate
        # TODO: scale
        # TODO: match
        # TODO: intersect
        # TODO: translate
        # TODO: building
        # TODO: zone
        # TODO: surface
        # TODO: subsurface
        # TODO: shading
        # TODO: daylighting_point
    ),

    private = list(
        m_parent = NULL,
        m_geoms = NULL,
        m_viewer = NULL,
        m_log = NULL,

        # PRIVATE FUNCTIONS {{{
        log_new_uuid = function() log_new_uuid(private$m_log),

        parent_uuid = function() get_priv_env(private$m_parent)$uuid(),
        log_parent_uuid = function() {
            private$m_log$parent_uuid <- get_priv_env(private$m_parent)$uuid()
        },
        cached_parent_uuid = function() private$m_log$parent_uuid,

        parent_order = function() get_priv_env(private$m_parent)$m_log$order,
        log_parent_order = function() {
            private$m_log$parent_order <- as_idf_order(
                get_priv_env(private$m_parent)$m_log$order
            )
        },
        cached_parent_order = function() private$m_log$parent_order,

        geom_class = function() {
            # find current geometry objects directly via class_id without full-IDF merge
            priv <- get_priv_env(private$m_parent)
            idd_env <- priv$idd_env()
            idf_env <- priv$idf_env()

            grp_dt <- idd_env$group
            cls_dt <- idd_env$class
            obj_dt <- idf_env$object

            gids <- .subset2(grp_dt, "group_id")[collapse::fmatch(
                c("Thermal Zones and Surfaces", "Daylighting"),
                .subset2(grp_dt, "group_name")
            )]
            gids <- gids[collapse::whichNA(gids, invert = TRUE)]
            if (!length(gids)) {
                return(data.table())
            }

            c_gid <- .subset2(cls_dt, "group_id")
            c_cid <- .subset2(cls_dt, "class_id")
            c_nm <- .subset2(cls_dt, "class_name")
            obj_cids <- .subset2(obj_dt, "class_id")

            # match baseline private$m_parent$is_valid_group(grp): return empty
            # data.table() if neither geometry group has any objects in the IDF
            grp_cids <- c_cid[c_gid %iin% gids]
            if (!length(grp_cids) || !length(obj_cids %iin% grp_cids)) {
                return(data.table())
            }

            extra_cids <- c_cid[collapse::fmatch(
                c("Building", "GlobalGeometryRules"),
                c_nm
            )]
            extra_cids <- extra_cids[collapse::whichNA(
                extra_cids,
                invert = TRUE
            )]
            cand_rows <- collapse::funique(c(
                which(c_cid %in% extra_cids),
                which(c_gid %in% gids)
            ))
            if (!length(cand_rows)) {
                return(data.table())
            }

            # pre-filter candidate class names by type before scanning objects
            cand_nm <- c_nm[cand_rows]
            parts <- stri_split_fixed(cand_nm, ":", n = 3L, simplify = TRUE)
            tp <- parts[, 1L]
            keep_c <- tp %iin%
                c(
                    "Building",
                    "GlobalGeometryRules",
                    "Zone",
                    "Space",
                    "BuildingSurface",
                    "Wall",
                    "RoofCeiling",
                    "Floor",
                    "Roof",
                    "Ceiling",
                    "FenestrationSurface",
                    "Window",
                    "Door",
                    "GlazedDoor",
                    "Shading",
                    "Daylighting"
                )
            if (!length(keep_c)) {
                return(data.table(
                    class_name = character(0L),
                    object_id = integer(0L),
                    object_name = character(0L),
                    type = character(0L),
                    subtype = character(0L),
                    misc = character(0L)
                ))
            }

            keep_cids <- c_cid[cand_rows[keep_c]]
            o_rows <- obj_cids %iin% keep_cids
            if (!length(o_rows)) {
                return(data.table(
                    class_name = character(0L),
                    object_id = integer(0L),
                    object_name = character(0L),
                    type = character(0L),
                    subtype = character(0L),
                    misc = character(0L)
                ))
            }

            m <- collapse::fmatch(obj_cids[o_rows], keep_cids)
            if (length(m) > 1L && is.unsorted(m)) {
                ord <- collapse::radixorder(m, o_rows)
                o_rows <- o_rows[ord]
                m <- m[ord]
            }
            data.table(
                class_name = cand_nm[keep_c][m],
                object_id = .subset2(obj_dt, "object_id")[o_rows],
                object_name = .subset2(obj_dt, "object_name")[o_rows],
                type = tp[keep_c][m],
                subtype = parts[keep_c, 2L][m],
                misc = parts[keep_c, 3L][m]
            )
        },
        log_geom_class = function() {
            private$m_log$geom_class <- private$geom_class()
        },
        cached_geom_class = function() private$m_log$geom_class,

        extra_geom_ids = function() {
            priv <- get_priv_env(private$m_parent)
            idd_env <- priv$idd_env()
            idf_env <- priv$idf_env()
            cls_dt <- idd_env$class
            obj_dt <- idf_env$object
            extra_cids <- .subset2(cls_dt, "class_id")[collapse::fmatch(
                c("Building", "GlobalGeometryRules"),
                .subset2(cls_dt, "class_name")
            )]
            extra_cids <- extra_cids[collapse::whichNA(
                extra_cids,
                invert = TRUE
            )]
            if (!length(extra_cids)) {
                return(integer(0L))
            }
            rows <- .subset2(obj_dt, "class_id") %iin% extra_cids
            if (!length(rows)) {
                return(integer(0L))
            }
            .subset2(obj_dt, "object_id")[rows]
        },
        log_extra_geom_ids = function() {
            private$m_log$extra_geom_ids <- private$extra_geom_ids()
        },
        cached_extra_geom_ids = function() private$m_log$extra_geom_ids,

        # dynamic update data when parent IDF has been changed
        geoms = function() {
            if (private$parent_uuid() == private$cached_parent_uuid()) {
                return(private$m_geoms)
            }

            # find out objects that have been changed
            changed_ids <- log_order_diff_ids(
                private$parent_order(),
                private$cached_parent_order()
            )

            # should re-extract geometry
            cur_geom_class <- private$geom_class()
            cur_extra_ids <- private$extra_geom_ids()
            geom_ids <- c(
                cur_geom_class$object_id,
                private$cached_geom_class()$object_id,
                cur_extra_ids,
                private$cached_extra_geom_ids()
            )
            if (any(changed_ids %in% geom_ids)) {
                private$m_geoms <- extract_geom(
                    private$m_parent,
                    private$m_log$object
                )

                # rotate geometry revision uuid on actual geometry change
                private$log_new_uuid()

                # log parent data
                private$log_parent_uuid()
                private$log_parent_order()
                private$m_log$geom_class <- cur_geom_class
                private$m_log$extra_geom_ids <- cur_extra_ids
            } else {
                # non-geometry parent edit: refresh cached parent state without re-extracting or rotating uuid
                private$log_parent_uuid()
                private$log_parent_order()
            }

            private$m_geoms
        }
        # }}}
    )
)
# }}}

# idfgeom_parent {{{
idfgeom_parent <- function(self, private) {
    private$m_parent
}
# }}}
# idfgeom_rules {{{
idfgeom_rules <- function(self, private) {
    private$geoms()$rules
}
# }}}
# idfgeom_uuid {{{
idfgeom_uuid <- function(self, private) {
    private$geoms()
    private$m_log$uuid
}
# }}}
# idfgeom_as_list {{{
idfgeom_as_list <- function(
    self,
    private,
    coord_system = "world",
    type = "all",
    zone = NULL,
    space = NULL,
    surface = NULL
) {
    assert_choice(
        coord_system,
        c("world", "absolute", "relative"),
        null.ok = TRUE
    )
    if (!is.null(coord_system) && coord_system == "absolute") {
        coord_system <- "world"
    }

    geoms <- copy_list(private$geoms())

    if (!is.null(coord_system)) {
        geoms <- align_coord_system(
            geoms,
            coord_system,
            coord_system,
            coord_system
        )
    }

    # enrich subsurface/shading with zone_name & space_name and enforce typed 0-row schemas before subsetting
    geoms <- normalize_geom_list(geoms, enrich = TRUE)

    geoms <- subset_geom(
        geoms,
        type = type,
        zone = zone,
        surface = surface,
        space = space
    )

    normalize_geom_list(geoms, enrich = FALSE)
}
# }}}
# idfgeom_coord_system {{{
idfgeom_coord_system <- function(
    self,
    private,
    detailed = NULL,
    simple = NULL,
    daylighting = NULL
) {
    if (is.null(detailed) && is.null(simple) && is.null(daylighting)) {
        return(self)
    }

    assert_choice(detailed, c("world", "absolute", "relative"), null.ok = TRUE)
    assert_choice(simple, c("world", "absolute", "relative"), null.ok = TRUE)
    assert_choice(
        daylighting,
        c("world", "absolute", "relative"),
        null.ok = TRUE
    )

    if (!is.null(detailed) && detailed == "absolute") {
        detailed <- "world"
    }
    if (!is.null(simple) && simple == "absolute") {
        simple <- "world"
    }
    if (!is.null(daylighting) && daylighting == "absolute") {
        daylighting <- "world"
    }

    rules <- private$geoms()$rules

    private$m_geoms <- align_coord_system(
        private$geoms(),
        detailed,
        simple,
        daylighting
    )

    # update the global geometry rules if exists, otherwise add one
    if (!private$m_parent$is_valid_class("GlobalGeometryRules")) {
        ggr <- private$m_parent$add(
            GlobalGeometryRules = private$m_geoms$rules
        )[[1L]]
    } else {
        ggr <- private$m_parent$set(
            GlobalGeometryRules := private$m_geoms$rules
        )[[1L]]
    }
    val <- standardize_idf_value(
        get_priv_env(private$m_parent)$idd_env(),
        get_priv_env(private$m_parent)$idf_env(),
        get_idf_value(
            get_priv_env(private$m_parent)$idd_env(),
            get_priv_env(private$m_parent)$idf_env(),
            object = ggr$id()
        ),
        "choice"
    )
    idf_env <- get_priv_env(private$m_parent)$idf_env()
    idf_state_detach(idf_env, "value", preserve_cache = TRUE)
    m_v <- idf_value_id_rows(idf_env, val$value_id)
    ok_v <- collapse::whichNA(m_v, invert = TRUE)
    if (length(ok_v)) {
        set(idf_env$value, m_v[ok_v], "value_chr", val$value_chr[ok_v])
    }
    idf_state_commit(
        idf_env,
        log = get_priv_env(private$m_parent)$m_log,
        action = "modify",
        modified = ggr$id(),
        structural = FALSE,
        name_changed = FALSE,
        dirty_oids = ggr$id()
    )

    # update vertices of detailed geometries
    if (rules$coordinate_system != private$m_geoms$rules$coordinate_system) {
        meta <- rbindlist(list(
            if (nrow(private$m_geoms$surface)) {
                fast_subset(private$m_geoms$surface, c("id", "class"))
            },
            if (nrow(private$m_geoms$subsurface)) {
                fast_subset(private$m_geoms$subsurface, c("id", "class"))
            },
            if (nrow(private$m_geoms$shading)) {
                fast_subset(private$m_geoms$shading, c("id", "class"))
            }
        ))
        set_geom_vertices(
            private$m_parent,
            list(meta = meta, vertices = private$m_geoms$vertices)
        )
    }

    # add a uuid
    private$log_new_uuid()

    # log parent data
    private$log_parent_uuid()
    private$log_parent_order()
    private$log_geom_class()
    private$log_extra_geom_ids()

    self
}
# }}}
# idfgeom_convert {{{
idfgeom_convert <- function(
    self,
    private,
    type = c("surface", "subsurface", "shading")
) {
    conv <- convert_geom(private$m_parent, private$geoms(), type = type)
    private$m_parent <- conv$idf

    # update geometry data
    # originally store whole IDF geometry data
    if (!length(private$m_log$object)) {
        private$m_geoms <- extract_geom(private$m_parent)
        # originally store a subset of IDF geometry data
    } else {
        id <- conv$map[
            J(private$m_log$object),
            on = "ori_id",
            nomatch = NULL,
            new_id
        ]
        if (!length(id)) {
            id <- NULL
        }
        private$m_geoms <- extract_geom(private$m_parent, id)
        private$m_log$object <- id
    }

    # add a uuid
    private$log_new_uuid()

    # log parent data
    private$log_parent_uuid()
    private$log_parent_order()
    private$log_geom_class()
    private$log_extra_geom_ids()

    # store the mapping as an attribute
    setattr(private$m_parent, "mapping", conv$map)

    invisible(private$m_parent)
}
# }}}
# idfgeom_round_digits {{{
idfgeom_round_digits <- function(self, private, digits = 4L) {
    assert_count(digits)
    geoms <- private$geoms()

    zone <- data.table()
    origin <- data.table()
    if (nrow(geoms$zone)) {
        zone <- data.table(id = geoms$zone$id, class = "Zone")
        origin <- geoms$zone[, .SD, .SDcols = c("id", "x", "y", "z")]
        set(origin, NULL, "index", 1L)
    }

    check_empty <- function(dt) if (!nrow(dt)) data.table() else dt
    meta <- rbindlist(list(
        zone,
        check_empty(fast_subset(geoms$surface, c("id", "class"))),
        check_empty(fast_subset(geoms$subsurface, c("id", "class"))),
        check_empty(fast_subset(geoms$shading, c("id", "class")))
    ))

    vert <- rbindlist(list(geoms$vertices, origin), use.names = TRUE)
    set_geom_vertices(
        private$m_parent,
        list(meta = meta, vertices = vert),
        digits = digits
    )

    # keep cached m_geoms in sync with the rounded values committed to parent
    if (nrow(geoms$zone)) {
        set(geoms$zone, NULL, "x", round(geoms$zone$x, digits = digits))
        set(geoms$zone, NULL, "y", round(geoms$zone$y, digits = digits))
        set(geoms$zone, NULL, "z", round(geoms$zone$z, digits = digits))
    }
    if (nrow(meta) && nrow(geoms$vertices)) {
        det_classes <- names(get_first_vertex_field_index(private$m_parent$version()))
        det_ids <- meta$id[meta$class %chin% det_classes & meta$class != "Zone"]
        if (length(det_ids)) {
            v_rows <- geoms$vertices$id %iin% det_ids
            if (length(v_rows)) {
                set(
                    geoms$vertices,
                    v_rows,
                    "x",
                    round(geoms$vertices$x[v_rows], digits = digits)
                )
                set(
                    geoms$vertices,
                    v_rows,
                    "y",
                    round(geoms$vertices$y[v_rows], digits = digits)
                )
                set(
                    geoms$vertices,
                    v_rows,
                    "z",
                    round(geoms$vertices$z[v_rows], digits = digits)
                )
            }
        }
    }
    private$m_geoms <- geoms

    # add a uuid
    private$log_new_uuid()

    # log parent data after set_geom_vertices() mutates parent
    private$log_parent_uuid()
    private$log_parent_order()

    invisible(private$m_parent)
}
# }}}
# idfgeom_subset_vertices {{{
idfgeom_subset_vertices <- function(
    self,
    private,
    class = NULL,
    object = NULL
) {
    geoms <- private$geoms()
    obj <- data.table()

    if (is.null(class) && is.null(object)) {
        return(list(geoms = geoms, object = obj))
    }

    # match object
    obj <- get_idf_object_multi_scope(
        get_priv_env(private$m_parent)$idd_env(),
        get_priv_env(private$m_parent)$idf_env(),
        class = class,
        object = object
    )
    geom_class <- get_geom_class(private$m_parent, obj$object_id)
    geoms$vertices <- geoms$vertices[
        J(geom_class$id),
        on = "id",
        nomatch = NULL
    ]

    list(geoms = geoms, object = obj)
}
# }}}
# idfgeom_cal_property {{{
idfgeom_cal_property <- function(
    self,
    private,
    class = NULL,
    object = NULL,
    fun
) {
    l <- idfgeom_subset_vertices(self, private, class, object)
    geoms <- l$geoms
    obj <- l$object

    if (!nrow(geoms$vertices)) {
        return(data.table(
            id = integer(),
            name = character(),
            class = character(),
            zone = character(),
            space = character(),
            type = character(),
            property = double()
        ))
    }

    # remove daylighting points
    if (NROW(geoms$daylighting_point)) {
        geoms$vertices <- geoms$vertices[
            !J(geoms$daylighting_point$id),
            on = "id"
        ]
    }
    nv <- get_newall_vector(geoms$vertices)
    x <- .subset2(nv, "x")
    y <- .subset2(nv, "y")
    z <- .subset2(nv, "z")
    if (identical(fun, get_area)) {
        prop <- data.table(
            id = .subset2(nv, "id"),
            property = sqrt(x * x + y * y + z * z) / 2.0
        )
    } else if (identical(fun, get_azimuth) || identical(fun, get_tilt)) {
        mag <- sqrt(x * x + y * y + z * z)
        axis_val <- if (identical(fun, get_azimuth)) y else z
        d <- rad_to_deg(acos(axis_val / mag))
        neg <- collapse::whichv(x < 0, TRUE)
        if (length(neg)) {
            d[neg] <- d[neg] + 180
        }
        prop <- data.table(id = .subset2(nv, "id"), property = d)
    } else {
        prop <- nv[, by = "id", list(property = fun(c(x, y, z)))]
    }

    add_zone_space_name(geoms)
    cols <- c("id", "name", "class", "zone_name", "space_name", "surface_type")
    meta <- rbindlist(list(
        NULL,
        if (nrow(geoms$surface)) fast_subset(geoms$surface, cols),
        if (nrow(geoms$subsurface)) fast_subset(geoms$subsurface, cols),
        if (nrow(geoms$shading)) fast_subset(geoms$shading, cols)
    ))
    setnames(meta, c("id", "name", "class", "zone", "space", "type"))
    del_zone_space_name(geoms)

    add_joined_cols(meta, prop, "id", names(meta)[-1L])
    setcolorder(prop, names(meta))

    prop
}
# }}}
# idfgeom_area {{{
idfgeom_area <- function(
    self,
    private,
    class = NULL,
    object = NULL,
    net = FALSE
) {
    assert_flag(net)
    prop <- idfgeom_cal_property(self, private, class, object, get_area)
    setnames(prop, "property", "area")

    if (!net) {
        return(prop[])
    }

    hole <- prop[
        J(c("Window", "Door", "GlazedDoor")),
        on = "type",
        nomatch = NULL
    ]
    if (nrow(hole)) {
        add_joined_cols(
            private$geoms()$subsurface,
            hole,
            "id",
            "building_surface_name"
        )
        prop[
            hole,
            on = c("name" = "building_surface_name"),
            area := area - i.area
        ]
    }

    prop[]
}
# }}}
# idfgeom_azimuth {{{
idfgeom_azimuth <- function(self, private, class = NULL, object = NULL) {
    prop <- idfgeom_cal_property(self, private, class, object, get_azimuth)
    setnames(prop, "property", "azimuth")[]
}
# }}}
# idfgeom_tilt {{{
idfgeom_tilt <- function(self, private, class = NULL, object = NULL) {
    prop <- idfgeom_cal_property(self, private, class, object, get_tilt)
    setnames(prop, "property", "tilt")[]
}
# }}}
# idfgeom_view {{{
idfgeom_view <- function(
    self,
    private,
    new = FALSE,
    render_by = "surface_type",
    wireframe = TRUE,
    x_ray = FALSE,
    axis = TRUE
) {
    with_rgl_viewer_deprecation("IdfGeometry$view()", {
        assert_flag(new)
        assert_flag(wireframe)
        assert_flag(x_ray)
        assert_flag(axis)
        assert_string(render_by)

        if (new || is.null(private$m_viewer)) {
            private$m_viewer <- idf_viewer(self)
        }

        private$m_viewer$render_by(render_by)
        private$m_viewer$wireframe(wireframe)
        private$m_viewer$x_ray(x_ray)
        private$m_viewer$axis(axis)

        if (is.null(private$m_viewer$device())) {
            private$m_viewer$show()
        }

        invisible(private$m_viewer)
    })
}
# }}}
# idfgeom_print {{{
idfgeom_print <- function(self, private) {
    cli::cat_rule("EnergPlus IDF Geometry", line = 1)

    if (is.null(private$m_parent$path())) {
        path <- cli::style_bold(cli::bg_red("NOT LOCAL"))
    } else {
        path <- surround(private$m_parent$path())
    }

    cli::cat_line(cli::ansi_strtrim(c(
        paste0(" ", cli::symbol$bullet, " Path: ", path),
        paste0(
            " ",
            cli::symbol$bullet,
            " Version: ",
            surround(private$m_parent$version())
        )
    )))

    geoms <- private$geoms()

    cli::cat_line(sprintf(
        " %s Building: '%s'",
        cli::symbol$bullet,
        geoms$building$name
    ))
    cli::cat_line(sprintf(
        " %s North Axis: %s\u00B0",
        cli::symbol$bullet,
        geoms$building$north_axis
    ))
    cli::cat_line(sprintf(
        " %s Zone Num: %s",
        cli::symbol$bullet,
        NROW(geoms$zone)
    ))
    cli::cat_line(sprintf(
        " %s Surface Num: %s",
        cli::symbol$bullet,
        NROW(geoms$surface)
    ))
    cli::cat_line(sprintf(
        " %s SubSurface Num: %s",
        cli::symbol$bullet,
        NROW(geoms$subsurface)
    ))
    cli::cat_line(sprintf(
        " %s Shading Num: %s",
        cli::symbol$bullet,
        NROW(geoms$shading)
    ))
    cli::cat_line(sprintf(
        " %s Dayl Ref Pnt Num: %s",
        cli::symbol$bullet,
        NROW(geoms$daylighting_point)
    ))
    cli::cat_line(sprintf(" %s Coordinate System:", cli::symbol$bullet))
    cli::cat_line(c(
        sprintf(
            "   - Detailed: '%s'",
            ifelse(
                geoms$rules$coordinate_system == "world",
                "World",
                "Relative"
            )
        ),
        sprintf(
            "   - Simple:   '%s'",
            ifelse(
                geoms$rules$rectangular_surface_coordinate_system == "world",
                "World",
                "Relative"
            )
        ),
        sprintf(
            "   - Daylighting: '%s'",
            ifelse(
                geoms$rules$daylighting_reference_point_coordinate_system ==
                    "world",
                "World",
                "Relative"
            )
        )
    ))
}
# }}}

# vim: set fdm=marker:
