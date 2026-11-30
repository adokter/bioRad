#' Scan (`scan`) example
#'
#' Example of a [`scan`][summary.scan()] object with name `example_scan`.
#'
#' @rdname example_scan
#' @returns An example object of type `scan` which represents a single scan from a weather radar.
#' @family scan functions
#' @examples
#' # Reload example_scan from package (e.g. in case it was altered)
#' data(example_scan)
#'
#' # Get summary info
#' example_scan
"example_scan"

#' Vertical profile (`vp`) example
#'
#' Example of a [`vp`][summary.vp()] object with name `example_vp`.
#'
#' @rdname example_vp
#' @returns An example object of type `vp` which represents a vertical profile.
#' @family vp functions
#' @examples
#' # Reload example_vp from package (e.g. in case it was altered)
#' data(example_vp)
#'
#' # Get summary info
#' example_vp
"example_vp"

#' Time series of vertical profiles (`vpts`) example
#'
#' Example of a [`vpts`][summary.vpts()] object with name `example_vpts`.
#'
#' @rdname example_vpts
#' @returns An example object of type `vpts` which represents a time series of vertical profiles.
#' @family vpts functions
#' @examples
#' # Reload example_vpts from package (e.g. in case it was altered)
#' data(example_vpts)
#'
#' # Get summary info
#' example_vpts
"example_vpts"

#' ENRAM-defined VPTS schema
#'
#' A dataset containing the schema definitions for VPTS data validation.
#' @rdname vpts_schema
#' @keywords internal
#' @returns A list object containing the data model for the standard VPTS exchange format.
#' @examples
#' # Reload vpts_schema from package (e.g. in case it was altered)
#' data(vpts_schema)
"vpts_schema"

## example_scan was created with:
# pvolfile <- system.file("extdata", "volume.h5", package = "bioRad")
# pvol <- read_pvolfile(pvolfile)
# example_scan <- pvol$scans[[1]]
# save(example_scan, file = "data/example_scan.rda")

## example_vp was created with:
# vpfile <- system.file("extdata", "profile.h5", package = "bioRad")
# example_vp <- read_vpfiles(vpfile)
# example_vp$attributes$how$height_reference <- factor("sea", levels = c("sea", "antenna", "terrain"))
# save(example_vp, file = "data/example_vp.rda")

## example_vpts was created with
# vptsfile <- system.file("extdata", "vpts.txt.zip", package = "bioRad")
# utils::unzip(vptsfile, exdir = (dirname(vptsfile)), junkpaths = TRUE)
# vptsfile <- substr(vptsfile, 1, nchar(vptsfile) - 4)
# example_vpts <- read_vpts(vptsfile, radar = "KBGM", wavelength = "S")
# rcs(example_vpts) <- 11
# sd_vvp_threshold(example_vpts) <- 2
# example_vpts$attributes$where$lat <- 42.2
# example_vpts$attributes$where$lon <- -75.98
# example_vpts$attributes$how$height_reference <- factor("sea", levels = c("sea", "antenna", "terrain"))
# save(example_vpts, file = "data/example_vpts.rda", compress = "xz")

## vpts_schema was created with
# vpts_schema <- jsonlite::fromJSON(system.file("extdata", "vpts-csv-table-schema.json", package = "bioRad"))
# save(vpts_schema, file = "data/vpts_schema.rda")


