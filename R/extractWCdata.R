#' @title Extract Historical Climate Data from WorldClim 2.1
#' 
#' @description 
#' Extracts global climate data from the WorldClim 2.1 database for
#'  specific geographic locations provided in a data frame.
#' @param sites A \code{data.frame} containing the coordinates of the target locations.
#' @param long The name of the column in \code{sites} representing longitude.
#' @param lat The name of the column in \code{sites} representing latitude.
#' @param var Character vector. Climatic variable(s) to extract: \code{'tavg'},
#' \code{'tmin'}, \code{'tmax'}, \code{'prec'}, \code{'bio'}, \code{'srad'},
#' \code{'vapr'}, or \code{'wind'}.
#' @param res Numeric. Spatial resolution in minutes of a degree.
#' Options are 0.5, 2.5, 5, or 10. Default is 2.5.
#' @param path Character. Folder where WorldClim files are downloaded (and reused
#'  if already present); files are stored in its \code{climate/} subfolder, as done
#'  by \code{geodata::worldclim_global}. If \code{NULL} (default), in an interactive session you are
#'  asked whether to use the working directory; otherwise \code{tempdir()} is used,
#'  and the files are deleted at the end of the R session.
#' @return A \code{data.frame} merging the original \code{sites} data
#'  with the extracted climatic variables. If the WorldClim server cannot be
#'  reached, \code{NULL} is returned (invisibly) with a message; if only some
#'  variables could be downloaded, the others are left out with a warning.
#' @details The function uses the [geodata](https://cran.r-project.org/package=geodata)
#'  package to download WorldClim 2.1 data
#'  and [terra](https://cran.r-project.org/package=terra) for fast spatial extraction.
#' @author Zakaria Kehel, Fawzy Nawar, Bancy Ngatia, Khadija Aouzal, Chafik Analy, Tamara Ortiz
#' @examples
#' \donttest{
#' # Downloads WorldClim data
#' # Define coordinates
#' my_sites <- data.frame(
#'   site_id = 1:3,
#'   lon = c(-16, 50, 115),
#'   lat = c(25, 40, 59)
#' )
#'
#' # Extract bioclimatic variables (10 minutes resolution: smallest download)
#' clim_data <- extractWCdata(my_sites, long = "lon", lat = "lat", var = "bio",
#'                            res = 10, path = tempdir())
#'
#' # NULL if the WorldClim server is unavailable
#' if (!is.null(clim_data)) head(clim_data)
#' }
#' @name extractWCdata
#' @importFrom terra vect rast extract
#' @importFrom geodata worldclim_global
#' @importFrom utils askYesNo
#' @export

extractWCdata <- function(sites, long, lat, var, res = 2.5, path = NULL) {

  # Increase timeout for large downloads (restored on exit)
  old <- options(timeout = max(600, getOption("timeout")))
  on.exit(options(old), add = TRUE)

  # Basic validation
  if (!is.data.frame(sites) || !all(c(long, lat) %in% colnames(sites))) {
    stop("Sites must be a data frame with '", long, "' and '", lat, "' columns")
  }
  if (!all(var %in% c('tavg', 'tmin', 'tmax', 'prec', 'bio', 'srad', 'vapr', 'wind'))) {
    stop("Invalid variable(s) specified. Choose from 'tavg', 'tmin', 'tmax', 'prec', 'bio', 'srad', 'vapr', or 'wind'.")
  }
  if (!res %in% c(0.5, 2.5, 5, 10)) {
    stop("Resolution must be one of: 0.5, 2.5, 5, or 10.")
  }

  # Resolve download folder
  if (is.null(path)) {
    use_wd <- if (interactive()) {
      utils::askYesNo(
        paste0("Save WorldClim files in the working directory (", getwd(), ")",
               " so they can be reused in later sessions?"),
        default = TRUE
      )
    } else FALSE

    if (isTRUE(use_wd)) {
      path <- getwd()
    } else {
      path <- tempdir()
      message("WorldClim files will be stored in a temporary folder (", path,
              ") and deleted at the end of the session. ",
              "Use `path` to keep them.")
    }
  } else {
    if (!is.character(path) || length(path) != 1 || is.na(path) || !nzchar(path)) {
      stop("'path' must be a single folder path, e.g. path = getwd().")
    }
    if (file.exists(path) && !dir.exists(path)) stop("'path' points to a file, not a folder.")
    if (!dir.exists(path) && !dir.create(path, recursive = TRUE)) {
      stop("Could not create folder '", path, "'.")
    }
  }

  # Convert to SpatVector once
  pts_spatial <- terra::vect(as.data.frame(sites), geom = c(long, lat), crs = "EPSG:4326")

  # Download and stack rasters. When the server is unavailable,
  # geodata::worldclim_global() returns NULL (with a message) instead of failing.
  clim_list <- lapply(var, function(v) {
    tryCatch(
      geodata::worldclim_global(var = v, res = res, path = path),
      error = function(e) NULL
    )
  })
  names(clim_list) <- var

  failed <- var[vapply(clim_list, is.null, logical(1))]
  if (length(failed) == length(var)) {
    message("WorldClim data could not be downloaded (the server may be ",
            "unavailable or there is no internet connection). ",
            "Please try again later. Returning NULL.")
    return(invisible(NULL))
  }
  if (length(failed) > 0) {
    warning("WorldClim data could not be downloaded for: ",
            paste(failed, collapse = ", "),
            ". These variables are not included in the result.", call. = FALSE)
  }

  # Combine into one multi-layer SpatRaster
  clim_list <- Filter(Negate(is.null), clim_list)

  full_stack <- terra::rast(clim_list)

  # Rename layers
  names(full_stack) <- gsub("^wc2.1_.*?_", "", names(full_stack))

  # Extract values
  extracted_vals <- terra::extract(full_stack, pts_spatial, ID = FALSE)

  # Combine original and climate data
  final_data <- cbind(sites, extracted_vals)

  return(final_data)
}
