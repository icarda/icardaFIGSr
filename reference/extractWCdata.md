# Extract Historical Climate Data from WorldClim 2.1

Extracts global climate data from the WorldClim 2.1 database for
specific geographic locations provided in a data frame.

## Usage

``` r
extractWCdata(sites, long, lat, var, res = 2.5, path = NULL)
```

## Arguments

- sites:

  A `data.frame` containing the coordinates of the target locations.

- long:

  The name of the column in `sites` representing longitude.

- lat:

  The name of the column in `sites` representing latitude.

- var:

  Character vector. Climatic variable(s) to extract: `'tavg'`, `'tmin'`,
  `'tmax'`, `'prec'`, `'bio'`, `'srad'`, `'vapr'`, or `'wind'`.

- res:

  Numeric. Spatial resolution in minutes of a degree. Options are 0.5,
  2.5, 5, or 10. Default is 2.5.

- path:

  Character. Folder where WorldClim files are downloaded (and reused if
  already present); files are stored in its `climate/` subfolder, as
  done by
  [`geodata::worldclim_global`](https://rspatial.github.io/geodata/reference/worldclim.html).
  If `NULL` (default), in an interactive session you are asked whether
  to use the working directory; otherwise
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html) is used, and the
  files are deleted at the end of the R session.

## Value

A `data.frame` merging the original `sites` data with the extracted
climatic variables. If the WorldClim server cannot be reached, `NULL` is
returned (invisibly) with a message; if only some variables could be
downloaded, the others are left out with a warning.

## Details

The function uses the
[geodata](https://cran.r-project.org/package=geodata) package to
download WorldClim 2.1 data and
[terra](https://cran.r-project.org/package=terra) for fast spatial
extraction.

## Author

Zakaria Kehel, Fawzy Nawar, Bancy Ngatia, Khadija Aouzal, Chafik Analy,
Tamara Ortiz

## Examples

``` r
# \donttest{
# Downloads WorldClim data
# Define coordinates
my_sites <- data.frame(
  site_id = 1:3,
  lon = c(-16, 50, 115),
  lat = c(25, 40, 59)
)

# Extract bioclimatic variables (10 minutes resolution: smallest download)
clim_data <- extractWCdata(my_sites, long = "lon", lat = "lat", var = "bio",
                           res = 10, path = tempdir())
#> The geodata server seems to be temporary out of service. Please try again later. 
#> WorldClim data could not be downloaded (the server may be unavailable or there is no internet connection). Please try again later. Returning NULL.

# NULL if the WorldClim server is unavailable
if (!is.null(clim_data)) head(clim_data)
# }
```
