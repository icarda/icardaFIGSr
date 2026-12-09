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
#> Cached as: /tmp/RtmpwCzE1A/climate/wc2.1_10m//wc2.1_10m_bio.zip

# NULL if the WorldClim server is unavailable
if (!is.null(clim_data)) head(clim_data)
#>   site_id lon lat     bio_1     bio_2    bio_3     bio_4    bio_5     bio_6
#> 1       1 -16  25        NA        NA       NA        NA       NA        NA
#> 2       2  50  40 14.558886  5.140062 20.13007  750.8076 28.49550   2.96125
#> 3       3 115  59 -8.092594 10.874146 20.30814 1566.1106 21.16575 -32.38000
#>      bio_7    bio_8     bio_9   bio_10    bio_11 bio_12 bio_13 bio_14   bio_15
#> 1       NA       NA        NA       NA        NA     NA     NA     NA       NA
#> 2 25.53425 12.49104  23.74346 24.05704   5.65225    277     43      4 48.69614
#> 3 53.54575 11.89388 -24.15313 11.89388 -26.79671    493     97     12 72.69507
#>   bio_16 bio_17 bio_18 bio_19
#> 1     NA     NA     NA     NA
#> 2    111     22     33     82
#> 3    260     42    260     48
# }
```
