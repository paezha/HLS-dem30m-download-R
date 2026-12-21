# HLS-dem30m-download-R

Download multi-site **Harmonized Landsat and Sentinel-2 (HLS) v2.0 imagery**
and **GEDTM30 Digital Terrain Model (DTM)** data using a graphical interface
or command line.

- HLS: NASA LP DAAC HLSL30 (Landsat 8/9) and HLSS30 (Sentinel-2), 30 m
- DTM: OpenTopography GEDTM30, 30 m bare-earth elevation, EGM2008 vertical datum
- Multi-site inputs: ESRI Shapefiles (`.shp`, `.shx`, `.dbf`, and `.prj`).
  Point and line sites require a positive buffer. The standalone
  `download_gedtm30()` helper also accepts GeoJSON polygons.

## Installation

Use R 4.2 or later. The following steps install the package from GitHub and
include its optional dependencies and vignette.

```r
# Run once if remotes is not already installed.
install.packages("remotes")

# Install or update the package from GitHub.
remotes::install_github(
  "xinnix73/HLS-dem30m-download-R",
  dependencies = TRUE,
  build_vignettes = TRUE
)
```

The GitHub repository is named `HLS-dem30m-download-R`; the R package name
used in R commands is `dem30mDownloadR`.

To open the interface after installation, see
[Launch the graphical interface](#launch-the-graphical-interface) below.

## Launch the graphical interface

```r
dem30mDownloadR::run_satellite_app()
```

The interface supports site selection, HLS search, DTM request planning,
download progress, resumable downloads, and preview of generated raster
products. Settings and default credential files are stored in the user's
R data directory returned by:

```r
tools::R_user_dir("dem30mDownloadR", "data")
```

This keeps user settings and credentials out of the installed package
directory, which is often read-only.

Each input Shapefile must include its `.shp`, `.shx`, `.dbf`, and `.prj`
components. Multiple features in a file are treated as one site.

## Interface examples

### Select and preview sites

Add site Shapefiles, choose the output directory and products, then preview
the site locations on the map.

![Shiny interface showing site inputs and the map preview](inst/extdata/ui-screenshots/01-sites-map.png)

### Review HLS search results

The search results page summarizes available granules, acquisitions, sensors,
and per-granule cloud and coverage information before downloading.

![Shiny interface showing HLS search results](inst/extdata/ui-screenshots/02-hls-search-results.png)

### Preview downloaded DTM

The results page can display the downloaded GEDTM30 terrain raster and its
elevation range.

![Shiny interface showing a downloaded GEDTM30 DTM](inst/extdata/ui-screenshots/03-dtm-results.png)

## Credentials

HLS downloads require a NASA Earthdata token. DTM downloads require an
OpenTopography API key. Supply them through the interface, or set these
environment variables in your local R session:

- `EARTHDATA_TOKEN`
- `OPENTOPOGRAPHY_API_KEY`

Alternatively, place `earthdata_token.txt` or `opentopography_key.txt` in the
user data directory above. Never commit tokens or keys to a repository. The
application saves settings and file paths, but does not save credentials typed
into its password fields.

## Command line

The exported CLI helper launches the bundled command-line program:

```r
dem30mDownloadR::run_satellite_cli(c(
  "--shp-list", "sites.txt",
  "--out", "D:/satellite-output",
  "--tasks", "hls,dtm",
  "--start", format(Sys.Date() - 90),
  "--end", as.character(Sys.Date())
))
```

Use `dem30mDownloadR::run_satellite_cli("--help")` to see the CLI usage.
The CLI also supports `--shp` with one or more vector paths, `--sensors`,
`--workers`, per-product buffer and resolution settings, and overwrite options.

## Included sample data and vignette

The package includes an SCBI sample boundary and a GEDTM30 GeoTIFF in
`inst/extdata/`. The reproducible vignette demonstrates loading, summarizing,
and plotting these files:

```r
vignette("gedtm30-example", package = "dem30mDownloadR")
```

The sample files can be located after installation with `system.file()`:

```r
dem <- terra::rast(system.file(
  "extdata", "GEDTM30_API_original.tif",
  package = "dem30mDownloadR"
))
boundary <- sf::st_read(system.file(
  "extdata", "boundary_buffer.geojson",
  package = "dem30mDownloadR"
))
```

## Download outputs

Each site is written to its own subdirectory. HLS output includes a 30 m
multi-band GeoTIFF per acquisition, angle rasters, an area-of-interest mask,
and acquisition metadata. DTM output includes the original API GeoTIFF, a
projected and buffered terrain raster, the buffered boundary, and provenance
metadata. HLS acquisitions can resume from completed results when rerun.

## License

MIT.
