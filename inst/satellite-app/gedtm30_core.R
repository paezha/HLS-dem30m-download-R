# =============================================================================
# GEDTM30 地形（DTM）下载 —— 核心函数
#
# 数据：GEDTM30 全球 30 m 数字地形模型（裸地高程，单位米，高程基准 EGM2008）
# 来源：OpenTopography Global DEM API，需要 OpenTopography 的 API key
#
# 每个站点：
#   1. 按站点中心选择 UTM 带（也可指定米制投影），边界外扩 buffer_m 米；
#   2. 按外扩范围的经纬度外包框（每边多取一个原始像元）向 API 请求 GeoTIFF；
#   3. 检查原始数据完整覆盖外扩范围、范围内没有空值；
#   4. 双线性重投影到目标网格（像元边界为分辨率的整数倍，与 HLS 30 m 网格一致）；
#   5. 外扩范围以外的像元写为 -9999。
#
# 输出 <out>/<站点名>/：
#   GEDTM30_30m_buffer60m.tif     重投影、裁剪后的 DTM
#   GEDTM30_API_original.tif      API 返回的原始数据（经纬度网格）
#   GEDTM30_boundary_buffer.geojson
#   GEDTM30_provenance.json       请求参数、校验结果、文件 SHA256
#
# API key：优先读环境变量 OPENTOPOGRAPHY_API_KEY，否则读 key 文件。
# key 不会被打印，也不会写入任何输出文件。
# =============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(httr2)
  library(jsonlite)
})

GEDTM30_API  <- "https://portal.opentopography.org/API/globaldem"
GEDTM30_LAT  <- c(-62.00875, 83.68525)     # 数据公布的纬度覆盖范围

if (!exists("hls_log")) {
  hls_log <- function(...) {
    cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), ..., "\n")
    flush(stdout())
    invisible(NULL)
  }
}

dtm_load_key <- function(key_file = NULL) {
  key <- trimws(Sys.getenv("OPENTOPOGRAPHY_API_KEY"))
  if (!nzchar(key)) {
    if (is.null(key_file) || !nzchar(key_file) || !file.exists(key_file)) {
      stop("No OpenTopography API key found: set the OPENTOPOGRAPHY_API_KEY environment variable or provide a key file")
    }
    key <- paste(trimws(sub("^\ufeff", "", readLines(key_file, warn = FALSE, encoding = "UTF-8"))),
                 collapse = "")
  }
  if (!nzchar(key) || grepl("\\s", key)) stop("The API key file must contain only the key")
  key
}

dtm_sha256 <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con))
  as.character(openssl::sha256(con))
}

# 计算一个站点的请求范围与目标网格，不访问网络
dtm_plan <- function(shp_path, buffer_m = 60, resolution_m = 30, target_crs = NULL) {
  if (!file.exists(shp_path)) stop("File not found: ", shp_path)
  if (!is.numeric(buffer_m) || buffer_m < 0) stop("Buffer distance cannot be negative")
  if (!is.numeric(resolution_m) || resolution_m <= 0) stop("Resolution must be greater than 0")
  if (tolower(tools::file_ext(shp_path)) == "shp") {
    prj <- paste0(tools::file_path_sans_ext(shp_path), ".prj")
    if (!file.exists(prj)) stop("Missing .prj file, cannot determine the CRS (projection is never guessed): ", shp_path)
  }

  v <- sf::st_read(shp_path, quiet = TRUE)
  if (is.na(sf::st_crs(v))) stop("Unrecognised CRS: ", shp_path)
  geom <- sf::st_union(sf::st_make_valid(sf::st_geometry(v)))
  geom <- sf::st_segmentize(geom, if (sf::st_is_longlat(geom)) 0.001 else 100)

  ll <- sf::st_transform(geom, 4326)
  bb0 <- sf::st_bbox(ll)
  if (bb0[["xmax"]] - bb0[["xmin"]] >= 180) stop("Areas crossing the antimeridian must be split into two parts")
  if (bb0[["ymin"]] < GEDTM30_LAT[1] || bb0[["ymax"]] > GEDTM30_LAT[2]) {
    stop("Area is outside the GEDTM30 latitude coverage")
  }

  cen  <- suppressWarnings(sf::st_coordinates(sf::st_centroid(sf::st_set_crs(ll, NA))))
  zone <- min(60, max(1, floor((cen[1, 1] + 180) / 6) + 1))
  if (is.null(target_crs) || !nzchar(as.character(target_crs))) {
    if (bb0[["xmax"]] - bb0[["xmin"]] > 6 || bb0[["ymax"]] - bb0[["ymin"]] > 8) {
      stop("Area too large for a single automatic UTM zone: split it or set a metric target CRS")
    }
    target_crs <- (if (cen[1, 2] >= 0) 32600 else 32700) + zone
  }
  tcrs <- sf::st_crs(if (is.numeric(target_crs)) target_crs else as.character(target_crs))
  if (is.na(tcrs) || isTRUE(sf::st_is_longlat(tcrs)) || !identical(tcrs$units_gdal, "metre")) {
    stop("Target CRS must be a projected CRS in metres")
  }

  buffered <- sf::st_buffer(sf::st_transform(geom, tcrs), buffer_m)
  if (as.numeric(sf::st_area(buffered)) <= 0) {
    stop("Site area is zero (use a buffer > 0 for point/line features): ", shp_path)
  }
  buf_ll <- sf::st_transform(sf::st_segmentize(buffered, 100), 4326)
  bb <- sf::st_bbox(buf_ll)
  if (bb[["ymin"]] < GEDTM30_LAT[1] || bb[["ymax"]] > GEDTM30_LAT[2] ||
      bb[["xmin"]] < -180 || bb[["xmax"]] > 180) {
    stop("Buffered area is outside the data coverage")
  }

  # 多取一个原始像元（1 角秒），保证双线性插值在边缘也有数据
  cell <- 1 / 3600
  params <- list(demtype = "GEDTM30",
                 west  = floor(bb[["xmin"]] / cell) * cell - cell,
                 east  = ceiling(bb[["xmax"]] / cell) * cell + cell,
                 south = floor(bb[["ymin"]] / cell) * cell - cell,
                 north = ceiling(bb[["ymax"]] / cell) * cell + cell,
                 outputFormat = "GTiff")
  req_box <- sf::st_as_sfc(sf::st_bbox(c(xmin = params$west, ymin = params$south,
                                         xmax = params$east, ymax = params$north), crs = 4326))
  area_km2 <- as.numeric(sf::st_area(req_box)) / 1e6
  if (area_km2 > 450000) stop("Request exceeds the API limit of 450,000 km2, please split the area")

  res <- resolution_m
  bbp <- sf::st_bbox(buffered)
  left   <- floor(bbp[["xmin"]] / res) * res
  bottom <- floor(bbp[["ymin"]] / res) * res
  right  <- ceiling(bbp[["xmax"]] / res) * res
  top    <- ceiling(bbp[["ymax"]] / res) * res
  width  <- as.integer(round((right - left) / res))
  height <- as.integer(round((top - bottom) / res))
  if (as.numeric(width) * height > 1e8) stop("Output exceeds 100 million pixels, please split the area")

  list(name = tools::file_path_sans_ext(basename(shp_path)),
       path = normalizePath(shp_path, winslash = "/"),
       params = params, area_km2 = area_km2,
       crs_wkt = tcrs$wkt, crs_label = if (!is.na(tcrs$epsg)) paste0("EPSG:", tcrs$epsg) else tcrs$input,
       buffer_m = buffer_m, resolution_m = res,
       extent = c(left, right, bottom, top), width = width, height = height,
       buffered = buffered, buffered_ll = buf_ll)
}

dtm_plan_table <- function(plans) {
  data.frame(
    Site         = vapply(plans, `[[`, "", "name"),
    `Target CRS` = vapply(plans, `[[`, "", "crs_label"),
    `Output grid` = vapply(plans, function(p) sprintf("%d x %d", p$width, p$height), ""),
    `Resolution (m)` = vapply(plans, `[[`, 0, "resolution_m"),
    `Buffer (m)` = vapply(plans, `[[`, 0, "buffer_m"),
    `Request W, S, E, N` = vapply(plans, function(p) sprintf("%.4f, %.4f, %.4f, %.4f",
                                              p$params$west, p$params$south, p$params$east, p$params$north), ""),
    `Request area (km2)` = vapply(plans, function(p) round(p$area_km2, 2), 0),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

dtm_output_name <- function(p) {
  sprintf("GEDTM30_%gm_buffer%gm.tif", p$resolution_m, p$buffer_m)
}

# 下载并处理一个站点
dtm_download_one <- function(p, key, site_dir, overwrite = FALSE) {
  dir.create(site_dir, recursive = TRUE, showWarnings = FALSE)
  final <- file.path(site_dir, dtm_output_name(p))
  if (file.exists(final) && !overwrite) {
    hls_log(sprintf("DTM %s: already exists, skipped (%s)", p$name, basename(final)))
    return(list(name = p$name, status = "skip", output = final))
  }

  raw <- file.path(site_dir, "GEDTM30_API_original.tif")
  tmp_raw <- paste0(raw, ".part")
  hls_log(sprintf("DTM %s: requesting OpenTopography (%.2f km2) ...", p$name, p$area_km2))
  resp <- tryCatch(
    httr2::request(GEDTM30_API) |>
      httr2::req_url_query(!!!p$params, API_Key = key) |>
      httr2::req_timeout(300) |>
      httr2::req_retry(max_tries = 3, is_transient = function(r) httr2::resp_status(r) %in% c(429, 500, 502, 503, 504)) |>
      httr2::req_error(is_error = function(r) FALSE) |>
      httr2::req_perform(path = tmp_raw),
    error = function(e) NULL)
  # 出错信息里可能带有完整请求地址（含 key），所以只给出概括性的提示
  if (is.null(resp)) { unlink(tmp_raw); stop("Network request failed, check the connection and try again") }
  st <- httr2::resp_status(resp)
  if (st != 200) {
    unlink(tmp_raw)
    stop(sprintf("OpenTopography returned HTTP %d%s", st,
                 if (st %in% c(401, 403)) " (invalid API key or no permission)" else ""))
  }
  magic <- readBin(tmp_raw, "raw", 4)
  if (!any(vapply(list(as.raw(c(0x49, 0x49, 0x2a, 0x00)), as.raw(c(0x4d, 0x4d, 0x00, 0x2a)),
                       as.raw(c(0x49, 0x49, 0x2b, 0x00)), as.raw(c(0x4d, 0x4d, 0x00, 0x2b))),
                  identical, TRUE, magic))) {
    unlink(tmp_raw)
    stop("The API response is not a GeoTIFF")
  }
  if (file.exists(raw)) unlink(raw)
  file.rename(tmp_raw, raw)

  src <- terra::rast(raw)
  if (terra::nlyr(src) != 1 || !nzchar(terra::crs(src))) stop("Downloaded raster has unexpected bands or no CRS")

  # 原始数据必须完整覆盖外扩范围，且范围内没有空值
  buf_src <- terra::vect(sf::st_sf(geometry = sf::st_transform(p$buffered_ll, terra::crs(src))))
  se <- terra::ext(src); be <- terra::ext(buf_src)
  if (be$xmin < se$xmin || be$xmax > se$xmax || be$ymin < se$ymin || be$ymax > se$ymax) {
    stop("Downloaded data does not fully cover the buffered area")
  }
  sel <- terra::rasterize(buf_src, src, touches = TRUE)
  sv <- terra::values(src, mat = FALSE)[!is.na(terra::values(sel, mat = FALSE))]
  if (any(!is.finite(sv))) stop("Source data has missing values inside the buffered area; no DTM was written")

  tmpl <- terra::rast(nrows = p$height, ncols = p$width,
                      xmin = p$extent[1], xmax = p$extent[2], ymin = p$extent[3], ymax = p$extent[4],
                      crs = p$crs_wkt)
  out <- terra::project(src, tmpl, method = "bilinear")
  inside <- !is.na(terra::values(terra::rasterize(terra::vect(sf::st_sf(geometry = p$buffered)), tmpl,
                                                  touches = TRUE), mat = FALSE))
  v <- terra::values(out, mat = FALSE)
  if (any(!is.finite(v[inside]))) stop("Missing pixels inside the buffered area after reprojection")
  v[!inside] <- NA
  terra::values(out) <- v
  names(out) <- "elevation_m"
  terra::metags(out) <- c(dataset = "GEDTM30", units = "m", vertical_crs = "EPSG:3855 (EGM2008)",
                          buffer_m = as.character(p$buffer_m), resampling = "bilinear",
                          source = "OpenTopography Global DEM API")

  tmp_final <- sub("\\.tif$", ".part.tif", final)
  terra::writeRaster(out, tmp_final, overwrite = TRUE, datatype = "FLT4S", NAflag = -9999,
                     gdal = c("COMPRESS=DEFLATE", "TILED=YES"))
  if (file.exists(final)) unlink(final)
  file.rename(tmp_final, final)

  chk <- terra::rast(final)
  cv <- terra::values(chk, mat = FALSE)
  verification <- list(resolution_m = terra::res(chk), crs = p$crs_label, buffer_m = p$buffer_m,
                       missing_cells_in_buffer = sum(is.na(cv[inside])),
                       valid_cells = sum(!is.na(cv)),
                       min_m = min(cv, na.rm = TRUE), max_m = max(cv, na.rm = TRUE))

  gj <- file.path(site_dir, "GEDTM30_boundary_buffer.geojson")
  if (file.exists(gj)) unlink(gj)
  sf::st_write(sf::st_sf(buffer_m = p$buffer_m, geometry = p$buffered_ll), gj, quiet = TRUE)

  comps <- p$path
  if (tolower(tools::file_ext(p$path)) == "shp") {
    comps <- paste0(tools::file_path_sans_ext(p$path), c(".shp", ".shx", ".dbf", ".prj"))
    comps <- comps[file.exists(comps)]
  }
  meta <- list(
    dataset = "GEDTM30",
    doi = "https://doi.org/10.5069/G9BV7DT1",
    version_note = "OpenTopography API has no version selector; the server version may change over time.",
    api = GEDTM30_API, parameters = p$params,
    retrieved_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    boundary = p$path,
    input_sha256 = as.list(setNames(vapply(comps, dtm_sha256, ""), basename(comps))),
    source_raster = list(crs = terra::crs(src, describe = TRUE)$code, resolution = terra::res(src)),
    resampling = "bilinear", vertical_reference = "EGM2008 EPSG:3855", units = "meters",
    mask_rule = "all touched pixels; edge cells can extend outside the exact buffer",
    verification = verification,
    output_sha256 = as.list(setNames(vapply(c(raw, final), dtm_sha256, ""), basename(c(raw, final))))
  )
  jsonlite::write_json(meta, file.path(site_dir, "GEDTM30_provenance.json"),
                       auto_unbox = TRUE, pretty = TRUE, digits = NA)

  hls_log(sprintf("DTM %s: done %s  %dx%d  elevation %.1f to %.1f m", p$name, basename(final),
                  p$width, p$height, verification$min_m, verification$max_m))
  list(name = p$name, status = "done", output = final, verification = verification)
}

#' 批量下载各站点的 GEDTM30
#' @param shp_paths    站点矢量（.shp 或 GeoJSON）
#' @param out_dir      输出文件夹，每个站点一个子文件夹（与 HLS 输出放在一起）
#' @param buffer_m     外扩距离（米）
#' @param resolution_m 输出像元大小（米）
#' @param target_crs   目标投影（EPSG 代码或 "EPSG:xxxx"），留空则自动 UTM
#' @param key_file     OpenTopography API key 文件（环境变量优先）
#' @param overwrite    已有结果时是否重新下载
dtm_run <- function(shp_paths, out_dir, buffer_m = 60, resolution_m = 30, target_crs = NULL,
                    key_file = NULL, overwrite = FALSE) {
  shp_paths <- unique(shp_paths[nzchar(shp_paths)])
  if (!length(shp_paths)) stop("No site vector files given")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out_dir <- normalizePath(out_dir, winslash = "/")

  key <- dtm_load_key(key_file)
  results <- list()
  used <- character()
  for (f in shp_paths) {
    r <- tryCatch({
      p <- dtm_plan(f, buffer_m, resolution_m, target_crs)
      # 同名 shp 的处理方式与 HLS 一致
      if (p$name %in% used) {
        i <- 2
        while (paste0(p$name, "_", i) %in% used) i <- i + 1
        p$name <- paste0(p$name, "_", i)
      }
      used <- c(used, p$name)
      dtm_download_one(p, key, file.path(out_dir, p$name), overwrite)
    }, error = function(e) {
      nm <- tools::file_path_sans_ext(basename(f))
      hls_log(sprintf("DTM %s: FAILED: %s", nm, conditionMessage(e)))
      list(name = nm, status = "failed", error = conditionMessage(e))
    })
    results[[length(results) + 1]] <- r
  }
  failed <- sum(vapply(results, function(r) r$status == "failed", TRUE))
  hls_log(sprintf("DTM SUMMARY: %d site(s), %d failed", length(results), failed))
  invisible(list(results = results, failed = failed))
}
