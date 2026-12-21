# =============================================================================
# HLS v2.0（HLSL30 + HLSS30）多站点下载 —— 核心函数
#
# 输入若干站点矢量（.shp + .prj），每个站点按边界外扩一定距离（默认 30 m），
# 在站点所在 UTM 带上建立 30 m 网格（与 HLS/MGRS 原生网格对齐）。
# 每个颗粒的每个波段文件只打开一次，用 HTTP Range 请求读取所有相关站点的窗口，
# 不下载整幅瓦片，也不保存原始数据。
#
# 每个站点输出 <out>/<站点名>/：
#   T###_{L30|S30}_{YYYYMMDD}.tif         全部光谱波段 + Fmask，float32
#                                         反射率 = DN*REF_SCALE_FACTOR + ADD_OFFSET；
#                                         L30 热红外 B10/B11 = DN*0.01（摄氏度）；
#                                         Fmask 保留原始位编码；NaN = 无数据或在站点外
#   T###_{L30|S30}_{YYYYMMDD}_angles.tif  SZA SAA VZA VAA（度）
#   aoi_mask_30m.tif                      1 = 像元与外扩后的站点范围相交
#   HLS_<站点>_meta_Earthdata.csv         每个输出一行（颗粒、平台、云量、有效率、晴空率、所用瓦片）
# <out>/granules_cmr.csv                  检索到的所有颗粒及其对应站点
# <out>/_done.json                        断点续跑记录
#
# Earthdata token：优先读环境变量 EARTHDATA_TOKEN，否则读 token 文件第一行。
# token 不会被打印，也不会写入任何输出文件。
# =============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(httr2)
  library(jsonlite)
})

# 记录本文件路径，多进程时子进程需要重新加载
local({
  f <- NULL
  for (i in rev(seq_len(sys.nframe()))) {
    f <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
    if (!is.null(f)) break
  }
  if (!is.null(f) && file.exists(f)) options(hls.core_file = normalizePath(f, winslash = "/"))
})

HLS_CMR_URL <- "https://cmr.earthdata.nasa.gov/search/granules.umm_json"

HLS_BANDS <- list(
  L30 = c(B01 = "COASTAL", B02 = "BLUE", B03 = "GREEN", B04 = "RED", B05 = "NIR",
          B06 = "SWIR1", B07 = "SWIR2", B09 = "CIRRUS", B10 = "TIR1", B11 = "TIR2"),
  S30 = c(B01 = "COASTAL", B02 = "BLUE", B03 = "GREEN", B04 = "RED", B05 = "RE1",
          B06 = "RE2", B07 = "RE3", B08 = "NIR_BROAD", B8A = "NIR", B09 = "WATERVAPOR",
          B10 = "CIRRUS", B11 = "SWIR1", B12 = "SWIR2")
)
HLS_ANGLES <- c("SZA", "SAA", "VZA", "VAA")


# ---- 基础工具 ---------------------------------------------------------------

hls_log <- function(...) {
  cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), ..., "\n")
  flush(stdout())
  invisible(NULL)
}

hls_gdal_setup <- function() {
  cfg <- c(GDAL_DISABLE_READDIR_ON_OPEN     = "EMPTY_DIR",
           CPL_VSIL_CURL_ALLOWED_EXTENSIONS = ".tif",
           CPL_VSIL_CURL_USE_HEAD           = "NO",
           GDAL_HTTP_MAX_RETRY              = "6",
           GDAL_HTTP_RETRY_DELAY            = "4",
           GDAL_HTTP_TIMEOUT                = "120")
  do.call(Sys.setenv, as.list(cfg))
  terra::setGDALconfig(paste0(names(cfg), "=", cfg))
  terra::terraOptions(progress = 0)
  invisible(TRUE)
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

as_num <- function(x, default = NA_real_) {
  v <- suppressWarnings(as.numeric(x %||% NA))
  if (length(v) == 0 || is.na(v)) default else v
}

# UTF-8 带 BOM，方便 Excel 直接打开中文
hls_write_csv <- function(df, path) {
  con <- file(path, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  cat("\ufeff", file = con)
  utils::write.csv(df, con, row.names = FALSE, na = "")
}

hls_load_token <- function(token_file = NULL) {
  tok <- trimws(Sys.getenv("EARTHDATA_TOKEN"))
  if (nzchar(tok)) return(tok)
  if (is.null(token_file) || !nzchar(token_file) || !file.exists(token_file)) {
    stop("No Earthdata token found: set the EARTHDATA_TOKEN environment variable or provide a token file")
  }
  lines <- readLines(token_file, warn = FALSE, encoding = "UTF-8")
  lines <- trimws(sub("^\ufeff", "", lines))
  lines <- lines[nzchar(lines)]
  if (!length(lines)) stop("Token file is empty: ", token_file)
  lines[1]
}

# Earthdata token 是 JWT，从中读出过期时间（读不出时返回 NA）
hls_token_expiry <- function(token) {
  tryCatch({
    p <- strsplit(token, ".", fixed = TRUE)[[1]][2]
    p <- gsub("_", "/", gsub("-", "+", p))
    p <- paste0(p, strrep("=", (4 - nchar(p) %% 4) %% 4))
    exp <- jsonlite::fromJSON(rawToChar(jsonlite::base64_dec(p)))$exp
    as.POSIXct(as.numeric(exp), origin = "1970-01-01", tz = "UTC")
  }, error = function(e) as.POSIXct(NA))
}

hls_check_token <- function(token) {
  ex <- hls_token_expiry(token)
  if (!is.na(ex) && ex <= Sys.time()) {
    stop(sprintf("Earthdata token expired on %s UTC; generate a new one at urs.earthdata.nasa.gov",
                 format(ex, "%Y-%m-%d %H:%M", tz = "UTC")))
  }
  if (!is.na(ex) && ex - Sys.time() < as.difftime(3, units = "days")) {
    hls_log(sprintf("Note: token expires on %s UTC", format(ex, "%Y-%m-%d %H:%M", tz = "UTC")))
  }
  invisible(ex)
}

hls_auth_error <- function(msg) {
  structure(class = c("hls_auth_error", "error", "condition"), list(message = msg, call = NULL))
}

# 列表文件：每行一个 .shp 路径，# 开头为注释，相对路径按列表文件所在目录解析
hls_read_list <- function(list_file) {
  lines <- readLines(list_file, warn = FALSE, encoding = "UTF-8")
  lines <- trimws(sub("^\ufeff", "", lines))
  lines <- gsub('^"|"$', "", lines)
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  base <- dirname(normalizePath(list_file, winslash = "/"))
  vapply(lines, function(p) {
    if (grepl("^([A-Za-z]:|/|\\\\)", p)) p else file.path(base, p)
  }, "", USE.NAMES = FALSE)
}


# ---- 站点 -------------------------------------------------------------------

hls_template <- function(s, nlyrs = 1) {
  terra::rast(nrows = s$height, ncols = s$width, nlyrs = nlyrs,
              xmin = s$bounds[1], xmax = s$bounds[3],
              ymin = s$bounds[2], ymax = s$bounds[4],
              crs = paste0("EPSG:", s$epsg))
}

hls_load_sites <- function(shp_paths, buffer_m = 30) {
  shp_paths <- unique(trimws(shp_paths))
  shp_paths <- shp_paths[nzchar(shp_paths)]
  if (!length(shp_paths)) stop("No site vector files given")

  sites <- list()
  for (p in shp_paths) {
    if (!file.exists(p)) stop("File not found: ", p)
    prj <- paste0(tools::file_path_sans_ext(p), ".prj")
    if (!file.exists(prj)) stop("Missing .prj file, cannot determine the CRS (projection is never guessed): ", p)

    v <- sf::st_read(p, quiet = TRUE)
    if (is.na(sf::st_crs(v))) stop("Unrecognised CRS: ", p)
    geom <- sf::st_union(sf::st_make_valid(sf::st_geometry(v)))

    # 站点中心所在的 UTM 带
    ll  <- sf::st_transform(geom, 4326)
    cen <- suppressWarnings(sf::st_coordinates(sf::st_centroid(sf::st_set_crs(ll, NA))))
    epsg <- (if (cen[1, 2] >= 0) 32600 else 32700) + floor((cen[1, 1] + 180) / 6) + 1

    g <- sf::st_buffer(sf::st_transform(geom, epsg), buffer_m)
    if (as.numeric(sf::st_area(g)) <= 0) {
      stop("Site area is zero (use a buffer > 0 for point/line features): ", p)
    }

    bb <- sf::st_bbox(g)
    x0 <- floor(bb[["xmin"]] / 30) * 30
    y0 <- floor(bb[["ymin"]] / 30) * 30
    x1 <- ceiling(bb[["xmax"]] / 30) * 30
    y1 <- ceiling(bb[["ymax"]] / 30) * 30
    W <- as.integer(round((x1 - x0) / 30))
    H <- as.integer(round((y1 - y0) / 30))

    s <- list(epsg = as.integer(epsg), ulx = x0, uly = y1, width = W, height = H,
              bounds = c(x0, y0, x1, y1))
    tm <- hls_template(s)
    msk <- terra::rasterize(terra::vect(sf::st_sf(geometry = g)), tm, touches = TRUE)
    s$inside <- !is.na(terra::values(msk, mat = FALSE))

    # 经纬度外包框（边上加密后再转换，避免投影弯曲导致漏检）
    gb <- sf::st_as_sfc(sf::st_bbox(c(xmin = x0, ymin = y0, xmax = x1, ymax = y1),
                                    crs = sf::st_crs(epsg)))
    gb <- sf::st_segmentize(gb, min(x1 - x0, y1 - y0) / 20)
    s$bbox_ll <- as.numeric(sf::st_bbox(sf::st_transform(gb, 4326)))

    name <- tools::file_path_sans_ext(basename(p))
    taken <- vapply(sites, `[[`, "", "name")
    if (name %in% taken) {
      i <- 2
      while (paste0(name, "_", i) %in% taken) i <- i + 1
      name <- paste0(name, "_", i)
    }
    s$name   <- name
    s$path   <- normalizePath(p, winslash = "/")
    s$shp_ll <- ll
    s$aoi_ll <- sf::st_transform(g, 4326)
    sites[[length(sites) + 1]] <- s
  }
  sites
}

hls_sites_table <- function(sites) {
  data.frame(
    Site       = vapply(sites, `[[`, "", "name"),
    CRS        = vapply(sites, function(s) paste0("EPSG:", s$epsg), ""),
    Grid       = vapply(sites, function(s) sprintf("%d x %d", s$width, s$height), ""),
    `AOI pixels` = vapply(sites, function(s) sum(s$inside), 0L),
    Longitude  = vapply(sites, function(s) sprintf("%.4f ~ %.4f", s$bbox_ll[1], s$bbox_ll[3]), ""),
    Latitude   = vapply(sites, function(s) sprintf("%.4f ~ %.4f", s$bbox_ll[2], s$bbox_ll[4]), ""),
    File       = vapply(sites, `[[`, "", "path"),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}


# ---- CMR 检索 ---------------------------------------------------------------

hls_cmr_search <- function(short_name, bbox, start, end) {
  items <- list()
  after <- NULL
  repeat {
    req <- httr2::request(HLS_CMR_URL) |>
      httr2::req_url_query(
        short_name   = short_name,
        version      = "2.0",
        bounding_box = paste(sprintf("%.6f", bbox), collapse = ","),
        temporal     = sprintf("%sT00:00:00Z,%sT23:59:59Z", start, end),
        page_size    = 2000
      ) |>
      httr2::req_timeout(120) |>
      httr2::req_retry(max_tries = 4)
    if (!is.null(after)) req <- httr2::req_headers(req, `CMR-Search-After` = after)
    resp <- httr2::req_perform(req)
    page <- httr2::resp_body_json(resp, simplifyVector = FALSE)$items
    items <- c(items, page)
    after <- httr2::resp_header(resp, "CMR-Search-After")
    if (!length(page) || is.null(after)) return(items)
  }
}

hls_parse_granule <- function(it, sensor) {
  u <- it$umm
  aa <- list()
  for (a in u$AdditionalAttributes) aa[[a$Name]] <- a$Values[[1]]

  gid   <- u$GranuleUR
  parts <- strsplit(gid, ".", fixed = TRUE)[[1]]

  urls <- character()
  for (x in u$RelatedUrls) {
    url <- x$URL
    if (startsWith(url, "https://") && endsWith(url, ".tif") &&
        grepl("lp-prod-protected", url, fixed = TRUE)) {
      seg <- strsplit(url, ".", fixed = TRUE)[[1]]
      urls[seg[length(seg) - 1]] <- url
    }
  }

  sensing <- aa$SENSING_TIME %||% u$TemporalExtent$RangeDateTime$BeginningDateTime
  sensing <- trimws(strsplit(sensing, ";", fixed = TRUE)[[1]][1])

  platform <- ""
  if (sensor == "S30") {
    uri <- aa$PRODUCT_URI %||% ""
    if (startsWith(uri, "S2")) platform <- paste0("Sentinel-", substr(uri, 2, 3))
  } else {
    lid <- aa$LANDSAT_PRODUCT_ID %||% ""
    if (substr(lid, 1, 2) == "LC" && grepl("^[0-9]{2}$", substr(lid, 3, 4))) {
      platform <- paste0("Landsat-", as.integer(substr(lid, 3, 4)))
    }
  }

  foot <- tryCatch({
    pts <- u$SpatialExtent$HorizontalSpatialDomain$Geometry$GPolygons[[1]]$Boundary$Points
    m <- cbind(vapply(pts, function(p) p$Longitude, 0), vapply(pts, function(p) p$Latitude, 0))
    if (any(m[1, ] != m[nrow(m), ])) m <- rbind(m, m[1, ])
    m
  }, error = function(e) NULL)

  list(sensor = sensor, granule = gid, tile = parts[3], time_token = parts[4],
       sensing = sensing, platform = platform,
       cloud = as_num(aa$CLOUD_COVERAGE), coverage = as_num(aa$SPATIAL_COVERAGE),
       processing_time = aa$HLS_PROCESSING_TIME %||% "",
       urls = urls, foot = foot,
       ref_scale  = as_num(aa$REF_SCALE_FACTOR, 0.0001),
       ang_scale  = as_num(aa$ANG_SCALE_FACTOR, 0.01),
       add_offset = as_num(aa$ADD_OFFSET, 0))
}

# 颗粒足迹是否与站点经纬度外包框相交（平面判断，与足迹坐标一致）
hls_foot_hits <- function(foot, bb) {
  if (is.null(foot)) return(TRUE)
  tryCatch({
    p <- sf::st_sfc(sf::st_polygon(list(foot)))
    b <- sf::st_as_sfc(sf::st_bbox(c(xmin = bb[1], ymin = bb[2], xmax = bb[3], ymax = bb[4])))
    lengths(sf::st_intersects(p, b)) > 0
  }, error = function(e) TRUE)
}

hls_group_sites <- function(group) sort(unique(unlist(lapply(group, `[[`, "sites"))))

# 按（成像时间，传感器）排序
hls_sorted_keys <- function(groups) {
  if (!length(groups)) return(character())
  k <- names(groups)
  t <- vapply(groups, function(g) g[[1]]$sensing, "")
  s <- vapply(groups, function(g) g[[1]]$sensor, "")
  k[order(t, s)]
}

# 逐站点检索；同一颗粒被多个站点检索到时只保留一次
hls_search <- function(sites, start, end, sensors = c("L30", "S30")) {
  gran <- list()
  for (sensor in sensors) {
    sn <- paste0("HLS", sensor)
    for (s in sites) {
      for (it in hls_cmr_search(sn, s$bbox_ll, start, end)) {
        g <- hls_parse_granule(it, sensor)
        if (is.null(gran[[g$granule]])) {
          g$sites <- character()
          gran[[g$granule]] <- g
        }
        gran[[g$granule]]$sites <- union(gran[[g$granule]]$sites, s$name)
      }
    }
    n <- sum(vapply(gran, function(g) g$sensor == sensor, TRUE))
    hls_log(sprintf("CMR %s: %d granules", sn, n))
  }

  # 同一传感器、同一时间标识的颗粒（即同一次过境的不同 MGRS 瓦片）合成一景
  groups <- list()
  for (g in gran) {
    k <- paste(g$sensor, g$time_token, sep = "|")
    groups[[k]] <- c(groups[[k]], list(g))
  }
  list(granules = gran, groups = groups)
}

hls_granule_table <- function(gran) {
  if (!length(gran)) {
    return(data.frame(granule = character(), sensor = character(), tile = character(),
                      sensing_time = character(), platform = character(),
                      cloud_coverage = numeric(), spatial_coverage = numeric(),
                      hls_processing_time = character(), n_files = integer(),
                      sites = character()))
  }
  df <- data.frame(
    granule             = vapply(gran, `[[`, "", "granule"),
    sensor              = vapply(gran, `[[`, "", "sensor"),
    tile                = vapply(gran, `[[`, "", "tile"),
    sensing_time        = vapply(gran, `[[`, "", "sensing"),
    platform            = vapply(gran, `[[`, "", "platform"),
    cloud_coverage      = vapply(gran, `[[`, 0, "cloud"),
    spatial_coverage    = vapply(gran, `[[`, 0, "coverage"),
    hls_processing_time = vapply(gran, `[[`, "", "processing_time"),
    n_files             = vapply(gran, function(g) length(g$urls), 0L),
    sites               = vapply(gran, function(g) paste(sort(g$sites), collapse = ";"), ""),
    stringsAsFactors = FALSE
  )
  rownames(df) <- NULL
  df[order(df$sensing_time, df$granule), ]
}


# ---- 读取 COG 窗口 ----------------------------------------------------------

# 用 token 换取临时签名地址（不跟随跳转，只取 Location）
hls_signed_url <- function(url, token) {
  for (k in 1:5) {
    res <- tryCatch({
      resp <- httr2::request(url) |>
        httr2::req_auth_bearer_token(token) |>
        httr2::req_options(followlocation = 0L) |>
        httr2::req_error(is_error = function(r) FALSE) |>
        httr2::req_timeout(60) |>
        httr2::req_perform()
      st  <- httr2::resp_status(resp)
      loc <- httr2::resp_header(resp, "Location")
      # token 无效时服务器会跳转到 Earthdata 登录页，而不是返回 401
      if (st %in% c(301, 302, 303, 307) && !is.null(loc) && grepl("urs\\.earthdata\\.nasa\\.gov", loc))
        stop(hls_auth_error(sprintf("Earthdata token is invalid, the server asked for a new login (%s)", basename(url))))
      else if (st %in% c(301, 302, 303, 307) && !is.null(loc)) loc
      else if (st %in% c(401, 403))
        stop(hls_auth_error(sprintf("HTTP %d: Earthdata token is invalid, expired, or lacks data access (%s)", st, basename(url))))
      else stop(sprintf("HTTP %d: %s", st, basename(url)))
    }, error = function(e) e)
    if (!inherits(res, "error")) return(res)
    if (k == 5 || inherits(res, "hls_auth_error")) stop(res)
    Sys.sleep(4 * k)
  }
}

is_whole <- function(x) abs(x - round(x)) < 1e-6

# 远程 COG 通过 GDAL 的 /vsicurl/ 按需读取
hls_open_cog <- function(url) {
  if (grepl("^https?://", url)) terra::rast(paste0("/vsicurl/", url)) else terra::rast(url)
}

# 打开一次 COG，读出每个站点的窗口；返回 list(站点名 = list(value, valid, how))
hls_read_many <- function(url, sites, token, categorical, scale = 1, offset = 0) {
  for (k in 1:4) {
    res <- tryCatch({
      r <- hls_open_cog(hls_signed_url(url, token))
      terra::scoff(r) <- cbind(1, 0)        # 读原始 DN，缩放统一在下面做
      e  <- as.vector(terra::ext(r))
      rs <- terra::res(r)
      out <- list()
      for (s in sites) {
        tm <- hls_template(s)
        n  <- s$width * s$height
        aligned <- isTRUE(terra::same.crs(r, tm)) &&
          all(abs(rs - 30) < 1e-6) &&
          is_whole((s$ulx - e[["xmin"]]) / 30) &&
          is_whole((e[["ymax"]] - s$uly) / 30)
        if (aligned) {
          a <- tryCatch(
            terra::values(terra::crop(r, terra::ext(tm), snap = "near", extend = TRUE), mat = FALSE),
            error = function(e) NULL)
          if (is.null(a) || length(a) != n) a <- rep(NA_real_, n)
          how <- "native"
        } else {
          a <- terra::values(terra::project(r, tm, method = if (categorical) "near" else "bilinear"),
                             mat = FALSE)
          how <- "warped"
        }
        valid <- !is.na(a)
        v <- if (categorical) as.numeric(a) else as.numeric(a) * scale + offset
        out[[s$name]] <- list(value = v, valid = valid, how = how)
      }
      out
    }, error = function(e) e)
    if (!inherits(res, "error")) return(res)
    if (k == 4 || inherits(res, "hls_auth_error")) stop(res)
    Sys.sleep(5 * k)
  }
}

hls_band_list <- function(sensor, urls) {
  c(names(HLS_BANDS[[sensor]])[names(HLS_BANDS[[sensor]]) %in% names(urls)], "Fmask")
}

hls_write_tif <- function(s, mat, layer_names, tags, path) {
  r <- hls_template(s, nlyrs = ncol(mat))
  terra::values(r) <- mat
  names(r) <- layer_names
  terra::metags(r) <- setNames(gsub("=", ":", tags, fixed = TRUE), names(tags))  # terra 把 "=" 当分隔符
  tmp <- sub("\\.tif$", ".part.tif", path)
  terra::writeRaster(r, tmp, overwrite = TRUE, datatype = "FLT4S", NAflag = NaN,
                     gdal = c("COMPRESS=LZW", "PREDICTOR=3"))
  if (file.exists(path)) unlink(path)
  file.rename(tmp, path)
}


# ---- 处理一景 ---------------------------------------------------------------

# group：同一传感器 + 时间标识的若干颗粒；sites：这一景需要处理的站点
# 先用与站点同一 UTM 带的瓦片（无需重采样），其余瓦片只用来补空缺
hls_process <- function(group, sites, token, outs) {
  sensor <- group[[1]]$sensor
  bands  <- hls_band_list(sensor, group[[1]]$urls)
  nb     <- length(bands)

  R <- A <- used <- list()
  for (s in sites) {
    N <- s$width * s$height
    R[[s$name]]    <- matrix(NA_real_, N, nb)
    A[[s$name]]    <- matrix(NA_real_, N, 4)
    used[[s$name]] <- character()
  }

  cov <- vapply(group, `[[`, 0, "coverage")
  ord <- group[order(-cov, na.last = TRUE)]

  for (native_pass in c(TRUE, FALSE)) {
    for (g in ord) {
      zone <- as.integer(substr(g$tile, 2, 3))
      cand <- Filter(function(s) ((s$epsg %% 100 == zone) == native_pass) &&
                       hls_foot_hits(g$foot, s$bbox_ll), sites)
      if (!length(cand)) next
      need <- lapply(cand, function(s) {
        m <- R[[s$name]]
        s$inside & (is.na(m[, 1]) | is.na(m[, nb]))
      })
      names(need) <- vapply(cand, `[[`, "", "name")
      cand <- cand[vapply(need, any, TRUE)]
      if (!length(cand)) next

      miss <- setdiff(c(bands, HLS_ANGLES), names(g$urls))
      if (length(miss)) {
        hls_log("  WARNING", g$granule, "missing files:", paste(miss, collapse = ","))
        next
      }

      fm <- hls_read_many(g$urls[["Fmask"]], cand, token, categorical = TRUE)
      take <- lapply(cand, function(s) need[[s$name]] & fm[[s$name]]$valid)
      names(take) <- vapply(cand, `[[`, "", "name")
      cand <- cand[vapply(take, any, TRUE)]
      if (!length(cand)) next

      hows <- list()
      for (s in cand) {
        n <- s$name
        R[[n]][take[[n]], nb] <- fm[[n]]$value[take[[n]]]
        hows[[n]] <- fm[[n]]$how
      }

      for (i in seq_len(nb - 1)) {
        b <- bands[i]
        thermal <- sensor == "L30" && b %in% c("B10", "B11")
        sc  <- if (thermal) 0.01 else g$ref_scale
        off <- if (thermal) 0 else g$add_offset
        res <- hls_read_many(g$urls[[b]], cand, token, categorical = FALSE, scale = sc, offset = off)
        for (s in cand) {
          n <- s$name
          R[[n]][take[[n]], i] <- res[[n]]$value[take[[n]]]
          hows[[n]] <- union(hows[[n]], res[[n]]$how)
        }
      }

      for (i in seq_along(HLS_ANGLES)) {
        res <- hls_read_many(g$urls[[HLS_ANGLES[i]]], cand, token, categorical = FALSE,
                             scale = g$ang_scale)
        for (s in cand) {
          n <- s$name
          A[[n]][take[[n]], i] <- res[[n]]$value[take[[n]]]
        }
      }

      for (s in cand) {
        n <- s$name
        used[[n]] <- c(used[[n]], sprintf("%s:%dpx:%s", g$tile, sum(take[[n]]),
                                          paste(sort(hows[[n]]), collapse = "/")))
      }
    }
  }

  result <- list()
  for (s in sites) {
    n <- s$name
    inside <- s$inside
    valid <- inside & !is.na(R[[n]][, 1]) & !is.na(R[[n]][, nb])
    if (!any(valid)) {
      result[[n]] <- list(valid = 0, clear = 0, used = "", written = FALSE)
      next
    }
    tags <- c(
      source       = "NASA LP DAAC HLS v2.0 (Earthdata), COG windows",
      sensor       = sensor,
      granules     = paste(vapply(group, `[[`, "", "granule"), collapse = ";"),
      tiles_used   = paste(used[[n]], collapse = ";"),
      sensing_time = group[[1]]$sensing,
      platform     = group[[1]]$platform,
      aoi          = n,
      scaling      = "reflectance: DN*REF_SCALE_FACTOR+ADD_OFFSET (granule metadata); L30 B10/B11: DN*0.01 (deg C); angles: DN*ANG_SCALE_FACTOR (deg)",
      fmask_bits   = "0 cirrus,1 cloud,2 adjacent cloud/shadow,3 cloud shadow,4 snow/ice,5 water,6-7 aerosol level",
      created_utc  = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    )
    layer_names <- c(paste0(bands[-nb], "_", HLS_BANDS[[sensor]][bands[-nb]]), "Fmask")
    hls_write_tif(s, R[[n]], layer_names, tags, outs[[n]][1])
    hls_write_tif(s, A[[n]], HLS_ANGLES, tags, outs[[n]][2])

    fmi <- R[[n]][, nb]
    fmi[is.na(fmi)] <- 255
    clear <- valid & bitwAnd(as.integer(fmi), 30L) == 0   # 位 1~4：云、邻近云/阴影、云阴影、雪冰
    result[[n]] <- list(
      valid   = sum(valid) / sum(inside),
      clear   = sum(clear) / sum(inside),
      used    = paste(used[[n]], collapse = ";"),
      sza     = if (any(!is.na(A[[n]][, 1]))) mean(A[[n]][, 1], na.rm = TRUE) else NULL,
      vza     = if (any(!is.na(A[[n]][, 3]))) mean(A[[n]][, 3], na.rm = TRUE) else NULL,
      written = TRUE
    )
  }
  result
}

# 单个任务（主进程或子进程中运行）
hls_task <- function(sp) {
  hls_gdal_setup()
  tryCatch({
    res <- hls_process(sp$group, sp$sites, sp$token, sp$outs)
    for (n in names(res)) res[[n]]$granules <- sp$gids
    list(key = sp$key, res = res, error = NULL, auth = FALSE)
  }, error = function(e) list(key = sp$key, res = NULL, error = conditionMessage(e),
                              auth = inherits(e, "hls_auth_error")))
}


# ---- 主流程 -----------------------------------------------------------------

#' @param shp_paths  站点 .shp 路径（字符向量）
#' @param out_dir    输出文件夹
#' @param start,end  检索时间（UTC，含首尾），"YYYY-MM-DD"
#' @param buffer_m   站点边界外扩距离（米）
#' @param sensors    "L30"、"S30" 或两者
#' @param token_file token 文件（环境变量 EARTHDATA_TOKEN 优先）
#' @param workers    并行进程数
#' @param only       只处理这些日期（"YYYYMMDD"），一般用于测试
hls_run <- function(shp_paths, out_dir, start, end, buffer_m = 30,
                    sensors = c("L30", "S30"), token_file = NULL,
                    workers = 1, only = NULL) {
  hls_gdal_setup()
  start <- format(as.Date(start))
  end   <- format(as.Date(end))
  only  <- only[nzchar(only %||% character())]

  sites <- hls_load_sites(shp_paths, buffer_m)
  site_names <- vapply(sites, `[[`, "", "name")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  out_dir <- normalizePath(out_dir, winslash = "/")

  for (s in sites) {
    d <- file.path(out_dir, s$name)
    dir.create(d, showWarnings = FALSE)
    m <- hls_template(s)
    terra::values(m) <- as.integer(s$inside)
    terra::writeRaster(m, file.path(d, "aoi_mask_30m.tif"), overwrite = TRUE,
                       datatype = "INT1U", gdal = "COMPRESS=LZW")
    hls_log(sprintf("Site %s  EPSG:%d  %dx%d px  %d px inside AOI",
                    s$name, s$epsg, s$width, s$height, sum(s$inside)))
  }

  sr <- hls_search(sites, start, end, sensors)
  groups <- sr$groups
  hls_write_csv(hls_granule_table(sr$granules), file.path(out_dir, "granules_cmr.csv"))

  all_keys <- hls_sorted_keys(groups)
  keys <- all_keys
  if (length(only)) {
    d8 <- vapply(groups[keys], function(g) gsub("-", "", substr(g[[1]]$sensing, 1, 10)), "")
    keys <- keys[d8 %in% only]
  }
  gsites <- lapply(groups[keys], hls_group_sites)

  # 每个站点按自己的观测序列编号 T###
  fname <- list()
  for (n in site_names) {
    seen <- integer()
    mine <- all_keys[vapply(groups[all_keys], function(g) n %in% hls_group_sites(g), TRUE)]
    for (i in seq_along(mine)) {
      k  <- mine[i]
      s0 <- groups[[k]][[1]]$sensing
      base <- sprintf("%s_%s", groups[[k]][[1]]$sensor, gsub("-", "", substr(s0, 1, 10)))
      seen[base] <- (if (is.na(seen[base])) 0L else seen[base]) + 1L
      suffix <- if (seen[base] == 1) "" else paste0("_", substr(s0, 12, 13), substr(s0, 15, 16))
      fname[[paste(n, k, sep = "||")]] <- sprintf("T%03d_%s%s", i - 1, base, suffix)
    }
  }
  nm <- function(n, k) fname[[paste(n, k, sep = "||")]]

  n_sa <- sum(lengths(gsites))
  n_gr <- sum(vapply(groups[keys], length, 0L))
  hls_log(sprintf("%d acquisitions (%d granules) serving %d site-acquisitions", length(keys), n_gr, n_sa))

  done_path <- file.path(out_dir, "_done.json")
  done <- if (file.exists(done_path)) jsonlite::read_json(done_path, simplifyVector = FALSE) else list()
  save_done <- function() {
    tmp <- paste0(done_path, ".tmp")
    jsonlite::write_json(done, tmp, auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null")
    file.rename(tmp, done_path)
  }

  token <- ""
  if (length(keys)) {
    token <- hls_load_token(token_file)
    hls_check_token(token)
  }
  S <- setNames(sites, site_names)

  specs <- list()
  n_skip <- 0
  for (k in keys) {
    gids <- sort(vapply(groups[[k]], `[[`, "", "granule"))
    todo <- Filter(function(n) {
      prev <- done[[paste(n, nm(n, k), sep = "|")]]
      !(!is.null(prev) && identical(sort(unlist(prev$granules)), gids))
    }, gsites[[k]])
    if (!length(todo)) {
      n_skip <- n_skip + 1
      next
    }
    outs <- lapply(todo, function(n) {
      base <- file.path(out_dir, n, nm(n, k))
      c(paste0(base, ".tif"), paste0(base, "_angles.tif"))
    })
    names(outs) <- todo
    specs[[length(specs) + 1]] <- list(key = k, group = groups[[k]], sites = unname(S[todo]),
                                       outs = outs, gids = gids, token = token)
  }
  if (n_skip) hls_log(sprintf("Already done, skipped %d acquisitions", n_skip))

  # 多进程：子进程重新加载本文件；失败时退回单进程
  run_one <- function(sp) hls_task(sp)
  environment(run_one) <- globalenv()
  cl <- NULL
  core <- getOption("hls.core_file")
  if (workers > 1 && length(specs) > 1 && !is.null(core) && file.exists(core)) {
    cl <- tryCatch({
      x <- parallel::makeCluster(min(workers, length(specs)))
      init <- function(f) { source(f, encoding = "UTF-8"); invisible(NULL) }
      environment(init) <- globalenv()
      parallel::clusterCall(x, init, core)
      x
    }, error = function(e) {
      hls_log("Could not start worker processes, running in a single process:", conditionMessage(e))
      NULL
    })
  }
  if (!is.null(cl)) {
    on.exit(parallel::stopCluster(cl), add = TRUE)
    hls_log(sprintf("Using %d worker processes", length(cl)))
  }

  t0 <- Sys.time()
  n_total <- length(specs)
  i <- 0
  auth_failed <- FALSE
  if (n_total > 0) {
    chunk <- if (is.null(cl)) 1 else length(cl) * 2
    for (st in seq(1, n_total, by = chunk)) {
      part <- specs[st:min(n_total, st + chunk - 1)]
      outs <- if (is.null(cl)) lapply(part, run_one) else parallel::clusterApplyLB(cl, part, run_one)
      for (o in outs) {
        i <- i + 1
        k <- o$key
        g1 <- groups[[k]][[1]]
        if (!is.null(o$error)) {
          hls_log(sprintf("FAILED %d/%d %s %s: %s", i, n_total, g1$sensor,
                          substr(g1$sensing, 1, 16), substr(o$error, 1, 200)))
          auth_failed <- auth_failed || isTRUE(o$auth)
          next
        }
        for (n in names(o$res)) done[[paste(n, nm(n, k), sep = "|")]] <- o$res[[n]]
        save_done()
        info <- paste(vapply(names(o$res), function(n)
          sprintf("%s:%.2f/%.2f", n, o$res[[n]]$valid, o$res[[n]]$clear), ""), collapse = ",")
        hls_log(sprintf("DONE %d/%d %s %s sites=%s (%.0f s)", i, n_total, g1$sensor,
                        substr(g1$sensing, 1, 16), info,
                        as.numeric(difftime(Sys.time(), t0, units = "secs"))))
      }
      if (auth_failed) {
        hls_log("Earthdata denied access, remaining downloads stopped. Update the token and run again to resume.")
        break
      }
    }
  }

  # 每个站点的元数据表
  failed <- 0
  for (n in site_names) {
    rows <- list()
    for (k in all_keys) {
      if (is.null(fname[[paste(n, k, sep = "||")]])) next
      r <- done[[paste(n, nm(n, k), sep = "|")]]
      if (is.null(r)) {
        failed <- failed + (k %in% keys && n %in% gsites[[k]])
        next
      }
      if (!isTRUE(r$written)) next
      g  <- groups[[k]]
      s0 <- g[[1]]$sensing
      rows[[length(rows) + 1]] <- data.frame(
        tag                 = strsplit(nm(n, k), "_", fixed = TRUE)[[1]][1],
        file                = paste0(nm(n, k), ".tif"),
        sensor              = g[[1]]$sensor,
        date                = substr(s0, 1, 10),
        datetime_utc        = paste(substr(s0, 1, 10), substr(s0, 12, 16)),
        granule_time_token  = g[[1]]$time_token,
        platform            = g[[1]]$platform,
        cloud_cover         = round(mean(vapply(g, `[[`, 0, "cloud")), 2),
        spatial_coverage    = round(mean(vapply(g, `[[`, 0, "coverage")), 2),
        aoi_valid_frac      = round(as.numeric(r$valid), 4),
        aoi_clear_frac      = round(as.numeric(r$clear), 4),
        mean_SZA            = if (is.null(r$sza)) NA else round(as.numeric(r$sza), 2),
        mean_VZA            = if (is.null(r$vza)) NA else round(as.numeric(r$vza), 2),
        tiles_used          = r$used %||% "",
        granules            = paste(unlist(r$granules), collapse = ";"),
        hls_processing_time = paste(sort(unique(vapply(g, `[[`, "", "processing_time"))), collapse = ";"),
        stringsAsFactors = FALSE
      )
    }
    df <- if (length(rows)) do.call(rbind, rows) else data.frame(tag = character())
    hls_write_csv(df, file.path(out_dir, n, sprintf("HLS_%s_meta_Earthdata.csv", n)))
    hls_log(sprintf("Site %s: %d outputs", n, nrow(df)))
  }

  hls_log(sprintf("SUMMARY: %d acquisitions, %d site-acquisitions failed -> %s", length(keys), failed, out_dir))
  invisible(list(acquisitions = length(keys), failed = failed, out_dir = out_dir))
}
