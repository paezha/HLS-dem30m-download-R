# =============================================================================
# 多站点卫星数据下载 —— 图形界面（Shiny）
#   HLS 影像（Landsat 8/9 + Sentinel-2，30 m）与 GEDTM30 地形（DTM，30 m）
# 启动：双击「启动界面.bat」，或在 R 中运行 shiny::runApp("本文件夹路径")
# =============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(leaflet)
})

APP_DIR   <- normalizePath(".", winslash = "/")
CORE_FILE <- file.path(APP_DIR, "hls_sites_core.R")
DTM_FILE  <- file.path(APP_DIR, "gedtm30_core.R")
source(CORE_FILE, encoding = "UTF-8")
source(DTM_FILE, encoding = "UTF-8")
options(hls.core_file = CORE_FILE)

APP_DATA_DIR <- tools::R_user_dir("dem30mDownloadR", "data")
if (!dir.exists(APP_DATA_DIR) &&
    !dir.create(APP_DATA_DIR, recursive = TRUE, showWarnings = FALSE)) {
  stop("Cannot create the per-user application data directory: ", APP_DATA_DIR)
}
SETTINGS_FILE       <- file.path(APP_DATA_DIR, "settings.json")
DEFAULT_TOKEN_FILE  <- file.path(APP_DATA_DIR, "earthdata_token.txt")
DEFAULT_OT_KEY_FILE <- file.path(APP_DATA_DIR, "opentopography_key.txt")
IS_WINDOWS          <- .Platform$OS.type == "windows"

# 下载任务放在应用级别，浏览器页面关闭后重新打开仍能看到进度
# （存在 options 里，app.R 被重新加载时状态也不会丢）
if (is.null(getOption("hls.job"))) {
  JOB <- new.env()
  JOB$proc <- NULL
  JOB$log_file <- NULL
  JOB$out_dir <- NULL
  JOB$started <- NULL
  JOB$final <- NULL
  JOB$n_sessions <- 0
  options(hls.job = JOB)
}
JOB <- getOption("hls.job")


# ---- 设置的保存与读取（不保存 token） ---------------------------------------

load_settings <- function() {
  d <- list(shp = "", out_dir = file.path(APP_DATA_DIR, "output"), tasks = c("hls", "dtm"),
            start = as.character(Sys.Date() - 90), end = as.character(Sys.Date()),
            sensors = c("L30", "S30"), buffer = 30, workers = 2,
            token_file = DEFAULT_TOKEN_FILE,
            dtm_buffer = 60, dtm_res = 30, dtm_crs = "", ot_key_file = DEFAULT_OT_KEY_FILE)
  if (file.exists(SETTINGS_FILE)) {
    s <- tryCatch(jsonlite::read_json(SETTINGS_FILE, simplifyVector = TRUE), error = function(e) list())
    for (k in intersect(names(s), names(d))) d[[k]] <- s[[k]]
  }
  d
}

save_settings <- function(input) {
  s <- list(shp = input$shp, out_dir = input$out_dir, tasks = input$tasks,
            start = as.character(input$dates[1]), end = as.character(input$dates[2]),
            sensors = input$sensors, buffer = input$buffer, workers = input$workers,
            token_file = input$token_file,
            dtm_buffer = input$dtm_buffer, dtm_res = input$dtm_res, dtm_crs = input$dtm_crs,
            ot_key_file = input$ot_key_file)
  try(jsonlite::write_json(s, SETTINGS_FILE, auto_unbox = TRUE, pretty = TRUE), silent = TRUE)
}


# ---- 小工具 ------------------------------------------------------------------

split_paths <- function(txt) {
  p <- trimws(strsplit(txt %||% "", "\n", fixed = TRUE)[[1]])
  p <- gsub('^"|"$', "", p)
  unique(p[nzchar(p) & !startsWith(p, "#")])
}

notify <- function(msg, type = "message", duration = 6) {
  showNotification(msg, type = type, duration = duration)
}

job_running <- function() !is.null(JOB$proc) && JOB$proc$is_alive()

tail_lines <- function(path, n = 400) {
  if (is.null(path) || !file.exists(path)) return(character())
  x <- tryCatch(readLines(path, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
  if (length(x) > n) x <- x[(length(x) - n + 1):length(x)]
  x
}

fmt_secs <- function(s) {
  s <- round(as.numeric(s))
  sprintf("%02d:%02d:%02d", s %/% 3600, (s %% 3600) %/% 60, s %% 60)
}

# 读取 token 的过期时间，只显示状态，不显示内容
token_state <- function(token_text, token_file) {
  tok <- trimws(token_text %||% "")
  src <- "entered in the app"
  if (!nzchar(tok) && nzchar(Sys.getenv("EARTHDATA_TOKEN"))) {
    tok <- trimws(Sys.getenv("EARTHDATA_TOKEN")); src <- "EARTHDATA_TOKEN environment variable"
  }
  if (!nzchar(tok) && nzchar(token_file %||% "") && file.exists(token_file)) {
    tok <- tryCatch(hls_load_token(token_file), error = function(e) ""); src <- "token file"
  }
  if (!nzchar(tok)) return(list(ok = FALSE, text = "No token found"))
  ex <- hls_token_expiry(tok)
  if (is.na(ex)) return(list(ok = TRUE, text = paste0("Token loaded (", src, "), expiry date unknown")))
  left <- as.numeric(difftime(ex, Sys.time(), units = "days"))
  txt <- sprintf("Source: %s; valid until %s UTC", src, format(ex, "%Y-%m-%d %H:%M", tz = "UTC"))
  if (left <= 0) list(ok = FALSE, text = paste0(txt, " (EXPIRED)"))
  else list(ok = TRUE, text = sprintf("%s (%.0f days left)", txt, floor(left)))
}

ot_key_state <- function(key_text, key_file) {
  if (nzchar(trimws(key_text %||% ""))) return(list(ok = TRUE, text = "Key entered in the app"))
  if (nzchar(Sys.getenv("OPENTOPOGRAPHY_API_KEY"))) {
    return(list(ok = TRUE, text = "Using the OPENTOPOGRAPHY_API_KEY environment variable"))
  }
  if (nzchar(key_file %||% "") && file.exists(key_file)) {
    k <- tryCatch(dtm_load_key(key_file), error = function(e) "")
    if (nzchar(k)) return(list(ok = TRUE, text = "Key loaded from file"))
    return(list(ok = FALSE, text = "Invalid key file: it must contain only the key"))
  }
  list(ok = FALSE, text = "No OpenTopography API key found")
}

band_of <- function(r, suffix) {
  i <- grep(paste0("_", suffix, "$"), names(r))
  if (length(i)) i[1] else NA_integer_
}


# ---- 界面 --------------------------------------------------------------------

ui <- function(request) {
  st <- load_settings()
  page_sidebar(
    title = "Multi-site Satellite Data Downloader (HLS imagery + GEDTM30 terrain)",
    theme = bs_theme(version = 5, bootswatch = "flatly", base_font = "Segoe UI, Helvetica, Arial, sans-serif"),
    fillable = FALSE,
    tags$head(tags$style(HTML("
      #log { height: 540px; overflow-y: auto; white-space: pre-wrap; font-size: 12px;
             background: #1f2430; color: #d8dee9; padding: 10px; border-radius: 6px; }
      .btn-row .btn { margin: 0 6px 6px 0; }
      .tok-ok  { color: #18794e; font-size: 12px; }
      .tok-bad { color: #c0392b; font-size: 12px; }
    ")),
    tags$script(HTML("
      $(document).on('shiny:value', function(e) {
        if (e.name === 'log') setTimeout(function() {
          var el = document.getElementById('log'); if (el) el.scrollTop = el.scrollHeight; }, 50);
      });"))),

    sidebar = sidebar(
      width = 400, open = "always",
      textAreaInput("shp", "Site vectors (.shp, one path per line)", value = st$shp, rows = 4,
                    placeholder = "D:/sites/site_a.shp\nD:/sites/site_b.shp"),
      div(class = "btn-row",
          actionButton("pick_shp", "Add .shp...", class = "btn-sm btn-outline-secondary"),
          actionButton("pick_list", "Import list file...", class = "btn-sm btn-outline-secondary"),
          actionButton("clear_shp", "Clear", class = "btn-sm btn-outline-secondary")),
      textInput("out_dir", "Output folder", value = st$out_dir),
      div(class = "btn-row", actionButton("pick_out", "Browse...", class = "btn-sm btn-outline-secondary")),
      checkboxGroupInput("tasks", "Download",
                         choices = c("HLS imagery" = "hls", "GEDTM30 terrain (DTM)" = "dtm"),
                         selected = st$tasks, inline = TRUE),
      accordion(
        open = "HLS settings",
        accordion_panel(
          "HLS settings",
          dateRangeInput("dates", "Date range (UTC, inclusive)", start = st$start, end = st$end,
                         separator = " to "),
          checkboxGroupInput("sensors", "Products",
                             choices = c("HLSL30 (Landsat 8/9)" = "L30", "HLSS30 (Sentinel-2)" = "S30"),
                             selected = st$sensors, inline = TRUE),
          layout_columns(
            numericInput("buffer", "Buffer (m)", value = st$buffer, min = 0, step = 10),
            numericInput("workers", "Parallel workers", value = st$workers, min = 1, max = 8, step = 1)
          ),
          textInput("only", "Only these dates (optional, for testing)", placeholder = "20260705 20260712"),
          passwordInput("token", "Earthdata token (leave empty to use the env variable or token file)"),
          textInput("token_file", "Token file (token on the first line)", value = st$token_file),
          div(class = "btn-row", actionButton("pick_token", "Browse...", class = "btn-sm btn-outline-secondary")),
          uiOutput("token_status")
        ),
        accordion_panel(
          "DTM settings",
          layout_columns(
            numericInput("dtm_buffer", "Buffer (m)", value = st$dtm_buffer, min = 0, step = 10),
            numericInput("dtm_res", "Resolution (m)", value = st$dtm_res, min = 1, step = 5)
          ),
          textInput("dtm_crs", "Target CRS (empty = automatic UTM)", value = st$dtm_crs, placeholder = "EPSG:32617"),
          checkboxInput("dtm_overwrite", "Re-download if output already exists", value = FALSE),
          passwordInput("ot_key", "OpenTopography API key (leave empty to use the env variable or key file)"),
          textInput("ot_key_file", "Key file (key only)", value = st$ot_key_file),
          div(class = "btn-row", actionButton("pick_ot_key", "Browse...", class = "btn-sm btn-outline-secondary")),
          uiOutput("ot_key_status")
        )
      ),
      hr(),
      div(class = "btn-row",
          actionButton("preview", "Load sites", class = "btn-outline-primary"),
          actionButton("search", "Search only", class = "btn-outline-primary")),
      div(class = "btn-row",
          actionButton("start", "Start download", class = "btn-primary"),
          actionButton("stop", "Stop", class = "btn-danger"))
    ),

    navset_card_underline(
      id = "tabs",
      nav_panel("Sites", value = "sites",
                leafletOutput("map", height = 440),
                br(),
                tableOutput("site_tbl")),
      nav_panel("Search results", value = "search",
                uiOutput("search_summary"),
                div(style = "max-height: 560px; overflow: auto;", tableOutput("gran_tbl")),
                uiOutput("dtm_plan_head"),
                tableOutput("dtm_plan_tbl")),
      nav_panel("Log", value = "log",
                uiOutput("run_status"),
                verbatimTextOutput("log")),
      nav_panel("Results", value = "result",
                layout_columns(
                  col_widths = c(4, 8),
                  card(
                    selectInput("res_site", "Site", choices = character()),
                    selectInput("res_file", "File", choices = character()),
                    radioButtons("res_show", "Display",
                                 c("True colour" = "rgb", "False colour (NIR-R-G)" = "cir", "NDVI" = "ndvi", "Fmask cloud mask" = "fmask"),
                                 selected = "rgb"),
                    helpText("GEDTM30 files are shown as elevation over hillshade."),
                    actionButton("res_refresh", "Refresh", class = "btn-sm btn-outline-secondary")
                  ),
                  card(plotOutput("res_plot", height = 460))
                ),
                h6("Metadata"),
                div(style = "max-height: 420px; overflow: auto;", tableOutput("meta_tbl")))
    )
  )
}


# ---- 服务端 ------------------------------------------------------------------

server <- function(input, output, session) {
  JOB$n_sessions <- JOB$n_sessions + 1
  session$onSessionEnded(function() {
    JOB$n_sessions <- JOB$n_sessions - 1
    # 页面全部关闭且没有下载任务时退出程序；等几秒，避免刷新页面时误退出
    later::later(function() if (JOB$n_sessions <= 0 && !job_running()) stopApp(), 5)
  })

  rv <- reactiveValues(sites = NULL, search = NULL, log = character(), status = "idle", refresh = 0)

  shp_paths <- reactive(split_paths(input$shp))

  # -- 文件选择（Windows 系统对话框，可能出现在浏览器窗口后面）
  observeEvent(input$pick_shp, {
    if (!IS_WINDOWS) return(notify("File dialogs are not available on this system, please type the path", "warning"))
    f <- tryCatch(utils::choose.files(caption = "Select site vectors (multiple allowed)", multi = TRUE,
                                      filters = matrix(c("Shapefile (*.shp)", "*.shp"), 1)),
                  error = function(e) character())
    if (length(f)) {
      p <- unique(c(shp_paths(), normalizePath(f, winslash = "/")))
      updateTextAreaInput(session, "shp", value = paste(p, collapse = "\n"))
    }
  })

  observeEvent(input$pick_list, {
    if (!IS_WINDOWS) return(notify("File dialogs are not available on this system, please type the path", "warning"))
    f <- tryCatch(utils::choose.files(caption = "Select a list file (one .shp per line)", multi = FALSE,
                                      filters = matrix(c("Text files (*.txt)", "*.txt"), 1)),
                  error = function(e) character())
    if (length(f)) {
      p <- tryCatch(hls_read_list(f), error = function(e) { notify(conditionMessage(e), "error"); NULL })
      if (length(p)) updateTextAreaInput(session, "shp", value = paste(unique(c(shp_paths(), p)), collapse = "\n"))
    }
  })

  observeEvent(input$clear_shp, updateTextAreaInput(session, "shp", value = ""))

  observeEvent(input$pick_out, {
    if (!IS_WINDOWS) return(notify("File dialogs are not available on this system, please type the path", "warning"))
    d <- tryCatch(utils::choose.dir(default = input$out_dir, caption = "Select output folder"),
                  error = function(e) NA)
    if (!is.na(d)) updateTextInput(session, "out_dir", value = normalizePath(d, winslash = "/"))
  })

  observeEvent(input$pick_token, {
    if (!IS_WINDOWS) return(notify("File dialogs are not available on this system, please type the path", "warning"))
    f <- tryCatch(utils::choose.files(caption = "Select token file", multi = FALSE), error = function(e) character())
    if (length(f)) updateTextInput(session, "token_file", value = normalizePath(f, winslash = "/"))
  })

  observeEvent(input$pick_ot_key, {
    if (!IS_WINDOWS) return(notify("File dialogs are not available on this system, please type the path", "warning"))
    f <- tryCatch(utils::choose.files(caption = "Select OpenTopography key file", multi = FALSE),
                  error = function(e) character())
    if (length(f)) updateTextInput(session, "ot_key_file", value = normalizePath(f, winslash = "/"))
  })

  output$token_status <- renderUI({
    s <- token_state(input$token, input$token_file)
    div(class = if (s$ok) "tok-ok" else "tok-bad", s$text)
  })

  output$ot_key_status <- renderUI({
    s <- ot_key_state(input$ot_key, input$ot_key_file)
    div(class = if (s$ok) "tok-ok" else "tok-bad", s$text)
  })

  # -- 输入检查
  check_common <- function() {
    p <- shp_paths()
    if (!length(p)) { notify("Please add site vector files first", "warning"); return(FALSE) }
    bad <- p[!file.exists(p)]
    if (length(bad)) { notify(paste("File not found:", bad[1]), "error"); return(FALSE) }
    if (!length(input$tasks)) { notify("Select at least one item to download", "warning"); return(FALSE) }
    if ("hls" %in% input$tasks) {
      if (!length(input$sensors)) { notify("HLS: select at least one product", "warning"); return(FALSE) }
      if (any(is.na(input$dates)) || input$dates[1] > input$dates[2]) {
        notify("HLS: invalid date range", "warning"); return(FALSE)
      }
      if (is.na(input$buffer) || input$buffer < 0) { notify("HLS: buffer cannot be negative", "warning"); return(FALSE) }
    }
    if ("dtm" %in% input$tasks) {
      if (is.na(input$dtm_buffer) || input$dtm_buffer < 0) { notify("DTM: buffer cannot be negative", "warning"); return(FALSE) }
      if (is.na(input$dtm_res) || input$dtm_res <= 0) { notify("DTM: resolution must be greater than 0", "warning"); return(FALSE) }
    }
    TRUE
  }

  dtm_crs_value <- function() {
    x <- trimws(input$dtm_crs %||% "")
    if (!nzchar(x)) NULL else if (grepl("^[0-9]+$", x)) as.integer(x) else x
  }

  load_sites <- function() {
    s <- withProgress(message = "Reading site vectors...", value = 0.5,
                      tryCatch(hls_load_sites(shp_paths(), input$buffer),
                               error = function(e) { notify(conditionMessage(e), "error", 10); NULL }))
    rv$sites <- s
    s
  }

  observeEvent(input$preview, {
    if (!length(shp_paths())) return(notify("Please add site vector files first", "warning"))
    if (!is.null(load_sites())) nav_select("tabs", "sites")
  })

  # -- 站点地图
  output$map <- renderLeaflet({
    m <- leaflet() |>
      addTiles(group = "Map") |>
      addProviderTiles(providers$Esri.WorldImagery, group = "Imagery") |>
      addLayersControl(baseGroups = c("Imagery", "Map"), overlayGroups = c("Sites", "Buffer"),
                       options = layersControlOptions(collapsed = FALSE))
    s <- rv$sites
    if (is.null(s)) return(setView(m, 0, 20, 2))
    for (x in s) {
      m <- addPolygons(m, data = sf::st_sf(geometry = x$aoi_ll), group = "Buffer",
                       color = "#f39c12", weight = 1.5, dashArray = "5", fillOpacity = 0.05)
      shp <- sf::st_sf(geometry = sf::st_cast(x$shp_ll, warn = FALSE))
      gt <- as.character(sf::st_geometry_type(x$shp_ll))[1]
      if (grepl("POLYGON", gt)) {
        m <- addPolygons(m, data = shp, group = "Sites", color = "#e74c3c", weight = 2,
                         fillOpacity = 0.15, label = x$name)
      } else if (grepl("POINT", gt)) {
        m <- addCircleMarkers(m, data = sf::st_cast(shp, "POINT", warn = FALSE), group = "Sites",
                              radius = 5, color = "#e74c3c", label = x$name)
      } else {
        m <- addPolylines(m, data = shp, group = "Sites", color = "#e74c3c", weight = 2, label = x$name)
      }
    }
    bb <- do.call(rbind, lapply(s, `[[`, "bbox_ll"))
    fitBounds(m, min(bb[, 1]), min(bb[, 2]), max(bb[, 3]), max(bb[, 4]))
  })

  output$site_tbl <- renderTable({
    req(rv$sites)
    hls_sites_table(rv$sites)
  }, striped = TRUE, spacing = "s", width = "100%")

  # -- 仅检索
  observeEvent(input$search, {
    if (!check_common()) return()
    save_settings(input)
    rv$search <- NULL
    rv$dtm_plans <- NULL
    if ("hls" %in% input$tasks) {
      s <- load_sites()
      if (is.null(s)) return()
      res <- withProgress(message = "Searching NASA CMR...", value = 0.5,
                          tryCatch(hls_search(s, as.character(input$dates[1]), as.character(input$dates[2]),
                                              input$sensors),
                                   error = function(e) { notify(conditionMessage(e), "error", 10); NULL }))
      rv$search <- res
    }
    if ("dtm" %in% input$tasks) {
      # DTM 只检查范围和输出网格，不访问网络
      rv$dtm_plans <- lapply(shp_paths(), function(f) {
        tryCatch(dtm_plan(f, input$dtm_buffer, input$dtm_res, dtm_crs_value()),
                 error = function(e) list(name = tools::file_path_sans_ext(basename(f)),
                                          error = conditionMessage(e)))
      })
    }
    nav_select("tabs", "search")
  })

  output$dtm_plan_head <- renderUI({
    req(rv$dtm_plans)
    tagList(hr(), h6("GEDTM30 terrain (DTM) request check"),
            p(class = "text-muted small", "Computed request extents and output grids only; nothing has been downloaded yet."))
  })

  output$dtm_plan_tbl <- renderTable({
    req(rv$dtm_plans)
    ok <- Filter(function(p) is.null(p$error), rv$dtm_plans)
    bad <- Filter(function(p) !is.null(p$error), rv$dtm_plans)
    tbl <- if (length(ok)) cbind(dtm_plan_table(ok), Status = "Ready") else NULL
    if (length(bad)) {
      err <- data.frame(Site = vapply(bad, `[[`, "", "name"), Status = vapply(bad, `[[`, "", "error"),
                        check.names = FALSE)
      tbl <- if (is.null(tbl)) err else merge(tbl, err, all = TRUE, sort = FALSE)
    }
    tbl
  }, striped = TRUE, spacing = "xs", width = "100%")

  output$search_summary <- renderUI({
    res <- rv$search
    if (is.null(res)) {
      if (!is.null(rv$dtm_plans)) return(NULL)
      return(p("Click \"Search only\" to list available imagery for the date range and check the DTM request."))
    }
    gt <- hls_granule_table(res$granules)
    keys <- names(res$groups)
    n_l <- sum(startsWith(keys, "L30")); n_s <- sum(startsWith(keys, "S30"))
    layout_columns(
      value_box("Granules (tiles)", nrow(gt), theme = "primary"),
      value_box("Acquisitions", length(keys), theme = "secondary"),
      value_box("Landsat (L30)", n_l, theme = "info"),
      value_box("Sentinel-2 (S30)", n_s, theme = "success")
    )
  })

  output$gran_tbl <- renderTable({
    req(rv$search)
    gt <- hls_granule_table(rv$search$granules)
    if (!nrow(gt)) return(data.frame(Note = "No data found"))
    data.frame(
      `Sensing time (UTC)` = substr(gt$sensing_time, 1, 19),
      Product = gt$sensor, Platform = gt$platform, Tile = gt$tile,
      `Cloud %` = gt$cloud_coverage, `Coverage %` = gt$spatial_coverage,
      Sites = gt$sites, `Granule ID` = gt$granule,
      check.names = FALSE
    )
  }, striped = TRUE, spacing = "xs", width = "100%")

  # -- 开始下载（后台 R 进程，界面不会卡住）
  observeEvent(input$start, {
    if (job_running()) return(notify("A download is already running", "warning"))
    if (!check_common()) return()
    out <- trimws(input$out_dir)
    if (!nzchar(out)) return(notify("Please set the output folder", "warning"))
    tasks <- input$tasks
    tok <- trimws(input$token %||% "")
    tf  <- trimws(input$token_file %||% "")
    if ("hls" %in% tasks) {
      ts <- token_state(tok, tf)
      if (!ts$ok) return(notify(paste("Earthdata token not usable:", ts$text), "error", 10))
    }
    okey  <- trimws(input$ot_key %||% "")
    okf   <- trimws(input$ot_key_file %||% "")
    if ("dtm" %in% tasks) {
      ks <- ot_key_state(okey, okf)
      if (!ks$ok) return(notify(paste("OpenTopography API key not usable:", ks$text), "error", 10))
    }

    ok <- tryCatch({ dir.create(out, recursive = TRUE, showWarnings = FALSE); dir.exists(out) },
                   error = function(e) FALSE)
    if (!ok) return(notify("Cannot create the output folder", "error"))
    out <- normalizePath(out, winslash = "/")
    save_settings(input)

    only <- strsplit(trimws(input$only %||% ""), "[[:space:],;\uff0c\uff1b]+")[[1]]
    only <- only[nzchar(only)]
    hls_args <- list(shp_paths = shp_paths(), out_dir = out,
                     start = as.character(input$dates[1]), end = as.character(input$dates[2]),
                     buffer_m = input$buffer, sensors = input$sensors,
                     token_file = if (nzchar(tf) && file.exists(tf)) tf else NULL,
                     workers = max(1, as.integer(input$workers)), only = only)
    dtm_args <- list(shp_paths = shp_paths(), out_dir = out,
                     buffer_m = input$dtm_buffer, resolution_m = input$dtm_res,
                     target_crs = dtm_crs_value(),
                     key_file = if (nzchar(okf) && file.exists(okf)) okf else NULL,
                     overwrite = isTRUE(input$dtm_overwrite))

    # token 和 key 只通过环境变量传给子进程，不落盘
    env <- callr::rcmd_safe_env()
    if (nzchar(tok))  env["EARTHDATA_TOKEN"] <- tok
    if (nzchar(okey)) env["OPENTOPOGRAPHY_API_KEY"] <- okey

    log_file <- file.path(out, sprintf("download_log_%s.txt", format(Sys.time(), "%Y%m%d_%H%M%S")))
    JOB$proc <- callr::r_bg(
      function(core, dtm_core, tasks, hls_args, dtm_args) {
        source(core, encoding = "UTF-8")
        source(dtm_core, encoding = "UTF-8")
        options(hls.core_file = core)
        out <- list()
        # DTM 很快，先做；任何一部分出错都不影响另一部分
        if ("dtm" %in% tasks) {
          out$dtm <- tryCatch(do.call(dtm_run, dtm_args), error = function(e) {
            hls_log("DTM ERROR:", conditionMessage(e)); list(error = conditionMessage(e))
          })
        }
        if ("hls" %in% tasks) {
          out$hls <- tryCatch(do.call(hls_run, hls_args), error = function(e) {
            hls_log("HLS ERROR:", conditionMessage(e)); list(error = conditionMessage(e))
          })
        }
        out
      },
      args = list(core = CORE_FILE, dtm_core = DTM_FILE, tasks = tasks,
                  hls_args = hls_args, dtm_args = dtm_args),
      stdout = log_file, stderr = "2>&1", env = env, supervise = TRUE
    )
    JOB$log_file <- log_file
    JOB$out_dir  <- out
    JOB$started  <- Sys.time()
    JOB$final    <- NULL
    nav_select("tabs", "log")
    notify("Download started, see the Log tab for progress")
  })

  observeEvent(input$stop, {
    if (!job_running()) return(notify("No download is running"))
    try(JOB$proc$kill_tree(), silent = TRUE)
    try(JOB$proc$kill(), silent = TRUE)
    cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), "Stopped by user; starting again will skip finished items\n",
        file = JOB$log_file, append = TRUE)
    JOB$final <- list(status = "stopped", msg = "Stopped by user")
  })

  # -- 每秒刷新任务状态与日志
  observe({
    invalidateLater(1000)
    if (is.null(JOB$proc)) return()
    rv$log <- tail_lines(JOB$log_file)
    if (!JOB$proc$is_alive() && is.null(JOB$final)) {
      res <- tryCatch(JOB$proc$get_result(), error = function(e) e)
      JOB$final <- if (inherits(res, "error")) {
        msg <- if (!is.null(res$parent)) conditionMessage(res$parent) else conditionMessage(res)
        list(status = "error", msg = msg)
      } else {
        parts <- character(); bad <- 0; n_err <- 0
        if (!is.null(res$dtm)) {
          if (!is.null(res$dtm$error)) {
            parts <- c(parts, paste("DTM error:", res$dtm$error)); n_err <- n_err + 1
          } else {
            parts <- c(parts, sprintf("DTM: %d site(s), %d failed", length(res$dtm$results), res$dtm$failed))
            bad <- bad + res$dtm$failed
          }
        }
        if (!is.null(res$hls)) {
          if (!is.null(res$hls$error)) {
            parts <- c(parts, paste("HLS error:", res$hls$error)); n_err <- n_err + 1
          } else {
            parts <- c(parts, sprintf("HLS: %d acquisitions, %d site-acquisitions failed", res$hls$acquisitions, res$hls$failed))
            bad <- bad + res$hls$failed
          }
        }
        st <- if (n_err == length(parts)) "error" else if (n_err + bad > 0) "partial" else "done"
        msg <- paste(parts, collapse = "; ")
        if (st != "done") msg <- paste0(msg, ". Click \"Start download\" again to retry; finished items are skipped.")
        list(status = st, msg = msg)
      }
      rv$refresh <- rv$refresh + 1
    }
    rv$status <- if (JOB$proc$is_alive()) "running" else JOB$final$status
  })

  output$run_status <- renderUI({
    st <- rv$status
    if (is.null(JOB$proc)) return(p("No download started yet."))
    if (identical(st, "running")) invalidateLater(1000)
    el <- fmt_secs(difftime(Sys.time(), JOB$started, units = "secs"))
    badge <- switch(st,
      running = span(class = "badge bg-primary", "Running"),
      done    = span(class = "badge bg-success", "Done"),
      partial = span(class = "badge bg-warning text-dark", "Partly failed"),
      stopped = span(class = "badge bg-secondary", "Stopped"),
      error   = span(class = "badge bg-danger", "Error"),
      span(class = "badge bg-light text-dark", st))
    div(style = "margin-bottom: 8px;",
        badge, " ",
        if (st == "running") span(paste("Elapsed", el)) else span(JOB$final$msg %||% ""),
        br(), tags$small(class = "text-muted", "Output:", JOB$out_dir, "  Log:", basename(JOB$log_file %||% "")))
  })

  output$log <- renderText(paste(rv$log, collapse = "\n"))

  # -- 结果浏览
  result_root <- reactive({
    rv$refresh; input$res_refresh
    d <- if (!is.null(JOB$out_dir)) JOB$out_dir else trimws(input$out_dir)
    if (nzchar(d) && dir.exists(d)) d else NULL
  })

  observe({
    root <- result_root()
    sites <- if (is.null(root)) character() else {
      d <- list.dirs(root, recursive = FALSE, full.names = FALSE)
      d[file.exists(file.path(root, d, "aoi_mask_30m.tif")) |
          file.exists(file.path(root, d, "GEDTM30_provenance.json"))]
    }
    updateSelectInput(session, "res_site", choices = sites,
                      selected = if (isolate(input$res_site) %in% sites) isolate(input$res_site) else sites[1])
  })

  observe({
    root <- result_root(); req(root, input$res_site)
    d <- file.path(root, input$res_site)
    f <- list.files(d, pattern = "^T[0-9]{3}_.*\\.tif$")
    f <- f[!grepl("_angles\\.tif$|\\.part\\.tif$", f)]
    dtm <- list.files(d, pattern = "^GEDTM30_.*m_buffer.*m\\.tif$")
    dtm <- dtm[!grepl("\\.part\\.tif$", dtm)]
    updateSelectInput(session, "res_file", choices = c(dtm, rev(f)))
  })

  is_dtm_file <- reactive(startsWith(input$res_file %||% "", "GEDTM30_"))

  output$res_plot <- renderPlot({
    root <- result_root(); req(root, input$res_site, input$res_file)
    path <- file.path(root, input$res_site, input$res_file)
    req(file.exists(path))
    r <- terra::rast(path)
    title <- sub("\\.tif$", "", input$res_file)
    if (is_dtm_file()) {
      # 山体阴影 + 半透明高程
      hs <- terra::shade(terra::terrain(r, "slope", unit = "radians"),
                         terra::terrain(r, "aspect", unit = "radians"), angle = 40, direction = 315)
      terra::plot(hs, col = grDevices::grey(0:100 / 100), legend = FALSE, main = paste(title, "(elevation, m)"),
                  mar = c(3, 3, 3, 6))
      terra::plot(r, col = grDevices::terrain.colors(100, alpha = 0.55), add = TRUE)
      return(invisible())
    }
    rd <- band_of(r, "RED"); gr <- band_of(r, "GREEN"); bl <- band_of(r, "BLUE"); ni <- band_of(r, "NIR")
    if (input$res_show == "rgb" && !anyNA(c(rd, gr, bl))) {
      terra::plotRGB(r, r = rd, g = gr, b = bl, stretch = "lin", main = title, mar = c(1, 1, 3, 1))
    } else if (input$res_show == "cir" && !anyNA(c(ni, rd, gr))) {
      terra::plotRGB(r, r = ni, g = rd, b = gr, stretch = "lin", main = title, mar = c(1, 1, 3, 1))
    } else if (input$res_show == "ndvi" && !anyNA(c(ni, rd))) {
      nd <- (r[[ni]] - r[[rd]]) / (r[[ni]] + r[[rd]])
      terra::plot(nd, main = paste(title, "NDVI"), range = c(-0.2, 1), type = "continuous",
                  col = grDevices::hcl.colors(100, "RdYlGn"))
    } else {
      fm <- r[["Fmask"]]
      v <- terra::values(fm, mat = FALSE)
      cls <- rep(NA_integer_, length(v))
      ok <- !is.na(v)
      vi <- as.integer(v[ok])
      cls[ok] <- ifelse(bitwAnd(vi, 2L) > 0 | bitwAnd(vi, 4L) > 0, 2L,
                 ifelse(bitwAnd(vi, 8L) > 0, 3L,
                 ifelse(bitwAnd(vi, 16L) > 0, 4L,
                 ifelse(bitwAnd(vi, 32L) > 0, 5L, 1L))))
      terra::values(fm) <- cls
      levels(fm) <- data.frame(id = 1:5, class = c("Clear", "Cloud / adjacent", "Cloud shadow", "Snow / ice", "Water"))
      terra::coltab(fm) <- data.frame(value = 1:5,
                                      col = c("#7fbf7b", "#e8e8e8", "#636363", "#9ecae1", "#3182bd"))
      terra::plot(fm, main = paste(title, "Fmask"))
    }
  })

  output$meta_tbl <- renderTable({
    root <- result_root(); req(root, input$res_site)
    if (is_dtm_file()) {
      pj <- file.path(root, input$res_site, "GEDTM30_provenance.json")
      req(file.exists(pj))
      m <- jsonlite::read_json(pj, simplifyVector = TRUE)
      v <- m$verification
      return(data.frame(
        Item = c("Dataset", "Retrieved (UTC)", "CRS", "Resolution (m)", "Buffer (m)", "Valid pixels",
               "Missing pixels in buffer", "Min elevation (m)", "Max elevation (m)", "Vertical datum", "Resampling"),
        Value = c(m$dataset, m$retrieved_utc, v$crs, paste(v$resolution_m, collapse = " x "), v$buffer_m,
              v$valid_cells, v$missing_cells_in_buffer, round(v$min_m, 2), round(v$max_m, 2),
              m$vertical_reference, m$resampling),
        check.names = FALSE))
    }
    f <- file.path(root, input$res_site, sprintf("HLS_%s_meta_Earthdata.csv", input$res_site))
    req(file.exists(f))
    d <- utils::read.csv(f, fileEncoding = "UTF-8-BOM", check.names = FALSE)
    if (!nrow(d)) return(data.frame(Note = "No outputs yet"))
    d[, intersect(c("tag", "file", "sensor", "datetime_utc", "platform", "cloud_cover",
                    "aoi_valid_frac", "aoi_clear_frac", "mean_SZA", "tiles_used"), names(d))]
  }, striped = TRUE, spacing = "xs", width = "100%")
}

shinyApp(ui, server)
