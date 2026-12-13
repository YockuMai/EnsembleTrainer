# modules/ui/theme.R
# ---------------------------------------------------------------------------
# Единая тема приложения (bslib / Bootstrap 5) и подключение собственных
# стилей. Тема задаёт базовые переменные Bootstrap, а дизайн-токены и
# компоненты описаны в www/css/*.css.
# ---------------------------------------------------------------------------

app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    primary = "#2196F3",
    secondary = "#5A6B85",
    success = "#16A34A",
    info = "#2196F3",
    warning = "#D97706",
    danger = "#DC2626",
    bg = "#FFFFFF",
    fg = "#1B2A41",
    base_font = paste(
      "Segoe UI Variable Text", "Segoe UI", "Inter", "system-ui",
      "-apple-system", "Helvetica Neue", "Arial", "sans-serif",
      sep = ", "
    ),
    heading_font = paste(
      "Segoe UI Variable Text", "Segoe UI", "Inter", "system-ui",
      "-apple-system", "Helvetica Neue", "Arial", "sans-serif",
      sep = ", "
    ),
    code_font = "Cascadia Code, Consolas, monospace",
    border_radius = "0.75rem",
    font_scale = 1
  )
}

# Подключение файлов со стилями. Параметр version сбрасывает кеш браузера
# при изменении дизайна.
app_css <- function(version = "13") {
  tagList(
    tags$link(rel = "stylesheet", type = "text/css",
              href = paste0("css/tokens.css?v=", version)),
    tags$link(rel = "stylesheet", type = "text/css",
              href = paste0("css/layout.css?v=", version)),
    tags$link(rel = "stylesheet", type = "text/css",
              href = paste0("css/components.css?v=", version)),
    tags$link(rel = "stylesheet", type = "text/css",
              href = paste0("css/pages.css?v=", version))
  )
}

# ---------------------------------------------------------------------------
# Регистрация статических ресурсов.
#
# При запуске приложения через runApp(shinyApp(ui, server)) Shiny не знает
# каталог приложения и поэтому не регистрирует ни папку www, ни каталоги
# зависимостей (bootstrap, font-awesome, DataTables и т.д.). В результате
# браузер получает 404 на все <link>/<script> и страница выглядит «голой».
# Здесь мы регистрируем эти пути вручную под теми же префиксами, которые
# использует разметка: "css" для своих стилей и "<name>-<version>" для
# htmlDependency.
# ---------------------------------------------------------------------------

ui_asset_prefixes <- new.env(parent = emptyenv())

dep_asset_dir <- function(dep) {
  file <- dep$src$file
  if (is.null(file) || !nzchar(file)) return(NULL)

  if (dir.exists(file)) return(file)

  pkg <- dep$package
  if (!is.null(pkg) && nzchar(pkg)) {
    dir <- system.file(file, package = pkg)
    if (nzchar(dir) && dir.exists(dir)) return(dir)
  }

  NULL
}

register_ui_assets <- function(ui) {
  register_dir <- function(prefix, dir) {
    if (is.null(dir) || !nzchar(dir) || !dir.exists(dir)) return(invisible(FALSE))
    if (!is.null(ui_asset_prefixes[[prefix]])) return(invisible(TRUE))

    ok <- tryCatch({
      shiny::addResourcePath(prefix, normalizePath(dir, winslash = "/"))
      TRUE
    }, error = function(e) FALSE)

    if (isTRUE(ok)) ui_asset_prefixes[[prefix]] <- TRUE
    invisible(ok)
  }

  # Собственные стили: www/css -> /css/*
  register_dir("css", file.path(getwd(), "www", "css"))

  # Иллюстрации уроков: www/images -> /images/*
  register_dir("images", file.path(getwd(), "www", "images"))

  # Локальные библиотеки (MathJax): www/vendor -> /vendor/*
  register_dir("vendor", file.path(getwd(), "www", "vendor"))

  # Зависимости UI: bootstrap, font-awesome, DataTables, bslib и т.д.
  deps <- htmltools::findDependencies(ui)
  for (dep in deps) {
    prefix <- paste0(dep$name, "-", dep$version)
    if (!is.null(ui_asset_prefixes[[prefix]])) next
    register_dir(prefix, dep_asset_dir(dep))
  }

  invisible(ui)
}
