# R/data_loader.R
# Функциональный аналог DataLoader (без R6)

#' Автоматическое определение разделителя в CSV-файле
#' @param filepath путь к файлу
#' @return строка с разделителем (",", ";", "\t", "|")
#' @throws ошибка, если файл не найден, пуст или разделитель не определён
guess_separator <- function(filepath) {
  if (!file.exists(filepath)) {
    stop("Файл не найден: ", filepath)
  }
  
  lines <- tryCatch(
    readLines(filepath, n = 10, warn = FALSE),
    error = function(e) stop("Не удалось прочитать файл: ", e$message)
  )
  
  if (length(lines) == 0) {
    stop("Файл пуст или не содержит строк для анализа.")
  }
  
  # Кандидаты-разделители
  seps <- c(",", ";", "\t", "|")
  # Подсчёт частоты в первых 5 строках
  counts <- sapply(seps, function(s) {
    sum(stringr::str_count(lines[1:min(5, length(lines))], stringr::fixed(s)))
  })
  
  if (max(counts) == 0) {
    stop("Не удалось определить разделитель. Пожалуйста, укажите его вручную.")
  }
  
  best_sep <- seps[which.max(counts)]
  return(best_sep)
}

#' Загрузка CSV-файла с автоматическим определением разделителя
#' @param filepath путь к CSV-файлу
#' @param sep разделитель (если NULL – определяется автоматически)
#' @param stringsAsFactors преобразовывать строки в факторы? (по умолчанию FALSE)
#' @return список с двумя элементами: data (data.frame) и sep (использованный разделитель)
#' @throws ошибка при проблемах с файлом или чтением
load_csv <- function(filepath, sep = NULL, stringsAsFactors = FALSE) {
  # Проверки
  if (!file.exists(filepath)) {
    stop("Файл не найден. Проверьте путь и повторите попытку.")
  }
  if (!grepl("\\.csv$", filepath, ignore.case = TRUE)) {
    stop("Поддерживаются только файлы с расширением .csv")
  }
  if (file.info(filepath)$size == 0) {
    stop("Файл пуст. Загрузите корректный CSV.")
  }
  
  # Определяем разделитель, если не указан
  if (is.null(sep)) {
    sep <- guess_separator(filepath)
  }
  
  # Чтение файла
  df <- tryCatch(
    read.csv(filepath, sep = sep, stringsAsFactors = stringsAsFactors,
             na.strings = c("", "NA", "N/A", "null", "NULL")),
    error = function(e) stop("Ошибка при чтении CSV: ", e$message)
  )
  
  if (nrow(df) == 0) {
    stop("Файл не содержит данных.")
  }
  
  return(list(data = df, sep = sep))
}

# =============================================================================
# Встроенные наборы данных
# =============================================================================

# Наборы, доступные в модуле загрузки без собственного файла.
# file — путь относительно корня приложения (main.R запускается из него).
builtin_datasets <- list(
  penguins = list(
    label = "Пингвины Палмера (penguins)",
    file = file.path("data", "penguins.csv"),
    description = paste(
      "344 наблюдения, 8 признаков: вид, остров, длина и глубина клюва,",
      "длина ласт, масса тела, пол и год наблюдения.",
      "Содержит пропуски, поэтому удобен для демонстрации предобработки."
    )
  )
)

# Варианты для selectInput: значения — ключи, подписи — названия наборов
builtin_dataset_choices <- function() {
  setNames(
    names(builtin_datasets),
    vapply(builtin_datasets, function(x) x$label, character(1))
  )
}

#' Загрузка встроенного набора данных по ключу
#' @param key ключ набора из builtin_datasets
#' @param stringsAsFactors преобразовывать строки в факторы?
#' @return список с элементами data, sep и name (человекочитаемое имя набора)
#' @throws ошибка, если набор неизвестен или его файл отсутствует
load_builtin_dataset <- function(key, stringsAsFactors = TRUE) {
  meta <- builtin_datasets[[key]]
  if (is.null(meta)) {
    stop("Неизвестный встроенный набор данных: ", key)
  }
  if (!file.exists(meta$file)) {
    stop("Файл встроенного набора не найден: ", meta$file)
  }

  res <- load_csv(meta$file, sep = ",", stringsAsFactors = stringsAsFactors)
  res$name <- meta$label
  res
}