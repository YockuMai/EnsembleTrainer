# R/preprocess_functions.R
# Функциональный аналог PreprocessData (без R6)

#' Вспомогательная: проверка, все ли значения NA
.safe_all_na <- function(x) {
  if (is.factor(x)) x <- as.character(x)
  all(is.na(x))
}

#' Вспомогательная: маска пропусков для одного вектора
.get_missing_mask_single <- function(x) {
  if (is.numeric(x)) {
    return(is.na(x))
  } else {
    ch <- as.character(x)
    return(is.na(ch) | ch == "" | ch %in% c("N/A", "NULL", "NA", "null", "n/a"))
  }
}

#' Определение типов колонок
detect_columns <- function(data) {
  list(
    numeric = names(data)[vapply(data, function(col) is.numeric(col) || is.integer(col), logical(1))],
    factor  = names(data)[vapply(data, is.factor, logical(1))],
    other   = setdiff(names(data), c(
      names(data)[vapply(data, function(col) is.numeric(col) || is.integer(col), logical(1))],
      names(data)[vapply(data, is.factor, logical(1))]
    ))
  )
}

#' Вычисление статистик для числовых колонок
compute_numeric_stats <- function(data, cols) {
  if (length(cols) == 0) return(list())
  stats <- list()
  for (cn in cols) {
    vec <- data[[cn]]
    if (.safe_all_na(vec)) {
      stats$min[[cn]] <- NA_real_
      stats$max[[cn]] <- NA_real_
      stats$mean[[cn]] <- NA_real_
      stats$Q1[[cn]]  <- NA_real_
      stats$Q3[[cn]]  <- NA_real_
    } else {
      stats$min[[cn]]  <- min(vec, na.rm = TRUE)
      stats$max[[cn]]  <- max(vec, na.rm = TRUE)
      stats$mean[[cn]] <- mean(vec, na.rm = TRUE)
      stats$Q1[[cn]]   <- as.numeric(quantile(vec, probs = 0.25, na.rm = TRUE, type = 7))
      stats$Q3[[cn]]   <- as.numeric(quantile(vec, probs = 0.75, na.rm = TRUE, type = 7))
    }
  }
  stats
}

#' Вычисление статистик для факторных колонок (мода)
compute_factor_stats <- function(data, cols) {
  if (length(cols) == 0) return(list())
  stats <- list(moda = list())
  for (cn in cols) {
    col <- data[[cn]]
    charv <- as.character(col)
    charv <- charv[!is.na(charv)]
    if (length(charv) == 0) {
      stats$moda[[cn]] <- NA_character_
    } else {
      ux <- unique(charv)
      stats$moda[[cn]] <- ux[which.max(tabulate(match(charv, ux)))]
    }
  }
  stats
}

#' Получение статистики о пропусках
get_missing_statistic <- function(data) {
  if (is.null(data) || nrow(data) == 0) {
    return(list(
      rows = 0,
      count = 0,
      percentage = 0,
      missing_by_column = list()
    ))
  }
  
  # Маска пропусков для каждого столбца
  masks <- vapply(data, .get_missing_mask_single, logical(nrow(data)))
  if (is.vector(masks)) masks <- matrix(masks, ncol = 1)
  
  # Общая статистика (по строкам)
  rows_with_missing <- rowSums(masks, na.rm = TRUE) > 0
  total_rows <- nrow(data)
  count <- sum(rows_with_missing)
  percentage <- if (total_rows > 0) round((count / total_rows) * 100, 2) else 0
  
  # Статистика по каждому столбцу
  col_counts <- colSums(masks, na.rm = TRUE)
  col_percentages <- round((col_counts / total_rows) * 100, 2)
  col_names <- colnames(data)
  
  missing_by_column <- setNames(
    lapply(seq_along(col_names), function(i) {
      list(
        count = col_counts[i],
        percentage = col_percentages[i]
      )
    }),
    col_names
  )
  
  list(
    rows = total_rows,
    count = count,
    percentage = percentage,
    missing_by_column = missing_by_column
  )
}

#' Заполнение / удаление пропусков
clear_missing <- function(data, method = "mean") {
  if (is.null(data) || nrow(data) == 0) return(data)
  
  if (method == "delete") {
    masks <- vapply(data, .get_missing_mask_single, logical(nrow(data)))
    if (is.vector(masks)) masks <- matrix(masks, ncol = 1)
    rows_with_missing <- rowSums(masks, na.rm = TRUE) > 0
    data <- data[!rows_with_missing, , drop = FALSE]
    return(data)
  } 
  else if (method %in% c("mean", "median")) {
    col_types <- detect_columns(data)
    # Числовые -> mean или median
    for (cn in col_types$numeric) {
      vec <- data[[cn]]
      mask <- .get_missing_mask_single(vec)
      if (any(mask, na.rm = TRUE)) {
        fill_val <- if (method == "mean") {
          mean(vec, na.rm = TRUE)
        } else {
          stats::median(vec, na.rm = TRUE)
        }
        if (!is.na(fill_val)) data[[cn]][mask] <- fill_val
      }
    }
    # Факторы -> мода
    for (cn in col_types$factor) {
      vec <- data[[cn]]
      mask <- .get_missing_mask_single(vec)
      if (any(mask, na.rm = TRUE)) {
        charv <- as.character(vec)
        charv <- charv[!is.na(charv)]
        if (length(charv) > 0) {
          ux <- unique(charv)
          mode_val <- ux[which.max(tabulate(match(charv, ux)))]
          if (is.factor(data[[cn]])) {
            if (!(mode_val %in% levels(data[[cn]]))) {
              levels(data[[cn]]) <- c(levels(data[[cn]]), mode_val)
            }
            data[[cn]][mask] <- mode_val
          } else {
            data[[cn]][mask] <- mode_val
          }
        }
      }
    }
    return(data)
  } 
  else {
    stop("clear_missing: method must be 'delete', 'mean' or 'median'")
  }
}

#' Обработка пропусков в одном столбце
#'
#' @param data датафрейм
#' @param column имя столбца
#' @param method "mean" | "median" (только числовые), "mode" | "delete"
fill_missing_column <- function(data, column, method = "mean") {
  if (is.null(data) || is.null(column) || !(column %in% names(data))) return(data)

  vec <- data[[column]]
  mask <- .get_missing_mask_single(vec)
  if (!any(mask, na.rm = TRUE)) return(data)

  if (identical(method, "delete")) {
    return(data[!mask, , drop = FALSE])
  }

  if (method %in% c("mean", "median")) {
    if (!is.numeric(vec)) {
      stop("Заполнение средним и медианой доступно только для числовых столбцов")
    }
    fill_val <- if (method == "mean") {
      mean(vec, na.rm = TRUE)
    } else {
      stats::median(vec, na.rm = TRUE)
    }
    if (is.na(fill_val)) return(data)
    data[[column]][mask] <- fill_val
    return(data)
  }

  if (identical(method, "mode")) {
    charv <- as.character(vec)
    charv <- charv[!.get_missing_mask_single(charv)]
    if (length(charv) == 0) return(data)
    ux <- unique(charv)
    mode_val <- ux[which.max(tabulate(match(charv, ux)))]
    if (is.factor(vec)) {
      if (!(mode_val %in% levels(data[[column]]))) {
        levels(data[[column]]) <- c(levels(data[[column]]), mode_val)
      }
      data[[column]][mask] <- mode_val
    } else {
      data[[column]][mask] <- mode_val
    }
    return(data)
  }

  stop("fill_missing_column: method must be 'mean', 'median', 'mode' or 'delete'")
}

#' Описательные статистики по каждому столбцу
#'
#' Возвращает data.frame: column, type, missing, missing_pct, unique,
#' min, q1, median, mean, q3, max, sd, mode, mode_pct.
#' Для нечисловых столбцов числовые метрики = NA.
get_columns_statistic <- function(data) {
  empty <- data.frame(
    column = character(0),
    type = character(0),
    missing = integer(0),
    missing_pct = numeric(0),
    unique = integer(0),
    min = numeric(0),
    q1 = numeric(0),
    median = numeric(0),
    mean = numeric(0),
    q3 = numeric(0),
    max = numeric(0),
    sd = numeric(0),
    mode = character(0),
    mode_pct = numeric(0),
    stringsAsFactors = FALSE
  )
  if (is.null(data) || ncol(data) == 0) return(empty)

  col_types <- detect_columns(data)
  rows <- lapply(names(data), function(cn) {
    vec <- data[[cn]]
    mask <- .get_missing_mask_single(vec)
    n <- length(vec)
    n_miss <- sum(mask, na.rm = TRUE)

    type <- if (cn %in% col_types$numeric) {
      "numeric"
    } else if (cn %in% col_types$factor) {
      "factor"
    } else {
      "other"
    }

    row <- list(
      column = cn,
      type = type,
      missing = as.integer(n_miss),
      missing_pct = if (n > 0) round(100 * n_miss / n, 2) else 0,
      unique = 0L,
      min = NA_real_, q1 = NA_real_, median = NA_real_,
      mean = NA_real_, q3 = NA_real_, max = NA_real_, sd = NA_real_,
      mode = NA_character_, mode_pct = NA_real_
    )

    valid <- vec[!mask]

    if (identical(type, "numeric")) {
      valid <- suppressWarnings(as.numeric(valid))
      valid <- valid[!is.na(valid)]
      row$unique <- length(unique(valid))
      if (length(valid) > 0) {
        qs <- stats::quantile(valid, probs = c(0.25, 0.75),
                              names = FALSE, na.rm = TRUE)
        row$min <- min(valid)
        row$q1 <- qs[1]
        row$median <- stats::median(valid)
        row$mean <- mean(valid)
        row$q3 <- qs[2]
        row$max <- max(valid)
        row$sd <- if (length(valid) > 1) stats::sd(valid) else NA_real_
      }
    } else {
      ch <- as.character(valid)
      ch <- ch[!is.na(ch)]
      row$unique <- length(unique(ch))
      if (length(ch) > 0) {
        ux <- unique(ch)
        mode_val <- ux[which.max(tabulate(match(ch, ux)))]
        row$mode <- mode_val
        row$mode_pct <- round(100 * sum(ch == mode_val) / length(ch), 2)
      }
    }

    as.data.frame(row, stringsAsFactors = FALSE)
  })

  do.call(rbind, rows)
}

#' Форматирование значения для таблицы статистики
.format_stat_value <- function(x, digits = 3) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return("—")
  x <- as.numeric(x)
  if (is.infinite(x)) return(if (x > 0) "∞" else "-∞")
  out <- format(round(x, digits), scientific = FALSE, trim = TRUE)
  as.character(out)
}

#' HTML-таблица описательных статистик по столбцам
#'
#' @param stats результат get_columns_statistic()
#' @param include какие блоки выводить: "overview", "numeric", "categorical"
column_stats_table_ui <- function(stats,
                                  include = c("overview", "numeric", "categorical")) {
  include <- match.arg(include, several.ok = TRUE)

  if (is.null(stats) || nrow(stats) == 0) {
    return(div(class = "stat-table-empty", "Нет данных для отображения"))
  }

  type_label <- function(type) {
    switch(type,
           numeric = "числовой",
           factor = "категориальный",
           "другой")
  }

  stat_table <- function(headers, body_rows) {
    div(class = "stat-table-wrap",
      tags$table(
        class = "stat-table",
        tags$thead(tags$tr(lapply(headers, function(h) {
          if (startsWith(h, "#")) {
            tags$th(class = "num", sub("^#", "", h))
          } else {
            tags$th(h)
          }
        }))),
        tags$tbody(body_rows)
      )
    )
  }

  sections <- list()

  if ("overview" %in% include) {
    body_rows <- lapply(seq_len(nrow(stats)), function(i) {
      r <- stats[i, ]
      tags$tr(
        tags$td(class = "col-name", r$column),
        tags$td(type_label(r$type)),
        tags$td(class = paste("num", if (r$missing == 0) "is-zero"), r$missing),
        tags$td(class = paste("num", if (r$missing == 0) "is-zero"),
                paste0(r$missing_pct, "%"))
      )
    })
    sections$overview <- tagList(
      h5("Обзор столбцов"),
      stat_table(c("Признак", "Тип", "#Пропуски", "#Доля"), body_rows)
    )
  }

  num_stats <- stats[stats$type == "numeric", , drop = FALSE]
  if ("numeric" %in% include && nrow(num_stats) > 0) {
    body_rows <- lapply(seq_len(nrow(num_stats)), function(i) {
      r <- num_stats[i, ]
      tags$tr(
        tags$td(class = "col-name", r$column),
        tags$td(class = "num", .format_stat_value(r$min)),
        tags$td(class = "num", .format_stat_value(r$q1)),
        tags$td(class = "num", .format_stat_value(r$median)),
        tags$td(class = "num", .format_stat_value(r$mean)),
        tags$td(class = "num", .format_stat_value(r$q3)),
        tags$td(class = "num", .format_stat_value(r$max)),
        tags$td(class = "num", .format_stat_value(r$sd))
      )
    })
    sections$numeric <- tagList(
      h5("Числовые признаки"),
      stat_table(
        c("Признак", "#Мин", "#Q1", "#Медиана", "#Среднее",
          "#Q3", "#Макс", "#Ст. откл."),
        body_rows
      )
    )
  }

  cat_stats <- stats[stats$type != "numeric", , drop = FALSE]
  if ("categorical" %in% include && nrow(cat_stats) > 0) {
    body_rows <- lapply(seq_len(nrow(cat_stats)), function(i) {
      r <- cat_stats[i, ]
      tags$tr(
        tags$td(class = "col-name", r$column),
        tags$td(class = "num", r$unique),
        tags$td(if (is.na(r$mode)) "—" else r$mode),
        tags$td(class = "num",
                if (is.na(r$mode_pct)) "—" else paste0(r$mode_pct, "%"))
      )
    })
    sections$categorical <- tagList(
      h5("Категориальные признаки"),
      stat_table(c("Признак", "#Уникальных", "Мода", "#Доля моды"), body_rows)
    )
  }

  tagList(sections)
}

#' Статистика выбросов
get_outliers_statistic <- function(data, iqr_multiplier = 1.5) {
  col_types <- detect_columns(data)
  numeric_cols <- col_types$numeric
  if (length(numeric_cols) == 0) {
    return(list(total_outliers = 0, numeric_columns = character(0), outliers_by_column = list()))
  }
  
  # Вычислим Q1 и Q3 для всех числовых колонок
  stats <- compute_numeric_stats(data, numeric_cols)
  outliers_by_column <- list()
  total_outliers <- 0
  
  for (cn in numeric_cols) {
    vec <- data[[cn]]
    q1 <- stats$Q1[[cn]]
    q3 <- stats$Q3[[cn]]
    if (is.null(q1) || is.null(q3) || is.na(q1) || is.na(q3)) next
    iqr <- q3 - q1
    lower <- q1 - iqr_multiplier * iqr
    upper <- q3 + iqr_multiplier * iqr
    mask <- (!is.na(vec)) & (vec < lower | vec > upper)
    cnt <- sum(mask, na.rm = TRUE)
    if (cnt > 0) {
      pct <- round((cnt / length(vec)) * 100, 2)
      outliers_by_column[[cn]] <- list(count = cnt, percentage = pct, lower = lower, upper = upper)
      total_outliers <- total_outliers + cnt
    }
  }
  list(total_outliers = total_outliers, numeric_columns = numeric_cols, outliers_by_column = outliers_by_column)
}

#' Удаление или ограничение выбросов
clear_outliers <- function(data, method = "replace", iqr_multiplier = 1.5) {
  col_types <- detect_columns(data)
  numeric_cols <- col_types$numeric
  if (length(numeric_cols) == 0) return(data)
  
  stats <- compute_numeric_stats(data, numeric_cols)
  
  if (method == "delete") {
    n <- nrow(data)
    rows_to_remove <- rep(FALSE, n)
    for (cn in numeric_cols) {
      vec <- data[[cn]]
      q1 <- stats$Q1[[cn]]
      q3 <- stats$Q3[[cn]]
      if (is.null(q1) || is.null(q3) || is.na(q1) || is.na(q3)) next
      iqr <- q3 - q1
      lower <- q1 - iqr_multiplier * iqr
      upper <- q3 + iqr_multiplier * iqr
      mask <- (!is.na(vec)) & (vec < lower | vec > upper)
      rows_to_remove <- rows_to_remove | mask
    }
    if (any(rows_to_remove)) {
      data <- data[!rows_to_remove, , drop = FALSE]
    }
    return(data)
  } 
  else if (method == "replace") {
    for (cn in numeric_cols) {
      vec <- data[[cn]]
      q1 <- stats$Q1[[cn]]
      q3 <- stats$Q3[[cn]]
      if (is.null(q1) || is.null(q3) || is.na(q1) || is.na(q3)) next
      iqr <- q3 - q1
      lower <- q1 - iqr_multiplier * iqr
      upper <- q3 + iqr_multiplier * iqr
      data[[cn]] <- pmin(pmax(vec, lower), upper)
    }
    return(data)
  } 
  else {
    stop("clear_outliers: method must be 'delete' or 'replace'")
  }
}

#' Обработка выбросов в одном числовом столбце
#'
#' @param data датафрейм
#' @param column имя числового столбца
#' @param method "replace" (заменить граничными значениями) | "delete" (удалить строки)
#' @param iqr_multiplier множитель IQR
clear_outliers_column <- function(data, column, method = "replace",
                                  iqr_multiplier = 1.5) {
  if (is.null(data) || is.null(column) || !(column %in% names(data))) return(data)

  vec <- data[[column]]
  if (!is.numeric(vec)) {
    stop("Выбросы обрабатываются только в числовых столбцах")
  }

  stats <- compute_numeric_stats(data, column)
  q1 <- stats$Q1[[column]]
  q3 <- stats$Q3[[column]]
  if (is.null(q1) || is.null(q3) || is.na(q1) || is.na(q3)) return(data)

  iqr <- q3 - q1
  lower <- q1 - iqr_multiplier * iqr
  upper <- q3 + iqr_multiplier * iqr
  mask <- (!is.na(vec)) & (vec < lower | vec > upper)

  if (identical(method, "delete")) {
    if (!any(mask)) return(data)
    return(data[!mask, , drop = FALSE])
  }

  if (identical(method, "replace")) {
    data[[column]] <- pmin(pmax(vec, lower), upper)
    return(data)
  }

  stop("clear_outliers_column: method must be 'delete' or 'replace'")
}

#' Переименование колонок
rename_columns <- function(data, name_mapping) {
  # name_mapping: именованный вектор c(старое = "новое", ...)
  if (is.null(name_mapping) || length(name_mapping) == 0) return(data)
  for (old in names(name_mapping)) {
    new <- name_mapping[[old]]
    if (old %in% names(data) && new != old && nzchar(new)) {
      names(data)[names(data) == old] <- new
    }
  }
  data
}

#' Удаление колонок
remove_columns <- function(data, columns_to_remove) {
  if (is.null(columns_to_remove) || length(columns_to_remove) == 0) return(data)
  cols_keep <- setdiff(names(data), columns_to_remove)
  data[, cols_keep, drop = FALSE]
}

#' Преобразовать указанные колонки в факторы
set_factor_columns <- function(data, columns) {
  if (is.null(columns) || length(columns) == 0) return(data)
  for (col in intersect(columns, names(data))) {
    data[[col]] <- as.factor(data[[col]])
  }
  data
}

#' Преобразовать указанные колонки в числовые
set_numeric_columns <- function(data, columns) {
  if (is.null(columns) || length(columns) == 0) return(data)
  for (col in intersect(columns, names(data))) {
    data[[col]] <- as.numeric(as.character(data[[col]]))
  }
  data
}

#' Переименование с проверками (аналог set_columns_name)
set_columns_name <- function(data, rename_vector) {
  if (!is.character(rename_vector) || is.null(names(rename_vector))) {
    stop("rename_vector must be a named character vector")
  }
  current_names <- colnames(data)
  if (!all(names(rename_vector) %in% current_names)) {
    stop("Some columns to rename not found")
  }
  new_names <- current_names
  idx <- match(names(rename_vector), current_names)
  new_names[idx] <- rename_vector
  if (any(is.na(new_names)) || any(trimws(new_names) == "")) {
    stop("Column names cannot be empty")
  }
  if (any(duplicated(new_names))) {
    stop("Duplicate column names after renaming")
  }
  colnames(data) <- new_names
  data
}