# R/shared_utils.R
# Общие вспомогательные функции для модулей Shiny

# =============================================================================
# Работа с данными
# =============================================================================

# Получение пути к актуальным данным (предобработанные или оригинальные)
get_current_data_path <- function(session_data) {
  if (!is.null(session_data$preprocess_path) && file.exists(session_data$preprocess_path)) {
    return(session_data$preprocess_path)
  }
  if (!is.null(session_data$original_data_path) && file.exists(session_data$original_data_path)) {
    return(session_data$original_data_path)
  }
  NULL
}

# Загрузка актуальных данных (предобработанные или оригинальные)
load_current_data <- function(session_data) {
  path <- get_current_data_path(session_data)
  if (is.null(path)) return(NULL)
  load_data_frame(path)
}

# Инкремент версии данных.
# Файлы original_data.fst / preprocess.fst перезаписываются по одному и тому же
# пути, поэтому наблюдатели за session_data$*_path не срабатывают при повторной
# предобработке (или загрузке нового CSV). Модули подписываются на
# session_data$data_version и узнают об изменении содержимого файлов.
bump_data_version <- function(session_data) {
  # isolate(): функция вызывается и внутри observer'ов, и из тестов/скриптов,
  # чтение версии не должно создавать реактивную зависимость
  new_version <- (isolate(session_data$data_version) %||% 0) + 1
  session_data$data_version <- new_version
  invisible(new_version)
}

# Удаление всех обученных моделей текущей сессии.
# Модели обучены на конкретном датасете, поэтому при загрузке новых данных
# (или удалении данных) они становятся неактуальными: удаляем файлы моделей,
# метаданные и таблицу результатов обучения.
# Возвращает количество удалённых моделей.
clear_trained_models <- function(session_data) {
  models <- session_data$trained_models
  removed <- 0L

  if (!is.null(models) && length(models) > 0) {
    for (meta in models) {
      path <- meta$path
      if (!is.null(path) && file.exists(path)) {
        try(file.remove(path), silent = TRUE)
      }
      removed <- removed + 1L
    }
  }

  session_data$trained_models <- list()
  session_data$training_results <- NULL
  invisible(removed)
}

# =============================================================================
# Схема признаков обученных моделей
# =============================================================================

# Описание признаков, на которых обучались модели.
# Сохраняется в метаданных модели (trained_models[[id]]$features) и используется
# формой прогнозирования. Благодаря этому набор, типы и уровни полей ввода
# берутся из обучения и не зависят от текущего состояния данных: удаление или
# переименование столбцов после обучения не меняет форму прогноза.
build_feature_schema <- function(data, exclude = NULL) {
  cols <- setdiff(names(data), exclude)
  schema <- vector("list", length(cols))
  names(schema) <- cols

  for (col in cols) {
    v <- data[[col]]
    if (is.factor(v)) {
      schema[[col]] <- list(name = col, type = "factor", levels = levels(v))
    } else if (is.character(v)) {
      schema[[col]] <- list(name = col, type = "factor",
                            levels = sort(unique(v[!is.na(v)])))
    } else if (is.logical(v)) {
      schema[[col]] <- list(name = col, type = "factor",
                            levels = c("FALSE", "TRUE"))
    } else if (is.numeric(v)) {
      avg <- suppressWarnings(mean(as.numeric(v), na.rm = TRUE))
      if (!is.finite(avg)) avg <- 0
      schema[[col]] <- list(name = col, type = "numeric", default = round(avg, 2))
    } else {
      schema[[col]] <- list(name = col, type = "character")
    }
  }
  schema
}

# Объединение схем признаков всех обученных моделей (по имени столбца)
combine_feature_schemas <- function(models) {
  if (is.null(models) || length(models) == 0) return(NULL)
  out <- list()
  for (mid in names(models)) {
    fs <- models[[mid]]$features
    if (is.null(fs) || length(fs) == 0) next
    for (nm in names(fs)) {
      if (is.null(out[[nm]])) out[[nm]] <- fs[[nm]]
    }
  }
  if (length(out) == 0) return(NULL)
  out
}

# Целевая переменная, на которой обучались модели.
# NULL, если моделей нет или они обучены на разных целевых переменных.
trained_target_var <- function(models) {
  if (is.null(models) || length(models) == 0) return(NULL)
  targets <- unlist(lapply(models, function(m) m$target_var), use.names = FALSE)
  if (is.null(targets)) return(NULL)
  targets <- unique(as.character(targets))
  targets <- targets[!is.na(targets) & nzchar(targets)]
  if (length(targets) == 1) targets else NULL
}

# =============================================================================
# Работа с session_data
# =============================================================================

# Очистка всех значений session_data
clear_session_data <- function(session_data) {
  keys <- names(reactiveValuesToList(session_data))
  for (key in keys) session_data[[key]] <- NULL
}

# =============================================================================
# Настройки DT (DataTable)
# =============================================================================

# Стандартные настройки DT с русской локализацией
dt_options <- function(page_length = 10) {
  list(
    pageLength = page_length,
    scrollX = TRUE,
    searching = TRUE,
    ordering = TRUE,
    language = list(
      search = "Поиск:",
      searchPlaceholder = "Введите значение",
      lengthMenu = "Показать _MENU_ записей",
      info = "Показаны _START_ до _END_ из _TOTAL_ записей",
      infoEmpty = "Нет данных",
      infoFiltered = "(отфильтровано из _MAX_ записей)",
      zeroRecords = "Нет подходящих записей",
      emptyTable = "Нет данных",
      paginate = list(
        'first' = "Первая",
        'last' = "Последняя",
        'next' = "Следующая",
        'previous' = "Предыдущая"
      )
    )
  )
}

# =============================================================================
# Конфигурация моделей
# =============================================================================

# Список моделей, доступных для стекинга
stackable_models <- c(
  "Случайный лес" = "rf", "Extra Trees" = "et", "XGBoost" = "xgb",
  "AdaBoost" = "ada", "Логистическая регрессия" = "glm",
  "Наивный Байес" = "nb", "GBM" = "gbm", "Дерево решений" = "rpart",
  "k-NN" = "knn", "ЛДА" = "lda"
)

# Человекочитаемые названия моделей
model_names <- c(
  "rf" = "Случайный лес", "et" = "Extra Trees", "gbm" = "GBM",
  "xgb" = "XGBoost", "ada" = "AdaBoost", "stack" = "Стекинг",
  "glm" = "Логистическая регрессия", "knn" = "k-ближайшие соседи",
  "rpart" = "Дерево решений", "nb" = "Наивный Байес", "lda" = "ЛДА"
)

# Список всех моделей для выбора в UI
all_model_choices <- c(
  "Случайный лес" = "rf", "Extra Trees" = "et", "GBM" = "gbm",
  "XGBoost" = "xgb", "AdaBoost" = "ada", "Стекинг" = "stack",
  "Логистическая регрессия" = "glm", "k-ближайшие соседи" = "knn",
  "Дерево решений" = "rpart", "Наивный Байес" = "nb", "ЛДА" = "lda"
)

# Группы моделей для явного отображения в интерфейсе обучения.
bagging_model_choices <- c(
  "Случайный лес" = "rf",
  "Extra Trees" = "et"
)

boosting_model_choices <- c(
  "GBM" = "gbm",
  "XGBoost" = "xgb",
  "AdaBoost" = "ada"
)

stacking_model_choices <- c(
  "Стекинг" = "stack"
)

regular_model_choices <- c(
  "Логистическая регрессия" = "glm",
  "k-ближайшие соседи" = "knn",
  "Дерево решений" = "rpart",
  "Наивный Байес" = "nb",
  "ЛДА" = "lda"
)

# =============================================================================
# Загрузка библиотек для фоновых воркеров
# =============================================================================

# Библиотеки, необходимые для обучения моделей
model_libraries <- c(
  "caret", "randomForest", "xgboost", "gbm", "e1071", "rpart",
  "nnet", "ranger", "adabag", "ada", "kknn", "MASS", "pROC"
)

# Загрузка библиотек и исходников в воркере
load_worker_environment <- function() {
  for (lib in model_libraries) {
    library(lib, character.only = TRUE)
  }
  # shared_utils уже загружен, но для надёжности загружаем зависимости
  source("R/utils.R")
  source("R/model_trainers.R")
  source("R/stacking_utils.R")
  source("R/db_functions.R")
}
