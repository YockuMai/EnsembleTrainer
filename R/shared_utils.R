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
      lengthMenu = "Показать _MENU_ записей",
      info = "Показаны _START_ до _END_ из _TOTAL_ записей",
      infoEmpty = "Нет данных",
      infoFiltered = "(отфильтровано из _MAX_ записей)",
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
