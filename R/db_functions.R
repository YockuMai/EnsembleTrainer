# R/db_functions.R


get_db_conn <- function() {
  dbConnect(SQLite(), "ensemble_trainer.db")
}

init_db <- function() {
  conn <- get_db_conn()
  on.exit(dbDisconnect(conn))
  dbExecute(conn, "
    CREATE TABLE IF NOT EXISTS users (
      id INTEGER PRIMARY KEY AUTOINCREMENT,
      username TEXT UNIQUE NOT NULL,
      password_hash TEXT NOT NULL,
      created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    )
  ")
   dbExecute(conn, "
     CREATE TABLE IF NOT EXISTS session_metadata (
     id INTEGER PRIMARY KEY AUTOINCREMENT,
     user_id INTEGER NOT NULL,
     data_key TEXT NOT NULL,           -- Ключ данных (например, \"model\", \"predictions\")
     file_path TEXT NOT NULL,          -- Путь к файлу с данными
     file_size INTEGER,                -- Размер файла в байтах
     updated_at TEXT DEFAULT CURRENT_TIMESTAMP,
     FOREIGN KEY (user_id) REFERENCES users(id),
     UNIQUE(user_id, data_key)         -- Уникальность по user_id и data_key
     )
   ")
   dbExecute(conn, "
     CREATE TABLE IF NOT EXISTS experiments (
     id INTEGER PRIMARY KEY AUTOINCREMENT,
     user_id INTEGER NOT NULL,
     name TEXT NOT NULL,
     description TEXT,                 -- Пользовательское описание эксперимента
     data_path TEXT NOT NULL,          -- Путь к RDS файлу с сессионными данными
     created_at TEXT DEFAULT CURRENT_TIMESTAMP,
     FOREIGN KEY (user_id) REFERENCES users(id)
     )
   ")

   # Миграция: в БД, созданных до появления описания, колонки ещё нет
   exp_cols <- dbGetQuery(conn, "PRAGMA table_info(experiments)")$name
   if (!"description" %in% exp_cols) {
     dbExecute(conn, "ALTER TABLE experiments ADD COLUMN description TEXT")
   }
 }

register_user <- function(username, password) {
  if (nchar(username) < 3) return(list(success = FALSE, message = "Логин слишком короткий"))
  if (nchar(password) < 4) return(list(success = FALSE, message = "Пароль слишком короткий"))
  conn <- get_db_conn()
  on.exit(dbDisconnect(conn))
  hash <- bcrypt::hashpw(password, bcrypt::gensalt())
  tryCatch({
    dbExecute(conn, "INSERT INTO users (username, password_hash) VALUES (?, ?)",
              params = list(username, hash))
    list(success = TRUE, message = "Пользователь зарегистрирован")
  }, error = function(e) {
    if (grepl("UNIQUE constraint", e$message)) {
      list(success = FALSE, message = "Пользователь с таким логином уже существует")
    } else {
      list(success = FALSE, message = paste("Ошибка БД:", e$message))
    }
  })
}

authenticate_user <- function(username, password) {
  conn <- get_db_conn()
  on.exit(dbDisconnect(conn))
  res <- dbGetQuery(conn, "SELECT id, password_hash FROM users WHERE username = ?",
                    params = list(username))
  if (nrow(res) == 0) {
    return(list(success = FALSE, user_id = NULL, message = "Пользователь не найден"))
  }
  if (bcrypt::checkpw(password, res$password_hash)) {
    return(list(success = TRUE, user_id = res$id[1], message = "Вход выполнен успешно"))
  } else {
    return(list(success = FALSE, user_id = NULL, message = "Неверный пароль"))
  }
}

# =============================================================================
# Функции для работы с экспериментами
# =============================================================================

# Сохранение эксперимента: копируем файлы данных и моделей в директорию эксперимента
# (быстро, без сериализации больших объектов в память)
save_experiment <- function(user_id, name, session_data, description = NULL,
                            base_path = "experiments") {
  if (is.null(user_id)) return(list(success = FALSE, message = "Пользователь не авторизован"))
  
  # Создаём директорию для экспериментов пользователя
  user_dir <- file.path(base_path, paste0("user_", user_id))
  if (!dir.exists(user_dir)) dir.create(user_dir, recursive = TRUE)
  
  # Сериализуем сессионные данные (без user_id)
  data_to_save <- reactiveValuesToList(session_data)
  data_to_save$user_id <- NULL
  # Прогресс обучения не относится к эксперименту
  data_to_save$lesson_progress <- NULL
  
  # Копируем FST-файлы данных в директорию эксперимента (быстро, без загрузки в память)
  for (key in c("original_data_path", "preprocess_path")) {
    fst_path <- data_to_save[[key]]
    if (!is.null(fst_path) && file.exists(fst_path)) {
      new_fst_path <- file.path(user_dir, paste0("data_", key, ".fst"))
      file.copy(fst_path, new_fst_path, overwrite = TRUE)
      data_to_save[[key]] <- new_fst_path
    }
  }
  
  # Копируем файлы моделей в директорию эксперимента (быстро)
  if (!is.null(data_to_save$trained_models) && length(data_to_save$trained_models) > 0) {
    models_dir <- file.path(user_dir, "models")
    if (!dir.exists(models_dir)) dir.create(models_dir, recursive = TRUE)
    
    for (mid in names(data_to_save$trained_models)) {
      meta <- data_to_save$trained_models[[mid]]
      if (!is.null(meta$path) && file.exists(meta$path)) {
        # Копируем файл модели
        new_model_path <- file.path(models_dir, basename(meta$path))
        file.copy(meta$path, new_model_path, overwrite = TRUE)
        # Обновляем путь в метаданных
        data_to_save$trained_models[[mid]]$path <- new_model_path
      }
    }
  }
  
  # Путь к файлу эксперимента (только метаданные, без больших объектов)
  timestamp <- format(Sys.time(), "%Y%m%d%H%M%S")
  data_path <- file.path(user_dir, paste0("exp_", timestamp, ".rds"))
  
  saveRDS(data_to_save, data_path)
  
  conn <- get_db_conn()
  on.exit(dbDisconnect(conn))
  
  tryCatch({
    # NULL/NA в DBI-параметрах не допускается — пустое описание пишем как NA
    desc_value <- if (is.null(description) || is.na(description)) "" else trimws(description)
    if (!nzchar(desc_value)) desc_value <- NA_character_

    dbExecute(conn,
              "INSERT INTO experiments (user_id, name, description, data_path) VALUES (?, ?, ?, ?)",
              params = list(user_id, name, desc_value, data_path))
    list(success = TRUE, message = "Эксперимент сохранён", data_path = data_path)
  }, error = function(e) {
    if (file.exists(data_path)) unlink(data_path)
    list(success = FALSE, message = paste("Ошибка сохранения эксперимента:", e$message))
  })
}

# Список экспериментов пользователя
list_experiments <- function(user_id) {
  if (is.null(user_id)) return(data.frame())
  conn <- get_db_conn()
  on.exit(dbDisconnect(conn))
  dbGetQuery(conn, "SELECT id, name, description, data_path, created_at FROM experiments WHERE user_id = ? ORDER BY created_at DESC",
             params = list(user_id))
}

# Загрузка эксперимента: копируем файлы данных и моделей обратно в session_data
# (быстро, без сериализации больших объектов)
load_experiment <- function(user_id, experiment_id, base_path = "experiments",
                            session_base_path = "session_data") {
  if (is.null(user_id)) return(NULL)
  conn <- get_db_conn()
  on.exit(dbDisconnect(conn))
  res <- dbGetQuery(conn, "SELECT data_path, description FROM experiments WHERE id = ? AND user_id = ?",
                    params = list(experiment_id, user_id))
  if (nrow(res) == 0) return(NULL)
  data_path <- res$data_path[1]
  if (!file.exists(data_path)) return(NULL)
  exp_data <- readRDS(data_path)

  # Описание эксперимента сохраняем в сессию — оно описывает загруженные данные
  exp_desc <- res$description[1]
  if (!is.null(exp_desc) && !is.na(exp_desc) && nzchar(exp_desc)) {
    exp_data$data_description <- exp_desc
  }
  
  # Копируем FST-файлы данных обратно в session_data пользователя
  user_dir <- file.path(session_base_path, paste0("user_", user_id))
  if (!dir.exists(user_dir)) dir.create(user_dir, recursive = TRUE)
  
  for (key in c("original_data_path", "preprocess_path")) {
    fst_path <- exp_data[[key]]
    if (!is.null(fst_path) && file.exists(fst_path)) {
      new_fst_path <- file.path(user_dir, paste0(key, ".fst"))
      file.copy(fst_path, new_fst_path, overwrite = TRUE)
      exp_data[[key]] <- new_fst_path
    }
  }
  
  # Копируем файлы моделей обратно в session_data/models
  if (!is.null(exp_data$trained_models) && length(exp_data$trained_models) > 0) {
    models_dir <- file.path(user_dir, "models")
    if (!dir.exists(models_dir)) dir.create(models_dir, recursive = TRUE)
    
    for (mid in names(exp_data$trained_models)) {
      meta <- exp_data$trained_models[[mid]]
      if (!is.null(meta$path) && file.exists(meta$path)) {
        # Копируем файл модели
        new_model_path <- file.path(models_dir, basename(meta$path))
        file.copy(meta$path, new_model_path, overwrite = TRUE)
        # Обновляем путь в метаданных
        exp_data$trained_models[[mid]]$path <- new_model_path
      }
    }
  }
  
  exp_data
}

# Удаление эксперимента
delete_experiment <- function(user_id, experiment_id) {
  if (is.null(user_id)) return(FALSE)
  conn <- get_db_conn()
  on.exit(dbDisconnect(conn))
  res <- dbGetQuery(conn, "SELECT data_path FROM experiments WHERE id = ? AND user_id = ?",
                    params = list(experiment_id, user_id))
  if (nrow(res) > 0) {
    data_path <- res$data_path[1]
    user_dir <- dirname(data_path)
    
    # Загружаем данные эксперимента, чтобы узнать какие файлы ему принадлежат
    if (file.exists(data_path)) {
      exp_data <- tryCatch(readRDS(data_path), error = function(e) NULL)
      
      if (!is.null(exp_data)) {
        # Удаляем файлы данных
        for (key in c("original_data_path", "preprocess_path")) {
          fst_path <- exp_data[[key]]
          if (!is.null(fst_path) && file.exists(fst_path)) {
            unlink(fst_path)
          }
        }
        
        # Удаляем файлы моделей, принадлежащие этому эксперименту
        if (!is.null(exp_data$trained_models) && length(exp_data$trained_models) > 0) {
          for (mid in names(exp_data$trained_models)) {
            meta <- exp_data$trained_models[[mid]]
            if (!is.null(meta$path) && file.exists(meta$path)) {
              unlink(meta$path)
            }
          }
        }
      }
      
      # Удаляем главный RDS файл эксперимента
      unlink(data_path)
    }
    
    # Удаляем пустые директории, если они остались
    if (dir.exists(user_dir)) {
      # Проверяем, пустая ли директория
      remaining_files <- list.files(user_dir, recursive = TRUE, all.files = TRUE)
      if (length(remaining_files) == 0) {
        unlink(user_dir, recursive = TRUE)
      }
    }
  }
  dbExecute(conn, "DELETE FROM experiments WHERE id = ? AND user_id = ?",
            params = list(experiment_id, user_id))
  TRUE
}

# ----- Сохранение метаданных в SQLite (обновлено) -----
save_user_data <- function(user_id, session_data, base_path = "session_data") {
  if (is.null(user_id)) return(invisible(FALSE))
  
  conn <- get_db_conn()
  on.exit(dbDisconnect(conn))
  
  # Список ключей, которые мы сохраняем как файлы (пути или RDS)
  managed_keys <- c("original_data_path", "original_data_name", "data_description", "preprocess_path", 
                    "model_params", "training_results", "trained_models",
                    "lesson_progress")
  
  # Удаляем старые записи для этих ключей (чтобы очистить удалённые)
  for (key in managed_keys) {
    dbExecute(conn, "DELETE FROM session_metadata WHERE user_id = ? AND data_key = ?",
              params = list(user_id, key))
  }
  
  # Теперь вставляем актуальные записи (остальной код без изменений)
  user_dir <- file.path(base_path, paste0("user_", user_id))
  if (!dir.exists(user_dir)) dir.create(user_dir, recursive = TRUE)
  
  for (key in names(session_data)) {
    value <- session_data[[key]]
    if (is.null(value)) next
    
    if (key %in% c("original_data_path", "preprocess_path") && is.character(value) && length(value) == 1) {
      if (file.exists(value)) {
        file_size <- file.info(value)$size
        dbExecute(conn,
          "INSERT INTO session_metadata (user_id, data_key, file_path, file_size, updated_at)
           VALUES (?, ?, ?, ?, CURRENT_TIMESTAMP)",
          params = list(user_id, key, value, file_size)
        )
      }
    } else if (key %in% c("original_data_name", "data_description", "model_params", "training_results", "trained_models", "lesson_progress")) {
      rds_path <- file.path(user_dir, paste0(key, ".rds"))
      saveRDS(value, rds_path)
      file_size <- file.info(rds_path)$size
      dbExecute(conn,
        "INSERT INTO session_metadata (user_id, data_key, file_path, file_size, updated_at)
         VALUES (?, ?, ?, ?, CURRENT_TIMESTAMP)",
        params = list(user_id, key, rds_path, file_size)
      )
    }
  }
  invisible(TRUE)
}

# ----- Загрузка метаданных из SQLite (обновлено) -----
load_user_data <- function(user_id, base_path = "session_data") {
  if (is.null(user_id)) return(NULL)
  
  conn <- get_db_conn()
  on.exit(dbDisconnect(conn))
  
  res <- dbGetQuery(
    conn,
    "SELECT data_key, file_path FROM session_metadata WHERE user_id = ?",
    params = list(user_id)
  )
  if (nrow(res) == 0) return(NULL)
  
  session_data <- list()
  for (i in 1:nrow(res)) {
    key <- res$data_key[i]
    path <- res$file_path[i]
    if (!file.exists(path)) next
    
    # Определяем тип по ключу
    if (key %in% c("original_data_path", "preprocess_path")) {
      # Это пути к FST файлам – сохраняем как строку
      session_data[[key]] <- path
    } else if (key %in% c("data_description", "model_params", "training_results", "trained_models", "lesson_progress")) {
      # Это RDS файлы с метаданными
      session_data[[key]] <- readRDS(path)
    } else {
      # fallback: если файл .rds, пробуем загрузить
      if (grepl("\\.rds$", path)) {
        session_data[[key]] <- readRDS(path)
      } else {
        session_data[[key]] <- path
      }
    }
  }
  return(session_data)
}

# ----- Функции для работы с файлами датафреймов (FST) -----
save_data_frame <- function(df, user_id, key, base_path = "session_data") {
  user_dir <- file.path(base_path, paste0("user_", user_id))
  if (!dir.exists(user_dir)) dir.create(user_dir, recursive = TRUE)
  file_path <- file.path(user_dir, paste0(key, ".fst"))
  fst::write_fst(df, file_path, compress = 100)
  file_path
}

load_data_frame <- function(file_path) {
  if (!file.exists(file_path)) return(NULL)
  fst::read_fst(file_path)
}

# ----- Функции для работы с моделями -----
save_model <- function(model, user_id, model_id, base_path = "session_data") {
  user_dir <- file.path(base_path, paste0("user_", user_id), "models")
  if (!dir.exists(user_dir)) dir.create(user_dir, recursive = TRUE)
  timestamp <- format(Sys.time(), "%Y%m%d%H%M%S")
  
  # Для стекинга всегда используем RDS, т.к. нужно сохранить stack_* поля
  # Для обычных xgboost используем xgb.save
  if (inherits(model, "xgb.Booster") && is.null(model$stack_base_models_trained)) {
    file_path <- file.path(user_dir, paste0(model_id, "_", timestamp, ".xgb"))
    xgboost::xgb.save(model, file_path)
  } else {
    file_path <- file.path(user_dir, paste0(model_id, "_", timestamp, ".rds"))
    saveRDS(model, file_path, compress = "gzip")
  }
  file_path
}

load_model <- function(model_path) {
  if (!file.exists(model_path)) {
    stop("Файл модели не найден: ", model_path)
  }
  ext <- tools::file_ext(model_path)
  if (ext == "xgb") {
    return(xgboost::xgb.load(model_path))
  } else {
    return(readRDS(model_path))
  }
}

# ----- Очистка всех файлов пользователя и записей в БД -----
clear_user_files <- function(user_id, base_path = "session_data") {
  user_dir <- file.path(base_path, paste0("user_", user_id))
  if (dir.exists(user_dir)) {
    unlink(user_dir, recursive = TRUE)
  }
  conn <- get_db_conn()
  on.exit(dbDisconnect(conn))
  dbExecute(conn, "DELETE FROM session_metadata WHERE user_id = ?", params = list(user_id))
  invisible(TRUE)
}