# =============================================================================
# Модуль обучения моделей (UI + server)
# Использует R/model_trainers.R и R/stacking_utils.R
# =============================================================================

modelTrainingUI <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      column(
        width = 12,
        div(
          style = "margin-bottom: 20px; display: flex; gap: 10px; flex-wrap: wrap;",
          actionButton(
            inputId = ns("train_btn"),
            label = "Обучить выбранные модели",
            icon = icon("play"),
            class = "btn-primary btn-lg"
          ),
          actionButton(
            inputId = ns("save_exp_btn"),
            label = "Сохранить эксперимент",
            icon = icon("save"),
            class = "btn-secondary"
          ),
          uiOutput(ns("cancel_btn_ui"))
        ),
        div(
          style = "margin-top: 20px;",
          # Индикатор прогресса рендерится отдельно от таблицы результатов,
          # чтобы ежесекундное обновление статусов не перерисовывало таблицу
          uiOutput(ns("training_status_ui")),
          uiOutput(ns("results_output"))
        )
      )
    )
  )
}

# -----------------------------------------------------------------------------
# Функция фонового обучения (выполняется в воркере)
#
# ВАЖНО: модели обучаются СТРОГО ПОСЛЕДОВАТЕЛЬНО, в одном и том же процессе,
# без внутреннего кластера/параллелизма. Это гарантирует, что замеренное время
# обучения каждой модели не зависит от количества выбранных моделей:
# при запуске одной модели время такое же, как и при запуске пачки моделей
# (нет конкуренции за CPU и дополнительных накладных расходов на воркеры).
# -----------------------------------------------------------------------------
bg_train <- function(train_path, test_path, target, params_list, user_id,
                     ordered_models, result_path, status_dir, data_filename) {
  # Загружаем общие утилиты (определяет load_worker_environment в воркере)
  source("R/shared_utils.R")

  # Данные читаются один раз и переиспользуются для всех моделей,
  # поэтому накладные расходы одинаковы и для одной модели, и для пачки
  train_data <- readRDS(train_path)
  test_data <- readRDS(test_path)

  # Безопасная запись статуса модели в файл (не должна ломать обучение)
  write_status <- function(model_id, status) {
    tryCatch(
      saveRDS(status, file.path(status_dir, paste0("status_", model_id, ".rds"))),
      error = function(e) NULL
    )
  }

  # Фиксированные seed'ы для каждой модели.
  # Одинаковый seed делает обучение воспроизводимым: модель строит одни и те же
  # бутстрэп-выборки независимо от того, запущена она одна или в пачке,
  # поэтому и время её обучения сопоставимо между запусками.
  model_seeds <- c(
    rf = 20240101L, et = 20240102L, gbm = 20240103L, xgb = 20240104L,
    ada = 20240105L, glm = 20240106L, knn = 20240107L, rpart = 20240108L,
    nb = 20240109L, lda = 20240110L, stack = 20240111L
  )

  # ---------------------------------------------------------------------------
  # Разогрев вычислительного окружения (вне замера времени).
  # Первый вызов любой модели включает накладные расходы на ленивую загрузку
  # пространств имён и JIT-компиляцию функций метрик/прогноза. Если их не
  # выполнить заранее, они попадут в замер времени той модели, которая
  # обучается первой, и время будет зависеть от порядка/состава пачки.
  # Разогрев выполняется на маленькой подвыборке со всеми классами.
  # ---------------------------------------------------------------------------
  warm_up_sample <- function() {
    y <- train_data[[target]]
    lev <- levels(y)
    if (is.null(lev) || length(lev) < 2) return(NULL)
    per_class <- max(2L, ceiling(60 / length(lev)))
    idx <- unlist(lapply(lev, function(cl) utils::head(which(y == cl), per_class)),
                  use.names = FALSE)
    if (length(idx) < 6L) return(NULL)
    train_data[idx, , drop = FALSE]
  }

  warm_up_model <- function(model_id, params) {
    if (is.null(params)) return(invisible(NULL))
    sub <- warm_up_sample()
    if (is.null(sub)) return(invisible(NULL))
    tryCatch(
      train_single_model(model_id, params, sub, sub, target),
      error = function(e) NULL
    )
    invisible(NULL)
  }

  for (mid in ordered_models) {
    if (mid == "stack") {
      # Стекинг прогреваем целиком на мини-выборке: это разогревает и базовые
      # модели, и мета-модель (nnet::multinom и т.п.)
      sp <- params_list$params$stack
      sub <- warm_up_sample()
      if (!is.null(sp) && !is.null(sub)) {
        tryCatch(
          train_stacking(sp, sub, sub, target),
          error = function(e) NULL
        )
      }
    } else {
      warm_up_model(mid, params_list$params[[mid]])
    }
  }

  # Чистим память после разогрева: иначе сборка мусора может попасть
  # в замер времени и исказить его (особенно у первой обучаемой модели)
  gc()

  # Последовательное обучение моделей в порядке ordered_models
  # (стекинг идёт последним — после всех базовых моделей)
  raw_results <- vector("list", length(ordered_models))

  for (i in seq_along(ordered_models)) {
    model_id <- ordered_models[[i]]
    params <- params_list$params[[model_id]]

    if (is.null(params)) {
      write_status(model_id, "error")
      raw_results[[i]] <- list(model_id = model_id, success = FALSE,
                               error = "Параметры не найдены")
      next
    }

    raw_results[[i]] <- tryCatch({
      # Фиксированный seed до начала замера: состав пачки не влияет на обучение
      seed <- model_seeds[[model_id]]
      if (is.null(seed)) seed <- 20240100L
      set.seed(seed)

      # Чистая куча перед замером — одинаковая для одной модели и для пачки
      gc()

      # Замеряем только само обучение модели:
      # подготовка данных и разогрев не зависят от числа выбранных моделей
      start_time <- Sys.time()

      if (model_id == "stack") {
        res <- train_stacking(params, train_data, test_data, target)
      } else {
        res <- train_single_model(model_id, params, train_data, test_data, target)
      }

      train_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))

      # Сохранение модели выполняется уже после замера времени
      model_path <- save_model(res$model, user_id, model_id)

      result_list <- list(
        model_id = model_id,
        model_path = model_path,
        metrics = res$metrics,
        params = params,
        class = res$class,
        label = res$label,
        train_time = train_time,
        success = TRUE
      )

      # Записываем статус завершения сразу после обучения модели
      write_status(model_id, "done")

      # Записываем результат модели сразу после обучения
      result_file <- file.path(status_dir, paste0("result_", model_id, ".rds"))
      tryCatch(saveRDS(result_list, result_file), error = function(e) NULL)

      # Освобождаем память между моделями (вне замера времени)
      res$model <- NULL
      gc()

      result_list
    }, error = function(e) {
      write_status(model_id, "error")
      gc()
      list(model_id = model_id, success = FALSE, error = e$message)
    })
  }

  # Удаляем временные файлы данных
  unlink(train_path)
  unlink(test_path)

  # Сохраняем результаты в файл-сигнал
  saveRDS(raw_results, result_path)

  # Записываем статус завершения для каждой модели
  for (res in raw_results) {
    if (is.list(res) && !is.null(res$model_id)) {
      status <- if (!is.null(res$success) && isTRUE(res$success)) "done" else "error"
      write_status(res$model_id, status)
    }
  }

  "done"
}

# -----------------------------------------------------------------------------
# Обёртка для фонового процесса (callr::r_bg).
# Загружает библиотеки уже внутри процесса и запускает последовательное обучение,
# поэтому главный процесс Shiny не блокируется при старте обучения.
# -----------------------------------------------------------------------------
training_worker_fun <- function(bg_fun, train_path, test_path, target, params_list,
                                user_id, ordered_models, result_path, status_dir,
                                data_filename) {
  err <- tryCatch({
    source("R/shared_utils.R")
    load_worker_environment()
    bg_fun(train_path, test_path, target, params_list, user_id,
           ordered_models, result_path, status_dir, data_filename)
    NULL
  }, error = function(e) conditionMessage(e))

  if (!is.null(err)) {
    # Обучение упало целиком — оставляем файл-сигнал, чтобы UI не ждал вечно
    try(
      saveRDS(
        list(list(model_id = NA_character_, success = FALSE,
                  error = paste("Ошибка запуска обучения:", err))),
        result_path
      ),
      silent = TRUE
    )
  }

  invisible(NULL)
}

# -----------------------------------------------------------------------------
# Серверная часть модуля обучения
# -----------------------------------------------------------------------------

modelTrainingServer <- function(id, session_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ---- Инициализация полей в session_data ----
    observe({
      if (is.null(session_data$trained_models)) {
        session_data$trained_models <- list()
      }
      if (is.null(session_data$training_results)) {
        session_data$training_results <- NULL
      }
    })
    
    # ---- Автоматическая очистка моделей при удалении данных ----
    observeEvent(c(session_data$original_data_path, session_data$preprocess_path), {
      if (is.null(session_data$original_data_path) && is.null(session_data$preprocess_path)) {
        removed <- clear_trained_models(session_data)
        if (removed > 0) {
          user_id <- session_data$user_id
          if (!is.null(user_id)) {
            save_user_data(user_id, session_data)
          }
          showNotification("Модели и результаты очищены в связи с удалением данных", type = "message")
        }
      }
    }, ignoreNULL = FALSE)
    
    # ---- Формирование строки параметров для таблицы ----
    format_params_string <- function(model_id, params_list) {
      if (model_id == "stack") {
        p <- params_list$params$stack
        paste0("Базовые модели: ", paste(p$base_models, collapse = ", "),
               "; Мета-модель: ", p$meta_model)
      } else {
        p <- params_list$params[[model_id]]
        paste(paste0(names(p), ": ", unlist(p)), collapse = "; ")
      }
    }
    
    # ---- Реактивные значения для отслеживания состояния ----
    training_state <- reactiveValues(
      running = FALSE,
      result_path = NULL,
      process = NULL,      # фоновый процесс обучения (callr::r_bg)
      log_path = NULL,     # лог фонового процесса обучения
      params_list = NULL,
      ordered_models = NULL,
      user_id = NULL,
      before_models = NULL,
      status_dir = NULL,
      model_statuses = list(),
      completed_models = list(),  # model_id -> время завершения (Sys.time)
      data_filename = NULL,
      feature_schema = NULL,      # признаки, на которых обучались модели
      target_levels = NULL        # уровни целевой переменной при обучении
    )
    
    # ---- Кнопка отмены обучения ----
    output$cancel_btn_ui <- renderUI({
      if (!training_state$running) return(NULL)
      actionButton(
        inputId = ns("cancel_btn"),
        label = "Отменить обучение",
        icon = icon("stop"),
        class = "btn-danger btn-lg",
        style = "margin-left: 10px;"
      )
    })
    
    # ---- Обработчик отмены обучения ----
    observeEvent(input$cancel_btn, {
      # Принудительно завершаем фоновый процесс обучения
      if (!is.null(training_state$process)) {
        tryCatch(training_state$process$kill(), error = function(e) NULL)
        training_state$process <- NULL
      }
      
      # Процесс уже убит, частично сохранённые модели удаляются ниже
      
      # Удаляем модели, которые успели сохраниться на диск
      if (!is.null(training_state$user_id) && !is.null(training_state$before_models)) {
        models_dir <- file.path("session_data", paste0("user_", training_state$user_id), "models")
        if (dir.exists(models_dir)) {
          current_models <- list.files(models_dir, pattern = "\\.(rds|xgb)$")
          new_models <- setdiff(current_models, training_state$before_models)
          for (f in new_models) {
            file_path <- file.path(models_dir, f)
            if (file.exists(file_path)) unlink(file_path)
          }
        }
      }
      
      # Удаляем файл-сигнал результата, если вдруг уже появился
      if (!is.null(training_state$result_path) && file.exists(training_state$result_path)) {
        unlink(training_state$result_path)
      }
      
      # Сбрасываем состояние
      training_state$running <- FALSE
      training_state$result_path <- NULL
      training_state$params_list <- NULL
      training_state$ordered_models <- NULL
      training_state$user_id <- NULL
      training_state$log_path <- NULL
      training_state$before_models <- NULL
      training_state$status_dir <- NULL
      training_state$model_statuses <- list()
      training_state$completed_models <- list()
      training_state$feature_schema <- NULL
      training_state$target_levels <- NULL
      
      showNotification("Обучение отменено", type = "warning")
      gc()
    })
    
    # ---- Таймер для опроса результата (в реактивном контексте Shiny) ----
    poll_timer <- reactiveTimer(1000)
    
    observe({
      poll_timer()
      
      # Проверяем только если обучение запущено
      if (!training_state$running) return()
      if (is.null(training_state$result_path)) return()
      
      # ---- Обновляем статусы моделей по статус-файлам ----
      if (!is.null(training_state$status_dir) && dir.exists(training_state$status_dir)) {
        status_files <- list.files(training_state$status_dir, pattern = "^status_.*\\.rds$", full.names = TRUE)
        for (sf in status_files) {
          mid <- gsub("^status_|\\.rds$", "", basename(sf))
          st <- tryCatch(readRDS(sf), error = function(e) NULL)
          if (!is.null(st) && !identical(training_state$model_statuses[[mid]], st)) {
            training_state$model_statuses[[mid]] <- st
          }
        }
      }
      
      res_path <- training_state$result_path

      # Процесс обучения завершился, а файла результата нет — значит обучение
      # упало (например, закончилась память): сбрасываем индикатор и сообщаем
      proc <- training_state$process
      if (!is.null(proc) && !isTRUE(proc$is_alive()) && !file.exists(res_path)) {
        log_tail <- tryCatch({
          lp <- training_state$log_path
          if (!is.null(lp) && file.exists(lp)) {
            ln <- readLines(lp, warn = FALSE)
            ln <- ln[nzchar(trimws(ln))]
            paste(utils::tail(ln, 3), collapse = " | ")
          } else ""
        }, error = function(e) "")

        training_state$process <- NULL
        training_state$running <- FALSE
        training_state$result_path <- NULL
        training_state$model_statuses <- list()

        showNotification(
          if (nzchar(log_tail)) paste("Обучение прервано:", log_tail)
          else "Обучение прервано: фоновый процесс завершился с ошибкой",
          type = "error", duration = 10
        )
        gc()
        return()
      }
      
      if (file.exists(res_path)) {
        # Воркер завершил работу — читаем результат
        raw_results <- readRDS(res_path)
        unlink(res_path)
        
        # Завершаем фоновый процесс, если он ещё жив
        if (!is.null(training_state$process)) {
          tryCatch(training_state$process$kill(), error = function(e) NULL)
          training_state$process <- NULL
        }
        
        # Сохраняем параметры до очистки
        params_list <- training_state$params_list
        ordered_models <- training_state$ordered_models
        user_id <- training_state$user_id
        data_filename <- training_state$data_filename
        feature_schema <- training_state$feature_schema
        target_levels <- training_state$target_levels
        
        # Сбрасываем состояние
        training_state$running <- FALSE
        training_state$result_path <- NULL
        training_state$feature_schema <- NULL
        training_state$target_levels <- NULL
        
        # Обрабатываем результаты
        if (is.list(raw_results)) {
          trained_models_meta <- list()
          results_all <- list()
          
          for (res in raw_results) {
            if (is.list(res) && !is.null(res$success) && res$success) {
              # При повторном обучении той же модели — сохраняем единообразно (с перезаписью)
              # Удаляем старый файл модели, если он есть
              old_meta <- session_data$trained_models[[res$model_id]]
              if (!is.null(old_meta) && !is.null(old_meta$path) && file.exists(old_meta$path)) {
                file.remove(old_meta$path)
              }
              
              trained_models_meta[[res$model_id]] <- list(
                path = res$model_path,
                metrics = res$metrics,
                params = res$params,
                class = res$class,
                train_time = res$train_time %||% NA,
                confusion = attr(res$metrics, "confusion"),
                target_var = params_list$target_var,
                train_ratio = params_list$train_ratio,
                data_filename = data_filename,
                features = feature_schema,
                target_levels = target_levels
              )
              
              results_all[[res$model_id]] <- data.frame(
                model_id = res$model_id,
                Model = ifelse(is.na(model_names[res$model_id]), res$label, model_names[res$model_id]),
                Accuracy = round(res$metrics["Accuracy"], 2),
                Precision = round(res$metrics["Precision"], 2),
                Recall = round(res$metrics["Recall"], 2),
                F1 = round(res$metrics["F1"], 2),
                ROC_AUC = round(res$metrics["ROC_AUC"], 2),
                PR_AUC = round(res$metrics["PR_AUC"], 2),
                LogLoss = round(res$metrics["LogLoss"], 2),
                Kappa = round(res$metrics["Kappa"], 2),
                TrainTime = round(res$train_time %||% NA, 2),
                TargetVar = params_list$target_var,
                TrainRatio = params_list$train_ratio,
                stringsAsFactors = FALSE
              )
            } else {
              err_msg <- if (is.list(res)) (res$error %||% "Неизвестная ошибка") else "Неизвестная ошибка"
              showNotification(paste("Ошибка в модели:", err_msg), type = "error")
            }
          }
          
          if (length(results_all) > 0) {
            final_results <- do.call(rbind, results_all)
            rownames(final_results) <- NULL
            final_results$Params <- sapply(
              names(results_all),
              format_params_string, params_list = params_list
            )
            
            # Единообразное хранение: перезаписываем только модели из текущего обучения,
            # остальные сохраняем как есть
            existing_meta <- session_data$trained_models
            if (is.null(existing_meta)) existing_meta <- list()
            
            # ---- Проверка соответствия целевой переменной ----
            # Целевая переменная, на которой только что обучены модели
            new_target_var <- params_list$target_var
            # Модели, обученные в текущей итерации (их целевая переменная заведомо совпадает)
            current_ids <- names(trained_models_meta)
            # Удаляем ранее сохранённые модели, чья целевая переменная не совпадает с новой
            removed_ids <- character(0)
            for (mid in names(existing_meta)) {
              if (mid %in% current_ids) next
              meta <- existing_meta[[mid]]
              stored_target <- meta$target_var %||% NULL
              # Если целевая переменная не указана или отличается — модель не подходит
              if (is.null(stored_target) ||
                  !identical(as.character(stored_target), as.character(new_target_var))) {
                if (!is.null(meta$path) && file.exists(meta$path)) {
                  try(file.remove(meta$path), silent = TRUE)
                }
                removed_ids <- c(removed_ids, mid)
                existing_meta[[mid]] <- NULL
              }
            }
            
            # Перезаписываем модели, обученные в текущей итерации
            for (mid in names(trained_models_meta)) {
              existing_meta[[mid]] <- trained_models_meta[[mid]]
            }
            session_data$trained_models <- existing_meta
            
            # Перезаписываем существующие записи в таблице результатов
            if (is.null(session_data$training_results)) {
              session_data$training_results <- final_results
            } else {
              existing_res <- session_data$training_results
              # Удаляем строки удалённых моделей с несовпадающей целевой переменной
              if (length(removed_ids) > 0) {
                existing_res <- existing_res[!(existing_res$model_id %in% removed_ids), , drop = FALSE]
              }
              for (mid in final_results$model_id) {
                existing_res <- existing_res[existing_res$model_id != mid, , drop = FALSE]
              }
              session_data$training_results <- rbind(existing_res, final_results)
              if (nrow(session_data$training_results) == 0) {
                session_data$training_results <- NULL
              }
            }
            
            if (length(removed_ids) > 0) {
              showNotification(
                paste("Удалены сохранённые модели с другой целевой переменной:",
                      paste(ifelse(is.na(model_names[removed_ids]), removed_ids, model_names[removed_ids]),
                            collapse = ", ")),
                type = "warning"
              )
            }
            
            save_user_data(user_id, session_data)
            showNotification(
              paste("Обучение завершено! Обучилось", length(results_all),
                    "из", length(ordered_models), "моделей."),
              type = "message"
            )
          } else {
            showNotification("Не удалось обучить ни одну модель", type = "warning")
          }
        } else {
          showNotification("Ошибка: неверный формат результата", type = "error")
        }
        
        gc()
      }
    })
    
    # ---- Обработчик кнопки "Обучить" ----
    observeEvent(input$train_btn, {
      # Защита от повторного запуска, пока идёт текущее обучение
      if (isTRUE(training_state$running)) {
        showNotification("Обучение уже идёт — дождитесь завершения или отмените его",
                         type = "warning")
        return()
      }

      user_id <- session_data$user_id
      req(user_id)
      
      # Загружаем данные
      df <- load_current_data(session_data)
      req(df, session_data$model_params)
      
      params_list <- session_data$model_params
      target <- params_list$target_var
      train_ratio <- params_list$train_ratio
      selected_models <- params_list$selected_models
      
      if (!is.factor(df[[target]])) {
        showNotification("Целевая переменная должна быть факторной", type = "error")
        return()
      }
      
      # Разделение на train/test
      set.seed(789)
      train_idx <- caret::createDataPartition(df[[target]], p = train_ratio, list = FALSE)
      train_data <- df[train_idx, ]
      test_data <- df[-train_idx, ]
      
      # Получаем имя файла данных для отображения
      data_filename <- session_data$original_data_name %||% "N/A"

      # ---- Схема признаков, на которых обучаются модели ----
      # Сохраняется в метаданных модели, чтобы прогнозирование использовало
      # именно эти признаки (имена, типы, уровни) даже если данные потом
      # изменились: столбцы переименованы, удалены или заменена целевая
      feature_schema <- build_feature_schema(train_data, exclude = target)
      target_levels <- levels(train_data[[target]])
      
      # ---- Запуск фонового обучения (отдельный процесс) ----
      # Сохраняем данные во временные файлы
      train_path <- tempfile(fileext = ".rds")
      test_path <- tempfile(fileext = ".rds")
      saveRDS(train_data, train_path, compress = FALSE)
      saveRDS(test_data, test_path, compress = FALSE)
      
      # Путь к файлу с результатами (сигнал завершения)
      result_path <- tempfile(fileext = ".rds")
      
      # Директория для статус-файлов прогресса
      status_dir <- tempfile("status_")
      dir.create(status_dir)
      
      # Освобождаем память
      rm(df, train_data, test_data)
      gc()
      
      # Упорядочиваем модели: сначала обычные, потом стекинг
      have_stack <- "stack" %in% selected_models
      other_models <- if (have_stack) setdiff(selected_models, "stack") else selected_models
      ordered_models <- c(other_models, if (have_stack) "stack")
      
      # Запоминаем список файлов моделей ДО обучения (для очистки при отмене)
      models_dir <- file.path("session_data", paste0("user_", user_id), "models")
      before_models <- if (dir.exists(models_dir)) {
        list.files(models_dir, pattern = "\\.(rds|xgb)$")
      } else character(0)
      
      # Показываем индикатор
      training_state$running <- TRUE
      training_state$result_path <- result_path
      training_state$params_list <- params_list
      training_state$ordered_models <- ordered_models
      training_state$user_id <- user_id
      training_state$before_models <- before_models
      training_state$status_dir <- status_dir
      training_state$model_statuses <- setNames(
        rep(list("pending"), length(ordered_models)),
        ordered_models
      )
      training_state$completed_models <- list()
      training_state$data_filename <- data_filename
      training_state$feature_schema <- feature_schema
      training_state$target_levels <- target_levels
      
      showNotification(
        paste("Запущено последовательное обучение", length(ordered_models), "моделей в фоне..."),
        type = "message", duration = NULL
      )
      
      # ---- Запуск обучения в отдельном процессе (не блокирует UI) ----
      # Раньше воркер создавался через parallel::makeCluster() прямо в главном
      # процессе: создание кластера и загрузка библиотек (~5 секунд) замораживали
      # интерфейс при каждом запуске обучения. callr::r_bg стартует процесс сразу,
      # а подготовка окружения и обучение идут уже внутри него.
      log_path <- file.path(status_dir, "worker_log.txt")
      err_log_path <- file.path(status_dir, "worker_err.txt")

      # Обучение выполняется строго последовательно в одном фоновом процессе,
      # поэтому время обучения модели не зависит от количества выбранных моделей
      training_state$log_path <- log_path
      training_state$process <- callr::r_bg(
        training_worker_fun,
        args = list(bg_train, train_path, test_path, target, params_list, user_id,
                    ordered_models, result_path, status_dir, data_filename),
        wd = getwd(),
        supervise = TRUE,
        stdout = log_path,
        stderr = err_log_path
      )
    })
    
    # ---- Сохранение текущего эксперимента ----
    # Перед сохранением спрашиваем название и описание в модальном окне
    observeEvent(input$save_exp_btn, {
      req(session_data$user_id)

      default_name <- paste0("Эксперимент ", format(Sys.time(), "%d.%m.%Y %H:%M"))
      current_desc <- session_data$data_description %||% ""

      showModal(modalDialog(
        title = tagList(icon("save"), "Сохранение эксперимента"),
        easyClose = FALSE,
        size = "m",
        textInput(ns("exp_name_input"), "Название эксперимента",
                  value = default_name,
                  placeholder = "Например: Случайный лес, 100 деревьев"),
        textAreaInput(ns("exp_desc_input"), "Описание эксперимента",
                      value = current_desc, rows = 4, resize = "vertical",
                      placeholder = "Что проверяли: данные, модели, параметры и результат"),
        footer = tagList(
          modalButton("Отмена"),
          actionButton(ns("save_exp_confirm"), "Сохранить",
                       class = "btn-primary", icon = icon("check"))
        )
      ))
    })

    # ---- Подтверждение сохранения из модального окна ----
    observeEvent(input$save_exp_confirm, {
      user_id <- session_data$user_id
      req(user_id)

      exp_name <- trimws(input$exp_name_input %||% "")
      if (!nzchar(exp_name)) {
        showNotification("Введите название эксперимента", type = "warning")
        return()
      }

      exp_desc <- trimws(input$exp_desc_input %||% "")

      # Сохраняем эксперимент
      res <- save_experiment(user_id, exp_name, session_data,
                             description = if (nzchar(exp_desc)) exp_desc else NULL)
      if (res$success) {
        removeModal()
        # Обновляем список экспериментов в истории
        experiments_refresh(experiments_refresh() + 1)
        showNotification("Эксперимент сохранён", type = "message")
      } else {
        showNotification(res$message, type = "error")
      }
    })
    
    # ---- Удаление конкретной модели и её результата ----
    observeEvent(input$delete_model_btn, {
      mid <- input$delete_model_btn
      if (is.null(mid) || mid == "") return()
      
      # Удаляем файл модели
      meta <- session_data$trained_models[[mid]]
      if (!is.null(meta) && !is.null(meta$path) && file.exists(meta$path)) {
        file.remove(meta$path)
      }
      
      # Удаляем из trained_models
      session_data$trained_models[[mid]] <- NULL
      
      # Удаляем строку из training_results
      if (!is.null(session_data$training_results)) {
        res <- session_data$training_results
        session_data$training_results <- res[res$model_id != mid, , drop = FALSE]
        if (nrow(session_data$training_results) == 0) {
          session_data$training_results <- NULL
        }
      }
      
      # Сохраняем данные
      user_id <- session_data$user_id
      if (!is.null(user_id)) save_user_data(user_id, session_data)
      
      showNotification(paste("Модель и результат удалены"), type = "message")
    })
    
    # ---- Индикатор прогресса обучения ----
    # Отдельный output: статусы моделей обновляются раз в секунду, и раньше
    # это перерисовывало всю таблицу результатов и все карточки моделей
    # (из-за этого интерфейс подвисал при запуске и во время обучения)
    output$training_status_ui <- renderUI({
      if (!training_state$running) return(NULL)

      statuses <- training_state$model_statuses
      ordered_models <- training_state$ordered_models
      if (is.null(ordered_models)) return(NULL)

      # Список моделей, которые ещё обучаются (не завершены и не с ошибкой)
      training_models <- ordered_models[sapply(ordered_models, function(mid) {
        st <- statuses[[mid]] %||% "pending"
        st %in% c("pending", "running")
      })]

      model_labels <- sapply(training_models, function(mid) {
        ifelse(is.na(model_names[mid]), mid, model_names[mid])
      })

      models_text <- if (length(model_labels) > 0) {
        paste(model_labels, collapse = ", ")
      } else {
        "Завершение..."
      }

      div(
        class = "card-modern",
        style = "margin-bottom: 16px; text-align: center;",
        div(
          icon("spinner", class = "fa-spin"),
          style = "font-size: 32px; color: #2196F3; margin-bottom: 10px;"
        ),
        h4("Обучение моделей..."),
        p("Идёт обучение в фоне: модели обучаются последовательно, одна за другой. Результаты появятся после завершения всех моделей.",
          style = "color: var(--text-secondary);"),
        div(
          style = "margin-top: 8px; font-weight: 500; color: #1976D2;",
          icon("cogs"),
          tags$span("Обучаются: "),
          tags$span(models_text)
        )
      )
    })

    # ---- Таблица результатов ----
    # Собственный output: перерисовывается только при изменении результатов,
    # поэтому сортировка и страница таблицы не сбрасываются
    output$results_table <- DT::renderDT({
      res <- session_data$training_results
      if (is.null(res) || nrow(res) == 0) return(NULL)

      # Таблица результатов (без params и служебных колонок)
      display_res <- res
      display_res$model_id <- NULL
      display_res$Params <- NULL
      display_res$TargetVar <- NULL
      display_res$TrainRatio <- NULL

      # Переименовываем TrainTime в русское название для отображения
      display_res$`Время_обучения_сек` <- display_res$TrainTime
      display_res$TrainTime <- NULL

      delete_buttons <- lapply(seq_len(nrow(res)), function(i) {
        mid <- res$model_id[i]
        as.character(
          actionButton(
            inputId = ns(paste0("del_", mid)),
            label = NULL,
            icon = icon("trash"),
            class = "btn-danger btn-xs",
            onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'});",
                              ns("delete_model_btn"), mid)
          )
        )
      })
      display_res$Удалить <- unlist(delete_buttons)

      DT::datatable(display_res,
                    options = list(pageLength = 10, scrollX = TRUE, ordering = TRUE,
                                   columnDefs = list(list(orderable = FALSE, targets = ncol(display_res) - 1))),
                    rownames = FALSE, escape = FALSE) %>%
        DT::formatRound(columns = c("Accuracy", "Precision", "Recall", "F1", "ROC_AUC",
                                    "PR_AUC", "LogLoss", "Kappa", "Время_обучения_сек"),
                        digits = 2)
    })

    # ---- Карточки моделей (результаты по каждой модели) ----
    output$results_output <- renderUI({
      res <- session_data$training_results
      if (is.null(res) || nrow(res) == 0) {
        # Пока идёт обучение, пустое состояние не нужно — его заменяет
        # индикатор прогресса (training_status_ui)
        if (isTRUE(training_state$running)) return(NULL)

        return(
          div(
            class = "card-modern",
            div(
              class = "empty-state",
              div(class = "empty-state-icon", icon("robot")),
              h4("Модели ещё не обучены"),
              p(paste(
                "Выберите модели и настройте параметры на шаге",
                "«Выбор моделей и настройка параметров»,",
                "затем запустите обучение — результаты появятся здесь."
              ))
            )
          )
        )
      }

      model_cards <- list()
      for (i in seq_len(nrow(res))) {
        mid <- res$model_id[i]
        model_label <- ifelse(is.na(model_names[mid]), res$Model[i], model_names[mid])
        meta <- session_data$trained_models[[mid]]

        # Информация о модели из таблицы
        metrics_list <- list(
          "Модель" = model_label,
          "Accuracy" = res$Accuracy[i],
          "Precision" = res$Precision[i],
          "Recall" = res$Recall[i],
          "F1" = res$F1[i],
          "ROC_AUC" = res$ROC_AUC[i],
          "PR_AUC" = res$PR_AUC[i],
          "LogLoss" = res$LogLoss[i],
          "Kappa" = res$Kappa[i],
          "Время обучения (сек)" = res$TrainTime[i]
        )

        # Параметры модели с информацией о задаче (берём из сохранённых данных)
        target_var <- res$TargetVar[i]
        train_ratio <- res$TrainRatio[i]
        params_text <- paste0(
          "Целевая переменная: ", target_var, "\n",
          "Доля обучающей выборки: ", train_ratio, "\n\n",
          res$Params[i]
        )

        # Матрица ошибок
        cm <- if (!is.null(meta)) meta$confusion else NULL

        # Интерпретация результатов обучения (по сохранённым метрикам модели)
        model_metrics <- if (!is.null(meta)) meta$metrics else NULL
        interpretation <- interpret_model_results(model_metrics, cm)

        model_cards[[mid]] <- div(
          class = "card-modern model-card",
          tags$details(
            class = "model-card-details",
            tags$summary(
              class = "model-card-summary",
              icon("chart-bar"),
              span(model_label)
            ),
            div(class = "model-card-body",
              div(class = "model-card-grid",
                div(class = "model-metrics-col",
                  h5("Метрики"),
                  tags$ul(
                    class = "model-metrics",
                    lapply(names(metrics_list), function(metric_name) {
                      tags$li(
                        class = "model-metric-row",
                        tags$span(class = "model-metric-name", metric_name),
                        tags$strong(class = "model-metric-value",
                                    metrics_list[[metric_name]])
                      )
                    })
                  )
                ),
                div(
                  class = "model-params-col",
                  h5("Параметры"),
                  tags$pre(params_text)
                )
              ),
              if (!is.null(cm)) div(
                class = "model-section",
                h5(icon("table"), "Матрица ошибок"),
                confusion_matrix_table(cm)
              ),
              div(
                class = "model-interpretation",
                h5(icon("lightbulb"), "Интерпретация результатов"),
                div(class = paste("interpretation-grade", interpretation$grade_class),
                    interpretation$grade_label),
                p(class = "interpretation-summary", interpretation$summary),
                if (length(interpretation$details) > 0) tagList(
                  div(class = "interpretation-subtitle", "Что показывают метрики"),
                  tags$ul(class = "interpretation-details",
                    lapply(interpretation$details, function(txt) tags$li(txt)))
                ),
                if (length(interpretation$recommendations) > 0) tagList(
                  div(class = "interpretation-subtitle", "Рекомендации"),
                  tags$ul(class = "interpretation-recommendations",
                    lapply(interpretation$recommendations, function(txt) tags$li(txt)))
                )
              )
            )
          )
        )
      }

      tagList(
        h4("Результаты обучения моделей"),
        DT::dataTableOutput(ns("results_table")),
        if (length(model_cards) > 0) model_cards
      )
    })

  })
}
