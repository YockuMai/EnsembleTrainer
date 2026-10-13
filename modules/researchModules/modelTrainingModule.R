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
            class = "btn-success"
          ),
          uiOutput(ns("cancel_btn_ui"))
        ),
        div(
          style = "margin-top: 20px;",
          uiOutput(ns("results_output"))
        )
      )
    )
  )
}

# -----------------------------------------------------------------------------
# Функция фонового обучения (выполняется в воркере)
# -----------------------------------------------------------------------------
bg_train <- function(train_path, test_path, target, params_list, user_id,
                     ordered_models, n_workers, result_path, status_dir, data_filename) {
  # Загружаем общие утилиты (определяет load_worker_environment в воркере)
  source("R/shared_utils.R")
  
  # Загружаем данные
  train_data <- readRDS(train_path)
  test_data <- readRDS(test_path)
  
  # Создаём внутренний кластер для параллельного обучения
  inner_cl <- parallel::makeCluster(n_workers, type = "PSOCK")
  
  # Загружаем библиотеки во внутренних воркерах
  parallel::clusterEvalQ(inner_cl, {
    source("R/shared_utils.R")
    load_worker_environment()
  })
  
  # Экспортируем данные во внутренние воркеры
      parallel::clusterExport(inner_cl,
    c("train_path", "test_path", "target", "params_list", "user_id", "status_dir", "data_filename"),
    envir = environment())
  
  # Параллельное обучение через clusterApplyLB
  # Стекинг последним — начнётся когда освободится воркер
  raw_results <- parallel::clusterApplyLB(inner_cl, ordered_models, function(model_id) {
    train_data <- readRDS(train_path)
    test_data <- readRDS(test_path)
    params <- params_list$params[[model_id]]
    
    if (is.null(params)) {
      return(list(model_id = model_id, success = FALSE, error = "Параметры не найдены"))
    }
    
    tryCatch({
      start_time <- Sys.time()
      
      if (model_id == "stack") {
        res <- train_stacking(params, train_data, test_data, target)
      } else {
        res <- train_single_model(model_id, params, train_data, test_data, target)
      }
      
      train_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
      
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
      status_file <- file.path(status_dir, paste0("status_", model_id, ".rds"))
      saveRDS("done", status_file)
      
      # Записываем результат модели сразу после обучения
      result_file <- file.path(status_dir, paste0("result_", model_id, ".rds"))
      saveRDS(result_list, result_file)
      
      rm(train_data, test_data)
      gc()
      
      result_list
    }, error = function(e) {
      # Записываем статус ошибки
      status_file <- file.path(status_dir, paste0("status_", model_id, ".rds"))
      tryCatch(saveRDS("error", status_file), error = function(e2) NULL)
      
      rm(train_data, test_data)
      gc()
      list(model_id = model_id, success = FALSE, error = e$message)
    })
  })
  
  # Останавливаем внутренний кластер
  parallel::stopCluster(inner_cl)
  
  # Удаляем временные файлы данных
  unlink(train_path)
  unlink(test_path)
  
  # Сохраняем результаты в файл-сигнал
  saveRDS(raw_results, result_path)
  
  # Записываем статус завершения для каждой модели
  for (res in raw_results) {
    if (is.list(res) && !is.null(res$model_id)) {
      status_file <- file.path(status_dir, paste0("status_", res$model_id, ".rds"))
      status <- if (is.list(res) && !is.null(res$success) && res$success) "done" else "error"
      saveRDS(status, status_file)
    }
  }
  
  "done"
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
        if (length(session_data$trained_models) > 0) {
          for (meta in session_data$trained_models) {
            if (file.exists(meta$path)) file.remove(meta$path)
          }
          session_data$trained_models <- list()
          session_data$training_results <- NULL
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
      cluster = NULL,
      worker_pid = NULL,
      params_list = NULL,
      ordered_models = NULL,
      user_id = NULL,
      before_models = NULL,
      status_dir = NULL,
      model_statuses = list(),
      completed_models = list(),  # model_id -> время завершения (Sys.time)
      data_filename = NULL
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
      # Принудительно убиваем все Rscript-процессы (PSOCK воркеры)
      tryCatch({
        system("taskkill /F /IM Rscript.exe", intern = FALSE,
               show.output.on.console = FALSE)
      }, error = function(e) NULL, warning = function(w) NULL)
      
      # Останавливаем кластер (на всякий случай)
      if (!is.null(training_state$cluster)) {
        try(parallel::stopCluster(training_state$cluster), silent = TRUE)
        training_state$cluster <- NULL
      }
      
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
      training_state$worker_pid <- NULL
      training_state$before_models <- NULL
      training_state$status_dir <- NULL
      training_state$model_statuses <- list()
      training_state$completed_models <- list()
      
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
      
      if (file.exists(res_path)) {
        # Воркер завершил работу — читаем результат
        raw_results <- readRDS(res_path)
        unlink(res_path)
        
        # Останавливаем кластер
        if (!is.null(training_state$cluster)) {
          parallel::stopCluster(training_state$cluster)
          training_state$cluster <- NULL
        }
        
        # Сохраняем параметры до очистки
        params_list <- training_state$params_list
        ordered_models <- training_state$ordered_models
        user_id <- training_state$user_id
        data_filename <- training_state$data_filename
        
        # Сбрасываем состояние
        training_state$running <- FALSE
        training_state$result_path <- NULL
        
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
                data_filename = data_filename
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
      
      # ---- Запуск фонового обучения через parallel ----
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
      
      showNotification(
        paste("Запущено обучение", length(ordered_models), "моделей в фоне..."),
        type = "message", duration = NULL
      )
      
      # Создаём кластер с 1 воркером для фонового выполнения
      cl <- parallel::makeCluster(1, type = "PSOCK")
      training_state$cluster <- cl
      # Сохраняем PID воркера для принудительного завершения
      training_state$worker_pid <- cl[[1]]$process
      
      # Загружаем библиотеки и исходники в воркере
      parallel::clusterEvalQ(cl, {
        source("R/shared_utils.R")
        load_worker_environment()
      })
      
      # Экспортируем данные в воркер
      parallel::clusterExport(cl, c("train_path", "test_path", "target", "params_list", "user_id",
                                    "ordered_models", "result_path", "status_dir", "data_filename"),
                              envir = environment())
      
      # Определяем количество ядер для параллельного обучения ВНУТРИ воркера
      n_cores <- parallel::detectCores()
      n_workers <- min(n_cores - 1, length(ordered_models))
      if (n_workers < 1) n_workers <- 1
      
      # Экспортируем количество воркеров
      parallel::clusterExport(cl, "n_workers", envir = environment())
      
      # Отправляем задачу воркеру (неблокирующий вызов через sendCall)
      parallel:::sendCall(cl[[1]], bg_train, list(
        train_path, test_path, target, params_list, user_id,
        ordered_models, n_workers, result_path, status_dir, data_filename
      ))
    })
    
    # ---- Сохранение текущего эксперимента ----
    observeEvent(input$save_exp_btn, {
      user_id <- session_data$user_id
      req(user_id)
      
      # Формируем имя эксперимента
      exp_name <- paste0("Эксперимент ", format(Sys.time(), "%d.%m.%Y %H:%M"))
      
      # Сохраняем эксперимент
      res <- save_experiment(user_id, exp_name, session_data)
      if (res$success) {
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
    
    # ---- Отображение результатов ----
    output$results_output <- renderUI({
      res <- session_data$training_results
      
      # Анимация обучения (показывается перед таблицей, пока идёт обучение)
      spinner_block <- NULL
      if (training_state$running) {
        # Список моделей, которые ещё обучаются (не завершены и не с ошибкой)
        statuses <- training_state$model_statuses
        ordered_models <- training_state$ordered_models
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
        
        spinner_block <- div(
          class = "card-modern",
          style = "margin-bottom: 16px; text-align: center;",
          div(
            icon("spinner", class = "fa-spin"),
            style = "font-size: 32px; color: #2196F3; margin-bottom: 10px;"
          ),
          h4("Обучение моделей..."),
          p("Идёт обучение в фоне. Результаты появятся после завершения всех моделей.",
            style = "color: var(--text-secondary);"),
          div(
            style = "margin-top: 8px; font-weight: 500; color: #1976D2;",
            icon("cogs"),
            tags$span("Обучаются: "),
            tags$span(models_text)
          )
        )
      }
      
      # Если результатов нет и обучение не идёт — ничего не показываем
      if (is.null(res) && !training_state$running) {
        return(NULL)
      }
      
      # Отображение результатов по моделям
      model_cards <- list()
      if (!is.null(res) && nrow(res) > 0) {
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
          
          # Параметры модели с информацией о задаче (берём из сохранённых данные)
          target_var <- res$TargetVar[i]
          train_ratio <- res$TrainRatio[i]
          params_text <- paste0(
            "Целевая переменная: ", target_var, "\n",
            "Доля обучающей выборки: ", train_ratio, "\n\n",
            res$Params[i]
          )
          
          # Матрица ошибок
          cm <- if (!is.null(meta)) meta$confusion else NULL
          
          model_cards[[mid]] <- div(
            class = "card-modern",
            style = "margin-top: 20px;",
            tags$details(
              style = "padding: 0;",
              tags$summary(
                style = "font-weight: 500; cursor: pointer; padding: 10px; background: #f9f9f9; border-radius: 4px;",
                icon("chart-bar"),
                model_label
              ),
              div(
                style = "padding: 10px; margin-top: 10px;",
                div(
                  style = "display: flex; gap: 20px; flex-wrap: wrap;",
                  div(
                    style = "flex: 1; min-width: 300px;",
                    h5("Метрики"),
                    tags$ul(
                      style = "list-style: none; padding: 0;",
                      lapply(names(metrics_list), function(metric_name) {
                        tags$li(
                          style = "padding: 4px 0; border-bottom: 1px solid #eee;",
                          tags$strong(paste0(metric_name, ": ")),
                          tags$span(metrics_list[[metric_name]])
                        )
                      })
                    )
                  ),
                  div(
                    style = "flex: 2; min-width: 300px;",
                    h5("Параметры"),
                    tags$pre(
                      style = "background: #f5f5f5; padding: 10px; border-radius: 4px; overflow-x: auto;",
                      params_text
                    )
                  )
                ),
                if (!is.null(cm)) div(
                  style = "margin-top: 16px;",
                  h5(icon("table"), "Матрица ошибок"),
                  DT::renderDT({
                    DT::datatable(as.data.frame.matrix(cm),
                                  options = list(pageLength = 10, scrollX = TRUE, ordering = FALSE),
                                  rownames = TRUE)
                  })
                )
              )
            )
          )
        }
      }
      
      # Таблица результатов (без params и служебных колонок)
      display_res <- NULL
      if (!is.null(res)) {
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
      }
      
      tagList(
        spinner_block,
        if (!is.null(res)) h4("Результаты обучения моделей"),
        if (!is.null(res)) DT::renderDT({
          DT::datatable(display_res,
                        options = list(pageLength = 10, scrollX = TRUE, ordering = TRUE,
                                       columnDefs = list(list(orderable = FALSE, targets = ncol(display_res) - 1))),
                        rownames = FALSE, escape = FALSE) %>%
            formatRound(columns = c("Accuracy", "Precision", "Recall", "F1", "ROC_AUC", "PR_AUC", "LogLoss", "Kappa", "Время_обучения_сек"), digits = 2)
        }),
        if (length(model_cards) > 0) model_cards
      )
    })
    
  })
}
