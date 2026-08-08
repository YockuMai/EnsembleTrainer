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
                     ordered_models, n_workers, result_path, status_dir) {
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
    c("train_path", "test_path", "target", "params_list", "user_id", "status_dir"),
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
      completed_models = list()  # model_id -> время завершения (Sys.time)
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
                confusion = attr(res$metrics, "confusion")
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
            for (mid in names(trained_models_meta)) {
              existing_meta[[mid]] <- trained_models_meta[[mid]]
            }
            session_data$trained_models <- existing_meta
            
            # Перезаписываем существующие записи в таблице результатов
            if (is.null(session_data$training_results)) {
              session_data$training_results <- final_results
            } else {
              existing_res <- session_data$training_results
              for (mid in final_results$model_id) {
                existing_res <- existing_res[existing_res$model_id != mid, , drop = FALSE]
              }
              session_data$training_results <- rbind(existing_res, final_results)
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
                                    "ordered_models", "result_path", "status_dir"),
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
        ordered_models, n_workers, result_path, status_dir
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
      
      # Матрицы ошибок для каждой модели
      confusion_blocks <- list()
      if (!is.null(session_data$trained_models) && length(session_data$trained_models) > 0) {
        for (mid in names(session_data$trained_models)) {
          meta <- session_data$trained_models[[mid]]
          cm <- meta$confusion
          if (!is.null(cm)) {
            model_label <- ifelse(is.na(model_names[mid]), meta$label %||% mid, model_names[mid])
            confusion_blocks[[mid]] <- div(
              class = "card-modern",
              style = "margin-top: 16px;",
              h5(icon("table"), paste("Матрица ошибок —", model_label)),
              DT::renderDT({
                DT::datatable(as.data.frame.matrix(cm),
                              options = list(pageLength = 10, scrollX = TRUE, ordering = FALSE),
                              rownames = TRUE)
              })
            )
          }
        }
      }
      
      # Добавляем колонку с кнопкой удаления в таблицу результатов
      display_res <- res
      if (!is.null(res)) {
        # Удаляем колонку model_id из отображаемой таблицы
        display_res$model_id <- NULL
        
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
        if (length(confusion_blocks) > 0) confusion_blocks
      )
    })
    
  })
}
