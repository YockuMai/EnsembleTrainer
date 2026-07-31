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
          style = "margin-bottom: 20px;",
          actionButton(
            inputId = ns("train_btn"),
            label = "Обучить выбранные модели",
            icon = icon("play"),
            class = "btn-success btn-lg"
          ),
          actionButton(
            inputId = ns("clear_btn"),
            label = "Очистить результаты",
            icon = icon("trash"),
            class = "btn-warning"
          )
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
        paste0("base_models = ", paste(p$base_models, collapse = ", "),
               "; meta_model = ", p$meta_model)
      } else {
        p <- params_list$params[[model_id]]
        paste(names(p), unlist(p), sep = "=", collapse = "; ")
      }
    }
    
    # ---- Обработчик кнопки "Обучить" ----
    observeEvent(input$train_btn, {
      user_id <- session_data$user_id
      req(user_id)
      
      # Загружаем данные
      df <- NULL
      if (!is.null(session_data$preprocess_path) && file.exists(session_data$preprocess_path)) {
        df <- load_data_frame(session_data$preprocess_path)
      } else if (!is.null(session_data$original_data_path) && file.exists(session_data$original_data_path)) {
        df <- load_data_frame(session_data$original_data_path)
      }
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
      
      # ---- Параллельное обучение моделей ----
      showNotification(
        paste("Начато обучение", length(selected_models), "моделей..."),
        type = "message", duration = NULL
      )
      
      # Сохраняем данные во временные файлы для передачи воркерам
      train_path <- tempfile(fileext = ".rds")
      test_path <- tempfile(fileext = ".rds")
      saveRDS(train_data, train_path, compress = FALSE)
      saveRDS(test_data, test_path, compress = FALSE)
      
      # Освобождаем память от исходных данных (они уже сохранены на диск)
      rm(df, train_data, test_data)
      gc()
      
      # Определяем доступные ядра
      n_cores <- parallel::detectCores()
      # Оставляем 1 ядро для основного процесса Shiny
      n_workers <- min(n_cores - 1, length(selected_models))
      if (n_workers < 1) n_workers <- 1
      
      # Создаём кластер
      cl <- parallel::makeCluster(n_workers, type = "PSOCK")
      
      # Загружаем библиотеки и исходники в каждом воркере
      parallel::clusterEvalQ(cl, {
        library(caret)
        library(randomForest)
        library(xgboost)
        library(gbm)
        library(e1071)
        library(rpart)
        library(nnet)
        library(ranger)
        library(adabag)
        library(ada)
        library(kknn)
        library(MASS)
        library(pROC)
        
        source("R/utils.R")
        source("R/model_trainers.R")
        source("R/stacking_utils.R")
        source("R/db_functions.R")
      })
      
      # Экспортируем общие данные в воркеры
      parallel::clusterExport(cl, c("train_path", "test_path", "target", "params_list", "user_id"),
                              envir = environment())
      
      # Упорядочиваем модели: сначала все обычные, потом стекинг (если выбран)
      have_stack <- "stack" %in% selected_models
      other_models <- if (have_stack) setdiff(selected_models, "stack") else selected_models
      ordered_models <- c(other_models, if (have_stack) "stack")
      
      # Запускаем обучение с балансировкой нагрузки
      # clusterApplyLB сам распределяет задачи по свободным воркерам
      # Стекинг (последний в списке) начнётся только когда освободится хотя бы один воркер
      raw_results <- parallel::clusterApplyLB(cl, ordered_models, function(model_id) {
        # Функция определена прямо здесь, чтобы избежать проблем с сериализацией
        train_data <- readRDS(train_path)
        test_data <- readRDS(test_path)
        params <- params_list$params[[model_id]]
        
        if (is.null(params)) {
          return(list(model_id = model_id, success = FALSE, error = "Параметры не найдены"))
        }
        
        result <- tryCatch({
          if (model_id == "stack") {
            res <- train_stacking(params, train_data, test_data, target)
          } else {
            res <- train_single_model(model_id, params, train_data, test_data, target)
          }
          
          model_path <- save_model(res$model, user_id, model_id)
          
          list(
            model_id = model_id,
            model_path = model_path,
            metrics = res$metrics,
            params = params,
            class = res$class,
            label = res$label,
            success = TRUE
          )
        }, error = function(e) {
          list(model_id = model_id, success = FALSE, error = e$message)
        })
        
        rm(train_data, test_data)
        gc()
        
        result
      })
      
      # Останавливаем кластер — все процессы сразу завершаются
      parallel::stopCluster(cl)
      
      # Удаляем временные файлы с данными
      unlink(train_path)
      unlink(test_path)
      
      # ---- Обработка результатов ----
      trained_models_meta <- list()
      results_all <- list()
      
      for (res in raw_results) {
        if (res$success) {
          trained_models_meta[[res$model_id]] <- list(
            path = res$model_path,
            metrics = res$metrics,
            params = res$params,
            class = res$class
          )
          
          results_all[[res$model_id]] <- data.frame(
            Model = res$label,
            Accuracy = res$metrics["Accuracy"],
            Precision = res$metrics["Precision"],
            Recall = res$metrics["Recall"],
            F1 = res$metrics["F1"],
            AUC = res$metrics["AUC"],
            stringsAsFactors = FALSE
          )
        } else {
          showNotification(
            paste("Ошибка в модели", res$model_id, ":", res$error),
            type = "error"
          )
        }
      }
      
      # ---- Формирование итоговой таблицы ----
      if (length(results_all) > 0) {
        final_results <- do.call(rbind, results_all)
        rownames(final_results) <- NULL
        final_results$Params <- sapply(
          names(results_all),
          format_params_string, params_list = params_list
        )
        
        session_data$trained_models <- trained_models_meta
        session_data$training_results <- final_results
        
        save_user_data(user_id, session_data)
        showNotification(
          paste("Обучение завершено! Обучилось", length(results_all),
                "из", length(selected_models), "моделей."),
          type = "message"
        )
      } else {
        showNotification("Не удалось обучить ни одну модель", type = "warning")
        session_data$trained_models <- list()
        session_data$training_results <- NULL
      }
      
      gc()
    })
    
    # ---- Очистка результатов ----
    observeEvent(input$clear_btn, {
      if (!is.null(session_data$trained_models)) {
        for (meta in session_data$trained_models) {
          if (file.exists(meta$path)) file.remove(meta$path)
        }
      }
      session_data$trained_models <- list()
      session_data$training_results <- NULL
      showNotification("Результаты и модели очищены", type = "message")
    })
    
    # ---- Отображение результатов ----
    output$results_output <- renderUI({
      res <- session_data$training_results
      if (is.null(res)) {
        return(div(class = "alert alert-info", "Результаты обучения появятся здесь после нажатия кнопки."))
      }
      tagList(
        h4("Результаты обучения моделей"),
        DT::renderDT({
          DT::datatable(res, options = list(pageLength = 10, scrollX = TRUE, ordering = TRUE),
                        rownames = FALSE)
        })
      )
    })
    
  })
}