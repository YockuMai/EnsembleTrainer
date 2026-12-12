# modules/researchModules/predictionModule.R
# Использует predict_with_model() из R/model_trainers.R
# Выбор отдельной модели убран: прогноз считается сразу по всем обученным
# моделям текущей сессии, результат выводится карточками.

predictionUI <- function(id) {
  ns <- NS(id)
  fluidRow(
      column(
        width = 4,
        div(class = "card-modern",
          h4(icon("cubes"), "Модели"),
          uiOutput(ns("models_summary")),
          br(),
          actionButton(ns("predict_btn"), "Предсказать",
                       class = "btn-primary btn-lg",
                       icon = icon("search"),
                       style = "width: 100%;")
        )
      ),
      column(
        width = 8,
        div(class = "card-modern",
          h4(icon("keyboard"), "Введите значения признаков"),
          uiOutput(ns("inputs_panel"))
        ),
        uiOutput(ns("results_ui"))
      )
    )
}

predictionServer <- function(id, session_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ---- Результаты последнего прогноза ----
    results <- reactiveVal(NULL)

    # ---- Данные для полей ввода ----
    prediction_data <- reactive({
      load_current_data(session_data)
    }) %>% bindEvent(
      session_data$original_data_path,
      session_data$preprocess_path,
      session_data$data_version,
      ignoreNULL = FALSE
    )

    target_var <- reactive({
      params <- session_data$model_params
      if (is.null(params)) return(NULL)
      params$target_var
    })

    # ---- Схема признаков обученных моделей ----
    # Форма ввода строится по признакам, на которых обучались модели, а не по
    # текущим данным: смена целевой переменной в настройках, переименование или
    # удаление столбцов после обучения не должны менять набор полей прогноза
    model_schema <- reactive({
      combine_feature_schemas(session_data$trained_models)
    })

    # Целевая переменная, на которой обучались модели
    model_target <- reactive({
      trained_target_var(session_data$trained_models)
    })

    # Целевая переменная для прогноза: приоритет — обученная, если моделей нет
    # (или они обучены на разных целях) — текущая выбранная в настройках
    train_target <- reactive({
      model_target() %||% target_var()
    })

    # Новые данные или новый состав моделей — старый прогноз больше не актуален
    observeEvent(list(session_data$original_data_path,
                      session_data$preprocess_path,
                      session_data$data_version,
                      session_data$trained_models),
                 { results(NULL) },
                 ignoreNULL = FALSE)

    # ---- Динамические поля ввода ----
    output$inputs_panel <- renderUI({
      schema <- model_schema()
      df <- prediction_data()

      # ---- Основной путь: поля по признакам обученных моделей ----
      if (!is.null(schema)) {
        # Предупреждаем, если часть признаков отсутствует в текущих данных
        # (переименованы/удалены после обучения) — значения берутся из обучения
        missing_cols <- if (is.null(df)) names(schema) else setdiff(names(schema), names(df))
        hint <- if (length(missing_cols) > 0) {
          div(class = "alert alert-info",
              icon("circle-info"), " ",
              sprintf("Признаки взяты из обученных моделей. В текущих данных отсутствуют: %s. Значения по умолчанию подставлены из обучающей выборки.",
                      paste(missing_cols, collapse = ", ")))
        } else {
          div(class = "card-hint",
              icon("circle-info"), " Поля соответствуют признакам, на которых обучались модели.")
        }

        input_list <- lapply(names(schema), function(col) {
          item <- schema[[col]]
          val_id <- ns(paste0("input_", col))

          if (identical(item$type, "numeric")) {
            # По умолчанию — среднее по текущим данным, если столбец есть,
            # иначе среднее, сохранённое при обучении
            value <- item$default %||% 0
            if (!is.null(df) && col %in% names(df)) {
              avg <- suppressWarnings(mean(as.numeric(df[[col]]), na.rm = TRUE))
              if (is.finite(avg)) value <- round(avg, 2)
            }
            numericInput(inputId = val_id, label = col, value = value, step = "any")
          } else if (identical(item$type, "factor")) {
            choices <- item$levels %||% character(0)
            if (length(choices) == 0) choices <- ""
            selectInput(
              inputId = val_id,
              label = col,
              choices = choices,
              selected = choices[1],
              selectize = FALSE
            )
          } else {
            textInput(inputId = val_id, label = col, value = "")
          }
        })
        return(tagList(hint, div(class = "form-grid", input_list)))
      }

      # ---- Фолбэк для моделей, обученных до сохранения схемы ----
      target <- train_target()
      if (is.null(df) || is.null(target)) {
        return(div(class = "alert alert-info", "Данные не загружены или не выбрана целевая переменная"))
      }

      feature_cols <- setdiff(names(df), target)
      if (length(feature_cols) == 0) {
        return(div(class = "alert alert-info", "Нет признаков для ввода"))
      }

      input_list <- lapply(feature_cols, function(col) {
        if (is.factor(df[[col]]) || is.character(df[[col]])) {
          choices <- if (is.factor(df[[col]])) levels(df[[col]]) else sort(unique(df[[col]]))
          selectInput(
            inputId = ns(paste0("input_", col)),
            label = col,
            choices = choices,
            selected = choices[1],
            selectize = FALSE
          )
        } else {
          # Поля сразу заполнены средним значением признака — можно нажать
          # «Предсказать» без ручного ввода всех чисел
          avg <- suppressWarnings(mean(as.numeric(df[[col]]), na.rm = TRUE))
          if (!is.finite(avg)) avg <- 0
          numericInput(
            inputId = ns(paste0("input_", col)),
            label = col,
            value = round(avg, 2),
            step = "any"
          )
        }
      })
      # Поля ввода признаков — в сетке, чтобы длинная форма не вытягивалась
      # в одну колонку и не создавала «пустоту» справа
      div(class = "form-grid", input_list)
    })


    # ---- Список моделей, по которым считается прогноз ----
    output$models_summary <- renderUI({
      models <- session_data$trained_models
      if (is.null(models) || length(models) == 0) {
        return(div(class = "alert alert-info", "Нет обученных моделей"))
      }
      model_ids <- names(models)
      labels <- ifelse(is.na(model_names[model_ids]), model_ids, model_names[model_ids])
      tagList(
        p(class = "card-hint",
          sprintf("Прогноз будет рассчитан сразу по всем моделям (%d).", length(model_ids))),
        div(class = "model-chip-list",
          lapply(seq_along(model_ids), function(i) {
            span(class = "model-chip", icon("circle-check"), labels[i])
          })
        )
      )
    })

    # ---- Прогнозирование всеми моделями ----
    observeEvent(input$predict_btn, {
      schema <- model_schema()
      df <- prediction_data()
      target <- train_target()

      models <- session_data$trained_models
      if (is.null(models) || length(models) == 0) {
        showNotification("Нет обученных моделей", type = "warning")
        return()
      }

      if (is.null(schema) && (is.null(df) || is.null(target))) {
        showNotification("Нет данных для прогнозирования", type = "warning")
        return()
      }

      # Признаки берём из обучения. Фолбэк (модели обучены до сохранения
      # схемы) — признаки из текущих данных за вычетом обученной цели
      feature_cols <- if (!is.null(schema)) names(schema) else setdiff(names(df), target)
      if (length(feature_cols) == 0) {
        showNotification("Нет признаков для прогнозирования", type = "warning")
        return()
      }

      # Создаём строку с данными (общую для всех моделей)
      new_row <- list()
      for (col in feature_cols) {
        val <- input[[paste0("input_", col)]]
        if (is.null(val) || (is.character(val) && val == "")) {
          val <- NA
        }
        item <- if (!is.null(schema)) schema[[col]] else NULL
        if (!is.null(item)) {
          new_row[[col]] <- switch(item$type,
            "numeric" = safe_as_numeric(val),
            "factor" = safe_as_factor(as.character(val), item$levels %||% character(0)),
            as.character(val)
          )
        } else if (is.factor(df[[col]])) {
          new_row[[col]] <- safe_as_factor(val, levels(df[[col]]))
        } else if (is.numeric(df[[col]])) {
          new_row[[col]] <- safe_as_numeric(val)
        } else {
          new_row[[col]] <- as.character(val)
        }
      }
      new_row <- as.data.frame(new_row, stringsAsFactors = FALSE)

      # Уровни целевой переменной для корректных названий классов:
      # сначала сохранённые при обучении, затем — из текущих данных
      class_levels <- NULL
      for (mid in names(models)) {
        tl <- models[[mid]]$target_levels
        if (!is.null(tl) && length(tl) > 0) {
          class_levels <- tl
          break
        }
      }
      if (is.null(class_levels) && !is.null(df) && !is.null(target) &&
          target %in% names(df)) {
        class_levels <- levels(df[[target]])
        if (is.null(class_levels)) class_levels <- sort(unique(as.character(df[[target]])))
      }

      model_ids <- names(models)
      out <- vector("list", length(model_ids))

      withProgress(message = "Прогнозирование", value = 0, {
        for (i in seq_along(model_ids)) {
          mid <- model_ids[i]
          meta <- models[[mid]]
          label <- model_names[mid]
          if (is.null(label) || is.na(label)) label <- mid

          incProgress(1 / length(model_ids), detail = label)

          if (is.null(meta$path) || !file.exists(meta$path)) {
            out[[i]] <- list(model_id = mid, label = label, error = "Файл модели не найден")
            next
          }

          mod <- tryCatch(load_model(meta$path), error = function(e) NULL)
          if (is.null(mod)) {
            out[[i]] <- list(model_id = mid, label = label, error = "Не удалось загрузить модель")
            next
          }

          pred <- tryCatch(
            predict_with_model(mod, new_row, mid, meta$params,
                               meta$target_levels %||% class_levels),
            error = function(e) e$message
          )
          rm(mod); gc()

          if (is.character(pred) && length(pred) == 1) {
            out[[i]] <- list(model_id = mid, label = label, error = pred)
            next
          }

          probs <- NULL
          conf <- NA_real_
          prob_matrix <- pred$prob
          if (!is.null(prob_matrix) && (is.matrix(prob_matrix) || is.data.frame(prob_matrix))) {
            pv <- as.numeric(prob_matrix[1, ])
            names(pv) <- colnames(prob_matrix)
            pv <- sort(pv, decreasing = TRUE)
            probs <- pv
            conf <- max(pv, na.rm = TRUE)
          }

          out[[i]] <- list(
            model_id = mid,
            label = label,
            class = as.character(pred$class)[1],
            probs = probs,
            conf = conf,
            error = NULL
          )
        }
      })

      results(out)
    })

    # ---- Отрисовка карточки одной модели ----
    prediction_card <- function(item, is_best = FALSE) {
      if (!is.null(item$error)) {
        return(
          div(class = "prediction-card is-error",
            div(class = "prediction-card-head",
              span(class = "prediction-model", item$label)
            ),
            div(class = "prediction-error",
              icon("triangle-exclamation"), span(item$error))
          )
        )
      }

      probs <- item$probs
      prob_rows <- if (is.null(probs) || length(probs) == 0) {
        div(class = "prediction-hint", "Модель не вернула вероятности классов")
      } else {
        lapply(seq_along(probs), function(k) {
          pv <- probs[k]
          width <- max(0, min(1, pv)) * 100
          div(class = "prob-row",
            span(class = "prob-name", names(probs)[k]),
            div(class = "prob-bar",
              div(class = "prob-bar-fill", style = sprintf("width: %.1f%%;", width))
            ),
            span(class = "prob-value", sprintf("%.2f", pv))
          )
        })
      }

      conf_text <- if (is.na(item$conf)) "\u2014" else sprintf("%.0f%%", item$conf * 100)

      div(class = paste("prediction-card", if (is_best) "is-best" else ""),
        div(class = "prediction-card-head",
          span(class = "prediction-model", item$label),
          span(class = "prediction-conf", conf_text)
        ),
        if (is_best) {
          div(class = "prediction-badge", icon("star"), span("наибольшая уверенность"))
        },
        div(class = "prediction-class", item$class),
        div(class = "prob-list", prob_rows)
      )
    }

    output$results_ui <- renderUI({
      items <- results()
      if (is.null(items) || length(items) == 0) return(NULL)

      ok_flags <- vapply(items, function(x) is.null(x$error), logical(1))
      ok_count <- sum(ok_flags)
      confs <- vapply(items, function(x) {
        if (is.null(x$error) && !is.null(x$conf) && !is.na(x$conf)) x$conf else -Inf
      }, numeric(1))
      best_idx <- if (any(is.finite(confs))) which.max(confs) else NA_integer_

      div(class = "card-modern",
        h4(icon("square-poll-vertical"), "Результаты прогноза"),
        p(class = "card-hint",
          sprintf("Целевая переменная: %s \u00b7 успешно: %d из %d",
                  train_target() %||% "\u2014", ok_count, length(items))),
        if (ok_count == 0) {
          div(class = "alert alert-warning",
              "Ни одна модель не смогла выдать прогноз — проверьте данные и модели.")
        },
        div(class = "prediction-grid",
          lapply(seq_along(items), function(i) {
            prediction_card(items[[i]], is_best = identical(i, as.integer(best_idx)))
          })
        )
      )
    })

  })
}
