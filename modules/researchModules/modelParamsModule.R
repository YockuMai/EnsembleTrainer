# modules/researchModules/modelParamsModule.R

# =============================================================================
# Модуль настройки параметров моделей (только UI + сохранение параметров)
# Константы stackable_models, model_names и группы моделей определены в R/shared_utils.R
# =============================================================================

params_model <- function() {
  list(
    rf   = list(ntree = 500, feature_fraction = 0.5, sample_fraction = 0.8,
                minsplit = 2, maxdepth = 30, threshold = 0.5),
    et   = list(ntree = 500, feature_fraction = 0.5, sample_fraction = 0.8,
                minsplit = 2, maxdepth = 30, threshold = 0.5),
    gbm  = list(n.trees = 500, interaction.depth = 3, shrinkage = 0.1, bag_fraction = 0.5, threshold = 0.5),
    xgb  = list(nrounds = 1000, max_depth = 6, eta = 0.1, subsample = 0.8,
                colsample_bytree = 0.8, min_child_weight = 1,
                gamma = 0, reg_alpha = 0, reg_lambda = 1, threshold = 0.5),
    ada  = list(mfinal = 100, maxdepth = 2, coeflearn = "Breiman", threshold = 0.5),
    stack = list(
      base_models = c("rf", "gbm", "rpart", "knn", "lda"),
      meta_model = "glm",
      n_folds = 5,
      base_params = list(),
      meta_params = list()
    ),
    glm  = list(maxit = 100, threshold = 0.5),
    knn  = list(k = 5, kernel = "optimal", distance = 2),
    rpart = list(cp = 0.01, maxdepth = 30, minsplit = 20, minbucket = 7, split = "gini"),
    nb   = list(fL = 0, usekernel = FALSE, adjust = 1, threshold = 0.5),
    lda  = list(tol = 1e-4, threshold = 0.5)
  )
}

# =============================================================================
# Функции рендеринга параметров для каждой модели
# Каждая принимает: ns, prefix (строка перед именем параметра), params, n_features
# =============================================================================

render_rf_params <- function(ns, prefix, params, n_features = 50,
                             show_threshold = FALSE, show_multiclass_note = FALSE) {
  id <- function(x) ns(paste0(prefix, x))
  tagList(
    numericInput(id("ntree"), "Количество деревьев",
                 value = params$ntree %||% 500, min = 10, max = 5000, step = 10),
    sliderInput(id("feature_fraction"), "Доля признаков для разбиения",
                min = 0.1, max = 1, value = params$feature_fraction %||% 0.5, step = 0.05),
    sliderInput(id("sample_fraction"), "Доля обучающей выборки для каждого дерева",
                min = 0.1, max = 1, value = params$sample_fraction %||% 0.8, step = 0.05),
    numericInput(id("minsplit"), "Минимальный размер узла для разделения",
                 value = params$minsplit %||% 2, min = 1, max = 1000, step = 1),
    numericInput(id("maxdepth"), "Максимальная глубина дерева",
                 value = params$maxdepth %||% 30, min = 1, max = 100, step = 1),
    if (show_threshold) {
      tagList(
        sliderInput(id("threshold"), "Порог положительного класса (2-й уровень)",
                    min = 0.01, max = 0.99,
                    value = params$threshold %||% 0.5, step = 0.01),
        helpText("Если вероятность второго уровня достигает порога, выбирается он; иначе — первый уровень.")
      )
    } else if (show_multiclass_note) {
      helpText("Для нескольких классов предсказывается класс с наибольшей вероятностью; единый порог здесь не применяется.")
    }
  )
}

render_et_params <- function(ns, prefix, params, n_features = 50,
                             show_threshold = FALSE, show_multiclass_note = FALSE) {
  id <- function(x) ns(paste0(prefix, x))
  render_rf_params(ns, prefix, params, n_features,
                   show_threshold = show_threshold,
                   show_multiclass_note = show_multiclass_note)
}

render_gbm_params <- function(ns, prefix, params, n_features = 50,
                              show_threshold = FALSE, show_multiclass_note = FALSE) {
  id <- function(x) ns(paste0(prefix, x))
  tagList(
    numericInput(id("n.trees"), "Количество деревьев",
                 value = params$n.trees %||% 100, min = 10, max = 10000, step = 10),
    numericInput(id("interaction.depth"), "Максимальная глубина дерева",
                 value = params$interaction.depth %||% 3, min = 1, max = 100, step = 1),
    numericInput(id("shrinkage"), "Скорость обучения",
                 value = params$shrinkage %||% 0.1, min = 0.001, max = 1, step = 0.001),
    sliderInput(id("bag_fraction"), "Доля объектов обучающей выборки",
                min = 0.1, max = 1, value = params$bag_fraction %||% 0.5, step = 0.05),
    if (show_threshold) {
      sliderInput(id("threshold"), "Порог положительного класса (2-й уровень)",
                  min = 0.01, max = 0.99,
                  value = params$threshold %||% 0.5, step = 0.01)
    } else if (show_multiclass_note) {
      helpText("Для нескольких классов предсказывается класс с наибольшей вероятностью; единый порог здесь не применяется.")
    }
  )
}

render_xgb_params <- function(ns, prefix, params, n_features = 50,
                              show_threshold = FALSE, show_multiclass_note = FALSE) {
  id <- function(x) ns(paste0(prefix, x))
  tagList(
    numericInput(id("nrounds"), "Количество итераций",
                 value = params$nrounds %||% 500, min = 1, max = 10000, step = 10),
    numericInput(id("max_depth"), "Максимальная глубина дерева",
                 value = params$max_depth %||% 6, min = 1, max = 150, step = 1),
    numericInput(id("eta"), "Скорость обучения",
                 value = params$eta %||% 0.3, min = 0.001, max = 1, step = 0.001),
    sliderInput(id("subsample"), "Доля объектов обучающей выборки",
                min = 0.1, max = 1, value = params$subsample %||% 1, step = 0.05),
    sliderInput(id("colsample_bytree"), "Доля признаков для каждого дерева",
                min = 0.1, max = 1, value = params$colsample_bytree %||% 0.8, step = 0.05),
    numericInput(id("min_child_weight"), "Минимальный суммарный вес объектов в листе",
                 value = params$min_child_weight %||% 1, min = 0, max = 100, step = 0.1),
    numericInput(id("gamma"), "Минимальное улучшение для разделения",
                 value = params$gamma %||% 0, min = 0, max = 100, step = 0.1),
    numericInput(id("reg_alpha"), "L1-регуляризация",
                 value = params$reg_alpha %||% 0, min = 0, max = 100, step = 0.1),
    numericInput(id("reg_lambda"), "L2-регуляризация",
                 value = params$reg_lambda %||% 1, min = 0, max = 100, step = 0.1),
    if (show_threshold) {
      sliderInput(id("threshold"), "Порог положительного класса (2-й уровень)",
                  min = 0.01, max = 0.99,
                  value = params$threshold %||% 0.5, step = 0.01)
    } else if (show_multiclass_note) {
      helpText("Для нескольких классов предсказывается класс с наибольшей вероятностью; единый порог здесь не применяется.")
    }
  )
}

render_ada_params <- function(ns, prefix, params, n_features = 50,
                              show_threshold = FALSE, show_multiclass_note = FALSE) {
  id <- function(x) ns(paste0(prefix, x))
  tagList(
    numericInput(id("mfinal"), "Количество итераций",
                 value = params$mfinal %||% 100, min = 10, max = 5000, step = 10),
    numericInput(id("maxdepth"), "Максимальная глубина дерева",
                 value = params$maxdepth %||% 2, min = 1, max = 50, step = 1),
    selectInput(id("coeflearn"), "Правило расчета вклада моделей",
                choices = c("Breiman" = "Breiman", "Freund" = "Freund", "Zhu" = "Zhu"),
                selected = params$coeflearn %||% "Breiman",
                selectize = FALSE),
    if (show_threshold) {
      sliderInput(id("threshold"), "Порог положительного класса (2-й уровень)",
                  min = 0.01, max = 0.99,
                  value = params$threshold %||% 0.5, step = 0.01)
    } else if (show_multiclass_note) {
      helpText("Для нескольких классов предсказывается класс с наибольшей вероятностью; единый порог здесь не применяется.")
    }
  )
}

render_glm_params <- function(ns, prefix, params, n_features = 50,
                              show_threshold = FALSE, show_multiclass_note = FALSE) {
  id <- function(x) ns(paste0(prefix, x))
  tagList(
    numericInput(id("maxit"), "Максимальное число итераций",
                 value = params$maxit %||% 100, min = 1, max = 500, step = 10),
    if (show_threshold) {
      tagList(
        sliderInput(id("threshold"), "Порог положительного класса (2-й уровень)",
                    min = 0.01, max = 0.99,
                    value = params$threshold %||% 0.5, step = 0.01),
        helpText("Если вероятность второго уровня достигает порога, выбирается он; иначе — первый уровень.")
      )
    } else if (show_multiclass_note) {
      helpText("Для нескольких классов предсказывается класс с наибольшей вероятностью; единый порог здесь не применяется.")
    }
  )
}

render_knn_params <- function(ns, prefix, params, n_features = 50) {
  id <- function(x) ns(paste0(prefix, x))
  tagList(
    numericInput(id("k"), "Количество ближайших соседей",
                 value = params$k %||% 5, min = 1, max = 50, step = 1),
    selectInput(id("kernel"), "Ядро голосования",
                choices = c(
                  "Оптимальное (автоматический выбор)" = "optimal",
                  "Равномерное" = "rectangular",
                  "Треугольное" = "triangular",
                  "Эпанечникова" = "epanechnikov",
                  "Би-весовое" = "biweight",
                  "Три-весовое" = "triweight",
                  "Косинусное" = "cos",
                  "Обратное расстояние" = "inv",
                  "Гауссово" = "gaussian"
                ),
                selected = params$kernel %||% "optimal",
                selectize = FALSE),
    selectInput(id("distance"), "Метрика расстояния",
                choices = c(
                  "Евклидово расстояние" = "2",
                  "Манхэттенское расстояние" = "1"
                ),
                selected = as.character(params$distance %||% 2),
                selectize = FALSE)
  )
}

render_rpart_params <- function(ns, prefix, params, n_features = 50) {
  id <- function(x) ns(paste0(prefix, x))
  tagList(
    numericInput(id("cp"), "Параметр сложности дерева",
                 value = params$cp %||% 0.01, min = 0.001, max = 1, step = 0.001),
    numericInput(id("maxdepth"), "Максимальная глубина дерева",
               value = params$maxdepth %||% 30, min = 1, max = 30, step = 1),
    numericInput(id("minsplit"), "Минимум объектов для разделения узла",
               value = params$minsplit %||% 20, min = 2, max = 1000, step = 1),
    numericInput(id("minbucket"), "Минимум объектов в листе",
               value = params$minbucket %||% 7, min = 1, max = 500, step = 1),
    selectInput(id("split"), "Критерий разделения",
                choices = c("Индекс Джини" = "gini",
                          "Энтропия" = "information"),
                selected = params$split %||% "gini",
                selectize = FALSE)
  )
}

render_nb_params <- function(ns, prefix, params, n_features = 50,
                             show_threshold = FALSE, show_multiclass_note = FALSE) {
  id <- function(x) ns(paste0(prefix, x))
  tagList(
    numericInput(id("fL"), "Сглаживание Лапласа",
                 value = params$fL %||% 0, min = 0, max = 100, step = 0.5),
    radioButtons(
      id("usekernel"),
      "Способ обработки числовых признаков",
      choices = c(
        "Нормальное распределение" = "FALSE",
        "Ядерная оценка плотности" = "TRUE"
      ),
      selected = as.character(isTRUE(params$usekernel %||% FALSE)),
      inline = TRUE
    ),
    helpText("Для категориальных признаков используется сглаживание Лапласа."),
    sliderInput(id("adjust"), "Сглаживание ядра",
                min = 0.1, max = 5, value = params$adjust %||% 1, step = 0.1),
    helpText("Сглаживание ядра применяется, если включена ядерная оценка плотности."),
    if (show_threshold) {
      tagList(
        sliderInput(id("threshold"), "Порог положительного класса (2-й уровень)",
                    min = 0.01, max = 0.99,
                    value = params$threshold %||% 0.5, step = 0.01),
        helpText("Если вероятность второго уровня достигает порога, выбирается он; иначе — первый уровень.")
      )
    } else if (show_multiclass_note) {
      helpText("Для нескольких классов предсказывается класс с наибольшей вероятностью; единый порог здесь не применяется.")
    }
  )
}

render_lda_params <- function(ns, prefix, params, n_features = 50,
                              show_threshold = FALSE,
                              show_multiclass_note = FALSE) {
  id <- function(x) ns(paste0(prefix, x))
  tagList(
    helpText("Априорные вероятности классов определяются автоматически по долям классов в обучающей выборке."),
    numericInput(id("tol"), "Порог линейной зависимости признаков",
                 value = params$tol %||% 1e-4,
                 min = 1e-12, max = 1, step = 1e-5),
    helpText("Признаки с меньшим вкладом, чем этот порог, считаются линейно зависимыми."),
    if (show_threshold) {
      tagList(
        sliderInput(id("threshold"), "Порог положительного класса (2-й уровень)",
                    min = 0.01, max = 0.99,
                    value = params$threshold %||% 0.5, step = 0.01),
        helpText("Если вероятность второго уровня достигает порога, выбирается он; иначе — первый уровень.")
      )
    } else if (show_multiclass_note) {
      helpText("Для нескольких классов предсказывается класс с наибольшей вероятностью; единый порог здесь не применяется.")
    }
  )
}

# Диспетчер
render_model_params <- function(ns, prefix, model_id, params, n_features = 50,
                                show_glm_threshold = FALSE,
                                show_multiclass_threshold_note = FALSE,
                                show_nb_threshold = FALSE,
                                show_multiclass_nb_note = FALSE,
                                show_lda_threshold = FALSE,
                                show_multiclass_lda_note = FALSE,
                                show_rf_et_threshold = FALSE,
                                show_multiclass_rf_et_note = FALSE,
                                show_boosting_threshold = FALSE,
                                show_multiclass_boosting_note = FALSE) {
  switch(model_id,
    "rf"    = render_rf_params(
      ns, prefix, params, n_features,
      show_threshold = show_rf_et_threshold,
      show_multiclass_note = show_multiclass_rf_et_note
    ),
    "et"    = render_et_params(
      ns, prefix, params, n_features,
      show_threshold = show_rf_et_threshold,
      show_multiclass_note = show_multiclass_rf_et_note
    ),
    "gbm"   = render_gbm_params(
      ns, prefix, params, n_features,
      show_threshold = show_boosting_threshold,
      show_multiclass_note = show_multiclass_boosting_note
    ),
    "xgb"   = render_xgb_params(
      ns, prefix, params, n_features,
      show_threshold = show_boosting_threshold,
      show_multiclass_note = show_multiclass_boosting_note
    ),
    "ada"   = render_ada_params(
      ns, prefix, params, n_features,
      show_threshold = show_boosting_threshold,
      show_multiclass_note = show_multiclass_boosting_note
    ),
    "glm"   = render_glm_params(
      ns, prefix, params, n_features,
      show_threshold = show_glm_threshold,
      show_multiclass_note = show_multiclass_threshold_note
    ),
    "knn"   = render_knn_params(ns, prefix, params, n_features),
    "rpart" = render_rpart_params(ns, prefix, params, n_features),
    "nb"    = render_nb_params(
      ns, prefix, params, n_features,
      show_threshold = show_nb_threshold,
      show_multiclass_note = show_multiclass_nb_note
    ),
    "lda"   = render_lda_params(
      ns, prefix, params, n_features,
      show_threshold = show_lda_threshold,
      show_multiclass_note = show_multiclass_lda_note
    ),
    stop(paste("Неизвестная модель:", model_id))
  )
}

# =============================================================================
# UI
# =============================================================================

modelParamsUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(width = 3,
        div(class = "card-modern",
          h4(icon("check-square"), "Выберите модели"),
          uiOutput(ns("models_checkbox_ui")),
          hr(),
          uiOutput(ns("target_var_ui")),
          br(),
          uiOutput(ns("train_ratio_ui"))
        )
      ),
      column(width = 9,
        uiOutput(ns("params_tabs"))
      )
    )
  )
}

# =============================================================================
# Серверная часть
# =============================================================================

modelParamsServer <- function(id, session_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    observe({
      if (is.null(session_data$model_params)) {
        session_data$model_params <- params_model()
        session_data$model_params$selected_models <- character(0)
        session_data$model_params$train_ratio <- 0.8
      }
    })
    
    get_current_data <- function() {
      path <- get_current_data_path(session_data)
      if (is.null(path)) return(NULL)
      load_data_frame(path)
    }
    
    data_reactive <- reactive({ get_current_data() }) %>% bindEvent(
      session_data$original_data_path, session_data$preprocess_path,
      session_data$data_version, ignoreNULL = FALSE
    )

    # ---- Синхронизация целевой переменной с актуальным набором данных ----
    # После удаления столбца или смены его типа сохранённая целевая переменная
    # может исчезнуть из списка факторных — тогда выбираем первую доступную
    observeEvent(data_reactive(), {
      params <- session_data$model_params
      if (is.null(params)) return()
      df <- data_reactive()
      cat_cols <- if (is.null(df)) character(0) else names(df)[vapply(df, is.factor, logical(1))]
      current <- params$target_var
      if (length(cat_cols) == 0) {
        if (!is.null(current)) session_data$model_params$target_var <- NULL
      } else if (is.null(current) || !(current %in% cat_cols)) {
        session_data$model_params$target_var <- cat_cols[1]
      }
    }, ignoreNULL = FALSE)
    
    output$models_checkbox_ui <- renderUI({
      req(session_data$model_params)
      selected <- session_data$model_params$selected_models %||% character(0)
      tagList(
        h5("Модели бэггинга"),
        checkboxGroupInput(ns("models_bagging"), NULL,
          choices = bagging_model_choices,
          selected = intersect(selected, bagging_model_choices),
          inline = TRUE),
        h5("Модели бустинга"),
        checkboxGroupInput(ns("models_boosting"), NULL,
          choices = boosting_model_choices,
          selected = intersect(selected, boosting_model_choices),
          inline = TRUE),
        h5("Стекинг"),
        checkboxGroupInput(ns("models_stacking"), NULL,
          choices = stacking_model_choices,
          selected = intersect(selected, stacking_model_choices),
          inline = TRUE),
        h5("Обычные модели"),
        checkboxGroupInput(ns("models_regular"), NULL,
          choices = regular_model_choices,
          selected = intersect(selected, regular_model_choices),
          inline = TRUE)
      )
    })
    
    output$train_ratio_ui <- renderUI({
      req(session_data$model_params)
      sliderInput(ns("train_ratio"), "Доля обучающей выборки",
                  min = 0.5, max = 0.9, value = session_data$model_params$train_ratio, step = 0.05)
    })
    
    output$target_var_ui <- renderUI({
      df <- data_reactive()
      if (is.null(df)) return(div(class = "alert alert-warning", "Данные не загружены."))
      cat_cols <- names(df)[sapply(df, is.factor)]
      if (length(cat_cols) == 0) return(div(class = "alert alert-warning", "Нет факторных столбцов."))
      selected_target <- session_data$model_params$target_var
      if (is.null(selected_target) || !(selected_target %in% cat_cols)) selected_target <- cat_cols[1]
      selectInput(ns("target_var"), "Целевая переменная", choices = cat_cols, selected = selected_target,
                  selectize = FALSE)
    })
    
    get_n_features <- function() {
      df <- data_reactive()
      if (!is.null(df)) ncol(df) - 1 else 50
    }

    get_selected_models <- function() {
      bagging <- input$models_bagging
      boosting <- input$models_boosting
      stacking <- input$models_stacking
      regular <- input$models_regular

      if (is.null(bagging) && is.null(boosting) &&
          is.null(stacking) && is.null(regular)) {
        return(session_data$model_params$selected_models %||% character(0))
      }

      c(bagging %||% character(0),
        boosting %||% character(0),
        stacking %||% character(0),
        regular %||% character(0))
    }

    get_target_class_count <- function() {
      df <- data_reactive()
      target <- session_data$model_params$target_var
      if (is.null(df) || is.null(target) || !(target %in% names(df))) {
        return(NA_integer_)
      }
      length(unique(stats::na.omit(df[[target]])))
    }

    output$params_tabs <- renderUI({
      selected <- get_selected_models()
      if (is.null(selected) || length(selected) == 0) {
        return(
          div(class = "card-modern",
            div(class = "empty-state",
              div(class = "empty-state-icon", icon("check-square")),
              h4("Выберите модели слева"),
              p("Отметьте одну или несколько моделей — здесь появятся их параметры.")
            )
          )
        )
      }
      
      tabs <- lapply(selected, function(mid) {
        if (mid == "stack") {
          tabPanel("Стекинг", value = "stack", br(), uiOutput(ns("params_stack")))
        } else {
          tabPanel(model_names[mid] %||% mid, value = mid, br(), uiOutput(ns(paste0("params_", mid))))
        }
      })
      do.call(tabsetPanel, c(id = ns("model_tabs"), tabs))
    })
    
    # ---- Параметры обычных моделей ----
    output$params_rf <- renderUI({
      class_count <- get_target_class_count()
      render_model_params(
        ns, "rf_", "rf", session_data$model_params$params$rf,
        get_n_features(),
        show_rf_et_threshold = identical(class_count, 2L),
        show_multiclass_rf_et_note = !is.na(class_count) && class_count > 2L
      )
    })
    output$params_et <- renderUI({
      class_count <- get_target_class_count()
      render_model_params(
        ns, "et_", "et", session_data$model_params$params$et,
        get_n_features(),
        show_rf_et_threshold = identical(class_count, 2L),
        show_multiclass_rf_et_note = !is.na(class_count) && class_count > 2L
      )
    })
    output$params_gbm <- renderUI({
      class_count <- get_target_class_count()
      render_model_params(
        ns, "gbm_", "gbm", session_data$model_params$params$gbm,
        get_n_features(),
        show_boosting_threshold = identical(class_count, 2L),
        show_multiclass_boosting_note = !is.na(class_count) && class_count > 2L
      )
    })
    output$params_xgb <- renderUI({
      class_count <- get_target_class_count()
      render_model_params(
        ns, "xgb_", "xgb", session_data$model_params$params$xgb,
        get_n_features(),
        show_boosting_threshold = identical(class_count, 2L),
        show_multiclass_boosting_note = !is.na(class_count) && class_count > 2L
      )
    })
    output$params_ada <- renderUI({
      class_count <- get_target_class_count()
      render_model_params(
        ns, "ada_", "ada", session_data$model_params$params$ada,
        get_n_features(),
        show_boosting_threshold = identical(class_count, 2L),
        show_multiclass_boosting_note = !is.na(class_count) && class_count > 2L
      )
    })
    output$params_glm   <- renderUI({
      class_count <- get_target_class_count()
      render_model_params(
        ns, "glm_", "glm", session_data$model_params$params$glm,
        get_n_features(),
        show_glm_threshold = identical(class_count, 2L),
        show_multiclass_threshold_note = !is.na(class_count) && class_count > 2L
      )
    })
    output$params_knn   <- renderUI({ render_model_params(ns, "knn_",   "knn",   session_data$model_params$params$knn,   get_n_features()) })
    output$params_rpart <- renderUI({ render_model_params(ns, "rpart_", "rpart", session_data$model_params$params$rpart, get_n_features()) })
    output$params_nb <- renderUI({
      class_count <- get_target_class_count()
      render_model_params(
        ns, "nb_", "nb", session_data$model_params$params$nb,
        get_n_features(),
        show_nb_threshold = !is.na(class_count) && class_count == 2L,
        show_multiclass_nb_note = !is.na(class_count) && class_count > 2L
      )
    })
    output$params_lda <- renderUI({
      class_count <- get_target_class_count()
      render_model_params(
        ns, "lda_", "lda", session_data$model_params$params$lda,
        get_n_features(),
        show_lda_threshold = !is.na(class_count) && class_count == 2L,
        show_multiclass_lda_note = !is.na(class_count) && class_count > 2L
      )
    })
    
    # ---- Параметры стекинга ----
    output$params_stack <- renderUI({
      p <- session_data$model_params$params$stack
      base_models <- p$base_models %||% character(0)
      
      base_tabs <- lapply(base_models, function(bm) {
        bm_params <- p$base_params[[bm]] %||% params_model()[[bm]] %||% list()
        class_count <- get_target_class_count()
        tabPanel(model_names[bm] %||% bm, value = bm, br(),
                 render_model_params(ns, paste0("stack_", bm, "_"), bm, bm_params,
                                     get_n_features(),
                                     show_rf_et_threshold = !is.na(class_count) &&
                                       class_count == 2L && bm %in% c("rf", "et"),
                                     show_multiclass_rf_et_note = !is.na(class_count) &&
                                       class_count > 2L && bm %in% c("rf", "et"),
                                     show_boosting_threshold = !is.na(class_count) &&
                                       class_count == 2L && bm %in% c("gbm", "xgb", "ada"),
                                     show_multiclass_boosting_note = !is.na(class_count) &&
                                       class_count > 2L && bm %in% c("gbm", "xgb", "ada")))
      })
      
      # Параметры метамодели (текущей выбранной)
      meta_model_id <- input$stack_meta_model %||% p$meta_model %||% "glm"
      meta_params <- if (identical(meta_model_id, p$meta_model)) {
        p$meta_params %||% params_model()[[meta_model_id]] %||% list()
      } else {
        params_model()[[meta_model_id]] %||% list()
      }
      
      tagList(
        h5("Настройка стекинга"),
        fluidRow(
          column(6, checkboxGroupInput(ns("stack_base_models"), "Выберите модели первого уровня",
                                       choices = stackable_models, selected = base_models)),
          column(6, radioButtons(ns("stack_meta_model"), "Выберите модель второго уровня",
                                 choices = stackable_models, selected = meta_model_id))
        ),
        numericInput(ns("stack_n_folds"), "Количество фолдов кросс-валидации",
                     value = p$n_folds %||% 5, min = 2, max = 10, step = 1),
        helpText("Каждая модель первого уровня обучается на разных частях данных и проверяется на оставшемся фолде."),
        hr(),
        h5("Параметры модели второго уровня"),
        {
          class_count <- get_target_class_count()
          render_model_params(
            ns, "stack_meta_", meta_model_id, meta_params,
            get_n_features(),
            show_glm_threshold = !is.na(class_count) && class_count == 2L &&
              identical(meta_model_id, "glm"),
            show_multiclass_threshold_note = !is.na(class_count) &&
              class_count > 2L && identical(meta_model_id, "glm"),
            show_nb_threshold = !is.na(class_count) && class_count == 2L &&
              identical(meta_model_id, "nb"),
            show_multiclass_nb_note = !is.na(class_count) &&
              class_count > 2L && identical(meta_model_id, "nb"),
            show_lda_threshold = !is.na(class_count) && class_count == 2L &&
              identical(meta_model_id, "lda"),
            show_multiclass_lda_note = !is.na(class_count) &&
              class_count > 2L && identical(meta_model_id, "lda"),
            show_rf_et_threshold = !is.na(class_count) && class_count == 2L &&
              meta_model_id %in% c("rf", "et"),
            show_multiclass_rf_et_note = !is.na(class_count) &&
              class_count > 2L && meta_model_id %in% c("rf", "et"),
            show_boosting_threshold = !is.na(class_count) && class_count == 2L &&
              meta_model_id %in% c("gbm", "xgb", "ada"),
            show_multiclass_boosting_note = !is.na(class_count) &&
              class_count > 2L && meta_model_id %in% c("gbm", "xgb", "ada")
          )
        },
        hr(),
        h5("Параметры моделей первого уровня"),
        if (length(base_models) > 0) {
          do.call(tabsetPanel, c(id = ns("stack_base_tabs"), base_tabs))
        } else {
          p("Выберите хотя бы одну базовую модель.")
        }
      )
    })
    
    # ---- Синхронизация ----
    observeEvent(
      list(
        input$models_bagging,
        input$models_boosting,
        input$models_stacking,
        input$models_regular
      ),
      {
      selected <- get_selected_models()
      session_data$model_params$selected_models <- selected
      for (m in selected) {
        if (!(m %in% names(session_data$model_params$params)))
          session_data$model_params$params[[m]] <- params_model()[[m]]
      }
      },
      ignoreInit = TRUE
    )
    
    observeEvent(input$target_var,  { session_data$model_params$target_var <- input$target_var })
    observeEvent(input$train_ratio, { session_data$model_params$train_ratio <- input$train_ratio })
    
    # Списки параметров для генерации observer-ов
    model_param_defs <- list(
      rf = c("ntree", "feature_fraction", "sample_fraction", "minsplit", "maxdepth", "threshold"),
      et = c("ntree", "feature_fraction", "sample_fraction", "minsplit", "maxdepth", "threshold"),
      gbm = c("n.trees", "interaction.depth", "shrinkage", "bag_fraction", "threshold"),
      xgb = c("nrounds", "max_depth", "eta", "subsample", "colsample_bytree",
              "min_child_weight", "gamma", "reg_alpha", "reg_lambda", "threshold"),
      ada = c("mfinal", "maxdepth", "coeflearn", "threshold"),
      glm = c("maxit", "threshold"),
      knn = c("k", "kernel", "distance"),
      rpart = c("cp", "maxdepth", "minsplit", "minbucket", "split"),
      nb = c("fL", "usekernel", "adjust", "threshold"),
      lda = c("tol", "threshold")
    )
    
    # Параметры обычных моделей (генерация observer-ов через циклы)
    for (.model_id in names(model_param_defs)) {
      for (.param_name in model_param_defs[[.model_id]]) {
        local({
          .mid <- .model_id
          .pname <- .param_name
          .input_id <- paste0(.mid, "_", .pname)
          observeEvent(input[[.input_id]], {
            val <- input[[.input_id]]
            if (!is.null(val)) {
              if (.pname == "replace" || .pname == "usekernel") {
                session_data$model_params$params[[.mid]][[.pname]] <- as.logical(val)
              } else if (.pname == "distance") {
                session_data$model_params$params[[.mid]][[.pname]] <- as.numeric(val)
              } else {
                session_data$model_params$params[[.mid]][[.pname]] <- val
              }
            }
          }, ignoreNULL = TRUE, ignoreInit = TRUE)
        })
      }
    }
    
    # Стекинг: выбор базовых моделей и метамодели
    observeEvent(input$stack_base_models, {
      old_base <- session_data$model_params$params$stack$base_models %||% character(0)
      new_base <- input$stack_base_models
      session_data$model_params$params$stack$base_models <- new_base
      for (bm in new_base) {
        if (is.null(session_data$model_params$params$stack$base_params[[bm]]))
          session_data$model_params$params$stack$base_params[[bm]] <- params_model()[[bm]] %||% list()
      }
      for (bm in setdiff(old_base, new_base))
        session_data$model_params$params$stack$base_params[[bm]] <- NULL
    })
    
    observeEvent(input$stack_meta_model, {
      session_data$model_params$params$stack$meta_model <- input$stack_meta_model
      session_data$model_params$params$stack$meta_params <- params_model()[[input$stack_meta_model]] %||% list()
    })

    observeEvent(input$stack_n_folds, {
      value <- input$stack_n_folds
      if (!is.null(value)) {
        session_data$model_params$params$stack$n_folds <- as.integer(value)
      }
    }, ignoreNULL = TRUE, ignoreInit = TRUE)
    
    # Параметры базовых моделей стекинга (префикс "stack_<model>_")
    stack_param_defs <- list(
      c("rf", "ntree"), c("rf", "feature_fraction"), c("rf", "sample_fraction"),
      c("rf", "minsplit"), c("rf", "maxdepth"), c("rf", "threshold"),
      c("et", "ntree"), c("et", "feature_fraction"), c("et", "sample_fraction"),
      c("et", "minsplit"), c("et", "maxdepth"), c("et", "threshold"),
      c("gbm", "n.trees"), c("gbm", "interaction.depth"), c("gbm", "shrinkage"),
      c("gbm", "bag_fraction"), c("gbm", "threshold"),
      c("xgb", "nrounds"), c("xgb", "max_depth"), c("xgb", "eta"), c("xgb", "subsample"),
      c("xgb", "colsample_bytree"), c("xgb", "min_child_weight"), c("xgb", "gamma"),
      c("xgb", "reg_alpha"), c("xgb", "reg_lambda"),
      c("xgb", "threshold"),
      c("ada", "mfinal"), c("ada", "maxdepth"), c("ada", "coeflearn"), c("ada", "threshold"),
      c("glm", "maxit"), c("glm", "threshold"),
      c("knn", "k"), c("knn", "kernel"), c("knn", "distance"),
      c("rpart", "cp"), c("rpart", "maxdepth"), c("rpart", "minsplit"),
      c("rpart", "minbucket"), c("rpart", "split"),
      c("nb", "fL"), c("nb", "usekernel"), c("nb", "adjust"),
      c("lda", "tol")
    )
    
    for (.def in stack_param_defs) {
      local({
        .bm <- .def[1]
        .pname <- .def[2]
        .input_id <- paste0("stack_", .bm, "_", .pname)
        observeEvent(input[[.input_id]], {
          val <- input[[.input_id]]
          if (!is.null(val)) {
            if (.pname == "replace" || .pname == "usekernel") {
              session_data$model_params$params$stack$base_params[[.bm]][[.pname]] <- as.logical(val)
            } else if (.pname == "distance") {
              session_data$model_params$params$stack$base_params[[.bm]][[.pname]] <- as.numeric(val)
            } else {
              session_data$model_params$params$stack$base_params[[.bm]][[.pname]] <- val
            }
          }
        }, ignoreNULL = TRUE, ignoreInit = TRUE)
      })
    }
    
    # Параметры метамодели стекинга (префикс "stack_meta_")
    meta_param_defs <- list(
      c("ntree"), c("feature_fraction"), c("sample_fraction"), c("minsplit"), c("maxdepth"),
      c("n.trees"), c("interaction.depth"), c("shrinkage"), c("bag_fraction"),
      c("nrounds"), c("max_depth"), c("eta"), c("subsample"), c("colsample_bytree"),
      c("min_child_weight"), c("gamma"), c("reg_alpha"), c("reg_lambda"),
      c("mfinal"), c("maxdepth"), c("coeflearn"),
      c("maxit"), c("threshold"), c("k"), c("kernel"), c("distance"),
      c("cp"), c("fL"),
      c("minsplit"), c("minbucket"), c("split"),
      c("usekernel"), c("adjust"),
      c("tol"), c("threshold")
    )
    
    for (.def in meta_param_defs) {
      local({
        .pname <- .def[1]
        .input_id <- paste0("stack_meta_", .pname)
        observeEvent(input[[.input_id]], {
          val <- input[[.input_id]]
          if (!is.null(val)) {
            if (.pname == "replace" || .pname == "usekernel") {
              session_data$model_params$params$stack$meta_params[[.pname]] <- as.logical(val)
            } else if (.pname == "distance") {
              session_data$model_params$params$stack$meta_params[[.pname]] <- as.numeric(val)
            } else {
              session_data$model_params$params$stack$meta_params[[.pname]] <- val
            }
          }
        }, ignoreNULL = TRUE, ignoreInit = TRUE)
      })
    }
    
  })
}