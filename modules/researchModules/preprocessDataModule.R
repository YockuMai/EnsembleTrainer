source("R/preprocess_functions.R")

# Стабильные и безопасные id для графиков распределений:
# имена столбцов могут содержать пробелы и спецсимволы, поэтому
# используем индекс + make.names()
outlier_plot_ids <- function(num_cols) {
  paste0("outlier_plot_", seq_along(num_cols), "_", make.names(num_cols))
}

preprocessUI <- function(id) {
  ns <- NS(id)
  navlistPanel(
    widths = c(2, 10),  # Ширина левой панели и правой
    tabPanel("Данные",
             tabsetPanel(type = "pills",
                         tabPanel("Просмотр",
                                  div(class = "card-modern",
                                    h4(icon("eye"), "Предобработанные данные"),
                                    DT::dataTableOutput(ns("data_overview")),
                                    br(),
                                    htmlOutput(ns("data_info")),
                                    br(),
                                    htmlOutput(ns("data_summary"))
                                  )
                         ),
                         
                         tabPanel("Смена типа признаков",
                                  div(class = "card-modern",
                                    h4(icon("random"), "Смена типа признаков"),
                                    fluidRow(
                                      column(6,
                                             div(style = "display: flex; justify-content: flex-start; align-items: center;",
                                                 h5("Числовые признаки"),
                                                 actionButton(ns("make_categorical"), "Сделать категориальными",
                                                              class = "btn-secondary",
                                                              style = "margin-left: 10px;")
                                             ),
                                             checkboxGroupInput(ns("numeric_cols_selected"), label = NULL, choices = NULL)
                                      ),
                                      
                                      column(6,
                                             div(style = "display: flex; justify-content: flex-start; align-items: center;",
                                                 h5("Категориальные признаки"),
                                                 actionButton(ns("make_numeric"), "Сделать числовыми",
                                                              class = "btn-secondary",
                                                              style = "margin-left: 10px;")
                                             ),
                                             checkboxGroupInput(ns("factor_cols_selected"), label = NULL, choices = NULL)
                                      )
                                    ),
                                    
                                    uiOutput(ns("no_type_controls"))
                                  )
                         ),
                         
                         tabPanel("Переименование столбцов",
                                  div(class = "card-modern",
                                    h4(icon("font"), "Переименование столбцов"),
                                    uiOutput(ns("data_rename"))
                                  )
                         ),
                         
                         tabPanel("Удаление столбцов",
                                  div(class = "card-modern",
                                    h4(icon("trash"), "Удаление столбцов"),
                                    uiOutput(ns("data_remove"))
                                  )
                         )
             )
    ),
    
    tabPanel("Обработка пропусков",
             div(class = "card-modern",
               h4(icon("question-circle"), "Обработка пропущенных значений"),
               uiOutput(ns("missing_values"))
             )
    ),
    
    tabPanel("Обработка выбросов",
             div(class = "card-modern",
               h4(icon("exclamation-triangle"), "Обработка выбросов"),
               uiOutput(ns("outlier_stats")),
               hr(),
               # Ползунок и кнопки статичны: раньше они создавались внутри
               # renderUI, который зависел от input$iqr_mult, из-за чего
               # Shiny пересоздавал слайдер и сбрасывал значение на 1.5
               sliderInput(ns("iqr_mult"), "Множитель IQR",
                           min = 0.5, max = 3, value = 1.5, step = 0.1),
               radioButtons(ns("outlier_method"), "Метод обработки",
                            choices = c(
                              "Заменить граничными значениями" = "replace",
                              "Удалить строки" = "delete"
                            )),
               actionButton(ns("apply_outliers"), "Применить",
                            class = "btn-primary",
                            icon = icon("check")),
               hr(),
               uiOutput(ns("outlier_plots"))
             )
    )
  )
  
}

preprocessServer <- function(id, session_data) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns

    # ---- Множитель IQR с задержкой ----
    # Читаем значение ползунка через debounce, иначе статистика и все графики
    # пересчитывались бы на каждый пиксель движения и интерфейс подвисал
    iqr_mult <- debounce(reactive(input$iqr_mult %||% 1.5), 300)
    
    # ---- Реактивное значение для хранения текущего датафрейма (в памяти) ----
    current_data <- reactiveVal(NULL)

    # Последняя применённая связка «путь + версия данных».
    # Нужна, чтобы не перечитывать файл после собственного сохранения
    # предобработки (save_current_data сам инкрементирует data_version),
    # но при этом замечать перезапись файла по тому же пути (новый CSV).
    applied_state <- reactiveVal(list(path = NULL, version = NULL))

    # ---- Наблюдатель за изменением данных ----
    # Подписываемся и на версию: original_data.fst / preprocess.fst
    # перезаписываются по неизменным путям, поэтому смена содержимого
    # видна только через session_data$data_version
    observe({
      path <- get_current_data_path(session_data)
      version <- session_data$data_version
      state <- applied_state()

      if (identical(path, state$path) && identical(version, state$version)) return()
      applied_state(list(path = path, version = version))

      if (!is.null(path)) {
        tryCatch({
          df <- load_data_frame(path)
          current_data(df)
        }, error = function(e) {
          showNotification(paste("Ошибка загрузки данных:", e$message), type = "error")
          current_data(NULL)
        })
      } else {
        current_data(NULL)
      }
    }) %>% bindEvent(
      session_data$original_data_path,
      session_data$preprocess_path,
      session_data$data_version,
      ignoreNULL = FALSE
    )
    
    # ---- Сохранение результата предобработки на диск ----
    save_current_data <- function(df) {
      user_id <- session_data$user_id
      if (is.null(user_id)) {
        showNotification("Ошибка: пользователь не идентифицирован", type = "error")
        return(NULL)
      }
      fst_path <- save_data_frame(df, user_id, "preprocess")
      session_data$preprocess_path <- fst_path
      # Путь не меняется (файл перезаписывается), поэтому сообщаем зависимым
      # модулям об изменении данных через версию
      bump_data_version(session_data)
      # Данные уже в памяти — перечитывать файл в наблюдателе не нужно
      applied_state(list(path = fst_path,
                         version = isolate(session_data$data_version)))
      save_user_data(user_id, session_data)
      fst_path
    }
    
    # ---- Вспомогательная функция для всех преобразований ----
    apply_transform <- function(transform_func, ..., success_msg = "Операция выполнена") {
      data <- current_data()
      if (is.null(data)) {
        showNotification("Нет данных для обработки", type = "warning")
        return()
      }
      tryCatch({
        new_data <- transform_func(data, ...)
        if (is.null(new_data) || nrow(new_data) == 0) {
          showNotification("Результат обработки пуст", type = "warning")
          return()
        }
        save_current_data(new_data)
        current_data(new_data)
        showNotification(success_msg, type = "message")
        rm(new_data, data); gc()
      }, error = function(e) {
        showNotification(paste("Ошибка:", e$message), type = "error")
      })
    }
    
    # ---- По-столбцовые действия (пропуски, выбросы) ----
    # Кнопки создаются в renderUI по индексу столбца, поэтому наблюдатели
    # регистрируем по одному разу на индекс и переиспользуем при перерисовке
    # таблиц (иначе каждый renderUI добавлял бы дубли наблюдателей).
    registered_action_cols <- reactiveVal(0L)

    handle_missing_action <- function(col_idx, method) {
      data <- current_data()
      if (is.null(data) || col_idx > ncol(data)) {
        showNotification("Столбец больше не существует", type = "warning")
        return()
      }
      col <- colnames(data)[col_idx]
      if (method %in% c("mean", "median") && !is.numeric(data[[col]])) {
        showNotification("Среднее и медиана доступны только для числовых столбцов",
                         type = "warning")
        return()
      }
      msg <- switch(method,
        mean = paste0("Столбец «", col, "»: пропуски заполнены средним"),
        median = paste0("Столбец «", col, "»: пропуски заполнены медианой"),
        mode = paste0("Столбец «", col, "»: пропуски заполнены модой"),
        delete = paste0("Столбец «", col, "»: строки с пропусками удалены")
      )
      apply_transform(fill_missing_column, column = col, method = method,
                      success_msg = msg)
    }

    handle_outlier_action <- function(col_idx, method) {
      data <- current_data()
      if (is.null(data) || col_idx > ncol(data)) {
        showNotification("Столбец больше не существует", type = "warning")
        return()
      }
      col <- colnames(data)[col_idx]
      if (!is.numeric(data[[col]])) {
        showNotification("Выбросы обрабатываются только в числовых столбцах",
                         type = "warning")
        return()
      }
      msg <- if (identical(method, "delete")) {
        paste0("Столбец «", col, "»: строки с выбросами удалены")
      } else {
        paste0("Столбец «", col, "»: выбросы заменены граничными значениями")
      }
      apply_transform(clear_outliers_column, column = col, method = method,
                      iqr_multiplier = input$iqr_mult %||% 1.5,
                      success_msg = msg)
    }

    # actionButton при перерисовке таблицы сбрасывает значение в 0,
    # поэтому обрабатываем только реальные клики (значение > 0)
    observe_column_button <- function(button_id, handler) {
      observeEvent(input[[button_id]], {
        val <- input[[button_id]]
        if (is.null(val) || !is.numeric(val) || val <= 0) return()
        handler()
      }, ignoreInit = TRUE)
    }

    register_column_actions <- function(n_cols) {
      registered <- registered_action_cols()
      if (n_cols <= registered) return(invisible(NULL))
      for (i in seq.int(registered + 1L, n_cols)) {
        local({
          idx <- i
          for (method in c("mean", "median", "mode", "delete")) {
            local({
              m <- method
              observe_column_button(
                paste0("miss_fill_", m, "_", idx),
                function() handle_missing_action(idx, m)
              )
            })
          }
          for (method in c("replace", "delete")) {
            local({
              m <- method
              observe_column_button(
                paste0("out_fix_", m, "_", idx),
                function() handle_outlier_action(idx, m)
              )
            })
          }
        })
      }
      registered_action_cols(n_cols)
      invisible(NULL)
    }

    observe({
      data <- current_data()
      if (is.null(data)) return()
      register_column_actions(ncol(data))
    })

    # ---- Очистка предобработанных данных при удалении оригинальных ----
    observeEvent(session_data$original_data_path, {
      if (is.null(session_data$original_data_path)) {
        prep_path <- session_data$preprocess_path
        if (!is.null(prep_path) && file.exists(prep_path)) {
          file.remove(prep_path)
        }
        session_data$preprocess_path <- NULL
        bump_data_version(session_data)
        user_id <- session_data$user_id
        if (!is.null(user_id)) {
          save_user_data(user_id, session_data)
        }
        if (!is.null(session_data$user_id))
          showNotification("Предобработанные данные очищены", type = "message")
      }
    }, ignoreNULL = FALSE)
    
    # ---- ПРОСМОТР ДАННЫХ (таблица) ----
    output$data_overview <- DT::renderDataTable({
      data <- current_data()
      if (is.null(data)) {
        return(
          datatable(
            data.frame(Error = "Данные не загружены"),
            options = list(searching = FALSE, paging = FALSE, info = FALSE),
            rownames = FALSE
          )
        )
      }
      datatable(data, options = dt_options(), rownames = FALSE)
    })
    
    # ---- ИНФОРМАЦИЯ О ДАННЫХ ----
    output$data_info <- renderUI({
      data <- current_data()
      if (is.null(data)) return(NULL)

      stat_missing <- get_missing_statistic(data)
      stat_outliers <- get_outliers_statistic(data, iqr_multiplier = iqr_mult())
      col_types <- detect_columns(data)

      type_label <- function(col) {
        if (col %in% col_types$numeric) return("числовой")
        if (col %in% col_types$factor) return("категориальный")
        "другой"
      }

      rows <- lapply(colnames(data), function(col) {
        miss <- stat_missing$missing_by_column[[col]]
        out <- stat_outliers$outliers_by_column[[col]]
        miss_count <- if (is.null(miss)) 0 else miss$count
        miss_pct <- if (is.null(miss)) 0 else miss$percentage
        out_count <- if (is.null(out)) 0 else out$count

        tags$tr(
          tags$td(class = "col-name", col),
          tags$td(type_label(col)),
          tags$td(class = paste("num", if (miss_count == 0) "is-zero"), miss_count),
          tags$td(class = paste("num", if (miss_count == 0) "is-zero"), paste0(miss_pct, "%")),
          tags$td(class = paste("num", if (out_count == 0) "is-zero"), out_count)
        )
      })

      tagList(
        h5("Статистика по столбцам"),
        div(class = "metric-chip-row",
          span(class = "metric-chip", "Строк: ", tags$strong(nrow(data))),
          span(class = "metric-chip", "Столбцов: ", tags$strong(ncol(data))),
          span(class = paste("metric-chip", if (stat_missing$count > 0) "is-warn" else "is-good"),
               "Строк с пропусками: ", tags$strong(stat_missing$count)),
          span(class = paste("metric-chip", if (stat_outliers$total_outliers > 0) "is-warn" else "is-good"),
               "Выбросов: ", tags$strong(stat_outliers$total_outliers))
        ),
        div(class = "stat-table-wrap",
          tags$table(
            class = "stat-table",
            tags$thead(tags$tr(
              tags$th("Признак"),
              tags$th("Тип"),
              tags$th(class = "num", "Пропуски"),
              tags$th(class = "num", "Доля"),
              tags$th(class = "num", "Выбросы")
            )),
            tags$tbody(rows)
          )
        )
      )
    })
    
    # ---- ОПИСАТЕЛЬНЫЕ СТАТИСТИКИ ПО СТОЛБЦАМ ----
    # Возвращаем подробную статистику (мин/Q1/медиана/среднее/Q3/макс,
    # уникальные значения и мода), которая была в просмотре данных.
    output$data_summary <- renderUI({
      data <- current_data()
      if (is.null(data)) return(NULL)
      stats <- get_columns_statistic(data)
      tagList(
        h5("Описательные статистики"),
        column_stats_table_ui(stats, include = c("numeric", "categorical"))
      )
    })

    # ---- СМЕНА ТИПА ПРИЗНАКОВ ----
    observe({
      data <- current_data()
      if (is.null(data)) {
        updateCheckboxGroupInput(session, "numeric_cols_selected", choices = character(0))
        updateCheckboxGroupInput(session, "factor_cols_selected", choices = character(0))
        updateCheckboxGroupInput(session, "no_type_cols_selected", choices = character(0))
      } else {
        col_types <- detect_columns(data)
        updateCheckboxGroupInput(session, "numeric_cols_selected", choices = col_types$numeric)
        updateCheckboxGroupInput(session, "factor_cols_selected", choices = col_types$factor)
        updateCheckboxGroupInput(session, "no_type_cols_selected", choices = col_types$other)
      }
    })
    
    output$no_type_controls <- renderUI({
      data <- current_data()
      if (is.null(data)) return(NULL)
      col_types <- detect_columns(data)
      no_type_cols <- col_types$other
      if (length(no_type_cols) == 0) return(NULL)
      
      tagList(
        fluidRow(
          column(12,
                 div(style = "display: flex; align-items: center; flex-wrap: wrap; gap: 10px;",
                     h5("Признаки с неопределённым типом"),
                     div(
                       actionButton(ns("make_categorical_no_type"), "Сделать категориальными",
                                    class = "btn-secondary"),
                       actionButton(ns("make_numeric_no_type"), "Сделать числовыми",
                                    class = "btn-secondary"),
                       style = "display: flex; gap: 10px;"
                     )
                 ),
                 checkboxGroupInput(ns("no_type_cols_selected"), label = NULL, choices = no_type_cols)
          )
        )
      )
    })
    
    # Преобразования
    observeEvent(input$make_categorical, {
      req(current_data(), input$numeric_cols_selected)
      apply_transform(set_factor_columns, columns = input$numeric_cols_selected,
                      success_msg = "Числовые колонки преобразованы в факторы")
    })
    
    observeEvent(input$make_numeric, {
      req(current_data(), input$factor_cols_selected)
      apply_transform(set_numeric_columns, columns = input$factor_cols_selected,
                      success_msg = "Факторы преобразованы в числовые")
    })
    
    observeEvent(input$make_categorical_no_type, {
      req(current_data(), input$no_type_cols_selected)
      apply_transform(set_factor_columns, columns = input$no_type_cols_selected,
                      success_msg = "Колонки преобразованы в факторы")
    })
    
    observeEvent(input$make_numeric_no_type, {
      req(current_data(), input$no_type_cols_selected)
      apply_transform(set_numeric_columns, columns = input$no_type_cols_selected,
                      success_msg = "Колонки преобразованы в числовые")
    })
    
    # ---- ПЕРЕИМЕНОВАНИЕ СТОЛБЦОВ ----
    output$data_rename <- renderUI({
      data <- current_data()
      if (is.null(data)) return(div(class = "alert alert-info", "Данные отсутствуют"))
      cols <- colnames(data)
      tagList(
        actionButton(ns("save_names"), "Сохранить",
                     class = "btn-primary",
                     icon = icon("save")),
        br(), br(),
        div(class = "form-grid form-grid-wide",
          lapply(cols, function(col) {
            textInput(ns(paste0("rename_", col)),
                      label = col,
                      value = col)
          })
        )
      )
    })
    
    observeEvent(input$save_names, {
      data <- current_data()
      req(data)
      cols <- colnames(data)
      new_names <- sapply(cols, function(col) {
        input[[paste0("rename_", col)]]
      }, USE.NAMES = FALSE)
      rename_vector <- setNames(new_names, cols)
      apply_transform(set_columns_name, rename_vector = rename_vector,
                      success_msg = "Имена столбцов обновлены")
    })
    
    # ---- УДАЛЕНИЕ СТОЛБЦОВ ----
    output$data_remove <- renderUI({
      data <- current_data()
      if (is.null(data)) return(div(class = "alert alert-info", "Данные отсутствуют"))
      cols <- colnames(data)
      if (length(cols) == 0) return(div(class = "alert alert-info", "Нет столбцов для удаления"))
      tagList(
        actionButton(ns("remove_cols"), "Удалить выбранные",
                     class = "btn-danger",
                     icon = icon("trash")),
        br(), br(),
        div(class = "checkbox-grid",
          checkboxGroupInput(
            ns("cols_to_remove"),
            label = "Выберите столбцы для удаления",
            choices = cols
          )
        )
      )
    })
    
    observeEvent(input$remove_cols, {
      selected <- input$cols_to_remove
      if (is.null(selected) || length(selected) == 0) {
        showNotification("Столбцы для удаления не выбраны", type = "warning")
        return()
      }
      apply_transform(remove_columns, columns_to_remove = selected,
                      success_msg = "Столбцы удалены")
    })
    
    # ---- ОБРАБОТКА ВЫБРОСОВ ----
    # Графики распределений регистрируем один раз на набор данных.
    # Внутри renderUI их создавать нельзя: при каждом изменении UI они
    # регистрируются заново, из-за чего интерфейс подвисает.
    observeEvent(current_data(), {
      data <- current_data()
      if (is.null(data)) return()
      num_cols <- detect_columns(data)$numeric
      ids <- outlier_plot_ids(num_cols)
      for (i in seq_along(num_cols)) {
        local({
          col_name <- num_cols[i]
          out_id <- ids[i]
          output[[out_id]] <- renderPlot({
            req(current_data())
            x <- current_data()[[col_name]]
            mult <- iqr_mult()
            plot_data <- boxplot(x, plot = FALSE, range = mult)
            q1 <- quantile(x, 0.25, na.rm = TRUE)
            q3 <- quantile(x, 0.75, na.rm = TRUE)
            spread <- q3 - q1
            lower <- q1 - mult * spread
            upper <- q3 + mult * spread
            par(mar = c(3, 2, 1, 1), col.axis = "#5A6B85", fg = "#CBD8E6")
            bxp(plot_data, horizontal = TRUE, main = "", col = "#E8F3FE",
                border = "#2196F3", las = 1, cex.axis = 0.85, frame = FALSE)
            abline(v = lower, lty = 2, col = "#DC2626")
            abline(v = upper, lty = 2, col = "#DC2626")
          })
        })
      }
    }, ignoreNULL = TRUE)

    # Статистика выбросов: зависит только от данных и множителя IQR,
    # ползунок и кнопки живут в статичной части UI и не пересоздаются
    output$outlier_stats <- renderUI({
      data <- current_data()
      req(data)
      num_cols <- detect_columns(data)$numeric
      if (length(num_cols) == 0) {
        return(div(class = "alert alert-info", "Числовые столбцы отсутствуют"))
      }

      stats <- get_outliers_statistic(data, iqr_multiplier = iqr_mult())

      stat_rows <- lapply(num_cols, function(col) {
        col_stat <- stats$outliers_by_column[[col]]
        cnt <- if (is.null(col_stat)) 0 else col_stat$count
        pct <- if (is.null(col_stat)) 0 else col_stat$percentage
        bounds <- if (is.null(col_stat)) {
          "—"
        } else {
          paste0(round(col_stat$lower, 2), " … ", round(col_stat$upper, 2))
        }

        # Индекс столбца в исходном датафрейме — по нему привязаны кнопки
        col_idx <- match(col, colnames(data))
        action_cell <- if (cnt == 0) {
          tags$td(class = "actions is-zero", "—")
        } else {
          tags$td(class = "actions",
            div(class = "action-btn-row",
              actionButton(ns(paste0("out_fix_replace_", col_idx)), "Заменить",
                           class = "btn-outline btn-xs",
                           title = "Заменить выбросы граничными значениями IQR"),
              actionButton(ns(paste0("out_fix_delete_", col_idx)), "Удалить строки",
                           class = "btn-outline btn-xs",
                           title = "Удалить строки с выбросами в этом столбце")
            )
          )
        }

        tags$tr(
          tags$td(class = "col-name", col),
          tags$td(class = paste("num", if (cnt == 0) "is-zero"), cnt),
          tags$td(class = paste("num", if (cnt == 0) "is-zero"), paste0(pct, "%")),
          tags$td(class = if (is.null(col_stat)) "is-zero" else "", bounds),
          action_cell
        )
      })

      tagList(
        div(class = "metric-chip-row",
          span(class = paste("metric-chip", if (stats$total_outliers > 0) "is-warn" else "is-good"),
               "Всего выбросов: ", tags$strong(stats$total_outliers)),
          span(class = "metric-chip", "Числовых признаков: ", tags$strong(length(num_cols)))
        ),
        helpText("Кнопки в таблице обрабатывают выбросы только в выбранном столбце."),
        div(class = "stat-table-wrap",
          tags$table(
            class = "stat-table",
            tags$thead(tags$tr(
              tags$th("Признак"),
              tags$th(class = "num", "Выбросов"),
              tags$th(class = "num", "Доля"),
              tags$th("Границы (IQR)"),
              tags$th("Действия")
            )),
            tags$tbody(stat_rows)
          )
        )
      )
    })

    # Контейнер с графиками (сами графики зарегистрированы выше)
    output$outlier_plots <- renderUI({
      data <- current_data()
      req(data)
      num_cols <- detect_columns(data)$numeric
      if (length(num_cols) == 0) return(NULL)
      ids <- outlier_plot_ids(num_cols)
      tagList(
        h5("Распределения по признакам"),
        div(class = "plot-grid",
          lapply(seq_along(num_cols), function(i) {
            div(class = "plot-card",
              span(class = "plot-title", num_cols[i]),
              plotOutput(ns(ids[i]), height = "200px")
            )
          })
        )
      )
    })

    observeEvent(input$apply_outliers, {
      req(current_data())
      method <- input$outlier_method %||% "replace"
      apply_transform(clear_outliers, method = method,
                      iqr_multiplier = input$iqr_mult %||% 1.5,
                      success_msg = "Обработка выбросов выполнена")
    })
    
    # ---- ОБРАБОТКА ПРОПУСКОВ ----
    output$missing_values <- renderUI({
      data <- current_data()
      req(data)
      all_cols <- colnames(data)
      stats <- get_missing_statistic(data)

      col_types <- detect_columns(data)
      stat_rows <- lapply(seq_along(all_cols), function(i) {
        col <- all_cols[i]
        col_stat <- stats$missing_by_column[[col]]
        cnt <- if (is.null(col_stat)) 0 else col_stat$count
        pct <- if (is.null(col_stat)) 0 else col_stat$percentage
        is_num <- col %in% col_types$numeric
        type_label <- if (is_num) {
          "числовой"
        } else if (col %in% col_types$factor) {
          "категориальный"
        } else {
          "другой"
        }

        action_cell <- if (cnt == 0) {
          tags$td(class = "actions is-zero", "—")
        } else {
          tags$td(class = "actions",
            div(class = "action-btn-row",
              if (is_num) tagList(
                actionButton(ns(paste0("miss_fill_mean_", i)), "Среднее",
                             class = "btn-outline btn-xs",
                             title = "Заполнить пропуски средним значением столбца"),
                actionButton(ns(paste0("miss_fill_median_", i)), "Медиана",
                             class = "btn-outline btn-xs",
                             title = "Заполнить пропуски медианой столбца")
              ) else
                actionButton(ns(paste0("miss_fill_mode_", i)), "Мода",
                             class = "btn-outline btn-xs",
                             title = "Заполнить пропуски самым частым значением"),
              actionButton(ns(paste0("miss_fill_delete_", i)), "Удалить строки",
                           class = "btn-outline btn-xs",
                           title = "Удалить строки, где в этом столбце пропуск")
            )
          )
        }

        tags$tr(
          tags$td(class = "col-name", col),
          tags$td(type_label),
          tags$td(class = paste("num", if (cnt == 0) "is-zero"), cnt),
          tags$td(class = paste("num", if (cnt == 0) "is-zero"), paste0(pct, "%")),
          action_cell
        )
      })

      tagList(
        div(class = "metric-chip-row",
          span(class = "metric-chip", "Строк: ", tags$strong(stats$rows)),
          span(class = paste("metric-chip", if (stats$count > 0) "is-warn" else "is-good"),
               "Строк с пропусками: ", tags$strong(stats$count)),
          span(class = "metric-chip", "Доля строк: ", tags$strong(paste0(stats$percentage, "%")))
        ),
        radioButtons(ns("missing_method"), "Метод обработки (для всех столбцов)",
                     choices = c(
                       "Удалить строки с пропусками" = "delete",
                       "Заполнить средним (числовые) / модой (категориальные)" = "mean",
                       "Заполнить медианой (числовые) / модой (категориальные)" = "median"
                     )),
        actionButton(ns("apply_missing"), "Применить",
                     class = "btn-primary",
                     icon = icon("check")),
        hr(),

        h5("Пропуски по признакам"),
        helpText("Кнопки в таблице обрабатывают пропуски только в выбранном столбце."),
        div(class = "stat-table-wrap",
          tags$table(
            class = "stat-table",
            tags$thead(tags$tr(
              tags$th("Признак"),
              tags$th("Тип"),
              tags$th(class = "num", "Пропусков"),
              tags$th(class = "num", "Доля"),
              tags$th("Действия")
            )),
            tags$tbody(stat_rows)
          )
        )
      )
    })
    
    observeEvent(input$apply_missing, {
      method <- input$missing_method
      apply_transform(clear_missing, method = method,
                      success_msg = "Обработка пропусков выполнена")
    })
    
  })
}
