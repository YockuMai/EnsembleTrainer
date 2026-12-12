source("R/data_load_functions.R")

loadDataUI <- function(id) {
  ns <- NS(id)
  fluidRow(
    column(
      width = 3,
      div(class = "card-modern",
        h4(icon("cloud-upload"), "Загрузка файла"),
        radioButtons(ns("data_source"), "Источник данных",
                     choices = c("Свой CSV-файл" = "file",
                                 "Встроенный набор" = "builtin"),
                     selected = "file"),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'file'", ns("data_source")),
          fileInput(ns("file"), "Выберите CSV файл",
                    accept = c(".csv"),
                    buttonLabel = "Обзор...",
                    placeholder = "Файл не выбран"),
          selectInput(ns("sep"), "Разделитель:",
                      choices = c("Автоматически" = "auto",
                                  "Точка с запятой (;)" = ";",
                                  "Запятая (,)" = ",",
                                  "Табуляция (\t)" = "\t",
                                  "Пайп (|)" = "|"),
                      selected = "auto",
                      selectize = FALSE),
          textAreaInput(ns("data_description"), "Описание данных",
                        value = "", rows = 3, resize = "vertical",
                        placeholder = "Необязательно: кратко опишите набор данных")
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'builtin'", ns("data_source")),
          selectInput(ns("builtin_dataset"), "Набор данных",
                      choices = builtin_dataset_choices(),
                      selectize = FALSE),
          uiOutput(ns("builtin_info"))
        ),
        checkboxInput(ns("has_factor"), "Определить факторы автоматически", value = TRUE),
        br(),
        actionButton(ns("load"), "Загрузить данные",
                     class = "btn-primary",
                     icon = icon("upload"),
                     style = "width: 100%; margin-bottom: 10px;"),
        actionButton(ns("clear"), "Очистить данные",
                     class = "btn-outline",
                     icon = icon("trash"),
                     style = "width: 100%;")
      )
    ),
    column(
      width = 9,
      div(class = "card-modern",
        h4(icon("table"), "Просмотр данных"),
        DT::dataTableOutput(ns("dataTable"))
      )
    )
  )
}

loadDataServer <- function(id, session_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Функция для чтения данных с диска (для отображения)
    # Подписываемся и на версию данных: файл original_data.fst перезаписывается
    # по тому же пути, поэтому путь сам по себе не сигнализирует об изменении
    get_original_data <- reactive({
      path <- session_data$original_data_path
      if (is.null(path) || !file.exists(path)) return(NULL)
      load_data_frame(path)
    }) %>% bindEvent(
      session_data$original_data_path,
      session_data$data_version,
      ignoreNULL = FALSE
    )
    
    # Описание встроенного набора: показываем в поле, недоступном для правки
    output$builtin_info <- renderUI({
      meta <- builtin_datasets[[input$builtin_dataset]]
      if (is.null(meta)) return(NULL)
      tagList(
        tags$label(`for` = ns("builtin_description_text"), "Описание данных"),
        tags$textarea(
          id = ns("builtin_description_text"),
          class = "form-control",
          rows = 4,
          readonly = "readonly",
          style = "background-color: #f1f3f5; cursor: default; resize: none;",
          meta$description
        )
      )
    })

    # Описание своего набора можно менять и после загрузки — сохраняем по вводу
    observeEvent(input$data_description, {
      if (!identical(input$data_source, "file")) return()
      desc <- trimws(input$data_description %||% "")
      session_data$data_description <- if (nzchar(desc)) desc else NULL
    }, ignoreInit = TRUE)

    # Восстановленное из БД описание подставляем, если поле ещё пустое
    observe({
      desc <- session_data$data_description
      if (is.null(desc) || !nzchar(desc)) return()
      if (identical(input$data_source, "builtin")) return()
      if (nzchar(trimws(input$data_description %||% ""))) return()
      updateTextAreaInput(session, "data_description", value = desc)
    })

    observeEvent(input$load, {
      use_builtin <- identical(input$data_source, "builtin")
      user_id <- req(session_data$user_id)
      if (!use_builtin) req(input$file)

      tryCatch({
        if (use_builtin) {
          meta <- builtin_datasets[[input$builtin_dataset]]
          res <- load_builtin_dataset(input$builtin_dataset,
                                      stringsAsFactors = isTRUE(input$has_factor))
          data_name <- res$name
          # Описание встроенного набора задано заранее и не редактируется
          data_description <- meta$description
        } else {
          sep <- if (input$sep == "auto") NULL else input$sep
          res <- load_csv(filepath = input$file$datapath,
                          sep = sep,
                          stringsAsFactors = isTRUE(input$has_factor))
          data_name <- input$file$name
          data_description <- trimws(input$data_description %||% "")
        }
        df <- res$data
        
        # Сохраняем датафрейм на диск
        fst_path <- save_data_frame(df, user_id, "original_data")

        # Новый CSV перезаписывает original_data.fst (путь не меняется),
        # поэтому сообщаем об изменении версией данных
        had_preprocess <- !is.null(session_data$preprocess_path)

        # Предобработка относилась к предыдущему датасету — удаляем её файл
        if (had_preprocess && file.exists(session_data$preprocess_path)) {
          try(file.remove(session_data$preprocess_path), silent = TRUE)
        }
        session_data$preprocess_path <- NULL
        session_data$original_data_path <- fst_path
        session_data$original_data_name <- data_name
        desc_value <- data_description %||% ""
        session_data$data_description <- if (nzchar(desc_value)) desc_value else NULL

        # Модели обучены на предыдущем датасете и к новым данным неприменимы
        removed_models <- clear_trained_models(session_data)

        bump_data_version(session_data)
        save_user_data(user_id, session_data)
        
        # Освобождаем память
        rm(df)
        gc()
        
        sep_display <- switch(res$sep,
                              ";"="точка с запятой",
                              ","="запятая",
                              "\t"="табуляция",
                              "|"="вертикальная черта",
                              res$sep)
        msg <- if (use_builtin) {
          paste("Загружен встроенный набор:", data_name)
        } else if (input$sep == "auto") {
          paste("Данные загружены. Разделитель:", sep_display)
        } else {
          paste("Данные загружены с разделителем:", sep_display)
        }
        if (had_preprocess) {
          msg <- paste0(msg, " Предыдущая предобработка сброшена.")
        }
        if (removed_models > 0) {
          msg <- paste0(msg, " Обученные модели удалены.")
        }
        showNotification(msg, type = "message")
      }, error = function(e) {
        showNotification(paste("Ошибка:", e$message), type = "error")
      })
    })
    
    observeEvent(input$clear, {
      # Удаляем файл, если он существует
      objDel <- c("original_data_path", "original_data_name")
      for (obj in objDel) {
        path <- session_data[[obj]]
        if (!is.null(path) && file.exists(path)) file.remove(path)
        session_data[[obj]] <- NULL
      }
      # Данные удалены — предобработанный файл больше не актуален
      if (!is.null(session_data$preprocess_path) &&
          file.exists(session_data$preprocess_path)) {
        try(file.remove(session_data$preprocess_path), silent = TRUE)
      }
      session_data$preprocess_path <- NULL
      # Данные удалены — описание к ним больше не относится
      session_data$data_description <- NULL
      # Модели обучены на удалённом датасете — очищаем
      removed_models <- clear_trained_models(session_data)
      bump_data_version(session_data)
      if (!is.null(session_data$user_id)) {
        save_user_data(session_data$user_id, session_data)
      }
      showNotification(
        if (removed_models > 0) {
          "Исходные данные и обученные модели очищены"
        } else {
          "Исходные данные очищены"
        },
        type = "message"
      )
    })
    
    output$dataTable <- DT::renderDT({
      df <- get_original_data()
      req(df)
      datatable(df, options = dt_options(), rownames = FALSE)
    })
  })
}