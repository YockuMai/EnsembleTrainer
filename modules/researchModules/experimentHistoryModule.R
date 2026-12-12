# =============================================================================
# Модуль истории экспериментов (UI + server)
# Отображает сохранённые эксперименты с кнопками удаления и загрузки
# =============================================================================

experimentHistoryUI <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "card-modern",
      div(class = "card-header-modern",
        h4(icon("history"), "История экспериментов"),
        p("Сохранённые эксперименты: загрузка и удаление", style = "color: var(--text-muted); margin: 0;")
      ),
      uiOutput(ns("experiments_list"))
    )
  )
}

experimentHistoryServer <- function(id, session_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ---- Реактивное значение для обновления списка ----
    refresh_trigger <- reactiveVal(0)
    
    # ---- Список экспериментов ----
    output$experiments_list <- renderUI({
      refresh_trigger()
      experiments_refresh()  # реактивная зависимость от сохранения экспериментов
      user_id <- session_data$user_id
      if (is.null(user_id)) {
        return(div(class = "alert alert-info", "Пользователь не авторизован"))
      }
      
      exps <- list_experiments(user_id)
      if (nrow(exps) == 0) {
        return(div(class = "alert alert-info", "Сохранённых экспериментов пока нет"))
      }
      
      # Строим карточки экспериментов
      cards <- lapply(seq_len(nrow(exps)), function(i) {
        exp_id <- exps$id[i]
        exp_name <- exps$name[i]
        exp_date <- exps$created_at[i]
        exp_desc <- if ("description" %in% names(exps)) exps$description[i] else NULL

        div(
          class = "card-modern",
          style = "margin-bottom: 12px; display: flex; align-items: center; justify-content: space-between;",
          div(
            h5(icon("flask"), exp_name, style = "margin: 0;"),
            p(paste("Сохранён:", exp_date),
              style = "color: var(--text-muted); margin: 4px 0 0; font-size: 14px;"),
            if (!is.null(exp_desc) && !is.na(exp_desc) && nzchar(exp_desc)) {
              p(exp_desc, style = "color: var(--text-muted); margin: 6px 0 0; font-size: 14px; white-space: pre-wrap;")
            }
          ),
          div(
            style = "display: flex; gap: 8px;",
            actionButton(
              inputId = ns(paste0("load_exp_", exp_id)),
              label = "Загрузить",
              icon = icon("download"),
              class = "btn-primary btn-sm",
              onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'});",
                                ns("load_exp_btn"), exp_id)
            ),
            actionButton(
              inputId = ns(paste0("del_exp_", exp_id)),
              label = "Удалить",
              icon = icon("trash"),
              class = "btn-danger btn-sm",
              onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'});",
                                ns("del_exp_btn"), exp_id)
            )
          )
        )
      })
      
      do.call(tagList, cards)
    })
    
    # ---- Загрузка эксперимента ----
    observeEvent(input$load_exp_btn, {
      exp_id <- input$load_exp_btn
      if (is.null(exp_id) || exp_id == "") return()
      
      user_id <- session_data$user_id
      req(user_id)
      
      # Загружаем данные эксперимента
      exp_data <- load_experiment(user_id, exp_id)
      if (is.null(exp_data)) {
        showNotification("Не удалось загрузить эксперимент", type = "error")
        return()
      }
      
      # Прогресс обучения не относится к эксперименту — сохраняем его,
      # чтобы загрузка эксперимента не сбрасывала пройденные уроки
      lesson_progress <- isolate(session_data$lesson_progress)

      # Перезаписываем текущие сессионные данные
      # Очищаем все существующие ключи
      existing_keys <- names(reactiveValuesToList(session_data))
      for (key in existing_keys) {
        session_data[[key]] <- NULL
      }
      
      # Загружаем данные эксперимента
      for (key in names(exp_data)) {
        session_data[[key]] <- exp_data[[key]]
      }
      session_data$user_id <- user_id

      # Возвращаем прогресс обучения (загрузка эксперимента его не меняет)
      session_data$lesson_progress <- lesson_progress
      
      # Сохраняем в БД
      save_user_data(user_id, session_data)
      
      showNotification("Эксперимент загружен", type = "message")
      
      # Переход на страницу с экспериментами
      change_page("research")
    })
    
    # ---- Удаление эксперимента ----
    observeEvent(input$del_exp_btn, {
      exp_id <- input$del_exp_btn
      if (is.null(exp_id) || exp_id == "") return()
      
      user_id <- session_data$user_id
      req(user_id)
      
      delete_experiment(user_id, exp_id)
      refresh_trigger(refresh_trigger() + 1)
      showNotification("Эксперимент удалён", type = "message")
    })
    
  })
}
