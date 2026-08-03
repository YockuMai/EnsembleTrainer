appUI <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "app-container",
      div(class = "app-header",
        div(class = "app-title",
          div(class = "logo-icon",
            icon("graduation-cap")
          ),
          h2("Ensemble Trainer")
        ),
        actionButton(ns("logout_btn"), "Выйти",
                     class = "btn-danger",
                     icon = icon("sign-out"))
      ),
      div(class = "app-content",
        uiOutput(ns("content_area"))
      )
    )
  )
}

appServer <- function(id, app_state) {
  moduleServer(id, function(input, output, session) {

    ns <- session$ns
    
    current_mode <- reactiveVal(NULL)
    
    # Обработчики для статических кнопок
    observeEvent(input$mode_learning, {
      current_mode("learning")
    })
    
    observeEvent(input$mode_research, {
      current_mode("research")
    })
    
    observeEvent(input$back_to_modes, {
      current_mode(NULL)
    })
    
    # Рендерим контент в зависимости от режима
    output$content_area <- renderUI({
      mode <- current_mode()
      if (is.null(mode)) {
        tagList(
          div(class = "welcome-section",
            h1("Добро пожаловать!"),
            p("Выберите режим работы для начала")
          ),
          div(class = "mode-selector",
            div(class = "mode-card",
              div(class = "mode-icon",
                icon("graduation-cap")
              ),
              h3("Режим обучения"),
              p("Изучите основы машинного обучения и ансамблевых методов"),
              actionButton(ns("mode_learning"), "Начать обучение",
                           class = "mode-btn")
            ),
            div(class = "mode-card",
              div(class = "mode-icon",
                icon("flask")
              ),
              h3("Режим исследования"),
              p("Загрузите данные, настройте модели и проведите эксперименты"),
              actionButton(ns("mode_research"), "Начать исследование",
                           class = "mode-btn")
            )
          )
        )
      } else if (mode == "learning") {
        tagList(
          div(class = "back-btn",
            actionButton(session$ns("back_to_modes"), "← Назад к выбору режима",
                         class = "btn-secondary")
          ),
          learnUI()
        )
      } else if (mode == "research") {
        tagList(
          div(class = "back-btn",
            actionButton(session$ns("back_to_modes"),
                         "← Назад к выбору режима",
                         class = "btn-secondary")
          ),
          practice_ui()
        )
      }
    })
    
    # Обработка выхода
    observeEvent(input$logout_btn, {
      if (!is.null(app_state$user_id)) {
        isolate({
          current_data <- reactiveValuesToList(app_state$session_data)
          save_user_data(app_state$user_id, current_data)
        })
      }
      app_state$user_id <- NULL
      isolate({
        keys <- names(reactiveValuesToList(app_state$session_data))
        for (key in keys) app_state$session_data[[key]] <- NULL
      })
      showNotification("Вы вышли из системы", type = "message")
    })
  })
}