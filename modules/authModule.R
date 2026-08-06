authUI <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "auth-container",
      div(class = "auth-card",
        div(class = "auth-logo",
          div(class = "logo-icon",
            icon("graduation-cap")
          ),
          h1("Ensemble Trainer"),
          p("Платформа для обучения ансамблей моделей машинного обучения")
        ),
        div(
          textInput(ns("login_username"), "Логин",
                    placeholder = "Введите ваш логин"),
          passwordInput(ns("login_password"), "Пароль",
                        placeholder = "Введите ваш пароль"),
          br(),
          actionButton(ns("login_btn"), "Войти",
                       class = "btn-primary btn-lg auth-btn",
                       icon = icon("sign-in")),
          actionButton(ns("register_btn"), "Зарегистрироваться",
                       class = "btn-secondary btn-lg auth-btn",
                       icon = icon("user-plus")),
          div(class = "auth-message",
            verbatimTextOutput(ns("login_message"))
          )
        )
      )
    )
  )
}

authServer <- function(id, app_state) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    # ---- Регистрация ----
    observeEvent(input$register_btn, {
      # Запрет повторной авторизации, если пользователь уже в системе
      if (auth$user_id %in% active_users()) {
        output$login_message <- renderPrint(cat("Пользователь уже авторизован в системе"))
        return()
      }
      res <- register_user(input$login_username, input$login_password)
      output$login_message <- renderPrint(cat(res$message))
      if (res$success) {
        auth <- authenticate_user(input$login_username, input$login_password)
        if (auth$success) {
          app_state$user_id <- auth$user_id
          # Добавляем пользователя в глобальный список активных
          active_users(unique(c(active_users(), auth$user_id)))
          change_page("modes")
        }
      }
    })
    
    # ---- Вход ----
    observeEvent(input$login_btn, {
      auth <- authenticate_user(input$login_username, input$login_password)
      output$login_message <- renderPrint(cat(auth$message))
      if (auth$success) {
        # Запрет повторной авторизации, если пользователь уже в системе
        if (auth$user_id %in% active_users()) {
          output$login_message <- renderPrint(cat("Пользователь уже авторизован в системе"))
          return()
        }
        app_state$user_id <- auth$user_id
        # Добавляем пользователя в глобальный список активных
        active_users(unique(c(active_users(), auth$user_id)))
        change_page("modes")
      }
    })
  })
}
