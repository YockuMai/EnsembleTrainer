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
            htmlOutput(ns("login_message"))
          )
        )
      )
    )
  )
}

authServer <- function(id, app_state) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    # ---- Вывод сообщения: только при выходе из-за бездействия ----
    output$login_message <- renderUI({
      msg <- login_info()
      if (is.null(msg) || msg == "") {
        return(NULL)
      }
      tags$span(class = "auth-message-error", msg)
    })
    
    # ---- Сброс полей ввода ----
    reset_fields <- function() {
      updateTextInput(session, "login_username", value = "")
      updateTextInput(session, "login_password", value = "")
    }
    
    # ---- Регистрация ----
    observeEvent(input$register_btn, {
      # Проверка заполненности полей
      if (is.null(input$login_username) || input$login_username == "" ||
          is.null(input$login_password) || input$login_password == "") {
        showNotification("Заполните логин и пароль", type = "warning")
        return()
      }
      
      res <- register_user(input$login_username, input$login_password)
      
      if (res$success) {
        auth <- authenticate_user(input$login_username, input$login_password)
        if (auth$success) {
          # Запрет повторной авторизации, если пользователь уже в системе
          if (auth$user_id %in% active_users()) {
            showNotification("Пользователь уже авторизован в системе", type = "warning")
            return()
          }
          app_state$user_id <- auth$user_id
          # Добавляем пользователя в глобальный список активных
          active_users(unique(c(active_users(), auth$user_id)))
          # Сбрасываем сообщение о бездействии и поля ввода
          login_info(NULL)
          reset_fields()
          change_page("modes")
        }
      } else {
        # Ошибка регистрации — показываем уведомление
        showNotification(res$message, type = "error")
      }
    })
    
    # ---- Вход ----
    observeEvent(input$login_btn, {
      # Проверка заполненности полей
      if (is.null(input$login_username) || input$login_username == "" ||
          is.null(input$login_password) || input$login_password == "") {
        showNotification("Заполните логин и пароль", type = "warning")
        return()
      }
      
      auth <- authenticate_user(input$login_username, input$login_password)
      
      if (auth$success) {
        # Запрет повторной авторизации, если пользователь уже в системе
        if (auth$user_id %in% active_users()) {
          showNotification("Пользователь уже авторизован в системе", type = "warning")
          return()
        }
        app_state$user_id <- auth$user_id
        # Добавляем пользователя в глобальный список активных
        active_users(unique(c(active_users(), auth$user_id)))
        # Сбрасываем сообщение о бездействии и поля ввода
        login_info(NULL)
        reset_fields()
        change_page("modes")
      } else {
        # Ошибка входа — показываем уведомление
        showNotification(auth$message, type = "error")
      }
    })
  })
}