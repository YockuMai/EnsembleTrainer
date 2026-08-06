# =============================================================================
# Модуль приложения с многостраничной навигацией (shiny.router)
# Страницы: авторизация, выбор режима, режим обучения, режим экспериментов
# =============================================================================

# ---- Страница авторизации ----
login_page <- function() {
  authUI("auth")
}

# ---- Общий layout с шапкой ----
app_page <- function(content) {
  div(class = "app-container",
    div(class = "app-header",
      # Иконка Ensemble Trainer — кликабельная ссылка на выбор режима
      actionLink("home_btn",
        div(class = "app-title",
          div(class = "logo-icon", icon("graduation-cap")),
          h2("Ensemble Trainer")
        )
      ),
      actionButton("logout_btn", "Выйти",
                   class = "btn-danger",
                   icon = icon("sign-out"))
    ),
    div(class = "app-content",
      content
    )
  )
}

# ---- Страница выбора режима ----
modes_page <- function() {
  app_page(
    tagList(
      div(class = "welcome-section",
        h1("Добро пожаловать!"),
        p("Выберите режим работы для начала")
      ),
      div(class = "mode-selector",
        div(class = "mode-card",
          div(class = "mode-icon", icon("graduation-cap")),
          h3("Режим обучения"),
          p("Изучите основы машинного обучения и ансамблевых методов"),
          actionLink("mode_learning", "Начать обучение", class = "mode-btn")
        ),
        div(class = "mode-card",
          div(class = "mode-icon", icon("flask")),
          h3("Режим экспериментов"),
          p("Загрузите данные, настройте модели и проведите эксперименты"),
          actionLink("mode_research", "Начать эксперименты", class = "mode-btn")
        )
      )
    )
  )
}

# ---- Страница обучения ----
learning_page <- function() {
  app_page(learnUI())
}

# ---- Страница экспериментов ----
research_page <- function() {
  app_page(practice_ui())
}