# =============================================================================
# Модуль приложения с многостраничной навигацией (shiny.router)
# Страницы: авторизация, выбор режима, режим обучения, режим экспериментов,
# история экспериментов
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
      # Выпадающее меню вместо кнопки "Выйти"
      div(class = "dropdown",
        actionButton("user_menu_btn", "Меню",
                     class = "btn-primary",
                     icon = icon("user")),
        div(class = "dropdown-menu dropdown-menu-right",
          actionLink("menu_learning_btn", icon("graduation-cap"), "Обучение",
                     class = "dropdown-item"),
          actionLink("menu_research_btn", icon("flask"), "Эксперименты",
                     class = "dropdown-item"),
          actionLink("history_btn", icon("history"), "История экспериментов",
                     class = "dropdown-item"),
          actionLink("logout_btn", icon("sign-out"), "Выйти",
                     class = "dropdown-item")
        )
      )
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
        ),
        div(class = "mode-card",
          div(class = "mode-icon", icon("history")),
          h3("История экспериментов"),
          p("Просмотр и управление сохранёнными экспериментами"),
          actionLink("mode_history", "Открыть историю", class = "mode-btn")
        )
      )
    )
  )
}

# ---- Страница обучения ----
learning_page <- function() {
  app_page(learnUI("learn"))
}

# ---- Страница экспериментов ----
research_page <- function() {
  app_page(practice_ui())
}

# ---- Страница истории экспериментов (заготовка) ----
history_page <- function() {
  app_page(experimentHistoryUI("history"))
}