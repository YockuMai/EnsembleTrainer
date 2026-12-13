source("R/db_functions.R")
source("R/utils.R")
source("R/shared_utils.R")
source("R/model_trainers.R")
source("R/stacking_utils.R")
source("R/model_interpretation.R")
source("R/lessons_data.R")

source("modules/ui/theme.R")
source("modules/ui/shell.R")

source("modules/authModule.R")
source("modules/appModule.R")

source("modules/researchModules/mainResearchModule.R")
source("modules/researchModules/loadDataModule.R")
source("modules/researchModules/preprocessDataModule.R")
source("modules/researchModules/modelParamsModule.R")
source("modules/researchModules/modelTrainingModule.R")
source("modules/researchModules/modelPredictionModule.R")
source("modules/researchModules/experimentHistoryModule.R")

source("modules/learnModules/mainLearnModule.R")

# Глобальное хранилище активных пользователей (общее для всех сессий/вкладок)
active_users <- reactiveVal(character(0))

# Сообщение для страницы логина (только при выходе из-за бездействия)
login_info <- reactiveVal(NULL)

# Триггер обновления списка экспериментов (инкрементируется при сохранении)
experiments_refresh <- reactiveVal(0)

# Таймаут бездействия: 10 минут (в миллисекундах)
IDLE_TIMEOUT_MS <- 10 * 60 * 1000

# JS-скрипт для отслеживания бездействия пользователя
idle_js <- sprintf("
var idleTimer;
function resetIdleTimer() {
  clearTimeout(idleTimer);
  idleTimer = setTimeout(function() {
    Shiny.setInputValue('inactive', true, {priority: 'event'});
  }, %d);
}
$(document).on('click mousemove keydown scroll touchstart', resetIdleTimer);
resetIdleTimer();
", IDLE_TIMEOUT_MS)

create_ui <- function() {
  ui <- bslib::page_fluid(
    theme = app_theme(),
    tags$head(
      app_css(),
      # MathJax: локальная копия в www/vendor/mathjax, работает без интернета.
      # Конфигурация должна идти до загрузки самого движка.
      tags$script(HTML(mathjax_config_js())),
      tags$script(src = "vendor/mathjax/es5/tex-chtml.js?v=1", defer = NA),
      tags$script(HTML(mathjax_typeset_js())),
      tags$script(HTML(app_js())),
      tags$script(HTML(idle_js))
    ),
    router_ui(
      route("/", login_page()),
      route("modes", modes_page()),
      route("learning", learning_page()),
      route("research", research_page()),
      route("history", history_page())
    )
  )

  # Регистрируем www/css и каталоги зависимостей (bootstrap, font-awesome,
  # DataTables и т.д.), иначе браузер получит 404 на все стили и скрипты
  register_ui_assets(ui)

  ui
}

# ---- Общая процедура выхода из системы ----
logout_user <- function(app_state) {
  if (!is.null(app_state$user_id)) {
    isolate({
      current_data <- reactiveValuesToList(app_state$session_data)
      save_user_data(app_state$user_id, current_data)
    })
    # Удаляем пользователя из глобального списка активных
    active_users(setdiff(active_users(), app_state$user_id))
  }
  app_state$user_id <- NULL
  isolate(clear_session_data(app_state$session_data))
  change_page("/")
}

create_server <- function() {
  function(input, output, session) {
    init_db()
    
    app_state <- reactiveValues(
      user_id = NULL,
      session_data = reactiveValues()  # единый контейнер
    )
    
    # ---- Наблюдение за глобальным списком активных пользователей ----
    # Если пользователь вышел в другой вкладке — выходим и здесь
    observe({
      uid <- app_state$user_id
      if (!is.null(uid) && !(uid %in% active_users())) {
        logout_user(app_state)
        showNotification("Вы вышли из системы", type = "message")
      }
    })
    
    # --- Добавляем наблюдение за входом ---
    observe({
      if (!is.null(app_state$user_id)) {
        # Загружаем метаданные из SQLite
        saved_meta <- load_user_data(app_state$user_id)
        if (!is.null(saved_meta)) {
          for (nm in names(saved_meta)) {
            app_state$session_data[[nm]] <- saved_meta[[nm]]
          }
        }
        # Сохраняем user_id в session_data для использования в модулях
        app_state$session_data$user_id <- app_state$user_id
      } else {
        # При выходе очищаем session_data
        isolate(clear_session_data(app_state$session_data))
      }
    })
    
    # ---- Сервер маршрутизации ----
    router_server(root_page = "/")
    
    # ---- Защита маршрутов ----
    observe({
      page_path <- tryCatch(get_page(), error = function(e) NULL)
      
      if (is.null(app_state$user_id)) {
        # Не авторизован — доступна только страница логина
        if (!is.null(page_path) && page_path != "/") {
          change_page("/")
        }
      } else {
        # Авторизован — запрещаем возврат на страницу логина
        if (!is.null(page_path) && page_path == "/") {
          change_page("modes")
        }
      }
    })
    
    # ---- Автоматическое закрытие сессии при бездействии ----
    observeEvent(input$inactive, {
      if (!is.null(app_state$user_id)) {
        # Передаём сообщение на страницу логина
        login_info("Сессия закрыта из-за бездействия. Пожалуйста, войдите снова.")
        logout_user(app_state)
      }
    })
    
    # ---- Модули (один раз) ----
    authServer("auth", app_state)
    
    loadDataServer("load", app_state$session_data)
    preprocessServer("preprocess", app_state$session_data)
    modelParamsServer("model_params", app_state$session_data)
    modelTrainingServer("model_training", app_state$session_data)
    predictionServer("prediction", app_state$session_data)
    experimentHistoryServer("history", app_state$session_data)
    learnServer("learn", app_state$session_data)
    
    # ---- Обработчики навигации ----
    # Иконка "Ensemble Trainer" возвращает на страницу выбора режима
    observeEvent(input$home_btn, {
      change_page("modes")
    })
    
    # Кнопки выбора режима
    observeEvent(input$mode_learning, {
      change_page("learning")
    })
    
    observeEvent(input$mode_research, {
      change_page("research")
    })
    
    observeEvent(input$mode_history, {
      change_page("history")
    })
    
    # Переходы из выпадающего меню
    observeEvent(input$menu_learning_btn, {
      change_page("learning")
    })
    
    observeEvent(input$menu_research_btn, {
      change_page("research")
    })
    
    # Переход на страницу истории экспериментов
    observeEvent(input$history_btn, {
      change_page("history")
    })
    
    # Обработка выхода
    observeEvent(input$logout_btn, {
      logout_user(app_state)
      showNotification("Вы вышли из системы", type = "message")
    })
    
    # ---- Автосохранение ----
    debounced_data <- reactive({
      req(app_state$user_id)
      reactiveValuesToList(app_state$session_data)
    }) %>% debounce(2000)
    
    observeEvent(debounced_data(), {
      req(app_state$user_id)
      save_user_data(app_state$user_id, debounced_data())
    }, ignoreInit = TRUE, ignoreNULL = FALSE)
    
    # ---- Сохранение при закрытии ----
    session$onSessionEnded(function() {
      if (!is.null(isolate(app_state$user_id))) {
        isolate({
          final_data <- reactiveValuesToList(app_state$session_data)
          save_user_data(app_state$user_id, final_data)
          # Удаляем пользователя из глобального списка активных
          active_users(setdiff(active_users(), app_state$user_id))
        })
      }
    })
  }
}