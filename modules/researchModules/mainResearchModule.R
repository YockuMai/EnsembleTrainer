practice_ui <- function() {
  tabsetPanel(
    tabPanel("Загрузка данных",
      div(class = "card-modern",
        div(class = "card-header-modern",
          h4(icon("upload"), "Загрузка данных"),
          p("Загрузите CSV-файл с данными для анализа", 
            style = "color: var(--text-muted); margin: 0;")
        ),
        loadDataUI("load")
      )
    ),
    tabPanel("Предобработка",
      div(class = "card-modern",
        div(class = "card-header-modern",
          h4(icon("sliders"), "Предобработка данных"),
          p("Очистка, преобразование и подготовка данных", 
            style = "color: var(--text-muted); margin: 0;")
        ),
        preprocessUI("preprocess")
      )
    ),
    tabPanel("Выбор моделей и настройка параметров",
      div(class = "card-modern",
        div(class = "card-header-modern",
          h4(icon("cogs"), "Параметры моделей"),
          p("Настройте гиперпараметры выбранных моделей", 
            style = "color: var(--text-muted); margin: 0;")
        ),
        modelParamsUI("model_params")
      )
    ),
    tabPanel("Обучение моделей",
      div(class = "card-modern",
        div(class = "card-header-modern",
          h4(icon("play-circle"), "Обучение моделей"),
          p("Запустите обучение выбранных моделей", 
            style = "color: var(--text-muted); margin: 0;")
        ),
        modelTrainingUI("model_training")
      )
    ),
    tabPanel("Прогнозирование",
      div(class = "card-modern",
        div(class = "card-header-modern",
          h4(icon("line-chart"), "Прогнозирование"),
          p("Сделайте предсказания с помощью обученных моделей", 
            style = "color: var(--text-muted); margin: 0;")
        ),
        predictionUI("prediction")
      )
    )
  )
}