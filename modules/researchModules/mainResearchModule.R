practice_ui <- function() {
  tagList(
    div(class = "page-header",
      div(
        h1(class = "page-title", "Эксперименты"),
        p(class = "page-subtitle",
          "Полный цикл: данные → предобработка → модели → обучение → прогноз")
      )
    ),
    tabsetPanel(
      tabPanel(tagList(icon("cloud-upload"), "Загрузка данных"),
        loadDataUI("load")
      ),
      tabPanel(tagList(icon("sliders"), "Предобработка"),
        preprocessUI("preprocess")
      ),
      tabPanel(tagList(icon("cogs"), "Выбор моделей и настройка параметров"),
        modelParamsUI("model_params")
      ),
      tabPanel(tagList(icon("play-circle"), "Обучение моделей"),
        modelTrainingUI("model_training")
      ),
      tabPanel(tagList(icon("line-chart"), "Прогнозирование"),
        predictionUI("prediction")
      )
    )
  )
}