learnUI <- function() {
  div(class = "card-modern",
    div(class = "card-header-modern",
      h4(icon("graduation-cap"), "Режим обучения"),
      p("Изучите основы машинного обучения и ансамблевых методов",
        style = "color: var(--text-muted); margin: 0;")
    ),
    div(class = "welcome-section",
      h1("Обучение"),
      p("Здесь будут представлены обучающие материалы по машинному обучению и ансамблевым методам")
    )
  )
}