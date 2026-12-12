# modules/learnModules/mainLearnModule.R
# Режим обучения:
#   слева  — список уроков (данные из R/lessons_data.R),
#   справа — содержание выбранного урока,
#   внизу  — отдельный блок теста, который меняется по мере прохождения
#            (старт → вопросы → результаты), не растягивая основную страницу.

# Порог сдачи теста (доля верных ответов)
QUIZ_PASS_RATE <- 0.6

learnUI <- function(id = "learn") {
  ns <- NS(id)

  tagList(
    fluidRow(
      # ---- Слева: список уроков ----
      column(
        width = 3,
        div(class = "card-modern lesson-sidebar",
          div(class = "card-header-modern",
            h4(icon("book"), "Уроки"),
            p("Выберите урок из списка",
              style = "color: var(--text-muted); margin: 0;")
          ),
          uiOutput(ns("lesson_list"))
        )
      ),
      # ---- Остальная часть окна: содержание урока ----
      column(
        width = 9,
        div(class = "card-modern",
          div(class = "card-header-modern",
            h4(icon("file-alt"), "Содержание урока"),
            p("Теоретический материал по выбранной теме",
              style = "color: var(--text-muted); margin: 0;")
          ),
          uiOutput(ns("lesson_content"))
        )
      )
    ),
    fluidRow(
      # ---- В самом низу: тест (отдельная часть, меняется по ходу прохождения) ----
      column(
        width = 12,
        div(class = "card-modern quiz-card",
          div(class = "card-header-modern",
            h4(icon("clipboard-check"), "Тест"),
            p("Проверка знаний по текущему уроку",
              style = "color: var(--text-muted); margin: 0;")
          ),
          div(class = "quiz-panel",
            uiOutput(ns("quiz_panel"))
          )
        )
      )
    )
  )
}

# ===========================================================================
# Серверная часть
# ===========================================================================

learnServer <- function(id, session_data = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    lessons <- get_lessons()
    lesson_ids <- vapply(lessons, function(l) l$id, character(1))

    # ---- Состояние ----
    selected_id <- reactiveVal(lesson_ids[1])   # текущий урок

    # ---- Прогресс обучения (сохраняется между сессиями) ----
    # Хранится в session_data$lesson_progress, который пишется в БД
    # через save_user_data() и восстанавливается через load_user_data().
    # Формат: list(<id урока> = list(passed, best_score, total, attempts, updated_at))
    progress_data <- reactive({
      p <- if (is.null(session_data)) NULL else session_data$lesson_progress
      if (is.null(p) || length(p) == 0) list() else p
    })

    # id уроков, тест по которым сдан
    passed_ids <- reactive({
      p <- progress_data()
      if (length(p) == 0) return(character(0))
      names(Filter(function(rec) isTRUE(rec$passed), p))
    })

    # Запись результата прохождения теста в session_data (→ автосохранение в БД)
    record_result <- function(lesson_id, score, total) {
      p <- if (is.null(session_data)) list() else isolate(session_data$lesson_progress)
      if (is.null(p)) p <- list()

      prev <- p[[lesson_id]]
      prev_passed <- !is.null(prev) && isTRUE(prev$passed)
      prev_best <- if (is.null(prev)) 0L else as.integer(prev$best_score %||% 0L)
      prev_attempts <- if (is.null(prev)) 0L else as.integer(prev$attempts %||% 0L)

      rec <- list(
        passed = prev_passed || (score / total >= QUIZ_PASS_RATE),
        best_score = as.integer(max(score, prev_best)),
        total = as.integer(total),
        attempts = prev_attempts + 1L,
        updated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      )
      p[[lesson_id]] <- rec

      # session_data сохраняется автоматически (автосохранение + при выходе)
      if (!is.null(session_data)) session_data$lesson_progress <- p
      rec
    }

    current_lesson <- reactive({
      lessons[[match(selected_id(), lesson_ids)]]
    })

    # Состояние теста: отдельная часть, которая меняется по ходу прохождения
    quiz <- reactiveValues(
      active = FALSE,     # идёт прохождение
      idx = 1L,           # номер текущего вопроса
      answers = list(),   # ответы: list("1" = 2L, "2" = 1L, ...)
      finished = FALSE,   # тест завершён
      score = 0L,         # число верных ответов
      total = 0L,         # число вопросов
      passed = FALSE      # тест зачтён
    )

    is_correct <- function(answer, question) {
      !is.null(answer) && !is.na(answer) &&
        as.integer(answer) == as.integer(question$correct)
    }

    reset_quiz <- function() {
      quiz$active <- FALSE
      quiz$idx <- 1L
      quiz$answers <- list()
      quiz$finished <- FALSE
      quiz$score <- 0L
      quiz$total <- length(current_lesson()$quiz)
      quiz$passed <- FALSE
    }

    start_quiz <- function() {
      if (length(current_lesson()$quiz) == 0) return()
      reset_quiz()
      quiz$active <- TRUE
    }

    # ---- Список уроков (слева) ----
    output$lesson_list <- renderUI({
      sel <- selected_id()
      done <- passed_ids()

      items <- lapply(seq_along(lessons), function(i) {
        l <- lessons[[i]]
        div(class = paste("lesson-item", if (identical(l$id, sel)) "active" else ""),
          actionLink(
            inputId = ns(paste0("lesson_", l$id)),
            class = "lesson-link",
            label = tagList(
              span(class = "lesson-index", i),
              span(class = "lesson-title-text", l$title),
              if (l$id %in% done) {
                rec <- progress_data()[[l$id]]
                span(class = "lesson-done",
                  title = if (!is.null(rec)) {
                    sprintf("Лучший результат: %d из %d",
                            as.integer(rec$best_score %||% 0L),
                            as.integer(rec$total %||% length(l$quiz)))
                  } else "Тест пройден",
                  icon("check-circle"))
              }
            )
          )
        )
      })

      tagList(
        div(class = "lesson-list", tagList(items)),
        div(class = "lesson-progress-note",
          sprintf("Пройдено уроков: %d из %d",
                  length(intersect(done, lesson_ids)), length(lessons)))
      )
    })

    # Обработчики выбора урока (id статичны — создаём один раз)
    lapply(lesson_ids, function(lid) {
      observeEvent(input[[paste0("lesson_", lid)]], {
        if (!identical(selected_id(), lid)) {
          selected_id(lid)
          reset_quiz()
        }
      }, ignoreInit = TRUE)
    })

    # ---- Тест (внизу, отдельная изменяющаяся часть) ----
    output$quiz_panel <- renderUI({
      l <- current_lesson()
      questions <- l$quiz
      total <- length(questions)

      # Тест для урока ещё не добавлен
      if (total == 0) {
        return(div(class = "quiz-empty",
          div(class = "alert alert-info",
            icon("info-circle"), " ",
            "Тест для этого урока ещё не добавлен.")
        ))
      }

      # --- Экран 1: старт теста ---
      if (!quiz$active && !quiz$finished) {
        return(div(class = "quiz-screen",
          h4(class = "quiz-intro-title", "Тест по уроку «", l$title, "»"),
          p(class = "quiz-intro-text",
            sprintf("Вопросов: %d. В каждом вопросе выберите один вариант ответа.",
                    total)),
          actionButton(ns("quiz_start"), "Начать тест",
                       class = "btn-primary",
                       icon = icon("play"))
        ))
      }

      # --- Экран 3: результаты ---
      if (quiz$finished) {
        score <- quiz$score
        rec <- progress_data()[[l$id]]

        reviews <- lapply(seq_len(total), function(k) {
          q <- questions[[k]]
          answer <- quiz$answers[[as.character(k)]]
          ok <- is_correct(answer, q)
          div(class = paste("quiz-review-item", if (ok) "correct" else "wrong"),
            div(class = "quiz-review-head",
              icon(if (ok) "check-circle" else "times-circle"), " ",
              tags$b(sprintf("Вопрос %d.", k)), " ", q$question
            ),
            div(class = "quiz-review-answer",
              "Ваш ответ: ",
              if (is.null(answer)) "—" else q$options[[as.integer(answer)]],
              if (!ok) tagList(br(), "Правильный ответ: ",
                               q$options[[as.integer(q$correct)]])
            ),
            if (!is.null(q$explanation)) {
              div(class = "quiz-review-note", q$explanation)
            }
          )
        })

        return(div(class = "quiz-screen quiz-results",
          div(class = "quiz-result-summary",
            div(class = "quiz-result-score", sprintf("%d / %d", score, total)),
            div(class = paste("quiz-result-caption",
                              if (quiz$passed) "passed" else "failed"),
              icon(if (quiz$passed) "check-circle" else "times-circle"), " ",
              if (quiz$passed) "Тест пройден" else "Тест не пройден"
            ),
            if (!is.null(rec)) {
              div(class = "quiz-result-meta",
                sprintf("Лучший результат: %d из %d · попыток: %d",
                        as.integer(rec$best_score %||% 0L),
                        as.integer(rec$total %||% total),
                        as.integer(rec$attempts %||% 1L))
              )
            }
          ),
          div(class = "quiz-review", tagList(reviews)),
          div(class = "quiz-footer",
            actionButton(ns("quiz_restart"), "Пройти заново",
                         icon = icon("refresh")),
            if (match(l$id, lesson_ids) < length(lesson_ids)) {
              actionButton(ns("quiz_next_lesson"), "Следующий урок",
                           class = "btn-primary",
                           icon = icon("arrow-right"))
            }
          )
        ))
      }

      # --- Экран 2: текущий вопрос ---
      i <- quiz$idx
      q <- questions[[i]]
      saved <- isolate(quiz$answers[[as.character(i)]])
      pct <- round(100 * i / total)

      div(class = "quiz-screen quiz-question-screen",
        div(class = "progress",
          div(class = "progress-bar", role = "progressbar",
              style = sprintf("width: %d%%;", pct),
              span(sprintf("%d%%", pct))
          )
        ),
        div(class = "quiz-step", sprintf("Вопрос %d из %d", i, total)),
        div(class = "quiz-question", q$question),
        radioButtons(
          inputId = ns(paste0("quiz_answer_", i)),
          label = NULL,
          choiceNames = lapply(seq_along(q$options), function(k) {
            tagList(span(class = "quiz-option-letter", LETTERS[k]), " ",
                    q$options[[k]])
          }),
          choiceValues = as.character(seq_along(q$options)),
          selected = if (is.null(saved)) character(0) else as.character(saved)
        ),
        div(class = "quiz-footer",
          if (i > 1) {
            actionButton(ns("quiz_prev"), "Назад", icon = icon("arrow-left"))
          },
          actionButton(ns("quiz_next"),
                       if (i < total) "Далее" else "Завершить",
                       class = "btn-primary",
                       icon = icon(if (i < total) "arrow-right" else "check"))
        )
      )
    })

    # ---- Содержание урока (справа) ----
    output$lesson_content <- renderUI({
      l <- current_lesson()

      if (is.null(l$content)) {
        return(div(class = "lesson-placeholder",
          icon("hourglass-half"),
          h4("Материал готовится"),
          p("Содержание этого урока будет добавлено позже.")
        ))
      }

      tagList(
        h3(class = "lesson-heading", l$title),
        div(class = "lesson-meta",
          span(icon("clock"), " ", l$duration),
          span(icon("question-circle"), " Вопросов в тесте: ", length(l$quiz))
        ),
        div(class = "lesson-body", l$content)
      )
    })

    # ---- Управление тестом ----
    observeEvent(input$quiz_start, start_quiz())
    observeEvent(input$quiz_restart, start_quiz())

    observeEvent(input$quiz_prev, {
      if (quiz$idx > 1) quiz$idx <- quiz$idx - 1L
    })

    observeEvent(input$quiz_next, {
      l <- current_lesson()
      questions <- l$quiz
      total <- length(questions)
      i <- quiz$idx

      answer <- input[[paste0("quiz_answer_", i)]]
      if (is.null(answer) || !nzchar(answer)) {
        showNotification("Выберите вариант ответа", type = "warning")
        return()
      }
      quiz$answers[[as.character(i)]] <- as.integer(answer)

      # Не последний вопрос — переходим к следующему
      if (i < total) {
        quiz$idx <- i + 1L
        return()
      }

      # Последний вопрос — подводим итог
      score <- sum(vapply(seq_len(total), function(k) {
        is_correct(quiz$answers[[as.character(k)]], questions[[k]])
      }, logical(1)))

      # Сохраняем результат прохождения в session_data — прогресс переживает сессию
      rec <- record_result(l$id, score, total)

      quiz$score <- as.integer(score)
      quiz$total <- total
      quiz$finished <- TRUE
      quiz$active <- FALSE
      # Урок остаётся пройденным, если тест был сдан ранее
      quiz$passed <- isTRUE(rec$passed)
    })

    # Переход к следующему уроку с экрана результатов
    observeEvent(input$quiz_next_lesson, {
      i <- match(selected_id(), lesson_ids)
      if (i < length(lesson_ids)) {
        selected_id(lesson_ids[i + 1L])
        reset_quiz()
      }
    })
  })
}

