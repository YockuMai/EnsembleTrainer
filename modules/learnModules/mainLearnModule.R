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
      # Сравнивать попытки можно только при одинаковом числе вопросов:
      # если размер выборки изменился, лучший результат начинается заново.
      same_total <- !is.null(prev) &&
        identical(as.integer(prev$total %||% NA_integer_), as.integer(total))
      prev_best <- if (same_total) as.integer(prev$best_score %||% 0L) else 0L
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
      questions = list(), # вопросы текущей попытки (случайная выборка)
      finished = FALSE,   # тест завершён
      score = 0L,         # число верных ответов
      total = 0L,         # число вопросов в попытке
      passed = FALSE      # тест зачтён
    )

    # Вопрос с несколькими верными вариантами задаётся вектором correct:
    #   correct = c(1, 3)  -> чекбоксы, верны варианты 1 и 3.
    # Скалярный correct = 2 -> обычные радиокнопки.
    is_multi <- function(question) length(question$correct) > 1

    is_correct <- function(answer, question) {
      answer <- as.integer(answer)
      answer <- answer[!is.na(answer)]
      if (length(answer) == 0) return(FALSE)
      # Ответ верен только при точном совпадении набора номеров.
      setequal(answer, as.integer(question$correct))
    }

    # Человекочитаемый список вариантов по номерам: "A) текст; C) текст"
    format_options <- function(question, idx) {
      idx <- as.integer(idx)
      idx <- idx[!is.na(idx) & idx >= 1 & idx <= length(question$options)]
      if (length(idx) == 0) return("—")
      paste(sprintf("%s) %s", LETTERS[idx], question$options[idx]),
            collapse = "; ")
    }

    # Сколько вопросов попадёт в одну попытку. Размер выборки задаётся
    # в файле урока полем questions_per_test; если поле не задано или
    # покрывает весь банк — в тест идут все вопросы урока.
    questions_per_test <- function(lesson) {
      bank_size <- length(lesson$quiz)
      n <- lesson$questions_per_test
      if (is.null(n) || length(n) != 1 || is.na(n) || n <= 0 || n >= bank_size) {
        return(bank_size)
      }
      as.integer(n)
    }

    # Случайная выборка вопросов из банка урока (без повторов).
    pick_questions <- function(lesson) {
      bank <- lesson$quiz
      n <- questions_per_test(lesson)
      if (n >= length(bank)) return(bank)
      bank[sample.int(length(bank), n)]
    }

    reset_quiz <- function() {
      quiz$active <- FALSE
      quiz$idx <- 1L
      quiz$answers <- list()
      quiz$questions <- list()
      quiz$finished <- FALSE
      quiz$score <- 0L
      quiz$total <- 0L
      quiz$passed <- FALSE
    }

    start_quiz <- function() {
      l <- current_lesson()
      if (length(l$quiz) == 0) return()
      reset_quiz()
      # Новая случайная выборка на каждую попытку
      quiz$questions <- pick_questions(l)
      quiz$total <- length(quiz$questions)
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
                  } else {
                    "Тест пройден"
                  },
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
      bank <- l$quiz
      bank_total <- length(bank)

      # Вопросы попытки — случайная выборка, зафиксированная при старте теста
      questions <- if (quiz$active || quiz$finished) quiz$questions else bank
      total <- length(questions)

      # Тест для урока ещё не добавлен
      if (bank_total == 0) {
        return(div(class = "quiz-empty",
          div(class = "alert alert-info",
            icon("info-circle"), " ",
            "Тест для этого урока ещё не добавлен.")
        ))
      }

      # --- Экран 1: старт теста ---
      if (!quiz$active && !quiz$finished) {
        per_test <- questions_per_test(l)
        count_text <- if (bank_total > per_test) {
          sprintf("Вопросов: %d — случайная выборка из %d.",
                  per_test, bank_total)
        } else {
          sprintf("Вопросов: %d.", per_test)
        }
        hint <- if (any(vapply(bank, is_multi, logical(1)))) {
          paste(count_text,
                "В части заданий верных вариантов несколько — отметьте все.")
        } else {
          paste(count_text, "В каждом вопросе выберите один вариант ответа.")
        }

        return(div(class = "quiz-screen",
          h4(class = "quiz-intro-title", "Тест по уроку «", l$title, "»"),
          p(class = "quiz-intro-text", hint),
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
              tags$b(sprintf("Вопрос %d.", k)), " ", q$question,
              if (is_multi(q)) {
                span(class = "quiz-multi-badge", "несколько ответов")
              }
            ),
            div(class = "quiz-review-answer",
              "Ваш ответ: ", format_options(q, answer),
              if (!ok) tagList(br(), "Правильный ответ: ",
                               format_options(q, q$correct))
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
      multi <- is_multi(q)

      answer_choices <- lapply(seq_along(q$options), function(k) {
        tagList(span(class = "quiz-option-letter", LETTERS[k]), " ",
                q$options[[k]])
      })
      answer_values <- as.character(seq_along(q$options))
      answer_selected <- if (is.null(saved)) character(0) else as.character(saved)
      answer_input_id <- ns(paste0("quiz_answer_", i))

      div(class = "quiz-screen quiz-question-screen",
        div(class = "progress",
          div(class = "progress-bar", role = "progressbar",
              style = sprintf("width: %d%%;", pct),
              span(sprintf("%d%%", pct))
          )
        ),
        div(class = "quiz-step", sprintf("Вопрос %d из %d", i, total)),
        div(class = "quiz-question", q$question),
        if (multi) {
          div(class = "quiz-hint",
              "Верных вариантов несколько — отметьте все подходящие.")
        },
        # correct = c(1, 3) -> чекбоксы, correct = 2 -> радиокнопки
        if (multi) {
          checkboxGroupInput(
            inputId = answer_input_id,
            label = NULL,
            choiceNames = answer_choices,
            choiceValues = answer_values,
            selected = answer_selected
          )
        } else {
          radioButtons(
            inputId = answer_input_id,
            label = NULL,
            choiceNames = answer_choices,
            choiceValues = answer_values,
            selected = answer_selected
          )
        },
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
          span(icon("question-circle"), " Вопросов в тесте: ",
               {
                 bank_total <- length(l$quiz)
                 per_test <- questions_per_test(l)
                 if (bank_total > per_test) {
                   sprintf("%d из %d (случайно)", per_test, bank_total)
                 } else {
                   as.character(per_test)
                 }
               })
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
      questions <- quiz$questions
      total <- length(questions)
      i <- quiz$idx
      if (total == 0) return()

      # radioButtons отдаёт одну строку, checkboxGroupInput — character vector
      answer <- suppressWarnings(
        as.integer(input[[paste0("quiz_answer_", i)]])
      )
      answer <- answer[!is.na(answer)]
      if (length(answer) == 0) {
        showNotification(
          if (is_multi(questions[[i]])) {
            "Отметьте хотя бы один вариант ответа"
          } else {
            "Выберите вариант ответа"
          },
          type = "warning"
        )
        return()
      }
      quiz$answers[[as.character(i)]] <- sort(unique(answer))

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
      rec <- record_result(selected_id(), score, total)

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

