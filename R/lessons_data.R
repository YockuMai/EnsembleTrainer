# R/lessons_data.R
# ---------------------------------------------------------------------------
# Загрузчик уроков режима обучения.
#
# Уроки хранятся отдельными файлами в каталоге lessons/: один файл = один
# урок. Каждый файл должен возвращать одно значение:
#
#   list(
#     id       = "intro",            # латиница, цифры и "_"; ключ прогресса
#     title    = "Название урока",   # заголовок в списке уроков
#     duration = "15 мин",           # ориентировочное время изучения
#     content  = tagList(...),       # NULL, если материал ещё не готов
#     questions_per_test = 5L,       # необязательно: сколько вопросов из
#                                    # банка попадёт в одну попытку
#                                    # (NULL/нет поля — все вопросы)
#     quiz     = list(list(          # list(), если тест ещё не добавлен
#       question    = "Текст вопроса",
#       options     = c("вариант 1", "вариант 2"),
#       correct     = 1L,            # номер верного варианта (с 1)
#       explanation = "Пояснение"    # необязательно
#     ))
#   )
#
# Порядок уроков задаётся именами файлов (01-, 02-, ...). Новый урок — это
# новый файл в lessons/, без правки этого файла и кода интерфейса.
#
# Загруженные уроки читаются при каждой новой сессии браузера, поэтому
# правки файлов подхватываются после обновления страницы (F5).
# ---------------------------------------------------------------------------

lessons_dir <- function() {
  file.path(getwd(), "lessons")
}

# ---------------------------------------------------------------------------
# Формулы в уроках.
#
# Уроки — это R-код, поэтому формулу удобно передавать raw-строкой (R >= 4.0):
# внутри неё обратные слэши не нужно удваивать.
#
#   div(class = "lesson-formula",
#     math_block(r"---(\text{Accuracy} = \frac{\text{верных}}{\text{всего}})---"))
#
# math_inline() — формула внутри строки текста (\( ... \)).
# math_block()  — формула отдельным блоком (\[ ... \]).
#
# Обе функции возвращают HTML-фрагмент с TeX-разметкой; в браузере его
# отрисовывает MathJax (локальная копия в www/vendor/mathjax).
# ---------------------------------------------------------------------------
math_inline <- function(tex) {
  htmltools::HTML(paste0("\\(", tex, "\\)"))
}

math_block <- function(tex) {
  htmltools::HTML(paste0("\\[", tex, "\\]"))
}

# Проверка одного урока. Возвращает character(0), если урок корректен,
# иначе — вектор сообщений об ошибках.
validate_lesson <- function(lesson, file = NULL) {
  where <- if (is.null(file)) "" else sprintf(" (%s)", basename(file))
  errors <- character(0)
  add <- function(...) errors <<- c(errors, paste0(..., where))

  if (!is.list(lesson) || is.null(names(lesson))) {
    add("файл должен возвращать list() с полями id, title, duration, content, quiz")
    return(errors)
  }

  id <- lesson$id
  if (!is.character(id) || length(id) != 1 || is.na(id) || !nzchar(id)) {
    add("id должен быть непустой строкой")
  } else if (!grepl("^[a-z][a-z0-9_]*$", id)) {
    add(sprintf("id \"%s\" должен состоять из строчной латиницы, цифр и _", id))
  }

  for (field in c("title", "duration")) {
    value <- lesson[[field]]
    if (!is.character(value) || length(value) != 1 ||
        is.na(value) || !nzchar(trimws(value))) {
      add(sprintf("поле %s должно быть непустой строкой", field))
    }
  }

  content <- lesson$content
  if (!is.null(content) &&
      !inherits(content, c("shiny.tag", "shiny.tag.list"))) {
    add("content должен быть tagList()/tag или NULL")
  }

  quiz <- lesson$quiz
  if (!is.list(quiz)) {
    add("quiz должен быть list() (пустой список, если теста нет)")
    return(errors)
  }

  # Сколько вопросов из банка попадает в одну попытку теста.
  # Поле необязательное: без него в тест идут все вопросы урока.
  per_test <- lesson$questions_per_test
  if (!is.null(per_test)) {
    if (!is.numeric(per_test) || length(per_test) != 1 || is.na(per_test) ||
        per_test != as.integer(per_test)) {
      add("questions_per_test должен быть целым числом (или отсутствовать)")
    } else if (per_test < 1) {
      add("questions_per_test должен быть не меньше 1")
    }
  }

  for (i in seq_along(quiz)) {
    q <- quiz[[i]]
    prefix <- sprintf("вопрос %d: ", i)
    if (!is.list(q)) {
      add(prefix, "должен быть list()")
      next
    }
    if (!is.character(q$question) || length(q$question) != 1 ||
        is.na(q$question) || !nzchar(trimws(q$question))) {
      add(prefix, "question должен быть непустой строкой")
    }
    if (!is.character(q$options) || length(q$options) < 2) {
      add(prefix, "options должен содержать не менее двух вариантов")
    }
    # correct: номер верного варианта. Вектор из двух и более номеров
    # означает вопрос с несколькими верными вариантами (чекбоксы).
    correct <- q$correct
    if (!is.numeric(correct) || length(correct) < 1 || anyNA(correct)) {
      add(prefix, paste("correct должен быть числом или вектором чисел —",
                        "номерами верных вариантов"))
    } else if (any(correct != as.integer(correct))) {
      add(prefix, "correct должен содержать целые номера вариантов")
    } else if (anyDuplicated(as.integer(correct)) > 0) {
      add(prefix, "correct содержит повторяющиеся номера вариантов")
    } else if (is.character(q$options) && length(q$options) >= 2 &&
               any(correct < 1 | correct > length(q$options))) {
      add(prefix, sprintf("correct = %s вне диапазона 1..%d",
                          paste(correct, collapse = ", "), length(q$options)))
    }
    explanation <- q$explanation
    if (!is.null(explanation) &&
        (!is.character(explanation) || length(explanation) != 1)) {
      add(prefix, "explanation должен быть строкой или NULL")
    }
  }

  errors
}

# Чтение одного файла урока.
# Возвращает list(value = <урок> | NULL, error = <сообщение> | NULL).
#
# Файл разбирается через base::parse() и вычисляется через base::eval(),
# а не через source(): в некоторых средах (RStudio/IDE) source() может быть
# переопределён и не возвращать значение последнего выражения.
read_lesson_file <- function(path) {
  if (!file.exists(path)) {
    return(list(value = NULL, error = "файл не найден"))
  }

  size <- file.size(path)
  if (is.na(size) || size == 0) {
    return(list(value = NULL, error = "файл пуст (0 байт)"))
  }

  env <- new.env(parent = globalenv())
  outcome <- tryCatch({
    exprs <- base::parse(file = path, encoding = "UTF-8", keep.source = FALSE)
    value <- NULL
    for (expr in exprs) {
      value <- base::eval(expr, envir = env)
    }
    list(value = value, count = length(exprs))
  }, error = function(e) {
    structure(conditionMessage(e), class = "lesson_read_error")
  })

  if (inherits(outcome, "lesson_read_error")) {
    return(list(
      value = NULL,
      error = sprintf("ошибка выполнения (%d байт): %s", size, as.character(outcome))
    ))
  }

  if (outcome$count == 0) {
    return(list(
      value = NULL,
      error = "файл содержит только комментарии (нет выражений)"
    ))
  }

  # Недописанный файл выполняется без ошибки, но не возвращает значения.
  if (is.null(outcome$value)) {
    return(list(
      value = NULL,
      error = sprintf(
        "последнее выражение вернуло NULL (%d байт): ожидается list(...)",
        size
      )
    ))
  }

  list(value = outcome$value, error = NULL)
}

# Полный отчёт по каталогу уроков: разобранные уроки, найденные файлы,
# ошибки и повторяющиеся id. Используется get_lessons() и
# tools/check_lessons.R.
load_lessons_report <- function(dir = lessons_dir()) {
  report <- list(
    lessons = list(),
    files = character(0),
    errors = character(0),
    duplicates = character(0)
  )

  if (!dir.exists(dir)) {
    report$errors <- sprintf("каталог уроков не найден: %s", dir)
    return(report)
  }

  files <- sort(list.files(dir, pattern = "\\.R$", full.names = TRUE))
  report$files <- files

  seen <- character(0)
  for (path in files) {
    parsed <- read_lesson_file(path)
    if (!is.null(parsed$error)) {
      report$errors <- c(report$errors,
                         sprintf("%s: %s", basename(path), parsed$error))
      next
    }

    lesson <- parsed$value
    problems <- validate_lesson(lesson, path)
    if (length(problems) > 0) {
      report$errors <- c(report$errors, problems)
      next
    }

    if (lesson$id %in% seen) {
      report$duplicates <- c(
        report$duplicates,
        sprintf("%s: повторяющийся id \"%s\"", basename(path), lesson$id)
      )
      next
    }

    seen <- c(seen, lesson$id)
    report$lessons[[length(report$lessons) + 1]] <- lesson
  }

  report
}

# Реестр уроков — единственная точка входа для интерфейса обучения.
# Проблемные файлы пропускаются с предупреждением, приложение продолжает
# работать; при пустом каталоге возвращается заглушка.
get_lessons <- function(dir = lessons_dir()) {
  report <- load_lessons_report(dir)

  for (message_text in c(report$errors, report$duplicates)) {
    warning(message_text, call. = FALSE)
  }

  lessons <- report$lessons
  if (length(lessons) == 0) {
    warning("Не загружено ни одного урока — показывается заглушка",
            call. = FALSE)
    return(list(list(
      id = "empty",
      title = "Материал готовится",
      duration = "—",
      content = NULL,
      quiz = list()
    )))
  }

  with_tests <- sum(vapply(lessons, function(lesson) {
    length(lesson$quiz) > 0
  }, logical(1)))

  message(sprintf("Уроки: загружено %d из %d файлов, с тестом: %d",
                  length(lessons), length(report$files), with_tests))

  lessons
}
