# R/model_interpretation.R
# ---------------------------------------------------------------------------
# Интерпретация результатов обучения и наглядная матрица ошибок.
# Используется в карточках моделей (modules/researchModules/modelTrainingModule.R).
# ---------------------------------------------------------------------------

# ---------------------------------------------------------------------------
# Приводит матрицу ошибок к единому виду:
#   строки    — предсказанный класс,
#   столбцы   — фактический класс,
#   порядок строк совпадает с порядком столбцов (чтобы диагональ была верной).
# Возвращает list(m, classes) или NULL.
# ---------------------------------------------------------------------------
align_confusion_matrix <- function(cm) {
  if (is.null(cm) || length(cm) == 0) return(NULL)

  m <- as.matrix(cm)
  storage.mode(m) <- "numeric"

  predicted <- rownames(m)
  actual <- colnames(m)

  # Матрица без имён классов — просто нумеруем (уже квадратная)
  if (is.null(predicted) && is.null(actual)) {
    k <- min(nrow(m), ncol(m))
    m <- m[seq_len(k), seq_len(k), drop = FALSE]
    rownames(m) <- colnames(m) <- as.character(seq_len(k))
    return(list(m = m, classes = colnames(m)))
  }
  if (is.null(actual)) actual <- predicted
  if (is.null(predicted)) predicted <- actual

  # Полный список классов: сначала фактические (порядок уровней целевой
  # переменной), затем предсказанные, которых нет среди фактических.
  # Недостающие строки/столбцы добиваем нулями — так редкие классы не теряются,
  # даже если модель их ни разу не предсказала (и для матриц, сохранённых
  # старой версией расчёта метрик).
  classes <- unique(c(actual, predicted))
  k <- length(classes)

  full <- matrix(0, nrow = k, ncol = k, dimnames = list(classes, classes))
  full[predicted, actual] <- full[predicted, actual] + m[predicted, actual, drop = FALSE]

  list(m = full, classes = classes)
}

# ---------------------------------------------------------------------------
# Матрица ошибок в виде HTML-таблицы:
#   строки    — предсказанный класс,
#   столбцы   — фактический класс,
#   зелёные ячейки на диагонали — верные ответы,
#   оранжевые вне диагонали — ошибки,
#   последний столбец/строка — суммы (сколько предсказано / сколько фактически).
# ---------------------------------------------------------------------------
confusion_matrix_table <- function(cm) {
  aligned <- align_confusion_matrix(cm)
  if (is.null(aligned)) return(NULL)

  m <- aligned$m
  classes <- aligned$classes

  fmt <- function(x) format(as.integer(x), big.mark = " ", trim = TRUE)

  total <- sum(m)
  correct <- sum(diag(m))
  acc <- if (total > 0) correct / total else NA_real_
  row_tot <- rowSums(m)   # всего предсказано классом
  col_tot <- colSums(m)   # всего объектов класса фактически

  head <- tags$thead(
    tags$tr(
      tags$th(class = "cm-corner", rowspan = "2", "Предсказанный класс ↓"),
      tags$th(class = "cm-group", colspan = length(classes),
              "Фактический класс →"),
      tags$th(class = "cm-total-head", rowspan = "2", "Всего предсказано")
    ),
    tags$tr(
      lapply(classes, function(cl) tags$th(class = "cm-colhead", cl))
    )
  )

  body <- tags$tbody(
    lapply(seq_along(classes), function(i) {
      tags$tr(
        tags$th(class = "cm-rowhead", classes[i]),
        lapply(seq_along(classes), function(j) {
          val <- m[i, j]
          cls <- if (i == j) {
            "cm-cell cm-correct"
          } else if (val > 0) {
            "cm-cell cm-error"
          } else {
            "cm-cell cm-zero"
          }
          tags$td(class = cls, fmt(val))
        }),
        tags$td(class = "cm-total", fmt(row_tot[i]))
      )
    })
  )

  foot <- tags$tfoot(
    tags$tr(
      tags$th(class = "cm-rowhead", "Всего фактически"),
      lapply(seq_along(classes), function(j) {
        tags$td(class = "cm-total", fmt(col_tot[j]))
      }),
      tags$td(class = "cm-total cm-grand", fmt(total))
    )
  )

  caption <- tags$caption(class = "cm-caption",
    "Строки — предсказанный класс, столбцы — фактический; ",
    "зелёные ячейки — верные ответы. ",
    if (!is.na(acc)) {
      sprintf("Верно: %s из %s (%.1f %%).", fmt(correct), fmt(total), acc * 100)
    }
  )

  div(class = "confusion-matrix-wrap",
    tags$table(class = "confusion-matrix", caption, head, body, foot)
  )
}

# ---------------------------------------------------------------------------
# Текстовая интерпретация результатов обучения.
# Возвращает список:
#   grade_label       — краткая оценка качества (бейдж),
#   grade_class       — css-класс бейджа,
#   summary           — главный вывод,
#   details           — вектор наблюдений по метрикам и классам,
#   recommendations   — вектор рекомендаций.
# ---------------------------------------------------------------------------
interpret_model_results <- function(metrics = NULL, confusion = NULL) {
  metric_value <- function(name) {
    if (is.null(metrics) || !(name %in% names(metrics))) return(NA_real_)
    value <- suppressWarnings(as.numeric(metrics[[name]]))
    if (length(value) == 0 || is.na(value[1])) NA_real_ else value[1]
  }

  acc <- metric_value("Accuracy")
  f1 <- metric_value("F1")
  prec <- metric_value("Precision")
  rec <- metric_value("Recall")
  auc <- metric_value("ROC_AUC")
  logloss <- metric_value("LogLoss")
  kappa <- metric_value("Kappa")

  if (is.na(acc)) {
    return(list(
      grade_label = "Недостаточно данных",
      grade_class = "grade-none",
      summary = "Метрики качества для этой модели недоступны.",
      details = character(0),
      recommendations = character(0)
    ))
  }

  # ---- Общая оценка качества ----
  if (acc >= 0.9) {
    grade_label <- "Отличный результат"; grade_class <- "grade-excellent"
  } else if (acc >= 0.8) {
    grade_label <- "Хороший результат"; grade_class <- "grade-good"
  } else if (acc >= 0.7) {
    grade_label <- "Удовлетворительный результат"; grade_class <- "grade-fair"
  } else {
    grade_label <- "Низкий результат"; grade_class <- "grade-poor"
  }

  summary <- sprintf("Модель верно классифицирует %.1f %% объектов тестовой выборки.", acc * 100)
  if (!is.na(f1)) {
    summary <- paste0(summary, sprintf(" Средний F1 = %.2f.", f1))
  }

  details <- character(0)
  recommendations <- character(0)

  # ---- Согласие с фактическими метками (kappa) ----
  if (!is.na(kappa)) {
    agreement <- if (kappa < 0) {
      "хуже случайного"
    } else if (kappa < 0.2) {
      "незначительное"
    } else if (kappa < 0.4) {
      "слабое"
    } else if (kappa < 0.6) {
      "умеренное"
    } else if (kappa < 0.8) {
      "существенное"
    } else {
      "почти полное"
    }
    details <- c(details,
      sprintf("Согласие с фактическими метками %s (κ = %.2f).", agreement, kappa))
    if (kappa < 0.2) {
      recommendations <- c(recommendations,
        "Результат близок к случайному — проверьте признаки, целевую переменную и разбиение на train/test.")
    }
  }

  # ---- ROC AUC ----
  if (!is.na(auc)) {
    auc_text <- if (auc >= 0.9) {
      "отлично разделяет классы"
    } else if (auc >= 0.8) {
      "хорошо разделяет классы"
    } else if (auc >= 0.7) {
      "удовлетворительно разделяет классы"
    } else {
      "плохо разделяет классы"
    }
    details <- c(details, sprintf("ROC AUC = %.2f — модель %s.", auc, auc_text))
  } else {
    details <- c(details,
      "ROC AUC не рассчитан — вероятно, в тестовой выборке представлены не все классы.")
  }

  # ---- LogLoss ----
  if (!is.na(logloss)) {
    if (logloss >= 1) {
      details <- c(details,
        sprintf("LogLoss = %.2f — модель выдаёт неуверенные вероятности.", logloss))
      recommendations <- c(recommendations,
        "Высокий LogLoss: увеличьте число деревьев/итераций или добавьте данных, чтобы вероятности стали увереннее.")
    } else if (logloss >= 0.5) {
      details <- c(details,
        sprintf("LogLoss = %.2f — вероятности умеренно уверенные.", logloss))
    } else {
      details <- c(details,
        sprintf("LogLoss = %.2f — модель уверена в своих вероятностях.", logloss))
    }
  }

  # ---- Баланс precision / recall ----
  if (!is.na(prec) && !is.na(rec)) {
    if (prec - rec > 0.1) {
      details <- c(details, sprintf(
        "Precision (%.2f) заметно выше recall (%.2f): модель осторожна и чаще пропускает объекты классов.",
        prec, rec))
      recommendations <- c(recommendations,
        "Модель пропускает часть объектов: добавьте примеров проблемных классов или снизьте порог принятия решения.")
    } else if (rec - prec > 0.1) {
      details <- c(details, sprintf(
        "Recall (%.2f) заметно выше precision (%.2f): модель чаще ошибочно присваивает чужие классы.",
        rec, prec))
      recommendations <- c(recommendations,
        "Много ложных срабатываний: уточните признаки или повысьте порог принятия решения.")
    }
  }

  # ---- Анализ по классам (по матрице ошибок) ----
  aligned_confusion <- align_confusion_matrix(confusion)
  if (!is.null(aligned_confusion)) {
    m <- aligned_confusion$m
    classes <- aligned_confusion$classes

    if (nrow(m) == ncol(m) && nrow(m) == length(classes)) {
      support <- colSums(m)      # сколько объектов каждого класса фактически
      pred_tot <- rowSums(m)     # сколько объектов отнесено к классу моделью

      recall_cls <- ifelse(support > 0, diag(m) / support, NA_real_)
      prec_cls <- ifelse(pred_tot > 0, diag(m) / pred_tot, NA_real_)
      f1_cls <- ifelse(
        !is.na(recall_cls) & !is.na(prec_cls) & (recall_cls + prec_cls) > 0,
        2 * recall_cls * prec_cls / (recall_cls + prec_cls),
        NA_real_
      )

      valid <- which(!is.na(f1_cls))
      if (length(valid) >= 2) {
        best <- valid[which.max(f1_cls[valid])]
        worst <- valid[which.min(f1_cls[valid])]
        details <- c(details, sprintf(
          "Лучше всего распознаётся класс «%s» (F1 = %.2f), хуже всего — «%s» (F1 = %.2f).",
          classes[best], f1_cls[best], classes[worst], f1_cls[worst]))

        if (f1_cls[worst] < 0.5) {
          recommendations <- c(recommendations, sprintf(
            "Класс «%s» распознаётся плохо (F1 = %.2f): добавьте его примеры и признаки, отличающие его от остальных.",
            classes[worst], f1_cls[worst]))
        }
      }

      # Самая частая ошибка (максимум вне диагонали)
      off <- m
      diag(off) <- 0
      if (max(off) > 0) {
        idx <- which(off == max(off), arr.ind = TRUE)[1, ]
        details <- c(details, sprintf(
          "Самая частая ошибка: объекты класса «%s» предсказываются как «%s» (%s случаев).",
          classes[idx[2]], classes[idx[1]],
          format(as.integer(off[idx[1], idx[2]]), big.mark = " ", trim = TRUE)))
      }

      # Дисбаланс классов
      positive <- support[support > 0]
      if (length(positive) > 1 && min(positive) / max(positive) < 0.3) {
        details <- c(details, "Классы в тестовой выборке сильно несбалансированы.")
        recommendations <- c(recommendations,
          "При дисбалансе ориентируйтесь на F1, ROC AUC и PR AUC, а не только на accuracy, и рассмотрите балансировку классов.")
      }
    }
  }

  # ---- Общие рекомендации ----
  if (acc < 0.8) {
    recommendations <- c(recommendations,
      "Попробуйте усложнить модель (больше деревьев/итераций), добавить информативные признаки или увеличить обучающую выборку.")
  }
  if (acc < 0.9) {
    recommendations <- c(recommendations,
      "Сравните результат с ансамблевыми моделями (случайный лес, бустинг, стекинг) — часто они дают прирост качества.")
  }

  details <- unique(details)
  recommendations <- unique(recommendations)
  if (length(details) > 6) details <- details[seq_len(6)]
  if (length(recommendations) > 4) recommendations <- recommendations[seq_len(4)]

  list(
    grade_label = grade_label,
    grade_class = grade_class,
    summary = summary,
    details = details,
    recommendations = recommendations
  )
}

