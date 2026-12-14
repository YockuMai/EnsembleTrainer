# R/model_trainers.R
# Единый движок обучения и предсказания для всех моделей
# Используется modelTrainingModule и modelPredictionModule

# =============================================================================
# Расчёт метрик классификации
# =============================================================================

# PR-AUC (площадь под кривой precision-recall) через трапеции
pr_auc <- function(bin_true, scores) {
  ord <- order(scores, decreasing = TRUE)
  bin_true <- bin_true[ord]
  tp <- cumsum(bin_true)
  fp <- cumsum(1 - bin_true)
  precision <- tp / (tp + fp)
  recall <- tp / sum(bin_true)
  if (length(precision) < 2 || sum(bin_true) == 0) return(NA)
  auc <- sum(diff(recall) * (precision[-1] + precision[-length(precision)]) / 2)
  auc
}

ranger_mtry <- function(n_features, params) {
  fraction <- suppressWarnings(as.numeric(params$feature_fraction %||% 0.5))
  if (!is.finite(fraction)) fraction <- 0.5
  fraction <- min(1, max(0.1, fraction))
  max(1L, min(n_features, as.integer(floor(n_features * fraction))))
}

classify_probabilities <- function(probs, classes, threshold = NULL) {
  if (length(classes) == 2L && !is.null(threshold)) {
    positive_col <- if (is.null(colnames(probs))) {
      2L
    } else {
      match(classes[2], colnames(probs))
    }
    if (length(positive_col) != 1L || is.na(positive_col)) positive_col <- 2L
    return(classes[ifelse(probs[, positive_col] >= threshold, 2L, 1L)])
  }
  classes[apply(probs, 1, which.max)]
}

predict_nb_probabilities <- function(mod, new_data, class_levels = NULL) {
  if (inherits(mod, "NaiveBayes")) {
    prediction <- predict(mod, newdata = new_data, type = "posterior")
    probs <- if (is.list(prediction)) prediction$posterior else prediction
  } else if (inherits(mod, "naiveBayes")) {
    probs <- predict(mod, newdata = new_data, type = "raw")
  } else {
    stop("Неподдерживаемый тип модели Наивного Байеса")
  }

  probs <- as.matrix(probs)
  if (is.null(colnames(probs))) {
    if (!is.null(class_levels) && ncol(probs) == length(class_levels)) {
      colnames(probs) <- class_levels
    } else {
      stop("Не удалось определить классы в вероятностях Наивного Байеса")
    }
  }
  if (!is.null(class_levels)) {
    missing_classes <- setdiff(class_levels, colnames(probs))
    if (length(missing_classes)) {
      stop("В вероятностях Наивного Байеса отсутствуют классы: ",
           paste(missing_classes, collapse = ", "))
    }
    probs <- probs[, class_levels, drop = FALSE]
  }
  probs
}

calc_metrics <- function(probs, true, threshold = NULL) {
  classes <- levels(true)
  if (is.null(classes)) classes <- sort(unique(as.character(true)))
  true <- factor(as.character(true), levels = classes)
  pred <- classify_probabilities(probs, classes, threshold)
  acc <- mean(pred == true)
  
  prec <- recall <- f1 <- numeric(length(classes))
  for (i in seq_along(classes)) {
    tp <- sum(pred == classes[i] & true == classes[i])
    fp <- sum(pred == classes[i] & true != classes[i])
    fn <- sum(pred != classes[i] & true == classes[i])
    prec[i] <- ifelse(tp + fp == 0, 0, tp / (tp + fp))
    recall[i] <- ifelse(tp + fn == 0, 0, tp / (tp + fn))
    f1[i] <- ifelse(prec[i] + recall[i] == 0, 0, 2 * prec[i] * recall[i] / (prec[i] + recall[i]))
  }
  macro_prec <- mean(prec)
  macro_rec <- mean(recall)
  macro_f1 <- mean(f1)
  
  auc_vals <- numeric(length(classes))
  pr_auc_vals <- numeric(length(classes))
  for (i in seq_along(classes)) {
    bin_true <- as.numeric(true == classes[i])
    if (length(unique(bin_true)) == 2) {
      auc_vals[i] <- pROC::auc(bin_true, probs[, i])
      pr_auc_vals[i] <- pr_auc(bin_true, probs[, i])
    } else {
      auc_vals[i] <- NA
      pr_auc_vals[i] <- NA
    }
  }
  macro_auc <- mean(auc_vals, na.rm = TRUE)
  macro_pr_auc <- mean(pr_auc_vals, na.rm = TRUE)
  
  # LogLoss
  eps <- 1e-15
  probs_clipped <- pmin(pmax(probs, eps), 1 - eps)
  y_onehot <- model.matrix(~ true - 1)
  logloss <- -mean(rowSums(y_onehot * log(probs_clipped)))
  
  # Kappa (Cohen's kappa)
  kappa_val <- as.numeric(caret::postResample(pred, true)["Kappa"])
  
  # Матрица ошибок.
  # И предсказания, и факт приводим к полному списку классов (levels целевой
  # переменной), иначе классы, которые модель ни разу не предсказала, выпадают
  # из строк и матрица получается прямоугольной (часть классов теряется).
  confusion <- table(
    Predicted = factor(pred, levels = classes),
    Actual = factor(as.character(true), levels = classes)
  )
  
  metrics <- c(Accuracy = acc, Precision = macro_prec, Recall = macro_rec, F1 = macro_f1,
               ROC_AUC = macro_auc, PR_AUC = macro_pr_auc, LogLoss = logloss, Kappa = kappa_val)
  attr(metrics, "confusion") <- confusion
  metrics
}

# =============================================================================
# Обучение одной модели
# =============================================================================

train_single_model <- function(model_id, params, train_data, test_data, target) {
  X_train <- train_data[, !(names(train_data) %in% target), drop = FALSE]
  y_train <- train_data[[target]]
  X_test <- test_data[, !(names(test_data) %in% target), drop = FALSE]
  y_test <- test_data[[target]]
  
  switch(model_id,
    "rf" = {
      mod <- ranger::ranger(
        dependent.variable.name = target, data = train_data,
        num.trees = params$ntree %||% 500,
        mtry = ranger_mtry(ncol(X_train), params),
        min.node.size = params$minsplit %||% 2,
        max.depth = params$maxdepth %||% 30,
        replace = TRUE,
        sample.fraction = params$sample_fraction %||% 0.8,
        splitrule = "gini",
        probability = TRUE,
        seed = 123
      )
      probs <- predict(mod, data = X_test)$predictions
      colnames(probs) <- levels(y_train)
      threshold <- if (is_binary_classification(y_train)) params$threshold %||% 0.5 else NULL
      list(model = mod, metrics = calc_metrics(probs, y_test, threshold),
           probs = probs, class = "ranger", label = "RandomForest")
    },
    "et" = {
      mod <- ranger::ranger(dependent.variable.name = target, data = train_data,
        num.trees = params$ntree %||% 500,
        mtry = ranger_mtry(ncol(X_train), params),
        min.node.size = params$minsplit %||% 2,
        max.depth = params$maxdepth %||% 30,
        splitrule = "extratrees",
        replace = FALSE,
        sample.fraction = params$sample_fraction %||% 0.8,
        probability = TRUE, seed = 123)
      probs <- predict(mod, data = X_test)$predictions
      colnames(probs) <- levels(y_train)
      threshold <- if (is_binary_classification(y_train)) params$threshold %||% 0.5 else NULL
      list(model = mod, metrics = calc_metrics(probs, y_test, threshold),
           probs = probs, class = "ranger", label = "ExtraTrees")
    },
    "gbm" = {
      is_binary <- is_binary_classification(y_train)
      threshold <- if (is_binary) params$threshold %||% 0.5 else NULL
      gbm_train_data <- train_data
      if (is_binary) gbm_train_data[[target]] <- as.numeric(y_train) - 1
      mod <- gbm::gbm(stats::formula(paste(target, "~ .")), data = gbm_train_data,
        n.trees = params$n.trees %||% 500, interaction.depth = params$interaction.depth %||% 3,
        shrinkage = params$shrinkage %||% 0.1,
        bag.fraction = params$bag_fraction %||% params$bag.fraction %||% 0.5,
        distribution = if (is_binary) "bernoulli" else "multinomial", verbose = FALSE)
      p_raw <- predict(mod, X_test, n.trees = params$n.trees %||% 500, type = "response")
      if (is_binary) {
        positive <- as.numeric(p_raw)
        probs <- cbind(1 - positive, positive)
      } else if (is.array(p_raw) && length(dim(p_raw)) == 3) {
        n_trees_pred <- min(params$n.trees %||% 500, dim(p_raw)[3])
        slice <- p_raw[, , n_trees_pred]
        probs <- matrix(as.numeric(slice), nrow = dim(p_raw)[1], ncol = dim(p_raw)[2])
        dimnames(probs) <- NULL
      } else {
        probs <- as.matrix(p_raw)
        dimnames(probs) <- NULL
      }
      if (!is_binary && any(rowSums(probs, na.rm = TRUE) == 0)) {
        probs <- probs / rowSums(probs, na.rm = TRUE)
      }
      colnames(probs) <- levels(y_train)
      list(model = mod, metrics = calc_metrics(probs, y_test, threshold),
           probs = probs, class = "gbm", label = "GBM")
    },
    "xgb" = {
      is_binary <- is_binary_classification(y_train)
      threshold <- if (is_binary) params$threshold %||% 0.5 else NULL
      X_train_num <- df_to_numeric_matrix(X_train); X_test_num <- df_to_numeric_matrix(X_test)
      if (any(is.na(X_train_num)) || any(is.na(X_test_num))) stop("NA в данных")
      dtrain <- xgboost::xgb.DMatrix(X_train_num, label = as.numeric(y_train)-1)
      dtest <- xgboost::xgb.DMatrix(X_test_num, label = as.numeric(y_test)-1)
      mod <- xgboost::xgb.train(list(
        objective = if (is_binary) "binary:logistic" else "multi:softprob",
        num_class = if (is_binary) 1 else length(unique(y_train)),
        max_depth = params$max_depth %||% 6,
        eta = params$eta %||% 0.3,
        subsample = params$subsample %||% 1,
        colsample_bytree = params$colsample_bytree %||% 0.8,
        min_child_weight = params$min_child_weight %||% 1,
        gamma = params$gamma %||% 0,
        alpha = params$reg_alpha %||% 0,
        lambda = params$reg_lambda %||% 1), dtrain,
        nrounds = params$nrounds %||% 100, verbose = 0)
      attr(mod, "feature_names") <- colnames(X_train_num)
      raw <- predict(mod, dtest)
      if (is_binary) {
        positive <- as.numeric(raw)
        probs <- cbind(1 - positive, positive)
      } else {
        ncls <- length(levels(y_train))
        probs <- matrix(as.numeric(raw), nrow = nrow(X_test), ncol = ncls, byrow = TRUE)
      }
      colnames(probs) <- levels(y_train)
      list(model = mod, metrics = calc_metrics(probs, y_test, threshold),
           probs = probs, class = "xgboost", label = "XGBoost")
    },
    "ada" = {
      is_binary <- is_binary_classification(y_train)
      threshold <- if (is_binary) params$threshold %||% 0.5 else NULL
      if (is_binary) {
        mod <- ada::ada(stats::formula(paste(target, "~ .")), data = train_data,
          iter = params$mfinal %||% 100, loss = "exponential",
          control = rpart::rpart.control(maxdepth = params$maxdepth %||% 2, minsplit = 10))
        probs <- predict(mod, newdata = test_data, type = "prob")
      } else {
        mod <- adabag::boosting(stats::formula(paste(target, "~ .")), data = train_data,
          mfinal = params$mfinal %||% 100, coeflearn = params$coeflearn %||% "Breiman",
          control = rpart::rpart.control(maxdepth = params$maxdepth %||% 2, minsplit = 10))
        probs <- predict(mod, newdata = test_data)$prob
      }
      colnames(probs) <- levels(y_train)
      list(model = mod, metrics = calc_metrics(probs, y_test, threshold),
           probs = probs, class = "ada", label = "AdaBoost")
    },
    "glm" = {
      is_binary <- is_binary_classification(y_train)
      threshold <- if (is_binary) params$threshold %||% 0.5 else NULL
      if (is_binary) {
        mod <- glm(
          stats::formula(paste(target, "~ .")), data = train_data,
          family = binomial(),
          control = stats::glm.control(maxit = params$maxit %||% 100)
        )
        probs <- cbind(1 - predict(mod, X_test, type = "response"), predict(mod, X_test, type = "response"))
      } else {
        mod <- nnet::multinom(stats::formula(paste(target, "~ .")), data = train_data, maxit = params$maxit %||% 100, trace = FALSE)
        probs <- predict(mod, X_test, type = "probs")
      }
      colnames(probs) <- levels(y_train)
      list(model = mod, metrics = calc_metrics(probs, y_test, threshold = threshold),
           probs = probs, class = "glm", label = "LogReg")
    },
    "knn" = {
      train_kknn <- cbind(Class = y_train, X_train)
      distance <- as.numeric(params$distance %||% 2)
      mod <- kknn::kknn(
        Class ~ ., train = train_kknn, test = cbind(Class = y_test, X_test),
        k = params$k %||% 5, kernel = params$kernel %||% "optimal",
        distance = distance
      )
      probs <- mod$prob; colnames(probs) <- levels(y_train)
      mod$train_data <- train_kknn
      mod$k_value <- params$k %||% 5
      mod$kernel_value <- params$kernel %||% "optimal"
      mod$distance_value <- distance
      list(model = mod, metrics = calc_metrics(probs, y_test), probs = probs, class = "kknn", label = "kNN")
    },
    "rpart" = {
      mod <- rpart::rpart(stats::formula(paste(target, "~ .")), data = train_data,
        parms = list(split = params$split %||% "gini"),
        control = rpart::rpart.control(
          cp = params$cp %||% 0.01,
          minsplit = params$minsplit %||% 20,
          minbucket = params$minbucket %||% 7,
          maxdepth = params$maxdepth %||% 30
        ))
      probs <- predict(mod, X_test, type = "prob")
      list(model = mod, metrics = calc_metrics(probs, y_test), probs = probs, class = "rpart", label = "rpart")
    },
    "nb" = {
      is_binary <- is_binary_classification(y_train)
      threshold <- if (is_binary) params$threshold %||% 0.5 else NULL
      if (isTRUE(params$usekernel %||% FALSE)) {
        mod <- klaR::NaiveBayes(
          stats::formula(paste(target, "~ .")), data = train_data,
          usekernel = TRUE, fL = params$fL %||% 0,
          adjust = params$adjust %||% 1
        )
      } else {
        mod <- e1071::naiveBayes(
          stats::formula(paste(target, "~ .")), data = train_data,
          laplace = params$fL %||% 0
        )
      }
      probs <- predict_nb_probabilities(mod, X_test, levels(y_train))
      list(model = mod, metrics = calc_metrics(probs, y_test, threshold = threshold),
           probs = probs, class = "naiveBayes", label = "NaiveBayes")
    },
    "lda" = {
      is_binary <- is_binary_classification(y_train)
      threshold <- if (is_binary) params$threshold %||% 0.5 else NULL
      lda_args <- list(
        stats::formula(paste(target, "~ .")),
        data = train_data,
        tol = params$tol %||% 1e-4
      )
      mod <- do.call(MASS::lda, lda_args)
      probs <- predict(mod, X_test)$posterior
      colnames(probs) <- levels(y_train)
      list(model = mod, metrics = calc_metrics(probs, y_test, threshold = threshold),
           probs = probs, class = "lda", label = "LDA")
    },
    stop(paste("Неизвестная модель:", model_id))
  )
}

# =============================================================================
# Предсказание одной обученной моделью
# =============================================================================
predict_with_model <- function(mod, new_data, model_id, model_params = list(), class_levels = NULL) {
  switch(model_id,
    "rf" = {
      if (inherits(mod, "ranger")) {
        pred <- predict(mod, data = new_data)$predictions
        cls <- colnames(pred) %||% class_levels %||% paste0("Class", 1:ncol(pred))
        colnames(pred) <- cls
        list(class = classify_probabilities(pred, cls, model_params$threshold %||% 0.5), prob = pred)
      } else {
        pred <- predict(mod, newdata = new_data, type = "prob")
        cls <- colnames(pred) %||% class_levels %||% paste0("Class", 1:ncol(pred))
        list(class = classify_probabilities(pred, cls, model_params$threshold %||% 0.5), prob = pred)
      }
    },
    "et" = {
      pred <- predict(mod, data = new_data)$predictions
      cls <- colnames(pred) %||% class_levels %||% paste0("Class", 1:ncol(pred))
      colnames(pred) <- cls
      list(class = classify_probabilities(pred, cls, model_params$threshold %||% 0.5), prob = pred)
    },
    "gbm" = {
      n_trees <- model_params$n.trees %||% mod$n.trees %||% 100
      pred <- predict(mod, newdata = new_data, n.trees = n_trees, type = "response")
      if (is.array(pred) && length(dim(pred)) == 3) {
        n_trees <- model_params$n.trees %||% mod$n.trees %||% 100
        idx <- if (n_trees <= dim(pred)[3]) n_trees else 1
        slice_vec <- as.numeric(pred[, , idx])
        p <- matrix(slice_vec, nrow = dim(pred)[1], ncol = dim(pred)[2])
        dimnames(p) <- NULL
        cls <- class_levels %||% paste0("Class",1:ncol(p))
        colnames(p) <- cls
        list(class = classify_probabilities(p, cls, model_params$threshold %||% 0.5), prob = p)
      } else if (is.matrix(pred)) {
        p <- as.matrix(pred); dimnames(p) <- NULL
        cls <- class_levels %||% colnames(p) %||% paste0("Class",1:ncol(p))
        colnames(p) <- cls
        list(class = classify_probabilities(p, cls, model_params$threshold %||% 0.5), prob = p)
      } else {
        cls <- class_levels %||% c("0","1")
        positive <- as.numeric(pred)
        p <- cbind(1 - positive, positive)
        dimnames(p) <- NULL
        colnames(p) <- cls
        list(class = classify_probabilities(p, cls, model_params$threshold %||% 0.5), prob = p)
      }
    },
    "xgb" = {
      predict_data <- new_data
      feature_names <- attr(mod, "feature_names")
      if (!is.null(feature_names) && all(feature_names %in% names(predict_data))) {
        predict_data <- predict_data[, feature_names, drop = FALSE]
      }
      raw <- predict(mod, xgboost::xgb.DMatrix(df_to_numeric_matrix(predict_data)))
      ncls <- length(class_levels %||% c("0","1"))
      cls <- class_levels %||% paste0("Class", 1:ncls)
      if (ncls == 2 && length(raw) == NROW(new_data)) {
        positive <- as.numeric(raw)
        p <- cbind(1 - positive, positive)
      } else {
        p <- matrix(as.numeric(raw), ncol = ncls, byrow = TRUE)
      }
      colnames(p) <- cls
      list(class = classify_probabilities(p, cls, model_params$threshold %||% 0.5), prob = p)
    },
    "ada" = {
      if (inherits(mod, "ada")) {
        pred <- predict(mod, newdata = new_data, type = "prob")
        if (is.data.frame(pred)) pred <- as.matrix(pred)
        cls <- colnames(pred) %||% class_levels %||% paste0("Class", 1:ncol(pred))
        colnames(pred) <- cls
        list(class = classify_probabilities(pred, cls, model_params$threshold %||% 0.5), prob = pred)
      } else {
        pred <- predict(mod, newdata = new_data)
        if (is.data.frame(pred$prob)) pred$prob <- as.matrix(pred$prob)
        cls <- colnames(pred$prob) %||% class_levels %||% paste0("Class", 1:ncol(pred$prob))
        colnames(pred$prob) <- cls
        list(
          class = classify_probabilities(pred$prob, cls, model_params$threshold %||% 0.5),
          prob = pred$prob
        )
      }
    },
    "glm" = {
      if (inherits(mod, "glm")) {
        pp <- predict(mod, newdata = new_data, type = "response")
        cls <- class_levels %||% c("0","1")
        p <- cbind(1 - pp, pp)
        colnames(p) <- cls
        list(
          class = classify_probabilities(p, cls, model_params$threshold %||% 0.5),
          prob = p
        )
      } else {
        pred <- predict(mod, newdata = new_data, type = "probs")
        if (!is.matrix(pred)) pred <- matrix(pred, nrow=1)
        cls <- colnames(pred) %||% class_levels %||% paste0("Class",1:ncol(pred))
        colnames(pred) <- cls; list(class = cls[apply(pred,1,which.max)], prob = pred)
      }
    },
    "knn" = {
      td <- model_params$train_data %||% mod$train_data
      kv <- model_params$k %||% mod$k_value %||% 5
      kr <- model_params$kernel %||% mod$kernel_value %||% "optimal"
      distance <- as.numeric(model_params$distance %||% mod$distance_value %||% 2)
      if (is.null(td)) stop("Для kNN не сохранены обучающие данные")
      pred <- kknn::kknn(
        Class ~ ., train = td, test = new_data,
        k = kv, kernel = kr, distance = distance
      )
      cls <- colnames(pred$prob) %||% class_levels %||% paste0("Class",1:ncol(pred$prob))
      colnames(pred$prob) <- cls; list(class = as.character(pred$fitted.values), prob = pred$prob)
    },
    "rpart" = { pred <- predict(mod, newdata = new_data, type = "prob"); list(class = colnames(pred)[apply(pred,1,which.max)], prob = pred) },
    "nb" = {
      pred <- predict_nb_probabilities(mod, new_data, class_levels)
      cls <- colnames(pred)
      list(
        class = classify_probabilities(pred, cls, model_params$threshold %||% 0.5),
        prob = pred
      )
    },
    "lda" = {
      pred <- predict(mod, newdata = new_data)
      probs <- pred$posterior
      cls <- colnames(probs) %||% class_levels %||% paste0("Class", 1:ncol(probs))
      colnames(probs) <- cls
      list(
        class = classify_probabilities(probs, cls, model_params$threshold %||% 0.5),
        prob = probs
      )
    },
    "stack" = {
      # Поддерживаем оба формата: список-обёртка и атрибуты
      if (is.list(mod) && inherits(mod, "stacking_model")) {
        inner_model <- mod$meta_model
        stack_attr <- list(
          base_models_trained = mod$base_models_trained,
          meta_model = mod$meta_model_id,
          meta_params = mod$meta_params,
          target = mod$target,
          class_levels = mod$class_levels,
          meta_feature_cols = mod$meta_feature_cols
        )
      } else if (inherits(mod, "stacking_model")) {
        stack_attr <- attr(mod, "stack_metadata") %||% list(
          base_models_trained = mod$stack_base_models_trained,
          meta_model = mod$stack_meta_model,
          meta_params = mod$stack_meta_params,
          target = mod$stack_target,
          class_levels = mod$stack_class_levels
        )
        inner_model <- mod
      } else {
        stack_attr <- list(
          base_models_trained = mod$stack_base_models_trained,
          meta_model = mod$stack_meta_model,
          meta_params = mod$stack_meta_params,
          target = mod$stack_target,
          class_levels = mod$stack_class_levels
        )
        inner_model <- mod
      }
      if (!is.null(stack_attr$base_models_trained)) {
        # Генерируем мета-признаки через predict_stack_base_models
        stack_args <- list(
          base_models_trained = stack_attr$base_models_trained,
          new_data = new_data,
          class_levels = stack_attr$class_levels
        )
        if (!is.null(stack_attr$meta_feature_cols)) stack_args$meta_feature_cols <- stack_attr$meta_feature_cols
        meta_test <- do.call(predict_stack_base_models, stack_args)
        return(predict_with_model(inner_model, meta_test, stack_attr$meta_model %||% "glm", stack_attr$meta_params %||% list(), class_levels))
      }
      pred <- predict(inner_model, newdata = new_data)
      if (is.factor(pred)) { cls <- levels(pred); p <- matrix(0,1,length(cls), dimnames=list(NULL,cls)); p[1,as.character(pred)] <- 1; list(class=as.character(pred), prob=p) }
      else if (is.matrix(pred) || is.data.frame(pred)) { p <- as.matrix(pred); cls <- colnames(p) %||% class_levels %||% paste0("Class",1:ncol(p)); colnames(p) <- cls; list(class=cls[apply(p,1,which.max)], prob=p) }
      else { cls <- class_levels %||% c("0","1"); p <- cbind(1-as.numeric(pred), as.numeric(pred)); colnames(p) <- cls; list(class=cls[which.max(p[1,])], prob=p) }
    },
    stop(paste("Неизвестная модель для предсказания:", model_id))
  )
}

# =============================================================================
# Предсказание для стекинга: генерация мета-признаков из обученных базовых моделей
# =============================================================================
predict_stack_base_models <- function(base_models_trained, new_data, class_levels, meta_feature_cols = NULL) {
  probs_list <- list()
  for (bm in names(base_models_trained)) {
    mod <- base_models_trained[[bm]]
    probs <- NULL
    
    if (inherits(mod, "randomForest")) {
      probs <- predict(mod, newdata = new_data, type = "prob")
    } else if (inherits(mod, "ranger")) {
      probs <- predict(mod, data = new_data)$predictions
    } else if (inherits(mod, "gbm")) {
      nt <- if (!is.null(mod$n.trees)) mod$n.trees else 1000
      probs <- predict(mod, newdata = new_data, n.trees = nt, type = "response")
      if (is.array(probs) && length(dim(probs)) == 3) {
        idx <- if (nt <= dim(probs)[3]) nt else 1
        probs <- matrix(as.numeric(probs[, , idx]), nrow = dim(probs)[1], ncol = dim(probs)[2])
        dimnames(probs) <- NULL
      } else if (is.matrix(probs)) {
        probs <- as.matrix(probs)
        dimnames(probs) <- NULL
      } else if (is.numeric(probs)) {
        # fallback: вектор -> матрица по классам
        ncls <- length(class_levels)
        probs <- matrix(probs, ncol = ncls, byrow = TRUE)
      }
    } else if (inherits(mod, "ada")) {
      probs <- predict(mod, newdata = new_data, type = "prob")
    } else if (inherits(mod, "boosting")) {
      probs <- predict(mod, newdata = new_data)$prob
    } else if (inherits(mod, "glm")) {
      pp <- predict(mod, newdata = new_data, type = "response")
      probs <- cbind(1-pp, pp)
    } else if (inherits(mod, "multinom")) {
      probs <- predict(mod, newdata = new_data, type = "probs")
    } else if (inherits(mod, "kknn")) {
      if (is.null(mod$train_data)) stop("Для kNN в стекинге не сохранены обучающие данные")
      pred <- kknn::kknn(Class ~ ., train = mod$train_data, test = new_data,
        k = mod$k_value %||% 5, kernel = mod$kernel_value %||% "optimal",
        distance = mod$distance_value %||% 2)
      probs <- pred$prob
    } else if (inherits(mod, "rpart")) {
      probs <- predict(mod, newdata = new_data, type = "prob")
    } else if (inherits(mod, "naiveBayes") || inherits(mod, "NaiveBayes")) {
      probs <- predict_nb_probabilities(mod, new_data, class_levels)
    } else if (inherits(mod, "lda")) {
      probs <- predict(mod, newdata = new_data)$posterior
    } else if (inherits(mod, "xgb.Booster")) {
      raw <- predict(mod, xgboost::xgb.DMatrix(df_to_numeric_matrix(new_data)))
      class_levels <- class_levels %||% paste0("Class", 1:length(unique(raw)))
      ncls <- length(class_levels)
      probs <- matrix(as.numeric(raw), ncol = ncls, byrow = TRUE)
    } else {
      stop(paste("Неизвестный тип базовой модели:", class(mod)[1]))
    }
    
    if (is.null(probs)) next
    # Safe local normalization fallback
    canon <- tryCatch(normalize_prob_matrix(probs, class_levels, bm), error = function(e) NULL)
    if (is.null(canon)) {
      # Manual fallback: coerce to matrix and take first n_classes columns
      mat <- as.matrix(probs)
      ncls <- length(class_levels)
      canon <- matrix(0, nrow = NROW(mat), ncol = ncls)
      n_copy <- min(ncol(mat), ncls)
      canon[, 1:n_copy] <- mat[, 1:n_copy, drop = FALSE]
    }
    
    for (j in seq_along(class_levels)) {
      probs_list[[paste0(bm, "_", class_levels[j])]] <- canon[, j]
    }
  }
  # Ensure each column vector matches new_data row count exactly
  n_target <- NROW(new_data)
  for (nm in names(probs_list)) {
    v <- probs_list[[nm]]
    if (length(v) != n_target) {
      if (length(v) > n_target) {
        probs_list[[nm]] <- v[1:n_target]
      } else {
        probs_list[[nm]] <- c(v, rep(0, n_target - length(v)))[1:n_target]
      }
    }
  }
  # Строгое соответствие колонок: создаём из списка значений по каноническому списку имён
  out <- as.data.frame(matrix(0, nrow = n_target, ncol = length(meta_feature_cols), dimnames = list(NULL, meta_feature_cols)))
  for (j in seq_along(probs_list)) {
    nm <- names(probs_list)[j]
    if (nm %in% meta_feature_cols) out[[nm]] <- probs_list[[j]]
  }
  
  out
}
