# Diabetes risk classification with logistic regression
#
# Run from the repository root with: Rscript Script.R

DATA_URL <- paste0(
  "https://raw.githubusercontent.com/plotly/datasets/",
  "master/diabetes.csv"
)
DATA_PATH <- file.path("data", "diabetes.csv")
OUTPUT_DIR <- "results"
PLOT_DIR <- "plots"
RANDOM_SEED <- 2026L
TRAIN_FRACTION <- 0.8

load_diabetes_data <- function(path = DATA_PATH) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)

  if (!file.exists(path)) {
    download.file(DATA_URL, path, mode = "wb", quiet = TRUE)
  }

  data <- read.csv(path, check.names = FALSE)
  names(data) <- tolower(gsub("[^[:alnum:]]", "", names(data)))

  required_columns <- c("glucose", "bloodpressure", "outcome")
  missing_columns <- setdiff(required_columns, names(data))
  if (length(missing_columns) > 0L) {
    stop(
      "Dataset is missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  data <- data[, required_columns]
  data[] <- lapply(data, function(column) {
    suppressWarnings(as.numeric(as.character(column)))
  })

  valid_rows <- complete.cases(data) &
    is.finite(data$glucose) &
    is.finite(data$bloodpressure) &
    data$glucose > 0 &
    data$bloodpressure > 0 &
    data$outcome %in% c(0, 1)
  data <- data[valid_rows, , drop = FALSE]
  data$outcome <- as.integer(data$outcome)

  if (nrow(data) == 0L || length(unique(data$outcome)) != 2L) {
    stop("Dataset must contain valid observations for both outcome classes.",
         call. = FALSE)
  }

  data
}

stratified_split <- function(data, train_fraction, seed) {
  set.seed(seed)
  training_rows <- unlist(lapply(split(seq_len(nrow(data)), data$outcome), function(rows) {
    if (length(rows) < 2L) {
      stop("Each outcome class needs at least two observations.", call. = FALSE)
    }
    sample(rows, size = floor(length(rows) * train_fraction))
  }), use.names = FALSE)

  list(
    train = data[training_rows, , drop = FALSE],
    test = data[-training_rows, , drop = FALSE]
  )
}

binary_metrics <- function(truth, probability, threshold) {
  predicted <- as.integer(probability >= threshold)
  true_positive <- sum(truth == 1L & predicted == 1L)
  true_negative <- sum(truth == 0L & predicted == 0L)
  false_positive <- sum(truth == 0L & predicted == 1L)
  false_negative <- sum(truth == 1L & predicted == 0L)

  sensitivity <- if (true_positive + false_negative == 0L) {
    NA_real_
  } else {
    true_positive / (true_positive + false_negative)
  }
  specificity <- if (true_negative + false_positive == 0L) {
    NA_real_
  } else {
    true_negative / (true_negative + false_positive)
  }
  precision <- if (true_positive + false_positive == 0L) {
    NA_real_
  } else {
    true_positive / (true_positive + false_positive)
  }

  c(
    threshold = threshold,
    accuracy = mean(predicted == truth),
    sensitivity = sensitivity,
    specificity = specificity,
    precision = precision,
    balanced_accuracy = mean(c(sensitivity, specificity), na.rm = TRUE),
    roc_auc = rank_auc(truth, probability)
  )
}

rank_auc <- function(truth, probability) {
  positive_count <- sum(truth == 1L)
  negative_count <- sum(truth == 0L)
  if (positive_count == 0L || negative_count == 0L) {
    return(NA_real_)
  }

  positive_ranks <- rank(probability, ties.method = "average")[truth == 1L]
  (sum(positive_ranks) - positive_count * (positive_count + 1) / 2) /
    (positive_count * negative_count)
}

youden_threshold <- function(truth, probability) {
  thresholds <- sort(unique(c(0, probability, 1)))
  scores <- vapply(thresholds, function(threshold) {
    metrics <- binary_metrics(truth, probability, threshold)
    metrics[["sensitivity"]] + metrics[["specificity"]] - 1
  }, numeric(1))

  thresholds[which.max(scores)]
}

roc_coordinates <- function(truth, probability) {
  thresholds <- sort(unique(c(0, probability, 1)), decreasing = TRUE)
  points <- lapply(thresholds, function(threshold) {
    metrics <- binary_metrics(truth, probability, threshold)
    c(fpr = 1 - metrics[["specificity"]], tpr = metrics[["sensitivity"]])
  })
  as.data.frame(do.call(rbind, points))
}

save_roc_plot <- function(test, predictions) {
  colors <- c("#2563EB", "#DC2626")
  model_names <- names(predictions)
  plot(
    NA,
    xlim = c(0, 1),
    ylim = c(0, 1),
    xlab = "False positive rate",
    ylab = "True positive rate",
    main = "Held-out ROC curves",
    asp = 1
  )
  abline(a = 0, b = 1, lty = 2, col = "grey65")

  for (index in seq_along(predictions)) {
    points <- roc_coordinates(test$outcome, predictions[[index]])
    lines(points$fpr, points$tpr, col = colors[[index]], lwd = 2)
  }

  legend(
    "bottomright",
    legend = model_names,
    col = colors,
    lwd = 2,
    bty = "n"
  )
}

save_probability_plot <- function(model, training) {
  glucose_range <- seq(
    min(training$glucose),
    max(training$glucose),
    length.out = 200
  )
  curve_data <- data.frame(glucose = glucose_range)
  curve_data$probability <- predict(model, newdata = curve_data, type = "response")

  plot(
    curve_data$glucose,
    curve_data$probability,
    type = "l",
    lwd = 2,
    col = "#2563EB",
    ylim = c(0, 1),
    xlab = "Glucose",
    ylab = "Estimated probability",
    main = "Glucose-only logistic regression"
  )
  points(
    training$glucose,
    jitter(training$outcome, amount = 0.04),
    pch = 16,
    cex = 0.55,
    col = grDevices::adjustcolor("grey30", alpha.f = 0.35)
  )
}

main <- function() {
  data <- load_diabetes_data()
  split <- stratified_split(data, TRAIN_FRACTION, RANDOM_SEED)
  train <- split$train
  test <- split$test

  models <- list(
    "Glucose only" = glm(
      outcome ~ glucose,
      data = train,
      family = binomial(link = "logit")
    ),
    "Glucose + blood pressure" = glm(
      outcome ~ glucose + bloodpressure,
      data = train,
      family = binomial(link = "logit")
    )
  )

  train_predictions <- lapply(models, predict, newdata = train, type = "response")
  test_predictions <- lapply(models, predict, newdata = test, type = "response")
  thresholds <- mapply(
    youden_threshold,
    lapply(train_predictions, function(probability) train$outcome),
    train_predictions
  )

  performance <- do.call(rbind, lapply(seq_along(models), function(index) {
    metrics <- binary_metrics(
      test$outcome,
      test_predictions[[index]],
      thresholds[[index]]
    )
    data.frame(
      model = names(models)[[index]],
      test_n = nrow(test),
      as.list(metrics),
      row.names = NULL,
      check.names = FALSE
    )
  }))

  coefficients <- do.call(rbind, lapply(seq_along(models), function(index) {
    summary_table <- coef(summary(models[[index]]))
    data.frame(
      model = names(models)[[index]],
      term = rownames(summary_table),
      estimate = summary_table[, "Estimate"],
      standard_error = summary_table[, "Std. Error"],
      z_value = summary_table[, "z value"],
      p_value = summary_table[, "Pr(>|z|)"],
      row.names = NULL,
      check.names = FALSE
    )
  }))

  dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
  dir.create(PLOT_DIR, recursive = TRUE, showWarnings = FALSE)
  write.csv(performance, file.path(OUTPUT_DIR, "test_metrics.csv"), row.names = FALSE)
  write.csv(
    coefficients,
    file.path(OUTPUT_DIR, "model_coefficients.csv"),
    row.names = FALSE
  )

  grDevices::png(file.path(PLOT_DIR, "roc_curves.png"), width = 900, height = 700)
  save_roc_plot(test, test_predictions)
  grDevices::dev.off()

  grDevices::png(
    file.path(PLOT_DIR, "glucose_probability.png"),
    width = 900,
    height = 700
  )
  save_probability_plot(models[[1]], train)
  grDevices::dev.off()

  cat("Valid observations:", nrow(data), "\n")
  cat("Training observations:", nrow(train), "\n")
  cat("Held-out test observations:", nrow(test), "\n\n")
  print(performance, row.names = FALSE, digits = 3)
  cat("\nMetrics written to:", OUTPUT_DIR, "\n")
  cat("Plots written to:", PLOT_DIR, "\n")
}

if (sys.nframe() == 0L) {
  main()
}
