# Test essenziali del preprocessing, dei modelli e dell'assegnazione RFM.

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
test_path <- normalizePath(sub("^--file=", "", script_arg), winslash = "/", mustWork = TRUE)
project_dir <- dirname(dirname(test_path))
source(file.path(project_dir, "R", "rfm_clustering.R"))

expect_error <- function(expression) {
  failed <- tryCatch({
    force(expression)
    FALSE
  }, error = function(error) TRUE)
  stopifnot(failed)
}

test_data <- data.frame(
  CustomerID = sprintf("C%03d", seq_len(90L)),
  Recency = rep(c(1, 5, 15, 30), length.out = 90L) + (seq_len(90L) %% 3L),
  Frequency = rep(c(1, 4, 12, 40, 100), length.out = 90L) + (seq_len(90L) %% 4L),
  Monetary = rep(c(150, 600, 1500, 7000, 25000), length.out = 90L) +
    (seq_len(90L) * 2),
  stringsAsFactors = FALSE
)

scores <- score_rfm(data.frame(
  CustomerID = c("low", "high"),
  Recency = c(0, 30),
  Frequency = c(0, 200),
  Monetary = c(0, 30000)
))
stopifnot(
  identical(scores$Recency_Score, c(8L, 1L)),
  identical(scores$Frequency_Score, c(1L, 8L)),
  identical(scores$Monetary_Score, c(1L, 8L))
)
expect_error(validate_cluster_count(2.5))

fitted <- fit_rfm_models(
  test_data,
  clusters = 3L,
  seed = 41L,
  trim_outliers = FALSE
)
stopifnot(
  identical(names(fitted$models), c("transformed", "scores")),
  nrow(fitted$models$transformed$assignments) == nrow(test_data),
  all(fitted$models$transformed$assignments$Assignments %in% 0:2),
  nrow(fitted$models$scores$profiles) == 3L
)

predictions <- predict_rfm_assignments(test_data, fitted$models$transformed$model)
stopifnot(
  identical(
    predictions$Assignments,
    fitted$models$transformed$assignments$Assignments
  )
)
single_prediction <- predict_rfm_assignments(
  test_data[1L, , drop = FALSE],
  fitted$models$transformed$model
)
stopifnot(nrow(single_prediction) == 1L)

cat("Test clustering RFM completati.\n")
