# Funzioni per preparare, addestrare e applicare i modelli di clustering RFM.

rfm_columns <- c("Recency", "Frequency", "Monetary")

validate_cluster_count <- function(clusters) {
  if (!is.numeric(clusters) || length(clusters) != 1L ||
      !is.finite(clusters) || clusters < 2 || clusters != floor(clusters) ||
      clusters > .Machine$integer.max) {
    stop("Il numero di cluster deve essere un intero pari o superiore a 2.", call. = FALSE)
  }
  as.integer(clusters)
}

validate_rfm_data <- function(data) {
  if (!is.data.frame(data)) {
    stop("L'input RFM deve essere un data frame.", call. = FALSE)
  }

  required <- c("CustomerID", rfm_columns)
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns) > 0L) {
    stop(
      sprintf("Colonne RFM mancanti: %s.", paste(missing_columns, collapse = ", ")),
      call. = FALSE
    )
  }
  if (nrow(data) == 0L) {
    stop("Il file RFM non contiene righe di dati.", call. = FALSE)
  }

  data <- data[, required, drop = FALSE]
  data$CustomerID <- trimws(as.character(data$CustomerID))
  if (anyNA(data$CustomerID) || any(!nzchar(data$CustomerID))) {
    stop("CustomerID contiene valori mancanti o vuoti.", call. = FALSE)
  }
  if (anyDuplicated(data$CustomerID)) {
    stop("CustomerID deve essere univoco: sono presenti clienti duplicati.", call. = FALSE)
  }

  for (column in rfm_columns) {
    original <- data[[column]]
    numeric_value <- suppressWarnings(as.numeric(as.character(original)))
    invalid <- is.na(numeric_value) | !is.finite(numeric_value)
    if (any(invalid)) {
      stop(
        sprintf("%s contiene valori mancanti o non numerici.", column),
        call. = FALSE
      )
    }
    if (any(numeric_value < 0)) {
      stop(sprintf("%s non puo' contenere valori negativi.", column), call. = FALSE)
    }
    data[[column]] <- numeric_value
  }

  data
}

read_rfm_input <- function(path) {
  if (!file.exists(path)) {
    stop(sprintf("File di input RFM non trovato: %s", path), call. = FALSE)
  }
  data <- utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    na.strings = c("", "NA")
  )
  validate_rfm_data(data)
}

filter_rfm_outliers <- function(data, trim_outliers = TRUE) {
  if (!isTRUE(trim_outliers)) {
    return(list(kept = data, excluded = data[FALSE, , drop = FALSE]))
  }

  # Mantiene le soglie storiche: elimina la coda bassa Monetary e le code alte
  # di Frequency e Monetary, senza scartare i valori uguali ai quantili limite.
  frequency_limit <- stats::quantile(data$Frequency, 0.999, names = FALSE)
  monetary_limits <- stats::quantile(
    data$Monetary,
    c(0.045, 0.999),
    names = FALSE
  )
  keep <- data$Frequency <= frequency_limit &
    data$Monetary >= monetary_limits[[1L]] &
    data$Monetary <= monetary_limits[[2L]]

  if (!any(keep)) {
    stop("Il filtro dei valori estremi ha rimosso tutti i clienti.", call. = FALSE)
  }
  list(
    kept = data[keep, , drop = FALSE],
    excluded = data[!keep, , drop = FALSE]
  )
}

score_rfm <- function(data) {
  data <- validate_rfm_data(data)

  # Recency ha punteggio inverso; Frequency e Monetary premiano i valori alti.
  recency <- cut(
    data$Recency,
    breaks = c(-Inf, 2, 4, 6, 12, 18, 22, 26, Inf),
    labels = 8:1,
    include.lowest = TRUE
  )
  frequency <- cut(
    data$Frequency,
    breaks = c(-Inf, 2, 5, 15, 25, 50, 75, 150, Inf),
    labels = 1:8,
    include.lowest = TRUE
  )
  monetary <- cut(
    data$Monetary,
    breaks = c(-Inf, 400, 700, 1000, 3000, 5000, 15000, 20000, Inf),
    labels = 1:8,
    include.lowest = TRUE
  )

  data.frame(
    Recency_Score = as.integer(as.character(recency)),
    Frequency_Score = as.integer(as.character(frequency)),
    Monetary_Score = as.integer(as.character(monetary))
  )
}

rfm_feature_values <- function(data, variant) {
  if (identical(variant, "transformed")) {
    values <- log1p(as.matrix(data[, rfm_columns, drop = FALSE]))
    colnames(values) <- paste0("log1p_", rfm_columns)
    return(values)
  }
  if (identical(variant, "scores")) {
    return(as.matrix(score_rfm(data)))
  }
  stop("Variante RFM non riconosciuta.", call. = FALSE)
}

prepare_rfm_features <- function(data, variant) {
  values <- rfm_feature_values(data, variant)
  deviations <- apply(values, 2L, stats::sd)
  active <- is.finite(deviations) & deviations > 0
  if (!any(active)) {
    stop(
      sprintf("La variante '%s' non ha variabili con varianza utile.", variant),
      call. = FALSE
    )
  }

  values <- values[, active, drop = FALSE]
  center <- colMeans(values)
  feature_scale <- apply(values, 2L, stats::sd)
  scaled <- sweep(sweep(values, 2L, center, "-"), 2L, feature_scale, "/")

  list(
    values = scaled,
    feature_names = colnames(values),
    center = center,
    scale = feature_scale
  )
}

evaluate_rfm_k <- function(features, seed, max_sample = 2000L) {
  if (!requireNamespace("cluster", quietly = TRUE)) {
    stop("Per calcolare la silhouette installare il pacchetto 'cluster'.", call. = FALSE)
  }

  set.seed(seed)
  sample_index <- if (nrow(features) > max_sample) {
    sample.int(nrow(features), max_sample)
  } else {
    seq_len(nrow(features))
  }
  sample_features <- features[sample_index, , drop = FALSE]
  max_k <- min(10L, nrow(sample_features) - 1L, nrow(unique(as.data.frame(sample_features))))
  if (max_k < 2L) {
    return(data.frame(K = integer(), TotalWithinSS = numeric(), MeanSilhouette = numeric()))
  }

  rows <- lapply(2L:max_k, function(candidate_k) {
    candidate <- stats::kmeans(
      sample_features,
      centers = candidate_k,
      iter.max = 100,
      nstart = 10
    )
    silhouette <- cluster::silhouette(candidate$cluster, stats::dist(sample_features))
    data.frame(
      K = candidate_k,
      TotalWithinSS = candidate$tot.withinss,
      MeanSilhouette = mean(silhouette[, "sil_width"])
    )
  })
  do.call(rbind, rows)
}

cluster_rfm_variant <- function(data, variant, clusters = 8L, seed = 73052L) {
  clusters <- validate_cluster_count(clusters)
  data <- validate_rfm_data(data)
  if (nrow(data) <= clusters) {
    stop("Servono piu' clienti del numero di cluster richiesto.", call. = FALSE)
  }

  prepared <- prepare_rfm_features(data, variant)
  distinct_rows <- nrow(unique(as.data.frame(prepared$values)))
  if (distinct_rows < clusters) {
    stop(
      sprintf("La variante '%s' ha meno punti distinti dei cluster richiesti.", variant),
      call. = FALSE
    )
  }

  set.seed(seed)
  fitted <- stats::kmeans(
    prepared$values,
    centers = clusters,
    iter.max = 100,
    nstart = 25
  )

  assignments <- data.frame(
    CustomerID = data$CustomerID,
    Assignments = as.integer(fitted$cluster - 1L),
    stringsAsFactors = FALSE
  )
  if (identical(variant, "scores")) {
    scores <- score_rfm(data)
    assignments <- cbind(
      assignments[, "CustomerID", drop = FALSE],
      scores,
      Assignments = as.integer(fitted$cluster - 1L)
    )
  }

  profiles <- do.call(rbind, lapply(seq_len(clusters), function(cluster_id) {
    members <- data[fitted$cluster == cluster_id, rfm_columns, drop = FALSE]
    data.frame(
      Assignments = cluster_id - 1L,
      Customers = nrow(members),
      Recency_Mean = mean(members$Recency),
      Recency_Median = stats::median(members$Recency),
      Frequency_Mean = mean(members$Frequency),
      Frequency_Median = stats::median(members$Frequency),
      Monetary_Mean = mean(members$Monetary),
      Monetary_Median = stats::median(members$Monetary)
    )
  }))

  list(
    variant = variant,
    assignments = assignments,
    profiles = profiles,
    diagnostics = evaluate_rfm_k(prepared$values, seed + 1L),
    model = list(
      algorithm = "kmeans",
      variant = variant,
      k = clusters,
      seed = seed,
      feature_names = prepared$feature_names,
      feature_center = prepared$center,
      feature_scale = prepared$scale,
      centers = fitted$centers,
      fitted = fitted
    )
  )
}

fit_rfm_models <- function(data, clusters = 8L, seed = 73052L, trim_outliers = TRUE) {
  clusters <- validate_cluster_count(clusters)
  if (!is.logical(trim_outliers) || length(trim_outliers) != 1L || is.na(trim_outliers)) {
    stop("trim_outliers deve essere TRUE o FALSE.", call. = FALSE)
  }
  data <- validate_rfm_data(data)
  filtered <- filter_rfm_outliers(data, trim_outliers)
  if (nrow(filtered$kept) <= clusters) {
    stop("Dopo la preparazione non restano abbastanza clienti per il clustering.", call. = FALSE)
  }

  variants <- c("transformed", "scores")
  models <- lapply(seq_along(variants), function(index) {
    cluster_rfm_variant(
      filtered$kept,
      variant = variants[[index]],
      clusters = clusters,
      seed = seed + index - 1L
    )
  })
  names(models) <- variants

  list(
    training_data = filtered$kept,
    excluded_rows = filtered$excluded,
    models = models
  )
}

predict_rfm_assignments <- function(data, model) {
  data <- validate_rfm_data(data)
  if (!is.list(model) || !identical(model$algorithm, "kmeans") ||
      is.null(model$feature_names) || is.null(model$centers)) {
    stop("Il file del modello RFM non contiene un modello k-means valido.", call. = FALSE)
  }

  values <- rfm_feature_values(data, model$variant)
  values <- values[, model$feature_names, drop = FALSE]
  scaled <- sweep(
    sweep(values, 2L, model$feature_center, "-"),
    2L,
    model$feature_scale,
    "/"
  )
  squared_distances <- vapply(seq_len(nrow(model$centers)), function(index) {
    rowSums(sweep(scaled, 2L, model$centers[index, ], "-")^2)
  }, numeric(nrow(scaled)))
  squared_distances <- matrix(
    as.numeric(squared_distances),
    nrow = nrow(scaled),
    ncol = nrow(model$centers)
  )
  cluster_id <- max.col(-squared_distances, ties.method = "first") - 1L

  result <- data.frame(
    CustomerID = data$CustomerID,
    Assignments = as.integer(cluster_id),
    stringsAsFactors = FALSE
  )
  if (identical(model$variant, "scores")) {
    result <- cbind(
      result[, "CustomerID", drop = FALSE],
      score_rfm(data),
      Assignments = as.integer(cluster_id)
    )
  }
  result
}
