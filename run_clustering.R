# Esegue entrambe le varianti del clustering RFM e salva risultati e modelli.

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_arg) != 1L) {
  stop("Impossibile determinare il percorso dello script.", call. = FALSE)
}
script_path <- normalizePath(sub("^--file=", "", script_arg), winslash = "/", mustWork = TRUE)
project_dir <- dirname(script_path)
source(file.path(project_dir, "R", "rfm_clustering.R"))

default_options <- list(
  input = file.path(project_dir, "input", "rfm_input.csv"),
  `output-dir` = file.path(project_dir, "output"),
  clusters = "8",
  seed = "73052",
  `trim-outliers` = "true"
)

args <- commandArgs(trailingOnly = TRUE)
if (identical(args, "--help")) {
  cat(
    "Uso: Rscript Clustering/run_clustering.R [--input FILE] [--output-dir DIR]",
    "[--clusters N] [--seed N] [--trim-outliers true|false]\n"
  )
  quit(status = 0L)
}
if (length(args) %% 2L != 0L) {
  stop("Ogni opzione deve avere un valore; usare --help per la sintassi.", call. = FALSE)
}

options <- default_options
if (length(args) > 0L) {
  seen_options <- character()
  for (index in seq(1L, length(args), by = 2L)) {
    key <- sub("^--", "", args[[index]])
    if (!startsWith(args[[index]], "--") || !key %in% names(default_options)) {
      stop(sprintf("Opzione non riconosciuta: %s", args[[index]]), call. = FALSE)
    }
    if (key %in% seen_options) {
      stop(sprintf("Opzione specificata piu' volte: --%s", key), call. = FALSE)
    }
    seen_options <- c(seen_options, key)
    options[[key]] <- args[[index + 1L]]
  }
}

clusters <- suppressWarnings(as.numeric(options$clusters))
seed <- suppressWarnings(as.numeric(options$seed))
if (is.na(clusters) || !is.finite(clusters) || clusters != floor(clusters) ||
    clusters > .Machine$integer.max || is.na(seed) || !is.finite(seed) ||
    seed != floor(seed) || abs(seed) > .Machine$integer.max) {
  stop("--clusters e --seed devono essere interi.", call. = FALSE)
}
clusters <- as.integer(clusters)
seed <- as.integer(seed)
trim_outliers <- tolower(options[["trim-outliers"]])
if (!trim_outliers %in% c("true", "false")) {
  stop("--trim-outliers accetta solo true o false.", call. = FALSE)
}

rfm_data <- read_rfm_input(options$input)
result <- fit_rfm_models(
  rfm_data,
  clusters = clusters,
  seed = seed,
  trim_outliers = identical(trim_outliers, "true")
)

output_dir <- options[["output-dir"]]
if (!dir.exists(output_dir) &&
    !dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
  stop(sprintf("Impossibile creare la cartella di output: %s", output_dir), call. = FALSE)
}

utils::write.csv(
  result$excluded_rows,
  file.path(output_dir, "rfm_outliers_excluded.csv"),
  row.names = FALSE
)
for (variant in names(result$models)) {
  fitted <- result$models[[variant]]
  utils::write.csv(
    fitted$assignments,
    file.path(output_dir, paste0("rfm_assignments_", variant, ".csv")),
    row.names = FALSE
  )
  utils::write.csv(
    fitted$profiles,
    file.path(output_dir, paste0("rfm_profiles_", variant, ".csv")),
    row.names = FALSE
  )
  utils::write.csv(
    fitted$diagnostics,
    file.path(output_dir, paste0("rfm_diagnostics_", variant, ".csv")),
    row.names = FALSE
  )
  saveRDS(fitted$model, file.path(output_dir, paste0("rfm_model_", variant, ".rds")))
  cat(sprintf(
    "Variante %s: %d clienti, %d cluster; assegnazioni salvate.\n",
    variant,
    nrow(fitted$assignments),
    fitted$model$k
  ))
}
