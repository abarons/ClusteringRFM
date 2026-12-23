# Assegna i clienti a un modello RFM addestrato in precedenza.

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_arg) != 1L) {
  stop("Impossibile determinare il percorso dello script.", call. = FALSE)
}
script_path <- normalizePath(sub("^--file=", "", script_arg), winslash = "/", mustWork = TRUE)
project_dir <- dirname(script_path)
source(file.path(project_dir, "R", "rfm_clustering.R"))

default_options <- list(
  input = file.path(project_dir, "input", "rfm_input.csv"),
  model = file.path(project_dir, "output", "rfm_model_transformed.rds"),
  output = file.path(project_dir, "output", "rfm_predictions.csv")
)
args <- commandArgs(trailingOnly = TRUE)
if (identical(args, "--help")) {
  cat(
    "Uso: Rscript Clustering/predict_clustering.R [--input FILE]",
    "[--model FILE] [--output FILE]\n"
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

if (!file.exists(options$model)) {
  stop(sprintf("Modello RFM non trovato: %s", options$model), call. = FALSE)
}
model <- readRDS(options$model)
predictions <- predict_rfm_assignments(read_rfm_input(options$input), model)
output_dir <- dirname(options$output)
if (!dir.exists(output_dir) &&
    !dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)) {
  stop(sprintf("Impossibile creare la cartella di output: %s", output_dir), call. = FALSE)
}
utils::write.csv(predictions, options$output, row.names = FALSE)
cat(sprintf("Salvate %d assegnazioni in %s\n", nrow(predictions), options$output))
