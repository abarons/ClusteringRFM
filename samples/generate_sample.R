# Genera un dataset RFM sintetico, riproducibile e privo di dati personali.

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
if (length(script_arg) != 1L) {
  stop("Impossibile determinare il percorso dello script.", call. = FALSE)
}
samples_dir <- dirname(normalizePath(
  sub("^--file=", "", script_arg),
  winslash = "/",
  mustWork = TRUE
))

set.seed(20261223)
customer_count <- 360L
segment <- rep(seq_len(3L), each = customer_count / 3L)
data <- data.frame(
  CustomerID = sprintf("SAMPLE_%04d", seq_len(customer_count)),
  Recency = round(pmax(0, stats::rnorm(
    customer_count,
    mean = c(7, 55, 155)[segment],
    sd = c(5, 24, 48)[segment]
  ))),
  Frequency = pmax(1L, stats::rpois(
    customer_count,
    lambda = c(20, 8, 2.5)[segment]
  )),
  Monetary = round(pmax(1, stats::rgamma(
    customer_count,
    shape = 2.5,
    scale = c(520, 250, 85)[segment]
  )), 2L),
  stringsAsFactors = FALSE
)

utils::write.csv(
  data,
  file.path(samples_dir, "rfm_sample.csv"),
  row.names = FALSE
)
cat(sprintf("Creato il CSV sintetico con %d clienti.\n", nrow(data)))
