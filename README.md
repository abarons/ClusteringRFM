# Clustering RFM

This repository contains a complete port, written entirely with GPT-6 Luna, of my original R-based project customer segmentation workflow using RFM
metrics (`Recency`, `Frequency`, and `Monetary`) and `CustomerID`, from my time as a Junior Data Scientist.
It supports two clustering variants, silhouette diagnostics, outlier filtering, prediction
for new customers, and a Shiny interface for exploring and exporting results.
Code comments are in Italian; CSV files retain column names compatible with
historical outputs.

The module uses `cluster` for silhouette diagnostics and `shiny` with `bslib`
for the interface. Install the dependencies once:

```r
install.packages(c("cluster", "shiny", "bslib"))
```

## Example

![image info](./screenshots/Capture.PNG)

## Input

The default file is `Clustering/input/rfm_input.csv`. It must contain one row
per customer, a unique `CustomerID`, and non-negative numeric values for the
three metrics. Copy the template and add your data:

```powershell
Copy-Item Clustering/input/rfm_input.example.csv Clustering/input/rfm_input.csv
```

## Running

From the project root:

```powershell
Rscript Clustering/run_clustering.R
Rscript Clustering/run_clustering.R --input "Clustering\input\rfm_input.csv" --clusters 8
```

If `Rscript` is not in your `PATH`, use the executable path provided by your R
installation.

The process computes both variants:

- `transformed`: applies `log1p` and standardization to the raw metrics;
- `scores`: uses RFM bands defined in the module; Recency is scored in reverse,
  while Frequency and Monetary are scored in ascending order.

For both variants, the default number of clusters is 8, and silhouette scores
are calculated on a reproducible sample for k values from 2 to 10. Outputs are
saved in `Clustering/output/`: cluster assignments (numbered from 0, as in the
historical output), profiles, diagnostics, and a serialized RDS model. Outlier
filtering is enabled by default and applies the historical thresholds:
Frequency below the 99.9th percentile and Monetary between the 4.5th and
99.9th percentiles. Excluded rows are listed in `rfm_outliers_excluded.csv`;
disable the filter with `--trim-outliers false`.

To assign new customers using an already-trained model:

```powershell
Rscript Clustering/predict_clustering.R --input "Clustering\input\nuovi_clienti.csv" --model "Clustering\output\rfm_model_transformed.rds" --output "Clustering\output\predizioni.csv"
```

## Tests

```powershell
Rscript Clustering/tests/test_clustering.R
```

## Front end

The Shiny app includes CSV upload, synthetic dataset selection, and clustering
parameters. Its compact interface separates the summary, diagnostics, and
downloads into tabs; the complete table can be downloaded as a CSV.

```powershell
Rscript Clustering/samples/generate_sample.R
Rscript -e "shiny::runApp('Clustering')"
```

The generator creates `Clustering/samples/rfm_sample.csv` with 360 synthetic
customers. To launch the app without regenerating the file, use the **Use
sample dataset** button in the interface.
