# Interfaccia Shiny per addestrare, esplorare e scaricare i cluster RFM.

if (!requireNamespace("shiny", quietly = TRUE) ||
    !requireNamespace("bslib", quietly = TRUE)) {
  stop("Installare i pacchetti 'shiny' e 'bslib' per avviare questa app.", call. = FALSE)
}

app_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(app_dir, "R", "rfm_clustering.R"), local = TRUE)
sample_path <- file.path(app_dir, "samples", "rfm_sample.csv")
options(shiny.maxRequestSize = 25 * 1024^2)

theme <- bslib::bs_theme(
  version = 5,
  bootswatch = "minty",
  primary = "#315C72"
)

ui <- bslib::page_sidebar(
  title = "Clustering RFM",
  theme = theme,
  fillable = FALSE,
  sidebar = bslib::sidebar(
    width = 340,
    shiny::h5("Dataset"),
    shiny::fileInput(
      "rfm_file",
      "Carica un CSV RFM",
      accept = ".csv"
    ),
    shiny::actionButton(
      "load_sample",
      "Usa il dataset di esempio",
      class = "btn btn-outline-primary w-100"
    ),
    shiny::uiOutput("input_status"),
    shiny::hr(),
    shiny::numericInput("clusters", "Numero di cluster", value = 8, min = 2, step = 1),
    shiny::checkboxInput(
      "trim_outliers",
      "Applica il filtro storico degli outlier",
      value = TRUE
    ),
    shiny::selectInput(
      "variant",
      "Vista del modello",
      choices = c(
        "Metriche logaritmiche" = "transformed",
        "Score RFM" = "scores"
      )
    ),
    shiny::actionButton(
      "run_clustering",
      "Calcola i cluster",
      class = "btn btn-primary w-100"
    ),
    shiny::p(
      class = "small text-muted mt-3",
      "Il CSV deve contenere CustomerID, Recency, Frequency e Monetary."
    )
  ),
  shiny::tags$head(shiny::tags$style(htmltools::HTML("
    body { background: #f5f8fa; }
    .bslib-sidebar-layout > .sidebar { border-right: 1px solid #e4ebef; }
    .metric-card { min-width: 0; }
    .metric-card .card-body {
      display: flex;
      flex-direction: row;
      align-items: center;
      justify-content: space-between;
      gap: .4rem;
      min-height: 0;
      padding: .35rem .65rem;
    }
    .metric-label { color: #5b6b73; font-size: .9rem; }
    .metric-value { font-size: 1.5rem; line-height: 1.2; font-weight: 700; color: #315c72; }
    .card-body { min-width: 0; }
    .table { font-size: .85rem; }
    .table > :not(caption) > * > * { padding: .35rem .45rem; }
    .app-note { color: #5b6b73; }
    @media (max-width: 767px) {
      .metric-card .card-body { padding: .35rem .55rem; }
      .metric-value { font-size: 1.25rem; }
    }
    @media (max-height: 600px) {
      .shiny-plot-output { height: 135px !important; }
    }
  "))),
  bslib::layout_columns(
    col_widths = c(4, 4, 4),
    row_heights = "auto",
    gap = "0.75rem",
    fill = FALSE,
    fillable = FALSE,
    bslib::card(
      fill = FALSE,
      class = "metric-card",
      shiny::div(class = "metric-label", "Clienti analizzati"),
      shiny::div(class = "metric-value", shiny::textOutput("customer_count"))
    ),
    bslib::card(
      fill = FALSE,
      class = "metric-card",
      shiny::div(class = "metric-label", "Cluster"),
      shiny::div(class = "metric-value", shiny::textOutput("cluster_count"))
    ),
    bslib::card(
      fill = FALSE,
      class = "metric-card",
      shiny::div(class = "metric-label", "Clienti esclusi"),
      shiny::div(class = "metric-value", shiny::textOutput("excluded_count"))
    )
  ),
  bslib::navset_card_tab(
    id = "results_tab",
    bslib::nav_panel(
      "Cluster",
      bslib::card(
        fill = FALSE,
        bslib::card_header("Distribuzione Recency-Monetary"),
        shiny::plotOutput("cluster_plot", height = "210px")
      )
    ),
    bslib::nav_panel(
      "Profili",
      bslib::card(
        fill = FALSE,
        bslib::card_header("Profili sintetici dei cluster"),
        shiny::tableOutput("cluster_profiles")
      )
    ),
    bslib::nav_panel(
      "Diagnostica",
      bslib::card(
        fill = FALSE,
        bslib::card_header("Confronto dei valori di k"),
        shiny::tableOutput("cluster_diagnostics")
      )
    ),
    bslib::nav_panel(
      "Esporta",
      bslib::card(
        fill = FALSE,
        bslib::card_header("Scarica i risultati"),
        shiny::p(
          class = "app-note",
          "Le assegnazioni includono il CustomerID e il numero di cluster."
        ),
        shiny::downloadButton(
          "download_assignments",
          "Scarica assegnazioni CSV",
          class = "btn btn-success"
        ),
        shiny::downloadButton(
          "download_profiles",
          "Scarica profili CSV",
          class = "btn btn-outline-secondary ms-2"
        )
      ),
    )
  )
)

server <- function(input, output, session) {
  loaded_data <- shiny::reactiveVal(NULL)
  source_label <- shiny::reactiveVal("Carica un file o scegli il dataset di esempio.")
  analysis <- shiny::reactiveVal(NULL)

  # Valida i file in un solo punto e mostra all'utente gli errori di formato.
  load_data <- function(path, label) {
    analysis(NULL)
    tryCatch({
      data <- read_rfm_input(path)
      loaded_data(data)
      source_label(sprintf("%s - %s clienti", label, nrow(data)))
      shiny::showNotification("Dataset RFM caricato e validato.", type = "message")
    }, error = function(error) {
      loaded_data(NULL)
      source_label("Caricamento non riuscito.")
      shiny::showNotification(
        conditionMessage(error),
        type = "error",
        duration = NULL
      )
    })
  }

  shiny::observeEvent(input$rfm_file, {
    shiny::req(input$rfm_file$datapath)
    load_data(input$rfm_file$datapath, input$rfm_file$name)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$load_sample, {
    load_data(sample_path, "Dataset sintetico")
  })

  output$input_status <- shiny::renderUI({
    shiny::tags$p(class = "small text-muted mt-2", source_label())
  })

  # Evita di mostrare risultati vecchi quando cambiano input o parametri.
  shiny::observeEvent(list(input$clusters, input$trim_outliers), {
    analysis(NULL)
  }, ignoreInit = TRUE)

  # I due modelli vengono calcolati solo quando l'utente preme il pulsante.
  shiny::observeEvent(input$run_clustering, {
    data <- loaded_data()
    if (is.null(data)) {
      shiny::showNotification("Carica prima un dataset RFM.", type = "warning")
      analysis(NULL)
      return()
    }

    result <- tryCatch(
      shiny::withProgress(message = "Calcolo dei cluster...", value = 0, {
        shiny::incProgress(0.1, detail = "Preparazione delle metriche")
        result <- fit_rfm_models(
          data,
          clusters = input$clusters,
          trim_outliers = input$trim_outliers
        )
        shiny::incProgress(0.9, detail = "Modelli e diagnostica completati")
        result
      }),
      error = function(error) {
        shiny::showNotification(
          conditionMessage(error),
          type = "error",
          duration = NULL
        )
        NULL
      }
    )
    analysis(result)
  }, ignoreInit = TRUE)

  output$customer_count <- shiny::renderText({
    result <- analysis()
    shiny::req(result)
    format(nrow(result$training_data), big.mark = ",")
  })
  output$cluster_count <- shiny::renderText({
    result <- analysis()
    shiny::req(result)
    result$models[[input$variant]]$model$k
  })
  output$excluded_count <- shiny::renderText({
    result <- analysis()
    shiny::req(result)
    format(nrow(result$excluded_rows), big.mark = ",")
  })
  output$cluster_profiles <- shiny::renderTable({
    result <- analysis()
    shiny::req(result)
    profiles <- result$models[[input$variant]]$profiles
    profiles[, c(
      "Assignments",
      "Customers",
      "Recency_Median",
      "Frequency_Median",
      "Monetary_Median"
    ), drop = FALSE]
  }, rownames = FALSE, digits = 2, striped = TRUE)
  output$cluster_diagnostics <- shiny::renderTable({
    result <- analysis()
    shiny::req(result)
    result$models[[input$variant]]$diagnostics
  }, rownames = FALSE, digits = 3, striped = TRUE)
  output$cluster_plot <- shiny::renderPlot({
    result <- analysis()
    shiny::req(result)
    shiny::req(
      is.numeric(session$clientData$output_cluster_plot_width),
      session$clientData$output_cluster_plot_width > 100
    )
    assignments <- result$models[[input$variant]]$assignments$Assignments
    data <- result$training_data
    if (nrow(data) > 5000L) {
      set.seed(2026)
      selected <- sample.int(nrow(data), 5000L)
      data <- data[selected, , drop = FALSE]
      assignments <- assignments[selected]
    }

    palette <- grDevices::hcl.colors(max(assignments) + 1L, "Dark 3")
    # Riduce i margini per mantenere leggibili i grafici anche nei pannelli bassi.
    graphics::par(
      mar = c(2.5, 2.8, 1.8, 0.8),
      mgp = c(1.5, 0.4, 0),
      cex.axis = 0.75,
      cex.lab = 0.8
    )
    graphics::plot(
      data$Recency,
      data$Monetary,
      col = palette[assignments + 1L],
      pch = 19,
      cex = 0.7,
      xlab = "Recency",
      ylab = "Monetary",
      main = "Distribuzione dei clienti",
      cex.main = 0.95
    )
    graphics::legend(
      "topright",
      legend = paste("Cluster", sort(unique(assignments))),
      col = palette[sort(unique(assignments)) + 1L],
      pch = 19,
      bty = "n",
      cex = 0.8
    )
  }, res = 96, execOnResize = TRUE)
  output$download_assignments <- shiny::downloadHandler(
    filename = function() paste0("rfm_assignments_", input$variant, ".csv"),
    content = function(file) {
      result <- analysis()
      shiny::req(result)
      utils::write.csv(
        result$models[[input$variant]]$assignments,
        file,
        row.names = FALSE
      )
    }
  )
  output$download_profiles <- shiny::downloadHandler(
    filename = function() paste0("rfm_profiles_", input$variant, ".csv"),
    content = function(file) {
      result <- analysis()
      shiny::req(result)
      utils::write.csv(
        result$models[[input$variant]]$profiles,
        file,
        row.names = FALSE
      )
    }
  )
}

shiny::shinyApp(ui = ui, server = server)
