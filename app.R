# app.R
# Shiny app: Upload two CSVs, run get_loadings/proj/proj_compute,
# show proj3 as text + Projection plot (1D/2D/3D) + Venn plot + Data exploration plots

library(shiny)
library(readr)
library(bslib)
library(dplyr)
library(tidyr)
library(adt)   # provides get_loadings, proj, proj_compute, proj_plot, venn_plot, pair_* plots

ui <- page_fluid(
  title = "Multivariate Cosine Similarity",   # Browser tab title
  theme = bs_theme(version = 5),
  layout_sidebar(
    sidebar = sidebar(
      h4("Multivariate Cosine Similarity", style = "text-align:center; margin: 8px 0 16px;"),
      fileInput("file1", "Choose CSV file 1", accept = ".csv"),
      fileInput("file2", "Choose CSV file 2", accept = ".csv"),
      checkboxInput("numeric_only", "Use numeric columns only (recommended for PCA)", TRUE),
      checkboxInput("drop_na", "Drop rows with any NA before PCA", TRUE),
      numericInput("nrows", "Rows to preview", value = 3, min = 1),
      actionButton("run", "Run PCA + Projection", class = "btn btn-primary"),
      
      hr(),
      h4("Projection plot"),
      selectInput(
        "proj_choice",
        "Choose projection dimension:",
        choices = c(
          "Option 1 — Projection in 1D" = "proj1",
          "Option 2 — Projection in 2D" = "proj2",
          "Option 3 — Projection in 3D" = "proj3"
        ),
        selected = "proj3"
      ),
      
      hr(),
      h4("Data exploration"),
      selectInput(
        "explore_choice",
        "Choose a plot:",
        choices = c(
          "Option 1 — Density plot"  = "density",
          "Option 2 — Scatter plot"  = "scatter",
          "Option 3 — Box plot"      = "box",
          "Option 4 — Violin plot"   = "violin"
        ),
        selected = "density"
      )
    ),
    
    # Previews
    layout_column_wrap(
      width = 1/2,
      card(
        card_header("CSV 1 — Preview"),
        uiOutput("info1"),
        tableOutput("head1")
      ),
      card(
        card_header("CSV 2 — Preview"),
        uiOutput("info2"),
        tableOutput("head2")
      )
    ),
    
    # proj3 text output
    card(
      card_header("Projection result"),
      verbatimTextOutput("proj3_text")
    ),
    
    # NEW: Projection (left) + Venn (right)
    layout_column_wrap(
      width = 1/2,
      card(
        card_header("Projection plot"),
        plotOutput("proj_plot", height = 500)
      ),
      card(
        card_header("Venn plot (from proj3)"),
        plotOutput("venn_plot", height = 500)
      )
    ),
    
    # Data exploration plot
    card(
      card_header("Data exploration"),
      plotOutput("explore_plot", height = 520)
    )
  )
)

server <- function(input, output, session) {
  
  # --- Load uploads ----------------------------------------------------------
  raw1 <- reactive({
    req(input$file1)
    read_csv(input$file1$datapath, show_col_types = FALSE, progress = FALSE)
  })
  raw2 <- reactive({
    req(input$file2)
    read_csv(input$file2$datapath, show_col_types = FALSE, progress = FALSE)
  })
  
  # --- Optional preprocessing (numeric-only + drop NA) ----------------------
  prep_df <- function(df) {
    out <- df
    if (isTRUE(input$numeric_only)) out <- dplyr::select(out, where(is.numeric))
    if (isTRUE(input$drop_na)) out <- tidyr::drop_na(out)
    validate(
      need(ncol(out) > 0, "No columns left after preprocessing. Uncheck 'numeric only' or adjust your data.")
    )
    out
  }
  df1 <- reactive({ req(raw1()); prep_df(raw1()) })
  df2 <- reactive({ req(raw2()); prep_df(raw2()) })
  
  # --- Previews --------------------------------------------------------------
  output$info1 <- renderUI({
    req(raw1()); tags$small(paste0("Loaded ", nrow(raw1()), " rows × ", ncol(raw1()), " columns."))
  })
  output$info2 <- renderUI({
    req(raw2()); tags$small(paste0("Loaded ", nrow(raw2()), " rows × ", ncol(raw2()), " columns."))
  })
  output$head1 <- renderTable(head(raw1(), input$nrows), bordered = TRUE, striped = TRUE, hover = TRUE)
  output$head2 <- renderTable(head(raw2(), input$nrows), bordered = TRUE, striped = TRUE, hover = TRUE)
  
  # --- Storage for computed objects -----------------------------------------
  rv <- reactiveValues(
    # PCs with different dimensions
    d1_PCs1 = NULL, d2_PCs1 = NULL, proj1 = NULL,
    d1_PCs2 = NULL, d2_PCs2 = NULL, proj2 = NULL,
    d1_PCs3 = NULL, d2_PCs3 = NULL, proj3 = NULL,
    run_error = NULL
  )
  
  # --- Compute pipeline on click --------------------------------------------
  observeEvent(input$run, {
    rv$run_error <- NULL
    rv$d1_PCs1 <- rv$d2_PCs1 <- rv$proj1 <- NULL
    rv$d1_PCs2 <- rv$d2_PCs2 <- rv$proj2 <- NULL
    rv$d1_PCs3 <- rv$d2_PCs3 <- rv$proj3 <- NULL
    
    withProgress(message = "Running PCA & projection…", value = 0, {
      # 1D
      incProgress(0.20, detail = "Loadings for df1 (1D)")
      tryCatch({
        validate(need(exists("get_loadings"), "'get_loadings()' not found. Load the package that provides it."))
        rv$d1_PCs1 <- get_loadings(df1(), n_loadings = 1, scree_plot = FALSE)
      }, error = function(e) rv$run_error <- paste("df1 get_loadings (1D) error:", conditionMessage(e)))
      
      incProgress(0.35, detail = "Loadings for df2 (1D)")
      if (is.null(rv$run_error)) tryCatch({
        rv$d2_PCs1 <- get_loadings(df2(), n_loadings = 1, scree_plot = FALSE)
        tmp1 <- proj(rv$d1_PCs1, rv$d2_PCs1)
        rv$proj1 <- proj_compute(tmp1)
      }, error = function(e) rv$run_error <- paste("df2/proj (1D) error:", conditionMessage(e)))
      
      # 2D
      incProgress(0.55, detail = "Loadings for df1 (2D)")
      if (is.null(rv$run_error)) tryCatch({
        rv$d1_PCs2 <- get_loadings(df1(), n_loadings = 2, scree_plot = FALSE)
      }, error = function(e) rv$run_error <- paste("df1 get_loadings (2D) error:", conditionMessage(e)))
      
      incProgress(0.70, detail = "Loadings for df2 (2D)")
      if (is.null(rv$run_error)) tryCatch({
        rv$d2_PCs2 <- get_loadings(df2(), n_loadings = 2, scree_plot = FALSE)
        tmp2 <- proj(rv$d1_PCs2, rv$d2_PCs2)
        rv$proj2 <- proj_compute(tmp2)
      }, error = function(e) rv$run_error <- paste("df2/proj (2D) error:", conditionMessage(e)))
      
      # 3D (your original)
      incProgress(0.90, detail = "Loadings + Projection (3D)")
      if (is.null(rv$run_error)) tryCatch({
        rv$d1_PCs3 <- get_loadings(df1(), n_loadings = 3, scree_plot = FALSE)
        rv$d2_PCs3 <- get_loadings(df2(), n_loadings = 3, scree_plot = FALSE)
        tmp3 <- proj(rv$d1_PCs3, rv$d2_PCs3)
        rv$proj3 <- proj_compute(tmp3)
      }, error = function(e) rv$run_error <- paste("Projection (3D) error:", conditionMessage(e)))
    })
  })
  
  # --- proj3 as TEXT on screen ----------------------------------------------
  output$proj3_text <- renderText({
    if (!is.null(rv$run_error)) return(rv$run_error)
    req(rv$proj3)
    if (is.character(rv$proj3)) {
      paste(rv$proj3, collapse = "\n")
    } else {
      paste(capture.output(print(rv$proj3)), collapse = "\n")
    }
  })
  
  # --- Projection plot -------------------------------------------------------
  output$proj_plot <- renderPlot({
    if (!is.null(rv$run_error)) {
      validate(need(FALSE, rv$run_error))
    }
    validate(need(exists("proj_plot"), "'proj_plot()' not found. Is the 'adt' package loaded?"))
    
    choice <- input$proj_choice
    if (choice == "proj1") {
      req(rv$proj1)
      proj_plot(
        rv$proj1,
        arrow.col = c("#67a9cf", "#ef8a62"),
        lwd = 3.5, cex = 1.2,
        label = TRUE, anno = TRUE,
        title = "Projection in 1D"
      )
    } else if (choice == "proj2") {
      req(rv$proj2)
      proj_plot(
        rv$proj2,
        arrow.col = "#e41a1c98",
        pol.col   = "#e41a1c20",
        label = TRUE, anno = TRUE,
        title = "Projection in 2D"
      )
    } else { # proj3
      req(rv$proj3)
      proj_plot(
        rv$proj3,
        edge.col  = "#6731f610",
        arrow.col = "#6731f650",
        label = TRUE, anno = TRUE,
        title = "Projection in 3D"
      )
    }
  })
  
  # --- Venn plot -------------------------------------------------------------
  output$venn_plot <- renderPlot({
    if (!is.null(rv$run_error)) {
      validate(need(FALSE, rv$run_error))
    }
    req(rv$proj3)
    validate(need(exists("venn_plot"), "'venn_plot()' not found. Is the 'adt' package loaded?"))
    
    vp <- try(venn_plot(
      rv$proj3,
      fill  = c("Red", "Yellow"),
      label = FALSE,
      title = TRUE,
      anno  = FALSE
    ), silent = TRUE)
    
    validate(need(!inherits(vp, "try-error"), "Venn plot error."))
    if (inherits(vp, "ggplot")) print(vp)
  })
  
  # --- Data exploration plot (density/scatter/box/violin) -------------------
  output$explore_plot <- renderPlot({
    if (!is.null(rv$run_error)) {
      validate(need(FALSE, rv$run_error))
    }
    req(rv$proj3)
    
    # Ensure the exploration functions are available
    validate(need(exists("pair_density_plot"),     "'pair_density_plot()' not found."))
    validate(need(exists("pair_correlation_plot"), "'pair_correlation_plot()' not found."))
    validate(need(exists("pair_boxplot"),          "'pair_boxplot()' not found."))
    validate(need(exists("pair_vioplot"),          "'pair_vioplot()' not found."))
    
    choice <- input$explore_choice
    
    if (choice == "density") {
      pair_density_plot(
        rv$proj3,
        cols   = c(2, "blue"),
        lwd    = 3,
        xlim   = c(-1, 1),
        ylim   = c(-1, 2),
        legend = TRUE,
        title  = "Density Plot"
      )
    } else if (choice == "scatter") {
      pair_correlation_plot(
        rv$proj3,
        legend    = TRUE,
        point.col = 1,
        line.col  = "blue",
        title     = "Data Correlation"
      )
    } else if (choice == "box") {
      pair_boxplot(
        rv$proj3,
        cols        = c("#fbb4ae", "#b3cde3"),
        title       = "Box Plot",
        legend      = TRUE,
        legend.text = c("data1", "data2"),
        points      = TRUE
      )
    } else if (choice == "violin") {
      pair_vioplot(
        rv$proj3,
        cols        = 3:4,
        title       = "Violin Plot",
        legend      = TRUE,
        legend.text = c("data1", "data2")
      )
    }
  }, res = 110)
}

shinyApp(ui, server)
