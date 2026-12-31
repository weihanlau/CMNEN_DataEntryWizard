server <- function(input, output, session) {
  
  df1 <- reactive({
    
    req(input$input_file)
    
    ext <- tolower(tools::file_ext(input$input_file$name))
    
    if (ext == "xlsx") {
      
      openxlsx::read.xlsx(
        input$input_file$datapath,
        detectDates = FALSE
      )
      
    } else if (ext == "csv") {
      
      readr::read_csv(
        input$input_file$datapath,
        col_types = cols(.default = col_character())
      )
      
    }
    
  })
  
  # Input validation
  validation <- reactive({
    
    validate_data(
      df = df1(),
      expected_cols = unique(mapping$df1_col)
    )
    
  })
  
  # Validation status
  output$validation_status <- renderUI({
    
    v <- validation()
    
    if (v$valid) {
      tags$div(
        class = "alert alert-success",
        "Input validation passed."
      )
    } else {
      tags$div(
        class = "alert alert-danger",
        "Input validation failed. Review the issues below."
      )
    }
    
  })
  
  # Missing columns
  output$missing_columns <- renderText({
    
    x <- validation()$missing_cols
    
    if (length(x) == 0) "None"
    else paste(x, collapse = ", ")
    
  })
  
  # Additional columns
  output$additional_columns <- renderText({
    
    x <- validation()$additional_cols
    
    if (length(x) == 0) "None"
    else paste(x, collapse = ", ")
    
  })
  
  # Duplicate catalogue IDs
  output$duplicate_ids <- renderDT({
    
    datatable(
      validation()$duplicate_ids,
      rownames = FALSE,
      options = list(
        pageLength = 5,
        dom = "tip"
      )
    )
    
  })
  
  output$row_count <- renderText({
    
    paste("Records loaded:", nrow(df1()))
    
  })
  
  
  output$data_preview <- renderDT({
    
    datatable(
      df1(),
      options = list(
        pageLength = 10,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
    
  })
  
  # Store transformed data
  transformed_data <- reactiveVal(NULL)
  
  # Reset transformed data when a new file is uploaded
  observeEvent(input$input_file, {
    transformed_data(NULL)
  })
  
  # Only display the button if input validation passes
  output$transform_button <- renderUI({
    
    req(validation()$valid)
    
    actionButton(
      "transform",
      "Transform data",
      class = "btn-primary"
    )
    
  })
  
  # Execute data transformation
  observeEvent(input$transform, {
    
    req(validation()$valid)
    
    transformed_data(NULL)
    
    tryCatch({
      
      transformed_data(transform_data(df1()))
      
    }, error = function(e) {
      
      showNotification(
        conditionMessage(e),
        type = "error",
        duration = NULL
      )
      
    })
    
  })
  
  # Transformation status
  output$transform_status <- renderUI({
    
    req(transformed_data())
    
    tags$div(
      class = "alert alert-success",
      paste(
        "Successfully transformed",
        nrow(transformed_data()$df2),
        "records."
      )
    )
    
  })
  
  # Preview transformed dataframe
  output$transformed_preview <- renderDT({
    
    req(transformed_data())
    
    datatable(
      transformed_data()$df2,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
    
  })
  
  ###################### READ EMU REPORTS ######################
  
  EMuTaxonomy <- reactive({
    
    req(input$emu_taxonomy)
    
    read.csv(
      input$emu_taxonomy$datapath,
      check.names = FALSE
    )
    
  })
  
  
  EMuParties <- reactive({
    
    req(input$emu_parties)
    
    read.csv(
      input$emu_parties$datapath,
      check.names = FALSE
    )
    
  })
  
  
  EMuSites <- reactive({
    
    req(input$emu_sites)
    
    read.csv(
      input$emu_sites$datapath,
      check.names = FALSE
    )
    
  })
  
  
  EMuCollEvents <- reactive({
    
    req(input$emu_collevents)
    
    EMuCollEvents <- read.csv(
      input$emu_collevents$datapath,
      check.names = FALSE
    )
    
    EMuCollEvents <- EMuCollEvents %>%
      mutate(
        across(
          c(ColDateVisitedFrom, ColDateVisitedTo),
          ~ normalize_dates(
            .x,
            date_order = "mdy"
          )
        )
      )
    
    EMuCollEvents
    
  })
  
  
  # Report loading summary
  output$emu_report_status <- renderText({
    
    paste(
      "Taxonomy records:", nrow(EMuTaxonomy()),
      "\nParties records:", nrow(EMuParties()),
      "\nSites records:", nrow(EMuSites()),
      "\nCollection Event records:", nrow(EMuCollEvents())
    )
    
  })
  
  ###################### TAXONOMY MATCHING ######################
  
  taxonomy_result <- reactiveVal(NULL)
  
  
  # Reset results when the input data or master list changes
  observeEvent(
    list(transformed_data(), input$emu_taxonomy),
    {
      taxonomy_result(NULL)
    },
    ignoreNULL = FALSE,
    priority = 100
  )
  
  
  # Matching button
  output$taxonomy_match_button <- renderUI({
    
    req(transformed_data(), EMuTaxonomy())
    
    actionButton(
      "run_taxonomy",
      "Run Taxonomy matching",
      class = "btn-primary"
    )
    
  })
  
  
  # Execute original taxonomy matching code
  observeEvent(input$run_taxonomy, {
    
    req(transformed_data(), EMuTaxonomy())
    
    taxonomy_result(NULL)
    
    tryCatch({
      
      taxonomy_result(
        match_taxonomy(
          df2 = transformed_data()$df2,
          df1 = transformed_data()$df1,
          EMuTaxonomy = EMuTaxonomy()
        )
      )
      
    }, error = function(e) {
      
      showNotification(
        conditionMessage(e),
        type = "error",
        duration = NULL
      )
      
    })
    
  })
  
  
  # Matching status
  output$taxonomy_status <- renderUI({
    
    req(taxonomy_result())
    
    n <- nrow(taxonomy_result()$emu_taxonomy_import)
    
    if (n == 0) {
      
      tags$div(
        class = "alert alert-success",
        "No new Taxonomy records required."
      )
      
    } else {
      
      tags$div(
        class = "alert alert-warning",
        paste(n, "Taxonomy records require creation.")
      )
      
    }
    
  })
  
  
  # Preview taxonomy import sheet
  output$taxonomy_import_preview <- renderDT({
    
    req(taxonomy_result())
    
    datatable(
      taxonomy_result()$emu_taxonomy_import,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
    
  })
  
  
  # Export controls
  output$taxonomy_export_controls <- renderUI({
    
    req(taxonomy_result())
    req(nrow(taxonomy_result()$emu_taxonomy_import) > 0)
    
    tagList(
      
      textInput(
        "taxonomy_filename",
        "Export filename",
        value = "emutaxonomy_CHECK.csv"
      ),
      
      downloadButton(
        "download_taxonomy",
        "Download Taxonomy import sheet"
      )
      
    )
    
  })
  
  
  # Download taxonomy import sheet
  output$download_taxonomy <- downloadHandler(
    
    filename = function() {
      
      filename <- trimws(input$taxonomy_filename)
      
      if (filename == "") {
        filename <- "emutaxonomy_CHECK.csv"
      }
      
      if (!grepl("\\.csv$", filename, ignore.case = TRUE)) {
        filename <- paste0(filename, ".csv")
      }
      
      filename
      
    },
    
    content = function(file) {
      
      req(taxonomy_result())
      
      write.csv(
        taxonomy_result()$emu_taxonomy_import,
        file = file,
        row.names = FALSE,
        na = ""
      )
      
    }
  )
  
}