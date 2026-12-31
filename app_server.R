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
  
}