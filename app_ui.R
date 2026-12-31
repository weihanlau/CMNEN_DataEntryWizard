ui <- fluidPage(
  
  theme = bslib::bs_theme(version = 5),
  
  titlePanel("CMNEN Data Entry Wizard"),
  
  sidebarLayout(
    
    sidebarPanel(
      textInput("project_name", "Project name"),
      
      fileInput(
        "input_file",
        "Data entry sheet",
        accept = c(".xlsx", ".csv")
      )
    ),
    
    mainPanel(
      
      h4("Input validation"),
      
      textOutput("row_count"),
      
      uiOutput("validation_status"),
      
      h5("Missing columns"),
      textOutput("missing_columns"),
      
      h5("Additional columns"),
      textOutput("additional_columns"),
      
      h5("Duplicate catalogue IDs"),
      DTOutput("duplicate_ids"),
      
      tags$hr(),
      
      h4("Data preview"),
      DTOutput("data_preview"), 
      
      tags$hr(),
      
      h4("Data transformation"),
      
      uiOutput("transform_button"),
      
      uiOutput("transform_status"),
      
      DTOutput("transformed_preview")
      
    )
  )
)