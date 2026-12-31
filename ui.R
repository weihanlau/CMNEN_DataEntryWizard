ui <- fluidPage(
  
  theme = bs_theme(version = 5),
  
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
      h4("Data preview"),
      textOutput("row_count"),
      DTOutput("data_preview")
    )
    
  )
)