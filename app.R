library(shiny)
library(bslib)
library(DT)
library(openxlsx)
library(readr)

ui <- fluidPage(
  
  theme = bs_theme(version = 5),
  
  titlePanel("CMNEN Data Entry Wizard"),
  
  sidebarLayout(
    sidebarPanel(
      textInput("project_name", "Project name"),
      fileInput("input_file", 
                "Data entry sheet",
                accept = c(".xlsx", ".csv"))),
    
    mainPanel(
      h4("Data preview"),
      textOutput("row_count"),
      DTOutput("data_preview"))))


server <- function(input, output, session) {
  
  df1 <- reactive({
    
    req(input$input_file)
    
    ext <- tolower(tools::file_ext(input$input_file$name))
    
    if (ext == "xlsx") {
      openxlsx::read.xlsx(input$input_file$datapath,
                          detectDates = FALSE)
      
    } else if (ext == "csv") {
      readr::read_csv(input$input_file$datapath,
                      col_types = cols(.default = col_character()))}})
  
  
  output$row_count <- renderText({
    paste("Records loaded:", nrow(df1()))})
  
  
  output$data_preview <- renderDT({
    datatable(df1(),
              options = list(pageLength = 10, scrollX = TRUE),
              rownames = FALSE)})
}

shinyApp(ui = ui, server = server)