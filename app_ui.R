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
      ),
      
      verbatimTextOutput("emu_report_status")
    ),
    
    mainPanel(
      
      tabsetPanel(
        
        ###################### DATA ######################
        
        tabPanel(
          "Data",
          
          tags$br(),
          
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
        ),
        
        
        ###################### TAXONOMY ######################
        
        tabPanel(
          "Taxonomy",
          
          tags$br(),
          
          fileInput(
            "emu_taxonomy",
            "EMu Taxonomy master list",
            accept = ".csv"
          ),
          
          uiOutput("taxonomy_match_button"),
          
          tags$br(),
          
          uiOutput("taxonomy_status"),
          
          DTOutput("taxonomy_import_preview"),
          
          uiOutput("taxonomy_export_controls")
        ),
        
        
        ###################### PARTIES ######################
        
        tabPanel(
          "Parties",
          
          tags$br(),
          
          fileInput(
            "emu_parties",
            "EMu Parties master list",
            accept = ".csv"
          )
        ),
        
        
        ###################### SITES ######################
        
        tabPanel(
          "Sites",
          
          tags$br(),
          
          fileInput(
            "emu_sites",
            "EMu Sites master list",
            accept = ".csv"
          )
        ),
        
        
        ###################### COLLECTION EVENTS ######################
        
        tabPanel(
          "Collection Events",
          
          tags$br(),
          
          fileInput(
            "emu_collevents",
            "EMu Collection Events master list",
            accept = ".csv"
          )
        ),
        
        
        ###################### CATALOGUE ######################
        
        tabPanel(
          "Catalogue"
        )
        
      )
    )
  )
)
