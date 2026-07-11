#==========================================================
# Data Input Module
#==========================================================

###########################################################
## UI
###########################################################

dataInputUI <- function(){
  
  tabItem(
    
    tabName = "data",
    
    fluidRow(
      box(
        title = "Choose Input Method",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        collapsible = TRUE,
        
        radioButtons(
          "inputMethod",
          label = NULL,
          choices = c("Manual Entry", "Upload CSV"),
          selected = "Manual Entry",
          inline = TRUE
        )
      )
    ),
    
    fluidRow(
      
      column(
        width = 4,
        
        # Manual Entry Controls
        conditionalPanel(
          condition = "input.inputMethod == 'Manual Entry'",
          box(
            title = "Dataset Dimensions",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            collapsible = TRUE,
            
            numericInput("nObs", "Number of Observations", value = 10),
            numericInput("nPred", "Number of Predictor Variables", value = 2),
            
            hr(),
            
            actionButton(
              inputId = "btnSimpleLR", 
              label = "Example: Simple LR", 
              width = "100%"
            ),
            
            br(), br(), 
            
            actionButton(
              inputId = "btnMultipleLR", 
              label = "Example: Multiple LR", 
              width = "100%"
            ),
            
            br(), br(),
            
            actionButton(
              inputId = "btnReset", 
              label = "Reset / Clean Data", 
              width = "100%", 
              class = "btn-danger" 
            )
          )
        ),
        
        # CSV Upload Controls
        conditionalPanel(
          condition = "input.inputMethod == 'Upload CSV'",
          box(
            title = "Upload Data",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            
            fileInput("csvFile", "Choose CSV File", accept = c(".csv")),
            
            selectInput("responseVar", "Response Variable (Y)", choices = NULL),
            
            selectizeInput("predictorVars", "Predictor Variables (X)", choices = NULL, multiple = TRUE)
          )
        )
      ),
      
      column(
        width = 8,
        
        box(
          title = "Enter Data",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          collapsible = TRUE,
          
          conditionalPanel(
            condition = "input.inputMethod == 'Manual Entry'",
            rHandsontableOutput("manualTable")
          ),
          
          conditionalPanel(
            condition = "input.inputMethod == 'Upload CSV'",
            DTOutput("csvPreview")
          )
        )
      )
    )
  )
}

###########################################################
## SERVER
###########################################################

dataInputServer <- function(input, output, session, values){
  
  #########################################################
  ## Reactive Value to store current Manual Data state
  #########################################################
  
  table_data <- reactiveVal()
  
  # Initialize or resize empty data when nObs or nPred changes
  observeEvent(c(input$nObs, input$nPred), {
    req(input$nObs, input$nPred)
    df <- as.data.frame(matrix(NA_real_, nrow = input$nObs, ncol = input$nPred + 1))
    colnames(df) <- c(paste0("X", seq_len(input$nPred)), "Y")
    
    # Update table_data
    table_data(df)
  }, ignoreInit = FALSE)
  
  #########################################################
  ## Button Actions: Examples & Reset
  #########################################################
  
  # Example : Simple Linear Regression
  observeEvent(input$btnSimpleLR, {
    # Update numeric inputs to match the example
    updateNumericInput(session, "nObs", value = 10)
    updateNumericInput(session, "nPred", value = 1)
    
    df <- data.frame(
      X1 = c(1,2,3,4,5,6,7,8,9,10),
      Y  = c(3,5,7,9,11,16,14,12,17,19)
    )
    table_data(df)
  })
  
  # Example : Multiple Linear Regression
  observeEvent(input$btnMultipleLR, {
    # Update numeric inputs to match the example
    updateNumericInput(session, "nObs", value = 10)
    updateNumericInput(session, "nPred", value = 2)
    
    df <- data.frame(
      X1 = c(1,2,3,4,5,6,7,8,9,10),
      X2 = c(5,4,3,2,1,8,3,6,4,1),
      Y  = c(32,35,34,30,29,33,42,36,32,38)
    )
    table_data(df)
  })
  
  # Reset / Clean Data
  observeEvent(input$btnReset, {
    req(input$nObs, input$nPred)
    df <- as.data.frame(matrix(NA_real_, nrow = input$nObs, ncol = input$nPred + 1))
    colnames(df) <- c(paste0("X", seq_len(input$nPred)), "Y")
    table_data(df)
  })
  
  #########################################################
  ## Manual Editable Table
  #########################################################
  
  output$manualTable <- renderRHandsontable({
    req(table_data())
    rhandsontable(table_data(), stretchH = "all") %>%
      hot_cols(type = "numeric")
  })
  
  # Capture manual edits back into the reactiveVal so they aren't lost
  observeEvent(input$manualTable, {
    table_data(hot_to_r(input$manualTable))
  })
  
  #########################################################
  ## Save Manual Data to 'values'
  #########################################################
  
  observe({
    req(input$inputMethod)
    
    if (input$inputMethod != "Manual Entry") return()
    
    current_df <- table_data()
    req(current_df)
    
    values$response <- "Y"
    values$predictors <- setdiff(colnames(current_df), "Y")
    values$data <- current_df
  })
  
  #########################################################
  ## Upload CSV
  #########################################################
  
  observeEvent(input$csvFile,{
    req(input$csvFile)
    
    df <- read.csv(input$csvFile$datapath, check.names = FALSE)
    
    values$data <- df
    
    updateSelectInput(session, "responseVar", choices = names(df), selected = names(df)[ncol(df)])
    
    updateSelectizeInput(session, "predictorVars", choices = names(df), selected = names(df)[-ncol(df)])
  })
  
  #########################################################
  ## Variable Selection
  #########################################################
  
  observe({
    if(input$inputMethod == "Upload CSV"){
      values$response <- input$responseVar
      values$predictors <- input$predictorVars
    }
  })
  
  #########################################################
  ## Preview Uploaded Data
  #########################################################
  
  output$csvPreview <- renderDT({
    req(values$data)
    
    datatable(values$data, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  #########################################################
  ## DEBUG
  #########################################################
  
  observe({
    cat("\n============================\n")
    cat("DATA\n")
    print(values$data)
    
    cat("\nRESPONSE\n")
    print(values$response)
    
    cat("\nPREDICTORS\n")
    print(values$predictors)
    cat("\n============================\n")
  })
}



















# #==========================================================
# # Server
# #==========================================================
# 
# dataInputServer <- function(input, output, session, values){
#   
#   #########################################################
#   ## Create Empty Manual Dataset
#   #########################################################
#   
#   manualData <- reactive({
#     
#     req(input$nObs, input$nPred)
#     
#     df <- as.data.frame(
#       matrix(
#         NA_real_,
#         nrow = input$nObs,
#         ncol = input$nPred + 1
#       )
#     )
#     
#     colnames(df) <- c(
#       paste0("X", seq_len(input$nPred)),
#       "Y"
#     )
#     
#     df
#     
#   })
#   
#   #########################################################
#   ## Manual Editable Table
#   #########################################################
#   
#   output$manualTable <- renderRHandsontable({
#     
#     rhandsontable(
#       manualData(),
#       stretchH = "all"
#     ) %>%
#       hot_cols(type = "numeric")
#     
#   })
#   
#   #########################################################
#   ## Save Manual Data
#   #########################################################
#   
#   observe({
#     
#     req(input$inputMethod)
#     
#     if (input$inputMethod != "Manual Entry")
#       return()
#     
#     values$response <- "Y"
#     
#     values$predictors <- paste0(
#       "X",
#       seq_len(input$nPred)
#     )
#     
#     if (is.null(input$manualTable)) {
#       
#       values$data <- manualData()
#       
#     } else {
#       
#       values$data <- hot_to_r(input$manualTable)
#       
#     }
#     
#   })
#   #########################################################
#   ## Upload CSV
#   #########################################################
#   
#   observeEvent(input$csvFile,{
#     
#     req(input$csvFile)
#     
#     df <- read.csv(
#       input$csvFile$datapath,
#       check.names = FALSE
#     )
#     
#     values$data <- df
#     
#     updateSelectInput(
#       session,
#       "responseVar",
#       choices = names(df),
#       selected = names(df)[ncol(df)]
#     )
#     
#     updateSelectizeInput(
#       session,
#       "predictorVars",
#       choices = names(df),
#       selected = names(df)[-ncol(df)]
#     )
#     
#   })
#   
#   #########################################################
#   ## Variable Selection
#   #########################################################
#   
#   observe({
#     
#     if(input$inputMethod == "Upload CSV"){
#       
#       values$response <- input$responseVar
#       
#       values$predictors <- input$predictorVars
#       
#     }
#     
#   })
#   
#   #########################################################
#   ## Preview Uploaded Data
#   #########################################################
#   
#   output$csvPreview <- renderDT({
#     
#     req(values$data)
#     
#     datatable(
#       values$data,
#       options = list(
#         pageLength = 10,
#         scrollX = TRUE
#       )
#     )
#     
#   })
#   
#   #########################################################
#   ## DEBUG
#   #########################################################
#   
#   observe({
#     
#     cat("\n============================\n")
#     
#     cat("DATA\n")
#     print(values$data)
#     
#     cat("\nRESPONSE\n")
#     print(values$response)
#     
#     cat("\nPREDICTORS\n")
#     print(values$predictors)
#     
#     cat("\n============================\n")
#     
#   })
#   #########################################################
#   ## Create Example Manual Dataset
#   #########################################################
#   
#   manualData <- reactive({
#     
#     req(input$nObs, input$nPred)
#     
#     #######################################################
#     ## Example : Simple Linear Regression
#     #######################################################
#     
#     if(input$nPred == 1){
#       
#       df <- data.frame(
#         
#         X1 = c(1,2,3,4,5,6,7,8,9,10),
#         
#         Y  = c(3,5,7,9,11,16,14,12,17,19)
#         
#       )
#       
#     }
#     
#     #######################################################
#     ## Example : Multiple Linear Regression
#     #######################################################
#     
#     else if(input$nPred == 2){
#       
#       df <- data.frame(
#         
#         X1 = c(1,2,3,4,5,6,7,8,9,10),
#         
#         X2 = c(5,4,3,2,1,8,3,6,4,1),
#         
#         Y  = c(32,35,34,30,29,33,42,36,32,38)
#         
#       )
#       
#     }
#     
#     #######################################################
#     ## Empty Dataset
#     #######################################################
#     
#     else{
#       
#       df <- as.data.frame(
#         
#         matrix(
#           
#           NA_real_,
#           
#           nrow = input$nObs,
#           
#           ncol = input$nPred + 1
#           
#         )
#         
#       )
#       
#       colnames(df) <- c(
#         
#         paste0("X",1:input$nPred),
#         
#         "Y"
#         
#       )
#       
#     }
#     
#     #######################################################
#     ## Adjust Number of Rows
#     #######################################################
#     
#     if(nrow(df) < input$nObs){
#       
#       extra <- as.data.frame(
#         
#         matrix(
#           
#           NA_real_,
#           
#           nrow = input$nObs - nrow(df),
#           
#           ncol = ncol(df)
#           
#         )
#         
#       )
#       
#       colnames(extra) <- names(df)
#       
#       df <- rbind(df,extra)
#       
#     }
#     
#     if(nrow(df) > input$nObs){
#       
#       df <- df[1:input$nObs,]
#       
#     }
#     
#     df
#     
#   })
#   
# }