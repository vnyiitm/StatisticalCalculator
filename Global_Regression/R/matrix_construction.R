#==========================================================
# Matrix Construction Module
#==========================================================

###########################################################
## UI
###########################################################

matrixConstructionUI <- function(){
  
  tabItem(
    
    tabName = "matrix",
    
    fluidRow(
      
      box(
        
        title = "Design Matrix (X)",
        width = 8,
        status = "primary",
        solidHeader = TRUE,
        
        DTOutput("designMatrix")
        
      ),
      
      box(
        
        title = "Matrix Information",
        width = 4,
        status = "primary",
        solidHeader = TRUE,
        
        verbatimTextOutput("matrixInfo")
        
      )
      
    ),
    
    fluidRow(
      
      box(
        
        title = "Response Vector (Y)",
        width = 6,
        status = "primary",
        solidHeader = TRUE,
        
        DTOutput("responseVector")
        
      )
      
    )
    
  )
  
}

###########################################################
## SERVER
###########################################################

matrixConstructionServer <- function(input,
                                     output,
                                     session,
                                     values){
  
  #########################################################
  ## Reactive Design Matrix
  #########################################################
  
  X <- reactive({
    
    req(values$data)
    req(values$predictors)
    
    X <- model.matrix(
      
      reformulate(values$predictors),
      
      data = values$data,
      
      na.action = na.pass
      
    )
    
    storage.mode(X) <- "double"
    
    X
    
  })
  
  #########################################################
  ## Reactive Response Vector
  #########################################################
  
  Y <- reactive({
    
    req(values$data)
    req(values$response)
    
    Y <- as.matrix(
      
      values$data[[values$response]]
      
    )
    
    storage.mode(Y) <- "double"
    
    colnames(Y) <- values$response
    
    Y
    
  })
  
  #########################################################
  ## Save into reactiveValues
  #########################################################
  
  observe({
    
    req(X(), Y())
    
    values$X <- X()
    
    values$Y <- Y()
    cat("\nClass of Y\n")
    print(class(values$Y))
    
    cat("\nStructure of Y\n")
    str(values$Y)
    
  })
  
  #########################################################
  ## Design Matrix Display
  #########################################################
  
  output$designMatrix <- renderDT({
    
    req(X())
    
    datatable(
      
      round(X(),4),
      
      rownames = FALSE,
      
      options = list(
        
        dom = "t",
        
        scrollX = TRUE
        
      )
      
    )
    
  })
  
  #########################################################
  ## Response Vector Display
  #########################################################
  
  output$responseVector <- renderDT({
    
    req(Y())
    
    datatable(
      
      data.frame(Y()),
      
      rownames = FALSE,
      
      options = list(
        
        dom = "t"
        
      )
      
    )
    
  })
  
  #########################################################
  ## Matrix Information
  #########################################################
  
  output$matrixInfo <- renderPrint({
    
    req(X(), Y())
    
    cat("Number of observations :", nrow(X()), "\n")
    
    cat("Number of predictors :", ncol(X())-1, "\n\n")
    
    cat("Dimensions of X :", paste(dim(X()), collapse=" x "), "\n")
    
    cat("Dimensions of Y :", paste(dim(Y()), collapse=" x "), "\n\n")
    
    cat("Rank of X :", qr(X())$rank, "\n")
    
    cat("Rank of X'X :", qr(t(X()) %*% X())$rank, "\n")
    
    cat("Determinant of X'X :", round(det(t(X()) %*% X()),6), "\n\n")
    
    cat("Predictor Variables\n")
    
    print(values$predictors)
    
    cat("\nResponse Variable\n")
    
    print(values$response)
    
  })
  
  #########################################################
  ## Debug
  #########################################################
  
  observe({
    
    req(X(),Y())
    
    cat("\n========== MATRIX DEBUG ==========\n")
    
    cat("\nDesign Matrix\n")
    
    print(X())
    
    cat("\nResponse Vector\n")
    
    print(Y())
    
  })
  
}