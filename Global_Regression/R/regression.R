#==========================================================
# Regression Module
# Matrix Method
# β=(X'X)^(-1)X'Y
#==========================================================

library(shiny)
library(DT)

#----------------------------------------------------------
# UI
#----------------------------------------------------------

regressionUI <- function(){
  
  tabItem(
    
    tabName = "regression",
    
    fluidRow(
      
      box(
        width = 12,
        title = "Regression Coefficients (Matrix Method)",
        status = "primary",
        solidHeader = TRUE,
        
        # Equation rendered directly in the UI
        withMathJax(
          p("$$\\hat{\\beta}=(X^TX)^{-1}X^TY$$", style = "text-align: center; font-size: 22px; margin-top: 10px;")
        )
      )
      
    ),
    
    fluidRow(
      
      box(
        width = 12,
        title = "Estimated β",
        status = "warning",
        solidHeader = TRUE,
        
        tableOutput("betaMatrix")
      )
      
    ),
    
    fluidRow(
      
      box(
        width = 12,
        title = "Regression Equation",
        status = "danger",
        solidHeader = TRUE,
        
        verbatimTextOutput("regressionEquation")
      )
      
    ),
    
    fluidRow(
      
      box(
        width = 12,
        title = "Predicted Values and Residuals",
        status = "info",
        solidHeader = TRUE,
        
        # Upgraded to DTOutput to handle multiple variables cleanly
        DTOutput("predictionTable") 
      )
      
    )
    
  )
  
}

#----------------------------------------------------------
# SERVER
#----------------------------------------------------------

regressionServer <- function(input, output, session, values){
  
  ##-----------------------------------------
  ## Beta
  ##-----------------------------------------
  
  output$betaMatrix <- renderTable({
    req(values$beta)
    
    df <- data.frame(Estimate = round(as.vector(values$beta), 5))
    rownames(df) <- rownames(values$beta)
    
    df
  }, rownames = TRUE)
  
  ##-----------------------------------------
  ## Regression Equation
  ##-----------------------------------------
  
  output$regressionEquation <- renderPrint({
    req(values$beta, values$X)
    
    b <- as.vector(values$beta)
    pred_names <- colnames(values$X)
    
    # Start the equation with the intercept
    eq <- paste("ŷ =", round(b[1], 4))
    
    # Loop through remaining predictors dynamically (handles multiple regression)
    if(length(b) > 1){
      for(i in 2:length(b)){
        coef <- b[i]
        sign <- ifelse(coef >= 0, " + ", " - ")
        eq <- paste0(eq, sign, abs(round(coef, 4)), " * ", pred_names[i])
      }
    }
    
    cat(eq)
  })
  
  ##-----------------------------------------
  ## Predicted Values
  ##-----------------------------------------
  
  output$predictionTable <- renderDT({
    req(values$data, values$X, values$Y, values$beta)
    
    # Calculate predictions and residuals
    predicted <- values$X %*% values$beta
    residual <- values$Y - predicted
    
    # Bind to the original data frame
    df <- values$data
    df$Predicted <- round(as.vector(predicted), 4)
    df$Residual <- round(as.vector(residual), 4)
    
    datatable(
      df,
      rownames = FALSE,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })
  
}