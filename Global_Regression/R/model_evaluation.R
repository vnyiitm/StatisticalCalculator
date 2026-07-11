#==========================================================
# Model Evaluation Module
#==========================================================

library(shiny)
library(DT)

#----------------------------------------------------------
# UI
#----------------------------------------------------------

evaluationUI <- function(){
  
  tabItem(
    
    tabName = "evaluation",
    
    fluidRow(
      box(
        width = 6,
        title = "Overall Model Metrics",
        status = "primary",
        solidHeader = TRUE,
        
        DTOutput("modelMetrics")
      ),
      
      box(
        width = 6,
        title = "Coefficient Statistics",
        status = "success",
        solidHeader = TRUE,
        
        DTOutput("coeffStats")
      )
    ),
    
    fluidRow(
      box(
        width = 12,
        title = "Variance-Covariance Matrix of Estimators",
        status = "warning",
        solidHeader = TRUE,
        
        DTOutput("varCovMatrix")
      )
    )
  )
}

#----------------------------------------------------------
# SERVER
#----------------------------------------------------------

evaluationServer <- function(input, output, session, values){
  
  ##-----------------------------------------
  ## Reactive Calculations
  ##-----------------------------------------
  
  eval_stats <- reactive({
    req(values$X, values$Y, values$beta, values$XTX_INV)
    
    X <- values$X
    Y <- values$Y
    beta <- values$beta
    XTX_inv <- values$XTX_INV
    
    n <- nrow(X)
    p <- ncol(X) # Number of parameters (including intercept)
    df <- n - p
    
    # Predictions and Residuals
    Y_hat <- X %*% beta
    residuals <- Y - Y_hat
    
    # Sum of Squares Error (SSE) & Total Sum of Squares (SST)
    SSE <- sum(residuals^2)
    SST <- sum((Y - mean(Y))^2)
    
    # Mean Squared Error (MSE) and Standard Error of Estimate (Se)
    MSE <- SSE / df
    S_e <- sqrt(MSE)
    
    # R-squared
    R2 <- 1 - (SSE / SST)
    
    # Variance-Covariance Matrix of Estimators: MSE * (X'X)^-1
    var_cov_matrix <- MSE * XTX_inv
    
    # Standard Error of Coefficients: Square root of the diagonal
    se_coeffs <- sqrt(diag(var_cov_matrix))
    
    list(
      SSE = SSE,
      MSE = MSE,
      S_e = S_e,
      R2 = R2,
      df = df,
      var_cov_matrix = var_cov_matrix,
      se_coeffs = se_coeffs
    )
  })
  
  ##-----------------------------------------
  ## Outputs
  ##-----------------------------------------
  
  output$modelMetrics <- renderDT({
    req(eval_stats())
    stats <- eval_stats()
    
    df <- data.frame(
      Metric = c(
        "Sum of Squared Errors (SSE)",
        "Degrees of Freedom (df)",
        "Mean Squared Error (MSE)",
        "Standard Error of the Estimate",
        "R-squared (R²)"
      ),
      Value = c(
        round(stats$SSE, 5),
        stats$df,
        round(stats$MSE, 5),
        round(stats$S_e, 5),
        round(stats$R2, 5)
      )
    )
    
    datatable(df, rownames = FALSE, options = list(dom = "t"))
  })
  
  output$coeffStats <- renderDT({
    req(eval_stats(), values$beta, values$X)
    stats <- eval_stats()
    beta <- as.vector(values$beta)
    se <- stats$se_coeffs
    
    df <- data.frame(
      Estimate = round(beta, 5),
      `Standard.Error` = round(se, 5)
    )
    rownames(df) <- colnames(values$X)
    
    datatable(df, rownames = TRUE, options = list(dom = "t"))
  })
  
  output$varCovMatrix <- renderDT({
    req(eval_stats(), values$X)
    stats <- eval_stats()
    
    df <- data.frame(round(stats$var_cov_matrix, 5))
    rownames(df) <- colnames(values$X)
    colnames(df) <- colnames(values$X)
    
    datatable(df, rownames = TRUE, options = list(dom = "t", scrollX = TRUE))
  })
  
}