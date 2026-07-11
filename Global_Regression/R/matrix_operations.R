#==========================================================
# Matrix Operations Module
#==========================================================

###########################################################
## UI
###########################################################

matrixOperationUI <- function() {
  
  tabItem(
    
    tabName = "operations",
    
    fluidRow(
      
      # Left Column
      column(
        width = 6,
        
        box(
          title = "Transpose of Design Matrix (X')",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          collapsible = TRUE,
          
          DTOutput("transposeMatrix")
        ),
        
        box(
          title = "Inverse (X'X)^-1",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          collapsible = TRUE,
          
          textOutput("inverseMessage"),
          br(),
          DTOutput("InverseMatrix") # Renamed to avoid conflict
        )
      ),
      
      # Right Column
      column(
        width = 6,
        
        box(
          title = "Product (X'X)",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          collapsible = TRUE,
          
          DTOutput("xtxMatrix")
        ),
        
        box(
          title = "Product (X'Y)",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          collapsible = TRUE,
          
          DTOutput("xtyMatrix")
        )
      )
    ),
    
    # fluidRow(
    #   
    #   # Bottom Row (Full Width)
    #   box(
    #     title = "β (Regression Coefficients)",
    #     width = 12,
    #     status = "success",
    #     solidHeader = TRUE,
    #     collapsible = TRUE,
    #     
    #     DTOutput("opBetaMatrix") # Renamed to avoid conflict
    #   )
    #   
    # )
  )
}

###########################################################
## SERVER
###########################################################

matrixOperationServer <- function(input, output, session, values) {
  
  #########################################################
  ## Helper Function
  #########################################################
  
  matrixDT <- function(mat) {
    
    DT::datatable(
      data.frame(mat, check.names = FALSE),
      rownames = TRUE,
      options = list(
        dom = "t",
        scrollX = TRUE
      )
    )
    
  }
  
  #########################################################
  ## Reactive Data
  #########################################################
  
  X <- reactive({
    
    req(values$X)
    
    x_mat <- as.matrix(values$X)
    storage.mode(x_mat) <- "double"
    
    x_mat
    
  })
  
  Y <- reactive({
    
    req(values$Y)
    
    y_mat <- as.matrix(values$Y)
    
    ## Ensure Y is always a column matrix
    if (is.vector(y_mat)) {
      y_mat <- matrix(y_mat, ncol = 1)
    }
    
    storage.mode(y_mat) <- "double"
    
    y_mat
    
  })
  
  #########################################################
  ## Matrix Operations
  #########################################################
  
  Xt <- reactive({
    
    x_mat <- X()
    
    t(x_mat)
    
  })
  
  XtX <- reactive({
    
    x_mat <- X()
    
    crossprod(x_mat)
    
  })
  
  XtY <- reactive({
    
    Xmat <- X()
    Ymat <- Y()
    
    cat("\n------ XtY Debug ------\n")
    cat("Dimension of X :", dim(Xmat), "\n")
    cat("Dimension of Y :", dim(Ymat), "\n")
    
    if (nrow(Xmat) != nrow(Ymat)) {
      
      stop(
        sprintf(
          "Dimension mismatch: X has %d rows while Y has %d rows.",
          nrow(Xmat),
          nrow(Ymat)
        )
      )
      
    }
    
    crossprod(Xmat, Ymat)
    
  })
  
  XtX_inv <- reactive({
    
    A <- XtX()
    
    cat("\n=========== XtX_inv Debug ===========\n")
    cat("Dimensions :", dim(A), "\n")
    cat("Rank       :", qr(A)$rank, "\n")
    cat("Determinant:", det(A), "\n")
    print(A)
    
    inv <- tryCatch({
      
      if(qr(A)$rank == nrow(A)){
        
        values$inverseMethod <- "Regular inverse using solve()"
        
        cat("Using solve()\n")
        
        solve(A)
        
      }else{
        
        values$inverseMethod <- "Generalized inverse using MASS::ginv()"
        
        cat("Using ginv()\n")
        
        MASS::ginv(A)
        
      }
      
    },
    error=function(e){
      
      cat("ERROR in XtX_inv :",e$message,"\n")
      
      NULL
      
    })
    
    cat("Inverse Matrix\n")
    print(inv)
    
    inv
    
  })
  
  betaHat <- reactive({
    
    XtX_inv() %*% XtY()
    
  })
  
  #########################################################
  ## Store Results
  #########################################################
  
  observe({
    
    req(
      Xt(),
      XtX(),
      XtY(),
      XtX_inv(),
      betaHat()
    )
    
    values$XT <- Xt()
    values$XTX <- XtX()
    values$XTY <- XtY()
    values$XTX_INV <- XtX_inv()
    values$beta <- betaHat()
    
    cat("\nMatrix operations completed successfully.\n")
    
  })
  
  #########################################################
  ## Outputs
  #########################################################
  
  output$transposeMatrix <- DT::renderDT({
    
    matrixDT(Xt())
    
  })
  
  output$xtxMatrix <- DT::renderDT({
    
    matrixDT(XtX())
    
  })
  
  output$xtyMatrix <- DT::renderDT({
    
    df <- data.frame(Value = as.vector(XtY()))
    rownames(df) <- rownames(XtY())
    
    DT::datatable(
      df,
      rownames = TRUE,
      options = list(dom = "t")
    )
    
  })
  
  output$inverseMessage <- renderText({
    
    values$inverseMethod
    
  })
  
  output$InverseMatrix <- DT::renderDT({ # Renamed to avoid conflict
    
    matrixDT(round(XtX_inv(), 6))
    
  })
  
  # output$opBetaMatrix <- DT::renderDT({ # Renamed to avoid conflict
  #   
  #   beta <- round(betaHat(), 6)
  #   
  #   df <- data.frame(
  #     Estimate = as.vector(beta)
  #   )
  #   
  #   rownames(df) <- colnames(X())
  #   
  #   DT::datatable(
  #     df,
  #     rownames = TRUE,
  #     options = list(dom = "t", scrollX = TRUE)
  #   )
  #   
  # })
  
}




























# ###########################################################
# ## SERVER
# ###########################################################
# 
# matrixOperationServer <- function(input, output, session, values) {
#   
#   #########################################################
#   ## Helper Function
#   #########################################################
#   
#   matrixDT <- function(mat) {
#     
#     DT::datatable(
#       data.frame(mat, check.names = FALSE),
#       rownames = TRUE,
#       options = list(
#         dom = "t",
#         scrollX = TRUE
#       )
#     )
#     
#   }
#   
#   #########################################################
#   ## Reactive Data
#   #########################################################
#   
#   X <- reactive({
#     
#     req(values$X)
#     
#     x_mat <- as.matrix(values$X)
#     storage.mode(x_mat) <- "double"
#     
#     x_mat
#     
#   })
#   
#   Y <- reactive({
#     
#     req(values$Y)
#     
#     y_mat <- as.matrix(values$Y)
#     
#     ## Ensure Y is always a column matrix
#     if (is.vector(y_mat)) {
#       y_mat <- matrix(y_mat, ncol = 1)
#     }
#     
#     storage.mode(y_mat) <- "double"
#     
#     y_mat
#     
#   })
#   
#   #########################################################
#   ## Matrix Operations
#   #########################################################
#   
#   Xt <- reactive({
#     
#     x_mat <- X()
#     
#     t(x_mat)
#     
#   })
#   
#   XtX <- reactive({
#     
#     x_mat <- X()
#     
#     crossprod(x_mat)
#     
#   })
#   
#   XtY <- reactive({
#     
#     Xmat <- X()
#     Ymat <- Y()
#     
#     cat("\n------ XtY Debug ------\n")
#     cat("Dimension of X :", dim(Xmat), "\n")
#     cat("Dimension of Y :", dim(Ymat), "\n")
#     
#     if (nrow(Xmat) != nrow(Ymat)) {
#       
#       stop(
#         sprintf(
#           "Dimension mismatch: X has %d rows while Y has %d rows.",
#           nrow(Xmat),
#           nrow(Ymat)
#         )
#       )
#       
#     }
#     
#     crossprod(Xmat, Ymat)
#     
#   })
#   
#   XtX_inv <- reactive({
#     
#     A <- XtX()
#     
#     cat("\n=========== XtX_inv Debug ===========\n")
#     cat("Dimensions :", dim(A), "\n")
#     cat("Rank       :", qr(A)$rank, "\n")
#     cat("Determinant:", det(A), "\n")
#     print(A)
#     
#     inv <- tryCatch({
#       
#       if(qr(A)$rank == nrow(A)){
#         
#         values$inverseMethod <- "Regular inverse using solve()"
#         
#         cat("Using solve()\n")
#         
#         solve(A)
#         
#       }else{
#         
#         values$inverseMethod <- "Generalized inverse using MASS::ginv()"
#         
#         cat("Using ginv()\n")
#         
#         MASS::ginv(A)
#         
#       }
#       
#     },
#     error=function(e){
#       
#       cat("ERROR in XtX_inv :",e$message,"\n")
#       
#       NULL
#       
#     })
#     
#     cat("Inverse Matrix\n")
#     print(inv)
#     
#     inv
#     
#   })
#   
#   betaHat <- reactive({
#     
#     XtX_inv() %*% XtY()
#     
#   })
#   
#   #########################################################
#   ## Store Results
#   #########################################################
#   
#   observe({
#     
#     req(
#       Xt(),
#       XtX(),
#       XtY(),
#       XtX_inv(),
#       betaHat()
#     )
#     
#     values$XT <- Xt()
#     values$XTX <- XtX()
#     values$XTY <- XtY()
#     values$XTX_INV <- XtX_inv()
#     values$beta <- betaHat()
#     
#     cat("\nMatrix operations completed successfully.\n")
#     
#   })
#   
#   #########################################################
#   ## Outputs
#   #########################################################
#   
#   output$transposeMatrix <- DT::renderDT({
#     
#     matrixDT(Xt())
#     
#   })
#   
#   output$xtxMatrix <- DT::renderDT({
#     
#     matrixDT(XtX())
#     
#   })
#   
#   output$xtyMatrix <- DT::renderDT({
#     
#     df <- data.frame(Value = as.vector(XtY()))
#     rownames(df) <- rownames(XtY())
#     
#     DT::datatable(
#       df,
#       rownames = TRUE,
#       options = list(dom = "t")
#     )
#     
#   })
#   
#   output$inverseMessage <- renderText({
#     
#     values$inverseMethod
#     
#   })
#   
#   output$inverseMatrix <- renderPrint({
#     
#     print(XtX_inv())
#     
#   })
#   
#   output$betaMatrix <- renderTable({
#     
#     beta <- round(betaHat(), 6)
#     
#     df <- data.frame(
#       Estimate = beta[, 1],
#       row.names = colnames(X())
#     )
#     
#     df
#     
#   }, rownames = TRUE)
#   
# }
# 
































# ###########################################################
# ## SERVER
# ###########################################################
# 
# matrixOperationServer <- function(input, output, session, values) {
#   
#   #########################################################
#   ## Helper Function
#   #########################################################
#   
#   matrixDT <- function(mat) {
#     
#     DT::datatable(
#       data.frame(mat, check.names = FALSE),
#       rownames = TRUE,
#       options = list(
#         dom = "t",
#         scrollX = TRUE
#       )
#     )
#     
#   }
#   
#   #########################################################
#   ## Reactive Data
#   #########################################################
#   
#   X <- reactive({
#     
#     req(values$X)
#     
#     X <- as.matrix(values$X)
#     storage.mode(X) <- "double"
#     
#     X
#     
#   })
#   
#   Y <- reactive({
#     
#     req(values$Y)
#     
#     Y <- as.matrix(values$Y)
#     
#     ## Ensure Y is always a column matrix
#     if (is.vector(Y))
#       Y <- matrix(Y, ncol = 1)
#     
#     storage.mode(Y) <- "double"
#     
#     Y
#     
#   })
#   
#   #########################################################
#   ## Matrix Operations
#   #########################################################
#   
#   Xt <- reactive({
#     
#     t(X())
#     
#   })
#   
#   XtX <- reactive({
#     
#     crossprod(X())
#     
#   })
#   
#   XtY <- reactive({
#     
#     Xmat <- X()
#     Ymat <- Y()
#     
#     cat("\n------ XtY Debug ------\n")
#     cat("Dimension of X :", dim(Xmat), "\n")
#     cat("Dimension of Y :", dim(Ymat), "\n")
#     
#     if (nrow(Xmat) != nrow(Ymat)) {
#       
#       stop(
#         sprintf(
#           "Dimension mismatch: X has %d rows while Y has %d rows.",
#           nrow(Xmat),
#           nrow(Ymat)
#         )
#       )
#       
#     }
#     
#     crossprod(Xmat, Ymat)
#     
#   })
#   
#   XtX_inv <- reactive({
#     
#     A <- XtX()
#     
#     cat("\n=========== XtX_inv Debug ===========\n")
#     cat("Dimensions :", dim(A), "\n")
#     cat("Rank       :", qr(A)$rank, "\n")
#     cat("Determinant:", det(A), "\n")
#     print(A)
#     
#     inv <- tryCatch({
#       
#       if(qr(A)$rank == nrow(A)){
#         
#         values$inverseMethod <- "Regular inverse using solve()"
#         
#         cat("Using solve()\n")
#         
#         solve(A)
#         
#       }else{
#         
#         values$inverseMethod <- "Generalized inverse using MASS::ginv()"
#         
#         cat("Using ginv()\n")
#         
#         MASS::ginv(A)
#         
#       }
#       
#     },
#     error=function(e){
#       
#       cat("ERROR in XtX_inv :",e$message,"\n")
#       
#       NULL
#       
#     })
#     
#     cat("Inverse Matrix\n")
#     print(inv)
#     
#     inv
#     
#   })
#   
#   # XtX_inv <- reactive({
#   #   
#   #   A <- XtX()
#   #   
#   #   if (qr(A)$rank == nrow(A)) {
#   #     
#   #     values$inverseMethod <- "Regular inverse using solve()"
#   #     
#   #     solve(A)
#   #     
#   #   } else {
#   #     
#   #     values$inverseMethod <- "Generalized inverse using MASS::ginv()"
#   #     
#   #     MASS::ginv(A)
#   #     
#   #   }
#   #   
#   # })
#   
#   betaHat <- reactive({
#     
#     XtX_inv() %*% XtY()
#     
#   })
#   
#   #########################################################
#   ## Store Results
#   #########################################################
#   
#   observe({
#     
#     req(
#       Xt(),
#       XtX(),
#       XtY(),
#       XtX_inv(),
#       betaHat()
#     )
#     
#     values$XT <- Xt()
#     values$XTX <- XtX()
#     values$XTY <- XtY()
#     values$XTX_INV <- XtX_inv()
#     values$beta <- betaHat()
#     
#     cat("\nMatrix operations completed successfully.\n")
#     
#   })
#   
#   #########################################################
#   ## Outputs
#   #########################################################
#   
#   output$transposeMatrix <- DT::renderDT({
#     
#     matrixDT(Xt())
#     
#   })
#   
#   output$xtxMatrix <- DT::renderDT({
#     
#     matrixDT(XtX())
#     
#   })
#   
#   output$xtyMatrix <- DT::renderDT({
#     
#     df <- data.frame(Value = as.vector(XtY()))
#     rownames(df) <- rownames(XtY())
#     
#     DT::datatable(
#       df,
#       rownames = TRUE,
#       options = list(dom = "t")
#     )
#     
#   })
#   
#   output$inverseMessage <- renderText({
#     
#     values$inverseMethod
#     
#   })
#   
#   output$inverseMatrix <- renderPrint({
#     
#     print(XtX_inv())
#     
#   })
#   
#   output$betaMatrix <- renderTable({
#     
#     beta <- round(betaHat(), 6)
#     
#     df <- data.frame(
#       Estimate = beta[, 1],
#       row.names = colnames(X())
#     )
#     
#     df
#     
#   }, rownames = TRUE)
#   
# }