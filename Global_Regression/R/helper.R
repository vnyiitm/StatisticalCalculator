#==========================================================
# Helper Functions
# Linear Regression Tutor
#==========================================================

#----------------------------------------------------------
# Design Matrix
#----------------------------------------------------------

getDesignMatrix <- function(data){
  
  cbind(
    Intercept = 1,
    X = data$X
  )
  
}

#----------------------------------------------------------
# Response Vector
#----------------------------------------------------------

getResponseVector <- function(data){
  
  matrix(
    data$Y,
    ncol = 1
  )
  
}

#----------------------------------------------------------
# X'X
#----------------------------------------------------------

getXTX <- function(data){
  
  X <- getDesignMatrix(data)
  
  t(X) %*% X
  
}

#----------------------------------------------------------
# X'Y
#----------------------------------------------------------

getXTY <- function(data){
  
  X <- getDesignMatrix(data)
  
  Y <- getResponseVector(data)
  
  t(X) %*% Y
  
}

#----------------------------------------------------------
# Regression Coefficients
#----------------------------------------------------------

getBeta <- function(data){
  
  solve(getXTX(data)) %*% getXTY(data)
  
}

#----------------------------------------------------------
# Predicted Values
#----------------------------------------------------------

getPredicted <- function(data){
  
  X <- getDesignMatrix(data)
  
  beta <- getBeta(data)
  
  as.vector(X %*% beta)
  
}

#----------------------------------------------------------
# Residuals
#----------------------------------------------------------

getResiduals <- function(data){
  
  data$Y - getPredicted(data)
  
}