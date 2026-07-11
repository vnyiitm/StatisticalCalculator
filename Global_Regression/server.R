server <- function(input, output, session){
  
  values <- reactiveValues(
    
    data = NULL,
    
    response = NULL,
    
    predictors = NULL,
    
    X = NULL,
    
    Y = NULL,
    
    XT = NULL,
    
    XTX = NULL,
    
    XTY = NULL,
    
    XTX_INV = NULL,
    
    beta = NULL,
    
    inverseMethod = NULL
    
  )
  
  dataInputServer(
    input,
    output,
    session,
    values
  )
  
  matrixConstructionServer(
    input,
    output,
    session,
    values
  )
  
  matrixOperationServer(
    input,
    output,
    session,
    values
  )
  
  regressionServer(
    input,
    output,
    session,
    values
  )
  
  evaluationServer(
    input, 
    output, 
    session, 
    values)
  
  plotServer(
    input,
    output,
    session,
    values
  )
  
}