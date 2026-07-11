#==========================================================
# Plots Module
#==========================================================

library(shiny)
library(plotly)

#----------------------------------------------------------
# UI
#----------------------------------------------------------

plotUI <- function(){
  
  tabItem(
    
    tabName = "plots",
    
    fluidRow(
      
      box(
        width = 12,
        title = "Model Fit Scatter Plot",
        status = "primary",
        solidHeader = TRUE,
        
        plotlyOutput("scatterPlot", height = "450px")
        
      )
      
    ),
    
    fluidRow(
      
      box(
        width = 6,
        title = "Residual Plot",
        status = "success",
        solidHeader = TRUE,
        
        plotOutput("residualPlot", height = "350px")
        
      ),
      
      box(
        width = 6,
        title = "Histogram of Residuals",
        status = "success",
        solidHeader = TRUE,
        
        plotOutput("histResiduals", height = "350px")
        
      )
      
    ),
    
    fluidRow(
      
      box(
        width = 6,
        title = "Normal Q-Q Plot",
        status = "warning",
        solidHeader = TRUE,
        
        plotOutput("qqPlot", height = "350px")
        
      ),
      
      box(
        width = 6,
        title = "Residual Summary",
        status = "warning",
        solidHeader = TRUE,
        
        verbatimTextOutput("residualSummary")
        
      )
      
    )
    
  )
  
}

#----------------------------------------------------------
# SERVER
#----------------------------------------------------------

plotServer <- function(input, output, session, values){
  
  ##-----------------------------------------
  ## Predicted Values
  ##-----------------------------------------
  
  fittedValues <- reactive({
    req(values$X, values$beta)
    as.vector(values$X %*% values$beta)
  })
  
  ##-----------------------------------------
  ## Residuals
  ##-----------------------------------------
  
  residuals <- reactive({
    req(values$Y, fittedValues())
    as.vector(values$Y) - fittedValues()
  })
  
  ##-----------------------------------------
  ## Scatter Plot
  ##-----------------------------------------
  
  output$scatterPlot <- renderPlotly({
    req(values$data, values$response, values$predictors, fittedValues())
    
    df <- values$data
    df$Predicted <- fittedValues()
    df$Observed <- df[[values$response]]
    
    # Check if it is a Simple or Multiple Linear Regression
    if (length(values$predictors) == 1) {
      
      # Simple Linear Regression: Plot X vs Y
      x_var <- values$predictors[1]
      
      p <- plot_ly(
        data = df,
        x = ~get(x_var),
        y = ~Observed,
        type = "scatter",
        mode = "markers",
        name = "Observed",
        marker = list(color = '#1f77b4', size = 8)
      ) %>%
        add_lines(
          x = ~get(x_var),
          y = ~Predicted,
          name = "Regression Line",
          line = list(color = 'red', width = 2)
        ) %>%
        layout(
          xaxis = list(title = x_var),
          yaxis = list(title = values$response)
        )
      
    } else {
      
      # Multiple Linear Regression: Plot Predicted vs Observed
      p <- plot_ly(
        data = df,
        x = ~Predicted,
        y = ~Observed,
        type = "scatter",
        mode = "markers",
        name = "Observed",
        marker = list(color = '#1f77b4', size = 8)
      ) %>%
        add_lines(
          x = ~Predicted,
          y = ~Predicted, # Perfect fit line y = x
          name = "Perfect Fit (y = x)",
          line = list(dash = 'dash', color = 'red', width = 2)
        ) %>%
        layout(
          xaxis = list(title = "Predicted Values"),
          yaxis = list(title = paste("Observed", values$response))
        )
      
    }
    
    p
    
  })
  
  ##-----------------------------------------
  ## Residual Plot
  ##-----------------------------------------
  
  output$residualPlot <- renderPlot({
    req(fittedValues(), residuals())
    
    plot(
      fittedValues(),
      residuals(),
      pch = 19,
      col = "dodgerblue",
      xlab = "Predicted Values",
      ylab = "Residuals",
      main = "Residuals vs Predicted"
    )
    
    abline(h = 0, lty = 2, col = "red", lwd = 2)
    
  })
  
  ##-----------------------------------------
  ## Histogram
  ##-----------------------------------------
  
  output$histResiduals <- renderPlot({
    req(residuals())
    
    hist(
      residuals(),
      main = "Histogram of Residuals",
      xlab = "Residual",
      col = "lightblue",
      border = "white"
    )
    
  })
  
  ##-----------------------------------------
  ## QQ Plot
  ##-----------------------------------------
  
  output$qqPlot <- renderPlot({
    req(residuals())
    
    qqnorm(
      residuals(),
      pch = 19,
      col = "darkgray",
      main = "Normal Q-Q Plot"
    )
    
    qqline(
      residuals(),
      col = "red",
      lwd = 2
    )
    
  })
  
  ##-----------------------------------------
  ## Summary
  ##-----------------------------------------
  
  output$residualSummary <- renderPrint({
    req(residuals())
    
    summary(residuals())
    
  })
  
}