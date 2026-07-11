ui <- dashboardPage(
  
  skin = "blue",
  
  dashboardHeader(
    
    title = "Linear Regression"
    
  ),
  
  dashboardSidebar(
    
    sidebarMenu(
      
      menuItem(
        "Home",
        tabName="home",
        icon=icon("home")
      ),
      
      menuItem(
        "Data Input",
        tabName="data",
        icon=icon("table")
      ),
      
      menuItem(
        "Matrix Construction",
        tabName="matrix",
        icon=icon("th")
      ),
      
      menuItem(
        "Matrix Operations",
        tabName="operations",
        icon=icon("calculator")
      ),
      
      menuItem(
        "Regression",
        tabName="regression",
        icon=icon("chart-line")
      ),
      menuItem(
        "Model Evaluation",
        tabName="evaluation",
        icon=icon("check-square")
      ),
      menuItem(
        "Plots",
        tabName="plots",
        icon=icon("chart-area")
      )
      
    )
    
  ),
  
  dashboardBody(
    
    useShinyjs(),
    
    tabItems(
      
      tabItem(
        tabName = "home",
        h2("Linear Regression Calculator")
      ),
      
      dataInputUI(),
      
      matrixConstructionUI(),
      
      matrixOperationUI(),
      
      regressionUI(),
      
      evaluationUI(),
      
      plotUI()
      
    )
    
  )
  
)