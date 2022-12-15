library(shiny)

fluidPage(
  
  # App title ----
  titlePanel("Causes of death in the world"),
  
  # Sidebar layout with input and output definitions ----
  sidebarLayout(
    
    # Sidebar panel for inputs ----
    sidebarPanel(
      
      # Input: Slider for the number of bins ----
      checkboxGroupInput(
        "clusteringDiseases",
        "Select diseases for clustering",
        choices = c(
          "Malaria" = "Malaria",
          "Meningitis" = "Meningitis"
          )
      ),
      numericInput("numberOfClusters", "Number of clusters", value=3, min=1, max=9)
      
    ),
    
    # Main panel for displaying outputs ----
    mainPanel(

      plotOutput(outputId = "clusterPlot")
      
    )
  )
)