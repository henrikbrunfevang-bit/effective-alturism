library(shiny)

choiceNames = c("Meningitis",
                "Alzheimer's Disease and Other Dementias",
                "Parkinson's Disease",
                "Nutritional Deficiencies",
                "Malaria",
                "Drowning",
                "Interpersonal Violence",
                "Maternal Disorders",
                "HIV/AIDS",
                "Drug Use Disorders",
                "Tuberculosis",
                "Cardiovascular Diseases",
                "Lower Respiratory Infections",
                "Neonatal Disorders",
                "Alcohol Use Disorders",
                "Self-harm",
                "Exposure to Forces of Nature",
                "Diarrheal Diseases",
                "Environmental Heat and Cold Exposure",
                "Neoplasms",
                "Conflict and Terrorism",
                "Diabetes Mellitus",
                "Chronic Kidney Disease",
                "Poisonings",
                "Protein-Energy Malnutrition",
                "Road Injuries",
                "Chronic Respiratory Diseases",
                "Cirrhosis and Other Chronic Liver Diseases",
                "Digestive Diseases",
                "Fire, Heat, and Hot Substances",
                "Acute Hepatitis"
)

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
        selected = c("Malaria", "Meningitis"),
        width = ,
        choiceValues = c(colnames(data[, 4:34])),
        choiceNames = choiceNames
      ),
      actionLink("selectall","Select All"),
      numericInput("numberOfClusters", "Number of clusters", value=3, min=1, max=9)
    ),
    
    # Main panel for displaying outputs ----
    mainPanel(
      textOutput("varianceCoverage"),
      plotOutput("clusterPlot"),
      plotOutput("clusterWorldMap")
    )
  )
)