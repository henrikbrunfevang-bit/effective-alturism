library(shiny)
library(dplyr)
library(maps)
library(mapproj)

cluster_map <- read.csv("../cluster_for_map.csv")

function(input, output, session) {
  
  # Get data from the latest year (can be added as user selection)
  data <- data[data$Year == 2019,]
  
  # Set deaths per cause as portion of total deaths in the country
  data[, c(4:34)] <- data[, c(4:34)] / rowSums(data[, c(4:34)])
  
  observe({
    if(input$selectall == 0) return(NULL) 
    else if (input$selectall%%2 == 0)
    {
      updateCheckboxGroupInput(
        session,
        "clusteringDiseases",
        "Select diseases for clustering",
        choices=c(colnames(data[, 4:34])))
    }
    else
    {
      updateCheckboxGroupInput(
        session,
        "clusteringDiseases",
        "Select diseases for clustering",
        choices=c(colnames(data[, 4:34])),
        selected=c(colnames(data[, 4:34])))
    }
  })
  
  # Perform PCA on the selected diseases and choose the top two PCs
  pca <- reactive({
    prcomp(data[,c(input$clusteringDiseases)])
  })
  
  # Reset index for merging with the rest of the data
  # rownames(data2) <- 1:nrow(data2)
  
  # data_disdim2 <- merge(data[, c(1:3)], pca_dim2, by="row.names")
  
  clusters <- reactive({
    kmeans(data.frame(pca()$x[, 1:2]), input$numberOfClusters)
  })
  
  output$clusterPlot <- renderPlot({
    palette(c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3",
              "#FF7F00", "#FFFF33", "#A65628", "#F781BF", "#999999"))
    
    par(mar = c(5.1, 4.1, 0, 1))
    plot(data.frame(pca()$x[, 1:2]),
         col = clusters()$cluster,
         pch = 20, cex = 3)
    points(clusters()$centers, pch = 4, cex = 4, lwd = 4)
  })
  
  output$varianceCoverage <- renderText({
    paste("Percentage of variance captured with PCs: ", cumsum(pca()$sdev^2 / sum(pca()$sdev^2))[2])
  })
  
  output$clusterWorldMap <- renderPlot({
    map("world", regions = data$Country.Territory, fill = TRUE, col = clusters()$cluster)
  })
}