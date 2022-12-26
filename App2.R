library(shiny)
library(ggplot2)
library(dplyr)
require(reshape2)

dataFile1 <- read.csv("cause_of_deaths.csv")
colnames(dataFile1)

allDiseases <- c(
  "Meningitis",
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
  "Acute Hepatitis")

allCountries <- c(
  "Afghanistan",
  "Albania",
  "Algeria",
  "American Samoa",
  "Andorra",
  "Angola",
  "Antigua and Barbuda",
  "Argentina",
  "Armenia",
  "Australia",
  "Austria",
  "Azerbaijan",
  "Bahamas",
  "Bahrain",
  "Bangladesh",
  "Barbados",
  "Belarus",
  "Belgium",
  "Belize",
  "Benin",
  "Bermuda",
  "Bhutan",
  "Bolivia",
  "Bosnia and Herzegovina",
  "Botswana",
  "Brazil",
  "Brunei",
  "Bulgaria",
  "Burkina Faso",
  "Burundi",
  "Cambodia",
  "Cameroon",
  "Canada",
  "Cape Verde",
  "Central African Republic",
  "Chad",
  "Chile",
  "China",
  "Colombia",
  "Comoros",
  "Congo",
  "Cook Islands",
  "Costa Rica",
  "Cote d'Ivoire",
  "Croatia",
  "Cuba",
  "Cyprus",
  "Czechia",
  "Democratic Republic of Congo",
  "Denmark",
  "Djibouti",
  "Dominica",
  "Dominican Republic",
  "Ecuador",
  "Egypt",
  "El Salvador",
  "Equatorial Guinea",
  "Eritrea",
  "Estonia",
  "Eswatini",
  "Ethiopia",
  "Fiji",
  "Finland",
  "France",
  "Gabon",
  "Gambia",
  "Georgia",
  "Germany",
  "Ghana",
  "Greece",
  "Greenland",
  "Grenada",
  "Guam",
  "Guatemala",
  "Guinea",
  "Guinea-Bissau",
  "Guyana",
  "Haiti",
  "Honduras",
  "Hungary",
  "Iceland",
  "India",
  "Indonesia",
  "Iran",
  "Iraq",
  "Ireland",
  "Israel",
  "Italy",
  "Jamaica",
  "Japan",
  "Jordan",
  "Kazakhstan",
  "Kenya",
  "Kiribati",
  "Kuwait",
  "Kyrgyzstan",
  "Laos",
  "Latvia",
  "Lebanon",
  "Lesotho",
  "Liberia",
  "Libya",
  "Lithuania",
  "Luxembourg",
  "Madagascar",
  "Malawi",
  "Malaysia",
  "Maldives",
  "Mali",
  "Malta",
  "Marshall Islands",
  "Mauritania",
  "Mauritius",
  "Mexico",
  "Micronesia",
  "Moldova",
  "Monaco",
  "Mongolia",
  "Montenegro",
  "Morocco",
  "Mozambique",
  "Myanmar",
  "Namibia",
  "Nauru",
  "Nepal",
  "Netherlands",
  "New Zealand",
  "Nicaragua",
  "Niger",
  "Nigeria",
  "Niue",
  "North Korea",
  "North Macedonia",
  "Northern Mariana Islands",
  "Norway",
  "Oman",
  "Pakistan",
  "Palau",
  "Palestine",
  "Panama",
  "Papua New Guinea",
  "Paraguay",
  "Peru",
  "Philippines",
  "Poland",
  "Portugal",
  "Puerto Rico",
  "Qatar",
  "Romania",
  "Russia",
  "Rwanda",
  "Saint Kitts and Nevis",
  "Saint Lucia",
  "Saint Vincent and the Grenadines",
  "Samoa",
  "San Marino",
  "Sao Tome and Principe",
  "Saudi Arabia",
  "Senegal",
  "Serbia",
  "Seychelles",
  "Sierra Leone",
  "Singapore",
  "Slovakia",
  "Slovenia",
  "Solomon Islands",
  "Somalia",
  "South Africa",
  "South Korea",
  "South Sudan",
  "Spain",
  "Sri Lanka",
  "Sudan",
  "Suriname",
  "Sweden",
  "Switzerland",
  "Syria",
  "Taiwan",
  "Tajikistan",
  "Tanzania",
  "Thailand",
  "Timor",
  "Togo",
  "Tokelau",
  "Tonga",
  "Trinidad and Tobago",
  "Tunisia",
  "Turkey",
  "Turkmenistan",
  "Tuvalu",
  "Uganda",
  "Ukraine",
  "United Arab Emirates",
  "United Kingdom",
  "United States",
  "United States Virgin Islands",
  "Uruguay",
  "Uzbekistan",
  "Vanuatu",
  "Venezuela",
  "Vietnam",
  "Yemen",
  "Zambia",
  "Zimbabwe")

ui <-fluidPage(
  titlePanel("Plot diseases by country"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("slider", 
                  h3("Select time period"),
                  min=1990, 
                  max=2019,
                  step=1,
                  value = c(1990, 2019)),
      selectInput("disease", 
                  h3("Select disease:"), 
                  choices=allDiseases
                  ),
      h3("Choose countries:"),
      checkboxInput("checkbox", "Sum of countries", value=FALSE),
      actionLink("selectAll", "Select/Deselect all countries", value=FALSE),
      checkboxGroupInput("country", 
                         "",
                         choices = allCountries)
      
    ),
    mainPanel(textOutput("textOut"),
              plotOutput("diagram")
    )
    
  )
)

server <- function(input, output, session){
  
  observe({
    if(input$selectAll==0)return(NULL)
    else if(input$selectAll%%2==0){
      updateCheckboxGroupInput(session, 
                               "country", 
                               "", 
                               choices = allCountries)
    } else{
      updateCheckboxGroupInput(session, 
                               "country", 
                               "", 
                               choices = allCountries, 
                               selected=allCountries)
    }
  })
  
  output$textOut <- renderText({
    #dataFile2 <- dataFile1[dataFile1$Year >= input$slider[1],]
    #dataFile2 <- dataFile2[dataFile2$Year <= input$slider[2],]
    #dataFile2 <- dataFile2[dataFile2$Country.Territory == input$country,]
    #years <- input$slider[1]:input$slider[2]
    #dataFile2 <- dataFile2[,input$disease]
    dataFile2 <- dataFile1[dataFile1$Country.Territory %in% input$country,]
    dataFile2 <- dataFile2[dataFile2$Year >= input$slider[1],]
    dataFile2 <- dataFile2[dataFile2$Year <= input$slider[2],]
    dataFile2 <- dataFile2[,input$disease]
    #colSums(dataFile2)
    #group_by(dataFile2,dataFile1$Year)

    paste(dataFile2)
  })
  
  output$diagram <- renderPlot({
    dataFile2 <- dataFile1[dataFile1$Country.Territory %in% input$country,]
    dataFile2 <- dataFile2[dataFile2$Year >= input$slider[1],]
    dataFile2 <- dataFile2[dataFile2$Year <= input$slider[2],]
    dataFile2 <- dataFile2[,input$disease]
    
    years <- input$slider[1]:input$slider[2]
    

    
    if(input$checkbox){
      #gruppere paa years, og saa summe sammen hvert aar
      #group_by(dataFile2)
      #dataFile2 <- merge_v(dataFile2, dataFile$Year)
      df <- data.frame(time=years, colSums())
      ggplot(df, aes(years, y=colSums())) + geom_line()
      df <- data.frame(time=years, colSums(dataFile2[input$country,]))
      ggplot(df, aes(years, y=rowSums(dataFile2[,input$disease]))) + geom_line()
    }
    else{
      df <- data.frame(time=years, dataFile2[])
      df <- melt(df, id.vars = 'time', variable.name = 'series')
      diff <- input$slider[2] - input$slider[1]
      i <- 1
      df2 <- data.frame()
      while(i <= length(df)){
        list <- i:i+diff
        df2 <- cbind(df2, )
      }
      ggplot(df, aes(time, value)) + geom_line(aes(colour = series))
    }
    
  })
  

}

shinyApp(ui = ui, server = server)