library(shiny)
library(ggplot2)
library(dplyr)
require(reshape2)

dataFile1 <- read.csv("cause_of_deaths.csv")
colnames(dataFile1)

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
  "Zimbabwe"
)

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

ui <-fluidPage(
  titlePanel("Plot diseases by country"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("slider", 
                  h3("Select time period"),
                  min=1990, 
                  max=2019,
                  step=1,
                  sep="",
                  value = c(1990, 2019)),
      selectInput("country", 
                  h3("Select country:"), 
                  choices=allCountries
                  ),
      h3("Choose diseases:"),
      checkboxInput("aggregate_diseases", "Sum of diseases", value=FALSE),
      actionLink("selectAll", "Select/Deselect all diseases", value=FALSE),
      checkboxGroupInput("disease", 
                         "",
                         choiceValues = c(colnames(dataFile1[,4:34])),
                         choiceNames = allDiseases
                         )
      
      ),
    mainPanel(plotOutput("diagram")
              )
    
  )
  
)

server <- function(input, output, session){
  
  data_filtered <- reactive({
    dataFile2 <- dataFile1[dataFile1$Year >= input$slider[1],]
    dataFile2 <- dataFile2[dataFile2$Year <= input$slider[2],]
    dataFile2 <- dataFile2[dataFile2$Country.Territory == input$country,]
    dataFile2 <- dataFile2[,input$disease]
  })
  
  years <- reactive({
    years <- input$slider[1]:input$slider[2]
  })
  
  observe({
    if(input$selectAll==0)return(NULL)
    else if(input$selectAll%%2==0){
      updateCheckboxGroupInput(session, "disease", "", 
                               choiceValues = c(colnames(dataFile1[,4:34])), 
                               choiceNames = allDiseases)
    } else{
      updateCheckboxGroupInput(session, 
                          "disease", 
                          "", 
                          choiceValues = c(colnames(dataFile1[,4:34])),
                          choiceNames = allDiseases, 
                          selected=c(colnames(dataFile1[,4:34])))
    }
  })
  
  plot_height <- reactive({
    if (input$aggregate_diseases) {
      400
    } else {
      400 + floor(length(input$disease) / 3) * 30
    }
  })
  
  observe({output$diagram <- renderPlot({
    if(length(input$disease)>0){
      dataFile2 <- data_filtered()
      years <- years()
      
      if(input$aggregate_diseases){
        df <- data.frame(time=years, rowSums(dataFile2[,input$disease]))
        ggplot(df, aes(x=years, y=rowSums(dataFile2[,input$disease]))) + 
          geom_line() + 
          geom_point() + 
          theme(legend.position="bottom") + 
          labs(x="Years", y="Number of deaths") + 
          ggtitle(input$country)
      } else{
        if(length(input$disease)==1){
          df <- data.frame(years, dataFile2)
          df <- melt(df, id.vars = 'years', variable.name = 'series')
          ggplot(df, aes(x=years, y=value)) + 
            geom_line(aes(colour = series)) + 
            geom_point(aes(colour = series)) + 
            theme(legend.position="bottom", legend.margin=margin(t = 0, unit='cm')) + 
            labs(x="Years", y="Number of deaths", colour="Diseases") + 
            ggtitle(input$country) +
            scale_color_manual(values=c("black"), 
                               labels=c(input$disease))
        } else{
          df <- data.frame(years, dataFile2)
          df <- melt(df, id.vars = 'years', variable.name = 'series')
          ggplot(df, aes(x=years, y=value)) + 
            geom_line(aes(colour = series)) + 
            geom_point(aes(colour = series)) + 
            theme(legend.position="bottom", legend.margin=margin(t = 0, unit='cm')) + 
            labs(x="Years", y="Number of deaths", colour="Diseases") + 
            guides(colour=guide_legend(ncol=3)) +
            ggtitle(input$country)
        }
        
      }
    }
    
  }, height=plot_height())})
}

shinyApp(ui = ui, server = server)
