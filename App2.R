library(shiny)
library(ggplot2)
library(dplyr)
require(reshape2)

dataFile1 <- read.csv("cause_of_deaths.csv")
colnames(dataFile1)

valueCountries <- unique(c(rownames(dataFile1$Country.Territory)))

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
                  sep="",
                  value = c(1990, 2019)),
      selectInput("disease", 
                  h3("Select disease:"),
                  choices = c(colnames(dataFile1[,4:34]))
                  ),
      h3("Choose countries:"),
      checkboxInput("aggregate_countries", "Sum of countries", value=FALSE),
      actionLink("selectAll", "Select/Deselect all countries", value=FALSE),
      checkboxGroupInput("country", 
                         "",
                         choices = allCountries)
      
    ),
    mainPanel(
                  plotOutput("diagram")
    )
    
  )
)

server <- function(input, output, session){
  
  data_filtered <- reactive({
    dataFile1[dataFile1$Country.Territory %in% input$country & dataFile1$Year >= input$slider[1]
              & dataFile1$Year <= input$slider[2],c(input$disease, "Country.Territory", "Year")]
  })
  
  plot_height <- reactive({
    if (input$aggregate_countries) {
      400
    } else {
      400 + floor(length(input$country) / 5) * 30
    }
  })
  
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
  
  observe({output$diagram <- renderPlot({
    data <- data_filtered()
    colnames(data) <- c("Number_of_deaths", "Country", "Year")
    
    if (input$aggregate_countries) {
      data <- aggregate(data$Number, by=list(Year=data$Year), FUN=sum)
      colnames(data) <- c("Year", "Number_of_deaths")
      ggplot(data=data,
             mapping = aes(x=Year, y=Number_of_deaths)) +
        geom_line() +
        geom_point() +
        theme(legend.position="bottom") +
        labs(x="Years", y="Number of deaths")
    } else {
      ggplot(data=data,
             mapping = aes(x=Year, y=Number_of_deaths, group=Country)) +
        geom_line(aes(colour = Country)) +
        geom_point(aes(colour = Country)) +
        theme(legend.position="bottom") +
        labs(x="Years", y="Number of deaths")
    }
  }, height = plot_height())})
}

shinyApp(ui = ui, server = server)
