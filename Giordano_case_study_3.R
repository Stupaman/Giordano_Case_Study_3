#Case study 3 (Final project)
#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(rpart)
library(rpart.plot)

# Define UI for application ----------------------
ui = fluidPage(
  
  # Application title------------------------------------------
  titlePanel("New and Used Car Sales 2024"),
  
  mainPanel(
    tabsetPanel(
      #About Tab---------------------------
      tabPanel("About",
               
               h3("Overview"),
               
               p("This application aims to use car sale data from 2024 to determine best",
                 "prices for both new and used cars."),
               
               h3("Motivation"),
               
               p("Car shopping is something that should be an exciting experience for most people,",
                 "however the reality is that it is often stressful due to the variable prices of cars.",
                 "People will often worry about whether prices being offered by the dealership are fair",
                 "or not. Luckily, we now live in a time where pricing is publicly available and easily",
                 "accessible, which can be used to help buyers purchase new and used vehicles at a fair price."),
               
               h3("The Dataset"),
               
               p("The dataset was found from kaggle.com and contains U.S. car sales in 2024, which",
                 "was the most recent year available. The dataset contains over 144,000 sold vehicles,",
                 "with each vehicle including the year, make, model, mileage, and price information."),
               
               h3("The Algorithm"),
               
               p("Two comparisons were created to help shoppers visualize pricing data, with the first",
                 "being a histogram chart for new car prices for a given make and model. Histogram charts were",
                 "chosen to compare new car prices with an anticipation of a bell curve congregating around the average",
                 "car price for a given make and model. The second comparison utilizes a regression algorithm to predict",
                 "the price of a used car when given a make, model, and target mileage."),
               
               h3("Regression Details"),
      
              p("Linear regression offers the ability to predict a resulting output from unknown input points using",
              "a linear relationship line to fit the existing data with minimal error. The challenge with trying to",
              "fit linear regression to the price vs mileage data is that the relationship is nonlinear. In general,",
              "used car prices diminish quickly within the early lifespan of the vehicle but stabalize over time, which",
              "allow for a log(price) vs mileage comparision to be done instead. This log(price) vs mileage relationship",
              "can be fit with linear regression, and can be used to generate a log(price) value from an input mileage point",
              "which can then be converted back into a normal price point."),
      ),
      #Dataset Tab---------------------------
      
      tabPanel("Dataset",
               
               h2("2024 US Sales Overview"),
               
               fluidRow(
                 column(4,h4("Total Car Sales"),textOutput("n_Cars")),
                 
                 column(4,h4("New Cars"),textOutput("n_New")),
                 
                 column(4,h4("Used Cars"),textOutput("n_Used")),
                 
                 column(4,h4("Certified Pre Owned"),textOutput("n_Certified")),
                 
                 column(4,h4("Makes"),textOutput("n_Makes")),
                 
                 column(4,h4("Models"),textOutput("n_Models"))),
               
               br(),
               
               h3("Summary Statistics"),
               
               tableOutput("data_summary")),
      
      
      
      #Explore Data Tab---------------------------
      
      tabPanel("New Car Prices",
               
               h2("New Car Price Breakdown"),
               
               textInput(
                 inputId="makeName",
                 label="Make",
                 placeholder = "Enter Make (Case Sensitive)"
               ),
               
               verbatimTextOutput("Acura"),
               
               textInput(
                 inputId="modelName",
                 label="Model",
                 placeholder = "Enter Model (Case Sensitive)"
               ),
               actionButton(
                 inputId = "new_button",
                 label = "Get New Car Prices",
                 class = "btn-primary"
               ),
               plotOutput("distPlot",height="550px")),
      
      tabPanel("Used Car Prices",
               
               h2("Used Car Price Predictor"),
               
               textInput(
                 inputId="makeNameUsed",
                 label="Make",
                 placeholder = "Enter Make (Case Sensitive)"
               ),
               
               verbatimTextOutput("Acura"),
               
               textInput(
                 inputId="modelNamUsed",
                 label="Model",
                 placeholder = "Enter Model (Case Sensitive)"
               ),
               
               sliderInput(
                 inputId="mile_marker",
                 label="mileage",
                 min=0,
                 max=200000,
                 value=50000,
                 step=5000
               ),
               
               actionButton(
                 inputId = "used_button",
                 label = "Run Prediction",
                 class = "btn-primary"
               ),
               #plotOutput("distPlot",height="550px")
      ),
      
      
      
      
      
    )
  )  
)


# Define server logic ------------------
library(shiny)
library(rpart)
library(rpart.plot)
library(dplyr)

#Load The Data-----------
carList=read.csv("Car_Dataset.csv")

#Create Target Variable------------
carList$Status = factor(carList$Status)
#carList$Legendary=factor(pokemon$Legendary,levels=c(FALSE,TRUE),labels=c("Non-Legendary","Legendary"))

#server-----------------
server = function(input, output, session) {
  
  #Dataset Info-------------------
  
  output$n_Cars=renderText((nrow(carList)))
  
  output$n_New=renderText({sum(carList$Status=="New")})
  
  output$n_Used=renderText({sum(carList$Status=="Used")})
  
  output$n_Certified=renderText({sum(carList$Status=="Certified")})
  
  output$n_Makes=renderText(length(unique(carList$Brand)))
  
  output$n_Models=renderText(length(unique(carList$Model)))
  
  
  #Summary Statistics--------------------
  
  output$data_summary=renderTable({data.frame(
    Variable =c("Year","Mileage","Price"),
    Mean= c(mean(carList$Year),mean(carList$Mileage),mean(carList$Price)),
    Median= c(median(carList$Year),median(carList$Mileage),median(carList$Price)),
    Minimum= c(min(carList$Year),min(carList$Mileage),min(carList$Price)),
    Maximum= c(max(carList$Year),max(carList$Mileage),max(carList$Price))
  )})
  
  
  #Exploring the Data Plot----------
  #output$makeName = renderText({input.text})
  carListNewFilter = carList %>% filter(Status == "New")
  carListMakeFilter = reactive({
    carListNewFilter %>% filter(Brand == input$makeName)
  })
  carListModelFilter = reactive({
    carListNewFilter %>% filter(Model == input$modelName)
  })  
  
  output$distPlot=renderPlot({
    carListModel = carListModelFilter()
    x = carListModel$Price
    bins = seq(min(x), max(x), length.out = 11)
    hist(x, breaks = bins, col = "#007bc2", border = "white",
         xlab = "Vehicle Price",
         main = "Price Distribution")
  }) |>
  bindEvent(input$new_button)
}

# Run the application 
shinyApp(ui = ui, server = server)
 