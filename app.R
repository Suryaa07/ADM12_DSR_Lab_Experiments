
library(shiny)
library(MASS)

# Load saved model
b <- readRDS("bike_model.rds")
model <- b$model
mi <- b$month_info
lv <- b$levels

# Prepare prediction data
make_data <- function(month,hours,day,weather) {
  m <- mi[mi$mnth==month,]
  data.frame(
    hr_f=factor(hours,levels=0:23),
    workingday=factor(day,levels=lv$workingday),
    season=factor(m$season,levels=lv$season),
    weather=factor(weather,levels=lv$weather),
    temp_c=m$temp_c,hum_pct=m$hum_pct,
    wind_kmh=m$wind_kmh
  )
}

# Dashboard interface
ui <- fluidPage(
  titlePanel("Bike Sharing Demand Planner"),
  sidebarLayout(
    sidebarPanel(
      selectInput("month","Month",lv$mnth,selected="July"),
      sliderInput("hour","Hour",0,23,17),
      radioButtons("day","Working Day",
                   c("Yes"="yes","No"="no")),
      selectInput("weather","Weather",lv$weather)
    ),
    mainPanel(
      h3(textOutput("prediction")),
      plotOutput("profile"),
      plotOutput("weather_plot"),
      tableOutput("busy")
    )
  )
)

# Dashboard calculations
server <- function(input,output) {
  
  daily <- reactive({
    d <- make_data(input$month,0:23,
                   input$day,input$weather)
    mu <- predict(model,d,type="response")
    data.frame(hour=0:23, rentals=mu,
               low=qnbinom(.05,b$theta,mu=mu),
               high=qnbinom(.95,b$theta,mu=mu))
  })
  
  output$prediction <- renderText({
    x <- daily()
    p <- x[x$hour==input$hour,]
    paste("Expected rentals:",round(p$rentals),
          "| 90% range:",p$low,"to",p$high)
  })
  
  output$profile <- renderPlot({
    x <- daily()
    plot(x$hour,x$rentals,type="b",
         main="Predicted Demand by Hour",
         xlab="Hour",ylab="Expected Rentals")
    lines(x$hour,x$low,lty=2,col="blue")
    lines(x$hour,x$high,lty=2,col="red")
  })
  
  output$weather_plot <- renderPlot({
    w <- lv$weather
    d <- make_data(input$month,input$hour,
                   input$day,w)
    p <- predict(model,d,type="response")
    barplot(p,names.arg=w,main="Demand by Weather",
            ylab="Expected Rentals",las=2)
  })
  
  output$busy <- renderTable({
    head(daily()[order(-daily()$rentals),],5)
  })
}

shinyApp(ui,server)
