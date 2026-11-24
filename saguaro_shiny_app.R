#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(tidyverse)
library(terra)
library(sf)


saguaro_data = read.csv("data/tumamoc_saguaros.csv")
saguaro_boundary = st_read("data/Plot_Boundaries_1.shp")

# Define UI for application that draws a histogram
ui <- fluidPage(

    # change to saguaro related thing
    titlePanel("Old Faithful Geyser Data"),

    # Sidebar with slider for year, should be able to play automatically 
    sidebarLayout(
        sidebarPanel(
            selectInput("year",
                        "year_choice",
                        choices = saguaro_data |> select(year) |> unique() |> pull(),
                        selected = 1964
                        
        ),

        # display 
        mainPanel(
           plotOutput("distPlot")
        )
    )
)
)

# Define server logic required to draw map + cactus points 
server <- function(input, output) {

    output$distPlot <- renderPlot({
        # ggplot of whatever
        x    <- faithful[, 2]
        bins <- seq(min(x), max(x), length.out = input$bins + 1)

        # maps, climate data relations 
        hist(x, breaks = bins, col = 'darkgray', border = 'white',
             xlab = 'Waiting time to next eruption (in mins)',
             main = 'Histogram of waiting times')
    })
}

# Run the application 
shinyApp(ui = ui, server = server)
