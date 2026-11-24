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
library(patchwork)


saguaro_data = read.csv("data/tumamoc_saguaros.csv") |> mutate(delta_ht = Ht1 - Ht)
saguaro_boundary = terra::project(terra::vect(st_read("data/Plot_Boundaries_1.shp")), "epsg:4269")

# Define UI for application that draws a histogram
ui <- fluidPage(

    # change to saguaro related thing
    titlePanel("Tumamoc Saguaro Growth"),

    # Sidebar with slider for year, should be able to play automatically 
    sidebarLayout(
        sidebarPanel(
            selectInput("year_selected",
                        "year_choice",
                        choices = saguaro_data |> 
                          filter(year != 2022) |> #2022 doesnt have complete height data right now so it's not worth plotting 
                          select(year) |> 
                          unique() |> 
                          pull(),
                        selected = 1964)),
            mainPanel(plotOutput("growth_map"), plotOutput("growth_plot"))))

# Define server logic required to draw map + cactus points 
server <- function(input, output) {

    output$growth_map <- renderPlot({
        
        # map of growth per region per year 
        ggplot() + 
          geom_spatvector(data = saguaro_boundary, 
                          fill = "black") +
          geom_point(data = saguaro_data|>
                       filter(year == input$year_selected), 
                     aes(x = Lon,
                         y = Lat, 
                         color = delta_ht), size = .25) +
          scale_color_gradient2(low = "red", 
                                mid = "yellow", 
                                high = "green3",
                                midpoint = 0,
                                limits = c(-5,5))+
          theme_classic()+
          scale_x_continuous(breaks = c(-111.0135, -111))+
          scale_y_continuous(breaks = c(32.225,32.210)) + 
          labs(x = "Longitude", 
             y = "Latitude", 
             color = "Saguaro Growth")
    })
    
    output$growth_plot = renderPlot({
    # plot of growth vs position of each cactus. probably won't use cuz it's not very informative  
     #east_vs_ht = saguaro_data |> 
       # filter(year == input$year_selected) |> 
       # group_by(Plot) |> 
       # ggplot(aes(x = scaledeastness, y = delta_ht, color = Plot)) +
      #  geom_point()
      
     #north_vs_ht = saguaro_data |> 
      # filter(year == input$year_selected) |> 
      # group_by(Plot) |> 
      # ggplot(aes(x = scalednorthness, y = delta_ht, color = Plot)) +
      # geom_point()
     
    # east_vs_ht|north_vs_ht
      
      saguaro_data |> filter(year == input$year_selected) |> ggplot(aes(x = Plot, y = delta_ht, fill = Plot)) + geom_boxplot(outliers = FALSE) + theme_classic()
      
    })
}

# Run the application 
shinyApp(ui = ui, server = server)
