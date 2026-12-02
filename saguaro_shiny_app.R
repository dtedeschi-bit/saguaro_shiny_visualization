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
library(tidyterra)
library(sf)
library(patchwork)
library(shinyWidgets)
library(bslib)
library(ggnewscale)




#dataset used for growth mapping

saguaro_data_growth = read.csv("data/tumamoc_saguaros.csv") |> 
  mutate(delta_ht = Ht1 - Ht) |> 
  filter(is.na(delta_ht) != TRUE)


#dataset used specifically for saguaro death mapping

saguaro_data_death = read.csv("data/tumamoc_saguaros.csv") |> 
  mutate(delta_ht = Ht1 - Ht)


# plot boundaries 

saguaro_boundary = terra::project(terra::vect(st_read("data/Boundaries.shp")), 
                                  "epsg:4269")


#background satelite image for some of the plots: 


#extent of plot boundaries
sat_rast_ext_adjust = ext(c(-111.01358873725501, -110.99981757502329, 32.207015795415828, 32.224872600198047))

tumamoc_sat_rast = get_tiles(
  x = sat_rast_ext_adjust,
  provider = "Esri.WorldImagery",
  crop = TRUE,       # Crop the raster to the exact boundary of x
  # Zoom levels: https://wiki.openstreetmap.org/wiki/Zoom_levels
  zoom = 16)         # Optional: higher numbers = higher resolution


#get raster to have lat/lon between -180 and 180

tumamoc_sat_rast = terra::project(tumamoc_sat_rast, "epsg:4269")


#convert raster to normalized color matrix to be used as an annotation later

ext_of_main = as.vector(ext(tumamoc_sat_rast))

xmin_main = ext_of_main[1]
xmax_main = ext_of_main[2] 
ymin_main = ext_of_main[3] 
ymax_main = ext_of_main[4]

main_color_arr = as.array(tumamoc_sat_rast) / 255
main_color_arr[main_color_arr > 1] = 1; main_color_arr[main_color_arr < 0] = 0  


# load raster backgrounds once to reduce loading lag for timeseries plots 

full_background = ggplot() +
  annotation_raster(main_color_arr, 
                    xmin_main, 
                    xmax_main, 
                    ymin_main, 
                    ymax_main, 
                    interpolate = FALSE) +
  coord_fixed(xlim = c(xmin_main,
                       xmax_main), 
              ylim = c(ymin_main,
                       ymax_main),
              expand = FALSE)+
  theme_void()



# Define UI for application that draws a histogram -- need multiple windows at top, multiple tabs for each section
ui <- page_navbar(title = "Saguaros of Tumamoc Hill: 1964 - 2017",
                  #panel that shows size of each saguaro either by color of points or by size of points or by something else
                 nav_panel(title = "Overall Timeseries + Animation",
                           layout_sidebar(
                             sidebar = sidebar(
                               sliderTextInput(inputId = "front_page_slider",
                                                   label = "Year of Observation",
                                                   choices = c("1964",
                                                               "1970",
                                                               "1976",
                                                               "1982",
                                                               "1987",
                                                               "1993",
                                                               "2000",
                                                               "2006",
                                                               "2012",
                                                               "2017"),
                                                   selected = "1964",
                                                   grid = TRUE, 
                                               animate = TRUE))),
                           plotOutput("growth_map")),
                 nav_panel(title = "Focus on Growth"),
                 nav_panel(title = "Saguaro Decay + conditions"))

# Define server logic required to draw map + cactus points 
server <- function(input, output) {

    output$growth_map <- renderPlot({
        
        # map of growth for all regions per year 
        map_of_growth = full_background + 
          geom_spatvector(data = saguaro_boundary, 
                          fill = NA, 
                          aes(color = Plot),
                          linewidth = 1) +
          scale_color_discrete(limits = c("UpperNorth",
                                          "LowerNorth",
                                          "South",
                                          "East",
                                          "West"),
                               labels = c("North",
                                          "South",
                                          "East",
                                          "West"),
                               palette = c("#5BC0FF",
                                           "#5BC0FF",
                                           "#FB5607",
                                           "#E5004B", 
                                           "#76B7B2"),
                               breaks = c("LowerNorth",
                                          "South",
                                          "East",
                                          "West"))+
          guides(color = guide_legend(override.aes = list(fill = c("#5BC0FF",
                                                                   "#FB5607",
                                                                   "#E5004B", 
                                                                   "#76B7B2"))))+
          new_scale_color()+
          geom_point(data = saguaro_data_growth|>
                       filter(year == input$front_page_slider), 
                     aes(x = Lon,
                         y = Lat, 
                         color = delta_ht), 
                     size = .25) +
          scale_color_gradient2(low = "red", 
                                mid = "yellow", 
                                high = "green3",
                                midpoint = 0,
                                limits = c(-3,3),
                                labels = c("High Decay", 
                                           "No Change",
                                           "High Growth"),
                                breaks = c(-3,0,3),
                                oob = scales::squish)+
          theme_classic()+
          labs(x = "Longitude", 
             y = "Latitude", 
             color = "Saguaro Growth",
             title = "Tumamoc Saguaro Growth Every Six Years") +
          theme(axis.ticks = element_blank(),
                axis.title = element_blank(),
                axis.ticks.x = element_blank(),
                axis.ticks.y = element_blank())
        
        # map_of_surv = ggplot() + 
        #   geom_spatvector(data = saguaro_boundary, 
        #                   fill = "black") +
        #   geom_point(data = saguaro_data_death|>
        #                filter(year == input$year_selected, survival == 0), 
        #              aes(x = Lon,
        #                  y = Lat, 
        #                  color = as.factor(survival)), 
        #              size = .25) +
        #   scale_color_discrete(limits = c("0"), palette = c("red", "blue"),labels = c("Dead Saguaro"))+
        #   theme_classic()+
        #   scale_x_continuous(breaks = c(-111.0135, -111))+
        #   scale_y_continuous(breaks = c(32.225,32.210)) + 
        #   labs(x = "Longitude", 
        #        y = "Latitude", 
        #        color = NULL)
        
        map_of_growth#|map_of_surv
        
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
      
      saguaro_data_growth |>
        filter(year == input$year_selected) |>
        ggplot(aes(x = Plot,
                   y = delta_ht,
                   fill = Plot)) +
        geom_boxplot(outliers = FALSE) +
        scale_y_continuous(limits = c(5,-5), 
                           breaks = c(5,0,-5), 
                           labels = c("High Growth",
                                      "No Change",
                                      "High Decay"))+
        scale_x_discrete(limits = c("North", "South", "East", "West"))+
        theme_classic()
      
    })
}

# Run the application 
shinyApp(ui = ui, server = server)
