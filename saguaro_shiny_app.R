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
library(maptiles)
library(patchwork)
library(shinyWidgets)
library(bslib)
library(ggnewscale)




#dataset used for growth mapping

saguaro_data_growth = read.csv("data/tumamoc_saguaros.csv") |> 
  mutate(delta_ht = Ht1 - Ht,
         ht_size_values = Ht1)

# scale factors for ggplot size argument 

growth_factor_small = 1.5
growth_factor_medium = 1
growth_factor_large = 1
growth_factor_giant = 1.5

# size argument for ggplots later; makes copy of Ht1 variable, sets size values to 1 - 4 based on height

saguaro_data_growth$ht_size_values[saguaro_data_growth$ht_size_values < 3.3] = 1*growth_factor_small
saguaro_data_growth$ht_size_values[saguaro_data_growth$ht_size_values >= 3.3 & saguaro_data_growth$ht_size_values < 6.6] = 2*growth_factor_medium
saguaro_data_growth$ht_size_values[saguaro_data_growth$ht_size_values >= 6.6 & saguaro_data_growth$ht_size_values < 10] = 3*growth_factor_large
saguaro_data_growth$ht_size_values[saguaro_data_growth$ht_size_values >= 10] = 4*growth_factor_giant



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

# main plot raster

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


# individual plot rasters for better growth / size comparison -- might need this code later

# get just the north plot polygon data

# north_plot = saguaro_boundary |> filter(Plot == "LowerNorth" | Plot == "UpperNorth")
# north_ext = as.vector(ext(north_plot))
# 
# north_sat_rast = get_tiles(
#   x = north_plot,
#   provider = "Esri.WorldImagery",
#   crop = TRUE,       
#   zoom = 16)
# 
# north_color_arr = as.array(north_sat_rast) / 255
# north_color_arr[north_color_arr > 1] = 1; north_color_arr[north_color_arr < 0] = 0
# 
# north_background = ggplot() +
#   annotation_raster(north_color_arr, 
#                     north_ext[1],
#                     north_ext[2],
#                     north_ext[3],
#                     north_ext[4],
#                     interpolate = FALSE) +
#   coord_fixed(xlim = c(north_ext[1],
#                        north_ext[2]), 
#               ylim = c(north_ext[3],
#                        north_ext[4]),
#               expand = FALSE)+
#   theme_void()
# 
# 
# # get the south plot
# 
# s_plot = saguaro_boundary |> filter(Plot == "South")
# s_ext = as.vector(ext(s_plot))
# 
# s_sat_rast = get_tiles(
#   x = s_plot,
#   provider = "Esri.WorldImagery",
#   crop = TRUE,       
#   zoom = 16)
# 
# s_color_arr = as.array(s_sat_rast) / 255
# s_color_arr[s_color_arr > 1] = 1; s_color_arr[s_color_arr < 0] = 0
# 
# s_background = ggplot() +
#   annotation_raster(s_color_arr, 
#                     s_ext[1],
#                     s_ext[2],
#                     s_ext[3],
#                     s_ext[4],
#                     interpolate = FALSE) +
#   coord_fixed(xlim = c(s_ext[1],
#                        s_ext[2]), 
#               ylim = c(s_ext[3],
#                        s_ext[4]),
#               expand = FALSE)+
#   theme_void()
# 
# 
# # get the east plot 
# 
# e_plot = saguaro_boundary |> filter(Plot == "East")
# e_ext = as.vector(ext(e_plot))
# 
# e_sat_rast = get_tiles(
#   x = e_plot,
#   provider = "Esri.WorldImagery",
#   crop = TRUE,       
#   zoom = 16)
# 
# e_color_arr = as.array(e_sat_rast) / 255
# e_color_arr[e_color_arr > 1] = 1; e_color_arr[e_color_arr < 0] = 0
# 
# e_background = ggplot() +
#   annotation_raster(e_color_arr, 
#                     e_ext[1],
#                     e_ext[2],
#                     e_ext[3],
#                     e_ext[4],
#                     interpolate = FALSE) +
#   coord_fixed(xlim = c(e_ext[1],
#                        e_ext[2]), 
#               ylim = c(e_ext[3],
#                        e_ext[4]),
#               expand = FALSE)+
#   theme_void()
# 
# 
# # get the west plot
# 
# w_plot = saguaro_boundary |> filter(Plot == "West")
# w_ext = as.vector(ext(w_plot))
# 
# w_sat_rast = get_tiles(
#   x = w_plot,
#   provider = "Esri.WorldImagery",
#   crop = TRUE,       
#   zoom = 16)
# 
# w_color_arr = as.array(w_sat_rast) / 255
# w_color_arr[w_color_arr > 1] = 1; w_color_arr[w_color_arr < 0] = 0
# 
# w_background = ggplot() +
#   annotation_raster(w_color_arr, 
#                     w_ext[1],
#                     w_ext[2],
#                     w_ext[3],
#                     w_ext[4],
#                     interpolate = FALSE) +
#   coord_fixed(xlim = c(w_ext[1],
#                        w_ext[2]), 
#               ylim = c(w_ext[3],
#                        w_ext[4]),
#               expand = FALSE)+
#   theme_void()

# Define UI for application that draws a histogram -- need multiple windows at top, multiple tabs for each section

ui <- page_navbar(title = "Saguaros of Tumamoc Hill: 1964 - 2017",
                  fillable = TRUE,
                  
                  #panel that shows size of each saguaro either by color of points or by size of points or by something else
                  
                 nav_panel(title = "Overall Timeseries + Animation",
                           layout_sidebar(
                             sidebar = sidebar(width = "40%",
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
                                               animate = TRUE)),
                           card(plotOutput("growth_map"), 
                                full_screen = TRUE))),
                 
                 #panel that zooms in on each plot individually and displays saguaro size ( year of observation ) and growth 
                 
                 nav_panel(title = "Saguaro Growth and Size per Plot",
                           layout_sidebar(
                             sidebar = sidebar(width = "15%",
                                               sliderTextInput(inputId = "second_page_slider",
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
                                                               animate = TRUE)),
                             card(plotOutput("growth_size_plot"), 
                                  full_screen = TRUE))),
                 nav_panel(title = "Saguaro Decay + conditions",
                           layout_sidebar(
                             sidebar = sidebar(width = "40%",
                                               sliderTextInput(inputId = "third_page_slider",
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
                                                               animate = TRUE)),
                             card(plotOutput("saguaro_death"), 
                                  full_screen = TRUE))))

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
          labs(color = "Plot Location")+
          new_scale_color()+
          geom_point(data = saguaro_data_growth|>
                       filter(year == input$front_page_slider), 
                     aes(x = Lon,
                         y = Lat, 
                         color = delta_ht), 
                     size = 1) +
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
             title = "Tumamoc Hill Saguaro Growth Every Six Years") +
          theme(axis.ticks = element_blank(),
                axis.title = element_blank(),
                axis.ticks.x = element_blank(),
                axis.ticks.y = element_blank(),
                legend.text = element_text(size = 16),
                legend.key.spacing.y = unit(6, "pt"),
                legend.key.size = unit(2, "lines"),
                legend.title = element_text(size = 20, 
                                            margin = margin(b = 20)),
                title = element_text(size = 24))
        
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
    
    
    output$growth_size_plot = renderPlot({
      
      
      #get map of each plot individually 
      
      
      # north plot
      
      map_of_growth_north = full_background + 
        geom_spatvector(data = saguaro_boundary|>filter(Plot == "UpperNorth"|Plot == "LowerNorth"), 
                        fill = NA, 
                        color = "#5BC0FF",
                        linewidth = 1) +
        geom_point(data = saguaro_data_growth|>
                     filter(year == input$second_page_slider, 
                            Plot == "North"), 
                   aes(x = Lon,
                       y = Lat, 
                       color = delta_ht,
                       size = ht_size_values)) +
        scale_size_continuous(breaks = c(1*growth_factor_small,
                                         2*growth_factor_medium,
                                         3*growth_factor_large,
                                         4*growth_factor_giant),
                              labels = c("Small",
                                         "Medium",
                                         "Large",
                                         "Giant"))+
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
        guides(size = guide_legend(order = 1),
               color = guide_colourbar(order = 2))+
        labs(color = "Saguaro Growth",
             title = "North Plot",
             size = "Saguaro Height") +
        theme(axis.ticks = element_blank(),
              axis.title = element_blank(),
              axis.text = element_blank(),
              axis.line = element_blank(),
              legend.text = element_text(size = 16),
              legend.key.spacing.y = unit(6, "pt"),
              legend.key.size = unit(2, "lines"),
              legend.title = element_text(size = 20, 
                                          margin = margin(b = 20)),
              legend.position = "left",
              title = element_text(size = 24))
      
        
      # south plot
        
      map_of_growth_south = full_background + 
        geom_spatvector(data = saguaro_boundary|>filter(Plot == "South"), 
                        fill = NA, 
                        color = "#FB5607",
                        linewidth = 1) +
        geom_point(data = saguaro_data_growth|>
                     filter(year == input$second_page_slider, 
                            Plot == "South"), 
                   aes(x = Lon,
                       y = Lat, 
                       color = delta_ht,
                       size = ht_size_values)) +
        scale_size_continuous(breaks = c(1*growth_factor_small,
                                         2*growth_factor_medium,
                                         3*growth_factor_large,
                                         4*growth_factor_giant),
                              labels = c("Small",
                                         "Medium",
                                         "Large",
                                         "Giant"))+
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
        guides(size = guide_legend(order = 1),
               color = guide_colourbar(order = 2))+
        labs(color = "Saguaro Growth",
             title = "South Plot",
             size = "Saguaro Height") +
        theme(axis.ticks = element_blank(),
              axis.title = element_blank(),
              axis.text = element_blank(),
              axis.line = element_blank(),
              legend.text = element_text(size = 16),
              legend.key.spacing.y = unit(6, "pt"),
              legend.key.size = unit(2, "lines"),
              legend.title = element_text(size = 20, 
                                          margin = margin(b = 20)),
              legend.position = "none",
              title = element_text(size = 24))
      
      
      # east plot
      
      map_of_growth_east = full_background + 
        geom_spatvector(data = saguaro_boundary|>filter(Plot == "East"), 
                        fill = NA, 
                        color = "#E5004B",
                        linewidth = 1) +
        geom_point(data = saguaro_data_growth|>
                     filter(year == input$second_page_slider, 
                            Plot == "East"), 
                   aes(x = Lon,
                       y = Lat, 
                       color = delta_ht,
                       size = ht_size_values)) +
        scale_size_continuous(breaks = c(1*growth_factor_small,
                                         2*growth_factor_medium,
                                         3*growth_factor_large,
                                         4*growth_factor_giant),
                              labels = c("Small",
                                         "Medium",
                                         "Large",
                                         "Giant"))+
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
        guides(size = guide_legend(order = 1),
               color = guide_colourbar(order = 2))+
        labs(color = "Saguaro Growth",
             title = "East Plot",
             size = "Saguaro Height") +
        theme(axis.ticks = element_blank(),
              axis.title = element_blank(),
              axis.text = element_blank(),
              axis.line = element_blank(),
              legend.text = element_text(size = 16),
              legend.key.spacing.y = unit(6, "pt"),
              legend.key.size = unit(2, "lines"),
              legend.title = element_text(size = 20, 
                                          margin = margin(b = 20)),
              legend.position = "none",
              title = element_text(size = 24))
      
      # West plot
      
      map_of_growth_west = full_background + 
        geom_spatvector(data = saguaro_boundary|>filter(Plot == "West"), 
                        fill = NA, 
                        color = "#76B7B2",
                        linewidth = 1) +
        geom_point(data = saguaro_data_growth|>
                     filter(year == input$second_page_slider, 
                            Plot == "West"), 
                   aes(x = Lon,
                       y = Lat, 
                       color = delta_ht,
                       size = ht_size_values)) +
        scale_size_continuous(breaks = c(1*growth_factor_small,
                                         2*growth_factor_medium,
                                         3*growth_factor_large,
                                         4*growth_factor_giant),
                              labels = c("Small",
                                         "Medium",
                                         "Large",
                                         "Giant"))+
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
        guides(size = guide_legend(order = 1),
               color = guide_colourbar(order = 2))+
        labs(color = "Saguaro Growth",
             title = "West Plot",
             size = "Saguaro Height") +
        theme(axis.ticks = element_blank(),
              axis.title = element_blank(),
              axis.text = element_blank(),
              axis.line = element_blank(),
              legend.text = element_text(size = 16),
              legend.key.spacing.y = unit(6, "pt"),
              legend.key.size = unit(2, "lines"),
              legend.title = element_text(size = 20, 
                                          margin = margin(b = 20)),
              legend.position = "none",
              title = element_text(size = 24))
      
      
      
      
      map_of_growth_north | map_of_growth_south | (map_of_growth_east / map_of_growth_west)
    })
    
    
    
    #saguaro decay plot with environmental conditions
    
    output$saguaro_death = renderPlot({
      
      
      saguaro_death_with_size = full_background + 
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
        labs(color = "Plot Location")+
        new_scale_color()+
        geom_point(data = saguaro_data_growth|>
                     filter(year == input$third_page_slider, 
                            survival == 0), 
                   aes(x = Lon,
                       y = Lat, 
                       size = ht_size_values),
                   color = "red") +
        scale_size_continuous(breaks = c(1*growth_factor_small,
                                         2*growth_factor_medium,
                                         3*growth_factor_large,
                                         4*growth_factor_giant),
                              labels = c("Small",
                                         "Medium",
                                         "Large",
                                         "Giant"))+
        theme_classic()+
        labs(x = "Longitude", 
             y = "Latitude", 
             color = "Dead Saguaro",
             size = "Fatality; Last Recorded Size",
             title = "Tumamoc Hill Saguaro Fatalities Every Six Years") +
        theme(axis.ticks = element_blank(),
              axis.title = element_blank(),
              axis.ticks.x = element_blank(),
              axis.ticks.y = element_blank(),
              legend.text = element_text(size = 16),
              legend.key.spacing.y = unit(6, "pt"),
              legend.key.size = unit(2, "lines"),
              legend.title = element_text(size = 20, 
                                          margin = margin(b = 20)),
              title = element_text(size = 24))
        
      
      
      
      # graph of environmental conditions present at each year:
      
      
      water_conditions_timeseries = saguaro_data_growth |> 
        filter(year != 2022) |> 
        ggplot(aes(x = year, y = spei48)) + 
        geom_point(size = 4, 
                   color = "#0066FF", 
                   alpha = .5) + 
        scale_y_continuous(breaks = c(-1,0,1),
                           labels = c("More Water Lost", 
                                      "Neither Lost nor Gained", 
                                      "More Water Gained"))+
        geom_line(linewidth = 2, 
                  color = "#0066FF", 
                  alpha = .2)+
        theme_classic()+
        labs(x = "Year",
             y = "Water Gain to Loss Ratio", 
             title = "Water Availability in Tumamoc Hill, 1964 - 2017")
      
      frost_conditions_timeseries = saguaro_data_growth |> 
        filter(year != 2022) |> 
        ggplot(aes(x = year, y = frostdays)) + 
        geom_point(size = 4, 
                   color = "cyan4", 
                   alpha = .5) + 
        geom_line(linewidth = 2, 
                  color = "cyan4", 
                  alpha = .2)+
        theme_classic()+
        labs(x = "Year",
             y = "Frost Days", 
             title = "Number of Days With Frost on the Ground in a Given Year")
      
      
      saguaro_death_with_size | (water_conditions_timeseries / frost_conditions_timeseries)
      
    })
}


# Run the application 
shinyApp(ui = ui, server = server)
