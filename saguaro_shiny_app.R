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


okabe_ito = c("#E69F00", 
              "#56B4E9", 
              "#009E73", 
              "#F0E442",
              "#0072B2",
              "#D55E00",
              "#CC79A7",
              "#000000")


#dataset used for growth mapping

saguaro_data_growth = read.csv("data/tumamoc_saguaros.csv") |> 
  mutate(delta_ht = Ht1 - Ht,
         ht_size_values = cut(Ht, breaks = c(0,.33,2,3.5,8,Inf), 
                              labels = c("Establishing",
                                         "Pre-Flowering",
                                         "Initial Flowering / Branching",
                                         "Mature",
                                         "Older"),
                              include.lowest = TRUE))




# scale factors for ggplot size argument 

growth_factor_establishment = 1
growth_factor_pre_flowering = 1.5
growth_factor_flower_branch = 1
growth_factor_mature = 1.5
growth_factor_older = 1.5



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

full_plot_boundaries = geom_spatvector(data = saguaro_boundary, 
                                         fill = NA, 
                                         aes(color = Plot),
                                         linewidth = 1)

plot_boundary_color_scale =  scale_color_discrete(limits = c("UpperNorth",
                                                             "LowerNorth",
                                                             "South",
                                                             "East",
                                                             "West"),
                                                  labels = c("North",
                                                             "South",
                                                             "East",
                                                             "West"),
                                                  palette = c("#CC79A7",
                                                              "#CC79A7",
                                                              "#E69F00", 
                                                              "#56B4E9",
                                                              "#0072B2"),
                                                  breaks = c("LowerNorth",
                                                             "South",
                                                             "East",
                                                             "West"))

data_point_color_gradient = scale_color_gradient2(low = "#D55E00", 
                                                  mid = "#F0E442", 
                                                  high = "#009E73",
                                                  midpoint = 0,
                                                  limits = c(-3,3),
                                                  labels = c("High Decay", 
                                                             "No Change",
                                                             "High Growth"),
                                                  breaks = c(-3,0,3),
                                                  oob = scales::squish,
                                                  na.value = "#F0E442")


graph_theme_elements_north = theme(axis.ticks = element_blank(),
                             axis.title = element_blank(),
                             axis.ticks.x = element_blank(),
                             axis.ticks.y = element_blank(),
                             legend.text = element_text(size = 16),
                             legend.key.spacing.y = unit(6, "pt"),
                             legend.key.size = unit(2, "lines"),
                             legend.title = element_text(size = 20, 
                                                         margin = margin(b = 20)),
                             title = element_text(size = 24),
                             theme_classic(),
                             legend.position = "left")

graph_theme_elements_others = theme(axis.ticks = element_blank(),
                                   axis.title = element_blank(),
                                   axis.ticks.x = element_blank(),
                                   axis.ticks.y = element_blank(),
                                   legend.text = element_text(size = 16),
                                   legend.key.spacing.y = unit(6, "pt"),
                                   legend.key.size = unit(2, "lines"),
                                   legend.title = element_text(size = 20, 
                                                               margin = margin(b = 20)),
                                   title = element_text(size = 24),
                                   theme_classic(),
                                   legend.position = "none")

graph_theme_elements = theme(axis.ticks = element_blank(),
                             axis.title = element_blank(),
                             axis.ticks.x = element_blank(),
                             axis.ticks.y = element_blank(),
                             legend.text = element_text(size = 16),
                             legend.key.spacing.y = unit(6, "pt"),
                             legend.key.size = unit(2, "lines"),
                             legend.title = element_text(size = 20, 
                                                        margin = margin(b = 20)),
                             title = element_text(size = 24),
                             theme_classic(),
                             legend.position = "left",
                             axis.text = element_blank(),
                             axis.line = element_blank())

north_back_plus_plot = full_background + 
  geom_spatvector(data = saguaro_boundary|>filter(Plot == "UpperNorth"|Plot == "LowerNorth"), 
                  fill = NA, 
                  color = "#CC79A7",
                  linewidth = 1)

south_back_plus_plot = full_background + 
  geom_spatvector(data = saguaro_boundary|>filter(Plot == "South"), 
                                                         fill = NA, 
                                                         color = "#E69F00",
                                                         linewidth = 1)

east_back_plus_plot = full_background + 
  geom_spatvector(data = saguaro_boundary|>filter(Plot == "East"), 
                  fill = NA, 
                  color = "#56B4E9",
                  linewidth = 1)

west_back_plus_plot = full_background + 
  geom_spatvector(data = saguaro_boundary|>filter(Plot == "West"), 
                  fill = NA, 
                  color = "#0072B2",
                  linewidth = 1)


size_scaling_component = scale_size_manual(values = c("Establishing" = 1*growth_factor_establishment,
                                                          "Pre-Flowering" = 2*growth_factor_pre_flowering,
                                                          "Initial Flowering / Branching" = 3*growth_factor_flower_branch,
                                                          "Mature" = 4*growth_factor_mature,
                                                          "Older" = 5*growth_factor_older),
                                               labels = c("Establishing",
                                                          "Pre-Flowering",
                                                          "Initial Flowering / Branching",
                                                          "Mature",
                                                          "Older"),
                                           drop = FALSE)




# Define UI for application that draws a histogram -- need multiple windows at top, multiple tabs for each section

ui <- page_navbar(title = "Saguaros of Tumamoc Hill: 1964 - 2017",
                  fillable = TRUE,
                  tags$head(
                    tags$style(".recalculating { opacity: 1 !important; }")
                  ),
                  
                  #panel that shows size of each saguaro either by color of points or by size of points or by something else
                  
                 nav_panel(title = "Overall Timeseries + Animation of Saguaro Growth",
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
                                               animate = animationOptions(interval = 2000, loop = FALSE))),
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
                                                               animate = animationOptions(interval = 2000, loop = FALSE))),
                             card(plotOutput("growth_size_plot"), 
                                  full_screen = TRUE))),
                 nav_panel(title = "Saguaro Mortality, Environmental Conditions",
                           layout_sidebar(
                             sidebar = sidebar(width = "20%",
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
                                                               animate = animationOptions(interval = 2000, loop = FALSE))),
                             card(plotOutput("saguaro_death"), 
                                  full_screen = TRUE))))

# Define server logic required to draw map + cactus points 
server <- function(input, output) {

    output$growth_map <- renderPlot({
        
        # map of growth for all regions per year 
      
        map_of_growth = full_background + 
          full_plot_boundaries +
          plot_boundary_color_scale+
          guides(color = guide_legend(override.aes = list(fill = c("#CC79A7",
                                                                   "#E69F00", 
                                                                   "#56B4E9",
                                                                   "#0072B2"))))+
          labs(color = "Plot Location")+
          new_scale_color()+
          geom_point(data = saguaro_data_growth|>
                       filter(year == input$front_page_slider,
                              survival == 1), 
                     aes(x = Lon,
                         y = Lat, 
                         color = delta_ht), 
                     size = 1.5) +
          data_point_color_gradient+
          scale_x_continuous(breaks = c(111.014,111.006,111))+
          theme_classic()+
          labs(x = "Longitude", 
             y = "Latitude", 
             color = "Saguaro Growth",
             title = "Tumamoc Hill Saguaro Growth Every Six Years") +
          graph_theme_elements
        
        
        
        map_of_growth
        
    })
    
    
    output$growth_size_plot = renderPlot({
      
      
      #get map of each plot individually 
      
      
      # north plot
      
      map_of_growth_north = north_back_plus_plot+
        geom_point(data = saguaro_data_growth|>
                     filter(year == input$second_page_slider, 
                            Plot == "North",
                            survival == 1), 
                   aes(x = Lon,
                       y = Lat, 
                       color = delta_ht,
                       size = ht_size_values)) +
        size_scaling_component+
        data_point_color_gradient+
        guides(size = guide_legend(order = 1),
               color = guide_colourbar(order = 2))+
        labs(color = "Saguaro Growth",
             title = "North Plot",
             size = "Saguaro Height") +
        graph_theme_elements_north
      
        
      # south plot
        
      map_of_growth_south = south_back_plus_plot+
        geom_point(data = saguaro_data_growth|>
                     filter(year == input$second_page_slider,
                            Plot == "South",
                            survival == 1),
                   aes(x = Lon,
                       y = Lat,
                       color = delta_ht,
                       size = ht_size_values)) +
        size_scaling_component+
        data_point_color_gradient+
        guides(size = guide_legend(order = 1),
               color = guide_colourbar(order = 2))+
        labs(color = "Saguaro Growth",
             title = "South Plot",
             size = "Saguaro Height") +
        graph_theme_elements_others


      # east plot

      map_of_growth_east = east_back_plus_plot+
        geom_point(data = saguaro_data_growth|>
                     filter(year == input$second_page_slider,
                            Plot == "East",
                            survival == 1),
                   aes(x = Lon,
                       y = Lat,
                       color = delta_ht,
                       size = ht_size_values)) +
        size_scaling_component+
        data_point_color_gradient+
        guides(size = guide_legend(order = 1),
               color = guide_colourbar(order = 2))+
        labs(color = "Saguaro Growth",
             title = "East Plot",
             size = "Saguaro Height") +
        graph_theme_elements_others

      # West plot

      map_of_growth_west = west_back_plus_plot+
        geom_point(data = saguaro_data_growth|>
                     filter(year == input$second_page_slider,
                            Plot == "West"),
                   aes(x = Lon,
                       y = Lat,
                       color = delta_ht,
                       size = ht_size_values)) +
        size_scaling_component+
        data_point_color_gradient+
        guides(size = guide_legend(order = 1),
               color = guide_colourbar(order = 2))+
        labs(color = "Saguaro Growth",
             title = "West Plot",
             size = "Saguaro Height") +
        graph_theme_elements_others
      
      
      
       map_of_growth_north | map_of_growth_south | (map_of_growth_east / map_of_growth_west)
    })
    
    
    
    #saguaro decay plot with environmental conditions
    
    output$saguaro_death = renderPlot({
      
      
      saguaro_death_with_size = full_background + 
        full_plot_boundaries+
        plot_boundary_color_scale+
        guides(color = guide_legend(override.aes = list(fill = c("#CC79A7",
                                                                 "#E69F00", 
                                                                 "#56B4E9",
                                                                 "#0072B2"))))+
        labs(color = "Plot Location")+
        new_scale_color()+
        geom_point(data = saguaro_data_growth|>
                     filter(year == input$third_page_slider, 
                            survival == 0), 
                   aes(x = Lon,
                       y = Lat, 
                       size = ht_size_values),
                   color = "red") +
        size_scaling_component+
        guides(size = guide_legend(order = 1),
               color = guide_colorbar(order = 2))+
        labs(x = "Longitude", 
             y = "Latitude",
             size = "Last Recorded Size",
             title = "Tumamoc Hill Saguaro Mortality Every Six Years") +
        graph_theme_elements
        
      
      
      
      # graph of environmental conditions present at each year:
      
      
      water_conditions_timeseries = 
        ggplot()+
        geom_point(data = saguaro_data_growth |>
                     filter(year != input$third_page_slider, 
                            year != 2022),
                   aes(x = year, y = spei48),
                   size = 4,
                   color = "#0066FF",
                   alpha = .5) +
        geom_line(data = saguaro_data_growth|>filter(year != 2022),
                  aes(x = year, y = spei48),
                  linewidth = 2,
                  color = "#0066FF",
                  alpha = .2)+
        geom_point(data = saguaro_data_growth |>
                     filter(year == input$third_page_slider, 
                            year != 2022),
                   aes(x = year, y = spei48),
                   size = 8,
                   color = "red3")+
        scale_y_continuous(breaks = c(-1,0,1),
                           labels = c("More Lost",
                                      "Neutral",
                                      "More Gained"))+
        scale_x_continuous(breaks = c(1964,
                                      1970,
                                      1976,
                                      1982,
                                      1987,
                                      1993,
                                      2000,
                                      2006,
                                      2012,
                                      2017))+
        labs(x = "Year",
             y = "Water Gain to Loss Ratio",
             title = "Water Availability in Tumamoc Hill, 1964 - 2017")+
        theme_classic()+
        theme(title = element_text(size = 20),
              axis.text = element_text(size = 12))
      
      frost_conditions_timeseries =
        ggplot() + 
        geom_point(data = saguaro_data_growth |> 
                     filter(year != input$third_page_slider, 
                            year != 2022),
                   aes(x = year, y = frostdays), 
                   size = 4, 
                   color = "cyan4", 
                   alpha = .5) + 
        geom_line(data = saguaro_data_growth |> filter(year != 2022),
                  aes(x = year, y = frostdays),
                  linewidth = 2, 
                  color = "cyan4", 
                  alpha = .2)+
        geom_point(data = saguaro_data_growth|> 
                     filter(year == input$third_page_slider, 
                            year != 2022),
                   aes(x = year, y = frostdays),
                   size = 8, 
                   color = "orange2")+
        scale_x_continuous(breaks = c(1964,
                                      1970,
                                      1976,
                                      1982,
                                      1987,
                                      1993,
                                      2000,
                                      2006,
                                      2012,
                                      2017))+
        labs(x = "Year",
             y = "Frost Days", 
             title = "Number of Days With Frost on the Ground in a Given Year")+
        theme_classic()+
        theme(title = element_text(size = 20),
              axis.text = element_text(size = 12))
      
      
      saguaro_death_with_size | (water_conditions_timeseries / frost_conditions_timeseries)
      
    })
}


# Run the application 
shinyApp(ui = ui, server = server)
