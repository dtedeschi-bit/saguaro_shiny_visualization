# Tumamoc Hill Saguaro Timeseries Visualization

\
\

## Important Links:

- GitHub Repository: <https://github.com/dtedeschi-bit/saguaro_shiny_visualization>\
- Posit Cloud:  https://01a2a512-7346-ad7a-9f6e-0e13fd21d443.share.connect.posit.cloud/ \
- Description of and Motivation for Project: <https://docs.google.com/document/d/1OPCuypWBLj-yj3UYaEL53xZ7-kMpYhrt5PEEVlNZdOE/edit?usp=sharing>

## Authors:

- Dante Tedeschi -- app programming / design ( [dtedeschi\@hmc.edu](mailto:dtedeschi@hmc.edu){.email} )\
- Peter Breslin -- app design, data collection / ownership\
- Jessica Guo -- app design\

## Contents of this R Project:

- **saguaro_shiny_app.R**: R file containing the code to render the visualization Shiny app\
- **data**: Folder containing all datasets, shapefiles, and maps used in rendering the Shiny app. See below for a more detailed description of the components.\
- **saguaro_data_wrangling.qmd**: Quarto document used to test code found in saguaro_shiny_app.R. Has no influence on the performance of the app itself.\

### Data

\
All graphical and statistical data is generate via the file "tumamoc_saguaros.csv". Below is a description of the variables used in the app:\

- **year**: represents the year in which the data was collected. Data were collected every 5-7 years starting in 1964 up to 2022, however only data up to 2017 is included in the app\

- **Plot**: there are four research zones on tumamoc hill corresponding to each of the four cardinal directions. Important Note: although this dataset contains only one label for the "North" plot, the shapefiles used to generate plot boundaries split the "North" plot in two, so additional data manipulation may be needed in some cases.\

- **survival**: saguaro mortality status. A value of 1 represents a live cactus; 0 represents a dead one at the time of data collection\

- **Ht1**: the height of a given saguaro at the time of data collection, reported in units of meters\

- **Ht**: the height of a given saguaro at the time of the previous data collection event, also reported in meters\

- **frostdays**: the number of days per year during a data collection period when frost was on the ground in the area\

- **spei48**: standardized precipitation evapotranspiration index, calculated using weather data from the 48 months before the time of data collection\

- **Lon**: longitudinal coordinates for each saguaro\

- **Lat**: latitudinal coordinates for each saguaro\

Furthermore, two additional variables are generated after running the shiny app code:\

- **delta_ht**: the change in saguaro height since the last data collection event, calculated by subtracting Ht from Ht1\

- **ht_size_values**: categorical variable assigning one of five age groups to saguaros based on their height or other physical characteristics, such as flowering or branching\

Inside the app, the dataset called **saguaro_data_growth**, defined close to the top of the document, is the dataset name used throughout the app.\

#### Plot Boundaries

All plot boundaries are generated using the files beginning with "Boundaries" and ending with the file extensions .shx, .shp, .sbx, .sbn, .prj, .dbj. The code itself calls the .shp file; the others need to be in the same file location in order to be utilized automatically.\

#### Map Data  

There is additional map data that is not currently used in the shiny app ( from the US Geological Survey TopoView ) contained in the "map_data" folder. Inside are two folders containing .tif files that can be used to generate spatial rasters of the Tumamoc area. Note that Tumamoc Hill happens to be the place where the image cutoff was made, so the .tif files in both folders will have to be combined in order to capture the entire area.\

#### Other data

All shapefiles beginning with "Plot_boundaries" and the "finalwithclimate_master.csv" dataset are not currently being used in the shiny app.\

### Shiny App Specifications

Rendering the code produces the app, composed of three different panels:\

The first panel ( called "Overall Timeseries + Animation of Saguaro Growth" ) presents the overall map of tumamoc hill, with the research plot boundaries drawn on top of it, with data points drawn on top of both afterward.\

- Each point represents one saguaro and its Lat / Lon position.\

- The color of the point represents the amount of growth or decay in meters experienced by that cactus since the last data collection ( Green = high, Orange = low, Yellow = neutral).\

- On the left side of the screen is a slider bar that allows for the year to be selected, which causes only data points taken that year to be displayed on the map.\

- Pressing the play button under the slider will cause it to advance through the years automatically, allowing one to observe broader trends in saguaro growth over the \~60 years of data collection.\

The second panel splits the four research boundaries into their own graphs and presents the same information as the first panel with some modifications:\

- mapped points now have a size axis that represents which of the 5 size classes the saguaro is at the time of data collection\

The third panel once again presents the overall Tumamoc research site, however different information is presented.\

- Data points now represent saguaros observed to be dead at a given data collection time.\

- The size of the points represents the last recorded age class of a given saguaro, usually its age class recorded during the previous data collection year.\

- Two additional graphs are included to display important environmental factors that could have influenced saguaro death on a broad scale:\

  - The top graph displays SPEI ( calculated from the 48 months before data collection ) against the data collection year, represented as blue points connected by lines. The year currently selected is highlighted red and enlarged.\

  - The bottom graph displays the number of frost days per year in a given data collection period, similarly represented as points connected by lines. The currently selected year causes the corresponding point to become large and orange.\

#### Code

Here is some information that may be helpful in understanding the code layout:\

- Before the shiny app UI or server are generated, the dataframe, spatial raster, plot boundaries, and some assorted ggplot elements are defined to help reduce loading lag while in the rendered app. If the animation of the sliders causes there to be a backlog of map loading, you can alter the "animate" arguments in the slider UI to be longer. By default they are 2000, 1500, and 2000 ms.\

- Spatial rasters are currently generated using the "maptiles" package. If you want to use your own file for the raster, the variable name for the current raster is "tumamoc_sat_rast".\

- If for some reason the plot boundaries need to be changed, they are read in under the variable name "saguaro_boundary", then defined as a geom_spatvector object under the name "full_plot_boundaries". "full_plot_boundaries" is then filtered to produce the individual plots, listed under the name "\*\_back_plus_plot", where the asterisk is one of the four cardinal directions.\

\
\
\

## Licensing and Data / App Use

If you would like to use or modify this project for your own projects, please contact Peter Breslin at (**insert prefered contact method here**).  

Please cite use of this work in the format "Tedeschi, Breslin, and Guo 2026. 'Saguaros of Tumamoc Hill: 1964 - 2017. An App for Visualization'". This citation may be updated in the event more work goes into the proejct and / or the name or other specifications are changed.
