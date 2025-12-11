library(dplyr)
library(readr)
library(stringr)
library(sf)
library(ggplot2)
library(ggtern)
library(rnaturalearth)
library(rnaturalearthhires)
library(shiny)
library(leaflet)
library(rayshader)
library(stars)
library(rgl)
library(tricolore)
library(scales)
library(shinyWidgets)
library(zoo)
library(patchwork)
library(cowplot)
library(plotly)
library(shinylive)
library(munsell)
# Source - https://stackoverflow.com/a
# Posted by Anjani, modified by community. See post 'Timeline' for change history
# Retrieved 2025-12-10, License - CC BY-SA 4.0


#basemaps
target_states <- c("Canada", "United States of America", "Mexico")
excluded_states <- c("Alaska", "Hawaii", "Yukon","Nunavut","Northwest Territories","District of Columbia","Distrito Federal")
selected_map <- st_transform(ne_states(country = target_states, returnclass = "sf"), 4326) %>% filter(!(name %in% excluded_states)) %>% select("name", "geometry")

target_countries <- c("Honduras", "Guatemala", "Belize","Nicaragua","Costa Rica","Panama","El Salvador")
selected_central <- st_transform(ne_countries(country = target_countries, returnclass = "sf"), 4326) %>% select("name", "geometry")

basemap_combined <- rbind(selected_map, selected_central)

#inaturalist data
opossum_data <- read_csv("inaturalist_opossum.csv",
                           col_types = cols(
                             observed_on = col_date()
                           )
                         ) %>% filter(!is.na(longitude) & !is.na(latitude)) %>%
                          filter(longitude < -50 & latitude > 5) %>% 
                          filter(!is.na(observed_on)) %>% 
                          st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove=F)

opossum_data$year <- as.numeric(format(opossum_data$observed_on,'%Y'))
opossum_data$month <- as.numeric(format(opossum_data$observed_on,'%m'))
opossum_data$day <- as.numeric(format(opossum_data$observed_on,'%d'))

opossum_data <- opossum_data %>% select(-c(time_zone, time_observed_at, created_at, image_url, sound_url, place_guess, positional_accuracy, place_town_name, place_county_name, place_admin2_name)) %>% filter(year > 2009)
opossum_data_bbox <- opossum_data %>% st_bbox() %>% as.vector()

#inaturalist data
skunk_data <- read_csv("inaturalist_skunk.csv",
                         col_types = cols(
                           observed_on = col_date()
                         )
) %>% filter(!is.na(longitude) & !is.na(latitude)) %>%
  filter(longitude < -50 & latitude > 5) %>% 
  filter(!is.na(observed_on)) %>% 
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove=F)

skunk_data$year <- as.numeric(format(skunk_data$observed_on,'%Y'))
skunk_data$month <- as.numeric(format(skunk_data$observed_on,'%m'))
skunk_data$day <- as.numeric(format(skunk_data$observed_on,'%d'))

skunk_data <- skunk_data %>% select(-c(time_zone, time_observed_at, created_at, image_url, sound_url, place_guess, positional_accuracy, place_town_name, place_county_name, place_admin2_name)) %>% filter(year > 2009)
skunk_data_bbox <- skunk_data %>% st_bbox()

#inaturalist data
raccoon_data <- read_csv("inaturalist_raccoon.csv",
                         col_types = cols(
                           observed_on = col_date()
                         )
) %>% filter(!is.na(longitude) & !is.na(latitude)) %>%
  filter(longitude < -50 & latitude > 5) %>% 
  filter(!is.na(observed_on)) %>% 
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove=F)

raccoon_data$year <- as.numeric(format(raccoon_data$observed_on,'%Y'))
raccoon_data$month <- as.numeric(format(raccoon_data$observed_on,'%m'))
raccoon_data$day <- as.numeric(format(raccoon_data$observed_on,'%d'))

raccoon_data <- raccoon_data %>% select(-c(time_zone, time_observed_at, created_at, image_url, sound_url, place_guess, positional_accuracy, place_town_name, place_county_name, place_admin2_name)) %>% filter(year > 2009)
raccoon_data_bbox <- raccoon_data %>% st_bbox()




#year_quantile <- classIntervals(opossum_data$observed_on, n = 5, style = "quantile")$brks %>% round(0)

#all recorded sightings, colored by year
# ggplot() +
#   geom_sf(data=selected_map)+ 
#   geom_sf(data=selected_central)+
#   geom_sf(data=opossum_data, aes(color=year)) +
#   coord_sf(xlim=c(opossum_data_bbox[1], opossum_data_bbox[3]), ylim=c(opossum_data_bbox[2], opossum_data_bbox[4])) +
#   scale_colour_gradient(low = "navy", high = "pink")+
#   labs(title="Opossum Sightings") +
#   theme_void() + theme(panel.background = element_rect(fill = 'lightblue',color="blue"))





opossum_grouped_us_state <- opossum_data %>% filter(place_country_name == "United States") %>% count(place_admin1_name) %>% st_drop_geometry()
opossum_grouped_mexico_state <- opossum_data %>% filter(place_country_name == "Mexico") %>% count(place_admin1_name) %>% st_drop_geometry()
opossum_grouped_canada_province <- opossum_data %>% filter(place_country_name == "Canada") %>% count(place_admin1_name) %>% st_drop_geometry()
opossum_grouped_central <- opossum_data %>% filter(place_country_name %in% target_countries) %>% count(place_country_name) %>% rename(place_admin1_name = place_country_name) %>% st_drop_geometry()

opossum_count_polygon <- rbind(opossum_grouped_us_state,opossum_grouped_mexico_state) %>% 
  rbind(opossum_grouped_canada_province) %>% rbind(opossum_grouped_central) %>% 
  rename(name = place_admin1_name) %>% rename(opossum_count = n) %>%
  right_join(basemap_combined) %>% st_as_sf()
rm(opossum_grouped_us_state, opossum_grouped_mexico_state, opossum_grouped_canada_province, opossum_grouped_central)
gc()


skunk_grouped_us_state <- skunk_data %>% filter(place_country_name == "United States") %>% count(place_admin1_name) %>% st_drop_geometry()
skunk_grouped_mexico_state <- skunk_data %>% filter(place_country_name == "Mexico") %>% count(place_admin1_name) %>% st_drop_geometry()
skunk_grouped_canada_province <- skunk_data %>% filter(place_country_name == "Canada") %>% count(place_admin1_name) %>% st_drop_geometry()
skunk_grouped_central <- skunk_data %>% filter(place_country_name %in% target_countries) %>% count(place_country_name) %>% rename(place_admin1_name = place_country_name) %>% st_drop_geometry()

skunk_count_polygon <- rbind(skunk_grouped_us_state,skunk_grouped_mexico_state) %>% 
  rbind(skunk_grouped_canada_province) %>% rbind(skunk_grouped_central) %>% 
  rename(name = place_admin1_name) %>% rename(skunk_count = n) %>% 
  right_join(basemap_combined) %>% st_as_sf()
rm(skunk_grouped_us_state, skunk_grouped_mexico_state, skunk_grouped_canada_province, skunk_grouped_central)
gc()



raccoon_grouped_us_state <- raccoon_data %>% filter(place_country_name == "United States") %>% count(place_admin1_name) %>% st_drop_geometry()
raccoon_grouped_mexico_state <- raccoon_data %>% filter(place_country_name == "Mexico") %>% count(place_admin1_name) %>% st_drop_geometry()
raccoon_grouped_canada_province <- raccoon_data %>% filter(place_country_name == "Canada") %>% count(place_admin1_name) %>% st_drop_geometry()
raccoon_grouped_central <- raccoon_data %>% filter(place_country_name %in% target_countries) %>% count(place_country_name) %>% rename(place_admin1_name = place_country_name) %>% st_drop_geometry()

raccoon_count_polygon <- rbind(raccoon_grouped_us_state,raccoon_grouped_mexico_state) %>% 
  rbind(raccoon_grouped_canada_province) %>% rbind(raccoon_grouped_central) %>% 
  rename(name = place_admin1_name) %>% rename(raccoon_count = n) %>%
  right_join(basemap_combined) %>% st_as_sf()
rm(raccoon_grouped_us_state, raccoon_grouped_mexico_state, raccoon_grouped_canada_province, raccoon_grouped_central)
gc()



three_animals_count_polygon <- opossum_count_polygon %>% left_join(by = "name",st_drop_geometry(skunk_count_polygon)) %>% left_join(by = "name",st_drop_geometry(raccoon_count_polygon))%>%filter(!is.na(name))
three_animals_count_polygon[is.na(three_animals_count_polygon)] <- 0

three_animals_count_polygon$opossum_density <- with(three_animals_count_polygon, as.numeric(opossum_count/st_area(geometry))*1000000000)
three_animals_count_polygon$skunk_density <- with(three_animals_count_polygon, as.numeric(skunk_count/st_area(geometry))*1000000000)
three_animals_count_polygon$raccoon_density <- with(three_animals_count_polygon, as.numeric(raccoon_count/st_area(geometry))*1000000000)

rm(basemap_combined, raccoon_count_polygon, opossum_count_polygon, skunk_count_polygon)
gc()
#%>% st_join(raccoon_count_polygon)

three_animals_count_polygon$`More Raccoons` <- rescale(three_animals_count_polygon$raccoon_density)#all values between 0-1
three_animals_count_polygon$`More Opossums` <- rescale(three_animals_count_polygon$opossum_density)
three_animals_count_polygon$`More Skunks` <- rescale(three_animals_count_polygon$skunk_density)

three_animals_count_polygon$raccoon_log <- with(three_animals_count_polygon, ifelse(three_animals_count_polygon$raccoon_count == 0, 0, log(three_animals_count_polygon$raccoon_count)))
three_animals_count_polygon$opossum_log <- with(three_animals_count_polygon, ifelse(three_animals_count_polygon$opossum_count == 0, 0, log(three_animals_count_polygon$opossum_count)))
three_animals_count_polygon$skunk_log <- with(three_animals_count_polygon, ifelse(three_animals_count_polygon$skunk_count == 0, 0, log(three_animals_count_polygon$skunk_count)))


#data for grouping centroids
opossum_grouped_month <- opossum_data %>% 
                         group_by(year, month) %>% 
                         summarise(centroid = st_union(geometry),count=n()) %>%
                         st_centroid()
opossum_grouped_month$date <- with(opossum_grouped_month, as.Date(paste(year, month, 01, sep = "-")))
opossum_grouped_month$latitude <- with(opossum_grouped_month, st_coordinates(opossum_grouped_month$centroid)[,2])
centroid_month_bbox <- opossum_grouped_month %>% st_bbox() %>% as.vector()

opossum_grouped_year <- opossum_data %>% 
  group_by(year) %>% 
  summarise(st_union(geometry)) %>%
  st_centroid()
centroid_year_bbox <- opossum_grouped_year %>% st_bbox() %>% as.vector()

centroid_palette <- colorNumeric(
  palette = "YlGnBu",
  domain = opossum_grouped_month$year)




skunk_grouped_month <- skunk_data %>% 
  group_by(year, month) %>% 
  summarise(centroid = st_union(geometry),count=n()) %>%
  st_centroid()
skunk_grouped_month$date <- with(skunk_grouped_month, as.Date(paste(year, month, 01, sep = "-")))
skunk_grouped_month$latitude <- with(skunk_grouped_month, st_coordinates(skunk_grouped_month$centroid)[,2])

raccoon_grouped_month <- raccoon_data %>% 
  group_by(year, month) %>% 
  summarise(centroid = st_union(geometry),count=n()) %>%
  st_centroid()
raccoon_grouped_month$date <- with(raccoon_grouped_month, as.Date(paste(year, month, 01, sep = "-")))
raccoon_grouped_month$latitude <- with(raccoon_grouped_month, st_coordinates(raccoon_grouped_month$centroid)[,2])


opossum_comments <- opossum_data %>% filter( !(is.na(description) | grepl('(road)-?\\s*(kill)', description, ignore.case=T)) & str_count(description, " ") > 3 )


habitat_grid_sf <- st_make_grid(opossum_data, c(0.5, 0.5), what = "polygons", square = TRUE) %>% st_sf()
habitat_grid_sf$n_colli <- 36*sqrt(lengths(st_intersects(habitat_grid_sf, opossum_data)))
habitat_count <- filter(habitat_grid_sf, n_colli > 0)

opossum_habitat_count <- habitat_count
opossum_habitat_count$geometry <- with(habitat_count, st_centroid(geometry))


raccoon_habitat_grid_sf <- st_make_grid(raccoon_data, c(0.5, 0.5), what = "polygons", square = TRUE) %>% st_sf()
raccoon_habitat_grid_sf$n_colli <- 36*sqrt(lengths(st_intersects(raccoon_habitat_grid_sf, raccoon_data)))
raccoon_habitat_count <- filter(raccoon_habitat_grid_sf, n_colli > 0)
raccoon_habitat_count$geometry <- with(raccoon_habitat_count, st_centroid(geometry))
rm(raccoon_habitat_grid_sf, habitat_grid_sf)
gc()

skunk_habitat_grid_sf <- st_make_grid(skunk_data, c(0.5, 0.5), what = "polygons", square = TRUE) %>% st_sf()
skunk_habitat_grid_sf$n_colli <- 36*sqrt(lengths(st_intersects(skunk_habitat_grid_sf, skunk_data)))
skunk_habitat_count <- filter(skunk_habitat_grid_sf, n_colli > 0)
skunk_habitat_count$geometry <- with(skunk_habitat_count, st_centroid(geometry))

rm(raccoon_data,skunk_data, skunk_habitat_grid_sf)
gc()
bbox <- st_bbox(opossum_data)

# finding the aspect ratio (dimension)
bottom_left <- st_point(c(bbox[["xmin"]], bbox[["ymin"]])) %>%
  st_sfc(crs = 4269)
bottom_right <- st_point(c(bbox[["xmax"]], bbox[["ymin"]])) %>%
  st_sfc(crs = 4269)
top_left <- st_point(c(bbox[["xmin"]], bbox[["ymax"]])) %>%
  st_sfc(crs = 4269)
top_right <- st_point(c(bbox[["xmin"]], bbox[["ymax"]])) %>%
  st_sfc(crs = 4269)

width <- st_distance(bottom_left, bottom_right)
height <- st_distance(bottom_left, top_left)

if(width > height) {
  w_ratio = 1
  h_ratio = height / width
  
} else {
  h_ratio = 1.1
  w_ratio = width / height
}

size <- 250 * 3.5

pop_raster <- st_rasterize(
  habitat_count,
  nx = floor(size * w_ratio) %>% as.numeric(),
  ny = floor(size * h_ratio) %>% as.numeric()
)

pop_matrix <<- matrix(pop_raster$n_colli,
                     nrow = floor(size * w_ratio),
                     ncol = floor(size * h_ratio))

color <- MetBrewer::met.brewer(name="Benedictus", direction = -1)

#change this color schema
tx <<- grDevices::colorRampPalette(color, bias = 4.5)(256)




tricol <- Tricolore(df= three_animals_count_polygon,
                    p1= 'More Raccoons',
                    p2= 'More Opossums',
                    p3= 'More Skunks')

# Add the color vector to our map data
three_animals_count_polygon$rgb <- tricol$rgb# see this rgb column is added to ny_prj
custom_colors <- three_animals_count_polygon$rgb
#create the map plot

rm(tricol, pop_raster)
gc()


# ggplot()+
#   geom_sf(data=three_animals_count_polygon,
#           aes(fill=rgb),
#           inherit.aes = FALSE) +
#   theme_void()+
#   labs(title = "Relative Prevalence of Three Species of Small Mammal in North America",
#        subtitle = "Opossums (Didelphis virginiana), Skunks (Mephitis mephitis), and Raccoons (Procyon lotor)")+
#   scale_fill_identity() + # Remove all background mapping elements
#   theme(plot.title = element_text(face = "bold", hjust = 0.5, size= 30, color='white'),
#         plot.subtitle = element_text(hjust = 0.5, size= 24, color='white'),
#         plot.background = element_rect(fill='black'),
#         panel.background = element_rect(fill='black'),
#         panel.spacing = ) +
#   annotation_custom(
#     ggplotGrob(tricol$key +
#                  theme(
#                    text=element_text(color='white', size=16),
#                    plot.background = element_rect(fill = NA, color = NA)
#                  )
#                ),
#     xmin = -75, xmax = -45, ymin = 6, ymax = 37)




 


















ui <- fluidPage(
  theme = bslib::bs_theme(bootswatch = "darkly"),
  fluidRow(
    column(1),
    column(3, img(src='pixel-possum-left.gif', align = "center", style="width:100%;"), style=""),
    column(4, p(strong("Opossums!"),style="text-align:center;margin-top:5vh;font-size:5em"),
           p("Tracking ",em("Didelphis virginiana"), " throughout North America with the help of the citizen-scientists of iNaturalist",style="text-align:center;font-size:1.5em")),
    column(3, img(src='pixel-possum-right.gif', align = "center", style="width:100%;"), style=""),
    column(1)
  ),
  fluidRow(
    column(1),
    column(10, align='center', leafletOutput("map_5", height='75vh'), em("Fig. 1. Map of all 61,827 opossum sightings logged on iNaturalist since 2010.",style="txt-align:center; font-size:1em;")),
    column(1),
    style="margin:1vh;"
  ),
  fluidRow(
    column(6, align='center', rglwidgetOutput("map_3", width='33vw'), em("Fig. 2. 3D heightmap of opossum sightings.",style="txt-align:center; font-size:1em;")),
    column(6, align='center', plotOutput("plot_10", click = "plot_10_click", height='50vh'), em("Fig. 3. Bar chart showing occurence of opossum sightings month-to-month.",style="txt-align:center; font-size:1em;")),
    style="margin:1vh;"
  ),
  hr(),
  
  h1("Where Are They Going?",style="text-align:center; margin-top:5vh"),
  fluidRow(
    column(3),
    column(6,p("The ongoing and increasingly dire effects of climate change leave no part of the Animal Kingdom untouched. For years, opossums have been moving further north; where once they were a rare sight in Canada, they are now a common occurence north of the border. I've taken some sample centroids - geographical averages - of opossum sightings over the years to reflect this trend.",
    style="text-align:center; font-size:1.3em")),
    column(3)
  ),
  fluidRow(
    column(4),
    column(4, align='center', sliderTextInput(
      inputId    = "monthSliderInput",
      label      = "Date",
      choices    = as.yearmon(unique(opossum_grouped_month$date)),
      selected   = as.yearmon(min(opossum_grouped_month$date)),
      grid       = F,
      width      = "100%",
      animate = animationOptions(interval = 100)
    )),
    column(4),
    style="margin:1vh;"
  ),
  fluidRow(
    column(4, align='center', leafletOutput("map_4_year", height='75vh'), em("Fig. 4. Map showing the yearly average location of all opossum sightings. The north-eastward movement of the species can be seen clearly here.",style="txt-align:center; font-size:1em;")),
    column(4, align='center', leafletOutput("map_4_month", height='75vh'), em("Fig. 5. Animated map showing the monthly centoids of opossum sightings. The data in the earlier years are dissimilar due to low sample size, however, precision increases as the years go on. The color of the dots matches the year-based coloration from Fig. 4.",style="txt-align:center; font-size:1em;")),
    column(4, align='center', plotOutput("plot_9", click = "plot_9_click", height='75vh'), em("Fig. 6. Each light blue dot is one sighting. The crosses are each a one-month geographic centroid, showing the gradual northward expansion of the opossum.",style="txt-align:center; font-size:1em;")),
    style='margin:1vh;'
  ),
  hr(),
  
  h1("Opossums and Friends",style="text-align:center;margin-top:5vh;"),
  fluidRow(
    column(3),
    column(6, p("The data presented so far are cool, but we don't exactly have a baseline reference to work with. Let's take a look at two similar but unrelated species to the opossum - the Striped Skunk, ",
    em("Mephetis mephetis"),", and the Common Raccoon, ",em("Procyon lotor"),".",
    style="text-align:center; font-size:1.3em")),
    column(3)
  ),
  fluidRow(
    column(1),
    column(10, align='center', img(src='tricolore.png', align = "center", width='100%'), em("Fig. 7. Trivariate map showing relative populations of raccoons, opossums, and skunks.",style="txt-align:center; font-size:1em;")),
    column(1),
    style="margin:1vh;"
  ),
  fluidRow(
    column(6, align='center', plotlyOutput("plot_8", height='70vh', width='40vw'), em("Fig. 8. Closely related to the trivariate map, this interactive scatterplot shows the relative populations of raccoons, opossums, and skunks, where each sphere represents a state or province.",style="txt-align:center; font-size:1em; width:25vw;")),
    column(6, align='center', plotOutput("plot_7", click = "plot_7_click", height='70vh'), em("Fig. 9. The size of the dot indicates the absolute number of sightings. Note the sesonal variations in latitude present. In addition, the clear northward trajectory of the raccoon and the opossum can be seen. Interestingly, no such trenc seems to exist for the skunk.",style="txt-align:center; font-size:1em;")),
    style="margin:1vh;"
  ),
  fluidRow(
    column(2),
    column(7, align='center', leafletOutput("map_2", height='60vh'), em("Fig. 10. Multi-variable map showing a choropleth of sighting density as well as an overlaid dot-density layer, also of sightings. You can mix and match between the three species analyzed here.",style="txt-align:center; font-size:1em;")),
    column(1, align='center',
           radioButtons(
             'map_2_polygon',
             label = 'Choropleth (sightings per 1,000 square kilometers)',
             choices = c(
               "Opossum" = 'opossum_density',
               "Raccoon" = 'raccoon_density',
               "Skunk" = 'skunk_density'
             )
           ),
           radioButtons(
             'map_2_dots',
             label = 'Dot Density',
             choices = c(
               "Opossum","Raccoon","Skunk"
             ),
           ),
           style="background-color:#444444"
    ),
    column(2),
    style="margin:1vh;"
  ),
  hr(),
  
  h1("Comments",style="text-align:center; margin-top:5vh"),
  fluidRow(
    column(3),
    column(6,p("An exhaustive list of all opossum sightings where the spotter left a comment of a few words or more. See what the people are saying about the opossums they find!",
    style="text-align:center; font-size:1.3em")),
    column(3)
  ),
  fluidRow(
    column(12, align="center", leafletOutput("map_6", height='75vh'), em("Fig. 11. Interactive map of user-written descriptions accompanying their iNaturalist logs.",style="txt-align:center; font-size:1em;")),
    style="margin:1vh;"
  )
)



server <- function(input, output, session) {
  thematic::thematic_shiny()
  
  month_centroid_dataset <- reactive({
      subset(opossum_grouped_month, 
             subset = c(
                        date < as.Date(
                          as.yearmon(input$monthSliderInput[1])
                        )
                      )
             )
  })
  
  map_2_circle_dataset <- reactive({
    if (input$map_2_dots == 'Skunk') {
      skunk_habitat_count
    } else if (input$map_2_dots == 'Raccoon') {
      raccoon_habitat_count    
    } else {
      opossum_habitat_count
    }
  })
  
  map_2_circle_color <- reactive({
    if (input$map_2_dots == 'Skunk') {
      'green'
    } else if (input$map_2_dots == 'Raccoon') {
      'red'    
    } else {
      '#00c5ff'
    }
  })
  
  map_2_polygon_palette <- reactive({
    if (input$map_2_polygon == 'skunk_density') {
      colorQuantile("YlGn", three_animals_count_polygon[[input$map_2_polygon]][three_animals_count_polygon[[input$map_2_polygon]] !=0], n = 7, na.color="#ffffef")
    } else if (input$map_2_polygon == 'raccoon_density') {
      colorQuantile("YlOrRd", three_animals_count_polygon[[input$map_2_polygon]][three_animals_count_polygon[[input$map_2_polygon]] !=0], n=7, na.color="#ffffef")
    } else {
      colorQuantile("YlGnBu", three_animals_count_polygon[[input$map_2_polygon]][three_animals_count_polygon[[input$map_2_polygon]] !=0], n=7, na.color="#ffffef")
    }
  })
  

  output$map_2 <- renderLeaflet({
    leaflet() %>%
      addProviderTiles( providers$CartoDB.PositronNoLabels) %>%
      fitBounds(opossum_data_bbox[1], opossum_data_bbox[2], opossum_data_bbox[3], opossum_data_bbox[4])
  })
  
  observe({
    circle_data <- map_2_circle_dataset()
    
    leafletProxy("map_2", session) %>%
      clearMarkers()%>%
      clearShapes()%>%
      addPolygons(
        data = three_animals_count_polygon, 
        fillColor = map_2_polygon_palette()(three_animals_count_polygon[[input$map_2_polygon]]),
        color = "#333333",# Customize border color
        weight = 1,              # Customize border weight
        fillOpacity = 0.5,
        popup = ~paste("<b>",three_animals_count_polygon$name,"</b><br>",
                       "Density: ",round((three_animals_count_polygon[[input$map_2_polygon]]),2),"/1,000km^2")
      )%>%
      addCircleMarkers(
        data = circle_data,
        radius = circle_data[['n_colli']]/100,
        color = map_2_circle_color(),       # Customize border color
        weight = 1,              # Customize border weight
        fillOpacity = 0.7,
      );
  })

  #3D MAP (GRIDDED HEIGHTMAP OF SIGHITNGS)
  output$map_3 <- renderRglwidget(
    {
      try(close3d())
      pop_matrix %>%
      height_shade(texture = tx) %>%
      plot_3d(heightmap = pop_matrix,
              zscale = 7,
              solid = F,
              shadowdepth = 0,
              background='black')
     rglwidget()
    },
    env = parent.frame()
  )
  
  #ANIMATED MAP (CENTROIDS OVER TIME, MONTHLY)
  output$map_4_month <- renderLeaflet({
    leaflet() %>%
      addProviderTiles( providers$CartoDB.PositronNoLabels)%>%
      fitBounds(centroid_month_bbox[1], centroid_month_bbox[2], centroid_month_bbox[3], centroid_month_bbox[4])
  })
  
  observe({
    reactive_data <- month_centroid_dataset()
    
    leafletProxy("map_4_month", session) %>%
        clearMarkers()%>%
        addCircleMarkers(
        data = reactive_data,
        radius = 6,
        color="black",
        fillColor = ~centroid_palette(reactive_data$year),  
        stroke=T,# Customize border color
        weight = 1,              # Customize border weight
        fillOpacity = 1, 
        label= ~paste(month.name[reactive_data$month]," ",reactive_data$year)
      )
  })
  
  #ANIMATED MAP (CENTROIDS OVER TIME, YEARLY)
  output$map_4_year <- renderLeaflet({
    leaflet(opossum_grouped_year) %>%
      addProviderTiles( providers$CartoDB.PositronNoLabels)%>% 
      fitBounds(centroid_year_bbox[1], centroid_year_bbox[2], centroid_year_bbox[3], centroid_year_bbox[4]) %>%
      addCircleMarkers(
        radius = 14,
        color = ~centroid_palette(year),         # Customize border color
        weight = 1,              # Customize border weight
        fillOpacity = 1, 
        label = ~year,
        labelOptions = labelOptions(noHide = T, direction = "center", textOnly = T, style = list("color"="#FFFFFF"))
      );
  })
  
  #OTHER MAP (ALL SIGHTINGS)
  output$map_5 <- renderLeaflet({
    leaflet(opossum_data) %>%
      addProviderTiles(providers$Esri.WorldImagery)%>% 
      addCircleMarkers(
        radius = 5,
        clusterOptions = markerClusterOptions(disableClusteringAtZoom = 7,
                                              zoomToBoundsOnClick = T,
                                              maxClusterRadius = 30),
        color = "orange",         # Customize border color
        weight = 1,              # Customize border weight
        fillOpacity = 0.5,       # Customize fill opacity
        popup = ~paste("Seen on: ",observed_on,"<br><i>",description,"</i>") # Add pop-up labels
      )
  })
  
  #OTHER MAP (COMMENTS/DESCRIPTIONS)
  output$map_6 <- renderLeaflet({
    leaflet(opossum_comments) %>%
      addProviderTiles(providers$CartoDB.DarkMatter)%>% 
      addCircleMarkers(
        radius = 8,
        clusterOptions = markerClusterOptions(disableClusteringAtZoom = 6,
                                              zoomToBoundsOnClick = T,
                                              maxClusterRadius = 40),
        color = "#00c5ff",         # Customize border color
        weight = 1,              # Customize border weight
        fillOpacity = 0.75,       # Customize fill opacity
        label = ~lapply(paste("<b>",user_login," writes:</b> ",description), FUN=htmltools::HTML),
        labelOptions = labelOptions(textsize = "1.5em", 
                                    style = list("width"="25vw",
                                                 "text-wrap"="wrap")
        )# Add pop-up labels
      )
  })
  
  output$plot_7 <- renderPlot({
      ggplot()+
      scale_x_date(date_breaks = "12 months",date_minor_breaks = "12 months",date_labels = "%Y")+
      geom_point(data=raccoon_grouped_month,
                 shape = 21,
                 color='darkred',
                 stroke=2,
                 size=sqrt(raccoon_grouped_month$count)/4,
                 aes(x=date,y=latitude,fill='Raccoon'))+
      geom_smooth(data=raccoon_grouped_month,
                  method = "lm",
                  color='red',
                  aes(x=date, y=raccoon_grouped_month$latitude))+
      geom_point(data=opossum_grouped_month,
                 shape=21,
                 color='blue',
                 stroke=2,
                 size=sqrt(opossum_grouped_month$count)/4,
                 aes(x=date,y=latitude,fill='Opossum'))+
      geom_smooth(data=opossum_grouped_month,
                  method = "lm",
                  color='#00c5ff',
                  aes(x=date, y=opossum_grouped_month$latitude))+
      geom_point(data=skunk_grouped_month,
                 shape=21,
                 color='forestgreen',
                 stroke=2,
                 size=sqrt(skunk_grouped_month$count)/4,
                 aes(x=date,y=latitude,fill='Skunk'))+
      geom_smooth(data=skunk_grouped_month,
                method = "lm",
                color='#00e047',
                aes(x=date, y=skunk_grouped_month$latitude))+
      scale_fill_manual(name='Species',
                         breaks=c('Raccoon', 'Opossum', 'Skunk'),
                         values=c('Raccoon'='red', 'Opossum'='#00c5ff', 'Skunk'='#00e047'))+
      labs(title = "Monthly Average Latitudes of Animal Sightings, 2010-2025",
           subtitle = "with lines of best fit",
           x = "Date",
           y = "Latitude")+
      theme( panel.background = element_rect(fill='#444444'),
              plot.background = element_rect(fill='black'),
              plot.title = element_text(size = 26),
              plot.subtitle = element_text(size = 18),
              legend.text= element_text(size=16),
              legend.title= element_text(size = 18),
              axis.title = element_text(size=18),
              axis.text = element_text(size=12))
  })
  
  output$plot_8 <- renderPlotly({
    plot_ly(three_animals_count_polygon,
            x = ~opossum_log,
            y = ~raccoon_log,
            z = ~skunk_log,
            color = I(custom_colors),
            hoverinfo = 'text',
            text=~name) %>% 
    add_markers() %>% 
    layout(scene = list(xaxis = list(title = 'More Opossums'),
                        yaxis = list(title = 'More Raccoons'),
                        zaxis = list(title = 'More Skunks')),
           paper_bgcolor='black',
           font = list(color = "white")
    )
  })


  
  #OTHER PLOT (CENTROIDS OVER TIME)
  output$plot_9 <- renderPlot({
    ggplot() + 
      geom_point(data=opossum_data,
                 color=alpha("#00c5ff",0.1),
                 aes(x=observed_on, y=latitude)
      ) +
      geom_point(data=opossum_grouped_month, 
                 pch=4, #x symbol
                 color="lightyellow",
                 size=3,
                 stroke=1,
                 aes(x=date, y=st_coordinates(opossum_grouped_month$centroid)[,2])
      ) +
      labs(title = "Opossum Sighting Latitudes, 2010-2025",
           subtitle = "with monthly averages",
           x = "Date",
           y = "Latitude")+
      geom_smooth(data=opossum_grouped_month,method = "lm",aes(x=date, y=st_coordinates(opossum_grouped_month$centroid)[,2]))+
      theme(panel.background = element_rect(fill='#444444'),
            plot.background = element_rect(fill='black'),
            plot.title = element_text(size = 26),
            plot.subtitle = element_text(size = 18),
            axis.title = element_text(size=18),
            axis.text = element_text(size=12)
            )
  })
  
  #OTHER PLOT (BAR CHART PER MONTH)
  output$plot_10 <- renderPlot({
    ggplot(opossum_data, aes(x = month)) +
      geom_bar(fill = "#00c5ff", color = "white") +
      labs(title = "Opossum Sightings by Month, 2010-2025",
           x = "Month",
           y = "Number of Sightings") +
      scale_x_continuous(breaks = c(1,2,3,4,5,6,7,8,9,10,11,12),
                         labels = c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")
      )+
      theme(
        panel.background = element_rect(fill='#444444'),
        plot.background = element_rect(fill='black'),
        plot.title = element_text(size = 26),
        plot.subtitle = element_text(size = 18),
        legend.text =  element_text(size=12),
        axis.title = element_text(size=18),
        axis.text = element_text(size=12)
      )
  })
}


shinyApp(ui, server)

#see it in motion at https://kmcculloch.shinyapps.io/part2/















# 
# ui <- basicPage(
#   plotOutput("plot1",
#              click = "plot_click",
#              dblclick = "plot_dblclick",
#              hover = "plot_hover",
#              brush = "plot_brush"
#   ),
#   verbatimTextOutput("info")
# )
# 
# server <- function(input, output) {
#   output$plot1 <- renderPlot({
#     plot(mtcars$wt, mtcars$mpg)
#   })
#   
#   output$info <- renderText({
#     xy_str <- function(e) {
#       if(is.null(e)) return("NULL\n")
#       paste0("x=", round(e$x, 1), " y=", round(e$y, 1), "\n")
#     }
#     xy_range_str <- function(e) {
#       if(is.null(e)) return("NULL\n")
#       paste0("xmin=", round(e$xmin, 1), " xmax=", round(e$xmax, 1), 
#              " ymin=", round(e$ymin, 1), " ymax=", round(e$ymax, 1))
#     }
#     
#     paste0(
#       "click: ", xy_str(input$plot_click),
#       "dblclick: ", xy_str(input$plot_dblclick),
#       "hover: ", xy_str(input$plot_hover),
#       "brush: ", xy_range_str(input$plot_brush)
#     )
#   })
# }
# 
# shinyApp(ui, server)

# tester <- colorQuantile("YlGn", three_animals_count_polygon[['skunk_density']][three_animals_count_polygon$skunk_density !=0], n=8)
# tester(three_animals_count_polygon[['skunk_density']])
