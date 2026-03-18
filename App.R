library(shiny)
library(sf)
library(leaflet)
library(DBI)

# Define the path to your GPKG file
GPKG_PATH <- "/Users/seo-b/DATA_SHARED/AL_11_D010_20230615_MARTinfo.gpkg"
layer_name <- "AL_11_D010_20230615_MARTinfo"  # Replace with your layer name

library(shiny)
library(sf)
library(leaflet)

# Define UI for application that reads GIS data dynamically
ui <- fluidPage(
  leafletOutput("map", width = "100%", height = 600),
  actionButton("loadData", "Load Data")
)

server <- function(input, output) {
  
  # Reactive value to store the loaded polygons
  polygons <- reactiveVal(NULL)
  
  # Observe changes in map bounds and load data accordingly
  observeEvent(input$map_bounds, {
    bbox <- input$map_bounds
    print(bbox)
    if (!is.null(bbox)) {
      # Load data within the bounding box
      polygons_data <- st_read(GPKG_PATH,
                               filter = sprintf("ST_Intersects(geometry, ST_MakeEnvelope(%f,%f,%f,%f))",
                                                bbox$xmin, bbox$ymin, bbox$xmax, bbox$ymax))
      
      # Update reactive value with loaded polygons
      polygons(polygons_data)
    }
  })
  
  output$map <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      addPolygons(data = polygons())
  })
  
  # Button to manually load data (optional for testing)
  observeEvent(input$loadData, {
    bbox <- input$map_bounds
    if (!is.null(bbox)) {
      polygons_data <- st_read(GPKG_PATH,
                               filter = sprintf("ST_Intersects(geometry, ST_MakeEnvelope(%f,%f,%f,%f))",
                                                bbox$xmin, bbox$ymin, bbox$xmax, bbox$ymax))
      
      polygons(polygons_data)
    }
  })
}

shinyApp(ui, server)

 
# Run the application
shinyApp(ui = ui, server = server)