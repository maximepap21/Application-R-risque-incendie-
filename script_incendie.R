#Packages utilisés : shiny, leaflet, sf, dplyr, DT, bslib, ggplot2, lwgeom, shinyWidgets

#Import et traitement des couches 

commune_bdr <- sf::st_read("D:/R/Projet Shiny incendie/données shp/communes_bdr.shp")
commune <- sf::st_transform(commune_bdr, 4326)
pprif_bdr <- sf::st_read("D:/R/Projet Shiny incendie/données shp/pprif_bdr.shp")
pprif <- sf::st_transform(pprif_bdr, 4326)


fonds_carte <- c(
  "OpenStreetMap"        = "OpenStreetMap",
  "Satellite (Esri)"     = "Esri.WorldImagery",
  "Topographique (Esri)" = "Esri.WorldTopoMap",
  "OpenStreetMap France" = "OpenStreetMap.France"
)

color_pprif <- c(
  "R" = "#FF3030",
  "B1" = "#0000CD",
  "B1d" = "#0000CD",
  "B2" = "#1C86EE",
  "B2d" = "#1C86EE",
  "B3" = "#00BFFF",
  "BL" = "#5D478B",
  "R*" = "#00FF00"
)
pal_pprif <- colorFactor(
  palette = unname(color_pprif),
  levels = names(color_pprif),
  na.color = "#ffffff"
)


#Application 

ui <- fluidPage(
  
  titlePanel("PPRIF des communes des Bouches du Rhône"),
  
  #Création des filtres et positionement dans l'appli 
  
  fluidRow(
    column(2, selectInput("couche_select", "Sélectionner une couche", 
                          choices = c("Communes" = "commune", "Réglementation" = "pprif"),
                          selected = c("commune", "pprif"),
                          multiple = TRUE)),
    column(2, selectInput("commune_select", "Sélectioner une commune", 
                          choices = sort(unique(commune$nom)), 
                          selected = NULL, 
                          multiple = TRUE)),
    column(2, selectInput("pprif_select", "Sélectionner une réglementation", 
                          choices = sort(unique(pprif$CODEZONE)), 
                          selected = NULL,
                          multiple = TRUE)),
    column(2, selectInput("carte_select", "Sélectionner un fond de carte", choices = sort(fonds_carte), selected = "OpenStreetMap")),
    mainPanel(
      textOutput("selected_option"))
  ),
  
  #Création et positionnement de la carte interactive  
  
  fluidRow(
    column(12,
           h5("PPRIF Bouches du Rône"),
           leafletOutput("carte", height = "70vh")),
    column(12,
           h5("Statistiques"),
           tableOutput("stat"),
           dataTableOutput("dynamic"))
  ),
)


server <- function(input, output, session) {
  
  #Interaction avec le bouton filtre des fonds de carte 
  
  output$carte <- renderLeaflet({
    leaflet() |>
      addProviderTiles("OpenStreetMap", layerId = "fond") |>
      setView(lng = 5.08, lat = 43.55, zoom = 9)
    
  })
  
  #Création des filtres de couches et de leur affichage à sélection multiple
  
  commune_f <- reactive({
    if (is.null(input$commune_select)) {commune} else {commune[commune$nom %in% input$commune_select,]}
  })
  
  pprif_f <- reactive({
    if (is.null(input$pprif_select)) {pprif} else {pprif[pprif$CODEZONE %in% input$pprif_select,]}
  })
  
  #Interaction des filtres et de la carte sur l'application 
  
  observeEvent(input$carte_select, {
    leafletProxy("carte") |>
      removeTiles(layerId = "fond") |>
      addProviderTiles(input$carte_select, layerId = "fond")
  }, ignoreInit = TRUE)
  
  observeEvent(list(input$couche_select, input$commune_select, input$pprif_select), {
    couche_proxy <- leafletProxy("carte") |>
      clearGroup("commune") |>
      clearGroup("pprif")
    
    if ("commune" %in% input$couche_select) {
      couche_proxy |> addPolygons(data = commune_f(), group = "commune",
                                  fillColor = "#EEE9E9",
                                  stroke = TRUE, color = "black",
                                  weight = 0.5, fillOpacity = 0.2,
                                  popup = ~nom)
    }
    
    if ("pprif" %in% input$couche_select) {
      couche_proxy |> addPolygons(data = pprif_f(), group = "pprif",
                                  color = "white", weight = 0.5,
                                  fillColor = ~pal_pprif(CODEZONE), fillOpacity = 0.6)
    }
  }, ignoreNULL = FALSE)
  
}

shinyApp(ui, server)
