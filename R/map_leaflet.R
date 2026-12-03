#' Cette fonction crée la carte leaflet qui montre les iris au niveau de la métropole
#' @param variable le nom entre guillemets de la variable à cartographier
#' @export
carte_leaflet=function(variable = "tx_zone_artificialisee"){
  iris=prepa_data()
  pal = prepa_palette(iris, variable)                    
  
  Titre = "Titre2"
  Titre_légende = variable                                
  Sources = "Les sources"
  map <- leaflet::leaflet(
    data = iris,
    width = 700,
    height = 700) |>
    leaflet::addProviderTiles(leaflet::providers$Stadia.StamenToner) |>   
    leaflet::addPolygons(color="#bab8b8",
                         weight = 1,
                         smoothFactor =0.5,
                         opacity = 1.0,
                         fillColor = pal(iris[[variable]]),            
                         fillOpacity = 0.7,
                         label = ~nom_iris.x,                         
                         highlightOptions = leaflet::highlightOptions (color = "darkred",
                                                                       weight = 2,
                                                                       bringToFront = TRUE)) |>
    leaflet::addControl(
      html = (paste0("<div style='font-weight: bold; font-size: 24px; color: #000000;'>",Titre,"</div>")),
      position = "topright") |>
    leaflet::addControl(Sources,
                        position ="bottomleft") |>
    leaflet::addLegend(pal = pal,                                      
                       values = iris[[variable]],
                       opacity = 0.7,
                       title = Titre_légende,
                       position = "bottomright")
  
  map=leaflet::fitBounds(map, 4.6, 45.51, 5.16, 45.98, options = list())
  return(map)
}