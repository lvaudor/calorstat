#' Cette fonction crée la carte leaflet qui montre les iris au niveau de la métropole
#' @export
carte_leaflet=function(variable = "tx_zone_artificialisee"){
  iris=prepa_data()
#iris_test <- prepare_iris()
  
  Titre = "Titre2" # fonction titre à adapter
  Titre_légende = "titrelégendeàadapter"
  Sources = "Les sources"
  map <- leaflet::leaflet(
    data = iris,
    width = 700,
    height = 700) |> 
    leaflet::addPolygons(color="#bab8b8",
                         weight = 1,
                         smoothFactor =0.5,
                         opacity = 1.0,
                         fillColor = "#dbd9d9",
                         fillOpacity = 0.5,
                         label = ~nom_iris,
                         highlightOptions = leaflet::highlightOptions (color = "darkred",
                                                                       weight = 2,
                                                                       bringToFront = TRUE)) |> 
    leaflet::addControl(
      html = (paste0("<div style='font-weight: bold; font-size: 24px; color: #00000;'>",Titre,"</div>")),
      position = "topright") |> 
    leaflet::addControl(Sources,
                        position ="bottomleft") |> 
    # addLegend(pal,
    #       values,
    #      opacity = 0.7,
    #      title = Titre_légende,
    #     position = "bottomright") %>%
    leaflet::addProviderTiles(leaflet::providers$Stadia.StamenToner) 
  
  map=leaflet::fitBounds(map, 4.6, 45.51, 5.16, 45.98, options = list())
  return(map)
}

#################################################################
##la palette de couleur
prepa_palette = function(donnees, variable = "tx_zone_artificialisee"){
  pal <- leaflet::colorNumeric(
    palette = c("#FAF6F1", "#F79913", "#C80D0B"),
    domain = donnees[[variable]]
  )
  return(pal)
}

##préparation des données
#' @param variable le nom entre guillemets de la variable à ajouter au jeu dde données
#' @export
prepa_data = function(){
  iris <- calorstat::prepare_iris()
  
  ##import de la couche de donnée
  donnees <- read.csv("data/iris_cosia.csv", sep = ",")
  
  ##jointure
  iris <- iris |>
    dplyr::mutate(code_iris = as.integer(code_iris)) |>
    dplyr::left_join(donnees, by = "code_iris")
  
  return(iris)
}

dict<- read.csv2("/calorstat/dictionnaire_variables.csv", sep=",")

