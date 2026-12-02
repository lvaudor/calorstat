# Packages - installation
install.packages("happign")
install.packages("sf")
install.packages("dplyr")
install.packages("leaflet")
install.packages("sf")

# Packages - chargement
library(happign)
library(sf)
library(dplyr)
library(leaflet)
library(sf)

# Récupérer l'EPCI
epci_grandlyon <- get_wfs(layer = "ADMINEXPRESS-COG.2026:epci", query="code_siren='200046977'") |>
  st_transform(4326)


# Récupération IRIS et épuration de la couche
iris <- get_wfs(
  x = epci_grandlyon, 
  layer = "STATISTICALUNITS.IRISGE:iris_ge", 
  predicate = within()
) |>
  st_transform(4326)


iris <- iris |> select(-c(id, cleabs, iris, type_iris))
iris <- iris[!duplicated(iris), ] #enlève des duplicats 
boundingbox_iris <- st_bbox(iris)




# Création de la carte vide

Titre = "Titre2" # fonction titre à adapter
Titre_légende = "titrelégendeàadapter"
Sources = "Les sources"
map <- leaflet(
  data = iris,
  width = 700,
  height = 700) %>% 
  addPolygons(color="#bab8b8",
              weight = 1,
              smoothFactor =0.5,
              opacity = 1.0,
              fillColor = "#dbd9d9",
              fillOpacity = 0.5,
              label = ~nom_iris,
              highlightOptions = highlightOptions (color = "darkred",
                                                    weight = 2,
                                                    bringToFront = TRUE)) %>%
  addControl(
              html = (paste0("<div style='font-weight: bold; font-size: 24px; color: #00000;'>",Titre,"</div>")),
             position = "topright") %>%
  addControl(Sources,
             position ="bottomleft") %>%
 # addLegend(pal,
     #       values,
      #      opacity = 0.7,
      #      title = Titre_légende,
       #     position = "bottomright") %>%
  addProviderTiles(providers$Stadia.StamenToner) 

fitBounds(map, 4.6, 45.51, 5.16, 45.98, options = list())




