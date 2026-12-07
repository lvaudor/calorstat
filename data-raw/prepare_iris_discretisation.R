
#1.5 Chargement des données - à adapter en fonction des autres groupes
#1.5.1 Récupérer l'EPCI
epci_grandlyon <- happign::get_wfs(layer = "ADMINEXPRESS-COG.2026:epci", query="code_siren='200046977'") |>
  sf::st_transform(4326)


#1.5.2 Récupération IRIS et épuration de la couche
iris <- happign::get_wfs(
  x = epci_grandlyon, 
  layer = "STATISTICALUNITS.IRISGE:iris_ge", 
  predicate = happign::within()
) |>
  sf::st_transform(4326)


iris <- iris |> dplyr::select(-c(id, cleabs, iris, type_iris))
iris <- iris[!duplicated(iris), ] #enlève des duplicats 
boundingbox_iris <- sf::st_bbox(iris)

#1.5.3 chargement et jointure données test
library(readxl)
library(dplyr)
library(stringr)

# path_xlsx <- "data/base_ic_population_2023.xlsx"
# 
# # Charger l'onglet IRIS_2023 et CODE_IRIS en texte
# data_sf_a <- read_excel(path_xlsx, sheet = "IRIS_2023") %>%
#   mutate(
#     CODE_IRIS = as.character(CODE_IRIS),
#     # Décommente la ligne suivante si ton objet sf a des codes IRIS sur 9 caractères avec zéro initial :
#     # CODE_IRIS = str_pad(CODE_IRIS, width = 9, side = "left", pad = "0")
#   )
# 
# #Vérif le type et un aperçu des clés avant la jointure
# head(data_sf_a$CODE_IRIS)
# class(iris$code_iris)
# class(data_sf_a$CODE_IRIS)

#Jointure
data_sf <- iris %>%
  mutate(code_iris = as.character(code_iris)) #|> 
#inner_join(data_sf_a, by = c("code_iris" = "CODE_IRIS"))

head(data_sf)


#1.6 tester hors Shiny :
creer_carte_iris(
  data_sf = iris,
  var_col = "tx_surface_eau",
  titre = dicovar$Nom_var[which(dicovar$Var=="tx_surface_eau")],
  titre_legende = "",
  sources = "INSEE / IGN"
)
carte_test
## Pour rendre interactive le titre et la légende, nous avons l'idée de créer un
## dictionnaire de variable qui associerait à chaque variable un titre et une légende
## mais pour ça on a besoin de la liste des variables

output$map <- renderLeaflet({
  creer_carte_iris(
    data_sf = iris,
    var_col = input$variable_choisie,
    titre = input$titre_carte,
    titre_legende = input$legende_carte,
    sources = "Les sources"
  )
})