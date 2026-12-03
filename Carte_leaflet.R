#R Global
# Installation des packages
install.packages("happign")
install.packages("sf")
install.packages("dplyr")
install.packages("leaflet")
install.packages("sf")
install.packages("classInt")

# Chargement des librairies
library(happign)
library(sf)
library(dplyr)
library(leaflet)
library(classInt)

# 1. Fonction de création de la carte en Leaflet  
# 1.1 Fonction de création de classes effectifs inégaux
# 1.1.1 Progression arithmétique -
##Cette fonction permet de créer des classes d'effectifs inégaux. On l'utilisera dans le cas de d'une distribution asymétrique où min x est négatif.
breaks_arithmetique <- function(x, k) {
  xmin <- min(x, na.rm = TRUE)
  xmax <- max(x, na.rm = TRUE)
  # Raison r telle que xmin + r * (1 + 2 + ... + k) = xmax
  r <- (xmax - xmin) / (k * (k + 1) / 2)
  brks <- xmin + r * cumsum(0:k)
  brks[length(brks)] <- xmax # Assure l'inclusion du max
  return(brks)
}

#1.1.2 Progression géométrique 
##Cette fonction permet de créer des classes d'effectifs inégaux.On l'utilisera dans le cas de d'une distribution asymétrique où min x est positif(nécessite x > 0)
breaks_geometrique <- function(x, k) {
  xmin <- min(x, na.rm = TRUE)
  xmax <- max(x, na.rm = TRUE)
  if (xmin <= 0) {
    # Repli vers progression arithmétique si valeurs nulles ou négatives
    return(breaks_arithmetique(x, k))
  }
  q <- (xmax / xmin)^(1 / k)
  brks <- xmin * (q^(0:k))
  brks[length(brks)] <- xmax
  return(brks)
}

#1.2 Détection des modes
##Il n'existe pas de fonction prédéfinie pour calculer le nombre et la valeur des modes.Il faut donc coder le calcul de mode. Cette fonction renvoie une liste avec le nombre de mode et leur valeur.
trouver_modes <- function(x, tol_pic = 0.05) {
  x <- x[is.finite(x)]
  if (length(x) < 2 || stats::sd(x) == 0) {
    return(list(nb_modes = 0, modes = numeric(0)))
  }
  
  d <- stats::density(x, na.rm = TRUE)
  y <- d$y
  pics_idx <- which(diff(sign(diff(y))) == -2) + 1
  
  if (length(pics_idx) == 0) return(list(nb_modes = 0, modes = numeric(0)))
  
  max_y <- max(y[pics_idx])
  pics_significatifs <- pics_idx[y[pics_idx] >= tol_pic * max_y]
  
  # 1.2.2 Densité quasi plate - distribution uniforme
  if ((max(y) - min(y)) / max(y) < 0.15) {
    return(list(nb_modes = 0, modes = numeric(0)))
  }
  # 1.2.3 Résultats fonction trouver_mode
  list(
    nb_modes = length(pics_significatifs),
    modes = d$x[pics_significatifs]
  )
}

# 1.3 Fonction dicrétisation et nombre de classes 
## Fonction qui permet en fonction des positions relative de la moyenne, médiane et mode de déterminer la discrétisation et le nombre de classe adapaté.
determiner_discretisation <- function(x, borner_classes = TRUE, k_min = 3, k_max = 6) {
  x_clean <- x[is.finite(x)]
  N <- length(x_clean)
  
  moy <- mean(x_clean)
  med <- stats::median(x_clean)
  sigma <- stats::sd(x_clean)
  info_mode <- trouver_modes(x_clean)
  nb_modes <- info_mode$nb_modes
  
  #1.3.1 Formules pour le nombre de classes
  k_sturges <- round(1 + (10 / 3) * log10(N))
  k_scott   <- ceiling((max(x_clean) - min(x_clean)) / (3.5 * sigma * N^(-1/3)))
  k_rice    <- ceiling(2 * N^(1/3))
  
#Plafonnement à k_max = 6 par défaut pour la lisibilité sur la carte
  ajuster_k <- function(k) {
    if (!borner_classes) return(max(2, k))
    max(k_min, min(k_max, k))
  }
  
  tol <- 0.05 * max(sigma, 1e-9)
  est_egal <- function(a, b) abs(a - b) <= tol
  
  # 1.3.2. Discrétisation - distribution dans le cas bimodale ou multimodale (> 1 mode)
  if (nb_modes > 1) {
    return(list(
      type_distribution = "Distribution bimodale / multimodale",
      methode = "quantile",
      label_methode = "Effectifs égaux (Quantiles)",
      nb_classes = ajuster_k(k_rice),
      stats = list(moyenne = moy, mediane = med, modes = info_mode$modes)
    ))
  }
  
  # 1.3.3 Discrétisation - distribution uniforme (0 mode et Médiane = Moyenne)
  if (nb_modes == 0) {
    if (est_egal(med, moy)) {
      return(list(
        type_distribution = "Distribution uniforme",
        methode = "equal",
        label_methode = "Amplitude égale",
        nb_classes = ajuster_k(k_rice),
        stats = list(moyenne = moy, mediane = med, modes = numeric(0))
      ))
    } else {
      meth <- if (min(x_clean) > 0) "geometrique" else "arithmetique"
      return(list(
        type_distribution = "Distribution asymétrique (sans pic franc)",
        methode = meth,
        label_methode = paste("Progression", meth),
        nb_classes = ajuster_k(k_scott),
        stats = list(moyenne = moy, mediane = med, modes = numeric(0))
      ))
    }
  }
  
  # 1.3.4 Discrétisation - distribution dans le cas unimodale (1 mode)
  mode_val <- info_mode$modes[1]
  
  # 1.3.5 Discrétisation - distribution normale (Mode = Médiane = Moyenne)
  if (est_egal(mode_val, med) && est_egal(med, moy)) {
    return(list(
      type_distribution = "Distribution normale",
      methode = "sd",
      label_methode = "Moyenne et écart-type",
      nb_classes = ajuster_k(k_sturges),
      stats = list(moyenne = moy, mediane = med, modes = mode_val)
    ))
  }
  
  #  1.3.6 Discrétisation - distribution asymétrique (à droite ou à gauche)
  meth_asym <- if (min(x_clean) > 0) "geometrique" else "arithmetique"
  sens_asym <- if (mode_val > med && med > moy) "à droite" else if (mode_val < med && med < moy) "à gauche" else "mixte"
  
  return(list(
    type_distribution = paste("Distribution asymétrique", sens_asym),
    methode = meth_asym,
    label_methode = paste("Progression", meth_asym),
    nb_classes = ajuster_k(k_scott),
    stats = list(moyenne = moy, mediane = med, modes = mode_val)
  ))
}

# 1.4 Création carte avec Leaflet
creer_carte_iris <- function(data_sf, var_col, titre = "Titre", titre_legende = "Légende",
                             sources = "Sources", borner_classes = TRUE, k_min = 3, k_max = 6) {
  if (!var_col %in% names(data_sf)) {
    stop(paste0("La colonne '", var_col, "' est introuvable dans data_sf."))
  }
  
  req_vals <- data_sf[[var_col]]
  if (!is.numeric(req_vals)) {
    stop(paste0("La colonne '", var_col, "' doit être numérique (type actuel : ", class(req_vals)[1], ")."))
  }
  
  vals_clean <- req_vals[is.finite(req_vals)]
  
  # 1.4.1 Diagnostic et paramètres
  diag <- determiner_discretisation(
    vals_clean,
    borner_classes = borner_classes,
    k_min = k_min,
    k_max = k_max
  )
  
  # 1.4.2 Calcul des bornes (bins)
  if (diag$methode == "geometrique") {
    bins <- breaks_geometrique(vals_clean, diag$nb_classes)
  } else if (diag$methode == "arithmetique") {
    bins <- breaks_arithmetique(vals_clean, diag$nb_classes)
  } else {
    ci <- classInt::classIntervals(
      var = vals_clean,
      n = diag$nb_classes,
      style = diag$methode
    )
    bins <- ci$brks
  }
  
  bins <- unique(sort(bins))
  pal <- leaflet::colorBin(
    palette = "YlOrRd",
    domain = req_vals,
    bins = bins,
    na.color = "#dbd9d9"
  )
  
  # 1.4.3 Carte Leaflet
  leaflet(
    data = data_sf,
    width = 700,
    height = 700
  ) |>
    addPolygons(
      color = "#bab8b8",
      weight = 1,
      smoothFactor = 0.5,
      opacity = 1.0,
      fillColor = ~pal(req_vals),
      fillOpacity = 0.75,
      label = ~paste0(nom_iris, " : ", round(req_vals, 2)),
      labelOptions = labelOptions(
        sticky = TRUE,
        permanent = FALSE
      ),
      highlightOptions = highlightOptions(
        color = "darkred",
        weight = 2,
        bringToFront = TRUE
      )
    ) |>
    addControl(
      html = paste0(
        "<div style='font-weight: bold; font-size: 20px; color: #000000;'>", titre, "</div>",
        "<div style='font-size: 12px; color: #333333;'>",
        diag$type_distribution, "<br>",
        "Discrétisation : ", diag$label_methode, " (", length(bins) - 1, " classes)",
        "</div>"
      ),
      position = "topright"
    ) |>
    addControl(sources, position = "bottomleft") |>
    addLegend(
      pal = pal,
      values = req_vals,
      opacity = 0.8,
      title = titre_legende,
      position = "bottomright"
    ) |>
    addProviderTiles(providers$Stadia.StamenToner) |>
    fitBounds(4.6, 45.51, 5.16, 45.98, options = list())
}

#1.5 Chargement des données - à adapter en fonction des autres groupes
#1.5.1 Récupérer l'EPCI
epci_grandlyon <- get_wfs(layer = "ADMINEXPRESS-COG.2026:epci", query="code_siren='200046977'") |>
  st_transform(4326)


#1.5.2 Récupération IRIS et épuration de la couche
iris <- get_wfs(
  x = epci_grandlyon, 
  layer = "STATISTICALUNITS.IRISGE:iris_ge", 
  predicate = within()
) |>
  st_transform(4326)


iris <- iris |> select(-c(id, cleabs, iris, type_iris))
iris <- iris[!duplicated(iris), ] #enlève des duplicats 
boundingbox_iris <- st_bbox(iris)

#1.5.3 chargement et jointure données test
library(readxl)
library(dplyr)
library(stringr)

path_xlsx <- "data/base_ic_population_2023.xlsx"

# Charger l'onglet IRIS_2023 et CODE_IRIS en texte
data_sf_a <- read_excel(path_xlsx, sheet = "IRIS_2023") %>%
  mutate(
    CODE_IRIS = as.character(CODE_IRIS),
    # Décommente la ligne suivante si ton objet sf a des codes IRIS sur 9 caractères avec zéro initial :
    # CODE_IRIS = str_pad(CODE_IRIS, width = 9, side = "left", pad = "0")
  )

#Vérif le type et un aperçu des clés avant la jointure
head(data_sf_a$CODE_IRIS)
class(iris$code_iris)
class(data_sf_a$CODE_IRIS)

#Jointure
data_sf <- iris %>%
  mutate(code_iris = as.character(code_iris)) %>%
  inner_join(data_sf_a, by = c("code_iris" = "CODE_IRIS"))

head(data_sf)


#1.6 tester hors Shiny :
carte_test <- creer_carte_iris(
  data_sf = data_sf,
  var_col = "PART_POP_F_moins15",
  titre = "Part des femmes de moins de 15 ans",
  titre_legende = "Part (%)",
  sources = "INSEE / IGN"
)
carte_test
## Pour rendre interactive le titre et la légende, nous avons l'idée de créer un
## dictionnaire de variable qui associerait à chaque variable un titre et une légende
## mais pour ça on a besoin de la liste des variables


#1.7 tester dans Shiny (à ajouter dans la partie server) :
# output$map <- renderLeaflet({
#   creer_carte_iris(
#     data_sf = iris,
#     var_col = input$variable_choisie,
#     titre = input$titre_carte,
#     titre_legende = input$legende_carte,
#     sources = "Les sources"
#   )
# })
