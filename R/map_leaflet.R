
#' Création carte leaflet
#' @param data_sf les données à tracer
#' @param var_col le nom de la variable qui définit l'échelle de couleur
#' @param titre le titre
#' @param titre_legende le titre de la légende
#' @param sources les sources
#' @param borner_classes Doit-on borner les classes. Valeur par défaut TRUE
#' @param k_min Nombre de classes minimal (par défaut: 3)
#' @param k_max Nombre de classes maximal (par défaut: 6)
#' @export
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
  leaflet::leaflet(
    data = data_sf,
    width = 700,
    height = 700
  ) |>
    leaflet::addPolygons(
      color = "#bab8b8",
      weight = 1,
      smoothFactor = 0.5,
      opacity = 1.0,
      fillColor = ~pal(req_vals),
      fillOpacity = 0.75,
      label = ~paste0(nom_iris, " : ", round(req_vals, 2)),
      labelOptions = leaflet::labelOptions(
        sticky = TRUE,
        permanent = FALSE
      ),
      highlightOptions = leaflet::highlightOptions(
        color = "darkred",
        weight = 2,
        bringToFront = TRUE
      )
    ) |>
    leaflet::addControl(
      html = paste0(
        "<div style='font-weight: bold; font-size: 20px; color: #000000;'>", titre, "</div>",
        "<div style='font-size: 12px; color: #333333;'>",
        diag$type_distribution, "<br>",
        "Discrétisation : ", diag$label_methode, " (", length(bins) - 1, " classes)",
        "</div>"
      ),
      position = "topright"
    ) |>
    leaflet::addControl(sources, position = "bottomleft") |>
    leaflet::addLegend(
      pal = pal,
      values = req_vals,
      opacity = 0.8,
      title = titre_legende,
      position = "bottomright"
    ) |>
    leaflet::addProviderTiles(leaflet::providers$Stadia.StamenToner) |>
    leaflet::fitBounds(4.6, 45.51, 5.16, 45.98, options = list())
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

#' Préparation des données IRIS par jointure avec les attributs
#' @param iris_geom   
#' @export
prepa_data = function(iris_geom){
  ##import de la couche de donnée
  attributs_cosia <- read.csv("data/iris_cosia.csv", sep = ",") |> 
    dplyr::select(-X,-cleabs,-code_insee,-nom_commune,-iris,-nom_iris,-type_iris,-area_iris)
  attributs_societe <- read.csv("data/iris_societe.csv", sep = ",")|> 
    dplyr::select(-cleabs,-code_insee,-nom_commune,-iris,-nom_iris,-type_iris) |> 
    dplyr::mutate_if(is.character,function(x){x[which(x=="ns")]=NA;return(x)}) |> 
    dplyr::mutate_if(is.character,as.numeric)
  ##jointure
  iris <- iris_geom |>
    dplyr::mutate(code_iris = as.integer(code_iris)) |>
    dplyr::left_join(attributs_cosia, by = "code_iris") |> 
    dplyr::left_join(attributs_societe, by = "code_iris")
  
  return(iris)
}

