#' Prépare les données iris 
#' @export
#' @examples
#' prepare_iris_geom()
prepare_iris_geom=function(){
  epci_grandlyon <- happign::get_wfs(layer = "ADMINEXPRESS-COG.2026:epci", query="code_siren='200046977'") |>
    sf::st_transform(4326)
  # Récupération IRIS et épuration de la couche
  iris <- happign::get_wfs(
    x = epci_grandlyon, 
    layer = "STATISTICALUNITS.IRISGE:iris_ge", 
    predicate = happign::within()
  ) |>
    sf::st_transform(4326)
  iris <- iris |> dplyr::select(-c(id, cleabs, iris, type_iris))
  iris <- iris[!duplicated(iris), ] #enlève des duplicats 
  boundingbox_iris <- sf::st_bbox(iris)
  return(iris)
}