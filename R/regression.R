#' Fonction pour un graphique avec une courbe de régression
#' @param data Le jeu de données utilisé pour la fonction
#' @param x_choix Choix de la variable en x (abscisse). Passé entre guillemets.
#' @param y_choix Choix de la variable en y (ordonnée). Passé entre guillemets.
#' @param log_x Applique un log sur la variable x, soit une multiplication de la variable par une constante (default: FALSE)
#' @param log_y Applique un log sur la variable y, soit une multiplication de la variable par une constante (default: FALSE)
#' @param label_x Définit le nom de la légende de l'axe x (default: NULL), soit le nom de la variable x
#' @param label_y Définit le nom de la légende de l'axe y (default: NULL), soit le nom de la variable y
#' @export
#' @return Un graphique avec une courbe de régression
graph_reg <- function(data,
                     x_choix, 
                     y_choix, 
                     log_x = FALSE, 
                     log_y = FALSE,
                     label_x = NULL, 
                     label_y = NULL
){
  # Gestion dynamique du nom des axes en fonction de la variable choisie
  if (is.null(label_x)) label_x <- rlang::as_label(rlang::enquo(x_choix))
  if (is.null(label_y)) label_y <- rlang::as_label(enquo(y_choix))
  
  # Pour les log()
  if (log_x) label_x <- paste0("log(", label_x, ")")
  if (log_y) label_y <- paste0("log(", label_y, ")")
  
  # Définition des paramètres x et y pour le graphique
  x_var <- if (log_x) rlang::expr(log({{ x_choix }})) else rlang::expr({{ x_choix }})
  y_var <- if (log_y) rlang::expr(log({{ y_choix }})) else rlang::expr({{ y_choix }})
  
  # Création du graphique
  graph <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_var, y = !!y_var)) +
    # Valeur du jeu de données
    ggplot2::geom_point(color = "#515151", size = 3) +
    # Courbe de régression
    ggplot2::geom_smooth(method = "lm", se = FALSE, color = "#BE5103") +
    # Affichage de la p-value et du R²
    ggpmisc::stat_poly_eq(
      ggplot2::aes(label = paste(ggplot2::after_stat(rr.label), 
                                 ggplot2::after_stat(p.value.label), 
                                 sep = "~~~~")), 
      formula = y ~ x, 
      parse = TRUE, 
      label.x = "right", 
      label.y = "top", 
      color = "#BE5103", 
      size = 6
      ) +
    
    # Couleurs à revoir en fonction de la charte graphique
    ggplot2::theme_minimal(base_size = 14) +
    
    # Thème à personnaliser selon la charte graphique
    ggplot2::theme(
      plot.title = ggplot2::element_text(family = "Arial", size = 25L, face = "bold", hjust = 0.5),
      plot.caption = ggplot2::element_text(family = "Arial", size = 8L, face = "italic", hjust = c(1, 0)),
      axis.title = ggplot2::element_text(family = "Arial", size = 15L),
      axis.text.x = ggplot2::element_text(family = "Arial", size = 12L),
      axis.text.y = ggplot2::element_text(family = "Arial", size = 12L)) +
    
    # Gestion de l'habillage (à voir pour les sources)
    ggplot2::labs(
      title = "Courbe de régression", 
      x = label_x, 
      y = label_y,
      caption = c("GEONUM, 2026", "Sources : ???, 2026"))
  return(graph)  
}
