#' Fonction de création de classes effectifs inégaux Progression arithmétique -
#' Cette fonction permet de créer des classes d'effectifs inégaux. On l'utilisera dans le cas de d'une distribution asymétrique où min x est négatif.
#' @param x valeurs à catégoriser
#' @param k nombre de catégories
breaks_arithmetique <- function(x, k) {
  xmin <- min(x, na.rm = TRUE)
  xmax <- max(x, na.rm = TRUE)
  # Raison r telle que xmin + r * (1 + 2 + ... + k) = xmax
  r <- (xmax - xmin) / (k * (k + 1) / 2)
  brks <- xmin + r * cumsum(0:k)
  brks[length(brks)] <- xmax # Assure l'inclusion du max
  return(brks)
}

#  Progression géométrique 
#' Fonction de création de classes effectifs inégaux Progression arithmétique
#' Cette fonction permet de créer des classes d'effectifs inégaux.On l'utilisera dans le cas de d'une distribution asymétrique où min x est positif(nécessite x > 0)
#' Cette fonction permet de créer des classes d'effectifs inégaux. On l'utilisera dans le cas de d'une distribution asymétrique où min x est négatif.
#' @param x valeurs à catégoriser
#' @param k nombre de catégories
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

#' Détection des modes
#' @param x vecteur numérique dont on cherche les modes
#' @param tol_pic tolérance
#' Il n'existe pas de fonction prédéfinie pour calculer le nombre et la valeur des modes.Il faut donc coder le calcul de mode. Cette fonction renvoie une liste avec le nombre de mode et leur valeur.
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
  
  # Densité quasi plate - distribution uniforme
  if ((max(y) - min(y)) / max(y) < 0.15) {
    return(list(nb_modes = 0, modes = numeric(0)))
  }
  #  Résultats de la fonction trouver_mode
  list(
    nb_modes = length(pics_significatifs),
    modes = d$x[pics_significatifs]
  )
}

#' Détection des modes
#' Fonction qui permet en fonction des positions relative de la moyenne, médiane et mode de déterminer la discrétisation et le nombre de classe adapaté.
#' @param x vecteur quantitatif que l'on cherche à catégoriser
#' @param borner_classes Paramètre déterminant s'il faut borner les classes (Valeur par défaut: FAUX)
#' @param k_min Valeur par défaut: 3
#' @param k_max Nombre de classes maximum. Valeur par défaut: 6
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
