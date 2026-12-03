# Cette fonction prépare le corpus en tokénisant et racinisant les mots
prepare_corpus=function(){
  data_presse <- readr::read.csv2("data-raw/csv_output.csv", header=TRUE,sep=",")|>
    dplyr::filter(journal_clean == "Le Progrès")|>
    dplyr::mutate(id_article = row_number())|>
    dplyr::select(-heure, -minute, -seconde, -date, -url) |>
    dplyr::mutate(
      date = make_date(annee, mois, jour),
      journal = str_squish(journal)
    )|>
    dplyr::mutate(longueur = str_length(texte)) |>
    dplyr::group_by(titre) |>
    dplyr::mutate(reprise = !stringr::str_detect(titre, "baignade à Confluence") &
             n() > 1 &
             longueur < max(longueur)) |>
    dplyr::ungroup() |>
    dplyr::select(-longueur) |>
    dplyr::mutate(id_article = row_number())
  data_analyse <- data_progres |>
    dplyr::filter(!reprise) |>
    dplyr::mutate(
      texte = texte |>
        # 1. Séparer les mots collés (minuscule suivie d'une majuscule)
        stringr::str_replace_all("([a-zà-ÿ])([A-ZÀ-Ý])", "\\1 \\2") |>
        # 2. Fusionner les expressions en un seul terme
        stringr::str_replace_all(stringr::regex("îlots? de chaleur", ignore_case = TRUE), "ilot_chaleur") |>
        stringr::str_replace_all(stringr::regex("îlots? de fraîcheur", ignore_case = TRUE), "ilot_fraicheur") |>
        stringr::str_replace_all(stringr::regex("espaces? verts?", ignore_case = TRUE), "espace_vert") |>
        stringr::str_replace_all(stringr::regex("vagues? de chaleur", ignore_case = TRUE), "vague_chaleur") |>
        stringr::str_replace_all(stringr::regex("fortes? chaleurs?", ignore_case = TRUE), "forte_chaleur") |>
        stringr::str_replace_all(stringr::regex("épisodes? caniculaires?", ignore_case = TRUE), "episode_caniculaire") |>
        stringr::str_replace_all(stringr::regex("jeux d[’']eau", ignore_case = TRUE), "jeux_eau") |>
        stringr::str_replace_all(stringr::regex("quartiers? prioritaires?", ignore_case = TRUE), "quartier_prioritaire") |>
        stringr::str_replace_all(stringr::regex("politique de la ville", ignore_case = TRUE), "politique_ville") |>
        # 3. Remplacer les apostrophes par une espace
        stringr::str_replace_all("[’']", " ")
    )
  
  # Découpage des articles en mots : une ligne par mot
  tok_article <- data_analyse |>
    tidytext::unnest_tokens(output = "mot",
                            input = texte,
                            token = "words")

  # Suppression des mots vides (liste française de proustr)
  tok_article_clean <- tok_article |>
    dplyr::anti_join(proustr::proust_stopwords(), by = c("mot" = "word"))
  
  # ---- Tokens pour le nuage de mots -------------------------------------------
  # `tok_article_clean` doit exister (une ligne = un mot d'un article) avec :
  #   - `mot`        : le mot nettoyé (en minuscules)
  #   - une colonne identifiant l'article, à renseigner ci-dessous
  # tok_article_clean <- readRDS("C:/Users/marti/OneDrive/Bureau/weshou/tok_article_clean.rds")
  
  COL_ID <- "id_article"   # <-- À ADAPTER : nom de la colonne identifiant l'article
  
  tok <- tok_article_clean %>%
    dplyr::rename(id_art = all_of(COL_ID)) %>%
    dplyr::mutate(mot    = stringr::str_to_lower(mot),
           racine = SnowballC::wordStem(mot, language = "french"))
  return(tok)
}
