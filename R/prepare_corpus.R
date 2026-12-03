

prepare_corpus=function(){
  
  data_presse <- read.csv2("data-raw/csv_output.csv", header=TRUE,sep=",")
  
  data_progres <- data_presse |>
    filter(journal_clean == "Le Progrès")
  data_progres <- data_progres |>
    mutate(id_article = row_number())
  data_progres <- data_progres |>
    select(-heure, -minute, -seconde, -date, -url) |>
    mutate(
      date = make_date(annee, mois, jour),
      journal = str_squish(journal)
    )
  data_progres <- data_progres |>
    mutate(longueur = str_length(texte)) |>
    group_by(titre) |>
    mutate(reprise = !str_detect(titre, "baignade à Confluence") &
             n() > 1 &
             longueur < max(longueur)) |>
    ungroup() |>
    select(-longueur) |>
    mutate(id_article = row_number())
  data_progres |> count(reprise)
  data_analyse <- data_progres |>
    filter(!reprise)
  
  
  
  data_analyse |>
    filter(id_article == 3) |>
    pull(texte)
  
  data_analyse <- data_analyse |>
    mutate(
      texte = texte |>
        # 1. Séparer les mots collés (minuscule suivie d'une majuscule)
        str_replace_all("([a-zà-ÿ])([A-ZÀ-Ý])", "\\1 \\2") |>
        # 2. Fusionner les expressions en un seul terme
        str_replace_all(regex("îlots? de chaleur", ignore_case = TRUE), "ilot_chaleur") |>
        str_replace_all(regex("îlots? de fraîcheur", ignore_case = TRUE), "ilot_fraicheur") |>
        str_replace_all(regex("espaces? verts?", ignore_case = TRUE), "espace_vert") |>
        str_replace_all(regex("vagues? de chaleur", ignore_case = TRUE), "vague_chaleur") |>
        str_replace_all(regex("fortes? chaleurs?", ignore_case = TRUE), "forte_chaleur") |>
        str_replace_all(regex("épisodes? caniculaires?", ignore_case = TRUE), "episode_caniculaire") |>
        str_replace_all(regex("jeux d[’']eau", ignore_case = TRUE), "jeux_eau") |>
        str_replace_all(regex("quartiers? prioritaires?", ignore_case = TRUE), "quartier_prioritaire") |>
        str_replace_all(regex("politique de la ville", ignore_case = TRUE), "politique_ville") |>
        # 3. Remplacer les apostrophes par une espace
        str_replace_all("[’']", " ")
    )
  
  # Découpage des articles en mots : une ligne par mot
  tok_article <- data_analyse |>
    unnest_tokens(output = "mot",
                  input = texte,
                  token = "words")
  
  # Nombre total de mots dans le corpus
  nrow(tok_article)
  
  # Aperçu des 20 premiers mots
  tok_article |>
    select(id_article, mot) |>
    head(20)
  
  # Suppression des mots vides (liste française de proustr)
  tok_article_clean <- tok_article |>
    anti_join(proust_stopwords(), by = c("mot" = "word"))
  
  # Combien de mots avant / après
  nrow(tok_article)
  nrow(tok_article_clean)
  
  
  # ---- Tokens pour le nuage de mots -------------------------------------------
  # `tok_article_clean` doit exister (une ligne = un mot d'un article) avec :
  #   - `mot`        : le mot nettoyé (en minuscules)
  #   - une colonne identifiant l'article, à renseigner ci-dessous
  # tok_article_clean <- readRDS("C:/Users/marti/OneDrive/Bureau/weshou/tok_article_clean.rds")
  
  COL_ID <- "id_article"   # <-- À ADAPTER : nom de la colonne identifiant l'article
  
  tok <- tok_article_clean %>%
    rename(id_art = all_of(COL_ID)) %>%
    mutate(mot    = str_to_lower(mot),
           racine = wordStem(mot, language = "french"))
  return(tok)
}
