# Installer le package "tidyverse"
install.packages("tidyverse")

# Activation du package pour cette session
library(tidyverse)

# 1. Importation du fichier avec les données bibliométriques de Web of Science
wos <- read_lines("/Users/oli/Desktop/Université/ULaval/automne_2026/pol_6078/projetsession/analysearticles/data/wos_articles.txt")

  # Nettoyage du document pour supprimer le code du début et de la fin du fichier, qui produisent des "publications" additionnelles

  # Ajout manuel de l'affiliation dans pour la 14 publication dans le document, qui n'était pas donnée par WoS (Une simple recherche Ctrl+F "C1" montrait qu'il manquait cette info)

# 2. Séparer le fichier en publications - Vérifier qu'il y a bien 190 documents (vecteurs)
publications <- str_split(
  paste(wos, collapse = "\n"),
  "\nER\n" # On coupe aux endroits une ligne contient seulement « ER »
)[[1]]

# 3. Extraction des années de publication
anneespubs <- tibble(
  publication = seq_along(publications),
  annee = as.integer(
    str_match(publications, regex("(?m)^PY\\s+(\\d{4})"))[, 2])) # Récupère les quatres chiffres qui suivent le début de la ligne PY qui indique l'année de publication

  # Filtrer les publications pour la période voulu (Il y avait deux articles de 2027)
anneespubs <- anneespubs %>%
  filter(annee >= 2022, annee <= 2026)

# 4. Extraction des affiliations
affiliations <- tibble(
  publication = seq_along(publications),
  c1 = str_match(
    publications,
    regex("(?ms)^C1\\s+(.*?)(?=^[A-Z0-9]{2}\\s|\\z)") # On sélectionne tout ce qui suit C1 (affiliation) jusqu'au début d'une nouvelle ligne
  )[, 2]
) %>%
  mutate(affiliation = str_split(c1, "\\n(?=\\s*\\[)")) %>%  
  unnest(affiliation) %>% # Chaque affiliation a sa propre ligne                               
  mutate(affiliation = str_trim(affiliation)) %>%
  filter(affiliation != "") %>%
  select(publication, affiliation)

  # Ajouter l'année à chaque affiliation
affiliations <- affiliations %>%
  inner_join(anneespubs, by = "publication")

# 5. Créer une liste des pays contenus dans les affiliations
pays_connus <- c(
  "Argentina", "Australia", "Austria", "Bahrain", "Belgium",
  "Brazil", "Bulgaria", "Canada", "Chile", "Croatia",
  "Czech Republic", "Denmark", "Ecuador", "Egypt", "England",
  "Ethiopia", "Finland", "France", "Germany", "Greece", "Hungary",
  "India", "Indonesia", "Iraq", "Ireland", "Italy", "Japan",
  "Luxembourg", "Mexico", "Morocco", "Netherlands",
  "New Zealand", "North Ireland", "Norway", "Oman",
  "Pakistan", "Peoples R China", "Peru", "Poland", "Portugal",
  "Romania", "Russia", "Scotland", "Singapore", "Slovakia",
  "South Africa", "South Korea", "Spain", "Sweden",
  "Switzerland", "Taiwan", "Thailand", "Turkey", "Uganda",
  "USA", "Wales"
)

  # En utilisant la liste de pays, on demande au code de reconnaître le pays à la fin de chaque affiliation
motif_pays <- paste0(
  "\\b(",
  paste(
    pays_connus[order(nchar(pays_connus), decreasing = TRUE)],
    collapse = "|"), ")\\.?$"
)

  # Ajoute la colonne "pays brut" dans le tableau de données "affiliations"
affiliations <- affiliations %>%
  mutate(
    affiliation = str_trim(affiliation),
    pays_brut = str_match(
      affiliation,
      regex(motif_pays, ignore_case = TRUE)
    )[, 2])

# 6. Uniformisation des noms de pays pour la Chine et le UK, le tout dans une nouvelle colonne
affiliations <- affiliations %>%
  mutate(
    pays = case_when(
      str_to_lower(pays_brut) == "peoples r china" ~ "China",
      str_to_lower(pays_brut) == "usa" ~ "United States",
      str_to_lower(pays_brut) %in%
        c("england", "scotland", "wales", "north ireland") ~
        "United Kingdom",
      TRUE ~ pays_brut))

# 7. Attribution des régions géographiques pour chaque pays dans une nouvelle colonne "region"
affiliations <- affiliations %>%
  mutate(
    region = case_when(

      pays %in% c(
        "Egypt", "Ethiopia", "Morocco",
        "South Africa", "Uganda"
      ) ~ "Afrique",

      pays %in% c(
        "Argentina", "Brazil", "Canada",
        "Chile", "Ecuador", "Mexico", "Peru", "United States"
      ) ~ "Amériques",

      pays %in% c(
        "Bahrain", "China", "India", "Indonesia",
        "Iraq", "Japan", "Oman", "Pakistan",
        "Singapore", "South Korea", "Taiwan",
        "Thailand", "Turkey"
      ) ~ "Asie",

      pays %in% c(
        "Austria", "Belgium", "Bulgaria", "Croatia",
        "Czech Republic", "Denmark", "Finland",
        "France", "Germany", "Greece", "Hungary", "Ireland",
        "Italy", "Luxembourg", "Netherlands",
        "Norway", "Poland", "Portugal", "Romania",
        "Russia", "Slovakia", "Spain", "Sweden",
        "Switzerland", "United Kingdom"
      ) ~ "Europe",

      pays %in% c(
        "Australia", "New Zealand"
      ) ~ "Océanie",

      TRUE ~ NA_character_))

# 8. Graphique 1 : nombre de pays par publication
  # Compter le nombre de pays distincts par publication et le nombre de publications pour chaque nombre de pays
donnees_graphique1 <- affiliations %>%
  filter(!is.na(pays)) %>%
  distinct(publication, pays) %>%
  count(publication, name = "nb_pays") %>%
  count(nb_pays, name = "nb_publications")

  # Créer le graphique
graphique1 <- ggplot(donnees_graphique1,
  aes(x = factor(nb_pays), y = nb_publications)) +
  geom_col(width = 0.75, fill = "#257de0") +
  geom_text(aes(label = nb_publications), vjust = -0.5, size = 3) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(x = "Nombre de pays d'affiliation par publication", y = "Nombre de publications") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())

graphique1

# 9. Graphique 2 : affiliations par région et par année
  # Compter les affiliations par année et par région
donnees_graphique2 <- affiliations %>%
  filter(!is.na(region), !is.na(annee)) %>%
  count(annee, region, name = "nb_affiliations")

  # Ordonner les régions
donnees_graphique2 <- donnees_graphique2 %>%
  mutate(
    region = factor(
      region,
      levels = c("Afrique", "Amériques", "Asie", "Europe", "Océanie")),
    annee = factor(annee))

  # Couleurs des régions pour le graphique et la légende
couleurs_regions <- c(
  "Afrique"   = "#e8b02c",
  "Amériques" = "#257de0",
  "Asie"      = "#f47230",
  "Europe"    = "#1fa187",
  "Océanie"   = "#8a63d2"
)

  # Créer le graphique
graphique2 <- ggplot(
  donnees_graphique2,
  aes(x = annee, y = nb_affiliations, fill = region)) +
  geom_col(width = 0.75) +
  scale_fill_manual(values = couleurs_regions) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Année de publication", y = "Nombre d'affiliations", fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.major.x = element_blank(), panel.grid.minor = element_blank())

graphique2

# 10. Enregistrer les deux graphiques en format png
ggsave("/Users/oli/Desktop/Université/ULaval/automne_2026/pol_6078/projetsession/analysearticles/figures/graphique_1_pays_par_publication.png", graphique1,
       width = 8, height = 5, dpi = 300, bg = "white")
ggsave("/Users/oli/Desktop/Université/ULaval/automne_2026/pol_6078/projetsession/analysearticles/figures/graphique_2_regions_par_annee.png", graphique2,
       width = 8, height = 5, dpi = 300, bg = "white")
