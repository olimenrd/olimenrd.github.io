# Installer le package "tidyverse"
install.packages("tidyverse")

# Activation du package pour cette session
library(tidyverse)

# 1. Importation des données de l'analyse de texte (LibreQDA)
donnees <- read_csv("/Users/oli/Desktop/Université/ULaval/automne_2026/pol_6078/projetsession/analysethemes/data/donnees_themes.txt")

# 2. Filtrer les données pour le Canada
donnees_canada <- donnees %>%
  filter(pays == "Canada") %>%
  mutate(
    theme = factor(theme, levels = rev(c(
      "Attraction", "Retombées", "Compétitivité", "Innovation", "Support",
      "Ouverture / collaboration", "Protection",
      "Risque pour la sécurité nationale",
      "Pression sur l'écosystème de recherche", "Détournement"))),
    groupe = factor(groupe, levels = c("Soi", "Autre")))

# 3. Filtrer les données pour les États-Unis
donnees_usa <- donnees %>%
  filter(pays == "États-Unis") %>%
  mutate(
    theme = factor(theme, levels = rev(c(
      "Compétitivité", "Innovation", "Ouverture / collaboration", "Attraction",
      "Retombées", "Protection", "Support",
      "Risque pour la sécurité nationale", "Détournement",
      "Pression sur l'écosystème de recherche"))),
    groupe = factor(groupe, levels = c("Soi", "Autre")))

# 4. Filtrer les données pour la Chine
donnees_chine <- donnees %>%
  filter(pays == "Chine") %>%
  mutate(
    theme = factor(theme, levels = rev(c(
      "Compétitivité", "Innovation", "Attraction", "Support", "Retombées",
      "Ouverture / collaboration", "Protection",
      "Pression sur l'écosystème de recherche", "Détournement",
      "Risque pour la sécurité nationale"))),
    groupe = factor(groupe, levels = c("Soi", "Autre")))

# 5. Établir les couleurs utilisées dans les figures plus bas
couleurs <- c("Soi" = "#257de0", "Autre" = "#ed4a2d")

# 6. Figure 1 : Canada
figure_1 <- ggplot(donnees_canada, aes(x = occurrences, y = theme, fill = groupe)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = occurrences), hjust = -0.75, size = 3) +
  scale_fill_manual(values = couleurs) +
  scale_x_continuous(limits = c(0, 20)) +
  labs(x = "Nombre d'occurrences", y = "Thèmes", fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())

  #Pour voir le graphique et ajuster au besoin 
figure_1

  #Pour télécharger le graphique en format png
ggsave("/Users/oli/Desktop/Université/ULaval/automne_2026/pol_6078/projetsession/analysethemes/figures/figure_1_canada.png", figure_1, width = 8, height = 5, dpi = 300, bg = "white")

# 7. Figure 2 : États-Unis
figure_2 <- ggplot(donnees_usa, aes(x = occurrences, y = theme, fill = groupe)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = occurrences), hjust = -0.75, size = 3) +
  scale_fill_manual(values = couleurs) +
  scale_x_continuous(limits = c(0, 20)) +
  labs(x = "Nombre d'occurrences", y = "Thèmes", fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())

  #Pour voir le graphique et ajuster au besoin 
figure_2

  #Pour télécharger le graphique en format png
ggsave("/Users/oli/Desktop/Université/ULaval/automne_2026/pol_6078/projetsession/analysethemes/figures/figure_2_etats_unis.png", figure_2, width = 8, height = 5, dpi = 300, bg = "white")

# 8. Figure 3 : Chine
figure_3 <- ggplot(donnees_chine, aes(x = occurrences, y = theme, fill = groupe)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = occurrences), hjust = -0.75, size = 3) +
  scale_fill_manual(values = couleurs) +
  scale_x_continuous(limits = c(0, 20)) +
  labs(x = "Nombre d'occurrences", y = "Thèmes", fill = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())

  #Pour voir le graphique et ajuster au besoin 
figure_3

  #Pour télécharger le graphique en format png
ggsave("/Users/oli/Desktop/Université/ULaval/automne_2026/pol_6078/projetsession/analysethemes/figures/figure_3_chine.png", figure_3, width = 8, height = 5, dpi = 300, bg = "white")

# 9. Tableau cummulatif de comparaison entre les pays
tableau <- donnees %>%
  group_by(pays) %>%
  summarise(
    soi   = sum(occurrences[groupe == "Soi"]),
    autre = sum(occurrences[groupe == "Autre"])
  ) %>%
  mutate(
    total     = soi + autre,
    pct_soi   = round(soi / total * 100, 1),
    pct_autre = round(autre / total * 100, 1))

tableau <- tableau[match(c("Canada", "États-Unis", "Chine"), tableau$pays), ]

print(tableau)

  #Pour mettre le tableau en image et le télécharger
install.packages("gt")
install.packages("webshot2") #package pour exporter en image

library(gt)
library(webshot2)

tableau_gt <- tableau %>%
  gt() %>%
  cols_label(
    pays = "Pays", soi = "Soi", autre = "Autre", total = "Total",
    pct_soi = "Soi (%)", pct_autre = "Autre (%)") %>%
  fmt_number(
    columns = c(pct_soi, pct_autre),
    decimals = 1, dec_mark = ",", pattern = "{x} %")%>%
  cols_width(
    pays ~ px(180),
    everything() ~ px(100)) %>%
  cols_align(align = "left") %>%
  tab_style(
    style = cell_text(weight = "bold"),
    locations = cells_column_labels())

  # Pour voir le tableau et l'ajuster au besoin
tableau_gt

  # Pour enregistrer le tableau au format png
gtsave(tableau_gt, "/Users/oli/Desktop/Université/ULaval/automne_2026/pol_6078/projetsession/analysethemes/tableaux/tableau_1_totaux.png")
