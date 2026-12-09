library(tidyverse)
library(ggplot2)

getwd()

# read_delim() car indicateur utilise le point-virgule (;) plutôt que décimale (.)
adisq_2024 <- read_delim("/Users/antoinedesrosiers/Documents/GitHub/AntoineDesrosiers.github.io/projet_session/data/adisq_2024_complet_R.csv", delim = ";")

# 1. Diagramme à barres classé par le score des paroles avec la chanson gagnante à l'ADISQ en vert
graphique_paroles <- ggplot(adisq_2024, aes(x = reorder(Titre, Paroles_Total_10), y = Paroles_Total_10, fill = Statut)) + # titres triés selon leur score et Couleur de remplissage selon le statut (Gagnante vs Nommée)
  geom_col(width = 0.65) + # width que Gemini recommande pour le graphique
  geom_text(
    aes(label = sprintf("%.2f", Paroles_Total_10)), # Formate la variable Paroles_Total_10 avec 2 décimales après la virgule
    hjust = -0.15, size = 3.5, fontface = "bold", color = "#1E293B" # Format du texte
  ) +
  coord_flip() + # Plus facile de lire les titres des chansons à l'horizontale qu'à la verticale
  scale_fill_manual(
    values = c("G" = "#1B5E20", "N" = "#2C3E50"),
    labels = c("G" = "Gagnante", "N" = "Nommée")
  ) +
  scale_y_continuous(limits = c(0, 8.2), breaks = 0:8) + # Échelle proposée par Gemini
  labs(
    title = "Score de la qualité textuelle des chansons en nommination (ADISQ 2024)",
    x = NULL,
    y = "Score des paroles (sur 10)",
    fill = "Statut",
    caption = "Source : Paroles des chansons (Bandcamp, Musixmatch, Lyrics On Demand, CajunLyrics) et Grille de codage (Rimes /5 + Complexité des mots /5)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top", # Place la légende en haut du graphique
  )

# 2. Exporter le graphique en image PNG haute résolution
ggsave(
  filename = "graphique_paroles_adisq2024.png",
  plot = graphique_paroles,                     # Le graphique à sauvegarder
  path = "/Users/antoinedesrosiers/Documents/GitHub/AntoineDesrosiers.github.io/projet_session/images",
  width = 9,                                    # Largeur (en pouces par défaut)
  height = 5.5,                                 # Hauteur (en pouces)
  dpi = 300,                                    # Résolution haute qualité
  bg = "white"                                  # IMPORTANT : force un fond blanc (sinon transparent avec theme_minimal)
)