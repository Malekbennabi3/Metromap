# ==============================================================================
# 1. RECOMPILATION & VÉRIFICATION DU PACKAGE (à lancer depuis le projet)
# ==============================================================================
devtools::document()
devtools::load_all()

# Vérification rapide des tests unitaires et des règles CRAN
devtools::test()
devtools::check(cran = TRUE)

# ==============================================================================
# 2. JEU DE DONNÉES DE TEST (reproduit le cas complet avec mots composés)
# ==============================================================================
library(ggplot2)

voies_metaboliques <- list(
  Glycolyse = c(
    "Glucose", "Glucose-6-P", "Fructose-6-P", "Fructose-1,6-bisP",
    "Glycéraldéhyde-3-P", "1,3-Bisphosphoglycérate", "3-Phosphoglycérate",
    "2-Phosphoglycérate", "Phosphoénolpyruvate", "Pyruvate", "Lactate"
  ),
  Voie_AcetylCoA = c(
    "Glucose", "Glucose-6-P", "Fructose-6-P", "Fructose-1,6-bisP",
    "Glycéraldéhyde-3-P", "1,3-Bisphosphoglycérate", "3-Phosphoglycérate",
    "2-Phosphoglycérate", "Phosphoénolpyruvate", "Pyruvate",
    "Acétyl-CoA", "Citrate"
  ),
  Cycle_Krebs = c(
    "Citrate", "Isocitrate", "alpha-Cétoglutarate", "Succinyl-CoA",
    "Succinate", "Fumarate", "Malate", "Oxaloacétate"
  ),
  Shunt_Glyoxylate = c("Isocitrate", "Glyoxylate", "Malate")
)

# ==============================================================================
# 3. GÉNÉRATION DU GRAPHIQUE ET CONTRÔLE VISUEL
# ==============================================================================
p <- plot_metromap(
  data = voies_metaboliques,
  layout = c(
    Glycolyse = "linear",
    Voie_AcetylCoA = "linear",
    Cycle_Krebs = "circular",
    Shunt_Glyoxylate = "linear"
  )
) +
  ggtitle("Validation visuelle - Métabolisme central") +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

# Affichage dans RStudio
print(p)

# ==============================================================================
# 4. EXPORT HAUTE DÉFINITION (anti-aliasing parfait)
# ==============================================================================
# Export vectoriel (SVG - netteté infinie)
ggsave("test_metromap.svg", plot = p, width = 11, height = 7)

# Export PNG haute résolution (300 DPI)
ggsave("test_metromap.png", plot = p, width = 11, height = 7, dpi = 300)



library(metromap)

# Exemple à partir d'un tableau (ou d'un fichier read.csv / read_excel)
mon_tableau <- data.frame(
  line = c("Glycolyse", "Glycolyse", "Glycolyse", "Krebs", "Krebs", "Krebs"),
  station = c("Glucose", "Pyruvate", "Lactate", "Citrate", "Isocitrate", "Malate"),
  order = c(1, 2, 3, 1, 2, 3)
)

# Même syntaxe que pour une liste
plot_metromap(
  data = mon_tableau,
  layout = c(Glycolyse = "linear", Krebs = "circular"),
  colors = c(Glycolyse = "#3d95fd", Krebs = "#F18046")
)





#---------------------------------------------------------------------------------------------------------------------------

library(metromap)
library(ggplot2)

# ==============================================================================
# 1. DÉFINITION DES 3 LISTES INDÉPENDANTES
# ==============================================================================
t1 <- paste0("etape", 11:18) # Cercle violet
t2 <- paste0("etape", 21:26) # Ligne grise
t3 <- paste0("etape", 31:38) # Ligne verte + cercle jaune

# ==============================================================================
# 2. PLOT 1 : CERCLE VIOLET (t1)
# ==============================================================================
p1 <- plot_metromap(
  data   = list(Cercle_Violet = t1),
  layout = c(Cercle_Violet = "circular"),
  colors = c(Cercle_Violet = "#8A2BE2")
) +
  ggtitle("Plot 1 : Cercle violet (t1)") +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

print(p1)

# ==============================================================================
# 3. PLOT 2 : LIGNE GRISE (t2)
# ==============================================================================
p2 <- plot_metromap(
  data   = list(Ligne_Grise = t2),
  layout = c(Ligne_Grise = "linear"),
  colors = c(Ligne_Grise = "#7F8C8D")
) +
  ggtitle("Plot 2 : Ligne grise (t2)") +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

print(p2)

# ==============================================================================
# 4. PLOT 3 : LIGNE VERTE + CERCLE JAUNE (t3)
# ==============================================================================
# On scinde t3 à l'étape pivot (t3[3]) pour créer la correspondance entre
# la partie linéaire verte et la boucle circulaire jaune
p3 <- plot_metromap(
  data = list(
    Ligne_Verte  = t3[1:3], # etape31 -> etape32 -> etape33
    Cercle_Jaune = t3[3:8]  # etape33 -> etape34 -> ... -> etape38
  ),
  layout = c(
    Ligne_Verte  = "linear",
    Cercle_Jaune = "circular"
  ),
  colors = c(
    Ligne_Verte  = "#24B064",
    Cercle_Jaune = "#F1C40F"
  )
) +
  ggtitle("Plot 3 : Ligne verte et cercle jaune (t3)") +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

print(p3)