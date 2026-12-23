library(metromap)
library(ggplot2) # Optionnel : pour ajouter un titre ou exporter le graphique

# --- CAS 1 : Entrée sous forme de liste nommée (topologie hybride) ---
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

# Création du graphique avec disposition hybride (linéaire + circulaire)
p <- plot_metromap(
  data = voies_metaboliques,
  layout = c(
    Glycolyse = "linear",
    Voie_AcetylCoA = "linear",
    Cycle_Krebs = "circular",
    Shunt_Glyoxylate = "linear"
  )
)

print(p)

# --- CAS 2 : Entrée sous forme de tableau (data.frame) ---
df_etapes <- data.frame(
  line = c(rep("Ligne A", 4), rep("Ligne B", 3)),
  station = c("Départ", "Étape 1", "Correspondance", "Arrivée A",
              "Origine B", "Correspondance", "Arrivée B"),
  order = c(1, 2, 3, 4, 1, 2, 3)
)

plot_metromap(df_etapes, layout = "linear")

library(ggplot2)

# Palette adaptée au daltonisme (viridis)
plot_metromap(voies_metaboliques) +
  scale_color_viridis_d(option = "plasma")

# Ou palette RColorBrewer
plot_metromap(voies_metaboliques) +
  scale_color_brewer(palette = "Set1")