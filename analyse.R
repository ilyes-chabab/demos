# ===============================
# Analyse exploratoire - Abstention
# ===============================

# 1. Installer et charger les packages nécessaires
# install.packages(c("tidyverse", "reshape2"))
library(tidyverse)
library(reshape2)

# 2. Charger les données
data_path <- "data/data_abs.csv"
df <- read.csv(data_path, stringsAsFactors = FALSE)

# 3. Vérification rapide
glimpse(df)      # Structure et types
summary(df)      # Statistiques de base
head(df)         # Aperçu des premières lignes

# 4. Analyse univariée
# ---- Variables numériques ----
numeric_cols <- c("HLM", "Salairemoy", "Ouvrier", "Employe", "PI", "Cadres",
                  "Artisant", "Agri", "TxPauv", "NonDiplome", "txcho", "txabs")

# Statistiques descriptives
df %>% select(all_of(numeric_cols)) %>% summary()

# Histogrammes pour chaque variable
for (col in numeric_cols) {
  ggplot(df, aes_string(x = col)) +
    geom_histogram(fill = "skyblue", color = "black", bins = 15) +
    labs(title = paste("Distribution de", col), x = col, y = "Nombre d'observations") +
    theme_minimal() -> p
  print(p)
}

# ---- Variables catégorielles ----
# Aperçu des départements
df %>% count(Department) %>% head(10)

# 5. Analyse bivariée
# ---- Corrélation entre variables numériques ----
cor_matrix <- cor(df %>% select(all_of(numeric_cols)), use = "complete.obs")
print(round(cor_matrix, 2))

# Matrice de corrélation graphique
cor_df <- melt(cor_matrix)
ggplot(cor_df, aes(Var1, Var2, fill = value)) +
  geom_tile() +
  geom_text(aes(label = round(value, 2)), color = "white", size = 4) +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0) +
  theme_minimal() +
  labs(title = "Matrice de corrélation")

# ---- Relation TxAbs avec d'autres variables ----
target <- "txabs"
predictors <- c("TxPauv", "txcho", "Salairemoy", "Ouvrier", "Employe", "PI", "Cadres")

for (col in predictors) {
  ggplot(df, aes_string(x = col, y = target)) +
    geom_point(color = "darkred", size = 2) +
    geom_smooth(method = "lm", se = TRUE, color = "blue") +
    labs(title = paste("Taux d'abstention vs", col),
         x = col, y = "Taux d'abstention (%)") +
    theme_minimal() -> p
  print(p)
}

# ---- Boxplots pour variables catégorielles si besoin ----
# Par exemple, on pourrait créer une catégorie HLM haute/basse
df <- df %>% mutate(HLM_cat = ifelse(HLM > median(HLM), "HLM élevé", "HLM faible"))

ggplot(df, aes(x = HLM_cat, y = txabs)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Taux d'abstention selon HLM", x = "Catégorie HLM", y = "Taux d'abstention (%)") +
  theme_minimal()

# 6. Interprétations rapides
# - TxPauv et txcho semblent positivement corrélés avec txabs : plus de pauvreté et chômage => plus d'abstention
# - Salairemoy semble corrélé négativement : zones à salaire moyen plus élevé => moins d'abstention
# - Certaines professions (Ouvrier, Employe) montrent une corrélation positive avec txabs
# - HLM élevé peut être associé à un taux d'abstention plus important

# ===============================
# FIN DU SCRIPT
# ===============================