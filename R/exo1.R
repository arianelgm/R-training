

#Import des packages
library(tidyverse)
library(arrow)
library(janitor)

#Import de mes données

options(timeout = 600)   # laisse jusqu'à 10 minutes au téléchargement

url_parquet <- "https://www.insee.fr/fr/statistiques/fichier/8205270/RP2021_mobzelt.parquet"
fichier     <- "data/raw/RP2021_mobzelt.parquet"

if (!file.exists(fichier)) {
  download.file(url_parquet, destfile = fichier, mode = "wb")
}

file.size(fichier) / 1e6   # doit afficher environ 91 (Mo)

activite <- read_parquet("data/raw/RP2021_mobzelt.parquet")

# Inspection et nettoyage

dim(activite)
glimpse(activite)
activite <- clean_names(activite)
names(activite)

#Controle des pondérations et valeurs manquantes


sum(activite$ipondi) #somme des pondérations
nrow(activite)
colSums(is.na(activite))

#Décodage des variables

meta <- read_csv2("data/raw/varmod_mobzelt_2021.csv") |>
  clean_names()
glimpse(meta)
print(distinct(meta, cod_var, lib_var), n = Inf)

#Création de la table de passage du sexe

lib_sexe <- meta |>
  filter(cod_var == "SEXE") |>
  select(sexe = cod_mod, lib_sexe = lib_mod)

#Intégration de la variable sexe dans le tableau d'activité

activite <- activite |> left_join(lib_sexe, by = "sexe")
count(activite, sexe, lib_sexe)

activite |> anti_join(lib_sexe, by = "sexe") |> count(sexe)

#Création de la table de passage socio-professionnelle
lib_csp <- meta |>
  filter(cod_var == "PROF1") |>
  select(prof1 = cod_mod, lib_csp = lib_mod)

#Intégration de la catégorie socio-professionnelle

activite <- activite |>  left_join(lib_csp, by = "prof1")
count(activite, prof1, lib_csp)

activite |> anti_join(lib_csp, by = "prof1") |> count(prof1)

# Construction d'un indicateur d'âge

# Contrôle du codage de l'âge
count(activite, aged) |> head(30) |> print(n = 40)

part_55 <- activite |>
  mutate(senior = as.numeric(aged) >= 55) |>
  group_by(zelt) |>
  summarise(
    emploi = sum(ipondi),
    emploi_55 = sum(ipondi * senior),
    part_senior = emploi_55 / emploi
  ) |>
  
  arrange(desc(part_senior))

sum(part_55$emploi)

# Construction du graphique de l'âge

#ajout des libellés de zone d'emploi 


lib_sexe <- meta |>
  filter(cod_var == "SEXE") |>
  select(sexe = cod_mod, lib_sexe = lib_mod)


top20 <- part_55 |>
  slice_max(part_senior, n = 20)
top20

graph <- ggplot(top20, aes(x = part_senior, y = fct_reorder(as.character(zelt), part_senior))) +
  geom_col(fill = "#1f3b5c") +
  scale_x_continuous(labels = scales::percent) +
  labs(
    title   = "Les 20 zones d'emploi où la part des 55 ans et plus est la plus forte",
    x       = "Part des 55 ans et plus dans l'emploi",
    y       = NULL,
    caption = "Source : Insee, recensement 2021 (lieu de travail)"
  ) +
  theme_minimal()

graph
