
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