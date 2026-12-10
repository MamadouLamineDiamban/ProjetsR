# ProjetsR

Dépôt regroupant mes projets en R, de 2018 à 2019, de l'initiation au tidyverse jusqu'à une application Shiny déployée. Les dates indiquées ci-dessous sont celles des documents d'origine, conservées telles quelles.

## Projets

| Dossier | Contenu | Date |
|---|---|---|
| `IntroductionR/` | Premiers pas avec R : aide, répertoires, bases du langage, et un exercice sur une enquête INSEE de 2003. Le chapitre introductif reprend une base de cours de Julien Barnier. | mai-juin 2018 |
| `DataFrame/` | Manipulation des data frames : création, sélection, filtrage. | juin 2018 |
| `Tidyverse/` | Découverte de dplyr sur les données des joueurs de la Coupe du monde 2018. | juin 2018 |
| `WorldCup/` | Mini-analyse des joueurs de la Coupe du monde 2018 avec tidyverse et plotly. | juin 2018 |
| `Formule1/` | Analyse de données de Formule 1 avec tidyverse, lubridate et ggmap. | octobre 2018 |
| `IndicateurResultatLycee/` | Analyse des indicateurs de résultat des lycées (valeur ajoutée). | juillet 2018 |
| `WebScraping/` | Extraction de données de films depuis un site de critiques, avec rvest. | janvier 2019 |
| `WebScraping2/` | Collecte de températures et de données météo quotidiennes, avec rvest, furrr et DT. | non datée |
| `BlackFriday/` | Analyse exploratoire d'un jeu de données de ventes du Black Friday. | janvier 2019 |
| `AppDIAMBAN/` | Application Shiny sur les données de Formule 1, déployée sur shinyapps.io. | janvier 2019 |
| `Airbnb/` | Analyse de données Airbnb avec tidyverse, leaflet et plotly. | non datée |

## Organisation

- Chaque dossier contient le fichier R Markdown source (`.Rmd`) et, selon les cas, son rendu en HTML ou en PDF.
- Les données brutes sont dans les dossiers concernés ; certains chemins sont relatifs à l'ordinateur d'origine et peuvent nécessiter un ajustement.
- `ProjetsR.Rproj` ouvre le dépôt comme projet RStudio.

## Dépendances

Les packages utilisés sont principalement : tidyverse, rvest, plotly, kableExtra, lubridate, funModeling, ggthemes, shiny et shinythemes. Les versions de R et des packages sont celles de l'époque.
