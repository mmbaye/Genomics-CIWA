# Ressources génomiques des mils : explorateur interactif

Application R Shiny associée à l'article :

> Kasule, F., Diack, O., Mbaye, M., Kakeeto, R., & Econopouly, B. F. (2024). Genomic resources, opportunities, and prospects for accelerated improvement of millets. *Theoretical and Applied Genetics, 137*, 273. https://doi.org/10.1007/s00122-024-04777-9

## Contenu

- **Assemblages** : inventaire des 198 assemblages de novo publics des mils recensés dans l'article (Tableaux 4, 5 et 6), filtrable par culture, continent d'origine et type de lectures ; graphique par culture et continent, carte des origines, tableau détaillé.
- **Production** : surfaces, production et rendement du sorgho et du mil de 1961 à 2022 (FAOSTAT), par région et par pays ; séries temporelles, carte et classement pour une année donnée.
- **À propos** : référence, sources et contact.

## Apercu App 

![](https://github.com/mmbaye/Genomics-CIWA/blob/main/figures/Apercu_onglet_Assemblages.png)

## Lancer l'application

```r
install.packages(c("shiny", "bslib", "dplyr", "plotly", "DT"))
shiny::runApp()   # depuis le dossier qui contient app.R et data/
```

Testée avec R 4.5.3, shiny 1.14.0, plotly 4.12.1 et DT 0.34.0.

## Déployer sur shinyapps.io

```r
install.packages("rsconnect")
rsconnect::setAccountInfo(name = "<compte>", token = "<token>", secret = "<secret>")
rsconnect::deployApp(appName = "ressources-genomiques-mils")
```

## Données (`data/`)

| Fichier | Contenu | Source |
|---|---|---|
| `assemblages.csv` | Un assemblage par ligne : culture, espèce, identifiant, pays et continent d'origine, technologie, référence | `datasets/millet_assemblies_20240927.csv` du dépôt, complété à partir du Tableau 6 de l'article publié |
| `fao_pays.csv` | Surface, production et rendement par pays, culture et année | `datasets/04.FAO_Country_MilletsSep_AAWY_2023.csv` |
| `fao_regions.csv` | Idem par région FAO | `datasets/03.FAO_Region_MilletsSep_AAWY_2023.csv` |

Ajustements faits par rapport aux fichiers du dépôt :

- millet des oiseaux : 80 assemblages (les 5 génomes initiaux et les 75 du pangénome Setaria) au lieu de 4 ;
- colonne `dans_article` : vaut « non » pour *Sorghum propinquum* S3691-1 et pour la version phasée de Jinshu7, présents dans le dépôt mais non comptés dans l'article ;
- lignes sans assemblage (millet kodo, millet barnyard japonais) retirées ; ces deux cultures restent affichées avec un compte nul ;
- millet barnyard indien rattaché à *Echinochloa frumentacea*, comme dans l'article ;
- pays FAO : ajout du code ISO3, correction de trois noms mal encodés (Côte d'Ivoire, Türkiye, Réunion), retrait des agrégats et des anciens États sans équivalent actuel (URSS, Yougoslavie, Tchécoslovaquie, Belgique-Luxembourg, Serbie-et-Monténégro) ; « Sudan (former) » est conservé avec le code SDN.

## maps 

![](https://github.com/mmbaye/Genomics-CIWA/blob/main/maps/maps.png)

![](https://github.com/mmbaye/Genomics-CIWA/blob/main/figures/animimation.gif)