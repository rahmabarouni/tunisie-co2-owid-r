# Projet R — Tunisie vs monde : CO2, énergie et développement

Projet universitaire d'analyse de données en R (DS1).

## Fichier principal

`Projet_R_BAROUNI_RAHMA.R` — script unique, découpé en 11 sections numérotées :

| Section | Contenu |
|---|---|
| 1 | Packages (installation automatique si absents) |
| 2 | Import des données OWID (lecture de la copie locale figée si présente, sinon téléchargement) |
| 3 | Exploration (`names()`, `glimpse()`, `summary()`, agrégats repérés) |
| 4 | Nettoyage (agrégats retirés, années ≥ 1960, comptage et traitement des NA) |
| 5 | Recodage (Tunisie / Maghreb / Méditerranée / Reste du monde) et filtrage |
| 6 | Variables dérivées (PIB/hab, classe CO2, décennie, variation annuelle, ratio…) |
| 7 | Fonctions personnalisées (`classify_emissions`, `growth_rate`, `compare_country`) |
| 8 | Boucle `for` sur les pays + `split()` / `lapply()` sur les décennies |
| 9 | Statistiques descriptives et corrélation PIB–CO2 |
| 10 | 7 graphiques ggplot2 + 1 planche de synthèse (patchwork) |
| 11 | Export CSV + récapitulatif console |

## Exécution

Ouvrir le dossier comme projet dans RStudio, puis :

```r
source("Projet_R_BAROUNI_RAHMA.R")
```

ou en ligne de commande, depuis ce dossier :

```
Rscript Projet_R_BAROUNI_RAHMA.R
```

Le script lit en priorité la copie locale figée `donnees/owid-co2-data.csv` si
elle existe (afin de garantir la reproductibilité des chiffres). Si elle est
absente, il télécharge les données depuis GitHub (environ 18 Mo) et les
enregistre dans `donnees/`.

## Notebook R Markdown

`Projet_R_BAROUNI_RAHMA.Rmd` est la version notebook du projet : il reprend
**exactement le même code**, section par section (1 à 11), sans aucune
modification du script `.R`, et ajoute le texte de présentation, la méthodologie,
l'affichage des 8 figures et la conclusion.

Pour le produire (HTML autonome, images incluses) :

```r
rmarkdown::render("Projet_R_BAROUNI_RAHMA.Rmd")
```

Le knit régénère aussi `figures/` et `tables/`, puis écrit
`Projet_R_BAROUNI_RAHMA.html`.

## Sorties

- `figures/` : 8 fichiers PNG, 300 dpi, prêts à être insérés dans le rapport.
- `tables/` : 9 fichiers CSV (UTF-8 avec BOM, ouvrables directement dans Excel).
- `donnees/` : copie locale du fichier source OWID.
- `Projet_R_BAROUNI_RAHMA.html` : notebook knit (code, méthodologie, figures).

## Source des données

Our World in Data — *CO2 and Greenhouse Gas Emissions*
<https://raw.githubusercontent.com/owid/co2-data/master/owid-co2-data.csv>

## Méthodologie

- **Date des données** : les données OWID analysées ont été téléchargées et figées localement le **10/12/2026** (`donnees/owid-co2-data.csv`).
- **Fenêtre temporelle (1960–2022)** : l'année **2022** est retenue comme borne finale car c'est la dernière année où le PIB est renseigné (164 pays disponibles pour l'analyse PIB–CO2 en 2022).
- **Périmètre des groupes** :
  - **Tunisie** : groupe à un seul pays (sujet de l'étude).
  - **Maghreb** : Algérie, Maroc, Libye et Mauritanie pour les statistiques par groupe (section 9 et graphique 5).
  - **Méditerranée** : 16 pays riverains (Égypte, Espagne, France, Italie, Grèce, Turquie, Liban, Palestine, Syrie, Albanie, Monténégro, Croatie, Bosnie-Herzégovine, Slovénie, Malte, Chypre).
  - **Pourtour méditerranéen (graphiques 4 et 6)** : 20 pays ayant une façade méditerranéenne (Tunisie + Maghreb sans la Mauritanie + Méditerranée).
  - **Reste du monde** : les autres pays disposant d'un code ISO valide (les agrégats tels que *World*, *Africa*, *Europe* sont retirés des analyses pays ; `World` est conservé dans `monde_ref` en référence).
- **Traitement des valeurs manquantes (aucune valeur inventée)** :
  1. Les `NA` de `co2`, `co2_per_capita`, `population` et `gdp` sont conservés et ignorés dans les calculs (`na.rm = TRUE`), jamais remplacés.
  2. Les `NA` des colonnes de sources (`coal_co2`, `oil_co2`, `gas_co2`, `cement_co2`, `flaring_co2`) sont traités comme `0` **uniquement** pour la décomposition par source. **Justification chiffrée** : en incluant le torchage et les autres industries, la somme des sources reconstitue le total `co2` avec un écart médian de `0 Mt` et un écart inférieur à `0,5 Mt` pour **100 %** des lignes.
- **Détails du mix énergétique tunisien (graphique 3)** :
  - **Charbon** : dernières valeurs résiduelles positives en **2010** (`0,06 Mt`) et **2011** (`0,04 Mt`), nul ensuite.
  - **Catégorie « Autres »** : regroupe les postes résiduels d'OWID (torchage et autres industries), calculée par différence entre `co2` total et la somme charbon + pétrole + gaz + ciment.

## Conclusion

- En 2022, la Tunisie émet **2,53 t CO2/habitant** (`30,68 Mt` au total), soit **54 %** de la moyenne mondiale (`4,67 t/hab`), après un pic de **2,72 t/hab** atteint en **2015**.
- Le mix énergétique tunisien s'est fortement orienté vers le **gaz naturel** (`41,4 %` des émissions sur 2020–2022 contre `0,7 %` dans les années 1960) au détriment du pétrole (`43,8 %` sur 2020–2022 contre `83,2 %` dans les années 1960), les énergies fossiles représentant encore **85,42 %** des émissions en 2022.
- La corrélation entre PIB par habitant (exprimé en **dollars internationaux de 2011, PPA**) et CO2 par habitant en 2022 est forte (**r = 0,91** en échelle log10, sur 164 pays), mais elle décrit une **association transversale entre pays en 2022 et ne prouve pas une relation de causalité**.
