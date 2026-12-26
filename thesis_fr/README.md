# Scripts d'origine de la thèse

Ce dossier garde les scripts R qui ont produit les tableaux et les figures de ma thèse de médecine générale (Annexe 10 du manuscrit). Pour l'article, partir de la [page d'accueil](../README.md).

**Titre de la thèse** : Apport de l'outil numérique Predict-R dans l'identification des patients à risque de maladie rénale chronique en médecine générale. Université de Toulouse, Faculté de santé, 2026.

- Auteur : Alexis TEXIER
- Directrice de thèse : Dr Virginie SICRE-GATIMEL
- Promoteur : Département universitaire de médecine générale de Toulouse
- Cadre réglementaire : recherche impliquant la personne humaine de catégorie 3, méthodologie de référence MR-003, avis favorable du CPP Est III (avril 2026)

## Correspondance entre le manuscrit et les scripts

| Manuscrit | Script |
|---|---|
| Résultats 1 à 7 et 11, Tableaux 1 à 4 et 10, Figures 3, 4 et 6 | `analyse_principale.R` |
| Résultats 8.1 et 8.2, Tableaux 5 et 6 (sous-groupes) | `tableaux_5_6_sous_groupes.R` |
| Résultats 8.3 et 8.4 (analyses a posteriori, affichées dans la console) | `resultats_8_3_8_4_a_posteriori.R` |
| Résultats 9, Tableau 7 et Figure 5 (examens rénaux) | `tableau_7_figure_5_examens_renaux.R` |
| Résultats 10, Tableaux 8 et 9 (performances diagnostiques) | `tableaux_8_9_performances.R` |
| Résultats 12.1, Tableau 11 (satisfaction des patients) | `tableau_11_satisfaction_patients.R` |
| Résultats 12.2, Tableau 12 (satisfaction des médecins) | `tableau_12_satisfaction_medecins.R` |
| Annexe 3 (barème du questionnaire) | `annexe_cotation_predictr.R` |
| Annexe 5 (grille STROBE) | `annexe_grille_strobe.R` |
| Annexe 13 (dictionnaire des variables) | `codebook.md` |
| Annexe 16 (concordance item par item) | `annexe_concordance_item_par_item.R` |

Le diagramme de flux (Figure 2) a été dessiné à la main. Ses effectifs sont affichés par `analyse_principale.R` (section 1.6).

## Lancer les scripts

Ouvrir `predict-r-analyse.Rproj` à la racine du dépôt, puis lancer un script, par exemple `source("thesis_fr/analyse_principale.R")`. Les tableaux et les figures sont écrits dans `output/`.

Ces scripts ont besoin des données de l'étude, qui ne sont pas publiées ([explications](../data/README.md)), et des packages `tidyverse`, `readxl`, `here`, `gtsummary`, `flextable`, `officer`, `DescTools`, `irr`, `psych`, `epiR` et `broom` (version 1.0.8 ou plus récente). L'analyse de la thèse a été faite sous R 4.5.2 ; les versions exactes sont dans `sessionInfo.txt`.

## Deux définitions du dépistage complet

- `analyse_principale.R` compte le suivi néphrologique comme un dépistage complet.
- `tableau_7_figure_5_examens_renaux.R` ne retient que l'association DFG et test urinaire. C'est la définition du manuscrit pour le Tableau 7 et la Figure 5, et celle de l'article. Une valeur de DFG y compte même si la case « DFG disponible » n'avait pas été cochée (4 dossiers).

`analyse_principale.R` écrit aussi ses propres versions du dépistage, des performances et de la satisfaction. Leur nom finit par `_version_de_travail` ; ce ne sont pas celles du manuscrit.

## Corrections

Les corrections de saisie sont décrites dans les [définitions](../docs/definitions.md#corrections), en anglais. Les scripts les lisent dans `data/corrections.csv`, fichier non publié car chacune de ses lignes contient un numéro d'étude.

## Méthodes statistiques

Les variables qualitatives sont comparées par le test exact de Fisher, les variables quantitatives par le test de Kruskal-Wallis. Le critère de jugement principal est comparé à 10 % par un test binomial exact bilatéral. Les intervalles de confiance des proportions sont ceux de Wilson, ceux des performances diagnostiques sont ceux de Clopper-Pearson. La concordance est mesurée par le kappa de Cohen et le PABAK, la tendance par le test de Cochran-Armitage. Aucune correction n'a été faite pour les tests multiples : en dehors du critère principal, toutes les analyses sont exploratoires.
