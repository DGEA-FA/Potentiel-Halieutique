# AquaQuota : potentiel halieutique des lacs

AquaQuota est une application R Shiny qui aide les biologistes à fixer le quota
de récolte d'un lac en pêche récréative. Elle estime le rendement de pêche du
lac selon plusieurs modèles publiés, en tire un quota recommandé et le compare
aux statistiques de récolte observées.

Elle couvre trois espèces : le touladi, le doré jaune et l'omble de fontaine.
Chaque espèce a ses propres modèles et ses propres intrants.

Version 1.0, publiée le 2026-12-17.

## Espèces et modèles

Pour chaque espèce, l'application calcule tous les modèles possibles avec les
données du lac. Le premier modèle de la cascade qui dispose de ses intrants
devient le modèle de référence : c'est lui qui fixe le quota recommandé. Les
autres restent affichés pour comparaison.

| Espèce | Cascade de référence | Affichés pour comparaison seulement |
|---|---|---|
| Touladi | Lester et coll. 2021, Shuter et coll. 1998, Valin 1995, IME (Ryder 1965 et OMNR 1982) | grilles régionales |
| Doré jaune | Lester et coll. 2002, Valin 1995, IME (Ryder 1965 et OMNR 1982) | grilles régionales |
| Omble de fontaine | Valin 1995, Archambault 1988/2009, Vézina 1978 | Valin-Gélinas, Vaillancourt et Boivin 2000, grilles régionales |

Le quota recommandé est égal à 80 % du rendement du modèle de référence quand
ce modèle estime un rendement maximal soutenu théorique (Lester 2021, Lester
2002, Shuter 1998), selon le principe du « pretty good yield » (Hilborn 2010).
Pour les autres modèles, qui donnent un rendement de pêche empirique ou tabulé,
le taux est de 100 %. Le biologiste peut ensuite saisir un quota révisé et sa
justification.

Les grilles régionales sont des tables de rendement, pas des modèles calculés :
Nord-du-Québec, Mauricie et Laurentides pour le touladi ; Laurentides et
Mauricie pour le doré ; Nord-du-Québec (réserve AMW) et Laurentides (DGFa15)
pour l'omble.

Valin-Gélinas est une méthode régionale non publiée. Elle reprend Valin 1995,
mais réduit le rendement selon l'épaisseur d'eau trop chaude (18 °C et plus) ou
trop pauvre en oxygène (moins de 5 ppm). Vaillancourt et Boivin 2000 donne un
quota de départ et non un rendement. Ni l'une ni l'autre ne peut devenir le
modèle de référence.

## Données d'entrée

L'utilisateur importe deux classeurs tirés d'IFA (.xlsx, .xlsm ou .xls).

1. **Classeur « RShiny - Potentiel halieutique ».** L'application lit les onglets
   Lacs (numéro, nom, coordonnées, superficie, profondeurs), Profil (profils de
   température et d'oxygène), Parametre (conductivité, Secchi, pH) et Specimens
   (longueurs, pour la longueur asymptotique du touladi).
2. **Classeur « PS_QuotaShiny ».** Il contient les statistiques de pêche par lac,
   espèce et année : captures, masse, effort. Il alimente l'onglet Données
   d'exploitation et le rendement observé.

Les valeurs codées d'IFA (superficie ou profondeur faite seulement de 9, comme
99,9 ou 999999, ou nulle) sont traitées comme manquantes, et l'application le
signale. Elle ne remplace jamais une donnée manquante par une valeur par défaut
sans le dire.

Le dossier `donnees/climat` contient les grilles annuelles Info-Climat de 2010 à
2024 : température moyenne de l'air (`TMOY_AAAA.tif`) et degrés-jours au-dessus
de 5 °C (`DJC5_AAAA.tif`). L'application lit la valeur au plus proche voisin,
sur une grille d'environ 10 km, en moyenne sur 1, 5 ou 10 ans (10 ans par
défaut). Ces valeurs peuvent aussi être saisies à la main.

## Utilisation

- **Rendement et quota :** choix du lac et de l'espèce, intrants et leur source,
  quota recommandé, quota révisé, tableau des modèles.
- **Données d'exploitation :** séries de rendement, d'effort, de succès et de
  masse moyenne, moyennes sur 5, 10 ou 20 ans et tendances.
- **Information :** méthodes, règles de calcul et références.

Les quotas enregistrés s'exportent dans un classeur Excel à trois onglets :
Résumé (pour les partenaires), Détails et Notes. Un export peut être réimporté
pour reprendre le travail plus tard.

## Exécution locale

```r
install.packages(c("shiny", "bslib", "ggplot2", "dplyr", "readxl", "writexl",
                   "DT", "plotly", "scales", "terra"))
shiny::runApp()
```

Le paquet `terra` sert seulement à lire les grilles climatiques. Sans lui, la
température de l'air et les degrés-jours se saisissent à la main.

## Déploiement sur Posit Connect Cloud

L'application est publiée à partir de ce dépôt. Chaque poussée sur la branche
suivie déclenche un nouveau déploiement.

1. Ouvrir le dossier du dépôt dans R et lancer `rsconnect::writeManifest()`.
   Refaire cette étape chaque fois qu'un paquet est ajouté ou mis à jour.
2. Mettre `manifest.json` dans le même commit que le code.
3. Pousser sur la branche suivie.

Le serveur n'a pas de stockage permanent : seuls les fichiers du dépôt sont
disponibles. C'est pourquoi les grilles climatiques sont versionnées.

## Structure du dépôt

```
app.R               application (interface, serveur, fonctions des modèles)
config_especes.R    registre des espèces : modèles, intrants, cascades
donnees/climat/     grilles Info-Climat TMOY et DJC5 (.tif)
manifest.json       paquets requis, pour Posit Connect Cloud
LICENCE/            licence LiLiQ-R+ 1.1
```

Pour ajouter ou retirer un modèle, modifier `config_especes.R`. Les fonctions de
calcul sont dans `app.R`.

## Limites connues

- Les quotas sont théoriques. Ils ne remplacent pas le jugement du biologiste
  ni le suivi de la population.
- Plusieurs modèles sont appliqués hors des conditions où ils ont été établis.
  L'application l'indique par une mise en garde, par exemple pour Lester 2021
  sous 50 ha ou hors de -5,2 à 9,4 °C, et pour Vézina au-delà de 17,4 m de
  profondeur moyenne.
- Pour l'oxygène (Valin 1995 et Valin-Gélinas), chaque lecture du profil compte
  pour l'eau située entre la lecture précédente et elle. L'eau sous la dernière
  lecture n'est pas évaluée, et l'application le signale. Le résultat dépend de
  la date du profil.
- Les tendances sont calculées sur les 10 dernières années, avec au moins 6
  années de données : pente de Sen et test de Mann-Kendall (p < 0,05). Les six
  indicateurs sont testés sans correction pour tests multiples, et
  l'autocorrélation entre années n'est pas prise en compte.
- Les grilles climatiques s'arrêtent vers 62,1° N. Plus au nord, la température
  de l'air doit être saisie à la main.

## Contact et licence

Questions et commentaires : FA.eauxinterieures@environnement.gouv.qc.ca

Ce code est distribué sous la Licence Libre du Québec, réciprocité forte
(LiLiQ-R+ 1.1). Voir le dossier `LICENCE`.
