# =============================================================================
# app_quotas.R
# Calculateur de quotas de pêche — Touladi / Doré jaune / Omble de fontaine
#
# Révision 2026-09-28 (Touladi, modèle de Lester 2021) :
#   - Linf estimé selon Lester et coll. (2021) : moyenne des 10 % plus grands
#     poissons >= 300 mm, en LONGUEUR À LA FOURCHE (LF), unité dans laquelle
#     toutes les constantes du modèle sont calibrées (éq. 1 et 2). Remplace
#     l'estimateur de Janošík, calculé sur la longueur totale.
#   - L'INTERFACE reste en LONGUEUR TOTALE (LT) : valeur saisie, valeur
#     affichée. La conversion LT -> LF se fait dans resolve_linf(), au moment
#     de passer le Linf au modèle.
#   - pVeb calculé par l'identité géométrique (éq. 36) au lieu de l'éq. 6b,
#     comme dans la chaîne de diagnostic SANA (05b).
#   - Linf observé sur moins de 20 poissons >= 300 mm : signalé fragile.
#
# Révision 2026-09-30 (thermocline — Touladi et Doré) :
#   - Dth observé = BAS DU MÉTALIMNION (z_hypo), inchangé. La profondeur du
#     gradient maximal (définition de Shuter et coll. 1983) a été testée puis
#     écartée : sur 646 profils stratifiés de 358 lacs (régions 04 et 08), elle
#     est 25 à 35 % moins profonde que la formule de Shuter (éq. 33 de Lester),
#     même en fin d'été, alors que le bas du métalimnion de juillet-août est
#     au niveau de Shuter (rapport 0,96 à 1,15). Le modèle de Lester ayant été
#     calibré sur l'échelle de Shuter, c'est le bas du métalimnion qui la
#     respecte. Le gradient maximal reste calculé et affiché à titre
#     d'information.
#   - Nouvelle source « Médiane août-sept. » : médiane du bas du métalimnion
#     des profils valides d'août-septembre du lac (au moins 2), proposée en
#     lien sous le champ. Voir MOIS_MEDIANE_DTH.
#   - Nouvelle source « Formule Lester (éq. 33) » pour la thermocline, en plus
#     du profil et de la saisie manuelle (même mécanisme que le Linf). Défaut :
#     profil. Dans ce mode, les modèles reçoivent Dth_obs = NA et appliquent
#     leur formule interne (Shuter et coll. 1983), comme le script 05b.
#
# Révision 2026-09-30 (b) — interface des champs sourcés :
#   - Sous Long. asymp. et Prof. thermocline : pastilles cliquables
#     (Spécimens / Lester ; Profil / Médiane / Lester) au lieu d'une ligne de
#     texte. La source active est colorée ; une option indisponible est grisée,
#     avec la raison en infobulle ; les alertes passent dans une icône ⚠.
#   - Le champ affiche TOUJOURS la valeur réellement utilisée par le modèle.
#     Une valeur calculée par une formule (Lester, repli) apparaît en gris
#     italique ; elle redevient normale si elle est mesurée ou saisie.
#   - Dépendance à la T° de l'air rendue visible : la pastille Lester indique
#     « T° air requise ↓ » et fait défiler jusqu'au champ.
#
# Révision 2026-09-29 (relecture avant tests régionaux — corrections mineures,
# AUCUN calcul modifié) :
#   - Page Information allégée ; références complètes avec liens (REFERENCES,
#     plus bas) et lien vers le guide d'utilisation (LIEN_GUIDE_UTILISATEUR).
#   - Titre du graphique « Rendement observé vs maximum théorique » : le modèle
#     de référence de l'espèce active, et non « Lester 2021 » pour toutes.
#   - Tableau des données annuelles : virgule décimale (convention québécoise).
#   - Libellés : bouton « Mémoriser les valeurs de ce lac », message de
#     profondeur moyenne manquante, infobulles (fautes et doubles espaces).
#   - Commentaires périmés corrigés (touladi coché pour l'Omble, figure).
#
# Révision 2026-09-29 (b) — corrections approuvées après relecture :
#   B1  Masses manquantes : NA au lieu de 0 kg ; masse moyenne sur les seuls
#       poissons pesés dont la masse est connue (exploit_raw()).
#   B2  T° de l'air pour Lester 2002 (Doré) requise seulement sans thermocline
#       observée (intrant T_air_repli) ; sans les deux, modèle indisponible.
#   B3  Inventaire par défaut : profil valide le plus récent de juin à septembre
#       (MOIS_ESTIVAUX) ; profils hors saison signalés dans la liste et sous
#       la thermocline et l'O2.
#   B4  Valin (Doré) : repli de 0,60 kg/ha rétabli, seulement si conductivité ET
#       profondeur moyenne manquent (lacs >= 20 ha).
#   B5  Omble : calcul bloqué sans espèce cochée (message sous la liste).
#   B6  Export : modèle de référence, rendement max., quota recommandé, taux.
#   B7  Graphique rendement observé : pas de maximum si les lacs diffèrent.
#   B8  Vézina et Valin-Vaillancourt : prof. max non exigée (intrant Dmn_seule).
#   B9  Graphique de masse : moyenne sur la fenêtre choisie (5/10/20 ans, tout).
#   B10 Champ « Périmètre » retiré (n'entrait dans aucun calcul).
#   B11 Masse estimée sur moins de 5 poissons pesés : orange italique (tableau).
#   B12 Réduction « chalets » plafonnée à 100 %.
#   B13 Avertissements : O2 > 20 mg/L, conductivité hors 5-500 µS/cm, pesés >
#       capturés, Lester 2021 hors de la plage publiée (0,07-2,22 kg/ha).
#   B14 Taux révisé ramené dans 1-200 % : valeur réaffichée dans le champ.
#   B15 Code espèce du fichier d'exploitation nettoyé (espaces, majuscules).
#   B16 Code mort retiré (ZONES, zone_taux, warnings_actifs_rv, overlay_models).
#   Interface : tableau « En attente des données du lac » à l'ouverture, second
#   bouton Calculer sous le panneau gauche, couleurs de l'espèce dans les
#   graphiques (succès en sarcelle pour l'Omble), boutons « Masquer » uniformisés, libellés (Lac, Quota actuel et
#   données d'exploitation, Achigan), années de la fenêtre affichées, axe des
#   années automatique, avertissement avant de quitter avec des quotas non
#   exportés, notes « Indisponible — motif » pour les modèles sans valeur.
#
# Révision 2026-12-14 (étape 1 de la mise à jour avant déploiement) :
#   - Règle des taux : le quota recommandé applique 80 % aux seuls modèles qui
#     estiment un rendement maximal soutenu théorique (Lester 2021, Lester
#     2002, Shuter 1998) et 100 % aux rendements empiriques ou tabulés (IME,
#     Valin, Vézina, Archambault, grilles régionales) et au quota de départ
#     (Vaillancourt et Boivin 2000). Champ type_valeur du registre,
#     taux_reco(). Le « pretty good yield » (Hilborn 2010) est défini par
#     rapport au RMS : il ne s'applique qu'à un RMS. Libellé « Max.
#     théorique » remplacé par « Rendement de base ».
#   - Décisions du 2026-10-16 : fenêtre climatique de 10 ans par défaut ;
#     message quand le brochet annule le rendement de l'omble (Valin) ;
#     palier ménés/catostomes à 50 % (Valin strict) ; modèles de Valin
#     renommés « Valin 1995 » (date du document source).
#   - M1 : épaisseur d'eau sous 5 ppm mesurée en mètres par interpolation
#     (epaisseur_inadequate()), au lieu du nombre de points d'une grille de
#     1 m, qui comptait un point de trop (surestimation de la réduction O2).
#   - V1 : avertissement au-delà de 17,4 m de profondeur moyenne, limite de
#     l'échantillon de Vézina (1978), pour Vézina, Valin et le code 10/22 de
#     Vaillancourt et Boivin.
#
# Révision 2026-12-14 (b) — étape 2 : modèle Valin-Gélinas (omble), en
#   comparaison seulement. Cascade de Valin 1995, sauf l'étape de l'oxygène :
#   épaisseur d'eau qui ne remplit pas les deux critères à la fois (T < 18 °C
#   ET O2 >= 5 ppm), dans les 10 premiers mètres (règle de profondeur de
#   Valin). detect_habitat_gelinas(), calc_valin_gelinas_omble(),
#   habitat_resolved(), champ « T°/O2 : m inadéquats ». Indicateur
#   comparaison_seulement dans le registre (jamais modèle de référence).
#
# Révision 2026-12-15 — étape 3 : interface, textes et constats de la campagne
#   de tests (60 lacs, R08 et R04).
#   - Valeurs aberrantes de l'onglet Lacs (detecter_valeurs_aberrantes()) :
#     superficie et profondeurs faites seulement de 9 (99, 99,9, 999, 999999)
#     ou nulles ou négatives sont traitées comme manquantes, avec un message
#     qui renvoie vers IFA. Prof. moyenne >= prof. max : même renvoi.
#   - Lester 2021 (touladi) : mise en garde sous 50 ha et hors de -5,2 à
#     +9,4 °C, plages des lacs utilisés par Lester et coll. (2021).
#   - Notes des modèles : information (note) et mise en garde (avertissement)
#     séparées ; seul l'avertissement porte le symbole d'alerte (T1, T3).
#   - Archambault sous 1 ha : note explicite (la table commence à 1 ha).
#   - U1 : le nom du lac vient du fichier (nom_lac_effectif()), plus du champ
#     masqué. Bandeau « Traitement en cours » et boutons Calculer grisés
#     pendant que le serveur travaille.
#   - Tableau des modèles en deux groupes (référence et replis, comparaison),
#     ligne du modèle de référence surlignée, fourchette des quotas (C2).
#   - Légende de la figure limitée aux repères présents (U4).
#   - Classeurs modèles produits par l'application (C1), fichiers .xls acceptés.
#   - Libellés, onglets « Rendement et quota » et « Données d'exploitation »,
#     page Information en six parties, accessibilité (A1 à A3), nom AquaQuota.
#
# Révision 2026-12-15 (b) — étape 4 : quota révisé et export.
#   - Le quota révisé se saisit en kg/an (input$quota_rev_kg, q_rev_rv()). Il
#     part du quota recommandé, ou du quota enregistré pour ce lac. Le taux
#     (% du rendement de base) est calculé et affiché en lecture seule, sans
#     plafond ; mise en garde au-delà de 100 %. Remplace le champ en %.
#   - Justification facultative (repliée), reprise dans l'export.
#   - Export : une ligne par lac et par espèce (réenregistrer remplace), avec
#     les intrants, leurs sources, la date du profil, la fenêtre climatique et
#     la version ; onglet « Modèles » avec une ligne par quota et par modèle.
#   - Reprise des quotas d'une session à l'autre : import d'un export
#     AquaQuota (liste des quotas seulement, pas les champs du panneau).
#   - Figure « Positionnement des quotas » : étiquettes voisines placées côte
#     à côte (couloirs_etiquettes() calcule aussi l'ancrage), fond blanc
#     devant les traits ; bande, axe et traits des modèles en #868E96
#     (contraste 3,3:1) : la bande pâle était invisible sur certains écrans.
#   - Quadrillage des trois graphiques de l'onglet Données d'exploitation en
#     COULEUR_GRILLE (#CED4DA) : le gris par défaut disparaissait sur certains
#     écrans et au projecteur.
#   - Extraction climatique : coordonnées du lac déclarées en NAD83
#     (EPSG:4269) plutôt qu'en WGS84. Le passage WGS84 -> NAD83 demandait à
#     PROJ de télécharger des grilles de correction (cdn.proj.org) ; sur un
#     réseau qui bloque ce site, la reprojection ne renvoyait aucun point et
#     l'extraction échouait (« Extraction impossible »). NAD83 -> Québec
#     Lambert (EPSG:32198) est une simple conversion, sans grille.
#
# Révision 2026-12-15 (c) — commentaires de la rencontre du 15 décembre :
#   - Point 4 (boucle infinie, onglet Données d'exploitation) : les deux
#     sélecteurs de fenêtre (tab2_fenetre et kpi_obs_n) étaient des inputs
#     Shiny synchronisés par updateRadioButtons(). Chaque mise à jour envoyée
#     au navigateur revenait au serveur comme un nouveau choix ; avec un délai
#     réseau ou deux clics rapprochés, les réponses se croisaient et la
#     fenêtre alternait sans fin (5 <-> 10). Les sélecteurs ne sont plus des
#     inputs liés (selecteur_fenetre()) : un clic envoie l'événement
#     input$fenetre_choisie, et le serveur coche les deux groupes par un
#     message (« fenetre_sync ») qui ne déclenche aucun événement en retour.
#   - Point 1 : « Justification du quota révisé (facultatif) ».
#   - Q3 (méthode d'épaisseur, Valin et Valin-Gélinas) : COMPTAGE PAR MÈTRE au
#     lieu de l'interpolation de M1. Chaque lecture vaut l'eau entre la
#     lecture précédente et elle ; la lecture de 0,5 m sert de surface et ne
#     compte pas ; fenêtre de 0 à 10 m (ou 0 à prof. max). Reproduit la
#     pratique des régions (lectures de 1 à 10 m) et le texte de Valin. Sur
#     R04 et R08, la réduction O2 de Valin augmente de 2,5 points en moyenne
#     par rapport à l'interpolation. Expliqué dans la page Information.
#   - Q13 : l'eau sous la dernière lecture n'est pas évaluée ; un message le
#     signale sous les champs O2 et T°/O2 (texte_non_evalue(),
#     alerte_non_evalue()).
#   - Point 2 : « soit X % du modèle <nom du modèle de référence> » sous le
#     quota révisé ; « Aucun modèle disponible pour ce lac » sans modèle. Un
#     quota non révisé affiche le taux recommandé exact (l'arrondi du quota
#     donnait 100,2 % sur de petits lacs).
#   - Point 3 et Q8 : tableau « Détail par modèle » en un seul groupe
#     (« Modèles et grilles disponibles ») ; « Méthode régionale » et
#     « Quota de départ » remplacent « Comparaison » (tableau, page
#     Information, colonne Rôle de l'export).
#   - Points 9 et 7 : boutons de l'encadré d'export regroupés à droite et
#     alignés ; pastille orange « n quotas non exportés » et bouton Exporter
#     entouré tant que des quotas ne sont pas exportés (cles_non_exportees_rv).
#     Le texte de la fenêtre du navigateur à la fermeture ne peut pas être
#     personnalisé.
#   - Point 10 : tendances des indicateurs toujours calculées sur les 10
#     dernières années (au moins 6 années de données), peu importe la fenêtre
#     des moyennes ; aucun symbole sans tendance détectée.
#   - Point 8 : export en trois onglets. Résumé (partenaires : région,
#     territoire, espèce, lac, superficie, quota proposé, quota en vigueur,
#     justification), Détails (toutes les colonnes, plus « Quotas des modèles
#     (kg/an) ») et Notes. L'onglet Modèles est retiré. La reprise lit
#     l'onglet Détails, ou l'onglet Quotas des exports antérieurs.
#   - Point 5 (piste secondaire) : liste des lacs en selectizeInput ; taper un
#     numéro remplace le lac déjà choisi, et fermer la liste sans choisir le
#     garde.
#   - Textes des classeurs IFA simplifiés : seulement le nom du fichier dans
#     IFA (« RShiny - Potentiel halieutique », « PS_QuotaShiny »).
#   - Retouches visuelles (Q1 à Q5) : en-tête (titre 26 px, sous-titre 14 px,
#     onglets d'espèces 14 px) ; boutons d'importation en contour sur toute la
#     largeur, barre « Fichier importé » cachée après l'importation ; tableau
#     des modèles (nombres à droite, en-têtes alignés, pastille « recommandé ») ;
#     textes d'aide à 12,5-13 px ; police de l'interface dans les graphiques.
#
# Révision 2026-12-16 — étape 5, graphiques de l'onglet Données d'exploitation
#   (aucun calcul modifié) :
#   - Séparateur décimal : virgule et espace des milliers dans les trois
#     graphiques (layout(separators = ", ") pour les axes et les infobulles
#     plotly ; fmt_nb() et fmt_int() pour les textes construits dans R :
#     infobulles du rendement et de la masse, légendes du modèle de référence
#     et de la masse moyenne). Avant : « 0.5 kg/ha » sur les axes.
#   - Titres d'axes à l'horizontale, au-dessus des axes (annotations
#     titre_axe()), au lieu des titres pivotés de 90°. Le texte pivoté
#     paraissait pixelisé sur un écran à l'échelle 100 % (le lissage de
#     Windows ne s'applique bien qu'au texte horizontal). Titres et chiffres
#     des axes à 13 px dans les trois graphiques (avant : 17,3 et 13,8 px dans
#     les graphiques ggplot, tailles différentes dans le graphique 2).
#
# Révision 2026-12-17 — Q10, réduction de 100 % à l'étape oxygène (omble) :
#   - calc_valin_vaillancourt_omble() renvoie pct_o2 et une mise en garde
#     « Rendement nul » quand l'étape oxygène (ou habitat T°/O2 pour
#     Valin-Gélinas) retranche 100 %. Le 0 est conservé (règle de Valin).
#   - Carte du quota recommandé : ligne d'avertissement quand Valin 1995 est la
#     référence et que cette réduction vaut 100 %, sur le modèle de D3
#     (brochet). Cas trouvés par la campagne du 2026-12-16 : lacs à la Truite
#     (21432) et Capri (90026), R04. Aucun calcul modifié.
#   - Version 1.0 datée du 2026-12-17, jour de la publication sur Posit Connect
#     Cloud (DATE_VERSION_APP).
#   - Tableau des modèles vide (avant le calcul) : escape = FALSE, comme le
#     tableau complet ; la balise de la pastille « recommandé » s'affichait.
#   - Référence et page Information : « Valin-Gélinas » sans nom d'autrice ni
#     mention « communication 2026 ».
# =============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(readxl)
library(DT)
library(plotly)
# writexl : export Excel des quotas enregistrés (2026-09) — à ajouter au
# déploiement (manifest / renv) ; appelé avec writexl:: dans le serveur.

# Taille maximale d'upload (défaut Shiny : 5 Mo — trop petit pour le fichier
# Potentiel halieutique à 4 onglets, surtout pour les grandes régions).
# (Les rasters climatiques ne sont plus téléversés depuis 2026-09 : ils sont
# lus dans le répertoire du dépôt, voir CLIMAT_REPERTOIRE.)
options(shiny.maxRequestSize = 50 * 1024^2)  # 50 Mo


# =============================================================================
# PALETTE PAR ESPÈCE
# =============================================================================
COULEURS <- list(
  touladi = list(
    primaire   = "#2C3E50",
    accent     = "#4A6FA5",
    tab_actif  = "#74B9E8",
    bar        = "#243342",   # bande espèces (sombre)
    tint        = "#EBF2FA",  # fond clair des cartes accentuées
    serie2      = "#E74C3C"   # 2e série des graphiques (succès) — rouge sur bleu
  ),
  dore = list(
    primaire   = "#B07D1A",
    accent     = "#E6A817",
    tab_actif  = "#F6C84B",
    bar        = "#5C4108",
    tint        = "#FBF3DF",
    serie2      = "#E74C3C"   # rouge : bon contraste avec l'or des barres
  ),
  omble = list(
    primaire   = "#8B2252",
    accent     = "#B83D74",
    tab_actif  = "#E07FAD",
    bar        = "#5A1636",
    tint        = "#F7E6EE",
    # Sarcelle foncé (2026-09-29) : le rouge se confondait avec le rose des
    # barres ; teinte opposée au rose, distincte aussi pour les daltoniens
    serie2      = "#1B7F79"
  )
)

ESPECE_ACTIVE <- "touladi"
COL <- COULEURS[[ESPECE_ACTIVE]]

# (Palette ZONES et fonction zone_taux() retirées le 2026-09-29 : plus
#  utilisées depuis l'abandon de la fourchette colorée.)

# Taux du quota recommandé — règle adoptée le 2026-12-14.
#   - 80 % (PCT_RECOMMANDE) si le modèle estime un rendement maximal soutenu
#     théorique (type_valeur = "rms") : le « pretty good yield » de Hilborn
#     (2010) est défini comme au moins 80 % du RMS. Pêcher à ce niveau garde
#     l'essentiel du rendement en réduisant nettement le risque de
#     surexploitation.
#   - 100 % (PCT_RENDEMENT) si le modèle donne un rendement de pêche empirique
#     ou tabulé (récolte observée ou recommandée, type_valeur = "rendement"),
#     ou un quota de départ (type_valeur = "quota_depart"). Ces valeurs ne sont
#     pas des RMS : leur appliquer 80 % retrancherait une marge qu'aucune
#     source ne prévoit (OMNR 1982 et Vézina 1978 incluent déjà une marge).
# Les grilles régionales sont des valeurs tabulées : 100 %.
PCT_RECOMMANDE <- 80L
PCT_RENDEMENT  <- 100L

#' Taux recommandé (%) d'un modèle du registre
#' @param modele entrée du registre (config()$modeles[[k]]) ; NULL = grille régionale
#' @return PCT_RECOMMANDE pour un RMS théorique, PCT_RENDEMENT sinon
taux_reco <- function(modele) {
  if (is.null(modele)) return(PCT_RENDEMENT)
  tv <- modele$type_valeur %||% "rms"   # modèle sans type déclaré : taux prudent
  if (identical(tv, "rms")) PCT_RECOMMANDE else PCT_RENDEMENT
}

#' Libellé court de la nature d'un modèle (page Information, infobulles)
nature_valeur <- function(modele) {
  switch(modele$type_valeur %||% "rms",
         rms          = "RMS théorique",
         rendement    = "rendement empirique",
         quota_depart = "quota de départ",
         "RMS théorique")
}


# =============================================================================
# FONCTIONS UTILITAIRES
# =============================================================================

#' Conversion longueur totale <-> longueur à la fourche (Touladi)
#' LF = -6,096 + 0,92176 × LT : régression du script 04 v3 sur 4 995 touladis
#' mesurés des deux façons dans 63 lacs SANA (R² = 0,995 ; écart-type résiduel
#' 9 mm ; LT de 118 à 983 mm). À mettre à jour si le 04 est réestimé.
CONV_LF_A <- -6.096
CONV_LF_B <- 0.92176
lt_vers_lf <- function(lt) CONV_LF_A + CONV_LF_B * lt
lf_vers_lt <- function(lf) (lf - CONV_LF_A) / CONV_LF_B

#' Résoudre Linf pour le modèle de Lester.
#' L'interface travaille en LONGUEUR TOTALE ; le modèle est calibré en
#' LONGUEUR À LA FOURCHE. La conversion se fait ici, et seulement ici.
#' @param Linf_lt  Linf (mm, longueur totale) saisi ou calculé — NA si absent
#' @param A        Superficie (ha)
#' @return list(value = Linf en LF pour le modèle,
#'              value_lt = Linf en LT pour l'affichage, source)
resolve_linf <- function(Linf_lt, A) {
  if (is.na(Linf_lt) || Linf_lt <= 0) {
    lf <- 957 * (1 - exp(-0.14 * (1 + log(A))))   # Lester éq. 1, en LF
    return(list(value = lf, value_lt = lf_vers_lt(lf), source = "théorique"))
  }
  list(value = lt_vers_lf(Linf_lt), value_lt = Linf_lt, source = "observé")
}

#' Conductivité (µS/cm) → TDS (mg/L)
conductivite_vers_tds <- function(cond_uS) cond_uS * 0.666


# =============================================================================
# DONNÉES CLIMATIQUES — extraction ponctuelle depuis des rasters GeoTIFF
#
# Source : grilles annuelles Info-Climat (MELCCFP) — DJC5 (degrés-jours au-dessus
# de 5 °C) et TMOY (température moyenne annuelle de l'air), un fichier par année.
# Convention de nommage attendue : VARIABLE_ANNEE.tif (ex. DJC5_2024.tif).
#
# Grille provinciale 164 x 199 cellules d'environ 10 km, Float32 compressé LZW,
# EPSG:32198 (NAD83 / Québec Lambert), emprise s'arrêtant vers 62,1° N —
# une centaine de Ko par fichier. Dix années des deux variables tiennent donc
# dans le dépôt Git sans difficulté : c'est la source par défaut, et
# l'importation manuelle sert de complément ponctuel.
#
# Méthode (script fourni par la DFA) : le point est construit en EPSG:4326,
# projeté dans le CRS du raster, puis la valeur est lue avec terra::extract()
# au plus proche voisin. Pas d'interpolation bilinéaire : la grille Info-Climat
# est déjà un produit interpolé, et le plus proche voisin préserve la
# correspondance exacte avec les valeurs de référence de la DFA. L'écart entre
# les deux méthodes reste de l'ordre de 1 à 3 % sur le rendement.
#
# Remplace la régression T_air = -11,55 + 0,00909 x G, retirée : la température
# est désormais lue directement plutôt que déduite des degrés-jours.
# =============================================================================

# Répertoire du dépôt contenant les rasters, lu au démarrage. Chemin RELATIF au
# répertoire de l'application : c'est ce qui permet au même code de fonctionner
# en local et sur Posit Connect Cloud, où le contenu du dépôt GitHub est copié
# tel quel (aucun système de fichiers partagé n'y est disponible).
CLIMAT_REPERTOIRE <- "donnees/climat"

CLIMAT_PATRON_FICHIER <- "^(DJC5|TMOY)_(\\d{4})\\.tif$"

CLIMAT_FENETRES <- c("Année la plus récente" = "1",
                     "Moyenne 5 dernières"   = "5",
                     "Moyenne 10 dernières"  = "10")

#' terra est-il disponible ? Vérifié à l'appel plutôt qu'au démarrage : l'outil
#' doit rester pleinement utilisable sans le paquet, la fonctionnalité climatique
#' étant la seule à en dépendre.
terra_disponible <- function() requireNamespace("terra", quietly = TRUE)

#' Catalogue à partir d'une liste de noms et de chemins.
#' Un fichier dont le nom ne suit pas la convention est ÉCARTÉ et signalé —
#' jamais rattaché à une année ou à une variable par défaut.
catalogue_depuis_noms <- function(noms, chemins, origine) {
  if (length(noms) == 0) return(list(catalogue = NULL, ignores = character(0)))

  m  <- regmatches(noms, regexec(CLIMAT_PATRON_FICHIER, noms, ignore.case = TRUE))
  ok <- vapply(m, function(x) length(x) == 3L, logical(1))
  if (!any(ok)) return(list(catalogue = NULL, ignores = noms))

  cat_df <- data.frame(
    variable = toupper(vapply(m[ok], `[`, character(1), 2L)),
    annee    = as.integer(vapply(m[ok], `[`, character(1), 3L)),
    chemin   = chemins[ok],
    nom      = noms[ok],
    origine  = origine,
    stringsAsFactors = FALSE
  )
  list(catalogue = cat_df, ignores = noms[!ok])
}

#' Rasters présents dans le dépôt. Lu à chaque appel plutôt que mis en cache :
#' l'opération est un simple list.files() et le répertoire ne change pas en
#' cours de session, mais ça évite un état global à invalider.
catalogue_repertoire <- function(chemin = CLIMAT_REPERTOIRE) {
  if (!nzchar(chemin) || !dir.exists(chemin)) return(NULL)
  f <- list.files(chemin, pattern = "\\.tif$", ignore.case = TRUE, full.names = TRUE)
  if (length(f) == 0) return(NULL)
  catalogue_depuis_noms(basename(f), f, "dépôt")$catalogue
}

#' Catalogue complet : dépôt + fichiers téléversés (TMOY et DJC5 séparément).
#' En cas de doublon variable + année, le fichier TÉLÉVERSÉ l'emporte sur celui
#' du dépôt — l'import manuel sert précisément à corriger ou compléter le dépôt.
catalogue_rasters <- function(files_tmoy = NULL, files_djc5 = NULL) {
  depot <- catalogue_repertoire()

  lots <- list()
  ignores <- character(0)
  for (fd in list(files_tmoy, files_djc5)) {
    if (is.null(fd) || nrow(fd) == 0) next
    res <- catalogue_depuis_noms(fd$name, fd$datapath, "téléversé")
    if (!is.null(res$catalogue)) lots[[length(lots) + 1L]] <- res$catalogue
    ignores <- c(ignores, res$ignores)
  }
  televerses <- if (length(lots) > 0) do.call(rbind, lots) else NULL

  # rbind(téléversés, dépôt) puis suppression des doublons en gardant la
  # PREMIÈRE occurrence : les téléversés priment.
  cat_df <- rbind(televerses, depot)
  if (is.null(cat_df) || nrow(cat_df) == 0)
    return(list(catalogue = NULL, ignores = ignores))

  cat_df <- cat_df[!duplicated(cat_df[, c("variable", "annee")]), ]
  cat_df <- cat_df[order(cat_df$variable, -cat_df$annee), ]

  list(catalogue = cat_df, ignores = ignores)
}

#' Valeur d'un raster à un point (lat/lon en degrés décimaux, NAD83).
#' Système des coordonnées (2026-12-15) : le point est déclaré en NAD83
#' (EPSG:4269), le système de référence des rasters (Québec Lambert,
#' EPSG:32198). La reprojection est alors une simple conversion, sans grille
#' de correction. Déclaré en WGS84 (EPSG:4326), le point obligeait PROJ à
#' télécharger des grilles NAD83(SCRS) sur cdn.proj.org : sur un réseau qui
#' bloque ce site, project() ne renvoyait aucun point. L'écart WGS84/NAD83
#' (1 à 2 m au Québec) est négligeable devant les cellules d'environ 10 km,
#' que les coordonnées d'IFA soient en NAD83 ou en WGS84.
#' Retourne NA assorti d'un motif plutôt que de lever une erreur : un fichier
#' illisible, un point hors emprise ou une cellule sans valeur ne doivent pas
#' interrompre le calcul.
extraire_valeur_raster <- function(lat, lon, chemin) {
  if (!terra_disponible())
    return(list(valeur = NA_real_, motif = "paquet terra non installé"))
  if (is.na(lat) || is.na(lon))
    return(list(valeur = NA_real_, motif = "coordonnées du lac inconnues"))

  res <- tryCatch({
    # Shiny ne garantit pas l'extension du fichier temporaire d'un téléversement,
    # et certains pilotes GDAL s'y fient. On ne recopie donc QUE dans ce cas :
    # les fichiers du dépôt, déjà nommés en .tif, sont ouverts sur place.
    src <- if (grepl("\\.tif$", chemin, ignore.case = TRUE)) {
      chemin
    } else {
      tmp <- tempfile(fileext = ".tif")
      file.copy(chemin, tmp, overwrite = TRUE)
      tmp
    }

    r  <- terra::rast(src)
    pt <- terra::vect(data.frame(x = lon, y = lat), geom = c("x", "y"),
                      crs = "EPSG:4269")
    pt <- terra::project(pt, terra::crs(r))
    # Reprojection sans résultat : motif explicite plutôt qu'une erreur d'indice
    if (nrow(terra::crds(pt)) == 0)
      return(list(valeur = NA_real_,
                  motif = "conversion des coordonnées impossible (PROJ)"))

    # Distinguer « hors emprise » de « cellule sans valeur » : les deux donnent
    # NA, mais appellent des corrections différentes de la part de l'utilisateur.
    xy <- terra::crds(pt)
    e  <- as.vector(terra::ext(r))
    dedans <- xy[1, 1] >= e[["xmin"]] && xy[1, 1] <= e[["xmax"]] &&
              xy[1, 2] >= e[["ymin"]] && xy[1, 2] <= e[["ymax"]]

    v <- terra::extract(r, pt)
    # extract() renvoie un data.frame : colonne 1 = ID, colonne 2 = valeur
    list(val = as.numeric(v[1, 2]), dedans = dedans)
  }, error = function(e) e)

  if (inherits(res, "error"))
    return(list(valeur = NA_real_, motif = conditionMessage(res)))
  if (length(res$val) == 0 || is.na(res$val))
    return(list(valeur = NA_real_,
                motif = if (isTRUE(res$dedans))
                  "cellule sans valeur (NoData) à cet emplacement"
                else
                  "hors de l'emprise du raster (couverture jusqu'à ~62° N)"))
  list(valeur = res$val, motif = NA_character_)
}

#' Valeur climatique d'un lac sur une fenêtre de n années.
#' La moyenne porte sur les valeurs extraites année par année : l'extraction
#' ponctuelle étant une opération linéaire, c'est strictement équivalent à
#' extraire d'un raster moyen, sans charger n rasters simultanément.
#' Si moins de n années sont disponibles, les années présentes sont utilisées
#' et le nombre réel est retourné — aucune complétion implicite.
extraire_climat <- function(lat, lon, catalogue, variable, n_annees) {
  vide <- function(motif) list(valeur = NA_real_, annees = integer(0), motif = motif)
  if (is.null(catalogue) || nrow(catalogue) == 0) return(vide("aucun raster disponible"))

  sub <- catalogue[catalogue$variable == variable, , drop = FALSE]
  if (nrow(sub) == 0) return(vide(paste0("aucun raster ", variable, " disponible")))

  sub <- sub[order(-sub$annee), , drop = FALSE]
  sub <- utils::head(sub, n_annees)

  vals <- numeric(0); annees <- integer(0); motifs <- character(0)
  for (i in seq_len(nrow(sub))) {
    ex <- extraire_valeur_raster(lat, lon, sub$chemin[i])
    if (!is.na(ex$valeur)) {
      vals   <- c(vals, ex$valeur)
      annees <- c(annees, sub$annee[i])
    } else {
      motifs <- c(motifs, paste0(sub$annee[i], " : ", ex$motif))
    }
  }
  if (length(vals) == 0)
    return(vide(if (length(motifs) > 0) motifs[1] else "aucune valeur extraite"))

  list(valeur = mean(vals),
       annees = sort(annees),
       motif  = if (length(motifs) > 0)
                  paste0(length(motifs), " année(s) sans valeur") else NA_character_)
}

# URL vers la référence Lester et coll. 2002 (à remplir avec le lien intranet).
# Laissée vide (""), aucun lien ne s'affiche dans le tableau des modèles.
LIEN_LESTER_SAVI <- ""

# Lien vers le guide d'utilisation (Word ou PDF déposé sur l'intranet ou
# SharePoint). Laissé vide (""), la page Information n'affiche pas de lien.
LIEN_GUIDE_UTILISATEUR <- ""

# Identification de l'application (page Information, en-tête). Nom provisoire
# (décision du 2026-12-15) ; mettre à jour la version et la date à chaque
# publication sur Posit Connect.
NOM_APP          <- "AquaQuota"
# Quadrillage des graphiques (onglet Données d'exploitation) : visible sur les
# écrans pâles et au projecteur, plus pâle que les séries
COULEUR_GRILLE   <- "#CED4DA"
SOUS_TITRE_APP   <- "Potentiel halieutique des lacs"
VERSION_APP      <- "1.0"
DATE_VERSION_APP <- "2026-12-17"
COURRIEL_RETOURS <- "FA.eauxinterieures@environnement.gouv.qc.ca"

# Références affichées dans la page Information (révision 2026-09-29).
# url = "" : aucun lien affiché (documents internes — ajouter le lien intranet
# quand il existe). Les liens publics ont été vérifiés le 2026-09-29 ; le DOI de
# Lester et coll. (2021) est celui imprimé dans le chapitre.
REFERENCES <- list(
  list(texte = paste0("Lester, N.P., B.J. Shuter, M.L. Jones et S. Sandstrom (2021). A general, ",
                      "life history-based model for sustainable exploitation of lake charr across ",
                      "their range. Dans : The Lake Charr Salvelinus namaycush, Springer, p. 429-485."),
       url = "https://doi.org/10.1007/978-3-030-62259-6_12"),
  list(texte = paste0("Shuter, B.J., M.L. Jones, R.M. Korver et N.P. Lester (1998). A general, life ",
                      "history based model for regional management of fish stocks: the inland lake ",
                      "trout (Salvelinus namaycush) fisheries of Ontario. Can. J. Fish. Aquat. Sci. ",
                      "55 : 2161-2177."),
       url = "https://cdnsciencepub.com/doi/10.1139/f98-055"),
  list(texte = paste0("Lester, N.P. et coll. (2002). The effect of water clarity on walleye habitat ",
                      "and yield. Percid Community Synthesis, OMNR (rapport)."),
       url = ""),
  list(texte = paste0("Ryder, R.A. (1965). A method for estimating the potential fish production of ",
                      "north-temperate lakes. Trans. Am. Fish. Soc. 94 : 214-218."),
       url = "https://fisheries.org/2015/07/fisheries-classics-ryders-morphoedaphic-index/"),
  list(texte = paste0("OMNR (1982). Partitioning yields estimated from the morphoedaphic index into ",
                      "individual species yields. Rapport du SPOF, groupe de travail no 12."),
       url = ""),
  list(texte = paste0("Loranger et coll. (1986). Applicabilité de l'indice morphoédaphique ",
                      "pour prédire le rendement de la pêche sportive dans les lacs du territoire à ",
                      "accès contrôlé du Québec."),
       url = ""),
  list(texte = paste0("Valin (1995). Méthode d'évaluation du rendement des lacs de pêche sportive ",
                      "adaptée aux espèces et à la région du Saguenay–Lac-Saint-Jean (omble de ",
                      "fontaine, doré jaune, grand brochet, touladi). Document daté du 19 octobre 1995."),
       url = ""),
  list(texte = paste0("Vaillancourt, P.G. (1998). Partie modifiée de la méthode Valin, lacs des ",
                      "pourvoiries du Saguenay–Lac-Saint-Jean (30 juillet 1998). Source de la borne de ",
                      "25,9 m de profondeur moyenne."),
       url = ""),
  list(texte = paste0("Valin-Gélinas. Méthode Valin modifiée pour l'omble de fontaine : réduction ",
                      "selon l'épaisseur d'eau à moins de 18 °C et à au moins 5 ppm d'oxygène. ",
                      "Méthode régionale non publiée."),
       url = ""),
  list(texte = paste0("Vaillancourt, P.G. et J. Boivin (2000). Méthodes utilisées pour déterminer ",
                      "les quotas de départ des lacs à omble de fontaine, Saguenay–Lac-Saint-Jean."),
       url = ""),
  list(texte = paste0("Archambault, J. (1988, 2009), d'après Houde (1982). Plan de gestion des ",
                      "pourvoiries : évaluation des potentiels fauniques, pêche (version 2009 V2). Table ",
                      "de rendement de l'omble de fontaine selon la superficie et la compétition."),
       url = ""),
  list(texte = paste0("Vézina, R. (1978). La profondeur moyenne : un outil pour évaluer le potentiel ",
                      "des plans d'eau à truite mouchetée pour la pêche sportive. Ministère du Loisir, ",
                      "de la Chasse et de la Pêche, chapitre 15."),
       url = ""),
  list(texte = paste0("Grilles régionales : DGFa10 (Nord-du-Québec, réserve AMW), DGFa15 ",
                      "(Laurentides) et documents régionaux de la Mauricie."),
       url = ""),
  list(texte = "Hilborn, R. (2010). Pretty Good Yield and exploited fishes. Marine Policy 34 : 193-196.",
       url = "https://ideas.repec.org/a/eee/marpol/v34y2010i1p193-196.html")
)

#' Premier modèle applicable de la cascade de référence de l'espèce active.
#'
#' Le nom affiché est lu DANS LE REGISTRE (config_especes.R) plutôt que dans une
#' table interne. L'ancienne version ne connaissait que les clés du Touladi
#' (lester / shuter / ime) : les clés du Doré (lester_savi, valin) et de l'Omble
#' (omble_valin, archambault, vezina) retournaient donc NA. La
#' VALEUR du rendement était correcte — seul le nom affiché était brisé (carte
#' KPI « Modèle : NA » et étiquette de la figure). Corrigé 2026-09 : tout modèle
#' ajouté au registre hérite désormais automatiquement de son nom, sans
#' modification ici.
#'
#' @param r        liste retournée par results()
#' @param cascade  ordre de priorité — config()$cascade_reference
#' @param modeles  liste des modèles de l'espèce active — config()$modeles
#' @return         list(val, nom, cle) ou NULL si aucun modèle de la cascade n'aboutit
modele_reference <- function(r, cascade, modeles = NULL) {
  ok <- function(x) !is.null(x) && !is.na(x) && is.finite(x)
  if (is.null(r)) return(NULL)
  for (k in cascade) {
    # Modeles « quota de depart » (quota_depart = TRUE dans le registre, ex.
    # Vaillancourt et Boivin 2000) : leur valeur est deja un quota fixe, pas un
    # rendement maximal soutenu. Jamais retenus comme reference -- sinon le
    # taux de 80 % s'appliquerait par-dessus un quota deja prudent.
    if (!is.null(modeles) && isTRUE(modeles[[k]]$quota_depart)) next
    # Modèles de comparaison (ex. Valin-Gélinas, 2026-12-14) : affichés dans
    # le tableau, jamais retenus comme référence du quota.
    if (!is.null(modeles) && isTRUE(modeles[[k]]$comparaison_seulement)) next
    res <- r[[k]]
    if (!is.null(res) && ok(res$rendement_ha)) {
      # Repli sur la clé brute si le registre n'est pas fourni : on préfère
      # afficher "lester_savi" qu'un NA silencieux.
      nom <- if (!is.null(modeles) && !is.null(modeles[[k]]$nom)) modeles[[k]]$nom else k
      return(list(val = res$rendement_ha, nom = nom, cle = k))
    }
  }
  NULL
}

#' Formater un nombre : virgule décimale + espace pour les milliers (convention québécoise)
fmt_nb <- function(x, dec = 2) {
  ifelse(is.na(x), "—",
         formatC(round(as.numeric(x), dec), format = "f", digits = dec,
                 big.mark = " ", decimal.mark = ","))
}

#' Formater un entier : espace pour les milliers
fmt_int <- function(x) {
  ifelse(is.na(x), "—",
         formatC(round(as.numeric(x)), format = "d", big.mark = " "))
}

#' Repli sur une valeur par défaut si l'input n'a jamais été rendu (NULL).
#' Nécessaire parce que les champs d'une espèce inactive n'existent pas côté
#' client : is.na(NULL) renvoie logical(0), ce qui fait planter un if().
`%||%` <- function(x, y) if (is.null(x)) y else x

# Linf selon Lester et coll. (2021, p. 440), en LONGUEUR À LA FOURCHE :
# moyenne des 10 % plus grands poissons de 300 mm LF et plus. Le seuil de
# 300 mm écarte les juvéniles ; la moyenne du décile supérieur est moins
# sensible qu'un ajustement de von Bertalanffy à la troncature des grandes
# tailles par la pêche. Mêmes paramètres que le script 04 v3.2.
LINF_LF_MIN   <- 300   # mm LF
LINF_PROP_SUP <- 0.10  # fraction supérieure moyennée
LINF_N_MIN    <- 5     # en deçà : formule théorique (éq. 1)
LINF_N_FIABLE <- 20    # en deçà : Linf observé signalé fragile (2 poissons ou moins au sommet)

# Mois de la saison estivale pour le choix du profil par défaut (thermocline,
# O2) — décision 2026-09-29 : juin à septembre (B3)
MOIS_ESTIVAUX <- 6:9

# Médiane des thermoclines de fin d'été (révision 2026-09-30) : bas du
# métalimnion des profils valides d'août-septembre, dès 2 profils. Validation
# croisée sur 204 lacs SANA : la médiane de plusieurs profils prédit un profil
# retiré avec une erreur typique de 19 %, contre 22 % pour le profil le plus
# récent et 24 % pour la formule ; en août-septembre, les profils sont moins
# bruités et centrés sur la formule (rapport moyen 0,98).
MOIS_MEDIANE_DTH   <- 8:9
N_MIN_MEDIANE_DTH  <- 2

# Seuils des avertissements (B11, B13 — décision 2026-09-29). Ils ne bloquent
# aucun calcul : ils signalent une valeur à vérifier.
SEUIL_N_PESES      <- 5           # moins de 5 poissons pesés : masse fragile
SEUIL_O2_MAX       <- 20          # mg/L ; au-delà, sans doute un % de saturation
SEUIL_COND         <- c(5, 500)   # µS/cm ; plage plausible des lacs du Québec
PLAGE_LESTER_2021  <- c(0.07, 2.22) # kg/ha/an ; tableau 3 de Lester et coll. (2021)
# Plages des lacs utilisés par Lester et coll. (2021) pour construire le modèle
# (vérifié dans le chapitre, 2026-12-15) :
#   - superficie : 50 ha et plus dans les trois jeux de données (BsM : 50 à
#     34 518 ha ; lacs à rendement soutenu et enquêtes de pêche : classes à
#     partir de 50 ha) ;
#   - T° moyenne de l'air des 19 lacs de calibration du RMS : -5,2 à +9,4 °C.
# Hors de ces plages, la valeur est une extrapolation : mise en garde, sans
# blocage. Le sens de l'erreur n'est pas connu (voir avertissement_lester()).
LESTER_SUP_MIN_HA  <- 50
LESTER_TAIR_PLAGE  <- c(-5.2, 9.4)

#' @param lf_vec  Longueurs à la fourche (mm) : mesurées, ou converties de la LT
#' @return        list(value = Linf en mm LF ou NA, n = poissons >= 300 mm LF)
calc_linf_lester <- function(lf_vec) {
  lf_vec <- lf_vec[!is.na(lf_vec) & lf_vec >= LINF_LF_MIN]
  n      <- length(lf_vec)
  if (n < LINF_N_MIN) return(list(value = NA_real_, n = n))
  k <- ceiling(LINF_PROP_SUP * n)
  list(value = mean(sort(lf_vec, decreasing = TRUE)[seq_len(k)]), n = n)
}


#' Détection de thermocline sur un profil de température.
#'
#' DÉFINITION RETENUE POUR LES MODÈLES (révision 2026-09-30) : BAS DU
#' MÉTALIMNION (z_hypo, début de l'hypolimnion).
#'
#' Pourquoi pas le gradient maximal, pourtant la définition de Shuter et coll.
#' (1983) ? Les modèles de Lester (2021, éq. 33 ; 2002, éq. A9) sont calibrés
#' sur l'ÉCHELLE de la formule de Shuter, qui représente une moyenne sur toute
#' la saison stratifiée. Sur nos profils ponctuels (646 profils stratifiés,
#' régions 04 et 08), le gradient maximal est 25 à 35 % moins profond que
#' Shuter, même en fin d'été ; le bas du métalimnion de juillet-août est au
#' niveau de Shuter (rapport 0,96 à 1,15). Choix EMPIRIQUE, fondé sur
#' l'équivalence d'échelle, et non sur la définition. Un Dth trop peu profond
#' réduit B_rms et le rendement (environ x 0,6 en médiane sur 40 lacs SANA).
#'
#' Pipeline :
#'   1. Agrégation : température moyenne par profondeur
#'   2. Interpolation linéaire à pas de 1 m
#'   3. Gradient -ΔT/Δz de chaque segment de 1 m (°C/m, positif si T baisse)
#'   4. Segment de gradient maximal (« anchor ») : le mètre où la température
#'      chute le plus vite. z_grad_max = MILIEU de ce segment (information
#'      seulement). En cas d'égalité, le segment le moins profond est retenu.
#'   5. Métalimnion : bloc contigu de segments à gradient >= seuil (1 °C/m,
#'      norme MELCCFP) contenant le segment maximal (protège contre un segment
#'      raide parasite près du fond). z_thermo_top / z_thermo_bot = ses bornes.
#'      z_hypo = z_thermo_bot = VALEUR PASSÉE AUX MODÈLES. Précision : 1 m.
#'
#' Le profil n'est déclaré stratifié que si au moins un segment atteint le
#' seuil : sans métalimnion, le gradient maximal n'a pas de sens physique.
#'
#' @param profil      data.frame avec colonnes `prof_mes` et `temp`
#' @param seuil_grad  Gradient minimal (°C/m) pour définir le métalimnion (défaut 1)
#' @return            data.frame(z_grad_max, grad_max, z_thermo_top, z_thermo_bot,
#'                               z_hypo, epaisseur, statut, raison)
#'                    — colonnes NA si non stratifié
detect_thermocline_norm <- function(profil, seuil_grad = 1) {

  # Structure de sortie vide
  vide <- function(raison) {
    data.frame(z_grad_max = NA_real_, grad_max = NA_real_,
               z_thermo_top = NA_real_, z_thermo_bot = NA_real_,
               z_hypo = NA_real_, epaisseur = NA_real_,
               statut = "non_stratifie", raison = raison,
               stringsAsFactors = FALSE)
  }

  # 1. Agrégation et tri
  p <- profil %>%
    filter(!is.na(prof_mes), !is.na(temp)) %>%
    group_by(prof_mes) %>%
    summarise(temp = mean(temp, na.rm = TRUE), .groups = "drop") %>%
    arrange(prof_mes)

  if (nrow(p) < 5L)                return(vide("moins de 5 points valides"))
  if (any(diff(p$prof_mes) <= 0))  return(vide("profondeurs non strictement croissantes"))

  # 2. Interpolation linéaire à pas ~1 m
  z_min  <- ceiling(min(p$prof_mes))
  z_max  <- floor(max(p$prof_mes))
  if (z_max - z_min < 2) return(vide("plage de profondeur insuffisante (< 2 m)"))
  z_grid <- seq(z_min, z_max, by = 1)
  t_grid <- approx(p$prof_mes, p$temp, xout = z_grid)$y

  # 3. Gradient sur la grille (°C/m, positif quand T décroît avec la prof.)
  dz   <- diff(z_grid)
  dT   <- diff(t_grid)
  ok   <- dz > 0 & !is.na(dz) & !is.na(dT)
  if (!any(ok)) return(vide("gradient impossible à calculer"))
  grad <- -dT / dz                            # positif si T↓ avec prof↑

  idx_thermo <- which(ok & grad >= seuil_grad)
  if (length(idx_thermo) == 0L) return(vide("aucun segment ≥ seuil (profil non stratifié)"))

  # 4. Segment de gradient maximal : le mètre où T chute le plus vite.
  #    which.max() retourne le premier maximum : en cas d'égalité, le segment
  #    le moins profond. Le segment k va de z_grid[k] à z_grid[k + 1].
  idx_max    <- which.max(grad[idx_thermo])
  anchor     <- idx_thermo[idx_max]
  z_grad_max <- (z_grid[anchor] + z_grid[anchor + 1L]) / 2   # milieu du segment
  grad_max   <- grad[anchor]

  # 5. Métalimnion (information) : bloc contigu autour du segment maximal

  # Étendre vers le haut et le bas tant que grad ≥ seuil et contigu
  sup_idx  <- anchor
  while (sup_idx - 1L >= 1L && (sup_idx - 1L) %in% idx_thermo) sup_idx <- sup_idx - 1L
  inf_idx  <- anchor
  while (inf_idx + 1L <= length(grad) && (inf_idx + 1L) %in% idx_thermo) inf_idx <- inf_idx + 1L

  z_thermo_top <- z_grid[sup_idx]
  z_thermo_bot <- z_grid[inf_idx + 1L]       # bas du dernier segment

  data.frame(
    z_grad_max   = z_grad_max,                # information (définition de Shuter)
    grad_max     = grad_max,                  # °C/m
    z_thermo_top = z_thermo_top,
    z_thermo_bot = z_thermo_bot,
    z_hypo       = z_thermo_bot,              # Dth passé aux modèles (début de l'hypolimnion)
    epaisseur    = z_thermo_bot - z_thermo_top,
    statut       = "stratifie",
    raison       = "",
    stringsAsFactors = FALSE
  )
}


#' Épaisseur (m) d'une couche d'eau qui NE remplit PAS un critère d'habitat.
#'
#' Révision 2026-12-15 (c), décision Q3 : COMPTAGE PAR MÈTRE, sans
#' interpolation. Valin (1995) demande « le nombre de mètres où l'oxygène
#' dissous est inférieur à 5 ppm » dans les 10 premiers mètres, avec des
#' exemples en mètres entiers ; les régions comptent les lectures de 1 à
#' 10 m. Règle retenue :
#'   - chaque lecture vaut l'eau entre la lecture précédente et elle (« le
#'     mètre au-dessus d'elle » quand les lectures sont au mètre) ;
#'   - les lectures de surface (0,5 m ou moins) ne couvrent rien : la
#'     première lecture plus profonde couvre l'eau depuis 0 m. Une colonne de
#'     10 m vaut donc 10 lectures (1 à 10 m) et peut être inadéquate sur
#'     10 m ;
#'   - une lecture sous z_bas couvre seulement la partie au-dessus de z_bas ;
#'   - l'eau sous la dernière lecture n'est pas évaluée (décision Q13) : elle
#'     n'entre pas dans l'épaisseur, et non_evalue la signale.
#' Avec des lectures irrégulières, la règle reste cohérente : une lecture à
#' 3 m qui suit une lecture à 1 m vaut 2 m.
#'
#' Écart connu par rapport à l'interpolation (méthode du 2026-12-14, R04 et
#' R08) : chaque tranche prend l'état de sa lecture du BAS. L'oxygène baisse
#' avec la profondeur, donc le mètre où il passe sous 5 ppm compte en entier
#' (réduction de Valin plus forte de 2,5 points en moyenne). La température
#' aussi baisse, donc le mètre où elle passe sous 18 °C compte comme adéquat.
#' Avantage retenu : le résultat se refait à la main à partir du profil.
#'
#' Historique : M1 (2026-12-14) avait remplacé l'ancien comptage, qui
#' comptait aussi la lecture de 0 ou 0,5 m (6 points pour 5 m), par une
#' interpolation au centimètre. La règle « lectures de surface exclues »
#' corrige ce défaut sans interpoler.
#'
#' @param profil data.frame(prof_mes, <variables>) déjà agrégé par profondeur
#' @param vars   noms des colonnes évaluées (ex. "do")
#' @param ok_fn  fonction(list de vecteurs, un élément par lecture) -> TRUE si
#'               la lecture remplit le critère d'habitat
#' @param z_bas  profondeur maximale évaluée (m) : 10, ou la prof. max si le
#'               lac fait 10 m ou moins
#' @return list(epaisseur, z_haut, z_bas, non_evalue, statut, raison)
SURFACE_MAX <- 0.5   # m : lectures « de surface », qui ne couvrent aucune épaisseur
epaisseur_inadequate <- function(profil, vars, ok_fn, z_bas) {
  vide <- function(raison) list(epaisseur = NA_real_, z_haut = NA_real_, z_bas = NA_real_,
                                non_evalue = NA_real_, statut = "indisponible", raison = raison)
  p <- profil[!is.na(profil$prof_mes), c("prof_mes", vars), drop = FALSE]
  p <- p[stats::complete.cases(p), , drop = FALSE]
  p <- p[order(p$prof_mes), , drop = FALSE]
  if (nrow(p) < 2L) return(vide("moins de 2 lectures valides"))
  if (any(diff(p$prof_mes) <= 0)) return(vide("profondeurs non strictement croissantes"))

  # Tranche couverte par chaque lecture : de la lecture précédente (ou de la
  # surface, 0 m, pour la première lecture sous 0,5 m) jusqu'à elle, bornée à
  # z_bas. Les lectures de surface ont une tranche nulle.
  z     <- p$prof_mes
  haut  <- c(0, utils::head(z, -1))          # profondeur de la lecture précédente
  haut[haut <= SURFACE_MAX] <- 0              # après une lecture de surface : depuis 0 m
  ep_tr <- pmax(0, pmin(z, z_bas) - pmin(haut, z_bas))
  ep_tr[z <= SURFACE_MAX] <- 0                # une lecture de surface ne couvre rien
  if (sum(ep_tr) <= 0) return(vide("aucune lecture sous la surface dans la plage évaluée"))

  ok <- ok_fn(lapply(stats::setNames(vars, vars), function(v) p[[v]]))
  fin_eval <- min(max(z), z_bas)

  list(epaisseur  = round(sum(ep_tr[!ok]), 1),
       z_haut     = 0, z_bas = fin_eval,
       non_evalue = round(max(0, z_bas - max(z)), 1),
       statut = "ok", raison = "")
}

#' Réduction O2 automatique (Omble, méthode Valin 1995) : épaisseur d'eau
#' sous 5 ppm dans les 10 premiers mètres (ou 0 à prof. max si le lac fait
#' 10 m ou moins). Seuil : O2 < 5 ppm inadéquat, 5 ppm pile adéquat (Valin :
#' « inférieur à 5 ppm »). Conversion en % : calc_reduction_o2_valin().
#' @param profil    data.frame(prof_mes, do) -- issu de ifa$profils[[inv_key]]
#' @param prof_max  Profondeur maximale du lac (m)
#' @return data.frame(m_sous_5ppm, z_haut, z_bas, non_evalue, statut, raison)
detect_o2_sous_5ppm <- function(profil, prof_max) {
  vide <- function(raison) {
    data.frame(m_sous_5ppm = NA_real_, z_haut = NA_real_, z_bas = NA_real_, non_evalue = NA_real_,
               statut = "indisponible", raison = raison, stringsAsFactors = FALSE)
  }
  if (is.na(prof_max) || prof_max <= 0) return(vide("profondeur maximale manquante"))
  if (!("do" %in% names(profil))) return(vide("aucune lecture d'oxygène"))

  ep <- epaisseur_inadequate(profil, "do", function(v) v$do >= 5, z_bas = min(prof_max, 10))
  if (ep$statut != "ok")
    return(vide(sub("lectures valides", "lectures d'oxygène valides", ep$raison)))

  data.frame(m_sous_5ppm = ep$epaisseur, z_haut = ep$z_haut, z_bas = ep$z_bas,
             non_evalue = ep$non_evalue, statut = "ok", raison = "", stringsAsFactors = FALSE)
}

#' Habitat thermique et oxygéné (Omble, méthode Valin-Gélinas) : épaisseur
#' d'eau qui NE remplit PAS les deux critères à la fois, dans les 10 premiers
#' mètres (ou 0 à prof. max si le lac fait 10 m ou moins).
#'
#' Critère d'habitat adéquat (Valin-Gélinas, méthode régionale non publiée) :
#' température < 18 °C ET oxygène >= 5 ppm. Une tranche est inadéquate dès
#' qu'elle échoue à au moins un des deux critères (eau trop chaude, ou trop
#' pauvre en oxygène). Seuil de l'oxygène : convention de Valin (5 ppm pile
#' adéquat, décision du 2026-12-14) ; Nathalie Gélinas écrit « O2 > 5 ».
#'
#' Les deux variables doivent venir du MÊME profil : les lectures où l'une
#' manque ne sont pas évaluées, et un profil sans température ou sans
#' oxygène rend le modèle indisponible (jamais de repli sur l'O2 seul).
#'
#' Hypothèse à garder en tête : le critère de 18 °C rend le résultat très
#' sensible à la date du profil (l'épilimnion dépasse souvent 18 °C en
#' juillet-août et reste sous 18 °C en juin ou en fin septembre).
#' @param profil    data.frame(prof_mes, temp, do)
#' @param prof_max  Profondeur maximale du lac (m)
#' @return data.frame(m_inadequats, z_haut, z_bas, non_evalue, statut, raison)
SEUIL_T_GELINAS  <- 18   # °C : adéquat si T < 18
SEUIL_O2_GELINAS <- 5    # ppm : adéquat si O2 >= 5
detect_habitat_gelinas <- function(profil, prof_max) {
  vide <- function(raison) {
    data.frame(m_inadequats = NA_real_, z_haut = NA_real_, z_bas = NA_real_, non_evalue = NA_real_,
               statut = "indisponible", raison = raison, stringsAsFactors = FALSE)
  }
  if (is.na(prof_max) || prof_max <= 0) return(vide("profondeur maximale manquante"))
  if (!all(c("temp", "do") %in% names(profil)))
    return(vide("profil sans température ou sans oxygène"))

  ep <- epaisseur_inadequate(profil, c("temp", "do"),
                             function(v) v$temp < SEUIL_T_GELINAS & v$do >= SEUIL_O2_GELINAS,
                             z_bas = min(prof_max, 10))
  if (ep$statut != "ok")
    return(vide(sub("lectures valides",
                    "lectures où la température et l'oxygène sont mesurés ensemble", ep$raison)))

  data.frame(m_inadequats = ep$epaisseur, z_haut = ep$z_haut, z_bas = ep$z_bas,
             non_evalue = ep$non_evalue, statut = "ok", raison = "", stringsAsFactors = FALSE)
}


#' Q13 (2026-12-15) : partie de la fenêtre sous la dernière lecture, qui n'est
#' pas évaluée (rien n'est compté, aucune valeur n'est prolongée).
#' texte_non_evalue() : complément court pour les lignes de source ;
#' alerte_non_evalue() : mise en garde affichée sous le champ (NULL si rien).
# Mètres : entier sans décimale (« 6 m »), sinon une décimale (« 2,5 m »)
fmt_m <- function(x) fmt_nb(x, if (isTRUE(x == round(x))) 0 else 1)
texte_non_evalue <- function(z_fin, non_evalue) {
  if (is.null(non_evalue) || length(non_evalue) != 1 || is.na(non_evalue) || non_evalue <= 0) return("")
  paste0(" ; profil arrêté à ", fmt_m(z_fin), " m, ", fmt_m(non_evalue), " m non évalués")
}
alerte_non_evalue <- function(x) {
  if (is.null(x) || is.null(x$non_evalue) || is.na(x$non_evalue) || x$non_evalue <= 0) return(NULL)
  paste0("Profil arrêté à ", fmt_m(x$z_bas), " m : ", fmt_m(x$non_evalue),
         " m non évalués jusqu'au bas de la fenêtre, réduction peut-être sous-estimée.")
}


#' Étiquette accompagnée d'une infobulle (pictogramme « i » au survol)
info_tip <- function(label, texte) {
  bslib::tooltip(
    span(label, span(class = "info-ic", "ⓘ")),
    texte,
    placement = "top"
  )
}

#' Q5 (2026-12-15) : police des graphiques plotly = police de l'interface
#' (Lato, thème flatly), avec des replis courants si elle n'est pas chargée.
POLICE_GRAPHIQUES <- "Lato, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif"

#' Taille (px) des titres et des chiffres des axes des graphiques plotly
#' (2026-12-16), identique dans les trois graphiques d'exploitation.
TAILLE_AXES_GRAPHIQUES <- 13

#' Étiquettes des axes Y des graphiques ggplot convertis par ggplotly
#' (2026-12-16) : ggplotly transmet les étiquettes déjà écrites par ggplot
#' (ticktext), que layout(separators) ne reformate pas. Virgule décimale et
#' espace des milliers (« 0,2 », « 1 200 »).
etiquettes_fr <- scales::label_number(decimal.mark = ",", big.mark = " ")

#' Titre d'axe horizontal placé au-dessus de l'axe (2026-12-16).
#' Remplace le titre pivoté de 90° de plotly, qui paraissait pixelisé sur les
#' écrans à l'échelle 100 % : Windows lisse mal le texte pivoté.
#' @param texte   libellé (ex. « Rendement (kg/ha) »)
#' @param cote    "gauche" (axe des Y principal) ou "droite" (axe secondaire)
#' @param couleur couleur du texte (celle de l'axe dans le graphique 2)
#' @return une annotation plotly, à passer dans layout(annotations = list(...))
titre_axe <- function(texte, cote = "gauche", couleur = "#2C3E50") {
  list(text = texte, showarrow = FALSE,
       xref = "paper", yref = "paper",
       x = if (identical(cote, "droite")) 1 else 0,
       xanchor = if (identical(cote, "droite")) "right" else "left",
       y = 1, yanchor = "bottom", yshift = 6,
       font = list(family = POLICE_GRAPHIQUES, size = TAILLE_AXES_GRAPHIQUES,
                   color = couleur))
}

#' Sélecteur de fenêtre temporelle (5/10/20 ans) affiché comme des boutons
#' radio, mais SANS liaison d'input Shiny (point 4, 2026-12-15). La classe
#' shiny-input-radiogroup est retirée : Shiny ne lit plus la valeur du groupe,
#' donc recréer le groupe (renderUI) ou le cocher depuis le serveur ne renvoie
#' rien. Seul un clic de l'utilisateur envoie input$fenetre_choisie (voir le
#' gestionnaire JavaScript « .fenetre-groupe »). L'id du conteneur est gardé
#' pour le CSS existant (#kpi_obs_n, #tab2_fenetre).
selecteur_fenetre <- function(id, choix, selected) {
  rb <- radioButtons(id, label = NULL, choices = choix, selected = selected, inline = TRUE)
  htmltools::tagQuery(rb)$removeClass("shiny-input-radiogroup")$addClass("fenetre-groupe")$allTags()
}

#' Normaliser les noms de colonnes d'un export IFA vers les noms internes
#' Utilise grep (insensible à la casse) pour être robuste aux accents et variantes
normaliser_colonnes_ifa <- function(df) {
  noms <- names(df)

  trouver <- function(pattern) {
    idx <- grep(pattern, noms, ignore.case = TRUE, perl = TRUE)
    if (length(idx) >= 1) idx[1] else NA_integer_
  }

  correspondances <- list(
    territoire       = trouver("territ"),
    nolac            = trouver("no[^m].*plan|num.*plan"),   # "No plan" mais pas "Nom plan"
    nom_plan_eau     = trouver("nom.*plan"),
    annee            = trouver("ann"),
    type_peche       = trouver("type.*p.che|p.che.*sport"),
    type_recolte     = trouver("type.*r.colte|r.colte"),
    espece_code      = trouver("esp.*code|code.*esp"),
    nb_captures      = trouver("nombre.*capt"),
    nb_peses         = trouver("nombre.*pes"),
    masse_mesuree_kg = trouver("masse.*mes"),
    effort_jp        = trouver("effort.*total")
  )

  for (nom_interne in names(correspondances)) {
    idx <- correspondances[[nom_interne]]
    if (!is.na(idx)) names(df)[idx] <- nom_interne
  }

  df
}


# -----------------------------------------------------------------------------
# Import — fichier « Rshiny_PotHal » (4 onglets : Lacs, Profil, Parametre, Specimen)
# -----------------------------------------------------------------------------

#' Associer des noms internes à des colonnes via regex (insensible casse/accents)
#' @param df        data.frame source (noms déjà en minuscules)
#' @param patterns  liste nommée : nom_interne = "regex"
appliquer_correspondances <- function(df, patterns) {
  noms <- names(df)
  for (nom_interne in names(patterns)) {
    idx <- grep(patterns[[nom_interne]], noms, ignore.case = TRUE, perl = TRUE)
    if (length(idx) >= 1) names(df)[idx[1]] <- nom_interne
  }
  df
}

#' Normaliser un identifiant de lac (nolac) pour comparaison robuste aux
#' zéros non significatifs — ex. "06370" et "6370" désignent le même lac,
#' mais l'un des fichiers les conserve en texte (avec zéro) et l'autre les
#' convertit en nombre (zéro perdu). Retombe sur la chaîne nettoyée si non
#' numérique (identifiants alphanumériques, rares mais possibles).
#'
#' Format canonique (révision 2026-09) : les numéros purement numériques sont
#' complétés par des zéros à gauche — 5 chiffres pour un lac (1162 -> 01162),
#' 8 chiffres pour les identifiants plus longs (4301200 -> 04301200). Avant,
#' les zéros étaient RETIRÉS (01162 -> 1162), ce qui rendait l'affichage non
#' conforme à la numérotation officielle.
#' Hypothèse vérifiée sur le fichier R08 (onglets Lacs, Profil, Parametre,
#' Specimens et Stats_PS) : tous les identifiants numériques y comptent 5 ou
#' 8 chiffres. Un identifiant de 6 ou 7 chiffres serait complété à 8 — à
#' revoir si de tels numéros existent dans d'autres régions.
#' Les identifiants alphanumériques (04301B07, C0762...) sont conservés tels quels.
normaliser_nolac <- function(x) {
  x <- trimws(as.character(x))
  n <- suppressWarnings(as.numeric(x))
  entier <- !is.na(n) & grepl("^[0-9]+(\\.0+)?$", x)
  out <- x
  out[entier] <- ifelse(n[entier] < 1e5,
                        sprintf("%05.0f", n[entier]),
                        sprintf("%08.0f", n[entier]))
  out
}

#' Clé de lac sûre pour comparaison : NULL / "" / NA -> NA_character_
#' Évite le piège d'un `if (cond && ...)` sur un vecteur de longueur nulle
#' (input non encore rendu) et centralise la normalisation.
cle_lac <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NA_character_)
  v <- normaliser_nolac(x[1])
  if (is.na(v) || !nzchar(v)) NA_character_ else v
}

#' Convertir une colonne de dates issue d'un export Excel.
#'
#' Selon le format de la cellule, readxl retourne : un POSIXct/Date (cellule
#' formatée en date — cas des fichiers réels), un nombre (numéro de série Excel,
#' jours depuis 1899-12-30) ou du texte. L'ancienne version appliquait
#' systématiquement as.Date(as.numeric(x), origin = "1899-12-30") : sur un
#' POSIXct, cela convertissait des SECONDES depuis 1970 en JOURS depuis 1899 et
#' produisait des dates de l'ordre de l'an 4 000 000. L'ordre chronologique
#' restait bon (la transformation est monotone), si bien que la sélection du
#' paramètre le plus récent fonctionnait par chance — mais toute date affichée
#' (étiquette d'inventaire) était fausse. Corrigé 2026-09.
convertir_date_excel <- function(x) {
  if (inherits(x, "Date"))   return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x))

  n   <- suppressWarnings(as.numeric(x))
  res <- as.Date(rep(NA_real_, length(x)), origin = "1970-01-01")

  # Numéro de série Excel
  num_ok <- !is.na(n)
  if (any(num_ok)) res[num_ok] <- as.Date(n[num_ok], origin = "1899-12-30")

  # Texte ISO ("2010-09-20") — format explicite : renvoie NA sans lever d'erreur
  # sur une chaîne non conforme (contrairement à as.Date() sans format).
  txt_ok <- is.na(n) & !is.na(x)
  if (any(txt_ok))
    res[txt_ok] <- as.Date(trimws(as.character(x[txt_ok])), format = "%Y-%m-%d")

  res
}

#' Extraire une année entière d'une colonne pouvant contenir une vraie date,
#' un numéro de série Excel, ou déjà une année.
#' Le fichier réel stocke « Anné début inventaire » comme une DATE (2013-01-01) :
#' as.numeric() y renvoyait ~1,36 milliard au lieu de 2013 (corrigé 2026-09).
extraire_annee <- function(x) {
  if (inherits(x, c("Date", "POSIXt")))
    return(as.integer(format(as.Date(x), "%Y")))

  n <- suppressWarnings(as.numeric(x))
  a <- rep(NA_integer_, length(x))

  # Déjà une année (plage plausible) : conserver telle quelle — ne surtout pas
  # la réinterpréter comme un numéro de série Excel (2013 donnerait 1905).
  est_annee    <- !is.na(n) & n >= 1800 & n <= 2200
  a[est_annee] <- as.integer(n[est_annee])

  reste <- !est_annee
  if (any(reste))
    a[reste] <- as.integer(format(convertir_date_excel(x[reste]), "%Y"))

  a
}


PATRONS_LACS <- list(
  ue_min    = "ue.*min",
  nolac     = "no[^m].*plan|num.*plan",
  nomlac    = "nom.*plan",
  lat       = "^lat|latitude",
  lon       = "^lon|longitude",
  sup       = "superficie",
  prof_max  = "prof.*max",
  prof_moy  = "prof.*moy",
  perimetre = "p.rim.tre",
  t_air_moy = "temp.*air|air.*moy"
)

PATRONS_PROFIL <- list(
  nolac    = "no[^m].*plan|num.*plan",
  nomlac   = "nom.*plan",
  date     = "^date",
  no_inv   = "no.*inventaire",
  station  = "no.*station",
  prof_mes = "profondeur",
  temp     = "temp.rature",
  do       = "oxyg.ne",
  ph       = "^ph$|\\bph\\b",
  cond     = "conductivit"
)

PATRONS_PARAMETRE <- list(
  nolac      = "no[^m].*plan|num.*plan",
  nomlac     = "nom.*plan",
  date       = "^date",
  station    = "no.*station",
  nom_param  = "nom.*param",
  code_param = "param.*physico|physico.*param",
  resultat   = "r.sultat"
)

PATRONS_SPECIMENS <- list(
  nolac       = "no[^m].*plan|num.*plan",
  nomlac      = "nom.*plan",
  annee       = "ann",
  station     = "no.*station",
  espece_code = "esp.*code|code.*esp",
  long_totale = "long.*totale|total.*max",
  long_fourche = "fourche"
)

#' Remplacer les marqueurs de valeurs manquantes par NA (colonnes texte)
#' @param marqueurs  vecteur de chaînes considérées comme manquantes
nettoyer_na_ifa <- function(df, marqueurs = c("NULL", "null", "NA", "")) {
  df[] <- lapply(df, function(col) {
    if (is.character(col)) col[trimws(col) %in% marqueurs] <- NA_character_
    col
  })
  df
}

#' Fusionner l'onglet Lacs par lac (nolac) — priorité IPE > OG > autre,
#' VARIABLE PAR VARIABLE (révision 2026-09).
#'
#' Plusieurs UE peuvent exister pour un même lac (ex. « 08-00727-IPE » et
#' « 08-00727-OG »). Avant : la ligne IPE était retenue en bloc ; si elle
#' n'avait pas de profondeur moyenne, la valeur présente dans la ligne OG
#' était perdue et le champ restait vide. Maintenant, pour chaque variable, on
#' prend la première valeur non manquante dans l'ordre IPE -> OG -> autre, et
#' on conserve l'UE d'origine dans une colonne « <variable>_ue » (affichée
#' sous les champs).
#'
#' Hypothèse : la morphométrie (superficie, profondeurs, périmètre) et les
#' coordonnées sont des caractéristiques du LAC, indépendantes de l'inventaire
#' qui les a consignées. Une ligne peut donc combiner des valeurs issues d'UE
#' différentes. Si deux UE donnent des valeurs discordantes, seule celle de
#' rang supérieur est retenue (aucune moyenne) — la cohérence entre variables
#' (ex. prof. moy. < prof. max) reste contrôlée en aval (msg_morpho).
#'
#' @return une ligne par nolac ; ue_min = UE de rang le plus élevé du lac ;
#'   colonnes <variable>_ue pour les variables de VARIABLES_UE_SUIVIES.
VARIABLES_UE_SUIVIES <- c("sup", "prof_max", "prof_moy", "perimetre", "lat", "lon")

# -----------------------------------------------------------------------------
# Valeurs aberrantes de l'onglet Lacs (étape 3, 2026-12-15)
#
# La campagne de tests a montré que les classeurs IFA inscrivent un code quand
# une valeur est inconnue : superficie 999999 ou 0 (R04), profondeur moyenne
# 999 (R04) ou 99,9 (R08). Lus comme des mesures, ces codes donnaient des
# quotas absurdes (ex. 584 kg/an pour un lac « de 999 999 ha »). D'autres
# régions peuvent utiliser d'autres codes : la règle est donc générale.
#
# Règles (superficie, prof. max, prof. moyenne) :
#   a) valeur faite seulement de 9, à partir de 99 (99, 99,9, 999, 999999) ;
#      9 et 9,9 sont exclus parce que ce sont des valeurs réelles courantes ;
#   b) valeur nulle ou négative.
# La valeur est alors traitée comme MANQUANTE avant la fusion des UE : si une
# autre UE du lac a une valeur valide, c'est elle qui est retenue. L'interface
# signale la valeur ignorée et renvoie vers IFA pour la corriger.
# Limite connue : un vrai lac de 99 ha ou de 99,9 ha serait aussi signalé
# (1 cas dans le fichier R08 testé). Le message invite à saisir la valeur.
# La règle c) (prof. moyenne >= prof. max) est traitée dans msg_morpho : on ne
# sait pas laquelle des deux valeurs est fausse, les modèles sont bloqués.
# -----------------------------------------------------------------------------
VARIABLES_ABERRANTES <- c(sup = "Superficie", prof_max = "Profondeur maximale",
                          prof_moy = "Profondeur moyenne")
UNITES_ABERRANTES    <- c(sup = "ha", prof_max = "m", prof_moy = "m")

#' Valeur faite seulement de 9, à partir de 99 (règle a)
est_code_neuf <- function(x) {
  x   <- suppressWarnings(as.numeric(x))
  txt <- trimws(formatC(x, format = "fg", digits = 15))
  !is.na(x) & grepl("^99+(\\.9+)?$", txt)
}

#' Remplacer par NA les valeurs aberrantes de l'onglet Lacs (lignes brutes,
#' AVANT dedup_lacs_par_ue) et tenir le journal des valeurs ignorées.
#' @return list(lacs = onglet nettoyé, aberrants = data.frame(nolac, ue,
#'   variable, valeur, motif))
detecter_valeurs_aberrantes <- function(lacs) {
  vide <- data.frame(nolac = character(0), ue = character(0), variable = character(0),
                     valeur = numeric(0), motif = character(0), stringsAsFactors = FALSE)
  vars <- intersect(names(VARIABLES_ABERRANTES), names(lacs))
  journal <- lapply(vars, function(v) {
    x      <- suppressWarnings(as.numeric(lacs[[v]]))
    code9  <- est_code_neuf(x)
    nonpos <- !is.na(x) & x <= 0
    a      <- code9 | nonpos
    if (!any(a)) return(NULL)
    data.frame(nolac    = as.character(lacs$nolac[a]),
               ue       = if ("ue_min" %in% names(lacs)) as.character(lacs$ue_min[a])
                          else NA_character_,
               variable = v, valeur = x[a],
               motif    = ifelse(code9[a], "code", "nulle ou négative"),
               stringsAsFactors = FALSE)
  })
  for (v in vars) {
    x <- suppressWarnings(as.numeric(lacs[[v]]))
    x[est_code_neuf(x) | (!is.na(x) & x <= 0)] <- NA_real_
    lacs[[v]] <- x
  }
  journal <- Filter(Negate(is.null), journal)
  list(lacs = lacs, aberrants = if (length(journal) > 0) do.call(rbind, journal) else vide)
}

dedup_lacs_par_ue <- function(df_lacs) {
  if (!("nolac" %in% names(df_lacs))) return(df_lacs)
  df <- df_lacs %>% dplyr::filter(!is.na(nolac))
  if (!("ue_min" %in% names(df))) df$ue_min <- rep(NA_character_, nrow(df))

  suffixe <- toupper(trimws(sub(".*-", "", df$ue_min)))
  df$.rang_ue <- dplyr::case_when(
    suffixe == "IPE" ~ 1L,
    suffixe == "OG"  ~ 2L,
    TRUE             ~ 3L
  )

  cols_val   <- setdiff(names(df), c("nolac", "ue_min", ".rang_ue"))
  cols_suivi <- intersect(VARIABLES_UE_SUIVIES, cols_val)
  # Première valeur non manquante (x[NA] renvoie un NA du bon type)
  premiere <- function(x) x[which(!is.na(x))[1]]

  df <- df %>% dplyr::arrange(nolac, .rang_ue)

  # UE d'origine de chaque variable suivie — calculée AVANT le résumé des
  # valeurs, pendant que ue_min et les variables sont encore des vecteurs
  src <- df %>%
    dplyr::group_by(nolac) %>%
    dplyr::summarise(dplyr::across(dplyr::all_of(cols_suivi),
                                   ~ ue_min[which(!is.na(.x))[1]],
                                   .names = "{.col}_ue"),
                     .groups = "drop")

  df %>%
    dplyr::group_by(nolac) %>%
    dplyr::summarise(ue_min = dplyr::first(ue_min),
                     dplyr::across(dplyr::all_of(cols_val), premiere),
                     .groups = "drop") %>%
    dplyr::left_join(src, by = "nolac")
}

# =============================================================================
# SÉLECTION DES STATIONS — règle « station la plus profonde » (révision 2026-09 v2)
# =============================================================================
# Quand plusieurs stations ont été échantillonnées le même jour (ou dans le
# même inventaire), on ne fait PLUS de moyenne entre stations : on retient la
# station la plus « valide », soit la plus PROFONDE (plus grande profondeur
# lue dans l'onglet Profil). Justification : la station profonde est
# habituellement la station principale du lac ; c'est la seule qui décrit
# toute la colonne d'eau (stratification, thermocline, oxygène en profondeur),
# alors qu'une moyenne mélangerait des profils de bassins différents (une
# station peu profonde tire la thermocline vers le haut, par exemple).
# Égalité de profondeur : la station qui a le plus de lectures.
# Hypothèse à garder en tête : la station la plus profonde n'est pas
# forcément représentative d'un lac à plusieurs bassins distincts.

#' Clé de station comparable entre onglets (« 3 », « 3.0 » et « 03 » -> « 3 »)
cle_station <- function(x) {
  n <- suppressWarnings(as.numeric(as.character(x)))
  ifelse(is.na(n), trimws(as.character(x)), as.character(n))
}

#' Station la plus profonde d'un ensemble de lectures de profil.
#' @param d  lectures (colonnes station, prof_mes) d'une même date/inventaire
#' @return list(station = clé retenue ou NA si pas de colonne station,
#'   prof = profondeur max de cette station, n_stations = nb de stations)
station_la_plus_profonde <- function(d) {
  if (!("station" %in% names(d)) || all(is.na(d$station)))
    return(list(station = NA_character_,
                prof = suppressWarnings(max(d$prof_mes, na.rm = TRUE)), n_stations = 1L))
  st <- d %>%
    dplyr::filter(!is.na(prof_mes)) %>%
    dplyr::mutate(station_cle = cle_station(station)) %>%
    dplyr::group_by(station_cle) %>%
    dplyr::summarise(prof = max(prof_mes), n_lect = dplyr::n(), .groups = "drop") %>%
    dplyr::arrange(dplyr::desc(prof), dplyr::desc(n_lect))
  if (nrow(st) == 0) return(list(station = NA_character_, prof = NA_real_, n_stations = 0L))
  list(station = st$station_cle[1], prof = st$prof[1], n_stations = nrow(st))
}

#' Paramètre de l'onglet Profil lu près de 5 m (pH, conductivité).
#'
#' Règle confirmée (2026-09 v2) : profil le plus RÉCENT du lac ; parmi les
#' stations de cette date qui ont une lecture du paramètre, la PLUS PROFONDE ;
#' dans cette station, la lecture la plus proche de 5 m (aucune tolérance :
#' un lac de moins de 5 m donne sa lecture la plus profonde) — une seule
#' lecture, aucune moyenne. Si deux lectures sont à égale distance de 5 m
#' (ex. 4 m et 6 m), la moins profonde est retenue (plus proche de
#' l'épilimnion échantillonné en surface).
#'
#' @param df_lac lignes de l'onglet Profil pour UN lac
#' @param col    "ph" ou "cond"
#' @return list(valeur, date (Date), prof (m), station, n_stations)
PROF_CIBLE_PH <- 5
extraire_profil_5m <- function(df_lac, col, prof_cible = PROF_CIBLE_PH) {
  vide <- list(valeur = NA_real_, date = as.Date(NA), prof = NA_real_,
               station = NA_character_, n_stations = 0L)
  if (is.null(df_lac) || nrow(df_lac) == 0 ||
      !all(c(col, "prof_mes") %in% names(df_lac))) return(vide)
  d <- df_lac[!is.na(df_lac[[col]]) & !is.na(df_lac$prof_mes), ]
  if (nrow(d) == 0) return(vide)
  if (!("date" %in% names(d))) d$date <- rep(as.Date(NA), nrow(d))

  # Profil le plus récent (lectures sans date : seulement si aucune n'est datée)
  if (any(!is.na(d$date))) d <- d[!is.na(d$date) & d$date == max(d$date, na.rm = TRUE), ]

  st <- station_la_plus_profonde(d)
  if (!is.na(st$station)) d <- d[cle_station(d$station) == st$station, ]

  d <- d[order(abs(d$prof_mes - prof_cible), d$prof_mes), ]
  list(valeur     = round(d[[col]][1], 2),
       date       = d$date[1],
       prof       = d$prof_mes[1],
       station    = st$station,
       n_stations = st$n_stations)
}

#' Texte de provenance d'une lecture de profil (sous le champ)
texte_profil_5m <- function(x) {
  paste0(if (!is.na(x$date)) format(x$date, "%Y-%m-%d") else "date inconnue",
         ", à ", formatC(x$prof, format = "f", digits = 1, decimal.mark = ","), " m",
         if (!is.na(x$station)) paste0(" (station ", x$station, ")") else "")
}

#' Pivoter l'onglet Parametre (format long) : un scalaire par (nolac, code),
#' en retenant le résultat de la date la plus récente.
#'
#' Plusieurs stations à cette date (révision 2026-09 v2) : l'onglet Parametre
#' n'a pas de profondeur ; on retient la station la plus profonde d'après
#' l'onglet Profil À LA MÊME DATE (numéros de station appariés). Si aucune
#' des stations n'a de profil ce jour-là, la profondeur est inconnue et on
#' revient à la moyenne des stations (signalée sous le champ).
#'
#' @param profil onglet Profil déjà normalisé (facultatif)
#' @return data.frame(nolac, code_param, resultat, date, n_mesures, station,
#'   prof_station, methode) ou NULL si colonnes manquantes
pivoter_parametre <- function(df_param, profil = NULL) {
  req_cols <- c("nolac", "code_param", "resultat")
  if (!all(req_cols %in% names(df_param))) return(NULL)

  df_param$resultat   <- suppressWarnings(as.numeric(df_param$resultat))
  df_param$code_param <- toupper(trimws(df_param$code_param))
  df_param$date <- if ("date" %in% names(df_param)) {
    convertir_date_excel(df_param$date)
  } else {
    as.Date(rep(NA_real_, nrow(df_param)), origin = "1970-01-01")
  }
  a_station <- "station" %in% names(df_param) && any(!is.na(df_param$station))
  df_param$station_cle <- if (a_station) cle_station(df_param$station)
                          else rep(NA_character_, nrow(df_param))

  # Date la plus récente par (lac, paramètre). Mesures sans date : utilisées
  # seulement si aucune mesure datée n'existe pour ce lac et ce paramètre.
  df <- df_param %>%
    dplyr::filter(!is.na(nolac), !is.na(code_param), !is.na(resultat)) %>%
    dplyr::group_by(nolac, code_param) %>%
    dplyr::filter(if (all(is.na(date))) TRUE
                  else !is.na(date) & date == max(date, na.rm = TRUE)) %>%
    dplyr::ungroup()

  # Profondeur de chaque station, par lac et par date, depuis l'onglet Profil
  a_prof <- a_station && !is.null(profil) &&
            all(c("nolac", "date", "station", "prof_mes") %in% names(profil))
  if (a_prof) {
    prof_st <- profil %>%
      dplyr::filter(!is.na(nolac), !is.na(date), !is.na(station), !is.na(prof_mes)) %>%
      dplyr::mutate(station_cle = cle_station(station)) %>%
      dplyr::group_by(nolac, date, station_cle) %>%
      dplyr::summarise(prof_station = max(prof_mes), n_lect = dplyr::n(), .groups = "drop")
    df <- dplyr::left_join(df, prof_st, by = c("nolac", "date", "station_cle"))
  } else {
    df$prof_station <- rep(NA_real_, nrow(df))
    df$n_lect       <- rep(NA_integer_, nrow(df))
  }

  df %>%
    dplyr::group_by(nolac, code_param) %>%
    dplyr::mutate(n_st = dplyr::n(), prof_connue = any(!is.na(prof_station))) %>%
    # NA en dernier : la première ligne est la station la plus profonde
    dplyr::arrange(dplyr::desc(prof_station), dplyr::desc(n_lect), .by_group = TRUE) %>%
    dplyr::summarise(
      methode      = if (dplyr::first(n_st) == 1) "unique"
                     else if (dplyr::first(prof_connue)) "station_profonde" else "moyenne",
      resultat     = if (methode == "moyenne") round(mean(resultat), 2) else dplyr::first(resultat),
      date         = dplyr::first(date),
      n_mesures    = dplyr::first(n_st),
      station      = if (methode == "station_profonde") dplyr::first(station_cle) else NA_character_,
      prof_station = if (methode == "station_profonde") dplyr::first(prof_station) else NA_real_,
      .groups      = "drop") %>%
    dplyr::select(nolac, code_param, resultat, date, n_mesures, station, prof_station, methode)
}

#' Extraire la valeur pivotée d'un paramètre pour un lac donné (ex. "CD", "TR")
#' @return  valeur numérique ou NA_real_ si absente
extraire_param <- function(df_param_pivot, nolac_val, code) {
  if (is.null(df_param_pivot) || length(nolac_val) != 1L || is.na(nolac_val))
    return(NA_real_)
  # Comparaison sur clé normalisée des deux côtés (normaliser_nolac() est
  # idempotente) : robuste aux zéros non significatifs ET aux identifiants
  # alphanumériques (C0762, 04301B07...).
  cle   <- normaliser_nolac(nolac_val)
  ligne <- df_param_pivot[normaliser_nolac(df_param_pivot$nolac) == cle &
                          df_param_pivot$code_param == code, ]
  if (nrow(ligne) == 0) return(NA_real_)
  ligne$resultat[1]
}

#' Date de la mesure retenue par extraire_param() (la plus récente), en texte
#' « aaaa-mm-jj » — affichée sous le champ pour situer la valeur dans le temps.
#' @return  chaîne, ou NA_character_ si absente
extraire_param_date <- function(df_param_pivot, nolac_val, code) {
  if (is.null(df_param_pivot) || length(nolac_val) != 1L || is.na(nolac_val) ||
      !("date" %in% names(df_param_pivot)))
    return(NA_character_)
  cle   <- normaliser_nolac(nolac_val)
  ligne <- df_param_pivot[normaliser_nolac(df_param_pivot$nolac) == cle &
                          df_param_pivot$code_param == code, ]
  if (nrow(ligne) == 0 || is.na(ligne$date[1])) return(NA_character_)
  n   <- if ("n_mesures" %in% names(ligne)) ligne$n_mesures[1] else 1L
  met <- if ("methode" %in% names(ligne)) ligne$methode[1] else NA_character_
  paste0(format(as.Date(ligne$date[1]), "%Y-%m-%d"),
         if (identical(met, "station_profonde"))
           paste0(" (station ", ligne$station[1], ")")
         else if (!is.na(n) && n > 1)
           paste0(" (moy. de ", n, " stations)")
         else "")
}


# =============================================================================
# MODÈLES DE CALCUL
# =============================================================================

# -----------------------------------------------------------------------------
# Lester et coll. 2021 — Touladi (Salvelinus namaycush)
#
# Chaîne de calcul :
#   1. Morphométrie & habitat  → DR, Dth, pVhy, pVeb, S_habitat
#   2. Biologie                → Winf
#   3. Biomasse cible (Bmsy)   → B_rms  [kg/ha]
#   4. Mortalité naturelle     → M      [/an]
#   5. Quota MSY               → MSY = B_rms × M  [kg/ha/an]
#
# Références : Lester et al. 2021 (éq. 33, App. 2) + app.R SANA existante
# -----------------------------------------------------------------------------
#' @param A     Superficie (ha)
#' @param Dmax  Profondeur maximale (m)
#' @param Dmn   Profondeur moyenne (m)
#' @param T_air   Température moyenne de l'air (°C)
#' @param Linf    Longueur asymptotique (mm) — utiliser resolve_linf() en amont
#' @param Dth_obs Profondeur de thermocline observée (m) — NA → formule Shuter
calc_lester_touladi <- function(A, Dmax, Dmn, T_air, Linf, Dth_obs = NA) {

  # Garde : profondeur moyenne manquante ou incohérente (>= prof. max).
  # On ne fabrique JAMAIS une valeur de repli ici — le modèle est simplement
  # inapplicable (voir model_availability() pour le message affiché à
  # l'utilisateur ; le rejet est signalé, pas masqué par une valeur inventée).
  if (is.na(Dmn) || is.na(Dmax) || Dmn <= 0 || Dmax <= 0 || Dmn >= Dmax) return(NULL)

  # --- 1. Morphométrie et habitat -------------------------------------------
  DR <- Dmax / Dmn

  # Profondeur de thermocline : observée si disponible, sinon formule Shuter
  if (is.finite(Dth_obs) && Dth_obs > 0 && Dth_obs < Dmax) {
    Dth        <- Dth_obs
    Dth_source <- "observé"
  } else {
    Dth        <- 3.26 * (A^0.109) * (Dmn^0.213) * exp(-0.0263 * T_air)
    Dth_source <- "théorique (Shuter)"
  }
  term_geo  <- max(1e-9, 1 - (Dth / Dmax))
  pVhy      <- term_geo^DR          # volume sous la thermocline (éq. 35)
  pAhy      <- term_geo^(DR - 1)    # superficie sous la thermocline (éq. 34)
  # Volume épibenthique par identité géométrique (éq. 36) : c'est la version
  # qui reproduit le tableau 3 de Lester et sous-tend le coefficient 8,47.
  # L'éq. 6b (exp(-4,63 × pVhy)) était une approximation empirique.
  pVeb      <- min(1, max(0, 1 - pVhy - pAhy * DR * (Dth / Dmax)))
  S_habitat <- 1 / (1 + exp(2.47 + 0.386 * T_air - 16.8 * pVhy))

  # --- 2. Biologie -----------------------------------------------------------
  # Linf en mm de LONGUEUR À LA FOURCHE (voir resolve_linf) ; W∞ en kg.
  Winf <- (Linf / 451)^3.2          # poids asymptotique (kg)

  # --- 3. Biomasse cible au RMS (Bmsy) --------------------------------------
  B_rms <- (8.47 * Dmn * pVeb * S_habitat) / (Winf^1.33)   # kg/ha

  # --- 4. Mortalité naturelle -----------------------------------------------
  # M = 91.8 × e^(0.021×T_air + 0.0004×T_air²) / Linf^0.96
  # T = température moyenne de l'air (°C) — source : Lester et al. 2021, éq. 5
  M <- 91.8 * exp(0.021 * T_air + 0.0004 * T_air^2) / (Linf^0.96)

  # --- 5. Rendement maximal soutenu (MSY = quota) ---------------------------
  MSY <- B_rms * M     # kg/ha/an

  # Garde : valeurs non-finies (ex. Linf → 0 ou lac infime) → modèle inapplicable
  if (!is.finite(B_rms) || !is.finite(MSY)) return(NULL)

  list(
    rendement_ha = MSY,
    B_rms        = B_rms,
    M            = M,
    Dth          = Dth,
    Dth_source   = Dth_source,
    pVhy         = pVhy,
    pAhy         = pAhy,
    pVeb         = pVeb,
    S_habitat    = S_habitat,
    Winf         = Winf,
    note         = "",
    avertissement = avertissement_lester(A, T_air)
  )
}

#' Mise en garde de plage pour Lester et coll. (2021) — étape 3, 2026-12-15.
#' Le modèle a été construit avec des lacs de 50 ha et plus, et calibré sur
#' des lacs dont la T° moyenne de l'air va de -5,2 à +9,4 °C (voir
#' LESTER_SUP_MIN_HA, LESTER_TAIR_PLAGE). Hors de ces plages, la valeur est
#' extrapolée. Le SENS de l'erreur n'est pas connu : sous 50 ha, la longueur
#' asymptotique prédite par la superficie (éq. 1) est petite, ce qui fait
#' monter B_rms et M, mais une longueur mesurée sur les spécimens du lac ou un
#' habitat limitant peuvent compenser. Le message ne dit donc pas
#' « surestimé ».
#' @return "" si le lac est dans les plages
avertissement_lester <- function(A, T_air) {
  msg <- c(
    if (!is.na(A) && A < LESTER_SUP_MIN_HA)
      paste0("superficie sous ", LESTER_SUP_MIN_HA, " ha, plus petite que les lacs ",
             "utilisés par Lester et coll. (2021) : valeur extrapolée"),
    if (!is.na(T_air) && (T_air < LESTER_TAIR_PLAGE[1] || T_air > LESTER_TAIR_PLAGE[2]))
      paste0("T° de l'air hors de la plage de calibration (", fmt_nb(LESTER_TAIR_PLAGE[1], 1),
             " à +", fmt_nb(LESTER_TAIR_PLAGE[2], 1), " °C) : valeur extrapolée"))
  if (length(msg) == 0) return("")
  out <- paste(msg, collapse = " ; ")
  paste0(toupper(substr(out, 1, 1)), substring(out, 2))
}


# -----------------------------------------------------------------------------
# Shuter et al. 1998 — Touladi (Salvelinus namaycush)
#
# Équation réduite calibrée à partir du modèle complet de Shuter 1998,
# intégrant les effets conjoints de la superficie et du TDS.
# Validée contre l'éq. 6 du papier (accord à ~1% à TDS = 32 mg/L).
#
# Source : équation institutionnelle MRNF dérivée du modèle Shuter et al.
#   (1998) Can. J. Fish. Aquat. Sci. 55:2161–2177
# Plage de validité : A = 25–450 000 ha ; TDS = 15–180 mg/L
#
# @param A    Superficie (ha)
# @param TDS  Total Dissolved Solids (mg/L) — depuis conductivite_vers_tds()
calc_shuter_1998 <- function(A, TDS) {

  # Avertissement si hors plage de calibration
  note <- ""
  if (TDS < 15 || TDS > 180)
    note <- paste0("SDT (", round(TDS, 1), " mg/L) hors plage 15–180 mg/L")
  if (A < 25 || A > 450000)
    note <- paste0(note, if (nchar(note) > 0) " | " else "",
                   "Superficie hors plage 25–450 000 ha")

  MSY <- 10^(0.594
             - 0.239 * log10(A)
             - 0.066 * log10(TDS)
             + 0.046 * log10(A) * log10(TDS))

  list(rendement_ha = MSY, note = note)
}


# -----------------------------------------------------------------------------
# IME — Ryder 1965 + OMNR 1982 — Touladi (Salvelinus namaycush)
#
# Étape 1 (Ryder 1965) : rendement total toutes espèces via l'indice
#   morphoédaphique (MEI = TDS / Dmn), formule puissance k = 1.4, b = 0.45.
# Étape 2 (OMNR 1982)  : part Touladi = 25 % du rendement total
#   (fourchette typique 16–33 % selon la communauté).
#
# Références :
#   Ryder 1965 — A method for estimating the potential fish production
#     of north-temperate lakes. Trans. Am. Fish. Soc. 94:214–218.
#   OMNR 1982  — Partitioning yields estimated from the morphoedaphic
#     index into individual species yields. Report of SPOF.
#
# @param TDS  Solides dissous totaux (mg/L) — depuis conductivite_vers_tds()
# @param Dmn  Profondeur moyenne (m)
# -----------------------------------------------------------------------------
calc_ime_ryder <- function(TDS, Dmn, partition = 0.25) {

  MEI       <- TDS / Dmn              # mg·L⁻¹·m⁻¹
  MSY_total <- 1.4 * MEI^0.45         # rendement total toutes espèces (kg/ha/an)

  if (is.na(partition)) {
    MSY  <- MSY_total                 # partition à déterminer → rendement IME total
    note <- "Partition par espèce à déterminer — rendement IME total affiché"
  } else {
    MSY  <- MSY_total * partition     # part de l'espèce — OMNR 1982
    note <- if (MEI > 10)
      paste0("IME élevé (", round(MEI, 1), ") — lac atypique") else ""
  }

  list(rendement_ha = MSY, MEI = round(MEI, 3),
       MSY_total = round(MSY_total, 3), partition = partition, note = note)
}


# -----------------------------------------------------------------------------
# Lester et al. 2002 (éq. 6 / 14) — Doré jaune (Sander vitreus)
#
# Chaîne : forme du bassin (éq. A1/A3) → zone épibenthique si lac stratifié
#   (éq. A4/A5) → proportion du lac au-dessus du thermocline (éq. A6) →
#   Secchi relatif (éq. 8) → habitat thermo-optique TOHA (éq. 13, forme gamma
#   non normalisée) → rendement maximal soutenu (éq. 14).
#
# Thermocline : observée (Dth_obs, partagée avec le Touladi) si valide, sinon
#   repli théorique (éq. A9 — Shuter et al. 1983, formule identique à celle
#   déjà utilisée pour le Touladi) si T_air est fourni, sinon le lac est
#   traité comme NON STRATIFIÉ (TOHA = habitat optique complet, cf. texte
#   principal : « when there is no thermocline, TOHA is same as OHA »).
#   T_air n'intervient donc qu'en aide au repli — jamais un intrant bloquant.
#
# Validé numériquement contre le lac Balsam (Tableau 1, Lester et al. 2002),
#   thermocline observée = 9,9 m :
#   s ≈ 1,008 | z_E ≈ 4,15 m (obs. 4,2) | s' ≈ 1,348 (obs. 1,35) |
#   P_T ≈ 0,886 (obs. 0,89) | z_rel ≈ 0,491 (obs. 0,49) | MSY ≈ 1,44 kg/ha.
#
# CORRECTIF (voir échange du 2026-07-xx) : la formule de P_T (éq. A6) a été
#   corrigée de 1-(1-u)^(2s) à 1-(1-u^s)^2 — les deux formes donnaient un
#   résultat presque identique sur Balsam (0,886 vs 0,889, indiscernable à
#   2 décimales : les deux arrondissent à 0,89) mais divergeaient fortement
#   sur un lac de forme plus plate (s ≈ 0,53), où seule la version corrigée
#   reproduit un calcul de référence externe (0,776 attendu vs 0,309 avec
#   l'ancienne formule — facteur ~2,5x sur le rendement final). Toute la
#   géométrie stratifiée/épibenthique (éq. A4/A5/A9) restait correcte ;
#   seul P_T était en cause.
#
# Référence : Lester, Ryan, Kushneriuk, Dextrase, Rawson (2002) — The Effect
#   of Water Clarity on Walleye Habitat and Yield. Percid Community Synthesis,
#   OMNR.
#
# @param A        Superficie (ha)
# @param Dmax     Profondeur maximale (m)
# @param Dmn      Profondeur moyenne (m)
# @param TDS      Solides dissous totaux (mg/L)
# @param G        Degrés-jours (base 5 °C) / 1000
# @param z_sec    Profondeur de Secchi (m)
# @param Dth_obs  Profondeur de thermocline observée (m) — NA → repli théorique / non stratifié
# @param T_air_repli Température moyenne de l'air (°C) — utilisée seulement pour le
#   repli théorique de la thermocline (éq. A9). Intrant distinct de « T_air »
#   (B2, 2026-09-29) : intrant_valide() ne l'exige que faute de thermocline
#   observée. Avant, l'intrant « T_air » rendait le modèle indisponible sans
#   T° de l'air, même avec une thermocline observée.
calc_lester_dore <- function(A, Dmax, Dmn, TDS, G, z_sec, Dth_obs = NA, T_air_repli = NA) {
  T_air <- T_air_repli

  # Garde : morphométrie et intrants de base — jamais fabriqués, modèle
  # simplement inapplicable si l'un d'eux est absent ou incohérent.
  if (is.na(Dmn) || is.na(Dmax) || Dmn <= 0 || Dmax <= 0 || Dmn >= Dmax) return(NULL)
  if (is.na(TDS) || TDS <= 0 || is.na(G) || G <= 0 || is.na(z_sec) || z_sec <= 0) return(NULL)

  # --- 1. Forme du bassin du lac (éq. A1/A3) --------------------------------
  r <- Dmn / Dmax
  s <- (3 * r + sqrt(r^2 + 8 * r)) / (4 * (1 - r))
  if (!is.finite(s) || s <= 0) return(NULL)

  # --- 2. Thermocline : observée > théorique (éq. A9) > non stratifié -------
  Dth <- NA_real_; Dth_source <- "aucune (non stratifié)"; stratifie <- FALSE
  if (is.finite(Dth_obs) && Dth_obs > 0 && Dth_obs < Dmax) {
    Dth <- Dth_obs; Dth_source <- "observé"; stratifie <- TRUE
  } else if (is.finite(T_air)) {
    Dth_theo <- 3.26 * (A^0.109) * (Dmn^0.213) * exp(-0.0263 * T_air)
    if (is.finite(Dth_theo) && Dth_theo > 0 && Dth_theo < Dmax) {
      Dth <- Dth_theo; Dth_source <- "théorique (Shuter et coll. 1983)"; stratifie <- TRUE
    }
  }

  # --- 3. Forme + profondeur de la zone épibenthique (éq. A4/A5), si stratifié ---
  if (stratifie) {
    u  <- Dth / Dmax
    zE <- Dth * (1 - 2 / ((s + 1) * (2 - u)) + (u^s) / ((2 * s + 1) * (2 - u)))  # éq. A5
    if (!is.finite(zE) || zE <= 0 || zE >= Dth) return(NULL)
    r2    <- zE / Dth
    s_eff <- (3 * r2 + sqrt(r2^2 + 8 * r2)) / (4 * (1 - r2))                     # éq. A4
    if (!is.finite(s_eff) || s_eff <= 0) return(NULL)
    z_max_eff <- Dth
    P_T       <- 1 - (1 - u^s)^2                                                # éq. A6 (corrigée — voir note)
  } else {
    s_eff     <- s
    z_max_eff <- Dmax
    P_T       <- 1
  }

  # --- 4. Secchi relatif (éq. 8) et TOHA (éq. 13, forme gamma non normalisée) ---
  z_rel <- z_sec / (z_max_eff * (1 - exp(-s_eff)))
  if (!is.finite(z_rel) || z_rel <= 0) return(NULL)
  P_TOHA <- P_T * z_rel * exp(-z_rel / 0.27)          # b6 = 0,27 (Secchi relatif optimal)

  # --- 5. Rendement maximal soutenu (éq. 14) --------------------------------
  MSY <- 0.97 * P_TOHA * (TDS^0.52) * (G^1.30)
  if (!is.finite(MSY)) return(NULL)

  list(
    rendement_ha   = MSY,
    P_TOHA         = round(P_TOHA, 4),
    P_T            = round(P_T, 3),
    z_rel          = round(z_rel, 3),
    s              = round(s, 3),
    s_epibenthique = round(s_eff, 3),
    Dth            = round(Dth, 2),
    Dth_source     = Dth_source,
    stratifie      = stratifie,
    note           = if (!stratifie)
      "Aucune thermocline disponible — lac traité comme non stratifié (TOHA = habitat optique complet)."
      else ""
  )
}


# -----------------------------------------------------------------------------
# Valin 1995 — Doré jaune (Saguenay–Lac-Saint-Jean)
#
# Rendement = 0,66 × IME^0,466 × 32 % (partition Doré, identique à OMNR 1982
#   mais référence distincte de M1/IME — coïncidence du partage de partition,
#   pas une fusion des deux modèles).
# Conductivité réputée déjà corrigée à 25 °C (pas de restandardisation ici —
#   décision validée ; contrairement à la formule brute du document original).
# Aucune réduction physico-chimique ou par espèces présentes (celles-ci sont
#   propres à l'Omble de fontaine dans le document source).
#
# Repli explicite (jamais silencieux) : si la conductivité ET la profondeur
#   moyenne manquent, rendement de base = 0,60 kg/ha, applicable uniquement
#   aux lacs ≥ 20 ha (sinon, le modèle est simplement indisponible).
#
# @param TDS_optionnel  Solides dissous totaux (mg/L), NA si inconnus
# @param Dmn_optionnel  Profondeur moyenne (m), NA si inconnue
# @param A_optionnel    Superficie (ha) — utilisée seulement pour le repli (seuil 20 ha)
# @param Dmax_optionnel Profondeur maximale (m) — contrôle de cohérence seulement
calc_valin_dore <- function(TDS_optionnel, Dmn_optionnel, A_optionnel, Dmax_optionnel = NA) {
  # Intrants « _optionnel » (B4, 2026-09-29) : avec des intrants bloquants
  # (TDS, Dmn, A), le modèle était déclaré indisponible dès qu'une donnée
  # manquait, et le repli documenté de 0,60 kg/ha ne s'exécutait jamais.
  TDS <- TDS_optionnel; Dmn <- Dmn_optionnel; A <- A_optionnel
  tds_ok <- !is.na(TDS) && TDS > 0
  dmn_ok <- !is.na(Dmn) && Dmn > 0

  # Profondeur moyenne incohérente : rejetée, jamais traitée comme « inconnue »
  if (dmn_ok && !is.na(Dmax_optionnel) && Dmn >= Dmax_optionnel)
    return(list(rendement_ha = NA_real_, IME = NA_real_,
                note = "Prof. moyenne ≥ prof. max — donnée à corriger, modèle indisponible."))

  if (tds_ok && dmn_ok) {
    IME <- TDS / Dmn
    MSY <- 0.66 * IME^0.466 * 0.32
    return(list(rendement_ha = MSY, IME = round(IME, 3), note = ""))
  }

  # Repli : le document (Valin et Vaillancourt, p. 4) le prévoit « en absence
  # de donnée sur la conductivité ET la profondeur moyenne », pour les lacs de
  # 20 ha et plus seulement (décision 2026-09-29 : les deux doivent manquer).
  if (!tds_ok && !dmn_ok) {
    if (is.na(A) || A < 20)
      return(list(rendement_ha = NA_real_, IME = NA_real_,
                  note = "Conductivité et prof. moyenne manquantes — repli de 0,60 kg/ha réservé aux lacs de 20 ha et plus."))
    return(list(
      rendement_ha = 0.60,
      IME          = NA_real_,
      note         = "Valeur de base (repli) — conductivité et profondeur moyenne manquantes."
    ))
  }

  list(rendement_ha = NA_real_, IME = NA_real_,
       note = paste0(if (!tds_ok) "Conductivité manquante" else "Prof. moyenne manquante",
                     " — le repli de 0,60 kg/ha ne s'applique que si les deux manquent."))
}


# -----------------------------------------------------------------------------
# Valin 1995 -- Touladi (Salvelinus namaycush)
#
# Meme derivation Valin que calc_valin_dore() (coefficients IME reajustes
# 0,66 / 0,466, au lieu des 1,4 / 0,45 du IME/Ryder generique), mais avec la
# partition Touladi (25 %, OMNR 1982) plutot que celle du Dore (32 %).
# Rendement = 0,66 x IME^0,466 x 25 %.
#
# Cle de registre nommee "touladi_valin" (et non "valin") pour eviter toute
# correspondance partielle avec la cle "valin" du Dore via l'operateur $
# (meme categorie de bug que celui corrige pour Omble en 2026-07) et pour ne
# pas reutiliser l'infobulle/note du Dore, qui mentionne "part Dore (32 %)"
# et un repli a 0,60 kg/ha propres a ce modele-la.
#
# AUCUN repli sourcE pour le Touladi (contrairement au Dore) : le document
# source (Valin_et_Vaillancourt.pdf, section Touladi) ne documente pas de
# valeur de repli pour donnee insuffisante -- modele simplement indisponible
# dans ce cas, pas de valeur fabriquee.
#
# @param TDS  Solides dissous totaux (mg/L)
# @param Dmn  Profondeur moyenne (m)
calc_valin_touladi <- function(TDS, Dmn) {
  if (is.na(TDS) || TDS <= 0 || is.na(Dmn) || Dmn <= 0) return(NULL)

  IME <- TDS / Dmn
  MSY <- 0.66 * IME^0.466 * 0.25

  list(rendement_ha = MSY, IME = round(IME, 3), note = "")
}


# -----------------------------------------------------------------------------
# Table de rendement Omble de fontaine < 40 ha (Houde 1982, adaptation
# Archambault 1988/2009) -- Evaluation_PotentielPeche_2009_V2_Archambault.pdf,
# section 1.1.a. Rendement en kg/ha/an, superficie en ha (1 a 40).
# -----------------------------------------------------------------------------
TABLE_ARCHAMBAULT_SAFO <- data.frame(
  superficie_ha = 1:40,
  allopatrie = c(6.00, 6.50, 6.33, 6.25, 6.20, 6.17, 6.14, 6.13, 6.11, 6.00,
                 6.00, 5.92, 5.92, 5.86, 5.80, 5.75, 5.71, 5.67, 5.63, 5.60,
                 5.57, 5.50, 5.48, 5.46, 5.40, 5.38, 5.33, 5.29, 5.28, 5.23,
                 5.19, 5.16, 5.12, 5.09, 5.03, 5.00, 4.97, 4.92, 4.90, 5.58),
  semotilus  = c(4.00, 4.00, 3.67, 3.75, 3.80, 3.67, 3.71, 3.63, 3.67, 3.60,
                 3.64, 3.58, 3.54, 3.50, 3.47, 3.44, 3.41, 3.39, 3.37, 3.35,
                 3.33, 3.32, 3.30, 3.29, 3.24, 3.23, 3.19, 3.18, 3.17, 3.13,
                 3.13, 3.09, 3.06, 3.06, 3.03, 3.00, 2.97, 2.95, 2.95, 3.35),
  catostomus = c(2.00, 2.50, 2.67, 2.50, 2.40, 2.50, 2.43, 2.50, 2.44, 2.40,
                 2.36, 2.33, 2.38, 2.36, 2.33, 2.31, 2.29, 2.28, 2.26, 2.25,
                 2.24, 2.18, 2.17, 2.17, 2.16, 2.15, 2.15, 2.11, 2.10, 2.10,
                 2.06, 2.06, 2.06, 2.03, 2.00, 2.00, 2.00, 1.97, 1.95, 2.23)
)


# -----------------------------------------------------------------------------
# Vezina 1978 -- Omble de fontaine (Salvelinus fontinalis)
#
# Regression puissance-exponentielle du rendement optimal en fonction de la
# seule profondeur moyenne (83 lacs, parc des Laurentides + reserves de
# Portneuf, Mastigouche, St-Maurice). Exposant confirme par ajustement
# numerique contre la table officielle (Annexe 1, methode Valin) -- ecart
# residuel max 0.03 kg/ha sur 240 valeurs (valide avec le collegue -- juillet 2026).
#
# log10(Rendement, lbs/acre) = 0.73766 * (Dmn_pi)^0.2293 * (0.95632)^Dmn_pi
# Rendement (kg/ha) = 10^(ce log) * 1.120851
# Dmn_pi = Dmn_m * 3.2808
#
# Non valide sous ~2 m de profondeur moyenne (table source marque "NON
# VALABLE" a 1 m).
#
# @param Dmn_seule Profondeur moyenne (m). Nom d'intrant « Dmn_seule » (B8,
#   2026-09-29) : contrairement à « Dmn », il n'exige pas la profondeur maximale,
#   que la formule n'utilise pas (voir intrant_valide()).
#
# Nature de la valeur (vérifiée dans Vézina 1978, 2026-12-14) : le « rendement
# optimum » de chaque lac de l'échantillon a été déterminé à partir des
# statistiques de pêche, par l'effet de la pression de pêche sur le poids moyen
# des captures, avec une « règle de conservation » (les vrais rendements
# « pourraient être supérieurs »). C'est un rendement empirique déjà prudent,
# pas un RMS théorique : taux de 100 % (type_valeur = "rendement").
# L'exposant 0,2293 reproduit la table de Valin au centième ; Vézina et Valin
# impriment 0,2294 (écart < 0,1 % sur le rendement).
#
# Échantillon de Vézina : profondeurs moyennes de 6 à 57 pi (1,8 à 17,4 m).
# Au-delà de 17,4 m, la régression est extrapolée (avertissement V1).
VEZINA_DMN_MAX_ECHANTILLON <- 17.4   # m (57 pi)

note_extrapolation_vezina <- function(Dmn) {
  if (!is.na(Dmn) && Dmn > VEZINA_DMN_MAX_ECHANTILLON)
    paste0("prof. moyenne > ", fmt_nb(VEZINA_DMN_MAX_ECHANTILLON, 1),
           " m : extrapolation de Vézina (1978), dont l'échantillon s'arrête à 17,4 m")
  else ""
}

calc_vezina_omble <- function(Dmn_seule) {
  Dmn <- Dmn_seule
  if (is.na(Dmn) || Dmn < 2) return(NULL)

  Dmn_pi <- Dmn * 3.2808
  log_rendement_lbs_acre <- 0.73766 * (Dmn_pi^0.2293) * (0.95632^Dmn_pi)
  rendement_lbs_acre <- 10^log_rendement_lbs_acre
  MSY <- rendement_lbs_acre * 1.120851

  # Étape 3 (2026-12-15) : l'extrapolation est une mise en garde, pas une
  # information (T1) ; la note reste vide.
  list(rendement_ha = MSY, note = "", avertissement = note_extrapolation_vezina(Dmn))
}


# -----------------------------------------------------------------------------
# Classification des especes presentes (Omble) -- groupes utilises par
# Archambault, Valin/Vaillancourt et les grilles regionales.
#
# Groupements confirmes avec le collegue (2026-07) :
#   - "touladi_equiv" (salmonides predateurs, traites comme le touladi) :
#         touladi, moulac/lacmou (hybride touladi x omble), truite
#         arc-en-ciel, truite brune
#   - "cyprins"    (dit "Semotilus" dans Vezina/Archambault/Valin) :
#         mulet a cornes (Semotilus atromaculatus), mulet perle (Semotilus
#         margarita), menes (cyprinides generiques)
#   - "catostomes" (dit "Catostome"/"castotomes" dans les memes documents) :
#         meuniers (Catostomus commersonii)
#   - "epineux"    ("poissons epineux" dans Valin) : dore, perchaude, achigan
#         a petite bouche, barbotte brune -- VALIN/VAILLANCOURT UNIQUEMENT.
#         Archambault ne couvre PAS achigan/barbotte (confirme avec le
#         collegue) -- ces deux especes restent hors categorie pour ce
#         modele (voir classer_categorie_archambault()).
#   - "piscivores" : dore, brochet -- override fixe dans Archambault
#         (0,5 kg/ha/an) ; brochet seul = 100 % dans Valin (voir
#         calc_pct_reduction_valin())
#
# grp$brutes conserve la selection brute -- chaque modele peut y calculer
# lui-meme ses propres especes "non couvertes" (par difference avec ses
# propres categories), plutot que de dependre d'une liste globale unique
# qui ne refleterait pas correctement la couverture different par modele.
# -----------------------------------------------------------------------------
ESPECES_TOULADI_EQUIV_OMBLE <- c("touladi", "moulac", "arc_en_ciel", "truite_brune")
ESPECES_CYPRINS_OMBLE       <- c("mulet_cornes", "mulet_perle", "menes")
ESPECES_CATOSTOMES_OMBLE    <- c("meunier")
ESPECES_PERCHAUDE_OMBLE     <- c("perchaude")
ESPECES_EPINEUX_OMBLE       <- c("dore", "perchaude", "achigan", "barbotte")  # Valin/Vaillancourt uniquement
ESPECES_PISCIVORES_OMBLE    <- c("dore", "brochet")                          # categorie Archambault

# Especes reconnues par Archambault (pour le calcul du "non couvert" propre a ce modele)
ESPECES_COUVERTES_ARCHAMBAULT <- c(ESPECES_PISCIVORES_OMBLE, ESPECES_PERCHAUDE_OMBLE,
                                    ESPECES_CATOSTOMES_OMBLE, ESPECES_CYPRINS_OMBLE)

# Especes reconnues par Valin/Vaillancourt (pour le calcul du "non couvert" propre a ces modeles)
ESPECES_COUVERTES_VALIN <- c(ESPECES_TOULADI_EQUIV_OMBLE, ESPECES_CYPRINS_OMBLE,
                              ESPECES_CATOSTOMES_OMBLE, ESPECES_EPINEUX_OMBLE, "brochet")

especes_groupes_omble <- function(especes) {
  if (is.null(especes)) especes <- character(0)
  list(
    brutes        = especes,
    allopatrie    = ("allopatrie" %in% especes) || length(especes) == 0,
    touladi       = length(intersect(especes, ESPECES_TOULADI_EQUIV_OMBLE)) > 0,
    cyprins       = length(intersect(especes, ESPECES_CYPRINS_OMBLE))       > 0,
    catostomes    = length(intersect(especes, ESPECES_CATOSTOMES_OMBLE))    > 0,
    perchaude     = length(intersect(especes, ESPECES_PERCHAUDE_OMBLE))     > 0,
    brochet       = "brochet" %in% especes,
    epineux       = length(intersect(especes, ESPECES_EPINEUX_OMBLE))       > 0,  # Valin/Vaillancourt : dore, perchaude, achigan, barbotte
    piscivores    = length(intersect(especes, ESPECES_PISCIVORES_OMBLE))    > 0   # Archambault : dore OU brochet
  )
}

# Categorie Archambault : mutuellement exclusive, priorite descendante
# (piscivores > perchaude > catostomes > cyprins > allopatrie). Retourne
# NA si des especes sont presentes mais qu'aucune categorie connue ne
# s'applique (ex. achigan/barbotte seuls, ou touladi/moulac/truites seuls --
# non couverts par Archambault) -- le modele est alors juge indisponible,
# jamais silencieusement traite comme allopatrique.
classer_categorie_archambault <- function(grp) {
  if (grp$allopatrie)  return("allopatrie")
  if (grp$piscivores)  return("piscivores")   # -> override 0,5 kg/ha/an fixe
  if (grp$perchaude)   return("perchaude")
  if (grp$catostomes)  return("catostome")
  if (grp$cyprins)     return("semotilus")
  NA_character_
}


# -----------------------------------------------------------------------------
# Archambault 1988 / mise a jour 2009 -- Omble de fontaine
#   Source : Evaluation_PotentielPeche_2009_V2_Archambault.pdf, section 1.1
#   (remplace l'ancien document PADE 1988/1990, desormais desuet).
#
# a) < 40 ha : table exacte (Houde 1982, adaptation Archambault), interpolee
#    lineairement (approx()) entre hectares entiers 1 a 40.
# b) >= 40 ha : formule fermee, rendement de base multiplie par un pourcentage
#    selon categorie :
#      Rendement_base = 1 / (0.001711 * A + 0.1108)
#      allopatrie 100 % | semotilus 60 % | catostome 40 % | perchaude 20 %
# c) Association avec dore ou brochet (n'importe quelle superficie) :
#    rendement fixe a 0,5 kg/ha/an (remplace a et b).
#
# @param A   Superficie (ha)
# @param grp Liste de booleens -- voir especes_groupes_omble()
calc_archambault_omble <- function(A, grp) {
  if (is.na(A) || A <= 0) return(NULL)

  categorie <- classer_categorie_archambault(grp)
  if (is.na(categorie)) {
    non_couv <- setdiff(grp$brutes, c(ESPECES_COUVERTES_ARCHAMBAULT, "allopatrie"))
    return(list(
      rendement_ha = NA_real_,
      note = paste0("Combinaison d'espèces non couverte par Archambault (",
                     paste(non_couv, collapse = ", "),
                     ") — modèle indisponible, aucune valeur estimée.")
    ))
  }

  # c) Override piscivores -- prioritaire, toutes superficies
  if (categorie == "piscivores") {
    return(list(rendement_ha = 0.5, categorie = categorie,
                note = "Doré ou brochet présent : valeur fixe", avertissement = ""))
  }

  # Sous 1 ha (2026-12-15) : la table commence à 1 ha. approx() renvoyait NA
  # avec la note « Table Archambault < 40 ha », qui ne disait pas pourquoi.
  if (A < min(TABLE_ARCHAMBAULT_SAFO$superficie_ha)) {
    return(list(rendement_ha = NA_real_, categorie = categorie,
                note = paste0("Superficie sous ", min(TABLE_ARCHAMBAULT_SAFO$superficie_ha),
                              " ha, avant le début de la table d'Archambault (1 à 40 ha) : ",
                              "modèle indisponible.")))
  }

  if (A < 40) {
    col <- switch(categorie, allopatrie = "allopatrie", semotilus = "semotilus",
                  catostome = "catostomus", perchaude = NA_character_)
    if (is.na(col)) {
      # La categorie "perchaude" n'existe pas dans la table < 40 ha
      # (uniquement documentee pour le regime >= 40 ha) -- pas de reduction
      # sourcee ici, modele indisponible plutot que d'inventer une valeur.
      return(list(rendement_ha = NA_real_, categorie = categorie,
                  note = "Catégorie \"perchaude\" non documentée pour les lacs < 40 ha (Archambault) — modèle indisponible."))
    }
    y <- approx(TABLE_ARCHAMBAULT_SAFO$superficie_ha, TABLE_ARCHAMBAULT_SAFO[[col]], xout = A)$y
    return(list(rendement_ha = y, categorie = categorie,
                note = paste0("Table < 40 ha, ", categorie), avertissement = ""))
  }

  # >= 40 ha : formule fermee
  base <- 1 / (0.001711 * A + 0.1108)
  pct  <- switch(categorie, allopatrie = 1.00, semotilus = 0.60,
                 catostome = 0.40, perchaude = 0.20)
  list(rendement_ha = base * pct, categorie = categorie,
       note = paste0("Formule \u2265 40 ha, ", categorie, " (", pct * 100, " % du rendement de base)"),
       avertissement = "")
}


# -----------------------------------------------------------------------------
# Pourcentage a soustraire du rendement de base -- especes presentes
# (methode Valin 1998, table p.1). Priorite descendante : le premier cas
# applicable (le plus severe) l'emporte -- reproduit l'ordre du document.
#
# NOTE (mise a jour 2026-09-29) : les lignes impliquant "touladi" (75 %/90 %)
# se declenchent maintenant -- touladi, moulac/lacmou et truites sont des cases
# du formulaire Omble (groupe touladi_equiv, voir especes_groupes_omble()).
#
# Retourne NA si des especes sont presentes mais qu'aucune combinaison
# documentee ne s'applique (ex. dore seul, sans menes/catostomes) --
# le modele est alors juge indisponible plutot que de fabriquer un %.
# Conversion du profil d'oxygene en % de reduction (methode Valin 1998, p.2).
#   Lacs de profondeur max <= 10 m : % = (m sous 5 ppm O2) / (profondeur max)
#   Lacs de profondeur max >  10 m : % = 10 % * (m sous 5 ppm O2 dans les 10
#     premiers metres de la colonne d'eau)
# Retourne NA si l'une des deux mesures manque (aucune reduction appliquee
# faute de donnee, jamais une reduction "0 %" fabriquee par defaut -- voir
# calc_valin_vaillancourt_omble(), qui ignore alors cette etape).
#
# @param prof_max     Profondeur maximale du lac (m)
# @param m_sous_5ppm  Nombre de metres ou l'oxygene dissous est < 5 ppm
#   (dans les 10 premiers metres si prof_max > 10 m -- a mesurer/saisir ainsi)
calc_reduction_o2_valin <- function(prof_max, m_sous_5ppm) {
  if (is.na(prof_max) || prof_max <= 0 || is.na(m_sous_5ppm) || m_sous_5ppm < 0) return(NA_real_)
  if (prof_max <= 10) {
    pct <- (m_sous_5ppm / prof_max) * 100
  } else {
    pct <- 10 * m_sous_5ppm
  }
  min(max(pct, 0), 100)
}


# Pourcentage a soustraire (methode Valin 1998, table p.1). La table source
# ne documente les paliers touladi/epineux QU'en combinaison avec
# menes/catostomes -- mais on assume desormais leur presence implicite des
# qu'un touladi (ou equivalent salmonide) ou un poisson epineux est coche,
# meme seul (confirme avec le collegue, 2026-07) : un salmonide predateur ou
# un poisson epineux n'existe pas dans un vide alimentaire, la presence de
# proies (menes/catostomes) est jugee implicite. Priorite descendante :
#   brochet seul (100 %) > touladi+epineux (90 %) > touladi seul (75 %) >
#   epineux seul (75 %) > menes/catostomes seuls, sans touladi ni epineux (50 %).
calc_pct_reduction_valin <- function(grp) {
  if (grp$allopatrie) return(0)

  # "Grand Brochet" (100 %) : critere autonome, prioritaire sur toute
  # combinaison -- un brochet a lui seul justifie la reduction maximale,
  # peu importe les autres especes presentes.
  if (grp$brochet)                    return(100)
  if (grp$touladi && grp$epineux)     return(90)
  if (grp$touladi)                    return(75)
  if (grp$epineux)                    return(75)
  if (grp$cyprins || grp$catostomes)  return(50)
  NA_real_
}


# -----------------------------------------------------------------------------
# Valin 1995 -- Omble de fontaine (Saguenay - Lac-Saint-Jean)
#   Sources : Valin et Vaillancourt.pdf -- méthode Valin datée du 1995-10-19
#   (p. 1 à 5) et « Partie modifiée de la méthode Valin » de Vaillancourt
#   (30 juillet 1998, p. 6 et suivantes).
#
#   Renommée « Valin 1995 » le 2026-12-14. Des ajustements de Vaillancourt
#   (1998), seule la borne supérieure de validité reste : prof. moyenne 2,0
#   à 25,9 m (Vézina bloque déjà sous 2 m). Le palier « ménés et/ou
#   catostomes seuls » suit Valin strict, 50 % (décision du 2026-10-16 ; la
#   plage de 50 à 70 % de Vaillancourt n'est plus utilisée). Le −25 % sans
#   tributaire de Valin est conservé (décision D4) ; les valeurs fixes de
#   Vaillancourt selon la position du lac ne sont pas appliquées.
#
#   Cascade de reductions successives, chacune appliquee au resultat de
#   l'etape precedente (jamais au rendement de base directement) :
#     1. Base = Vezina 1978 (calc_vezina_omble)
#     2. Reduction especes presentes (calc_pct_reduction_valin)
#     3. Prof. moyenne < 2 m : -50 % (jamais atteint -- Vezina bloque en amont ;
#        incoherence documentaire mineure, signalee mais non bloquante)
#     4. pH < 5 : -50 %
#     5. Oxygene dissous : reduction fournie directement en %, calculee en amont
#        (voir calc_reduction_o2_valin()) -- garde cette fonction independante
#        de la source des donnees (saisie manuelle ou profil IFA)
#     6. Absence tributaire/emissaire permanent : -25 %
#     7. Camps/chalets : -1 % x (nb chalets / 10 ha)
#
#   Grand brochet présent : réduction de 100 %, rendement nul. Le résultat
#   est conservé tel quel (décision D3) et expliqué sur la carte du quota.
#
#   Chaque etape optionnelle (pH, O2, tributaire, chalets) n'est appliquee que
#   si la donnee correspondante est fournie -- une donnee manquante n'est
#   jamais traitee comme "condition non remplie" (silencieusement favorable) :
#   elle est ignoree et l'omission apparait dans le controle qualite.
#
# @param Dmn               Profondeur moyenne (m)
# @param grp               Liste de booleens -- especes_groupes_omble()
# @param pH                pH (NA si non mesure)
# @param o2_pct_reduction  % a soustraire du profil d'oxygene (NA si non calcule)
# @param tributaire_absent TRUE = absence confirmee de tributaire/emissaire
#   permanent, NA = inconnu
# @param nb_chalets        Nombre de chalets/camps (NA ou 0 = aucun)
# @param A_optionnel       Superficie (ha) -- ratio chalets/10 ha uniquement.
#   Nommee differemment de "A" (Archambault) pour ne PAS etre un intrant
#   bloquant : le modele reste utilisable sans elle, la reduction chalets est
#   alors simplement ignoree.
# @param libelle_o2        Libellé de l'étape O2 dans la note (Valin-Gélinas :
#   habitat T°/O2)
calc_valin_vaillancourt_omble <- function(Dmn_seule, grp, pH = NA, o2_pct_reduction = NA,
                                          tributaire_absent = NA, nb_chalets = NA,
                                          A_optionnel = NA, libelle_o2 = "oxygène") {
  Dmn <- Dmn_seule   # B8 : voir calc_vezina_omble()

  if (is.na(Dmn) || Dmn < 2.0 || Dmn > 25.9) {
    return(list(rendement_ha = NA_real_,
                note = "Hors domaine de validité (prof. moyenne 2,0 à 25,9 m) — modèle indisponible."))
  }

  base <- calc_vezina_omble(Dmn)
  if (is.null(base)) return(NULL)

  pct_especes <- calc_pct_reduction_valin(grp)
  if (is.na(pct_especes)) {
    non_couv <- setdiff(grp$brutes, c(ESPECES_COUVERTES_VALIN, "allopatrie"))
    return(list(rendement_ha = NA_real_,
                note = paste0("Combinaison d'espèces non couverte (",
                              paste(non_couv, collapse = ", "),
                              ") — modèle indisponible.")))
  }

  rendement <- base$rendement_ha
  notes <- character(0)

  rendement <- rendement * (1 - pct_especes / 100)
  if (pct_especes >= 100) {
    notes <- c(notes, "grand brochet présent −100 % (rendement nul selon Valin)")
  } else if (pct_especes > 0) {
    notes <- c(notes, paste0("espèces présentes −", pct_especes, " %"))
  }

  if (!is.na(pH) && pH < 5) {
    rendement <- rendement * 0.5
    notes <- c(notes, "pH < 5 −50 %")
  }

  if (!is.na(o2_pct_reduction) && o2_pct_reduction > 0) {
    rendement <- rendement * (1 - o2_pct_reduction / 100)
    notes <- c(notes, paste0(libelle_o2, " −", round(o2_pct_reduction, 1), " %"))
  }

  if (!is.na(tributaire_absent) && isTRUE(tributaire_absent)) {
    rendement <- rendement * 0.75
    notes <- c(notes, "absence de tributaire/émissaire −25 %")
  }

  if (!is.na(nb_chalets) && !is.na(A_optionnel) && A_optionnel > 0 && nb_chalets > 0) {
    # Plafonné à 100 % (B12, 2026-09-29) : au-delà, le rendement deviendrait négatif
    pct_chalets <- min(nb_chalets / (A_optionnel / 10), 100)
    rendement <- rendement * (1 - pct_chalets / 100)
    notes <- c(notes, paste0("chalets −", round(pct_chalets, 1), " %"))
  }

  extrap <- note_extrapolation_vezina(Dmn)
  if (nzchar(extrap)) extrap <- paste0(toupper(substr(extrap, 1, 1)), substring(extrap, 2))
  # Q10 (2026-12-17) : réduction de 100 % à l'étape oxygène (ou habitat T°/O2
  # pour Valin-Gélinas). Le 0 est le résultat de la règle de Valin, et non une
  # donnée manquante : il est conservé, mais signalé. Le message ne suppose
  # aucune cause (la période du profil attendue par la méthode n'est pas
  # établie, voir N3) ; il renvoie seulement à la vérification du profil.
  avert_o2 <- if (!is.na(o2_pct_reduction) && o2_pct_reduction >= 100) {
    critere <- if (identical(libelle_o2, "oxygène")) "oxygène sous 5 ppm"
               else paste0(libelle_o2, " inadéquat (T \u2265 18 \u00b0C ou O\u2082 < 5 ppm)")
    paste0("Rendement nul : ", critere, " sur toute l'épaisseur évaluée (réduction de 100 %). ",
           "Vérifier la date et les lectures du profil.")
  } else ""
  # Étape 3 (2026-12-15) : la note est une information (réductions appliquées,
  # T1 et T3) ; l'extrapolation au-delà de 17,4 m passe en mise en garde.
  list(rendement_ha = rendement,
       base_vezina  = round(base$rendement_ha, 3),
       pct_especes  = pct_especes,
       pct_o2       = if (is.na(o2_pct_reduction)) NA_real_ else o2_pct_reduction,
       note = if (length(notes) > 0)
           paste("Réductions :", paste(notes, collapse = ", "))
         else
           # Sans aucune réduction, la cascade se réduit à sa base : le
           # résultat est par construction celui de Vézina 1978. Le dire
           # explicitement évite que les deux lignes identiques du tableau
           # passent pour une anomalie.
           "Aucune réduction : identique à Vézina 1978",
       avertissement = paste(c(avert_o2, extrap)[nzchar(c(avert_o2, extrap))], collapse = " "))
}


# -----------------------------------------------------------------------------
# Valin-Gélinas -- Omble de fontaine (méthode régionale non publiée,
#   ajoutée le 2026-12-14, comparaison seulement)
#
#   Identique à Valin 1995 (base Vézina, espèces, pH, tributaire, chalets),
#   sauf l'étape de l'oxygène : la réduction porte sur l'épaisseur d'eau qui ne
#   remplit pas les deux critères T < 18 °C ET O2 >= 5 ppm (voir
#   detect_habitat_gelinas()), convertie en % par la même règle de profondeur
#   que Valin (calc_reduction_o2_valin()). Elle est donc toujours au moins
#   égale à la réduction de Valin.
#
#   Intrant habitat_pct_reduction OBLIGATOIRE (contrairement à l'O2 de Valin,
#   facultatif) : sans température et oxygène sur le même profil, le critère
#   thermique, qui est la raison d'être du modèle, ne peut pas être évalué.
#   Taux du quota recommandé : 100 % (rendement empirique, comme Valin).
#   Aucun lac de référence calculé par l'autrice pour l'instant.
#
# @param habitat_pct_reduction % à soustraire, calculé en amont
# -----------------------------------------------------------------------------
calc_valin_gelinas_omble <- function(Dmn_seule, grp, pH = NA, habitat_pct_reduction,
                                     tributaire_absent = NA, nb_chalets = NA,
                                     A_optionnel = NA) {
  if (is.na(habitat_pct_reduction)) return(NULL)
  calc_valin_vaillancourt_omble(Dmn_seule = Dmn_seule, grp = grp, pH = pH,
                                o2_pct_reduction = habitat_pct_reduction,
                                tributaire_absent = tributaire_absent,
                                nb_chalets = nb_chalets, A_optionnel = A_optionnel,
                                libelle_o2 = "habitat T°/O\u2082")
}


# -----------------------------------------------------------------------------
# Vaillancourt et Boivin 2000 -- Omble de fontaine (pourvoiries du Saguenay -
# Lac-Saint-Jean)
#   Source : Vaillancourt_et_Boivin_2000.pdf (« Methodes utilisees pour
#   determiner les quotas de depart des lacs a omble de fontaine », mise a jour
#   du 11 avril 2000).
#
#   NATURE DU RESULTAT : un QUOTA DE DEPART (kg/ha/an) fixe par la methode, et
#   non un rendement maximal soutenu. Le taux recommande de 80 %
#   (PCT_RECOMMANDE, « pretty good yield ») ne s'y applique donc PAS : le
#   modele est marque quota_depart = TRUE dans le registre, ce qui
#     - l'exclut du choix du modele de reference (modele_reference()), et
#     - affiche sa valeur telle quelle (x superficie) dans la colonne
#       « Quota recommande » du tableau des modeles.
#   Il sert a la comparaison ; le modele recommande reste Valin-Vaillancourt 1998.
#
#   TABLE DE DECISION, et non cascade multiplicative : le PREMIER code
#   applicable, dans l'ordre du document, determine la valeur (decision
#   2026-09). Les codes sont mutuellement exclusifs une fois cet ordre impose.
#
#     Allo. / Meun.  Situation                         Allopatrie    Meunier
#     1  / 13        sans tributaire ni emissaire      0             0
#     2  / 14        superficie < 2 ha                 non considere (NA)
#     3  / 15        2 < superficie <= 5 ha            2             0,6
#     5  / 17        > 5 ha, prof. moyenne inconnue    1,5           0,5
#     7  / 19        prof. moyenne 1,5 a 2,5 m         2             0,6
#     9  / 21        prof. moyenne < 1,5 m             1             0,3
#     10 / 22        prof. moyenne connue (> 2,5 m)    70 % Vezina   21 % Vezina
#
#   Valeurs reprises TELLES QU'ECRITES dans le document. Le facteur meunier
#   vaut 30 % de la valeur allopatrique partout, sauf le code 17 (0,5 au lieu
#   de 0,45) : ecart conserve volontairement (decision 2026-09).
#
#   Codes NON implementes (decision 2026-09) :
#     - 4, 6, 8, 12 / 16, 18, 20, 24 (« rendement ajuste au terme de
#       plusieurs annees d'exploitation ») : aucun calcul defini, et
#       l'ajustement a posteriori vaut pour tout modele ;
#     - 11 / 23 (100 % / 30 % de Vezina) : le code de depart 10 / 22 est retenu.
#
#   HYPOTHESES D'INTERPRETATION (non precisees par le document) :
#     - bornes : « entre 1,5 et 2,5 m » inclusives ; > 2,5 m -> code 10/22 ;
#     - superficie EXACTEMENT 2 ha : ni « < 2 ha » ni « > 2 ha » -> lacune du
#       document, modele indisponible plutot que de choisir un code ;
#     - aucune borne superieure de profondeur moyenne dans le document ; au-dela
#       de 25,9 m (borne retenue par Vaillancourt 1998), avertissement seulement.
# -----------------------------------------------------------------------------
TABLE_BOIVIN_2000 <- data.frame(
  situation     = c("sans_tributaire", "sup_inf_2", "sup_2_5", "sup_5_dmn_inconnue",
                    "dmn_1_5_2_5", "dmn_inf_1_5", "dmn_connue"),
  libelle       = c("lac sans tributaire ni émissaire",
                    "superficie < 2 ha",
                    "superficie > 2 ha et ≤ 5 ha",
                    "superficie > 5 ha, profondeur moyenne inconnue",
                    "profondeur moyenne entre 1,5 et 2,5 m",
                    "profondeur moyenne < 1,5 m",
                    "profondeur moyenne connue"),
  code_allopatrie = c(1, 2, 3, 5, 7, 9, 10),
  code_meunier    = c(13, 14, 15, 17, 19, 21, 22),
  # type : "fixe" = kg/ha/an ; "pct_vezina" = fraction du rendement Vezina ;
  #        "non_considere" = le document exclut explicitement ces lacs
  type          = c("fixe", "non_considere", "fixe", "fixe", "fixe", "fixe", "pct_vezina"),
  allopatrie    = c(0, NA, 2,   1.5, 2,   1,   0.70),
  meunier       = c(0, NA, 0.6, 0.5, 0.6, 0.3, 0.21),
  stringsAsFactors = FALSE
)

# Classe d'especes Vaillancourt-Boivin 2000 (decision 2026-09). Le document ne
# distingue que deux situations :
#   - "allopatrie" : omble de fontaine seul ;
#   - "meunier"    : meunier (catostomes) present. Les menes/mulets sont
#                    toleres EN PLUS du meunier -- le document ne traite que la
#                    presence du meunier et ne les exclut pas.
# Toute autre espece (brochet, touladi et equivalents, epineux, menes SANS
# meunier, espece non repertoriee) -> NA : modele indisponible, jamais
# rattache par defaut a l'une des deux tables.
classer_classe_boivin <- function(grp) {
  if (grp$allopatrie) return("allopatrie")
  autres <- setdiff(grp$brutes,
                    c(ESPECES_CATOSTOMES_OMBLE, ESPECES_CYPRINS_OMBLE, "allopatrie"))
  if (grp$catostomes && length(autres) == 0) return("meunier")
  NA_character_
}

# @param A                 Superficie (ha) -- intrant bloquant (les codes de
#   superficie precedent ceux de profondeur : sans elle, impossible de savoir
#   si les codes 2/3 s'appliquent)
# @param grp               Liste de booleens -- especes_groupes_omble()
# @param tributaire_absent TRUE = absence confirmee, FALSE = present, NA = inconnu
# @param Dmn_optionnel     Profondeur moyenne (m), NA si inconnue. NON bloquante :
#   son absence est une situation prevue par la methode (codes 5/17).
# @param Dmax_optionnel    Profondeur maximale (m), NA si inconnue -- sert
#   uniquement a rejeter une profondeur moyenne incoherente (>= prof. max).
calc_boivin_vaillancourt_omble <- function(A, grp, tributaire_absent = NA,
                                           Dmn_optionnel = NA, Dmax_optionnel = NA) {
  if (is.na(A) || A <= 0) return(NULL)

  # --- 1. Classe d'especes : choisit la table (allopatrie ou meunier) --------
  classe <- classer_classe_boivin(grp)
  if (is.na(classe)) {
    non_couv <- setdiff(grp$brutes,
                        c(ESPECES_CATOSTOMES_OMBLE, ESPECES_CYPRINS_OMBLE, "allopatrie"))
    detail <- if (length(non_couv) > 0) paste0(" (", paste(non_couv, collapse = ", "), ")")
              else " (ménés sans meunier)"
    return(list(rendement_ha = NA_real_,
                note = paste0("Combinaison d'espèces non couverte par Vaillancourt et Boivin 2000",
                              detail, " — modèle indisponible.")))
  }

  # --- 2. Profondeur moyenne : connue, inconnue ou incoherente ----------------
  dmn_connue <- !is.na(Dmn_optionnel) && Dmn_optionnel > 0
  if (dmn_connue && !is.na(Dmax_optionnel) && Dmn_optionnel >= Dmax_optionnel) {
    # Une valeur incoherente n'est PAS traitee comme « inconnue » : cela
    # appliquerait silencieusement le code 5/17 a un lac mal saisi.
    return(list(rendement_ha = NA_real_, classe = classe,
                note = "Profondeur moyenne ≥ profondeur maximale — donnée à corriger, modèle indisponible."))
  }

  # --- 3. Premier code applicable, dans l'ordre du document -------------------
  situation <- if (isTRUE(tributaire_absent)) {
    "sans_tributaire"
  } else if (A < 2) {
    "sup_inf_2"
  } else if (A == 2) {
    NA_character_                      # lacune du document (ni < 2 ni > 2 ha)
  } else if (A <= 5) {
    "sup_2_5"
  } else if (!dmn_connue) {
    "sup_5_dmn_inconnue"
  } else if (Dmn_optionnel < 1.5) {
    "dmn_inf_1_5"
  } else if (Dmn_optionnel <= 2.5) {
    "dmn_1_5_2_5"
  } else {
    "dmn_connue"
  }

  if (is.na(situation)) {
    return(list(rendement_ha = NA_real_, classe = classe,
                note = "Superficie de 2 ha exactement : non couverte par le document (< 2 ha ou > 2 ha) — modèle indisponible."))
  }

  lig    <- TABLE_BOIVIN_2000[TABLE_BOIVIN_2000$situation == situation, ]
  code   <- lig[[paste0("code_", classe)]]
  valeur <- lig[[classe]]
  notes  <- character(0)

  if (lig$type == "non_considere") {
    return(list(rendement_ha = NA_real_, code = code, classe = classe,
                note = paste0("Code ", code, " (", lig$libelle, ") : rendement non considéré par la méthode.")))
  }

  base_vezina <- NA_real_
  info_vz     <- NULL
  if (lig$type == "pct_vezina") {
    # Dmn > 2,5 m ici : calc_vezina_omble() (bloquee sous 2 m) repond toujours.
    vz <- calc_vezina_omble(Dmn_optionnel)
    if (is.null(vz)) return(NULL)
    base_vezina <- vz$rendement_ha
    rendement   <- base_vezina * valeur
    info_vz <- paste0(round(valeur * 100), " % de Vézina (", fmt_nb(base_vezina), " kg/ha)")
    if (Dmn_optionnel > 25.9)
      notes <- c(notes, "profondeur moyenne > 25,9 m, au-delà du domaine retenu par Vaillancourt 1998")
    else if (nzchar(note_extrapolation_vezina(Dmn_optionnel)))
      notes <- c(notes, note_extrapolation_vezina(Dmn_optionnel))
  } else {
    rendement <- valeur
  }

  # Tributaire inconnu : les codes 1/13 n'ont pas pu etre evalues. Signale,
  # jamais suppose « present » en silence.
  if (is.na(tributaire_absent))
    notes <- c(notes, "tributaire/émissaire inconnu — code sans tributaire non évalué")

  # Étape 3 (2026-12-15) : code et base en information ; limites du domaine et
  # tributaire inconnu en mise en garde (T1).
  list(rendement_ha = rendement,
       code         = code,
       classe       = classe,
       base_vezina  = if (is.na(base_vezina)) NA_real_ else round(base_vezina, 3),
       note = paste0("Code ", code, " (", lig$libelle, ", ",
                     if (classe == "meunier") "avec meunier" else "allopatrie", ")",
                     if (!is.null(info_vz)) paste0(" : ", info_vz) else ""),
       avertissement = if (length(notes) > 0) {
         a <- paste(notes, collapse = " ; ")
         paste0(toupper(substr(a, 1, 1)), substring(a, 2))
       } else "")
}


# -----------------------------------------------------------------------------
# Modèles régionaux de référence — rendements tabulés (kg/ha), par espèce
#   Valeurs fixes utilisées comme référence régionale dans le tableau des
#   modèles. Structure par espèce, car la forme des grilles diffère :
#     - "binaire" (Touladi) : une valeur seul / une valeur mixte
#     - "grille"  (Doré, Laurentides/Mauricie) : classe de superficie × mono/multi
#     - "fixe"    (Doré, Nord-du-Québec) : valeur unique, indépendante
#   Sources : NDQ, Mauricie, Laurentides, Valin (littérature grise MRNF).
# -----------------------------------------------------------------------------
MODELES_REGIONAUX <- list(

  touladi = list(
    ndq = list(
      nom = "Nord-du-Québec", type = "binaire",
      val_seul = 0.30, val_mixte = 0.25,
      note_seul  = "Rendement régional fixe — Nord-du-Québec, Touladi seul",
      note_mixte = "Rendement régional fixe — Nord-du-Québec, communauté mixte (autres espèces présentes)"
    ),
    mau = list(
      nom = "Mauricie", type = "binaire",
      val_seul = 0.40, val_mixte = 0.30,
      note_seul  = "Rendement régional fixe — Mauricie, Touladi seul / omble marginale",
      note_mixte = "Rendement régional fixe — Mauricie, communauté mixte compétitive (autres espèces présentes)"
    ),
    lau = list(
      nom = "Laurentides", type = "binaire",
      val_seul = 0.50, val_mixte = 0.30,
      note_seul  = "Rendement régional fixe — Laurentides, Touladi seul / avec omble",
      note_mixte = "Rendement régional fixe — Laurentides, communauté mixte compétitive (autres espèces présentes)"
    )
  ),

  dore = list(
    lau = list(
      nom = "Laurentides", type = "grille",
      classes   = c("0-20", "21-50", "51-100", "101+"),
      seuils_ha = c(20, 50, 100, Inf),
      mono  = c(2.0, 2.0, 1.5, 1.0),
      multi = c(1.5, 1.5, 1.3, 0.9)
    ),
    mau = list(
      nom = "Mauricie", type = "grille",
      classes   = c("0-20", "21-50", "51-100", "101+"),
      seuils_ha = c(20, 50, 100, Inf),
      mono  = c(1.5, 1.5, 1.5, 0.86),
      multi = c(1.25, 1.25, 1.0, 0.86)
    ),
    ndq = list(
      nom  = "Nord-du-Québec", type = "fixe",
      val  = 0.35,
      note = "Rendement régional fixe — Nord-du-Québec (OMNR, réserve AMW) — indépendant de la communauté et de la superficie."
    )
  ),

  # Omble de fontaine — grilles catégorielles (pas de mono/multi binaire) :
  # chaque région distingue plusieurs catégories mutuellement exclusives,
  # résolues ici via especes_groupes_omble() (voir plus haut) plutôt que par
  # le mécanisme seul/mixte générique. Type "fn" : la fonction reçoit
  # (grp, idx_classe) et retourne list(val, note) — voir regions_actives().
  omble = list(
    ndq = list(
      nom = "Nord-du-Québec (Réserve AMW)", type = "fn",
      fn = function(grp, idx_classe) {
        # ORDRE CORRIGE (2026-09) : le dore/brochet est teste EN PREMIER.
        # Le tableau source (DGFa10, reserve AMW) attribue 0,10 kg/ha a l'Omble
        # aussi bien dans l'association 7 (dore-brochet-touladi-omble) que dans
        # l'association 9 (dore-brochet-omble) : la presence d'un piscivore
        # l'emporte sur celle du touladi. L'ancien ordre testait grp$touladi
        # d'abord et retournait donc 0,50 pour l'association 7 -- surestimation
        # d'un facteur 5.
        if (grp$piscivores)
          return(list(val = 0.10, note = "Nord-du-Québec — avec doré ou brochet"))
        # "Avec touladi" inclut aussi Moulac/Lacmou et les truites (grp$touladi
        # -- voir especes_groupes_omble(), equivalence confirmee avec le collegue).
        if (grp$touladi)
          return(list(val = 0.50, note = "Nord-du-Québec — avec touladi (ou équivalent : moulac/lacmou, truite)"))
        if (grp$catostomes && grp$cyprins)
          return(list(val = 0.50, note = "Nord-du-Québec — avec catostomidés et cyprinidés"))
        if (grp$cyprins)
          return(list(val = 1.00, note = "Nord-du-Québec — avec cyprinidés"))
        if (grp$allopatrie)
          return(list(val = NA_real_, note = "Nord-du-Québec — aucune valeur allopatrique documentée dans la grille source"))
        non_couv <- setdiff(grp$brutes, "allopatrie")
        list(val = NA_real_,
             note = paste0("Nord-du-Québec — combinaison d'espèces non couverte par la grille",
                            if (length(non_couv) > 0)
                              paste0(" (", paste(non_couv, collapse = ", "), ")") else ""))
      }
    ),
    lau = list(
      nom = "Laurentides (DGFA15)", type = "fn",
      classes   = c("0-20", "21-50", "51-100", "101+"),
      seuils_ha = c(20, 50, 100, Inf),
      fn = function(grp, idx_classe) {
        if (is.na(idx_classe))
          return(list(val = NA_real_, note = "Laurentides — superficie manquante, classe indéterminée"))
        cl <- c("0-20", "21-50", "51-100", "101+")[idx_classe]
        if (grp$piscivores) {
          v <- c(NA_real_, 0.5, 0.5, NA_real_)[idx_classe]
          return(list(val = v, note = paste0("Laurentides — avec doré/brochet, classe ", cl,
                      if (is.na(v)) " (non applicable à cette classe)" else "")))
        }
        if (grp$catostomes)
          return(list(val = c(3.0, 2.5, 2.0, 1.0)[idx_classe],
                      note = paste0("Laurentides — avec meuniers, classe ", cl)))
        if (grp$cyprins)
          return(list(val = c(4.0, 3.0, 2.5, 1.5)[idx_classe],
                      note = paste0("Laurentides — avec cyprins, classe ", cl)))
        if (grp$allopatrie)
          return(list(val = c(6.0, 4.0, 3.0, 2.0)[idx_classe],
                      note = paste0("Laurentides — allopatrique, classe ", cl)))
        non_couv <- setdiff(grp$brutes, "allopatrie")
        list(val = NA_real_,
             note = paste0("Laurentides — combinaison d'espèces non couverte par la grille",
                            if (length(non_couv) > 0)
                              paste0(" (", paste(non_couv, collapse = ", "), ")") else ""))
      }
    )
  )
)

# Ordre d'affichage des régions dans le tableau et les graphiques, par espèce
REGIONS_ORDRE <- list(
  touladi = c("ndq", "mau", "lau"),
  dore    = c("lau", "mau", "ndq"),
  omble   = c("lau", "ndq")
)

# Espèces dont la présence fait basculer la communauté de « seul » vers
# « mixte » (Touladi) / « monospécifique » vers « multispécifique » (Doré).
# Omble n'utilise pas ce mécanisme seul/mixte binaire — voir especes_groupes_omble()
# et le type "fn" des grilles régionales ci-dessus.
ESPECES_COMPETITRICES <- list(
  touladi = c("dore", "brochet", "achigan", "omble_dom"),
  dore    = c("touladi", "brochet", "achigan", "omble_dom")
)


# -----------------------------------------------------------------------------
# Pente de Sen (Theil-Sen) — médiane des pentes par paires
#   Robuste aux valeurs aberrantes; gère l'espacement irrégulier des années.
#   annee  : vecteur des années (axe temporel)
#   valeur : vecteur des valeurs, aligné sur annee
# -----------------------------------------------------------------------------
sens_slope <- function(annee, valeur) {
  ok     <- is.finite(annee) & is.finite(valeur)   # exclut NA, NaN et Inf
  annee  <- annee[ok]; valeur <- valeur[ok]
  n <- length(valeur)
  if (n < 2L) return(NA_real_)
  pr   <- combn(n, 2L)                        # toutes les paires (i < j)
  dt   <- annee[pr[2, ]]  - annee[pr[1, ]]
  dv   <- valeur[pr[2, ]] - valeur[pr[1, ]]
  keep <- dt != 0
  if (!any(keep)) return(NA_real_)
  median(dv[keep] / dt[keep])                 # variation par année
}


# -----------------------------------------------------------------------------
# Mann-Kendall — p-value bilatérale du sens de la tendance (test non-paramétrique)
#   Robuste aux non-normalités; correction pour les ex aequo.
# -----------------------------------------------------------------------------
mann_kendall_p <- function(valeur) {
  v <- valeur[is.finite(valeur)]   # exclut NA, NaN et Inf
  n <- length(v)
  if (n < 3L) return(NA_real_)
  pr    <- combn(n, 2L)
  S     <- sum(sign(v[pr[2, ]] - v[pr[1, ]]))  # somme des signes des différences
  ties  <- as.numeric(table(v))                 # correction pour les ex aequo
  var_S <- (n * (n - 1) * (2 * n + 5) -
              sum(ties * (ties - 1) * (2 * ties + 5))) / 18
  if (var_S <= 0) return(NA_real_)
  Z <- if (S > 0) (S - 1) / sqrt(var_S)         # correction de continuité
       else if (S < 0) (S + 1) / sqrt(var_S)
       else 0
  2 * (1 - pnorm(abs(Z)))                       # p-value bilatérale
}


# =============================================================================
# REGISTRE DES ESPÈCES + HELPERS (thème, barre d'espèces)
# =============================================================================
source("config_especes.R", encoding = "UTF-8", local = TRUE)


# =============================================================================
# THÈME BSLIB — Flatly personnalisé selon l'espèce active
# Flatly gère déjà : typographie, boutons, onglets, tableaux, inputs.
# On surcharge uniquement la couleur primaire et quelques réglages fins.
# =============================================================================
theme_app <- make_theme(COULEURS[[ESPECE_ACTIVE]])


# =============================================================================
# CSS MINIMAL — uniquement pour les éléments vraiment sur-mesure
# (header, barre espèces, et quelques corrections de layout)
# =============================================================================
css_minimal <- "

  /* ── Pleine largeur : retrait du padding container + full-bleed robuste ── */
  html, body { margin: 0; overflow-x: hidden; }
  .container-fluid { padding-left: 0 !important; padding-right: 0 !important; }
  .app-header, .species-bar {
    position: relative;
    width: 100vw;
    left: 50%;
    margin-left: -50vw;
  }
  /* Remettre le padding sur la rangée de contenu seulement */
  .content-row {
    padding-left:  15px;
    padding-right: 15px;
  }

  /* ── En-tête pleine largeur ── */
  /* Q1 (2026-12-15) : titre 26 px, sous-titre 14 px lisible, onglets
     d'espèces 14 px ; marge verticale réduite pour garder la même hauteur. */
  .app-header {
    background: linear-gradient(135deg, #2C3E50, #3D5166);
    padding: 14px 28px;
    display: flex;
    align-items: baseline;
    gap: 14px;
    box-shadow: 0 2px 6px rgba(0,0,0,0.25);
  }
  .app-titre {
    color: white;
    font-size: 26px;
    font-weight: 700;
    margin: 0;
  }
  .app-sous-titre {
    color: rgba(255,255,255,0.88);
    font-size: 14px;
    margin: 0;
  }

  /* ── Barre onglets espèces pleine largeur ── */
  .species-bar {
    background: #243342;
    padding: 0 28px;
    display: flex;
  }
  .sp-tab {
    background: none; border: none; border-top: 3px solid transparent;
    font-family: inherit;
    color: rgba(255,255,255,0.75);
    font-size: 14px;
    font-weight: 500;
    padding: 10px 20px 8px;
    border-bottom: 3px solid transparent;
    cursor: pointer;
    display: flex;
    align-items: center;
    gap: 7px;
    transition: color 0.15s;
    user-select: none;
  }
  .sp-tab:hover                 { color: rgba(255,255,255,0.8); }
  .sp-tab.disabled              { color: rgba(255,255,255,0.22); cursor: not-allowed; pointer-events: none; opacity: 0.45; font-style: italic; }
  .sp-tab.active-touladi        { color: white; border-bottom-color: #74B9E8; }
  .sp-tab.active-dore           { color: white; border-bottom-color: #F6C84B; }
  .sp-tab.active-omble          { color: white; border-bottom-color: #E07FAD; }
  .sp-dot                       { width: 7px; height: 7px; border-radius: 50%; }
  .dot-touladi                  { background: #74B9E8; }
  .dot-dore                     { background: #F6C84B; }
  .dot-omble                    { background: #E07FAD; }

  /* ── Panneau gauche ── */
  .left-panel {
    background: white;
    border-right: 1px solid #dee2e6;
    padding: 20px 18px;
    min-height: calc(100vh - 100px);
  }

  /* ── KPI grand (rangée du haut) ── */
  /* 2 colonnes depuis 2026-09 : la carte « Rendement maximal théorique » a été
     retirée (valeur déjà visible sur la barre et dans le tableau détail). */
  .kpi-top-row  { display: grid; grid-template-columns: minmax(0,1.35fr) minmax(0,1fr); gap: 12px; margin-bottom: 10px; }
  /* Trois cartes (recommandé | révisé | actuel), 2026-09 */
  .kpi-top-row.kpi-3 { grid-template-columns: repeat(3, minmax(0,1fr)); }
  .kpi-cellule { display: flex; min-width: 0; }
  .kpi-cellule > .kpi-top-card { width: 100%; padding: 20px 20px; }
  .kpi-3 .quota-hero-val { font-size: 34px; }
  /* Étape 4 : quota révisé saisi en kg/an */
  .quota-hero-saisie { display: flex; align-items: baseline; gap: 6px; }
  .quota-hero-saisie .form-group,
  .quota-hero-saisie .shiny-input-container { margin-bottom: 0; width: auto !important; }
  .quota-hero-saisie input { font-size: 26px; font-weight: 700; height: auto;
                             padding: 2px 8px; width: 140px; }
  details.justif-quota { margin-top: 6px; font-size: 12.5px; }
  details.justif-quota summary { cursor: pointer; color: #5F6B77; }
  details.justif-quota textarea { font-size: 12px; margin-top: 4px; }
  .export-barre .form-group { margin-bottom: 0; }
  .export-barre .input-group > input.form-control[readonly] { display: none; }
  .export-barre .btn-file { background: #fff; border: 1px solid #5F6B77; color: #343A40; }
  .statut-enreg { font-size: 12.5px; color: #5a6b7b; }
  /* Barre d'export (2026-09 v2) */
  .export-barre { display: flex; justify-content: space-between; align-items: center; gap: 12px;
                  flex-wrap: wrap; background: white; border: 1px solid #dee2e6; border-radius: 8px;
                  padding: 10px 16px; }
  .export-compte { display: inline-block; min-width: 26px; padding: 2px 8px; margin-right: 8px;
                   border-radius: 12px; background: #2C3E50; color: white; font-weight: 700;
                   font-size: 13px; text-align: center; }
  .export-texte { font-size: 13px; color: #5a6b7b; }
  .btn-export { font-weight: 600; padding: 6px 16px;
                 background: #0E7C66; border-color: #0E7C66; color: #fff; }
  .btn-export:hover, .btn-export:focus { background: #0A6553; border-color: #0A6553; color: #fff; }
  /* Points 9 et 7 (2026-12-15) : les deux boutons regroupés à droite, même
     hauteur, alignés au centre ; la barre de progression du fichier, qui
     décalait « Reprendre » vers le bas, est retirée de la mise en page. */
  .export-actions { display: flex; align-items: center; gap: 10px; flex-wrap: wrap;
                    margin-left: auto; justify-content: flex-end; }
  .export-actions .shiny-input-container { width: auto; margin-bottom: 0; }
  .export-actions .shiny-file-input-progress { display: none; }
  .export-actions .input-group { flex-wrap: nowrap; }
  .export-barre .btn-file, .export-barre .btn-export { padding: 6px 16px; line-height: 1.5;
                  font-size: 0.9rem; border-radius: 5px; }
  /* Rappel des quotas non exportés : pastille orange et bouton entouré */
  .export-attente { display: inline-block; margin-left: 8px; padding: 1px 9px; border-radius: 10px;
                    background: #FFF3CD; border: 1px solid #E0A526; color: #6B4600;
                    font-size: 12px; font-weight: 600; }
  .btn-export.btn-export-attente { box-shadow: 0 0 0 3px #F0AD4E; }
  /* A2 (étape 3) : contrastes WCAG AA (4,5:1) */
  .nav-tabs .nav-link:not(.active) { color: #0E7C66; }
  /* Q2 (2026-12-15) : bouton d'importation en contour, sur toute la largeur
     du panneau (argument width de fileInput) et sur une ligne quand la place le
     permet ; il ne sert qu'une fois et ne doit plus dominer le panneau. */
  .left-panel .btn-file { background: #fff; border: 1px solid #5F6B77; color: #2C3E50;
                          white-space: normal; font-weight: 500; }
  .left-panel .btn-file:hover { background: #EEF1F4; border-color: #4D5762; color: #2C3E50; }
  /* Barre « Fichier importé » cachée une fois l'importation finie (classe
     posée par le script des barres de progression) */
  .left-panel .progress.fichier-termine { display: none; }
  /* A1 (étape 3) : onglets d'espèces au clavier */
  .sp-tab:focus-visible { outline: 2px solid #fff; outline-offset: -4px; }
  /* Étape 3 : aide des importations, fourchette des modèles, bandeau d'activité */
  /* Q4 (2026-12-15) : textes d'aide de 11-12 px portés à 12,5-13 px */
  .aide-fichier { font-size: 12.5px; color: #5F6B77; line-height: 1.35; margin: -2px 0 6px 2px; }
  .aide-fichier a { color: #1F5F99; }
  tr.groupe-ligne td { background: #EEF1F4 !important; font-weight: 600; font-size: 11.5px;
                       color: #343A40; padding: 4px 8px !important; }
  .fourchette-modeles { font-size: 13px; color: #343A40; background: #F4F6F8;
                        border-left: 3px solid #5F6B77; padding: 6px 10px; margin: 6px 0; }
  #bandeau_travail { position: fixed; top: 0; left: 50%; transform: translateX(-50%);
                     z-index: 2000; background: #2C3E50; color: #fff; font-size: 12.5px;
                     padding: 6px 16px; border-radius: 0 0 6px 6px; display: none;
                     box-shadow: 0 2px 6px rgba(0,0,0,0.25); }
  #bandeau_travail.visible { display: block; }
  .info-page details > summary { cursor: pointer; font-weight: 600; margin: 8px 0; }
  .info-encadre { background: #F4F6F8; border-left: 3px solid #5F6B77; padding: 8px 12px;
                  font-size: 13px; margin: 8px 0 12px; }
  .statut-enreg.perime { color: #8A5A00; font-weight: 600; }
  @media (max-width: 1100px) { .kpi-top-row.kpi-3 { grid-template-columns: minmax(0,1fr); } }

  /* ── Ligne de dérivation du quota : « 80 % de X kg/ha × Y ha » ──
     Le champ de saisie du taux y est inséré en ligne, contre le chiffre
     qu'il pilote. */
  .quota-derivation {
    display: flex; align-items: center; flex-wrap: wrap; gap: 5px;
    font-size: 12.5px; color: #495057; margin-top: 9px;
  }
  .quota-derivation .shiny-input-container { margin: 0; }
  .quota-derivation .form-control {
    font-size: 13px; font-weight: 700; color: #2C3E50;
    text-align: center; padding: 2px 6px; height: auto;
  }
  .quota-derivation-op { color: #adb5bd; }
  .kpi-top-card {
    flex: 1; background: white; border-radius: 8px;
    padding: 28px 24px; border: 1px solid #dee2e6;
    box-shadow: 0 1px 4px rgba(0,0,0,0.05);
  }
  .kpi-top-card.main { background: #EBF2FA; border-left: 5px solid #4A6FA5; }
  .kpi-eyebrow {
    font-size: 12px; font-weight: 700; text-transform: uppercase;
    letter-spacing: 0.08em; color: #6c757d; margin-bottom: 6px;
  }
  .kpi-top-card.main .kpi-eyebrow { color: #4A6FA5; }
  .kpi-unit     { font-size: 15px; color: #6c757d; margin-left: 3px; }
  .kpi-sub      { font-size: 13px; color: #6c757d; margin-top: 5px; }

  /* ── Bloc input conditionnel ── */
  .cond-block {
    border: 1px solid #D0DEF0;
    border-left: 4px solid #4A6FA5;
    border-radius: 6px;
    padding: 12px 13px;
    margin-bottom: 12px;
    background: #F7FAFD;
  }
  .cond-bloc-titre {
    font-size: 13px;
    font-weight: 600;
    color: #2C3E50;
    margin-bottom: 8px;
    display: flex;
    justify-content: space-between;
    align-items: center;
  }
  .cond-radio .shiny-input-container { margin: 0; }
  .cond-radio label.control-label    { display: none; }
  .cond-radio .radio-inline          { margin: 0 8px 0 0; font-size: 12px; }


  /* ── Strip indicateurs onglet 2 ── */
  .kpi-strip-row  { display: grid; grid-template-columns: repeat(3, minmax(0,1fr)); gap: 10px; margin-bottom: 12px; }
  .kpi-strip-card { background: white; border-radius: 8px; padding: 14px 16px;
                    border: 1px solid #dee2e6; box-shadow: 0 1px 3px rgba(0,0,0,0.04); }
  .kpi-strip-val  { font-size: 24px; font-weight: 700; color: #2C3E50; line-height: 1; }
  .graph-card {
    background: white; border-radius: 8px; padding: 16px 18px;
    border: 1px solid #d4dae0; margin-bottom: 14px;
    box-shadow: 0 1px 4px rgba(0,0,0,0.05);
  }
  /* ── Bloc KPI de l'onglet 2 (distinct, légèrement teinté) ── */
  .tab2-kpi-block {
    background: #f6f7f9; border: 1px solid #e3e7eb; border-radius: 10px;
    padding: 14px 16px 4px; margin-bottom: 6px;
  }
  .tab2-section-head { display: flex; justify-content: space-between;
                       align-items: center; margin-bottom: 10px; }
  .tab2-section-title { font-size: 13px; font-weight: 700; color: #2C3E50; }
  /* Séparateur de section avec libellé centré */
  .tab2-section-divider {
    display: flex; align-items: center; text-align: center;
    color: #6C757D; font-size: 12px; font-weight: 700;
    text-transform: uppercase; letter-spacing: 0.05em;
    margin: 18px 0 12px;
  }
  .tab2-section-divider::before, .tab2-section-divider::after {
    content: ''; flex: 1; border-bottom: 1px solid #dee2e6;
  }
  .tab2-divider-label { padding: 0 12px; }
  /* ── Pills du sélecteur de fenêtre temporelle (kpi_obs_n) ── */
  #kpi_obs_n label.control-label       { display: none; }
  #kpi_obs_n .shiny-options-group      { display: flex; flex-wrap: wrap; gap: 4px; margin: 0; }
  #kpi_obs_n .form-check               { display: inline-flex; margin: 0; padding: 0; }
  #kpi_obs_n .form-check-input         { display: none; }
  #kpi_obs_n .form-check-label {
    font-size: 10px; padding: 2px 8px; border-radius: 99px; cursor: pointer;
    border: 0.5px solid #adb5bd; color: #6c757d; background: white; margin: 0;
  }
  #kpi_obs_n .form-check-input:checked + .form-check-label {
    background: #185FA5; border-color: #185FA5; color: white;
  }

  /* ── Infobulle : pictogramme d'information ── */
  .info-ic { font-size: 11px; color: #6C757D; margin-left: 4px;
             cursor: help; vertical-align: super; font-weight: 400; }
  .info-ic:hover { color: #4A6FA5; }

  /* ── Cartes KPI : bord gauche coloré selon la zone (uniformisé fourchette) ── */
  .kpi-top-card.zone-conservateur { border-left: 5px solid #8A8F94 !important; }
  .kpi-top-card.zone-recommande   { border-left: 5px solid #3B6D11 !important; }
  .kpi-top-card.zone-eleve        { border-left: 5px solid #B97A0B !important; }
  .kpi-top-card.zone-recommande .kpi-eyebrow { color: #3B6D11; }

  /* ── Rendement observé sous la bande (kg/ha) ── */
  .obs-val  { font-size: 26px; font-weight: 800; color: #2C3E50; line-height: 1; }
  .obs-unit { font-size: 13px; color: #6c757d; margin-left: 3px; font-weight: 600; }

  /* ── Valeurs en kg/an (quota estimé et quota actuel) ── */
  .quota-hero-val    { font-size: 40px; font-weight: 800; color: #2C3E50; line-height: 1; }
  .quota-hero-unit   { font-size: 16px; color: #6c757d; margin-left: 4px; font-weight: 600; }

  /* ── Tableau « Détail par modèle » : en-tête à deux niveaux ── */
  /* En-têtes centrés (les deux rangées), données inchangées */
  table.dataTable thead th { text-align: center !important; vertical-align: middle; }
  /* Q3 (2026-12-15) : tableau des modèles, en-têtes alignés sur les valeurs */
  #table_modeles table.dataTable thead th.dt-left  { text-align: left !important; }
  #table_modeles table.dataTable thead th.dt-right { text-align: right !important; }
  #table_modeles table.dataTable td.dt-right { text-align: right; padding-right: 18px; }
  #table_modeles table.dataTable thead th.dt-right { padding-right: 18px; }
  #table_modeles table.dataTable tbody td:nth-child(2) { min-width: 320px; }
  .pastille-mod { display: inline-block; white-space: nowrap; margin-left: 6px; padding: 0 7px; border-radius: 9px;
                  background: #E3EEF9; color: #1F4E79; font-size: 11.5px; font-weight: 600;
                  line-height: 1.6; vertical-align: 1px; }
  table.dataTable thead th.th-group {
    font-weight: 700; color: #2C3E50;
    border-bottom: 1px solid #dee2e6; font-size: 13px;
  }
  table.dataTable thead th.th-unit {
    font-weight: 500; color: #6C757D;
    font-size: 11.5px; padding-top: 2px;
  }
  table.dataTable thead th.th-hidden { display: none; }
  /* Picto info dans la cellule Modèle (survol natif via title=) */
  .model-name .info-ic {
    color: #adb5bd; font-size: 12px; cursor: help; margin-left: 3px;
  }
  .model-name .info-ic:hover { color: #4A90D9; }

  /* ── Fourchette : barre + légende verticale à droite ── */
  .fb-wrap   { display: flex; flex-direction: column; gap: 12px; }
  .fb-bararea{ flex: 1 1 auto; min-width: 0; }
  .fb-legend { display: flex; flex-direction: row; flex-wrap: wrap;
               justify-content: center; gap: 18px; }
  .fb-leg-item { display: flex; align-items: center; gap: 7px; font-size: 12px; color: #495057; }
  .fb-leg-sw   { width: 14px; height: 14px; border-radius: 3px; flex: 0 0 auto; }

  /* ── Sous-titres internes de la sidebar ── */
  .sidebar-subtitle {
    font-size: 10.5px; font-weight: 700; text-transform: uppercase;
    letter-spacing: 0.04em; color: #6C757D;
    margin-bottom: 4px;
    display: flex; align-items: center;
  }

  /* ── Blocs conditionnels épurés (zone spécifique par espèce) ── */
  .cond-block.cond-narrow {
    padding: 8px 10px;
    margin-bottom: 8px;
    border-left-width: 3px;
    background: transparent;
  }
  .cond-narrow .cond-bloc-titre {
    font-size: 13px;
    margin-bottom: 6px;
    gap: 8px;
  }
  /* Radios Saisir / Calculer alignés à droite du titre */
  .cond-radio.cond-radio-right { margin-left: auto; }
  .cond-radio.cond-radio-right .radio-inline { font-size: 11px; margin: 0 0 0 8px; }
  .cond-narrow .shiny-input-container { margin-bottom: 0; }
  /* Cases à cocher espèces : compactes mais lisibles (3 blocs, un par espèce) */
  [id^='especes_presentes'] .checkbox, [id^='especes_presentes'] .form-check { margin: 2px 0; }
  [id^='especes_presentes'] label { font-size: 12.5px; }
  /* Omble : liste plus longue (13 especes) -- affichage sur 2 colonnes.
     Scope precis sur cet ID pour ne pas affecter Touladi/Dore. */
  #especes_presentes_omble { column-count: 2; column-gap: 14px; }
  #especes_presentes_omble .checkbox, #especes_presentes_omble .form-check {
    break-inside: avoid-column;
  }
  /* Barre « Upload complete » du fileInput : plus discrète */
  .left-panel .progress { height: 14px; margin-bottom: 6px; font-size: 9.5px; }

  /* ── Champs d'importation ──
     Le champ texte en lecture seule du fileInput tronque systématiquement les
     noms de fichiers longs (un <input> ne peut pas passer à la ligne). Il est
     masqué : le bouton occupe toute la largeur, et le nom complet est affiché
     en dessous par output$*_file_name, sur autant de lignes que nécessaire. */
  .left-panel .input-group > input.form-control[readonly] { display: none; }
  .left-panel .input-group > .input-group-btn,
  .left-panel .input-group > label.input-group-btn { width: 100%; }
  .left-panel .input-group .btn-file { width: 100%; }
  .file-name-line {
    font-size: 12.5px; color: #495057; line-height: 1.35;
    word-break: break-word; margin: -2px 0 4px 2px;
    display: flex; align-items: baseline; gap: 4px;
  }
  .file-name-line .fn-ic { color: #3B6D11; font-weight: 700; flex: 0 0 auto; }

  /* ── Panneau gauche en 4 blocs (révision 2026-09) ──
     Tailles de texte relevées d'un cran pour la lecture ; bordure plus
     marquée, avec un liseré gauche dans la couleur de l'espèce active
     (recoloré par output$dynamic_theme_css). */
  .bloc-gauche {
    border: 1px solid #B8C4D0; border-left: 3px solid #4A6FA5; border-radius: 6px;
    padding: 12px 14px 10px; margin-bottom: 12px; background: #FFFFFF;
  }
  .bloc-titre {
    font-size: 15px; font-weight: 600; color: #2C3E50; margin-bottom: 8px;
    display: flex; align-items: baseline; gap: 8px;
  }
  .bloc-titre-note { font-size: 12px; font-weight: 400; color: #6C757D; font-style: italic; }
  .consigne { font-size: 13px; color: #495057; line-height: 1.4; margin-bottom: 10px; }
  .grille-2 { display: grid; grid-template-columns: repeat(2, minmax(0,1fr)); gap: 12px 14px; }
  .grille-3 { display: grid; grid-template-columns: repeat(3, minmax(0,1fr)); gap: 12px 10px; }
  .grille-nom { display: grid; grid-template-columns: minmax(0,1.6fr) minmax(0,1fr); gap: 12px 10px; }
  .grille-2 > .pleine, .grille-3 > .pleine { grid-column: 1 / -1; }
  /* Case vide (ex. sélecteur d'inventaire absent) : ne réserve aucune cellule */
  .grille-2 > .shiny-html-output:empty, .grille-2 > div:empty { display: none; }
  .left-panel .champ .shiny-input-container,
  .left-panel .grille-nom .shiny-input-container { width: 100% !important; margin-bottom: 0; }
  .left-panel .champ label.control-label,
  .left-panel .grille-nom label.control-label,
  .etiquette-champ {
    font-size: 13px; font-weight: 500; color: #3d4b59; margin-bottom: 3px;
  }
  /* Champs sur fond blanc, bordure visible (le thème leur donne le gris du fond) */
  .left-panel .form-control,
  .left-panel .selectize-input {
    background: #FFFFFF !important; border: 1px solid #AEBBC8;
  }
  .left-panel .form-control:focus { border-color: #4A6FA5; }
  .left-panel .champ .form-control { padding: 5px 9px; height: auto; font-size: 14px; }
  .left-panel .bloc-gauche .shiny-input-container { margin-bottom: 4px; }
  .left-panel .bloc-gauche .radio label,
  .left-panel .bloc-gauche .form-check label,
  .left-panel .bloc-gauche .checkbox label { font-size: 13.5px; }
  /* Étiquette « Fenêtre climatique » : décollée des choix, ⓘ aligné au texte */
  .etiquette-champ.avec-choix { margin-bottom: 7px; }
  .etiquette-champ .info-ic { vertical-align: middle; font-size: 12px; margin-left: 5px; }
  /* Ligne de source sous un champ sourcé, et messages de validation */
  .src-ligne { font-size: 12.5px; color: #5f6b77; line-height: 1.35; margin-top: 3px; }
  .src-ligne a { color: inherit; text-decoration: underline dotted; cursor: pointer; }
  .src-ligne a:hover { color: #2C3E50; }
  .msg-var { font-size: 12.5px; line-height: 1.35; margin-top: 3px; }
  /* Pastilles de choix de source (2026-09-30) */
  .src-pastilles { display: flex; flex-wrap: wrap; align-items: center; gap: 4px; margin-top: 4px; }
  .src-pastilles .src-texte { font-size: 12.5px; color: #5f6b77; margin-right: 2px; }
  .pastille { font-size: 11.5px; line-height: 1.5; padding: 0 8px; border-radius: 10px;
              border: 1px solid #c5ced8; color: #4a5663; background: #fff;
              text-decoration: none !important; cursor: pointer; white-space: nowrap; }
  a.pastille:hover { border-color: #2C3E50; color: #2C3E50; }
  .pastille.active { background: var(--bs-primary, #2C3E50); border-color: var(--bs-primary, #2C3E50);
                     color: #fff; cursor: default; }
  .pastille.inactive { color: #6C757D; border-style: dashed; cursor: help; }
  .pastille-alerte { color: #8A5A00; cursor: help; font-size: 13px; margin-left: 2px; }
  /* Valeur calculée par une formule (et non mesurée ni saisie) */
  .champ-calcule .form-control { color: #7a8591 !important; font-style: italic; }
  /* Mise en évidence d'un champ atteint par un lien « ↓ » */
  @keyframes flash-champ { 0% { box-shadow: 0 0 0 3px #f0ad4e; } 100% { box-shadow: 0 0 0 0 transparent; } }
  .flash-champ { animation: flash-champ 1.8s ease-out; }
  .msg-danger  { color: #B0453C; }
  .msg-warning { color: #8A5A00; }
  .msg-info    { color: #5a6b7b; }
  .lien-discret { font-size: 12.5px; color: #5f6b77; text-decoration: none; }
  .lien-discret:hover { color: #B0453C; }
  /* Figure « Maximum théorique par modèle » (graphique à points, kg/an) */
  .fm-carte { background: white; border: 1px solid #dee2e6; padding: 14px 16px;
              box-shadow: 0 1px 4px rgba(0,0,0,0.04); }
  .fm-graph { margin-top: 8px; }
  .fm-rangee, .fm-ligne { display: grid; grid-template-columns: 190px minmax(0,1fr); }
  .fm-rangee { position: relative; height: 18px; }
  .fm-etiq { position: absolute; top: 1px; white-space: nowrap; font-size: 11.5px; font-weight: 700; }
  .fm-corps { position: relative; }
  .fm-couche { position: absolute; top: 0; bottom: 0; left: 190px; right: 0; pointer-events: none; }
  .fm-titre-axe { height: 16px; }
  .fm-titre-axe .fm-piste { text-align: center; font-size: 11.5px; color: #6c757d; }
  .fm-fenetre .shiny-input-container { margin: 0; }
  .fm-fenetre .radio-inline, .fm-fenetre .form-check-inline { font-size: 11.5px; margin-right: 6px; }
  .fm-trait { position: absolute; bottom: 0; width: 0; }
  .fm-ligne { height: 28px; align-items: center; position: relative; }
  .fm-corps .fm-ligne .fm-piste { border-bottom: 1px solid #eef0f2; }
  .fm-nom { font-size: 12.5px; color: #3d4b59; padding-right: 12px; text-align: right;
            white-space: nowrap; overflow: hidden; text-overflow: ellipsis; }
  .fm-nom.ref { font-weight: 700; color: #2C3E50; }
  .fm-nom.reg { color: #6c757d; }
  .fm-tag { font-size: 10.5px; font-weight: 600; color: #185FA5; background: #E6F1FB;
            border-radius: 8px; padding: 0 6px; margin-left: 5px; }
  .fm-piste { position: relative; height: 100%; }
  .fm-point { position: absolute; top: 50%; width: 11px; height: 11px; border-radius: 50%;
              background: #888780; transform: translate(-50%, -50%); z-index: 2; cursor: help; }
  .fm-point.ref { width: 15px; height: 15px; background: #185FA5; }
  .fm-point.reg { background: #FFFFFF; border: 2px solid #888780; }
  .fm-val { position: absolute; top: 50%; margin-top: -8px; font-size: 11.5px; color: #495057;
            white-space: nowrap; z-index: 2; }
  .fm-indispo { position: absolute; left: 6px; top: 50%; margin-top: -8px; font-size: 11.5px;
                color: #6C757D; font-style: italic; }
  .fm-separateur { height: 0; border-top: 1px dashed #c3c2b7; margin: 3px 0 3px 190px; }
  .fm-axe { height: 22px; }
  .fm-axe .fm-piste { border-top: 1px solid #c3c2b7; }
  .fm-tick { position: absolute; top: 3px; transform: translateX(-50%); font-size: 11px;
             color: #898781; white-space: nowrap; }
  .fm-leg-point { display: inline-block; width: 11px; height: 11px; border-radius: 50%; background: #888780; }
  .fm-leg-point.reg { background: #FFFFFF; border: 2px solid #888780; }
  /* Figure « Positionnement sur une ligne » (kg/an, 2026-09) — sans couleur :
     les repères se distinguent par le style de trait et la forme du symbole */
  .lg-carte { background: white; border: 1px solid #dee2e6; border-radius: 8px;
              padding: 14px 18px; box-shadow: 0 1px 4px rgba(0,0,0,0.04); }
  .lg-zone  { position: relative; margin: 10px 28px 0; }
  .lg-haut, .lg-bas { position: relative; }
  .lg-etiq  { position: absolute; white-space: nowrap; font-size: 11.5px; line-height: 14px;
              color: #2C3E50; z-index: 2; background: #fff; padding: 0 3px; }
  /* Mise en forme uniforme (v4) : nom en gras, valeur et unité en normal */
  .lg-etiq .lg-nom { font-weight: 700; }
  .lg-etiq .lg-val { font-weight: 400; }
  .lg-lien  { position: absolute; width: 0; z-index: 1; }
  .lg-barre { position: relative; height: 12px; background: #E9ECEF; border: 1px solid #868E96;
              border-radius: 3px; }
  .lg-trait { position: absolute; top: -5px; bottom: -5px; width: 0; }
  .lg-sym   { position: absolute; top: 50%; transform: translate(-50%,-50%); z-index: 3; }
  .lg-sym.ref  { width: 13px; height: 13px; border-radius: 50%; background: #2C3E50; }
  .lg-sym.mod  { width: 11px; height: 11px; border-radius: 50%; background: #FFFFFF;
                 border: 2px solid #5a6b7b; }
  .lg-sym.rec  { width: 0; height: 0; border-left: 7px solid transparent;
                 border-right: 7px solid transparent; border-bottom: 12px solid #2C3E50; }
  .lg-sym.rev  { width: 11px; height: 11px; background: #2C3E50; transform: translate(-50%,-50%) rotate(45deg); }
  .lg-axe   { position: relative; height: 20px; border-top: 1px solid #868E96; margin-top: 8px; }
  .lg-tick  { position: absolute; top: 3px; transform: translateX(-50%); font-size: 11px;
              color: #898781; white-space: nowrap; }
  .lg-legende { display: flex; flex-wrap: wrap; gap: 14px; font-size: 11.5px; color: #5a6b7b; }
  .lg-leg-trait { display: inline-block; width: 22px; height: 0; vertical-align: middle; margin-right: 5px; }
  .lg-leg-sym { display: inline-block; vertical-align: middle; margin-right: 5px; }
  .cmp-mod { cursor: pointer; }
  /* Encadré « Données utilisées » (provenance des intrants) */
  .intrants-box {
    background: #FFFFFF; border: 1px solid #dee2e6; border-radius: 8px;
    padding: 10px 16px; margin: -2px 0 12px; font-size: 12.5px; color: #3d4b59;
  }
  .intrants-titre { display: flex; align-items: baseline; gap: 10px; flex-wrap: wrap;
                    font-weight: 600; font-size: 12.5px; margin-bottom: 4px; color: #2C3E50; }
  .intrants-statut { font-weight: 600; font-size: 11.5px; padding: 1px 8px; border-radius: 10px; }
  .intrants-statut.ok   { color: #3B6D11; background: #EAF3DE; }
  .intrants-statut.theo { color: #8a5a00; background: #FFF6E0; }
  .intrants-liste { line-height: 1.55; }
  .intrants-sep   { color: #adb5bd; }
  .intrants-theo  { color: #8A5A00; font-weight: 600; }
  /* Boutons « Masquer » : lien texte, sans la pastille grise que le thème
     donne aux actionButton (2026-09-29) */
  .btn.lien-masquer, .btn.lien-masquer:hover, .btn.lien-masquer:focus {
    background: transparent !important; border: none !important; box-shadow: none !important;
    color: #6c757d !important; }
  /* Second bouton Calculer, sous le panneau de gauche (2026-09-29) */
  .calc-bas { margin-top: 12px; }
  /* Page Information */
  .info-page { max-width: 900px; }
  .info-page h5 { font-size: 16px; font-weight: 600; color: #2C3E50; }
  .info-page h6 { font-size: 14px; font-weight: 600; color: #3d4b59; }
  .info-table { font-size: 12.5px; background: #FFFFFF; }
  .info-table th { font-weight: 600; color: #3d4b59; }
  /* Avertissement : lac potentiel et lac d'exploitation différents */
  .alerte-lacs {
    font-size: 12.5px; color: #8a5a00; background: #FFF6E0;
    border: 1px solid #F0D48A; border-left: 4px solid #B97A0B;
    border-radius: 5px; padding: 6px 12px; margin: -4px 0 12px;
  }
"


# =============================================================================
# PANNEAU GAUCHE — 4 BLOCS (révision 2026-09)
#
#   1. Données du lac          : import, choix du lac, morphométrie, habitat
#   2. Données climatiques     : Touladi et Doré seulement
#   3. Espèces présentes       : (+ Milieu environnant pour l'Omble)
#   4. Données d'exploitation  : facultatif — quota actuel, fichier, lac
#
# Architecture : chaque champ est défini UNE seule fois et reste dans le DOM
# en tout temps ; l'affichage par espèce passe par conditionalPanel() sur
# output.espece_active (voir server). L'ancien renderUI par espèce recréait
# les champs à chaque changement d'onglet : leurs valeurs (conductivité,
# T° air, etc.) repartaient à vide et un même identifiant (T_air) existait en
# deux exemplaires. Ici, changer d'espèce conserve les valeurs saisies.
#
# Champs « sourcés » (Linf, thermocline, O2, T° air, DJC5) : le champ affiche
# la valeur retenue et reste modifiable ; la ligne en dessous (output$src_*)
# indique la source et offre les autres sources en lien. Taper une valeur
# bascule automatiquement en saisie manuelle — voir CHAMPS_SOURCES au serveur.
# =============================================================================

# Choix des espèces présentes, par espèce active (étape 3 : une seule
# définition, réutilisée pour nommer les espèces cochées dans « Données
# utilisées »). E6 : l'allopatrie est la première option de l'omble.
CHOIX_ESPECES <- list(
  touladi = c("Doré jaune"                   = "dore",
              "Brochet"                      = "brochet",
              "Achigan"                      = "achigan",
              "Omble de fontaine (abondant)" = "omble_dom"),
  dore    = c("Touladi"                      = "touladi",
              "Brochet"                      = "brochet",
              "Achigan"                      = "achigan",
              "Omble de fontaine (abondant)" = "omble_dom"),
  omble   = c("Aucune autre espèce (allopatrie)" = "allopatrie",
              "Achigan"                 = "achigan",
              "Barbotte brune"          = "barbotte",
              "Doré jaune"              = "dore",
              "Grand brochet"           = "brochet",
              "Moulac/Lacmou"           = "moulac",
              "Meuniers"                = "meunier",
              "Mulet à cornes"          = "mulet_cornes",
              "Mulet perlé"             = "mulet_perle",
              "Ménés"                   = "menes",
              "Perchaude"               = "perchaude",
              "Touladi"                 = "touladi",
              "Truite arc-en-ciel"      = "arc_en_ciel",
              "Truite brune"            = "truite_brune")
)

#' Libellés des espèces cochées (« allopatrie » pour l'omble seul)
libelles_especes <- function(codes, espece) {
  ch <- CHOIX_ESPECES[[espece]]
  if (is.null(ch) || length(codes) == 0) return(character(0))
  lib <- names(ch)[match(codes, ch)]
  lib[codes == "allopatrie"] <- "allopatrie"
  ifelse(is.na(lib), codes, lib)
}

# Condition JS d'affichage selon l'espèce active
si_espece <- function(...) {
  esp <- c(...)
  paste0("[", paste0("'", esp, "'", collapse = ","), "].indexOf(output.espece_active) >= 0")
}

# Champ numérique compact : étiquette courte au-dessus, texte indicatif dans
# le champ, et deux zones optionnelles en dessous (source / messages).
champ_num <- function(id, label, placeholder = NULL, src = FALSE, msg = NULL, ...) {
  champ <- numericInput(id, label, value = NA, ...)
  # Le texte indicatif doit viser l'élément <input> lui-même, pas le conteneur
  if (!is.null(placeholder))
    champ <- tagAppendAttributes(champ, placeholder = placeholder, .cssSelector = "input")
  div(class = "champ",
    champ,
    if (src) uiOutput(paste0("src_", id)) else NULL,
    if (!is.null(msg)) uiOutput(paste0("msg_", msg)) else NULL
  )
}

# Case de la grille visible pour certaines espèces seulement
case_espece <- function(especes, contenu, pleine_largeur = FALSE) {
  conditionalPanel(si_espece(especes), class = if (pleine_largeur) "pleine" else NULL, contenu)
}

# -- Bloc 1 : Données du lac ---------------------------------------------------
bloc_donnees_lac_ui <- function() {
  div(class = "bloc-gauche",
    div(class = "bloc-titre", "Données du lac"),
    conditionalPanel(si_espece("touladi", "dore"),
      div(class = "consigne",
          paste0("Saisir les données manuellement ou importer un fichier Excel ",
                 "(classeur IFA). Une fois importées, les données peuvent aussi être ",
                 "modifiées manuellement au besoin. Compléter ensuite la section sur ",
                 "les données climatiques, les espèces présentes et les données ",
                 "d'exploitation, le cas échéant."))),
    conditionalPanel(si_espece("omble"),
      div(class = "consigne",
          paste0("Saisir les données manuellement ou importer un fichier Excel ",
                 "(classeur IFA). Une fois importées, les données peuvent aussi être ",
                 "modifiées manuellement au besoin. Compléter ensuite la section sur ",
                 "les espèces présentes et le milieu environnant, ainsi que les ",
                 "données d'exploitation, le cas échéant."))),

    # Import — le bouton « Effacer » n'apparaît qu'une fois un fichier chargé
    fileInput("pothal_file", NULL, accept = c(".xlsx", ".xlsm", ".xls"), width = "100%",
              buttonLabel = tagList(icon("file-import"),
                                    "Importer le classeur IFA « RShiny - Potentiel halieutique »"),
              placeholder = ""),
    uiOutput("pothal_file_name"),
    div(class = "aide-fichier",
        "Fichier IFA : « RShiny - Potentiel halieutique ». Sans accès à IFA : ",
        downloadLink("dl_modele_pothal", "télécharger un classeur modèle", .noWS = "after"), "."),

    # Fichier chargé : liste déroulante des lacs du fichier
    conditionalPanel("output.pothal_charge && !output.saisie_libre",
      uiOutput("lac_select_ui"),
      uiOutput("msg_lac"),
      # « Effacer la sélection » (2026-09) remplace « Effacer l'importation » :
      # le fichier reste chargé, on vide le lac choisi et on passe à la saisie
      # d'un lac absent de la liste.
      actionLink("btn_effacer_selection",
                 label = "\u2715 Effacer la sélection",
                 class = "lien-discret")
    ),
    # Aucun fichier, ou lac absent de la liste : identification manuelle
    # (nom obligatoire pour calculer)
    conditionalPanel("!output.pothal_charge || output.saisie_libre",
      div(class = "grille-nom",
        textInput("nom_lac", "Nom du lac"),
        textInput("no_lac",  "No lac")
      ),
      uiOutput("msg_nom"),
      conditionalPanel("output.pothal_charge",
        actionLink("btn_retour_liste", label = "\u21a9 Revenir à la liste des lacs",
                   class = "lien-discret"))
    ),

    # Morphométrie — commune aux trois espèces
    div(class = "grille-3 mt-2",
      champ_num("sup",      "Superficie (ha)", min = 0),
      champ_num("prof_max", "Prof. max (m)",   min = 0),
      champ_num("prof_moy", "Prof. moy. (m)",  min = 0)
    ),
    uiOutput("msg_morpho"),

    # Variables propres à chaque espèce — une case de grille par champ ;
    # les cases masquées (display:none) ne consomment pas de cellule.
    div(class = "grille-2 mt-2",
      # Inventaire (profil) : n'apparaît que si le lac en compte plus d'un.
      # Enfant direct de la grille : vide, il ne réserve aucune cellule
      # (voir .grille-2 > .shiny-html-output:empty) ; présent, il occupe la
      # case de gauche, à côté de la thermocline qu'il pilote.
      uiOutput("ifa_inv_ui"),
      case_espece(c("touladi", "dore"),
        champ_num("therm_manual",
                  info_tip("Prof. thermocline (m)",
                           paste0("Profil : bas du métalimnion (début de l'hypolimnion). ",
                                  "La thermocline s'approfondit au cours de l'été : privilégier ",
                                  "la fin de l'été. Pastilles sous le champ : Profil (inventaire ",
                                  "choisi), Médiane des profils d'août-septembre (dès 2 profils, ",
                                  "plus fiable qu'un profil unique) ou formule de Lester. Une ",
                                  "valeur en gris italique vient d'une formule. \u26a0 : écart de ",
                                  "plus de 25 % avec la formule (détail au survol).")),
                  min = 0, src = TRUE)),
      case_espece(c("touladi", "dore"),
        champ_num("conductivite", "Conductivité (µS/cm)", min = 0, msg = "conductivite")),
      case_espece("touladi",
        champ_num("linf_manual", "Longueur asymptotique, LT (mm)", min = 0, src = TRUE)),
      case_espece("dore",
        champ_num("secchi", "Secchi (m)", min = 0, msg = "secchi")),
      # Champ « Périmètre (km) » retiré (B10, 2026-09-29) : il n'entrait dans
      # aucun modèle. La colonne reste lue dans l'onglet Lacs (sans effet).
      case_espece("omble",
        champ_num("ph_eau", "pH", min = 0, max = 14, step = 0.1, msg = "ph")),
      case_espece("omble",
        champ_num("o2_metres_sous_5ppm", "O\u2082 : m sous 5 ppm", min = 0, src = TRUE)),
      # Valin-Gélinas (2026-12-14) : épaisseur où T >= 18 °C ou O2 < 5 ppm
      case_espece("omble",
        champ_num("habitat_m_inadequats",
                  info_tip("T°/O\u2082 : m inadéquats",
                           paste0("Modèle Valin-Gélinas : épaisseur d'eau qui ne remplit pas les ",
                                  "deux critères à la fois (T < 18 °C et O\u2082 \u2265 5 ppm), ",
                                  "dans les 10 premiers mètres (ou 0 à prof. max). Même profil ",
                                  "que l'O\u2082. Le critère de 18 °C dépend beaucoup de la date ",
                                  "du profil : privilégier un profil d'été.")),
                  min = 0, src = TRUE))
    )
  )
}

# -- Bloc 2 : Données climatiques (Touladi, Doré) -----------------------------
bloc_climat_ui <- function() {
  conditionalPanel(si_espece("touladi", "dore"),
    div(class = "bloc-gauche",
      div(class = "bloc-titre", "Données climatiques"),
      # Coordonnées du point d'extraction (2026-09) : vides = coordonnées de
      # l'onglet Lacs ; saisies = elles priment (lac hors fichier, ou point
      # plus représentatif qu'un centroïde).
      div(class = "grille-2",
        champ_num("lat_manuelle", "Latitude (deg. déc.)",  placeholder = "ex. 48.6872",
                  step = 0.0001),
        champ_num("lon_manuelle", "Longitude (deg. déc.)", placeholder = "ex. -79.7094",
                  step = 0.0001)
      ),
      uiOutput("src_coord"),
      div(class = "grille-2 mt-2",
        div(
          div(class = "etiquette-champ avec-choix",
              info_tip("Fenêtre climatique",
                       paste0("Nombre d'années utilisées pour la moyenne, à partir de la ",
                              "plus récente disponible."))),
          # 10 ans par défaut (décision D2, 2026-10-16) : les modèles de
          # Lester supposent une moyenne climatique ; une année chaude ou
          # froide déplacerait le résultat sans que le lac change.
          radioButtons("climat_fenetre", NULL, choices = CLIMAT_FENETRES,
                       selected = "10", inline = FALSE)
        ),
        div(
          champ_num("T_air", "Temp. moy. de l'air (°C)", src = TRUE),
          conditionalPanel(si_espece("dore"),
            div(class = "mt-2",
              champ_num("degres_jours_g", "DJC5 (degrés-jours)",
                        placeholder = "ex. 1825", min = 0, src = TRUE)))
        )
      ),
      uiOutput("msg_climat")
    )
  )
}

# -- Bloc 3 : Espèces présentes (+ Milieu environnant pour l'Omble) ----------
bloc_especes_ui <- function() {
  tagList(
    div(class = "bloc-gauche",
      conditionalPanel(si_espece("touladi"),
        div(class = "bloc-titre",
            info_tip("Espèces présentes",
                     paste0("Ajuste les rendements des modèles régionaux selon la communauté présente."))),
        
        checkboxGroupInput("especes_presentes_touladi", NULL,
          choices = CHOIX_ESPECES$touladi, selected = NULL)
      ),
      conditionalPanel(si_espece("dore"),
        div(class = "bloc-titre",
            info_tip("Espèces présentes",
                     paste0("Ajuste les rendements des modèles régionaux selon la communauté présente."))),
        checkboxGroupInput("especes_presentes_dore", NULL,
          choices = CHOIX_ESPECES$dore, selected = NULL)
      ),
      conditionalPanel(si_espece("omble"),
        div(class = "bloc-titre",
            info_tip("Espèces présentes",
                     paste0("Ajuste les rendements des modèles selon la communauté présente."))),
        checkboxGroupInput("especes_presentes_omble", NULL,
          choices = CHOIX_ESPECES$omble, selected = NULL),
        uiOutput("msg_especes_omble")
      )
    ),
    conditionalPanel(si_espece("omble"),
      div(class = "bloc-gauche",
        div(class = "bloc-titre", "Milieu environnant"),
        div(class = "etiquette-champ", "Tributaire ou émissaire permanent"),
        radioButtons("tributaire_emissaire_omble", NULL,
          choices  = c("Inconnu" = "inconnu", "Présent" = "present", "Absent" = "absent"),
          selected = "inconnu", inline = TRUE),
        uiOutput("msg_tributaire"),
        div(class = "grille-2 mt-1",
          champ_num("nb_chalets_omble",
                    info_tip("Nombre de camps/chalets",
                             "Règle de Valin (1995) : -1 % du rendement par chalet par 10 ha."),
                    min = 0)
        )
      )
    )
  )
}

# -- Bloc 4 : Données d'exploitation (facultatif) -----------------------------
bloc_exploitation_ui <- function() {
  div(class = "bloc-gauche",
    div(class = "bloc-titre", "Quota actuel et données d'exploitation",
        span(class = "bloc-titre-note", "(facultatif)")),
    div(class = "grille-2",
      case_espece("touladi", champ_num("quota_actuel_touladi", "Quota actuel (kg/an)", min = 0)),
      case_espece("dore",    champ_num("quota_actuel_dore",    "Quota actuel (kg/an)", min = 0)),
      case_espece("omble",   champ_num("quota_actuel_omble",   "Quota actuel (kg/an)", min = 0))
    ),
    div(class = "mt-2",
      fileInput("exploit_file", NULL, accept = c(".xlsx", ".xlsm", ".xls"), width = "100%",
                buttonLabel = tagList(icon("file-import"), "Importer le classeur IFA « PS_QuotaShiny »"),
                placeholder = "")
    ),
    uiOutput("exploit_file_name"),
    div(class = "aide-fichier",
        "Fichier IFA : « PS_QuotaShiny ». ",
        downloadLink("dl_modele_exploit", "Classeur modèle", .noWS = "after"), "."),
    conditionalPanel("output.exploit_charge",
      uiOutput("lac_exploit_ui")
    ),
    uiOutput("msg_exploit")
  )
}

# -- Classeurs modèles (C1, étape 3) ------------------------------------------
# Produits par l'application avec writexl, pour ceux dont les données ne sont
# pas dans IFA. En-têtes repris tels quels des classeurs Oracle Discoverer
# (exemple R08, décembre 2026, y compris « Anné début inventaire ») : ils
# passent par les mêmes patrons de colonnes que les vrais fichiers
# (PATRONS_LACS, etc.). Aucune ligne de données : un onglet « Lisez-moi »
# décrit les colonnes. Le modèle suit donc toujours le code.
MODELE_POTHAL <- list(
  Lacs      = c("No UE MIN", "Région administrative", "No plan d'eau fusionné",
                "Nom plan d'eau fusionné", "Latitude (DD. déc.)", "Longitude (DD. déc.)",
                "Superficie plan d'eau (ha)", "Prof. max (m)", "Prof. moy (m)", "Périmètre (km)"),
  Profil    = c("Région administrative", "No plan d'eau fusionné", "Nom plan d'eau fusionné",
                "Date début (aaaa-mm-jj)", "No inventaire", "No station", "Profondeur (m)",
                "Température (°C)", "Oxygène (mg/L)", "pH", "Conductivité"),
  Parametre = c("Région administrative", "No plan d'eau fusionné", "Nom plan d'eau fusionné",
                "Date", "No station", "Nom paramètre", "Paramètre physico-chimique", "Résultat"),
  Specimens = c("Région administrative", "No plan d'eau fusionné", "Nom plan d'eau fusionné",
                "Type de pêche", "Anné début inventaire", "No station", "No spécimen",
                "Espèce code", "Long. totale max (mm)")
)
MODELE_EXPLOIT <- list(
  Stats_PS = c("Territoire", "No plan d'eau", "Nom plan d'eau", "Année",
               "Type de pêche sportive", "Type de récolte", "Espèce code", "Nombre capturés",
               "Nombre pesés", "Masse mesurée (kg)", "Effort total (j-p)")
)

#' Onglets vides d'un classeur modèle (une colonne texte par en-tête)
onglets_vides <- function(modele) {
  lapply(modele, function(cols)
    as.data.frame(setNames(rep(list(character(0)), length(cols)), cols),
                  check.names = FALSE, stringsAsFactors = FALSE))
}

LISEZ_MOI_POTHAL <- data.frame(check.names = FALSE, stringsAsFactors = FALSE,
  Onglet = c("Lacs", "Lacs", "Lacs", "Lacs", "Lacs", "Lacs", "Lacs",
             "Profil", "Profil", "Profil", "Parametre", "Parametre", "Specimens", "Specimens",
             "Tous", "Tous", "Tous"),
  Colonne = c("No plan d'eau fusionné", "Nom plan d'eau fusionné", "Superficie plan d'eau (ha)",
              "Prof. max (m) et Prof. moy (m)", "Latitude et Longitude (DD. déc.)", "No UE MIN",
              "Périmètre (km)",
              "Date, No inventaire, No station", "Profondeur (m)",
              "Température (°C), Oxygène (mg/L), pH, Conductivité",
              "Paramètre physico-chimique", "Résultat",
              "Espèce code", "Long. totale max (mm)",
              "Valeurs manquantes", "Valeurs codées", "Noms de colonnes"),
  Obligatoire = c("Oui", "Non (recommandé)", "Oui", "Oui", "Non", "Non", "Non",
                  "Non (requis pour un profil)", "Non (requis pour un profil)", "Non", "Non", "Non",
                  "Non", "Non", "", "", ""),
  Contenu = c(
    "Numéro du lac, le même dans les quatre onglets et dans le classeur d'exploitation.",
    "Nom affiché dans la liste des lacs et repris dans l'export.",
    "Superficie en hectares.",
    "Profondeurs en mètres. La profondeur moyenne doit être plus petite que la maximale.",
    "Degrés décimaux. Servent à extraire la T° de l'air et les degrés-jours (Info-Climat).",
    "Unité d'évaluation (ex. 08-00727-IPE). Plusieurs lignes par lac : IPE d'abord, puis OG, puis les autres.",
    "Lu mais inutilisé.",
    "Une série de mesures par date, inventaire et station.",
    "Profondeur de chaque mesure du profil.",
    "Mesures du profil. Température et oxygène servent à la thermocline, à l'O2 et au critère T°/O2.",
    "Code du paramètre : CD (conductivité), TR (transparence, Secchi), PH (pH).",
    "Valeur du paramètre.",
    "Code d'espèce IFA : SANA (touladi), SAVI (doré jaune), SAFO (omble de fontaine).",
    "Longueur totale en millimètres, pour la longueur asymptotique du touladi.",
    "Cellule vide, NULL, ou « - » dans Specimens.",
    "Superficie ou profondeur faite seulement de 9 (99, 99,9, 999, 999999), nulle ou négative : ignorée par l'application.",
    "Reconnus par mots-clés, sans égard aux majuscules. Garder les en-têtes du modèle."))

LISEZ_MOI_EXPLOIT <- data.frame(check.names = FALSE, stringsAsFactors = FALSE,
  Colonne = c("No plan d'eau", "Année", "Espèce code", "Nombre capturés", "Nombre pesés",
              "Masse mesurée (kg)", "Effort total (j-p)",
              "Territoire, Nom plan d'eau, Type de pêche sportive, Type de récolte"),
  Obligatoire = c("Oui", "Oui", "Oui", "Oui", "Oui", "Oui", "Oui", "Non"),
  Contenu = c("Numéro du lac, le même que dans le classeur RShiny - Potentiel halieutique.",
              "Saison de pêche.", "SANA, SAVI ou SAFO.", "Poissons capturés.",
              "Poissons pesés (sert à la masse moyenne).", "Masse totale des poissons pesés.",
              "Effort en jours-pêcheurs.",
              "Lues si présentes. Plusieurs lignes par lac, année et espèce sont additionnées."))

# -- Page Information (allégée 2026-09-29) ------------------------------------
# Construite à partir du registre (REGISTRE_ESPECES, MODELES_REGIONAUX) pour
# rester synchronisée avec le code : ajouter un modèle au registre l'ajoute
# ici. Le mode d'emploi détaillé est dans le guide d'utilisation (lien
# LIEN_GUIDE_UTILISATEUR) ; cette page ne garde que l'essentiel : modèles,
# règles de calcul, fichiers attendus et références avec liens (REFERENCES).
LIBELLES_INTRANTS <- c(
  A = "Superficie", Dmax = "Prof. max", Dmn = "Prof. moyenne",
  T_air = "T° moyenne annuelle de l'air",
  T_air_repli = "T° de l'air (requise seulement sans thermocline observée)",
  TDS_optionnel = "Conductivité (facultative, repli à 0,60 kg/ha)",
  Dmn_seule = "Prof. moyenne",
  Linf = "Longueur asymptotique, longueur totale (facultative)",
  Dth_obs = "Prof. thermocline (facultative)",
  TDS = "Conductivité (convertie en SDT)", G = "Degrés-jours > 5 °C (DJC5)",
  z_sec = "Secchi", grp = "Espèces présentes", pH = "pH",
  o2_pct_reduction = "O\u2082 (m sous 5 ppm)", tributaire_absent = "Tributaire/émissaire",
  habitat_pct_reduction = "Température et O\u2082 du même profil (m inadéquats)",
  nb_chalets = "Nombre de camps/chalets", A_optionnel = "Superficie (raffinement chalets)",
  Dmn_optionnel = "Prof. moyenne (facultative)", Dmax_optionnel = "Prof. max (contrôle, facultative)"
)

page_information_ui <- function() {
  tableau <- function(entetes, lignes) {
    tags$table(class = "table table-sm info-table",
      tags$thead(tags$tr(lapply(entetes, tags$th))),
      tags$tbody(lapply(lignes, function(l) tags$tr(lapply(l, tags$td)))))
  }

  lien <- function(url, texte = "Lien") {
    if (is.null(url) || !nzchar(url)) return(NULL)
    tags$a(href = url, target = "_blank", rel = "noopener", texte)
  }

  bloc_espece <- function(cle) {
    esp  <- REGISTRE_ESPECES[[cle]]
    casc <- esp$cascade_reference
    lignes <- lapply(casc, function(k) {
      m    <- esp$modeles[[k]]
      # Numéro de repli compté parmi les seuls modèles de la cascade
      casc_ref <- casc[!vapply(casc, function(x)
        isTRUE(esp$modeles[[x]]$quota_depart) || isTRUE(esp$modeles[[x]]$comparaison_seulement),
        logical(1))]
      # Q8 (2026-12-15) : rôle nommé selon la nature du modèle, et non
      # « Comparaison » : ces modèles peuvent guider le quota révisé.
      role <- if (isTRUE(m$quota_depart)) "Quota de départ (hors cascade)"
              else if (isTRUE(m$comparaison_seulement)) "Méthode régionale (hors cascade)"
              else if (k == casc_ref[1]) "Recommandé"
              else paste0("Repli n\u00b0 ", which(casc_ref == k) - 1)
      intr <- unname(ifelse(m$intrants %in% names(LIBELLES_INTRANTS),
                            LIBELLES_INTRANTS[m$intrants], m$intrants))
      list(m$nom, role, paste0(taux_reco(m), " % (", nature_valeur(m), ")"),
           paste(intr, collapse = ", "))
    })
    regs <- MODELES_REGIONAUX[[cle]]
    noms_regs <- if (!is.null(regs)) unique(vapply(regs, `[[`, character(1), "nom")) else character(0)
    tagList(
      tags$h6(class = "mt-3", esp$nom),
      tableau(c("Modèle", "Rôle", "Taux du quota recommandé", "Données utilisées"), lignes),
      if (length(noms_regs) > 0)
        tags$p(class = "small text-muted",
               paste0("Grilles régionales (méthodes régionales, hors cascade, taux de ",
                      PCT_RENDEMENT, " %) : ", paste(noms_regs, collapse = ", "), "."))
    )
  }

  # Structure en six parties (I2, étape 3) : à quoi sert l'outil, démarrage,
  # modèles par espèce, détails des calculs (repliés), fichiers, références.
  div(class = "info-page",
    tags$h5("À quoi sert l'outil"),
    tags$p(class = "small",
           paste0(NOM_APP, " estime le rendement de pêche d'un lac (kg/ha/an) selon plusieurs ",
                  "modèles publiés ou régionaux, puis en déduit un quota recommandé (kg/an). Selon le ",
                  "modèle, ce rendement est un maximum théorique (rendement maximal soutenu, RMS) ou ",
                  "un rendement de pêche observé ou recommandé. Le taux du quota en tient compte.")),
    tags$p(class = "small",
           paste0("Pour un RMS théorique (Lester et coll. 2021, Lester et coll. 2002, Shuter et ",
                  "coll. 1998), le quota recommandé vaut ", PCT_RECOMMANDE, " % du RMS. Ce taux ",
                  "vient du « pretty good yield » de Hilborn (2010), défini comme au moins 80 % du ",
                  "RMS : ce niveau de rendement s'obtient sur une large plage de tailles de ",
                  "population, ce qui laisse une marge contre la surexploitation. Pour les autres ",
                  "modèles, le taux est de ", PCT_RENDEMENT, " %, parce que leur valeur est déjà un ",
                  "rendement observé ou recommandé, et non un maximum.")),
    div(class = "info-encadre",
        tags$strong("Mise en garde. "),
        paste0("Les modèles donnent un point de départ. Quand un lac a des statistiques de ",
               "récolte fiables sur plusieurs années, elles priment sur le calcul théorique.")),

    tags$h5(class = "mt-4", "Démarrer en cinq étapes"),
    tags$ol(class = "small",
      tags$li("Importer le classeur IFA « RShiny - Potentiel halieutique » de la région, ou saisir ",
              "les données du lac à la main."),
      tags$li("Choisir l'espèce dans la barre du haut, puis le lac dans la liste."),
      tags$li("Vérifier les champs : une valeur en gris italique vient d'une formule, un message ",
              "orange signale une donnée à vérifier. Cocher les espèces présentes."),
      tags$li("Calculer, puis lire le quota recommandé et le tableau des modèles."),
      tags$li("Réviser le quota au besoin, cliquer sur « Enregistrer ce quota », puis exporter ",
              "les quotas enregistrés (Excel) avant de quitter : la session ne garde rien.")),
    tags$p(class = "small",
           if (nzchar(LIEN_GUIDE_UTILISATEUR))
             tagList("Le mode d'emploi détaillé est dans le guide d'utilisation (",
                     lien(LIEN_GUIDE_UTILISATEUR, "ouvrir le guide"), ").")
           else "Le mode d'emploi détaillé sera dans le guide d'utilisation."),

    tags$h5(class = "mt-4", "Modèles par espèce"),
    tags$p(class = "small",
           paste0("Le premier modèle de chaque espèce est le modèle recommandé. S'il est ",
                  "indisponible (donnée obligatoire manquante), le suivant dans l'ordre ",
                  "ci-dessous sert de référence au quota. Les méthodes régionales et les ",
                  "quotas de départ ne deviennent jamais la référence d'office, mais le ",
                  "quota révisé peut s'appuyer sur eux.")),
    lapply(ESPECES_ORDRE, bloc_espece),

    tags$details(class = "mt-4",
      tags$summary("Détails des calculs"),
    tags$ul(class = "small",
        tags$li(paste0("Quota (kg/an) = taux × rendement de base du modèle de référence ",
                       "(kg/ha) × superficie. Quota révisé : saisi en kg/an par le biologiste ; ",
                       "le taux affiché en découle (% du rendement de base du modèle de référence).")),
        tags$li(paste0("Taux du quota recommandé : ", PCT_RECOMMANDE, " % pour les modèles qui ",
                       "estiment un rendement maximal soutenu (RMS) théorique : Lester et coll. 2021, ",
                       "Lester et coll. 2002, Shuter et coll. 1998. Le « pretty good yield » ",
                       "(Hilborn 2010) est défini comme au moins 80 % du RMS. ", PCT_RENDEMENT,
                       " % pour les autres : leurs valeurs sont des rendements de pêche observés ou ",
                       "recommandés (IME, Valin, Vézina, Archambault, grilles régionales) ou un ",
                       "quota de départ (Vaillancourt et Boivin 2000), et non des RMS.")),
        tags$li(paste0("Omble de fontaine : la base de Vézina (1978) provient de lacs de 1,8 à ",
                       "17,4 m de profondeur moyenne. Au-delà de 17,4 m (jusqu'à 25,9 m, borne de ",
                       "Vaillancourt 1998), le rendement est une extrapolation.")),
        # Q3 et Q13 (2026-12-15) : règle de comptage par mètre
        tags$li(paste0("Oxygène (Valin 1995) et habitat T°/O\u2082 (Valin-Gélinas, omble) : ",
                       "épaisseur comptée par mètre, sans interpolation, dans les 10 premiers ",
                       "mètres (ou de 0 à la prof. max si le lac fait 10 m ou moins). Chaque lecture ",
                       "vaut l'eau entre la lecture précédente et elle : avec des lectures au mètre, ",
                       "on compte les lectures de 1 à 10 m qui ne remplissent pas le critère. La ",
                       "lecture de 0,5 m sert de surface et ne compte pas. L'eau sous la dernière ",
                       "lecture n'est pas évaluée et un message le signale. Exemple de Valin : lac de ",
                       "5 m, lectures sous 5 ppm à 4 et 5 m, donc 2 m et une réduction de 40 %. Lac de ",
                       "plus de 10 m : 10 % de réduction par mètre compté.")),
        tags$li(paste0("Longueur asymptotique (Touladi) : moyenne des 10 % plus grands poissons de ",
                       "300 mm et plus en longueur à la fourche (Lester et coll. 2021) ; à défaut, ",
                       "formule de Lester selon la superficie. L'interface affiche la longueur totale.")),
        tags$li(paste0("Thermocline : bas du métalimnion (gradient ≥ 1 °C/m) sur le profil de ",
                       "l'inventaire choisi (station la plus profonde, au moins 5 mesures). Sur les ",
                       "profils de juillet-août, cette valeur est au niveau de la formule de Shuter et ",
                       "coll. (1983) sur laquelle les modèles de Lester sont calibrés, contrairement à ",
                       "la profondeur du gradient maximal (25 à 35 % moins profonde). Sinon, ou au ",
                       "choix, valeur théorique de Shuter et coll. (1983) (Lester et coll. 2021, ",
                       "éq. 33), qui demande la T° de l'air. Privilégier un profil de fin d'été. ",
                       "La médiane des profils d'août-septembre du lac (dès 2 profils) peut aussi ",
                       "être choisie : elle est plus fiable qu'un profil unique.")),
        tags$li(paste0("Conductivité et pH : mesure la plus récente entre les onglets Parametre et ",
                       "Profil (lecture la plus proche de 5 m). Secchi : onglet Parametre. ",
                       "SDT = conductivité × 0,666.")),
        tags$li(paste0("Morphométrie : UE « IPE » en priorité, puis « OG », puis les autres UE. ",
                       "T° de l'air et DJC5 : grilles Info-Climat (Québec seulement), au point du lac.")),
        tags$li(paste0("Valeurs aberrantes de l'onglet Lacs : une superficie ou une profondeur ",
                       "faite seulement de 9 (99, 99,9, 999, 999999), nulle ou négative est ",
                       "traitée comme manquante. Un message renvoie vers IFA pour la corriger.")),
        tags$li(paste0("Lester et coll. (2021) : le modèle a été construit avec des lacs de ",
                       LESTER_SUP_MIN_HA, " ha et plus, et calibré sur des lacs dont la T° moyenne ",
                       "de l'air va de -5,2 à +9,4 °C. Hors de ces plages, la valeur est ",
                       "extrapolée et le tableau le signale. Sous ", LESTER_SUP_MIN_HA, " ha, ",
                       "sans spécimens mesurés, la longueur asymptotique est prédite par la ",
                       "superficie : elle est petite, ce qui fait monter le rendement. Le sens de ",
                       "l'erreur n'est toutefois pas connu."))),
      tags$p(class = "small mb-1", tags$strong("Pourquoi les modèles divergent")),
      tags$p(class = "small",
             paste0("Les modèles ne mesurent pas la même chose. Lester et coll. (2021) part de ",
                    "l'habitat d'eau froide et de la taille des poissons. L'IME et Shuter partent ",
                    "de la productivité du lac (conductivité, profondeur, superficie), sans tenir ",
                    "compte de l'habitat thermique. Exemple du lac Dasserat (touladi), avec une ",
                    "T° de l'air fixée à 2 °C pour l'illustration : Lester donne 0,24 kg/ha, l'IME ",
                    "0,73 et Shuter 0,82. Seulement 13,5 % du volume du lac est sous la ",
                    "thermocline, et l'indice d'habitat de Lester vaut 0,27 : le modèle réduit le ",
                    "rendement en conséquence. Lester réagit aussi à la T° de l'air : 0,37 kg/ha ",
                    "à 0 °C et 0,13 kg/ha à 4 °C pour ce lac."))
    ),

    tags$h5(class = "mt-4", "Fichiers d'importation"),
    tableau(c("Fichier", "Contenu attendu"), list(
      list("Classeur IFA « RShiny - Potentiel halieutique » (.xlsx, .xlsm, .xls)",
           paste0("Quatre onglets : Lacs (no et nom du plan d'eau, superficie, prof. max, ",
                  "prof. moy., coordonnées), Profil (profils de température et d'oxygène), ",
                  "Parametre (codes CD, TR, PH), Specimens (longueurs des poissons). ",
                  "Valeurs manquantes : NULL, ou « - » dans Specimens.")),
      list("Classeur IFA « PS_QuotaShiny » (.xlsx, .xlsm, .xls)",
           paste0("No plan d'eau, Année, Espèce code, Nombre capturés, Nombre pesés, ",
                  "Masse mesurée (kg), Effort total (j-p)."))
    )),
    tags$p(class = "small text-muted",
           "Fichiers IFA du même nom, enregistrés en Excel. Les colonnes sont reconnues par leur nom, sans égard aux majuscules ",
           "ni aux accents. Classeurs modèles : ",
           downloadLink("dl_modele_pothal_info", "RShiny - Potentiel halieutique"), " et ",
           downloadLink("dl_modele_exploit_info", "PS_QuotaShiny", .noWS = "after"), "."),

    tags$h5(class = "mt-4", "Références"),
    tags$ul(class = "small",
      lapply(REFERENCES, function(r)
        tags$li(r$texte, if (nzchar(r$url)) tagList(" ", lien(r$url))))),

    tags$h5(class = "mt-4", "Version et contact"),
    tags$p(class = "small",
           paste0(NOM_APP, ", version ", VERSION_APP, " (", DATE_VERSION_APP, "). "),
           "Commentaires et problèmes : ",
           tags$a(href = paste0("mailto:", COURRIEL_RETOURS), COURRIEL_RETOURS, .noWS = "after"), ".")
  )
}

# =============================================================================
# UI
# =============================================================================
ui <- fluidPage(
  theme    = theme_app,
  lang     = "fr",                                     # A3 (étape 3)
  title    = paste(NOM_APP, "·", SOUS_TITRE_APP),
  tags$head(
    # HTML() indispensable : sans lui, htmltools échappe « > » en « &gt; » et
    # toutes les règles à sélecteur enfant (a > b) sont ignorées par le
    # navigateur (champ natif du fileInput visible, grilles décalées).
    tags$style(HTML(css_minimal)),
    # Réinitialisation visuelle d'un fileInput (« Effacer l'importation ») :
    # Shiny ne sait pas vider un fileInput côté serveur. On vide l'élément
    # <input type=file> pour qu'un nouvel import du MÊME fichier redéclenche
    # bien l'événement « change », et on masque la barre de progression.
    tags$script(HTML("
      // Cases « Comparer » du tableau des modèles -> figure (2026-09)
      $(document).on('change', 'input.cmp-mod', function() {
        Shiny.setInputValue('modele_comparer',
          { cle: $(this).data('cle'), coche: this.checked }, { priority: 'event' });
      });
      // Avertissement avant de quitter si des quotas enregistrés n'ont pas été
      // exportés (2026-09-29) : la session ne conserve rien après fermeture.
      window.quotasNonExportes = 0;
      Shiny.addCustomMessageHandler('quotas_non_exportes', function(n) {
        window.quotasNonExportes = n;
        // Point 7 (2026-12-15) : rappel visible, le texte du navigateur ne
        // pouvant pas être personnalisé
        $('#dl_excel').toggleClass('btn-export-attente', n > 0);
      });
      // Fenêtre temporelle 5/10/20 ans (point 4, 2026-12-15) : seul un clic de
      // l'utilisateur envoie un choix. Le serveur coche ensuite tous les
      // groupes ; changer .checked par script ne déclenche pas « change »,
      // donc aucun aller-retour possible entre les deux sélecteurs.
      $(document).on('change', '.fenetre-groupe input[type=radio]', function() {
        Shiny.setInputValue('fenetre_choisie', this.value, { priority: 'event' });
      });
      Shiny.addCustomMessageHandler('fenetre_sync', function(v) {
        $('.fenetre-groupe input[type=radio]').each(function() { this.checked = (this.value === v); });
      });
      window.addEventListener('beforeunload', function(e) {
        if (window.quotasNonExportes > 0) { e.preventDefault(); e.returnValue = ''; }
      });
      // Valeur calculée par une formule : style gris italique (2026-09-30)
      Shiny.addCustomMessageHandler('champ_calcule', function(m) {
        var el = document.getElementById(m.id);
        if (!el) return;
        var c = el.closest('.champ') || el.parentNode;
        if (c) c.classList.toggle('champ-calcule', !!m.on);
      });
      // Lien « ↓ » : défiler jusqu'à un champ et le mettre en évidence
      window.allerAuChamp = function(id) {
        var el = document.getElementById(id);
        if (!el) return false;
        el.scrollIntoView({ behavior: 'smooth', block: 'center' });
        el.classList.remove('flash-champ'); void el.offsetWidth; el.classList.add('flash-champ');
        setTimeout(function() { el.focus(); }, 400);
        return false;
      };
      // T2 (étape 3) : texte français sous les boutons d'importation
      new MutationObserver(function() {
        document.querySelectorAll('.progress-bar').forEach(function(b) {
          if (b.textContent === 'Upload complete') b.textContent = 'Fichier importé';
          // Q2 (2026-12-15) : barre cachée une fois le fichier importé (le ✓ et
          // le nom du fichier suffisent) ; elle revient au prochain envoi.
          var barre = b.closest('.progress');
          if (barre) barre.classList.toggle('fichier-termine', b.textContent === 'Fichier importé');
        });
      }).observe(document.documentElement, { childList: true, subtree: true, characterData: true });
      // Bandeau d'activité et boutons Calculer grisés pendant le travail du serveur
      (function() {
        var minuterie = null;
        function boutons(off) {
          document.querySelectorAll('#btn_calc, .calc-bas').forEach(function(b) {
            b.disabled = off; b.setAttribute('aria-disabled', off ? 'true' : 'false');
          });
        }
        $(document).on('shiny:busy', function() {
          boutons(true);
          clearTimeout(minuterie);
          minuterie = setTimeout(function() {
            var el = document.getElementById('bandeau_travail');
            if (el) el.classList.add('visible');
          }, 400);
        });
        $(document).on('shiny:idle', function() {
          clearTimeout(minuterie);
          boutons(false);
          var el = document.getElementById('bandeau_travail');
          if (el) el.classList.remove('visible');
        });
      })();
      Shiny.addCustomMessageHandler('reinit_fichier', function(id) {
        var el = document.getElementById(id);
        if (el) el.value = '';
        var prog = document.getElementById(id + '_progress');
        if (prog) prog.style.visibility = 'hidden';
      });
    "))
  ),

  # --- En-tête pleine largeur --------------------------------------------------
  div(class = "app-header",
    tags$h1(class = "app-titre", NOM_APP),
    tags$p(class = "app-sous-titre", SOUS_TITRE_APP)
  ),
  # Bandeau d'activité (étape 3) : affiché quand le serveur travaille plus de
  # 0,4 s (chargement d'un lac, calcul) ; les boutons Calculer sont alors
  # grisés pour éviter un calcul sur des champs pas encore remplis (U1).
  div(id = "bandeau_travail", role = "status", `aria-live` = "polite", "Traitement en cours…"),

  # --- Barre espèces -----------------------------------------------------------
  uiOutput("species_bar"),
  uiOutput("dynamic_theme_css"),

  # --- Corps -------------------------------------------------------------------
  fluidRow(class = "content-row",

    # =========================================================================
    # PANNEAU GAUCHE
    # =========================================================================
    column(4, class = "left-panel",
      bloc_donnees_lac_ui(),
      # E3 (étape 3) : sous le bloc Données du lac, loin du bouton Calculer
      uiOutput("save_params_ui"),
      bloc_climat_ui(),
      bloc_especes_ui(),
      bloc_exploitation_ui(),
      # Second bouton Calculer (2026-09-29) : évite de remonter en haut de la
      # page après avoir rempli le panneau. Il déclenche le bouton principal,
      # donc la même logique (contrôles, libellé « Recalculer »).
      tags$button(type = "button", class = "btn btn-primary fw-bold w-100 calc-bas",
                  onclick = "document.getElementById('btn_calc').click();",
                  icon("calculator"), " Calculer")
    ),

    # =========================================================================
    # PANNEAU DROIT
    # =========================================================================
    column(8, style = "padding: 20px;",

      div(class = "d-flex justify-content-between align-items-start mb-1", style = "gap:10px;",
        div(style = "flex:1; min-width:0;", uiOutput("fil_ariane")),
        actionButton("btn_calc", "Calculer",
                     class = "btn btn-primary fw-bold",
                     style = "font-size:13px; padding:6px 14px; white-space:nowrap; flex-shrink:0;",
                     icon  = icon("calculator"))
      ),
      uiOutput("calc_stale_note"),

      tabsetPanel(id = "tabs_resultats",

        # --- Onglet 1 : Rendements théoriques ----------------------------------
        tabPanel("Rendement et quota",
          br(),

          # Zone 1 — Décision (kg/an), trois cartes (2026-09) :
          #   Quota recommandé (80 %, non modifiable) | Quota révisé (taux
          #   modifiable + « Enregistrer ce quota ») | Quota actuel.
          # La carte « révisé » est statique : son champ de taux n'est jamais
          # recréé par un renderUI (évite la perte du curseur pendant la saisie).
          div(class = "kpi-top-row kpi-3",
            uiOutput("carte_reco_ui", class = "kpi-cellule"),
            div(class = "kpi-cellule",
              div(class = "kpi-top-card carte-revise",
                div(class = "kpi-eyebrow",
                    info_tip("Quota révisé",
                             paste0("Quota en kg/an choisi par le biologiste. Il part du quota ",
                                    "recommandé (ou du quota enregistré pour ce lac) ; le taux en % ",
                                    "du rendement de base est calculé. Un champ vide revient au ",
                                    "quota recommandé. Un quota révisé se justifie après analyse ",
                                    "des données d'exploitation, de l'état de la population et des ",
                                    "objectifs de gestion."))),
                # Étape 4 : saisie en kg/an ; le taux est calculé (lecture seule)
                div(class = "quota-hero-saisie",
                  numericInput("quota_rev_kg", label = NULL, value = NA, min = 0, step = 1),
                  span(class = "quota-hero-unit", "kg/an")),
                div(class = "quota-derivation", uiOutput("revise_derivation_ui", inline = TRUE)),
                uiOutput("revise_ecart_ui"),
                tags$details(class = "justif-quota",
                  tags$summary("Justification du quota révisé (facultatif)"),
                  textAreaInput("justif_quota", NULL, rows = 2, width = "100%",
                                placeholder = paste0("Reprise dans l'export : récolte observée, état ",
                                                     "de la population, objectif de gestion..."))),
                div(class = "d-flex align-items-center gap-2 flex-wrap mt-2",
                  actionButton("btn_enregistrer_quota", "Enregistrer ce quota",
                               icon = icon("floppy-disk"),
                               class = "btn btn-sm btn-outline-primary"),
                  uiOutput("revise_statut_ui", inline = TRUE))
              )
            ),
            uiOutput("carte_actuel_ui", class = "kpi-cellule")
          ),

          # Zone 2 — Comparaison (kg/an) : une seule ligne, modèles à cocher
          uiOutput("gauge_rdr_ui"),

          # Tableau détaillé — collapsible
          div(class = "graph-card mb-3",
            div(class = "d-flex justify-content-between align-items-center mb-1",
              tags$strong("Détail par modèle"),
              actionButton("btn_toggle_detail", "▾ Masquer",
                           class = "btn btn-sm btn-link p-0 text-muted lien-masquer",
                           style = "text-decoration:none; font-size:12px;")
            ),
            uiOutput("detail_table_container")
          ),

          # Provenance des intrants du modèle de référence (déplacée sous le
          # tableau, 2026-09 — conservée : seul endroit où les valeurs
          # théoriques utilisées par le quota sont signalées)
          uiOutput("intrants_ui"),

          # Export (2026-09 v2) : un seul bouton, Excel des quotas enregistrés
          # (le bouton PDF, jamais implémenté, est retiré)
          div(class = "export-barre mt-3",
            uiOutput("export_hint_ui"),
            # Point 9 (2026-12-15) : les deux actions regroupées à droite
            div(class = "export-actions",
              # Étape 4 : reprendre les quotas d'une session précédente
              div(title = paste0("Importer un fichier exporté par ", NOM_APP, " pour remettre ses ",
                                 "quotas dans la liste de la session. Les champs du panneau ne ",
                                 "sont pas remplis."),
                  fileInput("import_quotas", NULL, accept = ".xlsx",
                            buttonLabel = "Reprendre des quotas exportés", placeholder = "")),
              downloadButton("dl_excel", "Exporter les quotas enregistrés (Excel)",
                             icon  = icon("file-excel"),
                             class = "btn btn-success btn-export"))
          )
        ),

        # --- Onglet 2 : Analyse temporelle -------------------------------------
        tabPanel("Données d'exploitation",
          br(),
          uiOutput("tab2_content")
        ),

        # --- Onglet 3 : Information (brouillon) -------------------------------
        tabPanel("Information",
          br(),
          page_information_ui()
        )
      )
    )
  )
)


# =============================================================================
# SERVER
# =============================================================================
server <- function(input, output, session) {

  # ---------------------------------------------------------------------------
  # ESPÈCE ACTIVE — sélection, registre, thème réactif
  # ---------------------------------------------------------------------------
  espece_active_rv <- reactiveVal(ESPECE_ACTIVE)
  config <- reactive(REGISTRE_ESPECES[[ espece_active_rv() ]])

  # Lac courant (independant du dropdown) + etat de validite du calcul affiche
  lac_courant_rv <- reactiveVal("")
  calc_valide_rv <- reactiveVal(FALSE)   # TRUE = resultats theoriques a jour
  a_calcule_rv   <- reactiveVal(FALSE)   # TRUE des qu'un calcul a ete lance

  # Etat precedent de la case a cocher especes Omble — pour detecter ce qui
  # vient de changer (checkboxGroupInput retourne toujours les valeurs
  # selectionnees dans l'ordre des choices, pas dans l'ordre de clic).
  especes_omble_prev_rv <- reactiveVal(character(0))

  # Clic sur un onglet espèce
  observeEvent(input$espece_click, {
    if (input$espece_click %in% names(REGISTRE_ESPECES))
      espece_active_rv(input$espece_click)
  })

  # Barre d'espèces : les trois onglets restent toujours actifs (révision
  # 2026-09). L'ancien grisage des espèces sans récolte pour le lac courant a
  # été retiré : les modèles de rendement ne dépendent pas des données de
  # récolte, il n'y a donc aucune raison d'empêcher le calcul.
  output$species_bar <- renderUI(build_species_bar(espece_active_rv()))

  # Valeurs lues par les conditionalPanel() du panneau gauche. Doivent être
  # calculées même masquées (suspendWhenHidden = FALSE), sinon la condition
  # JS ne serait jamais évaluée au premier affichage.
  output$espece_active <- reactive(espece_active_rv())
  outputOptions(output, "espece_active", suspendWhenHidden = FALSE)

  # Recoloration du thème à chaque changement d'espèce
  observeEvent(espece_active_rv(), {
    session$setCurrentTheme(make_theme(config()$palette))
  })

  # Changement d'espèce : le lac et les paramètres sont conservés (le fichier
  # Potentiel halieutique n'est pas propre à une espèce) ; seul le calcul
  # théorique devient périmé. Avant 2026-09, le lac était réinitialisé si
  # l'espèce n'avait pas de récolte dans le fichier d'exploitation — ce lien
  # entre les deux fichiers n'existe plus (sélecteurs dissociés).
  observeEvent(espece_active_rv(), {
    calc_valide_rv(FALSE)
  }, ignoreInit = TRUE)

  # CSS réactif — recolore entête, barre et accents selon l'espèce
  # (complète setCurrentTheme, qui gère déjà boutons, onglets et focus)
  output$dynamic_theme_css <- renderUI({
    p <- config()$palette
    tags$style(HTML(sprintf("
      .app-header  { background: linear-gradient(135deg, %1$s, %2$s) !important; }
      .species-bar { background: %3$s !important; }

      .kpi-top-card.main { background: %4$s !important; border-left-color: %2$s !important; }
      .kpi-top-card.main .kpi-eyebrow { color: %2$s !important; }

      .cond-block, .bloc-gauche { border-left-color: %2$s !important; }

      #kpi_obs_n .form-check-input:checked + .form-check-label {
        background: %2$s !important; border-color: %2$s !important; color: white !important;
      }
    ",
    p$primaire,   # %1$s — fond gauche du dégradé
    p$accent,     # %2$s — accents (bordures, pastilles, dégradé droit)
    p$bar,        # %3$s — bande sombre des espèces
    p$tint        # %4$s — fond clair des cartes accentuées
    )))
  })

  # ── Modèles régionaux actifs selon l'espèce active et les espèces présentes ──
  #    Branché sur espece_active_rv() : chaque espèce déclare ses propres
  #    régions (MODELES_REGIONAUX[[espece]]) et son propre type de grille.
  #      - "binaire" (Touladi)        : val_seul / val_mixte
  #      - "grille"  (Doré, régions)  : classe de superficie × mono/multi
  #      - "fixe"    (Doré, NDQ)      : valeur unique, indépendante
  #    La présence d'au moins une espèce compétitrice déclarée pour l'espèce
  #    active fait basculer seul→mixte (Touladi) ou mono→multi (Doré).
  #    Renvoie une liste ordonnée : list(key, nom, val, note, communaute).
  regions_actives <- reactive({
    esp    <- espece_active_rv()
    defs   <- MODELES_REGIONAUX[[esp]]
    ordre  <- REGIONS_ORDRE[[esp]]
    if (is.null(defs) || is.null(ordre)) return(list())

    competiteurs <- ESPECES_COMPETITRICES[[esp]]
    presentes    <- input[[paste0("especes_presentes_", esp)]]
    mixte        <- length(intersect(presentes, competiteurs)) > 0
    sup_val      <- input$sup

    # Omble : grilles categorielles (type "fn"), pas de mono/multi binaire —
    # necessite le classement fin par groupe d'especes (voir especes_groupes_omble()).
    grp_omble <- if (identical(esp, "omble")) especes_groupes_omble(presentes) else NULL

    res <- lapply(ordre, function(k) {
      m <- defs[[k]]
      if (is.null(m)) return(NULL)

      if (identical(m$type, "binaire")) {
        val  <- if (mixte) m$val_mixte else m$val_seul
        note <- if (mixte) m$note_mixte else m$note_seul
      } else if (identical(m$type, "fixe")) {
        val  <- m$val
        note <- m$note
      } else if (identical(m$type, "grille")) {
        idx <- if (is.null(sup_val) || is.na(sup_val)) NA_integer_
               else which(sup_val <= m$seuils_ha)[1]
        if (is.na(idx)) {
          val  <- NA_real_
          note <- paste0(m$nom, " — superficie manquante, classe indéterminée")
        } else {
          val  <- if (mixte) m$multi[idx] else m$mono[idx]
          note <- paste0(m$nom, " — classe ", m$classes[idx], ", population ",
                         if (mixte) "multispécifique" else "monospécifique")
        }
      } else if (identical(m$type, "fn")) {
        idx <- if (is.null(m$seuils_ha)) NA_integer_
               else if (is.null(sup_val) || is.na(sup_val)) NA_integer_
               else which(sup_val <= m$seuils_ha)[1]
        r    <- m$fn(grp_omble, idx)
        val  <- r$val
        note <- r$note
      } else {
        val  <- NA_real_
        note <- ""
      }

      list(key = k, nom = m$nom, val = val, note = note,
           communaute = if (mixte) "mixte" else "seul")
    })
    Filter(Negate(is.null), res)
  })

  # ── Quota révisé saisi en kg/an (étape 4) ─────────────────────────────────
  # q_rev_rv() : quota choisi par le biologiste (kg/an), ou NA pour « suivre
  # le quota recommandé ». Avec NA, le champ affiche le quota recommandé et
  # suit ses changements (nouveau calcul, autre modèle de référence) ; une
  # valeur saisie n'est jamais écrasée par un recalcul. Debounce de 600 ms :
  # attend la fin de la saisie.
  q_rev_rv     <- reactiveVal(NA_real_)
  quota_rev_d  <- debounce(reactive(input$quota_rev_kg), 600)

  observeEvent(quota_rev_d(), {
    v <- quota_rev_d()
    # Champ vidé : retour au quota recommandé
    if (is.null(v) || is.na(v)) { q_rev_rv(NA_real_); return() }
    if (v < 0) {
      showNotification("Quota révisé négatif ramené à 0 kg/an.", type = "warning", duration = 4)
      v <- 0
    }
    v <- round(v)
    # Valeur écrite par la synchronisation ci-dessous (quota recommandé) : rien
    # à faire, le quota révisé continue de suivre le recommandé.
    q_reco <- isolate(quota_base()$q_reco)
    if (is.na(isolate(q_rev_rv())) && isTRUE(v == q_reco)) return()
    if (!isTRUE(abs(v - quota_rev_d()) < 1e-9)) updateNumericInput(session, "quota_rev_kg", value = v)
    q_rev_rv(v)
  }, ignoreInit = TRUE, ignoreNULL = FALSE)

  # Le champ affiche le quota saisi, sinon le quota recommandé
  observeEvent(list(quota_base()$q_reco, q_rev_rv()), {
    v   <- if (!is.na(q_rev_rv())) q_rev_rv() else quota_base()$q_reco
    cur <- isolate(input$quota_rev_kg)
    vide_cur <- is.null(cur) || is.na(cur)
    if ((is.na(v) && vide_cur) || (!is.na(v) && !vide_cur && isTRUE(cur == v))) return()
    updateNumericInput(session, "quota_rev_kg", value = if (is.na(v)) NA else v)
  }, ignoreNULL = FALSE)

  observeEvent(input$btn_rev_reco, q_rev_rv(NA_real_))

  # ---------------------------------------------------------------------------
  # RÉACTIFS — Fichier IFA habitat
  # ---------------------------------------------------------------------------

  #' Lecture + nettoyage du fichier « Potentiel halieutique » (4 onglets),
  #' indépendante du lac sélectionné — parsée une seule fois par import.
  #' Retourne : $lacs (dédupliqué IPE > OG), $lacs_brutes (avant dédup, pour
  #' diagnostic), $profil, $parametre (pivoté), $specimens, $note.
  # Fichier Potentiel halieutique « actif » : devient FALSE avec « Effacer
  # l'importation ». Nécessaire parce que Shiny ne peut pas vider un fileInput
  # côté serveur : input$pothal_file conserve l'ancien fichier jusqu'au
  # prochain import. Chaque nouvel import (même fichier) le remet à TRUE.
  pothal_actif_rv <- reactiveVal(FALSE)
  observeEvent(input$pothal_file, pothal_actif_rv(TRUE))

  pothal_brut <- reactive({
    req(input$pothal_file, isTRUE(pothal_actif_rv()))
    tryCatch({
      chemin  <- input$pothal_file$datapath
      onglets <- readxl::excel_sheets(chemin)
      attendus  <- c("Lacs", "Profil", "Parametre", "Specimens")
      manquants <- setdiff(attendus, onglets)
      if (length(manquants) > 0) {
        showNotification(
          paste0("Onglet(s) manquant(s) dans le fichier Potentiel halieutique : ",
                 paste(manquants, collapse = ", ")),
          type = "error", duration = 8)
        return(NULL)
      }

      lacs      <- nettoyer_na_ifa(read_excel(chemin, sheet = "Lacs"))
      profil    <- nettoyer_na_ifa(read_excel(chemin, sheet = "Profil"))
      parametre <- nettoyer_na_ifa(read_excel(chemin, sheet = "Parametre"))
      specimens  <- nettoyer_na_ifa(read_excel(chemin, sheet = "Specimens"), marqueurs = "-")

      names(lacs)      <- tolower(trimws(names(lacs)))
      names(profil)    <- tolower(trimws(names(profil)))
      names(parametre) <- tolower(trimws(names(parametre)))
      names(specimens)  <- tolower(trimws(names(specimens)))

      lacs      <- appliquer_correspondances(lacs,      PATRONS_LACS)
      profil    <- appliquer_correspondances(profil,    PATRONS_PROFIL)
      parametre <- appliquer_correspondances(parametre, PATRONS_PARAMETRE)
      specimens  <- appliquer_correspondances(specimens,  PATRONS_SPECIMENS)

      # nolac : JAMAIS converti en numérique (corrigé 2026-09). Le fichier réel
      # contient des identifiants alphanumériques dans les quatre onglets
      # (04301B07, C0762, F0142, A6552...) que as.numeric() transformait
      # silencieusement en NA : ces lacs disparaissaient de la liste de sélection
      # et perdaient leur profil thermique et leur profil d'oxygène, sans aucun
      # message. normaliser_nolac() les conserve tels quels et ramène les
      # numéros au format officiel ("1" -> "00001"), ce qui rend les
      # quatre onglets comparables entre eux ET avec le fichier d'exploitation,
      # qui utilise déjà cette même normalisation.
      if ("nolac" %in% names(lacs))      lacs$nolac      <- normaliser_nolac(lacs$nolac)
      if ("nolac" %in% names(profil))    profil$nolac    <- normaliser_nolac(profil$nolac)
      if ("nolac" %in% names(parametre)) parametre$nolac <- normaliser_nolac(parametre$nolac)
      if ("nolac" %in% names(specimens)) specimens$nolac <- normaliser_nolac(specimens$nolac)

      for (col in c("lat", "lon", "sup", "prof_max", "prof_moy", "perimetre"))
        if (col %in% names(lacs)) lacs[[col]] <- suppressWarnings(as.numeric(lacs[[col]]))

      # Valeurs codées ou erronées -> NA, avant la fusion des UE (étape 3)
      ab   <- detecter_valeurs_aberrantes(lacs)
      lacs <- ab$lacs

      for (col in c("no_inv", "station", "prof_mes", "temp", "do", "ph", "cond"))
        if (col %in% names(profil)) profil[[col]] <- suppressWarnings(as.numeric(profil[[col]]))
      if ("date" %in% names(profil))
        profil$date <- convertir_date_excel(profil$date)

      # « Anné début inventaire » est une DATE dans le fichier réel, pas une année
      if ("annee" %in% names(specimens))  specimens$annee <- extraire_annee(specimens$annee)
      if ("long_totale" %in% names(specimens))
        specimens$long_totale <- suppressWarnings(as.numeric(specimens$long_totale))
      if ("long_fourche" %in% names(specimens))
        specimens$long_fourche <- suppressWarnings(as.numeric(specimens$long_fourche))

      req_lacs <- c("nolac", "sup", "prof_max", "prof_moy")
      manq_lacs <- setdiff(req_lacs, names(lacs))
      if (length(manq_lacs) > 0) {
        showNotification(
          paste0("Colonnes manquantes dans l'onglet Lacs : ", paste(manq_lacs, collapse = ", ")),
          type = "error", duration = 8)
        return(NULL)
      }

      list(
        lacs        = dedup_lacs_par_ue(lacs),
        lacs_brutes = lacs,
        profil      = profil,
        parametre   = pivoter_parametre(parametre, profil),
        specimens    = specimens,
        aberrants   = ab$aberrants,
        note        = "Fichier Potentiel halieutique importé avec succès."
      )
    }, error = function(e) {
      showNotification(
        paste("Erreur de lecture du fichier Potentiel halieutique :", e$message),
        type = "error", duration = 8)
      NULL
    })
  })

  #' Composition par lac — garde exactement la même forme de sortie que
  #' l'ancien import à onglet unique, pour ne rien casser en aval
  #' (therm_resolved(), remplir_morpho_depuis_inv(), etc.) :
  #'   $nomlac, $inventaires (sup, prof_max, prof_moy, cond, ...), $profils,
  #'   $inv_defaut, $note
  ifa_habitat_raw <- reactive({
    req(isTruthy(lac_courant_rv()))

    echec <- function(msg) list(nomlac = NA_character_, inventaires = NULL, profils = NULL,
                                inv_defaut = NA_character_, note = msg)

    pb <- tryCatch(pothal_brut(), error = function(e) NULL)
    if (is.null(pb)) return(echec("Fichier Potentiel halieutique non chargé ou invalide."))

    tryCatch({
      nolac_val <- cle_lac(lac_courant_rv())

      # --- Lacs : morphométrie statique (1 ligne, dédupliquée IPE > OG) ------
      lac_row <- if (!is.na(nolac_val) && "nolac" %in% names(pb$lacs)) {
        pb$lacs[!is.na(pb$lacs$nolac) & pb$lacs$nolac == nolac_val, ]
      } else pb$lacs[0, ]

      if (nrow(lac_row) == 0)
        return(echec(paste0("Aucune ligne dans l'onglet Lacs pour le lac ", lac_courant_rv(), ".")))

      nomlac_val    <- if ("nomlac" %in% names(lac_row))    lac_row$nomlac[1]    else NA_character_
      sup_val       <- if ("sup" %in% names(lac_row))       lac_row$sup[1]       else NA_real_
      prof_max_val  <- if ("prof_max" %in% names(lac_row))  lac_row$prof_max[1]  else NA_real_
      prof_moy_val  <- if ("prof_moy" %in% names(lac_row))  lac_row$prof_moy[1]  else NA_real_
      t_air_val     <- if ("t_air_moy" %in% names(lac_row)) lac_row$t_air_moy[1] else NA_real_
      # Coordonnées : déjà lues par PATRONS_LACS, désormais conservées pour
      # l'extraction climatique (elles n'étaient utilisées nulle part avant).
      lat_val       <- if ("lat" %in% names(lac_row))       lac_row$lat[1]       else NA_real_
      lon_val       <- if ("lon" %in% names(lac_row))       lac_row$lon[1]       else NA_real_
      perimetre_val <- if ("perimetre" %in% names(lac_row)) lac_row$perimetre[1] else NA_real_

      # --- Conductivité : Parametre (code CD) et Profil, voir plus bas -------
      cond_parametre <- extraire_param(pb$parametre, nolac_val, "CD")

      # --- Secchi : Parametre (code TR — transparence), aucun repli Profil --
      # (contrairement à la conductivité, la transparence n'a pas d'équivalent
      # mesuré dans l'onglet Profil ; NA si code TR absent → saisie manuelle)
      secchi_parametre <- extraire_param(pb$parametre, nolac_val, "TR")

      # --- pH : Parametre (code PH) ET Profil (lecture la plus proche de 5 m)
      # — la valeur la plus récente des deux est retenue ; à date égale, le
      # Profil l'emporte (règle confirmée 2026-09). Combinaison faite plus bas,
      # une fois les lignes Profil du lac extraites.
      ph_parametre <- extraire_param(pb$parametre, nolac_val, "PH")
      # Dates des mesures retenues (la plus récente du lac) — pour la ligne de
      # source sous chaque champ. Ces valeurs sont propres au LAC et non à
      # l'inventaire : choix confirmé (2026-09), la conductivité étant
      # généralement stable d'une année à l'autre et traitée comme une
      # caractéristique du lac par Shuter et l'IME.
      cond_date_param   <- extraire_param_date(pb$parametre, nolac_val, "CD")
      secchi_date_param <- extraire_param_date(pb$parametre, nolac_val, "TR")
      ph_date_param     <- extraire_param_date(pb$parametre, nolac_val, "PH")

      # --- Profil : construction des inventaires (même logique qu'avant) ----
      df_lac <- if (!is.na(nolac_val) && "nolac" %in% names(pb$profil)) {
        pb$profil[!is.na(pb$profil$nolac) & pb$profil$nolac == nolac_val, ]
      } else pb$profil[0, ]

      # pH et conductivité (règle confirmée 2026-09 v2) : la mesure la plus
      # RÉCENTE entre Parametre et Profil (lecture la plus proche de 5 m, station
      # la plus profonde) ; le Profil l'emporte à date égale ou si la date
      # Parametre est inconnue. Valeurs propres au LAC, pas à l'inventaire.
      date_param_brute <- function(code) {
        pp <- pb$parametre
        if (is.null(pp) || !("date" %in% names(pp))) return(as.Date(NA))
        l <- pp[normaliser_nolac(pp$nolac) == normaliser_nolac(nolac_val) & pp$code_param == code, ]
        if (nrow(l) == 0) as.Date(NA) else as.Date(l$date[1])
      }
      combiner_profil_param <- function(col, code, val_param, date_txt_param) {
        pr <- extraire_profil_5m(df_lac, col)
        d_par <- date_param_brute(code)
        prendre_profil <- !is.na(pr$valeur) &&
          (is.na(val_param) || is.na(d_par) || (!is.na(pr$date) && pr$date >= d_par))
        if (prendre_profil)
          list(val = pr$valeur, source = "Profil", date = texte_profil_5m(pr))
        else
          list(val = val_param, source = if (!is.na(val_param)) "Parametre" else NA_character_,
               date = date_txt_param)
      }
      ph_c   <- combiner_profil_param("ph",   "PH", ph_parametre,   ph_date_param)
      cond_c <- combiner_profil_param("cond", "CD", cond_parametre, cond_date_param)
      ph_val <- ph_c$val; ph_source <- ph_c$source; ph_date <- ph_c$date

      # Aucun profil pour ce lac : la morphométrie (onglet Lacs) et les
      # paramètres (onglet Parametre) restent disponibles. Avant 2026-09, ce
      # cas retournait echec() et AUCUN champ n'était rempli — ce qui touchait
      # la majorité des lacs (ex. fichier R08 : ~2 970 lacs dans Lacs, ~440
      # seulement dans Profil). Un pseudo-inventaire sans profil est créé :
      # profil_valide = FALSE, donc thermocline et O2 passent par leur repli.
      if (nrow(df_lac) == 0) {
        inv_seul <- data.frame(
          inv_key = "sans_profil", date_label = "Aucun profil", n_pts = 0L,
          profil_valide = FALSE,
          sup = sup_val, prof_max = prof_max_val, prof_moy = prof_moy_val,
          t_air = t_air_val, lat = lat_val, lon = lon_val, perimetre = perimetre_val,
          cond = cond_c$val, cond_source = cond_c$source, cond_date = cond_c$date,
          secchi = secchi_parametre,
          secchi_source = if (!is.na(secchi_parametre)) "Parametre" else NA_character_,
          secchi_date   = secchi_date_param,
          ph = ph_val, ph_source = ph_source, ph_date = ph_date,
          stringsAsFactors = FALSE
        )
        return(list(nomlac      = nomlac_val,
                    inventaires = inv_seul,
                    profils     = list(),
                    inv_defaut  = NA_character_,
                    note        = "Aucun profil dans l'onglet Profil pour ce lac."))
      }

      has_no_inv <- "no_inv" %in% names(df_lac) && any(!is.na(df_lac$no_inv))
      has_date   <- "date"   %in% names(df_lac) && any(!is.na(df_lac$date))

      if (has_no_inv) {
        df_lac$inv_key <- as.character(df_lac$no_inv)
      } else if (has_date) {
        df_lac$inv_key <- as.character(df_lac$date)
      } else {
        df_lac$inv_key <- "1"
      }
      df_lac$inv_key[is.na(df_lac$inv_key)] <- "NA"

      # Garantir la presence de "do" (oxygene dissous) meme si absente du
      # fichier source -- evite une erreur "object 'do' not found" dans le
      # summarise() de profils ci-dessous (appliquer_correspondances() ne
      # cree la colonne que si un motif correspondant est trouve).
      if (!("do" %in% names(df_lac))) df_lac$do <- NA_real_

      # Profil thermique et d'oxygène : UNE seule station par inventaire
      # (règle confirmée 2026-09 v2). Avant : les lectures de toutes les
      # stations d'un inventaire étaient moyennées profondeur par profondeur,
      # ce qui mélangeait des bassins et pouvait déplacer la thermocline. On
      # garde la station la plus profonde parmi celles qui ont des lectures de
      # température (égalité : le plus grand nombre de lectures).
      st_par_inv <- lapply(split(df_lac, df_lac$inv_key), function(sub)
        station_la_plus_profonde(sub[!is.na(sub$temp) & !is.na(sub$prof_mes), ]))
      df_lac <- dplyr::bind_rows(lapply(names(st_par_inv), function(k) {
        sub <- df_lac[df_lac$inv_key == k, ]
        st  <- st_par_inv[[k]]
        if (is.na(st$station)) sub
        else sub[!is.na(sub$station) & cle_station(sub$station) == st$station, ]
      }))

      invs <- do.call(rbind, lapply(unique(df_lac$inv_key), function(k) {
        sub <- df_lac[df_lac$inv_key == k, ]
        st  <- st_par_inv[[k]]
        date_lbl <- if (has_date) {
          d <- dplyr::first(na.omit(sub$date))
          if (!is.na(d)) as.character(d) else k
        } else k
        if (!is.na(st$station) && st$n_stations > 1)
          date_lbl <- paste0(date_lbl, " \u2014 station ", st$station)
        n_pts     <- sum(!is.na(sub$prof_mes) & !is.na(sub$temp))
        # Mois du profil (B3) : sert à privilégier les profils d'été
        mois_inv  <- if (has_date && any(!is.na(sub$date)))
                       as.integer(format(min(sub$date, na.rm = TRUE), "%m")) else NA_integer_
        data.frame(
          inv_key       = k,
          date_label    = date_lbl,
          mois          = mois_inv,
          n_pts         = n_pts,
          profil_valide = n_pts >= 5L,
          sup           = sup_val,
          prof_max      = prof_max_val,
          prof_moy      = prof_moy_val,
          t_air         = t_air_val,
          lat           = lat_val,
          lon           = lon_val,
          perimetre     = perimetre_val,
          cond          = cond_c$val,
          cond_source   = cond_c$source,
          cond_date     = cond_c$date,
          secchi        = secchi_parametre,
          secchi_source = if (!is.na(secchi_parametre)) "Parametre" else NA_character_,
          secchi_date   = secchi_date_param,
          ph            = ph_val,
          ph_source     = ph_source,
          ph_date       = ph_date,
          stringsAsFactors = FALSE
        )
      }))
      invs <- invs[order(invs$date_label, decreasing = TRUE), ]

      profils <- lapply(invs$inv_key, function(k) {
        df_lac[df_lac$inv_key == k, ] %>%
          filter(!is.na(prof_mes), !is.na(temp)) %>%
          group_by(prof_mes) %>%
          summarise(temp = mean(temp, na.rm = TRUE),
                    # do (oxygene dissous, mg/L ~ ppm) -- ajoute pour la
                    # reduction O2 automatique (Omble, Valin/Vaillancourt).
                    # NA si aucune lecture d'oxygene a cette profondeur
                    # (ne bloque pas la temperature, deja filtree separement).
                    do   = if (all(is.na(do))) NA_real_ else mean(do, na.rm = TRUE),
                    .groups = "drop") %>%
          arrange(prof_mes)
      })
      names(profils) <- invs$inv_key

      # Inventaire par défaut (B3, 2026-09-29) : le profil valide le plus
      # récent de la saison estivale (MOIS_ESTIVAUX, juin à septembre), puis, à
      # défaut, le plus récent toutes saisons. Avant, un profil de mars sous la
      # glace pouvait être retenu (48 lacs sur 382 dans R08) : thermocline
      # absente et déficit d'O2 hivernal appliqué au rendement de l'Omble.
      inv_valides <- invs[invs$profil_valide, ]
      inv_ete     <- inv_valides[!is.na(inv_valides$mois) & inv_valides$mois %in% MOIS_ESTIVAUX, ]
      inv_defaut  <- if (nrow(inv_ete) > 0) inv_ete$inv_key[1]
                     else if (nrow(inv_valides) > 0) inv_valides$inv_key[1] else NA_character_

      note_lac <- if (!is.na(nomlac_val)) nomlac_val else paste0("lac ", lac_courant_rv())
      n_inv    <- nrow(invs)
      n_val    <- sum(invs$profil_valide)
      note     <- paste0(note_lac, " — ", n_inv, " inventaire(s) trouvé(s), ",
                         n_val, " avec profil thermique valide (≥ 5 pts).")

      list(nomlac      = nomlac_val,
           inventaires = invs,
           profils     = profils,
           inv_defaut  = inv_defaut,
           note        = note)

    }, error = function(e) {
      echec(paste0("Erreur de composition du lac : ", e$message))
    })
  })

  # Fonction interne : pré-remplir les champs simples depuis une ligne d'inventaires.
  # La T° air n'est plus écrite ici : c'est un champ « sourcé » (Info-Climat,
  # repli sur la colonne temp_air_moy de l'onglet Lacs) — voir tair_resolu().
  remplir_morpho_depuis_inv <- function(session, inv_row) {
    # Toujours écrire la valeur — NA vide le champ, évite de laisser les données du lac précédent
    updateNumericInput(session, "sup",          value = inv_row$sup)
    updateNumericInput(session, "prof_max",     value = inv_row$prof_max)
    updateNumericInput(session, "prof_moy",     value = inv_row$prof_moy)
    # Arrondi à 0,1 µS/cm (étape 3) : certaines valeurs du Profil s'affichaient
    # « 18.559999 » (représentation binaire) ; l'écart est sans effet sur le SDT.
    updateNumericInput(session, "conductivite",
                       value = if (is.na(inv_row$cond)) NA else round(inv_row$cond, 1))
    updateNumericInput(session, "secchi",       value = inv_row$secchi)
    updateNumericInput(session, "ph_eau",       value = inv_row$ph)
  }

  # Clé d'inventaire effective : la sélection de l'utilisateur SEULEMENT si
  # elle appartient au lac courant. input$ifa_inv_choisi conserve sa dernière
  # valeur quand le sélecteur disparaît (lac à un seul inventaire) : sans ce
  # contrôle, la clé d'un lac précédent était réutilisée et le profil du
  # nouveau lac était déclaré introuvable.
  inv_effectif <- function(ifa) {
    choix <- input$ifa_inv_choisi
    if (!is.null(choix) && nzchar(choix) && !is.null(ifa$inventaires) &&
        choix %in% ifa$inventaires$inv_key) choix else ifa$inv_defaut
  }

  # Avertissement (B3) : l'inventaire utilisé pour la thermocline ou l'O2
  # est-il hors de la saison estivale ? Retourne le texte, ou NULL.
  alerte_hors_saison <- function() {
    ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
    if (is.null(ifa) || is.null(ifa$inventaires) || !("mois" %in% names(ifa$inventaires)))
      return(NULL)
    k <- inv_effectif(ifa)
    if (is.na(k)) return(NULL)
    m <- ifa$inventaires$mois[ifa$inventaires$inv_key == k][1]
    if (is.na(m) || m %in% MOIS_ESTIVAUX) return(NULL)
    "Profil hors saison estivale (juin à septembre) — valeur à interpréter avec prudence."
  }

  observeEvent(ifa_habitat_raw(), {
    ifa <- ifa_habitat_raw()

    cle_courante <- as.character(lac_courant_rv())
    if (!is.null(params_sauvegardes_rv()[[cle_courante]])) return()

    # Sources automatiques remises par défaut (profil, spécimens, climat)
    reinitialiser_modes_src()

    if (is.null(ifa$inventaires) || nrow(ifa$inventaires) == 0) {
      updateNumericInput(session, "sup",          value = NA)
      updateNumericInput(session, "prof_max",     value = NA)
      updateNumericInput(session, "prof_moy",     value = NA)
      updateNumericInput(session, "conductivite", value = NA)
      updateNumericInput(session, "secchi",       value = NA)
      updateNumericInput(session, "ph_eau",       value = NA)
      return()
    }

    # Ligne de référence : inventaire par défaut (profil valide le plus récent),
    # sinon la première ligne. La morphométrie et les paramètres étant propres
    # au lac, ils sont identiques d'une ligne à l'autre. (Avant 2026-09 : si
    # aucun profil n'était valide, inv_defaut valait NA et le filtre renvoyait
    # une ligne entièrement NA — les champs étaient vidés.)
    cle_inv <- if (!is.na(ifa$inv_defaut)) ifa$inv_defaut else ifa$inventaires$inv_key[1]
    inv_row <- ifa$inventaires[ifa$inventaires$inv_key == cle_inv, ]
    if (nrow(inv_row) > 0) remplir_morpho_depuis_inv(session, inv_row[1, ])
  })

  # Changement d'inventaire : la thermocline et l'O2 suivent automatiquement
  # (therm_resolved / o2_resolved lisent inv_effectif()). La morphométrie, le
  # Secchi et le pH sont propres au lac : ils ne sont PLUS réécrits (avant
  # 2026-09, changer d'inventaire effaçait les modifications manuelles de ces
  # champs). Seule exception : la conductivité, quand elle provient du repli
  # sur le profil (aucune mesure CD dans Parametre) — elle dépend alors de
  # l'inventaire.
  observeEvent(input$ifa_inv_choisi, {
    ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
    req(!is.null(ifa), !is.null(ifa$inventaires), !is.null(input$ifa_inv_choisi))
    # (2026-09 v2) La conductivité est maintenant propre au lac (plus récente
    # entre Parametre et Profil) : plus rien à réécrire au changement
    # d'inventaire. Observateur conservé vide pour documenter le choix.
  }, ignoreInit = TRUE)

  # Ligne de référence (valeurs du fichier) pour l'inventaire effectif —
  # sert aux lignes de source sous Conductivité, Secchi et pH.
  inv_ligne_courante <- reactive({
    ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
    if (is.null(ifa) || is.null(ifa$inventaires) || nrow(ifa$inventaires) == 0) return(NULL)
    cle <- inv_effectif(ifa)
    if (is.na(cle)) cle <- ifa$inventaires$inv_key[1]
    ligne <- ifa$inventaires[ifa$inventaires$inv_key == cle, ]
    if (nrow(ligne) == 0) NULL else ligne[1, ]
  })

  # ---------------------------------------------------------------------------
  # RÉACTIFS — Inputs conditionnels
  # ---------------------------------------------------------------------------
  # ---------------------------------------------------------------------------
  # Linf (Touladi) — trois sources, choisies par mode_src$linf() :
  #   "file"      : spécimens du fichier (méthode de Lester, en LF) — défaut
  #   "theorique" : formule de Lester (éq. 1), à partir de la superficie
  #   "manual"    : valeur saisie dans le champ
  # En mode "file", s'il n'y a pas assez de spécimens, la valeur est NA et le
  # modèle applique la formule de Lester (resolve_linf) — comportement
  # inchangé, désormais affiché explicitement sous le champ.
  # ---------------------------------------------------------------------------
  linf_specimens <- reactive({
    pb <- tryCatch(pothal_brut(), error = function(e) NULL)
    if (is.null(pb) || is.null(pb$specimens))
      return(list(value = NA_real_, source = "fichier Potentiel halieutique non chargé",
                  n = 0L, note = ""))

    df_raw <- pb$specimens
    if (!("nolac" %in% names(df_raw)))
      return(list(value = NA_real_, source = "colonne 'No plan d'eau' introuvable (Specimens)",
                  n = 0L, note = ""))
    if (!("long_totale" %in% names(df_raw)))
      return(list(value = NA_real_, source = "colonne 'Long. totale max' introuvable (Specimens)",
                  n = 0L, note = ""))

    # Filtre sur le lac du fichier Potentiel halieutique (lac_courant_rv),
    # toutes années confondues. On lit la valeur serveur plutôt que
    # input$no_lac, qui n'est à jour qu'après l'aller-retour navigateur.
    nolac_val <- cle_lac(lac_courant_rv())
    df_f <- if (!is.na(nolac_val)) {
      df_raw[!is.na(df_raw$nolac) & df_raw$nolac == nolac_val, ]
    } else df_raw[0, ]

    # Filtre espèce active — un seul onglet Specimens couvre les 3 espèces
    if ("espece_code" %in% names(df_f))
      df_f <- df_f[!is.na(df_f$espece_code) &
                   toupper(trimws(df_f$espece_code)) == config()$code_ifa, ]

    # Longueur à la fourche de chaque poisson : mesurée si la colonne existe,
    # sinon convertie de la longueur totale (le modèle est calibré en LF).
    lt_vec <- suppressWarnings(as.numeric(df_f$long_totale))
    lf_mes <- if ("long_fourche" %in% names(df_f))
                suppressWarnings(as.numeric(df_f$long_fourche)) else rep(NA_real_, nrow(df_f))
    lf_mes[!is.na(lf_mes) & lf_mes <= 0] <- NA_real_
    lt_vec[!is.na(lt_vec) & lt_vec <= 0] <- NA_real_
    lf_vec <- ifelse(!is.na(lf_mes), lf_mes, lt_vers_lf(lt_vec))
    n_spec <- sum(!is.na(lf_vec))

    if (n_spec == 0L)
      return(list(value = NA_real_, source = "aucun spécimen", n = 0L, note = ""))

    est <- calc_linf_lester(lf_vec)
    if (is.na(est$value))
      return(list(value = NA_real_,
                  source = paste0("poissons \u2265 300 mm LF insuffisants (n = ", est$n,
                                  ", min. ", LINF_N_MIN, ")"),
                  n = est$n, note = ""))

    # value : en LONGUEUR TOTALE, unité de l'interface (champ et affichage).
    # resolve_linf() la reconvertit en LF pour le modèle.
    list(value    = round(lf_vers_lt(est$value), 1),
         value_lf = round(est$value, 1),
         source   = paste0("spécimens (n = ", est$n, " \u2265 300 mm LF, méthode de Lester)"),
         n        = est$n,
         note     = if (est$n < LINF_N_FIABLE)
                      paste0("Linf fragile : seulement ", est$n,
                             " poissons \u2265 300 mm — le rendement y est très sensible")
                    else "")
  })

  # Formule de Lester (éq. 1) — dépend seulement de la superficie
  linf_theorique <- reactive({
    sup_val <- input$sup
    if (is.null(sup_val) || is.na(sup_val) || sup_val <= 0) return(NA_real_)
    round(resolve_linf(NA_real_, sup_val)$value_lt, 1)   # affiché en LT
  })

  linf_resolved <- reactive({
    switch(mode_src$linf(),
      manual = {
        val <- input$linf_manual
        list(value  = if (!is.null(val) && !is.na(val) && val > 0) val else NA_real_,
             source = "saisie manuelle", n = NA_integer_, note = "")
      },
      theorique = list(value  = linf_theorique(),
                       source = "formule Lester (théorique)",
                       n = NA_integer_, note = ""),
      linf_specimens()
    )
  })


  # ---------------------------------------------------------------------------
  # DONNÉES CLIMATIQUES
  # ---------------------------------------------------------------------------
  # Rasters du dépôt seulement (donnees/climat). L'importation manuelle de
  # rasters a été retirée de l'interface (révision 2026-09) : sans raster ou
  # sans coordonnées, la valeur se saisit directement dans le champ.
  # catalogue_rasters() conserve ses arguments de téléversement, inutilisés.
  catalogue_climat <- reactive({
    catalogue_rasters(NULL, NULL)
  })

  n_annees_climat <- reactive({ as.integer(input$climat_fenetre %||% "10") })

  # Coordonnées du lac sélectionné (onglet Lacs). Toutes les lignes
  # d'inventaire d'un même lac portent les mêmes coordonnées : la première suffit.
  coord_fichier <- reactive({
    ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
    if (is.null(ifa) || is.null(ifa$inventaires) || nrow(ifa$inventaires) == 0)
      return(c(lat = NA_real_, lon = NA_real_))
    r1 <- ifa$inventaires[1, ]
    c(lat = if ("lat" %in% names(r1)) as.numeric(r1$lat) else NA_real_,
      lon = if ("lon" %in% names(r1)) as.numeric(r1$lon) else NA_real_)
  })

  # Coordonnées saisies (les DEUX champs requis) : priment sur le fichier.
  # Debounce : l'extraction relit les rasters, inutile de la lancer à chaque
  # chiffre tapé.
  coord_saisie <- debounce(reactive({
    la <- input$lat_manuelle; lo <- input$lon_manuelle
    if (is.null(la) || is.null(lo) || is.na(la) || is.na(lo)) c(lat = NA_real_, lon = NA_real_)
    else c(lat = la, lon = lo)
  }), 800)

  coord_lac <- reactive({
    cs <- coord_saisie()
    if (!is.na(cs[["lat"]]) && !is.na(cs[["lon"]])) return(cs)
    coord_fichier()
  })

  output$src_coord <- renderUI({
    la <- input$lat_manuelle; lo <- input$lon_manuelle
    cf <- coord_fichier()
    n_saisis <- sum(!is.na(c(la %||% NA, lo %||% NA)))
    fich_txt <- if (!is.na(cf[["lat"]]) && !is.na(cf[["lon"]]))
      paste0(fmt_nb(cf[["lat"]], 4), ", ", fmt_nb(cf[["lon"]], 4)) else NULL
    # Au Québec, la longitude est négative (hémisphère ouest) : une valeur
    # positive est presque toujours un signe « − » oublié. Vérification de
    # signe seulement — l'appartenance à la grille est contrôlée à l'extraction.
    alerte_signe <- if (!is.null(lo) && !is.na(lo) && lo > 0)
      msg_ui("warning", "Longitude positive — au Québec, la longitude est négative (ouest).")
    tagList(
      if (n_saisis == 2)
        div(class = "src-ligne", paste0("Coordonnées saisies",
            if (!is.null(fich_txt)) paste0(" (onglet Lacs : ", fich_txt, ")") else ""))
      else if (n_saisis == 1)
        msg_ui("warning", "Saisir la latitude ET la longitude pour les utiliser.")
      else if (!is.null(fich_txt))
        div(class = "src-ligne", paste0("Onglet Lacs : ", fich_txt))
      else
        div(class = "src-ligne", "Aucune coordonnée — saisir pour extraire le climat."),
      alerte_signe)
  })

  # Une extraction par variable. Chaque appel relit n rasters sur disque : les
  # réactifs ne se réévaluent que si le lac, les fichiers ou la fenêtre changent.
  climat_tmoy <- reactive({
    co <- coord_lac()
    extraire_climat(co[["lat"]], co[["lon"]], catalogue_climat()$catalogue,
                    "TMOY", n_annees_climat())
  })
  climat_djc5 <- reactive({
    co <- coord_lac()
    extraire_climat(co[["lat"]], co[["lon"]], catalogue_climat()$catalogue,
                    "DJC5", n_annees_climat())
  })

  # T° air — deux sources, choisies par mode_src$tair() :
  #   "climat" : raster TMOY au point du lac (fenêtre choisie) ; à défaut, la
  #              colonne temp_air_moy de l'onglet Lacs si elle existe
  #   "manual" : valeur saisie
  # Aucune valeur déduite des degrés-jours (régression retirée) : sans raster,
  # sans colonne et sans saisie, la valeur est absente — jamais fabriquée.
  tair_resolu <- reactive({
    if (identical(mode_src$tair(), "manual")) {
      ta <- input$T_air
      return(list(value = if (!is.null(ta) && !is.na(ta)) ta else NA_real_,
                  source = "saisie manuelle", annees = integer(0), motif = NA_character_))
    }
    cl <- climat_tmoy()
    if (!is.na(cl$valeur))
      return(list(value = cl$valeur, source = "climat", annees = cl$annees, motif = cl$motif))
    ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
    t_lacs <- if (!is.null(ifa) && !is.null(ifa$inventaires) && "t_air" %in% names(ifa$inventaires))
      suppressWarnings(as.numeric(ifa$inventaires$t_air[1])) else NA_real_
    if (!is.na(t_lacs))
      return(list(value = t_lacs, source = "lacs", annees = integer(0), motif = cl$motif))
    list(value = NA_real_, source = "aucune", annees = integer(0), motif = cl$motif)
  })

  # Degrés-jours (DJC5) — valeur BRUTE (non divisée par 1000) ; mêmes modes.
  g_resolu <- reactive({
    if (identical(mode_src$g(), "manual")) {
      g <- input$degres_jours_g
      return(list(value = if (!is.null(g) && !is.na(g)) g else NA_real_,
                  source = "saisie manuelle", annees = integer(0), motif = NA_character_))
    }
    cl <- climat_djc5()
    list(value = cl$valeur, source = if (is.na(cl$valeur)) "aucune" else "climat",
         annees = cl$annees, motif = cl$motif)
  })

  # Valeurs effectives lues par les modèles et le repli thermocline
  t_air_effectif <- reactive(tair_resolu()$value)
  g_effectif     <- reactive(g_resolu()$value)

  # Thermocline — quatre sources, choisies par mode_src$therm() :
  #   "ifa"       : profil de l'inventaire, bas du métalimnion (défaut)
  #   "mediane"   : médiane du bas du métalimnion des profils valides
  #                 d'août-septembre du lac (au moins N_MIN_MEDIANE_DTH)
  #   "theorique" : formule de Lester (éq. 33 = Shuter et coll. 1983), comme
  #                 le script 05b. La valeur est affichée dans le champ, mais
  #                 les modèles reçoivent NA (voir dth_modele()) et appliquent
  #                 leur formule interne, pour que la source soit étiquetée
  #                 « théorique » et non « observé ».
  #   "manual"    : valeur saisie
  # Profondeur théorique (Lester éq. 33 = Shuter et coll. 1983) — calculée dès
  #   que possible : valeur du mode « theorique », repli affiché sinon, et
  #   valeur proposée dans le lien « Formule Lester » sous le champ.
  dth_theorique <- reactive({
    A <- input$sup; Dmn <- input$prof_moy; Dmax <- input$prof_max; ta <- t_air_effectif()
    if (is.null(A) || is.null(Dmn) || is.null(Dmax)) return(NA_real_)
    if (is.na(A) || is.na(Dmn) || is.na(Dmax) || is.na(ta) || A <= 0 || Dmn <= 0 || Dmax <= 0)
      return(NA_real_)
    val <- 3.26 * (A^0.109) * (Dmn^0.213) * exp(-0.0263 * ta)
    if (is.finite(val) && val > 0 && val < Dmax) round(val, 2) else NA_real_
  })

  # Médiane du bas du métalimnion des profils valides d'août-septembre du lac.
  #   Même sélection de station et même détection que le mode « ifa » ; seuls
  #   les profils stratifiés comptent. value = NA sous N_MIN_MEDIANE_DTH.
  dth_mediane_ete <- reactive({
    vide <- list(value = NA_real_, n = 0L, dates = character(0), valeurs = numeric(0))
    ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
    if (is.null(ifa) || is.null(ifa$inventaires) || length(ifa$profils) == 0) return(vide)
    inv <- ifa$inventaires
    inv <- inv[inv$profil_valide & !is.na(inv$mois) & inv$mois %in% MOIS_MEDIANE_DTH, ]
    if (nrow(inv) == 0) return(vide)
    res <- lapply(seq_len(nrow(inv)), function(i) {
      p <- ifa$profils[[inv$inv_key[i]]]
      if (is.null(p) || nrow(p) < 5L) return(NULL)
      th <- detect_thermocline_norm(p)
      if (th$statut != "stratifie" || is.na(th$z_hypo)) return(NULL)
      data.frame(date = inv$date_label[i], z = th$z_hypo, stringsAsFactors = FALSE)
    })
    res <- do.call(rbind, Filter(Negate(is.null), res))
    if (is.null(res) || nrow(res) == 0) return(vide)
    list(value   = if (nrow(res) >= N_MIN_MEDIANE_DTH) stats::median(res$z) else NA_real_,
         n       = nrow(res),
         dates   = res$date,
         valeurs = res$z)
  })

  therm_resolved <- reactive({
    calc_dth_theo <- function() dth_theorique()

    if (identical(mode_src$therm(), "mediane")) {
      md <- dth_mediane_ete()
      return(list(value      = md$value,
                  source     = paste0("médiane de ", md$n, " profil(s) d'août-septembre"),
                  date_label = NULL,
                  details    = md,
                  theorique  = calc_dth_theo(),
                  note       = if (is.na(md$value))
                                 "Moins de 2 profils valides en août-septembre — repli théorique (Shuter)."
                               else ""))
    }

    if (identical(mode_src$therm(), "theorique")) {
      theo <- calc_dth_theo()
      return(list(value      = theo,
                  source     = "formule Lester (éq. 33, Shuter et coll. 1983)",
                  date_label = NULL,
                  details    = NULL,
                  theorique  = theo,
                  note       = if (is.na(theo)) "T° de l'air ou morphométrie requise." else ""))
    }

    if (identical(mode_src$therm(), "manual")) {
      val <- input$therm_manual
      list(value      = if (!is.null(val) && !is.na(val) && val > 0) val else NA_real_,
           source     = "saisie manuelle",
           date_label = NULL,
           details    = NULL,
           theorique  = calc_dth_theo(),
           note       = "")
    } else therm_profil()
  })

  # Thermocline du profil de l'inventaire sélectionné (mode « ifa »), calculée
  # quel que soit le mode actif : sert aussi à la pastille « Profil ».
  therm_profil <- reactive({
    calc_dth_theo <- function() dth_theorique()
    # Mode IFA : utiliser le profil de l'inventaire sélectionné
    ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
    if (is.null(ifa) || is.null(ifa$inventaires))
      return(list(value = NA_real_, source = "IFA : fichier non chargé",
                  date_label = NULL, details = NULL, theorique = calc_dth_theo(), note = ""))

    # Clé d'inventaire : sélection de l'utilisateur si elle appartient au
    # lac courant, sinon l'inventaire par défaut (voir inv_effectif())
    inv_key <- inv_effectif(ifa)

    if (is.na(inv_key) || is.null(ifa$profils[[inv_key]]))
      return(list(value   = NA_real_,
                  source  = "IFA : aucun inventaire avec profil valide",
                  date_label = NULL, details = NULL,
                  theorique  = calc_dth_theo(),
                  note    = "Repli sur la thermocline théorique (Shuter)."))

    profil_sel <- ifa$profils[[inv_key]]
    if (nrow(profil_sel) < 5L)
      return(list(value   = NA_real_,
                  source  = paste0("IFA (inventaire ", inv_key, ") : moins de 5 points"),
                  date_label = NULL, details = NULL,
                  theorique  = calc_dth_theo(),
                  note    = "Repli sur la thermocline théorique (Shuter)."))

    th <- detect_thermocline_norm(profil_sel)
    inv_info <- ifa$inventaires[ifa$inventaires$inv_key == inv_key, ]
    date_lbl <- if (nrow(inv_info) > 0) inv_info$date_label[1] else inv_key

    if (th$statut != "stratifie" || is.na(th$z_hypo))
      return(list(value   = NA_real_,
                  source  = paste0("IFA (", date_lbl, ") : ", th$raison),
                  date_label = date_lbl, details = th,
                  theorique  = calc_dth_theo(),
                  note    = "Repli sur la thermocline théorique (Shuter)."))

    # Dth = bas du métalimnion (échelle de la formule de Shuter, voir
    # detect_thermocline_norm()). Le gradient maximal est affiché en info.
    list(value      = th$z_hypo,
         source     = paste0("IFA (", date_lbl, ") — bas du métalimnion à ",
                          th$z_hypo, " m (métalimnion ", th$z_thermo_top, "–",
                          th$z_thermo_bot, " m ; gradient max. à ",
                          fmt_nb(th$z_grad_max, 1), " m)"),
         date_label = date_lbl,
         details    = th,
         theorique  = NA_real_,
         note       = "")
  })

  # Thermocline passée aux modèles (Dth_obs). En mode « theorique », NA : les
  # modèles appliquent eux-mêmes la formule de Shuter avec la même T° de
  # l'air, ce qui donne la même valeur et l'étiquette « théorique ».
  dth_modele <- reactive({
    if (identical(mode_src$therm(), "theorique")) return(NA_real_)
    tryCatch(therm_resolved()$value, error = function(e) NA_real_)
  })

  # Résolution de la réduction O2 (Omble, Valin/Vaillancourt) — même patron
  # que therm_resolved() : source manuelle ou profil IFA (interpolé via
  # detect_o2_sous_5ppm()), avec repli explicite si le profil est absent ou
  # sans lecture d'oxygène valide. Retourne $value = m_sous_5ppm (jamais un
  # % directement — la conversion se fait dans calc_reduction_o2_valin(),
  # appelée depuis le bassin commun).
  o2_resolved <- reactive({
    if (identical(mode_src$o2(), "manual")) {
      # Depuis 2026-09, tous les champs restent dans le DOM (conditionalPanel) :
      # input$o2_metres_sous_5ppm n'est plus NULL en pratique. La normalisation
      # NULL -> NA est conservée par prudence (appel sans condition, pour
      # toutes les espèces, depuis results()).
      val <- input$o2_metres_sous_5ppm
      if (is.null(val)) val <- NA_real_
      return(list(value = if (!is.na(val) && val >= 0) val else NA_real_,
                  source = "saisie manuelle", note = ""))
    }

    ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
    if (is.null(ifa) || is.null(ifa$inventaires))
      return(list(value = NA_real_, source = "IFA : fichier non chargé", note = ""))

    inv_key <- inv_effectif(ifa)

    if (is.na(inv_key) || is.null(ifa$profils[[inv_key]]))
      return(list(value = NA_real_,
                  source = "IFA : aucun inventaire avec profil valide",
                  note = "Réduction O2 ignorée — saisir manuellement au besoin."))

    profil_sel <- ifa$profils[[inv_key]]
    od <- detect_o2_sous_5ppm(profil_sel, input$prof_max)
    inv_info <- ifa$inventaires[ifa$inventaires$inv_key == inv_key, ]
    date_lbl <- if (nrow(inv_info) > 0) inv_info$date_label[1] else inv_key

    if (od$statut != "ok" || is.na(od$m_sous_5ppm))
      return(list(value = NA_real_,
                  source = paste0("IFA (", date_lbl, ") : ", od$raison),
                  note = "Réduction O2 ignorée — saisir manuellement au besoin."))

    # Q3 (2026-12-15) : comptage par mètre ; Q13 : partie non évaluée signalée
    list(value  = od$m_sous_5ppm,
         source = paste0("IFA (", date_lbl, ") — ", fmt_m(od$m_sous_5ppm),
                         " m sous 5 ppm, comptage par mètre de 0 à ",
                         fmt_m(od$z_bas + od$non_evalue), " m",
                         texte_non_evalue(od$z_bas, od$non_evalue)),
         z_bas = od$z_bas, non_evalue = od$non_evalue, note = "")
  })

  # Habitat T°/O2 (Valin-Gélinas, 2026-12-14) — même patron que o2_resolved(),
  # même inventaire (inv_effectif). $value = m inadéquats (T >= 18 °C ou
  # O2 < 5 ppm) ; la conversion en % se fait dans le bassin commun.
  habitat_resolved <- reactive({
    if (identical(mode_src$habitat(), "manual")) {
      val <- input$habitat_m_inadequats
      if (is.null(val)) val <- NA_real_
      return(list(value = if (!is.na(val) && val >= 0) val else NA_real_,
                  source = "saisie manuelle", z_haut = NA_real_, z_bas = NA_real_, note = ""))
    }
    ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
    if (is.null(ifa) || is.null(ifa$inventaires))
      return(list(value = NA_real_, source = "IFA : fichier non chargé", note = ""))
    inv_key <- inv_effectif(ifa)
    if (is.na(inv_key) || is.null(ifa$profils[[inv_key]]))
      return(list(value = NA_real_, source = "IFA : aucun inventaire avec profil valide",
                  note = "Valin-Gélinas indisponible — saisir manuellement au besoin."))
    hd <- detect_habitat_gelinas(ifa$profils[[inv_key]], input$prof_max)
    inv_info <- ifa$inventaires[ifa$inventaires$inv_key == inv_key, ]
    date_lbl <- if (nrow(inv_info) > 0) inv_info$date_label[1] else inv_key
    if (hd$statut != "ok" || is.na(hd$m_inadequats))
      return(list(value = NA_real_, source = paste0("IFA (", date_lbl, ") : ", hd$raison),
                  note = "Valin-Gélinas indisponible — saisir manuellement au besoin."))
    list(value  = hd$m_inadequats,
         source = paste0("IFA (", date_lbl, ") — ", fmt_m(hd$m_inadequats),
                         " m inadéquats, comptage par mètre de 0 à ",
                         fmt_m(hd$z_bas + hd$non_evalue), " m",
                         texte_non_evalue(hd$z_bas, hd$non_evalue)),
         z_haut = hd$z_haut, z_bas = hd$z_bas, non_evalue = hd$non_evalue, note = "")
  })

  # ---------------------------------------------------------------------------
  # CHAMPS « SOURCÉS » — valeur pré-remplie, modifiable, source affichée
  #
  #   Remplace les boutons radio « Saisir / Habitat / Calculer / Formule
  #   Lester / Climat » (révision 2026-09). Pour chaque variable :
  #     - mode_src[[cle]]() : source retenue ("manual" ou une source auto) ;
  #     - hors mode manuel, la valeur de la source est POUSSÉE dans le champ ;
  #     - si l'utilisateur tape une valeur différente, le mode passe à
  #       "manual" (détection ci-dessous) ;
  #     - la ligne sous le champ (output$src_<id>) affiche la source et offre
  #       les autres sources en lien (input$src_switch).
  #
  #   Difficulté : Shiny ne distingue pas une valeur tapée d'une valeur
  #   poussée par updateNumericInput() — les deux reviennent par input$<id>.
  #   On conserve donc l'historique des dernières valeurs poussées : une valeur
  #   reçue qui y figure est un simple retour de pré-remplissage. Un historique
  #   (plutôt que la seule dernière valeur) couvre le cas où deux mises à jour
  #   se suivent avant le retour de la première (ex. changement de lac :
  #   superficie puis spécimens). L'observateur de détection a une priorité
  #   plus haute que celui qui pousse, pour comparer avant d'enregistrer la
  #   prochaine valeur.
  # ---------------------------------------------------------------------------
  CHAMPS_SOURCES <- list(
    linf  = list(id = "linf_manual",         defaut = "file",   dec = 1),
    therm = list(id = "therm_manual",        defaut = "ifa",    dec = 2),
    o2    = list(id = "o2_metres_sous_5ppm", defaut = "ifa",    dec = 1),
    habitat = list(id = "habitat_m_inadequats", defaut = "ifa",  dec = 1),
    tair  = list(id = "T_air",               defaut = "climat", dec = 2),
    g     = list(id = "degres_jours_g",      defaut = "climat", dec = 1)
  )
  mode_src <- lapply(CHAMPS_SOURCES, function(ch) reactiveVal(ch$defaut))
  resolu_src <- list(linf = linf_resolved, therm = therm_resolved,
                     o2 = o2_resolved, habitat = habitat_resolved,
                     tair = tair_resolu, g = g_resolu)

  historique_src <- lapply(CHAMPS_SOURCES, function(ch) reactiveVal(numeric(0)))

  # Valeurs de repli affichées quand la source automatique est vide (2026-09-30)
  valeur_repli <- list(linf  = function() linf_theorique(),
                       therm = function() dth_theorique())

  # Champ en gris italique quand sa valeur vient d'une formule (repli ou choix)
  observe({
    linf_calc <- !identical(mode_src$linf(), "manual") &&
                 (identical(mode_src$linf(), "theorique") || is.na(linf_specimens()$value))
    tp <- tryCatch(therm_profil(), error = function(e) NULL)
    therm_calc <- switch(mode_src$therm(),
                         manual    = FALSE,
                         theorique = TRUE,
                         mediane   = is.na(dth_mediane_ete()$value),
                         ifa       = is.null(tp) || is.na(tp$value),
                         TRUE)
    session$sendCustomMessage("champ_calcule", list(id = "linf_manual",  on = linf_calc))
    session$sendCustomMessage("champ_calcule", list(id = "therm_manual", on = therm_calc))
  })

  reinitialiser_modes_src <- function() {
    for (cle in names(CHAMPS_SOURCES)) mode_src[[cle]](CHAMPS_SOURCES[[cle]]$defaut)
  }

  valeur_dans <- function(v, hist) {
    if (length(hist) == 0) return(FALSE)
    if (is.null(v) || length(v) == 0 || is.na(v)) return(any(is.na(hist)))
    any(!is.na(hist) & abs(hist - v) < 1e-6)
  }

  pousser_src <- function(cle, v) {
    ch <- CHAMPS_SOURCES[[cle]]
    v  <- if (is.null(v) || length(v) == 0 || is.na(v)) NA_real_ else round(as.numeric(v), ch$dec)
    # Historique : on n'empile pas deux fois la même valeur de suite (les
    # sources se réévaluent souvent à valeur identique), pour qu'une valeur
    # encore en transit ne soit pas chassée de l'historique par des doublons.
    hist <- historique_src[[cle]]()
    if (length(hist) == 0 || !valeur_dans(v, utils::tail(hist, 1)))
      historique_src[[cle]](utils::tail(c(hist, v), 6))
    updateNumericInput(session, ch$id, value = v)
  }

  for (cle_src in names(CHAMPS_SOURCES)) local({
    cle <- cle_src
    id  <- CHAMPS_SOURCES[[cle]]$id

    # Pré-remplissage : hors mode manuel, le champ suit la source
    observe({
      if (identical(mode_src[[cle]](), "manual")) return()
      v <- tryCatch(resolu_src[[cle]]()$value, error = function(e) NA_real_)
      # Sans valeur mesurée, le champ affiche la valeur de repli réellement
      # utilisée par le modèle (formule de Lester) plutôt que de rester vide
      if (is.na(v) && !is.null(valeur_repli[[cle]]))
        v <- tryCatch(valeur_repli[[cle]](), error = function(e) NA_real_)
      isolate(pousser_src(cle, v))
    })

    # Détection d'une saisie : valeur reçue absente de l'historique des
    # valeurs poussées -> bascule en saisie manuelle
    observeEvent(input[[id]], {
      if (identical(mode_src[[cle]](), "manual")) return()
      if (!valeur_dans(input[[id]], historique_src[[cle]]())) mode_src[[cle]]("manual")
    }, ignoreInit = TRUE, ignoreNULL = FALSE, priority = 10)
  })

  # Liens de la ligne de source : retour à une source automatique
  observeEvent(input$src_switch, {
    s <- input$src_switch
    if (!is.null(s$cle) && !is.null(mode_src[[s$cle]]) && !is.null(s$mode))
      mode_src[[s$cle]](s$mode)
  })

  # Éléments d'affichage de la ligne de source
  lien_src <- function(cle, mode, libelle) {
    tags$a(href = "#",
           onclick = sprintf(paste0("Shiny.setInputValue('src_switch', ",
                                    "{cle: '%s', mode: '%s', n: Math.random()}, ",
                                    "{priority: 'event'}); return false;"), cle, mode),
           libelle)
  }
  # Pastilles de choix de source (2026-09-30).
  #   actif : source utilisée (colorée, non cliquable)
  #   dispo : FALSE -> grisée, avec la raison en infobulle (info)
  #   js    : action JS de remplacement (ex. défiler vers un autre champ)
  pastille <- function(cle, mode, libelle, actif = FALSE, dispo = TRUE, info = NULL, js = NULL) {
    if (actif) return(tags$span(class = "pastille active", title = info, libelle))
    if (!dispo && is.null(js)) return(tags$span(class = "pastille inactive", title = info, libelle))
    onclick <- if (!is.null(js)) paste0(js, " return false;") else
      sprintf(paste0("Shiny.setInputValue('src_switch', ",
                     "{cle: '%s', mode: '%s', n: Math.random()}, ",
                     "{priority: 'event'}); return false;"), cle, mode)
    tags$a(href = "#", class = paste("pastille", if (!dispo) "inactive"),
           title = info, onclick = onclick, libelle)
  }
  rangee_pastilles <- function(..., texte = NULL, alerte = NULL) {
    alerte <- alerte[!is.na(alerte) & nzchar(alerte)]
    div(class = "src-pastilles",
        if (!is.null(texte)) span(class = "src-texte", texte),
        Filter(Negate(is.null), list(...)),
        if (length(alerte) > 0)
          span(class = "pastille-alerte", title = paste(alerte, collapse = " "), "\u26a0"))
  }

  ligne_src <- function(texte, liens = list(), alerte = NULL) {
    liens <- Filter(Negate(is.null), liens)
    tagList(
      div(class = "src-ligne",
          span(texte),
          lapply(liens, function(l) tagList(span(" \u00b7 "), l))),
      if (!is.null(alerte) && nzchar(alerte))
        div(class = "msg-var msg-warning", alerte) else NULL
    )
  }
  maj1 <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))
  fmt_annees <- function(annees) {
    if (length(annees) == 0) return("")
    if (length(annees) == 1) paste0("année ", annees)
    else paste0("moy. ", min(annees), "\u2013", max(annees), " (", length(annees), " ans)")
  }

  # --- Linf ---------------------------------------------------------------
  output$src_linf_manual <- renderUI({
    m    <- mode_src$linf()
    spec <- linf_specimens()
    theo <- linf_theorique()
    spec_ok <- !is.na(spec$value)
    # Source réellement utilisée par le modèle
    actif <- if (identical(m, "manual") && !is.null(input$linf_manual) && !is.na(input$linf_manual)) "manual"
             else if (identical(m, "theorique") || !spec_ok) "theorique" else "file"
    p_spec <- pastille("linf", "file",
                       if (spec_ok) paste0("Spécimens ", fmt_nb(spec$value, 0), " (n = ", spec$n, ")")
                       else "Spécimens",
                       actif = actif == "file", dispo = spec_ok,
                       info = if (spec_ok) spec$source else maj1(spec$source))
    p_theo <- pastille("linf", "theorique",
                       if (!is.na(theo)) paste0("Lester ", fmt_nb(theo, 0),
                                               if (actif == "theorique" && identical(m, "file")) " (repli)")
                       else "Lester",
                       actif = actif == "theorique", dispo = !is.na(theo),
                       info = if (is.na(theo)) "Superficie requise" else
                         "Formule de Lester (éq. 1), selon la superficie — valeur en longueur totale")
    rangee_pastilles(texte = if (actif == "manual") "Saisie \u00b7" else NULL,
                     p_spec, p_theo,
                     alerte = if (actif == "file") spec$note else NULL)
  })

  # --- Thermocline ----------------------------------------------------------
  output$src_therm_manual <- renderUI({
    m    <- mode_src$therm()
    tp   <- tryCatch(therm_profil(), error = function(e) NULL)
    md   <- dth_mediane_ete()
    theo <- dth_theorique()
    prof_ok <- !is.null(tp) && !is.na(tp$value)
    med_ok  <- !is.na(md$value)
    # Source réellement utilisée : un mode automatique sans valeur retombe sur
    # la formule (les modèles reçoivent NA et appliquent Shuter)
    v_man <- input$therm_manual
    actif <- if (identical(m, "manual") && !is.null(v_man) && !is.na(v_man)) "manual"
             else if (identical(m, "ifa") && prof_ok) "ifa"
             else if (identical(m, "mediane") && med_ok) "mediane" else "theorique"
    repli <- actif == "theorique" && !identical(m, "theorique")

    # Profil : raison d'indisponibilité en infobulle
    info_prof <- if (prof_ok) paste0("Profil du ", tp$date_label, " — bas du métalimnion (",
                                     tp$details$z_thermo_top, "\u2013", tp$details$z_thermo_bot, " m)")
                 else if (is.null(tp)) "Aucun profil"
                 else maj1(sub("^IFA( \\([^)]*\\))? ?: ?", "", tp$source))
    p_prof <- pastille("therm", "ifa",
                       if (prof_ok) paste0("Profil ", fmt_nb(tp$value, 1)) else "Profil",
                       actif = actif == "ifa", dispo = prof_ok, info = info_prof)
    p_med <- pastille("therm", "mediane",
                      if (med_ok) paste0("Médiane ", fmt_nb(md$value, 1), " (", md$n, ")") else "Médiane",
                      actif = actif == "mediane", dispo = med_ok,
                      info = if (med_ok)
                        paste0("Médiane du bas du métalimnion des profils d'août-septembre : ",
                               paste0(sub(" \u2014.*$", "", md$dates), " : ", md$valeurs, " m",
                                      collapse = " ; "))
                      else if (md$n == 1) "Un seul profil valide en août-septembre (2 requis)"
                      else "Aucun profil valide en août-septembre")
    # Lester : sans T° de l'air, la pastille mène au champ de T° (plus bas)
    p_theo <- if (!is.na(theo))
      pastille("therm", "theorique", paste0("Lester ", fmt_nb(theo, 1), if (repli) " (repli)"),
               actif = actif == "theorique",
               info = "Formule de Lester (éq. 33, Shuter et coll. 1983)")
    else
      pastille("therm", "theorique", "Lester : T\u00b0 air requise \u2193", dispo = FALSE,
               info = paste0("La formule demande la T\u00b0 moyenne de l'air (section Données climatiques) : ",
                             "saisir les coordonnées du lac pour l'extraire des rasters Info-Climat, ",
                             "ou saisir la température."),
               js = "allerAuChamp('T_air');")

    # Alertes : écart > 25 % avec la formule, profil hors saison
    v_act <- switch(actif, ifa = tp$value, mediane = md$value, manual = v_man, NA_real_)
    ecart <- if (!is.na(theo) && theo > 0 && !is.na(v_act)) (v_act - theo) / theo else NA_real_
    al_ecart <- if (!is.na(ecart) && abs(ecart) > 0.25)
      paste0("Écart de ", fmt_nb(100 * ecart, 0), " % avec la formule de Lester (",
             fmt_nb(theo, 1), " m) : vérifier les profils, privilégier la fin de l'été.")
    al_saison <- if (actif == "ifa") alerte_hors_saison()

    rangee_pastilles(texte = if (actif == "manual") "Saisie \u00b7" else NULL,
                     p_prof, p_med, p_theo, alerte = c(al_ecart, al_saison))
  })

  # --- O2 (Omble) -----------------------------------------------------------
  output$src_o2_metres_sous_5ppm <- renderUI({
    m  <- mode_src$o2()
    o2 <- tryCatch(o2_resolved(), error = function(e) NULL)
    req(!is.null(o2))
    profil_dispo <- {
      ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
      !is.null(ifa) && !is.na(inv_effectif(ifa))
    }
    lien_profil <- if (profil_dispo) lien_src("o2", "ifa", "\u21ba Profil") else NULL
    if (identical(m, "manual")) {
      v <- input$o2_metres_sous_5ppm
      if (is.null(v) || is.na(v))
        ligne_src("Champ vide — réduction O\u2082 non appliquée", list(lien_profil))
      else ligne_src("Saisie manuelle", list(lien_profil))
    } else if (!is.na(o2$value)) {
      date_lbl <- sub("^IFA \\(([^)]*)\\).*$", "\\1", o2$source)
      # B13 : lectures d'O2 invraisemblables (> SEUIL_O2_MAX mg/L), sans doute
      # des % de saturation saisis dans la colonne des mg/L
      alerte_o2 <- {
        ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
        k   <- if (!is.null(ifa)) inv_effectif(ifa) else NA_character_
        dov <- if (!is.na(k) && !is.null(ifa$profils[[k]])) ifa$profils[[k]]$do else numeric(0)
        if (any(!is.na(dov) & dov > SEUIL_O2_MAX))
          paste0("Oxygène > ", SEUIL_O2_MAX, " mg/L dans ce profil — probablement des % de ",
                 "saturation : vérifier les données.") else NULL
      }
      ligne_src(paste0("Profil du ", date_lbl, " (comptage par mètre)"),
                alerte = paste(c(alerte_o2, alerte_non_evalue(o2), alerte_hors_saison()),
                               collapse = " "))
    } else {
      ligne_src("Aucun profil d'oxygène exploitable — réduction O\u2082 non appliquée")
    }
  })

  # --- Habitat T°/O2 (Omble, Valin-Gélinas) ---------------------------------
  output$src_habitat_m_inadequats <- renderUI({
    m  <- mode_src$habitat()
    hb <- tryCatch(habitat_resolved(), error = function(e) NULL)
    req(!is.null(hb))
    profil_dispo <- {
      ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
      !is.null(ifa) && !is.na(inv_effectif(ifa))
    }
    lien_profil <- if (profil_dispo) lien_src("habitat", "ifa", "\u21ba Profil") else NULL
    if (identical(m, "manual")) {
      v <- input$habitat_m_inadequats
      if (is.null(v) || is.na(v))
        ligne_src("Champ vide — Valin-Gélinas indisponible", list(lien_profil))
      else ligne_src("Saisie manuelle", list(lien_profil))
    } else if (!is.na(hb$value)) {
      date_lbl <- sub("^IFA \\(([^)]*)\\).*$", "\\1", hb$source)
      ligne_src(paste0("Profil du ", date_lbl, " (comptage par mètre)"),
                alerte = paste(c(alerte_non_evalue(hb), alerte_hors_saison()), collapse = " "))
    } else {
      ligne_src("Aucun profil avec température et O\u2082 — Valin-Gélinas indisponible")
    }
  })

  # --- Messages climatiques --------------------------------------------------
  # extraire_climat() renvoie un motif technique préfixé de l'année
  # (« 2024 : cellule sans valeur (NoData)… »). On le traduit en consigne
  # courte, orientée vers l'action. Cas fréquents dans les fichiers réels :
  #   - coordonnées absentes de l'onglet Lacs (ex. R08 : 143 lacs sur 2 969 après le repli entre UE — vérifié 2026-09-29) ;
  #   - point hors de la grille Info-Climat, qui ne couvre que le Québec (ex.
  #     lac Abitibi, dont le point de référence, à -79,71°, est à l'ouest de
  #     la frontière Québec–Ontario, vers -79,52°).
  motif_climat <- function(motif) {
    if (!isTRUE(pothal_actif_rv()) || !isTruthy(lac_courant_rv())) return("")
    if (is.null(motif) || is.na(motif)) return("Aucune donnée climatique")
    if (grepl("coordonn", motif))              return("Coordonnées absentes du fichier")
    if (grepl("NoData|emprise", motif))
      return("Aucune valeur climatique à l'emplacement du lac (hors de la grille Info-Climat)")
    if (grepl("aucun raster", motif))          return("Aucun raster climatique disponible")
    if (grepl("terra", motif))                 return("Extraction impossible (paquet terra absent)")
    "Extraction impossible"
  }
  msg_saisir <- function(motif, justification) {
    debut <- if (nzchar(motif)) paste0(motif, " — saisir la valeur") else "Saisir la valeur"
    div(class = "msg-var msg-warning", paste0(debut, " (", justification, ")."))
  }
  # Valeur obtenue mais certaines années de la fenêtre sans valeur au point
  alerte_annees <- function(motif, annees) {
    if (is.null(motif) || is.na(motif) || length(annees) == 0) return(NULL)
    paste0(maj1(motif), " à cet emplacement — moyenne sur les années disponibles.")
  }

  # --- T° air ---------------------------------------------------------------
  output$src_T_air <- renderUI({
    m  <- mode_src$tair()
    tr <- tair_resolu()
    lien_clim <- lien_src("tair", "climat", "\u21ba Info-Climat")
    justif <- if (identical(espece_active_rv(), "touladi"))
      "requise pour Lester 2021" else "facultative — sert au repli de la thermocline"
    if (identical(m, "manual")) {
      if (is.na(tr$value)) ligne_src(paste0("Champ vide — ", justif), list(lien_clim))
      else ligne_src("Saisie manuelle", list(lien_clim))
    } else if (identical(tr$source, "climat")) {
      ligne_src(paste0("Info-Climat, ", fmt_annees(tr$annees)),
                alerte = alerte_annees(tr$motif, tr$annees))
    } else if (identical(tr$source, "lacs")) {
      ligne_src("Onglet Lacs (colonne temp_air_moy)")
    } else {
      msg_saisir(motif_climat(tr$motif), justif)
    }
  })

  # --- DJC5 (Doré) ------------------------------------------------------------
  output$src_degres_jours_g <- renderUI({
    m  <- mode_src$g()
    gr <- g_resolu()
    lien_clim <- lien_src("g", "climat", "\u21ba Info-Climat")
    # Bornes calées sur l'étendue de la grille Info-Climat (170 à 2777 sur
    # DJC5_2024), élargies : elles servent à attraper une valeur divisée par
    # 1000 par erreur (1,825 au lieu de 1825), pas à valider la donnée.
    alerte_plage <- if (!is.na(gr$value) && gr$value > 0 && (gr$value < 100 || gr$value > 3500))
      paste0("Hors plage attendue (100 à 3500) — vérifier que la valeur brute a été saisie, ",
             "non divisée par 1000.") else NULL
    if (identical(m, "manual")) {
      if (is.na(gr$value))
        ligne_src("Champ vide — modèle Lester 2002 indisponible", list(lien_clim))
      else ligne_src("Saisie manuelle", list(lien_clim), alerte = alerte_plage)
    } else if (!is.na(gr$value)) {
      ligne_src(paste0("Info-Climat, ", fmt_annees(gr$annees)),
                alerte = c(alerte_plage, alerte_annees(gr$motif, gr$annees))[1])
    } else {
      msg_saisir(motif_climat(gr$motif), "requise pour Lester 2002")
    }
  })

  # ---------------------------------------------------------------------------
  # RÉACTIFS — Données d'exploitation (pipeline IFA)
  #
  # exploit_raw      : lecture + normalisation des colonnes
  # exploit_filtered : filtre nolac + espèce SANA
  # exploit_edited_rv: reactiveVal — permet la correction manuelle de la masse
  # exploit_data     : colonnes calculées (rendement, succès, pression, masse)
  # ---------------------------------------------------------------------------

  exploit_raw <- reactive({
    req(input$exploit_file)
    tryCatch({
      df <- read_excel(input$exploit_file$datapath)
      df <- normaliser_colonnes_ifa(df)

      # Colonnes obligatoires — masse_totale_kg est calculée en aval
      cols_req <- c("annee", "nolac", "espece_code",
                    "nb_captures", "nb_peses", "masse_mesuree_kg", "effort_jp")
      manquantes <- setdiff(cols_req, names(df))
      if (length(manquantes) > 0) {
        showNotification(
          paste0("Colonnes IFA non trouvées : ",
                 paste(manquantes, collapse = ", ")),
          type = "error", duration = 8)
        return(NULL)
      }

      # Colonnes optionnelles conservées si présentes dans le fichier
      cols_opt <- c("territoire", "nom_plan_eau", "type_peche", "type_recolte")
      cols_presentes <- c(cols_req, intersect(cols_opt, names(df)))
      df <- df[, cols_presentes]

      # Forcer le type numérique — read_excel peut lire certaines colonnes
      # comme character si le fichier contient des cellules mixtes ou vides
      cols_num <- c("annee", "nb_captures", "nb_peses", "masse_mesuree_kg", "effort_jp")
      df[cols_num] <- lapply(df[cols_num], function(x) suppressWarnings(as.numeric(x)))

      # Colonnes à agréger selon leur nature :
      #   texte stable (territoire, nom du plan)  → première valeur non-NA
      #   catégorie    (type pêche, type récolte) → valeurs distinctes séparées par " / "
      cols_txt <- intersect(c("territoire", "nom_plan_eau"), names(df))
      cols_cat <- intersect(c("type_peche", "type_recolte"), names(df))

      # Code espèce nettoyé (B15, 2026-09-29) : « sana » ou « SANA  » doivent
      # être reconnus comme SANA, comme dans l'onglet Specimens.
      df$espece_code <- toupper(trimws(as.character(df$espece_code)))

      # Agrégation par nolac × annee × espece_code (fusionne été + hiver, etc.)
      #
      # Masses manquantes (B1, 2026-09-29) : avant, sum(masse, na.rm = TRUE)
      # valait 0 quand toutes les masses d'une année étaient « - » alors que des
      # poissons avaient été pesés — l'année devenait une récolte de 0 kg
      # (ex. Caugnawana 2006 et 2009), ce qui abaissait les moyennes et l'export.
      # Maintenant : masse NA si aucune masse n'est connue, et la masse moyenne
      # d'un poisson ne se calcule que sur les pesés dont la masse est connue
      # (nb_peses_masse). ORDRE IMPORTANT : nb_peses_masse est calculé AVANT
      # les sommes qui remplacent nb_peses et masse_mesuree_kg (dans summarise(),
      # une colonne redéfinie masque la colonne d'origine pour la suite).
      df_agg <- df %>%
        group_by(nolac, annee, espece_code) %>%
        summarise(
          across(all_of(cols_txt), ~ dplyr::first(na.omit(.x))),
          across(all_of(cols_cat), ~ paste(unique(na.omit(.x)), collapse = " / ")),
          nb_peses_masse   = sum(nb_peses[!is.na(masse_mesuree_kg)], na.rm = TRUE),
          nb_captures      = sum(nb_captures,      na.rm = TRUE),
          nb_peses         = sum(nb_peses,          na.rm = TRUE),
          masse_mesuree_kg = if (all(is.na(masse_mesuree_kg))) NA_real_
                             else sum(masse_mesuree_kg, na.rm = TRUE),
          effort_jp        = sum(effort_jp,          na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(
          # Masse moyenne estimée sur l'échantillon pesé (masse connue),
          # extrapolée à la capture totale
          masse_totale_kg = dplyr::if_else(
            nb_peses_masse > 0 & !is.na(masse_mesuree_kg),
            (masse_mesuree_kg / nb_peses_masse) * nb_captures,
            NA_real_
          )
        )

      df_agg
    }, error = function(e) {
      showNotification(paste("Erreur de lecture :", e$message),
                       type = "error")
      NULL
    })
  })

  # exploit_filtered : filtre nolac + espèce active — ne lance JAMAIS
  # d'erreur/validate() ici. Retourne NULL (fichier non chargé ou aucun lac
  # sélectionné) ou un data.frame (potentiellement 0 ligne, si le lac n'a
  # aucune donnée pour l'espèce active). C'est essentiel : un validate()/req()
  # qui échoue à l'intérieur ferait taire silencieusement l'observeEvent
  # ci-dessous, qui ne remettrait alors jamais exploit_edited_rv() à jour —
  # les statistiques de l'ancien lac resteraient affichées par erreur.
  # Filtre sur le lac choisi dans le bloc « Données d'exploitation »
  # (cle_lac_exploit), indépendant du lac du potentiel halieutique depuis 2026-09.
  exploit_filtered <- reactive({
    cle <- cle_lac_exploit()
    if (is.na(cle)) return(NULL)
    er <- tryCatch(exploit_raw(), error = function(e) NULL)
    if (is.null(er)) return(NULL)
    er %>%
      filter(normaliser_nolac(nolac)   == cle,
             as.character(espece_code) == config()$code_ifa)
  })

  exploit_edited_rv  <- reactiveVal(NULL)   # socle : toutes les lignes présentes

  # Fenêtre temporelle partagée (onglets 1 et 2) : "5" / "10" / "20" — défaut 5 ans
  fenetre_rv <- reactiveVal("5")

  # Helper : ajoute les colonnes calculées à un data.frame d'exploitation
  ajouter_indicateurs <- function(df, sup) {
    # Division sûre : dénominateur 0 ou NA → NA (jamais Inf/NaN, qui cassent les tests stat.)
    # NOTE : ifelse() avec un scalaire bad (length 1) ne retourne que le 1er élément du vecteur
    #        num/den — on force le recyclage via rep() pour couvrir le cas den scalaire (ex. sup).
    div_sure <- function(num, den) {
      bad <- rep(is.na(den) | den == 0, length.out = length(num))
      res <- num / den
      res[bad] <- NA_real_
      res
    }
    df %>%
      arrange(annee) %>%
      mutate(
        rendement_obs = div_sure(masse_totale_kg, sup),
        succes        = div_sure(nb_captures, effort_jp),
        pression      = div_sure(effort_jp, sup),
        masse_moy_g   = div_sure(masse_totale_kg * 1000, nb_captures)
      )
  }

  # Helper : applique la fenêtre (n dernières années calendaires) à un df trié
  # "5 dernières" = années >= (année_max - 4), pas les 5 dernières lignes présentes
  appliquer_fenetre <- function(df, fenetre) {
    if (is.null(fenetre) || fenetre == "all") return(df)
    n <- suppressWarnings(as.integer(fenetre))
    if (is.na(n) || n <= 0) return(df)
    annee_max <- max(df$annee, na.rm = TRUE)
    df[!is.na(df$annee) & df$annee >= (annee_max - n + 1L), ] %>% arrange(annee)
  }

  # exploit_data_kpi : lignes présentes + indicateurs, filtrées par la FENÊTRE
  # (ignore les cases à cocher) — alimente les KPI des onglets 1 et 2.
  # La superficie est celle du lac d'exploitation (sup_exploit), pas
  # forcément celle du lac du potentiel halieutique.
  exploit_data_kpi <- reactive({
    req(exploit_edited_rv())
    req(!is.na(sup_exploit()))
    df <- ajouter_indicateurs(exploit_edited_rv(), sup_exploit())
    appliquer_fenetre(df, fenetre_rv())
  })

  # graph_annees_rv : années COCHÉES = tracées dans les graphiques (en direct)
  graph_annees_rv <- reactiveVal(NULL)

  observeEvent(exploit_filtered(), {
    df <- exploit_filtered()
    if (is.null(df) || nrow(df) == 0) {
      # Aucune donnée pour ce lac/espèce — on efface explicitement l'ancien
      # état plutôt que de le laisser tel quel (sinon les stats de l'ancien
      # lac restent affichées dans l'onglet Analyse temporelle).
      exploit_edited_rv(NULL)
      graph_annees_rv(NULL)
    } else {
      exploit_edited_rv(df)
      graph_annees_rv(df$annee)        # toutes cochées par défaut
    }
    # Retour à 5 ans au changement de lac ou d'espèce. Les sélecteurs suivent
    # par le message « fenetre_sync » (point 4) : l'ancien updateRadioButtons()
    # ajoutait un aller-retour de plus.
    fenetre_rv("5")
  }, ignoreNULL = FALSE)

  # Mise à jour colonnes éditables — col 0 = checkbox (ignoré), cols 1-4 = données
  observeEvent(input$exploit_table_cell_edit, {
    info   <- input$exploit_table_cell_edit
    df_cur <- exploit_edited_rv()
    req(!is.null(df_cur))
    df_display <- df_cur %>% arrange(annee)
    col_map <- c(NA_character_, "annee", "nb_captures", "effort_jp", "masse_totale_kg")
    if (info$col >= 1 && info$col <= 4) {
      col_name <- col_map[info$col + 1]
      df_display[info$row, col_name] <- suppressWarnings(as.numeric(info$value))
      exploit_edited_rv(df_display)
    }
  })

  # exploit_data_graph : lignes présentes COCHÉES + indicateurs (pour les graphiques)
  exploit_data_graph <- reactive({
    req(exploit_edited_rv())
    req(!is.na(sup_exploit()))
    df <- exploit_edited_rv() %>% arrange(annee)
    coches <- graph_annees_rv()
    if (!is.null(coches) && length(coches) > 0)
      df <- df[df$annee %in% coches, ]
    ajouter_indicateurs(df, sup_exploit())
  })

  # Alias rétrocompatible : les graphiques consomment exploit_data()
  exploit_data <- reactive({ exploit_data_graph() })

  # ---------------------------------------------------------------------------
  # RÉACTIF — Disponibilité des modèles (généralisé, piloté par le registre)
  #
  #   Un modèle est disponible ssi TOUS les intrants qu'il déclare dans
  #   REGISTRE_ESPECES$<espece>$modeles[[k]]$intrants sont valides. Ajouter un
  #   modèle = l'enregistrer dans config_especes.R avec ses intrants — rien à
  #   modifier ici. Le mapping intrant → règle de validité vit dans
  #   intrant_valide()/intrant_note_manquant(), un seul endroit pour toutes
  #   les espèces et tous les modèles.
  #
  #   Linf et Dth_obs ne sont jamais bloquants : chaque modèle qui les déclare
  #   gère lui-même son repli théorique (calc_lester_touladi, calc_lester_dore)
  #   — jamais de valeur fabriquée silencieusement, mais jamais non plus une
  #   indisponibilité artificielle pour un repli légitime.
  #
  #   NOTE (changement de comportement) : Shuter et IME (Touladi) ne
  #   requièrent plus T_air — leurs formules ne l'utilisent pas ; l'ancienne
  #   version l'exigeait par effet de bord d'un bloc "morpho_ok" partagé.
  # ---------------------------------------------------------------------------
  intrant_valide <- function(nom) {
    switch(nom,
      A       = !is.na(input$sup) && input$sup > 0,
      Dmax    = !is.na(input$prof_max) && input$prof_max > 0,
      Dmn     = !is.na(input$prof_moy) && input$prof_moy > 0 &&
                !is.na(input$prof_max) && input$prof_moy < input$prof_max,
      # B8 : profondeur moyenne seule (Vézina, Valin-Vaillancourt) — la prof.
      # max n'est exigée que pour rejeter une prof. moyenne incohérente
      Dmn_seule = !is.na(input$prof_moy) && input$prof_moy > 0 &&
                  (is.na(input$prof_max) || input$prof_moy < input$prof_max),
      T_air   = !is.na(t_air_effectif()),
      TDS     = !is.na(input$conductivite) && input$conductivite > 0,
      z_sec   = !is.na(input$secchi) && input$secchi > 0,
      G       = !is.na(g_effectif()) && g_effectif() > 0,
      Linf    = TRUE,
      Dth_obs = TRUE,
      # Lester 2002 (Doré, décision 2026-09-29) : la T° de l'air n'est requise
      # que faute de thermocline utilisable (profil ou saisie), car elle ne
      # sert qu'au repli théorique de Shuter et coll. (1983). Sans l'une ni
      # l'autre, le modèle est indisponible plutôt que de supposer le lac non
      # stratifié (hypothèse non mesurée, qui compterait tout le volume comme
      # habitat thermique).
      # Valin-Gélinas : épaisseur T°/O2 obligatoire, et prof. max pour la
      # règle de profondeur de Valin
      habitat_pct_reduction = !is.na(input$prof_max) && input$prof_max > 0 &&
                              !is.na(tryCatch(habitat_resolved()$value, error = function(e) NA_real_)),
      T_air_repli = !is.na(t_air_effectif()) || {
        dth <- dth_modele()
        !is.na(dth) && dth > 0 && (is.na(input$prof_max) || dth < input$prof_max)
      },
      TRUE    # intrant non répertorié : ne bloque pas un modèle par défaut
    )
  }

  intrant_note_manquant <- function(nom) {
    switch(nom,
      A       = "Superficie manquante",
      Dmax    = "Profondeur maximale manquante",
      Dmn     = "Prof. moyenne manquante, ou prof. max absente ou inf\u00e9rieure \u00e0 la prof. moyenne",
      Dmn_seule = "Prof. moyenne manquante (ou \u2265 prof. max)",
      T_air   = "Temp\u00e9rature de l'air moyenne manquante",
      TDS     = "Conductivit\u00e9 manquante (SDT requis)",
      z_sec   = "Profondeur de Secchi manquante",
      G       = "Degr\u00e9s-jours (G) manquants",
      T_air_repli = "Thermocline ou T\u00b0 de l'air requise (aucune thermocline observ\u00e9e)",
      habitat_pct_reduction = "Profil de temp\u00e9rature et d'O\u2082 (ou champ T\u00b0/O\u2082 : m inad\u00e9quats) et prof. max requis",
      paste0(nom, " manquant")
    )
  }

  model_availability <- reactive({
    cfg <- config()
    setNames(lapply(names(cfg$modeles), function(k) {
      m         <- cfg$modeles[[k]]
      manquants <- Filter(function(nom) !isTRUE(intrant_valide(nom)), m$intrants)
      ok        <- length(manquants) == 0

      note <- if (!ok) {
        paste(vapply(manquants, intrant_note_manquant, character(1)), collapse = " | ")
      } else if ("Linf" %in% m$intrants) {
        # Enrichissement : préciser la source de Linf pour les modèles qui en dépendent
        if (is.na(linf_resolved()$value)) "Linf th\u00e9orique (d\u00e9faut)"
        else paste0("Linf \u2014 ", linf_resolved()$source)
      } else "Pr\u00eat"

      list(ok = ok, note = note)
    }), names(cfg$modeles))
  })

  # ---------------------------------------------------------------------------
  # MESSAGES SOUS LES VARIABLES (remplace le bloc « Contrôle qualité »)
  #
  #   Chaque message s'affiche directement sous la variable concernée, dès
  #   qu'un lac est identifié (liste, nom saisi ou calcul lancé) — pas au
  #   démarrage, pour ne pas couvrir un formulaire vide d'avertissements.
  #   Les messages de source (repli Shuter, Linf de Lester, T° air/DJC5,
  #   profil O2) sont désormais portés par la ligne de source du champ
  #   (output$src_*) et ne sont pas répétés ici.
  #   Mêmes critères que model_availability() : un message « danger »
  #   correspond toujours à un modèle réellement bloqué.
  # ---------------------------------------------------------------------------
  msg_ui <- function(niveau, texte) div(class = paste0("msg-var msg-", niveau), texte)

  afficher_msgs <- reactive({
    isTruthy(lac_courant_rv()) || isTruthy(input$nom_lac) ||
      isTruthy(input$no_lac)   || isTRUE(a_calcule_rv())
  })

  # U1 (étape 3) : nom du lac utilisé pour calculer, afficher et exporter.
  # Quand un lac de la liste est choisi, il vient du fichier (lac_courant_rv()
  # change dans le même cycle que la sélection) et non du champ masqué « Nom du
  # lac », que updateTextInput() ne remplit qu'après un aller-retour avec le
  # navigateur : un clic sur Calculer pendant le chargement du lac affichait
  # « Nom du lac requis » et ne calculait rien.
  nom_lac_effectif <- reactive({
    if (isTRUE(pothal_actif_rv()) && isTruthy(lac_courant_rv())) {
      cle <- cle_lac(lac_courant_rv())
      pb  <- tryCatch(pothal_brut(), error = function(e) NULL)
      nm  <- if (!is.null(pb) && all(c("nolac", "nomlac") %in% names(pb$lacs)))
               pb$lacs$nomlac[!is.na(pb$lacs$nolac) & pb$lacs$nolac == cle][1] else NA
      if (length(nm) == 1 && !is.na(nm) && nzchar(trimws(nm))) return(trimws(as.character(nm)))
      return(paste0("Lac ", cle))
    }
    trimws(input$nom_lac %||% "")
  })

  # Nom du lac obligatoire : signalé seulement après une tentative de calcul
  nom_requis_rv <- reactiveVal(FALSE)
  output$msg_nom <- renderUI({
    if (isTRUE(nom_requis_rv()) && !isTruthy(nom_lac_effectif()))
      msg_ui("danger", "Nom du lac requis pour lancer le calcul.")
  })

  # Unités d'évaluation multiples dans l'onglet Lacs (IPE retenue avant OG)
  output$msg_lac <- renderUI({
    pb        <- tryCatch(pothal_brut(), error = function(e) NULL)
    nolac_val <- cle_lac(lac_courant_rv())
    if (is.null(pb) || is.na(nolac_val) || is.null(pb$lacs_brutes) ||
        !all(c("nolac", "ue_min") %in% names(pb$lacs_brutes))) return(NULL)
    sous <- pb$lacs_brutes[!is.na(pb$lacs_brutes$nolac) & pb$lacs_brutes$nolac == nolac_val, ]
    if (nrow(sous) <= 1) return(NULL)
    suff   <- toupper(trimws(sub(".*-", "", sous$ue_min)))
    retenu <- if ("IPE" %in% suff) "IPE" else if ("OG" %in% suff) "OG" else suff[1]
    msg_ui("info", paste0("Morphométrie ", retenu,
                          ", complétée par les autres inventaires du lac (",
                          paste(setdiff(unique(suff), retenu), collapse = ", "), ")."))
  })

  # Provenance de la morphométrie (onglet Lacs) : UE principale du lac et,
  # le cas échéant, variables reprises d'une autre UE parce qu'absentes de la
  # principale (repli IPE -> OG -> autre, voir dedup_lacs_par_ue()).
  src_morpho_ui <- function() {
    pb        <- tryCatch(pothal_brut(), error = function(e) NULL)
    nolac_val <- cle_lac(lac_courant_rv())
    if (is.null(pb) || is.na(nolac_val) || !isTRUE(pothal_actif_rv())) return(NULL)
    lg <- pb$lacs[!is.na(pb$lacs$nolac) & pb$lacs$nolac == nolac_val, ]
    if (nrow(lg) == 0) return(NULL)
    ue_princ <- as.character(lg$ue_min[1])
    suff     <- if (!is.na(ue_princ)) toupper(trimws(sub(".*-", "", ue_princ))) else NA_character_
    libs <- c(sup = "superficie", prof_max = "prof. max", prof_moy = "prof. moy.")
    champs <- list(sup = input$sup, prof_max = input$prof_max, prof_moy = input$prof_moy)
    details <- unlist(lapply(names(libs), function(v) {
      col_ue <- paste0(v, "_ue")
      val_f  <- if (v %in% names(lg)) lg[[v]][1] else NA_real_
      ch     <- champs[[v]]
      modif  <- !is.na(val_f) && !is.null(ch) && !is.na(ch) && abs(ch - val_f) > 1e-6
      ue_v   <- if (col_ue %in% names(lg)) as.character(lg[[col_ue]][1]) else NA_character_
      repli  <- !is.na(val_f) && !is.na(ue_v) && !identical(ue_v, ue_princ)
      c(if (repli) paste0(libs[[v]], " : repli ", ue_v,
                          if (!is.na(suff)) paste0(" (absente de ", suff, ")") else ""),
        if (modif) paste0(libs[[v]], " modifiée (fichier : ", fmt_nb(val_f, 1), ")"))
    }))
    div(class = "src-ligne",
        paste(c(paste0("Onglet Lacs", if (!is.na(ue_princ)) paste0(", UE ", ue_princ) else ""),
                details), collapse = " \u00b7 "))
  }

  # Valeurs de l'onglet Lacs ignorées parce que probablement codées ou
  # erronées (detecter_valeurs_aberrantes(), étape 3) : une ligne par variable,
  # avec renvoi vers IFA.
  msg_aberrants_ui <- function() {
    pb        <- tryCatch(pothal_brut(), error = function(e) NULL)
    nolac_val <- cle_lac(lac_courant_rv())
    if (is.null(pb) || is.na(nolac_val) || !isTRUE(pothal_actif_rv()) ||
        is.null(pb$aberrants) || nrow(pb$aberrants) == 0) return(NULL)
    ab <- pb$aberrants[pb$aberrants$nolac == nolac_val, , drop = FALSE]
    if (nrow(ab) == 0) return(NULL)
    lg <- pb$lacs[!is.na(pb$lacs$nolac) & pb$lacs$nolac == nolac_val, , drop = FALSE]
    fmt_val <- function(x) if (isTRUE(x == round(x))) fmt_int(x) else fmt_nb(x, 1)
    lapply(unique(ab$variable), function(v) {
      av   <- ab[ab$variable == v, , drop = FALSE]
      un   <- UNITES_ABERRANTES[[v]]
      vals <- paste(vapply(unique(av$valeur), fmt_val, character(1)), un, collapse = " et ")
      ues  <- unique(na.omit(av$ue))
      retenue <- if (nrow(lg) > 0 && v %in% names(lg)) lg[[v]][1] else NA_real_
      suite <- if (!is.na(retenue))
        paste0("ignorée ; valeur d'une autre UE utilisée (", fmt_val(retenue), " ", un,
               "). Corriger la fiche dans IFA.")
      else "ignorée. Saisir la bonne valeur ici et la corriger dans IFA."
      msg_ui("warning", paste0(VARIABLES_ABERRANTES[[v]], " de ", vals, " dans IFA",
                               if (length(ues) > 0) paste0(" (UE ", paste(ues, collapse = ", "), ")"),
                               " : valeur probablement codée ou erronée, ", suite))
    })
  }

  output$msg_morpho <- renderUI({
    if (!afficher_msgs()) return(NULL)
    sup_v <- input$sup; pmax_v <- input$prof_max; pmoy_v <- input$prof_moy
    # Regroupés sur une ligne pour ne pas empiler trois avertissements
    manquants <- c(if (is.na(sup_v)  || sup_v  <= 0) "superficie",
                   if (is.na(pmax_v) || pmax_v <= 0) "prof. max",
                   if (is.na(pmoy_v) || pmoy_v <= 0) "prof. moy.")
    tagList(
      src_morpho_ui(),
      msg_aberrants_ui(),
      if (length(manquants) > 0)
        msg_ui("danger", paste0("Manquant ou invalide : ", paste(manquants, collapse = ", "), ".")),
      # Règle c (étape 3) : on ne sait pas laquelle des deux valeurs est fausse
      if (!is.na(pmoy_v) && pmoy_v > 0 && !is.na(pmax_v) && pmax_v > 0 && pmoy_v >= pmax_v)
        msg_ui("danger", paste0("Profondeur moyenne \u2265 profondeur maximale : donnée rejetée, ",
                                "modèles concernés indisponibles. Vérifier les deux valeurs",
                                if (isTRUE(pothal_actif_rv())) " et les corriger dans IFA" else "",
                                "."))
    )
  })

  # Ligne de source d'un paramètre physico-chimique (conductivité, Secchi, pH).
  # Valeur la plus récente du lac (onglet Parametre) — choix confirmé
  # 2026-09. La date est affichée pour rendre visible un éventuel décalage
  # avec l'inventaire utilisé pour la thermocline.
  #   champ = valeur actuelle du champ ; fichier/source/date = valeur du fichier
  ligne_param <- function(champ, fichier, source, date, dec, suffixe = NULL) {
    if (is.null(fichier) || length(fichier) == 0 || is.na(fichier)) {
      if (is.null(champ) || is.na(champ)) return(NULL)
      return(div(class = "src-ligne", paste0(c("Saisie manuelle", suffixe), collapse = " \u00b7 ")))
    }
    txt_src <- if (identical(source, "Profil (repli)"))
      paste0("Profil du ", date, " (aucune mesure dans Parametre)")
    else if (identical(source, "Profil"))
      paste0("Onglet Profil, ", date)
    else paste0("Onglet Parametre", if (!is.na(date)) paste0(", ", date) else "")
    if (!is.null(champ) && !is.na(champ) && abs(champ - fichier) > 1e-6)
      txt_src <- paste0("Modifié (fichier : ", fmt_nb(fichier, dec), " — ", txt_src, ")")
    div(class = "src-ligne", paste0(c(txt_src, suffixe), collapse = " \u00b7 "))
  }

  output$msg_conductivite <- renderUI({
    if (!afficher_msgs()) return(NULL)
    if (!is.na(input$conductivite) && input$conductivite > 0) {
      lg <- inv_ligne_courante()
      # Conversion affichée : c'est le SDT qui entre dans les modèles
      sdt <- paste0("\u2248 ", fmt_nb(conductivite_vers_tds(input$conductivite), 1), " mg/L (SDT)")
      # B13 : conductivité hors de la plage plausible (unités ou saisie à vérifier)
      hors_plage <- input$conductivite < SEUIL_COND[1] || input$conductivite > SEUIL_COND[2]
      return(tagList(
        ligne_param(input$conductivite, lg$cond, lg$cond_source, lg$cond_date, 1, suffixe = sdt),
        if (hors_plage)
          msg_ui("warning", paste0("Valeur inhabituelle (plage attendue ", SEUIL_COND[1], " à ",
                                   SEUIL_COND[2], " µS/cm) — vérifier l'unité et la saisie."))))
    }
    noms_tds <- vapply(config()$modeles, function(m)
      if ("TDS" %in% m$intrants) m$nom else NA_character_, character(1))
    noms_tds <- noms_tds[!is.na(noms_tds)]
    if (length(noms_tds) > 0)
      msg_ui("warning", paste0("Manquante — ", paste(noms_tds, collapse = ", "),
                               " indisponible(s)."))
  })

  output$msg_secchi <- renderUI({
    if (!afficher_msgs()) return(NULL)
    if (is.na(input$secchi) || input$secchi <= 0)
      return(msg_ui("warning", "Manquante — Lester 2002 indisponible."))
    lg <- inv_ligne_courante()
    ligne_param(input$secchi, lg$secchi, lg$secchi_source, lg$secchi_date, 1)
  })

  output$msg_ph <- renderUI({
    if (!afficher_msgs()) return(NULL)
    if (is.na(input$ph_eau))
      return(msg_ui("info", "Non saisi — réduction « pH < 5 » non appliquée."))
    lg <- inv_ligne_courante()
    ligne_param(input$ph_eau, lg$ph, lg$ph_source, lg$ph_date, 2)
  })

  output$msg_tributaire <- renderUI({
    if (!afficher_msgs()) return(NULL)
    if (identical(input$tributaire_emissaire_omble, "inconnu"))
      msg_ui("info", "Inconnu — réduction de 25 % (Valin 1995) et code « sans tributaire » (Vaillancourt et Boivin 2000) non appliqués.")
  })

  # B5 : devient TRUE après une tentative de calcul Omble sans espèce cochée
  especes_requises_rv <- reactiveVal(FALSE)

  output$msg_especes_omble <- renderUI({
    sel <- input$especes_presentes_omble
    if (length(sel) == 0)
      return(if (isTRUE(especes_requises_rv()))
        msg_ui("danger", "Cocher les espèces présentes, ou « Aucune autre espèce (allopatrie) » : requis pour calculer.")
      else if (afficher_msgs())
        msg_ui("info", "Cocher les espèces présentes, ou « Aucune autre espèce (allopatrie) »."))
    grp <- especes_groupes_omble(sel)
    non_couv <- setdiff(grp$brutes, c(ESPECES_COUVERTES_ARCHAMBAULT, "allopatrie"))
    if (length(non_couv) > 0)
      msg_ui("info", paste0("Espèce(s) non couverte(s) par Archambault (",
                            paste(non_couv, collapse = ", "),
                            ") — modèle indisponible si aucune espèce couverte n'est cochée."))
  })

  # État des rasters climatiques (répertoire du dépôt)
  output$msg_climat <- renderUI({
    cd <- catalogue_climat()$catalogue
    if (is.null(cd) || nrow(cd) == 0)
      return(msg_ui("warning", paste0("Aucun raster climatique dans « ", CLIMAT_REPERTOIRE,
                                      " » — saisir les valeurs manuellement.")))
    if (!terra_disponible())
      return(msg_ui("danger", "Paquet terra non installé — extraction climatique impossible."))
    NULL
  })

  # Exclusivité mutuelle « Lac en allopatrie » — Omble seulement.
  # Cocher « allopatrie » décoche toute autre espèce, et vice-versa.
  # checkboxGroupInput renvoie les valeurs cochées dans l'ordre des `choices`,
  # jamais dans l'ordre de clic — on compare donc à especes_omble_prev_rv()
  # pour identifier ce qui vient d'être ajouté, plutôt que de se fier à la
  # position dans le vecteur.
  observeEvent(input$especes_presentes_omble, {
    sel  <- input$especes_presentes_omble
    if (is.null(sel)) sel <- character(0)
    prev <- especes_omble_prev_rv()
    ajoute <- setdiff(sel, prev)   # coche(s) qui vienne(nt) d'apparaître

    nouvelle_sel <- sel
    if ("allopatrie" %in% ajoute && length(sel) > 1) {
      # « allopatrie » vient d'être cochée en plus d'autres espèces → décoche le reste
      nouvelle_sel <- "allopatrie"
    } else if (length(ajoute) > 0 && "allopatrie" %in% sel && !("allopatrie" %in% ajoute)) {
      # une autre espèce vient d'être cochée alors qu'« allopatrie » l'était déjà → la retirer
      nouvelle_sel <- setdiff(sel, "allopatrie")
    }

    especes_omble_prev_rv(nouvelle_sel)
    if (!setequal(nouvelle_sel, sel))
      updateCheckboxGroupInput(session, "especes_presentes_omble", selected = nouvelle_sel)
  }, ignoreInit = TRUE, ignoreNULL = FALSE)

  # ---------------------------------------------------------------------------
  # RÉACTIF — Résultats (déclenchés au clic)
  # ---------------------------------------------------------------------------
  # Calcul lancé : marque les résultats comme valides si un modèle a tourné
  observeEvent(input$btn_calc, {
    # Nom du lac obligatoire (identification des résultats et des exports)
    if (!isTruthy(nom_lac_effectif())) {
      nom_requis_rv(TRUE)
      showNotification("Nom du lac requis pour lancer le calcul.", type = "warning", duration = 4)
      return()
    }
    nom_requis_rv(FALSE)
    # Omble : espèces présentes obligatoires (B5, décision 2026-09-29). Une
    # liste vide était traitée comme « Lac en allopatrie », soit le rendement
    # le plus élevé : un oubli passait inaperçu. Le calcul est bloqué et le
    # message est répété sous la liste (output$msg_especes_omble).
    if (identical(espece_active_rv(), "omble") &&
        length(input$especes_presentes_omble) == 0) {
      especes_requises_rv(TRUE)
      showNotification("Omble : cocher les espèces présentes, ou « Aucune autre espèce (allopatrie) ».",
                       type = "warning", duration = 5)
      return()
    }
    especes_requises_rv(FALSE)
    av    <- model_availability()
    dispo <- any(vapply(config()$cascade_reference,
                        function(k) isTRUE(av[[k]]$ok), logical(1)))
    if (dispo) {
      a_calcule_rv(TRUE)
      calc_valide_rv(TRUE)
    }
  })

  # Tout changement de paramètre rend le calcul affiché périmé
  observeEvent(
    list(input$sup, input$prof_max, input$prof_moy, input$T_air,
         input$degres_jours_g, mode_src$g(), mode_src$tair(),
         input$climat_fenetre, input$lat_manuelle, input$lon_manuelle,
         input$conductivite, input$secchi, input$linf_manual, mode_src$linf(),
         mode_src$therm(), input$therm_manual, input$ifa_inv_choisi,
         input$especes_presentes_omble, input$ph_eau,
         mode_src$o2(), input$o2_metres_sous_5ppm,
         mode_src$habitat(), input$habitat_m_inadequats,
         input$tributaire_emissaire_omble, input$nb_chalets_omble),
    { if (isTRUE(calc_valide_rv())) calc_valide_rv(FALSE) },
    ignoreInit = TRUE
  )

  # Libellé du bouton selon l'état
  observeEvent(calc_valide_rv(), {
    if (isTRUE(calc_valide_rv()))
      updateActionButton(session, "btn_calc", label = "Calculer",
                         icon = icon("calculator"))
    else if (isTRUE(a_calcule_rv()))
      updateActionButton(session, "btn_calc", label = "Recalculer",
                         icon = icon("calculator"))
  })

  # Note de péremption au-dessus du bouton
  output$calc_stale_note <- renderUI({
    if (isTRUE(a_calcule_rv()) && !isTRUE(calc_valide_rv()))
      div(class = "small fw-bold mt-2", style = "color:#B97A0B; line-height:1.2;",
          "\u26a0 Paramètres modifiés — recalculer")
    else NULL
  })

  results <- eventReactive(input$btn_calc, {
    validate(need(isTruthy(nom_lac_effectif()), "Nom du lac requis."))
    # B5 : même garde que dans observeEvent(input$btn_calc) — Omble sans espèce cochée
    validate(need(!(identical(espece_active_rv(), "omble") &&
                    length(input$especes_presentes_omble) == 0),
                  "Omble : cocher les espèces présentes, ou « Aucune autre espèce (allopatrie) »."))
    avail <- model_availability()
    validate(need(any(vapply(avail, function(a) isTRUE(a$ok), logical(1))),
                  "Aucun modèle ne peut tourner — vérifiez les paramètres du lac."))
    sup      <- input$sup
    prof_max <- input$prof_max
    # Aucune fabrication ici : si prof_moy est invalide (NA ou >= prof_max),
    # model_availability() a déjà mis les modèles concernés à FALSE —
    # appliquer() ne les appellera donc pas. On garde la valeur brute
    # (possiblement invalide) uniquement pour affichage informatif au tableau.
    prof_moy <- input$prof_moy

    # nz() : normalise un input$ potentiellement NULL (champ jamais rendu --
    # UI specifique a une autre espece que celle active, ex. secchi/G pour le
    # Dore, ph_eau/nb_chalets pour l'Omble) en NA du bon type. Le bassin est
    # partage par toutes les especes et construit sans condition : sans cette
    # normalisation, un NULL non attrape peut faire planter le calcul de
    # N'IMPORTE QUELLE espece tant que l'onglet propriétaire du champ n'a
    # jamais ete visite dans la session (bug corrige 2026-07 -- voir
    # o2_resolved()).
    nz <- function(x, defaut = NA_real_) if (is.null(x)) defaut else x

    # Bassin commun — le registre pioche ce dont chaque modèle a besoin
    bassin <- list(
      A       = sup, Dmax = prof_max, Dmn = prof_moy, T_air = t_air_effectif(),
      # Versions non bloquantes des mêmes valeurs (voir intrant_valide() : un
      # nom inconnu n'y bloque jamais un modèle) — B2, B4, 2026-09-29
      T_air_repli = t_air_effectif(),
      TDS_optionnel   = conductivite_vers_tds(nz(input$conductivite)),
      Linf    = resolve_linf(linf_resolved()$value, sup)$value,
      Dth_obs = dth_modele(),
      TDS     = conductivite_vers_tds(input$conductivite),
      z_sec   = nz(input$secchi),
      # G du modèle Lester = degrés-jours (base 5 °C) / 1000 — le champ
      # sidebar demande la valeur BRUTE (ex. 1825), la conversion se fait ici.
      G       = nz(g_effectif()) / 1000,

      # --- Omble de fontaine — Vézina/Archambault/Valin/Vaillancourt -------
      # grp : classification des espèces présentes en groupes (cyprins,
      # catostomes, perchaude, piscivores, etc.) — voir especes_groupes_omble().
      # Toujours calculé, même hors onglet Omble (ignoré par les autres
      # espèces, aucun de leurs modèles ne déclare "grp" dans ses intrants).
      grp                = especes_groupes_omble(input$especes_presentes_omble),
      pH                 = nz(input$ph_eau),
      o2_pct_reduction   = calc_reduction_o2_valin(prof_max, o2_resolved()$value),
      # Valin-Gélinas : même règle de profondeur que Valin, sur l'épaisseur
      # où T >= 18 °C ou O2 < 5 ppm
      habitat_pct_reduction = calc_reduction_o2_valin(
                                prof_max, tryCatch(habitat_resolved()$value,
                                                   error = function(e) NA_real_)),
      tributaire_absent  = switch(
                             if (is.null(input$tributaire_emissaire_omble)) "inconnu" else input$tributaire_emissaire_omble,
                             absent = TRUE, present = FALSE, NA),
      nb_chalets         = nz(input$nb_chalets_omble),
      # Superficie dupliquee sous un autre nom pour Valin/Vaillancourt : sert
      # uniquement au raffinement optionnel "chalets/10 ha", ne doit donc PAS
      # etre un intrant bloquant comme "A" (Archambault) -- voir intrant_valide().
      A_optionnel        = sup,
      # Profondeurs dupliquees sous un autre nom pour Vaillancourt-Boivin 2000 :
      # une profondeur moyenne inconnue y est une situation prevue (codes
      # 5/17), elles ne doivent donc PAS etre bloquantes comme "Dmn".
      Dmn_optionnel      = prof_moy,
      Dmax_optionnel     = prof_max,
      # Profondeur moyenne sans exigence de prof. max (B8) — Vézina, Valin-V.
      Dmn_seule          = prof_moy
    )

    # Dispatch générique : TOUS les modèles déclarés par l'espèce active sont
    # appelés et rangés sous leur propre clé (r$lester_savi, r$valin, r$ime,
    # ...). Ajouter un modèle au registre (config_especes.R) suffit — rien à
    # modifier ici.
    appliquer <- function(cle) {
      m <- config()$modeles[[cle]]
      if (is.null(m))               return(NULL)   # espèce ne déclare pas ce modèle
      if (!isTRUE(avail[[cle]]$ok)) return(NULL)   # intrants insuffisants
      args <- bassin[m$intrants]
      if (!is.null(m$partition)) args$partition <- m$partition
      tryCatch(do.call(m$fn, args), error = function(e) NULL)
    }
    res_modeles <- setNames(lapply(names(config()$modeles), appliquer),
                            names(config()$modeles))

    # Source et valeur de Linf utilisées (pour affichage dans le tableau)
    lf_info     <- resolve_linf(linf_resolved()$value, sup)
    linf_source <- lf_info$source
    linf_value  <- round(lf_info$value_lt, 1)   # LT : unité de l'interface
    linf_value_lf <- round(lf_info$value, 1)    # LF : valeur passée au modèle

    c(list(
      nom_lac     = if (nzchar(nom_lac_effectif())) nom_lac_effectif() else "Lac non nommé",
      sup         = sup,
      linf_source = linf_source,
      linf_value  = linf_value,
      linf_value_lf = linf_value_lf,
      prof_max    = prof_max,
      prof_moy    = prof_moy,
      T_air       = t_air_effectif(),
      tds         = if (!is.na(input$conductivite) && input$conductivite > 0)
                      round(conductivite_vers_tds(input$conductivite), 1) else NA_real_
    ), res_modeles, list(avail = avail))
  })

  # ---------------------------------------------------------------------------
  # OUTPUTS — Panneau gauche
  # ---------------------------------------------------------------------------

  # Nom complet du fichier importé, affiché sous le bouton et libre de passer
  # à la ligne — le champ natif du fileInput est masqué (voir CSS).
  nom_fichier_ui <- function(f) {
    if (is.null(f) || is.null(f$name) || !nzchar(f$name)) return(NULL)
    div(class = "file-name-line",
        span(class = "fn-ic", "\u2713"), span(f$name))
  }
  output$pothal_file_name <- renderUI({
    if (!isTRUE(pothal_actif_rv()) || is.null(tryCatch(pothal_brut(), error = function(e) NULL)))
      return(NULL)
    nom_fichier_ui(input$pothal_file)
  })
  output$exploit_file_name <- renderUI({ nom_fichier_ui(input$exploit_file) })

  # Indicateurs lus par les conditionalPanel() (fichiers chargés ou non)
  output$pothal_charge <- reactive({
    isTRUE(pothal_actif_rv()) && !is.null(tryCatch(pothal_brut(), error = function(e) NULL))
  })
  outputOptions(output, "pothal_charge", suspendWhenHidden = FALSE)
  output$exploit_charge <- reactive({
    !is.null(tryCatch(exploit_raw(), error = function(e) NULL))
  })
  outputOptions(output, "exploit_charge", suspendWhenHidden = FALSE)

  # Sélecteur d'inventaire (profil) : seulement si le lac en compte plus d'un.
  # Il pilote la thermocline (Touladi, Doré) et l'O2 (Omble).
  # U3 (étape 3) : libellé fixe. Le sélecteur pilote la thermocline (touladi,
  # doré), l'O2 et le champ T°/O2 (omble) ; l'ancien libellé par espèce restait
  # parfois celui de l'espèce précédente.
  # Le libellé ne dépend plus de l'espèce : l'ancien observateur qui le
  # mettait à jour au changement d'espèce est retiré (il provoquait aussi une
  # erreur JavaScript « labelNode » quand le sélecteur n'était pas affiché).
  libelle_inventaire <- function(esp) "Inventaire (profil)"

  output$ifa_inv_ui <- renderUI({
    ifa <- tryCatch(ifa_habitat_raw(), error = function(e) NULL)
    if (is.null(ifa) || is.null(ifa$inventaires)) return(NULL)
    invs <- ifa$inventaires
    if (nrow(invs) <= 1) return(NULL)   # un seul inventaire → pas besoin de sélecteur

    # Étiquettes : date + nb points + indicateur de validité du profil
    # Profils hors saison estivale signalés dans la liste (B3)
    hors_saison <- if ("mois" %in% names(invs))
      !is.na(invs$mois) & !(invs$mois %in% MOIS_ESTIVAUX) else rep(FALSE, nrow(invs))
    choix <- setNames(
      invs$inv_key,
      paste0(invs$date_label,
             ifelse(invs$profil_valide,
                    paste0("  (", invs$n_pts, " pts \u2713)"),
                    paste0("  (", invs$n_pts, " pt(s) — sans profil)")),
             ifelse(hors_saison, " — hors saison estivale", ""))
    )
    # Libellé explicite sur ce que pilote l'inventaire : la thermocline
    # (Touladi, Doré) ou le profil d'oxygène (Omble). Conductivité, Secchi et
    # pH n'en dépendent pas (valeur la plus récente du lac — choix 2026-09).
    # isolate() : changer d'espèce ne doit pas recréer le sélecteur (le choix
    # d'inventaire serait perdu) — le libellé est mis à jour par l'observateur
    # ci-dessous.
    lib_inv <- libelle_inventaire(isolate(espece_active_rv()))
    div(class = "champ",
      selectInput("ifa_inv_choisi", label = lib_inv,
                  choices  = choix,
                  selected = ifa$inv_defaut,
                  width    = "100%"))
  })
  # Indispensable : vide, ce conteneur est masqué par le CSS (:empty, pour ne
  # pas laisser de trou dans la grille). Or Shiny suspend par défaut les
  # sorties masquées : le sélecteur n'était donc jamais rendu, et le conteneur
  # restait vide et masqué (interblocage). On force le rendu même masqué.
  outputOptions(output, "ifa_inv_ui", suspendWhenHidden = FALSE)


  # ---------------------------------------------------------------------------
  # IMPORT — « Effacer l'importation »
  #   Remplace « Saisir un lac manuellement » : on revient au formulaire vide,
  #   avec les champs Nom / No lac visibles pour une saisie manuelle.
  # ---------------------------------------------------------------------------
  # Mode « lac absent de la liste » : le fichier reste chargé, mais le lac est
  # identifié par les champs Nom / No et toutes les données sont saisies.
  saisie_libre_rv <- reactiveVal(FALSE)
  output$saisie_libre <- reactive(isTRUE(saisie_libre_rv()))
  outputOptions(output, "saisie_libre", suspendWhenHidden = FALSE)

  observeEvent(input$btn_effacer_selection, {
    reinitialiser_lac()
    updateSelectInput(session, "lac_select", selected = "")
    saisie_libre_rv(TRUE)
  })
  observeEvent(input$btn_retour_liste, {
    reinitialiser_lac()
    saisie_libre_rv(FALSE)
  })
  # Nouvel import : retour à la liste
  observeEvent(input$pothal_file, saisie_libre_rv(FALSE), ignoreInit = TRUE)


  # ---------------------------------------------------------------------------
  # OUTPUTS — Onglet 1 : Rendements théoriques
  # ---------------------------------------------------------------------------

  # Rangée 1 : 3 cartes KPI — Maximal théorique -> Recommandé (80 %) -> Observé
  # Fil d'Ariane : espèce active + lac sélectionné, et avertissement visible
  # si le lac d'exploitation n'est pas celui du potentiel halieutique : le
  # rendement observé (kg/ha) serait alors comparé au maximum théorique d'un
  # autre lac.
  output$fil_ariane <- renderUI({
    p   <- config()$palette
    esp <- config()$nom
    nom <- nom_lac_effectif()
    no  <- trimws(input$no_lac  %||% "")
    lac_txt <- if (nzchar(no) && nzchar(nom)) paste0(no, " \u2014 ", nom)
               else if (nzchar(nom)) nom else if (nzchar(no)) no else NULL

    nom_exploit <- function(cle) {
      lst <- lacs_exploit()
      nm  <- if (!is.null(lst)) lst$nomlac[lst$nolac == cle][1] else NA_character_
      if (!is.na(nm) && nzchar(nm)) paste0(cle, " \u2014 ", nm) else cle
    }
    alerte <- switch(correspondance_lacs(),
      different = div(class = "alerte-lacs",
        tags$strong("\u26a0 Lacs différents. "),
        paste0("Potentiel halieutique : ", lac_txt %||% "—",
               "  \u00b7  Exploitation : ", nom_exploit(cle_lac_exploit()),
               ". Les rendements observés ne portent pas sur le même lac que le calcul théorique.")),
      non_verifiable = div(class = "alerte-lacs",
        tags$strong("\u26a0 Correspondance non vérifiable. "),
        paste0("Aucun numéro de lac saisi pour le potentiel halieutique — vérifier que le lac ",
               "d'exploitation (", nom_exploit(cle_lac_exploit()), ") est bien le même.")),
      NULL)

    tagList(
      div(
        style = paste0("display:flex; align-items:center; gap:8px; font-size:13px; ",
                       "margin-bottom:12px; padding:6px 12px; background:#FFFFFF; ",
                       "border-radius:5px; border-left:4px solid ", p$accent, ";"),
        span(style = paste0("display:inline-block; width:9px; height:9px; ",
                            "border-radius:50%; background:", p$accent, ";")),
        tags$strong(esp),
        if (!is.null(lac_txt)) span(style = "color:#5a6b7b;", paste0("\u2022  ", lac_txt))
        else span(style = "color:#9aa7b2;", "\u2022  aucun lac sélectionné")
      ),
      alerte
    )
  })

  # Quota actuel saisi — dépend de l'espèce active (champ propre à chaque bloc)
  quota_actuel_val <- reactive({
    val <- switch(espece_active_rv(),
      touladi = input$quota_actuel_touladi,
      dore    = input$quota_actuel_dore,
      omble   = input$quota_actuel_omble,
      NA_real_
    )
    if (is.null(val) || is.na(val) || val <= 0) NA_real_ else val
  })

  # ZONE 1 — Décision, en kg/an, trois cartes (révision 2026-09) :
  #   - Quota recommandé : taux recommandé du modèle de référence, non
  #                        modifiable (80 % ou 100 %, voir taux_reco()) ;
  #   - Quota révisé     : taux saisi par le biologiste, enregistrable ;
  #   - Quota actuel     : quota en vigueur, comparé aux deux autres.
  # Toutes les valeurs dérivent du même produit :
  #   quota = taux × rendement de base (kg/ha, modèle de référence)
  #           × superficie (ha)
  # Le taux est un terme de l'équation, pas un réglage d'affichage.
  # (Les noms max_ha / max_an sont conservés : ils désignent le rendement de
  # base, qui n'est un maximum que pour les modèles « rms ».)
  quota_base <- reactive({
    calc_fait <- isTRUE(calc_valide_rv()) &&
                 !is.null(tryCatch(results(), error = function(e) NULL))
    out <- list(calc_fait = calc_fait, ref_m = NULL, max_ha = NA_real_, sup = NA_real_,
                max_an = NA_real_, q_reco = NA_real_, q_rev = NA_real_, pct = NA_real_,
                pct_reco = PCT_RECOMMANDE, type_ref = NA_character_, revise = FALSE)
    if (!calc_fait) return(out)
    r <- results()
    out$ref_m <- modele_reference(r, config()$cascade_reference, config()$modeles)
    out$sup   <- r$sup
    if (!is.null(out$ref_m)) {
      m_ref        <- config()$modeles[[out$ref_m$cle]]
      out$pct_reco <- taux_reco(m_ref)
      out$type_ref <- m_ref$type_valeur %||% "rms"
    }
    if (!is.null(out$ref_m) && !is.na(out$ref_m$val) && !is.na(out$sup) && out$sup > 0) {
      out$max_ha <- out$ref_m$val
      out$max_an <- out$max_ha * out$sup
      out$q_reco <- round(out$max_an * out$pct_reco / 100)
      # Étape 4 : le quota révisé est saisi en kg/an ; le taux en découle
      # (% du rendement de base du modèle de référence, sans plafond).
      out$q_rev  <- if (!is.na(q_rev_rv())) q_rev_rv() else out$q_reco
      out$revise <- !is.na(q_rev_rv()) && !isTRUE(q_rev_rv() == out$q_reco)
      # Quota non révisé : taux recommandé exact. Le quota recommandé est
      # arrondi au kg, donc q_reco / max_an donnait par exemple 100,2 % pour
      # un petit lac (constaté le 2026-12-15).
      out$pct    <- if (!(out$max_an > 0)) NA_real_
                    else if (!out$revise) out$pct_reco
                    else round(100 * out$q_rev / out$max_an, 1)
    }
    out
  })

  # Nom de la valeur de base selon sa nature (cartes, avertissements)
  lib_base <- function(qb) {
    if (identical(qb$type_ref, "rms")) "maximum théorique" else "rendement de base"
  }

  # (Étape 4 : l'ancienne synchronisation du taux révisé avec le taux
  # recommandé est retirée ; un quota révisé non saisi suit le quota
  # recommandé, voir q_rev_rv().)

  # Ligne « X % de Y kg/ha × Z ha »
  derivation_txt <- function(qb) {
    if (!qb$calc_fait || is.na(qb$max_ha)) return(span(class = "text-muted", " du rendement de base"))
    tagList(span(paste0(" de ", fmt_nb(qb$max_ha), " kg/ha")),
            span(class = "quota-derivation-op", "\u00d7"),
            span(paste0(fmt_nb(qb$sup, 0), " ha")))
  }

  # Écart signé entre deux quotas, en texte (« 1 166 kg/an au-dessus du … »)
  ecart_txt <- function(a, b, lib_b) {
    if (is.na(a) || is.na(b)) return(NULL)
    e <- a - b
    if (abs(e) < 1) return(paste0("Équivalent au ", lib_b))
    paste0(fmt_int(abs(e)), " kg/an ", if (e > 0) "au-dessus du " else "sous le ", lib_b)
  }

  # --- Carte 1 : quota recommandé (fixe) ------------------------------------
  output$carte_reco_ui <- renderUI({
    qb <- quota_base()
    tip <- if (identical(qb$type_ref, "rms")) {
      paste0("Quota recommandé = ", PCT_RECOMMANDE, " % × rendement maximal soutenu (RMS) ",
             "théorique du modèle de référence × superficie. Le taux de ", PCT_RECOMMANDE,
             " % suit le « pretty good yield » (Hilborn 2010), défini comme au moins 80 % du ",
             "RMS : il conserve l'essentiel du rendement en réduisant nettement le risque de ",
             "surexploitation.")
    } else if (qb$calc_fait && !is.null(qb$ref_m)) {
      paste0("Quota recommandé = rendement du modèle de référence × superficie, sans ",
             "réduction. Ce modèle donne un rendement de pêche observé ou recommandé, et non ",
             "un RMS théorique : le taux de ", PCT_RECOMMANDE, " % (« pretty good yield », ",
             "défini par rapport au RMS) ne s'y applique pas.")
    } else {
      paste0("Quota recommandé = taux × rendement de base du modèle de référence × ",
             "superficie. Taux de ", PCT_RECOMMANDE, " % pour un RMS théorique (Lester, ",
             "Shuter), ", PCT_RENDEMENT, " % pour un rendement empirique (IME, Valin, Vézina, ",
             "Archambault).")
    }
    div(class = "kpi-top-card zone-recommande",
      div(class = "kpi-eyebrow", info_tip("Quota recommandé", tip)),
      div(span(class = "quota-hero-val", if (is.na(qb$q_reco)) "\u2014" else fmt_int(qb$q_reco)),
          span(class = "quota-hero-unit", "kg/an")),
      div(class = "quota-derivation",
          span(tags$strong(paste0(qb$pct_reco, " %"))), derivation_txt(qb)),
      if (qb$calc_fait && !is.null(qb$ref_m)) {
        k_reco <- config()$cascade_reference[1]
        if (identical(qb$ref_m$cle, k_reco))
          tags$small(class = "kpi-sub mt-1 d-block", paste0("Modèle recommandé : ", qb$ref_m$nom))
        else
          tags$small(class = "kpi-sub mt-1 d-block fw-bold",
                     paste0("\u26a0 Modèle recommandé (", config()$modeles[[k_reco]]$nom,
                            ") indisponible \u2014 référence utilisée : ", qb$ref_m$nom))
      }
      else tags$small(class = "kpi-sub mt-1 d-block", "Calculer pour estimer le quota"),
      if (qb$calc_fait && !is.null(qb$ref_m) && identical(qb$ref_m$cle, "lester") &&
          !is.na(qb$max_ha) &&
          (qb$max_ha < PLAGE_LESTER_2021[1] || qb$max_ha > PLAGE_LESTER_2021[2]))
        tags$small(class = "kpi-sub d-block fw-bold", style = "color:#8A5A00;",
                   paste0("\u26a0 Rendement hors de la plage publiée par Lester et coll. (",
                          fmt_nb(PLAGE_LESTER_2021[1]), "\u2013", fmt_nb(PLAGE_LESTER_2021[2]),
                          " kg/ha) — vérifier Linf et T° de l'air.")),
      if (qb$calc_fait && !is.null(qb$ref_m) && identical(qb$ref_m$cle, "ime"))
        tags$small(class = "kpi-sub d-block fst-italic",
                   "IME : rendement communautaire partitionné — plus incertain que Lester."),
      # D3 (2026-10-16) : brochet présent -> Valin réduit de 100 %. Le 0 est
      # conservé (règle de Valin) mais expliqué, pour qu'il ne passe pas pour
      # une erreur de calcul.
      if (qb$calc_fait && !is.null(qb$ref_m) && identical(qb$ref_m$cle, "omble_valin") &&
          isTRUE(results()$omble_valin$pct_especes >= 100))
        tags$small(class = "kpi-sub d-block fw-bold", style = "color:#8A5A00;",
                   paste0("\u26a0 Grand brochet présent : Valin (1995) retranche 100 % du ",
                          "rendement de base. Rendement nul selon cette méthode ; voir les autres ",
                          "modèles du tableau à titre de comparaison.")),
      # Q10 (2026-12-17) : même traitement que D3 quand l'étape oxygène retranche
      # 100 % (campagne du 2026-12-16 : lacs à la Truite et Capri, R04). Le 0
      # est conservé ; aucune cause n'est supposée.
      if (qb$calc_fait && !is.null(qb$ref_m) && identical(qb$ref_m$cle, "omble_valin") &&
          isTRUE(results()$omble_valin$pct_o2 >= 100))
        tags$small(class = "kpi-sub d-block fw-bold", style = "color:#8A5A00;",
                   paste0("\u26a0 Oxygène sous 5 ppm sur toute l'épaisseur évaluée : Valin (1995) ",
                          "retranche 100 % du rendement de base. Rendement nul selon cette méthode ; ",
                          "vérifier la date et les lectures du profil, et voir les autres modèles ",
                          "du tableau à titre de comparaison."))
    )
  })

  # --- Carte 2 : quota révisé -------------------------------------------------
  # Taux calculé, en lecture seule. Point 2 (2026-12-15) : « soit X % du
  # modèle <nom> », avec le nom du modèle de référence RÉELLEMENT utilisé
  # (recommandé ou repli) ; le taux est un % de son rendement de base × la
  # superficie (quota_base()). La carte du quota recommandé signale déjà un
  # repli.
  output$revise_derivation_ui <- renderUI({
    qb <- quota_base()
    if (!qb$calc_fait)
      return(span(class = "text-muted", "Calculer pour obtenir le quota recommandé"))
    if (is.null(qb$ref_m) || is.na(qb$max_ha))
      return(span(class = "text-muted", "Aucun modèle disponible pour ce lac"))
    if (is.na(qb$pct))   # rendement de base nul (ex. brochet présent, Valin)
      return(span(class = "text-muted", paste0("Taux non calculable : rendement de base nul (",
                                               qb$ref_m$nom, ")")))
    tagList(span("soit "), tags$strong(paste0(fmt_nb(qb$pct, if (qb$pct == round(qb$pct)) 0 else 1), " %")),
            span(paste0(" du modèle ", qb$ref_m$nom)))
  })
  output$revise_ecart_ui <- renderUI({
    qb <- quota_base()
    if (is.na(qb$q_rev)) return(NULL)
    tagList(
      if (isTRUE(qb$revise))
        tags$small(class = "kpi-sub d-block",
                   ecart_txt(qb$q_rev, qb$q_reco, "quota recommandé"), " \u00b7 ",
                   actionLink("btn_rev_reco", "revenir au quota recommandé")),
      if (isTRUE(qb$pct > 100))
        tags$small(class = "kpi-sub d-block fw-bold",
                   paste0("\u26a0 Au-delà du ", lib_base(qb), " du modèle de référence")))
  })

  # --- Carte 3 : quota actuel -------------------------------------------------
  output$carte_actuel_ui <- renderUI({
    qb <- quota_base()
    q  <- quota_actuel_val()
    if (is.na(q)) {
      return(div(class = "kpi-top-card",
        div(class = "kpi-eyebrow", "Quota actuel"),
        div(span(class = "quota-hero-val", style = "color:#adb5bd;", "\u2014"),
            span(class = "quota-hero-unit", "kg/an")),
        tags$small(class = "kpi-sub mt-2 d-block", "Non saisi (bloc « Données d'exploitation »)")))
    }
    pct_act <- if (!is.na(qb$max_an) && qb$max_an > 0) q / qb$max_an * 100 else NA_real_
    div(class = "kpi-top-card",
      div(class = "kpi-eyebrow", "Quota actuel"),
      div(span(class = "quota-hero-val", fmt_int(q)), span(class = "quota-hero-unit", "kg/an")),
      if (!qb$calc_fait) tags$small(class = "kpi-sub mt-2 d-block", "Calculer pour comparer")
      else tagList(
        tags$small(class = "kpi-sub mt-2 d-block fw-bold", ecart_txt(q, qb$q_reco, "quota recommandé")),
        if (!isTRUE(qb$pct == qb$pct_reco))
          tags$small(class = "kpi-sub d-block", ecart_txt(q, qb$q_rev, "quota révisé")),
        if (!is.na(pct_act))
          tags$small(class = "kpi-sub d-block",
                     paste0(fmt_int(pct_act), " % du ", lib_base(qb),
                            if (pct_act > 100) " \u2014 au-delà" else "")))
    )
  })

  # ---------------------------------------------------------------------------
  # QUOTAS ENREGISTRÉS — session en cours (2026-09)
  #
  #   Une ligne par (espèce, lac) ; réenregistrer le même lac pour la même
  #   espèce REMPLACE la ligne. Conservé en mémoire seulement : fermer ou
  #   recharger la page (ou la mise en veille du serveur) efface la table —
  #   exporter avant de quitter.
  #
  #   Masse moyenne prélevée et Succès : moyennes annuelles sur les 5
  #   DERNIÈRES ANNÉES DISPONIBLES du lac (règle fixe pour l'export, 2026-09
  #   v2 — indépendante de la fenêtre affichée sous la figure). La fenêtre
  #   part de la dernière saison présente dans les données ; les années sans
  #   donnée à l'intérieur de la fenêtre ne sont pas comblées. La colonne
  #   « Période exploitation » indique les années réellement couvertes.
  #   Le succès est la MOYENNE DES SUCCÈS ANNUELS (chaque année pèse autant),
  #   comme dans l'onglet d'analyse — et non le ratio captures totales /
  #   effort total, qui pondérerait par l'effort. Renseignés uniquement si le
  #   lac d'exploitation est le lac du calcul.
  # ---------------------------------------------------------------------------
  quotas_enregistres_rv <- reactiveVal(data.frame())
  # Points 7 et 9 (2026-12-15) : clés (espèce|lac) enregistrées depuis le
  # dernier export. Alimente l'avertissement du navigateur à la fermeture,
  # la pastille orange et le bouton Exporter mis en évidence.
  cles_non_exportees_rv <- reactiveVal(character(0))
  observeEvent(cles_non_exportees_rv(), {
    session$sendCustomMessage("quotas_non_exportes", length(cles_non_exportees_rv()))
  }, ignoreInit = TRUE)

  cle_enregistrement <- function() {
    no <- cle_lac_potentiel()
    id <- if (!is.na(no)) no else nom_lac_effectif()
    paste0(espece_active_rv(), "|", id)
  }

  # Étape 4 : intrants du quota, avec leur source, pour l'export. Les champs
  # propres à une autre espèce restent vides (NA).
  intrants_export <- function() {
    esp  <- espece_active_rv()
    a1   <- function(x) if (is.null(x) || length(x) == 0) NA else x[[1]]
    r    <- results()
    clim <- esp %in% c("touladi", "dore")
    tr   <- tryCatch(tair_resolu(),      error = function(e) NULL)
    gr   <- tryCatch(g_resolu(),         error = function(e) NULL)
    th   <- tryCatch(therm_resolved(),   error = function(e) NULL)
    o2   <- tryCatch(o2_resolved(),      error = function(e) NULL)
    hb   <- tryCatch(habitat_resolved(), error = function(e) NULL)
    li   <- tryCatch(resolve_linf(linf_resolved()$value, r$sup), error = function(e) NULL)
    ifa  <- tryCatch(ifa_habitat_raw(),  error = function(e) NULL)
    k    <- if (!is.null(ifa) && !is.null(ifa$inventaires)) inv_effectif(ifa) else NA
    date_profil <- if (!is.na(a1(k)) && "date_label" %in% names(ifa$inventaires))
      as.character(ifa$inventaires$date_label[ifa$inventaires$inv_key == k][1]) else NA
    src_clim <- function(x) {
      if (is.null(x)) return(NA)
      switch(a1(x$source) %||% "",
             climat = paste0("Info-Climat, ", fmt_annees(x$annees)),
             lacs   = "onglet Lacs",
             aucune = "aucune",
             a1(x$source))
    }
    sp  <- input[[paste0("especes_presentes_", esp)]]
    ii  <- tryCatch(intrants_items(), error = function(e) NULL)
    list(
      "Prof. max (m)"          = a1(r$prof_max),
      "Prof. moy. (m)"         = a1(r$prof_moy),
      "Conductivité (µS/cm)"   = if (clim) a1(input$conductivite) else NA,
      "Secchi (m)"             = if (esp == "dore") a1(input$secchi) else NA,
      "pH"                     = if (esp == "omble") a1(input$ph_eau) else NA,
      "T° air (°C)"            = if (clim) round(a1(tr$value), 2) else NA,
      "Source T° air"          = if (clim) src_clim(tr) else NA,
      "Fenêtre climatique (ans)" = if (clim && identical(a1(tr$source), "climat"))
                                     n_annees_climat() else NA,
      "DJC5"                   = if (esp == "dore") round(a1(gr$value)) else NA,
      "Source DJC5"            = if (esp == "dore") src_clim(gr) else NA,
      "Linf LT (mm)"           = if (esp == "touladi") round(a1(li$value_lt)) else NA,
      "Source Linf"            = if (esp == "touladi")
                                   a1(tryCatch(linf_resolved()$source, error = function(e) NA) %||% li$source)
                                 else NA,
      "Thermocline (m)"        = if (clim) round(a1(th$value), 1) else NA,
      "Source thermocline"     = if (clim) a1(th$source) else NA,
      "O2 : m sous 5 ppm"      = if (esp == "omble") a1(o2$value) else NA,
      "Source O2"              = if (esp == "omble") a1(o2$source) else NA,
      "T°/O2 : m inadéquats"   = if (esp == "omble") a1(hb$value) else NA,
      "Date du profil"         = date_profil,
      "Espèces présentes"      = if (length(sp) == 0) "aucune autre espèce cochée"
                                 else paste(libelles_especes(sp, esp), collapse = ", "),
      "Tributaire/émissaire"   = if (esp == "omble") a1(input$tributaire_emissaire_omble) else NA,
      "Camps/chalets"          = if (esp == "omble") a1(input$nb_chalets_omble) else NA,
      "Données utilisées (modèle de référence)" =
        if (is.null(ii)) NA else paste(vapply(ii$items, `[[`, character(1), "txt"), collapse = " · ")
    )
  }

  # Point 8 et Q10 (2026-12-15) : l'onglet « Modèles » de l'export est
  # remplacé par une colonne texte de l'onglet Détails, une ligne par quota :
  # quota recommandé de chaque modèle et de chaque grille disponible, chacun à
  # son taux recommandé (comme le tableau « Détail par modèle »). Garde ce que
  # donnaient les autres méthodes, utile quand le quota révisé suit une
  # méthode régionale. Les modèles indisponibles sont omis.
  quotas_modeles_txt <- function() {
    r  <- results(); qb <- quota_base()
    if (is.na(qb$sup)) return(NA_character_)
    mods <- vapply(names(config()$modeles), function(k) {
      v <- r[[k]]$rendement_ha
      if (is.null(v) || is.na(v)) return(NA_character_)
      paste0(config()$modeles[[k]]$nom, " ",
             fmt_int(v * taux_reco(config()$modeles[[k]]) / 100 * qb$sup),
             if (identical(k, qb$ref_m$cle)) " (référence)" else "")
    }, character(1))
    regs <- vapply(regions_actives(), function(g) {
      v <- as.numeric(g$val)
      if (is.na(v)) NA_character_ else paste0(g$nom, " ", fmt_int(v * PCT_RENDEMENT / 100 * qb$sup))
    }, character(1))
    x <- c(mods, regs); x <- x[!is.na(x)]
    if (length(x) == 0) NA_character_ else paste(x, collapse = " · ")
  }

  # Point 8 : région administrative du lac, pour l'onglet Résumé. Colonne
  # « Région » de l'onglet Lacs si elle est lue, sinon préfixe du no d'UE
  # (« 08-07204-IPE » -> « 08 »). NA pour un lac saisi à la main.
  region_lac <- function(no) {
    pb <- tryCatch(pothal_brut(), error = function(e) NULL)
    if (is.null(pb) || is.null(pb$lacs) || is.na(no) || !("nolac" %in% names(pb$lacs)))
      return(NA_character_)
    l <- pb$lacs[!is.na(pb$lacs$nolac) & normaliser_nolac(pb$lacs$nolac) == no, , drop = FALSE]
    if (nrow(l) == 0) return(NA_character_)
    col_reg <- grep("r.gion", names(l), ignore.case = TRUE, value = TRUE)
    v <- if (length(col_reg) > 0) as.character(l[[col_reg[1]]]) else character(0)
    v <- v[!is.na(v) & nzchar(trimws(v))]
    if (length(v) > 0) return(trimws(v[1]))
    if ("ue_min" %in% names(l) && !is.na(l$ue_min[1])) sub("-.*$", "", as.character(l$ue_min[1]))
    else NA_character_
  }

  # Point 8 : territoire (fichier d'exploitation), seulement si les données
  # d'exploitation sont celles du même lac. NA sinon.
  territoire_lac <- function(corr) {
    if (!(corr %in% c("identique", "non_verifiable"))) return(NA_character_)
    b <- tryCatch(exploit_edited_rv(), error = function(e) NULL)
    if (is.null(b) || !("territoire" %in% names(b))) return(NA_character_)
    v <- as.character(b$territoire); v <- v[!is.na(v) & nzchar(trimws(v))]
    if (length(v) > 0) v[1] else NA_character_
  }


  # Empiler deux tableaux de quotas (session et reprise) : colonnes absentes
  # complétées par NA ; types différents ramenés au texte.
  empiler <- function(a, b) {
    if (nrow(a) == 0) return(b)
    if (nrow(b) == 0) return(a)
    tryCatch(dplyr::bind_rows(a, b), error = function(e) {
      communs <- intersect(names(a), names(b))
      for (col in communs) if (!identical(class(a[[col]]), class(b[[col]]))) {
        a[[col]] <- as.character(a[[col]]); b[[col]] <- as.character(b[[col]])
      }
      dplyr::bind_rows(a, b)
    })
  }

  observeEvent(input$btn_enregistrer_quota, {
    qb <- quota_base()
    if (!qb$calc_fait || is.na(qb$q_rev)) {
      showNotification("Calculer le quota avant de l'enregistrer.", type = "warning", duration = 4)
      return()
    }
    # Données d'exploitation : même lac seulement (voir correspondance_lacs),
    # toujours sur les 5 dernières années disponibles
    corr   <- correspondance_lacs()
    df_obs <- if (corr %in% c("identique", "non_verifiable")) tryCatch({
                base <- exploit_edited_rv()
                if (is.null(base) || nrow(base) == 0 || is.na(sup_exploit())) NULL
                else appliquer_fenetre(ajouter_indicateurs(base, sup_exploit()), "5")
              }, error = function(e) NULL) else NULL
    a_obs  <- !is.null(df_obs) && nrow(df_obs) > 0
    moy    <- function(x) { m <- mean(x, na.rm = TRUE); if (is.finite(m)) m else NA_real_ }
    note_obs <- switch(corr,
      aucun          = "Aucune donnée d'exploitation sélectionnée",
      different      = "Lac d'exploitation différent — non reporté",
      non_verifiable = "Correspondance des lacs non vérifiable (no lac absent)",
      if (!a_obs) "Aucune donnée d'exploitation pour ce lac" else "")
    periode <- if (a_obs) {
      an <- sort(unique(df_obs$annee))
      paste0(min(an), "\u2013", max(an), " (", length(an), " an", if (length(an) > 1) "s",
             " de données sur les 5 dernières années disponibles)")
    } else NA_character_

    no <- cle_lac_potentiel()
    ligne <- data.frame(
      cle                             = cle_enregistrement(),
      # interne, non exporté : quota saisi (NA = suivait le quota recommandé)
      .q_saisi                        = q_rev_rv(),
      # Point 8 : région et territoire, repris dans l'onglet Résumé
      "Région"                        = region_lac(no),
      "Territoire"                    = territoire_lac(corr),
      "Espèce"                        = config()$nom,
      "No lac"                        = if (is.na(no)) NA_character_ else no,
      "Nom du lac"                    = nom_lac_effectif(),
      "Superficie (ha)"               = qb$sup,
      # Traçabilité (B6, 2026-09-29) : de quel modèle et de quel taux vient le quota
      "Modèle de référence"           = qb$ref_m$nom,
      "Rendement de base (kg/ha)"     = round(qb$max_ha, 3),
      "Taux recommandé (%)"           = qb$pct_reco,
      "Quota recommandé (kg/an)"      = qb$q_reco,
      "Quotas des modèles (kg/an)"    = quotas_modeles_txt(),
      "Quota révisé (kg/an)"          = qb$q_rev,
      "Taux révisé (%)"               = qb$pct,
      "Justification"                 = trimws(input$justif_quota %||% ""),
      "Quota actuel (kg/an)"          = quota_actuel_val(),
      "Masse moyenne prélevée (kg/an)" = if (a_obs) round(moy(df_obs$masse_totale_kg)) else NA_real_,
      "Succès moy. (n/j-p)"           = if (a_obs) round(moy(df_obs$succes), 3) else NA_real_,
      "Période exploitation"          = periode,
      "Note exploitation"             = note_obs,
      check.names = FALSE, stringsAsFactors = FALSE
    )
    # Étape 4 : intrants, sources, version et date
    ligne <- cbind(ligne,
                   as.data.frame(intrants_export(), check.names = FALSE, stringsAsFactors = FALSE),
                   data.frame("Version AquaQuota" = VERSION_APP,
                              "Enregistré le"     = format(Sys.time(), "%Y-%m-%d %H:%M"),
                              check.names = FALSE, stringsAsFactors = FALSE))
    # Réenregistrer le même lac pour la même espèce remplace sa ligne (Q1)
    tab <- quotas_enregistres_rv()
    if (nrow(tab) > 0) tab <- tab[tab$cle != ligne$cle, , drop = FALSE]
    quotas_enregistres_rv(empiler(tab, ligne))
    # Quotas non exportés (point 7) : la clé rejoint la liste ; l'observateur
    # de cles_non_exportees_rv() avertit le navigateur
    cles_non_exportees_rv(union(cles_non_exportees_rv(), ligne$cle))
    showNotification(paste0("Quota enregistré : ", ligne[["Nom du lac"]], " (", config()$nom, ")."),
                     type = "message", duration = 3)
  })

  # Statut sous le bouton : enregistré ? toujours à jour ?
  output$revise_statut_ui <- renderUI({
    tab <- quotas_enregistres_rv()
    if (nrow(tab) == 0) return(NULL)
    l <- tab[tab$cle == cle_enregistrement(), , drop = FALSE]
    if (nrow(l) == 0) return(NULL)
    qb <- quota_base()
    j_enr  <- l[["Justification"]][1] %||% ""
    if (is.na(j_enr)) j_enr <- ""
    a_jour <- !is.na(qb$q_rev) && isTRUE(as.numeric(l[["Quota révisé (kg/an)"]][1]) == qb$q_rev) &&
              identical(trimws(input$justif_quota %||% ""), j_enr)
    span(class = paste("statut-enreg", if (!a_jour) "perime"),
         if (a_jour) paste0("\u2713 Enregistré (", l[["Enregistré le"]][1], ")")
         else paste0("Modifié depuis l'enregistrement (", fmt_int(l[["Quota révisé (kg/an)"]][1]),
                     " kg/an) — réenregistrer"))
  })

  # Changement de lac ou d'espèce : le taux révisé repart du taux enregistré
  # pour ce lac et cette espèce, sinon du taux recommandé.
  # Fenêtre de la récolte observée : 5 ans par défaut à chaque changement de lac
  observeEvent(lac_courant_rv(), fenetre_rv("5"), ignoreInit = TRUE)

  observeEvent(list(lac_courant_rv(), espece_active_rv(), saisie_libre_rv()), {
    tab <- quotas_enregistres_rv()
    l   <- if (nrow(tab) > 0) tab[tab$cle == cle_enregistrement(), , drop = FALSE] else tab
    # Étape 4 : quota saisi pour ce lac (NA = suit le quota recommandé) et
    # justification enregistrée, sinon champ vide
    q <- if (nrow(l) > 0) suppressWarnings(as.numeric(l[[".q_saisi"]][1])) else NA_real_
    q_rev_rv(if (length(q) == 1) q else NA_real_)
    j <- if (nrow(l) > 0 && "Justification" %in% names(l)) l[["Justification"]][1] else ""
    updateTextAreaInput(session, "justif_quota", value = if (is.na(j)) "" else j)
  }, ignoreInit = TRUE)

  # ---------------------------------------------------------------------------
  # DONNÉES UTILISÉES — provenance des intrants du modèle de référence
  #
  #   Résume, sous le quota, d'où vient chaque donnée du modèle de référence
  #   et signale les valeurs théoriques (replis) : le quota n'a pas la même
  #   solidité s'il repose sur des mesures récentes ou sur des formules de
  #   repli. Affiché seulement quand le calcul est à jour : tout changement
  #   d'intrant ou de source rend le calcul périmé (voir l'observateur de
  #   péremption), donc l'état des sources lu ici est celui du calcul.
  #   Chaque élément : list(texte, theorique = TRUE/FALSE).
  # ---------------------------------------------------------------------------
  linf_libelle <- function() {
    lr <- linf_resolved()
    if (is.na(lr$value)) return(list(txt = "formule de Lester (aucune donnée de spécimens)", theo = TRUE))
    switch(mode_src$linf(),
      manual    = list(txt = "saisie manuelle", theo = FALSE),
      theorique = list(txt = "formule de Lester (choisie)", theo = TRUE),
      list(txt = paste0("spécimens, n = ", lr$n, " \u2265 300 mm",
                        if (isTRUE(lr$n < LINF_N_FIABLE)) " — fragile" else ""),
           theo = FALSE))
  }

  source_param <- function(lg, cle, champ) {
    fich <- lg[[cle]]; src <- lg[[paste0(cle, "_source")]]; dt <- lg[[paste0(cle, "_date")]]
    if (is.null(fich) || is.na(fich)) return("saisie manuelle")
    if (!is.na(champ) && abs(champ - fich) > 1e-6) return("modifiée manuellement")
    if (identical(src, "Profil (repli)") || identical(src, "Profil")) paste0("profil ", dt)
    else paste0("Parametre", if (!is.null(dt) && !is.na(dt)) paste0(" ", dt) else "")
  }

  # Étape 4 : les éléments sont calculés dans un réactif, réutilisé par
  # l'export (colonne « Données utilisées »).
  intrants_items <- reactive({
    calc_fait <- isTRUE(calc_valide_rv()) &&
                 !is.null(tryCatch(results(), error = function(e) NULL))
    if (!calc_fait) return(NULL)
    r     <- results()
    ref_m <- modele_reference(r, config()$cascade_reference, config()$modeles)
    if (is.null(ref_m)) return(NULL)
    intr  <- config()$modeles[[ref_m$cle]]$intrants
    res   <- r[[ref_m$cle]]
    lg    <- inv_ligne_courante()

    el <- function(txt, theo = FALSE) list(txt = txt, theo = isTRUE(theo))
    items <- lapply(intr, function(k) switch(k,
      A    = el(paste0("Superficie ", fmt_int(r$sup), " ha")),
      Dmax = el(paste0("Prof. max ", fmt_nb(r$prof_max, 1), " m")),
      Dmn  = el(paste0("Prof. moy. ", fmt_nb(r$prof_moy, 1), " m")),
      # Intrants facultatifs (B2, B4, B8) : affichés seulement s'ils sont connus
      Dmn_seule     = el(paste0("Prof. moy. ", fmt_nb(r$prof_moy, 1), " m")),
      Dmn_optionnel = if (!is.na(r$prof_moy)) el(paste0("Prof. moy. ", fmt_nb(r$prof_moy, 1), " m")) else NULL,
      A_optionnel   = if (!is.na(r$sup)) el(paste0("Superficie ", fmt_int(r$sup), " ha")) else NULL,
      TDS_optionnel = if (!is.na(r$tds)) el(paste0("SDT ", fmt_nb(r$tds, 1), " mg/L (conductivité ",
                        fmt_nb(input$conductivite, 1), " µS/cm, ",
                        source_param(lg, "cond", input$conductivite), ")")) else NULL,
      T_air_repli = if (is.na(r$T_air)) NULL else {
        tr <- tair_resolu()
        src <- switch(tr$source, climat = paste0("Info-Climat, ", fmt_annees(tr$annees)),
                      lacs = "onglet Lacs", "saisie manuelle")
        el(paste0("T° air ", fmt_nb(r$T_air, 2), " °C (", src, ")"))
      },
      T_air = if (is.na(r$T_air)) el("T° air absente (pas de repli théorique possible)", TRUE) else {
        tr <- tair_resolu()
        src <- switch(tr$source, climat = paste0("Info-Climat, ", fmt_annees(tr$annees)),
                      lacs = "onglet Lacs", "saisie manuelle")
        el(paste0("T° air ", fmt_nb(r$T_air, 2), " °C (", src, ")"))
      },
      Linf = {
        ll <- linf_libelle()
        el(paste0("Linf ", fmt_int(r$linf_value), " mm LT, soit ", fmt_int(r$linf_value_lf),
                  " mm LF au modèle (", ll$txt, ")"), ll$theo)
      },
      Dth_obs = {
        dsrc <- res$Dth_source %||% ""
        if (grepl("^observ", dsrc)) {
          tr  <- tryCatch(therm_resolved(), error = function(e) NULL)
          src <- if (identical(mode_src$therm(), "manual")) "saisie manuelle"
                 else if (identical(mode_src$therm(), "mediane"))
                   paste0("médiane de ", tr$details$n, " profils d'août-septembre, bas du métalimnion")
                 else if (!is.null(tr$date_label))
                   paste0("profil ", tr$date_label, ", bas du métalimnion") else "profil"
          el(paste0("Thermocline ", fmt_nb(res$Dth, 1), " m (", src, ")"))
        } else if (grepl("^th", dsrc) && identical(mode_src$therm(), "theorique")) {
          el(paste0("Thermocline ", fmt_nb(res$Dth, 1), " m (formule de Lester, éq. 33 — choisie)"))
        } else if (grepl("^th", dsrc)) {
          el(paste0("Thermocline ", fmt_nb(res$Dth, 1), " m (repli théorique, Shuter)"), TRUE)
        } else el("Lac traité comme non stratifié (aucune thermocline)", TRUE)
      },
      TDS = el(paste0("SDT ", fmt_nb(r$tds, 1), " mg/L (conductivité ",
                      fmt_nb(input$conductivite, 1), " µS/cm, ",
                      source_param(lg, "cond", input$conductivite), ")")),
      z_sec = el(paste0("Secchi ", fmt_nb(input$secchi, 1), " m (",
                        source_param(lg, "secchi", input$secchi), ")")),
      G = {
        gr  <- g_resolu()
        src <- if (identical(gr$source, "climat")) paste0("Info-Climat, ", fmt_annees(gr$annees))
               else "saisie manuelle"
        el(paste0("DJC5 ", fmt_nb(gr$value, 0), " (", src, ")"))
      },
      grp = {
        esp <- input[[paste0("especes_presentes_", espece_active_rv())]]
        # Étape 3 : espèces nommées plutôt que « n espèce(s) cochée(s) »
        noms <- libelles_especes(esp, espece_active_rv())
        el(if (length(esp) == 0) "Espèces : aucune autre espèce cochée"
           else paste0("Espèces : ", paste(noms, collapse = ", ")))
      },
      pH = if (!is.na(input$ph_eau))
             el(paste0("pH ", fmt_nb(input$ph_eau, 2), " (", source_param(lg, "ph", input$ph_eau), ")"))
           else el("pH non saisi (réduction non appliquée)"),
      o2_pct_reduction = {
        o2 <- tryCatch(o2_resolved(), error = function(e) NULL)
        if (is.null(o2) || is.na(o2$value)) el("O\u2082 : aucune donnée (réduction non appliquée)")
        else el(paste0("O\u2082 : ", fmt_m(o2$value), " m sous 5 ppm (comptage par mètre",
                       texte_non_evalue(o2$z_bas, o2$non_evalue), ")"))
      },
      tributaire_absent = el(paste0("Tributaire/émissaire : ",
                                    input$tributaire_emissaire_omble %||% "inconnu")),
      nb_chalets = if (!is.na(input$nb_chalets_omble %||% NA))
                     el(paste0(fmt_int(input$nb_chalets_omble), " camp(s)/chalet(s)")) else NULL,
      NULL))
    items <- Filter(Negate(is.null), items)
    list(items = items, n_theo = sum(vapply(items, `[[`, logical(1), "theo")))
  })

  output$intrants_ui <- renderUI({
    ii <- intrants_items()
    if (is.null(ii)) return(NULL)
    items  <- ii$items
    n_theo <- ii$n_theo

    div(class = "intrants-box",
      div(class = "intrants-titre",
          # Le nom du modèle figure déjà sur la carte du quota : pas de répétition
          span("Données utilisées"),
          if (n_theo == 0) span(class = "intrants-statut ok", "aucune valeur théorique")
          else span(class = "intrants-statut theo",
                    paste0("\u26a0 ", n_theo, " valeur", if (n_theo > 1) "s" else "",
                           " théorique", if (n_theo > 1) "s" else ""))),
      div(class = "intrants-liste",
        lapply(seq_along(items), function(i) tagList(
          if (i > 1) span(class = "intrants-sep", " \u00b7 "),
          span(class = if (items[[i]]$theo) "intrants-theo" else NULL, items[[i]]$txt))))
    )
  })

  # Valeurs dynamiques dans la card pct (rangée 2)


  # Tableau collapsible — état (ouvert par défaut)
  detail_collapsed_rv     <- reactiveVal(FALSE)
  tab2_table_collapsed_rv <- reactiveVal(FALSE)

  observeEvent(input$btn_toggle_tab2_table, {
    tab2_table_collapsed_rv(!tab2_table_collapsed_rv())
    label <- if (tab2_table_collapsed_rv()) "▸ Afficher" else "▾ Masquer"
    updateActionButton(session, "btn_toggle_tab2_table", label = label)
  })

  observeEvent(input$btn_toggle_detail, {
    detail_collapsed_rv(!detail_collapsed_rv())
    label <- if (detail_collapsed_rv()) "▸ Afficher" else "▾ Masquer"
    updateActionButton(session, "btn_toggle_detail", label = label)
  })

  output$detail_table_container <- renderUI({
    if (detail_collapsed_rv()) return(NULL)
    tagList(
      DT::dataTableOutput("table_modeles"),
      uiOutput("table_note")
    )
  })

  # ---------------------------------------------------------------------------
  # FIGURE — Positionnement sur une ligne (kg/an)   [révision 2026-09]
  #
  #   Retour à une figure à UNE seule ligne (demande du 2026-09), mais :
  #     - axe partant de ZÉRO et en kg/an (l'unité de la décision, mêmes
  #       chiffres que les cartes) — l'ancienne barre en kg/ha « zoomait »
  #       l'échelle et exagérait visuellement les écarts ;
  #     - aucune zone colorée (la borne de 90 % n'a pas de base
  #       méthodologique ; couleurs à rediscuter plus tard) ;
  #     - modèles et grilles régionales affichés seulement s'ils sont cochés
  #       (« Comparer » dans le tableau), y compris le modèle de référence
  #       (révision 2026-09 v2).
  #   Repères, distingués sans couleur (style de trait + symbole) :
  #     Recommandé = trait plein épais | Révisé = trait plein fin + losange
  #     Actuel = tirets | Récolte observée = triangle sous la ligne
  #   Au-dessus de la ligne : recommandé, révisé, modèles ; en dessous :
  #   actuel, observé. Étiquettes réparties en « couloirs » pour éviter les
  #   chevauchements.
  #   Rendement observé = masse récoltée annuelle moyenne (kg/an) sur la
  #   fenêtre choisie, affiché seulement si le lac d'exploitation est celui du
  #   calcul (sinon il porterait sur un autre lac).
  # ---------------------------------------------------------------------------
  modeles_compares_rv <- reactiveVal(character(0))
  observeEvent(input$modele_comparer, {
    ev  <- input$modele_comparer
    cur <- modeles_compares_rv()
    modeles_compares_rv(if (isTRUE(ev$coche)) union(cur, ev$cle) else setdiff(cur, ev$cle))
  })
  # Les clés diffèrent d'une espèce à l'autre : on repart de zéro
  observeEvent(espece_active_rv(), modeles_compares_rv(character(0)), ignoreInit = TRUE)

  #' Répartit des étiquettes sans chevauchement : ancrage, puis couloirs.
  #' Largeur estimée en % de la piste (~0,75 % par caractère à ~11,5 px sur
  #' une piste de ~850 px) — approximation d'affichage seulement.
  #'
  #' Ancrage (révision 2026-12-15) : deux repères voisins (ex. quota
  #' recommandé et quota révisé à quelques kg/an) étaient empilés en deux
  #' couloirs, et le trait du couloir du haut traversait l'étiquette du bas.
  #' Maintenant, quand deux étiquettes centrées se chevauchent, celle de gauche
  #' se termine à son repère (« droite ») et celle de droite commence au sien
  #' (« gauche ») : elles restent côte à côte dans le même couloir, chacune
  #' du côté de son trait. Un couloir supérieur ne sert qu'en dernier recours.
  #' Près des bords de la piste, l'ancrage garde l'étiquette dans la carte.
  #' @return list(couloir = indices (0 = le plus proche de la ligne),
  #'              ancre = "centre" | "gauche" (commence au repère) |
  #'                      "droite" (se termine au repère))
  couloirs_etiquettes <- function(x_pct, textes, n_max = 4L) {
    n <- length(x_pct)
    if (n == 0) return(list(couloir = integer(0), ancre = character(0)))
    larg  <- nchar(textes) * 0.75 + 1.5
    ancre <- rep("centre", n)
    ancre[x_pct < 8]  <- "gauche"
    ancre[x_pct > 92] <- "droite"
    bornes <- function(i, a = ancre[i]) switch(a,
      centre = c(x_pct[i] - larg[i] / 2, x_pct[i] + larg[i] / 2),
      gauche = c(x_pct[i] - 0.5, x_pct[i] - 0.5 + larg[i]),
      droite = c(x_pct[i] + 0.5 - larg[i], x_pct[i] + 0.5))
    chevauche <- function(a, b) !(a[2] < b[1] || a[1] > b[2])
    ord <- order(x_pct)
    # Voisins qui se chevauchent : écarter les étiquettes de part et d'autre
    for (j in seq_len(n - 1L)) {
      i1 <- ord[j]; i2 <- ord[j + 1L]
      if (chevauche(bornes(i1), bornes(i2))) {
        if (ancre[i1] != "gauche") ancre[i1] <- "droite"
        if (ancre[i2] != "droite") ancre[i2] <- "gauche"
      }
    }
    occ <- vector("list", n_max)
    res <- integer(n)
    for (i in ord) {
      b <- bornes(i)
      k <- 1L
      while (k <= n_max && any(vapply(occ[[k]], function(iv) chevauche(b, iv), logical(1))))
        k <- k + 1L
      if (k > n_max) k <- n_max   # dernier couloir : chevauchement accepté
      occ[[k]] <- c(occ[[k]], list(b))
      res[i] <- k - 1L
    }
    list(couloir = res, ancre = ancre)
  }

  output$gauge_rdr_ui <- renderUI({
    qb <- quota_base()
    if (!qb$calc_fait || is.na(qb$max_an) || qb$max_an <= 0) return(NULL)
    r   <- results()
    sup <- qb$sup
    ref_m <- qb$ref_m

    q_reco <- qb$q_reco
    q_rev  <- if (isTRUE(qb$revise)) qb$q_rev else NA_real_
    q_act  <- quota_actuel_val()

    base_exp  <- tryCatch(exploit_edited_rv(), error = function(e) NULL)
    a_recolte <- !is.null(base_exp) && nrow(base_exp) > 0
    df_obs    <- tryCatch(exploit_data_kpi(), error = function(e) NULL)
    meme_lac  <- correspondance_lacs() %in% c("identique", "non_verifiable")
    q_obs <- if (meme_lac && !is.null(df_obs) && nrow(df_obs) > 0)
               mean(df_obs$masse_totale_kg, na.rm = TRUE) else NA_real_
    if (!is.finite(q_obs)) q_obs <- NA_real_

    # Modèles affichés : UNIQUEMENT ceux cochés dans le tableau (2026-09 v2 —
    # le maximum de référence n'est plus affiché d'office). Le modèle utilisé
    # en référence garde un symbole plein ; les autres, un symbole vide.
    coches <- modeles_compares_rv()
    pts <- list()
    for (k in config()$cascade_reference) {
      if (!(paste0("mod:", k) %in% coches)) next
      res <- r[[k]]
      if (!is.null(res) && !is.na(res$rendement_ha)) {
        # Aucun suffixe « (recommandé) » (2026-09 v3) : il se confondait avec le
        # quota recommandé. Seul le symbole (plein = référence) les distingue.
        est_ref <- identical(k, ref_m$cle)
        pts[[length(pts) + 1]] <- list(nom = config()$modeles[[k]]$nom,
                                       val = res$rendement_ha * sup,
                                       type = if (est_ref) "ref" else "mod")
      }
    }
    for (g in regions_actives()) {
      if (!(paste0("reg:", g$key) %in% coches) || is.na(g$val)) next
      pts[[length(pts) + 1]] <- list(nom = g$nom, val = as.numeric(g$val) * sup, type = "mod")
    }

    # Échelle : 0 -> plus grande valeur affichée + 8 %, graduations « propres »
    tous  <- c(vapply(pts, `[[`, numeric(1), "val"), q_reco, q_rev, q_act, q_obs)
    kg    <- function(v) paste0(fmt_int(v), " kg/an")
    ticks <- pretty(c(0, max(tous, na.rm = TRUE) * 1.08), n = 6)
    xmax  <- max(ticks)
    xp    <- function(v) 100 * v / xmax

    # --- Éléments au-dessus : repères de quota + modèles ---------------------
    haut <- Filter(Negate(is.null), c(
      # Étiquettes sur deux lignes (2026-09 v3) : nom puis valeur — environ deux
      # fois moins larges, donc moins d'empilement quand on coche des modèles.
      # Aucun pourcentage du maximum (retirés, v3) ; le taux reste seulement
      # pour le quota révisé, puisqu'il le définit.
      list(if (!is.na(q_reco)) list(v = q_reco, nom = "Quota recommandé", val = kg(q_reco),
                                   trait = "3px solid #2C3E50", cls = "", sym = NULL)),
      list(if (!is.na(q_rev)) list(v = q_rev,
                                  nom = paste0("Quota révisé (", fmt_nb(qb$pct, 0), " %)"), val = kg(q_rev),
                                  trait = "1.5px solid #2C3E50", cls = "", sym = "rev")),
      lapply(pts, function(p) list(v = p$val, nom = p$nom, val = kg(p$val),
                                   trait = "1px solid #868E96",
                                   cls = "", sym = p$type))
    ))
    # --- En dessous : quota actuel (trait = limite) et récolte observée
    # (triangle = mesure) — formes différentes pour ne pas confondre une
    # limite réglementaire avec ce qui a été prélevé.
    bas <- Filter(Negate(is.null), list(
      if (!is.na(q_act)) list(v = q_act, nom = "Quota actuel", val = kg(q_act),
                              trait = "2px dashed #2C3E50", cls = "", sym = NULL),
      if (!is.na(q_obs)) list(v = q_obs,
                              nom = "Récolte observée", val = kg(q_obs),
                              trait = "1px solid #898781", cls = "", sym = "rec")
    ))

    H <- 32L  # hauteur d'un couloir (px) — deux lignes de texte
    placer <- function(el, dessus) {
      if (length(el) == 0) return(list(ui = NULL, h = 0L))
      x  <- vapply(el, function(e) xp(e$v), numeric(1))
      # Largeur d'une étiquette = sa plus longue ligne (nom ou valeur)
      pl <- couloirs_etiquettes(x, vapply(el, function(e)
              if (nchar(e$nom) >= nchar(e$val)) e$nom else e$val, character(1)))
      cl <- pl$couloir
      h  <- (max(cl) + 1L) * H + 4L
      ui <- lapply(seq_along(el), function(i) {
        e <- el[[i]]
        # Ancrage calculé par couloirs_etiquettes() : centré, ou du côté
        # opposé au repère voisin (le trait longe alors le bord de l'étiquette)
        ancre <- switch(pl$ancre[i],
          gauche = "transform:translateX(-4px);text-align:left;",
          droite = "transform:translateX(calc(-100% + 4px));text-align:right;",
          "transform:translateX(-50%);text-align:center;")
        pos_v <- paste0(if (dessus) "bottom:" else "top:", 4L + cl[i] * H, "px;")
        lien  <- paste0(if (dessus) "bottom:0;" else "top:0;", "height:", 4L + cl[i] * H, "px;")
        tagList(
          div(class = paste("lg-etiq", e$cls),
              style = paste0("left:", round(x[i], 2), "%;", pos_v, ancre),
              div(class = "lg-nom", e$nom), div(class = "lg-val", e$val)),
          div(class = "lg-lien",
              style = paste0("left:", round(x[i], 2), "%;", lien, "border-left:", e$trait, ";")))
      })
      list(ui = ui, h = h)
    }
    ph <- placer(haut, TRUE)
    pb <- placer(bas,  FALSE)

    # Traits et symboles sur la ligne
    sur_barre <- lapply(c(haut, bas), function(e) tagList(
      if (is.null(e$sym) || identical(e$sym, "rev"))
        div(class = "lg-trait", style = paste0("left:", round(xp(e$v), 2), "%; border-left:", e$trait, ";")),
      if (!is.null(e$sym))
        div(class = paste("lg-sym", e$sym), style = paste0("left:", round(xp(e$v), 2), "%;"),
            title = paste(e$nom, e$val))))

    axe <- div(class = "lg-axe",
      lapply(seq_along(ticks), function(i) div(class = "lg-tick",
        style = paste0("left:", round(xp(ticks[i]), 2), "%;",
                       if (i == 1) "transform:none;" else if (i == length(ticks)) "transform:translateX(-100%);" else ""),
        fmt_int(ticks[i]))))

    # --- Pied : fenêtre du rendement observé + légende -------------------------
    sel_fen  <- fenetre_rv()
    toggle_n <- if (a_recolte && meme_lac) div(class = "fm-fenetre",
      selecteur_fenetre("kpi_obs_n",
        choix    = c("5 ans" = "5", "10 ans" = "10", "20 ans" = "20"),
        selected = if (!is.null(sel_fen)) sel_fen else "5")) else NULL
    # Période de la récolte observée : sous le sélecteur 5/10/20 ans (v3),
    # plus sur la ligne. Années réellement présentes dans la fenêtre.
    an_obs <- if (!is.na(q_obs)) sort(unique(df_obs$annee)) else integer(0)
    ligne_obs <- div(
      div(class = "d-flex align-items-center gap-2 flex-wrap",
        tags$small(class = "kpi-sub",
          if (!a_recolte) "Récolte observée : aucune donnée d'exploitation pour ce lac"
          else if (!meme_lac) "Récolte observée : lac d'exploitation différent — non affichée"
          else if (is.na(q_obs)) "Récolte observée : aucune masse exploitable"
          else "Récolte observée (moyenne des dernières années disponibles) :"),
        toggle_n),
      if (length(an_obs) > 0)
        tags$small(class = "kpi-sub d-block",
                   paste0("Années couvertes : ", min(an_obs), "\u2013", max(an_obs), " (",
                          length(an_obs), " an", if (length(an_obs) > 1) "s", " de données)")))

    # U4 (étape 3) : la légende ne montre que les repères présents sur la ligne
    leg_trait <- function(style, txt) span(span(class = "lg-leg-trait", style = paste0("border-top:", style, ";")), txt)
    types_pts <- vapply(pts, `[[`, character(1), "type")
    legende <- div(class = "lg-legende",
      leg_trait("3px solid #2C3E50", paste0("Recommandé (", qb$pct_reco, " %)")),
      if (!is.na(q_rev))
        span(span(class = "lg-leg-sym", style = "width:9px;height:9px;background:#2C3E50;transform:rotate(45deg);"), "Révisé"),
      if (!is.na(q_act)) leg_trait("2px dashed #2C3E50", "Quota actuel"),
      if (!is.na(q_obs))
        span(span(class = "lg-leg-sym", style = "width:0;height:0;border-left:6px solid transparent;border-right:6px solid transparent;border-bottom:10px solid #2C3E50;"), "Récolte observée"),
      if ("ref" %in% types_pts)
        span(span(class = "lg-leg-sym", style = "width:11px;height:11px;border-radius:50%;background:#2C3E50;"), "Modèle de référence"),
      if ("mod" %in% types_pts)
        span(span(class = "lg-leg-sym", style = "width:11px;height:11px;border-radius:50%;border:2px solid #5a6b7b;"), "Modèle comparé"),
      if (length(pts) == 0)
        span(class = "fst-italic", "Cocher des modèles dans le tableau pour les comparer ici."))

    div(class = "mb-3 lg-carte",
      tags$strong(style = "font-size:12.5px;", "Positionnement des quotas (kg/an)"),
      div(class = "lg-zone",
        div(class = "lg-haut", style = paste0("height:", ph$h, "px;"), ph$ui),
        div(class = "lg-barre", sur_barre),
        div(class = "lg-bas", style = paste0("height:", pb$h, "px;"), pb$ui),
        axe),
      div(style = paste0("display:flex; justify-content:space-between; align-items:flex-end; ",
                         "flex-wrap:wrap; gap:12px; border-top:0.5px solid #e9ecef; ",
                         "padding-top:9px; margin-top:4px;"),
          ligne_obs, legende)
    )
  })

  # Tableau — Comparer | Modèle | Rendement de base (kg/ha) |
  # Quota recommandé (kg/an, au taux recommandé du modèle — indépendant du taux
  # révisé) | Note
  # La disponibilité (si applicable) est intégrée directement dans la colonne Note.
  output$table_modeles <- DT::renderDT({
    avail     <- model_availability()
    calc_fait <- isTRUE(calc_valide_rv()) &&
                 !is.null(tryCatch(results(), error = function(e) NULL))

    # Colonne « Comparer » rétablie (2026-09) : la figure revient à une seule
    # ligne ; cocher un modèle l'y ajoute. L'état des cases est lu avec
    # isolate() : cocher ne redessine pas le tableau (la case garde son état
    # dans le navigateur), il ne met à jour que la figure.
    coches_tab <- isolate(modeles_compares_rv())
    # (2026-09 v2) Toutes les lignes sont cochables, y compris le modèle de
    # référence, qui n'est plus affiché d'office sur la figure.
    case_cmp <- function(cle) {
      paste0("<input type='checkbox' class='cmp-mod' data-cle='", cle, "'",
             if (cle %in% coches_tab) " checked" else "", ">")
    }

    opts_base <- list(dom = "t", paging = FALSE, ordering = FALSE,
                      language = list(emptyTable = "Aucun résultat"))

    # En-tête simple, partagé par les deux états (vide / calculé).
    # Colonnes : 0 Modèle | 1 Max (kg/ha) | 2 Quota recommandé (kg/an) | 3 Note
    # La 4e colonne est TOUJOURS calculée à PCT_RECOMMANDE, indépendamment du
    # taux saisi en haut de l'onglet : l'en-tête le dit explicitement pour
    # éviter qu'elle semble contredire le quota estimé lorsque le taux diffère.
    ths_base <- htmltools::withTags(list(
          th(class = "th-unit", "Comparer"),
          th("Modèle"),
          th(class = "th-unit", title = paste0(
               "Valeur produite par le modèle : rendement maximal soutenu théorique (Lester, ",
               "Shuter) ou rendement de pêche empirique ou tabulé (autres modèles, grilles)."),
             "Rendement de base (kg/ha)"),
          th(class = "th-unit", title = paste0(
               "Quota recommandé de chaque modèle : rendement de base × taux recommandé × ",
               "superficie. Taux de ", PCT_RECOMMANDE, " % pour un RMS théorique, ",
               PCT_RENDEMENT, " % pour un rendement empirique, un quota de départ ou une ",
               "grille régionale. Indépendant du taux révisé saisi en haut de l'onglet."),
             "Quota recommandé (kg/an)"),
          th("Note")))
    sketch <- htmltools::withTags(table(class = "display", thead(tr(ths_base))))

    # Modèles de l'espèce active (ordre = cascade ; le 1er est le modèle de référence)
    cascade  <- config()$cascade_reference
    # R3 (étape 3) : deux groupes de lignes. D'abord le modèle recommandé et ses
    # replis (ordre de la cascade), ensuite les modèles de comparaison (hors
    # cascade : comparaison seulement, quota de départ), puis les grilles.
    est_comp <- vapply(cascade, function(k)
      isTRUE(config()$modeles[[k]]$comparaison_seulement) ||
        isTRUE(config()$modeles[[k]]$quota_depart), logical(1))
    keys_mod <- c(cascade[!est_comp], cascade[est_comp])
    ref_key  <- keys_mod[1]   # modèle RECOMMANDÉ (1er de la cascade)
    # Modèle réellement utilisé pour le quota : le 1er disponible de la cascade.
    # Diffère du recommandé quand une donnée obligatoire manque (2026-09 v2).
    ref_utilise <- if (calc_fait) {
      m <- modele_reference(tryCatch(results(), error = function(e) NULL), cascade, config()$modeles)
      if (is.null(m)) NA_character_ else m$cle
    } else NA_character_
    # Noms lus dans le registre (2026-12-14) : une seule source pour le
    # tableau, les cartes, la figure et la page Information.
    label_mod <- function(k) {
      lab <- config()$modeles[[k]]$nom %||% k
      # (2026-09 v2) Le 1er modèle garde TOUJOURS la mention « recommandé »,
      # même s'il est indisponible ; le modèle de repli effectivement utilisé
      # est alors marqué « utilisé en référence ».
      # Q3 (2026-12-15) : pastille sur la même ligne que le nom, au lieu
      # d'un suffixe entre parenthèses qui passait à la ligne
      if (identical(k, ref_key)) paste0(lab, " <span class='pastille-mod'>recommandé</span>")
      else if (identical(k, ref_utilise))
        paste0(lab, " <span class='pastille-mod'>utilisé en référence</span>")
      else lab
    }

    # Note affichée : indisponibilité en premier (si applicable), sinon détail du calcul
    note_avec_dispo <- function(k, note_calc) {
      info <- avail[[k]]
      if (!is.null(info) && !isTRUE(info$ok))
        return(paste0("Indisponible — ", info$note))
      note_calc
    }

    if (!calc_fait) {
      n_mod <- length(keys_mod)
      df_empty <- data.frame(
        "Comparer"                  = rep("", n_mod),
        "Modèle"                    = vapply(keys_mod, label_mod, character(1)),
        "Rendement de base (kg/ha)" = rep("—", n_mod),
        "Quota recommandé (kg/an)" = rep("—", n_mod),
        # Avant qu'un lac soit identifié : pas de liste d'intrants manquants
        # (2026-09-29) — elle couvrait tout le tableau dès l'ouverture
        "Note"                      = if (!afficher_msgs()) rep("En attente des données du lac", n_mod)
                                      else vapply(keys_mod, function(k) note_avec_dispo(k, ""), character(1)),
        check.names     = FALSE
      )
      return(DT::datatable(df_empty,
        # 2026-12-17 : la pastille « recommandé » de label_mod() est du HTML,
        # comme dans le tableau complet ; sans escape = FALSE, la balise
        # <span class='pastille-mod'> s'affichait en texte avant le calcul.
        # Contenu tiré du registre des modèles seulement (aucune saisie).
        escape    = FALSE,
        container = sketch,
        # Pas de sélection de ligne (2026-09 v4) : un clic ne surligne plus la
        # ligne en bleu ; seules les cases « Comparer » sont interactives.
        selection = "none",
        options   = opts_base,
        rownames = FALSE,
        class    = "table table-sm table-striped"
      ))
    }

    r   <- results()
    sup <- r$sup

    fmt_res <- function(res) {
      if (is.null(res) || is.na(res$rendement_ha)) list(num = NA_real_)
      else list(num = res$rendement_ha)
    }
    fl <- fmt_res(r$lester); fs <- fmt_res(r$shuter); fi <- fmt_res(r$ime)

    # --- Infobulles par modèle : quoi · comment · intrants -------------------
    # title= natif (survol navigateur), fiable dans une cellule DT échappée.
    tip_mod <- function(nom, texte, gras = FALSE) {
      cls <- if (gras) "model-name fw-bold" else "model-name"
      paste0("<span class='", cls, "'>", nom,
             " <span class='info-ic' title=\"", gsub('"', "&quot;", texte),
             "\">\u24d8</span></span>")
    }

    esp_nom  <- config()$nom
    part_cfg <- config()$modeles$ime$partition

    tt_lester <- "Modèle bioénergétique de référence (Lester et coll. 2021). Estime la biomasse au rendement maximal soutenu (B_rms) puis la mortalité naturelle (M) à partir de la morphométrie, de l'habitat thermique et de la croissance du Touladi. Intrants : superficie, prof. max, prof. moyenne, T° air, Linf."
    tt_shuter <- "Modèle empirique calibré sur la truite grise en Ontario (Shuter et coll. 1998). Régression log-log reliant le rendement à la superficie et aux solides dissous totaux (SDT). Intrants : superficie, SDT (depuis la conductivité)."
    tt_ime    <- paste0("Indice morpho-édaphique (Ryder 1965). Estime le rendement total de la communauté à partir du ratio SDT / profondeur moyenne (MEI), puis attribue ",
                        if (!is.null(part_cfg) && !is.na(part_cfg)) paste0(round(part_cfg * 100), " % à l'espèce (", esp_nom, ")") else "une part à l'espèce",
                        " selon OMNR 1982. Intrants : SDT, profondeur moyenne.")
    tt_reg    <- paste0("Rendement régional fixe (kg/ha) issu de documents régionaux du ministère. Valeur tabulée par région et type de communauté, indépendante des paramètres du lac : le quota recommandé la prend à ", PCT_RENDEMENT, " %. Références dans l'onglet « Information ».")
    tt_lester_savi <- paste0(
      "Modèle bioénergétique de référence pour le Doré (Lester et coll. 2002). Estime l'habitat thermo-optique (TOHA) à partir de la morphométrie, du Secchi et de la thermocline, puis le rendement (MSY) via les solides dissous totaux (SDT) et les degrés-jours (G). ",
      "TOHA (P_TOHA) : indice d'habitat thermo-optique, sans unité (0 à 1). ",
      "P_T : proportion épibenthique du lac (fraction du lac au-dessus de la thermocline), sans unité (0 à 1). ",
      "Secchi relatif (z_rel) : ratio profondeur de Secchi / profondeur effective maximale, sans unité. ",
      "G : degrés-jours cumulés (base 5 °C), saisis en valeur brute et divisés par 1000 dans la formule du rendement. ",
      "Intrants : superficie, prof. max, prof. moyenne, SDT, Secchi, degrés-jours (G) ; thermocline observée ou repli théorique (T° air)."
    )
    tt_valin  <- "Modèle empirique régional (Valin 1995, Saguenay–Lac-Saint-Jean). Indice morpho-édaphique (IME = SDT / prof. moyenne) puis part Doré (32 %). Intrants : SDT, profondeur moyenne ; repli à 0,60 kg/ha (lacs ≥ 20 ha) si la conductivité et la profondeur moyenne manquent toutes deux."
    tt_touladi_valin <- "Modèle empirique régional (Valin 1995, Saguenay–Lac-Saint-Jean) — mêmes coefficients IME réajustés que le Valin du Doré (0,66 / 0,466), mais part Touladi (25 %) au lieu de 32 %. Intrants : SDT, profondeur moyenne. Aucun repli documenté si donnée insuffisante — modèle alors indisponible."
    tt_vezina <- "Régression puissance-exponentielle du rendement optimum (récolte permissible déterminée à partir des statistiques de pêche, avec une règle de conservation) en fonction de la profondeur moyenne seule (83 lacs des parcs et réserves, Vézina 1978). Base de Valin 1995 et de Vaillancourt et Boivin 2000. Non valide sous 2 m ; échantillon de 1,8 à 17,4 m, extrapolation au-delà. Intrants : profondeur moyenne."
    tt_archambault <- paste0(
      "Houde 1982, adaptation Archambault 1988/2009. Table exacte (<40 ha) ou formule fermée (≥40 ha) selon la superficie et le groupe d'espèces présentes (allopatrie/cyprins/catostomes/perchaude). ",
      "Association doré ou brochet : valeur fixe 0,5 kg/ha/an. N'inclut pas achigan/barbotte (non couverts par la source). Intrants : superficie, espèces présentes."
    )
    tt_valin_omble <- paste0(
      "Valin 1995 (Saguenay–Lac-Saint-Jean). Cascade de réductions % successives sur la base Vézina : espèces présentes (grand brochet 100 %, ménés et/ou catostomes 50 %...), pH < 5, oxygène dissous (mètres sous 5 ppm, comptés par lecture), absence de tributaire/émissaire, camp/chalet. ",
      "Chaque réduction optionnelle (pH, O2, tributaire, chalets) n'est appliquée que si la donnée est disponible. ",
      "Domaine de validité : 2,0 à 25,9 m de profondeur moyenne (borne de Vaillancourt 1998). ",
      "Intrants : profondeur moyenne, espèces présentes."
    )
    tt_gelinas <- paste0(
      "Valin-Gélinas (méthode régionale non publiée). Même cascade que Valin 1995, sauf l'étape de l'oxygène : ",
      "la réduction porte sur l'épaisseur d'eau qui ne remplit pas les deux critères à la fois (T < 18 °C et O\u2082 \u2265 5 ppm), ",
      "dans les 10 premiers mètres ou de 0 à la prof. max, mètres comptés par lecture comme pour Valin. Méthode régionale : jamais référence d'office, mais le quota révisé peut s'en inspirer. ",
      "Sensible à la date du profil (critère de 18 °C). Intrants : profondeur moyenne, espèces présentes, profil de température et d'oxygène.")
    tt_boivin_omble <- paste0(
      "Vaillancourt et Boivin 2000 (pourvoiries du Saguenay–Lac-Saint-Jean). QUOTA DE DÉPART fixé par une table de codes, et non rendement maximal : le taux de 80 % ne s'applique pas. ",
      "Premier code applicable dans l'ordre du document : absence de tributaire (0), superficie < 2 ha (non considéré), 2 à 5 ha, > 5 ha sans profondeur moyenne, profondeur moyenne < 1,5 m, 1,5 à 2,5 m, puis 70 % de Vézina. Valeurs réduites si le meunier est présent (21 % de Vézina). ",
      "Deux situations d'espèces seulement (omble seul, ou avec meunier) ; toute autre espèce rend le modèle indisponible. ",
      "Intrants : superficie, espèces présentes, tributaire/émissaire, profondeur moyenne (facultative)."
    )

    # --- Notes compactes : param = valeur | param = valeur -------------------
    note_lester <- if (!is.null(r$lester) && !is.na(r$lester$rendement_ha))
      paste0("B_rms = ", fmt_nb(r$lester$B_rms), " kg/ha",
             " | M = ", fmt_nb(r$lester$M, 3),
             " | Linf (", r$linf_source, ") = ", fmt_int(r$linf_value), " mm LT (",
             fmt_int(r$linf_value_lf), " mm LF)",
             " | T° air = ", fmt_nb(r$T_air, 1), " °C")
    else ""

    note_shuter <- if (!is.null(r$shuter) && !is.na(r$shuter$rendement_ha)) {
      base <- paste0("Superficie = ", fmt_int(sup), " ha",
                     " | SDT = ", if (!is.na(r$tds)) paste0(fmt_nb(r$tds, 1), " mg/L") else "—")
      if (nchar(r$shuter$note) > 0) paste0(base, " | \u26a0 ", r$shuter$note) else base
    } else ""

    note_ime <- if (!is.null(r$ime) && !is.na(r$ime$rendement_ha)) {
      part_p   <- r$ime$partition
      part_txt <- if (!is.null(part_p) && !is.na(part_p))
        paste0(round(part_p * 100), " % ", esp_nom) else "rendement total communauté"
      base <- paste0("MEI = ", fmt_nb(r$ime$MEI, 3),
                     " | SDT = ", if (!is.na(r$tds)) paste0(fmt_nb(r$tds, 1), " mg/L") else "—",
                     " | prof. moy. = ", fmt_nb(r$prof_moy, 1), " m",
                     " | total communauté = ", fmt_nb(r$ime$MSY_total), " kg/ha → ", part_txt)
      if (nchar(r$ime$note) > 0) paste0(base, " | \u26a0 ", r$ime$note) else base
    } else ""

    note_lester_savi <- if (!is.null(r$lester_savi) && !is.na(r$lester_savi$rendement_ha)) {
      base <- paste0("TOHA = ", fmt_nb(r$lester_savi$P_TOHA, 4),
                     " | P_T = ", fmt_nb(r$lester_savi$P_T, 3),
                     " | Secchi relatif = ", fmt_nb(r$lester_savi$z_rel, 3),
                     " | thermocline (", r$lester_savi$Dth_source, ") = ",
                     fmt_nb(r$lester_savi$Dth, 1), " m",
                     " | SDT = ", if (!is.na(r$tds)) paste0(fmt_nb(r$tds, 1), " mg/L") else "—")
      if (nchar(r$lester_savi$note) > 0) paste0(base, " | \u26a0 ", r$lester_savi$note) else base
    } else ""

    note_valin <- if (!is.null(r$valin) && !is.na(r$valin$rendement_ha)) {
      base <- if (!is.na(r$valin$IME))
        paste0("IME = ", fmt_nb(r$valin$IME, 3),
               " | SDT = ", if (!is.na(r$tds)) paste0(fmt_nb(r$tds, 1), " mg/L") else "—",
               " | prof. moy. = ", fmt_nb(r$prof_moy, 1), " m")
      else paste0("Superficie = ", fmt_int(sup), " ha")
      if (nchar(r$valin$note) > 0) paste0(base, " | \u26a0 ", r$valin$note) else base
    } else ""

    note_touladi_valin <- if (!is.null(r$touladi_valin) && !is.na(r$touladi_valin$rendement_ha)) {
      base <- paste0("IME = ", fmt_nb(r$touladi_valin$IME, 3),
                     " | SDT = ", if (!is.na(r$tds)) paste0(fmt_nb(r$tds, 1), " mg/L") else "—",
                     " | prof. moy. = ", fmt_nb(r$prof_moy, 1), " m")
      if (nchar(r$touladi_valin$note) > 0) paste0(base, " | \u26a0 ", r$touladi_valin$note) else base
    } else ""

    # --- Omble de fontaine : Vézina / Archambault / Valin / Vaillancourt -----
    note_vezina <- if (!is.null(r$vezina) && !is.na(r$vezina$rendement_ha)) {
      paste0("Prof. moy. = ", fmt_nb(r$prof_moy, 1), " m (base Vézina 1978, sans ajustement espèces)")
    } else ""

    note_archambault <- if (!is.null(r$archambault) && !is.na(r$archambault$rendement_ha)) {
      cat_txt <- if (!is.null(r$archambault$categorie)) paste0(" | catégorie = ", r$archambault$categorie) else ""
      base <- paste0("Superficie = ", fmt_int(sup), " ha", cat_txt)
      if (nchar(r$archambault$note) > 0) paste0(base, " | ", r$archambault$note) else base
    } else if (!is.null(r$archambault)) paste0("\u26a0 ", r$archambault$note) else ""

    note_valin_omble <- if (!is.null(r$omble_valin) && !is.na(r$omble_valin$rendement_ha)) {
      base <- paste0("Base Vézina = ", fmt_nb(r$omble_valin$base_vezina), " kg/ha",
                     if (!is.null(r$omble_valin$pct_especes)) paste0(" | réduction espèces = ", r$omble_valin$pct_especes, " %") else "")
      if (nchar(r$omble_valin$note) > 0) paste0(base, " | ", r$omble_valin$note) else base
    } else if (!is.null(r$omble_valin)) paste0("\u26a0 ", r$omble_valin$note) else ""

    note_gelinas <- if (!is.null(r$omble_gelinas) && !is.na(r$omble_gelinas$rendement_ha)) {
      hb <- tryCatch(habitat_resolved(), error = function(e) NULL)
      base <- paste0("Base Vézina = ", fmt_nb(r$omble_gelinas$base_vezina), " kg/ha",
                     if (!is.null(hb) && !is.na(hb$value))
                       paste0(" | habitat T°/O\u2082 : ", hb$source) else "")
      if (nchar(r$omble_gelinas$note) > 0) paste0(base, " | ", r$omble_gelinas$note) else base
    } else if (!is.null(r$omble_gelinas)) paste0("\u26a0 ", r$omble_gelinas$note) else ""

    note_boivin_omble <- if (!is.null(r$omble_boivin) && !is.na(r$omble_boivin$rendement_ha)) {
      r$omble_boivin$note
    } else if (!is.null(r$omble_boivin)) paste0("\u26a0 ", r$omble_boivin$note) else ""

    # Modèles régionaux : les régions de l'espèce active s'affichent toujours
    # (valeur seul/mixte ou mono/multi selon les espèces présentes cochées).
    regs      <- regions_actives()
    reg_keys  <- vapply(regs, `[[`, character(1), "key")
    reg_noms  <- vapply(regs, `[[`, character(1), "nom")
    reg_vals  <- vapply(regs, `[[`, numeric(1),   "val")
    reg_notes <- vapply(regs, `[[`, character(1), "note")

    # Lignes modèles = uniquement les modèles déclarés par l'espèce active
    tip_lib  <- list(lester = tt_lester, shuter = tt_shuter, ime = tt_ime,
                     touladi_valin = tt_touladi_valin,
                     lester_savi = tt_lester_savi, valin = tt_valin,
                     vezina = tt_vezina, archambault = tt_archambault,
                     omble_valin = tt_valin_omble, omble_gelinas = tt_gelinas,
                     omble_boivin = tt_boivin_omble)
    note_lib <- list(lester = note_lester, shuter = note_shuter, ime = note_ime,
                     touladi_valin = note_touladi_valin,
                     lester_savi = note_lester_savi, valin = note_valin,
                     vezina = note_vezina, archambault = note_archambault,
                     omble_valin = note_valin_omble, omble_gelinas = note_gelinas,
                     omble_boivin = note_boivin_omble)
    val_mod  <- vapply(keys_mod, function(k) {
      res <- r[[k]]
      if (is.null(res) || is.na(res$rendement_ha)) NA_real_ else res$rendement_ha
    }, numeric(1))
    nom_mod   <- vapply(keys_mod, function(k)
      tip_mod(label_mod(k), tip_lib[[k]],
              gras = identical(k, ref_key) || identical(k, ref_utilise)), character(1))

    # Lien vers la référence (optionnel — LIEN_LESTER_SAVI à remplir en haut du fichier)
    if (nchar(LIEN_LESTER_SAVI) > 0 && "lester_savi" %in% keys_mod) {
      idx_ls <- which(keys_mod == "lester_savi")
      lien_html <- paste0(" <a href=\"", LIEN_LESTER_SAVI, "\" target=\"_blank\" rel=\"noopener\" ",
                          "style=\"font-size:11px;\">(référence)</a>")
      nom_mod[idx_ls] <- paste0(nom_mod[idx_ls], lien_html)
    }

    # Note COURTE affichée (repli utilisé, mise en garde du modèle) ; le détail
    # technique (TOHA, P_T, B_rms, M...) passe dans une infobulle ⓘ, pour
    # alléger la lecture courante sans perdre la traçabilité du calcul.
    note_modele <- function(k) {
      res <- r[[k]]
      if (is.null(res) || is.na(res$rendement_ha)) return("")
      # T1 (étape 3) : un modèle qui déclare « avertissement » sépare son
      # information (note, sans symbole) de sa mise en garde (symbole d'alerte).
      # Les autres renvoient seulement des mises en garde dans « note ».
      propre <- function(x) if (is.null(x) || length(x) != 1 || is.na(x)) "" else x
      if (!is.null(res$avertissement)) {
        info  <- propre(res$note)
        avert <- propre(res$avertissement)
      } else {
        info  <- ""
        avert <- propre(res$note)
      }
      # B13 : rendement de Lester hors de la plage des lacs du tableau 3
      if (identical(k, "lester") &&
          (res$rendement_ha < PLAGE_LESTER_2021[1] || res$rendement_ha > PLAGE_LESTER_2021[2]))
        avert <- paste(Filter(nzchar, c(avert, paste0(
          "rendement hors de la plage publiée (", fmt_nb(PLAGE_LESTER_2021[1]), " à ",
          fmt_nb(PLAGE_LESTER_2021[2]), " kg/ha) : vérifier Linf et T° de l'air"))),
          collapse = " ; ")
      court <- switch(k,
        lester      = paste0("Linf : ", linf_libelle()$txt,
                             " · thermocline ", res$Dth_source %||% "—"),
        lester_savi = paste0("Thermocline ", res$Dth_source %||% "—"),
        ime         = "Rendement communautaire partitionné — peu prédictif dans les lacs à accès contrôlé du Québec (Loranger 1986)",
        vezina      = "Profondeur moyenne seule, sans ajustement pour les espèces",
        # Notes de base (parts reprises des infobulles tt_touladi_valin / tt_valin)
        shuter        = "Régression superficie × SDT",
        touladi_valin = "Indice morpho-édaphique, part Touladi 25 %",
        valin         = "Indice morpho-édaphique, part Doré 32 %",
        # T3 : la catégorie et les réductions sont déjà dans la note du modèle
        archambault = "",
        omble_valin = "",
        omble_gelinas = {
          hb <- tryCatch(habitat_resolved(), error = function(e) NULL)
          paste0("Méthode régionale",
                 if (!is.null(hb) && !is.na(hb$value))
                   paste0(" · ", fmt_m(hb$value), " m inadéquats") else "")
        },
        omble_boivin = "Quota de départ",
        "")
      paste(Filter(nzchar, c(court, info, if (nzchar(avert)) paste0("\u26a0 ", avert))),
            collapse = " · ")
    }
    note_cellule <- function(court, detail) {
      ic <- if (nzchar(detail))
        paste0(" <span class='info-ic' title=\"", gsub('"', "&quot;", detail), "\">\u24d8</span>")
      else ""
      paste0(court, ic)
    }
    note_mod <- vapply(keys_mod, function(k) {
      info <- avail[[k]]
      if (!is.null(info) && !isTRUE(info$ok)) return(paste0("Indisponible — ", info$note))
      # Modèle calculé mais sans valeur (combinaison d'espèces non couverte,
      # hors domaine, repli non applicable...) : afficher son motif en clair
      # plutôt qu'une note vide (2026-09-29)
      res_k <- r[[k]]
      if (!is.null(res_k) && is.na(res_k$rendement_ha) && nzchar(res_k$note %||% ""))
        return(paste0("Indisponible — ", res_k$note))
      note_cellule(note_modele(k), note_lib[[k]])
    }, character(1))

    all_vals <- c(val_mod, reg_vals)

    fmt_v  <- function(v) fmt_nb(v)
    # Quota recommandé de chaque ligne : taux recommandé du modèle (taux_reco(),
    # règle du 2026-12-14) × rendement de base × superficie, indépendamment du
    # taux révisé. Un facteur par ligne, dans l'ordre de all_vals (modèles puis
    # grilles régionales, valeurs tabulées : PCT_RENDEMENT).
    fact_reco <- c(vapply(keys_mod, function(k) taux_reco(config()$modeles[[k]]) / 100,
                          numeric(1)),
                   rep(PCT_RENDEMENT / 100, length(reg_vals)))
    fmt_qn_reco <- function(v) fmt_int(v * fact_reco * sup)


    reg_noms_tip <- if (length(reg_noms) > 0)
      vapply(reg_noms, function(nm) tip_mod(nm, tt_reg), character(1)) else character(0)

    df <- data.frame(
      "Comparer"                  = c(vapply(keys_mod, function(k)
                                        case_cmp(paste0("mod:", k)), character(1)),
                                      vapply(reg_keys, function(k) case_cmp(paste0("reg:", k)),
                                             character(1))),
      "Modèle"                    = c(nom_mod, reg_noms_tip),
      "Rendement de base (kg/ha)" = fmt_v(all_vals),
      "Quota recommandé (kg/an)" = fmt_qn_reco(all_vals),
      "Note"                      = c(note_mod,
                                      if (length(reg_noms) > 0) reg_notes else character(0)),
      # R3 (étape 3) : colonnes cachées — groupe de la ligne, ligne de référence
      # Point 3 (2026-12-15) : un seul groupe, sans séparer les méthodes
      # régionales et les quotas de départ (la colonne Note les nomme). L'ordre
      # des lignes ne change pas : cascade, puis hors cascade, puis grilles.
      "Groupe" = rep("Modèles et grilles disponibles", length(keys_mod) + length(reg_vals)),
      ".ref"   = c(as.integer(keys_mod %in% ref_utilise), rep(0L, length(reg_vals))),
      check.names     = FALSE,
      stringsAsFactors = FALSE
    )

    sketch_groupes <- htmltools::withTags(table(class = "display",
      thead(tr(ths_base, th("Groupe"), th("ref")))))

    dt_out <- DT::datatable(df,
      escape     = FALSE,
      container  = sketch_groupes,
      selection  = "none",   # voir état vide ci-dessus
      # Lignes d'en-tête de groupe insérées au dessin (sans l'extension
      # RowGroup, absente de certaines installations de DT)
      options    = c(opts_base, list(
        ordering = FALSE,
        drawCallback = DT::JS(
          "function(settings) {",
          "  var api = this.api(), rows = api.rows({page: 'current'}).nodes(), last = null;",
          "  $(rows).parent().find('tr.groupe-ligne').remove();",
          "  api.column(5, {page: 'current'}).data().each(function(groupe, i) {",
          "    if (last !== groupe) {",
          "      $(rows).eq(i).before('<tr class=\"groupe-ligne\"><td colspan=\"5\">' + groupe + '</td></tr>');",
          "      last = groupe;",
          "    }",
          "  });",
          "}"),
        columnDefs = list(
          # Q3 (2026-12-15) : en-têtes alignés sur leurs valeurs ; nombres à
          # droite, pour comparer les ordres de grandeur d'un coup d'œil
          list(className = "dt-center", targets = 0, width = "60px"),
          list(className = "dt-left",   targets = 1),
          list(className = "dt-right",  targets = list(2, 3)),
          list(className = "dt-left",   targets = 4),
          list(visible = FALSE, targets = list(5, 6))
        )
      )),
      rownames = FALSE,
      class    = "table table-sm table-striped"
    )
    # Ligne du modèle de référence mise en évidence (R3)
    dt_out <- DT::formatStyle(dt_out, columns = c("Comparer", "Modèle", "Rendement de base (kg/ha)",
                                                   "Quota recommandé (kg/an)", "Note"),
                              valueColumns = ".ref",
                              backgroundColor = DT::styleEqual(1, "#E3EEF9"))
    dt_out
  })

  # C2 (étape 3) : fourchette des quotas recommandés de toutes les lignes
  # disponibles (modèles et grilles), chacune à son taux recommandé. Affichée
  # toujours, sans seuil d'alerte : aucune source ne fixe un écart acceptable.
  fourchette_quotas <- reactive({
    qb <- quota_base()
    if (!qb$calc_fait || is.na(qb$sup) || qb$sup <= 0) return(NULL)
    r  <- results()
    q_mod <- vapply(names(config()$modeles), function(k) {
      v <- r[[k]]$rendement_ha
      if (is.null(v) || is.na(v)) NA_real_ else v * taux_reco(config()$modeles[[k]]) / 100 * qb$sup
    }, numeric(1))
    q_reg <- vapply(regions_actives(), function(g)
      as.numeric(g$val) * PCT_RENDEMENT / 100 * qb$sup, numeric(1))
    q <- c(q_mod, q_reg)
    q <- q[!is.na(q)]
    if (length(q) == 0) return(NULL)
    list(min = min(q), max = max(q), n = length(q))
  })

  output$table_note <- renderUI({
    if (!isTRUE(calc_valide_rv())) return(NULL)
    f <- tryCatch(fourchette_quotas(), error = function(e) NULL)
    tagList(
      if (!is.null(f) && f$n > 1)
        div(class = "fourchette-modeles",
            paste0("Les ", f$n, " modèles et grilles disponibles donnent de ", fmt_int(f$min),
                   " à ", fmt_int(f$max), " kg/an (quota recommandé). Quand le lac a des ",
                   "statistiques de récolte fiables sur plusieurs années, elles priment sur le ",
                   "calcul théorique.")),
      tags$small(class = "text-muted fst-italic", "Cocher un modèle pour l'ajouter à la figure."))
  })

  output$export_hint_ui <- renderUI({
    calc_fait <- isTRUE(calc_valide_rv()) &&
                 !is.null(tryCatch(results(), error = function(e) NULL))
    # Après calcul : aucune mention. L'ancienne ligne annonçait
    # « Touladi — Lester 2021 » quelle que soit l'espèce active (retirée 2026-09).
    n     <- nrow(quotas_enregistres_rv())
    n_non <- length(cles_non_exportees_rv())
    div(
      span(class = "export-compte", n),
      span(class = "export-texte",
           if (n == 0) "Aucun quota enregistré — « Enregistrer ce quota » dans la carte Quota révisé"
           else if (n_non > 0)
             paste0("quota", if (n > 1) "s", " enregistré", if (n > 1) "s", " dans la session")
           else paste0("quota", if (n > 1) "s", " enregistré", if (n > 1) "s",
                       " dans la session · aucun changement depuis le dernier export")),
      # Point 7 : rappel visible des quotas non exportés
      if (n_non > 0)
        span(class = "export-attente", role = "status",
             title = "La session ne garde rien après la fermeture : exporter avant de quitter.",
             paste0(n_non, " quota", if (n_non > 1) "s", " non exporté", if (n_non > 1) "s",
                    " · perdu", if (n_non > 1) "s", " à la fermeture")))
  })

  # Reprise des quotas d'une session précédente (étape 4, Q2). Le fichier est un
  # export AquaQuota : ses quotas rejoignent la liste de la session. Un quota
  # déjà présent pour le même lac et la même espèce garde la version de la
  # session (plus récente). Les champs du panneau ne sont pas remplis : les
  # intrants viennent d'IFA ; en rechoisissant le lac, le quota révisé et la
  # justification reprennent les valeurs importées.
  cles_import <- function(df) {
    noms_esp <- vapply(REGISTRE_ESPECES, `[[`, character(1), "nom")
    cle_esp  <- names(noms_esp)[match(as.character(df[["Espèce"]]), noms_esp)]
    no       <- as.character(df[["No lac"]])
    no_norm  <- ifelse(is.na(no) | !nzchar(trimws(no)), NA_character_, normaliser_nolac(no))
    ident    <- ifelse(is.na(no_norm), as.character(df[["Nom du lac"]]), no_norm)
    list(cle = ifelse(is.na(cle_esp), NA_character_, paste0(cle_esp, "|", ident)), no = no_norm)
  }

  observeEvent(input$import_quotas, {
    f <- input$import_quotas
    res <- tryCatch({
      onglets <- readxl::excel_sheets(f$datapath)
      # Point 8 (2026-12-15) : l'onglet « Détails » contient toutes les
      # colonnes ; les exports antérieurs ont un onglet « Quotas » équivalent.
      onglet_q <- intersect(c("Détails", "Quotas"), onglets)[1]
      if (is.na(onglet_q))
        stop(paste0("onglet « Détails » absent : ce fichier n'est pas un export ", NOM_APP, "."))
      q <- as.data.frame(readxl::read_excel(f$datapath, sheet = onglet_q),
                         check.names = FALSE, stringsAsFactors = FALSE)
      requises <- c("Espèce", "No lac", "Nom du lac", "Quota recommandé (kg/an)",
                    "Quota révisé (kg/an)")
      manq <- setdiff(requises, names(q))
      if (length(manq) > 0) stop(paste0("colonnes absentes : ", paste(manq, collapse = ", "), "."))
      k <- cles_import(q)
      q$cle <- k$cle; q[["No lac"]] <- k$no
      n_ignores <- sum(is.na(q$cle))
      q <- q[!is.na(q$cle), , drop = FALSE]
      for (col in intersect(c("Quota recommandé (kg/an)", "Quota révisé (kg/an)", "Taux révisé (%)",
                              "Superficie (ha)", "Rendement de base (kg/ha)"), names(q)))
        q[[col]] <- suppressWarnings(as.numeric(q[[col]]))
      # Quota saisi : seulement s'il diffère du quota recommandé
      q$.q_saisi <- ifelse(!is.na(q[["Quota révisé (kg/an)"]]) &
                           !is.na(q[["Quota recommandé (kg/an)"]]) &
                           q[["Quota révisé (kg/an)"]] != q[["Quota recommandé (kg/an)"]],
                           q[["Quota révisé (kg/an)"]], NA_real_)
      if (!("Justification" %in% names(q))) q$Justification <- ""
      q$Justification[is.na(q$Justification)] <- ""
      # L'onglet « Modèles » des anciens exports n'est plus lu (point 8)
      list(q = q, n_ignores = n_ignores)
    }, error = function(e) {
      showNotification(paste("Reprise impossible :", conditionMessage(e)), type = "error",
                       duration = 8)
      NULL
    })
    session$sendCustomMessage("reinit_fichier", "import_quotas")
    if (is.null(res)) return()
    tab  <- quotas_enregistres_rv()
    deja <- if (nrow(tab) > 0) res$q$cle %in% tab$cle else rep(FALSE, nrow(res$q))
    nouv <- res$q[!deja, , drop = FALSE]
    quotas_enregistres_rv(empiler(tab, nouv))
    showNotification(paste0(nrow(nouv), " quota", if (nrow(nouv) > 1) "s", " repris",
                            if (any(deja)) paste0(" ; ", sum(deja), " déjà dans la session (version de la session conservée)") else "",
                            if (res$n_ignores > 0) paste0(" ; ", res$n_ignores, " ligne(s) d'espèce inconnue ignorée(s)") else "",
                            "."), type = "message", duration = 6)
  })

  # Classeurs modèles (C1, étape 3) — deux liens chacun (panneau, page Information)
  modele_pothal_handler <- function() downloadHandler(
    filename = function() "Modele_RShiny_Potentiel_halieutique.xlsx",
    content  = function(file)
      writexl::write_xlsx(c(onglets_vides(MODELE_POTHAL), list(`Lisez-moi` = LISEZ_MOI_POTHAL)),
                          path = file))
  modele_exploit_handler <- function() downloadHandler(
    filename = function() "Modele_PS_QuotaShiny.xlsx",
    content  = function(file)
      writexl::write_xlsx(c(onglets_vides(MODELE_EXPLOIT), list(`Lisez-moi` = LISEZ_MOI_EXPLOIT)),
                          path = file))
  output$dl_modele_pothal       <- modele_pothal_handler()
  output$dl_modele_pothal_info  <- modele_pothal_handler()
  output$dl_modele_exploit      <- modele_exploit_handler()
  output$dl_modele_exploit_info <- modele_exploit_handler()

  # Export Excel des quotas enregistrés dans la session (2026-09).
  # Dépendance : paquet writexl (léger, sans Java).
  # Point 8 (2026-12-15), trois onglets :
  #   - Résumé  : une ligne par quota, colonnes utiles aux partenaires. Le
  #               quota révisé s'y appelle « Quota proposé » et le quota actuel
  #               « Quota en vigueur » (Q9), pour éviter de les confondre ;
  #   - Détails : toutes les colonnes (modèle de référence, taux, intrants et
  #               sources, quotas des autres modèles), pour refaire le calcul.
  #               C'est l'onglet que lit la reprise de session ;
  #   - Notes   : définition des colonnes.
  # L'onglet « Modèles » est retiré (Q10) : la colonne « Quotas des modèles
  # (kg/an) » de l'onglet Détails le remplace.
  COLONNES_RESUME <- c("Région" = "Région", "Territoire" = "Territoire", "Espèce" = "Espèce",
                       "No lac" = "No lac", "Nom du lac" = "Nom du lac",
                       "Superficie (ha)" = "Superficie (ha)",
                       "Quota proposé (kg/an)" = "Quota révisé (kg/an)",
                       "Quota en vigueur (kg/an)" = "Quota actuel (kg/an)",
                       "Justification" = "Justification")
  output$dl_excel <- downloadHandler(
    filename = function() paste0("quotas_enregistres_", Sys.Date(), ".xlsx"),
    content = function(file) {
      tab <- quotas_enregistres_rv()
      if (nrow(tab) == 0) {
        vide   <- data.frame(Message = "Aucun quota enregistré dans cette session.")
        resume <- vide; details <- vide
      } else {
        details <- tab[order(tab[["Espèce"]], tab[["No lac"]]),
                       setdiff(names(tab), c("cle", ".q_saisi")), drop = FALSE]
        # Quotas repris d'un ancien export : colonnes absentes complétées par NA
        for (col in setdiff(unname(COLONNES_RESUME), names(details))) details[[col]] <- NA
        resume <- details[, unname(COLONNES_RESUME), drop = FALSE]
        names(resume) <- names(COLONNES_RESUME)
      }
      notes <- data.frame(
        Colonne = c("Onglet Résumé", "Quota proposé (kg/an)", "Quota en vigueur (kg/an)",
                    "Région", "Territoire",
                    "Onglet Détails", "Modèle de référence", "Rendement de base (kg/ha)",
                    "Taux recommandé (%)", "Quota recommandé (kg/an)", "Quotas des modèles (kg/an)",
                    "Quota révisé (kg/an)", "Taux révisé (%)", "Justification",
                    "Quota actuel (kg/an)", "Masse moyenne prélevée (kg/an)", "Succès moy. (n/j-p)",
                    "Période exploitation", "Intrants (Prof. max à Camps/chalets)",
                    "O2 : m sous 5 ppm ; T°/O2 : m inadéquats",
                    "Date du profil", "Fenêtre climatique (ans)",
                    "Données utilisées (modèle de référence)", "Version AquaQuota"),
        Définition = c(
          "Une ligne par lac et par espèce, à partager avec les partenaires. Le détail du calcul est dans l'onglet Détails.",
          "Nouveau quota proposé par le biologiste (quota révisé dans l'application).",
          "Quota en vigueur au moment de l'enregistrement (quota actuel saisi dans l'application). Vide s'il n'a pas été saisi.",
          "Région administrative du lac (onglet Lacs du classeur IFA).",
          "Territoire du fichier d'exploitation (PS), quand ce fichier est chargé pour le même lac.",
          "Toutes les colonnes de l'enregistrement, pour refaire le calcul. C'est l'onglet que lit « Reprendre des quotas exportés ».",
          "Modèle dont le rendement a servi au quota (le modèle recommandé, ou le suivant de la cascade s'il était indisponible).",
          "Valeur du modèle de référence : rendement maximal soutenu théorique (Lester, Shuter) ou rendement de pêche empirique (autres modèles).",
          paste0(PCT_RECOMMANDE, " % pour un RMS théorique (« pretty good yield », Hilborn 2010) ; ",
                 PCT_RENDEMENT, " % pour un rendement empirique ou un quota de départ."),
          "Taux recommandé × rendement de base × superficie.",
          "Quota recommandé de chaque modèle et de chaque grille régionale disponibles, chacun à son taux recommandé. « (référence) » marque le modèle de référence.",
          "Quota choisi par le biologiste (kg/an). Égal au quota recommandé s'il n'a pas été modifié.",
          "Quota révisé exprimé en % du rendement de base du modèle de référence × superficie (calculé, sans plafond).",
          "Texte facultatif saisi sous le quota révisé.",
          "Quota en vigueur saisi dans l'application.",
          "Moyenne annuelle de la masse récoltée estimée, sur les 5 dernières années disponibles du lac.",
          "Moyenne des succès annuels (captures / effort) sur les mêmes années ; chaque année pèse autant.",
          "Années réellement couvertes : fenêtre de 5 ans se terminant à la dernière saison disponible ; les années sans donnée ne sont pas comblées.",
          "Valeurs utilisées au moment de l'enregistrement, avec leur source. Vide quand l'intrant ne sert pas à l'espèce.",
          "Omble : mètres comptés par lecture dans les 10 premiers mètres (ou jusqu'à la prof. max), la lecture de 0,5 m servant de surface. Voir la page Information.",
          "Date de l'inventaire (profil) retenu pour la thermocline, l'O2 et le critère T°/O2.",
          "Nombre d'années de la moyenne climatique, quand la T° de l'air vient d'Info-Climat.",
          "Intrants du modèle de référence tels qu'affichés sous le tableau, avec leur source.",
          "Version de l'application qui a produit la ligne."),
        check.names = FALSE, stringsAsFactors = FALSE)
      writexl::write_xlsx(list(`Résumé` = resume, `Détails` = details, Notes = notes), path = file)
      # Export fait : plus d'avertissement à la fermeture (jusqu'au prochain
      # enregistrement)
      cles_non_exportees_rv(character(0))
    }
  )

  # ---------------------------------------------------------------------------
  # OUTPUTS — Onglet 2 : Analyse temporelle
  # ---------------------------------------------------------------------------
  output$tab2_table_container <- renderUI({
    if (tab2_table_collapsed_rv()) return(NULL)
    tagList(
      tags$style(HTML("#graph_window{margin-bottom:0}")),
      div(class = "d-flex align-items-center gap-2 mb-2",
        tags$small(class = "text-muted fw-medium", "Affichage graphiques :"),
        radioButtons("graph_window", NULL,
                     choices  = c("Toutes les années" = "all",
                                  "10 dernières" = "10",
                                  "5 dernières"  = "5"),
                     selected = "all", inline = TRUE)
      ),
      DT::DTOutput("exploit_table"),
      tags$small(class = "text-muted fst-italic d-block mt-2",
                 "« Affichage graphiques » coche rapidement les années à tracer. ",
                 "Cocher / décocher une année trace ou retire ses points des graphiques. ",
                 paste0("Masse en orange italique : estimée à partir de moins de ",
                        SEUIL_N_PESES, " poissons pesés, à interpréter avec prudence."))
    )
  })

  output$tab2_kpi_strip <- renderUI({
    df <- tryCatch(exploit_data_kpi(), error = function(e) NULL)
    sel_fen <- fenetre_rv()
    selecteur <- div(class = "d-flex align-items-center gap-2",
      tags$small(class = "text-muted fw-medium", "Années compilées :"),
      selecteur_fenetre("tab2_fenetre",
                        choix    = c("5 dernières"  = "5",
                                     "10 dernières" = "10",
                                     "20 dernières" = "20"),
                        selected = if (!is.null(sel_fen)) sel_fen else "5")
    )
    if (is.null(df) || nrow(df) == 0) {
      return(tagList(
        tags$style(HTML("#tab2_fenetre{margin-bottom:0}")),
        div(class = "d-flex justify-content-end mb-2", selecteur)
      ))
    }
    df <- df[order(df$annee), ]
    n  <- nrow(df)

    # Tendance : pente de Sen + Mann-Kendall
    #   - Couleur, flèche orientée et % : seulement si significatif (p<0.05) ET ampleur ≥5%
    #   - Sinon : aucun symbole (point 10, 2026-12-15 ; la flèche grise « → »
    #     se lisait comme « stable » alors qu'elle voulait dire « aucune
    #     tendance détectable »)
    # Point 10 : la tendance se calcule TOUJOURS sur les 10 dernières années
    # (df_tend), peu importe la fenêtre des moyennes, avec au moins
    # N_MIN_TENDANCE années de données. Avec 4 années, le p-value de
    # Mann-Kendall ne descend jamais sous 0,089 ; avec 5, il faut une série
    # qui monte ou baisse chaque année (p minimal 0,028). Avec 6 années, le p
    # minimal est 0,0085. Constat sur R04 et R08 : une flèche pour 2 % des
    # séries sur 5 ans, contre 10 % sur 10 ans.
    N_MIN_TENDANCE <- 6L
    df_tend <- tryCatch(
      appliquer_fenetre(ajouter_indicateurs(exploit_edited_rv(), sup_exploit()), "10"),
      error = function(e) NULL)
    strip_trend <- function(annee, vals, inv = FALSE) {
      ok    <- !is.na(annee) & !is.na(vals)
      annee <- annee[ok]; vals <- vals[ok]
      neutre <- list(
        arrow  = NULL,
        border = "border-left:3px solid #DEE2E6;",
        montre = FALSE
      )
      if (length(vals) < N_MIN_TENDANCE) return(neutre)
      moy <- mean(vals)
      if (moy == 0) return(neutre)
      pente <- sens_slope(annee, vals)
      p_val <- mann_kendall_p(vals)
      if (is.na(pente) || is.na(p_val)) return(neutre)
      # Variation relative par année (pente de Sen / moyenne) — naturellement bornée
      d      <- pente / moy * 100   # %/an
      signif <- p_val < 0.05
      ample  <- abs(d) >= 5
      montre <- signif && ample
      if (!montre) return(neutre)   # non significatif (ou trop faible) → flèche grise neutre, sans %
      col_up <- if (inv) "#8B1A1A" else "#1A6B3C"
      col_dn <- if (inv) "#1A6B3C" else "#8B1A1A"
      col    <- if (d > 0) col_up else col_dn
      symb   <- if (d > 0) "↑"    else "↓"
      signe  <- if (d >= 0) "+" else ""
      list(
        arrow  = span(style = paste0("color:", col, "; font-weight:700; font-size:13px; margin-left:4px;"),
                      paste0(symb, " ", signe, round(d), "%/an")),
        border = paste0("border-left:3px solid ", col, ";"),
        montre = TRUE
      )
    }

    # fmt0 / fmt2 : aliases locaux vers les formateurs globaux (convention québécoise)
    fmt0 <- fmt_int
    fmt2 <- fmt_nb

    # Ordre de remplissage de la grille 3×2 → paires verticales :
    #   col 1 : Captures / Succès   col 2 : Effort / Pression   col 3 : Masse / Rendement
    indicateurs <- list(
      list(nom = "Nb captures",   vals = df$nb_captures,     val = mean(df$nb_captures,    na.rm=TRUE), fmt = fmt0, unit = "capt./an", inv = FALSE),
      list(nom = "Effort",        vals = df$effort_jp,       val = mean(df$effort_jp,      na.rm=TRUE), fmt = fmt0, unit = "j-p/an",  inv = TRUE),
      list(nom = "Masse totale",  vals = df$masse_totale_kg, val = mean(df$masse_totale_kg,na.rm=TRUE), fmt = fmt0, unit = "kg/an",   inv = FALSE),
      list(nom = "Succès",        vals = df$succes,          val = mean(df$succes,         na.rm=TRUE), fmt = fmt2, unit = "n/j-p",   inv = FALSE),
      list(nom = "Pression",      vals = df$pression,        val = mean(df$pression,       na.rm=TRUE), fmt = fmt2, unit = "j-p/ha",  inv = TRUE),
      list(nom = "Rendement",     vals = df$rendement_obs,   val = mean(df$rendement_obs,  na.rm=TRUE), fmt = fmt2, unit = "kg/ha",   inv = FALSE)
    )

    cols_ind <- c("Nb captures" = "nb_captures", "Effort" = "effort_jp",
                  "Masse totale" = "masse_totale_kg", "Succès" = "succes",
                  "Pression" = "pression", "Rendement" = "rendement_obs")
    cards <- lapply(indicateurs, function(ind) {
      vals_t <- if (!is.null(df_tend)) df_tend[[cols_ind[[ind$nom]]]] else NULL
      tr <- if (is.null(vals_t)) list(arrow = NULL, border = "border-left:3px solid #DEE2E6;")
            else strip_trend(df_tend$annee, vals_t, inv = if (!is.null(ind$inv)) ind$inv else FALSE)
      div(class = "kpi-strip-card",
          style = if (!is.null(tr)) tr$border else "border-left:3px solid #DEE2E6;",
        div(class = "kpi-eyebrow mb-1", ind$nom),
        div(
          span(class = "kpi-strip-val", ind$fmt(ind$val)),
          span(class = "kpi-unit", ind$unit),
          if (!is.null(tr)) tr$arrow else NULL
        )
      )
    })

    contexte_tip <- paste0(
      "Moyennes calculées sur ", n, " année", if (n > 1) "s" else "",
      " (", min(df$annee), "–", max(df$annee), "), selon la fenêtre choisie. ",
      "Tendance : toujours calculée sur les 10 dernières années, avec au moins ",
      N_MIN_TENDANCE, " années de données, quelle que soit la fenêtre des moyennes. Pente ",
      "de Sen, significativité par le test de Mann-Kendall (p < 0,05). Une flèche colorée ",
      "avec pourcentage apparaît seulement si la tendance est significative et d'au moins ",
      "5 %/an. Sans flèche : aucune tendance détectée, ce qui ne veut pas dire que ",
      "l'indicateur est stable."
    )

    tagList(
      tags$style(HTML("#tab2_fenetre{margin-bottom:0}")),
      div(class = "tab2-section-head",
        div(class = "tab2-section-title",
            info_tip("Indicateurs : moyennes et tendances", contexte_tip)),
        # Années réellement couvertes par la fenêtre, visibles sans survol
        div(class = "d-flex align-items-center gap-3",
          tags$small(class = "text-muted",
                     paste0(min(df$annee), "\u2013", max(df$annee), " (", n, " an",
                            if (n > 1) "s", " de données)")),
          selecteur)
      ),
      do.call(div, c(list(class = "kpi-strip-row"), cards))
    )
  })

  output$tab2_content <- renderUI({
    # Dépend uniquement de exploit_edited_rv() pour le verrou —
    # PAS de exploit_data() qui dépend de rows_selected → évite la boucle :
    #   tab2_content → exploit_data → rows_selected → DT re-init → tab2_content
    lac_ex <- !is.na(cle_lac_exploit())
    charge <- !is.null(exploit_edited_rv()) && lac_ex && !is.na(sup_exploit())

    if (!charge) {
      fichier_charge <- !is.null(tryCatch(exploit_raw(), error = function(e) NULL))
      titre <- if (!fichier_charge) "Importez les données d'exploitation"
               else if (!lac_ex)    "Choisissez un lac"
               else if (is.null(exploit_edited_rv())) "Aucune donnée de récolte pour ce lac"
               else "Superficie du lac inconnue"
      sous_titre <- if (!fichier_charge) "pour accéder à l'analyse temporelle."
               else if (!lac_ex) "dans le bloc « Données d'exploitation » du panneau de gauche."
               else if (is.null(exploit_edited_rv()))
                 "pour l'espèce active, dans ce fichier — analyse temporelle indisponible."
               else "rendement observé (kg/ha) non calculable — saisir la superficie."
      return(
        div(class = "text-center py-5 text-muted",
          tags$i(class = "fa fa-chart-line fa-2x mb-3 d-block"),
          tags$p(class = "fw-bold mb-1", titre),
          tags$p(class = "small", sous_titre)
        )
      )
    }
    tagList(
      # ── Bloc 1 : Indicateurs moyens (KPI) ──────────────────────────────────
      div(class = "tab2-kpi-block",
        uiOutput("tab2_kpi_strip")
      ),

      # ── Bloc 2 : Données et visualisations ─────────────────────────────────
      div(class = "tab2-section-divider",
          tags$span(class = "tab2-divider-label", "Données et visualisations")),

      # Graphique 1 : rendement observé vs Lester (Lester seul, pas de sélecteur)
      div(class = "graph-card",
        div(class = "d-flex justify-content-between align-items-center mb-2",
          tags$strong("Rendement observé vs rendement de base (modèle de référence)"),
          tags$button(
            class   = "btn btn-sm btn-link p-0 text-muted",
            style   = "text-decoration:none; font-size:12px;",
            onclick = "var el=document.getElementById('plot_rendement_panel'); var btn=this; el.style.display=el.style.display==='none'?'':'none'; btn.textContent=el.style.display===''?'\u25be Masquer':'\u25b8 Afficher';",
            "\u25be Masquer"
          )
        ),
        div(id = "plot_rendement_panel",
          plotly::plotlyOutput("plot_rendement", height = "300px"),
          uiOutput("note_plot_rendement")
        )
      ),
      # Graphique 2 : effort et succès
      div(class = "graph-card",
        div(class = "d-flex justify-content-between align-items-center mb-2",
          tags$strong("Effort de pêche et succès"),
          tags$button(
            class   = "btn btn-sm btn-link p-0 text-muted",
            style   = "text-decoration:none; font-size:12px;",
            onclick = "var el=document.getElementById('plot_pression_panel'); var btn=this; el.style.display=el.style.display==='none'?'':'none'; btn.textContent=el.style.display===''?'\u25be Masquer':'\u25b8 Afficher';",
            "\u25be Masquer"
          )
        ),
        div(id = "plot_pression_panel",
          plotly::plotlyOutput("plot_pression", height = "260px")
        )
      ),
      # Graphique 3 : masse moyenne
      div(class = "graph-card",
        div(class = "d-flex justify-content-between align-items-center mb-2",
          tags$strong("Masse moyenne des captures (g)"),
          tags$button(
            class   = "btn btn-sm btn-link p-0 text-muted",
            style   = "text-decoration:none; font-size:12px;",
            onclick = "var el=document.getElementById('plot_masse_panel'); var btn=this; el.style.display=el.style.display==='none'?'':'none'; btn.textContent=el.style.display===''?'\u25be Masquer':'\u25b8 Afficher';",
            "\u25be Masquer"
          )
        ),
        div(id = "plot_masse_panel",
          plotly::plotlyOutput("plot_masse", height = "260px")
        )
      ),

      # Tableau (collapsible) — déplacé en bas de l'onglet
      div(class = "graph-card",
        div(class = "d-flex justify-content-between align-items-center mb-2",
          tags$strong("Données annuelles d'exploitation"),
          actionButton("btn_toggle_tab2_table", "▾ Masquer",
                       class = "btn btn-sm btn-link p-0 text-muted lien-masquer",
                       style = "text-decoration:none; font-size:12px;")
        ),
        uiOutput("tab2_table_container")
      )
    )
  })

  # Helper : construit le df affiché dans le tableau (réutilisé par renderDT et proxy)
  build_exploit_df <- function(coches) {
    req(exploit_edited_rv())
    sup_val <- sup_exploit()
    if (is.null(coches)) coches <- exploit_edited_rv()$annee
    df <- exploit_edited_rv() %>%
      arrange(annee) %>%
      mutate(
        rendement_obs = if (!is.na(sup_val)) masse_totale_kg / sup_val else NA_real_,
        succes        = dplyr::if_else(is.na(effort_jp) | effort_jp == 0,
                                       NA_real_, round(nb_captures / effort_jp, 2))
      )
    df$Graph <- sprintf(
      '<input type="checkbox" %s class="row-check" data-annee="%s" style="cursor:pointer;width:15px;height:15px;">',
      ifelse(df$annee %in% coches, "checked", ""),
      df$annee
    )
    # Masse fragile (B11, 2026-09-29) : estimée à partir de moins de
    # SEUIL_N_PESES poissons pesés. Signalée seulement, jamais exclue.
    npm <- if ("nb_peses_masse" %in% names(df)) df$nb_peses_masse else df$nb_peses
    df$peu_peses <- as.integer(!is.na(df$masse_totale_kg) & !is.na(npm) & npm < SEUIL_N_PESES)
    df %>% select(Graph, annee, nb_captures, effort_jp,
                  masse_totale_kg, rendement_obs, succes, peu_peses)
  }

  # Table DT éditable — col 0 = case « tracer » HTML, cols 1-4 éditables,
  # cols 5-6 calculées/verrouillées. Proxy pour MAJ sans
  # reconstruire le tableau (préserve la position de défilement).
  output$exploit_table <- DT::renderDT({
    req(exploit_edited_rv())
    df <- build_exploit_df(isolate(graph_annees_rv()))

    DT::datatable(
      df,
      escape    = FALSE,
      filter    = "none",
      colnames  = c("Graph.", "Année", "Nb capturés", "Effort (j-p)",
                    "Masse totale (kg)", "Rendement (kg/ha)", "Succès (n/j-p)", "peu_peses"),
      rownames  = FALSE,
      editable  = list(target  = "cell",
                       disable = list(columns = c(0, 5, 6, 7))),
      options   = list(
        dom        = "t",
        scrollY    = "220px",
        scrollCollapse = TRUE,
        paging     = FALSE,
        columnDefs = list(
          list(className   = "dt-center", targets = "_all"),
          list(width       = "38px",      targets = 0),
          list(visible     = FALSE,       targets = 7)   # indicateur B11, masqué
        ),
        initComplete = DT::JS(
          "function(settings, json) {",
          "  $(document).off('change.exptable').on('change.exptable', '.row-check', function() {",
          "    Shiny.setInputValue('exploit_check_toggle',",
          "      {annee: String($(this).data('annee')), checked: $(this).prop('checked')},",
          "      {priority: 'event'});",
          "  });",
          "}"
        )
      ),
      selection = "none"
    ) %>%
      # Virgule décimale et espace pour les milliers (convention québécoise,
      # comme le reste de l'interface — révision 2026-09-29)
      DT::formatRound(columns = 5, digits = 2, mark = " ", dec.mark = ",") %>%
      DT::formatRound(columns = 6, digits = 3, mark = " ", dec.mark = ",") %>%
      DT::formatRound(columns = 7, digits = 2, mark = " ", dec.mark = ",") %>%
      DT::formatStyle(columns = 6, color = "#7F8C8D", fontStyle = "italic") %>%
      # Masse estimée sur moins de SEUIL_N_PESES poissons pesés : orange italique
      DT::formatStyle(columns = 5, valueColumns = 8,
                      color     = DT::styleEqual(1, "#8A5A00"),
                      fontStyle = DT::styleEqual(1, "italic"))
  })

  # Proxy : met à jour les cases à cocher sans reconstruire le tableau entier
  exploit_proxy <- DT::dataTableProxy("exploit_table")

  observeEvent(graph_annees_rv(), {
    req(exploit_edited_rv())
    df <- build_exploit_df(graph_annees_rv())
    DT::replaceData(exploit_proxy, df, resetPaging = FALSE, rownames = FALSE)
  }, ignoreInit = TRUE)

  # Case cochée/décochée → met à jour EN DIRECT les années tracées (graphiques)
  observeEvent(input$exploit_check_toggle, {
    info      <- input$exploit_check_toggle
    annee_val <- as.numeric(info$annee)
    coches    <- graph_annees_rv()
    if (is.null(coches)) coches <- numeric(0)
    graph_annees_rv(
      sort(if (isTRUE(info$checked)) union(coches, annee_val)
           else setdiff(coches, annee_val))
    )
  })

  # Raccourci « Affichage graphiques » → coche les N dernières années (cases)
  observeEvent(input$graph_window, {
    req(exploit_edited_rv())
    toutes    <- sort(unique(exploit_edited_rv()$annee))
    annee_max <- max(toutes)
    sel <- switch(input$graph_window,
      "10" = toutes[toutes >= annee_max - 9L],
      "5"  = toutes[toutes >= annee_max - 4L],
      toutes)                       # "all"
    graph_annees_rv(sel)
  }, ignoreInit = TRUE)

  # Fenêtre temporelle (partagée onglets 1 & 2) → pilote UNIQUEMENT les KPI.
  # Point 4 (2026-12-15) : un seul événement, émis par un clic dans l'un ou
  # l'autre sélecteur (selecteur_fenetre()). fenetre_rv() reste la seule
  # source de vérité ; les sélecteurs ne sont plus des inputs.
  observeEvent(input$fenetre_choisie, {
    v <- as.character(input$fenetre_choisie)
    if (v %in% c("5", "10", "20") && !identical(fenetre_rv(), v)) fenetre_rv(v)
  })

  # Coche la bonne valeur dans tous les sélecteurs affichés, y compris celui
  # d'un onglet caché (sortie suspendue, donc pas encore recréée). Le message
  # ne produit aucun événement : rien ne revient au serveur.
  observeEvent(fenetre_rv(), {
    session$sendCustomMessage("fenetre_sync", fenetre_rv())
  }, ignoreInit = TRUE)

  # ---------------------------------------------------------------------------
  # LAC DU POTENTIEL HALIEUTIQUE — liste déroulante
  #   Uniquement les lacs de l'onglet Lacs du fichier Potentiel halieutique
  #   (révision 2026-09) : un lac présent seulement dans le fichier
  #   d'exploitation n'a aucune donnée pour les modèles. Le lac d'exploitation
  #   se choisit séparément, dans le bloc « Données d'exploitation ».
  # ---------------------------------------------------------------------------
  lacs_disponibles <- reactive({
    pb <- tryCatch(pothal_brut(), error = function(e) NULL)
    if (is.null(pb) || is.null(pb$lacs) || !("nolac" %in% names(pb$lacs))) return(NULL)
    tmp <- pb$lacs[!is.na(pb$lacs$nolac), ]
    if (nrow(tmp) == 0) return(NULL)
    df <- data.frame(
      nolac  = normaliser_nolac(tmp$nolac),
      nomlac = if ("nomlac" %in% names(tmp)) as.character(tmp$nomlac) else NA_character_,
      stringsAsFactors = FALSE
    )
    df <- df[!duplicated(df$nolac), ]
    # Tri par numéro croissant ; identifiants alphanumériques en fin de liste
    df[order(suppressWarnings(as.numeric(df$nolac)), df$nolac), ]
  })

  output$lac_select_ui <- renderUI({
    lacs <- lacs_disponibles()
    req(!is.null(lacs), nrow(lacs) > 0)
    etiquettes <- ifelse(!is.na(lacs$nomlac) & nzchar(lacs$nomlac),
                         paste0(lacs$nolac, " \u2014 ", lacs$nomlac), lacs$nolac)
    div(class = "champ",
      selectizeInput("lac_select", "Lac (no \u2014 nom)",
                  choices  = c("— Choisir —" = "", setNames(lacs$nolac, etiquettes)),
                  selected = isolate(lac_courant_rv()),
                  width    = "100%",
                  # Point 5 (2026-12-15) : avec un lac déjà choisi, taper un
                  # numéro ne faisait rien (selectize bloque la saisie quand le
                  # choix unique est rempli). À l'ouverture de la liste, le
                  # choix est vidé sans prévenir Shiny ; si la liste se ferme
                  # sans nouveau choix, le lac précédent revient.
                  options  = list(
                    onDropdownOpen  = I("function() { this._lacAvant = this.getValue(); this.clear(true); }"),
                    onDropdownClose = I("function() { if (!this.getValue() && this._lacAvant) this.setValue(this._lacAvant, true); }"))))
  })

  # Réinitialisation complète des champs (changement de lac, effacement)
  reinitialiser_lac <- function() {
    lac_courant_rv("")
    updateTextInput(session, "no_lac",  value = "")
    updateTextInput(session, "nom_lac", value = "")
    for (id in c("sup", "prof_max", "prof_moy", "conductivite", "secchi",
                 "ph_eau", "nb_chalets_omble", "lat_manuelle", "lon_manuelle",
                 "quota_actuel_touladi", "quota_actuel_dore", "quota_actuel_omble"))
      updateNumericInput(session, id, value = NA)
    updateRadioButtons(session, "tributaire_emissaire_omble", selected = "inconnu")
    updateCheckboxGroupInput(session, "especes_presentes_touladi", selected = character(0))
    updateCheckboxGroupInput(session, "especes_presentes_dore",    selected = character(0))
    updateCheckboxGroupInput(session, "especes_presentes_omble",   selected = character(0))
    # Champs sourcés : retour aux sources automatiques (qui se vident d'elles-
    # mêmes faute de lac) — ne jamais écrire directement dans ces champs.
    reinitialiser_modes_src()
    nom_requis_rv(FALSE)
    calc_valide_rv(FALSE)
  }

  observeEvent(input$lac_select, {
    # Dé-sélection (« — Choisir — ») : vider les champs
    if (!isTruthy(input$lac_select)) {
      if (isTruthy(lac_courant_rv())) reinitialiser_lac()
      return()
    }
    # Re-rendu programmatique sur le même lac : ne pas recharger
    if (identical(input$lac_select, lac_courant_rv())) return()

    lacs <- lacs_disponibles()
    row  <- if (!is.null(lacs)) lacs[lacs$nolac == input$lac_select, ] else NULL
    if (is.null(row) || nrow(row) == 0) return()
    cle <- as.character(row$nolac[1])

    # Champs propres à l'utilisateur (non fournis par le fichier) : remis à
    # vide ; la morphométrie et les paramètres sont réécrits par
    # l'observateur de ifa_habitat_raw(), les champs sourcés suivent leur source.
    for (id in c("nb_chalets_omble", "quota_actuel_touladi", "quota_actuel_dore",
                 "quota_actuel_omble", "lat_manuelle", "lon_manuelle"))
      updateNumericInput(session, id, value = NA)
    updateRadioButtons(session, "tributaire_emissaire_omble", selected = "inconnu")
    updateCheckboxGroupInput(session, "especes_presentes_touladi", selected = character(0))
    updateCheckboxGroupInput(session, "especes_presentes_dore",    selected = character(0))
    updateCheckboxGroupInput(session, "especes_presentes_omble",   selected = character(0))
    reinitialiser_modes_src()

    lac_courant_rv(cle)
    updateTextInput(session, "no_lac", value = cle)
    # Nom obligatoire pour calculer : repli sur « Lac <no> » si l'onglet Lacs
    # n'a pas de nom (les champs Nom/No sont masqués quand un fichier est chargé)
    updateTextInput(session, "nom_lac",
                    value = if (!is.na(row$nomlac[1]) && nzchar(row$nomlac[1]))
                              as.character(row$nomlac[1]) else paste0("Lac ", cle))
    nom_requis_rv(FALSE)

    # Paramètres sauvegardés pour ce lac (session) : ils priment sur le fichier
    p <- params_sauvegardes_rv()[[cle]]
    if (!is.null(p)) appliquer_params_sauvegardes(p)
  }, ignoreInit = TRUE)

  # Clé du lac « potentiel halieutique » : lac de la liste si un fichier est
  # chargé, sinon le numéro saisi manuellement (NA s'il est vide).
  cle_lac_potentiel <- reactive({
    if (isTRUE(pothal_actif_rv()) && isTruthy(lac_courant_rv())) cle_lac(lac_courant_rv())
    else cle_lac(input$no_lac)
  })

  # ---------------------------------------------------------------------------
  # LAC D'EXPLOITATION — sélecteur propre au bloc « Données d'exploitation »
  #   Liste : lacs du fichier d'exploitation ayant des données pour l'espèce
  #   active. Présélection : le lac du potentiel halieutique s'il figure dans
  #   la liste (à l'import du fichier, au changement de lac ou d'espèce) ;
  #   sinon, aucun lac. L'utilisateur peut choisir un autre lac — un
  #   avertissement s'affiche alors au-dessus des résultats.
  # ---------------------------------------------------------------------------
  lac_exploit_rv <- reactiveVal("")

  lacs_exploit <- reactive({
    er <- tryCatch(exploit_raw(), error = function(e) NULL)
    if (is.null(er) || !all(c("nolac", "espece_code") %in% names(er))) return(NULL)
    tmp <- er[!is.na(er$nolac) & as.character(er$espece_code) == config()$code_ifa, ]
    df <- data.frame(
      nolac  = normaliser_nolac(tmp$nolac),
      nomlac = if ("nom_plan_eau" %in% names(tmp)) as.character(tmp$nom_plan_eau) else NA_character_,
      stringsAsFactors = FALSE
    )
    df <- df[!duplicated(df$nolac), ]
    df[order(suppressWarnings(as.numeric(df$nolac)), df$nolac), ]
  })

  # Règle de présélection, partagée par le rendu et les observateurs pour
  # rester déterministe quel que soit l'ordre d'exécution
  choisir_lac_exploit <- function(garder_courant) {
    lst <- lacs_exploit()
    if (is.null(lst) || nrow(lst) == 0) return("")
    cur <- isolate(lac_exploit_rv())
    pl  <- cle_lac_potentiel()
    if (garder_courant && isTruthy(cur) && cur %in% lst$nolac) return(cur)
    if (!is.na(pl) && pl %in% lst$nolac) return(pl)
    ""
  }

  output$lac_exploit_ui <- renderUI({
    lst <- lacs_exploit()
    if (is.null(lst) || nrow(lst) == 0) return(NULL)
    etiquettes <- ifelse(!is.na(lst$nomlac) & nzchar(lst$nomlac),
                         paste0(lst$nolac, " \u2014 ", lst$nomlac), lst$nolac)
    div(class = "champ mt-1",
      selectInput("lac_exploit_select", "Lac (données d'exploitation)",
                  choices  = c("— Choisir —" = "", setNames(lst$nolac, etiquettes)),
                  selected = isolate(choisir_lac_exploit(garder_courant = TRUE)),
                  width    = "100%"))
  })

  maj_lac_exploit <- function(cle) {
    lac_exploit_rv(cle)
    updateSelectInput(session, "lac_exploit_select", selected = cle)
  }
  # Nouveau fichier ou changement d'espèce : garder le lac s'il est toujours
  # dans la liste, sinon présélectionner le lac du potentiel halieutique
  observeEvent(lacs_exploit(), maj_lac_exploit(choisir_lac_exploit(TRUE)), ignoreNULL = FALSE)
  # Changement du lac du potentiel halieutique : le suivre si possible
  observeEvent(cle_lac_potentiel(), maj_lac_exploit(choisir_lac_exploit(FALSE)),
               ignoreNULL = FALSE, ignoreInit = TRUE)
  # Choix de l'utilisateur
  observeEvent(input$lac_exploit_select, {
    v <- input$lac_exploit_select
    lac_exploit_rv(if (isTruthy(v)) v else "")
  }, ignoreInit = TRUE)

  cle_lac_exploit <- reactive(cle_lac(lac_exploit_rv()))

  # Lacs différents entre les deux sélecteurs (ou non vérifiable)
  #   "identique" | "different" | "non_verifiable" | "aucun"
  correspondance_lacs <- reactive({
    ex <- cle_lac_exploit()
    if (is.na(ex)) return("aucun")
    pl <- cle_lac_potentiel()
    if (is.na(pl)) return("non_verifiable")
    if (identical(pl, ex)) "identique" else "different"
  })

  # Superficie utilisée pour le rendement observé (kg/ha) : celle du lac
  # D'EXPLOITATION. Si ce n'est pas le lac du potentiel halieutique, on la
  # cherche dans l'onglet Lacs ; introuvable -> NA (rendement non calculable,
  # plutôt qu'une division par la superficie d'un autre lac).
  sup_exploit <- reactive({
    corr <- correspondance_lacs()
    if (corr %in% c("identique", "non_verifiable"))
      return(if (isTruthy(input$sup) && input$sup > 0) input$sup else NA_real_)
    if (corr == "aucun") return(NA_real_)
    pb <- tryCatch(pothal_brut(), error = function(e) NULL)
    if (is.null(pb) || !all(c("nolac", "sup") %in% names(pb$lacs))) return(NA_real_)
    v <- pb$lacs$sup[!is.na(pb$lacs$nolac) & pb$lacs$nolac == cle_lac_exploit()]
    v <- suppressWarnings(as.numeric(v[1]))
    if (length(v) == 1 && !is.na(v) && v > 0) v else NA_real_
  })

  # Messages du bloc d'exploitation
  output$msg_exploit <- renderUI({
    er <- tryCatch(exploit_raw(), error = function(e) NULL)
    if (is.null(er)) return(NULL)
    lst <- lacs_exploit()
    if (is.null(lst) || nrow(lst) == 0)
      return(msg_ui("warning", paste0("Aucune donnée pour l'espèce ", config()$nom,
                                      " dans ce fichier.")))
    if (is.na(cle_lac_exploit())) {
      pl <- cle_lac_potentiel()
      return(msg_ui("info", if (!is.na(pl))
        paste0("Le lac ", pl, " n'a aucune donnée de récolte pour cette espèce — ",
               "choisir un lac au besoin.")
        else "Choisir un lac pour afficher les données d'exploitation."))
    }
    df <- exploit_edited_rv()
    # B13 : années où plus de poissons ont été pesés que capturés
    an_incoh <- if (!is.null(df) && nrow(df) > 0)
      df$annee[!is.na(df$nb_peses) & !is.na(df$nb_captures) & df$nb_peses > df$nb_captures]
      else numeric(0)
    tagList(
      if (!is.null(df) && nrow(df) > 0) {
        an <- range(df$annee, na.rm = TRUE)
        div(class = "src-ligne", paste0(nrow(df), " année", if (nrow(df) > 1) "s" else "",
                                        " (", an[1], "\u2013", an[2], ")"))
      },
      if (length(an_incoh) > 0)
        msg_ui("warning", paste0("Plus de poissons pesés que capturés en ",
                                 paste(sort(an_incoh), collapse = ", "), " — données à vérifier.")),
      if (identical(correspondance_lacs(), "different") && is.na(sup_exploit()))
        msg_ui("warning", paste0("Superficie du lac ", cle_lac_exploit(), " introuvable dans ",
                                 "l'onglet Lacs — rendement observé (kg/ha) non calculable."))
    )
  })

  # Paramètres sauvegardés par lac — session uniquement
  params_sauvegardes_rv <- reactiveVal(list())


  output$save_params_ui <- renderUI({
    req(isTruthy(input$no_lac))
    div(class = "mb-3",
      actionButton("btn_save_params",
                   label = "Garder les valeurs saisies pour ce lac",
                   class = "btn btn-sm btn-outline-secondary w-100",
                   title = paste0("Conserve les valeurs du panneau pour ce lac pendant la session : ",
                                  "elles reviennent si on rechoisit le lac. N'enregistre pas de ",
                                  "quota (voir « Enregistrer ce quota »)."))
    )
  })

  # Champs simples conservés par la sauvegarde (session seulement)
  CHAMPS_SAUVES_NUM <- c("sup", "prof_max", "prof_moy", "conductivite",
                         "secchi", "ph_eau", "nb_chalets_omble", "lat_manuelle", "lon_manuelle",
                         "quota_actuel_touladi", "quota_actuel_dore", "quota_actuel_omble")

  observeEvent(input$btn_save_params, {
    req(isTruthy(input$no_lac))
    cle <- cle_lac(input$no_lac)
    nouveaux <- c(
      setNames(lapply(CHAMPS_SAUVES_NUM, function(id) input[[id]]), CHAMPS_SAUVES_NUM),
      list(
        tributaire_emissaire_omble = input$tributaire_emissaire_omble,
        especes_presentes_touladi  = input$especes_presentes_touladi,
        especes_presentes_dore     = input$especes_presentes_dore,
        especes_presentes_omble    = input$especes_presentes_omble,
        # Champs sourcés : le mode, et la valeur seulement si saisie manuelle
        # (sinon la source automatique la recalcule à l'identique)
        modes_src   = lapply(mode_src, function(m) m()),
        valeurs_src = lapply(CHAMPS_SOURCES, function(ch) input[[ch$id]])
      )
    )
    params <- params_sauvegardes_rv()
    params[[cle]] <- nouveaux
    params_sauvegardes_rv(params)
    showNotification(
      paste0("Paramètres sauvegardés pour le lac ", cle, "."),
      type = "message", duration = 3
    )
  })

  appliquer_params_sauvegardes <- function(p) {
    for (id in CHAMPS_SAUVES_NUM) updateNumericInput(session, id, value = p[[id]] %||% NA)
    updateRadioButtons(session, "tributaire_emissaire_omble",
                       selected = p$tributaire_emissaire_omble %||% "inconnu")
    updateCheckboxGroupInput(session, "especes_presentes_touladi",
                             selected = p$especes_presentes_touladi %||% character(0))
    updateCheckboxGroupInput(session, "especes_presentes_dore",
                             selected = p$especes_presentes_dore %||% character(0))
    updateCheckboxGroupInput(session, "especes_presentes_omble",
                             selected = p$especes_presentes_omble %||% character(0))
    for (cle in names(CHAMPS_SOURCES)) {
      m <- p$modes_src[[cle]] %||% CHAMPS_SOURCES[[cle]]$defaut
      mode_src[[cle]](m)
      # Mode manuel : le mode est fixé AVANT d'écrire la valeur, pour que son
      # retour ne soit pas confondu avec un pré-remplissage
      if (identical(m, "manual"))
        updateNumericInput(session, CHAMPS_SOURCES[[cle]]$id,
                           value = p$valeurs_src[[cle]] %||% NA)
    }
  }

  # --- Graphique 1 : Rendement observé vs rendement théorique (interactif) ----
  # (Sélecteur de modèle retiré — le graphe rendement utilise Lester 2021 seul)

  output$plot_rendement <- plotly::renderPlotly({
    req(exploit_data())
    df <- exploit_data()
    # Couleurs de l'espèce active (2026-09-29) — avant : toujours le bleu Touladi
    pal <- config()$palette
    r  <- tryCatch(results(), error = function(e) NULL)

    # Référence = modèle de référence de l'espèce (cascade du registre),
    # masquée tant que le calcul affiché est périmé.
    # B7 (2026-09-29) : pas de ligne de référence si le lac d'exploitation
    # n'est pas celui du calcul — elle porterait sur un autre lac.
    ref_m_g <- if (isTRUE(calc_valide_rv()) &&
                   !identical(correspondance_lacs(), "different"))
                 modele_reference(r, config()$cascade_reference, config()$modeles) else NULL
    ref <- if (!is.null(ref_m_g))
             list(val = ref_m_g$val, nom = ref_m_g$nom)
           else NULL
    # Grilles régionales : non tracées sur ce graphique. L'ancien sélecteur
    # (input$overlay_models) n'existe plus — nettoyage 2026-09-29 ; les
    # variables restent vides pour ne pas toucher au reste du tracé.
    regs_p     <- list()
    reg_vals_p <- numeric(0)
    reg_noms_p <- character(0)
    pal_reg_p  <- character(0)

    vals_y  <- c(df$rendement_obs,
                 if (!is.null(ref)) ref$val else NULL,
                 reg_vals_p)
    y_nudge <- diff(range(vals_y, na.rm = TRUE)) * 0.07
    if (!is.finite(y_nudge) || y_nudge == 0) y_nudge <- 0.1

    p <- suppressWarnings(
      ggplot(df, aes(x = annee, y = rendement_obs)) +
      geom_line(color = pal$accent, linewidth = 0.9) +
      geom_point(aes(text = paste0("Année : ", annee, "<br>",
                                   "Rendement obs. : ", fmt_nb(rendement_obs, 2), " kg/ha")),
                 color = pal$primaire, size = 2.8) +
      # Titre de l'axe Y : annotation horizontale ajoutée après ggplotly (2026-12-16)
      labs(x = NULL, y = NULL) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      scale_y_continuous(labels = etiquettes_fr) +
      theme_minimal(base_size = 13) +
      theme(panel.grid.minor = element_blank(),
            panel.grid.major = element_line(colour = COULEUR_GRILLE, linewidth = 0.4),
            plot.margin = margin(6, 12, 4, 4))
    )

    # Construction des couches de référence (modèle calculé + régionaux)
    has_ref <- !is.null(ref)
    has_reg <- length(regs_p) > 0

    if (has_ref || has_reg) {
      x_min <- min(df$annee) - 0.3
      x_max <- max(df$annee) + 0.3

      color_vals <- setNames(character(0), character(0))

      if (has_ref) {
        val_ref    <- ref$val
        lbl_ref    <- paste0(ref$nom, " (", fmt_nb(val_ref, 1), " kg/ha)")
        df_ref_line <- data.frame(x = c(x_min, x_max), y = val_ref, serie = lbl_ref)
        color_vals[lbl_ref] <- pal$primaire
        p <- p +
          geom_line(data = df_ref_line,
                    aes(x = x, y = y, color = serie),
                    linetype = "dashed", linewidth = 0.7, inherit.aes = FALSE)
      }

      if (has_reg) {
        for (i in seq_along(regs_p)) {
          rv   <- reg_vals_p[i]
          nm   <- reg_noms_p[i]
          col  <- pal_reg_p[((i - 1L) %% length(pal_reg_p)) + 1L]
          lbl  <- paste0(nm, " (", fmt_nb(rv, 2), " kg/ha)")
          df_r <- data.frame(x = c(x_min, x_max), y = rv, serie = lbl)
          color_vals[lbl] <- col
          p <- p + geom_line(data = df_r,
                             aes(x = x, y = y, color = serie),
                             linetype = "dotted", linewidth = 0.8, inherit.aes = FALSE)
        }
      }

      p <- p +
        scale_color_manual(name = NULL, values = color_vals) +
        theme(legend.position  = "bottom",
              legend.text      = element_text(size = 9),
              legend.key.width = unit(1.2, "cm"))
    }

    # Plage Y : minimum fixé à 0, maximum ajusté aux valeurs (+ marge).
    # Appliqué via coord_cartesian sur le ggplot : ggplotly respecte cette
    # échelle, alors qu'un range passé à lay() est écrasé par la conversion.
    all_y <- c(df$rendement_obs,
               if (has_ref) ref$val else NULL,
               reg_vals_p)
    y_hi  <- max(all_y, na.rm = TRUE) * 1.25
    if (!is.finite(y_hi) || y_hi <= 0) y_hi <- 5
    p <- p + coord_cartesian(ylim = c(0, y_hi))

    gp <- plotly::ggplotly(p, tooltip = "text") %>%
      plotly::layout(
        yaxis     = list(range = c(0, y_hi), autorange = FALSE, gridcolor = COULEUR_GRILLE,
                         tickfont = list(size = TAILLE_AXES_GRAPHIQUES)),
        xaxis     = list(gridcolor = COULEUR_GRILLE,
                         tickfont = list(size = TAILLE_AXES_GRAPHIQUES)),
        legend    = list(orientation = "h", y = -0.22, x = 0.5, xanchor = "center"),
        hovermode = "x unified",
        font      = list(family = POLICE_GRAPHIQUES, size = 13),
        # Virgule décimale et espace des milliers (axes, infobulles plotly)
        separators  = ", ",
        annotations = list(titre_axe("Rendement (kg/ha)")),
        margin      = list(t = 30)
      )
    # ggplotly, avec un mapping color + fill simultané, nomme les traces
    # « (label,1) » : parenthèses d'enrobage + indice de groupe interne.
    # On retire l'indice « ,<chiffres> » puis les parenthèses parasites.
    nettoyer_nom <- function(nm) {
      if (is.null(nm)) return(nm)
      nm <- gsub(",\\s*\\d+\\s*(?=\\)|$)", "", nm, perl = TRUE)  # ,1 avant ) ou fin
      nm <- sub("^\\((.*)\\)$", "\\1", nm)                          # déparenthèse (..)
      trimws(nm)
    }
    for (i in seq_along(gp$x$data)) {
      gp$x$data[[i]]$name         <- nettoyer_nom(gp$x$data[[i]]$name)
      if (!is.null(gp$x$data[[i]]$legendgroup))
        gp$x$data[[i]]$legendgroup <- nettoyer_nom(gp$x$data[[i]]$legendgroup)
    }
    gp
  })

  # Mention sous le graphique 1 : pourquoi la ligne du maximum est absente (B7)
  output$note_plot_rendement <- renderUI({
    msg <- if (identical(correspondance_lacs(), "different"))
      "Rendement de base non affiché : le lac d'exploitation n'est pas celui du calcul."
    else if (!isTRUE(calc_valide_rv()))
      "Lancer le calcul (onglet Rendement et quota) pour afficher le rendement de base."
    if (!is.null(msg)) tags$small(class = "text-muted fst-italic d-block mt-1", msg)
  })

  # --- Graphique 2 : Pression (barres) + Succès (ligne) — plotly natif -------
  output$plot_pression <- plotly::renderPlotly({
    req(exploit_data())
    df <- exploit_data()
    # Couleurs de l'espèce active (2026-09-29) — avant : toujours le bleu Touladi
    pal <- config()$palette

    plotly::plot_ly(df, x = ~annee) %>%
      plotly::add_bars(
        y         = ~pression,
        name      = "Pression de pêche (j-p/ha)",
        marker    = list(color = pal$accent, opacity = 0.8),
        hovertemplate = "Année : %{x}<br>Pression : %{y:.2f} j-p/ha<extra></extra>"
      ) %>%
      plotly::add_trace(
        y         = ~succes,
        name      = "Succès (poissons/j-p)",
        yaxis     = "y2",
        type      = "scatter",
        mode      = "lines+markers",
        line      = list(color = pal$serie2, width = 2.5),
        marker    = list(color = pal$serie2, size = 8),
        hovertemplate = "Année : %{x}<br>Succès : %{y:.2f} poissons/j-p<extra></extra>"
      ) %>%
      plotly::layout(
        # Pas automatique (2026-09-29) : dtick = 1 étiquetait chaque année,
        # illisible au-delà d'une quinzaine d'années
        xaxis  = list(title = "", tickformat = "d", ticks = "outside", gridcolor = COULEUR_GRILLE,
                      tickfont = list(size = TAILLE_AXES_GRAPHIQUES)),
        # Titres des deux axes Y : annotations horizontales (2026-12-16)
        yaxis  = list(title     = "",
                      tickfont  = list(color = pal$accent, size = TAILLE_AXES_GRAPHIQUES),
                      tickcolor = pal$accent,
                      linecolor = pal$accent,
                      zeroline  = FALSE,
                      gridcolor = COULEUR_GRILLE,
                      range     = c(0, max(df$pression, na.rm = TRUE) * 1.30)),
        yaxis2 = list(title          = "",
                      overlaying     = "y", side = "right",
                      anchor         = "x",
                      color          = pal$serie2,
                      showgrid       = FALSE,
                      zeroline       = FALSE,
                      showline       = TRUE,
                      linecolor      = pal$serie2,
                      linewidth      = 2,
                      showticklabels = TRUE,
                      tickfont       = list(color = pal$serie2, size = TAILLE_AXES_GRAPHIQUES),
                      tickcolor      = pal$serie2,
                      tickmode       = "auto",
                      rangemode      = "tozero",
                      range          = c(0, max(df$succes, na.rm = TRUE) * 1.30)),
        legend        = list(orientation = "h", y = -0.32, x = 0.5, xanchor = "center",
                             yanchor = "top"),
        margin        = list(r = 65, b = 80, t = 30),
        hovermode     = "x unified",
        plot_bgcolor  = "white",
        paper_bgcolor = "white",
        font          = list(family = POLICE_GRAPHIQUES, size = 13),
        separators    = ", ",   # virgule décimale (axes et %{y:.2f} des infobulles)
        annotations   = list(titre_axe("Pression de pêche (j-p/ha)", "gauche", pal$accent),
                             titre_axe("Succès (poissons/j-p)", "droite", pal$serie2))
      )
  })

  # --- Graphique 3 : Masse moyenne + moyenne sur la fenêtre choisie ----------
  output$plot_masse <- plotly::renderPlotly({
    req(exploit_data())
    df <- exploit_data()
    # Couleurs de l'espèce active (2026-09-29) — avant : toujours le bleu Touladi
    pal <- config()$palette

    # Moyenne sur la fenêtre choisie (5, 10 ou 20 dernières années — B9,
    # 2026-09-29), même règle que les indicateurs : années >= dernière - n + 1.
    # Avant : 3 dernières années fixes, différentes des indicateurs affichés.
    # « Toutes » (fenêtre "all") : toutes les années du lac.
    tout_fen  <- identical(fenetre_rv(), "all")
    n_fen     <- suppressWarnings(as.integer(fenetre_rv()))
    if (!tout_fen && (is.na(n_fen) || n_fen <= 0)) n_fen <- 5L
    an_max    <- max(df$annee, na.rm = TRUE)
    dans_fen  <- !is.na(df$annee) & !is.na(df$masse_moy_g) &
                 (tout_fen | df$annee >= an_max - n_fen + 1L)
    moy_3ans  <- if (any(dans_fen)) mean(df$masse_moy_g[dans_fen]) else NA_real_
    an_fen    <- df$annee[dans_fen]
    txt_fen   <- if (tout_fen) "toutes les années" else paste0(n_fen, " dern. années")
    label_moy <- if (is.na(moy_3ans)) paste0("Aucune masse (", txt_fen, ")")
                 else paste0("Moy. ", txt_fen, " (", min(an_fen), "–", max(an_fen),
                             ") : ", fmt_int(moy_3ans), " g")

    y_nudge_m <- diff(range(df$masse_moy_g, na.rm = TRUE)) * 0.06
    if (!is.finite(y_nudge_m) || y_nudge_m == 0) y_nudge_m <- 5

    p <- suppressWarnings(
      ggplot(df, aes(x = annee, y = masse_moy_g)) +
      geom_line(color = pal$accent, linewidth = 0.9) +
      geom_point(aes(text = paste0("Année : ", annee, "<br>",
                                   "Masse moy. : ", fmt_int(masse_moy_g), " g")),
                 color = pal$primaire, size = 2.8) +
      scale_x_continuous(breaks = scales::pretty_breaks()) +
      scale_y_continuous(labels = etiquettes_fr) +
      # Titre de l'axe Y : annotation horizontale ajoutée après ggplotly (2026-12-16)
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 13) +
      theme(panel.grid.minor = element_blank(),
            panel.grid.major = element_line(colour = COULEUR_GRILLE, linewidth = 0.4),
            plot.margin      = margin(6, 12, 4, 4),
            legend.position  = "bottom",
            legend.text      = element_text(size = 9))
    )  # fin suppressWarnings

    # Ligne de la moyenne, seulement si la fenêtre contient au moins une masse
    if (!is.na(moy_3ans))
      p <- p +
        geom_line(data = data.frame(x     = c(min(df$annee) - 0.3, max(df$annee) + 0.3),
                                    y     = moy_3ans,
                                    serie = label_moy),
                  aes(x = x, y = y, color = serie),
                  linetype = "dashed", linewidth = 0.7, inherit.aes = FALSE) +
        scale_color_manual(name = NULL, values = setNames("#E67E22", label_moy))

    all_m <- c(df$masse_moy_g, moy_3ans)
    m_lo  <- min(all_m, na.rm = TRUE) * 0.80
    m_hi  <- max(all_m, na.rm = TRUE) * 1.25
    if (!is.finite(m_lo) || !is.finite(m_hi)) { m_lo <- 0; m_hi <- 1000 }

    plotly::ggplotly(p, tooltip = "text") %>%
      plotly::layout(
        yaxis     = list(range = c(m_lo, m_hi), gridcolor = COULEUR_GRILLE,
                         tickfont = list(size = TAILLE_AXES_GRAPHIQUES)),
        xaxis     = list(gridcolor = COULEUR_GRILLE,
                         tickfont = list(size = TAILLE_AXES_GRAPHIQUES)),
        legend    = list(orientation = "h", y = -0.18, x = 0.5, xanchor = "center"),
        hovermode = "x unified",
        font      = list(family = POLICE_GRAPHIQUES, size = 13),
        separators  = ", ",   # espace des milliers sur l'axe (« 1 600 »)
        annotations = list(titre_axe("Masse moy. (g)")),
        margin      = list(t = 30)
      )
  })
}


# =============================================================================
shinyApp(ui, server)
