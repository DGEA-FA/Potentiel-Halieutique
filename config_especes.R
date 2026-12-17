# =============================================================================
# config_especes.R
# Registre des espèces + helpers de thème et de barre d'espèces.
# À sourcer dans app.R APRÈS la définition de COULEURS et des fonctions
# de modèle (calc_lester_touladi, calc_shuter_1998, calc_ime_ryder,
# calc_valin_vaillancourt_omble, ...).
#
#   source("config_especes.R", encoding = "UTF-8")
#
# Révision 2026-09-29 : noms des modèles harmonisés avec ceux du tableau
# « Détail par modèle » (lib_mod dans app.R) — la carte du quota, la figure et
# la page Information affichaient « Lester 2021 », « Shuter 1998 » et
# « IME / Ryder » alors que le tableau affichait « Lester et coll. 2021 »,
# « Shuter et coll. 1998 » et « IME (Ryder 1965 + OMNR 1982) ». Aucun calcul
# modifié.
#
# Révision 2026-09-29 (b) : intrants rendus non bloquants là où la formule ne
# les exige pas — T° air du Doré requise seulement sans
# thermocline observée (T_air_repli, B2), repli Valin du Doré
# (TDS/Dmn/A/Dmax « _optionnel », B4), prof. moyenne sans prof. max pour
# Vézina et Valin-Vaillancourt (Dmn_seule, B8). Voir intrant_valide() dans app.R.
#
# Révision 2026-12-14 :
#   - Champ type_valeur (règle des taux, décision du 2026-12-14) : « rms »
#     pour les modèles qui estiment un rendement maximal soutenu théorique
#     (Lester 2021, Lester 2002, Shuter 1998), « rendement » pour les
#     rendements empiriques ou tabulés, « quota_depart » pour Vaillancourt et
#     Boivin 2000. Voir taux_reco() dans app.R.
#   - Modèles de Valin renommés « Valin 1995 » (touladi, doré, omble) : le
#     document source est daté du 19 octobre 1995. Vaillancourt (1998) n'y
#     apporte plus que la borne de 25,9 m (palier ménés/catostomes ramené à
#     50 %, décision du 2026-10-16).
#   - Justification du retrait de l'IME pour l'omble corrigée.
#
# Révision 2026-12-14 (b) : modèle Valin-Gélinas (omble), comparaison
#   seulement (indicateur comparaison_seulement : affiché, jamais référence).
#
# Révision 2026-12-15 (étape 3) : onglets d'espèces en boutons accessibles au
#   clavier (role="tab", aria-selected).
# =============================================================================


# =============================================================================
# REGISTRE DES ESPÈCES
#
# Une entrée par espèce. Tout ce qui varie d'une espèce à l'autre vit ici :
#   - code_ifa  : code espèce dans les exports IFA (filtre des données)
#   - palette   : couleurs (réutilise le registre COULEURS existant)
#   - modeles   : liste des modèles APPLICABLES — diffère selon l'espèce
#       * chaque modèle pointe vers sa fonction (fn) et déclare ses intrants
#       * partition : part de l'espèce dans le rendement IME total (OMNR 1982)
#       * type_valeur : nature de la valeur produite, qui fixe le taux du
#         quota recommandé (taux_reco() dans app.R) :
#           "rms"          -> rendement maximal soutenu théorique : 80 %
#                             (« pretty good yield », Hilborn 2010, défini
#                             par rapport au RMS)
#           "rendement"    -> rendement de pêche empirique ou tabulé (récolte
#                             observée ou recommandée, pas un RMS) : 100 %
#           "quota_depart" -> quota de départ fixé par la méthode : 100 %
#       * comparaison_seulement : TRUE pour un modèle affiché à titre de
#         comparaison, jamais retenu comme modèle de référence du quota
#   - cascade_reference : ordre de priorité pour le modèle de référence
#
# Ajouter une espèce = ajouter une entrée ici + activer son onglet.
# Aucune modification d'interface requise.
# =============================================================================
REGISTRE_ESPECES <- list(

  # ---------------------------------------------------------------------------
  # Touladi (Salvelinus namaycush) — complet : Lester + Shuter + IME + Valin
  # ---------------------------------------------------------------------------
  touladi = list(
    nom      = "Touladi",
    code_ifa = "SANA",
    palette  = COULEURS$touladi,
    modeles  = list(
      lester = list(
        nom      = "Lester et coll. 2021",
        fn       = calc_lester_touladi,
        intrants = c("A", "Dmax", "Dmn", "T_air", "Linf", "Dth_obs"),
        type_valeur = "rms"         # RMS = B_rms × M (Lester et coll. 2021)
      ),
      shuter = list(
        nom      = "Shuter et coll. 1998",
        fn       = calc_shuter_1998,
        intrants = c("A", "TDS"),
        type_valeur = "rms"         # RMS du modèle d'histoire de vie
      ),
      touladi_valin = list(
        nom      = "Valin 1995",
        fn       = calc_valin_touladi,
        intrants = c("TDS", "Dmn"),
        type_valeur = "rendement"   # IME × part OMNR : rendement de pêche
      ),
      ime = list(
        nom       = "IME (Ryder 1965 + OMNR 1982)",
        fn        = calc_ime_ryder,
        intrants  = c("TDS", "Dmn"),
        partition = 0.25,           # part Touladi — OMNR 1982 (~25 %)
        type_valeur = "rendement"   # régression sur des rendements observés
      )
    ),
    cascade_reference = c("lester", "shuter", "touladi_valin", "ime")
  ),

  # ---------------------------------------------------------------------------
  # Doré jaune (Sander vitreus) — complet : Lester (éq. 6/14) + Valin 1995 + IME
  #   Modèle recommandé : Lester et coll. 2002 (habitat thermo-optique, TOHA).
  #   Valin (Saguenay) et IME (Ryder + OMNR 1982, partition 32 %) suivent en
  #   cascade de référence si Lester est indisponible.
  #   Les grilles régionales (Laurentides, Mauricie, Nord-du-Québec) sont
  #   gérées séparément (MODELES_REGIONAUX / regions_actives() dans app.R) —
  #   ce ne sont pas des fonctions du bassin d'intrants, mais des tables.
  # ---------------------------------------------------------------------------
  dore = list(
    nom      = "Doré jaune",
    code_ifa = "SAVI",
    palette  = COULEURS$dore,
    modeles  = list(
      lester_savi = list(
        nom      = "Lester et coll. 2002",
        fn       = calc_lester_dore,
        intrants = c("A", "Dmax", "Dmn", "TDS", "G", "z_sec", "Dth_obs", "T_air_repli"),
        type_valeur = "rms"         # MSY, éq. 14 de Lester et coll. (2002)
      ),
      valin = list(
        nom      = "Valin 1995",
        fn       = calc_valin_dore,
        # Intrants facultatifs : le repli de 0,60 kg/ha doit rester possible
        intrants = c("TDS_optionnel", "Dmn_optionnel", "A_optionnel", "Dmax_optionnel"),
        type_valeur = "rendement"   # IME × part OMNR ; repli tabulé de 0,60 kg/ha
      ),
      ime = list(
        nom       = "IME (Ryder 1965 + OMNR 1982)",
        fn        = calc_ime_ryder,
        intrants  = c("TDS", "Dmn"),
        partition = 0.32,       # part Doré — OMNR 1982
        type_valeur = "rendement"
      )
    ),
    cascade_reference = c("lester_savi", "valin", "ime")
  ),

  # ---------------------------------------------------------------------------
  # Omble de fontaine (Salvelinus fontinalis) — 4 modèles.
  #   Modèle recommandé : Valin 1995 (Saguenay–Lac-Saint-Jean),
  #   suivi en cascade d'Archambault puis Vézina si indisponible.
  #   (Choix provisoire — rapport préliminaire toujours en attente,
  #   susceptible d'être révisé.)
  #   - omble_valin  : cascade de réductions % sur la base Vézina. Clé nommée
  #       "omble_valin" (et non "valin") pour éviter toute correspondance
  #       partielle avec la clé "valin" du Doré via l'opérateur $ (bug corrigé
  #       le 2026-07 : r$valin correspondait par préfixe à r$valin_omble et
  #       faisait planter le tableau détail par modèle).
  #   - archambault  : Houde 1982 / adaptation Archambault 1988-2009,
  #       table <40 ha + formule fermée >=40 ha, piloté par superficie + groupe
  #       d'espèces (voir especes_groupes_omble() dans app.R)
  #   - vezina       : base Vézina 1978, profondeur moyenne seule
  #   - omble_boivin : Vaillancourt et Boivin 2000, table de codes donnant un
  #       QUOTA DE DÉPART (et non un rendement maximal). quota_depart = TRUE :
  #       jamais modèle de référence, taux de 80 % non appliqué. Placé en fin
  #       de cascade pour l'affichage et la comparaison seulement.
  #   Valin et Vaillancourt fusionnés en une seule entrée (2026-09), puis
  #   renommés « Valin 1995 » (2026-12-14) : avec le palier ménés/catostomes à
  #   50 % (Valin strict) et le −25 % sans tributaire, il ne reste de la
  #   modification de Vaillancourt (1998) que la borne de 25,9 m. Voir
  #   calc_valin_vaillancourt_omble() dans app.R.
  #   Grilles régionales (Nord-du-Québec, Laurentides) gérées séparément —
  #   voir MODELES_REGIONAUX$omble / regions_actives() dans app.R.
  #   IME retiré (2026-07, justification corrigée 2026-12-14) : OMNR (1982,
  #   p. 1) propose bien une part de 25 % pour l'omble de fontaine en pêche
  #   sportive (« Brook trout (N/A, 25) »). L'IME est néanmoins écarté pour
  #   l'omble : Loranger et coll. (1986) concluent qu'il ne prédit pas le
  #   rendement de la pêche sportive dans les lacs à accès contrôlé du Québec,
  #   et les modèles québécois propres à l'omble (Vézina, Valin, Archambault)
  #   couvrent l'espèce.
  # ---------------------------------------------------------------------------
  omble = list(
    nom      = "Omble de fontaine",
    code_ifa = "SAFO",
    palette  = COULEURS$omble,
    modeles  = list(
      vezina = list(
        nom      = "Vézina 1978",
        fn       = calc_vezina_omble,
        intrants = c("Dmn_seule"),
        # Rendement optimum déterminé lac par lac à partir des statistiques de
        # pêche, avec une règle de conservation (Vézina 1978, section D)
        type_valeur = "rendement"
      ),
      archambault = list(
        nom      = "Archambault 1988/2009",
        fn       = calc_archambault_omble,
        intrants = c("A", "grp"),
        type_valeur = "rendement"   # table de gestion des pourvoiries
      ),
      omble_valin = list(
        nom      = "Valin 1995",
        fn       = calc_valin_vaillancourt_omble,
        intrants = c("Dmn_seule", "grp", "pH", "o2_pct_reduction",
                     "tributaire_absent", "nb_chalets", "A_optionnel"),
        type_valeur = "rendement"   # base Vézina, réduite selon le milieu
      ),
      # Valin-Gélinas (2026-12-14) : Valin 1995, mais la réduction de l'étape
      # oxygène porte sur l'épaisseur où T >= 18 °C ou O2 < 5 ppm (habitat
      # inadéquat). Profil T°/O2 obligatoire. Méthode régionale non publiée.
      omble_gelinas = list(
        nom      = "Valin-Gélinas",
        fn       = calc_valin_gelinas_omble,
        intrants = c("Dmn_seule", "grp", "pH", "habitat_pct_reduction",
                     "tributaire_absent", "nb_chalets", "A_optionnel"),
        type_valeur = "rendement",
        comparaison_seulement = TRUE
      ),
      omble_boivin = list(
        nom          = "Vaillancourt et Boivin 2000",
        fn           = calc_boivin_vaillancourt_omble,
        intrants     = c("A", "grp", "tributaire_absent",
                         "Dmn_optionnel", "Dmax_optionnel"),
        quota_depart = TRUE,
        type_valeur  = "quota_depart"
      )
    ),
    # Ordre d'affichage du tableau. omble_gelinas et omble_boivin y figurent
    # pour l'affichage seulement : modele_reference() les saute.
    cascade_reference = c("omble_valin", "omble_gelinas", "archambault", "vezina", "omble_boivin")
  )
)

# Ordre d'affichage des onglets dans la barre d'espèces
ESPECES_ORDRE <- c("touladi", "dore", "omble")


# =============================================================================
# THÈME — construit à partir d'une palette d'espèce
#   Reprend exactement le thème existant ; seule la couleur primaire change.
#   Utilisé à l'initialisation ET au changement d'espèce (setCurrentTheme).
# =============================================================================
make_theme <- function(palette) {
  bslib::bs_theme(
    bootswatch       = "flatly",
    primary          = palette$primaire,   # couleur espèce → boutons, onglets, focus
    "font-size-base" = "0.9rem",
    "border-radius"  = "5px",
    bg               = "#F0F3F6",
    fg               = "#2C3E50"
  )
}


# =============================================================================
# BARRE D'ESPÈCES — rendue selon l'espèce active (la classe « active » suit)
#   Chaque onglet émet input$espece_click au clic.
# =============================================================================
build_species_bar <- function(active, disponibles = names(REGISTRE_ESPECES)) {
  onglet <- function(cle) {
    sp     <- REGISTRE_ESPECES[[cle]]
    dispo  <- cle %in% disponibles
    classe <- paste0(
      "sp-tab",
      if (!dispo) " disabled" else "",
      if (identical(cle, active)) paste0(" active-", cle) else ""
    )
    # A1 (étape 3) : vrais boutons (Tab, Entrée, Espace) avec role="tab" ;
    # auparavant des div cliquables, inaccessibles au clavier.
    tags$button(
      type    = "button",
      class   = classe,
      role    = "tab",
      `aria-selected` = if (identical(cle, active)) "true" else "false",
      disabled = if (!dispo) NA else NULL,
      title   = if (!dispo) "Aucune donnée pour le lac sélectionné" else NULL,
      onclick = sprintf("Shiny.setInputValue('espece_click', '%s', {priority: 'event'})", cle),
      span(class = paste0("sp-dot dot-", cle), `aria-hidden` = "true"),
      sp$nom
    )
  }
  div(class = "species-bar", role = "tablist", `aria-label` = "Espèce",
      lapply(ESPECES_ORDRE, onglet)
  )
}
