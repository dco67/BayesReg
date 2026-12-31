# BayesReg — Régression linéaire simple : approche bayésienne et moindres carrés
# Version du 5 novembre 2026.
#  - Modèle : a priori de Cauchy (Zellner–Siow) sur la pente standardisée, comme JASP et BayesFactor ;
#    facteur de Bayes exact et lois a posteriori exactes (mélanges sur g, sans tirage aléatoire).
#  - Données : scénarios, résumés, échantillon simulé avec graine ou fichier CSV ; exclusion d'une observation.
#  - Analyse : Résultats, Facteur de Bayes, Prédiction, Comparaison aux MCO, Calcul ; Diagnostics.
#  - Simulations : études répétées, planification de l'effectif, suivi au fil des participants et règle d'arrêt.
#  - Compte rendu généré, activités avec corrigés calculés, liens vers le manuel, téléchargement PNG des graphiques.
source("global.R", encoding = "UTF-8")

COUL <- list(post = "#125c88", prior = "#8a8f98", zone = "#9ad3d3", seuil = "#b85b27", ic = "#087e83", point = "#125c88",
  pred = "#a45f00", mco = "#5b6670")
theme_set(theme_minimal(base_size = 14) + theme(panel.grid.minor = element_blank(), legend.position = "bottom"))

etape <- function(...) tags$div(class = "equation-calcul", ...)
graphe_ui <- function(id, hauteur) tagList(plotOutput(id, height = hauteur),
  div(class = "telecharger", downloadLink(paste0(id, "_png"), "⬇ Télécharger (PNG)")))
egal <- function(x) { v <- pct(x); if (grepl("^[<>]", v)) paste0(" ", v) else paste0(" = ", v) }
MANUEL <- "https://dcstats.org/BayesReg/"
manuel <- function(page, ancre = NULL, texte = "Dans le manuel")
  p(class = "note lien-manuel", tags$a(paste0("📖 ", texte), href = paste0(MANUEL, page, if (!is.null(ancre)) paste0("#", ancre)),
    target = "_blank", rel = "noopener noreferrer"))
corrige_ui <- function(id) tags$details(class = "equation-calcul", tags$summary("Dévoiler le corrigé"), uiOutput(id))

ui <- fluidPage(
  withMathJax(),
  tags$head(tags$style(HTML("
    .equation-calcul { padding: .65em 1em; margin: .6em 0; background: #edf6f6; border-left: 3px solid #087e83; overflow-x: auto; }
    .bilan td:first-child { width: 58%; }
    details > summary { cursor: pointer; font-weight: 600; }
    .note { color: #4b5a66; font-size: .92em; }
    .alerte { color: #8a3b12; font-weight: 600; }
    .telecharger { text-align: right; font-size: .85em; margin: -.2em 0 .6em; }
    .telecharger a { color: #6b7a86; text-decoration: none; } .telecharger a:hover { text-decoration: underline; }
    .lien-manuel { margin: .3em 0 .8em; } .lien-manuel a { text-decoration: none; } .lien-manuel a:hover { text-decoration: underline; }
    .activite { border: 1px solid #d5e3e6; border-radius: 6px; padding: .4em 1em .8em; margin-bottom: 1.2em; }
    .bayes-layout > .row { display: grid; grid-template-columns: minmax(0, 1fr); align-items: start; }
    .bayes-layout > .row::before, .bayes-layout > .row::after { display: none; }
    .bayes-layout > .row > .col-sm-3, .bayes-layout > .row > .col-sm-9 { float: none; width: auto; min-width: 0; }
    @media (min-width: 640px) {
      .bayes-layout > .row { grid-template-columns: minmax(280px, 25%) minmax(0, 1fr); }
      .bayes-layout > .row > .col-sm-3 .row { display: flex; margin-left: -5px; margin-right: -5px; }
      .bayes-layout > .row > .col-sm-3 .row > .col-sm-4 { width: 33.333333%; min-width: 0; padding-left: 5px; padding-right: 5px; }
      .bayes-layout > .row > .col-sm-3 .row input { padding-left: 6px; padding-right: 6px; }
    }
  "))),
  tags$script(HTML("function virgules() { $('.js-range-slider').each(function() { var s = $(this).data('ionRangeSlider');
      if (s && $(this).parent().find('.irs').text().indexOf('.') >= 0) s.update({prettify: function(n) { return String(n).replace('.', ','); }}); }); }
    $(document).on('shiny:idle', function() { setTimeout(virgules, 50); });
    new MutationObserver(function() { $('.progress-bar').each(function() { var t = $(this).text();
      if (t === 'Upload complete') $(this).text('Fichier chargé'); else if (/^Uploading/.test(t)) $(this).text('Chargement…'); }); })
      .observe(document.documentElement, {childList: true, subtree: true, characterData: true});")),
  titlePanel("BayesReg · Régression linéaire simple"),
  div(class = "bayes-layout", sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput("scenario_charge"),
      h4("Données"),
      radioButtons("source", NULL, c("Scénario" = "scenario", "Résumés" = "resumes", "Simuler un échantillon" = "simuler", "Charger un fichier" = "fichier")),
      conditionalPanel("input.source == 'scenario'", p(class = "note", "Choisissez et chargez un scénario dans l’onglet Introduction.")),
      conditionalPanel("input.source == 'resumes'",
        fluidRow(column(4, numericInput("n", "n", 30, min = 3, max = 5000)), column(4, numericInput("mx", "Moyenne x", 8)), column(4, numericInput("sx", "É.-type x", 3, min = 0))),
        fluidRow(column(4, numericInput("r_obs", "r(x, y)", 0.38, min = -0.999, max = 0.999, step = 0.01)), column(4, numericInput("my", "Moyenne y", 70)), column(4, numericInput("sy", "É.-type y", 10.5, min = 0))),
        p(class = "note", "Sans les observations, les diagnostics et la droite tracée sur un nuage ne sont pas disponibles.")),
      conditionalPanel("input.source == 'simuler'",
        p(class = "note", "y = α + β x + erreur normale d’écart-type σ ; x tiré d’une loi normale. L’échantillon change avec la graine."),
        fluidRow(column(4, numericInput("sim_n", "n", 30, min = 3, max = 2000)), column(4, numericInput("sim_alpha", "α", 60)), column(4, numericInput("sim_beta", "β", 1.2))),
        fluidRow(column(4, numericInput("sim_sigma", "σ", 10, min = 0.1)), column(4, numericInput("sim_mx", "Moyenne x", 8)), column(4, numericInput("sim_sx", "É.-type x", 3, min = 0.1))),
        numericInput("sim_graine", "Graine", 2026, min = 1, step = 1),
        downloadButton("export_simulation", "Télécharger le CSV")),
      conditionalPanel("input.source == 'fichier'",
        fileInput("fichier_xy", "Fichier CSV", accept = c(".csv", ".tsv", ".txt", "text/csv"), buttonLabel = "Parcourir…", placeholder = "Aucun fichier sélectionné"),
        p(class = "note", "Une ligne par observation ; la première ligne contient les noms des colonnes. Décimales : point, ou virgule avec un séparateur point-virgule ou tabulation."),
        selectInput("separateur_csv", "Séparateur", c("Automatique" = "auto", "Virgule (,)" = ",", "Point-virgule (;)" = ";", "Tabulation" = "\t")),
        uiOutput("colonnes_fichier"), uiOutput("lecture_fichier")),
      uiOutput("exclusion_ui"),
      h4("A priori sous H₁"),
      selectInput("r_choix", "Échelle de l’a priori sur la pente standardisée", c(ECHELLES_R, "Personnalisée" = 0)),
      conditionalPanel("input.r_choix == '0'", numericInput("r_perso", "Échelle r", 0.25, min = 0.05, max = 2, step = 0.05)),
      manuel("02-modele.html", "sec-choisir-r", "Comment choisir r ?"),
      h4("Question pratique"),
      numericInput("seuil", "Pente utile (points de y par unité de x ; limite de la ROPE)", 1, min = 0, step = 0.1),
      sliderInput("niveau", "Niveau des intervalles (%)", 50, 99, 95),
      sliderInput("p_h1", "Probabilité a priori de H₁", 0.05, 0.95, 0.5, 0.05)),
    mainPanel(width = 9, tabsetPanel(id = "onglet",
      tabPanel("Introduction", value = "introduction",
        h3("Une variable en prédit-elle une autre ?"),
        p("Une équipe pédagogique se demande si le temps d’étude prédit le score à l’examen. Les scénarios suivants sont fictifs."),
        p("Trois questions guident l’analyse : dans quel sens va la pente et quelle est sa taille plausible ? Dépasse-t-elle une pente jugée utile en pratique ? Les données soutiennent-elles davantage l’absence de lien (H₀ : β = 0) ou une pente non nulle (H₁) ?"),
        fluidRow(
          column(5, radioButtons("scenario", "Choisissez une situation",
            choices = setNames(names(scenarios), vapply(scenarios, function(cas) cas$titre, character(1))), width = "100%")),
          column(7, uiOutput("scenario_description"))),
        actionButton("charger_scenario", "Charger le scénario et voir les résultats", class = "btn-primary"),
        tags$hr(),
        manuel("index.html", NULL, "Le manuel BayesReg : parcours complet, ateliers et exercices"),
        manuel("00-pourquoi.html", NULL, "Pourquoi une régression bayésienne ?")),
      tabPanel("Données", value = "donnees",
        h3("Ce que l’on a observé"),
        tableOutput("tab_donnees"),
        graphe_ui("nuage", "360px"),
        uiOutput("lecture_donnees"),
        manuel("03-donnees.html", "sec-mco", "La droite des moindres carrés")),
      tabPanel("Analyse", value = "analyse",
        tabsetPanel(id = "sous_analyse",
          tabPanel("Résultats", value = "resultats",
            h3("Que disent les données sur la pente ?"),
            div(class = "bilan", tableOutput("bilan")),
            uiOutput("lecture"),
            manuel("04-pente.html", "sec-posterior-pente", "Lire la distribution a posteriori de la pente"),
            radioButtons("zone_pente", "Quelle probabilité visualiser ?", c("Pente utile" = "gain", "Région d’équivalence (ROPE)" = "rope"), inline = TRUE),
            graphe_ui("pente", "320px"),
            manuel("04-pente.html", "sec-rope", "Pente utile et région d’équivalence (ROPE)"),
            h4("Pente standardisée et part de variance expliquée"), uiOutput("effet"),
            manuel("04-pente.html", "sec-r2", "Pente standardisée et R²"),
            h4("Probabilités des modèles"), uiOutput("modeles"),
            manuel("05-facteur-bayes.html", "sec-deux-modeles", "Deux modèles, deux prédictions")),
          tabPanel("Facteur de Bayes", value = "bf",
            h3("BF₁₀ : un rapport de deux hauteurs"),
            p("Sous H₁, l’a priori de la pente standardisée θ = β sₓ/σ est une loi de Cauchy centrée sur 0, d’échelle r. Les données transforment cet a priori en a posteriori. Le rapport de Savage–Dickey compare les deux densités en θ = 0 : si les données rendent θ = 0 plus plausible qu’avant, la hauteur augmente et BF₁₀ < 1."),
            graphe_ui("savage", "330px"),
            uiOutput("lecture_savage"),
            manuel("05-facteur-bayes.html", "sec-savage-dickey", "Savage–Dickey pas à pas"),
            manuel("05-facteur-bayes.html", "sec-bf-oriente", "Le facteur orienté BF₊₀"),
            h4("Une échelle verbale, avec prudence"),
            tableOutput("echelle_verbale"),
            p(class = "note", "Ces étiquettes (Jeffreys, adaptées par Lee et Wagenmakers, 2013) aident à communiquer ; elles ne remplacent pas la valeur elle-même."),
            manuel("05-facteur-bayes.html", "sec-echelle-verbale", "Une échelle verbale, avec prudence"),
            h4("Robustesse : BF₁₀ selon l’échelle r"),
            graphe_ui("robustesse", "300px"),
            uiOutput("lecture_robustesse"),
            manuel("09-sensibilite.html", "sec-robustesse", "La courbe de robustesse")),
          tabPanel("Prédiction", value = "prediction",
            h3("Prédire un score"),
            p("La bande foncée contient la droite moyenne avec la probabilité choisie ; la bande claire contient le score d’un nouvel étudiant. La seconde est toujours plus large : elle ajoute la variabilité individuelle σ à l’incertitude sur la droite."),
            numericInput("x0", "Valeur de x pour la prédiction", 12, step = 0.5),
            graphe_ui("prediction", "360px"),
            tableOutput("tab_prediction"),
            uiOutput("lecture_prediction"),
            manuel("06-prediction.html", "sec-prediction", "Prédire : moyenne et nouvel individu")),
          tabPanel("Comparaison aux MCO", value = "mco",
            h3("Deux analyses des mêmes données"),
            uiOutput("mco_lecture"),
            div(class = "table-responsive", tableOutput("comparaison")),
            p("La valeur p est la probabilité, si la pente réelle était nulle et le modèle exact, d’obtenir une statistique t au moins aussi éloignée de zéro que celle observée. Elle ne donne pas la probabilité que la pente soit nulle."),
            p("L’intervalle de confiance décrit une procédure qui, répétée, couvre la vraie pente avec la fréquence indiquée. L’intervalle crédible contient la proportion indiquée de la distribution a posteriori de la pente sous H₁."),
            manuel("08-mco.html", "sec-deux-analyses", "Une étude, deux analyses")),
          tabPanel("Calcul", value = "calcul",
            h3("Des données aux résultats"),
            p("Les valeurs ci-dessous suivent les réglages de la colonne de gauche."),
            uiOutput("calcul"),
            manuel("annexe.html", NULL, "Annexe : formules et calculs dans R")))),
      tabPanel("Diagnostics", value = "diagnostics",
        h3("Le modèle convient-il ? Un point pèse-t-il trop ?"),
        uiOutput("diag_dispo"),
        fluidRow(column(6, graphe_ui("residus", "300px")), column(6, graphe_ui("influence", "300px"))),
        tableOutput("tab_influence"),
        uiOutput("lecture_diag"),
        manuel("07-diagnostics.html", "sec-influence", "Points influents et exclusion")),
      tabPanel("Simulations", value = "simulations",
        p(class = "note", style = "margin-top: .8em;", "Les simulations portent sur des études imaginaires tirées de populations que vous fixez ici ; elles ne dépendent pas des données chargées. Elles utilisent l’échelle r de la colonne de gauche."),
        tabsetPanel(id = "sous_sim",
          tabPanel("Répéter l’étude", value = "repeter",
            h3("Que donnent p et BF₁₀ sur des études répétées ?"),
            p("On simule de nombreuses études identiques, puis on analyse chacune par les moindres carrés et par le facteur de Bayes."),
            fluidRow(
              column(2, numericInput("rep_beta", "Pente réelle β", 0, step = 0.1)), column(2, numericInput("rep_sigma", "σ", 10, min = 0.1)),
              column(2, numericInput("rep_sx", "É.-type de x", 3, min = 0.1)), column(2, numericInput("rep_n", "n", 30, min = 5, max = 1000)),
              column(2, selectInput("rep_nb", "Études", c(200, 500, 1000), selected = 500)), column(2, numericInput("rep_graine", "Graine", 2026, min = 1))),
            actionButton("rep_lancer", "Simuler", class = "btn-primary"),
            fluidRow(column(6, graphe_ui("rep_p", "280px")), column(6, graphe_ui("rep_bf", "280px"))),
            tableOutput("rep_table"), uiOutput("rep_lecture"),
            manuel("08-mco.html", "sec-repeter", "Répéter l’étude")),
          tabPanel("Planifier l’effectif", value = "planifier",
            h3("Combien de participants faut-il ?"),
            p("Avant l’étude, on fixe un critère : BF₁₀ > k pour soutenir une pente, BF₁₀ < 1/k pour soutenir son absence. Pour chaque effectif, on simule des études sous la pente prévue et sous une pente nulle, et l’on compte celles qui atteignent le critère. C’est l’équivalent bayésien d’une analyse de puissance."),
            fluidRow(
              column(2, numericInput("pl_beta", "Pente prévue β", 1.5, step = 0.1)), column(2, numericInput("pl_sigma", "σ", 10, min = 0.1)),
              column(2, numericInput("pl_sx", "É.-type de x", 3, min = 0.1)), column(2, selectInput("pl_k", "Critère k", c("3" = 3, "6" = 6, "10" = 10), selected = 6)),
              column(2, numericInput("pl_nmax", "n maximal", 200, min = 20, max = 600)), column(2, numericInput("pl_graine", "Graine", 2026, min = 1))),
            fluidRow(column(3, selectInput("pl_nb", "Études par effectif", c(200, 500, 1000), selected = 500)),
              column(5, sliderInput("pl_cible", "Proportion visée", 0.5, 0.95, 0.8, 0.05)),
              column(4, br(), actionButton("pl_lancer", "Simuler", class = "btn-primary"))),
            graphe_ui("pl_graph", "340px"), uiOutput("pl_lecture"), tableOutput("pl_table"),
            manuel("08-mco.html", "sec-planifier", "Planifier l’effectif")),
          tabPanel("Au fil des participants", value = "suivre",
            h3("Suivre une étude participant par participant"),
            p("Une seule étude simulée reçoit un participant de plus à chaque étape. On recalcule p et BF₁₀ après chaque ajout."),
            fluidRow(
              column(3, numericInput("seq_beta", "Pente réelle β", 0, step = 0.1)), column(3, numericInput("seq_sigma", "σ", 10, min = 0.1)),
              column(2, numericInput("seq_sx", "É.-type de x", 3, min = 0.1)), column(2, numericInput("seq_nmax", "n maximal", 200, min = 20, max = 500)),
              column(2, numericInput("seq_graine", "Graine", 2026, min = 1))),
            fluidRow(column(6, graphe_ui("seq_bf", "300px")), column(6, graphe_ui("seq_p", "300px"))),
            uiOutput("seq_lecture"),
            h3("Plusieurs études avec une règle d’arrêt"),
            p("On répète l’étude suivie de nombreuses fois. Chaque étude commence avec n minimal et regarde les données tous les « pas » participants, jusqu’au n maximal. Deux règles d’arrêt sont comparées sur les mêmes données : s’arrêter dès que p < 0,05, ou dès que BF₁₀ > k ou BF₁₀ < 1/k. Pente réelle, σ, écart-type de x et n maximal : ceux de l’étude suivie ci-dessus."),
            fluidRow(
              column(2, selectInput("sq_nb", "Études", c(200, 500, 1000), selected = 500)), column(2, numericInput("sq_nmin", "n minimal", 10, min = 5, max = 100)),
              column(2, numericInput("sq_pas", "Pas", 5, min = 1, max = 50)), column(2, selectInput("sq_k", "Critère k", c("3" = 3, "6" = 6, "10" = 10), selected = 6)),
              column(2, numericInput("sq_graine", "Graine", 2026, min = 1)), column(2, br(), actionButton("sq_lancer", "Simuler", class = "btn-primary"))),
            fluidRow(column(6, tableOutput("sq_table")), column(6, graphe_ui("sq_graph", "300px"))),
            uiOutput("sq_lecture"),
            manuel("08-mco.html", "sec-arret-optionnel", "Regarder les données trop souvent"),
            manuel("08-mco.html", "sec-regle-arret", "Une règle d’arrêt pour le facteur de Bayes")))),
      tabPanel("Compte rendu", value = "compte_rendu",
        h3("Un compte rendu à partir des résultats"),
        p("Le paragraphe suit les réglages en cours. C’est un point de départ : ajoutez le contexte (plan d’étude, population), et justifiez l’échelle r et la pente utile, qui doivent avoir été fixées avant de voir les données."),
        checkboxGroupInput("cr_options", "Inclure", inline = TRUE,
          c("Probabilités des modèles" = "modeles", "R² a posteriori" = "r2", "Robustesse selon r" = "robustesse",
            "Hypothèse orientée (BF₊₀)" = "oriente", "Moindres carrés" = "mco"), selected = c("r2", "robustesse", "mco")),
        div(id = "cr_texte", class = "equation-calcul", uiOutput("compte_rendu")),
        tags$button(id = "cr_copier", class = "btn btn-default", type = "button", "Copier le paragraphe",
          onclick = "var e = document.getElementById('cr_texte'); var b = this;
            var fin = function() { b.textContent = 'Copié'; setTimeout(function() { b.textContent = 'Copier le paragraphe'; }, 1500); };
            if (window.ClipboardItem && navigator.clipboard && navigator.clipboard.write) {
              navigator.clipboard.write([new ClipboardItem({'text/html': new Blob([e.innerHTML], {type: 'text/html'}),
                'text/plain': new Blob([e.innerText], {type: 'text/plain'})})]).then(fin);
            } else if (navigator.clipboard) { navigator.clipboard.writeText(e.innerText).then(fin); }"),
        p(class = "note", "Avant de l’utiliser : vérifiez les noms des variables, que la pente utile a bien été fixée d’avance, et ajoutez la référence : Rouder, J. N. et Morey, R. D. (2012). Default Bayes factors for model selection in regression. Multivariate Behavioral Research, 47(6), 877–903."),
        manuel("10-compte-rendu.html", NULL, "Rédiger un compte rendu")),
      tabPanel("À vous de conclure", value = "activites",
        h3("Prédire, vérifier, conclure"),
        p("Chaque bouton charge les réglages de l’activité. Prédisez avant de charger, puis comparez avec les résultats et dévoilez le corrigé."),
        uiOutput("activites"),
        manuel("10-compte-rendu.html", NULL, "Rédiger un compte rendu"),
        manuel("11-exercices.html", NULL, "Exercices de synthèse"))
    ))
  ))
)

server <- function(input, output, session) {
  # Un graphique ggplot : affichage à l’écran et téléchargement PNG du même objet
  graphe <- function(id, largeur, hauteur, expr) {
    q <- substitute(expr); e <- parent.frame(); g <- reactive(eval(q, e))
    output[[id]] <- renderPlot(g(), res = 100)
    output[[paste0(id, "_png")]] <- downloadHandler(
      filename = function() paste0("BayesReg_", id, ".png"),
      content = function(fichier) ggsave(fichier, g(), width = largeur, height = hauteur, dpi = 200, bg = "white",
        device = if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"),
      contentType = "image/png")
  }
  cas_charge <- reactiveVal("modeste")

  charger <- function(id, r = R_DEFAUT, exclure = "aucune") {
    cas_charge(id); updateRadioButtons(session, "source", selected = "scenario")
    updateNumericInput(session, "seuil", value = scenarios[[id]]$seuil)
    idx <- which(abs(ECHELLES_R - r) < 1e-9)
    if (length(idx)) updateSelectInput(session, "r_choix", selected = unname(ECHELLES_R[idx]))
    else { updateSelectInput(session, "r_choix", selected = 0); updateNumericInput(session, "r_perso", value = r) }
    updateSliderInput(session, "niveau", value = 95); updateSliderInput(session, "p_h1", value = 0.5)
    exclusion_voulue(exclure)
  }
  exclusion_voulue <- reactiveVal("aucune")
  output$scenario_description <- renderUI({
    cas <- scenarios[[req(input$scenario)]]
    etape(p(cas$contexte), p(strong(cas$question)),
      p(paste0(length(cas$x), " étudiants ; pente utile de ", fnum(cas$seuil), " point par heure.")))
  })
  output$scenario_charge <- renderUI({
    id <- req(cas_charge()); if (input$source != "scenario") return(NULL)
    p(tags$small(strong("Scénario chargé"), tags$br(), scenarios[[id]]$titre))
  })
  observeEvent(input$charger_scenario, { charger(req(input$scenario))
    updateTabsetPanel(session, "onglet", selected = "analyse"); updateTabsetPanel(session, "sous_analyse", selected = "resultats") })

  # ---------------- Données ----------------
  fichier_xy <- reactive({
    fichier <- req(input$fichier_xy); sep <- req(input$separateur_csv)
    if (sep == "auto") {
      cand <- c(";", ",", "\t")
      nb <- vapply(cand, function(s) { ch <- tryCatch(count.fields(fichier$datapath, sep = s, quote = "\"", comment.char = "", blank.lines.skip = TRUE),
        error = function(e) integer()); if (length(ch)) ch[1] else 0L }, integer(1))
      sep <- cand[which.max(nb)]
    }
    tab <- tryCatch(read.table(fichier$datapath, header = TRUE, sep = sep, quote = "\"", comment.char = "", colClasses = "character",
      check.names = FALSE, stringsAsFactors = FALSE, na.strings = c("", "NA"), strip.white = TRUE, fileEncoding = "UTF-8-BOM"), error = function(e) NULL)
    validate(need(!is.null(tab), "Le fichier ne peut pas être lu. Vérifiez le séparateur et l’encodage UTF-8."),
      need(ncol(tab) >= 2 && nrow(tab) > 0, "Le fichier doit contenir au moins deux colonnes et des observations."),
      need(all(nzchar(trimws(names(tab)))) && !anyDuplicated(names(tab)), "Chaque colonne doit avoir un nom distinct et non vide."))
    tab
  })
  output$colonnes_fichier <- renderUI({
    noms <- names(fichier_xy())
    tagList(selectInput("col_x", "Variable explicative (x)", noms, selected = noms[1]),
      selectInput("col_y", "Variable à prédire (y)", noms, selected = noms[2]))
  })
  xy_importes <- reactive({
    tab <- fichier_xy(); cx <- req(input$col_x); cy <- req(input$col_y); req(cx %in% names(tab), cy %in% names(tab))
    validate(need(cx != cy, "Choisissez deux colonnes différentes pour x et y."))
    num <- function(v) suppressWarnings(as.numeric(gsub(",", ".", trimws(v), fixed = TRUE)))
    x <- num(tab[[cx]]); y <- num(tab[[cy]]); ok <- is.finite(x) & is.finite(y)
    validate(need(sum(ok) >= 3, "Il faut au moins trois paires (x, y) numériques."))
    list(x = x[ok], y = y[ok], exclus = sum(!ok), noms = c(cx, cy))
  })
  output$lecture_fichier <- renderUI({
    d <- xy_importes()
    tagList(p(class = "note", paste0(length(d$x), " observations ; x = ", d$noms[1], ", y = ", d$noms[2], ".")),
      if (d$exclus > 0) p(class = "note", paste0(d$exclus, " ligne(s) exclue(s) : valeur manquante ou non numérique.")))
  })
  # Observations brutes (NULL avec des résumés)
  brutes <- reactive({
    switch(input$source,
      scenario = { c <- scenarios[[req(cas_charge())]]; list(x = c$x, y = c$y, noms = c(NOM_X, NOM_Y)) },
      simuler = {
        v <- c(input$sim_n, input$sim_alpha, input$sim_beta, input$sim_sigma, input$sim_mx, input$sim_sx, input$sim_graine)
        validate(need(all(is.finite(v)) && input$sim_n >= 3 && input$sim_n <= 2000 && input$sim_sigma > 0 && input$sim_sx > 0, "Vérifiez les paramètres de simulation."))
        d <- simuler_xy(round(input$sim_n), input$sim_alpha, input$sim_beta, input$sim_sigma, input$sim_mx, input$sim_sx, round(input$sim_graine))
        c(d, list(noms = c(NOM_X, NOM_Y))) },
      fichier = xy_importes(),
      NULL)
  })
  output$exclusion_ui <- renderUI({
    d <- brutes(); if (is.null(d)) return(NULL)
    choix <- c("Aucune" = "aucune", setNames(as.character(seq_along(d$x)), paste0("n° ", seq_along(d$x), " (x = ", fmt_axe(d$x), ", y = ", fmt_axe(d$y), ")")))
    sel <- isolate(exclusion_voulue()); if (!sel %in% choix) sel <- "aucune"
    selectInput("exclure", "Exclure une observation", choix, selected = sel)
  })
  observeEvent(input$exclure, exclusion_voulue(input$exclure), ignoreInit = TRUE)
  observeEvent(input$source, if (input$source != "scenario") exclusion_voulue("aucune"), ignoreInit = TRUE)
  observeEvent(exclusion_voulue(), if (!identical(input$exclure, exclusion_voulue())) updateSelectInput(session, "exclure", selected = exclusion_voulue()))
  exclu <- reactive({ e <- input$exclure; d <- brutes(); if (is.null(d) || is.null(e) || e == "aucune") NA_integer_ else { i <- as.integer(e); if (i <= length(d$x)) i else NA_integer_ } })
  donnees <- reactive({
    d <- brutes()
    if (is.null(d)) {
      v <- c(input$n, input$mx, input$sx, input$my, input$sy, input$r_obs)
      validate(need(all(is.finite(v)) && input$n >= 3 && input$n == round(input$n) && input$sx > 0 && input$sy > 0 && abs(input$r_obs) < 1,
        "Entrez n ≥ 3 entier, deux écarts-types positifs et une corrélation strictement entre −1 et 1."))
      return(list(st = statistiques(list(n = input$n, mx = input$mx, my = input$my, sx = input$sx, sy = input$sy, r = input$r_obs)),
        x = NULL, y = NULL, noms = c("x", "y"), exclu = NA))
    }
    i <- exclu(); x <- d$x; y <- d$y; if (!is.na(i)) { x <- x[-i]; y <- y[-i] }
    validate(need(length(x) >= 3 && sd(x) > 0 && sd(y) > 0, "Il faut au moins trois observations, et x comme y doivent varier."))
    list(st = statistiques(resumer(x, y)), x = x, y = y, x_tous = d$x, y_tous = d$y, noms = d$noms, exclu = i)
  })
  noms <- reactive(donnees()$noms)
  output$export_simulation <- downloadHandler(
    filename = function() paste0("BayesReg_echantillon_graine_", round(input$sim_graine), ".csv"),
    content = function(fichier) { d <- brutes(); write.csv(data.frame(x = d$x, y = d$y), fichier, row.names = FALSE, fileEncoding = "UTF-8") },
    contentType = "text/csv; charset=utf-8")
  r_val <- reactive({
    r <- as.numeric(input$r_choix); if (r == 0) r <- input$r_perso
    validate(need(is.finite(r) && r >= 0.05 && r <= 2, "Choisissez une échelle r entre 0,05 et 2.")); r
  })
  seuil <- reactive({ validate(need(isTRUE(is.finite(input$seuil) && input$seuil >= 0), "Entrez une pente utile positive ou nulle.")); input$seuil })
  niveau <- reactive(input$niveau / 100)
  st <- reactive(donnees()$st)
  fit <- reactive(ajuster(st(), r_val()))
  res <- reactive(resultats(fit(), seuil(), niveau()))
  ols <- reactive(mco(st(), niveau()))
  rob <- reactive(robustesse(st()))
  bandeau_exclu <- function() { d <- donnees(); if (is.na(d$exclu)) NULL else
    p(class = "alerte", paste0("Observation n° ", d$exclu, " exclue (x = ", fmt_axe(d$x_tous[d$exclu]), ", y = ", fmt_axe(d$y_tous[d$exclu]), ")."))
  }
  unite <- function(v) paste0(fnum(v), if (abs(v) < 2) " point" else " points")

  output$tab_donnees <- renderTable({
    s <- st(); nm <- noms()
    data.frame(Variable = c(paste0("x : ", nm[1]), paste0("y : ", nm[2])), n = s$n, Moyenne = fmt(c(s$mx, s$my)), `Écart-type` = fmt(c(s$sx, s$sy)),
      check.names = FALSE)
  }, align = "lrrr")
  graphe("nuage", 9, 3.6, {
    d <- donnees(); s <- st(); nm <- noms()
    if (is.null(d$x)) {
      xs <- s$mx + c(-2, 2) * s$sx
      return(ggplot(data.frame(x = xs, y = s$a + s$b * xs), aes(x, y)) + geom_line(colour = COUL$mco, linewidth = 1) +
        scale_x_continuous(labels = fmt_axe) + scale_y_continuous(labels = fmt_axe) +
        labs(x = nm[1], y = nm[2], caption = "Avec des résumés, seule la droite des moindres carrés est tracée (x̄ ± 2 écarts-types)."))
    }
    dd <- data.frame(x = d$x_tous, y = d$y_tous, exclu = seq_along(d$x_tous) %in% d$exclu)
    ggplot(dd, aes(x, y)) + geom_smooth(data = subset(dd, !exclu), method = "lm", formula = y ~ x, se = FALSE, colour = COUL$mco, linewidth = 1) +
      geom_point(aes(shape = exclu, colour = exclu), size = 2.4, alpha = .8) +
      scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 4), guide = "none") + scale_colour_manual(values = c(`FALSE` = COUL$point, `TRUE` = COUL$seuil), guide = "none") +
      scale_x_continuous(labels = fmt_axe) + scale_y_continuous(labels = fmt_axe) +
      labs(x = nm[1], y = nm[2], caption = paste0("Droite des moindres carrés : ", nm[2], " = ", fmt(s$a), " + ", fmt(s$b), " × ", nm[1],
        if (!is.na(d$exclu)) " (croix : observation exclue)" else ""))
  })
  output$lecture_donnees <- renderUI({
    s <- st(); m <- ols(); d <- donnees()
    etape(bandeau_exclu(),
      p(paste0("Corrélation r = ", fmt(s$r, 3), " ; R² = ", fmt(s$R2, 3), ". Pente des moindres carrés b = ", fmt(s$b, 3),
        " : chaque unité de x de plus s’accompagne en moyenne de ", fmt(s$b), " point(s) de y. Ordonnée à l’origine a = ", fmt(s$a), ". Écart-type résiduel s = ", fmt(m$s), ".")),
      p(if (is.null(d$x)) "Avec des résumés, l’application suppose une relation linéaire et des résidus à peu près normaux ; elle ne peut pas le vérifier."
        else "Regardez le nuage : une courbure, des valeurs extrêmes ou un point isolé loin des autres en x justifient de la prudence. L’onglet Diagnostics les examine."))
  })

  # ---------------- Résultats ----------------
  output$bilan <- renderTable({
    z <- res(); s <- seuil(); niv <- paste0(input$niveau, " %")
    data.frame(Question = c("Pente moyenne β sous H₁", paste0("Intervalle crédible à ", niv, " sous H₁"), "Pente positive sous H₁",
      paste0("Pente supérieure à ", fnum(s), " sous H₁"), paste0("Pente dans la ROPE [−", fnum(s), " ; ", fnum(s), "] sous H₁"),
      "H₁ comparée à H₀ (BF₁₀)", paste0("Probabilité de H₁ sachant les données (P(H₁) a priori = ", fmt(input$p_h1, 2), ")")),
      Résultat = c(fmt(z$beta, 3), intervalle(z$ic, 3), pct(z$p_pos), pct(z$p_util), pct(z$p_rope), fmt_bf(z$log_bf), pct(prob_h1(z$log_bf, input$p_h1))))
  }, width = "100%")
  output$lecture <- renderUI({
    z <- res(); s <- seuil()
    sens <- if (z$p_pos > .975) "la pente est très probablement positive" else if (z$p_pos > .5) "une pente positive est plus probable qu’une pente négative, sans certitude"
      else if (z$p_pos < .025) "la pente est très probablement négative" else "une pente négative est plus probable qu’une pente positive, sans certitude"
    pratique <- if (z$p_rope > .95) paste0("la pente est très probablement dans la ROPE de ±", fnum(s), " : le lien est pratiquement négligeable")
      else if (z$p_util > .95) paste0("la pente dépasse très probablement la pente utile de ", fnum(s))
      else paste0("les données ne la tranchent pas : P(β > ", fnum(s), ")", egal(z$p_util), " et P(ROPE)", egal(z$p_rope))
    etape(bandeau_exclu(), h4("Que puis-je conclure ici ?"),
      p(paste0("Sous H₁, ", sens, " (P(β > 0)", egal(z$p_pos), ").")),
      p(paste0("Question pratique : ", pratique, ".")),
      p(paste0("Comparaison des modèles : BF₁₀ = ", fmt_bf(z$log_bf), ", ", verbal_bf(z$log_bf), ". Avec P(H₁) = ", fmt(input$p_h1, 2),
        " a priori, P(H₁ | données)", egal(prob_h1(z$log_bf, input$p_h1)), ".")))
  })
  graphe("pente", 9, 3.2, {
    f <- fit(); z <- res(); s <- seuil(); rope <- input$zone_pente == "rope"
    b <- mel_quant(f$pente, c(.002, .998))
    x <- sort(unique(c(seq(min(b[1], -s), max(b[2], s), length.out = 300), -s, 0, s)))
    dd <- data.frame(x = x, y = mel_dens(f$pente, x))
    zone <- if (rope) subset(dd, x >= -s & x <= s) else subset(dd, x >= s)
    lab <- if (rope) paste0("ROPE ±", fnum(s), " : ", pct(z$p_rope), " sous H₁") else paste0("Pente > ", fnum(s), " : ", pct(z$p_util), " sous H₁")
    ggplot(dd, aes(x, y)) + geom_area(data = zone, fill = COUL$zone) + geom_line(colour = "#1d2b3a", linewidth = 1) +
      geom_vline(xintercept = if (rope) c(-s, s) else s, colour = COUL$seuil, linetype = 2) +
      geom_vline(xintercept = 0, colour = "#38485c", alpha = .6) + geom_vline(xintercept = z$ic, colour = COUL$ic, linetype = 3, linewidth = .9) +
      scale_x_continuous(labels = fmt_axe) + scale_y_continuous(labels = fmt_axe) +
      labs(x = paste0("Pente β (points de ", noms()[2], " par unité de ", noms()[1], ")"), y = "Densité sous H₁", subtitle = lab,
        caption = "Tirets orange : limites de la zone ombrée. Pointillés turquoise : bornes de l’intervalle crédible.")
  })
  output$effet <- renderUI({
    z <- res(); s <- st(); niv <- paste0(input$niveau, " %")
    tagList(p(paste0("Pente standardisée θ = β sₓ/σ : ", fmt(z$theta), ", intervalle crédible à ", niv, " ", intervalle(z$ic_theta),
        ". C’est le nombre d’écarts-types résiduels gagnés quand x augmente d’un écart-type ; l’a priori de Cauchy porte sur elle.")),
      p(paste0("Part de variance expliquée R² = θ²/(1 + θ²) : médiane a posteriori ", fmt(z$r2, 3), ", intervalle crédible ", intervalle(z$ic_r2, 3),
        ". Le R² observé vaut ", fmt(s$R2, 3), " ; l’a priori le tire vers 0, et l’intervalle montre combien il est incertain.")),
      p(paste0("Écart-type résiduel σ : médiane ", fmt(z$sigma[1]), ", intervalle crédible ", intervalle(z$sigma[2:3]), ".")))
  })
  output$modeles <- renderUI({
    z <- res(); ph <- input$p_h1; post <- prob_h1(z$log_bf, ph)
    tagList(p(paste0("Cotes a priori H₁ : H₀ = ", fmt(ph / (1 - ph), 2), ". Cotes a posteriori = BF₁₀ × cotes a priori = ",
        fmt_bf(z$log_bf + log(ph / (1 - ph))), ". D’où P(H₁ | données)", egal(post), " et P(H₀ | données)", egal(1 - post), ".")),
      p(class = "note", "Réglez la probabilité a priori de H₁ dans la colonne de gauche. Le facteur de Bayes, lui, ne dépend pas de ce réglage."))
  })

  # ---------------- Facteur de Bayes ----------------
  graphe("savage", 9, 3.3, {
    f <- fit(); r <- f$r
    b <- mel_quant(f$theta, c(.001, .999)); lim <- c(min(b[1], -3 * r, -0.5), max(b[2], 3 * r, 0.5))
    x <- sort(unique(c(seq(lim[1], lim[2], length.out = 300), 0)))
    dd <- rbind(data.frame(x = x, y = dcauchy(x, 0, r), c = "A priori : Cauchy(0, r)"), data.frame(x = x, y = mel_dens(f$theta, x), c = "A posteriori"))
    pts <- data.frame(x = 0, y = c(f$dens0_prior, f$dens0_post), c = c("A priori : Cauchy(0, r)", "A posteriori"))
    ggplot(dd, aes(x, y, colour = c, linetype = c)) + geom_line(linewidth = 1.1) + geom_vline(xintercept = 0, colour = "grey70") +
      geom_point(data = pts, size = 3.5) +
      geom_text(data = pts, aes(label = vapply(y, fhaut, character(1))), hjust = c(1.25, -0.25), vjust = -0.5, size = 4, show.legend = FALSE) +
      scale_colour_manual(values = c("A posteriori" = COUL$post, "A priori : Cauchy(0, r)" = COUL$prior), name = NULL) +
      scale_linetype_manual(values = c("A posteriori" = "solid", "A priori : Cauchy(0, r)" = "dashed"), name = NULL) +
      scale_x_continuous(labels = fmt_axe) + scale_y_continuous(labels = fmt_axe) +
      labs(x = "Pente standardisée θ", y = "Densité", subtitle = paste0("BF₁₀ = ", fhaut(f$dens0_prior), " / ", fhaut(f$dens0_post), " ≈ ", fmt_bf(f$log_bf)))
  })
  output$lecture_savage <- renderUI({
    f <- fit(); z <- res()
    etape(p(paste0("Hauteur en θ = 0 : ", fhaut(f$dens0_prior), " a priori, ", fhaut(f$dens0_post), " a posteriori. ",
        if (f$dens0_post > f$dens0_prior) "Les données ont rendu θ = 0 plus plausible : BF₁₀ < 1, elles favorisent H₀."
        else "Les données ont rendu θ = 0 moins plausible : BF₁₀ > 1, elles favorisent H₁.")),
      p(paste0("BF₁₀ = ", fmt_bf(z$log_bf), " (", verbal_bf(z$log_bf), "). Inversement, BF₀₁ = ", fmt_bf(-z$log_bf),
        ". L’application calcule BF₁₀ exactement (intégrale sur g) ; la hauteur a posteriori en 0 s’en déduit.")),
      p(paste0("Hypothèse orientée H₊ : β > 0. BF₊₀ = BF₁₀ × P(β > 0 | données, H₁) / 0,5 = ", fmt_bf(z$log_bfplus),
        ". Si l’on a prédit le sens de la pente avant de voir les données, c’est ce facteur qui répond à la question posée.")))
  })
  output$echelle_verbale <- renderTable(data.frame(
    `BF₁₀` = c("1 à 3", "3 à 10", "10 à 30", "30 à 100", "plus de 100"),
    `Soutien à H₁` = c("anecdotique", "modéré", "fort", "très fort", "extrême"),
    `BF₁₀ (soutien à H₀)` = c("1/3 à 1", "1/10 à 1/3", "1/30 à 1/10", "1/100 à 1/30", "moins de 1/100"), check.names = FALSE))
  graphe("robustesse", 9, 3, {
    rb <- rob(); rb$bf <- exp(rb$log_bf); f <- fit()
    std <- data.frame(r = ECHELLES_R); std$bf <- exp(vapply(std$r, function(r) log_bf_reg(st()$R2, st()$n, r), numeric(1)))
    br <- c(1/1000, 1/300, 1/100, 1/30, 1/10, 1/3, 1, 3, 10, 30, 100, 300, 1000, 1e4, 1e5)
    lb <- c("1/1 000", "1/300", "1/100", "1/30", "1/10", "1/3", "1", "3", "10", "30", "100", "300", "1 000", "10⁴", "10⁵")
    yl <- range(c(rb$bf, 1/3, 3))
    ggplot(rb, aes(r, bf)) + geom_hline(yintercept = c(1/3, 1, 3), linetype = c(3, 1, 3), colour = "grey55") +
      geom_line(colour = COUL$post, linewidth = 1.1) + geom_point(data = std, colour = "grey30", size = 2.5) +
      geom_point(aes(x = f$r, y = exp(f$log_bf)), colour = COUL$seuil, size = 4) +
      scale_y_log10(breaks = br, labels = lb, limits = yl * c(.8, 1.25)) + scale_x_continuous(labels = fmt_axe) +
      labs(x = "Échelle r de l’a priori de Cauchy", y = "BF₁₀ (échelle log)", caption = "Points gris : échelles moyenne, large et très large. Point orange : réglage en cours.")
  })
  output$lecture_robustesse <- renderUI({
    bf <- exp(rob()$log_bf)
    etape(p(paste0("Sur les échelles de 0,05 à 1, BF₁₀ varie de ", fmt_bf(log(min(bf))), " à ", fmt_bf(log(max(bf))), ". ",
      if (all(bf >= 1/3 & bf <= 3)) "BF₁₀ reste entre 1/3 et 3 pour toutes ces échelles : les données ne départagent pas les modèles, quel que soit r."
      else if (all(bf > 3)) "La conclusion en faveur de H₁ résiste à tous ces choix."
      else if (all(bf < 1/3)) "La conclusion en faveur de H₀ résiste à tous ces choix."
      else if (all(bf < 1)) "Le sens (vers H₀) est stable, mais la force du soutien dépend de r."
      else if (all(bf > 1)) "Le sens (vers H₁) est stable, mais la force du soutien dépend de r."
      else "Le sens même de la conclusion dépend de r : il faut le signaler.")))
  })

  # ---------------- Prédiction ----------------
  x0 <- reactive({ validate(need(is.finite(input$x0), "Entrez une valeur de x.")); input$x0 })
  bandes <- reactive({
    f <- fit(); s <- st(); d <- donnees(); a <- (1 - niveau()) / 2
    rx <- if (is.null(d$x)) s$mx + c(-2.5, 2.5) * s$sx else range(c(d$x, x0()))
    rx <- range(c(rx, x0())); xs <- seq(rx[1], rx[2], length.out = 40)
    do.call(rbind, lapply(xs, function(v) { m <- mel_moyenne_x(f, v); q <- mel_quant(m, c(a, 1 - a)); qp <- mel_quant(mel_prediction_x(f, v), c(a, 1 - a))
      data.frame(x = v, moy = mel_moy(m), m_bas = q[1], m_haut = q[2], p_bas = qp[1], p_haut = qp[2]) }))
  })
  pred_x0 <- reactive({ f <- fit(); a <- (1 - niveau()) / 2; m <- mel_moyenne_x(f, x0())
    list(moy = mel_moy(m), ic_m = mel_quant(m, c(a, 1 - a)), ic_p = mel_quant(mel_prediction_x(f, x0()), c(a, 1 - a)),
      freq = mco_prediction(st(), x0(), niveau())) })
  graphe("prediction", 9, 3.6, {
    b <- bandes(); d <- donnees(); nm <- noms(); pr <- pred_x0()
    g <- ggplot(b, aes(x)) + geom_ribbon(aes(ymin = p_bas, ymax = p_haut), fill = COUL$zone, alpha = .45) +
      geom_ribbon(aes(ymin = m_bas, ymax = m_haut), fill = COUL$ic, alpha = .45) + geom_line(aes(y = moy), colour = COUL$post, linewidth = 1)
    if (!is.null(d$x)) g <- g + geom_point(data = data.frame(x = d$x, y = d$y), aes(x, y), colour = "grey25", size = 1.8, alpha = .7)
    g + geom_vline(xintercept = x0(), colour = COUL$seuil, linetype = 2) +
      geom_errorbar(data = data.frame(x = x0(), lo = pr$ic_p[1], hi = pr$ic_p[2]), aes(x = x, ymin = lo, ymax = hi), width = 0, colour = COUL$pred, linewidth = 1.4) +
      geom_point(data = data.frame(x = x0(), y = pr$moy), aes(x, y), colour = COUL$pred, size = 3.5) +
      scale_x_continuous(labels = fmt_axe) + scale_y_continuous(labels = fmt_axe) +
      labs(x = nm[1], y = nm[2], caption = paste0("Bande foncée : droite moyenne ; bande claire : nouvel individu (", input$niveau, " %, sous H₁). Barre orange : prédiction en x = ", fnum(x0()), "."))
  })
  output$tab_prediction <- renderTable({
    pr <- pred_x0(); fq <- pr$freq; niv <- paste0(input$niveau, " %")
    data.frame(` ` = c("Score moyen prévu", paste0("Moyenne : intervalle à ", niv), paste0("Nouvel individu : intervalle à ", niv)),
      `Bayes (sous H₁)` = c(fmt(pr$moy), intervalle(pr$ic_m), intervalle(pr$ic_p)),
      `Moindres carrés` = c(fmt(fq$centre), intervalle(c(fq$m_bas, fq$m_haut)), intervalle(c(fq$p_bas, fq$p_haut))), check.names = FALSE)
  }, align = "lrr")
  output$lecture_prediction <- renderUI({
    pr <- pred_x0(); s <- st(); d <- donnees()
    hors <- if (!is.null(d$x)) (x0() < min(d$x) || x0() > max(d$x)) else abs(x0() - s$mx) > 2 * s$sx
    etape(p(paste0("En x = ", fnum(x0()), ", le score moyen prévu est ", fmt(pr$moy), " ; l’intervalle de la moyenne ", intervalle(pr$ic_m),
        " est bien plus étroit que celui d’un nouvel individu, ", intervalle(pr$ic_p), ".")),
      p("Les deux intervalles s’élargissent quand on s’éloigne de la moyenne des x : la pente est incertaine, et cette incertitude se répercute davantage loin du centre."),
      if (hors) p(class = "alerte", "Attention : cette valeur de x sort de l’étendue observée. Le modèle linéaire n’y a pas été vérifié ; c’est une extrapolation."))
  })

  # ---------------- Comparaison aux MCO ----------------
  output$mco_lecture <- renderUI({
    m <- ols(); risque <- 1 - niveau()
    etape(bandeau_exclu(), p(strong("Moindres carrés"), paste0(" : b = ", fmt(m$b, 3), " (erreur type ", fmt(m$se_b, 3), "), t(", m$ddl, ") = ", fmt(m$t),
        ", p bilatérale = ", if (m$p < 1e-4) "< 0,0001" else fmt(m$p, 4), ", R² = ", fmt(m$R2, 3), " (ajusté ", fmt(m$R2aj, 3), ").")),
      p(paste0("Au seuil de ", pct(risque), ", ", if (m$p <= risque) "on rejette l’hypothèse d’une pente nulle." else
        "on ne rejette pas l’hypothèse d’une pente nulle ; cette décision ne dit pas, à elle seule, que la pente est nulle.")))
  })
  output$comparaison <- renderTable({
    m <- ols(); z <- res(); s <- seuil(); niv <- paste0(input$niveau, " %")
    data.frame(Question = c("Quelle pente estime-t-on ?", "Quelle est la précision ?", "Que dit l’analyse sur une pente nulle ?",
        "La pente est-elle positive ?", paste0("Dépasse-t-elle ", fnum(s), " ?"), paste0("Est-elle dans la ROPE de ±", fnum(s), " ?"), "Quelle part de variance ?"),
      `Moindres carrés` = c(fmt(m$b, 3), paste("IC à", niv, intervalle(m$ic, 3)),
        paste0("p = ", if (m$p < 1e-4) "< 0,0001" else fmt(m$p, 4), if (m$p <= 1 - niveau()) " : rejet" else " : non-rejet"),
        "Signe de b seulement", "Question hors du test", "Exigerait un test d’équivalence (TOST)", paste0("R² = ", fmt(m$R2, 3))),
      `Analyse bayésienne` = c(fmt(z$beta, 3), paste("Intervalle crédible à", niv, intervalle(z$ic, 3)), paste0("BF₁₀ = ", fmt_bf(z$log_bf), " (", verbal_bf(z$log_bf), ")"),
        paste(pct(z$p_pos), "sous H₁"), paste(pct(z$p_util), "sous H₁"), paste(pct(z$p_rope), "sous H₁"),
        paste0("R² : ", fmt(z$r2, 3), " ", intervalle(z$ic_r2, 3))), check.names = FALSE)
  }, width = "100%")

  # ---------------- Diagnostics ----------------
  diag <- reactive({ d <- donnees(); req(!is.null(d$x)); dg <- diagnostics(d$x, d$y)
    dg$i <- if (is.na(d$exclu)) seq_along(d$x) else setdiff(seq_along(d$x_tous), d$exclu); dg })
  output$diag_dispo <- renderUI({
    d <- donnees()
    if (is.null(d$x)) return(p(class = "alerte", "Les diagnostics demandent les observations : choisissez un scénario, une simulation ou un fichier."))
    tagList(bandeau_exclu(), p("À gauche, les résidus en fonction des valeurs ajustées : ils devraient former une bande horizontale sans motif. À droite, le levier (éloignement en x) et le résidu standardisé ; la taille du point est la distance de Cook, qui combine les deux."))
  })
  graphe("residus", 5.5, 3, {
    dg <- diag()
    ggplot(dg, aes(ajuste, residu)) + geom_hline(yintercept = 0, colour = "grey50") +
      geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = COUL$seuil, linewidth = .8, span = 1) +
      geom_point(colour = COUL$point, size = 2, alpha = .8) + scale_x_continuous(labels = fmt_axe) + scale_y_continuous(labels = fmt_axe) +
      labs(x = "Valeurs ajustées", y = "Résidus", caption = "Courbe orange : tendance des résidus (loess).")
  })
  graphe("influence", 5.5, 3, {
    dg <- diag(); n <- nrow(dg); top <- dg[order(-dg$cook), ][1:min(3, n), ]
    ggplot(dg, aes(levier, rstd)) + geom_hline(yintercept = c(-2, 0, 2), colour = "grey60", linetype = c(3, 1, 3)) +
      geom_vline(xintercept = 4 / n, colour = "grey60", linetype = 3) +
      geom_point(aes(size = cook), colour = COUL$point, alpha = .7) +
      geom_text(data = top, aes(label = paste0("n° ", i)), vjust = -1.1, size = 3.5, colour = COUL$seuil) +
      scale_size_area(max_size = 9, guide = "none") + scale_x_continuous(labels = fmt_axe) + scale_y_continuous(labels = fmt_axe) +
      labs(x = "Levier", y = "Résidu standardisé", caption = "Pointillés : résidu ±2 et levier 4/n.")
  })
  output$tab_influence <- renderTable({
    dg <- diag(); top <- dg[order(-ifelse(is.finite(dg$cook), dg$cook, Inf)), ][1:min(5, nrow(dg)), ]
    data.frame(Observation = paste0("n° ", top$i), x = fmt(top$x, 1), y = fmt(top$y, 1), `Résidu standardisé` = ifelse(is.finite(top$rstd), fmt(top$rstd), "—"),
      Levier = fmt(top$levier, 3), `Distance de Cook` = ifelse(is.finite(top$cook), fmt(top$cook, 3), "—"), check.names = FALSE)
  }, align = "lrrrrr", caption = "Les cinq observations les plus influentes", caption.placement = "top")
  output$lecture_diag <- renderUI({
    dg <- diag(); n <- nrow(dg); z <- res()
    j <- which(dg$levier > 0.999)
    if (length(j)) return(etape(p(class = "alerte", paste0("L’observation n° ", dg$i[j[1]], " a un levier égal à 1 : elle porte à elle seule toute l’information sur la pente. ",
      "Sans elle, x ne varierait plus et la pente ne serait pas définie. La pente, son intervalle et BF₁₀ reposent entièrement sur ce seul point."))))
    i <- which.max(dg$cook); fort <- dg$cook[i] > 4 / n
    etape(p(paste0("L’observation la plus influente est le n° ", dg$i[i], " (distance de Cook ", fmt(dg$cook[i], 2), ", levier ", fmt(dg$levier[i], 3), "). ",
        if (dg$cook[i] > 1) "Sa distance de Cook dépasse 1 : à elle seule, elle déplace nettement la droite."
        else if (fort) paste0("Sa distance dépasse le repère 4/n = ", fmt(4 / n, 3), " : elle mérite d’être examinée.")
        else "Aucune observation ne domine l’ajustement.")),
      if (fort) p(paste0("Pour mesurer son effet, choisissez « n° ", dg$i[i], " » sous Exclure une observation (colonne de gauche), puis comparez la pente et BF₁₀ (actuellement ",
        fmt(z$beta, 3), " et ", fmt_bf(z$log_bf), "). Exclure une donnée exige une raison de fond (erreur, population différente), à rapporter.")))
  })

  # ---------------- Simulations : répéter ----------------
  rep_sim <- eventReactive(input$rep_lancer, {
    v <- c(input$rep_beta, input$rep_sigma, input$rep_sx, input$rep_n, input$rep_graine)
    validate(need(all(is.finite(v)) && input$rep_sigma > 0 && input$rep_sx > 0 && input$rep_n >= 5, "Vérifiez les paramètres."))
    nb <- as.integer(input$rep_nb)
    withProgress(message = "Simulation des études…", value = .3, {
      list(m = repeter_etudes(nb, round(input$rep_n), input$rep_beta, input$rep_sigma, input$rep_sx, r_val(), round(input$rep_graine)),
        beta = input$rep_beta, sigma = input$rep_sigma, sx = input$rep_sx, n = round(input$rep_n), nb = nb, r = r_val())
    })
  })
  graphe("rep_p", 5.5, 2.8, {
    s <- rep_sim(); dd <- data.frame(p = s$m[, "p"])
    ggplot(dd, aes(p)) + geom_histogram(breaks = seq(0, 1, .05), fill = "#87bdd7", colour = "white") +
      geom_vline(xintercept = .05, colour = COUL$seuil, linetype = 2) + scale_x_continuous(labels = fmt_axe) +
      labs(x = "Valeur p", y = "Nombre d’études", subtitle = paste0("p < 0,05 : ", pct(mean(dd$p < .05))))
  })
  graphe("rep_bf", 5.5, 2.8, {
    s <- rep_sim(); dd <- data.frame(l = s$m[, "log_bf"] / log(10))
    br <- log10(c(1/100, 1/10, 1/3, 1, 3, 10, 100, 1e3, 1e4)); lb <- c("1/100", "1/10", "1/3", "1", "3", "10", "100", "10³", "10⁴")
    ggplot(dd, aes(l)) + geom_histogram(bins = 40, fill = "#9ad3d3", colour = "white") +
      geom_vline(xintercept = log10(c(1/3, 3)), colour = COUL$seuil, linetype = 2) + geom_vline(xintercept = 0, colour = "grey40") +
      scale_x_continuous(breaks = br, labels = lb) + coord_cartesian(xlim = range(c(dd$l, log10(1/3), log10(3)))) +
      labs(x = "BF₁₀ (échelle log)", y = "Nombre d’études", subtitle = paste0("BF₁₀ > 3 : ", pct(mean(dd$l > log10(3))), " ; BF₁₀ < 1/3 : ", pct(mean(dd$l < log10(1/3)))))
  })
  output$rep_table <- renderTable({
    s <- rep_sim(); bf <- exp(s$m[, "log_bf"]); p <- s$m[, "p"]
    data.frame(Résultat = c("p < 0,05 (rejet d’une pente nulle)", "BF₁₀ > 3 (soutien au moins modéré à H₁)", "BF₁₀ < 1/3 (soutien au moins modéré à H₀)", "1/3 ≤ BF₁₀ ≤ 3 (peu concluant)"),
      `Proportion des études` = pct(c(mean(p < .05), mean(bf > 3), mean(bf < 1/3), mean(bf >= 1/3 & bf <= 3))), check.names = FALSE)
  })
  output$rep_lecture <- renderUI({
    s <- rep_sim()
    etape(p(paste0(format(s$nb, big.mark = " "), " études de ", s$n, " participants ; pente réelle β = ", fnum(s$beta), ", σ = ", fnum(s$sigma),
        ", écart-type de x = ", fnum(s$sx), " (pente standardisée θ = ", fmt(s$beta * s$sx / s$sigma), "), r = ", fmt(s$r, 3), ".")),
      p(if (s$beta == 0) "Sous H₀, les valeurs p se répartissent à peu près uniformément : environ 5 % tombent sous 0,05, quel que soit l’effectif. Le facteur de Bayes, lui, peut accumuler des preuves en faveur de H₀ : la proportion de BF₁₀ < 1/3 augmente avec n."
        else "Sous H₁, la proportion de p < 0,05 est la puissance du test. La proportion de BF₁₀ > 3 en est l’analogue bayésien ; les deux augmentent avec n, avec la pente et avec l’étendue des x."))
  })

  # ---------------- Simulations : planifier ----------------
  premier_n <- function(tab, col, cible) { i <- which(tab[[col]] >= cible)[1]; if (is.na(i)) NA else tab$n[i] }
  pl_sim <- eventReactive(input$pl_lancer, {
    v <- c(input$pl_beta, input$pl_sigma, input$pl_sx, input$pl_nmax, input$pl_graine)
    validate(need(all(is.finite(v)) && input$pl_sigma > 0 && input$pl_sx > 0 && input$pl_nmax >= 20 && input$pl_nmax <= 600 && input$pl_beta != 0,
      "Vérifiez les paramètres (pente prévue non nulle, n maximal de 20 à 600)."))
    grille <- unique(round(seq(10, round(input$pl_nmax), length.out = 12)))
    withProgress(message = "Simulation des études…", value = .3, {
      list(tab = planifier(grille, input$pl_beta, input$pl_sigma, input$pl_sx, r_val(), as.numeric(input$pl_k), as.integer(input$pl_nb), round(input$pl_graine)),
        k = as.numeric(input$pl_k), beta = input$pl_beta, theta = input$pl_beta * input$pl_sx / input$pl_sigma, r = r_val(), nb = as.integer(input$pl_nb))
    })
  })
  graphe("pl_graph", 9, 3.4, {
    s <- pl_sim(); tb <- s$tab; k <- fmt(s$k, 0)
    dd <- rbind(data.frame(n = tb$n, v = tb$h1, c = paste0("BF₁₀ > ", k, " si β = ", fnum(s$beta))),
      data.frame(n = tb$n, v = tb$h0, c = paste0("BF₁₀ < 1/", k, " si β = 0")),
      data.frame(n = tb$n, v = tb$puissance, c = paste0("p < 0,05 si β = ", fnum(s$beta), " (puissance)")))
    dd$c <- factor(dd$c, levels = unique(dd$c))
    ggplot(dd, aes(n, v, colour = c, linetype = c)) + geom_hline(yintercept = input$pl_cible, colour = "grey55", linetype = 3) +
      geom_line(linewidth = 1) + geom_point(size = 2) +
      scale_colour_manual(values = c(COUL$post, COUL$pred, "grey35"), name = NULL) + scale_linetype_manual(values = c(1, 1, 2), name = NULL) +
      scale_y_continuous(labels = function(x) paste0(fmt_axe(100 * x), " %"), limits = c(0, 1)) + scale_x_continuous(labels = fmt_axe) +
      labs(x = "Nombre de participants", y = "Proportion des études", subtitle = paste0("Pointillés : proportion visée (", fmt(100 * input$pl_cible, 0), " %)")) +
      guides(colour = guide_legend(nrow = 2))
  })
  output$pl_table <- renderTable({
    s <- pl_sim(); tb <- s$tab; k <- fmt(s$k, 0)
    out <- data.frame(n = tb$n, a = pct(tb$h1), b = pct(tb$h1_faux), c = pct(tb$h0), d = pct(tb$h0_faux), e = pct(tb$puissance))
    names(out) <- c("n", paste0("BF₁₀ > ", k, " (β prévue)"), paste0("BF₁₀ < 1/", k, " (β prévue)"), paste0("BF₁₀ < 1/", k, " (β = 0)"),
      paste0("BF₁₀ > ", k, " (β = 0)"), "p < 0,05 (β prévue)")
    out
  }, align = "rrrrrr")
  output$pl_lecture <- renderUI({
    s <- pl_sim(); tb <- s$tab; cible <- input$pl_cible; k <- fmt(s$k, 0)
    dit <- function(n) if (is.na(n)) paste0("non atteint avant n = ", max(tb$n)) else paste0("environ ", n, " participants")
    etape(p(paste0(format(s$nb, big.mark = " "), " études par effectif ; pente prévue β = ", fnum(s$beta), " (θ = ", fmt(s$theta), "), r = ", fmt(s$r, 3), ".")),
      p(paste0("Pour que BF₁₀ > ", k, " dans ", fmt(100 * cible, 0), " % des études si la pente prévue est réelle : ", dit(premier_n(tb, "h1", cible)),
        ". Pour que BF₁₀ < 1/", k, " dans ", fmt(100 * cible, 0), " % des études si la pente est nulle : ", dit(premier_n(tb, "h0", cible)),
        ". Pour une puissance de ", fmt(100 * cible, 0), " % avec le test t : ", dit(premier_n(tb, "puissance", cible)), ".")),
      p("Soutenir l’absence de lien demande souvent beaucoup plus de participants que soutenir une pente : sous H₀, le facteur de Bayes ne décroît que lentement. Les proportions sont simulées ; d’un effectif à l’autre, elles fluctuent de quelques points."))
  })

  # ---------------- Simulations : au fil des participants ----------------
  seq_sim <- reactive({
    v <- c(input$seq_beta, input$seq_sigma, input$seq_sx, input$seq_nmax, input$seq_graine)
    validate(need(all(is.finite(v)) && input$seq_sigma > 0 && input$seq_sx > 0 && input$seq_nmax >= 20, "Vérifiez les paramètres."))
    suivre_etude(min(round(input$seq_nmax), 500), input$seq_beta, input$seq_sigma, input$seq_sx, r_val(), round(input$seq_graine))
  })
  graphe("seq_bf", 5.5, 3, {
    s <- seq_sim(); s$bf <- exp(s$log_bf)
    br <- c(1/100, 1/30, 1/10, 1/3, 1, 3, 10, 30, 100, 1000); lb <- c("1/100", "1/30", "1/10", "1/3", "1", "3", "10", "30", "100", "1 000")
    ggplot(s, aes(n, bf)) + annotate("rect", xmin = -Inf, xmax = Inf, ymin = 1/3, ymax = 3, fill = "grey92") +
      geom_hline(yintercept = 1, colour = "grey50") + geom_line(colour = COUL$post, linewidth = 1) +
      scale_y_log10(breaks = br, labels = lb) + labs(x = "Participants", y = "BF₁₀ (échelle log)", subtitle = "Bande grise : 1/3 ≤ BF₁₀ ≤ 3")
  })
  graphe("seq_p", 5.5, 3, {
    s <- seq_sim()
    ggplot(s, aes(n, p)) + geom_hline(yintercept = .05, colour = COUL$seuil, linetype = 2) + geom_line(colour = COUL$pred, linewidth = 1) +
      scale_y_continuous(labels = fmt_axe, limits = c(0, 1)) + labs(x = "Participants", y = "Valeur p", subtitle = "Tirets : p = 0,05")
  })
  output$seq_lecture <- renderUI({
    s <- seq_sim(); bf <- exp(s$log_bf); np <- s$n[which(s$p < .05)[1]]; nh1 <- s$n[which(bf > 3)[1]]; nh0 <- s$n[which(bf < 1/3)[1]]; fin <- tail(s, 1)
    etape(p(paste0("À n = ", fin$n, " : p = ", fmt(fin$p, 3), ", BF₁₀ = ", fmt_bf(fin$log_bf), ", pente observée ", fmt(fin$pente, 3), ".")),
      p(paste0("Première fois que p < 0,05 : ", if (is.na(np)) "jamais" else paste("n =", np), ". Première fois que BF₁₀ > 3 : ", if (is.na(nh1)) "jamais" else paste("n =", nh1),
        ". Première fois que BF₁₀ < 1/3 : ", if (is.na(nh0)) "jamais" else paste("n =", nh0), ".")),
      p("S’arrêter dès que p < 0,05 gonfle le risque de faux positif. Le facteur de Bayes peut être suivi en continu, mais une règle d’arrêt fixée d’avance reste une bonne pratique."))
  })
  sq_sim <- eventReactive(input$sq_lancer, {
    nmax <- min(round(input$seq_nmax), 500)
    validate(need(all(is.finite(c(input$seq_beta, input$seq_sigma, input$seq_sx, input$sq_nmin, input$sq_pas, input$sq_graine))) && input$seq_sigma > 0 &&
      input$sq_nmin >= 5 && input$sq_nmin < nmax && input$sq_pas >= 1, "Vérifiez les paramètres (n minimal inférieur au n maximal)."))
    withProgress(message = "Simulation des études séquentielles…", value = .3, {
      list(tab = sequentiel(as.integer(input$sq_nb), round(input$sq_nmin), nmax, round(input$sq_pas), input$seq_beta, input$seq_sigma, input$seq_sx,
        r_val(), as.numeric(input$sq_k), round(input$sq_graine)), k = as.numeric(input$sq_k), beta = input$seq_beta, nmax = nmax,
        nmin = round(input$sq_nmin), pas = round(input$sq_pas))
    })
  })
  output$sq_table <- renderTable({
    s <- sq_sim(); tb <- s$tab; k <- fmt(s$k, 0); moy <- function(x) if (length(x)) fmt(mean(x), 1) else "—"
    data.frame(Règle = c("Arrêt dès que p < 0,05", paste0("Arrêt dès que BF₁₀ > ", k), paste0("Arrêt dès que BF₁₀ < 1/", k), "BF : aucun seuil atteint"),
      `Proportion des études` = pct(c(mean(tb$p_arret), mean(tb$dec_bf == "H1"), mean(tb$dec_bf == "H0"), mean(tb$dec_bf == "aucune"))),
      `n moyen à l’arrêt` = c(moy(tb$n_p[tb$p_arret]), moy(tb$n_bf[tb$dec_bf == "H1"]), moy(tb$n_bf[tb$dec_bf == "H0"]), as.character(s$nmax)), check.names = FALSE)
  }, align = "lrr")
  graphe("sq_graph", 5.5, 3, {
    s <- sq_sim(); tb <- s$tab; k <- fmt(s$k, 0)
    niv <- c(paste0("BF₁₀ > ", k), paste0("BF₁₀ < 1/", k), "Aucun seuil")
    dd <- data.frame(n = tb$n_bf, d = factor(c(H1 = niv[1], H0 = niv[2], aucune = niv[3])[tb$dec_bf], levels = niv))
    ggplot(dd, aes(n, fill = d)) + geom_histogram(binwidth = s$pas, boundary = s$nmin - s$pas / 2, colour = "white") +
      scale_fill_manual(values = c(COUL$post, COUL$pred, "grey70"), name = NULL, drop = FALSE) + scale_x_continuous(labels = fmt_axe) +
      labs(x = "Participants à l’arrêt (règle BF)", y = "Nombre d’études")
  })
  output$sq_lecture <- renderUI({
    s <- sq_sim(); tb <- s$tab; k <- fmt(s$k, 0)
    etape(p(paste0(format(nrow(tb), big.mark = " "), " études ; pente réelle β = ", fnum(s$beta), " ; regards de n = ", s$nmin, " à ", s$nmax, " par pas de ", s$pas, ".")),
      p(if (s$beta == 0) paste0("Ici, il n’y a pas de lien. S’arrêter dès que p < 0,05 conclut à tort à une pente dans ", pct(mean(tb$p_arret)),
          " des études, bien plus que les 5 % annoncés. Avec la règle BF, les conclusions erronées (BF₁₀ > ", k, ") sont ", pct(mean(tb$dec_bf == "H1")),
          ", et les études qui soutiennent H₀ (BF₁₀ < 1/", k, ") sont ", pct(mean(tb$dec_bf == "H0")), " ; les autres atteignent n maximal sans trancher.")
        else paste0("Ici, la pente existe. La règle BF la détecte dans ", pct(mean(tb$dec_bf == "H1")), " des études et conclut à tort à son absence dans ",
          pct(mean(tb$dec_bf == "H0")), ". Les études arrêtées tôt surestiment souvent la pente : c’est le prix de l’arrêt précoce.")),
      p("Le facteur de Bayes garde son sens quand on regarde souvent les données, mais ses taux d’erreur dépendent du critère k, du n minimal et du n maximal : on les fixe d’avance et on les rapporte."))
  })

  # ---------------- Compte rendu ----------------
  output$compte_rendu <- renderUI({
    s <- st(); f <- fit(); z <- res(); m <- ols(); sl <- seuil(); nm <- noms(); opt <- input$cr_options; d <- donnees()
    niv <- paste0(input$niveau, " %"); em <- function(x) paste0("<em>", x, "</em>")
    est <- function(x) { v <- pct(x); if (startsWith(v, ">")) paste("supérieure à", sub("^> ", "", v)) else if (startsWith(v, "<")) paste("inférieure à", sub("^< ", "", v)) else paste("de", v) }
    pos <- z$p_pos >= .5; p_sens <- if (pos) z$p_pos else 1 - z$p_pos; p_gain <- if (pos) z$p_util else z$p_util_neg
    bf <- exp(z$log_bf)
    ph <- c(
      paste0("Pour ", s$n, " observations", if (!is.na(d$exclu)) paste0(" (une observation exclue, n° ", d$exclu, ")") else "", ", nous avons régressé ", nm[2], " (", em("M"), " = ", fmt(s$my), ", ", em("ÉT"), " = ", fmt(s$sy),
        ") sur ", nm[1], " (", em("M"), " = ", fmt(s$mx), ", ", em("ÉT"), " = ", fmt(s$sx), ") ; la corrélation observée est ", em("r"), " = ", fmt(s$r), "."),
      paste0("Nous avons utilisé une régression bayésienne (Rouder et Morey, 2012) avec un a priori de Cauchy d’échelle ", fmt(f$r, 3), " sur la pente standardisée."),
      paste0("Sous l’hypothèse d’un lien, la pente estimée est de ", fmt(z$beta, 2), " point", if (abs(z$beta) >= 2) "s" else "", " par unité de ", nm[1], " (intervalle crédible à ", niv, " : ",
        intervalle(z$ic), "), et la probabilité d’une pente ", if (pos) "positive" else "négative", " est ", est(p_sens), "."),
      if (sl > 0) paste0("La probabilité que la pente ", if (pos) paste0("dépasse la pente utile de ", fnum(sl)) else paste0("soit inférieure à −", fnum(sl), " (pente utile dans ce sens)"), " est ", est(p_gain),
        " ; celle d’une pente comprise dans la région d’équivalence de ±", fnum(sl), " est ", est(z$p_rope), "."),
      if ("r2" %in% opt) paste0("La part de variance expliquée a posteriori est de ", fmt(z$r2, 2), " (intervalle crédible : ", intervalle(z$ic_r2), ")."),
      paste0("Le facteur de Bayes indique ", if (abs(z$log_bf) < 1e-4) "aucun soutien différentiel" else sub("^soutien", "un soutien", verbal_bf(z$log_bf)),
        " (BF₁₀ = ", fmt_bf(z$log_bf), if (bf < 1) paste0(" ; BF₀₁ = ", fmt_bf(-z$log_bf)), ")."),
      if ("modeles" %in% opt) paste0("Avec une probabilité a priori de ", fmt(input$p_h1, 2), " pour l’existence d’un lien, sa probabilité a posteriori est ", est(prob_h1(z$log_bf, input$p_h1)), "."),
      if ("robustesse" %in% opt) { rb <- rob(); paste0("Pour des échelles ", em("r"), " de 0,05 à 1, BF₁₀ varie de ", fmt_bf(min(rb$log_bf)), " à ", fmt_bf(max(rb$log_bf)), ".") },
      if ("oriente" %in% opt) paste0("Pour l’hypothèse orientée d’une pente positive, BF₊₀ = ", fmt_bf(z$log_bfplus), "."),
      if ("mco" %in% opt) paste0("Par les moindres carrés, ", em("b"), " = ", fmt(m$b), ", ", em("t"), "(", m$ddl, ") = ", fmt(m$t), ", ", em("p"),
        if (m$p < .001) " < 0,001" else paste(" =", fmt(m$p, 3)), ", ", em("R"), "² = ", fmt(m$R2), "."),
      if (sl > 0 && z$p_rope > .95) "Le lien peut être considéré comme pratiquement négligeable."
      else if (sl > 0 && p_gain > .95) "La pente dépasse très probablement la pente utile."
      else if (bf > 3 && p_sens > .975) paste0("Les données soutiennent l’existence d’un lien", if (sl > 0) ", sans établir que la pente dépasse la pente utile" else "", ".")
      else if (bf < 1/3) paste0("Les données soutiennent l’absence de lien", if (sl > 0) ", sans établir que la pente est pratiquement négligeable" else "", ".")
      else "Ces données ne permettent pas de trancher ; une étude plus grande serait nécessaire.")
    p(HTML(paste(ph[!vapply(ph, is.null, logical(1))], collapse = " ")))
  })

  # ---------------- Calcul ----------------
  output$calcul <- renderUI({
    s <- st(); f <- fit(); z <- res(); n <- s$n
    tx <- function(x, k = 3) gsub(",", "{,}", fmt(x, k), fixed = TRUE)
    withMathJax(tagList(
      h4("1. Le modèle"),
      p("Chaque score s’écrit y = α + β (x − x̄) + e, avec une erreur normale d’écart-type σ. La pente standardisée θ = β sₓ/σ, avec sₓ² = Sxx/n, mesure la pente en écarts-types résiduels par écart-type de x."),
      etape("$$H_0:\\ \\beta = 0 \\qquad H_1:\\ \\theta = \\frac{\\beta\\, s_x}{\\sigma} \\sim \\text{Cauchy}(0,\\ r) \\qquad p(\\alpha) \\propto 1,\\quad p(\\sigma^2) \\propto 1/\\sigma^2$$"),
      p("La loi de Cauchy s’écrit aussi comme un mélange : β | g, σ ~ N(0, g σ²/Sxx), avec g ~ inverse-gamma(1/2, n r²/2). Pour g fixé, tout se calcule avec des lois normales et de Student."),
      h4("2. Les résumés"),
      etape(HTML(paste0("n = ", n, " ; Sxx = ", fmt(s$Sxx), " ; Sxy = ", fmt(s$Sxy), " ; Syy = ", fmt(s$Syy), " ; b = Sxy/Sxx = ", fmt(s$b, 3), " ; R² = ", fmt(s$R2, 4), "."))),
      h4("3. Le facteur de Bayes"),
      p("Le facteur de Bayes ne dépend des données qu’à travers R² et n (Liang et al., 2008 ; Rouder et Morey, 2012) :"),
      etape(paste0("$$\\mathrm{BF}_{10} = \\int_0^\\infty (1 + g)^{(n-2)/2}\\,\\big(1 + g(1 - R^2)\\big)^{-(n-1)/2}\\, p(g)\\, dg = ", tx(exp(f$log_bf)), "$$")),
      h4("4. La loi a posteriori de la pente"),
      p("Pour g fixé, la pente suit une loi de Student à n − 1 degrés de liberté, centrée sur une fraction de b :"),
      etape("$$\\beta \\mid g, \\text{données} \\sim t_{n-1}\\!\\left(k\\, b,\\ \\frac{k\\, S_{yy}(1 - k R^2)}{(n-1)\\, S_{xx}}\\right), \\qquad k = \\frac{g}{1 + g}, \\qquad p(g \\mid \\text{données}) \\propto (1+g)^{(n-2)/2} \\big(1 + g(1-R^2)\\big)^{-(n-1)/2} p(g)$$"),
      p(paste0("Le facteur k = g/(1 + g) ramène la pente observée vers 0. Sa moyenne a posteriori vaut ici ", fmt(z$shrink, 3), " : la pente estimée ", fmt(z$beta, 3), " = ",
        fmt(z$shrink, 3), " × ", fmt(s$b, 3), ". Plus l’étude est informative, plus k s’approche de 1.")),
      h4("5. Savage–Dickey"),
      etape(paste0("$$\\mathrm{BF}_{10} = \\frac{p(\\theta = 0 \\mid H_1)}{p(\\theta = 0 \\mid \\text{données}, H_1)} = \\frac{", tx(f$dens0_prior), "}{", tx(f$dens0_post, 4), "}$$")),
      h4("6. Probabilités des modèles"),
      etape(paste0("$$\\frac{P(H_1 \\mid \\text{données})}{P(H_0 \\mid \\text{données})} = \\mathrm{BF}_{10} \\times \\frac{P(H_1)}{P(H_0)} \\quad\\Rightarrow\\quad P(H_1 \\mid \\text{données}) = ",
        tx(prob_h1(f$log_bf, input$p_h1)), "$$"))))
  })

  # ---------------- Activités ----------------
  output$activites <- renderUI(tagList(
    div(class = "activite", h4("1. Une pente, trois questions"),
      p("Chargez le scénario « Une pente prometteuse ». Les données soutiennent-elles (a) une pente positive, (b) une pente de plus de 1 point par heure, (c) l’existence d’un lien plutôt que son absence ?"),
      actionButton("act1", "Charger le cas"), corrige_ui("c1")),
    div(class = "activite", h4("2. Significatif, mais peu probant ?"),
      p("Même cas. Dans Analyse > Comparaison aux MCO, lisez p. Prédisez BF₁₀ avant de le lire. Comment une pente « significative » peut-elle n’apporter qu’un soutien anecdotique ?"),
      actionButton("act2", "Charger le cas"), corrige_ui("c2")),
    div(class = "activite", h4("3. Conclure à l’absence de lien"),
      p("Chargez « Aucun lien utile ? » (150 étudiants). Le test t ne rejette pas H₀. Que disent la ROPE de ±1 et BF₀₁ ?"),
      actionButton("act3", "Charger le cas"), corrige_ui("c3")),
    div(class = "activite", h4("4. Huit étudiants seulement"),
      p("Chargez « Un petit échantillon ». Prédisez la largeur de l’intervalle crédible et la valeur de BF₁₀."),
      actionButton("act4", "Charger le cas"), corrige_ui("c4")),
    div(class = "activite", h4("5. Un point qui pèse lourd"),
      p("Chargez « Un point qui pèse lourd ». Repérez l’observation la plus influente dans Diagnostics, puis excluez-la. Que deviennent la pente et BF₁₀ ?"),
      actionButton("act5", "Charger le cas"), actionButton("act5b", "Charger sans l’observation n° 25"), corrige_ui("c5")),
    div(class = "activite", h4("6. Qu’est-ce qui dépend de l’échelle r ?"),
      p("Reprenez le cas 1 avec l’échelle très large (0,707). Quels résultats changent ? Lesquels restent presque identiques ?"),
      actionButton("act6", "Charger le cas avec r = 0,707"), corrige_ui("c6")),
    div(class = "activite", h4("7. Prédire pour un étudiant"),
      p("Cas 1, x = 15 heures. Dans Analyse > Prédiction, comparez l’intervalle du score moyen et celui d’un nouvel étudiant. Lequel répond à la question d’un étudiant qui veut savoir quel score il obtiendra ?"),
      actionButton("act7", "Charger le cas, x = 15"), corrige_ui("c7")),
    div(class = "activite", h4("8. Beaucoup d’études sans lien"),
      p("Dans Simulations > Répéter l’étude, simulez 1 000 études avec β = 0, σ = 10, écart-type de x = 3, n = 30, graine 2026. Quelle proportion de p < 0,05 ? Et de BF₁₀ < 1/3 ? Recommencez avec n = 150."),
      actionButton("act8", "Régler la simulation"), corrige_ui("c8")),
    div(class = "activite", h4("9. Combien d’étudiants ?"),
      p("Dans Simulations > Planifier l’effectif, prévoyez une pente de 1,5 (σ = 10, écart-type de x = 3, donc θ = 0,45), critère k = 6, n maximal 200, 500 études, graine 2026. Combien de participants pour BF₁₀ > 6 dans 80 % des études ? Pour une puissance de 80 % ?"),
      actionButton("act9", "Régler la planification"), corrige_ui("c9")),
    div(class = "activite", h4("10. Regarder les données trop souvent"),
      p("Dans Simulations > Au fil des participants, suivez une étude sans lien (β = 0) jusqu’à 200 participants, graine 2026. La valeur p passe-t-elle sous 0,05 en cours de route ? Que fait BF₁₀ ?"),
      actionButton("act10", "Régler le suivi"), corrige_ui("c10"))
  ))
  aller <- function(o, s = NULL) { updateTabsetPanel(session, "onglet", selected = o)
    if (o == "analyse") updateTabsetPanel(session, "sous_analyse", selected = s) else if (o == "simulations") updateTabsetPanel(session, "sous_sim", selected = s) }
  observeEvent(input$act1, { charger("modeste"); aller("analyse", "resultats") })
  observeEvent(input$act2, { charger("modeste"); aller("analyse", "mco") })
  observeEvent(input$act3, { charger("nulle"); aller("analyse", "resultats") })
  observeEvent(input$act4, { charger("petit"); aller("analyse", "resultats") })
  observeEvent(input$act5, { charger("influent"); aller("diagnostics") })
  observeEvent(input$act5b, { charger("influent", exclure = "25"); aller("diagnostics") })
  observeEvent(input$act6, { charger("modeste", r = sqrt(2) / 2); aller("analyse", "resultats") })
  observeEvent(input$act7, { charger("modeste"); updateNumericInput(session, "x0", value = 15); aller("analyse", "prediction") })
  observeEvent(input$act8, { updateSelectInput(session, "r_choix", selected = unname(ECHELLES_R[1]))
    updateNumericInput(session, "rep_beta", value = 0); updateNumericInput(session, "rep_sigma", value = 10); updateNumericInput(session, "rep_sx", value = 3)
    updateNumericInput(session, "rep_n", value = 30); updateSelectInput(session, "rep_nb", selected = 1000); updateNumericInput(session, "rep_graine", value = 2026)
    aller("simulations", "repeter") })
  observeEvent(input$act9, { updateSelectInput(session, "r_choix", selected = unname(ECHELLES_R[1]))
    updateNumericInput(session, "pl_beta", value = 1.5); updateNumericInput(session, "pl_sigma", value = 10); updateNumericInput(session, "pl_sx", value = 3)
    updateSelectInput(session, "pl_k", selected = 6); updateNumericInput(session, "pl_nmax", value = 200); updateSelectInput(session, "pl_nb", selected = 500)
    updateNumericInput(session, "pl_graine", value = 2026); updateSliderInput(session, "pl_cible", value = 0.8); aller("simulations", "planifier") })
  observeEvent(input$act10, { updateSelectInput(session, "r_choix", selected = unname(ECHELLES_R[1]))
    updateNumericInput(session, "seq_beta", value = 0); updateNumericInput(session, "seq_sigma", value = 10); updateNumericInput(session, "seq_sx", value = 3)
    updateNumericInput(session, "seq_nmax", value = 200); updateNumericInput(session, "seq_graine", value = 2026); aller("simulations", "suivre") })

  output$c1 <- renderUI({ k <- corrige("c1")
    tagList(p(paste0("Sous H₁ : P(β > 0) = ", pct(k$z$p_pos), " ; P(β > 1) = ", pct(k$z$p_util), ". BF₁₀ = ", fmt_bf(k$z$log_bf), " (", verbal_bf(k$z$log_bf), ").")),
      p("(a) est bien soutenu, (b) ne l’est pas, (c) à peine : BF₁₀ est proche de 2. Les deux probabilités supposent H₁ ; le facteur de Bayes compare H₁ à H₀."))
  })
  output$c2 <- renderUI({ k <- corrige("c1")
    p(paste0("p = ", fmt(k$m$p, 3), " < 0,05, mais BF₁₀ = ", fmt_bf(k$z$log_bf), ". La valeur p mesure la surprise des données si β = 0 ; le facteur de Bayes compare cette surprise à ce que prédit H₁. ",
      "Avec 30 observations, une pente juste « significative » est presque aussi bien prédite par H₀ que par H₁ : p ≈ 0,03 correspond souvent à un soutien anecdotique."))
  })
  output$c3 <- renderUI({ k <- corrige("c3")
    p(paste0("p = ", fmt(k$m$p, 3), " : pas de rejet, ce qui ne prouve rien. Mais P(ROPE ±1)", egal(k$z$p_rope), " et BF₀₁ = ", fmt_bf(-k$z$log_bf),
      " : la pente est pratiquement négligeable, et les données soutiennent modérément l’absence de lien."))
  })
  output$c4 <- renderUI({ k <- corrige("c4")
    p(paste0("Intervalle crédible ", intervalle(k$z$ic), " : il va d’une pente négative à une pente de plusieurs points par heure. BF₁₀ = ", fmt_bf(k$z$log_bf),
      " : les données ne départagent pas les modèles. Avec 8 observations, la bonne conclusion est « on ne sait pas encore »."))
  })
  output$c5 <- renderUI({ k <- corrige("c5")
    tagList(p(paste0("Avec tous les étudiants : pente ", fmt(k$a$beta, 2), ", BF₁₀ = ", fmt_bf(k$a$log_bf), ". L’observation n° 25 (22 heures, score 98) a un levier très élevé et la plus grande distance de Cook.")),
      p(paste0("Sans elle : pente ", fmt(k$b$beta, 2), ", BF₁₀ = ", fmt_bf(k$b$log_bf), ". Un seul étudiant crée l’impression d’un lien. On ne l’exclut pas pour autant sans raison : on rapporte les deux analyses et on explique.")))
  })
  output$c6 <- renderUI({ k <- corrige("c6")
    tagList(p(paste0("r = 0,354 : pente ", fmt(k$a$beta, 3), ", P(β > 1) = ", pct(k$a$p_util), ", BF₁₀ = ", fmt_bf(k$a$log_bf), ". r = 0,707 : pente ", fmt(k$b$beta, 3),
        ", P(β > 1) = ", pct(k$b$p_util), ", BF₁₀ = ", fmt_bf(k$b$log_bf), ".")),
      p("L’estimation change à peine : les données dominent. Le facteur de Bayes, lui, diminue : un a priori qui attend de grandes pentes est moins bien soutenu par une pente modeste."))
  })
  output$c7 <- renderUI({ k <- corrige("c7")
    p(paste0("Score moyen prévu à 15 heures : ", fmt(k$moy), ", intervalle ", intervalle(k$ic_m), ". Pour un nouvel étudiant : ", intervalle(k$ic_p),
      ". L’étudiant veut le second : son propre score varie autour de la moyenne avec l’écart-type σ, bien plus que la moyenne elle-même n’est incertaine."))
  })
  output$c8 <- renderUI({ k <- corrige("c8"); a <- k$a; b <- k$b
    tagList(p(paste0("n = 30 : p < 0,05 dans ", pct(mean(a[, "p"] < .05)), " des études (environ 5 %, comme prévu) ; BF₁₀ > 3 dans ", pct(mean(exp(a[, "log_bf"]) > 3)),
        " ; BF₁₀ < 1/3 dans ", pct(mean(exp(a[, "log_bf"]) < 1/3)), ". Même une corrélation observée nulle ne donne que BF₁₀ = ", fmt(exp(k$min30), 2),
        " : avec 30 observations, H₀ ne peut recevoir qu’un soutien anecdotique.")),
      p(paste0("n = 150 : p < 0,05 dans ", pct(mean(b[, "p"] < .05)), " des études, toujours environ 5 % ; BF₁₀ < 1/3 dans ", pct(mean(exp(b[, "log_bf"]) < 1/3)),
        ". Le facteur de Bayes accumule des preuves en faveur de H₀ quand n augmente ; la valeur p ne le peut pas.")))
  })
  output$c9 <- renderUI({ tb <- corrige("c9")
    n1 <- premier_n(tb, "h1", .8); np <- premier_n(tb, "puissance", .8); n0 <- premier_n(tb, "h0", .8)
    p(paste0("BF₁₀ > 6 dans 80 % des études : ", if (is.na(n1)) "pas avant n = 200" else paste("environ", n1, "participants"),
      " ; puissance de 80 % : ", if (is.na(np)) "pas avant n = 200" else paste("environ", np), ". BF₁₀ < 1/6 si β = 0 : ",
      if (is.na(n0)) paste0("pas avant n = 200 (à n = 200, ", pct(tail(tb$h0, 1)), ")") else paste("environ", n0), ". Soutenir l’absence de lien exige beaucoup plus de données."))
  })
  output$c10 <- renderUI({ k <- corrige("c10"); np <- k$n[which(k$p < .05)[1]]; nh1 <- k$n[which(exp(k$log_bf) > 3)[1]]
    p(paste0(if (is.na(np)) "Dans cette étude, p ne passe jamais sous 0,05. " else paste0("p passe sous 0,05 à n = ", np, " alors que β = 0. "),
      if (is.na(nh1)) "BF₁₀ ne dépasse jamais 3. " else paste0("BF₁₀ dépasse brièvement 3 (n = ", nh1, "). "),
      "À n = 200, BF₁₀ = ", fmt_bf(tail(k$log_bf, 1)), " : le facteur de Bayes tend vers H₀ à mesure que les données s’accumulent, alors que p continue d’errer entre 0 et 1."))
  })
}

# Corrigés : calculés une fois par processus R
cache_corriges <- new.env()
corrige <- function(id) {
  if (!is.null(cache_corriges[[id]])) return(cache_corriges[[id]])
  cs <- function(k, r = R_DEFAUT, sans = NULL) { c <- scenarios[[k]]; x <- c$x; y <- c$y; if (!is.null(sans)) { x <- x[-sans]; y <- y[-sans] }
    s <- statistiques(resumer(x, y)); f <- ajuster(s, r); list(z = resultats(f, c$seuil), m = mco(s), f = f) }
  val <- switch(id,
    c1 = cs("modeste"), c3 = cs("nulle"), c4 = cs("petit"),
    c5 = list(a = cs("influent")$z, b = cs("influent", sans = 25)$z),
    c6 = list(a = cs("modeste")$z, b = cs("modeste", sqrt(2) / 2)$z),
    c7 = { f <- cs("modeste")$f; m <- mel_moyenne_x(f, 15); list(moy = mel_moy(m), ic_m = mel_quant(m, c(.025, .975)), ic_p = mel_quant(mel_prediction_x(f, 15), c(.025, .975))) },
    c8 = list(a = repeter_etudes(1000, 30, 0, 10, 3, R_DEFAUT, 2026), b = repeter_etudes(1000, 150, 0, 10, 3, R_DEFAUT, 2026), min30 = log_bf_reg(0, 30, R_DEFAUT)),
    c9 = planifier(unique(round(seq(10, 200, length.out = 12))), 1.5, 10, 3, R_DEFAUT, 6, 500L, 2026),
    c10 = suivre_etude(200, 0, 10, 3, R_DEFAUT, 2026))
  assign(id, val, envir = cache_corriges); val
}

shinyApp(ui, server)
