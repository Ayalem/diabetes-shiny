# Application Shiny : classification du diabète -----------------------------------
# Aya Lemzouri | SDBDIA3A | Lancement : shiny::runApp()

library(shiny)
library(bslib)
library(ggplot2)
library(DT)
library(workflows)
library(parsnip)
library(recipes)
library(ranger)

source("R/helpers.R", encoding = "UTF-8")

if (!file.exists("models/final_workflow.rds")) {
  stop("Modèle introuvable : lancez d'abord source(\"train_model.R\") depuis la racine du projet.")
}

# Artefacts produits par train_model.R ----------------------------------------------
modele     <- readRDS("models/final_workflow.rds")
donnees    <- read.csv("data/SynthDiabetes2_used.csv")
pred_test  <- read.csv("models/test_predictions.csv")
pred_cv    <- read.csv("models/cv_predictions.csv")
mesures    <- read.csv("models/test_metrics.csv")
classement <- read.csv("models/candidate_ranking.csv", encoding = "UTF-8")
audit      <- read.csv("models/data_dictionary_audit.csv")

VARS     <- names(LIBELLES)
MEDIANES <- vapply(donnees[VARS], median, numeric(1), na.rm = TRUE)
BORNES   <- list(pregnant = c(0, 20, 1), glucose = c(40, 250, 1), pressure = c(20, 140, 1),
                 triceps = c(5, 100, 1), insulin = c(10, 900, 1), mass = c(15, 70, 0.1),
                 pedigree = c(0.05, 2.5, 0.01), age = c(21, 90, 1))

mesure <- function(nom) mesures$.estimate[mesures$.metric == nom]
proba_pos <- function(d) predict(modele, d, type = "prob")$.pred_pos

champ <- function(v) {
  numericInput(v, paste0(LIBELLES[[v]], " (", UNITES[[v]], ")"),
               value = round(MEDIANES[[v]], 2),
               min = BORNES[[v]][1], max = BORNES[[v]][2], step = BORNES[[v]][3])
}

bloc_mesures <- function(...) {
  x <- list(...)
  div(class = "mesures", lapply(names(x), \(n) div(tags$span(n), tags$b(x[[n]]))))
}

# Interface ------------------------------------------------------------------------
ui <- page_navbar(
  title = "Classification du diabète",
  window_title = "Classification du diabète | Aya Lemzouri",
  lang = "fr",
  theme = bs_theme(version = 5, primary = "#CF4F1F", fg = ENCRE, bg = "#FFFFFF",
                   base_font = font_collection("Fira Sans", "system-ui", "sans-serif")),
  navbar_options = navbar_options(bg = ENCRE, theme = "dark"),
  header = tags$head(tags$link(rel = "stylesheet", href = "style.css")),

  nav_panel(
    "Prédiction",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 330, open = "always",
        layout_columns(col_widths = 6, gap = "0.6rem", !!!lapply(VARS, champ)),
        helpText("Mesure non disponible ? Laissez le champ vide, elle sera imputée par la médiane."),
        actionButton("predire", "Lancer la prédiction", class = "btn-primary"),
        actionButton("exemple", "Charger un profil au hasard", class = "btn-outline-secondary"),
        sliderInput("seuil", "Seuil de décision", 0.05, 0.95, 0.50, 0.01, sep = "", ticks = FALSE)
      ),
      card(card_body(uiOutput("verdict"), plotOutput("position", height = 210))),
      layout_columns(
        col_widths = breakpoints(sm = 12, xl = c(6, 6)),
        card(card_header("Ce qui fait bouger la probabilité"),
             plotOutput("contributions", height = 330),
             card_footer("Variation de la probabilité quand chaque mesure passe de la médiane à la valeur saisie.")),
        card(card_header("Le profil face aux deux classes"),
             plotOutput("profil", height = 330),
             card_footer("Trait noir : valeur saisie. Boîtes : moitié centrale de chaque classe."))
      )
    )
  ),

  nav_panel(
    "Évaluation",
    div(class = "container-fluid py-2",
      card(card_header(paste0("Performances sur le jeu de test (", nrow(pred_test), " observations, seuil 0,50)")),
           bloc_mesures(
             "ROC-AUC" = fr(mesure("roc_auc")), "PR-AUC" = fr(mesure("pr_auc")),
             "Exactitude" = fr(mesure("accuracy")), "Sensibilité" = fr(mesure("sensitivity")),
             "Spécificité" = fr(mesure("specificity")), "Précision" = fr(mesure("precision")),
             "Score F1" = fr(mesure("f_meas")), "Score de Brier" = fr(mesure("brier_class")))),
      card(
        card_header("Simulateur de seuil"),
        layout_columns(
          col_widths = breakpoints(sm = 12, lg = c(4, 8)),
          div(
            sliderInput("ratio", "Poids d'un cas manqué par rapport à une fausse alerte", 1, 10, 2, 1, ticks = FALSE),
            actionButton("appliquer", "Appliquer le seuil conseillé", class = "btn-primary mb-3"),
            sliderInput("seuil_eval", "Seuil de décision", 0.05, 0.95, 0.50, 0.01, sep = "", ticks = FALSE),
            uiOutput("conseil")),
          plotOutput("cout", height = 290)),
        layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
                       uiOutput("confusion"), uiOutput("mesures_seuil"))),
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(5, 7)),
        card(card_header("Courbe ROC"), plotOutput("roc", height = 400)),
        card(card_header("Prédictions sur le jeu de test"), DTOutput("table_test")))
    )
  ),

  nav_panel(
    "Modèle et données",
    div(class = "container-fluid py-2",
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(6, 6)),
        card(card_header("Classement des modèles candidats"),
             plotOutput("classement", height = 300),
             card_footer("ROC-AUC moyen en validation croisée à 5 plis, plus ou moins une erreur type.")),
        card(card_header("Fiche du modèle"), card_body(uiOutput("fiche")))),
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(6, 6)),
        card(card_header("Dictionnaire des variables"), DTOutput("dictionnaire")),
        card(card_header("Origine des données"),
             card_body(
               p("Le modèle est entraîné sur ", tags$code("SynthDiabetes2"), " du package ", tags$code("mlbench"),
                 " : 768 observations synthétiques qui reproduisent la structure du jeu historique Pima. ",
                 "Aucune ligne ne correspond à une personne réelle."),
               p("Cadre d'utilisation : démonstration pédagogique de machine learning, distincte d'un dispositif médical."),
               tags$a(href = "https://cran.r-universe.dev/mlbench/doc/manual.html", target = "_blank",
                      "Documentation du package mlbench"))))
    )
  ),
  nav_spacer(),
  nav_item(tags$span(class = "navbar-text", "Aya Lemzouri, SDBDIA3A"))
)

# Serveur ---------------------------------------------------------------------------
server <- function(input, output, session) {

  observeEvent(input$exemple, {
    ligne <- donnees[sample(nrow(donnees), 1), VARS]
    for (v in VARS) updateNumericInput(session, v, value = if (is.na(ligne[[v]])) NA else ligne[[v]])
  })

  # Les deux curseurs de seuil restent synchronisés
  observeEvent(input$seuil, updateSliderInput(session, "seuil_eval", value = input$seuil), ignoreInit = TRUE)
  observeEvent(input$seuil_eval, updateSliderInput(session, "seuil", value = input$seuil_eval), ignoreInit = TRUE)

  # Prédiction : recalculée uniquement au clic (et une fois à l'ouverture)
  resultat <- eventReactive(input$predire, {
    profil <- as.data.frame(lapply(setNames(VARS, VARS), \(v) {
      x <- input[[v]]
      if (is.null(x)) NA_real_ else as.numeric(x)
    }))
    hors <- VARS[vapply(VARS, \(v) {
      !is.na(profil[[v]]) && (profil[[v]] < BORNES[[v]][1] || profil[[v]] > BORNES[[v]][2])
    }, logical(1))]
    validate(need(length(hors) == 0, paste0(
      "Valeur à ajuster : ",
      paste0(LIBELLES[hors], " (", vapply(hors, \(v) fr(BORNES[[v]][1], if (v == "pedigree") 2 else 0), ""), " à ",
             vapply(hors, \(v) fr(BORNES[[v]][2], if (v == "pedigree") 1 else 0), ""), ")", collapse = ", "))))

    p <- proba_pos(profil)
    # Effet d'une variable : écart quand on la ramène à sa médiane
    variantes <- profil[rep(1, length(VARS)), ]
    for (i in seq_along(VARS)) variantes[i, i] <- MEDIANES[[i]]
    list(profil = profil, p = p, effet = setNames(p - proba_pos(variantes), VARS))
  }, ignoreNULL = FALSE)

  output$verdict <- renderUI({
    r <- resultat()
    positif <- r$p >= input$seuil
    classe <- if (positif) "pos" else "neg"
    div(class = "verdict",
        span(class = "proba", style = paste0("color:", COULEURS[[classe]]), pct(r$p, 0)),
        div(div(class = "classe", paste("Classe prédite :", LIBELLES_CLASSE[[classe]])),
            div(class = "detail", paste0(
              "Probabilité ", if (positif) "au-dessus" else "en dessous", " du seuil de ", fr(input$seuil, 2),
              ", plus élevée que celle de ", pct(mean(pred_test$.pred_pos < r$p), 0), " du jeu de test."))))
  })

  output$position <- renderPlot({
    r <- resultat()
    d <- transform(pred_test, nom = LIBELLES_CLASSE[verite])
    set.seed(1)
    ggplot(d, aes(.pred_pos, nom, colour = verite)) +
      geom_vline(xintercept = input$seuil, linetype = "dashed", colour = GRIS) +
      annotate("text", x = input$seuil, y = 2.62, label = paste("seuil", fr(input$seuil, 2)),
               hjust = -0.1, colour = GRIS, size = 4.2) +
      geom_point(position = position_jitter(height = 0.17, width = 0), size = 2.6, alpha = 0.55) +
      geom_vline(xintercept = r$p, colour = ENCRE, linewidth = 1.3) +
      annotate("text", x = r$p, y = 0.42, label = "profil saisi", fontface = "bold",
               hjust = if (r$p > 0.8) 1.1 else -0.1, colour = ENCRE, size = 4.4) +
      scale_colour_manual(values = COULEURS, guide = "none") +
      scale_x_continuous(limits = c(0, 1), labels = \(x) paste(100 * x, "%"), expand = expansion(mult = c(0.01, 0.04))) +
      scale_y_discrete(expand = expansion(add = c(0.7, 0.75))) +
      labs(x = "Probabilité prédite, jeu de test", y = NULL) +
      theme_projet(14)
  }, res = 88)

  output$contributions <- renderPlot({
    e <- resultat()$effet
    d <- data.frame(nom = factor(LIBELLES[names(e)], levels = LIBELLES[names(sort(abs(e)))]),
                    effet = 100 * e, sens = ifelse(e >= 0, "pos", "neg"))
    lim <- max(8, 1.7 * max(abs(d$effet)))
    ggplot(d, aes(effet, nom, fill = sens)) +
      geom_col(width = 0.6) +
      geom_vline(xintercept = 0, colour = ENCRE, linewidth = 0.4) +
      geom_text(aes(label = ifelse(abs(effet) < 0.05, "0", sub("-", "\u2212", sprintf("%s%s", ifelse(effet > 0, "+", ""), fr(effet, 1)))),
                    hjust = ifelse(effet >= 0, -0.15, 1.15)), colour = ENCRE, size = 4.4) +
      scale_fill_manual(values = COULEURS, guide = "none") +
      scale_x_continuous(limits = c(-lim, lim)) +
      labs(x = "Points de probabilité", y = NULL) + theme_projet(14)
  }, res = 88)

  output$profil <- renderPlot({
    x <- resultat()$profil
    ordre <- function(v, val) ecdf(donnees[[v]])(val)
    boites <- do.call(rbind, lapply(VARS, \(v) do.call(rbind, lapply(c("neg", "pos"), \(k) {
      q <- quantile(donnees[[v]][donnees$diabetes == k], c(.25, .75), na.rm = TRUE)
      data.frame(v = v, classe = k, bas = ordre(v, q[[1]]), haut = ordre(v, q[[2]]))
    }))))
    boites$y <- match(boites$v, rev(VARS)) + ifelse(boites$classe == "pos", 0.17, -0.17)
    pt <- data.frame(y = match(VARS, rev(VARS)), val = vapply(VARS, \(v) ordre(v, x[[v]]), numeric(1)))
    pt <- pt[!is.na(pt$val), ]
    ggplot(boites) +
      geom_rect(aes(xmin = bas, xmax = haut, ymin = y - 0.14, ymax = y + 0.14, fill = classe)) +
      geom_segment(data = pt, aes(x = val, xend = val, y = y - 0.4, yend = y + 0.4), colour = ENCRE, linewidth = 1.4) +
      scale_fill_manual(values = COULEURS, labels = LIBELLES_CLASSE) +
      scale_y_continuous(breaks = seq_along(VARS), labels = LIBELLES[rev(VARS)]) +
      scale_x_continuous(limits = c(0, 1), breaks = c(0, .5, 1), labels = c("min.", "médiane", "max.")) +
      labs(x = "Rang dans les données", y = NULL) + theme_projet(14) +
      theme(panel.grid.major.y = element_blank(), legend.key.size = grid::unit(0.9, "lines"))
  }, res = 88)

  # Évaluation -----------------------------------------------------------------------
  cout <- reactive(courbe_cout(pred_cv$verite, pred_cv$.pred_pos, input$ratio))
  conseille <- reactive(seuil_optimal(pred_cv$verite, pred_cv$.pred_pos, input$ratio))
  observeEvent(input$appliquer, updateSliderInput(session, "seuil_eval", value = conseille()))
  m_seuil <- reactive(metriques_seuil(pred_test$verite, pred_test$.pred_pos, input$seuil_eval))

  output$conseil <- renderUI(p("Seuil conseillé pour ce poids : ", tags$b(fr(conseille(), 2))))

  output$cout <- renderPlot({
    d <- cout(); s <- conseille()
    ggplot(d, aes(seuil, cout)) +
      geom_line(colour = COULEURS[["pos"]], linewidth = 1.1) +
      geom_vline(xintercept = input$seuil_eval, linetype = "dashed", colour = GRIS) +
      geom_point(data = d[which.min(abs(d$seuil - s)), ], size = 4.5, colour = ENCRE) +
      geom_text(data = d[which.min(abs(d$seuil - s)), ], aes(label = paste("minimum :", fr(s, 2))),
                vjust = 2.1, colour = ENCRE, size = 4.4, fontface = "bold") +
      scale_x_continuous(breaks = seq(0.1, 0.9, 0.2), labels = \(x) fr(x, 1)) +
      scale_y_continuous(labels = \(x) fr(x, 1), expand = expansion(mult = c(0.22, 0.05))) +
      labs(x = "Seuil de décision (tirets : seuil actuel)", y = "Coût moyen par personne",
           subtitle = "Calculé sur les prédictions de validation croisée") + theme_projet(14)
  }, res = 88)

  output$confusion <- renderUI({
    m <- m_seuil()
    cellule <- function(n, txt, ok) tags$td(class = if (ok) "ok", n, tags$small(txt))
    tags$table(class = "confusion",
      tags$tr(tags$th(), tags$th("Prédit : diabète"), tags$th("Prédit : sans diabète")),
      tags$tr(tags$th("Réel : diabète"), cellule(m$VP, "cas repérés", TRUE), cellule(m$FN, "cas manqués", FALSE)),
      tags$tr(tags$th("Réel : sans diabète"), cellule(m$FP, "fausses alertes", FALSE), cellule(m$VN, "bien écartés", TRUE)))
  })

  output$mesures_seuil <- renderUI({
    m <- m_seuil()
    f <- \(x) if (is.na(x)) "n. d." else pct(x)
    div(p(class = "mb-2", paste0("Sur le jeu de test, au seuil ", fr(m$seuil, 2))),
        bloc_mesures("Sensibilité" = f(m$sensibilite), "Spécificité" = f(m$specificite),
                     "Précision" = f(m$precision), "Exactitude" = f(m$exactitude), "Score F1" = fr(m$f1)))
  })

  output$roc <- renderPlot({
    s <- sort(unique(c(0, pred_test$.pred_pos, 1.01)), decreasing = TRUE)
    d <- do.call(rbind, lapply(s, metriques_seuil, verite = pred_test$verite, proba = pred_test$.pred_pos))
    m <- m_seuil()
    ggplot(d, aes(1 - specificite, sensibilite)) +
      geom_abline(linetype = "dashed", colour = "#9CA3AF") +
      geom_path(colour = COULEURS[["pos"]], linewidth = 1.1) +
      geom_point(data = m, size = 4.5, colour = ENCRE) +
      annotate("text", x = 0.98, y = 0.08, hjust = 1, size = 4.6, colour = ENCRE,
               label = paste0("AUC = ", fr(mesure("roc_auc")), "\npoint : seuil ", fr(m$seuil, 2))) +
      coord_equal() + labs(x = "1 - spécificité", y = "Sensibilité") + theme_projet(14)
  }, res = 88)

  fr_dt <- list(search = "Rechercher :", info = "_START_ à _END_ sur _TOTAL_", infoEmpty = "Aucune ligne",
                infoFiltered = "(filtré parmi _MAX_)", zeroRecords = "Aucun résultat",
                paginate = list(previous = "Précédent", `next` = "Suivant"))

  output$table_test <- renderDT({
    d <- data.frame(Observation = pred_test$id, `Classe réelle` = LIBELLES_CLASSE[pred_test$verite],
                    Probabilité = pred_test$.pred_pos,
                    `Classe prédite` = LIBELLES_CLASSE[ifelse(pred_test$.pred_pos >= input$seuil_eval, "pos", "neg")],
                    check.names = FALSE)
    datatable(d, rownames = FALSE, options = list(pageLength = 8, dom = "ftip", language = fr_dt)) |>
      formatPercentage("Probabilité", 1, dec.mark = ",")
  })

  # Modèle et données ----------------------------------------------------------------
  output$classement <- renderPlot({
    d <- transform(classement, nom = reorder(nom, roc_auc), retenu = rang == 1)
    ggplot(d, aes(roc_auc, nom, colour = retenu)) +
      geom_errorbar(aes(xmin = roc_auc - erreur_type, xmax = roc_auc + erreur_type), orientation = "y", width = 0, linewidth = 1) +
      geom_point(size = 4) +
      geom_text(aes(label = fr(roc_auc)), vjust = -1, colour = ENCRE, size = 4.2) +
      scale_colour_manual(values = c(`FALSE` = GRIS, `TRUE` = COULEURS[["pos"]]), guide = "none") +
      scale_x_continuous(labels = \(x) fr(x, 2)) + scale_y_discrete(expand = expansion(add = c(0.5, 0.9))) +
      labs(x = "ROC-AUC", y = NULL) + theme_projet(14)
  }, res = 88)

  output$fiche <- renderUI({
    a <- extract_spec_parsnip(modele)$args
    val <- \(x) format(rlang::eval_tidy(x))
    tags$dl(class = "fiche",
      tags$dt("Modèle retenu"), tags$dd(classement$nom[1]),
      tags$dt("Hyperparamètres"), tags$dd(paste0("mtry = ", val(a$mtry), ", min_n = ", val(a$min_n), ", ", val(a$trees), " arbres")),
      tags$dt("Critère de choix"), tags$dd("ROC-AUC moyen le plus élevé en validation croisée"),
      tags$dt("Prétraitement"), tags$dd("Imputation par la médiane, retrait des variances nulles, normalisation"),
      tags$dt("Partition"), tags$dd(paste0(768 - nrow(pred_test), " observations d'entraînement, ", nrow(pred_test), " de test, stratifiées")),
      tags$dt("Graine"), tags$dd("2026"))
  })

  output$dictionnaire <- renderDT({
    a <- audit[match(VARS, audit$variable), ]
    datatable(data.frame(Variable = a$variable, Signification = LIBELLES[VARS], Unité = UNITES[VARS],
                         `Manquants (%)` = a$pct_manquants, check.names = FALSE),
              rownames = FALSE, options = list(dom = "t", pageLength = 8, ordering = FALSE)) |>
      formatRound("Manquants (%)", 1, dec.mark = ",")
  })
}

shinyApp(ui, server)
