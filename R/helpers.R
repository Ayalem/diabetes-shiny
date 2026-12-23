# Fonctions communes au rapport, à l'entraînement et à l'application ----------

COULEURS <- c(pos = "#CF4F1F", neg = "#0B82B0")
ENCRE    <- "#14213D"
GRIS     <- "#6B7280"

LIBELLES_CLASSE <- c(pos = "Diabète", neg = "Sans diabète")

LIBELLES <- c(
  pregnant = "Grossesses",
  glucose  = "Glucose",
  pressure = "Pression diastolique",
  triceps  = "Pli du triceps",
  insulin  = "Insuline à 2 h",
  mass     = "IMC",
  pedigree = "Indice d'hérédité",
  age      = "Âge"
)

UNITES <- c(
  pregnant = "nombre", glucose = "mg/dL", pressure = "mm Hg", triceps = "mm",
  insulin = "µU/mL", mass = "kg/m²", pedigree = "score", age = "années"
)

LIBELLES_MODELES <- c(
  logit = "Régression logistique", arbre = "Arbre de décision",
  rf = "Random Forest", svm = "SVM-RBF", xgb = "XGBoost",
  rf_opt = "Random Forest optimisé", xgb_opt = "XGBoost optimisé"
)

# Nombre au format français : 0.8123 -> "0,812"
fr <- function(x, d = 3) formatC(x, format = "f", digits = d, decimal.mark = ",")
pct <- function(x, d = 1) paste0(fr(100 * x, d), " %")

theme_projet <- function(base = 11) {
  ggplot2::theme_minimal(base_size = base) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = ENCRE),
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.1)),
      plot.subtitle = ggplot2::element_text(colour = GRIS),
      plot.title.position = "plot",
      strip.text = ggplot2::element_text(face = "bold", hjust = 0),
      axis.text = ggplot2::element_text(colour = GRIS),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#E5E7EB", linewidth = 0.3),
      legend.position = "top", legend.justification = "left",
      legend.title = ggplot2::element_blank()
    )
}

# Matrice de confusion et métriques pour un seuil donné ------------------------
metriques_seuil <- function(verite, proba, seuil = 0.5) {
  predit <- proba >= seuil
  reel   <- verite == "pos"
  VP <- sum(predit & reel);  FP <- sum(predit & !reel)
  FN <- sum(!predit & reel); VN <- sum(!predit & !reel)
  precision   <- if (VP + FP > 0) VP / (VP + FP) else NA_real_
  sensibilite <- VP / (VP + FN)
  data.frame(
    seuil = seuil, VP = VP, FP = FP, FN = FN, VN = VN,
    exactitude = (VP + VN) / length(reel),
    sensibilite = sensibilite,
    specificite = VN / (VN + FP),
    precision = precision,
    f1 = 2 * VP / (2 * VP + FP + FN)
  )
}

# Coût moyen par personne : un cas manqué pèse `ratio` fois une fausse alerte --
courbe_cout <- function(verite, proba, ratio, seuils = seq(0.05, 0.95, 0.01)) {
  m <- do.call(rbind, lapply(seuils, metriques_seuil, verite = verite, proba = proba))
  m$ratio <- ratio
  m$cout  <- (ratio * m$FN + m$FP) / length(verite)
  m
}

seuil_optimal <- function(verite, proba, ratio) {
  cc <- courbe_cout(verite, proba, ratio)
  # En cas d'égalité, on retient le milieu des seuils ex aequo
  round(median(cc$seuil[cc$cout == min(cc$cout)]), 2)
}
