# Chargement et export du jeu de données SynthDiabetes2 -----------------------
# À lancer depuis la racine du projet : source("data/01_load_dataset.R")

if (!requireNamespace("mlbench", quietly = TRUE) ||
    packageVersion("mlbench") < "2.1.11") {
  stop("mlbench >= 2.1-11 est requis : install.packages(\"mlbench\")")
}

data("SynthDiabetes2", package = "mlbench")
stopifnot(identical(dim(SynthDiabetes2), c(768L, 9L)))

dir.create("data", showWarnings = FALSE)
write.csv(SynthDiabetes2, "data/SynthDiabetes2.csv", row.names = FALSE)
message("Export terminé : data/SynthDiabetes2.csv (768 x 9)")
