# Critère 7 : Vérification de la cohérence stricte entre Python direct et R Shiny (reticulate)

suppressPackageStartupMessages({
  library(jsonlite)
})

# Résoudre la racine du projet indépendamment du répertoire courant
locate_root <- function() {
  if (file.exists("global.R") && file.exists("app.R")) {
    return(normalizePath(getwd(), winslash = "/", mustWork = TRUE))
  }
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- args[grepl("^--file=", args)]
  if (length(file_arg) > 0) {
    script_path <- sub("^--file=", "", file_arg[1])
    cand <- dirname(dirname(normalizePath(script_path, winslash = "/", mustWork = TRUE)))
    if (file.exists(file.path(cand, "global.R"))) {
      return(cand)
    }
  }
  stop("Impossible de localiser la racine du projet contenant global.R")
}

project_root <- locate_root()
old_wd <- getwd()
setwd(project_root)
on.exit(setwd(old_wd), add = TRUE)

source(file.path(project_root, "global.R"), encoding = "UTF-8")

# Jeu de données de test explicite
test_items <- data.frame(
  nom = c("Livre", "Ordinateur", "Appareil photo", "Bouteille d'eau", "Veste", "Trousse de secours"),
  poids = c(2, 5, 3, 2, 4, 1),
  valeur = c(6, 10, 8, 4, 7, 5),
  stringsAsFactors = FALSE
)
test_capacity <- 15

# 1. Exécution via R + reticulate (exactement comme dans R/mod_solver.R et R/mod_comparison.R)
algo_keys <- vapply(get_algorithms_catalog(), function(x) as.character(x$key), character(1))
stopifnot(length(algo_keys) == 7)

r_results <- list()
for (key in algo_keys) {
  res <- run_algorithm(test_items, test_capacity, key)
  sel_df <- py_records_to_df(
    res$selected_items,
    schema = c(nom = "character", poids = "numeric", valeur = "numeric", ratio = "numeric")
  )
  r_results[[key]] <- list(
    total_value = as.numeric(res$total_value),
    total_weight = as.numeric(res$total_weight),
    selected_items = lapply(seq_len(nrow(sel_df)), function(i) {
      list(
        nom = as.character(sel_df$nom[i]),
        poids = as.numeric(sel_df$poids[i]),
        valeur = as.numeric(sel_df$valeur[i])
      )
    })
  )
}

r_comp <- compare_all_algorithms(test_items, test_capacity)
r_comp_df <- py_records_to_df(
  r_comp$results,
  schema = c(
    algorithm = "character",
    total_value = "numeric",
    total_weight = "numeric",
    optimality_rate_pct = "numeric",
    gap_vs_exact_pct = "numeric"
  )
)

# 2. Exécution directe côté Python pur (processus Python indépendant sur le même JSON)
py_exe <- .find_accessible_python()
if (is.null(py_exe) || !file.exists(py_exe)) {
  stop("Interpréteur Python introuvable pour la comparaison directe.")
}

tmp_in <- tempfile(fileext = ".json")
tmp_out <- tempfile(fileext = ".json")
on.exit({
  unlink(c(tmp_in, tmp_out))
}, add = TRUE)

writeLines(
  jsonlite::toJSON(list(items = test_items, capacity = test_capacity), auto_unbox = TRUE),
  tmp_in,
  useBytes = TRUE
)

py_script <- paste(
  "import json, sys",
  "sys.path.insert(0, sys.argv[3])",
  "from python.shiny_bridge import ALGORITHMS_CATALOG, run_algorithm, compare_all_algorithms",
  "payload = json.load(open(sys.argv[1], encoding='utf-8'))",
  "items, cap = payload['items'], payload['capacity']",
  "single = {}",
  "for e in ALGORITHMS_CATALOG:",
  "    k = e['key']",
  "    r = run_algorithm(items, cap, k)",
  "    single[k] = {",
  "        'total_value': r['total_value'],",
  "        'total_weight': r['total_weight'],",
  "        'selected_items': [{'nom': it['nom'], 'poids': it['poids'], 'valeur': it['valeur']} for it in r['selected_items']]",
  "    }",
  "comp = compare_all_algorithms(items, cap)",
  "json.dump({'single': single, 'compare': comp['results']}, open(sys.argv[2], 'w', encoding='utf-8'))",
  sep = "\n"
)

tmp_py <- tempfile(fileext = ".py")
on.exit(unlink(tmp_py), add = TRUE)
writeLines(py_script, tmp_py, useBytes = TRUE)

status <- system2(py_exe, args = c(shQuote(tmp_py), shQuote(tmp_in), shQuote(tmp_out), shQuote(project_root)))
if (!identical(status, 0L)) {
  stop("L'exécution directe de Python a échoué avec le code ", status)
}

py_data <- jsonlite::fromJSON(tmp_out, simplifyVector = FALSE)

# 3. Comparaison stricte R Shiny (reticulate) vs Python direct
for (key in algo_keys) {
  r_entry <- r_results[[key]]
  p_entry <- py_data$single[[key]]

  if (abs(r_entry$total_value - as.numeric(p_entry$total_value)) > 1e-9) {
    stop(sprintf("[%s] Divergence total_value : R=%s vs Python=%s", key, r_entry$total_value, p_entry$total_value))
  }
  if (abs(r_entry$total_weight - as.numeric(p_entry$total_weight)) > 1e-9) {
    stop(sprintf("[%s] Divergence total_weight : R=%s vs Python=%s", key, r_entry$total_weight, p_entry$total_weight))
  }

  r_names <- vapply(r_entry$selected_items, function(x) x$nom, character(1))
  p_names <- vapply(p_entry$selected_items, function(x) as.character(x$nom), character(1))
  if (!identical(r_names, p_names)) {
    stop(sprintf("[%s] Divergence objets sélectionnés : R=(%s) vs Python=(%s)",
                 key, paste(r_names, collapse = ","), paste(p_names, collapse = ",")))
  }

  r_w <- vapply(r_entry$selected_items, function(x) x$poids, numeric(1))
  p_w <- vapply(p_entry$selected_items, function(x) as.numeric(x$poids), numeric(1))
  r_v <- vapply(r_entry$selected_items, function(x) x$valeur, numeric(1))
  p_v <- vapply(p_entry$selected_items, function(x) as.numeric(x$valeur), numeric(1))
  if (!isTRUE(all.equal(r_w, p_w, tolerance = 1e-9)) || !isTRUE(all.equal(r_v, p_v, tolerance = 1e-9))) {
    stop(sprintf("[%s] Divergence poids/valeurs des objets sélectionnés entre R et Python", key))
  }
}

# Vérification de compare_all_algorithms côté R vs Python direct
for (i in seq_along(py_data$compare)) {
  p_row <- py_data$compare[[i]]
  r_row <- r_comp_df[r_comp_df$algorithm == p_row$algorithm, , drop = FALSE]
  stopifnot(nrow(r_row) == 1)
  stopifnot(abs(r_row$total_value[1] - as.numeric(p_row$total_value)) <= 1e-9)
  stopifnot(abs(r_row$total_weight[1] - as.numeric(p_row$total_weight)) <= 1e-9)
}

cat("[x] 7. Cohérence stricte R Shiny / Python (reticulate) validée sur les 7 algorithmes\n")
