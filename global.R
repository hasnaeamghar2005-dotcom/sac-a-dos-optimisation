# Configuration globale de l'application R Shiny + reticulate + Python

library(shiny)
library(bslib)
library(reticulate)
library(DT)
library(ggplot2)
library(plotly)

# Recherche d'un interpreteur Python accessible par reticulate (hors WindowsApps MSIX bloque par ACL)
.find_accessible_python <- function() {
  env_py <- Sys.getenv("RETICULATE_PYTHON", unset = "")
  if (nzchar(env_py) && file.exists(env_py) && !grepl("WindowsApps", env_py, ignore.case = TRUE)) {
    return(env_py)
  }

  local_app <- Sys.getenv("LOCALAPPDATA", unset = "")
  candidates <- character(0)

  if (nzchar(local_app)) {
    pyenv_glob <- Sys.glob(file.path(
      local_app, "r-reticulate", "r-reticulate", "pyenv", "pyenv-win", "versions", "*", "python.exe"
    ))
    prog_glob <- Sys.glob(file.path(local_app, "Programs", "Python", "*", "python.exe"))
    candidates <- c(candidates, rev(sort(pyenv_glob)), rev(sort(prog_glob)))
  }

  which_py <- unname(Sys.which("python"))
  if (nzchar(which_py) && !grepl("WindowsApps", which_py, ignore.case = TRUE)) {
    candidates <- c(candidates, which_py)
  }

  for (cand in candidates) {
    if (file.exists(cand)) {
      return(cand)
    }
  }
  NULL
}

.py_exe <- .find_accessible_python()
if (!is.null(.py_exe)) {
  reticulate::use_python(.py_exe, required = TRUE)
}

# Ancrage absolu du repertoire racine de l'application (independant de getwd())
.resolve_app_dir <- function() {
  is_app_dir <- function(d) {
    is.character(d) && length(d) == 1 && nzchar(d) && dir.exists(d) &&
      (file.exists(file.path(d, "app.R")) && file.exists(file.path(d, "global.R")))
  }

  opt_dir <- tryCatch(shiny::getShinyOption("appDir"), error = function(e) NULL)
  if (is_app_dir(opt_dir)) {
    return(normalizePath(opt_dir, winslash = "/", mustWork = TRUE))
  }

  for (i in rev(seq_len(sys.nframe()))) {
    f <- sys.frame(i)
    for (vname in c("ofile", "file", "appDir", "app_dir", "dir")) {
      val <- get0(vname, envir = f, inherits = FALSE)
      if (is.character(val) && length(val) == 1 && nzchar(val)) {
        cand <- if (grepl("\\.[Rr]$", val)) dirname(val) else val
        if (is_app_dir(cand)) {
          return(normalizePath(cand, winslash = "/", mustWork = TRUE))
        }
      }
    }
  }

  wd <- getwd()
  if (is_app_dir(wd)) {
    return(normalizePath(wd, winslash = "/", mustWork = TRUE))
  }
  normalizePath(wd, winslash = "/", mustWork = FALSE)
}

APP_DIR <- .resolve_app_dir()
DATA_DIR <- file.path(APP_DIR, "data")
ACTIVE_ITEMS_PATH <- file.path(DATA_DIR, "active_items.csv")
ACTIVE_CAPACITY_PATH <- file.path(DATA_DIR, "active_capacity.txt")

# Chargement du pont Python dans l'environnement R
reticulate::source_python(file.path(APP_DIR, "python", "shiny_bridge.py"))

# Donnees initiales par defaut
DEFAULT_CAPACITY <- 15
DEFAULT_ITEMS_DF <- data.frame(
  nom = c(
    "Livre",
    "Ordinateur",
    "Appareil photo",
    "Bouteille d'eau",
    "Veste",
    "Trousse de secours"
  ),
  poids = c(2, 5, 3, 2, 4, 1),
  valeur = c(6, 10, 8, 4, 7, 5),
  stringsAsFactors = FALSE
)

# Liste groupee officielle des 7 algorithmes
ALGO_CHOICES <- list(
  "Méthodes Exactes" = c(
    "Programmation Dynamique — Référence Optimale O(N × W)" = "dynamic_programming",
    "Force Brute (Petites instances N ≤ 20)" = "brute_force"
  ),
  "Heuristique" = c(
    "Glouton — Rapport Valeur / Poids" = "greedy"
  ),
  "Métaheuristiques (Réparation gloutonne)" = c(
    "Recuit Simulé (Simulated Annealing)" = "simulated_annealing",
    "Recherche Tabou (Tabu Search)" = "tabu_search",
    "Algorithme Génétique (Genetic Algorithm)" = "genetic_algorithm",
    "Essaim de Particules Binaire (Binary PSO)" = "binary_pso"
  )
)

# Convertit une liste de dictionnaires Python retournee par reticulate en data.frame R propre
py_records_to_df <- function(records, schema) {
  if (is.null(records) || length(records) == 0) {
    empty_cols <- lapply(schema, function(col_type) {
      switch(
        col_type,
        character = character(0),
        numeric = numeric(0),
        integer = integer(0),
        logical = logical(0),
        character(0)
      )
    })
    return(as.data.frame(empty_cols, stringsAsFactors = FALSE))
  }

  # Si reticulate renvoie deja un data.frame
  if (is.data.frame(records)) {
    return(records)
  }

  col_names <- names(schema)
  cols_data <- lapply(col_names, function(col) {
    col_type <- schema[[col]]
    vals <- lapply(records, function(row) {
      val <- row[[col]]
      if (is.null(val) || length(val) == 0) {
        return(NA)
      }
      val[[1]]
    })
    vec <- unlist(vals, use.names = FALSE)
    switch(
      col_type,
      character = as.character(vec),
      numeric = as.numeric(vec),
      integer = as.integer(vec),
      logical = as.logical(vec),
      vec
    )
  })
  names(cols_data) <- col_names
  as.data.frame(cols_data, stringsAsFactors = FALSE)
}

format_exec_ms <- function(ms) {
  val <- suppressWarnings(as.numeric(ms))
  if (is.na(val)) return("0.0000 ms")
  sprintf("%.4f ms", val)
}

save_app_state <- function(items_df, capacity,
                           items_path = ACTIVE_ITEMS_PATH,
                           capacity_path = ACTIVE_CAPACITY_PATH) {
  tryCatch({
    items_dir <- dirname(items_path)
    cap_dir <- dirname(capacity_path)
    if (!dir.exists(items_dir)) {
      dir.create(items_dir, recursive = TRUE, showWarnings = FALSE)
    }
    if (!dir.exists(cap_dir)) {
      dir.create(cap_dir, recursive = TRUE, showWarnings = FALSE)
    }

    df_out <- data.frame(
      nom = as.character(items_df$nom),
      poids = as.numeric(items_df$poids),
      valeur = as.numeric(items_df$valeur),
      stringsAsFactors = FALSE
    )

    tmp_items <- paste0(items_path, ".tmp")
    utils::write.csv(df_out, tmp_items, row.names = FALSE, fileEncoding = "UTF-8")
    if (file.exists(items_path)) {
      file.remove(items_path)
    }
    file.rename(tmp_items, items_path)

    cap_str <- format(as.numeric(capacity), scientific = FALSE, trim = TRUE)
    tmp_cap <- paste0(capacity_path, ".tmp")
    writeLines(cap_str, tmp_cap, useBytes = TRUE)
    if (file.exists(capacity_path)) {
      file.remove(capacity_path)
    }
    file.rename(tmp_cap, capacity_path)

    TRUE
  }, error = function(e) {
    warning("Erreur lors de la sauvegarde de l'état : ", conditionMessage(e))
    FALSE
  })
}

load_app_state <- function(items_path = ACTIVE_ITEMS_PATH,
                           capacity_path = ACTIVE_CAPACITY_PATH) {
  items_out <- DEFAULT_ITEMS_DF
  capacity_out <- DEFAULT_CAPACITY
  items_from_disk <- FALSE
  capacity_from_disk <- FALSE

  if (file.exists(items_path)) {
    parsed_items <- tryCatch({
      df <- utils::read.csv(items_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
      required_cols <- c("nom", "poids", "valeur")
      if (all(required_cols %in% names(df)) && nrow(df) >= 1) {
        df <- data.frame(
          nom = as.character(df$nom),
          poids = suppressWarnings(as.numeric(df$poids)),
          valeur = suppressWarnings(as.numeric(df$valeur)),
          stringsAsFactors = FALSE
        )
        if (!any(is.na(df$nom)) && all(nzchar(trimws(df$nom))) &&
            !any(is.na(df$poids)) && !any(is.na(df$valeur)) &&
            all(df$poids >= 0) && all(df$valeur >= 0)) {
          rownames(df) <- NULL
          df
        } else {
          NULL
        }
      } else {
        NULL
      }
    }, error = function(e) NULL)

    if (!is.null(parsed_items)) {
      items_out <- parsed_items
      items_from_disk <- TRUE
    }
  }

  if (file.exists(capacity_path)) {
    parsed_cap <- tryCatch({
      lines <- readLines(capacity_path, n = 1, warn = FALSE, encoding = "UTF-8")
      if (length(lines) >= 1) {
        cap <- suppressWarnings(as.numeric(trimws(lines[1])))
        if (length(cap) == 1 && !is.na(cap) && is.finite(cap) && cap >= 0) {
          cap
        } else {
          NULL
        }
      } else {
        NULL
      }
    }, error = function(e) NULL)

    if (!is.null(parsed_cap)) {
      capacity_out <- parsed_cap
      capacity_from_disk <- TRUE
    }
  }

  list(
    items = items_out,
    capacity = capacity_out,
    from_disk = isTRUE(items_from_disk || capacity_from_disk),
    items_from_disk = items_from_disk,
    capacity_from_disk = capacity_from_disk
  )
}
