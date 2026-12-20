# Point d'entrée principal de l'application R Shiny (Sac à Dos 0/1)

.locate_app_dir <- function() {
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

.APP_DIR_BOOT <- .locate_app_dir()
if (!exists("APP_DIR", inherits = FALSE) || !identical(APP_DIR, .APP_DIR_BOOT)) {
  source(file.path(.APP_DIR_BOOT, "global.R"), encoding = "UTF-8")
}

for (.mod_file in list.files(file.path(APP_DIR, "R"), pattern = "\\.R$", full.names = TRUE)) {
  source(.mod_file, encoding = "UTF-8")
}

ui <- function(request) {
  initial_state <- load_app_state()

  page_navbar(
    title = span(icon("briefcase"), " Knapsack Studio"),
    theme = bs_theme(
      version = 5,
      preset = "zephyr",
      primary = "#4f46e5"
    ),
    fillable = FALSE,
    nav_panel(
      title = "Dashboard & Modèle",
      icon = icon("chart-line"),
      mod_dashboard_ui("dashboard")
    ),
    nav_panel(
      title = "Données & Paramètres",
      icon = icon("boxes-stacked"),
      mod_data_ui("data", initial_capacity = initial_state$capacity)
    ),
    nav_panel(
      title = "Résolution & Analyse",
      icon = icon("microchip"),
      mod_solver_ui("solver")
    ),
    nav_panel(
      title = "Comparaison vs Référence (DP)",
      icon = icon("scale-balanced"),
      mod_comparison_ui("comparison")
    ),
    nav_spacer(),
    nav_item(
      span(
        class = "navbar-text small text-muted pe-2",
        textOutput("navbar_status", inline = TRUE)
      )
    )
  )
}

server <- function(input, output, session) {
  initial_state <- load_app_state()
  items_rv <- reactiveVal(initial_state$items)
  capacity_rv <- reactiveVal(initial_state$capacity)
  single_result_rv <- reactiveVal(NULL)
  comparison_rv <- reactiveVal(NULL)

  invalidate_results <- function() {
    single_result_rv(NULL)
    comparison_rv(NULL)
  }

  persist_state <- function() {
    save_app_state(items_rv(), capacity_rv())
  }

  output$navbar_status <- renderText({
    paste0("Instance : ", nrow(items_rv()), " objets | W = ", capacity_rv())
  })

  mod_dashboard_server("dashboard", items_rv, capacity_rv)
  mod_data_server("data", items_rv, capacity_rv, invalidate_results, persist_state)
  mod_solver_server("solver", items_rv, capacity_rv, single_result_rv)
  mod_comparison_server("comparison", items_rv, capacity_rv, comparison_rv)
}

shinyApp(ui = ui, server = server)
