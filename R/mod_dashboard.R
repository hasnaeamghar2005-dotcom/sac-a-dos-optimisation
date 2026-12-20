# Onglet 1 : Dashboard, Formulation Mathématique et Présentation des 6 Algorithmes

mod_dashboard_ui <- function(id) {
  ns <- NS(id)
  tagList(
    layout_column_wrap(
      width = 1 / 4,
      fill = FALSE,
      value_box(
        title = "Nombre d'objets (n)",
        value = textOutput(ns("kpi_count")),
        showcase = icon("cubes"),
        theme = "primary"
      ),
      value_box(
        title = "Capacité du sac (W)",
        value = textOutput(ns("kpi_capacity")),
        showcase = icon("weight-hanging"),
        theme = "secondary"
      ),
      value_box(
        title = "Poids total disponible",
        value = textOutput(ns("kpi_total_weight")),
        showcase = icon("balance-scale"),
        theme = "warning"
      ),
      value_box(
        title = "Valeur totale disponible",
        value = textOutput(ns("kpi_total_value")),
        showcase = icon("coins"),
        theme = "success"
      )
    ),
    br(),
    h4("Répartition officielle des 7 méthodes d'optimisation", class = "mb-3"),
    layout_column_wrap(
      width = 1 / 3,
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Programmation Dynamique", class = "fw-semibold"),
          span("Référence Optimale", class = "badge bg-primary")
        ),
        card_body(
          p("Résolution exacte en O(N × W) par table 1D optimisée en mémoire, utilisée comme référence 100 % optimale dans la comparaison."),
          tags$small(class = "text-muted", "Complexité : O(N × W) — Bascule exacte vers Branch & Bound sur très grandes capacités.")
        )
      ),
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Force Brute", class = "fw-semibold"),
          span("Méthode Exacte", class = "badge bg-secondary")
        ),
        card_body(
          p("Méthode exacte alternative explorant les combinaisons binaires 0/1 sur petites instances."),
          tags$small(class = "text-muted", "Complexité : O(2^n) — Sécurité automatique au-delà de n = 20.")
        )
      ),
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Algorithme Glouton", class = "fw-semibold"),
          span("Heuristique", class = "badge bg-info text-dark")
        ),
        card_body(
          p("Trie les objets par rapport valeur/poids (v_i / w_i) décroissant et sélectionne tant que la capacité le permet."),
          tags$small(class = "text-muted", "Complexité : O(n log n) — Très rapide, sans garantie d'optimalité.")
        )
      ),
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Recuit Simulé", class = "fw-semibold"),
          span("Métaheuristique", class = "badge bg-success")
        ),
        card_body(
          p("Recherche locale inspirée de la thermodynamique acceptant temporairement des dégradations selon exp(Δ/T)."),
          tags$small(class = "text-muted", "Adaptation 0/1 : voisinage 1-flip + réparation gloutonne.")
        )
      ),
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Recherche Tabou", class = "fw-semibold"),
          span("Métaheuristique", class = "badge bg-success")
        ),
        card_body(
          p("Explore le voisinage 1-flip en interdisant les retours récents via une liste tabou (deque FIFO) et critère d'aspiration."),
          tags$small(class = "text-muted", "Adaptation 0/1 : mémoire à court terme + réparation gloutonne.")
        )
      ),
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Algorithme Génétique", class = "fw-semibold"),
          span("Métaheuristique", class = "badge bg-success")
        ),
        card_body(
          p("Fait évoluer une population de chromosomes binaires 0/1 par élitisme, tournoi, croisement et mutation."),
          tags$small(class = "text-muted", "Adaptation 0/1 : réparation gloutonne sur chaque nouvel individu.")
        )
      ),
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Essaim de Particules (Binary PSO)", class = "fw-semibold"),
          span("Métaheuristique", class = "badge bg-success")
        ),
        card_body(
          p("Met à jour les vitesses continues vers pbest et gbest, puis convertit en 0/1 via la fonction sigmoïde."),
          tags$small(class = "text-muted", "Adaptation 0/1 : sigmoïde S(v) + réparation gloutonne.")
        )
      )
    )
  )
}

mod_dashboard_server <- function(id, items_rv, capacity_rv) {
  moduleServer(id, function(input, output, session) {
    output$kpi_count <- renderText({
      nrow(items_rv())
    })
    output$kpi_capacity <- renderText({
      format(capacity_rv(), big.mark = " ", trim = TRUE)
    })
    output$kpi_total_weight <- renderText({
      df <- items_rv()
      val <- if (nrow(df) == 0) 0 else sum(df$poids, na.rm = TRUE)
      format(round(val, 2), big.mark = " ", trim = TRUE)
    })
    output$kpi_total_value <- renderText({
      df <- items_rv()
      val <- if (nrow(df) == 0) 0 else sum(df$valeur, na.rm = TRUE)
      format(round(val, 2), big.mark = " ", trim = TRUE)
    })
  })
}
