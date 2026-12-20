# Onglet 4 : Comparaison complète face à la Programmation Dynamique (Référence Optimale)

mod_comparison_ui <- function(id) {
  ns <- NS(id)
  tagList(
    card(
      card_body(
        class = "d-flex flex-wrap justify-content-between align-items-center gap-3",
        div(
          h5("Benchmark comparatif — Référence Optimale (DP) vs Heuristique vs Métaheuristiques", class = "mb-1"),
          p(class = "text-muted small mb-0", textOutput(ns("instance_summary"), inline = TRUE))
        ),
        actionButton(
          ns("compare_btn"),
          "Comparer les 7 algorithmes",
          icon = icon("scale-balanced"),
          class = "btn-primary"
        )
      )
    ),
    br(),
    uiOutput(ns("warning_banner_ui")),
    uiOutput(ns("results_body_ui"))
  )
}

mod_comparison_server <- function(id, items_rv, capacity_rv, comparison_rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$instance_summary <- renderText({
      df <- items_rv()
      paste0(
        "Instance active : ", nrow(df), " objet(s) | Capacité W = ",
        capacity_rv(), " | Poids cumulé = ", round(sum(df$poids, na.rm = TRUE), 2)
      )
    })

    observeEvent(input$compare_btn, {
      df <- items_rv()
      cap <- capacity_rv()
      if (nrow(df) == 0) {
        showNotification("Ajoutez au moins un objet avant de lancer la comparaison.", type = "warning")
        return()
      }
      tryCatch({
        res <- compare_all_algorithms(df, cap)
        comparison_rv(res)
      }, error = function(e) {
        showNotification(paste("Erreur lors de la comparaison :", e$message), type = "error")
      })
    })

    output$warning_banner_ui <- renderUI({
      comp <- comparison_rv()
      if (is.null(comp)) return(NULL)
      bf_rows <- Filter(function(r) r$algorithm == "brute_force", comp$results)
      if (length(bf_rows) > 0 && nzchar(bf_rows[[1]]$status_note)) {
        return(div(
          class = "alert alert-warning mb-3",
          icon("triangle-exclamation"), " ", bf_rows[[1]]$status_note
        ))
      }
      NULL
    })

    output$results_body_ui <- renderUI({
      comp <- comparison_rv()
      if (is.null(comp)) {
        return(div(
          class = "alert alert-light border text-muted",
          "Cliquez sur « Comparer les 7 algorithmes » pour mesurer l'écart (Gap %) de chaque méthode face à la Programmation Dynamique (100 % optimale)."
        ))
      }

      tagList(
        card(
          card_header(
            paste0("Tableau comparatif (Référence 100 % Optimale — Programmation Dynamique : ", round(comp$reference_value, 2), ")"),
            class = "fw-semibold"
          ),
          card_body(DTOutput(ns("comp_table")))
        ),
        br(),
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header("Valeur totale obtenue vs Référence Optimale (DP)", class = "fw-semibold"),
            card_body(plotlyOutput(ns("value_comp_plot"), height = "340px"))
          ),
          card(
            card_header("Temps d'exécution CPU (ms)", class = "fw-semibold"),
            card_body(plotlyOutput(ns("time_comp_plot"), height = "340px"))
          )
        )
      )
    })

    .comp_df <- reactive({
      comp <- comparison_rv()
      req(comp)
      py_records_to_df(
        comp$results,
        list(
          algorithm = "character",
          algorithm_label = "character",
          category = "character",
          total_value = "numeric",
          total_weight = "numeric",
          fill_rate = "numeric",
          selected_count = "integer",
          exec_time_ms = "numeric",
          operations_count = "integer",
          optimality_rate_pct = "numeric",
          gap_vs_exact_pct = "numeric",
          is_reference_exact = "logical",
          matches_best = "logical",
          status_note = "character"
        )
      )
    })

    output$comp_table <- renderDT({
      df <- .comp_df()
      display_df <- data.frame(
        Algorithme = df$algorithm_label,
        Catégorie = df$category,
        `Valeur totale` = round(df$total_value, 2),
        `Poids utilisé` = round(df$total_weight, 2),
        `Remplissage (%)` = sprintf("%.1f %%", df$fill_rate),
        `Temps (ms)` = vapply(df$exec_time_ms, format_exec_ms, character(1)),
        Opérations = format(df$operations_count, big.mark = " "),
        `Optimalité (%)` = sprintf("%.2f %%", df$optimality_rate_pct),
        `Écart / Gap (%)` = sprintf("%.2f %%", df$gap_vs_exact_pct),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      datatable(
        display_df,
        rownames = FALSE,
        options = list(dom = "t", pageLength = 10)
      ) |>
        formatStyle(
          "Catégorie",
          backgroundColor = styleEqual(
            c("Méthode Exacte (Référence)", "Méthode Exacte", "Heuristique", "Métaheuristique"),
            c("#c7d2fe", "#e0e7ff", "#e0f2fe", "#dcfce7")
          ),
          fontWeight = "bold"
        )
    })

    output$value_comp_plot <- renderPlotly({
      comp <- comparison_rv()
      df <- .comp_df()
      df$algorithm_label <- factor(df$algorithm_label, levels = df$algorithm_label)
      cat_colors <- c(
        "Méthode Exacte (Référence)" = "#3730a3",
        "Méthode Exacte" = "#6366f1",
        "Heuristique" = "#0284c7",
        "Métaheuristique" = "#10b981"
      )
      df$bar_color <- unname(cat_colors[df$category])

      plot_ly(
        df,
        x = ~algorithm_label,
        y = ~total_value,
        type = "bar",
        color = ~category,
        colors = cat_colors,
        text = ~paste0(algorithm_label, " (", category, ") : ", round(total_value, 2)),
        hoverinfo = "text"
      ) |>
        layout(
          xaxis = list(title = "", tickangle = -18),
          yaxis = list(title = "Valeur totale"),
          legend = list(orientation = "h", y = 1.14),
          shapes = list(
            list(
              type = "line",
              x0 = -0.5,
              x1 = nrow(df) - 0.5,
              y0 = comp$reference_value,
              y1 = comp$reference_value,
              line = list(color = "#1e293b", width = 2, dash = "dash")
            )
          )
        )
    })

    output$time_comp_plot <- renderPlotly({
      df <- .comp_df()
      df$algorithm_label <- factor(df$algorithm_label, levels = df$algorithm_label)
      cat_colors <- c(
        "Méthode Exacte (Référence)" = "#3730a3",
        "Méthode Exacte" = "#6366f1",
        "Heuristique" = "#0284c7",
        "Métaheuristique" = "#10b981"
      )

      plot_ly(
        df,
        x = ~algorithm_label,
        y = ~exec_time_ms,
        type = "bar",
        color = ~category,
        colors = cat_colors,
        text = ~paste0(algorithm_label, " : ", sprintf("%.4f ms", exec_time_ms)),
        hoverinfo = "text"
      ) |>
        layout(
          xaxis = list(title = "", tickangle = -18),
          yaxis = list(title = "Temps CPU (ms)"),
          legend = list(orientation = "h", y = 1.14)
        )
    })
  })
}
