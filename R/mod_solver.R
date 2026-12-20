# Onglet 3 : Exécution d'un algorithme et analyse détaillée

mod_solver_ui <- function(id) {
  ns <- NS(id)
  tagList(
    layout_sidebar(
      sidebar = sidebar(
        width = 330,
        title = "Configuration de la résolution",
        selectInput(
          ns("algo_select"),
          "Choisir une méthode",
          choices = ALGO_CHOICES,
          selected = "simulated_annealing"
        ),
        hr(),
        actionButton(
          ns("run_btn"),
          "Lancer la résolution",
          icon = icon("play"),
          class = "btn-primary w-100"
        )
      ),
      uiOutput(ns("status_banner_ui")),
      uiOutput(ns("kpis_ui")),
      br(),
      layout_columns(
        col_widths = c(7, 5),
        card(
          card_header("Poids et valeur des objets sélectionnés", class = "fw-semibold"),
          card_body(plotlyOutput(ns("selected_bar_plot"), height = "320px"))
        ),
        card(
          card_header("Occupation du sac (Capacité W)", class = "fw-semibold"),
          card_body(plotlyOutput(ns("occupancy_pie_plot"), height = "320px"))
        )
      ),
      br(),
      card(
        card_header("Détail des objets retenus dans le sac", class = "fw-semibold"),
        card_body(DTOutput(ns("selected_table")))
      )
    )
  )
}

mod_solver_server <- function(id, items_rv, capacity_rv, single_result_rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    observeEvent(input$run_btn, {
      df <- items_rv()
      cap <- capacity_rv()
      if (nrow(df) == 0) {
        showNotification("Ajoutez au moins un objet dans 'Données & Paramètres'.", type = "warning")
        return()
      }

      tryCatch({
        res <- run_algorithm(df, cap, input$algo_select)
        single_result_rv(res)
      }, error = function(e) {
        showNotification(paste("Erreur Python/reticulate :", e$message), type = "error")
      })
    })

    output$status_banner_ui <- renderUI({
      res <- single_result_rv()
      if (is.null(res) || !nzchar(res$status_note)) return(NULL)
      div(class = "alert alert-warning mb-3", icon("triangle-exclamation"), " ", res$status_note)
    })

    output$kpis_ui <- renderUI({
      res <- single_result_rv()
      if (is.null(res)) {
        return(div(
          class = "alert alert-light border text-muted",
          "Sélectionnez une méthode à gauche puis cliquez sur « Lancer la résolution »."
        ))
      }
      layout_column_wrap(
        width = 1 / 5,
        fill = FALSE,
        value_box(
          title = paste0("Valeur (", res$category, ")"),
          value = format(round(res$total_value, 2), big.mark = " "),
          theme = "success"
        ),
        value_box(
          title = "Poids / Capacité",
          value = paste0(round(res$total_weight, 2), " / ", round(res$capacity, 2)),
          theme = "primary"
        ),
        value_box(
          title = "Remplissage",
          value = paste0(round(res$fill_rate, 1), " %"),
          theme = "warning"
        ),
        value_box(
          title = "Temps CPU",
          value = format_exec_ms(res$exec_time_ms),
          theme = "secondary"
        ),
        value_box(
          title = "Opérations / États",
          value = format(res$operations_count, big.mark = " "),
          theme = "info"
        )
      )
    })

    output$selected_bar_plot <- renderPlotly({
      res <- single_result_rv()
      if (is.null(res)) {
        return(plotly_empty(type = "bar") |> layout(title = "En attente d'exécution"))
      }
      sel_df <- py_records_to_df(
        res$selected_items,
        list(nom = "character", poids = "numeric", valeur = "numeric", ratio = "numeric")
      )
      if (nrow(sel_df) == 0) {
        return(plotly_empty(type = "bar") |> layout(title = "Aucun objet sélectionné"))
      }
      sel_df$nom <- factor(sel_df$nom, levels = unique(sel_df$nom))
      plot_ly(sel_df, x = ~nom) |>
        add_bars(y = ~poids, name = "Poids", marker = list(color = "#64748b")) |>
        add_bars(y = ~valeur, name = "Valeur", marker = list(color = "#10b981")) |>
        layout(
          barmode = "group",
          xaxis = list(title = ""),
          yaxis = list(title = "Valeur / Poids"),
          legend = list(orientation = "h", y = 1.12)
        )
    })

    output$occupancy_pie_plot <- renderPlotly({
      res <- single_result_rv()
      if (is.null(res)) {
        return(plotly_empty(type = "pie") |> layout(title = "En attente d'exécution"))
      }
      used <- as.numeric(res$total_weight)
      rem <- max(0, as.numeric(res$capacity) - used)
      pie_df <- if (as.numeric(res$capacity) > 0) {
        data.frame(
          label = c("Poids utilisé", "Capacité restante"),
          val = c(used, rem),
          stringsAsFactors = FALSE
        )
      } else {
        data.frame(label = "Capacité nulle", val = 1, stringsAsFactors = FALSE)
      }
      plot_ly(
        pie_df,
        labels = ~label,
        values = ~val,
        type = "pie",
        hole = 0.55,
        marker = list(colors = c("#4f46e5", "#e2e8f0"))
      ) |>
        layout(showlegend = TRUE, legend = list(orientation = "h", y = -0.1))
    })

    output$selected_table <- renderDT({
      res <- single_result_rv()
      if (is.null(res)) {
        return(datatable(data.frame(Message = "Aucun résultat pour l'instant."), rownames = FALSE, options = list(dom = "t")))
      }
      sel_df <- py_records_to_df(
        res$selected_items,
        list(nom = "character", poids = "numeric", valeur = "numeric", ratio = "numeric")
      )
      if (nrow(sel_df) > 0) {
        sel_df$ratio <- ifelse(is.na(sel_df$ratio), "∞", sprintf("%.2f", sel_df$ratio))
      }
      datatable(
        sel_df,
        rownames = FALSE,
        colnames = c("Nom", "Poids", "Valeur", "Ratio V/P"),
        options = list(pageLength = 10, dom = "tip", language = list(emptyTable = "Aucun objet sélectionné."))
      )
    })
  })
}
