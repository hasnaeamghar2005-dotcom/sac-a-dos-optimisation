# Onglet 2 : Import CSV, Capacité W et Édition du Tableau des Données

mod_data_ui <- function(id, initial_capacity = DEFAULT_CAPACITY) {
  ns <- NS(id)
  tagList(
    layout_sidebar(
      sidebar = sidebar(
        width = 340,
        title = "Paramètres de l'instance",
        numericInput(
          ns("capacity_input"),
          "Capacité maximale du sac (W)",
          value = initial_capacity,
          min = 0,
          step = 1
        ),
        hr(),
        h6("Importer un fichier CSV", class = "fw-semibold"),
        p(class = "small text-muted mb-1", "Colonnes requises : nom, poids, valeur"),
        fileInput(
          ns("csv_file"),
          NULL,
          accept = c(".csv", "text/csv"),
          buttonLabel = "Parcourir...",
          placeholder = "Aucun fichier choisi"
        )
      ),
      card(
        card_header(
          class = "d-flex justify-content-between align-items-center",
          span("Liste des objets disponibles (double-clic pour modifier une cellule)", class = "fw-semibold"),
          actionButton(
            ns("delete_row_btn"),
            "Supprimer les lignes sélectionnées",
            icon = icon("trash"),
            class = "btn-sm btn-outline-danger"
          )
        ),
        card_body(
          uiOutput(ns("feedback_ui")),
          DTOutput(ns("items_table"))
        )
      ),
      br(),
      card(
        card_header("Profil des poids et valeurs des objets", class = "fw-semibold"),
        card_body(
          plotlyOutput(ns("items_plot"), height = "340px")
        )
      )
    )
  )
}

mod_data_server <- function(id, items_rv, capacity_rv, invalidate_results_cb,
                            persist_state_cb = NULL) {
  moduleServer(id, function(input, output, session) {
    feedback_rv <- reactiveVal(NULL)
    proxy <- DT::dataTableProxy("items_table", session = session)

    format_display_df <- function(df) {
      out <- df
      if (nrow(out) > 0) {
        out$ratio_vp <- ifelse(out$poids > 0, round(out$valeur / out$poids, 2), Inf)
      } else {
        out$ratio_vp <- numeric(0)
      }
      out
    }

    persist_now <- function() {
      if (is.function(persist_state_cb)) {
        persist_state_cb()
      } else {
        save_app_state(items_rv(), capacity_rv())
      }
    }

    observeEvent(input$capacity_input, {
      val <- suppressWarnings(as.numeric(input$capacity_input))
      if (!is.na(val) && is.finite(val) && val >= 0) {
        if (!identical(val, as.numeric(capacity_rv()))) {
          capacity_rv(val)
          invalidate_results_cb()
          persist_now()
        }
      }
    }, ignoreInit = TRUE)

    observeEvent(input$items_table_cell_edit, {
      info <- input$items_table_cell_edit
      df <- items_rv()
      i <- suppressWarnings(as.integer(info$row))
      j <- suppressWarnings(as.integer(info$col)) + 1L
      new_val <- info$value

      if (is.na(i) || is.na(j) || i < 1L || i > nrow(df) || j < 1L || j > 3L) {
        DT::replaceData(proxy, format_display_df(df), resetPaging = FALSE, rownames = FALSE)
        return()
      }

      if (j == 1L) {
        cleaned <- trimws(as.character(new_val))
        if (!nzchar(cleaned)) {
          feedback_rv(list(type = "danger", msg = "Le nom d'un objet ne peut pas être vide."))
          DT::replaceData(proxy, format_display_df(df), resetPaging = FALSE, rownames = FALSE)
          return()
        }
        df[i, j] <- cleaned
      } else if (j == 2L) {
        num <- suppressWarnings(as.numeric(gsub(",", ".", as.character(new_val))))
        if (is.na(num) || !is.finite(num) || num <= 0) {
          feedback_rv(list(type = "danger", msg = "Le poids doit être un nombre strictement positif (> 0)."))
          DT::replaceData(proxy, format_display_df(df), resetPaging = FALSE, rownames = FALSE)
          return()
        }
        df[i, j] <- num
      } else if (j == 3L) {
        num <- suppressWarnings(as.numeric(gsub(",", ".", as.character(new_val))))
        if (is.na(num) || !is.finite(num) || num < 0) {
          feedback_rv(list(type = "danger", msg = "La valeur doit être un nombre >= 0."))
          DT::replaceData(proxy, format_display_df(df), resetPaging = FALSE, rownames = FALSE)
          return()
        }
        df[i, j] <- num
      }

      items_rv(df)
      invalidate_results_cb()
      persist_now()
      feedback_rv(NULL)
    })

    observeEvent(items_rv(), {
      DT::replaceData(proxy, format_display_df(items_rv()), resetPaging = FALSE, rownames = FALSE)
    }, ignoreInit = TRUE)

    observe({
      sel <- input$items_table_rows_selected
      n_sel <- if (is.null(sel)) 0L else length(sel)
      btn_label <- if (n_sel > 0L) {
        paste0("Supprimer les lignes sélectionnées (", n_sel, ")")
      } else {
        "Supprimer les lignes sélectionnées"
      }
      updateActionButton(session, "delete_row_btn", label = btn_label)
    })

    observeEvent(input$delete_row_btn, {
      sel <- input$items_table_rows_selected
      if (is.null(sel) || length(sel) == 0) {
        feedback_rv(list(type = "warning", msg = "Sélectionnez d'abord une ou plusieurs lignes dans le tableau."))
        return()
      }
      df <- items_rv()
      updated <- df[-sel, , drop = FALSE]
      if (nrow(updated) == 0) {
        feedback_rv(list(
          type = "warning",
          msg = "Suppression annulée : le tableau doit conserver au moins un objet."
        ))
        return()
      }
      rownames(updated) <- NULL
      items_rv(updated)
      invalidate_results_cb()
      persist_now()
      feedback_rv(list(type = "success", msg = paste0(length(sel), " ligne(s) supprimée(s).")))
    }, ignoreInit = TRUE)

    observeEvent(input$csv_file, {
      req(input$csv_file)
      path <- input$csv_file$datapath
      tryCatch({
        first_line <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
        sep_char <- if (length(first_line) > 0 && grepl(";", first_line, fixed = TRUE)) ";" else ","
        raw_df <- read.csv(path, sep = sep_char, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
        names(raw_df) <- tolower(trimws(names(raw_df)))

        req_cols <- c("nom", "poids", "valeur")
        if (!all(req_cols %in% names(raw_df))) {
          feedback_rv(list(type = "danger", msg = "Colonnes manquantes dans le CSV (attendues : nom, poids, valeur)."))
          return()
        }

        clean_df <- data.frame(
          nom = trimws(as.character(raw_df$nom)),
          poids = suppressWarnings(as.numeric(gsub(",", ".", as.character(raw_df$poids)))),
          valeur = suppressWarnings(as.numeric(gsub(",", ".", as.character(raw_df$valeur)))),
          stringsAsFactors = FALSE
        )

        valid <- nzchar(clean_df$nom) & !is.na(clean_df$poids) & !is.na(clean_df$valeur) &
          clean_df$poids >= 0 & clean_df$valeur >= 0
        if (!all(valid) || nrow(clean_df) == 0) {
          feedback_rv(list(type = "danger", msg = "Certaines lignes CSV sont invalides ou vides."))
          return()
        }
        items_rv(clean_df)
        invalidate_results_cb()
        persist_now()
        feedback_rv(list(type = "success", msg = paste0(nrow(clean_df), " objets importés depuis le CSV.")))
      }, error = function(e) {
        feedback_rv(list(type = "danger", msg = paste("Erreur de lecture CSV :", e$message)))
      })
    })

    output$feedback_ui <- renderUI({
      fb <- feedback_rv()
      if (is.null(fb)) return(NULL)
      div(class = paste0("alert alert-", fb$type, " py-2 px-3 mb-3 small"), fb$msg)
    })

    output$items_table <- renderDT({
      df <- format_display_df(isolate(items_rv()))
      datatable(
        df,
        rownames = FALSE,
        selection = "multiple",
        editable = list(target = "cell", disable = list(columns = c(3))),
        colnames = c("Nom", "Poids", "Valeur", "Ratio V/P"),
        options = list(
          ordering = FALSE,
          pageLength = 10,
          dom = "tip",
          language = list(emptyTable = "Aucun objet configuré.")
        )
      )
    })

    output$items_plot <- renderPlotly({
      df <- items_rv()
      if (nrow(df) == 0) {
        return(plotly_empty(type = "bar") |> layout(title = "Aucun objet à afficher"))
      }
      plot_df <- head(df, 40)
      plot_df$nom <- factor(plot_df$nom, levels = unique(plot_df$nom))

      plot_ly(plot_df, x = ~nom) |>
        add_bars(y = ~poids, name = "Poids", marker = list(color = "#64748b")) |>
        add_bars(y = ~valeur, name = "Valeur", marker = list(color = "#4f46e5")) |>
        layout(
          barmode = "group",
          xaxis = list(title = ""),
          yaxis = list(title = "Grandeur"),
          legend = list(orientation = "h", y = 1.12)
        )
    })
  })
}
