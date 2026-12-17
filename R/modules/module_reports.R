# ======================================================
# Report Generation Module with Quarto
# ======================================================

# ---- UI ----
ui_reports <- function(id) {
  ns <- NS(id)

  bslib::navset_pill(
    id = ns("report_tabs"),

    bslib::nav_panel(
      "Reporte de stats",
      bslib::layout_columns(
        col_widths = c(4, 8),
        lmb_card(
          "Configuración del reporte",
          selectInput(ns("data_source"), "Fuente de datos:",
                      choices = c("Player Stats", "Team Stats")),
          uiOutput(ns("field_selector")),
          uiOutput(ns("filters_ui")),
          selectInput(ns("sort_field"), "Ordenar por:", choices = NULL),
          radioButtons(ns("sort_order"), "Orden:",
                       choices = c("Ascendente" = "asc", "Descendente" = "desc"),
                       inline = TRUE),
          numericInput(ns("num_records"), "Número de registros:",
                       value = 20, min = 5, max = 500, step = 5),
          checkboxInput(ns("include_chart"), "Incluir gráfica", TRUE),
          downloadButton(ns("download_pdf"), "Descargar PDF", class = "btn-success")
        ),
        lmb_card(
          "Vista previa",
          reactableOutput(ns("preview_table")),
          plotOutput(ns("chart_preview"))
        )
      )
    ),

    bslib::nav_panel(
      "Bateo vs Pitcheo",
      bslib::layout_columns(
        col_widths = c(4, 8),
        lmb_card(
          "Configuración de la gráfica",
          selectInput(ns("x_var"), "Eje X:", choices = NULL),
          selectInput(ns("y_var"), "Eje Y:", choices = NULL),
          selectInput(ns("color_var"), "Color por:",
                      choices = c("% de victorias (wPct)" = "wPct")),
          selectInput(ns("year_filter"), "Temporada:", choices = NULL),
          uiOutput(ns("team_filter")),
          actionButton(ns("generate_chart"), "Generar gráfica", class = "btn-primary"),
          br(), br(),
          downloadButton(ns("download_chart"), "Descargar gráfica", class = "btn-success")
        ),
        lmb_card(
          "Gráfica dinámica",
          plotOutput(ns("dynamic_chart"), height = "600px")
        )
      )
    )
  )
}


# ---- SERVER ----
server_reports <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    is_player <- reactive(identical(input$data_source, "Player Stats"))
    hidden_fields <- c("team_id", "abbreviation", "IP_display")

    # Available fields: columns of the chosen table (from the latest season)
    fields <- reactive({
      df <- if (is_player()) get_player_hitting(get_seasons("player")[1])
            else get_team_hitting(get_seasons("team")[1])
      setdiff(names(df), hidden_fields)
    }) |>
      bindCache(snapshot_key(), input$data_source)

    output$field_selector <- renderUI({
      selectInput(ns("fields"), "Columnas:",
                  choices = fields(),
                  selected = fields()[1:5],
                  multiple = TRUE)
    })

    observe({
      updateSelectInput(session, "sort_field",
                        choices = fields(),
                        selected = fields()[1])
    })

    # Season and team filters, applied in DuckDB through the data layer
    output$filters_ui <- renderUI({
      seasons <- get_seasons(if (is_player()) "player" else "team")
      tagList(
        selectInput(ns("filter_year"), "Temporada:", choices = c("All", seasons)),
        selectInput(ns("filter_team"), "Equipo:", choices = c("All" = "All", team_choices()))
      )
    })

    # Filtered + sorted data
    filtered_data <- reactive({
      req(input$fields, input$filter_year, input$filter_team)
      df <- if (is_player()) {
        get_player_hitting(season = input$filter_year, team_id = input$filter_team)
      } else {
        get_team_hitting(season = input$filter_year, team_id = input$filter_team)
      }
      req(all(input$fields %in% names(df)))

      # Select chosen fields
      df <- df[, input$fields, drop = FALSE]
      
      # Sorting
      if (!is.null(input$sort_field) && input$sort_field %in% colnames(df)) {
        df <- if (input$sort_order == "asc") {
          df %>% arrange(.data[[input$sort_field]])
        } else {
          df %>% arrange(desc(.data[[input$sort_field]]))
        }
      }
      
      # Limit number of records
      head(df, input$num_records)
    })
    
    # Preview table
    output$preview_table <- renderReactable({
      df <- filtered_data()
      reactable(df,
                sortable = TRUE,
                highlight = TRUE,
                striped = TRUE,
                compact = TRUE,
                height = 760,
                defaultPageSize = 25,
                showPageSizeOptions = TRUE,
                pageSizeOptions = c(25, 50, 100, 200, 500),
                resizable = TRUE
      )
    })
    
    # Preview chart
    output$chart_preview <- renderPlot({
      req(input$include_chart)
      df <- filtered_data()
      num_cols <- df %>% select(where(is.numeric))
      req(ncol(num_cols) >= 2)
      
      ggplot(df, aes(x = num_cols[[1]], y = num_cols[[2]])) +
        geom_point(color = "darkred", size = 3) +
        theme_minimal(base_size = 14) +
        labs(title = "Report Visualization",
             subtitle = paste("Sorted by", input$sort_field),
             x = names(num_cols)[1], y = names(num_cols)[2])
    })
    
    output$download_pdf <- downloadHandler(
        filename = function() {
          paste0("custom_report_", Sys.Date(), ".pdf")
        },
        content = function(file) {
          df_to_render <- filtered_data()

          # Temporary working directory
          temp_dir <- file.path(tempdir(), paste0("quarto_render_", format(Sys.time(), "%Y%m%d_%H%M%S")))
          dir.create(temp_dir, showWarnings = FALSE)

          # Copy Quarto template
          temp_report <- file.path(temp_dir, "report_template.qmd")
          file.copy("R/templates/report_template.qmd", temp_report, overwrite = TRUE)

          # Chart path (only if user selected chart)
          chart_path <- NULL
          if (isTRUE(input$include_chart) && !is.null(df_to_render)) {
            chart_path <- file.path(temp_dir, "chart.png")

            # Example chart – replace `x_col` and `y_col` with real field names
            num_cols <- df_to_render %>% dplyr::select(where(is.numeric))
            if (ncol(num_cols) >= 2) {
              p <- ggplot(df_to_render, aes(x = num_cols[[1]], y = num_cols[[2]])) +
                geom_point(color = "#BA0C2F", size = 3) +
                theme_minimal(base_size = 14) +
                labs(
                  title = "Data Visualization",
                  x = names(num_cols)[1],
                  y = names(num_cols)[2],
                  caption = paste("Source:", input$data_source)
                )
              ggsave(chart_path, plot = p, width = 6, height = 4, dpi = 300)
            }
          }

          # Render to PDF
          temp_pdf_name <- paste0("report_", Sys.Date(), ".pdf")
          quarto::quarto_render(
            input = temp_report,
            output_file = temp_pdf_name,
            output_format = "pdf",
            execute_params = list(
              df = df_to_render,
              include_chart = input$include_chart,
              chart_path = chart_path,
              watermark = paste("LMB Analytics | Axel Mora |", Sys.Date()),
              source = input$data_source,
              fields = input$fields,
              year = if (!is.null(input$filter_year) && input$filter_year != "All") input$filter_year else NULL,
              team = if (!is.null(input$filter_team) && input$filter_team != "All") input$filter_team else NULL,
              player = if (!is.null(input$filter_player) && input$filter_player != "All") input$filter_player else NULL,
              sort_field = input$sort_field,
              sort_order = input$sort_order
            ),
            quiet = FALSE
          )

          # Move PDF to Shiny’s download location
          generated_pdf <- file.path(temp_dir, temp_pdf_name)
          file.copy(generated_pdf, file, overwrite = TRUE)

          # Clean up
          unlink(temp_dir, recursive = TRUE)
        }
      )  
    
    # ---- Bateo vs Pitcheo ----
    team_seasons <- get_seasons("team")
    updateSelectInput(session, "year_filter", choices = team_seasons, selected = team_seasons[1])

    output$team_filter <- renderUI({
      req(input$year_filter)
      t <- get_teams(input$year_filter)
      selectizeInput(ns("team_filter"), "Equipos (vacío = todos):",
                     choices = stats::setNames(t$abbreviation, t$full_name),
                     multiple = TRUE)
    })

    team_data <- reactive({
      req(input$year_filter, input$x_var, input$y_var)
      hitting  <- get_team_hitting(input$year_filter)
      pitching <- get_team_pitching(input$year_filter)
      std      <- get_standings(input$year_filter, scope = "league")
      req(input$x_var %in% names(hitting), input$y_var %in% names(pitching))

      team_analyze <- hitting[, c("team_id", "abbreviation", input$x_var)] %>%
        inner_join(pitching[, c("team_id", input$y_var)], by = "team_id") %>%
        left_join(std[, c("team_id", "pct")], by = "team_id") %>%
        transmute(Team = abbreviation, wPct = pct,
                  !!input$y_var := .data[[input$y_var]], !!input$x_var := .data[[input$x_var]])

      if (!is.null(input$team_filter) && length(input$team_filter) > 0) {
        team_analyze <- team_analyze %>% filter(Team %in% input$team_filter)
      }
      team_analyze
    })

    # Populate variable selectors (numeric columns only)
    observe({
      num_cols <- function(df) names(df)[vapply(df, is.numeric, TRUE)]
      vars_hit <- setdiff(num_cols(get_team_hitting(team_seasons[1])), "team_id")
      vars_pit <- setdiff(num_cols(get_team_pitching(team_seasons[1])), "team_id")
      updateSelectInput(session, "x_var", choices = vars_hit, selected = "OPS")
      updateSelectInput(session, "y_var", choices = vars_pit, selected = "ERA")
    })
      
    # Generate chart on demand
    chart_obj <- eventReactive(input$generate_chart, {
      df <- team_data()
      req(input$x_var, input$y_var)
      
      mean_x <- mean(df[[input$x_var]], na.rm=TRUE)
      mean_y <- mean(df[[input$y_var]], na.rm=TRUE)
      
      ggplot(df, aes(x = .data[[input$x_var]], y = .data[[input$y_var]], label = Team,
                     color = .data[[input$color_var]])) +
        geom_point(size=4) +
        geom_text(nudge_y = 0.002, check_overlap = TRUE) +
        geom_vline(xintercept = mean_x, linetype="dashed", color="gray50") +
        geom_hline(yintercept = mean_y, linetype="dashed", color="gray50") +
        scale_color_gradient(low="red", high="darkgreen") +
        labs(
          title = paste("LMB Teams:", input$y_var, "vs", input$x_var),
          subtitle = "Dashed lines = league averages",
          x = input$x_var,
          y = input$y_var,
          color = input$color_var
        ) +
        theme_lmb()
    })
    
    output$dynamic_chart <- renderPlot({
      chart_obj()
    })
    
    # Download chart as PNG
    output$download_chart <- downloadHandler(
      filename = function() {
        paste0("LMB_chart_", Sys.Date(), ".png")
      },
      content = function(file) {
        ggsave(file, plot = chart_obj(), width = 10, height = 7, dpi = 300)
      }
    )
    
    
    
    
  })
}
