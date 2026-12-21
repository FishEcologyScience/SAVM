#' Scenario Module UI Function
#'
#' @description A shiny Module to save complete runs as scenarios, to be
#' compared.
#'
#' @param id Internal parameter for {shiny}.
#'
#' @noRd
mod_scenario_ui <- function(id) {
  ns <- NS(id)

  # Shown in the comparison tabs until a scenario is saved
  no_scenario <- function() {
    conditionalPanel(
      condition = sprintf("output['%s'] == false", ns("has_scenarios")),
      div(
        style = "text-align: center; padding: 40px;",
        icon("layer-group", "fa-3x", style = "color: #ccc;"),
        h4("No scenario saved yet", style = "color: #ccc;"),
        p(
          "Save a run on the 'Saved scenarios' tab to compare scenarios.",
          style = "color: #999;"
        )
      )
    )
  }
  with_scenarios <- function(...) {
    conditionalPanel(
      condition = sprintf("output['%s'] == true", ns("has_scenarios")),
      ...
    )
  }

  tagList(
    # The download sits in the box tools, as in the Data Explorer
    htmltools::tagQuery(
      bs4Dash::tabBox(
        id = ns("scenario_tabs"),
        width = NULL,
        title = tags$span(icon("layer-group"), " Scenarios"),

        # Saved scenarios tab: save the current run, manage the saved ones
        tabPanel(
          title = tagList(icon("floppy-disk"), "Saved scenarios"),
          value = "saved",
          fluidRow(
            column(
              4,
              bs4Dash::box(
                title = "Save the current run",
                status = "primary",
                solidHeader = TRUE,
                width = NULL,
                uiOutput(ns("run_status")),
                textInput(
                  ns("scenario_name"),
                  "Scenario name:",
                  placeholder = "Scenario 1"
                ),
                actionButton(
                  ns("save_scenario"),
                  "Save as scenario",
                  class = "btn-primary btn-block",
                  icon = icon("floppy-disk")
                ),
                hr(),
                h5(strong("To add a scenario")),
                tags$ol(
                  tags$li(
                    "On '2. Fetch Calculation', choose the water polygon of",
                    "the scenario and calculate fetch."
                  ),
                  tags$li(
                    "If the depth differs, extract it again on",
                    "'3. Depth Extraction'."
                  ),
                  tags$li("Apply the model again on '4. Model Application'."),
                  tags$li("Save the run here.")
                ),
                helpText(
                  sprintf(
                    "Up to %d scenarios, the base included. Scenarios are kept for",
                    max_scenarios()
                  ),
                  "this session only, and cleared when new data is loaded."
                )
              )
            ),
            column(
              8,
              bs4Dash::box(
                title = "Saved scenarios",
                status = "info",
                solidHeader = TRUE,
                width = NULL,
                conditionalPanel(
                  condition = sprintf(
                    "output['%s'] == false",
                    ns("has_scenarios")
                  ),
                  div(
                    style = "text-align: center; padding: 40px;",
                    icon("layer-group", "fa-3x", style = "color: #ccc;"),
                    h4("No scenario saved yet", style = "color: #ccc;"),
                    p(
                      "Run the workflow once and save it: the first scenario",
                      "saved is the base the others are compared with.",
                      style = "color: #999;"
                    )
                  )
                ),
                with_scenarios(
                  DT::DTOutput(ns("scenario_table")),
                  br(),
                  fluidRow(
                    column(
                      4,
                      actionButton(
                        ns("set_base"),
                        "Set as base",
                        class = "btn-outline-primary btn-block",
                        icon = icon("flag")
                      )
                    ),
                    column(
                      4,
                      actionButton(
                        ns("rename_scenario"),
                        "Rename",
                        class = "btn-outline-secondary btn-block",
                        icon = icon("pen")
                      )
                    ),
                    column(
                      4,
                      actionButton(
                        ns("delete_scenario"),
                        "Delete",
                        class = "btn-outline-danger btn-block",
                        icon = icon("trash")
                      )
                    )
                  )
                )
              )
            )
          )
        ),

        # Map tab
        tabPanel(
          title = tagList(icon("map"), "Map"),
          value = "map",
          no_scenario(),
          with_scenarios(
            helpText(
              "Predicted SAV cover after the post-hoc treatment; points on",
              "land in grey. Switch scenarios with the layer control at the",
              "top right of the map."
            ),
            leaflet::leafletOutput(ns("compare_map"), height = "600px")
          )
        ),

        # Distributions tab
        tabPanel(
          title = tagList(icon("chart-bar"), "Distributions"),
          value = "distributions",
          no_scenario(),
          with_scenarios(
            helpText(
              "Predicted SAV cover of the points in the water, for each",
              "scenario."
            ),
            plotOutput(ns("compare_distribution"), height = "auto")
          )
        ),

        # Changes tab
        tabPanel(
          title = tagList(icon("code-compare"), "Changes from the base"),
          value = "changes",
          no_scenario(),
          with_scenarios(
            conditionalPanel(
              condition = sprintf("output['%s'] == false", ns("can_compare")),
              helpText("Save a second scenario to compare it with the base.")
            ),
            conditionalPanel(
              condition = sprintf("output['%s'] == true", ns("can_compare")),
              selectInput(
                ns("compare_with"),
                "Scenario compared with the base:",
                choices = NULL
              ),
              uiOutput(ns("change_counts")),
              DT::DTOutput(ns("change_table"))
            )
          )
        )
      )
      # Only the tools of the tab box, the first in the page; not those of
      # the boxes inside its tabs
    )$find(".card-tools")$filter(function(x, i) i == 1)$prepend(
      tags$a(
        id = ns("download_report"),
        class = "btn btn-tool shiny-download-link",
        href = "",
        target = "_blank",
        download = NA,
        title = "Summaries, settings, distributions, and maps of all scenarios",
        icon("file-pdf"),
        "Report (PDF)"
      ),
      tags$a(
        id = ns("download_scenarios"),
        class = "btn btn-tool shiny-download-link",
        href = "",
        target = "_blank",
        download = NA,
        title = "All scenarios in one table, with the column descriptions",
        icon("download"),
        "Download all scenarios (CSV, zipped)"
      )
    )$allTags()
  )
}

#' Scenario Module Server Function
#'
#' @param id Internal parameter for {shiny}.
#' @param app_data Reactive values object from main app
#'
#' @noRd
mod_scenario_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    scenarios <- reactive({
      if (is.null(app_data$scenarios)) list() else app_data$scenarios
    })
    status <- reactive(results_status(app_data))

    default_name <- reactive({
      taken <- names(scenarios())
      i <- length(taken) + 1
      while (paste("Scenario", i) %in% taken) {
        i <- i + 1
      }
      paste("Scenario", i)
    })

    observe({
      updateTextInput(session, "scenario_name", placeholder = default_name())
    })

    # Status of the current run
    output$run_status <- renderUI({
      depth <- app_data$depth_params
      depth_text <- if (is.null(depth)) {
        "from the uploaded file"
      } else if (identical(depth$method, "constant")) {
        paste("constant,", depth$constant_value, "m")
      } else {
        depth$raster_file
      }
      fetch_text <- if (is.null(app_data$fetch_params)) {
        "not calculated"
      } else {
        app_data$fetch_params$polygon_name
      }
      current <- status()$current

      tagList(
        p(strong("Water polygon:"), fetch_text),
        p(strong("Depth:"), depth_text),
        div(
          class = if (current) "alert alert-success" else "alert alert-warning",
          icon(if (current) "check-circle" else "exclamation-triangle"),
          status()$message
        )
      )
    })

    # Saving is possible only when the run is complete and up to date
    observe({
      shinyjs::toggleState(
        "save_scenario",
        condition = status()$current &&
          length(scenarios()) < max_scenarios()
      )
    })

    observeEvent(input$save_scenario, {
      req(status()$current)
      if (length(scenarios()) >= max_scenarios()) {
        showNotification(
          sprintf("Up to %d scenarios can be saved.", max_scenarios()),
          type = "error"
        )
        return()
      }

      name <- trimws(input$scenario_name)
      if (!nzchar(name)) {
        name <- default_name()
      }
      if (name %in% names(scenarios())) {
        showNotification(
          sprintf("A scenario is already named '%s'.", name),
          type = "error"
        )
        return()
      }

      scenario <- new_scenario(app_data, name)
      same <- same_settings_as(scenario, scenarios())
      if (!is.null(same)) {
        showNotification(
          sprintf(
            "This run has the same settings as '%s'. Change the water polygon or another setting, and run again.",
            same
          ),
          type = "warning",
          duration = 8
        )
        return()
      }

      updated <- scenarios()
      updated[[name]] <- scenario
      app_data$scenarios <- updated
      if (is.null(app_data$base_scenario)) {
        app_data$base_scenario <- name
      }
      updateTextInput(session, "scenario_name", value = "")
      track_event(
        session,
        "scenario_saved",
        n_points = nrow(scenario$results)
      )
      showNotification(
        sprintf("Scenario '%s' saved.", name),
        type = "message",
        duration = 3
      )
    })

    # New data makes the saved scenarios incomparable: clear them
    observeEvent(
      app_data$data_timestamp,
      {
        if (length(scenarios()) > 0) {
          n <- length(scenarios())
          app_data$scenarios <- list()
          app_data$base_scenario <- NULL
          showNotification(
            sprintf(
              "%d saved scenario%s cleared, as new data was loaded.",
              n,
              if (n > 1) "s were" else " was"
            ),
            type = "warning",
            duration = 6
          )
        }
      },
      ignoreNULL = FALSE,
      ignoreInit = TRUE
    )

    # Saved scenarios
    output$has_scenarios <- reactive(length(scenarios()) > 0)
    outputOptions(output, "has_scenarios", suspendWhenHidden = FALSE)

    output$scenario_table <- DT::renderDT({
      req(length(scenarios()) > 0)
      summaries <- do.call(rbind, lapply(scenarios(), scenario_summary))
      table <- data.frame(
        Scenario = summaries$scenario,
        Base = ifelse(
          summaries$scenario %in% app_data$base_scenario,
          "Base",
          ""
        ),
        `Water polygon` = summaries$water_polygon,
        Points = summaries$n_points,
        `In water` = summaries$n_water,
        `On land` = summaries$n_land,
        `With SAV` = summaries$n_sav,
        `Mean cover (%)` = round(summaries$mean_cover, 1),
        check.names = FALSE
      )
      DT::datatable(
        table,
        rownames = FALSE,
        selection = "single",
        options = list(dom = "t", ordering = FALSE, scrollX = TRUE),
        class = "cell-border stripe"
      )
    })

    selected_name <- reactive({
      row <- input$scenario_table_rows_selected
      if (length(row) == 1 && row <= length(scenarios())) {
        names(scenarios())[row]
      } else {
        NULL
      }
    })

    observe({
      for (button in c("set_base", "rename_scenario", "delete_scenario")) {
        shinyjs::toggleState(button, condition = !is.null(selected_name()))
      }
    })

    observeEvent(input$set_base, {
      req(selected_name())
      app_data$base_scenario <- selected_name()
    })

    observeEvent(input$rename_scenario, {
      req(selected_name())
      showModal(modalDialog(
        title = "Rename scenario",
        textInput(ns("new_name"), "New name:", value = selected_name()),
        easyClose = TRUE,
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirm_rename"), "Rename", class = "btn-primary")
        )
      ))
    })

    observeEvent(input$confirm_rename, {
      old <- selected_name()
      new <- trimws(input$new_name)
      req(old)
      if (!nzchar(new) || (new != old && new %in% names(scenarios()))) {
        showNotification(
          "Choose a name that no other scenario has.",
          type = "error"
        )
        return()
      }
      updated <- scenarios()
      updated[[old]]$name <- new
      names(updated)[names(updated) == old] <- new
      app_data$scenarios <- updated
      if (identical(app_data$base_scenario, old)) {
        app_data$base_scenario <- new
      }
      removeModal()
    })

    observeEvent(input$delete_scenario, {
      req(selected_name())
      showModal(modalDialog(
        title = "Delete scenario",
        sprintf("Delete scenario '%s'? This cannot be undone.", selected_name()),
        easyClose = TRUE,
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirm_delete"), "Delete", class = "btn-danger")
        )
      ))
    })

    observeEvent(input$confirm_delete, {
      name <- selected_name()
      req(name)
      updated <- scenarios()
      updated[[name]] <- NULL
      app_data$scenarios <- updated
      if (identical(app_data$base_scenario, name)) {
        app_data$base_scenario <- if (length(updated) > 0) {
          names(updated)[1]
        } else {
          NULL
        }
      }
      removeModal()
    })

    # Comparison --------------------------------------------------------

    base <- reactive({
      req(length(scenarios()) > 0)
      base_name <- app_data$base_scenario
      if (is.null(base_name) || !base_name %in% names(scenarios())) {
        base_name <- names(scenarios())[1]
      }
      scenarios()[[base_name]]
    })

    output$compare_map <- leaflet::renderLeaflet({
      req(length(scenarios()) > 0)
      id_cols <- id_columns(app_data)
      pal <- leaflet::colorNumeric("viridis", domain = c(0, 100))
      map <- leaflet::leaflet() |>
        add_basemap()

      # The base first, so that it shows when the map opens
      ordered <- c(base()$name, setdiff(names(scenarios()), base()$name))
      for (name in ordered) {
        pts <- scenario_points(scenarios()[[name]], id_cols) |>
          sf::st_transform(4326)
        id_label <- if (length(id_cols) > 1) pts[[id_cols[2]]] else pts$id_point
        label <- ifelse(
          pts$in_water %in% FALSE,
          sprintf("%s: on land", id_label),
          sprintf(
            "%s: cover %.0f%%, fetch %.2f km",
            id_label,
            pts$cover,
            pts$fetch_km
          )
        )
        color <- ifelse(
          is.na(pts$cover) | pts$in_water %in% FALSE,
          "#9e9e9e",
          pal(pmin(pmax(pts$cover, 0), 100))
        )
        map <- leaflet::addCircleMarkers(
          map,
          data = pts,
          radius = 6,
          stroke = TRUE,
          color = "#333333",
          weight = 1,
          fillColor = color,
          fillOpacity = 0.9,
          label = label,
          group = name
        )
      }
      map |>
        leaflet::addLegend(
          pal = pal,
          values = c(0, 100),
          title = "Cover (%)",
          position = "bottomright"
        ) |>
        leaflet::addLayersControl(
          baseGroups = ordered,
          options = leaflet::layersControlOptions(collapsed = FALSE)
        )
    })

    output$compare_distribution <- renderPlot(
      {
        req(length(scenarios()) > 0)
        cover <- do.call(
          rbind,
          lapply(scenarios(), function(scenario) {
            pts <- sf::st_drop_geometry(scenario_points(scenario))
            data.frame(
              scenario = scenario$name,
              cover = pts$cover[!pts$in_water %in% FALSE]
            )
          })
        )
        cover$scenario <- factor(cover$scenario, levels = names(scenarios()))
        ggplot2::ggplot(cover, ggplot2::aes(x = cover)) +
          ggplot2::geom_histogram(
            binwidth = 5,
            boundary = 0,
            fill = "#2c7fb8",
            color = "white",
            na.rm = TRUE
          ) +
          ggplot2::facet_wrap(~scenario, ncol = 1) +
          ggplot2::scale_x_continuous(limits = c(0, 100)) +
          ggplot2::labs(x = "Predicted SAV cover (%)", y = "Number of points") +
          ggplot2::theme_minimal(base_size = 14) +
          ggplot2::theme(
            strip.text = ggplot2::element_text(size = 15, face = "bold"),
            panel.grid.minor = ggplot2::element_blank()
          )
      },
      height = function() 120 + 180 * max(1, length(scenarios()))
    )

    output$can_compare <- reactive(length(scenarios()) > 1)
    outputOptions(output, "can_compare", suspendWhenHidden = FALSE)

    observe({
      others <- setdiff(names(scenarios()), base()$name)
      selected <- if (isTRUE(input$compare_with %in% others)) {
        input$compare_with
      } else {
        others[1]
      }
      updateSelectInput(
        session,
        "compare_with",
        choices = others,
        selected = selected
      )
    })

    comparison <- reactive({
      req(input$compare_with %in% names(scenarios()))
      compare_to_base(
        base(),
        scenarios()[[input$compare_with]],
        id_columns(app_data)
      )
    })

    output$change_counts <- renderUI({
      counts <- table(factor(
        comparison()$change,
        levels = c(
          "Moved to land",
          "Moved to water",
          "SAV gained",
          "SAV lost",
          "Cover up",
          "Cover down",
          "No change"
        )
      ))
      counts <- counts[counts > 0]
      p(
        strong(paste0("Compared with '", base()$name, "':")),
        paste(sprintf("%s: %d", names(counts), counts), collapse = "; ")
      )
    })

    output$change_table <- DT::renderDT({
      table <- comparison() |>
        dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ round(.x, 2)))
      names(table) <- c(
        setdiff(names(table), c(
          "fetch_km_base", "fetch_km_scenario", "presence_base",
          "presence_scenario", "cover_base", "cover_scenario", "change"
        )),
        "Fetch, base (km)",
        "Fetch, scenario (km)",
        "SAV, base",
        "SAV, scenario",
        "Cover, base (%)",
        "Cover, scenario (%)",
        "Change"
      )
      DT::datatable(
        table,
        rownames = FALSE,
        filter = "top",
        options = list(pageLength = 10, dom = "tip", scrollX = TRUE),
        class = "cell-border stripe"
      )
    })

    output$download_report <- downloadHandler(
      filename = function() {
        paste0("sav_scenarios_report_", Sys.Date(), ".pdf")
      },
      content = function(file) {
        req(length(scenarios()) > 0)
        shinycssloaders::showPageSpinner(
          background = "#cccccccc",
          color = "#333333",
          caption = "Writing the report",
          image = "www/img/insil.gif",
          image.width = "200",
          image.height = "200"
        )
        on.exit(shinycssloaders::hidePageSpinner(), add = TRUE)
        tryCatch(
          render_scenario_report(
            scenarios(),
            base()$name,
            file,
            id_columns(app_data)
          ),
          error = function(e) {
            showNotification(
              paste("The report could not be written:", conditionMessage(e)),
              type = "error",
              duration = 10
            )
            stop(e)
          }
        )
        track_event(session, "download_report")
      },
      contentType = "application/pdf"
    )

    output$download_scenarios <- downloadHandler(
      filename = function() {
        paste0("sav_scenarios_", Sys.Date(), ".zip")
      },
      content = function(file) {
        req(length(scenarios()) > 0)
        write_export_zip(
          list(
            sav_scenarios.csv = scenarios_export_data(
              scenarios(),
              id_columns(app_data)
            )
          ),
          file
        )
        track_event(session, "download_scenarios")
      },
      contentType = "application/zip"
    )
  })
}
