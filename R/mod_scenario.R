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
  tagList(
    fluidRow(
      column(
        4,
        bs4Dash::box(
          title = tags$span(icon("floppy-disk"), " Save the current run"),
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
              "On '2. Fetch Calculation', choose the water polygon of the",
              "scenario and calculate fetch."
            ),
            tags$li(
              "If the depth differs, extract it again on '3. Depth Extraction'."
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
          title = tags$span(icon("layer-group"), " Saved scenarios"),
          status = "info",
          solidHeader = TRUE,
          width = NULL,
          conditionalPanel(
            condition = sprintf("output['%s'] == false", ns("has_scenarios")),
            div(
              style = "text-align: center; padding: 40px;",
              icon("layer-group", "fa-3x", style = "color: #ccc;"),
              h4("No scenario saved yet", style = "color: #ccc;"),
              p(
                "Run the workflow once and save it: the first scenario saved",
                "is the base the others are compared with.",
                style = "color: #999;"
              )
            )
          ),
          conditionalPanel(
            condition = sprintf("output['%s'] == true", ns("has_scenarios")),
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
  })
}
