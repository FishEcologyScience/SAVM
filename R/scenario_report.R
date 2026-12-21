#' Render the scenario comparison report as a PDF
#'
#' @description Renders the template `inst/report/scenario_report.qmd` with
#' Quarto and Typst. The template holds the layout, the headings, and the
#' fixed text; this function builds the content: the figures, and the
#' Markdown tables the template includes. The report presents outputs only:
#' the summary of each scenario, the changes from the base, the settings, the
#' distribution of predicted cover, and the map of each scenario. Quarto runs
#' no R code, so it needs no R package.
#'
#' @param scenarios The saved scenarios, a named list
#' @param base_name Name of the base scenario
#' @param file Path of the PDF to write
#' @param id_cols Identifier column names, as returned by `id_columns()`
#' @param format Quarto format to render to, such as the format of a Typst
#' extension placed in `inst/report/_extensions/`; `NULL` uses the format of
#' the template
#' @return `file`, invisibly
#' @noRd
render_scenario_report <- function(
  scenarios,
  base_name,
  file,
  id_cols = "id_point",
  format = NULL
) {
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) {
    stop(
      "The PDF report needs Quarto (https://quarto.org), which is not installed.",
      call. = FALSE
    )
  }

  # The base first
  scenarios <- scenarios[c(base_name, setdiff(names(scenarios), base_name))]

  # A copy of the template folder, where the content is written
  dir <- tempfile("scenario_report_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file.copy(
    list.files(app_sys("report"), full.names = TRUE, all.files = TRUE, no.. = TRUE),
    dir,
    recursive = TRUE
  )

  # Figures
  for (i in seq_along(scenarios)) {
    ggplot2::ggsave(
      file.path(dir, sprintf("map_%d.png", i)),
      scenario_map_plot(scenarios[[i]]),
      width = 6.5,
      height = 3.6,
      dpi = 200,
      bg = "white"
    )
  }
  ggplot2::ggsave(
    file.path(dir, "distribution.png"),
    scenario_distribution_plot(scenarios),
    width = 6.5,
    height = 1 + 1.4 * length(scenarios),
    dpi = 200,
    bg = "white"
  )

  # Content included by the template
  summaries <- do.call(rbind, lapply(scenarios, scenario_summary))
  summary_table <- data.frame(
    Scenario = summaries$scenario,
    Points = summaries$n_points,
    `In water` = summaries$n_water,
    `On land` = summaries$n_land,
    `With SAV` = summaries$n_sav,
    `Mean cover (%)` = round(summaries$mean_cover, 1),
    check.names = FALSE
  )
  maps <- unlist(lapply(seq_along(scenarios), function(i) {
    c(
      sprintf("### %s", md_escape(scenarios[[i]]$name)),
      "",
      sprintf("![](map_%d.png){width=100%%}", i),
      ""
    )
  }))
  content <- list(
    `_intro.md` = sprintf("Base scenario: %s.", md_escape(base_name)),
    `_summary.md` = md_table(summary_table),
    `_changes.md` = if (length(scenarios) > 1) {
      md_table(change_counts_table(scenarios))
    } else {
      "Only one scenario was saved."
    },
    `_settings.md` = md_table(scenario_settings_table(scenarios)),
    `_maps.md` = maps
  )
  for (name in names(content)) {
    writeLines(content[[name]], file.path(dir, name))
  }

  # Render
  subtitle <- sprintf(
    "SAVM %s, %s",
    utils::packageVersion("SAVM"),
    format(Sys.Date(), "%Y-%m-%d")
  )
  output <- system2(
    quarto,
    c(
      "render",
      shQuote(file.path(dir, "scenario_report.qmd")),
      if (!is.null(format)) c("--to", shQuote(format)),
      "--metadata",
      shQuote(paste0("subtitle:", subtitle))
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  pdf <- file.path(dir, "scenario_report.pdf")
  if (!file.exists(pdf)) {
    stop(
      "Quarto could not render the report:\n",
      paste(utils::tail(output, 10), collapse = "\n"),
      call. = FALSE
    )
  }
  file.copy(pdf, file, overwrite = TRUE)
  invisible(file)
}


#' Map of the predicted cover of a scenario, on its water polygon
#' @noRd
scenario_map_plot <- function(scenario) {
  pts <- scenario_points(scenario)
  pts$cover_shown <- ifelse(pts$in_water %in% FALSE, NA, pts$cover)
  area <- sf::st_bbox(sf::st_buffer(sf::st_as_sfc(sf::st_bbox(pts)), 1000))

  map <- ggplot2::ggplot()
  polygon <- scenario$fetch_params$polygon
  if (!is.null(polygon)) {
    water <- sf::st_transform(sf::st_geometry(polygon), sf::st_crs(pts))
    water <- suppressWarnings(sf::st_crop(sf::st_make_valid(water), area))
    map <- map +
      ggplot2::geom_sf(data = water, fill = "#cfe8f3", color = "#6baed6")
  }
  map +
    ggplot2::geom_sf(
      data = pts,
      ggplot2::aes(fill = .data$cover_shown),
      shape = 21,
      size = 2.6,
      color = "#333333",
      stroke = 0.3
    ) +
    ggplot2::scale_fill_viridis_c(
      limits = c(0, 100),
      na.value = "#9e9e9e",
      name = "Cover (%)"
    ) +
    ggplot2::coord_sf(
      xlim = area[c("xmin", "xmax")],
      ylim = area[c("ymin", "ymax")],
      expand = FALSE
    ) +
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      panel.background = ggplot2::element_rect(fill = "#f2efe9", color = NA),
      panel.grid = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(size = 7)
    )
}


#' Histograms of the predicted cover of each scenario
#' @noRd
scenario_distribution_plot <- function(scenarios) {
  cover <- do.call(
    rbind,
    lapply(scenarios, function(scenario) {
      pts <- sf::st_drop_geometry(scenario_points(scenario))
      data.frame(
        scenario = scenario$name,
        cover = pts$cover[!pts$in_water %in% FALSE]
      )
    })
  )
  cover$scenario <- factor(
    cover$scenario,
    levels = vapply(scenarios, `[[`, character(1), "name")
  )
  ggplot2::ggplot(cover, ggplot2::aes(x = .data$cover)) +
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
    ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      strip.text = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )
}


#' Counts of the changes of each scenario from the base, the first scenario
#' @noRd
change_counts_table <- function(scenarios) {
  levels <- c(
    "Moved to land",
    "Moved to water",
    "SAV gained",
    "SAV lost",
    "Cover up",
    "Cover down",
    "No change"
  )
  rows <- lapply(scenarios[-1], function(scenario) {
    changes <- compare_to_base(scenarios[[1]], scenario)$change
    counts <- as.integer(table(factor(changes, levels = levels)))
    stats::setNames(as.list(counts), levels)
  })
  counts <- do.call(rbind.data.frame, c(rows, make.row.names = FALSE))
  names(counts) <- levels
  data.frame(
    Scenario = vapply(scenarios[-1], `[[`, character(1), "name"),
    counts,
    check.names = FALSE
  )
}


#' The settings of each scenario, one column per scenario
#' @noRd
scenario_settings_table <- function(scenarios) {
  value <- function(x) {
    if (is.null(x) || length(x) == 0) "" else paste(x, collapse = ", ")
  }
  settings <- lapply(scenarios, function(scenario) {
    fetch <- scenario$fetch_params
    depth <- scenario$depth_params
    model <- scenario$model_params
    depth_text <- if (is.null(depth)) {
      "From the uploaded file"
    } else if (identical(depth$method, "constant")) {
      paste("Constant,", depth$constant_value, "m")
    } else {
      depth$raster_file
    }
    c(
      `Water polygon` = value(fetch$polygon_name),
      `Maximum fetch distance (km)` = value(fetch$max_dist),
      `Bearings` = if (isTRUE(fetch$used_wind_weights)) {
        "From the wind weights file"
      } else {
        value(fetch$n_bearings)
      },
      `Depth` = depth_text,
      `Presence/absence model` = model_method_label(model$method_pa),
      `Cover model` = model_method_label(model$method_cover),
      `Presence threshold` = value(model$pa_threshold),
      `Substrate` = value(model$substrate_column),
      `Secchi depth` = value(model$secchi_column),
      `Limitation` = value(model$limitation_column)
    )
  })
  data.frame(
    Setting = names(settings[[1]]),
    stats::setNames(
      as.data.frame(settings, check.names = FALSE),
      vapply(scenarios, `[[`, character(1), "name")
    ),
    check.names = FALSE
  )
}


#' A data frame as a Markdown pipe table
#' @noRd
md_table <- function(df) {
  cells <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    md_escape(x)
  }
  header <- paste0("| ", paste(cells(names(df)), collapse = " | "), " |")
  # Pandoc sizes the columns of a wide table by the number of dashes of this
  # line: one per character of the longest cell, the header included
  widths <- vapply(
    seq_along(df),
    function(j) max(3L, nchar(c(cells(names(df)[j]), cells(df[[j]])))),
    integer(1)
  )
  align <- paste0(
    "|",
    paste(
      ifelse(
        vapply(df, is.numeric, logical(1)),
        paste0(strrep("-", widths), ":"),
        paste0(":", strrep("-", widths))
      ),
      collapse = "|"
    ),
    "|"
  )
  body <- apply(
    as.data.frame(lapply(df, cells), check.names = FALSE),
    1,
    function(row) paste0("| ", paste(row, collapse = " | "), " |")
  )
  c(header, align, body)
}


#' Escape the Markdown characters of user text
#' @noRd
md_escape <- function(x) {
  gsub("([\\\\`*_{}\\[\\]<>#|$@])", "\\\\\\1", x, perl = TRUE)
}
