library(shiny)
library(httr)
library(jsonlite)
library(tidyverse)
library(glue)
library(viridis)

# load in data from github
get_output_files <- function() {
  url <- "https://api.github.com/repos/DFO-NOAA-Pacific/autogen-wc-indices/contents/output?ref=autogen-results"
  res <- httr::GET(url)
  stop_for_status(res)
  files <- content(res, as = "parsed", simplifyVector = TRUE)
  csv_files <- files$name[grepl("\\.csv$", files$name)]
  csv_files
}

get_raw_url <- function(folder, file) {
  file <- URLencode(file)
  glue("https://raw.githubusercontent.com/DFO-NOAA-Pacific/autogen-wc-indices/autogen-results/{folder}/{file}")
}

load_all_output_data <- function() {
  message("Fetching output files...")
  files <- get_output_files()
  purrr::map_dfr(files, function(f) {
    url <- get_raw_url("output", f)
    tryCatch({
      readr::read_csv(url, show_col_types = FALSE) |> mutate(file_name = f)
    }, error = function(e) {
      warning(glue("Failed to read {f}"))
      NULL
    })
  })
}

load_sanity_data <- function() {
  files <- paste0("sanity_", 1:41, ".csv")
  purrr::map_dfr(seq_along(files), function(i) {
    file <- files[i]
    url <- get_raw_url("diagnostics", file)
    tryCatch({
      readr::read_csv(url, show_col_types = FALSE) |>
        mutate(index_id = i) |>
        select(index_id, all_ok)
    }, error = function(e) {
      warning(glue("Failed to read {file}"))
      tibble(index_id = i, all_ok = NA)
    })
  })
}

# magma color palette
get_index_colors <- function(index_levels) {
  n <- length(index_levels)
  pal <- viridis::magma(n + 1, begin = 0.2, end = 0.8)[2:(n + 1)]
  names(pal) <- index_levels
  if ("Coastwide" %in% names(pal)) {
    pal["Coastwide"] <- "#000000"  # black for Coastwide
  }
  pal
}

# --- Load data once on startup ---
all_output_data <- load_all_output_data()
sanity_results <- load_sanity_data()

# Join sanity check results and filter
all_output_data <- left_join(all_output_data, sanity_results, by = "index_id")

# Identify species/index_id combinations that pass sanity check
valid_species <- all_output_data |>
  group_by(common_name, index_id) |>
  summarise(all_ok_species = all(all_ok == TRUE), .groups = "drop") |>
  filter(all_ok_species) |>
  mutate(species_label = paste0(common_name, " (", index_id, ")"))

# Add species_label and filter to those that pass
all_output_data <- all_output_data |>
  mutate(species_label = paste0(common_name, " (", index_id, ")")) |>
  filter(species_label %in% valid_species$species_label)

species_list <- sort(unique(all_output_data$species_label))

# --- UI ---
ui <- fluidPage(
  titlePanel("Index Viewer"),
  sidebarLayout(
    sidebarPanel(
      selectInput("species", "Choose a species + model:", choices = species_list),
      selectInput("plot_type", "Plot:",
                  choices = c("Ln Biomass", "Biomass", "Biomass weighted depth"),
                  selected = "Ln Biomass")
    ),
    mainPanel(
      plotOutput("index_plot", height = "600px")
    )
  )
)

# --- Server ---
server <- function(input, output, session) {

  filtered_data <- reactive({
    req(input$species)
    selected_id <- as.integer(stringr::str_extract(input$species, "\\d+"))
    all_output_data |>
      filter(index_id == selected_id) |>
      mutate(index = forcats::fct_relevel(index, "Coastwide"))
  })

  depth_data <- reactive({
    req(input$species)
    selected_id <- as.integer(stringr::str_extract(input$species, "\\d+"))
    selected_name <- stringr::str_extract(input$species, "^[^()]+") |> str_trim()
    depth_file <- glue("biomass_weighted_depth_{selected_name}_{selected_id}.csv")
    url <- get_raw_url("output", depth_file)
    tryCatch({
      readr::read_csv(url, show_col_types = FALSE)
    }, error = function(e) {
      warning(glue("Depth file not found: {depth_file}"))
      NULL
    })
  })

  output$index_plot <- renderPlot({
    req(input$plot_type)

    if (input$plot_type == "Biomass weighted depth") {
      df <- depth_data()
      req(!is.null(df), nrow(df) > 0)

      mycol <- viridis::magma(1, begin = 0.2, end = 0.8)
      ggplot(df, aes(x = year, y = mean_depth)) +
        geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = mycol, alpha = 0.3) +
        geom_line(color = mycol) +
        theme_minimal() +
        labs(y = "Mean depth (m)", x = "Year")
    } else {
      df <- filtered_data()
      req(nrow(df) > 0)
      color_map <- get_index_colors(levels(df$index))

      if (input$plot_type == "Ln Biomass") {
        ggplot(df, aes(x = year, y = log_est, group = index)) +
          geom_ribbon(aes(ymin = log_est - 2 * se, ymax = log_est + 2 * se, fill = index), alpha = 0.3) +
          geom_line(aes(color = index)) +
          facet_wrap(~ index, scales = "free") +
          scale_color_manual(values = color_map, guide = "none") +
          scale_fill_manual(values = color_map, guide = "none") +
          theme_minimal() +
          labs(y = "log-biomass", x = "Year")
      } else {
        ggplot(df, aes(x = year, y = est, group = index)) +
          geom_ribbon(aes(ymin = lwr, ymax = upr, fill = index), alpha = 0.3) +
          geom_line(aes(color = index)) +
          facet_wrap(~ index, scales = "free") +
          scale_color_manual(values = color_map, guide = "none") +
          scale_fill_manual(values = color_map, guide = "none") +
          theme_minimal() +
          labs(y = "Biomass", x = "Year")
      }
    }
  })
}

# --- Run app ---
shinyApp(ui, server)
