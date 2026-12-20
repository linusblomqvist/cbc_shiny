library(shiny)
library(tidyverse)
library(scales)
library(plotly)

# load dataset
df <- readRDS("sb_cbc_df.rds")
df_effort <- readRDS("df_effort.rds")
tot_count_by_year <- readRDS("tot_count_by_year.rds")
tot_sp <- readRDS("tot_sp_df.rds")
species_notes <- readRDS("species_notes.rds")

# The tabs' names in the URL (the tabPanel values in ui.R). The first is the default.
tabs <- c("count-by-species", "effort", "total-species", "total-individuals", "data-processing")

# Define a server for the Shiny app
server <- function(input, output, session) {
  
  # The address bar shows the tab and, on the "Count by species" tab, the species:
  # "?tab=count-by-species&species=Willet" or "?tab=effort". Links with only a
  # species ("?species=Willet", used by the bosbc app) also work.
  # These hold what the address bar currently says, so that the observers below
  # can tell a change made by the user from one that came from the URL.
  url_tab <- reactiveVal(tabs[1])
  url_species <- reactiveVal("")
  
  # Address bar -> app: on page load and on the browser's back/forward buttons
  observeEvent(session$clientData$url_search, {
    query <- parseQueryString(session$clientData$url_search)
    
    tab <- query$tab
    if (is.null(tab) || !tab %in% tabs) tab <- tabs[1]
    url_tab(tab)
    updateNavbarPage(session, "tab", selected = tab)
    
    # On the other tabs the Species box is left as it is, for when the user returns
    if (tab == "count-by-species") {
      species <- query$species
      if (is.null(species) || !species %in% df$common_name) species <- ""
      url_species(species)
      updateSelectizeInput(session, "species", selected = species)
    }
  })
  
  # App -> address bar: each tab or species selected gets its own URL and history entry
  push_url <- function() {
    query <- paste0("?tab=", input$tab)
    if (input$tab == "count-by-species" && input$species != "") {
      query <- paste0(query, "&species=", URLencode(input$species, reserved = TRUE))
    }
    updateQueryString(query, mode = "push")
  }
  
  observeEvent(input$tab, {
    if (input$tab == url_tab()) return()
    url_tab(input$tab)
    push_url()
  }, ignoreInit = TRUE)
  
  # Nothing happens while the box is empty, so clearing it to type a new name
  # doesn't add a blank page to the browser history.
  observeEvent(input$species, {
    if (input$species == "" || input$species == url_species()) return()
    url_species(input$species)
    push_url()
  }, ignoreInit = TRUE)
  
  # Fill in the spot for the trendline plot
  output$trendline <- renderPlotly({
    validate(need(input$species, "Start typing a species name in the Species box to see its numbers on the count over the years."))
    species_df <- df %>%
      filter(common_name == input$species) %>%
      arrange(year)
    # Years with a count but blanks on both sides: the line can't show them
    lone_years <- species_df %>%
      filter(!is.na(count), is.na(lag(count)), is.na(lead(count)))
    
    ggplotly(
      species_df %>%
        ggplot(aes(x = year, y = count, group = 1)) +
        labs(title = input$species) +
        geom_line(size = 0.5) +
        geom_point(data = lone_years, size = 1) +
        theme_bw() +
        scale_x_continuous(breaks = seq(min(df$year, na.rm = TRUE), max(df$year, na.rm = TRUE), 10),
                           minor_breaks = seq(min(df$year, na.rm = TRUE), max(df$year, na.rm = TRUE), 1)) +
        theme(plot.title = element_text(hjust = 0.5),
              text = element_text(size = 12)) +
        # Start at 0 and show whole-number ticks only (no 0.2, 0.4... for rare species)
        scale_y_continuous(limits = c(0, NA),
                           breaks = function(lims) unique(floor(pretty(lims))))
    )
  })
  
  # Note under the plot, for species whose numbers have been adjusted
  # (written in scripts/1_data_processing.R). Nothing is shown for the rest.
  # Where a note cites Birds of Santa Barbara County, the book's title
  # (link_text) becomes a link to that species' account (link_url).
  output$species_note <- renderUI({
    req(input$species)
    row <- species_notes[species_notes$common_name == input$species, ]
    if (nrow(row) == 0) return(NULL)
    note <- row$note
    if (!is.na(row$link_url)) {
      start <- regexpr(row$link_text, note, fixed = TRUE)
      end <- start + nchar(row$link_text)
      # .noWS keeps a space from appearing between the link and a following full stop
      note <- tagList(substr(note, 1, start - 1),
                      tags$a(row$link_text, href = row$link_url, target = "_blank", .noWS = "outside"),
                      substr(note, end, nchar(note)))
    }
    tags$p(tags$strong("Note: "), note,
           style = "margin-top: 15px; color: #555555;")
  })

  # Effort plot
  output$effort <- renderPlotly({
    ggplotly(
      df_effort %>%
        ggplot(aes(x = year, y = hours)) +
        labs(y = "party-hours") +
        geom_line(size = 0.5) +
        scale_x_continuous(breaks = seq(min(df_effort$year, na.rm = TRUE), max(df_effort$year, na.rm = TRUE), 10),
                           minor_breaks = seq(min(df_effort$year, na.rm = TRUE),
                                              max(df_effort$year, na.rm = TRUE), 5)) +
        theme_bw() +
        theme(text = element_text(size = 12))
    )
  })
  
  # Total count plot
  output$tot_count <- renderPlotly({
    ggplotly(
      tot_count_by_year %>%
        rename(individuals = sum_by_year) %>%
        ggplot(aes(x = year, y = individuals)) +
        geom_line(size = 0.5) +
        ylim(0, NA) +
        labs(y = "total # individuals") +
        scale_x_continuous(breaks = seq(1960, 2020, 10),
                           minor_breaks = seq(min(tot_count_by_year$year, na.rm = TRUE),
                                              max(tot_count_by_year$year, na.rm = TRUE), 5)) +
        theme_bw() +
        theme(text = element_text(size = 12))
    )
  })
  
  # Total species plot
  output$tot_sp <- renderPlotly({
    ggplotly(
      tot_sp %>%
        rename(species = tot_sp_by_year) %>%
        ggplot(aes(x = year, y = species)) +
        geom_line(size = 0.5) +
        ylim(0, NA) +
        labs(y = "total # species") +
        scale_x_continuous(breaks = seq(1960, 2020, 10),
                           minor_breaks = seq(min(tot_sp$year, na.rm = TRUE),
                                              max(tot_sp$year, na.rm = TRUE), 5)) +
        theme_bw() +
        theme(text = element_text(size = 12))
    )
  })
}
