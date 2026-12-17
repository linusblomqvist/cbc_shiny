# Load shiny package
library(shiny)
setwd("~/Documents/cbc_shiny/cbc_shiny")


# Run app
source("server.R")
source("ui.R")
shinyApp(ui, server)

# Publish app
# The folder and files are named so that the deploy doesn't depend on the
# working directory and can't pick up stray files. Add any new file the app
# reads (e.g. a new .rds from 1_data_processing.R) to appFiles.
library(rsconnect)
deployApp(
  appDir = "~/Documents/cbc_shiny/cbc_shiny",
  appFiles = c("server.R", "ui.R", "google-analytics.Rhtml",
               "sb_cbc_df.rds", "tot_sp_df.rds", "tot_count_by_year.rds",
               "df_effort.rds", "species_notes.rds")
)

