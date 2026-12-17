# Start the UFlu master app. Run from the repo root:  Rscript tools/run_master.R
# Reads UFLU_RELAY_URL / UFLU_RELAY_TOKEN from master/.Renviron (never committed).
if (file.exists("master/.Renviron")) readRenviron("master/.Renviron")
setwd("master")
shiny::runApp(".", port = 7000, launch.browser = TRUE)
