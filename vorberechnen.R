# Berechnet app/data/cache.rds fuer die App (Funktionen in app/R/vorberechnung.R).
# Aufruf im Repo-Root:  Rscript vorberechnen.R
# Laeuft automatisch im GitHub-Workflow "Daten vorberechnen" (nach jedem Scrape und bei Code-Aenderungen).

setwd("app")
suppressPackageStartupMessages(library(dplyr))
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

games_file <- file.path("data", "games.csv")
cache_file <- file.path("data", "cache.rds")

# Nichts tun, wenn der Cache schon zu Daten und Code passt (vermeidet leere Commits)
if (file.exists(cache_file)) {
  alt <- tryCatch(readRDS(cache_file)$schluessel, error = function(e) NULL)
  if (identical(alt, cache_schluessel(games_file))) {
    message("cache.rds ist aktuell, nichts zu tun.")
    quit(save = "no")
  }
}

t0 <- Sys.time()
d <- vorberechnen(games_file)
saveRDS(d, cache_file)
message(sprintf("cache.rds geschrieben: %d Spiele, %d Ranglisten-Zeilen, %.1f s",
                nrow(d$games), nrow(d$tab_verlauf), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
