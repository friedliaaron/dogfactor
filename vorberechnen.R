# Berechnet app/data/cache.rds fuer die App (Funktionen in app/R/vorberechnung.R).
# Aufruf im Repo-Root:  Rscript vorberechnen.R
# Laeuft automatisch im GitHub-Workflow "Daten vorberechnen" (nach jedem Scrape und bei Code-Aenderungen).
# Das Ergebnis ist bei gleichen Daten und gleichem Code byte-identisch, Git sieht dann keine Aenderung.

setwd("app")
suppressPackageStartupMessages(library(dplyr))
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

t0 <- Sys.time()
d <- vorberechnen(read_games(file.path("data", "games.csv")))
saveRDS(d, file.path("data", "cache.rds"))
message(sprintf("cache.rds geschrieben: %d Spiele, %d Ranglisten-Zeilen, %.1f s",
                nrow(d$games), nrow(d$tab_verlauf), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
