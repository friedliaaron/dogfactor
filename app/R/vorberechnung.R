# Vorberechnung der App-Daten (data/cache.rds).
#
# Alles, was nur von games.csv abhaengt (Teamsicht, Elo ueber alle Saisons, Ranglisten nach
# jedem Spieltag fuer jede Gruppe), wird einmal mit normalem R berechnet und gespeichert:
#   - in GitHub Actions: Workflow "Daten vorberechnen" (nach jedem Scrape und bei Code-Aenderungen)
#   - lokal: Rscript vorberechnen.R (im Repo-Root)
# Die App laedt dann nur noch cache.rds. Im Browser (shinylive/webR) spart das mehrere Sekunden.
#
# Der Cache traegt einen Schluessel aus dem Inhalt von games.csv und dem Code in R/.
# Passt der Schluessel nicht (neue Daten oder geaenderte Funktionen), rechnet die App selbst
# (langsamer, aber immer korrekt).

# Dateien, von denen der Cache abhaengt (Pfade relativ zum App-Ordner)
cache_code_dateien <- function(r_dir = "R") {
  sort(list.files(r_dir, pattern = "\\.R$", full.names = TRUE))
}

# Schluessel aus Daten und Code. readLines erkennt LF und CRLF, daher gleicher Schluessel
# unter Windows und Linux.
cache_schluessel <- function(games_file, r_dir = "R") {
  tmp <- tempfile()
  on.exit(unlink(tmp))
  zeilen <- unlist(lapply(c(games_file, cache_code_dateien(r_dir)), readLines,
                          encoding = "UTF-8", warn = FALSE))
  writeLines(zeilen, tmp, useBytes = TRUE)
  unname(tools::md5sum(tmp))
}

vorberechnen <- function(games_file, r_dir = "R") {
  games  <- read_games(games_file)
  spiele <- team_sicht(games)

  # Rangliste nach jedem Spieltag, fuer jede Gruppe und Saison (Qualifikation)
  gr <- unique(spiele[spiele$phase == "Qualifikation" & !is.na(spiele$gruppe), c("saison", "gruppe")])
  tab_verlauf <- dplyr::bind_rows(lapply(seq_len(nrow(gr)), function(i) {
    h <- tabelle_verlauf(spiele, gr$saison[i], gr$gruppe[i])
    if (is.null(h)) NULL else dplyr::mutate(h, saison = gr$saison[i], gruppe = gr$gruppe[i])
  }))

  list(
    games       = games,
    spiele      = spiele,
    elo         = elo_app(games),
    tab_verlauf = tab_verlauf,
    schluessel  = cache_schluessel(games_file, r_dir),
    erstellt    = Sys.time()
  )
}

# Cache laden, falls aktuell; sonst selbst rechnen
daten_laden <- function(games_file, cache_file, r_dir = "R") {
  if (file.exists(cache_file)) {
    d <- tryCatch(readRDS(cache_file), error = function(e) NULL)
    if (!is.null(d) && identical(d$schluessel, cache_schluessel(games_file, r_dir))) return(d)
  }
  message("data/cache.rds fehlt oder passt nicht zu games.csv/R-Code: Daten werden in der App berechnet.")
  vorberechnen(games_file, r_dir)
}
