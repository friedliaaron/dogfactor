# Vorberechnung der App-Daten (data/cache.rds).
#
# Alles, was nur von games.csv abhaengt (Teamsicht, Elo ueber alle Saisons, Ranglisten nach
# jedem Spieltag fuer jede Gruppe), wird einmal mit normalem R berechnet und gespeichert:
#   - in GitHub Actions: Workflow "Daten vorberechnen" (nach jedem Scrape und bei Code-Aenderungen)
#   - lokal: Rscript vorberechnen.R (im Repo-Root)
# Die App laedt dann nur noch cache.rds. Im Browser (shinylive/webR) spart das mehrere Sekunden.
#
# Der Cache traegt einen Fingerabdruck der Spieldaten (aus den eingelesenen Werten, nicht aus
# den Datei-Bytes, damit Zeilenenden oder Kodierung keine Rolle spielen). Passt er nicht zu
# games.csv, rechnet die App selbst (langsamer, aber nie veraltet).
# Nach Aenderungen an den Funktionen in R/ den Cache neu berechnen (macht der Workflow bei jedem
# Push automatisch; lokal: Rscript vorberechnen.R) oder cache_version erhoehen.

cache_version <- 2L

daten_fingerabdruck <- function(games) {
  s <- function(x) sum(as.numeric(x), na.rm = TRUE)
  paste(cache_version, nrow(games), s(games$game_id), s(games$gespielt),
        s(games$saetze_heim), s(games$saetze_gast), s(games$baelle_heim), s(games$baelle_gast),
        s(games$heim_id), s(games$gast_id), s(games$datum), sum(!is.na(games$gruppe)),
        sep = "|")
}

vorberechnen <- function(games) {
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
    schluessel  = daten_fingerabdruck(games)
  )
}

# Cache laden, falls er zu games.csv passt; sonst selbst rechnen
daten_laden <- function(games_file, cache_file) {
  games <- read_games(games_file)
  grund <- "fehlt"
  if (file.exists(cache_file)) {
    d <- tryCatch(readRDS(cache_file), error = function(e) conditionMessage(e))
    if (is.character(d)) {
      grund <- paste("nicht lesbar:", d)
    } else if (identical(d$schluessel, daten_fingerabdruck(games))) {
      return(d)
    } else {
      grund <- paste0("passt nicht zu games.csv (Cache ", d$schluessel,
                      ", Daten ", daten_fingerabdruck(games), ")")
    }
  }
  message("data/cache.rds ", grund, ": Daten werden in der App berechnet (langsamer).")
  vorberechnen(games)
}
