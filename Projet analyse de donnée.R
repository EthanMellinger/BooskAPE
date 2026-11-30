=====================================================================
  # Générateur de playlists (Last.fm) - application Shiny
  # Prérequis : install.packages(c("shiny", "httr2", "dplyr", "purrr"))
  #             variable LASTFM_KEY définie dans ~/.Renviron
  #             UTF-8 (accents dans les libellés).
  # =====================================================================

library(shiny)
library(httr2)
library(dplyr)
library(purrr)

if (!nzchar(Sys.getenv("LASTFM_KEY"))) {
  stop("Clé API introuvable : ajoute LASTFM_KEY=... dans ~/.Renviron puis redémarre R.")
}

# ---------------------------------------------------------------------
# 1. Fonctions de l'API et de recommandation
# ---------------------------------------------------------------------

lastfm <- function(method, ...) {
  request("https://ws.audioscrobbler.com/2.0/") |>
    req_url_query(
      method  = method,
      api_key = Sys.getenv("LASTFM_KEY"),
      format  = "json",
      ...
    ) |>
    req_throttle(rate = 4 / 1) |>
    req_perform() |>
    resp_body_json()
}

get_top_tracks <- function(tag, limit = 200) {
  resp <- lastfm("tag.gettoptracks", tag = tag, limit = limit)
  map_dfr(resp$tracks$track, \(x) tibble(
    titre   = x$name,
    artiste = x$artist$name,
    tag     = tag
  )) |>
    mutate(rang = row_number())
}

suggere_playlist <- function(genre,
                             descripteurs = character(),
                             taille       = 20,
                             poids_genre  = 2,
                             diversite    = 3,
                             graine       = NULL) {
  
  if (!is.null(graine)) set.seed(graine)
  
  tags  <- c(genre, descripteurs)
  poids <- c(poids_genre, rep(1, length(descripteurs)))
  
  candidats <- map2_dfr(tags, poids, \(t, p) {
    get_top_tracks(t) |>
      mutate(points = p * (1 - (rang - 1) / n()))
  })
  
  pool <- candidats |>
    group_by(titre, artiste) |>
    summarise(score = sum(points), nb_tags = n(), .groups = "drop") |>
    arrange(desc(score)) |>
    head(taille * diversite)
  
  pool |>
    slice_sample(n = min(taille, nrow(pool)), weight_by = score) |>
    arrange(desc(score))
}

# ---------------------------------------------------------------------
# 2. Listes proposées (libellé affiché = tag Last.fm)
# ---------------------------------------------------------------------

genres <- c(
  "Rock" = "rock", "Pop" = "pop", "Hip-hop" = "hip-hop",
  "Électro" = "electronic", "Jazz" = "jazz", "Metal" = "metal",
  "Folk" = "folk", "Indie" = "indie", "Soul" = "soul",
  "Reggae" = "reggae", "Classique" = "classical", "Punk" = "punk",
  "Blues" = "blues", "R&B" = "rnb", "Country" = "country",
  "Ambient" = "ambient", "Funk" = "funk", "Techno" = "techno",
  "Chanson française" = "chanson"
)

ambiances <- c(
  "Mélancolique" = "melancholic", "Calme" = "mellow",
  "Énergique" = "energetic", "Joyeux" = "happy",
  "Triste" = "sad", "Sombre" = "dark",
  "Relaxant" = "chill", "Romantique" = "romantic",
  "Nostalgique" = "nostalgic", "Atmosphérique" = "atmospheric",
  "Rêveur" = "dreamy", "Agressif" = "aggressive",
  "Festif" = "party", "Dansant" = "danceable",
  "Motivant" = "workout"
)

boite_defilante <- function(...) {
  div(
    style = "max-height: 230px; overflow-y: auto; border: 1px solid #ccc;
             border-radius: 4px; padding: 6px 10px; margin-bottom: 15px;",
    ...
  )
}

