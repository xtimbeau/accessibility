# ksplit
# coupe `data` en k paquets consécutifs, sans recouvrement (k est un nombre de
# paquets, pas une taille)
ksplit <- function(data, k) {
  n <- if (is.null(nrow(data))) length(data) else nrow(data)
  k <- max(1L, min(as.integer(k), n))
  split(data, ceiling(seq_len(n) / (n / k)))
}

#' wrapper pour travel_time_matrix
#'
#' @param ... cf r5r::travel_time_matrix
safe_r5_ttm <- purrr::safely(r5r::travel_time_matrix)

#' fonction de récupération
#'
#' @inheritParams r5r::travel_time_matrix
#'

# messages and stdout from r5r are redirected to logger (debug level)
quiet_r5_ttm_ext <- function(...) {
  out <- NULL
  txt <- utils::capture.output(
    out <- withCallingHandlers(
      r5r::expanded_travel_time_matrix(...),
      message = function(m) {
        logger::log_debug("r5r: {trimws(conditionMessage(m))}")
        invokeRestart("muffleMessage")
      }
    )
  )
  txt <- trimws(txt[nzchar(trimws(txt))])
  for (l in txt) logger::log_debug("r5r: {l}")
  out
}
safe_r5_ttm_ext <- purrr::safely(quiet_r5_ttm_ext)


#' calcul du temps de trajet avec r5
#'
#' @param o origine
#' @param d destination
#' @param tmax temps max pour le trajet
#' @param routing système de routing
#' @param dist_only Ne calcule que les distances
#'
#' @import data.table
r5_ttm <- function(o, d, tmax, routing, dist_only = TRUE) {
  o <- o[, .(id = as.character(id), lon, lat)]
  d <- d[, .(id = as.character(id), lon, lat)]
  # r5r >= 1.0 requires whole numbers: trip duration in minutes, percentiles in 1:99
  max_trip_duration <- as.integer(ceiling(tmax)) + 1L
  pct <- as.integer(round(100 * routing$percentiles))
  if (!routing$extended) {
    res <- safe_r5_ttm(
      r5r_network = routing$core,
      origins = o,
      destinations = d,
      mode = routing$mode,
      departure_datetime = routing$departure_datetime,
      max_walk_time = routing$max_walk_time,
      max_trip_duration = max_trip_duration,
      time_window = as.integer(routing$time_window),
      percentiles = pct,
      walk_speed = routing$walk_speed,
      bike_speed = routing$bike_speed,
      max_rides = routing$max_rides,
      max_lts = routing$max_lts,
      n_threads = routing$n_threads,
      draws_per_minute = routing$montecarlo,
      verbose = FALSE,
      progress = FALSE
    )
  } else {
    # R5 limits path recording (breakdown = TRUE) to 5000 destinations per call
    d_chunks <- ksplit(d, k = ceiling(nrow(d) / 5000))
    res <- purrr::map(d_chunks, function(d_chunk) {
      safe_r5_ttm_ext(
        r5r_network = routing$core,
        origins = o,
        destinations = d_chunk,
        mode = routing$mode,
        departure_datetime = routing$departure_datetime,
        max_walk_time = routing$max_walk_time,
        max_trip_duration = max_trip_duration,
        time_window = as.integer(routing$time_window),
        breakdown = TRUE,
        walk_speed = routing$walk_speed,
        bike_speed = routing$bike_speed,
        max_rides = routing$max_rides,
        max_lts = routing$max_lts,
        n_threads = routing$n_threads,
        draws_per_minute = routing$montecarlo,
        verbose = FALSE,
        progress = FALSE
      )
    }) |>
      purrr::transpose()
    res$result <- data.table::rbindlist(purrr::compact(res$result))
    res$error <- purrr::compact(res$error)
    res$error <- if (length(res$error) == 0) NULL else res$error[[1]]
  }

  if (is.null(res$error) && nrow(res$result) > 0) {
    if (!routing$extended) {
      # r5r names the column after the percentile; the first one is used
      pcol <- paste0("travel_time_p", pct[1])
      res$result[, `:=`(
        fromId = as.integer(from_id),
        toId = as.integer(to_id),
        travel_time = as.integer(get(pcol))
      )]
    } else {
      # share of draws using each line, per OD pair, e.g. "401:100|132:56".
      # A line counts once per draw even if boarded twice; walk-only draws
      # count in the denominator. Computed before the draws are aggregated.
      res$result[, draw_id := .I]
      n_draws <- res$result[, .(n = .N), by = c("from_id", "to_id")]
      transit <- res$result[!is.na(routes) & routes != "[WALK]"]
      if (nrow(transit) == 0) {
        # no transit draw at all in this call (j below fails on empty input)
        lines_od <- data.table(
          from_id = character(),
          to_id = character(),
          lines = character()
        )
      } else {
        rides <- transit[,
          .(line = unique(strsplit(routes, "|", fixed = TRUE)[[1]])),
          by = c("draw_id", "from_id", "to_id")
        ]
        lines_od <- rides[, .(k = .N), by = c("from_id", "to_id", "line")][
          n_draws,
          on = c("from_id", "to_id"),
          nomatch = NULL
        ][,
          pct := pmax(1L, as.integer(round(100 * k / n)))
        ][
          order(-pct, line)
        ][,
          .(lines = paste0(line, ":", pct, collapse = "|")),
          by = c("from_id", "to_id")
        ]
      }
      res$result <- res$result[,
        .(
          access_time = quantile(
            access_time,
            routing$percentiles,
            na.rm = TRUE
          ),
          egress_time = quantile(
            egress_time,
            routing$percentiles,
            na.rm = TRUE
          ),
          travel_time = quantile(total_time, routing$percentiles, na.rm = TRUE),
          n_rides = quantile(n_rides, routing$percentiles, na.rm = TRUE)
        ),
        by = c("from_id", "to_id")
      ]
      res$result <- res$result[, `:=`(
        fromId = as.integer(from_id),
        toId = as.integer(to_id),
        travel_time = as.integer(travel_time)
      )]
      res$result[lines_od, on = c("from_id", "to_id"), lines := i.lines]
      # walk-only pairs have no line
      res$result[is.na(lines), lines := ""]
    }
  } else {
    logger::log_warn("error r5::travel_time_matrix, matrice vide")
    res$result <- data.table(
      fromId = numeric(),
      toId = numeric(),
      travel_time = numeric(),
      lines = character()
    )
  }
  res
}

#' wrapper pour detailed_itineraries
#'
#' @inheritParams r5r::detailed_itineraries
safe_r5_di <- purrr::safely(r5r::detailed_itineraries)

#' calcul des itinéraires détaillés avec r5r
#'
#' @param o origine
#' @param d destination
#' @param tmax temps max pour le trajet
#' @param routing système de routing
#' @param dist_only Ne calcule que les distances
#'
#' @import data.table
r5_di <- function(o, d, tmax, routing, dist_only = FALSE) {
  gc()
  o <- o[, .(id = as.character(id), lon, lat)]
  d <- d[, .(id = as.character(id), lon, lat)]
  od <- ksplit(
    CJ(o = o$id, d = d$id),
    k = max(1, ceiling(nrow(o) * nrow(d) / routing$max_rows))
  )
  tt <- Sys.time()
  res <- purrr::map(od, function(od_element) {
    oCJ <- data.table(id = od_element$o)
    dCJ <- data.table(id = od_element$d)
    res <- safe_r5_di(
      r5r_network = routing$core,
      origins = o[oCJ, on = "id"],
      destinations = d[dCJ, on = "id"],
      mode = routing$mode,
      mode_egress = "WALK",
      departure_datetime = routing$departure_datetime,
      max_walk_time = routing$max_walk_time,
      max_bike_time = Inf,
      max_trip_duration = as.integer(ceiling(tmax)) + 1L,
      time_window = as.integer(routing$time_window),
      walk_speed = routing$walk_speed,
      bike_speed = routing$bike_speed,
      max_rides = routing$max_rides,
      max_lts = routing$max_lts,
      shortest_path = TRUE,
      n_threads = routing$n_threads,
      verbose = FALSE,
      progress = FALSE,
      drop_geometry = is.null(routing$elevation_tif)
    )
  })
  res <- purrr::transpose(res)
  res$result <- rbindlist(res$result)
  if ("geometry" %in% names(res$result)) {
    res$result <- st_as_sf(res$result)
  }
  res$error <- purrr::compact(res$error)
  if (length(res$error) == 0) {
    res$error <- NULL
  }
  logger::log_debug(
    "calcul de distances ({round(as.numeric(Sys.time()-tt), 2)} s. {nrow(od)} paires)"
  )

  if (is.null(res$error)) {
    if (nrow(res$result) > 0) {
      if (!is.null(routing$elevation_tif)) {
        # on discretise par pas de 10m pour le calcul des dénivelés
        # ca va plus vite que la version LINESTRING (x10)
        # avec un zoom à 13 les carreaux font 5x5m
        # mais on n'attrape pas le pont de l'ile de Ré
        tt <- Sys.time()
        pp <- sf::st_coordinates(
          sf::st_cast(
            sf::st_segmentize(
              st_geometry(res$result),
              dfMaxLength = routing$dfMaxLength
            ),
            "MULTIPOINT"
          )
        )
        # le nom de la colonne renvoyée par terra::extract dépend de la version, on prend la première
        elvts <- data.table(
          id = pp[, 3],
          h = terra::extract(routing$elevation_data, pp[, 1:2])[[1]]
        )
        elvts[, h := nafill(h, type = "locf")]
        elvts[, dh := h - shift(h, type = "lag", fill = NA), by = "id"]
        deniv <- elvts[,
          .(
            deniv = sum(dh, na.rm = TRUE),
            deniv_pos = sum(dh[dh > 0], na.rm = TRUE)
          ),
          by = "id"
        ]
        deniv[, id := NULL]
        logger::log_debug(
          "calcul d'élévation ({round(as.numeric(Sys.time()-tt), 2)} s.)"
        )
        resdi <- cbind(as.data.table(st_drop_geometry(res$result)), deniv)
      } else {
        resdi <- as.data.table(res$result)
        resdi[, `:=`(deniv = NA, deniv_pos = NA)]
      }
      setnames(resdi, c("to_id", "from_id"), c("toId", "fromId"))
      # total_duration is repeated on every segment of a trip, so it must not be summed
      resdi <- resdi[,
        .(
          travel_time = as.integer(first(total_duration)),
          distance = sum(distance),
          deniv = sum(deniv),
          deniv_pos = sum(deniv_pos),
          legs = .N
        ),
        by = c("fromId", "toId")
      ]
      resdi[, `:=`(fromId = as.integer(fromId), toId = as.integer(toId))]

      res$result <- resdi
    }
  }
  # en cas d'erreur ou si aucun itinéraire n'est trouvé, on renvoie une table vide
  if (!is.null(res$error) || nrow(res$result) == 0) {
    res$result <- data.table(
      fromId = numeric(),
      toId = numeric(),
      travel_time = numeric(),
      distance = numeric(),
      deniv = numeric(),
      deniv_pos = numeric(),
      legs = numeric()
    )
  }
  res
}


#' setup du système de routing de r5
#'
#' Cette fonction est utlisée pour fabriquer le "core" r5 qui est ensuite appelé pour faire le routage.
#' Elle utilise le r5.....jar téléchargé ou le télécharge si nécessaire.
#' Un dossier contenant les informations nécessaires doit être passé en parmètre.
#' Ce dossier contient au moins un pbf (OSM), des fichiers GTFS (zip), des fichiers d'élévation (.tif)
#' Si iol contient un network.dat, celui ci sera utilisé sans reconstruire le réseau
#'
#' @param path path Chemin d'accès au dossier
#' @param overwrite Regénére le network.dat même si il est présent
#' @param date date Date où seront simulées les routes
#' @param mode mode de transport, par défaut c("WALK", "TRANSIT"), voir r5r ou r5 pour les autres modes
#' @param montecarlo nombre de tirages montecarlo par minutes de time_windows par défaut 5
#' @param max_walk_time temps maximal à pied
#' @param time_window par défaut, 1. fenêtre pour l'heure de départ en minutes
#' @param percentiles par défaut, 50., retourne les percentiles de temps de trajet (montecarlo)
#' @param walk_speed vitesse piéton
#' @param bike_speed vitesse vélo
#' @param max_lts stress maximal à vélo (de 1 enfant à 4 toutes routes), 2 par défaut
#' @param max_rides nombre maximal de changements de transport
#' @param max_rows nombre maximale de lignes passées à detailled_itirenaries
#' @param n_threads nombre de threads
#' @param jMem taille mémoire vive, plus le nombre de threads est élevé, plus la mémoire doit être importante
#' @param extended retourne plus d'information
#' @param elevation_tif nom du fichier raster (WGS84) des élévations en mètre, en passant ce paramètre, on calcule le dénivelé positif.
#'                  elevatr::get_elev_raster est un bon moyen de le générer. Fonctionne même si on n'utilise pas les élévations dans le routing
#' @param elevation méthode de calcul (NONE, TOBLER, MINETTI)
#' @param dfMaxLength longueur en mètre des segments pour la discrétization
#'
#' @export
routing_setup_r5 <- function(
  path,
  date = "17-12-2019 8:00:00",
  mode = c("WALK", "TRANSIT"),
  montecarlo = 5L,
  max_walk_time = Inf,
  time_window = 1L,
  percentiles = .5,
  walk_speed = 5.0,
  bike_speed = 12.0,
  max_lts = 2,
  max_rides = ifelse("TRANSIT" %in% mode, 3L, 1L),
  elevation_tif = NULL,
  elevation = "NONE",
  dfMaxLength = 10,
  extended = FALSE,
  overwrite = FALSE,
  n_threads = 4L,
  max_rows = 5000,
  jMem = "12G"
) {
  env <- parent.frame()
  path <- glue::glue(path, .envir = env)
  rlang::check_installed("rJava", reason = "rJava est nécessaire pour r5r")
  rlang::check_installed("r5r", reason = "r5r est nécessaire pour ce calcul")
  assertthat::assert_that(
    all(
      mode %in%
        c(
          'TRAM',
          'SUBWAY',
          'RAIL',
          'BUS',
          'FERRY',
          'CABLE_CAR',
          'GONDOLA',
          'FUNICULAR',
          'TRANSIT',
          'WALK',
          'BICYCLE',
          'CAR'
        )
    ),
    msg = "incorrect transport mode"
  )

  mode_string <- stringr::str_c(mode, collapse = "&")
  rJava::.jinit(force.init = TRUE, silent = TRUE) #modif du code ci-dessus (MP)
  r5r::stop_r5()

  # build_network réutilise network.dat s'il existe, sauf si overwrite = TRUE
  core <- suppressMessages(
    r5r::build_network(
      data_path = path,
      verbose = FALSE,
      elevation = elevation,
      overwrite = overwrite
    )
  )

  mtnt <- lubridate::now()
  type <- "r5"
  list(
    type = type,
    path = path,
    string = glue::glue("{type} routing {mode_string} sur {path} a {mtnt}"),
    core = core,
    montecarlo = as.integer(montecarlo),
    time_window = as.integer(time_window),
    departure_datetime = as.POSIXct(
      date,
      format = "%d-%m-%Y %H:%M:%S",
      tz = Sys.timezone()
    ),
    mode = mode,
    percentiles = percentiles,
    # r5r >= 1.0 refuse les valeurs non entières (sauf Inf pour max_walk_time)
    max_walk_time = if (is.finite(max_walk_time)) {
      as.integer(max_walk_time)
    } else {
      Inf
    },
    walk_speed = walk_speed,
    bike_speed = bike_speed,
    max_rides = as.integer(max_rides),
    max_lts = as.integer(max_lts),
    elevation = elevation,
    elevation_tif = elevation_tif,
    pkg = c("r5r", "rJava"),
    dfMaxLength = dfMaxLength,
    extended = extended,
    elevation_data = if (is.null(elevation_tif)) {
      NULL
    } else {
      terra::rast(stringr::str_c(path, "/", elevation_tif))
    },
    max_rows = max_rows,
    n_threads = as.integer(n_threads),
    future = TRUE,
    jMem = jMem,
    future_routing = function(routing) {
      rout <- routing
      rout$elevation_data <- NULL
      return(rout)
    },
    core_init = function(routing) {
      options(java.parameters = glue::glue('-Xmx{routing$jMem}'))
      rJava::.jinit(silent = TRUE)
      r5r::stop_r5()
      rJava::.jgc(R.gc = TRUE)
      core <- suppressMessages(
        r5r::build_network(
          data_path = routing$path,
          verbose = FALSE,
          elevation = routing$elevation
        )
      )
      out <- routing
      out$core <- core
      if (!is.null(routing$elevation_tif)) {
        out$elevation_data <- terra::rast(stringr::str_c(
          routing$path,
          "/",
          routing$elevation_tif
        ))
      }
      return(out)
    }
  )
}
