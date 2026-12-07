#' Recode GTFS route_id to short integers, unique across all feeds
#'
#' Copies `src` to `dest` (everything except the r5 network files), and rewrites
#' every `*_gtfs.zip` so that `route_id` becomes an integer in 1..n_lines,
#' unique across feeds. `route_id` references in trips.txt, fare_rules.txt and
#' transfers.txt are rewritten with the same mapping, so the feeds stay valid.
#' r5r returns these ids in `routes` / `route`, which then identify a line
#' without ambiguity.
#'
#' @param src folder containing the original pbf, GTFS zips, etc.
#' @param dest folder to create (must not exist unless overwrite = TRUE)
#' @param map_file where to save the correspondence table (csv), kept outside
#'   `dest` so r5 does not see it
#' @param overwrite replace `dest` if it exists
#'
#' @return the correspondence table (data.table): line_id, feed, route_id (original),
#'   route_short_name, route_long_name, route_type, agency_id
#' @export 
gtfs_recode_routes <- function(
  src,
  dest,
  map_file = file.path(dirname(dest), "route_map.csv"),
  overwrite = FALSE
) {
  library(data.table)
  src <- path.expand(src)
  dest <- path.expand(dest)
  stopifnot(dir.exists(src), requireNamespace("zip", quietly = TRUE))
  if (dir.exists(dest)) {
    if (!overwrite) stop("dest existe deja: ", dest)
    unlink(dest, recursive = TRUE)
  }
  dir.create(dest, recursive = TRUE)

  # network.dat and the mapdb files are rebuilt by r5, so they are not copied
  skip <- "^network\\.dat$|^network_settings\\.json$|\\.mapdb(\\.p)?$"
  other <- list.files(src, full.names = TRUE)
  other <- other[!grepl("_gtfs\\.zip$", other) & !grepl(skip, basename(other))]
  file.copy(other, dest, recursive = TRUE)

  zips <- list.files(src, "_gtfs\\.zip$", full.names = TRUE)
  read_txt <- function(f) {
    fread(f, colClasses = "character", encoding = "UTF-8", na.strings = NULL)
  }

  # 1st pass: build the mapping, ids are attributed in feed then file order
  map <- rbindlist(lapply(zips, function(z) {
    tmp <- tempfile("gtfs_")
    on.exit(unlink(tmp, recursive = TRUE))
    utils::unzip(z, files = "routes.txt", exdir = tmp)
    r <- read_txt(file.path(tmp, "routes.txt"))
    r[, feed := sub("_gtfs\\.zip$", "", basename(z))]
    cols <- base::intersect(
      c("feed", "route_id", "agency_id", "route_short_name", "route_long_name", "route_type"),
      names(r)
    )
    r[, ..cols]
  }), fill = TRUE)
  stopifnot(!anyDuplicated(map[, .(feed, route_id)]))
  map[, line_id := .I]
  setcolorder(map, "line_id")

  # 2nd pass: rewrite the files that reference route_id
  ref_cols <- c("route_id", "from_route_id", "to_route_id")
  for (z in zips) {
    fd <- sub("_gtfs\\.zip$", "", basename(z))
    lookup <- map[feed == fd, setNames(as.character(line_id), route_id)]
    tmp <- tempfile("gtfs_")
    utils::unzip(z, exdir = tmp)
    for (f in base::intersect(
      c("routes.txt", "trips.txt", "fare_rules.txt", "transfers.txt"),
      list.files(tmp)
    )) {
      x <- read_txt(file.path(tmp, f))
      for (cl in base::intersect(ref_cols, names(x))) {
        new <- unname(lookup[x[[cl]]])
        # empty optional fields (e.g. in transfers.txt) stay empty
        keep <- !nzchar(x[[cl]])
        if (anyNA(new[!keep])) stop(fd, "/", f, ": route_id inconnu dans ", cl)
        new[keep] <- ""
        set(x, j = cl, value = new)
      }
      fwrite(x, file.path(tmp, f), quote = "auto")
    }
    files <- list.files(tmp, full.names = TRUE)
    zip::zip(
      file.path(dest, basename(z)),
      files = basename(files),
      root = tmp,
      mode = "cherry-pick"
    )
    unlink(tmp, recursive = TRUE)
  }

  fwrite(map, map_file)
  map[]
}

#' Decode the `routes` string returned by r5r::expanded_travel_time_matrix
#'
#' @param routes character vector of `|` separated line ids (or `WALK`)
#' @param map table returned by gtfs_recode_routes (or read from route_map.csv)
#' @return data.table (row, rank, line_id, feed, route_id, ...) one row per ride
#' @export
gtfs_decode_routes <- function(routes, map) {
  library(data.table)
  x <- data.table(row = seq_along(routes), routes = routes)
  x <- x[routes != "[WALK]" & !is.na(routes)]
  x <- x[, .(line_id = as.integer(strsplit(routes, "|", fixed = TRUE)[[1]])), by = row]
  x[, rank := seq_len(.N), by = row]
  map[x, on = "line_id"]
}
