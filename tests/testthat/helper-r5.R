skip_if_no_java21 <- function() {
  testthat::skip_if_not_installed("r5r")
  testthat::skip_if_not_installed("rJava")
  testthat::skip_on_cran()
  if (is.null(getOption("java.parameters"))) {
    options(java.parameters = "-Xmx2G")
  }
  version <- tryCatch(
    {
      rJava::.jinit(silent = TRUE)
      rJava::.jcall("java.lang.System", "S", "getProperty", "java.version")
    },
    error = function(e) NA_character_
  )
  major <- suppressWarnings(as.integer(sub("\\..*", "", version)))
  testthat::skip_if(
    !identical(major, 21L),
    paste("r5r needs Java 21, found", version)
  )
}

# Porto Alegre sample data shipped with r5r, copied once per test run
r5_test_env <- new.env(parent = emptyenv())

r5_test_data <- function() {
  if (is.null(r5_test_env$path)) {
    src <- system.file("extdata/poa", package = "r5r")
    files <- c(
      "poa_osm.pbf",
      "poa_eptc.zip",
      "poa_trensurb.zip",
      "poa_elevation.tif",
      "poa_hexgrid.csv"
    )
    path <- tempfile("r5_poa_")
    dir.create(path)
    file.copy(file.path(src, files), path)
    r5_test_env$path <- path
  }
  r5_test_env$path
}

r5_test_points <- function(n = 15) {
  pts <- data.table::fread(file.path(r5_test_data(), "poa_hexgrid.csv"))
  pts[seq_len(n), .(id = 1000L + .I, lon, lat)]
}

# routing objects are cached: each one loads the network into Java
r5_test_routing <- function(mode = c("WALK", "TRANSIT"), ...) {
  key <- paste(mode, collapse = "+")
  extra <- list(...)
  if (length(extra)) {
    key <- paste(key, paste(names(extra), unlist(extra), collapse = ","))
  }
  if (is.null(r5_test_env[[key]])) {
    r5_test_env[[key]] <- do.call(
      routing_setup_r5,
      utils::modifyList(
        list(
          path = r5_test_data(),
          date = "13-05-2019 14:00:00",
          mode = mode,
          max_walk_time = 30,
          time_window = 1L,
          percentiles = .5,
          n_threads = 2L,
          jMem = "2G"
        ),
        extra
      )
    )
  }
  r5_test_env[[key]]
}

# Workers deserialize the core_init closure, whose environment is the package
# namespace, so the package must be installed (not load_all()ed) for them.
skip_if_dev_package <- function() {
  testthat::skip_if(
    !is.null(asNamespace("accessibility")$.__DEVTOOLS__),
    "accessibility is load_all()ed: future workers need an installed copy"
  )
}

quiet_logger <- function(env = parent.frame()) {
  old <- logger::log_threshold(logger::FATAL)
  withr::defer(logger::log_threshold(old), envir = env)
}

# Opportunities for iso_accessibilite(): the Porto Alegre hexgrid centroids,
# with `jobs` as the only numeric column.
r5_test_quoi <- function(n = Inf) {
  pts <- data.table::fread(file.path(r5_test_data(), "poa_hexgrid.csv"))
  pts <- pts[seq_len(min(n, .N)), .(lon, lat, jobs = as.numeric(jobs))]
  sf::st_as_sf(pts, coords = c("lon", "lat"), crs = 4326)
}

# iso_accessibilite() redirects the global logger to a file in `logs`
local_iso_logger <- function(env = parent.frame()) {
  old_threshold <- logger::log_threshold()
  logger::log_threshold(logger::INFO)
  withr::defer(
    {
      logger::log_appender(logger::appender_console)
      logger::log_threshold(old_threshold)
    },
    envir = env
  )
}

# The group split and the anchor origins are random. A small chunk gives many
# small groups, where the anchor approximation is (almost) exact; the seed makes
# the sequential run reproducible.
run_iso_accessibilite <- function(routing, ..., logs = withr::local_tempdir()) {
  local_iso_logger()
  withr::local_seed(3471)
  suppressMessages(iso_accessibilite(
    r5_test_quoi(),
    routing = routing,
    tmax = 10L,
    pdt = 5L,
    resolution = 200,
    chunk = 1000,
    logs = logs,
    ...
  ))
}

# the sequential result is the reference, computed once per test run
iso_test_reference <- function() {
  if (is.null(r5_test_env$iso_ref)) {
    r5_test_env$iso_ref <- run_iso_accessibilite(
      r5_test_routing("WALK"),
      out = "data.table"
    )
  }
  data.table::copy(r5_test_env$iso_ref)
}

# the ttm_out = TRUE result of the same run (same seed, so same groups)
iso_test_ttm <- function() {
  if (is.null(r5_test_env$iso_ttm)) {
    r5_test_env$iso_ttm <- run_iso_accessibilite(
      r5_test_routing("WALK"),
      ttm_out = TRUE
    )
  }
  r5_test_env$iso_ttm
}

# drops what differs between runs of the same computation (run time, indices)
iso_comparable <- function(x) {
  x <- data.table::copy(x)
  data.table::setattr(x, "routing", NULL)
  data.table::setindex(x, NULL)
  data.table::setkey(x, NULL)
  x[order(fromId, temps)]
}

# jobs reachable within `tmax` minutes, rebuilt from a ttm_out time table
iso_jobs_from_ttm <- function(time_table, tmax) {
  jobs <- r5_test_quoi()$jobs
  data.table::rbindlist(time_table, fill = TRUE)[
    travel_time <= tmax,
    .(jobs = sum(jobs[toId], na.rm = TRUE)),
    by = fromId
  ]
}

# Compares the jobs reachable within 10 minutes with a direct r5r travel time
# matrix, for a sample of origins
iso_exact_check <- function(res, routing, n = 150) {
  quoi <- r5_test_quoi()
  coords <- sf::st_coordinates(quoi)
  dest <- data.table::data.table(
    id = seq_len(nrow(quoi)),
    lon = coords[, 1],
    lat = coords[, 2],
    jobs = quoi$jobs
  )
  origins <- withr::with_seed(
    8139,
    unique(res[temps == 10L], by = "fromId")[sample(.N, n)]
  )
  ttm <- r5_ttm(
    origins[, .(id = fromId, lon, lat)],
    dest[, .(id, lon, lat)],
    10,
    routing
  )$result
  exact <- ttm[
    travel_time <= 10L,
    .(exact = sum(dest$jobs[match(toId, dest$id)], na.rm = TRUE)),
    by = fromId
  ]
  merged <- merge(origins[, .(fromId, jobs)], exact, by = "fromId", all.x = TRUE)
  merged[is.na(exact), exact := 0]
  list(
    n = nrow(merged),
    n_over = sum(merged$jobs > merged$exact),
    share_exact = mean(merged$jobs == merged$exact)
  )
}

skip_if_no_iso_deps <- function() {
  testthat::skip_if_not_installed("r3035")
  testthat::skip_if_not_installed("ofce")
  testthat::skip_if_not_installed("progressr")
}
