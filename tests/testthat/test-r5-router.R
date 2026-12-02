test_that("r5_ttm returns an integer travel time matrix", {
  skip_if_no_java21()
  routing <- r5_test_routing()
  pts <- r5_test_points()

  res <- r5_ttm(pts, pts, 60, routing)

  expect_null(res$error)
  expect_true(all(c("fromId", "toId", "travel_time") %in% names(res$result)))
  expect_type(res$result$travel_time, "integer")
  expect_false(anyNA(res$result$fromId))
  expect_lte(max(res$result$travel_time), 61L)
})

test_that("r5_ttm accepts a fractional tmax and non-default percentiles", {
  skip_if_no_java21()
  routing <- r5_test_routing()
  pts <- r5_test_points()

  expect_null(r5_ttm(pts, pts, 60.5, routing)$error)

  routing$percentiles <- .25
  res <- r5_ttm(pts, pts, 60, routing)
  expect_null(res$error)
  expect_contains(names(res$result), "travel_time_p25")
})

test_that("r5_ttm extended returns the breakdown columns", {
  skip_if_no_java21()
  routing <- r5_test_routing()
  routing$extended <- TRUE
  pts <- r5_test_points()

  res <- r5_ttm(pts, pts, 60, routing)

  expect_null(res$error)
  expect_contains(
    names(res$result),
    c("fromId", "toId", "access_time", "egress_time", "travel_time", "n_rides")
  )
})

test_that("r5_ttm returns an empty table when r5r fails", {
  skip_if_no_java21()
  quiet_logger()
  routing <- r5_test_routing("WALK")
  routing$max_lts <- 9L
  pts <- r5_test_points(3)

  res <- r5_ttm(pts, pts, 60, routing)

  expect_s3_class(res$error, "error")
  expect_equal(nrow(res$result), 0L)
  expect_named(res$result, c("fromId", "toId", "travel_time"))
})

test_that("r5_di returns one row per origin-destination pair", {
  skip_if_no_java21()
  routing <- r5_test_routing()
  pts <- r5_test_points()

  res <- r5_di(pts[1:3], pts[4:6], 60, routing)

  expect_null(res$error)
  expect_named(
    res$result,
    c("fromId", "toId", "travel_time", "distance", "deniv", "deniv_pos", "legs")
  )
  expect_false(anyDuplicated(res$result[, .(fromId, toId)]) > 0)
  expect_type(res$result$travel_time, "integer")
})

test_that("r5_di does not sum total_duration over the legs of a trip", {
  skip_if_no_java21()
  routing <- r5_test_routing()
  pts <- r5_test_points()

  res <- r5_di(pts[1:3], pts[4:6], 60, routing)$result

  expect_gt(max(res$legs), 1L)
  expect_lte(max(res$travel_time), 61L)
})

test_that("r5_di matches r5r total duration for walk-only trips", {
  skip_if_no_java21()
  routing <- r5_test_routing("WALK")
  pts <- r5_test_points(30)
  o <- pts[id %in% c(1007L, 1010L, 1021L)]
  d <- pts[id %in% c(1015L, 1022L, 1024L)]
  od <- CJ(o = o$id, d = d$id)

  res <- r5_di(o, d, 60, routing)$result
  ref <- r5r::detailed_itineraries(
    r5r_network = routing$core,
    origins = o[match(od$o, id)][, id := as.character(id)],
    destinations = d[match(od$d, id)][, id := as.character(id)],
    mode = "WALK",
    max_trip_duration = 61L,
    max_walk_time = 30L,
    walk_speed = routing$walk_speed,
    shortest_path = TRUE,
    drop_geometry = TRUE,
    progress = FALSE,
    n_threads = 2L
  )
  ref <- data.table::as.data.table(ref)[,
    .(ref_time = as.integer(first(total_duration))),
    by = .(fromId = as.integer(from_id), toId = as.integer(to_id))
  ]

  merged <- merge(res, ref, by = c("fromId", "toId"))
  expect_gt(nrow(merged), 0L)
  expect_equal(merged$travel_time, merged$ref_time)
})

test_that("r5_di computes elevation changes when a raster is supplied", {
  skip_if_no_java21()
  skip_if_not_installed("terra")
  routing <- r5_test_routing("WALK", elevation_tif = "poa_elevation.tif")
  pts <- r5_test_points(30)

  res <- r5_di(
    pts[id %in% c(1007L, 1010L, 1021L)],
    pts[id %in% c(1015L, 1022L, 1024L)],
    60,
    routing
  )

  expect_null(res$error)
  expect_gt(nrow(res$result), 0L)
  expect_false(anyNA(res$result$deniv))
  expect_true(all(res$result$deniv_pos >= 0))
})

test_that("r5_di passes the routing time_window to r5r like r5_ttm", {
  routing <- list(
    mode = "WALK",
    departure_datetime = as.POSIXct("2019-05-13 14:00:00", tz = "UTC"),
    time_window = 7L,
    max_walk_time = 30L,
    walk_speed = 5,
    bike_speed = 12,
    max_rides = 3L,
    max_lts = 2L,
    n_threads = 1L,
    max_rows = 5000,
    elevation_tif = NULL
  )
  pts <- data.table::data.table(id = 1:2, lon = c(-51.2, -51.1), lat = -30.05)
  calls <- list()
  testthat::local_mocked_bindings(
    safe_r5_di = function(...) {
      calls[[length(calls) + 1]] <<- list(...)
      list(result = data.table::data.table(), error = NULL)
    },
    safe_r5_ttm = function(...) {
      calls[[length(calls) + 1]] <<- list(...)
      list(result = data.table::data.table(), error = NULL)
    }
  )

  r5_di(pts[1], pts[2], 60, routing)
  r5_ttm(pts[1], pts[2], 60, c(routing, list(percentiles = .5, extended = FALSE)))

  expect_length(calls, 2L)
  expect_equal(calls[[1]]$time_window, 7L)
  expect_equal(calls[[2]]$time_window, calls[[1]]$time_window)
})

test_that("r5_di returns an empty table when no route is found", {
  skip_if_no_java21()
  routing <- r5_test_routing("WALK")
  pts <- r5_test_points()

  res <- r5_di(pts[1], pts[4], 60, routing)

  expect_null(res$error)
  expect_equal(nrow(res$result), 0L)
  expect_named(
    res$result,
    c("fromId", "toId", "travel_time", "distance", "deniv", "deniv_pos", "legs")
  )
})

test_that("r5_di returns an empty table when r5r fails", {
  skip_if_no_java21()
  quiet_logger()
  routing <- r5_test_routing("WALK")
  routing$max_lts <- 9L
  pts <- r5_test_points(3)

  res <- r5_di(pts[1], pts[2], 60, routing)

  expect_false(is.null(res$error))
  expect_equal(nrow(res$result), 0L)
  expect_named(
    res$result,
    c("fromId", "toId", "travel_time", "distance", "deniv", "deniv_pos", "legs")
  )
})

test_that("ksplit cuts the data into k consecutive chunks without overlap", {
  od <- data.table::CJ(o = 1:3, d = 4:6)

  for (k in c(1, 2, 4, 9, 20)) {
    chunks <- ksplit(od, k)
    expect_length(chunks, min(k, nrow(od)))
    expect_equal(data.table::rbindlist(chunks), od, ignore_attr = TRUE)
  }
  expect_equal(unname(ksplit(1:10, 2)), list(1:5, 6:10))
})

test_that("r5_di gives the same result when the pairs are routed in batches", {
  skip_if_no_java21()
  routing <- r5_test_routing("WALK")
  pts <- r5_test_points(30)
  o <- pts[id %in% c(1007L, 1010L, 1021L)]
  d <- pts[id %in% c(1015L, 1022L, 1024L)]

  single <- r5_di(o, d, 60, routing)$result
  # 9 pairs in batches of at most 2 rows
  routing$max_rows <- 2
  batched <- r5_di(o, d, 60, routing)$result

  expect_gt(nrow(single), 0L)
  expect_equal(batched[order(fromId, toId)], single[order(fromId, toId)])
})
