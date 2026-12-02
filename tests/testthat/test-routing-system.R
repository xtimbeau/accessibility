test_that("second2str formats durations", {
  expect_equal(second2str(45), "45s")
  expect_equal(second2str(60), "1m")
  expect_equal(second2str(3661), "1h 1m 1s")
  expect_equal(second2str(86400 + 1), "1j 1s")
  expect_equal(second2str(59.6), "1m")
})

test_that("vmaxmode returns speeds in metres per minute", {
  expect_equal(vmaxmode("WALK"), 5 / 60 * 1000)
  expect_equal(vmaxmode("CAR"), 1000)
  expect_equal(vmaxmode("BIKE"), 12 / 60 * 1000)
  # the fastest listed mode wins
  expect_equal(vmaxmode(c("WALK", "TRANSIT")), 40 / 60 * 1000)
  expect_equal(vmaxmode("UNKNOWN"), 1000)
})

test_that("routing_setup_euc builds a euclidean routing", {
  routing <- routing_setup_euc(mode = "BIKE", speed = 15)

  expect_equal(routing$type, "euclidean")
  expect_equal(routing$mode, "BIKE")
  expect_equal(routing$speed, 15)
  expect_true(routing$future)
})

test_that("euc_ttm converts distances to travel times and applies tmax", {
  routing <- routing_setup_euc(speed = 5)
  # 0.009 degrees of latitude is about 1 km
  o <- data.table::data.table(id = 1:2, lon = 2.35, lat = 48.85)
  d <- data.table::data.table(id = 1:2, lon = 2.35, lat = c(48.85, 48.859))

  res <- euc_ttm(o, d, tmax = 60, routing)

  expect_null(res$error)
  expect_equal(nrow(res$result), 4L)
  expect_type(res$result$travel_time, "integer")
  expect_type(res$result$toId, "integer")
  expect_equal(
    res$result$travel_time,
    as.integer(ceiling(res$result$distance / 1000 / 5 * 60))
  )
  far <- res$result[distance > 0]
  expect_true(all(far$travel_time >= 12L & far$travel_time <= 13L))

  short <- euc_ttm(o, d, tmax = 5, routing)$result
  expect_true(all(short$distance == 0))
  expect_equal(nrow(short), 2L)
})

test_that("iso_ttm dispatches on the routing type", {
  routing <- routing_setup_euc()
  o <- data.table::data.table(id = 1L, lon = 2.35, lat = 48.85)

  expect_equal(iso_ttm(o, o, 10, routing), euc_ttm(o, o, 10, routing))
  expect_identical(safe_ttm(routing), euc_ttm)
})

test_that("delayRouting shifts the r5 departure time by minutes", {
  routing <- list(
    type = "r5",
    departure_datetime = as.POSIXct("2019-05-13 14:00:00", tz = "UTC")
  )

  delayed <- delayRouting(10, routing)

  expect_equal(
    as.numeric(difftime(
      delayed$departure_datetime,
      routing$departure_datetime,
      units = "mins"
    )),
    10
  )
  expect_equal(delayRouting(10, list(type = "osrm")), list(type = "osrm"))
})

test_that("minimax_euclid flags destinations within reach of any origin", {
  from <- data.table::data.table(x = c(0, 10), y = c(0, 0))
  to <- data.table::data.table(x = c(1, 5, 30), y = c(0, 0, 0))

  expect_equal(minimax_euclid(from, to, dist = 2), c(TRUE, FALSE, FALSE))
  expect_equal(minimax_euclid(from, to, dist = 5), c(TRUE, TRUE, FALSE))
})

test_that("get_routing returns the routing untouched without groups", {
  routing <- list(type = "dt", groupes = NULL)

  expect_identical(get_routing(routing, "g1"), routing)
})

test_that("get_routing loads the time table of a group from disk", {
  withr::local_dir(withr::local_tempdir())
  tt <- data.table::data.table(fromId = 1:2, toId = 2:1, travel_time = c(3L, 4L))
  qs2::qs_save(tt, "g1.qs")
  data.table::fwrite(tt, "g2.csv")
  routing <- list(
    groupes = c("g1", "g2"),
    time_table = list(g1 = "g1.qs", g2 = "g2.csv")
  )

  from_qs <- get_routing(routing, "g1")
  from_csv <- get_routing(routing, "g2")

  expect_equal(from_qs$time_table, tt)
  expect_equal(from_qs$groupes, "g1")
  expect_equal(from_csv$time_table, tt)
})
