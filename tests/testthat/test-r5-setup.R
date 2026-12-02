test_that("routing_setup_r5 rejects modes removed in r5r 2.x", {
  expect_error(
    routing_setup_r5("unused", mode = "BICYCLE_RENT"),
    "incorrect transport mode"
  )
  expect_error(
    routing_setup_r5("unused", mode = c("WALK", "CAR_PARK")),
    "incorrect transport mode"
  )
})

test_that("routing_setup_r5 coerces numeric settings to integers", {
  skip_if_no_java21()
  routing <- r5_test_routing(
    "WALK",
    max_walk_time = 30,
    max_rides = 2,
    max_lts = 3,
    time_window = 5,
    montecarlo = 10,
    n_threads = 2
  )

  expect_s4_class(routing$core, "r5r_network")
  expect_equal(routing$type, "r5")
  for (field in c("max_walk_time", "max_rides", "max_lts", "time_window", "montecarlo", "n_threads")) {
    expect_type(routing[[field]], "integer")
  }
  expect_equal(routing$max_lts, 3L)
  expect_s3_class(routing$departure_datetime, "POSIXct")
  expect_false("r5r_jar" %in% names(routing))
})

test_that("routing_setup_r5 keeps an infinite walking time", {
  skip_if_no_java21()
  routing <- r5_test_routing("WALK", max_walk_time = Inf)

  expect_identical(routing$max_walk_time, Inf)
})

test_that("future_routing drops the elevation raster and nothing else", {
  skip_if_no_java21()
  skip_if_not_installed("terra")
  routing <- r5_test_routing("WALK", elevation_tif = "poa_elevation.tif")

  expect_s4_class(routing$elevation_data, "SpatRaster")

  light <- routing$future_routing(routing)

  expect_null(light$elevation_data)
  expect_s4_class(routing$elevation_data, "SpatRaster")
  keep <- setdiff(names(routing), "elevation_data")
  expect_equal(light[keep], routing[keep])
})

test_that("core_init rebuilds a working network in the current session", {
  skip_if_no_java21()
  routing <- r5_test_routing("WALK")
  pts <- r5_test_points(30)
  od <- pts[id %in% c(1007L, 1010L, 1021L, 1015L, 1022L, 1024L)]

  fresh <- routing$core_init(routing)

  expect_s4_class(fresh$core, "r5r_network")
  expect_false(identical(fresh$core, routing$core))
  fields <- setdiff(names(routing), "core")
  expect_equal(fresh[fields], routing[fields])

  before <- r5_ttm(od, od, 60, routing)$result
  after <- r5_ttm(od, od, 60, fresh)$result
  expect_gt(nrow(after), 0L)
  expect_equal(
    after[order(fromId, toId)],
    before[order(fromId, toId)]
  )
})

test_that("core_init reloads the elevation raster", {
  skip_if_no_java21()
  skip_if_not_installed("terra")
  routing <- r5_test_routing("WALK", elevation_tif = "poa_elevation.tif")
  light <- routing$future_routing(routing)

  fresh <- light$core_init(light)

  expect_s4_class(fresh$elevation_data, "SpatRaster")
  expect_s4_class(fresh$core, "r5r_network")
})

test_that("core_init works in future workers", {
  skip_if_no_java21()
  skip_if_dev_package()
  skip_if_not_installed("future")
  skip_if_not_installed("furrr")
  routing <- r5_test_routing("WALK", jMem = "2G")
  pts <- r5_test_points(30)
  od <- pts[id %in% c(1007L, 1010L, 1021L, 1015L, 1022L, 1024L)]
  light <- routing$future_routing(routing)

  old_plan <- future::plan(future::multisession, workers = 2)
  withr::defer(future::plan(old_plan))

  out <- furrr::future_map(
    1:2,
    function(i) {
      worker_routing <- light$core_init(light)
      res <- accessibility:::r5_ttm(od, od, 60, worker_routing)
      list(
        pid = Sys.getpid(),
        java = rJava::.jcall("java.lang.System", "S", "getProperty", "java.version"),
        class = class(worker_routing$core)[1],
        error = res$error,
        result = res$result[order(fromId, toId)],
        max_heap = rJava::.jcall(
          rJava::.jcall("java.lang.Runtime", "Ljava/lang/Runtime;", "getRuntime"),
          "J",
          "maxMemory"
        )
      )
    },
    .options = furrr::furrr_options(
      packages = c("data.table", "r5r", "rJava", "logger", "accessibility"),
      seed = TRUE,
      stdout = FALSE
    )
  )

  expect_length(unique(vapply(out, `[[`, integer(1), "pid")), 2L)
  expect_false(Sys.getpid() %in% vapply(out, `[[`, integer(1), "pid"))
  for (w in out) {
    expect_null(w$error)
    expect_equal(w$class, "r5r_network")
    expect_match(w$java, "^21\\.")
    # jMem = "2G" must reach the JVM started in the worker
    expect_lt(w$max_heap, 3e9)
  }
  main <- r5_ttm(od, od, 60, routing)$result
  expect_equal(out[[1]]$result, main[order(fromId, toId)])
  expect_equal(out[[1]]$result, out[[2]]$result)
})
