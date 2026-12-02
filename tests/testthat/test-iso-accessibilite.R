# iso_accessibilite() groups the origins and, in each group, routes the
# destinations from a few random "anchor" origins to prune the other origins'
# routing (see access_on_groupe()). Origins too far from every anchor of their
# group are silently dropped (jobs = 0), so the result is only close to exact:
# the tests check that it never over-counts and is exact for most origins
# (about 88% with one anchor per group, as when run sequentially).
#
# The raster output is not tested: Porto Alegre has negative EPSG:3035
# coordinates, which r3035::idINS2point cannot parse.

test_that("iso_accessibilite returns cumulative accessibility per origin", {
  skip_if_no_iso_deps()
  skip_if_no_java21()

  res <- iso_test_reference()

  expect_s3_class(res, "data.table")
  expect_contains(names(res), c("fromId", "temps", "jobs", "lon", "lat", "x", "y", "gr"))
  expect_setequal(res$temps, c(5L, 10L))
  expect_equal(nrow(res), 2L * data.table::uniqueN(res$fromId))
  expect_false(anyNA(res$jobs))
  expect_gt(max(res$jobs), 0)
  wide <- data.table::dcast(res, fromId ~ temps, value.var = "jobs")
  expect_true(all(wide[["10"]] >= wide[["5"]]))
  expect_lte(max(res$jobs), sum(r5_test_quoi()$jobs, na.rm = TRUE))
  expect_gt(data.table::uniqueN(res$gr), 1L)
})

test_that("iso_accessibilite agrees with a direct r5r travel time matrix", {
  skip_if_no_iso_deps()
  skip_if_no_java21()

  check <- iso_exact_check(iso_test_reference(), r5_test_routing("WALK"))

  expect_equal(check$n_over, 0L)
  expect_gte(check$share_exact, 0.8)
})

test_that("iso_accessibilite can return an sf in EPSG:3035", {
  skip_if_no_iso_deps()
  skip_if_no_java21()

  res <- run_iso_accessibilite(r5_test_routing("WALK"), out = "sf")

  expect_s3_class(res, "sf")
  expect_equal(sf::st_crs(res)$epsg, 3035L)
  expect_equal(nrow(res), nrow(iso_test_reference()))
})

test_that("iso_accessibilite runs under furrr and rebuilds the network in workers", {
  skip_if_no_iso_deps()
  skip_if_no_java21()
  skip_if_dev_package()
  skip_if_not_installed("future")
  skip_if_not_installed("furrr")
  routing <- r5_test_routing("WALK")
  reference <- iso_test_reference()
  logs <- withr::local_tempdir()

  old_plan <- future::plan(future::multisession, workers = 2)
  withr::defer(future::plan(old_plan))

  res <- run_iso_accessibilite(routing, out = "data.table", future = TRUE, logs = logs)

  expect_setequal(res$fromId, reference$fromId)
  expect_equal(names(res), names(reference))
  expect_equal(nrow(res), nrow(reference))
  # random anchors differ between sequential and parallel runs, and with a
  # single anchor per group most of the differences are origins dropped in one
  # run only (about 89% of the rows agree)
  key <- c("fromId", "temps")
  merged <- merge(res, reference, by = key, suffixes = c("", "_seq"))
  expect_gte(mean(merged$jobs == merged$jobs_seq), 0.8)
  check <- iso_exact_check(res, routing)
  expect_equal(check$n_over, 0L)
  expect_gte(check$share_exact, 0.8)

  # both workers logged, each under its own pid
  log <- readLines(list.files(file.path(logs, "logs"), full.names = TRUE)[[1]])
  pids <- unique(sub("^[A-Z]+ \\[([0-9]+)\\].*", "\\1", grep("^[A-Z]+ \\[[0-9]+\\]", log, value = TRUE)))
  expect_gte(length(pids), 2L)
})

test_that("iso_accessibilite with ttm_out returns one travel time table per group", {
  skip_if_no_iso_deps()
  skip_if_no_java21()

  res <- iso_test_ttm()

  expect_equal(res$type, "dt")
  expect_equal(res$origin, "r5")
  expect_equal(res$mode, "WALK")
  expect_type(res$time_table, "list")
  expect_true(all(vapply(res$time_table, data.table::is.data.table, logical(1))))
  expect_true(all(names(res$time_table) %in% res$groupes))
  expect_equal(data.table::key(res$time_table[[1]]), "fromId")

  tab <- data.table::rbindlist(res$time_table, fill = TRUE)
  expect_contains(names(tab), c("fromId", "toId", "travel_time"))
  expect_lte(max(tab$travel_time), 10L)
  expect_false(anyDuplicated(tab[, .(fromId, toId)]) > 0)
  expect_true(all(tab$fromId %in% res$fromId$id))
  expect_true(all(tab$toId %in% res$toId$id))
  expect_equal(nrow(res$toId), nrow(r5_test_quoi()))
})

test_that("the ttm_out tables rebuild the aggregated accessibility", {
  skip_if_no_iso_deps()
  skip_if_no_java21()
  reference <- iso_test_reference()

  for (tmax in c(5L, 10L)) {
    expected <- reference[temps == tmax, .(fromId, jobs)]
    rebuilt <- iso_jobs_from_ttm(iso_test_ttm()$time_table, tmax)
    merged <- merge(expected, rebuilt, by = "fromId", all.x = TRUE, suffixes = c("", "_ttm"))
    # origins without any reachable destination have no row in the tables
    merged[is.na(jobs_ttm), jobs_ttm := 0]
    expect_equal(merged$jobs_ttm, merged$jobs)
  }
})

test_that("iso_accessibilite saves one file per group in dir and gives the same result", {
  skip_if_no_iso_deps()
  skip_if_no_java21()
  routing <- r5_test_routing("WALK")
  # the parent folder does not exist yet
  dir <- file.path(withr::local_tempdir(), "steps", "nested")

  res <- run_iso_accessibilite(routing, out = "data.table", dir = dir)

  expect_true(dir.exists(dir))
  files <- list.files(dir, pattern = "\\.rda$")
  reference <- iso_test_reference()
  expect_gte(length(files), data.table::uniqueN(reference$gr))
  expect_true(all(unique(res$gr) %in% sub("\\.rda$", "", files)))
  expect_equal(iso_comparable(res), iso_comparable(reference))
})

test_that("iso_accessibilite reuses the groups already saved in dir", {
  skip_if_no_iso_deps()
  skip_if_no_java21()
  routing <- r5_test_routing("WALK")
  reference <- iso_test_reference()
  dir <- file.path(withr::local_tempdir(), "steps")
  run_iso_accessibilite(routing, out = "data.table", dir = dir)

  # tamper with one saved group: a rerun must read it back instead of recomputing
  files <- list.files(dir, pattern = "\\.rda$", full.names = TRUE)
  saved <- lapply(files, qs2::qs_read)
  target <- which(!vapply(saved, is.null, logical(1)))[[1]]
  saved[[target]][, jobs := 1e9]
  qs2::qs_save(saved[[target]], files[[target]], compress_level = 1L)
  group <- sub("\\.rda$", "", basename(files[[target]]))

  res <- run_iso_accessibilite(routing, out = "data.table", dir = dir)

  expect_lt(max(reference$jobs), 1e9)
  expect_gte(max(res[gr == group]$jobs), 1e9)
  # skipping the saved groups changes the random anchors of the others
  merged <- merge(
    res[gr != group, .(fromId, temps, jobs)],
    reference[, .(fromId, temps, jobs)],
    by = c("fromId", "temps"),
    suffixes = c("", "_ref")
  )
  expect_gte(mean(merged$jobs == merged$jobs_ref), 0.95)
})

test_that("iso_accessibilite with ttm_out and dir reads the tables back from disk", {
  skip_if_no_iso_deps()
  skip_if_no_java21()
  dir <- file.path(withr::local_tempdir(), "steps")

  res <- run_iso_accessibilite(
    r5_test_routing("WALK"),
    ttm_out = TRUE,
    dir = dir
  )

  files <- list.files(dir, pattern = "\\.rda$")
  expect_setequal(sub("\\.rda$", "", files), res$groupes)
  expect_true(all(vapply(res$time_table, data.table::is.data.table, logical(1))))
  expect_equal(data.table::key(res$time_table[[1]]), "fromId")
  cols <- c("fromId", "toId", "travel_time")
  from_disk <- data.table::rbindlist(res$time_table, fill = TRUE)[order(fromId, toId), ..cols]
  in_memory <- data.table::rbindlist(iso_test_ttm()$time_table, fill = TRUE)[order(fromId, toId), ..cols]
  expect_equal(from_disk, in_memory)
})

test_that("iso_accessibilite with table2disk and no dir uses the session tempdir", {
  skip_if_no_iso_deps()
  skip_if_no_java21()
  reference <- iso_test_reference()
  groups <- unique(reference$gr)
  # the files are removed before the run, so that no stale group is reused
  saved <- file.path(tempdir(), paste0(groups, ".rda"))
  withr::defer(unlink(saved))
  file.create(saved[[1]])

  expect_no_warning(
    res <- run_iso_accessibilite(
      r5_test_routing("WALK"),
      out = "data.table",
      table2disk = TRUE
    )
  )

  expect_true(all(file.exists(saved)))
  expect_gt(file.size(saved[[1]]), 0)
  expect_equal(iso_comparable(res), iso_comparable(reference))
})
