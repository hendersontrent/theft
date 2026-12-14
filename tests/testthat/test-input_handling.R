context("test-input_handling")

test_that("a tbl_ts with no key is treated as a single time series", {

  set.seed(1)
  y <- stats::rnorm(50)
  d <- tsibble::tsibble(t = 1:50, y = y, index = t)

  f <- calculate_features(d, feature_set = c("catch22", "moments"))
  expect_equal(nrow(f), 26)
  expect_equal(unique(f$id), 1L)
  expect_equal(f$values[f$names == "mean"], mean(y))

  # The same features as for the equivalent tbl_ts with an id key

  dk <- tsibble::tsibble(id = 1L, t = 1:50, y = y, key = id, index = t)
  expect_equal(as.data.frame(f), as.data.frame(calculate_features(dk, feature_set = c("catch22", "moments"))))

  # Also when the measured variable is itself called "id"

  f2 <- calculate_features(tsibble::tsibble(t = 1:50, id = y, index = t), feature_set = "moments")
  expect_equal(unique(f2$id), 1L)
  expect_equal(f2$values[f2$names == "mean"], mean(y))
})

test_that("key variables after the second are combined into the id", {

  set.seed(1)
  d <- expand.grid(id = c("s1", "s2"), group = "A", trial = c("t1", "t2"), timepoint = 1:30, stringsAsFactors = FALSE)
  d$values <- stats::rnorm(nrow(d))

  expect_message(f <- calculate_features(tsibble::as_tsibble(d, key = c("id", "group", "trial"), index = "timepoint"),
                                         feature_set = "moments"),
                 "combines `id`, `trial`")

  expect_equal(colnames(f), c("id", "group", "feature_set", "names", "values"))
  expect_equal(sort(unique(f$id)), c("s1_t1", "s1_t2", "s2_t1", "s2_t2"))
  expect_equal(anyDuplicated(f[, c("id", "group", "names")]), 0L)

  for(s in c("s1", "s2")){
    for(tr in c("t1", "t2")){
      expect_equal(f$values[f$id == paste0(s, "_", tr) & f$names == "mean"],
                   mean(d$values[d$id == s & d$trial == tr]))
    }
  }

  # Key values that only differ in where "_" falls would give duplicate IDs

  d2 <- data.frame(id = rep(c("a_b", "a"), each = 30), group = "A", trial = rep(c("c", "b_c"), each = 30),
                   timepoint = rep(1:30, 2), values = stats::rnorm(60))

  expect_error(calculate_features(tsibble::as_tsibble(d2, key = c("id", "group", "trial"), index = "timepoint"),
                                  feature_set = "moments"),
               "unique ID")
})

test_that("unknown feature set names are an error", {

  d <- tsibble::tsibble(id = "a", t = 1:30, y = stats::rnorm(30), key = id, index = t)

  expect_error(calculate_features(d, feature_set = "catch2"), "Unknown feature set\\(s\\): \"catch2\"")
  expect_error(calculate_features(d, feature_set = c("moments", "fft_features")), "\"fft_features\"")
  expect_error(calculate_features(d, feature_set = NULL), "Nothing to calculate")

  # Names are still case-insensitive

  expect_equal(unique(calculate_features(d, feature_set = "Moments")$feature_set), "moments")
})

test_that("time series containing non-finite values are removed", {

  set.seed(1)
  d <- rbind(data.frame(id = "a", timepoint = 1:30, values = stats::rnorm(30)),
             data.frame(id = "b", timepoint = 1:30, values = c(stats::rnorm(29), Inf)),
             data.frame(id = "c", timepoint = 1:30, values = c(-Inf, stats::rnorm(29))),
             data.frame(id = "d", timepoint = 1:30, values = c(stats::rnorm(14), NaN, stats::rnorm(15))))

  expect_message(f <- calculate_features(tsibble::as_tsibble(d, key = "id", index = "timepoint"), feature_set = "moments"),
                 "Removed 3 time series due to non-real values.")
  expect_equal(unique(f$id), "a")
  expect_true(all(is.finite(f$values)))
})

test_that("the measured variable must exist and be numeric", {

  d <- tsibble::tsibble(id = "a", t = 1:30, y = as.character(1:30), key = id, index = t)
  expect_error(calculate_features(d, feature_set = "moments"), "`y` must be numeric")

  d <- tsibble::tsibble(id = "a", t = 1:30, key = id, index = t)
  expect_error(calculate_features(d, feature_set = "moments"), "No measured variable")
})

test_that("a warning is given for time series with implicit gaps", {

  set.seed(1)
  d <- rbind(data.frame(id = "a", timepoint = 1:50, values = stats::rnorm(50)),
             data.frame(id = "b", timepoint = c(1:20, 31:60), values = stats::rnorm(50)))

  expect_warning(f <- calculate_features(tsibble::as_tsibble(d, key = "id", index = "timepoint"), feature_set = "moments"),
                 "1 time series has implicit gaps")
  expect_equal(nrow(f), 8)

  # Gaps in a Date index, in two series

  d2 <- rbind(data.frame(id = "a", date = as.Date("2020-01-01") + c(0:9, 12:29), values = stats::rnorm(28)),
              data.frame(id = "b", date = as.Date("2020-01-01") + c(0, 2:29), values = stats::rnorm(29)))

  expect_warning(calculate_features(tsibble::as_tsibble(d2, key = "id", index = "date"), feature_set = "moments"),
                 "2 time series have implicit gaps")

  # Series that start and end at different times have no gaps

  d3 <- rbind(data.frame(id = "a", timepoint = 5:54, values = stats::rnorm(50)),
              data.frame(id = "b", timepoint = 1:40, values = stats::rnorm(40)))

  expect_warning(calculate_features(tsibble::as_tsibble(d3, key = "id", index = "timepoint"), feature_set = "moments"), NA)
})

test_that("process_hctsa_file returns a tsibble ready for calculate_features", {

  f <- tempfile(fileext = ".mat")
  on.exit(unlink(f))

  write_hctsa_mat(f, timeSeriesData = list(c(1, 2, 3, 4, 5), c(6, 7, 8, 9)),
                  labels = c("s1", "s2"), keywords = c("noise", "ar,linear"))

  d <- process_hctsa_file(f)

  expect_s3_class(d, "tbl_ts")
  expect_equal(tsibble::key_vars(d), c("id", "group"))
  expect_equal(tsibble::index_var(d), "timepoint")
  expect_equal(colnames(d), c("id", "group", "timepoint", "values"))
  expect_type(d$id, "character")
  expect_type(d$group, "character")
  expect_equal(d$values[d$id == "s1"], c(1, 2, 3, 4, 5))
  expect_equal(d$values[d$id == "s2"], c(6, 7, 8, 9))
  expect_equal(unique(d$group[d$id == "s2"]), "ar,linear")

  features <- calculate_features(d, feature_set = "moments")
  expect_equal(features$values[features$id == "s1" & features$names == "mean"], 3)
  expect_equal(features$values[features$id == "s2" & features$names == "mean"], 7.5)
  expect_equal(unique(features$group[features$id == "s2"]), "ar,linear")
})

test_that("process_hctsa_file reads row-vector and matrix time series in full", {

  f <- tempfile(fileext = ".mat")
  on.exit(unlink(f))

  # Each series a row vector in a cell array

  write_hctsa_mat(f, timeSeriesData = list(c(1, 2, 3), c(4, 5)), labels = c("s1", "s2"), keywords = c("x", "y"), row = TRUE)
  d <- process_hctsa_file(f)
  expect_equal(d$values[d$id == "s1"], c(1, 2, 3))
  expect_equal(d$values[d$id == "s2"], c(4, 5))
  expect_equal(colnames(d), c("id", "group", "timepoint", "values"))

  # A matrix with one series per row

  write_hctsa_mat(f, timeSeriesData = rbind(c(1, 2, 3, 4), c(5, 6, 7, 8)), labels = c("s1", "s2"), keywords = c("x", "y"))
  d <- process_hctsa_file(f)
  expect_equal(d$values[d$id == "s1"], c(1, 2, 3, 4))
  expect_equal(d$values[d$id == "s2"], c(5, 6, 7, 8))
})

test_that("process_hctsa_file checks labels against the time series", {

  f <- tempfile(fileext = ".mat")
  on.exit(unlink(f))

  write_hctsa_mat(f, timeSeriesData = list(c(1, 2, 3), c(4, 5, 6)), labels = c("s1", "s1"), keywords = c("x", "y"))
  expect_error(process_hctsa_file(f), "unique entry in 'labels'")

  write_hctsa_mat(f, timeSeriesData = list(c(1, 2, 3), c(4, 5, 6)), labels = "s1", keywords = c("x", "y"))
  expect_error(process_hctsa_file(f), "one entry per time series")
})
