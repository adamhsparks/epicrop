# Deterministic fixtures: no HTTP requests or vcr cassettes.
.audpc_test_sim <- function() {
  sim <- data.table::data.table(
    simday = 1:3,
    dates = as.Date("2000-07-01") + 0:2,
    intensity = c(0, 0.5, 1),
    lat = 14.6774,
    lon = 121.25562
  )
  data.table::setattr(sim, "AUDPC", 1.0)
  data.table::setattr(sim, "class", c("epicrop.sim", class(sim)))
  sim
}

.audpc_test_weather <- function() {
  dates <- seq.Date(as.Date("2000-07-01"), as.Date("2000-12-31"), by = "day")
  wth <- data.table::data.table(
    YYYYMMDD = dates, dates = dates,
    DOY = as.integer(format(dates, "%j")),
    TEMP = 27, TMIN = 23, TMAX = 31, RHUM = 95, RAIN = 10,
    LAT = 14.6774, LON = 121.25562
  )
  data.table::setattr(wth, "class", c("epicrop.wth", class(wth)))
  wth
}

.audpc_test_seir <- function(duration = 120, onset = 20, I0 = 1,
                             RcOpt = 0.61) {
  seir(
    wth = .audpc_test_weather(), emergence = "2000-07-01",
    onset = onset, duration = duration, H0 = 600, I0 = I0,
    RcA = cbind(c(0, 120), c(1, 1)),
    RcT = cbind(c(0, 50), c(1, 1)),
    RcOpt = RcOpt, p = 6, i = 19, Sx = 100000, a = 1
  )
}

# ---- Extraction and input validation ----------------------------------------

test_that("audpc_dt validates input class", {
  expect_error(audpc_dt(data.frame()), class = "rlang_error")
  expect_error(audpc_dt(data.frame()), "epicrop.sim")
  expect_error(audpc_dt(data.table::data.table(AUDPC = 10)), "epicrop.sim")
})

test_that("audpc_dt returns data.table with correct structure", {
  result <- audpc_dt(.audpc_test_sim())
  expect_s3_class(result, "data.table")
  expect_s3_class(result, "data.frame")
  expect_type(result$AUDPC, "double")
  expect_type(result$emergence, "character")
  expect_identical(nrow(result), 1L)
  expect_identical(result$emergence, "2000-07-01")
})

test_that("audpc_dt includes spatial columns when available", {
  result <- audpc_dt(.audpc_test_sim())
  expect_identical(result$lat, 14.6774)
  expect_identical(result$lon, 121.25562)
})

test_that("audpc_dt handles missing spatial columns", {
  sim <- .audpc_test_sim()
  sim[, `:=`(lat = NULL, lon = NULL)]
  result <- audpc_dt(sim)
  expect_s3_class(result, "data.table")
  expect_named(result, c("AUDPC", "emergence"))
})

test_that("audpc_dt sets key to emergence", {
  expect_identical(data.table::key(audpc_dt(.audpc_test_sim())), "emergence")
})

test_that("audpc_dt has correct column order", {
  cols <- names(audpc_dt(.audpc_test_sim()))
  expect_true(all(c("lat", "lon", "AUDPC", "emergence") %in% cols))
  expect_lt(match("lat", cols), match("AUDPC", cols))
  expect_lt(match("lon", cols), match("AUDPC", cols))
  expect_lt(match("AUDPC", cols), match("emergence", cols))
})

test_that("audpc_dt extracts AUDPC from attribute", {
  sim <- .audpc_test_sim()
  # Deliberately differ from the area under the intensity curve.
  data.table::setattr(sim, "AUDPC", 7.25)
  expect_identical(audpc_dt(sim)$AUDPC, 7.25)
})

test_that("audpc_dt does not modify input by reference", {
  sim <- .audpc_test_sim()
  original <- data.table::copy(sim)
  audpc_dt(sim)
  expect_identical(sim, original)
})

test_that("audpc_dt errors informatively when AUDPC missing", {
  sim <- .audpc_test_sim()
  data.table::setattr(sim, "AUDPC", NULL)
  expect_error(audpc_dt(sim), "AUDPC")
})

test_that("audpc_dt errors informatively when dates missing", {
  sim <- .audpc_test_sim()
  sim[, dates := NULL]
  expect_error(audpc_dt(sim), "dates|emergence")
})

test_that("get_audpc extracts AUDPC attribute from epicrop.sim", {
  sim <- .audpc_test_sim()
  data.table::setattr(sim, "AUDPC", 7.25)
  expect_identical(get_audpc(sim), 7.25)
})

test_that("get_audpc errors on non-epicrop.sim objects", {
  expect_error(get_audpc(data.frame()), "epicrop.sim")
  expect_error(get_audpc(list()), "epicrop.sim")
})

# ---- Numerical verification -------------------------------------------------

test_that(".calculate_audpc handles edge cases", {
  expect_equal(.calculate_audpc(0), 0)
  expect_equal(.calculate_audpc(0.5), 0)
  expect_equal(.calculate_audpc(c(0, 0.1)), 0.05)
  expect_equal(.calculate_audpc(rep(0, 10)), 0)
  expect_equal(.calculate_audpc(rep(0.5, 10)), 4.5)
  expect_equal(.calculate_audpc(seq(0, 1, length.out = 10)), 4.5)
})

test_that(".calculate_audpc uses trapezoidal rule correctly", {
  expect_equal(.calculate_audpc(c(0, 1)), 0.5)
  expect_equal(.calculate_audpc(c(1, 1)), 1)
  expect_equal(.calculate_audpc(c(0, 0.5, 1)), 1)
  expect_equal(.calculate_audpc(c(0.2, 0.8, 0.4, 0.1)), 1.35)
})

# ---- Integration with actual disease simulations ----------------------------

test_that("AUDPC calculation handles minimal simulations", {
  sim <- .audpc_test_seir(duration = 50, onset = 5)
  expect_s3_class(sim, "epicrop.sim")
  expect_identical(nrow(sim), 50L)
  value <- get_audpc(sim)
  expect_type(value, "double")
  expect_true(is.finite(value))
  expect_gt(value, 0)
})

test_that("AUDPC is calculated for all rice disease models", {
  models <- list(bacterial_blight, brown_spot, leaf_blast, sheath_blight, tungro)
  values <- vapply(models, function(model) {
    sim <- model(.audpc_test_weather(), emergence = "2000-07-01")
    value <- get_audpc(sim)
    expect_type(value, "double")
    expect_length(value, 1L)
    expect_true(is.finite(value))
    expect_gte(value, 0)
    result <- audpc_dt(sim)
    expect_s3_class(result, "data.table")
    expect_identical(result$AUDPC, value)
    expect_equal(value, .calculate_audpc(sim$intensity))
    value
  }, numeric(1))
  expect_gt(length(unique(values)), 1L)
})

test_that("AUDPC varies with simulation duration", {
  short <- .audpc_test_seir(duration = 60)
  long <- .audpc_test_seir(duration = 120)
  expect_equal(short$intensity, long$intensity[1:60])
  expect_gte(get_audpc(long), get_audpc(short))
})

test_that("AUDPC handles low disease conditions", {
  value <- get_audpc(.audpc_test_seir(RcOpt = 0.001))
  expect_true(is.finite(value))
  expect_gte(value, 0)
  expect_lte(value, 1)
})

test_that("AUDPC attribute persists in original object", {
  sim <- brown_spot(.audpc_test_weather(), emergence = "2000-07-01")
  original <- get_audpc(sim)
  subset <- sim[1:50]
  expect_identical(get_audpc(sim), original)
  expect_true(is.finite(original))
})

test_that("AUDPC is calculated from intensity column", {
  sim <- .audpc_test_seir()
  y <- sim$intensity
  # Independent trapezoidal calculation for equally spaced daily observations.
  expected <- sum(y) - (y[1L] + y[length(y)]) / 2
  expect_equal(get_audpc(sim), expected, tolerance = 1e-10)
})

test_that("AUDPC varies with onset timing under constant conditions", {
  early <- .audpc_test_seir(onset = 5, I0 = 10)
  late <- .audpc_test_seir(onset = 50, I0 = 10)
  expect_true(all(is.finite(c(get_audpc(early), get_audpc(late)))))
  expect_gte(get_audpc(late), 0)
  expect_gte(get_audpc(early), get_audpc(late))
})
