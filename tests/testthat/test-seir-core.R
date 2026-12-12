# Place in tests/testthat/ in epicrop.
core_case <- function(
  n = 40L,
  p = 5,
  i = 10,
  rc = 0,
  lex = 0,
  growth = 0,
  senescence = 0,
  initial = 100,
  inoculum = 10
) {
  .run_seir_core(
    duration = n,
    onset_idx = 1L,
    H0 = initial,
    Iprim = c(inoculum, rep(0, n - 1L)),
    Rc = rep_len(rc, n),
    p_days = rep_len(p, n),
    i_days = rep_len(i, n),
    RRG_vals = rep_len(growth, n),
    RRS_vals = rep_len(senescence, n),
    a_vals = rep(1, n),
    Sx = 1000,
    RRLEX_vals = if (is.null(lex)) NULL else rep_len(lex, n)
  )
}

check_balance <- function(x, initial = 100) {
  testthat::expect_equal(
    with(x, sites + latent + infectious + removed + senesced),
    initial + cumsum(x$rgrowth),
    tolerance = 1e-9
  )
  testthat::expect_equal(
    x$diseased,
    cumsum(x$rateinf + x$rlex),
    tolerance = 1e-9
  )
  testthat::expect_equal(diff(c(0, x$removed)), x$rremoved, tolerance = 1e-9)
  testthat::expect_equal(diff(c(0, x$senesced)), x$rsenesced, tolerance = 1e-9)
  testthat::expect_equal(
    diff(c(initial, x$sites)),
    x$rgrowth - x$rateinf - x$rlex - x$rsenesced,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    diff(c(0, x$latent)),
    x$rateinf - x$rtransfer,
    tolerance = 1e-9
  )
  testthat::expect_equal(
    diff(c(0, x$infectious)),
    x$rtransfer + x$rlex - x$rremoved,
    tolerance = 1e-9
  )
  testthat::expect_true(all(as.matrix(x) >= -1e-9))
  testthat::expect_true(all(x$intensity <= 1 + 1e-9))
}

testthat::test_that("fixed periods are exact and cohorts are exclusive", {
  x <- core_case()
  testthat::expect_equal(x$latent, c(rep(10, 5), rep(0, 35)))
  testthat::expect_equal(x$infectious, c(rep(0, 5), rep(10, 10), rep(0, 25)))
  testthat::expect_equal(x$removed, c(rep(0, 15), rep(10, 25)))
  check_balance(x)
})

testthat::test_that("variable periods accumulate development without losing cohorts", {
  x <- core_case(p = c(6, 4, 4, 2, rep(6, 36)), i = 2)
  testthat::expect_equal(which(x$rtransfer > 0), 4L)
  testthat::expect_equal(which(x$rremoved > 0), 6L)
  check_balance(x)
  check_balance(core_case(p = c(2, 6, 3), i = c(3, 8, 2), rc = 2, lex = 0.3))
})

testthat::test_that("growth, senescence and competing disease flows conserve sites", {
  check_balance(core_case(rc = 100, lex = 20, growth = 0.2, senescence = 0.1))
  check_balance(core_case(rc = 0, inoculum = 0, growth = 0.2, senescence = 0.1))
  check_balance(core_case(initial = 0, inoculum = 10), initial = 0)
  check_balance(core_case(inoculum = 1000))
})

testthat::test_that("invalid periods are rejected", {
  testthat::expect_error(core_case(p = 0), "at least one day")
  testthat::expect_error(core_case(i = 0.5), "at least one day")
})

testthat::test_that("NULL and zero lesion expansion are equivalent", {
  testthat::expect_identical(core_case(lex = NULL), core_case(lex = 0))
})

testthat::test_that("competing losses are allocated proportionally", {
  testthat::expect_equal(.allocate_healthy_sites(c(1, 2, 3), 12), c(1, 2, 3))
  testthat::expect_equal(.allocate_healthy_sites(c(1, 2, 3), 3), c(0.5, 1, 1.5))
  testthat::expect_equal(.allocate_healthy_sites(c(0, 0, 0), 0), numeric(3))
  testthat::expect_equal(.allocate_healthy_sites(rep(1e308, 3), 3), rep(1, 3))
})
