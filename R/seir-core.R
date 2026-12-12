#' Unified mass-conserving daily SEIR core
#'
#' States and flows are recorded at the end of each day. Cohorts enter at
#' the end of a day and accrue development starting on the following day.
#' Two FIFO queues use cumulative physiological development clocks, giving
#' amortised O(duration) runtime and O(duration) storage.
#' @keywords internal
#' @dev
.run_seir_core <- function(
  lex_on, duration, onset_idx, H0, Iprim, Rc, p_days, i_days,
  RRG_vals, RRS_vals, a_vals, Sx, RRLEX_vals = NULL
) {
  scalar <- function(x, lower, strict = FALSE) {
    is.numeric(x) && length(x) == 1L && is.finite(x) &&
      (if (strict) x > lower else x >= lower)
  }
  if (!scalar(duration, 1) || duration != floor(duration) ||
      !scalar(H0, 0) || !scalar(Sx, 0, TRUE) ||
      !scalar(onset_idx, 1) || onset_idx != floor(onset_idx) ||
      onset_idx > duration) {
    stop("Invalid duration, onset, initial sites or carrying capacity")
  }
  if (!lex_on || is.null(RRLEX_vals)) RRLEX_vals <- numeric(duration)
  daily <- list(Iprim = Iprim, Rc = Rc, p_days = p_days,
                i_days = i_days, RRG_vals = RRG_vals, RRS_vals = RRS_vals,
                a_vals = a_vals, RRLEX_vals = RRLEX_vals)
  for (nm in names(daily)) {
    x <- daily[[nm]]
    if (!is.numeric(x) || length(x) != duration ||
        any(!is.finite(x)) || any(x < 0)) {
      stop(sprintf("Invalid daily vector: %s", nm))
    }
  }
  if (any(p_days < 1) || any(i_days < 1)) {
    stop("Latent and infectious periods must be at least one day")
  }
  if (any(a_vals < 1)) stop("Aggregation coefficients must be >= 1")

  sites <- latent <- infectious <- removed <- senesced <- numeric(duration)
  rateinf <- rlex <- rtransfer <- rremoved <- rgrowth <- rsenesced <- numeric(duration)
  # One entry per day in each queue; zero-sized cohorts are harmless.
  e_amount <- i_amount <- e_due <- i_due <- numeric(duration)
  e_head <- i_head <- 1L
  e_clock <- i_clock <- 0
  H <- H0
  E <- I <- R <- S <- 0
  tol <- 64 * .Machine$double.eps

  for (t in seq_len(duration)) {
    # Advance existing cohorts only. New arrivals are queued below.
    e_clock <- e_clock + 1 / p_days[t]
    i_clock <- i_clock + 1 / i_days[t]
    M <- T <- 0
    while (i_head < t && i_due[i_head] <= i_clock + tol * max(1, i_clock)) {
      M <- M + i_amount[i_head]
      i_head <- i_head + 1L
    }
    while (e_head < t && e_due[e_head] <= e_clock + tol * max(1, e_clock)) {
      T <- T + e_amount[e_head]
      e_head <- e_head + 1L
    }
    E <- E - T
    I <- I - M + T
    R <- R + M
    # Suppress only round-off residuals in emptied queues.
    if (e_head == t) E <- 0
    if (i_head == t) I <- T

    D <- E + I + R
    total <- H + D
    cofr <- if (total > 0) H / total else 0
    # Nonnegative logistic growth; no negative growth above capacity.
    G <- min(max(0, Sx - total), RRG_vals[t] * H * max(0, 1 - total / Sx))
    # Preserve the legacy primary-inoculation override on onset day.
    N <- if (t == onset_idx) Iprim[t] else I * Rc[t] * cofr^a_vals[t]
    X <- RRLEX_vals[t] * I * cofr
    Q <- RRS_vals[t] * H
    demand <- c(N, X, Q)
    if (any(!is.finite(demand))) stop("Non-finite daily flow")
    # Competing losses share opening healthy tissue proportionally.
    # Newly grown tissue becomes available on the following day.
    peak <- max(demand)
    if (peak > 0) {
      weights <- demand / peak
      if (peak > H / sum(weights)) demand <- H * weights / sum(weights)
    }
    N <- demand[1L]; X <- demand[2L]; Q <- demand[3L]
    H <- max(0, H - sum(demand)) + G
    E <- E + N
    I <- I + X
    S <- S + Q

    e_amount[t] <- N
    e_due[t] <- e_clock + 1
    i_amount[t] <- T + X
    i_due[t] <- i_clock + 1
    sites[t] <- H; latent[t] <- E; infectious[t] <- I
    removed[t] <- R; senesced[t] <- S
    rateinf[t] <- N; rlex[t] <- X; rtransfer[t] <- T
    rremoved[t] <- M; rgrowth[t] <- G; rsenesced[t] <- Q
  }
  diseased <- latent + infectious + removed
  living <- sites + latent + infectious
  intensity <- numeric(duration)
  ok <- living > 0
  intensity[ok] <- (latent[ok] + infectious[ok]) / living[ok]
  data.table::data.table(
    sites, latent, infectious, removed, senesced, rateinf, rlex,
    rtransfer, rremoved, rgrowth, rsenesced, diseased, intensity
  )
}

