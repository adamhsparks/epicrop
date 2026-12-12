#' Unified mass-conserving daily SEIR core
#'
#' States and flows are recorded at the end of each day. Cohorts enter at
#' the end of a day and accrue development starting on the following day.
#' Two FIFO queues use cumulative physiological development clocks, giving
#' amortised O(duration) runtime and O(duration) storage.
#' H, E, I, R and S denote healthy, latent, infectious, removed and
#' physiologically senesced sites. G, N, X, Q, T and M denote growth,
#' infection, lesion expansion, senescence, transfer and removal.
#' @keywords internal
#' @dev
.run_seir_core <- function(
  duration,
  onset_idx,
  H0,
  Iprim,
  Rc,
  p_days,
  i_days,
  RRG_vals,
  RRS_vals,
  a_vals,
  Sx,
  RRLEX_vals = NULL
) {
  scalar <- function(x, lower, strict = FALSE) {
    is.numeric(x) &&
      length(x) == 1L &&
      is.finite(x) &&
      (if (strict) x > lower else x >= lower)
  }
  if (!scalar(duration, 1) || duration != floor(duration)) {
    cli::cli_abort("{.arg duration} must be a positive integer.")
  }
  if (
    !scalar(onset_idx, 1) ||
      onset_idx != floor(onset_idx) ||
      onset_idx > duration
  ) {
    cli::cli_abort("{.arg onset_idx} must be an integer within the simulation.")
  }
  if (!scalar(H0, 0)) {
    cli::cli_abort("{.arg H0} must be finite and nonnegative.")
  }
  if (!scalar(Sx, 0, strict = TRUE)) {
    cli::cli_abort("{.arg Sx} must be finite and positive.")
  }
  if (is.null(RRLEX_vals)) {
    RRLEX_vals <- numeric(duration)
  }
  daily <- list(
    Iprim = Iprim,
    Rc = Rc,
    p_days = p_days,
    i_days = i_days,
    RRG_vals = RRG_vals,
    RRS_vals = RRS_vals,
    a_vals = a_vals,
    RRLEX_vals = RRLEX_vals
  )
  for (nm in names(daily)) {
    x <- daily[[nm]]
    if (
      !is.numeric(x) ||
        length(x) != duration ||
        !all(is.finite(x)) ||
        any(x < 0)
    ) {
      cli::cli_abort("Invalid daily vector: {nm}")
    }
  }
  if (any(p_days < 1) || any(i_days < 1)) {
    cli::cli_abort("Latent and infectious periods must be at least one day")
  }
  if (any(a_vals < 1)) {
    cli::cli_abort("Aggregation coefficients must be >= 1")
  }

  sites <- latent <- infectious <- removed <- senesced <- numeric(duration)
  rateinf <- rlex <- rtransfer <- rremoved <- rgrowth <- rsenesced <- numeric(
    duration
  )
  # One entry per day in each queue; zero-sized cohorts are harmless.
  e_amount <- i_amount <- numeric(duration)
  e_head <- i_head <- 1L
  e_clock <- cumsum(1 / p_days)
  i_clock <- cumsum(1 / i_days)
  e_due <- e_clock + 1
  i_due <- i_clock + 1
  H <- H0
  E <- I <- R <- S <- 0
  tol <- 64 * .Machine$double.eps

  for (t in seq_len(duration)) {
    # Advance existing cohorts only. New arrivals are queued below.
    M <- T <- 0
    while (
      i_head < t && i_due[i_head] <= i_clock[t] + tol * max(1, i_clock[t])
    ) {
      M <- M + i_amount[i_head]
      i_head <- i_head + 1L
    }
    while (
      e_head < t && e_due[e_head] <= e_clock[t] + tol * max(1, e_clock[t])
    ) {
      T <- T + e_amount[e_head]
      e_head <- e_head + 1L
    }
    E <- E - T
    I <- I - M + T
    R <- R + M
    # Suppress only round-off residuals in emptied queues.
    if (e_head == t) {
      E <- 0
    }
    if (i_head == t) {
      I <- T
    }

    D <- E + I + R
    total <- H + D
    cofr <- if (total > 0) H / total else 0
    # Nonnegative logistic growth; no negative growth above capacity.
    capacity <- max(0, Sx - total)
    G <- if (capacity > 0) {
      min(capacity, RRG_vals[t] * H * (capacity / Sx))
    } else {
      0
    }
    # Preserve the legacy primary-inoculation override on onset day.
    N <- if (t == onset_idx) Iprim[t] else I * Rc[t] * cofr^a_vals[t]
    X <- RRLEX_vals[t] * I * cofr
    Q <- RRS_vals[t] * H
    demand <- c(N, X, Q)
    if (!all(is.finite(demand))) {
      cli::cli_abort("Non-finite daily flow")
    }
    # Competing losses share opening healthy tissue proportionally.
    # Newly grown tissue becomes available on the following day.
    demand <- .allocate_healthy_sites(demand, H)
    N <- demand[1L]
    X <- demand[2L]
    Q <- demand[3L]
    H <- max(0, H - sum(demand)) + G
    E <- E + N
    I <- I + X
    S <- S + Q

    e_amount[t] <- N
    i_amount[t] <- T + X
    sites[t] <- H
    latent[t] <- E
    infectious[t] <- I
    removed[t] <- R
    senesced[t] <- S
    rateinf[t] <- N
    rlex[t] <- X
    rtransfer[t] <- T
    rremoved[t] <- M
    rgrowth[t] <- G
    rsenesced[t] <- Q
  }
  diseased <- latent + infectious + removed
  living <- sites + latent + infectious
  intensity <- numeric(duration)
  ok <- living > 0
  intensity[ok] <- (latent[ok] + infectious[ok]) / living[ok]
  data.table::data.table(
    sites,
    latent,
    infectious,
    removed,
    senesced,
    rateinf,
    rlex,
    rtransfer,
    rremoved,
    rgrowth,
    rsenesced,
    diseased,
    intensity
  )
}


# Allocate competing losses proportionally without overflowing their sum.
.allocate_healthy_sites <- function(demand, available) {
  peak <- max(demand)
  if (peak == 0) {
    return(demand)
  }
  weights <- demand / peak
  total_weight <- sum(weights)
  if (peak > available / total_weight) {
    return(available * (weights / total_weight))
  }
  demand
}
