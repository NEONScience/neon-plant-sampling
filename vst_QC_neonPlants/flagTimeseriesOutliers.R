#' @title Flag outliers in relatively short stemDiameter time-series in NEON VST data
#'
#' @description
#' Flags rows whose stem diameter departs from a robust trend line by more than the change the time gap allows. Rows are sorted by time, and the function applies a rate check, an outlier check, and a flag cap. Series with fewer than \code{min_rows_full} usable rows use a separate pairwise rule. 
#'
#' The function is intentionally conservative. It is designed to identify rows that are very likely to need correction, not every row that looks unusual. A row that is not flagged is not verified as correct. It may still be an error that falls below the flagging thresholds. Results from this function are typically compared with the output of \code{flagDiameterIncrements}, which identifies a wider set of rows for investigation. Where the two flags disagree, the row should be reviewed manually.
#'
#' @details
#' The function works in four steps:
#' \enumerate{
#'   \item \strong{Rate check.} A row is a rate candidate if an adjacent step in time has a rate of at least \code{threshold} (in value units per year).
#'   \item \strong{Outlier check.} For \eqn{m \ge} \code{min_rows_full}, a least trimmed squares (LTS) fit on centred time keeps \eqn{h} points. The subset is found by exact enumeration when \code{choose(m, h)} is at most \code{max_subsets}, and by random sampling otherwise. A row is an outlier candidate if its absolute deviation from the robust line is greater than its tolerance. The tolerance is \code{threshold} times the distance to the nearest neighbour in time. 
#'   \item \strong{Drop count.} The one-drop model (\eqn{h = m - 1}) is the default. A two-drop model (\eqn{h = m - \code{max_drop}}) is accepted only when \eqn{m > \code{min_rows_full}} and its median leave-one-out (LOO) prediction error is less than \code{(1 - delta)} times the one-drop median. At \eqn{m = \code{min_rows_full}}, the LOO comparison is skipped because both rules would train on \code{min_keep} points. 
#'   \item \strong{Combine and cap.} \code{"intersect"} keeps rows that pass both checks. \code{"union"} keeps rows that pass either check. At most two flags are kept for \eqn{m \ge} \code{min_rows_full}. Under \code{"intersect"}, flags are ranked by the smaller of the outlier and rate ratios. Under \code{"union"}, rows that fail the outlier check rank first, then rows are ranked by outlier ratio, with rate ratio as a tie-breaker.
#' }
#'
#' For \eqn{m <} \code{min_rows_full}, the pairwise rule is used instead. It flags at most one row: the candidate whose removal leaves the steepest remaining adjacent rate within \code{threshold}. The combine option and the cap do not apply in this case.
#'
#' Time may be a \code{Date}, a \code{POSIXt}, or numeric decimal years. Dates and times are converted to decimal years so that rates are in value units per year. Rows with a missing time or value are ignored.
#'
#' @param df A data frame containing the value and time columns.
#' 
#' @param threshold Maximum allowed rate of change, in value units per year. Default \code{3.5}.
#' 
#' @param value_col Name of the column holding the measured values. Default \code{"stemDiameter"}.
#' 
#' @param time_col Name of the column holding the measurement times. Default \code{"estimatedDate"}.
#' 
#' @param flag_col Name of the logical column added to \code{df} for flags. Default \code{"diameterFlag"}.
#' 
#' @param combine How the rate and outlier checks are combined: \code{"intersect"} (both must flag the row) or \code{"union"} (either may flag the row).
#' 
#' @param max_drop Largest number of rows the LTS fit may drop. Default \code{2}. 
#' 
#' @param min_keep Smallest number of rows used to fit the line. Default \code{3}.
#' 
#' @param delta Required relative improvement in LOO prediction error before a second drop is accepted. Default \code{0.10}.
#' 
#' @param min_rows_full Number of usable rows needed to use the full LTS path and to allow two flags. Default \code{5}.
#' 
#' @param max_subsets Maximum number of subsets to enumerate exactly in \code{ltsFit}. Larger problems are sampled. Default \code{20000}.
#'
#' @return A copy of \code{df} with a logical flag column named by \code{flag_col}. The \code{"flag_info"} attribute is a list with:
#'   \describe{
#'     \item{\code{method}}{\code{"pairwise"} or \code{"lts"}.}
#'     \item{\code{small_sample}}{\code{TRUE} if fewer than \code{min_rows_full} usable rows were available.}
#'     \item{\code{h_used}}{Number of rows used in the final fit, or \code{NA} on the pairwise path.}
#'     \item{\code{two_drop_considered}}{\code{TRUE} only when the LOO comparison for a second drop was run.}
#'     \item{\code{loo}}{Median LOO errors for the one-drop and two-drop models and whether the two-drop model was accepted, or \code{NULL}.}
#'     \item{\code{outlier_ratio}}{Deviation divided by tolerance for each row, in the original row order. \code{NA} for rows that were not used.}
#'   }
#'

flagTimeseriesOutliers <- function(df,
                                   threshold = 3.5,
                                   value_col = "stemDiameter",
                                   time_col = "estimatedDate",
                                   flag_col = "diameterFlag",
                                   combine = c("intersect", "union"),
                                   max_drop = 2,
                                   min_keep = 3,
                                   delta = 0.10,          # required relative LOO improvement to accept a second drop
                                   min_rows_full = 5,     # rows needed to consider a second drop and a second flag
                                   max_subsets = 20000) { # exact enumeration limit for ltsFit
  
  combine <- match.arg(combine)
  n_rows <- nrow(df)
  flags_out <- rep(FALSE, n_rows)
  
  #   Convert time to decimal years so the rate is in cm/year
  time_raw <- df[[time_col]]
  time_yr <- if (lubridate::is.Date(time_raw) || lubridate::is.POSIXt(time_raw)) {
    lubridate::decimal_date(time_raw)
  } else {
    as.numeric(time_raw)
  }
  value <- as.numeric(df[[value_col]])
  
  #   Only usable rows take part; sort by time
  keep_idx <- which(!is.na(time_yr) & !is.na(value))
  if (length(keep_idx) < 2) {
    df[[flag_col]] <- flags_out
    return(df)
  }
  
  ord <- keep_idx[order(time_yr[keep_idx])]
  t <- time_yr[ord]
  v <- value[ord]
  m <- length(ord)
  
  ##  Stage 1: Rate flag
  dt <- diff(t)
  dv <- diff(v)
  rate <- ifelse(dt > 0, abs(dv) / dt, NA_real_)
  steep <- !is.na(rate) & rate >= threshold
  flag_rate <- c(FALSE, steep) | c(steep, FALSE)
  
  step_ratio <- ifelse(dt > 0, abs(dv) / dt / threshold, 0)
  rate_ratio <- rep(0, m)
  rate_ratio[-m] <- pmax(rate_ratio[-m], step_ratio)
  rate_ratio[-1] <- pmax(rate_ratio[-1], step_ratio)
  
  #   Quick screen: with intersect, no steep rate means no flags
  if (combine == "intersect" && !any(flag_rate)) {
    df[[flag_col]] <- flags_out
    return(df)
  }
  
  ##  Tolerance uses the nearest neighbour in time, computed on all usable rows
  gap_mat <- abs(outer(t, t, "-"))
  diag(gap_mat) <- Inf
  nearest_gap <- apply(gap_mat, 1, min)
  tolerance <- threshold * nearest_gap
  
  ##  Helpers
  
  # Best h-point subset by residual sum of squares: exact if feasible, sampled otherwise
  ltsFit <- function(t, v, h) {
    n <- length(v)
    tc <- t - mean(t)
    subsets <- if (choose(n, h) <= max_subsets) {
      utils::combn(n, h, simplify = FALSE)
    } else {
      lapply(seq_len(max_subsets), function(i) sort(sample.int(n, h)))
    }
    best <- NULL
    best_ssr <- Inf
    for (idx in subsets) {
      fit_sub <- stats::lm(v[idx] ~ tc[idx])
      ssr <- sum(stats::resid(fit_sub)^2)
      if (ssr < best_ssr) {
        best_ssr <- ssr
        best <- list(idx = idx)
      }
    }
    best
  }
  
  # Outlier check on the full series for a given h
  outlier_stage <- function(h) {
    fit <- ltsFit(t, v, h)
    flag <- rep(FALSE, m)
    ratio <- rep(0, m)
    if (!is.null(fit) && length(fit$idx) >= 2) {
      ols <- stats::lm(v[fit$idx] ~ t[fit$idx])
      cf <- stats::coef(ols)
      deviation <- abs(v - (cf[1] + cf[2] * t))
      ratio <- deviation / tolerance
      ratio[is.na(ratio)] <- 0
      flag <- ratio > 1
    }
    list(flag = flag, ratio = ratio)
  }
  
  # Robust prediction for a held-out time, using a fit on the training rows
  lts_predict <- function(t_tr, v_tr, t_new, h) {
    fit <- ltsFit(t_tr, v_tr, h)
    cf <- unname(stats::coef(stats::lm(v_tr[fit$idx] ~ t_tr[fit$idx])))
    cf[1] + cf[2] * t_new
  }
  
  # Leave-one-out absolute prediction errors for a rule that drops h_drop points
  loo_error <- function(h_drop) {
    err <- numeric(m)
    for (i in seq_len(m)) {
      h_tr <- max(min_keep, (m - 1) - h_drop)
      err[i] <- abs(v[i] - lts_predict(t[-i], v[-i], t[i], h_tr))
    }
    err
  }
  
  
  pairwise_stage <- function() {
    # Ratio of each step between time-adjacent rows (above 1 means steeper than threshold)
    step <- abs(diff(v)) / (diff(t) * threshold)
    step[is.nan(step)] <- 0   # identical times and values: no evidence of a step
    
    # Each row's smallest ratio to its neighbour(s), used for reporting and the cap score
    ratio <- pmin(c(Inf, step), c(step, Inf))
    
    # Candidates: rows with at least one steep adjacent step
    any_step <- pmax(c(0, step), c(step, 0)) > 1
    cand <- which(any_step)
    
    # Worst adjacent rate left after removing row k (removal bridges the gap)
    worst_after <- function(k) {
      tt <- t[-k]
      vv <- v[-k]
      if (length(tt) < 2) return(0)
      rates <- abs(diff(vv)) / diff(tt)
      rates[is.nan(rates)] <- 0   # duplicate times with identical values
      max(rates)
    }
    
    # Flag only the best candidate, and only if removing it leaves a series within threshold
    flag <- rep(FALSE, m)
    if (m >= 3 && length(cand) > 0) {
      scores <- vapply(cand, worst_after, numeric(1))
      best_pos <- which.min(scores)   # ties go to the earlier row
      if (scores[best_pos] <= threshold) flag[cand[best_pos]] <- TRUE
    }
    
    list(flag = flag, ratio = ratio)
  }
  
  
  ##  Stage 2: outlier flag, chosen by sample size
  
  small_sample <- m < min_rows_full
  h_use <- NA_integer_
  two_drop_considered <- FALSE
  cv_info <- NULL
  
  if (small_sample) {
    res <- pairwise_stage()
    flag_sorted <- res$flag        # winner already chosen; combine and cap do not apply
    outlier_ratio <- res$ratio
  } else {
    ##  Choose between the one-drop and two-drop rules
    drop_base <- min(1, max_drop)
    h_base <- max(min_keep, m - drop_base)
    h_alt <- max(min_keep, m - max_drop)
    
    # At m == min_rows_full, both rules would train on min_keep points, so LOO is skipped
    if (m > min_rows_full) {
      two_drop_considered <- h_alt < h_base
    }
    
    h_use <- h_base
    
    if (two_drop_considered) {
      cv_base <- stats::median(loo_error(drop_base))
      cv_alt <- stats::median(loo_error(max_drop))
      accept_alt <- cv_alt < (1 - delta) * cv_base
      if (accept_alt) h_use <- h_alt
      cv_info <- list(cv_one_drop = cv_base, cv_two_drop = cv_alt, accepted = accept_alt)
    }
    
    res <- outlier_stage(h_use)
    flag_outlier <- res$flag
    outlier_ratio <- res$ratio
    
    ##  Combine the two checks
    flag_sorted <- if (combine == "intersect") {
      flag_rate & flag_outlier
    } else {
      flag_rate | flag_outlier
    }
    
    ##  Cap at two flags for m >= min_rows_full
    cand <- which(flag_sorted)
    if (length(cand) > 2) {
      if (combine == "intersect") {
        score <- pmin(outlier_ratio, rate_ratio)
        keep <- cand[order(score[cand], decreasing = TRUE)][1:2]
      } else {
        # Union: rows that fail the outlier test rank first, then by outlier_ratio,
        # with rate_ratio only as a tie-breaker
        keep <- cand[order(!flag_outlier[cand], -outlier_ratio[cand], -rate_ratio[cand])][1:2]
      }
      flag_sorted <- rep(FALSE, m)
      flag_sorted[keep] <- TRUE
    }
  }
  
  
  ##  Map results back to the original row order
  flags_out[ord] <- flag_sorted
  df[[flag_col]] <- flags_out
  
  ratio_out <- rep(NA_real_, n_rows)
  ratio_out[ord] <- outlier_ratio
  attr(df, "flag_info") <- list(
    method = if (small_sample) "pairwise" else "lts",
    small_sample = small_sample,
    h_used = h_use,
    two_drop_considered = two_drop_considered,
    loo = cv_info,
    outlier_ratio = ratio_out
  )
  
  df
} # end function
