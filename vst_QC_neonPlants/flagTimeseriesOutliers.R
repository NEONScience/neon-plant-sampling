#' @title Flag outliers in relatively short stemDiameter time-series in NEON VST data
#'
#' @description
#' Flags points in a short time series that both deviate from a robust linear trend and change faster than a threshold rate. Samples with fewer than three usable observations are never flagged.
#'
#' @details
#' Usable rows are those with non-missing time and response value. Times are converted to decimal years, so rates are expressed in units of value per year. Rows are sorted by time before any calculation.
#'
#' The function works in two stages:
#'    - \strong{Rate check.} An adjacent pair of points is steep when \code{abs(diff(value)) / diff(time) >= threshold}. Both endpoints of a steep step are marked. Each point also receives a \code{rate_ratio}, the steepest adjacent step divided by \code{threshold}.
#'    - \strong{Outlier check.} The method depends on the number of usable rows \code{m}.
#'        - \strong{Small samples} (\code{m < min_rows_full}). A robust line is not used, because with few points trimming is not meaningful. Instead, each point's \code{outlier_ratio} is the smallest pairwise ratio to any other usable point, where the pairwise ratio is the absolute value difference divided by the product of the time gap and \code{threshold}. A point is an outlier only when it is steep relative to every other point. With fewer than three rows, no point is flagged, because two points cannot show which one is anomalous.
#'        - \strong{Full samples} (\code{m >= min_rows_full}). The function fits a least trimmed squares line by exhaustive enumeration over subsets of size \code{h}, using all subsets when there are at most \code{max_subsets} and a random sample of subsets otherwise. The line is refit by ordinary least squares on the retained points. The baseline fit uses \code{max(min_keep, m - min(1, max_drop))} points; when possible, it is compared with a fit using \code{max(min_keep, m - max_drop)} points. The \code{outlier_ratio} is \code{deviation / tolerance}, where \code{deviation} is the absolute residual from the refit line.
#'
#' For the full-sample branch, the baseline and alternative drop rules are compared by leave-one-out (LOO) prediction when the alternative retains fewer points. Each usable point is held out in turn and predicted from a fit on the others, with the corresponding retained-point count subject to \code{min_keep}. The alternative rule is accepted only if its median absolute LOO error is less than \code{(1 - delta)} times the baseline median. Otherwise the baseline rule is used. With the default \code{max_drop = 2}, these are the one-drop and two-drop rules; the alternative is not considered if it would retain no fewer points than the baseline.
#'
#' The tolerance for each point is \code{threshold * nearest_gap}, where \code{nearest_gap} is the time distance to the nearest other usable point. A point is an outlier when its \code{outlier_ratio} exceeds 1.
#'
#' The \code{combine} argument sets how the two checks are merged. With \code{"intersect"}, a point must be flagged by both checks. With \code{"union"}, it needs to be flagged by either check. The score used to rank candidates is \code{pmin(outlier_ratio, rate_ratio)} for \code{"intersect"} and \code{pmax(outlier_ratio, rate_ratio)} for \code{"union"}.
#'
#' To limit over-flagging, at most one point is flagged when \code{m < min_rows_full}, and at most two when \code{m >= min_rows_full}. When more candidates exceed the limit, the points with the highest combined scores are kept.
#'
#' If there are fewer than two usable rows, or if \code{combine = "intersect"} and no adjacent step reaches the threshold, the function returns the data with an all-\code{FALSE} flag column and no further checks are run.
#'
#' @param df A data frame containing the time, value, and flag columns for a single time series.
#'
#' @param threshold Numeric. Rate threshold in value units per year, also used to scale the tolerance. The default is \code{3.5} (cm/year for stemDiameter).
#'
#' @param value_col Character. Name of the numeric value column. The default is \code{"stemDiameter"}.
#'
#' @param time_col Character. Name of the time column. It may be a \code{Date}, \code{POSIXt}, or numeric column, where numeric values are used as they are. The default is \code{"estimatedDate"}.
#'
#' @param flag_col Character. Name of the logical output column. The function creates the column if it does not exist, and values in this column are overwritten if the column already exists in df. The default is \code{"diameterFlag"}.
#'
#' @param combine Character. Either \code{"intersect"} (default) or \code{"union"}. See Details.
#'
#' @param max_drop Integer. Maximum number of points the alternative robust fit may drop; the baseline fit drops up to one point (or \code{max_drop} if smaller). Fits retain at least \code{min_keep} points. The default is \code{2}. Used only in the full-sample branch.
#'
#' @param min_keep Integer. Minimum number of points used in the robust line fit. The default is \code{3}.
#'
#' @param delta Numeric. Required relative improvement in median LOO error for accepting the alternative drop rule over the baseline rule. For example, \code{0.10} requires the alternative median to be at least 10 percent lower. The default is \code{0.10}. Used only in the full-sample branch.
#'
#' @param min_rows_full Integer. Number of usable rows needed for the full-sample branch, which may compare drop rules and allows up to two flags. The default is \code{5}.
#'
#' @param max_subsets Integer. Maximum number of subsets enumerated exactly when fitting the robust line. Above this limit, subsets are sampled. The default is \code{20000}.
#'
#' @return The input data frame, with \code{flag_col} added or replaced. It is a logical vector aligned with the rows of \code{df}, where \code{TRUE} marks a flagged observation. Rows with missing time or value are never flagged.
#'
#' When the outlier checks run, the data frame carries an attribute \code{"flag_info"}, a list with the following elements:
#'    - \code{method}: \code{"pairwise"} for small samples or \code{"lts"} for full samples.
#'    - \code{small_sample}: logical, \code{TRUE} when \code{m < min_rows_full}.
#'    - \code{h_used}: the number of points retained in the robust fit, or \code{NA} for small samples.
#'    - \code{two_drop_considered}: logical, whether the alternative drop rule was compared by LOO (a two-drop rule by default).
#'    - \code{loo}: \code{NULL} if no comparison was run, otherwise a list with \code{cv_one_drop}, \code{cv_two_drop}, and \code{accepted}. The second CV value is for the alternative rule, which is a two-drop rule by default.
#'    - \code{outlier_ratio}: a numeric vector aligned with the rows of \code{df}, with \code{NA} for rows that were not usable.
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
}


#--> This version used LOO with only 3 points which removes the "robustness" 
#--> Outcome was that an initial anomalously high value was kept and should not have been
#--> Function above uses only pairwise comparisons and avoids LOO and ltsFit when m (number of rows) < min_rows_full (5).

# flagTimeseriesOutliers <- function(df,
#                                    threshold = 3.5,
#                                    value_col = "stemDiameter",
#                                    time_col = "estimatedDate",
#                                    flag_col = "diameterFlag",
#                                    combine = c("intersect", "union"),
#                                    max_drop = 2,
#                                    min_keep = 3,
#                                    delta = 0.10,          # required relative LOO improvement to accept a second drop
#                                    min_rows_full = 5,     # rows needed to consider a second drop and a second flag
#                                    max_subsets = 20000) { # exact enumeration limit for ltsFit
#   
#   combine <- match.arg(combine)
#   n_rows <- nrow(df)
#   flags_out <- rep(FALSE, n_rows)
#   
#   #   Convert time to decimal years so the rate is in cm/year
#   time_raw <- df[[time_col]]
#   time_yr <- if (lubridate::is.Date(time_raw) || lubridate::is.POSIXt(time_raw)) {
#     lubridate::decimal_date(time_raw)
#   } else {
#     as.numeric(time_raw)
#   }
#   value <- as.numeric(df[[value_col]])
#   
#   #   Only usable rows take part; sort by time
#   keep_idx <- which(!is.na(time_yr) & !is.na(value))
#   if (length(keep_idx) < 2) {
#     df[[flag_col]] <- flags_out
#     return(df)
#   }
#   
#   ord <- keep_idx[order(time_yr[keep_idx])]
#   t <- time_yr[ord]
#   v <- value[ord]
#   m <- length(ord)
#   
#   ##  Stage 1: Rate flag
#   dt <- diff(t)
#   dv <- diff(v)
#   rate <- ifelse(dt > 0, abs(dv) / dt, NA_real_)
#   steep <- !is.na(rate) & rate >= threshold
#   flag_rate <- c(FALSE, steep) | c(steep, FALSE)
#   
#   step_ratio <- ifelse(dt > 0, abs(dv) / dt / threshold, 0)
#   rate_ratio <- rep(0, m)
#   rate_ratio[-m] <- pmax(rate_ratio[-m], step_ratio)
#   rate_ratio[-1] <- pmax(rate_ratio[-1], step_ratio)
#   
#   #   Quick screen: with intersect, no steep rate means no flags
#   if (combine == "intersect" && !any(flag_rate)) {
#     df[[flag_col]] <- flags_out
#     return(df)
#   }
#   
#   ##  Tolerance uses the nearest neighbour in time, computed on all usable rows
#   gap_mat <- abs(outer(t, t, "-"))
#   diag(gap_mat) <- Inf
#   nearest_gap <- apply(gap_mat, 1, min)
#   tolerance <- threshold * nearest_gap
#   
#   ##  Helpers
#   
#   # Best h-point subset by residual sum of squares: exact if feasible, sampled otherwise
#   ltsFit <- function(t, v, h) {
#     n <- length(v)
#     tc <- t - mean(t)
#     subsets <- if (choose(n, h) <= max_subsets) {
#       utils::combn(n, h, simplify = FALSE)
#     } else {
#       lapply(seq_len(max_subsets), function(i) sort(sample.int(n, h)))
#     }
#     best <- NULL
#     best_ssr <- Inf
#     for (idx in subsets) {
#       fit_sub <- stats::lm(v[idx] ~ tc[idx])
#       ssr <- sum(stats::resid(fit_sub)^2)
#       if (ssr < best_ssr) {
#         best_ssr <- ssr
#         best <- list(idx = idx)
#       }
#     }
#     best
#   }
#   
#   # Outlier check on the full series for a given h
#   outlier_stage <- function(h) {
#     fit <- ltsFit(t, v, h)
#     flag <- rep(FALSE, m)
#     ratio <- rep(0, m)
#     if (!is.null(fit) && length(fit$idx) >= 2) {
#       ols <- stats::lm(v[fit$idx] ~ t[fit$idx])
#       cf <- stats::coef(ols)
#       deviation <- abs(v - (cf[1] + cf[2] * t))
#       ratio <- deviation / tolerance
#       ratio[is.na(ratio)] <- 0
#       flag <- ratio > 1
#     }
#     list(flag = flag, ratio = ratio)
#   }
#   
#   # Robust prediction for a held-out time, using a fit on the training rows
#   lts_predict <- function(t_tr, v_tr, t_new, h) {
#     fit <- ltsFit(t_tr, v_tr, h)
#     cf <- unname(stats::coef(stats::lm(v_tr[fit$idx] ~ t_tr[fit$idx])))
#     cf[1] + cf[2] * t_new
#   }
#   
#   # Leave-one-out absolute prediction errors for a rule that drops h_drop points
#   loo_error <- function(h_drop) {
#     err <- numeric(m)
#     for (i in seq_len(m)) {
#       h_tr <- max(min_keep, (m - 1) - h_drop)
#       err[i] <- abs(v[i] - lts_predict(t[-i], v[-i], t[i], h_tr))
#     }
#     err
#   }
#   
#   ##  Choose between the one-drop and two-drop rules
#   
#   drop_base <- min(1, max_drop)
#   h_base <- max(min_keep, m - drop_base)
#   h_alt <- max(min_keep, m - max_drop)
#   two_drop_considered <- m >= min_rows_full && h_alt < h_base
#   
#   h_use <- h_base
#   cv_info <- NULL
#   
#   if (two_drop_considered) {
#     cv_base <- stats::median(loo_error(drop_base))
#     cv_alt <- stats::median(loo_error(max_drop))
#     accept_alt <- cv_alt < (1 - delta) * cv_base
#     if (accept_alt) h_use <- h_alt
#     cv_info <- list(cv_one_drop = cv_base, cv_two_drop = cv_alt, accepted = accept_alt)
#   }
#   
#   ##  Stage 2: outlier flag using the selected rule
#   flag_outlier <- rep(FALSE, m)
#   outlier_ratio <- rep(0, m)
#   if (m > min_keep - 1) {
#     res <- outlier_stage(h_use)
#     flag_outlier <- res$flag
#     outlier_ratio <- res$ratio
#   }
#   
#   ##  Combine the two checks
#   flag_sorted <- if (combine == "intersect") {
#     flag_rate & flag_outlier
#   } else {
#     flag_rate | flag_outlier
#   }
#   
#   ##  Cap flags: 1 below min_rows_full, 2 at or above it
#   score <- if (combine == "intersect") {
#     pmin(outlier_ratio, rate_ratio)
#   } else {
#     pmax(outlier_ratio, rate_ratio)
#   }
#   
#   max_flags <- if (m >= min_rows_full) 2L else 1L
#   cand <- which(flag_sorted)
#   if (length(cand) > max_flags) {
#     keep <- cand[order(score[cand], decreasing = TRUE)][seq_len(max_flags)]
#     flag_sorted <- rep(FALSE, m)
#     flag_sorted[keep] <- TRUE
#   }
#   
#   ##  Map results back to the original row order
#   flags_out[ord] <- flag_sorted
#   df[[flag_col]] <- flags_out
#   
#   ratio_out <- rep(NA_real_, n_rows)
#   ratio_out[ord] <- outlier_ratio
#   attr(df, "flag_info") <- list(
#     h_used = h_use,
#     two_drop_considered = two_drop_considered,
#     loo = cv_info,
#     outlier_ratio = ratio_out
#   )
#   
#   df
# } # end function



#--> This version mandates dropping two points which is not desired --> only want to *consider* dropping two points and compare to what is achieved when one point is dropped
# flagTimeseriesOutliers <- function(df,
#                                    threshold = 3.5,
#                                    value_col = "stemDiameter",
#                                    time_col = "estimatedDate",
#                                    flag_col = "diameterFlag",
#                                    combine = c("intersect", "union"),
#                                    max_drop = 2,
#                                    min_keep = 3) {
#   
#   combine <- match.arg(combine)
#   n_rows <- nrow(df)
#   flags_out <- rep(FALSE, n_rows)
#   
#   #   Convert time to decimal years so the rate is in cm/year
#   time_raw <- df[[time_col]]
#   
#   time_yr <- if (lubridate::is.Date(time_raw) || lubridate::is.POSIXt(time_raw)) {
#     lubridate::decimal_date(time_raw)
#   } else {
#     as.numeric(time_raw)
#   }
#   
#   value <- as.numeric(df[[value_col]])
#   
#   #   Only usable rows take part in the calculations; sort by time
#   keep_idx <- which(!is.na(time_yr) & !is.na(value))
#   
#   if (length(keep_idx) < 2) {
#     df[[flag_col]] <- flags_out
#     return(df)
#   }
#   
#   ord <- keep_idx[order(time_yr[keep_idx])]
#   t <- time_yr[ord]
#   v <- value[ord]
#   m <- length(ord)
#   
#   
#   ##  Stage 1: Rate flag - Identify both endpoints of any steep adjacent increment
#   dt <- diff(t)
#   dv <- diff(v)
#   rate <- ifelse(dt > 0, abs(dv) / dt, NA_real_)
#   steep <- !is.na(rate) & rate >= threshold
#   flag_rate <- c(FALSE, steep) | c(steep, FALSE)
#   
#   #   Rate ratio per point: the steepest adjacent step, scaled so 1 = threshold
#   step_ratio <- ifelse(dt > 0, abs(dv) / dt / threshold, 0)
#   rate_ratio <- rep(0, m)
#   rate_ratio[-m] <- pmax(rate_ratio[-m], step_ratio)   # step i touches point i
#   rate_ratio[-1] <- pmax(rate_ratio[-1], step_ratio)   # step i touches point i + 1
#   
#   #   Quick screen: with intersect, no steep rate means no flags, so skip the fit
#   if (combine == "intersect" && !any(flag_rate)) {
#     df[[flag_col]] <- flags_out
#     return(df)
#   }
#   
#   
#   ##  Stage 2: Robust outlier flag using LTS, then a refit on retained points
#   flag_outlier <- rep(FALSE, m)
#   outlier_ratio <- rep(0, m)
#   
#   ltsFit <- function(t, v, h) {
#     t <- t - mean(t)                       # center time to keep the intercept stable
#     subsets <- utils::combn(length(v), h, simplify = FALSE)
#     best <- NULL
#     best_ssr <- Inf
#     for (idx in subsets) {
#       fit_sub <- stats::lm(v[idx] ~ t[idx])
#       ssr <- sum(stats::resid(fit_sub)^2)
#       if (ssr < best_ssr) {
#         best_ssr <- ssr
#         best <- list(idx = idx, coef = stats::coef(fit_sub))
#       }
#     }
#     best
#   }
#   
#   if (m > min_keep - 1) {
#     
#     h <- max(min_keep, m - max_drop)
#     d <- data.frame(t = t, v = v)
#     
#     fit <- tryCatch(
#       ltsFit(t = d$t, v = d$v, h = h),
#       error = function(e) NULL
#     )
#     
#     if (!is.null(fit) && length(fit$idx) >= 2) {
#       
#       ols <- stats::lm(v ~ t, data = d[fit$idx, , drop = FALSE])
#       pred <- stats::predict(ols, newdata = d)
#       deviation <- abs(v - pred)
#       
#       #   Find distance from each point to its nearest neighbour in time
#       gap_mat <- abs(outer(t, t, "-"))
#       diag(gap_mat) <- Inf
#       nearest_gap <- apply(gap_mat, 1, min)
#       
#       tolerance <- threshold * nearest_gap
#       outlier_ratio <- deviation / tolerance
#       outlier_ratio[is.na(outlier_ratio)] <- 0
#       flag_outlier <- outlier_ratio > 1
#     }
#   }
#   
#   
#   ##  Flag using "combine" logic
#   flag_sorted <- if (combine == "intersect") {
#     flag_rate & flag_outlier
#   } else {
#     flag_rate | flag_outlier
#   }
#   
#   ##  Limit flags: 1 for 3-4 rows, up to 2 for 5 or more rows.
#   #   Keep the flagged points that exceed their thresholds by the widest margin.
#   score <- if (combine == "intersect") {
#     pmin(outlier_ratio, rate_ratio)
#   } else {
#     pmax(outlier_ratio, rate_ratio)
#   }
#   
#   max_flags <- if (m >= 5) 2L else 1L
#   cand <- which(flag_sorted)
#   
#   if (length(cand) > max_flags) {
#     keep <- cand[order(score[cand], decreasing = TRUE)][seq_len(max_flags)]
#     flag_sorted <- rep(FALSE, m)
#     flag_sorted[keep] <- TRUE
#   }
#   
#   #   Map the flags back to the original row order
#   flags_out[ord] <- flag_sorted
#   df[[flag_col]] <- flags_out
#   df
#   
# } # end function