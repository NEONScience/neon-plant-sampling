### Function flagTimeseriesOutliers: Flag time-series outliers first using a rate threshold and then with least trimmed squares robust regression

#--> combine argument: Controls how the "rate" and "outlier" checks in the function are combined to generate a flag. The "intersect" option creates a flag when a point fails both the "rate" and "outlier" checks; the "union" option creates a flag when either check fails.

#--> max_drop argument: The maximum number of stemDiameter points the robuts fit outlier check can consider dropping. The larger the number the slower the function performance due to the number of pairs to be considered for dropping growing exponentially.

#--> min_keep argument: The minimum number of stemDiameter points the robust fit outlier check must retain


flagTimeseriesOutliers <- function(df,
                                   threshold = 3.5,
                                   value_col = "stemDiameter",
                                   time_col = "estimatedDate",
                                   flag_col = "diameterFlag",
                                   combine = c("intersect", "union"),
                                   max_drop = 2,
                                   min_keep = 3) {
  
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
  
  #   Only usable rows take part in the calculations; sort by time
  keep_idx <- which(!is.na(time_yr) & !is.na(value))
  
  if (length(keep_idx) < 2) {
    df[[flag_col]] <- flags_out
    return(df)
  }
  
  ord <- keep_idx[order(time_yr[keep_idx])]
  t <- time_yr[ord]
  v <- value[ord]
  m <- length(ord)
  
  
  ##  Stage 1: Rate flag - Identify both endpoints of any steep adjacent increment
  dt <- diff(t)
  dv <- diff(v)
  rate <- ifelse(dt > 0, abs(dv) / dt, NA_real_)
  steep <- !is.na(rate) & rate >= threshold
  flag_rate <- c(FALSE, steep) | c(steep, FALSE)
  
  #   Rate ratio per point: the steepest adjacent step, scaled so 1 = threshold
  step_ratio <- ifelse(dt > 0, abs(dv) / dt / threshold, 0)
  rate_ratio <- rep(0, m)
  rate_ratio[-m] <- pmax(rate_ratio[-m], step_ratio)   # step i touches point i
  rate_ratio[-1] <- pmax(rate_ratio[-1], step_ratio)   # step i touches point i + 1
  
  #   Quick screen: with intersect, no steep rate means no flags, so skip the fit
  if (combine == "intersect" && !any(flag_rate)) {
    df[[flag_col]] <- flags_out
    return(df)
  }
  
  
  ##  Stage 2: Robust outlier flag using LTS, then a refit on retained points
  flag_outlier <- rep(FALSE, m)
  outlier_ratio <- rep(0, m)
  
  ltsFit <- function(t, v, h) {
    t <- t - mean(t)                       # center time to keep the intercept stable
    subsets <- utils::combn(length(v), h, simplify = FALSE)
    best <- NULL
    best_ssr <- Inf
    for (idx in subsets) {
      fit_sub <- stats::lm(v[idx] ~ t[idx])
      ssr <- sum(stats::resid(fit_sub)^2)
      if (ssr < best_ssr) {
        best_ssr <- ssr
        best <- list(idx = idx, coef = stats::coef(fit_sub))
      }
    }
    best
  }
  
  if (m > min_keep - 1) {
    
    h <- max(min_keep, m - max_drop)
    d <- data.frame(t = t, v = v)
    
    fit <- tryCatch(
      ltsFit(t = d$t, v = d$v, h = h),
      error = function(e) NULL
    )
    
    if (!is.null(fit) && length(fit$idx) >= 2) {
      
      ols <- stats::lm(v ~ t, data = d[fit$idx, , drop = FALSE])
      pred <- stats::predict(ols, newdata = d)
      deviation <- abs(v - pred)
      
      #   Find distance from each point to its nearest neighbour in time
      gap_mat <- abs(outer(t, t, "-"))
      diag(gap_mat) <- Inf
      nearest_gap <- apply(gap_mat, 1, min)
      
      tolerance <- threshold * nearest_gap
      outlier_ratio <- deviation / tolerance
      outlier_ratio[is.na(outlier_ratio)] <- 0
      flag_outlier <- outlier_ratio > 1
    }
  }
  
  
  ##  Flag using "combine" logic
  flag_sorted <- if (combine == "intersect") {
    flag_rate & flag_outlier
  } else {
    flag_rate | flag_outlier
  }
  
  ##  Limit flags: 1 for 3-4 rows, up to 2 for 5 or more rows.
  #   Keep the flagged points that exceed their thresholds by the widest margin.
  score <- if (combine == "intersect") {
    pmin(outlier_ratio, rate_ratio)
  } else {
    pmax(outlier_ratio, rate_ratio)
  }
  
  max_flags <- if (m >= 5) 2L else 1L
  cand <- which(flag_sorted)
  
  if (length(cand) > max_flags) {
    keep <- cand[order(score[cand], decreasing = TRUE)][seq_len(max_flags)]
    flag_sorted <- rep(FALSE, m)
    flag_sorted[keep] <- TRUE
  }
  
  #   Map the flags back to the original row order
  flags_out[ord] <- flag_sorted
  df[[flag_col]] <- flags_out
  df
  
} # end function