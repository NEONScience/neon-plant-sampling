### Dev scratchpad for timeseries outlier detection ###############################################################




#--> This version used LOO with only 3 points when m = 5 (number of input rows in the group) which removes the "robustness" 
#--> Outcome was that an initial anomalously high value was kept and should not have been
#--> Fix: function should use only pairwise comparisons and avoids LOO and ltsFit when m (number of rows) < min_rows_full (5).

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