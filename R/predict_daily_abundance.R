#' Predict daily spawner abundance
#'
#' Calculate posterior estimates of the number of spawners
#' present on each day for each group and year.
#'
#' @param fit A fitted spawnBayes model.
#' @param CI Numeric vector of credible interval widths.
#' Multiple intervals may be supplied (e.g., `c(66, 95)`).
#' @param groups Optional character vector specifying a subset
#' of groups to include.
#'
#' @return A data frame containing group, year, date, day,
#' median predicted abundance (`fish`), and lower and upper
#' credible interval bounds for each requested interval.
#'
#' @export
predict_daily_abundance <- function(fit, CI = c(66, 95), groups = NULL) {
  
  if (!inherits(fit, "spawnBayes_fit"))
    stop("fit must be a spawnBayes_fit object.", call. = FALSE)
  
  if (!is.numeric(CI) || anyNA(CI) || any(!is.finite(CI)) ||
      any(CI <= 0 | CI >= 100))
    stop("All CI values must be numeric and between 0 and 100.", call. = FALSE)
  
  CI <- sort(unique(CI), decreasing = TRUE)
  
  lookup <- fit$stan_inputs$log_run_lookup
  day_stand <- fit$stan_inputs$day_stand
  max_day <- max(fit$stan_inputs$stan_data$day)
  
  if (!is.null(groups)) {
    missing_groups <- setdiff(groups, unique(lookup$group))
    if (length(missing_groups) > 0)
      stop(paste("Unknown group(s):", paste(missing_groups, collapse = ", ")), call. = FALSE)
  }
  
  arrival <- fit$fit$draws("arrival", format = "matrix")
  arrival_spread <- fit$fit$draws("arrival_spread", format = "matrix")
  exit_lag <- fit$fit$draws("exit_lag", format = "matrix")
  exit_spread <- fit$fit$draws("exit_spread", format = "matrix")
  log_run <- fit$fit$draws("log_run", format = "matrix")
  
  stopifnot(nrow(lookup) == ncol(log_run))
  
  selected <- seq_len(ncol(log_run))
  if (!is.null(groups))
    selected <- selected[lookup$group[selected] %in% groups]
  
  spawn_curves <- vector("list", length(selected))
  
  for (i in seq_along(selected)) {
    
    j <- selected[i]
    
    live <- sapply(-5:max_day, function(x) {
      
      entered <- stats::pnorm(x, arrival[, j], arrival_spread[, j])
      exited <- stats::pnorm(x, arrival[, j] + exit_lag[, j], exit_spread[, j])
      
      exp(log_run[, j] + log(pmax(entered * (1 - exited), 1e-8)))
      
    })
    
    curve_dat <- data.frame(
      group = lookup$group[j],
      year = lookup$year[j],
      day = (-5:max_day) + day_stand,
      fish = apply(live, 2, median)
    )
    
    curve_dat$date <- as.Date(paste0(curve_dat$year, "-01-01")) + curve_dat$day - 1
    
    for (ci in CI) {
      
      alpha <- (1 - ci / 100) / 2
      
      curve_dat[[paste0("lower_", ci)]] <-
        apply(live, 2, stats::quantile, probs = alpha)
      
      curve_dat[[paste0("upper_", ci)]] <-
        apply(live, 2, stats::quantile, probs = 1 - alpha)
      
    }
    
    spawn_curves[[i]] <- curve_dat
  }
  
  ci_cols <- unlist(lapply(CI, function(ci) paste0(c("lower_", "upper_"), ci)))
  
  dplyr::bind_rows(spawn_curves) |>
    dplyr::select(group, year, date, day, fish, dplyr::all_of(ci_cols))
}