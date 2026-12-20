# ==============================================================================
# STS3409: Computational Statistics - Group Assignment 1
# Person 2: Maximum Likelihood Estimation (MLE) & Statistical Inference Engine
# Dataset: Hanoi, Vietnam Daily Climate Indicators (1950 - 2014)
# ==============================================================================

# ------------------------------------------------------------------------------
# 1. Helper Functions: Log-Likelihood, Score Vector, and Density/Quantiles
# ------------------------------------------------------------------------------

# Log-likelihood (positive) for Normal(mean, std.dev), Gamma(shape, rate), Weibull(shape, scale)
loglik_fn <- function(par, x, dist) {
  n <- length(x)
  if (dist == "Normal") {
    mean <- par[1]
    std.dev <- par[2]
    if (std.dev <= 0) return(-Inf)
    return(-n * log(std.dev) - 0.5 * n * log(2 * pi) - sum((x - mean)^2) / (2 * std.dev^2))
  } else if (dist == "Gamma") {
    alpha <- par[1] # shape
    beta  <- par[2] # rate
    if (alpha <= 0 || beta <= 0) return(-Inf)
    return(n * alpha * log(beta) - n * lgamma(alpha) + (alpha - 1) * sum(log(x)) - beta * sum(x))
  } else if (dist == "Weibull") {
    k      <- par[1] # shape
    lambda <- par[2] # scale
    if (k <= 0 || lambda <= 0) return(-Inf)
    return(n * log(k) - n * k * log(lambda) + (k - 1) * sum(log(x)) - sum((x / lambda)^k))
  } else {
    stop("Unsupported distribution. Choose 'Normal', 'Gamma', or 'Weibull'.")
  }
}

# Analytical Score Function U(theta) = d(loglik)/d(theta)
score_fn <- function(par, x, dist) {
  n <- length(x)
  if (dist == "Normal") {
    mean <- par[1]
    std.dev <- par[2]
    u_mu <- sum(x - mean) / (std.dev^2)
    u_sigma <- -n / std.dev + sum((x - mean)^2) / (std.dev^3)
    return(c(mean = u_mu, std.dev = u_sigma))
  } else if (dist == "Gamma") {
    alpha <- par[1]
    beta  <- par[2]
    u_alpha <- n * log(beta) - n * digamma(alpha) + sum(log(x))
    u_beta  <- n * alpha / beta - sum(x)
    return(c(shape = u_alpha, rate = u_beta))
  } else if (dist == "Weibull") {
    k      <- par[1]
    lambda <- par[2]
    z <- x / lambda
    u_k <- n / k - n * log(lambda) + sum(log(x)) - sum((z^k) * log(z))
    u_lambda <- -n * k / lambda + (k / lambda) * sum(z^k)
    return(c(shape = u_k, scale = u_lambda))
  }
}

# ------------------------------------------------------------------------------
# 2. Core MLE Engine: optim(), Fisher Info, Wald CI & Profile Likelihood CI
# ------------------------------------------------------------------------------
fit_mle <- function(x, dist = c("Normal", "Gamma", "Weibull"), conf_level = 0.95) {
  dist <- match.arg(dist)
  x <- x[is.finite(x)]
  if (dist %in% c("Gamma", "Weibull") && any(x <= 0)) {
    stop("Gamma and Weibull require strictly positive values (x > 0).")
  }
  
  n <- length(x)
  m <- mean(x)
  s <- sd(x)
  if (n < 2 || !is.finite(s) || s <= 0) {
    stop("At least two observations with non-zero variance are required.")
  }
  
  # Smart initial values (Method of Moments)
  if (dist == "Normal") {
    init <- c(m, s)
    lower_b <- c(-Inf, 1e-6)
    par_names <- c("mean", "std.dev")
  } else if (dist == "Gamma") {
    alpha0 <- (m / s)^2
    beta0  <- m / (s^2)
    init <- c(alpha0, beta0)
    lower_b <- c(1e-6, 1e-6)
    par_names <- c("shape", "rate")
  } else if (dist == "Weibull") {
    k0 <- max(0.5, (s / m)^(-1.086))
    lambda0 <- m / gamma(1 + 1 / k0)
    init <- c(k0, lambda0)
    lower_b <- c(1e-6, 1e-6)
    par_names <- c("shape", "scale")
  }
  
  # Minimize negative log-likelihood using L-BFGS-B
  opt <- optim(
    par = init,
    fn = function(p) -loglik_fn(p, x, dist),
    gr = function(p) -score_fn(p, x, dist),
    control = list(factr = 1e4, pgtol = 1e-7, maxit = 1000),
    method = "L-BFGS-B",
    lower = lower_b,
    hessian = TRUE
  )
  
  # Check optimizer convergence before using the estimates
  if (opt$convergence != 0L || !is.finite(opt$value)) {
    stop(paste("MLE optimization failed:", opt$convergence, opt$message))
  }

  est <- opt$par
  names(est) <- par_names
  max_ll <- -opt$value
  scores <- score_fn(est, x, dist)

  # Verify approximate simultaneous score roots at the MLE.
  # Scale by sample size and parameter magnitude for numerical stability.
  score_tol <- 1e-6
  scaled_scores <- scores * pmax(abs(est), 1) / n
  interior <- all(est > lower_b)
  score_roots_verified <- interior && all(is.finite(scaled_scores)) &&
    all(abs(scaled_scores) <= score_tol)
  score_roots <- if (score_roots_verified) est else
    setNames(rep(NA_real_, length(est)), par_names)
  if (!score_roots_verified) {
    warning("MLE converged but simultaneous score roots were not verified.")
  }
  
  # Observed Fisher Information Matrix = Hessian of negative log-likelihood
  fisher_info <- opt$hessian
  rownames(fisher_info) <- colnames(fisher_info) <- par_names
  
  # Covariance matrix and Standard Errors
  cov_mat <- solve(fisher_info)
  se <- sqrt(diag(cov_mat))
  names(se) <- par_names
  
  # Symmetric Wald Confidence Intervals
  z_crit <- qnorm(1 - (1 - conf_level) / 2)
  wald_ci <- cbind(
    lower = est - z_crit * se,
    upper = est + z_crit * se
  )
  rownames(wald_ci) <- par_names
  
  # Asymmetric Profile Likelihood Confidence Intervals
  cutoff <- max_ll - 0.5 * qchisq(conf_level, df = 1)
  prof_ci <- matrix(NA_real_, nrow = 2, ncol = 2,
                    dimnames = list(par_names, c("lower", "upper")))
  
  for (idx in 1:2) {
    other_idx <- 3 - idx
    
    # Profile log-likelihood for parameter idx fixed at val
    prof_ll <- function(val) {
      res <- optim(
        par = est[other_idx],
        fn = function(p_other) {
          p_full <- numeric(2)
          p_full[idx] <- val
          p_full[other_idx] <- p_other
          -loglik_fn(p_full, x, dist)
        },
        method = "L-BFGS-B",
        lower = lower_b[other_idx]
      )
      return(-res$value - cutoff)
    }
    
    # Search lower bound
    step_l <- se[idx]
    low_search <- est[idx] - step_l
    if (lower_b[idx] > 0) low_search <- max(lower_b[idx] * 10, est[idx] * 0.5)
    while (prof_ll(low_search) > 0) {
      if (lower_b[idx] > 0) low_search <- low_search * 0.7 else low_search <- low_search - step_l
    }
    prof_ci[idx, 1] <- uniroot(prof_ll, interval = c(low_search, est[idx]))$root
    
    # Search upper bound
    step_u <- se[idx]
    high_search <- est[idx] + step_u
    while (prof_ll(high_search) > 0) {
      high_search <- high_search + step_u
    }
    prof_ci[idx, 2] <- uniroot(prof_ll, interval = c(est[idx], high_search))$root
  }
  
  # Goodness-of-fit metrics (AIC, BIC, KS statistic)
  aic <- 2 * 2 - 2 * max_ll
  bic <- log(n) * 2 - 2 * max_ll
  
  list(
    data = x,
    n = n,
    dist = dist,
    estimates = est,
    loglik = max_ll,
    scores = scores,
    convergence = opt$convergence,
    converged = opt$convergence == 0L,
    score_roots = score_roots,
    score_roots_verified = score_roots_verified,
    scaled_scores = scaled_scores,
    score_tolerance = score_tol,
    fisher_info = fisher_info,
    se = se,
    wald_ci = wald_ci,
    profile_ci = prof_ci,
    aic = aic,
    bic = bic
  )
}

# ------------------------------------------------------------------------------
# 3. Plotting Functions (For Shiny App & Report Figures)
# ------------------------------------------------------------------------------

# 2D Log-Likelihood Contour Plot
plot_likelihood_surface <- function(fit_obj, grid_size = 45) {
  est <- fit_obj$estimates
  se  <- fit_obj$se
  x   <- fit_obj$data
  dist <- fit_obj$dist
  
  p1_seq <- seq(max(1e-5, est[1] - 4 * se[1]), est[1] + 4 * se[1], length.out = grid_size)
  p2_seq <- seq(max(1e-5, est[2] - 4 * se[2]), est[2] + 4 * se[2], length.out = grid_size)
  if (dist == "Normal") {
    p1_seq <- seq(est[1] - 4 * se[1], est[1] + 4 * se[1], length.out = grid_size)
  }
  
  z_mat <- outer(p1_seq, p2_seq, Vectorize(function(a, b) loglik_fn(c(a, b), x, dist)))
  
  # Contour levels corresponding to 50%, 90%, 95%, 99% chi-square confidence regions
  levels <- fit_obj$loglik - 0.5 * qchisq(c(0.50, 0.90, 0.95, 0.99), df = 2)
  
  contour(
    x = p1_seq, y = p2_seq, z = z_mat,
    levels = levels,
    labels = c("50%", "90%", "95%", "99%"),
    xlab = names(est)[1],
    ylab = names(est)[2],
    main = paste("Log-Likelihood Contour:", dist, "MLE"),
    col = "steelblue", lwd = 1.5
  )
  points(est[1], est[2], pch = 19, col = "red", cex = 1.3)
  legend("topright", legend = c("MLE Estimate", "Confidence Contours"),
         pch = c(19, NA), lty = c(NA, 1), col = c("red", "steelblue"), bty = "n")
}

# Goodness-of-Fit Diagnostics (Density Overlay, Empirical vs Theoretical CDF, Q-Q Plot)
plot_mle_diagnostics <- function(fit_obj, var_label = "Variable") {
  x <- fit_obj$data
  est <- fit_obj$estimates
  dist <- fit_obj$dist
  
  old_par <- par(mfrow = c(1, 3), mar = c(4.5, 4, 3, 1))
  on.exit(par(old_par))
  
  # 1. Histogram + Fitted Density
  hist(x, probability = TRUE, breaks = 40, col = "lightblue", border = "white",
       main = paste(dist, "Density Overlay"), xlab = var_label)
  grid_x <- seq(min(x), max(x), length.out = 300)
  if (dist == "Normal") {
    lines(grid_x, dnorm(grid_x, mean = est[1], sd = est[2]), col = "red", lwd = 2)
  } else if (dist == "Gamma") {
    lines(grid_x, dgamma(grid_x, shape = est[1], rate = est[2]), col = "red", lwd = 2)
  } else if (dist == "Weibull") {
    lines(grid_x, dweibull(grid_x, shape = est[1], scale = est[2]), col = "red", lwd = 2)
  }
  
  # 2. Empirical vs Theoretical CDF
  plot(ecdf(x), main = "Empirical vs Fitted CDF", xlab = var_label, ylab = "CDF",
       col = "black", verticals = TRUE, do.points = FALSE)
  if (dist == "Normal") {
    lines(grid_x, pnorm(grid_x, mean = est[1], sd = est[2]), col = "red", lwd = 2)
  } else if (dist == "Gamma") {
    lines(grid_x, pgamma(grid_x, shape = est[1], rate = est[2]), col = "red", lwd = 2)
  } else if (dist == "Weibull") {
    lines(grid_x, pweibull(grid_x, shape = est[1], scale = est[2]), col = "red", lwd = 2)
  }
  legend("bottomright", legend = c("Empirical", "Fitted MLE"), col = c("black", "red"), lwd = 2, bty = "n")
  
  # 3. Theoretical vs Sample Q-Q Plot
  probs <- ppoints(length(x))
  if (dist == "Normal") {
    theo_q <- qnorm(probs, mean = est[1], sd = est[2])
  } else if (dist == "Gamma") {
    theo_q <- qgamma(probs, shape = est[1], rate = est[2])
  } else if (dist == "Weibull") {
    theo_q <- qweibull(probs, shape = est[1], scale = est[2])
  }
  plot(theo_q, sort(x), pch = 16, cex = 0.4, col = rgb(0.2, 0.4, 0.7, 0.4),
       xlab = "Theoretical Quantiles", ylab = "Sample Quantiles",
       main = paste(dist, "Q-Q Plot"))
  abline(0, 1, col = "red", lwd = 2)
}

# ------------------------------------------------------------------------------
# 4. Execute Full Hanoi Climate MLE Benchmark & Save Outputs
# ------------------------------------------------------------------------------
run_hanoi_analysis <- function(data_path = "output/hanoi_climate_daily.csv") {
  if (!file.exists(data_path)) {
    stop("Cannot find ", data_path, ". Make sure your working directory is STS3409_GA1.")
  }
  dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)
  d <- read.csv(data_path)
  
  # Define models following Person 1's EDA recommendations
  models <- list(
    list(name = "Temp_All_Normal",   x = d$temperature, dist = "Normal",  label = "Temperature All (C)"),
    list(name = "Temp_DJF_Normal",   x = d$temperature[d$season == "DJF"], dist = "Normal", label = "Temperature DJF (C)"),
    list(name = "Temp_JJA_Normal",   x = d$temperature[d$season == "JJA"], dist = "Normal", label = "Temperature JJA (C)"),
    list(name = "Precip_Pos_Gamma",  x = d$precipitation[d$precipitation > 0], dist = "Gamma", label = "Wet-Day Rain (mm/day)"),
    list(name = "Precip_Pos_Weibull",x = d$precipitation[d$precipitation > 0], dist = "Weibull", label = "Wet-Day Rain (mm/day)"),
    list(name = "Wind_Weibull",      x = d$wind_speed, dist = "Weibull", label = "Wind Speed (m/s)"),
    list(name = "Wind_Gamma",        x = d$wind_speed, dist = "Gamma",   label = "Wind Speed (m/s)")
  )
  
  results_list <- list()
  
  for (m in models) {
    fit <- fit_mle(m$x, dist = m$dist)
    
    # Save summary rows
    for (i in 1:2) {
      results_list[[length(results_list) + 1]] <- data.frame(
        model = m$name,
        distribution = m$dist,
        n = fit$n,
        parameter = names(fit$estimates)[i],
        estimate = fit$estimates[i],
        se = fit$se[i],
        wald_lower = fit$wald_ci[i, 1],
        wald_upper = fit$wald_ci[i, 2],
        profile_lower = fit$profile_ci[i, 1],
        profile_upper = fit$profile_ci[i, 2],
        score_at_mle = fit$scores[i],
        loglik = fit$loglik,
        aic = fit$aic,
        bic = fit$bic,
        row.names = NULL
      )
    }
    
    # Save Diagnostic Plot
    png(file.path("output/figures", paste0(m$name, "_diagnostics.png")), width = 1800, height = 650, res = 150)
    plot_mle_diagnostics(fit, var_label = m$label)
    dev.off()
    
    # Save Contour Plot
    png(file.path("output/figures", paste0(m$name, "_contour.png")), width = 900, height = 800, res = 150)
    plot_likelihood_surface(fit)
    dev.off()
  }
  
  summary_df <- do.call(rbind, results_list)
  write.csv(summary_df, "output/mle_results_summary.csv", row.names = FALSE)
  message("Done! Saved output/mle_results_summary.csv and plots in output/figures/.")
  return(summary_df)
}
