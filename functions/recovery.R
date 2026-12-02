# Helpers for fitting a model to simulated data and checking that it recovers
# the values the data were simulated from.
#
# scaffold() sources this file. It uses fit_brms() and refit_brms() from
# regression.R and interval() from bayes.R.
#
# simulate_recovery() works with any model. It takes a function that
# simulates an outcome from known values and a function that fits the model,
# and it fits each prior set to growing samples of one simulated data set,
# over as many simulated data sets as reps asks for:
#
#   parameters <- c(alpha = "b_Intercept", beta = "b_x", sigma = "sigma")
#   recovery <- simulate_recovery(
#     data,
#     simulate = simulator(~ alpha + beta * x, outcome = "y"),
#     fit = brms_fitter(y ~ 0 + Intercept + x, parameters),
#     truth = c(alpha = 0, beta = 0.33, sigma = 0.94),
#     parameters = parameters,
#     prior_sets = list(Flat = NULL, Stronger = stronger),
#     sizes = c(10, 100, 1000)
#   )
#   recovery_table(recovery, "beta")
#   plot_recovery(recovery, "beta")
#   summarize_recovery(recovery)    # bias, RMSE, and coverage over reps

# Outcomes simulated from a one-predictor normal regression with known
# intercept, slope, and residual SD, at the given predictor values
simulate_regression <- function(x, intercept, slope, sigma) {
  stats::rnorm(length(x), intercept + slope * x, sigma)
}

# Fit one model to the first n rows of data, for each n in sizes, and
# summarize each parameter: posterior mean and central 95% interval.
# parameters is a named vector of brms parameter names, with display labels as
# names. The model is compiled once and refit with refit_brms(). Returns one
# row per size and parameter.
recovery_sweep <- function(data, formula, prior, sizes, parameters) {
  model <- fit_brms(formula, data[seq_len(sizes[1]), ], prior)
  rows <- lapply(sizes, \(n) {
    model <- refit_brms(model, data[seq_len(n), ])
    draws <- posterior::as_draws_df(model)
    dplyr::bind_rows(lapply(names(parameters), \(label) {
      values <- draws[[parameters[[label]]]]
      bounds <- interval(values)
      tibble::tibble(
        n = n,
        parameter = label,
        mean = mean(values),
        low = bounds[1],
        high = bounds[2]
      )
    }))
  })
  dplyr::bind_rows(rows) |>
    dplyr::mutate(parameter = factor(parameter, names(parameters)))
}

# A simulate function for simulate_recovery(): it adds an outcome column to
# data, drawn from mu, a formula in the parameters and data columns, at the
# true values. family is as in simulate_outcomes(); "normal" needs a sigma.
simulator <- function(
  mu,
  outcome = "y",
  family = c("normal", "bernoulli", "poisson")
) {
  family <- match.arg(family)
  function(data, truth) {
    mean <- rlang::eval_tidy(rlang::f_rhs(mu), c(as.list(truth), data))
    n <- nrow(data)
    data[[outcome]] <- switch(
      family,
      normal = stats::rnorm(n, mean, truth[["sigma"]]),
      bernoulli = stats::rbinom(n, 1, stats::plogis(mean)),
      poisson = stats::rpois(n, exp(mean))
    )
    data
  }
}

# brms priors from a prior_set(). parameters maps each prior's name to a brms
# parameter: b_<term> for a coefficient, sd_<group>__<term> for a group-level
# SD, or a distributional parameter such as sigma.
brms_priors <- function(set, parameters) {
  priors <- lapply(names(set), \(name) {
    target <- parameters[[name]]
    if (startsWith(target, "b_")) {
      brms::set_prior(
        set[[name]]$stan,
        class = "b",
        coef = sub("^b_", "", target)
      )
    } else if (startsWith(target, "sd_")) {
      parts <- strsplit(sub("^sd_", "", target), "__", fixed = TRUE)[[1]]
      brms::set_prior(
        set[[name]]$stan,
        class = "sd",
        group = parts[1],
        coef = parts[2]
      )
    } else {
      brms::set_prior(set[[name]]$stan, class = target)
    }
  })
  do.call(c, priors)
}

# A fit function for simulate_recovery(): fits formula with brms and returns
# its posterior draws. A prior is a prior_set() (translated with
# brms_priors() and parameters), brms priors, or NULL for the brms defaults.
# Each prior's model compiles once; later fits reuse it. Other arguments go to
# brm(), such as family or chains.
brms_fitter <- function(formula, parameters = NULL, ...) {
  args <- list(...)
  compiled <- list()
  function(data, prior, seed) {
    if (inherits(prior, "prior_set")) {
      prior <- brms_priors(prior, parameters)
    }
    key <- paste(utils::capture.output(print(prior)), collapse = "\n")
    if (is.null(compiled[[key]])) {
      compiled[[key]] <<- do.call(
        brms::brm,
        c(
          list(formula, data = data, prior = prior, seed = seed),
          list(backend = "cmdstanr", refresh = 0, silent = 2),
          args
        )
      )
      fit <- compiled[[key]]
    } else {
      fit <- stats::update(
        compiled[[key]],
        newdata = data,
        seed = seed,
        refresh = 0,
        silent = 2
      )
    }
    posterior::as_draws_df(fit)
  }
}

# Fit each prior set to the first n rows (or clusters) of a simulated data
# set, for each n in sizes, and compare each parameter's posterior with the
# value the data were simulated from.
#
# data: real data that supplies the predictors. simulate: function(data,
# truth) that returns data with a simulated outcome, such as simulator().
# fit: function(data, prior, seed) that returns posterior draws, such as
# brms_fitter(). truth: the true values, named as simulate expects.
# parameters: the draw column for each name in truth. prior_sets: a named
# list of priors that fit accepts; NULL is the fitter's default. sizes:
# sample sizes, each sample holding the smaller ones. reps: how many
# simulated data sets. min_n: the smallest n to fit for a set, such as
# c(Flat = 3); smaller sizes are skipped. sample_by: a cluster column, so
# sizes count clusters. seed: one seed for the whole run. cores: reps run in
# parallel. file: an .rds cache; if it exists it is read instead.
#
# Returns one row per rep, prior set, size, and parameter: truth, posterior
# mean, sd, low and high (95% interval), error (mean minus truth), rmse (from
# the draws, sqrt(error^2 + sd^2) up to rounding), and covered.
simulate_recovery <- function(
  data,
  simulate,
  fit,
  truth,
  parameters,
  prior_sets,
  sizes,
  reps = 1,
  min_n = NULL,
  sample_by = NULL,
  seed = 2026,
  cores = 1,
  file = NULL
) {
  if (!is.null(file) && file.exists(file)) {
    return(readRDS(file))
  }
  units <- if (is.null(sample_by)) seq_len(nrow(data)) else data[[sample_by]]
  sizes <- sizes[sizes <= length(unique(units))]
  set.seed(seed)
  rep_seeds <- sample.int(.Machine$integer.max, reps)

  one_fit <- function(sample, set, n, fit_seed) {
    draws <- fit(sample, prior_sets[[set]], fit_seed)
    dplyr::bind_rows(lapply(names(parameters), \(name) {
      values <- draws[[parameters[[name]]]]
      bounds <- interval(values)
      true <- truth[[name]]
      tibble::tibble(
        set = set,
        n = n,
        parameter = name,
        truth = true,
        mean = mean(values),
        sd = stats::sd(values),
        low = bounds[1],
        high = bounds[2],
        error = mean(values) - true,
        rmse = sqrt(mean((values - true)^2)),
        covered = bounds[1] <= true & true <= bounds[2]
      )
    }))
  }

  one_rep <- function(rep) {
    set.seed(rep_seeds[rep])
    order <- sample(unique(units))
    simulated <- simulate(data, truth)
    fit_seeds <- sample.int(
      .Machine$integer.max,
      length(prior_sets) * length(sizes)
    )
    rows <- list()
    for (set in names(prior_sets)) {
      for (n in sizes) {
        if (!is.null(min_n[set]) && !is.na(min_n[set]) && n < min_n[set]) {
          next
        }
        keep <- units %in% order[seq_len(n)]
        sample <- simulated[keep, ]
        if (is.null(sample_by)) {
          sample <- simulated[order[seq_len(n)], ]
        }
        rows[[length(rows) + 1]] <- one_fit(
          sample,
          set,
          n,
          fit_seeds[length(rows) + 1]
        )
      }
    }
    dplyr::mutate(dplyr::bind_rows(rows), rep = rep, .before = 1)
  }

  # The first rep runs here, so each prior's model compiles once before any
  # worker needs it
  results <- list(one_rep(1))
  if (reps > 1) {
    results <- c(results, parallel::mclapply(2:reps, one_rep, mc.cores = cores))
  }
  failed <- vapply(results, inherits, logical(1), "try-error")
  if (any(failed)) {
    stop("simulate_recovery(): ", results[[which(failed)[1]]], call. = FALSE)
  }
  recovery <- dplyr::bind_rows(results) |>
    dplyr::mutate(
      set = factor(set, names(prior_sets)),
      parameter = factor(parameter, names(parameters))
    )
  if (!is.null(file)) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    saveRDS(recovery, file)
  }
  recovery
}

# Average simulate_recovery() over reps: one row per prior set, size,
# parameter, and true value, so runs with different truths can be combined. bias is the mean error and bias_mcse its Monte Carlo standard
# error; rmse is the root mean squared error of the posterior mean;
# posterior_rmse the mean of each fit's rmse; coverage the share of 95%
# intervals that hold the truth; width the mean interval width.
summarize_recovery <- function(recovery) {
  recovery |>
    dplyr::summarize(
      reps = dplyr::n(),
      mean = mean(mean),
      bias = mean(error),
      bias_mcse = stats::sd(error) / sqrt(reps),
      rmse = sqrt(mean(error^2)),
      posterior_rmse = mean(rmse),
      coverage = mean(covered),
      width = mean(high - low),
      .by = c(set, n, parameter, truth)
    )
}

# One parameter as a table: a row per size, a column per prior set. value is
# a column of simulate_recovery() (for one rep) or summarize_recovery(), or
# a text column made from them.
recovery_table <- function(recovery, parameter, value = "error", digits = 3) {
  recovery |>
    dplyr::filter(.data$parameter == .env$parameter) |>
    dplyr::select(n, set, value = dplyr::all_of(value)) |>
    dplyr::mutate(
      value = if (is.numeric(value)) round(value, digits) else value
    ) |>
    tidyr::pivot_wider(names_from = set, values_from = value) |>
    dplyr::arrange(n) |>
    dplyr::mutate(n = format(n, big.mark = ",", trim = TRUE))
}

# One parameter by sample size, log scale, a color per prior set.
# show = "estimate": posterior mean and 95% interval of rep 1, with a dashed
# line at the truth. "bias": mean error over reps, with a band of 2 Monte
# Carlo SEs. "rmse": root mean squared error over reps.
plot_recovery <- function(
  recovery,
  parameter,
  show = c("estimate", "bias", "rmse"),
  y_label = NULL
) {
  show <- match.arg(show)
  rows <- dplyr::filter(recovery, .data$parameter == .env$parameter)
  sizes <- sort(unique(rows$n))
  dodge <- ggplot2::position_dodge(width = 0.25)
  x_scale <- ggplot2::scale_x_log10(
    breaks = sizes,
    labels = scales::label_comma()
  )
  if (show == "estimate") {
    rows <- dplyr::filter(rows, rep == 1)
    plot <- ggplot2::ggplot(rows, ggplot2::aes(n, mean, color = set)) +
      ggplot2::geom_hline(
        ggplot2::aes(yintercept = truth),
        linetype = "dashed",
        linewidth = 0.4
      ) +
      ggplot2::geom_errorbar(
        ggplot2::aes(ymin = low, ymax = high),
        width = 0,
        position = dodge
      ) +
      ggplot2::geom_point(size = 1.5, position = dodge)
    y_label <- y_label %||% "Posterior mean and 95% interval"
  } else {
    summary <- summarize_recovery(rows)
    summary$value <- summary[[show]]
    plot <- ggplot2::ggplot(summary, ggplot2::aes(n, value, color = set)) +
      ggplot2::geom_hline(yintercept = 0, linewidth = 0.4)
    if (show == "bias") {
      plot <- plot +
        ggplot2::geom_ribbon(
          ggplot2::aes(
            ymin = value - 2 * bias_mcse,
            ymax = value + 2 * bias_mcse,
            fill = set
          ),
          alpha = 0.15,
          color = NA
        )
    }
    plot <- plot + ggplot2::geom_line() + ggplot2::geom_point(size = 1.5)
    y_label <- y_label %||% c(bias = "Bias", rmse = "RMSE")[[show]]
  }
  plot +
    x_scale +
    ggplot2::labs(x = "Sample size", y = y_label, color = NULL, fill = NULL)
}
