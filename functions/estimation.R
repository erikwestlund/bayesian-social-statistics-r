# Helpers for computing a posterior by hand: on a grid, and by sampling with
# random-walk Metropolis-Hastings.
#
# scaffold() sources this file. Every helper works with any model: the model
# comes in as a log prior and a log likelihood, functions of a named list of
# parameter values.
#
#   log_prior <- prior_log_density(prior_set(beta = prior_normal(0, 0.5)))
#   log_lik <- log_likelihood(~ alpha + beta * x, "y", data)
#   grid <- grid_approximation(
#     tibble(beta = seq(-1, 1, by = 0.01)),
#     log_prior,
#     log_lik,
#     fixed = list(alpha = 0, sigma = 1)
#   )
#   grid_summary(grid, "beta")
#   plot_grid_approximation(grid, "beta")
#
#   log_post <- \(pars) log_prior(pars) + log_lik(pars)
#   draws <- metropolis(log_post, init = c(beta = 0), step = c(beta = 0.2))
#   plot_trace(draws, "beta")

# The log prior density of a prior_set(): a function of a named list of
# parameter values that sums each parameter's log density. Parameters
# without a prior in the set are ignored, so fixed values can ride along.
prior_log_density <- function(set) {
  function(pars) {
    total <- 0
    for (name in intersect(names(set), names(pars))) {
      total <- total + log(set[[name]]$density(pars[[name]]))
    }
    total
  }
}

# The log likelihood of data: a function of a named list of parameter values
# that sums each row's log density of outcome. mu is a formula in the
# parameters and data columns. family: "normal" (needs sigma), "bernoulli"
# (mu on the log-odds scale), or "poisson" (mu on the log scale). Outside the
# parameters' support, such as sigma <= 0, it is -Inf.
log_likelihood <- function(
  mu,
  outcome,
  data,
  family = c("normal", "bernoulli", "poisson")
) {
  family <- match.arg(family)
  y <- data[[outcome]]
  function(pars) {
    mean <- rlang::eval_tidy(rlang::f_rhs(mu), c(pars, data))
    if (family == "normal" && pars[["sigma"]] <= 0) {
      return(-Inf)
    }
    sum(switch(
      family,
      normal = stats::dnorm(y, mean, pars[["sigma"]], log = TRUE),
      bernoulli = stats::dbinom(y, 1, stats::plogis(mean), log = TRUE),
      poisson = stats::dpois(y, exp(mean), log = TRUE)
    ))
  }
}

# Grid approximation. grid has one column per parameter and one row per
# point; fixed holds the values of parameters not on the grid. Adds the log
# prior, log likelihood, and log posterior at each point, and prior,
# likelihood, and posterior, each rescaled to sum to 1 over the grid.
grid_approximation <- function(grid, log_prior, log_lik, fixed = list()) {
  points <- lapply(seq_len(nrow(grid)), \(i) c(as.list(grid[i, ]), fixed))
  normalize <- \(log_value) {
    value <- exp(log_value - max(log_value))
    value / sum(value)
  }
  grid |>
    dplyr::mutate(
      log_prior = vapply(points, log_prior, numeric(1)),
      log_lik = vapply(points, log_lik, numeric(1)),
      log_post = log_prior + log_lik,
      prior = normalize(log_prior),
      likelihood = normalize(log_lik),
      posterior = normalize(log_post)
    )
}

# One parameter's posterior from a grid_approximation(): mean, SD, and the
# central interval holding `level`, summed over any other grid columns.
# Grouped by the columns in .by, such as set or n.
grid_summary <- function(grid, parameter, level = 0.95, .by = NULL) {
  tail <- (1 - level) / 2
  grid |>
    dplyr::summarize(
      weight = sum(posterior),
      .by = c({{ .by }}, dplyr::all_of(parameter))
    ) |>
    dplyr::rename(value = dplyr::all_of(parameter)) |>
    dplyr::arrange(value) |>
    dplyr::summarize(
      mean = sum(value * weight),
      sd = sqrt(sum((value - mean)^2 * weight)),
      low = value[which(cumsum(weight) >= tail)[1]],
      high = value[which(cumsum(weight) >= 1 - tail)[1]],
      .by = {{ .by }}
    )
}

# Prior, likelihood, and posterior of a one-parameter grid_approximation()
# as curves on shared axes, as the probability of each grid point. facets is
# a facet_grid() formula or NULL; truth draws a dashed line at the true value.
plot_grid_approximation <- function(
  grid,
  parameter,
  facets = NULL,
  truth = NULL,
  x_label = NULL
) {
  long <- grid |>
    tidyr::pivot_longer(
      c(prior, likelihood, posterior),
      names_to = "part",
      values_to = "probability"
    ) |>
    dplyr::mutate(
      part = factor(
        part,
        c("prior", "likelihood", "posterior"),
        c("Prior", "Likelihood", "Posterior")
      )
    )
  plot <- ggplot2::ggplot(
    long,
    ggplot2::aes(.data[[parameter]], probability, colour = part)
  ) +
    ggplot2::geom_line(linewidth = 0.7) +
    ggplot2::labs(
      x = x_label %||% parameter,
      y = "Probability at each grid point",
      colour = NULL
    )
  if (!is.null(truth)) {
    plot <- plot +
      ggplot2::geom_vline(xintercept = truth, linetype = "dashed")
  }
  if (!is.null(facets)) {
    plot <- plot + ggplot2::facet_grid(facets, scales = "free_y")
  }
  plot
}

# Random-walk Metropolis-Hastings. log_posterior is a function of a named
# list of parameter values. init is a named vector of starting values, or a
# list of them, one per chain; step is a named vector of proposal SDs, one
# per parameter. Each iteration proposes every parameter at once from a
# normal centered on the current values and accepts with probability
# min(1, posterior ratio). The first warmup iterations of each chain are
# flagged. Returns one row per chain and iteration.
metropolis <- function(
  log_posterior,
  init,
  step,
  iterations = 2000,
  warmup = 1000,
  chains = 4
) {
  if (!is.list(init)) {
    init <- rep(list(init), chains)
  }
  runs <- lapply(seq_along(init), \(chain) {
    current <- init[[chain]][names(step)]
    current_lp <- log_posterior(as.list(current))
    values <- matrix(NA_real_, iterations, length(step))
    colnames(values) <- names(step)
    accepted <- logical(iterations)
    for (i in seq_len(iterations)) {
      proposal <- current + stats::rnorm(length(step), 0, step)
      proposal_lp <- log_posterior(as.list(proposal))
      if (log(stats::runif(1)) < proposal_lp - current_lp) {
        current <- proposal
        current_lp <- proposal_lp
        accepted[i] <- TRUE
      }
      values[i, ] <- current
    }
    tibble::as_tibble(values) |>
      dplyr::mutate(
        chain = chain,
        iteration = seq_len(iterations),
        warmup = iteration <= warmup,
        accepted = accepted,
        .before = 1
      )
  })
  dplyr::bind_rows(runs)
}

# Posterior summaries of metropolis() draws after warmup, with R-hat and
# bulk effective sample size from the posterior package
metropolis_summary <- function(draws, parameters) {
  kept <- dplyr::filter(draws, !warmup)
  frame <- posterior::as_draws_df(
    dplyr::mutate(
      kept[parameters],
      .chain = kept$chain,
      .iteration = kept$iteration - min(kept$iteration) + 1
    )
  )
  posterior::summarise_draws(
    frame,
    "mean",
    "sd",
    ~ posterior::quantile2(.x, c(0.025, 0.975)),
    "rhat",
    "ess_bulk"
  )
}

# Trace plots of metropolis() draws: each parameter against iteration, one
# line per chain, with warmup shaded. iterations limits the x axis, such as
# c(1, 200).
plot_trace <- function(draws, parameters, iterations = NULL) {
  long <- draws |>
    tidyr::pivot_longer(
      dplyr::all_of(parameters),
      names_to = "parameter",
      values_to = "value"
    ) |>
    dplyr::mutate(
      parameter = factor(parameter, parameters),
      chain = factor(chain)
    )
  if (!is.null(iterations)) {
    long <- dplyr::filter(
      long,
      iteration >= iterations[1],
      iteration <= iterations[2]
    )
  }
  warmup_end <- max(c(0, draws$iteration[draws$warmup]))
  plot <- ggplot2::ggplot(long, ggplot2::aes(iteration, value, colour = chain))
  if (warmup_end > 0) {
    plot <- plot +
      ggplot2::annotate(
        "rect",
        xmin = -Inf,
        xmax = warmup_end,
        ymin = -Inf,
        ymax = Inf,
        fill = "grey92"
      )
  }
  plot +
    ggplot2::geom_line(linewidth = 0.3, alpha = 0.8) +
    ggplot2::facet_wrap(~parameter, ncol = 1, scales = "free_y") +
    ggplot2::labs(x = "Iteration", y = NULL, colour = "Chain")
}

# A number as text for a LaTeX equation, with the given decimals. paren wraps
# negatives in parentheses, for a number after an operator: 2 \times (-0.5).
tex_number <- function(x, digits = 4, paren = FALSE) {
  text <- sprintf("%.*f", digits, x)
  if (paren && x < 0) {
    text <- paste0("(", text, ")")
  }
  text
}
