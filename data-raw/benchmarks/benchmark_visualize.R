#' Benchmark Results Visualization Engine for imuGAP
#'
#' Generates publication-quality diagnostic and benchmarking figures:
#' 1. Parameter Recovery & Calibration (`fig_recovery_truth_*.png`)
#' 2. Error Behavior Across Strata (`fig_error_strata_*.png`)
#' 3. Computational Runtime Across Strata (`fig_runtime_strata.png`)
#' 4. Pareto Accuracy vs Efficiency Frontier (`fig_pareto_tradeoff_*.png`)
#' 5. Direct Proposal Analytical Error Comparison (`fig_proposals_direct.png`)
#' 6. MCMC Effective Sample Size per Second (`fig_efficiency_strata_*.png`)
#' 7. Divergent Transitions Rate Across Strata (`fig_divergences_strata_*.png`)

user_lib <- Sys.getenv("R_LIBS_USER")
if (nzchar(user_lib) && dir.exists(user_lib) && !user_lib %in% .libPaths()) {
  .libPaths(c(user_lib, .libPaths()))
}

renv_candidates <- c(
  Sys.glob(
    "/home/holism/.cache/R/renv/cache/v5/*/*/x86_64-pc-linux-gnu/ggh4x/*/*"
  ),
  Sys.glob(
    "/home/holism/.cache/R/renv/cache/v5/*/*/x86_64-pc-linux-gnu/ggplot2/3.5.2/*"
  )
)
renv_candidates <- renv_candidates[dir.exists(renv_candidates)]
if (length(renv_candidates) > 0L) {
  .libPaths(c(unique(renv_candidates), .libPaths()))
}


suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(scales)
  library(pkgload)
  if (requireNamespace("ggh4x", quietly = TRUE)) {
    library(ggh4x)
  }
})

facet_nested_or_grid <- function(...) {
  if (requireNamespace("ggh4x", quietly = TRUE)) {
    ggh4x::facet_nested(...)
  } else {
    dots <- list(...)
    dots$nest_line <- NULL
    do.call(ggplot2::facet_grid, dots)
  }
}

if (getRversion() >= "2.15.1") {
  invisible(utils::globalVariables(c(
    "dataset_id",
    "model_name",
    "K",
    "sigma",
    "link",
    "guess",
    "solver",
    "delta_true",
    "delta_mean",
    "delta_q025",
    "delta_q975",
    "model_label",
    "guess_label",
    "solver_label",
    "stratum_label",
    "p0_true",
    "p0_mean",
    "prob_err",
    "k_label",
    "sigma_label",
    "link_label",
    "mae_median",
    "mae_q25",
    "mae_q75",
    "elapsed_sec",
    "delta_link_mae",
    "median_mae",
    "median_delta_mae",
    "median_time",
    "time_q25",
    "time_q75",
    "p0_prob_mae",
    "min_ess_per_sec",
    "ess_median",
    "ess_q25",
    "ess_q75",
    "n_divergent",
    "pct_divergent",
    "n_sigma_actual",
    "n_complete_models",
    "k_factor",
    "sigma_factor"
  )))
}

# --- Standard imuGAP Theme Setup ----------------------------------------------

imugap_benchmark_theme <- function(base_size = 11) {
  ggplot2::theme_bw(base_size = base_size) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.background = ggplot2::element_rect(fill = "white", colour = NA),
      legend.box.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_rect(fill = "white", colour = NA),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal",
      text = ggplot2::element_text(colour = "black"),
      axis.text = ggplot2::element_text(colour = "black"),
      axis.title = ggplot2::element_text(colour = "black"),
      plot.title = ggplot2::element_text(
        colour = "black",
        face = "bold",
        size = 12
      ),
      plot.subtitle = ggplot2::element_text(colour = "black", size = 10),
      strip.text = ggplot2::element_text(colour = "black"),
      strip.background = ggplot2::element_rect(
        fill = "grey90",
        colour = "grey20"
      ),
      panel.border = ggplot2::element_rect(fill = NA, colour = "grey20"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(
        colour = "grey92",
        linewidth = 0.4
      )
    )
}

# Color palettes for proposal generators and solvers
GUESSER_PALETTE <- c(
  "Zero" = "#7F7F7F", # Neutral grey (baseline reference)
  "Taylor2" = "#1F78B4", # Muted blue (2nd-order expansion)
  "Taylor4" = "#33A02C", # Forest green (4th-order expansion)
  "Pade" = "#FF7F00", # Warm orange (Padé rational approximant)
  "Asymptotic" = "#E31A1C", # Vibrant red (tail asymptotic)
  "Conditioned" = "#6A3D9A" # Deep purple (piecewise hybrid dispatcher)
)

GUESSER_SHAPES <- c(
  "Zero" = 16, # Filled circle
  "Taylor2" = 17, # Filled triangle
  "Taylor4" = 15, # Filled square
  "Pade" = 18, # Filled diamond
  "Asymptotic" = 8, # Asterisk / star
  "Conditioned" = 4 # Cross (diagonal)
)

SOLVER_PALETTE <- c(
  "Direct" = "#1B9E77", # Dark2 teal (one-shot direct proposal)
  "Halley2" = "#D95F02", # Dark2 orange (2-iter Halley rational solver, default)
  "Newton2" = "#66A61E", # Dark2 olive green (2-iter Newton-Raphson)
  "Builtin" = "#7570B3", # Dark2 slate purple (Stan builtin algebraic solver)
  "Halley10" = "#E7298A" # Dark2 magenta (10-iter high-precision reference)
)

SOLVER_SHAPES <- c(
  "Direct" = 15, # Filled square
  "Halley2" = 16, # Filled circle
  "Newton2" = 18, # Filled diamond
  "Builtin" = 17, # Filled triangle
  "Halley10" = 8 # Asterisk
)

SOLVER_LINETYPES <- c(
  "Direct" = "dashed",
  "Halley2" = "solid",
  "Newton2" = "dotdash",
  "Builtin" = "dotted",
  "Halley10" = "longdash"
)

# Backwards-compatible MODEL_PALETTE mapping
MODEL_PALETTE <- c(
  "Zero (Direct)" = "#7F7F7F",
  "Zero (Halley2)" = "#D95F02",
  "Zero (Newton2)" = "#66A61E",
  "Zero (Builtin)" = "#7570B3",
  "Zero (Halley10)" = "#E7298A",
  "Taylor2 (Direct)" = "#1F78B4",
  "Taylor2 (Halley2)" = "#41B6C4",
  "Taylor2 (Builtin)" = "#225EA8",
  "Taylor4 (Direct)" = "#33A02C",
  "Taylor4 (Halley2)" = "#74C476",
  "Taylor4 (Builtin)" = "#006D2C",
  "Pade (Direct)" = "#FF7F00",
  "Pade (Halley2)" = "#FDBF6F",
  "Pade (Builtin)" = "#E65100",
  "Asymptotic (Direct)" = "#E31A1C",
  "Asymptotic (Halley2)" = "#FB9A99",
  "Asymptotic (Builtin)" = "#B10026",
  "Conditioned (Direct)" = "#6A3D9A",
  "Conditioned (Halley2)" = "#CAB2D6",
  "Conditioned (Builtin)" = "#4A148C"
)

# --- Figure 1: Parameter Recovery & Calibration -------------------------------

plot_recovery_truth <- function(
  bundle,
  output_file = NULL,
  exclude_direct = TRUE,
  filter_incomplete = TRUE,
  link = c("both", "logit", "probit"),
  y_limits = NULL
) {
  link <- match.arg(link)
  runs_dt <- data.table::as.data.table(bundle$runs)
  if (isTRUE(exclude_direct)) {
    runs_dt <- runs_dt[solver != "direct"]
  }

  if (isTRUE(filter_incomplete)) {
    expected_n_sigma <- length(unique(runs_dt$sigma))
    runs_dt[,
      n_sigma_actual := data.table::uniqueN(sigma),
      by = list(link, solver, guess, K)
    ]
    runs_dt <- runs_dt[n_sigma_actual == expected_n_sigma]

    k_summary <- runs_dt[,
      list(n_complete_models = data.table::uniqueN(paste(solver, guess))),
      by = list(link, K)
    ]
    valid_k <- k_summary[n_complete_models >= 4, unique(K)]
    runs_dt <- runs_dt[K %in% valid_k]
  }

  runs_dt[,
    guess_label := factor(
      tools::toTitleCase(guess),
      levels = names(GUESSER_PALETTE)
    )
  ]
  active_solvers <- intersect(
    names(SOLVER_PALETTE),
    unique(tools::toTitleCase(runs_dt$solver))
  )
  runs_dt[,
    solver_label := factor(
      tools::toTitleCase(solver),
      levels = active_solvers
    )
  ]
  runs_dt[,
    k_label := factor(
      sprintf("K == %d", K),
      levels = sprintf("K == %d", sort(unique(K)))
    )
  ]
  runs_dt[,
    sigma_factor := factor(
      sprintf("sigma==%.1f", sigma),
      levels = sprintf("sigma==%.1f", sort(unique(sigma)))
    )
  ]

  agg_dt <- runs_dt[,
    list(
      median_mae = stats::median(p0_prob_mae, na.rm = TRUE),
      mae_q25 = stats::quantile(p0_prob_mae, 0.25, na.rm = TRUE),
      mae_q75 = stats::quantile(p0_prob_mae, 0.75, na.rm = TRUE)
    ),
    by = list(
      link,
      guess_label,
      solver_label,
      k_label,
      sigma_factor,
      sigma
    )
  ]
  data.table::setorder(agg_dt, link, solver_label, k_label, guess_label, sigma)

  if (is.null(y_limits)) {
    y_max <- max(agg_dt$median_mae, na.rm = TRUE) * 1.08
    y_limits <- c(0, y_max)
  }

  render_one_link <- function(link_name, out_path) {
    sub_dt <- agg_dt[link == link_name]
    if (nrow(sub_dt) == 0L) {
      return(NULL)
    }
    sub_dt[, guess_label := droplevels(guess_label)]
    sub_dt[, k_label := droplevels(k_label)]

    p <- ggplot2::ggplot(
      sub_dt,
      ggplot2::aes(x = sigma_factor, y = median_mae)
    ) +
      ggplot2::geom_path(
        ggplot2::aes(group = guess_label),
        color = "grey65",
        linewidth = 0.45,
        linetype = "solid"
      ) +
      ggplot2::geom_point(
        ggplot2::aes(color = sigma_factor, shape = guess_label),
        size = 2.8,
        alpha = 0.95
      ) +
      facet_nested_or_grid(
        rows = ggplot2::vars(solver_label),
        cols = ggplot2::vars(k_label),
        labeller = ggplot2::labeller(
          k_label = ggplot2::label_parsed,
          solver_label = ggplot2::label_value
        )
      ) +
      ggplot2::scale_color_viridis_d(
        option = "plasma",
        end = 0.85,
        name = "Dispersion",
        labels = scales::parse_format()
      ) +
      ggplot2::scale_shape_manual(
        values = GUESSER_SHAPES,
        name = "Proposal"
      ) +
      ggplot2::scale_x_discrete(labels = scales::parse_format()) +
      ggplot2::scale_y_continuous(
        labels = scales::label_number(accuracy = 0.0001)
      ) +
      ggplot2::coord_cartesian(ylim = y_limits) +
      imugap_benchmark_theme() +
      ggplot2::labs(
        x = "Dispersion",
        y = "Median Probability-Scale MAE"
      )

    if (!is.null(out_path)) {
      dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
      n_cols <- length(unique(sub_dt$k_label))
      plot_w <- max(8, 3.5 * n_cols)
      ggplot2::ggsave(out_path, p, width = plot_w, height = 8, dpi = 300)
      message(sprintf("Saved: %s", out_path))
    }
    p
  }

  plots <- list()
  if (link %in% c("both", "logit")) {
    out_logit <- if (!is.null(output_file)) {
      if (grepl("_logit\\.png$", output_file)) {
        output_file
      } else {
        sub("(\\.png)?$", "_logit.png", sub("_probit", "", output_file))
      }
    } else {
      NULL
    }
    plots$logit <- render_one_link("logit", out_logit)
  }

  if (link %in% c("both", "probit")) {
    out_probit <- if (!is.null(output_file)) {
      if (grepl("_probit\\.png$", output_file)) {
        output_file
      } else {
        sub("(\\.png)?$", "_probit.png", sub("_logit", "", output_file))
      }
    } else {
      NULL
    }
    plots$probit <- render_one_link("probit", out_probit)
  }

  if (link != "both") {
    invisible(plots[[link]])
  } else {
    invisible(plots)
  }
}

# --- Figure 2: Error Behavior Across Strata -----------------------------------

plot_error_strata <- function(
  bundle,
  output_file = NULL,
  exclude_direct = TRUE,
  filter_incomplete = TRUE,
  link = c("both", "logit", "probit"),
  y_limits = NULL
) {
  link <- match.arg(link)
  runs_dt <- data.table::as.data.table(bundle$runs)
  if (isTRUE(exclude_direct)) {
    runs_dt <- runs_dt[solver != "direct"]
  }

  if (isTRUE(filter_incomplete)) {
    expected_n_sigma <- length(unique(runs_dt$sigma))
    runs_dt[,
      n_sigma_actual := data.table::uniqueN(sigma),
      by = list(link, solver, guess, K)
    ]
    runs_dt <- runs_dt[n_sigma_actual == expected_n_sigma]

    k_summary <- runs_dt[,
      list(n_complete_models = data.table::uniqueN(paste(solver, guess))),
      by = list(link, K)
    ]
    valid_k <- k_summary[n_complete_models >= 4, unique(K)]
    runs_dt <- runs_dt[K %in% valid_k]
  }

  runs_dt[,
    guess_label := factor(
      tools::toTitleCase(guess),
      levels = names(GUESSER_PALETTE)
    )
  ]
  active_solvers <- intersect(
    names(SOLVER_PALETTE),
    unique(tools::toTitleCase(runs_dt$solver))
  )
  runs_dt[,
    solver_label := factor(
      tools::toTitleCase(solver),
      levels = active_solvers
    )
  ]
  runs_dt[,
    k_label := factor(
      sprintf("K == %d", K),
      levels = sprintf("K == %d", sort(unique(K)))
    )
  ]
  runs_dt[,
    sigma_factor := factor(
      sprintf("sigma==%.1f", sigma),
      levels = sprintf("sigma==%.1f", sort(unique(sigma)))
    )
  ]

  agg_dt <- runs_dt[,
    list(
      median_mae = stats::median(p0_prob_mae, na.rm = TRUE),
      mae_q25 = stats::quantile(p0_prob_mae, 0.25, na.rm = TRUE),
      mae_q75 = stats::quantile(p0_prob_mae, 0.75, na.rm = TRUE)
    ),
    by = list(
      link,
      guess_label,
      solver_label,
      k_label,
      sigma_factor,
      sigma
    )
  ]
  data.table::setorder(agg_dt, link, solver_label, k_label, guess_label, sigma)

  if (is.null(y_limits)) {
    y_max <- max(agg_dt$median_mae, na.rm = TRUE) * 1.08
    y_limits <- c(0, y_max)
  }

  render_one_link <- function(link_name, out_path) {
    sub_dt <- agg_dt[link == link_name]
    if (nrow(sub_dt) == 0L) {
      return(NULL)
    }
    sub_dt[, guess_label := droplevels(guess_label)]
    sub_dt[, k_label := droplevels(k_label)]

    p <- ggplot2::ggplot(
      sub_dt,
      ggplot2::aes(x = sigma_factor, y = median_mae)
    ) +
      ggplot2::geom_path(
        ggplot2::aes(group = guess_label),
        color = "grey65",
        linewidth = 0.45,
        linetype = "solid"
      ) +
      ggplot2::geom_point(
        ggplot2::aes(color = sigma_factor, shape = guess_label),
        size = 2.8,
        alpha = 0.95
      ) +
      facet_nested_or_grid(
        rows = ggplot2::vars(solver_label),
        cols = ggplot2::vars(k_label),
        labeller = ggplot2::labeller(
          k_label = ggplot2::label_parsed,
          solver_label = ggplot2::label_value
        )
      ) +
      ggplot2::scale_color_viridis_d(
        option = "plasma",
        end = 0.85,
        name = "Dispersion",
        labels = scales::parse_format()
      ) +
      ggplot2::scale_shape_manual(
        values = GUESSER_SHAPES,
        name = "Proposal"
      ) +
      ggplot2::scale_x_discrete(labels = scales::parse_format()) +
      ggplot2::scale_y_continuous(
        labels = scales::label_number(accuracy = 0.0001)
      ) +
      ggplot2::coord_cartesian(ylim = y_limits) +
      imugap_benchmark_theme() +
      ggplot2::labs(
        x = "Dispersion",
        y = "Median Probability-Scale MAE"
      )

    if (!is.null(out_path)) {
      dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
      n_cols <- length(unique(sub_dt$k_label))
      plot_w <- max(8, 3.5 * n_cols)
      ggplot2::ggsave(out_path, p, width = plot_w, height = 8, dpi = 300)
      message(sprintf("Saved: %s", out_path))
    }
    p
  }

  plots <- list()
  if (link %in% c("both", "logit")) {
    out_logit <- if (!is.null(output_file)) {
      if (grepl("_logit\\.png$", output_file)) {
        output_file
      } else {
        sub("(\\.png)?$", "_logit.png", sub("_probit", "", output_file))
      }
    } else {
      NULL
    }
    plots$logit <- render_one_link("logit", out_logit)
  }

  if (link %in% c("both", "probit")) {
    out_probit <- if (!is.null(output_file)) {
      if (grepl("_probit\\.png$", output_file)) {
        output_file
      } else {
        sub("(\\.png)?$", "_probit.png", sub("_logit", "", output_file))
      }
    } else {
      NULL
    }
    plots$probit <- render_one_link("probit", out_probit)
  }

  if (link != "both") {
    invisible(plots[[link]])
  } else {
    invisible(plots)
  }
}

# --- Figure 3: Computational Runtime Across Strata ----------------------------

plot_runtime_strata <- function(
  bundle,
  output_file = NULL,
  exclude_direct = FALSE,
  filter_incomplete = TRUE,
  dodge_width = 0.65,
  ...
) {
  runs_dt <- data.table::as.data.table(bundle$runs)
  if (isTRUE(exclude_direct)) {
    runs_dt <- runs_dt[solver != "direct"]
  }

  if (isTRUE(filter_incomplete)) {
    expected_n_sigma <- length(unique(runs_dt$sigma))
    runs_dt[,
      n_sigma_actual := data.table::uniqueN(sigma),
      by = list(link, solver, guess, K)
    ]
    runs_dt <- runs_dt[n_sigma_actual == expected_n_sigma]

    k_summary <- runs_dt[,
      list(n_complete_models = data.table::uniqueN(paste(solver, guess))),
      by = list(link, K)
    ]
    valid_k <- k_summary[n_complete_models >= 4, unique(K)]
    runs_dt <- runs_dt[K %in% valid_k]
  }

  runs_dt[,
    guess_label := factor(
      tools::toTitleCase(guess),
      levels = names(GUESSER_PALETTE)
    )
  ]
  active_solvers <- intersect(
    names(SOLVER_PALETTE),
    unique(tools::toTitleCase(runs_dt$solver))
  )
  runs_dt[,
    solver_label := factor(
      tools::toTitleCase(solver),
      levels = active_solvers
    )
  ]
  runs_dt[,
    link_label := factor(
      tools::toTitleCase(link),
      levels = c("Logit", "Probit")
    )
  ]
  runs_dt[,
    k_label := factor(
      sprintf("K == %d", K),
      levels = sprintf("K == %d", sort(unique(K)))
    )
  ]
  runs_dt[,
    sigma_label := factor(
      sprintf("sigma[delta] == %0.1f", sigma),
      levels = sprintf("sigma[delta] == %0.1f", sort(unique(sigma)))
    )
  ]

  agg_dt <- runs_dt[,
    list(
      median_time = stats::median(elapsed_sec, na.rm = TRUE),
      time_q25 = stats::quantile(elapsed_sec, 0.25, na.rm = TRUE),
      time_q75 = stats::quantile(elapsed_sec, 0.75, na.rm = TRUE)
    ),
    by = list(
      link_label,
      guess_label,
      solver_label,
      k_label,
      sigma_label
    )
  ]

  p <- ggplot2::ggplot(
    agg_dt,
    ggplot2::aes(
      x = link_label,
      y = median_time,
      color = guess_label,
      shape = solver_label,
      group = interaction(guess_label, solver_label)
    )
  ) +
    ggplot2::geom_line(
      position = ggplot2::position_dodge(width = dodge_width),
      alpha = 0.40,
      linewidth = 0.45
    ) +
    ggplot2::geom_point(
      position = ggplot2::position_dodge(width = dodge_width),
      size = 3.0,
      alpha = 0.90
    ) +
    facet_nested_or_grid(
      rows = ggplot2::vars(sigma_label),
      cols = ggplot2::vars(k_label),
      labeller = ggplot2::label_parsed
    ) +
    ggplot2::scale_color_manual(
      values = GUESSER_PALETTE,
      name = "Proposal"
    ) +
    ggplot2::scale_shape_manual(
      values = SOLVER_SHAPES,
      name = "Solver"
    ) +
    ggplot2::scale_y_log10(
      breaks = c(1, 2, 5, 10, 20, 50, 100, 200),
      labels = scales::label_number(suffix = "s")
    ) +
    imugap_benchmark_theme() +
    ggplot2::labs(
      x = "Link Function",
      y = "Median Elapsed Runtime (seconds, log-scale)"
    )

  if (!is.null(output_file)) {
    dir.create(dirname(output_file), showWarnings = FALSE, recursive = TRUE)
    n_cols <- length(unique(agg_dt$k_label))
    n_rows <- length(unique(agg_dt$sigma_label))
    plot_w <- max(9, 2.8 * n_cols)
    plot_h <- max(5.5, 3.2 * n_rows)
    ggplot2::ggsave(output_file, p, width = plot_w, height = plot_h, dpi = 300)
    message(sprintf("Saved: %s", output_file))
    if (grepl("_logit\\.png$", output_file)) {
      f_base <- sub("_logit\\.png$", ".png", output_file)
      f_probit <- sub("_logit\\.png$", "_probit.png", output_file)
      file.copy(output_file, f_base, overwrite = TRUE)
      file.copy(output_file, f_probit, overwrite = TRUE)
    }
  }

  invisible(p)
}

# --- Figure 4: Pareto Optimization (Accuracy vs Computational Efficiency) -----

plot_pareto_tradeoff <- function(
  bundle,
  output_file = NULL,
  exclude_direct = TRUE,
  filter_incomplete = TRUE,
  link = c("both", "logit", "probit"),
  x_limits = NULL,
  y_limits = NULL
) {
  link <- match.arg(link)
  runs_dt <- data.table::as.data.table(bundle$runs)
  if (isTRUE(exclude_direct)) {
    runs_dt <- runs_dt[solver != "direct"]
  }

  if (isTRUE(filter_incomplete)) {
    expected_n_sigma <- length(unique(runs_dt$sigma))
    runs_dt[,
      n_sigma_actual := data.table::uniqueN(sigma),
      by = list(link, solver, guess, K)
    ]
    runs_dt <- runs_dt[n_sigma_actual == expected_n_sigma]

    k_summary <- runs_dt[,
      list(n_complete_models = data.table::uniqueN(paste(solver, guess))),
      by = list(link, K)
    ]
    valid_k <- k_summary[n_complete_models >= 4, unique(K)]
    runs_dt <- runs_dt[K %in% valid_k]
  }

  runs_dt[,
    guess_label := factor(
      tools::toTitleCase(guess),
      levels = names(GUESSER_PALETTE)
    )
  ]
  active_solvers <- intersect(
    names(SOLVER_PALETTE),
    unique(tools::toTitleCase(runs_dt$solver))
  )
  runs_dt[,
    solver_label := factor(
      tools::toTitleCase(solver),
      levels = active_solvers
    )
  ]
  runs_dt[,
    k_label := factor(
      sprintf("K == %d", K),
      levels = sprintf("K == %d", sort(unique(K)))
    )
  ]
  runs_dt[,
    sigma_factor := factor(
      sprintf("sigma==%.1f", sigma),
      levels = sprintf("sigma==%.1f", sort(unique(sigma)))
    )
  ]

  agg_dt <- runs_dt[,
    list(
      median_mae = stats::median(p0_prob_mae, na.rm = TRUE),
      median_time = stats::median(elapsed_sec, na.rm = TRUE),
      mae_q25 = stats::quantile(p0_prob_mae, 0.25, na.rm = TRUE),
      mae_q75 = stats::quantile(p0_prob_mae, 0.75, na.rm = TRUE),
      time_q25 = stats::quantile(elapsed_sec, 0.25, na.rm = TRUE),
      time_q75 = stats::quantile(elapsed_sec, 0.75, na.rm = TRUE)
    ),
    by = list(
      link,
      guess_label,
      solver_label,
      k_label,
      sigma_factor,
      sigma
    )
  ]
  data.table::setorder(agg_dt, link, solver_label, k_label, guess_label, sigma)

  if (is.null(x_limits)) {
    x_min <- max(0.5, min(agg_dt$median_time, na.rm = TRUE) * 0.85)
    x_max <- max(agg_dt$median_time, na.rm = TRUE) * 1.15
    x_limits <- c(x_min, x_max)
  }
  if (is.null(y_limits)) {
    y_max <- max(agg_dt$median_mae, na.rm = TRUE) * 1.08
    y_limits <- c(0, y_max)
  }

  render_one_link <- function(link_name, out_path) {
    sub_dt <- agg_dt[link == link_name]
    if (nrow(sub_dt) == 0L) {
      return(NULL)
    }
    sub_dt[, guess_label := droplevels(guess_label)]
    sub_dt[, k_label := droplevels(k_label)]

    p <- ggplot2::ggplot(
      sub_dt,
      ggplot2::aes(x = median_time, y = median_mae)
    ) +
      ggplot2::geom_path(
        ggplot2::aes(group = guess_label),
        color = "grey65",
        linewidth = 0.45,
        linetype = "solid"
      ) +
      ggplot2::geom_point(
        ggplot2::aes(color = sigma_factor, shape = guess_label),
        size = 2.8,
        alpha = 0.95
      ) +
      facet_nested_or_grid(
        rows = ggplot2::vars(solver_label),
        cols = ggplot2::vars(k_label),
        labeller = ggplot2::labeller(
          k_label = ggplot2::label_parsed,
          solver_label = ggplot2::label_value
        )
      ) +
      ggplot2::scale_color_viridis_d(
        option = "plasma",
        end = 0.85,
        name = "Dispersion",
        labels = scales::parse_format()
      ) +
      ggplot2::scale_shape_manual(
        values = GUESSER_SHAPES,
        name = "Proposal"
      ) +
      ggplot2::scale_x_log10(labels = scales::label_number(suffix = "s")) +
      ggplot2::scale_y_continuous(
        labels = scales::label_number(accuracy = 0.0001)
      ) +
      ggplot2::coord_cartesian(xlim = x_limits, ylim = y_limits) +
      imugap_benchmark_theme() +
      ggplot2::labs(
        x = "Median Elapsed Runtime (seconds, log-scale)",
        y = "Median Probability-Scale MAE"
      )

    if (!is.null(out_path)) {
      dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
      n_cols <- length(unique(sub_dt$k_label))
      plot_w <- max(8, 3.5 * n_cols)
      ggplot2::ggsave(out_path, p, width = plot_w, height = 8, dpi = 300)
      message(sprintf("Saved: %s", out_path))
    }
    p
  }

  plots <- list()
  if (link %in% c("both", "logit")) {
    out_logit <- if (!is.null(output_file)) {
      if (grepl("_logit\\.png$", output_file)) {
        output_file
      } else {
        sub("(\\.png)?$", "_logit.png", sub("_probit", "", output_file))
      }
    } else {
      NULL
    }
    plots$logit <- render_one_link("logit", out_logit)
  }

  if (link %in% c("both", "probit")) {
    out_probit <- if (!is.null(output_file)) {
      if (grepl("_probit\\.png$", output_file)) {
        output_file
      } else {
        sub("(\\.png)?$", "_probit.png", sub("_logit", "", output_file))
      }
    } else {
      NULL
    }
    plots$probit <- render_one_link("probit", out_probit)
  }

  if (link != "both") {
    invisible(plots[[link]])
  } else {
    invisible(plots)
  }
}

# --- Figure 5: Direct Proposal Evaluation Across Strata -----------------------

plot_proposals_direct <- function(bundle, output_file = NULL) {
  runs_dt <- data.table::as.data.table(bundle$runs)
  p0_dt <- if (!is.null(bundle$p0_profiles)) {
    data.table::as.data.table(bundle$p0_profiles)
  } else {
    data.table::data.table()
  }

  direct_runs <- runs_dt[solver == "direct"]
  if (nrow(direct_runs) == 0L) {
    message("plot_proposals_direct: no direct solver runs found in bundle.")
    return(invisible(NULL))
  }

  if (nrow(p0_dt) > 0L) {
    meta <- unique(direct_runs[, list(
      dataset_id,
      model_name,
      K,
      sigma,
      link,
      guess,
      solver
    )])
    merged <- merge(p0_dt, meta, by = c("dataset_id", "model_name"))
    merged[, prob_err := abs(p0_mean - p0_true)]
    merged[,
      guess_label := factor(
        tools::toTitleCase(guess),
        levels = names(GUESSER_PALETTE)
      )
    ]
    merged[,
      k_label := factor(
        sprintf("K == %d", K),
        levels = sprintf("K == %d", sort(unique(K)))
      )
    ]
    merged[,
      sigma_label := factor(
        sprintf("sigma[delta] == %0.1f", sigma),
        levels = sprintf("sigma[delta] == %0.1f", sort(unique(sigma)))
      )
    ]
    merged[,
      link_label := factor(
        sprintf("'%s Link'", tools::toTitleCase(link)),
        levels = c("'Logit Link'", "'Probit Link'")
      )
    ]

    agg <- merged[,
      list(
        mae_median = stats::median(prob_err, na.rm = TRUE),
        mae_q25 = stats::quantile(prob_err, 0.25, na.rm = TRUE),
        mae_q75 = stats::quantile(prob_err, 0.75, na.rm = TRUE)
      ),
      by = list(link_label, k_label, sigma_label, guess_label, p0_true)
    ]

    agg[, `:=`(
      mae_q25 = pmax(mae_q25, 1e-6),
      mae_median = pmax(mae_median, 1e-6),
      mae_q75 = pmax(mae_q75, 1e-6)
    )]

    p <- ggplot2::ggplot(
      agg,
      ggplot2::aes(
        x = p0_true,
        y = mae_median,
        color = guess_label,
        group = guess_label
      )
    ) +
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = mae_q25, ymax = mae_q75, fill = guess_label),
        alpha = 0.15,
        color = NA
      ) +
      ggplot2::geom_line(linewidth = 0.9) +
      facet_nested_or_grid(
        rows = ggplot2::vars(link_label),
        cols = ggplot2::vars(k_label, sigma_label),
        labeller = ggplot2::label_parsed,
        nest_line = ggplot2::element_line(linetype = 1)
      ) +
      ggplot2::scale_color_manual(
        values = GUESSER_PALETTE,
        name = "Proposal Algorithm"
      ) +
      ggplot2::scale_fill_manual(
        values = GUESSER_PALETTE,
        name = "Proposal Algorithm"
      ) +
      ggplot2::scale_x_continuous(
        trans = "logit",
        breaks = c(0.01, 0.05, 0.10, 0.25, 0.50, 0.75, 0.90, 0.95, 0.99),
        labels = scales::label_percent(accuracy = 1),
        minor_breaks = NULL
      ) +
      ggplot2::scale_y_log10(
        breaks = 10^seq(-4, -1, by = 1),
        labels = scales::label_log()
      ) +
      ggplot2::coord_cartesian(ylim = c(2e-4, 0.15)) +
      ggplot2::guides(
        color = ggplot2::guide_legend(
          nrow = 1,
          byrow = TRUE,
          title.position = "left",
          keywidth = grid::unit(1.4, "cm")
        ),
        fill = ggplot2::guide_legend(
          nrow = 1,
          byrow = TRUE,
          title.position = "left",
          keywidth = grid::unit(1.4, "cm")
        )
      ) +
      imugap_benchmark_theme() +
      ggplot2::theme(
        axis.text.x = ggplot2::element_text(
          angle = 90,
          hjust = 1,
          vjust = 0.5,
          size = 7.5
        ),
        legend.position = "bottom",
        legend.box = "horizontal",
        legend.direction = "horizontal",
        legend.spacing.x = grid::unit(0.4, "cm"),
        legend.justification = "center"
      ) +
      ggplot2::labs(
        x = "Target Parent Probability (p0, logit scale)",
        y = "Absolute Probability Error (log10 scale)"
      )
  } else {
    direct_copy <- data.table::copy(direct_runs)
    direct_copy[,
      guess_label := factor(
        tools::toTitleCase(guess),
        levels = names(GUESSER_PALETTE)
      )
    ]
    direct_copy[,
      k_label := factor(
        sprintf("K == %d", K),
        levels = sprintf("K == %d", sort(unique(K)))
      )
    ]
    direct_copy[,
      sigma_label := factor(
        sprintf("sigma[delta] == %0.1f", sigma),
        levels = sprintf("sigma[delta] == %0.1f", sort(unique(sigma)))
      )
    ]
    direct_copy[,
      link_label := factor(
        sprintf("'%s Link'", tools::toTitleCase(link)),
        levels = c("'Logit Link'", "'Probit Link'")
      )
    ]

    agg_direct <- direct_copy[,
      list(
        mae_median = stats::median(p0_prob_mae, na.rm = TRUE),
        mae_q25 = stats::quantile(p0_prob_mae, 0.25, na.rm = TRUE),
        mae_q75 = stats::quantile(p0_prob_mae, 0.75, na.rm = TRUE)
      ),
      by = list(link_label, k_label, sigma_label, guess_label)
    ]

    agg_direct[, `:=`(
      mae_q25 = pmax(mae_q25, 1e-6),
      mae_median = pmax(mae_median, 1e-6),
      mae_q75 = pmax(mae_q75, 1e-6)
    )]

    p <- ggplot2::ggplot(
      agg_direct,
      ggplot2::aes(x = guess_label, y = mae_median, color = guess_label)
    ) +
      ggplot2::geom_errorbar(
        ggplot2::aes(ymin = mae_q25, ymax = mae_q75),
        width = 0.2,
        linewidth = 0.6
      ) +
      ggplot2::geom_point(size = 2.8) +
      facet_nested_or_grid(
        rows = ggplot2::vars(link_label),
        cols = ggplot2::vars(k_label, sigma_label),
        labeller = ggplot2::label_parsed
      ) +
      ggplot2::scale_color_manual(
        values = GUESSER_PALETTE,
        name = "Proposal Algorithm"
      ) +
      ggplot2::scale_y_log10(labels = scales::label_log()) +
      ggplot2::scale_x_discrete(guide = ggplot2::guide_axis(angle = 45)) +
      imugap_benchmark_theme() +
      ggplot2::labs(
        x = "Proposal Algorithm",
        y = "Absolute Probability Error (log10 scale)"
      )
  }

  if (!is.null(output_file)) {
    dir.create(dirname(output_file), showWarnings = FALSE, recursive = TRUE)
    ggplot2::ggsave(output_file, p, width = 12, height = 7, dpi = 300)
    message(sprintf("Saved: %s", output_file))
  }
  invisible(p)
}

# --- Figure 6: Computational Efficiency (Min ESS / sec Across Strata) ---------

plot_efficiency_strata <- function(
  bundle,
  output_file = NULL,
  exclude_direct = TRUE,
  filter_incomplete = TRUE,
  link = c("both", "logit", "probit"),
  y_limits = NULL
) {
  link <- match.arg(link)
  runs_dt <- data.table::as.data.table(bundle$runs)
  if (isTRUE(exclude_direct)) {
    runs_dt <- runs_dt[solver != "direct"]
  }

  if (isTRUE(filter_incomplete)) {
    expected_n_sigma <- length(unique(runs_dt$sigma))
    runs_dt[,
      n_sigma_actual := data.table::uniqueN(sigma),
      by = list(link, solver, guess, K)
    ]
    runs_dt <- runs_dt[n_sigma_actual == expected_n_sigma]

    k_summary <- runs_dt[,
      list(n_complete_models = data.table::uniqueN(paste(solver, guess))),
      by = list(link, K)
    ]
    valid_k <- k_summary[n_complete_models >= 4, unique(K)]
    runs_dt <- runs_dt[K %in% valid_k]
  }

  runs_dt <- runs_dt[is.finite(min_ess_per_sec) & min_ess_per_sec > 0]

  runs_dt[,
    guess_label := factor(
      tools::toTitleCase(guess),
      levels = names(GUESSER_PALETTE)
    )
  ]
  active_solvers <- intersect(
    names(SOLVER_PALETTE),
    unique(tools::toTitleCase(runs_dt$solver))
  )
  runs_dt[,
    solver_label := factor(
      tools::toTitleCase(solver),
      levels = active_solvers
    )
  ]
  runs_dt[,
    k_label := factor(
      sprintf("K == %d", K),
      levels = sprintf("K == %d", sort(unique(K)))
    )
  ]
  runs_dt[,
    sigma_factor := factor(
      sprintf("sigma==%.1f", sigma),
      levels = sprintf("sigma==%.1f", sort(unique(sigma)))
    )
  ]

  agg_dt <- runs_dt[,
    list(
      ess_median = stats::median(min_ess_per_sec, na.rm = TRUE),
      ess_q25 = stats::quantile(min_ess_per_sec, 0.25, na.rm = TRUE),
      ess_q75 = stats::quantile(min_ess_per_sec, 0.75, na.rm = TRUE)
    ),
    by = list(
      link,
      guess_label,
      solver_label,
      k_label,
      sigma_factor,
      sigma
    )
  ]
  data.table::setorder(agg_dt, link, solver_label, k_label, guess_label, sigma)

  if (is.null(y_limits)) {
    y_min <- max(0.005, min(agg_dt$ess_median, na.rm = TRUE) * 0.75)
    y_max <- max(agg_dt$ess_median, na.rm = TRUE) * 1.30
    y_limits <- c(y_min, y_max)
  }

  render_one_link <- function(link_name, out_path) {
    sub_dt <- agg_dt[link == link_name]
    if (nrow(sub_dt) == 0L) {
      return(NULL)
    }
    sub_dt[, guess_label := droplevels(guess_label)]
    sub_dt[, k_label := droplevels(k_label)]

    p <- ggplot2::ggplot(
      sub_dt,
      ggplot2::aes(x = sigma_factor, y = ess_median)
    ) +
      ggplot2::geom_path(
        ggplot2::aes(group = guess_label),
        color = "grey65",
        linewidth = 0.45,
        linetype = "solid"
      ) +
      ggplot2::geom_point(
        ggplot2::aes(color = sigma_factor, shape = guess_label),
        size = 2.8,
        alpha = 0.95
      ) +
      facet_nested_or_grid(
        rows = ggplot2::vars(solver_label),
        cols = ggplot2::vars(k_label),
        labeller = ggplot2::labeller(
          k_label = ggplot2::label_parsed,
          solver_label = ggplot2::label_value
        )
      ) +
      ggplot2::scale_color_viridis_d(
        option = "plasma",
        end = 0.85,
        name = "Dispersion",
        labels = scales::parse_format()
      ) +
      ggplot2::scale_shape_manual(
        values = GUESSER_SHAPES,
        name = "Proposal"
      ) +
      ggplot2::scale_x_discrete(labels = scales::parse_format()) +
      ggplot2::scale_y_log10(
        breaks = c(0.01, 0.05, 0.1, 0.5, 1, 2, 5, 10, 20, 50),
        labels = scales::label_number()
      ) +
      ggplot2::coord_cartesian(ylim = y_limits) +
      imugap_benchmark_theme() +
      ggplot2::labs(
        x = "Dispersion",
        y = "Median Min ESS per Second (log-scale)"
      )

    if (!is.null(out_path)) {
      dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
      n_cols <- length(unique(sub_dt$k_label))
      plot_w <- max(8, 3.5 * n_cols)
      ggplot2::ggsave(out_path, p, width = plot_w, height = 8, dpi = 300)
      message(sprintf("Saved: %s", out_path))
    }
    p
  }

  plots <- list()
  if (link %in% c("both", "logit")) {
    out_logit <- if (!is.null(output_file)) {
      if (grepl("_logit\\.png$", output_file)) {
        output_file
      } else {
        sub("(\\.png)?$", "_logit.png", sub("_probit", "", output_file))
      }
    } else {
      NULL
    }
    plots$logit <- render_one_link("logit", out_logit)
  }

  if (link %in% c("both", "probit")) {
    out_probit <- if (!is.null(output_file)) {
      if (grepl("_probit\\.png$", output_file)) {
        output_file
      } else {
        sub("(\\.png)?$", "_probit.png", sub("_logit", "", output_file))
      }
    } else {
      NULL
    }
    plots$probit <- render_one_link("probit", out_probit)
  }

  if (link != "both") {
    invisible(plots[[link]])
  } else {
    invisible(plots)
  }
}

# --- Figure 7: HMC Divergent Transition Rates Across Strata -------------------

plot_divergences_strata <- function(
  bundle,
  output_file = NULL,
  exclude_direct = TRUE,
  filter_incomplete = TRUE,
  link = c("both", "logit", "probit"),
  y_limits = c(0, 100)
) {
  link <- match.arg(link)
  runs_dt <- data.table::as.data.table(bundle$runs)
  if (isTRUE(exclude_direct)) {
    runs_dt <- runs_dt[solver != "direct"]
  }

  if (isTRUE(filter_incomplete)) {
    expected_n_sigma <- length(unique(runs_dt$sigma))
    runs_dt[,
      n_sigma_actual := data.table::uniqueN(sigma),
      by = list(link, solver, guess, K)
    ]
    runs_dt <- runs_dt[n_sigma_actual == expected_n_sigma]

    k_summary <- runs_dt[,
      list(n_complete_models = data.table::uniqueN(paste(solver, guess))),
      by = list(link, K)
    ]
    valid_k <- k_summary[n_complete_models >= 4, unique(K)]
    runs_dt <- runs_dt[K %in% valid_k]
  }

  runs_dt[,
    guess_label := factor(
      tools::toTitleCase(guess),
      levels = names(GUESSER_PALETTE)
    )
  ]
  active_solvers <- intersect(
    names(SOLVER_PALETTE),
    unique(tools::toTitleCase(runs_dt$solver))
  )
  runs_dt[,
    solver_label := factor(
      tools::toTitleCase(solver),
      levels = active_solvers
    )
  ]
  runs_dt[,
    k_label := factor(
      sprintf("K == %d", K),
      levels = sprintf("K == %d", sort(unique(K)))
    )
  ]
  runs_dt[,
    sigma_factor := factor(
      sprintf("sigma==%.1f", sigma),
      levels = sprintf("sigma==%.1f", sort(unique(sigma)))
    )
  ]

  agg_dt <- runs_dt[,
    list(
      pct_divergent = round(100 * mean(n_divergent > 0, na.rm = TRUE), 2),
      mean_divergences = mean(n_divergent, na.rm = TRUE)
    ),
    by = list(
      link,
      guess_label,
      solver_label,
      k_label,
      sigma_factor,
      sigma
    )
  ]
  data.table::setorder(agg_dt, link, solver_label, k_label, guess_label, sigma)

  render_one_link <- function(link_name, out_path) {
    sub_dt <- agg_dt[link == link_name]
    if (nrow(sub_dt) == 0L) {
      return(NULL)
    }
    sub_dt[, guess_label := droplevels(guess_label)]
    sub_dt[, k_label := droplevels(k_label)]

    p <- ggplot2::ggplot(
      sub_dt,
      ggplot2::aes(x = sigma_factor, y = pct_divergent)
    ) +
      ggplot2::geom_path(
        ggplot2::aes(group = guess_label),
        color = "grey65",
        linewidth = 0.45,
        linetype = "solid"
      ) +
      ggplot2::geom_point(
        ggplot2::aes(color = sigma_factor, shape = guess_label),
        size = 2.8,
        alpha = 0.95
      ) +
      facet_nested_or_grid(
        rows = ggplot2::vars(solver_label),
        cols = ggplot2::vars(k_label),
        labeller = ggplot2::labeller(
          k_label = ggplot2::label_parsed,
          solver_label = ggplot2::label_value
        )
      ) +
      ggplot2::scale_color_viridis_d(
        option = "plasma",
        end = 0.85,
        name = "Dispersion",
        labels = scales::parse_format()
      ) +
      ggplot2::scale_shape_manual(
        values = GUESSER_SHAPES,
        name = "Proposal"
      ) +
      ggplot2::scale_x_discrete(labels = scales::parse_format()) +
      ggplot2::scale_y_continuous(
        labels = scales::label_percent(scale = 1)
      ) +
      ggplot2::coord_cartesian(ylim = y_limits) +
      imugap_benchmark_theme() +
      ggplot2::labs(
        x = "Dispersion",
        y = "% Fits with Divergences"
      )

    if (!is.null(out_path)) {
      dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
      n_cols <- length(unique(sub_dt$k_label))
      plot_w <- max(8, 3.5 * n_cols)
      ggplot2::ggsave(out_path, p, width = plot_w, height = 8, dpi = 300)
      message(sprintf("Saved: %s", out_path))
    }
    p
  }

  plots <- list()
  if (link %in% c("both", "logit")) {
    out_logit <- if (!is.null(output_file)) {
      if (grepl("_logit\\.png$", output_file)) {
        output_file
      } else {
        sub("(\\.png)?$", "_logit.png", sub("_probit", "", output_file))
      }
    } else {
      NULL
    }
    plots$logit <- render_one_link("logit", out_logit)
  }

  if (link %in% c("both", "probit")) {
    out_probit <- if (!is.null(output_file)) {
      if (grepl("_probit\\.png$", output_file)) {
        output_file
      } else {
        sub("(\\.png)?$", "_probit.png", sub("_logit", "", output_file))
      }
    } else {
      NULL
    }
    plots$probit <- render_one_link("probit", out_probit)
  }

  if (link != "both") {
    invisible(plots[[link]])
  } else {
    invisible(plots)
  }
}

# --- Batch Figure Generator ---------------------------------------------------

generate_all_benchmark_figures <- function(
  results_rds = pkgload::package_file(
    "data-raw",
    "benchmarks",
    "results_stress_test.rds"
  ),
  out_dir = pkgload::package_file("data-raw", "benchmarks", "figures")
) {
  stopifnot(file.exists(results_rds))
  bundle <- readRDS(results_rds)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  f1_logit <- file.path(out_dir, "fig_recovery_truth_logit.png")
  f1_probit <- file.path(out_dir, "fig_recovery_truth_probit.png")
  f2_logit <- file.path(out_dir, "fig_error_strata_logit.png")
  f2_probit <- file.path(out_dir, "fig_error_strata_probit.png")
  f3 <- file.path(out_dir, "fig_runtime_strata.png")
  f3_logit <- file.path(out_dir, "fig_runtime_strata_logit.png")
  f3_probit <- file.path(out_dir, "fig_runtime_strata_probit.png")
  f4_logit <- file.path(out_dir, "fig_pareto_tradeoff_logit.png")
  f4_probit <- file.path(out_dir, "fig_pareto_tradeoff_probit.png")
  f5 <- file.path(out_dir, "fig_proposals_direct.png")
  f6_logit <- file.path(out_dir, "fig_efficiency_strata_logit.png")
  f6_probit <- file.path(out_dir, "fig_efficiency_strata_probit.png")
  f7_logit <- file.path(out_dir, "fig_divergences_strata_logit.png")
  f7_probit <- file.path(out_dir, "fig_divergences_strata_probit.png")

  plot_recovery_truth(bundle, f1_logit, link = "logit")
  plot_recovery_truth(bundle, f1_probit, link = "probit")
  plot_error_strata(bundle, f2_logit, link = "logit")
  plot_error_strata(bundle, f2_probit, link = "probit")
  plot_runtime_strata(bundle, f3)
  file.copy(f3, f3_logit, overwrite = TRUE)
  file.copy(f3, f3_probit, overwrite = TRUE)
  plot_pareto_tradeoff(bundle, f4_logit, link = "logit")
  plot_pareto_tradeoff(bundle, f4_probit, link = "probit")
  plot_proposals_direct(bundle, f5)
  plot_efficiency_strata(bundle, f6_logit, link = "logit")
  plot_efficiency_strata(bundle, f6_probit, link = "probit")
  plot_divergences_strata(bundle, f7_logit, link = "logit")
  plot_divergences_strata(bundle, f7_probit, link = "probit")

  cat("All benchmark figures successfully generated in:", out_dir, "\n")
  invisible(list(
    f1_logit = f1_logit,
    f1_probit = f1_probit,
    f2_logit = f2_logit,
    f2_probit = f2_probit,
    f3 = f3,
    f3_logit = f3_logit,
    f3_probit = f3_probit,
    f4_logit = f4_logit,
    f4_probit = f4_probit,
    f5 = f5,
    f6_logit = f6_logit,
    f6_probit = f6_probit,
    f7_logit = f7_logit,
    f7_probit = f7_probit
  ))
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  raw_arg <- if (length(args) >= 1L && nzchar(args[1L])) {
    sub('^config="?(.*?)"?$', "\\1", args[1L])
  } else {
    "stress_test"
  }
  results_rds <- if (file.exists(raw_arg)) {
    raw_arg
  } else if (
    file.exists(pkgload::package_file("data-raw", "benchmarks", raw_arg))
  ) {
    pkgload::package_file("data-raw", "benchmarks", raw_arg)
  } else if (
    file.exists(
      pkgload::package_file(
        "data-raw",
        "benchmarks",
        paste0("results_", raw_arg, ".rds")
      )
    )
  ) {
    pkgload::package_file(
      "data-raw",
      "benchmarks",
      paste0("results_", raw_arg, ".rds")
    )
  } else {
    raw_arg
  }
  out_target <- if (length(args) >= 2L && nzchar(args[2L])) {
    args[2L]
  } else {
    pkgload::package_file("data-raw", "benchmarks", "figures")
  }
  out_dir <- if (
    dir.exists(out_target) || !grepl("\\.[a-zA-Z0-9]+$", out_target)
  ) {
    out_target
  } else {
    dirname(out_target)
  }
  generate_all_benchmark_figures(results_rds = results_rds, out_dir = out_dir)
}
