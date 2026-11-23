bank_param_scalar <- function(params, name) {
  if (!(name %in% names(params))) {
    stop("Missing bank parameter: ", name)
  }
  value <- as.numeric(params[[name]])
  if (!is.finite(value)) stop("Nonfinite bank parameter: ", name)
  value
}

#' @keywords internal
#' @noRd
bank_param_vector <- function(params, prefix, n) {
  if (n == 0L) return(numeric())
  names_bracket <- paste0(prefix, "[", seq_len(n), "]")
  names_dot <- paste0(prefix, ".", seq_len(n))

  if (all(names_bracket %in% names(params))) {
    out <- as.numeric(params[names_bracket])
  } else if (all(names_dot %in% names(params))) {
    out <- as.numeric(params[names_dot])
  } else if (n == 1L && prefix %in% names(params)) {
    out <- as.numeric(params[[prefix]])
  } else {
    stop(
      "Missing bank parameter vector '", prefix, "' of length ", n,
      " (looked for '", prefix, "[1..", n, "]' and '", prefix, ".1..", n, "')"
    )
  }

  if (length(out) != n || any(!is.finite(out))) {
    stop("Parameter '", prefix, "' is not a finite vector of length ", n)
  }
  out
}



derive_stan_primitives <- function(params, stan_data) {
  rho_out_L <- stan_data$rho_out_L %||% 1
  rho_out_D <- stan_data$rho_out_D %||% 1

  theta_out_L <- bank_param_vector(params, "theta_out_L", stan_data$K_out_L)
  theta_out_D <- bank_param_vector(params, "theta_out_D", stan_data$K_out_D)

  alpha_out_L <- bank_param_scalar(params, "alpha_out_L")
  alpha_out_D <- bank_param_scalar(params, "alpha_out_D")
  outside_eta_L <- alpha_out_L +
    as.numeric(stan_data$H_out_L %*% theta_out_L) -
    rho_out_L * stan_data$out_iv_L
  outside_eta_D <- alpha_out_D +
    as.numeric(stan_data$H_out_D %*% theta_out_D) -
    rho_out_D * stan_data$out_iv_D

  alpha_bar_L <- bank_param_scalar(params, "alpha_bar_L")
  alpha_bar_D <- bank_param_scalar(params, "alpha_bar_D")
  sigma_alpha_state_L <- bank_param_scalar(params, "sigma_alpha_state_L")
  sigma_alpha_state_D <- bank_param_scalar(params, "sigma_alpha_state_D")
  alpha_state_raw_L <- bank_param_vector(params, "alpha_state_raw_L", stan_data$R_state)
  alpha_state_raw_D <- bank_param_vector(params, "alpha_state_raw_D", stan_data$R_state)

  alpha_logabs_L <- alpha_bar_L +
    sigma_alpha_state_L * alpha_state_raw_L[stan_data$market_state_region_id]
  alpha_logabs_D <- alpha_bar_D +
    sigma_alpha_state_D * alpha_state_raw_D[stan_data$market_state_region_id]
  alpha_L <- -exp(alpha_logabs_L)
  alpha_D <- exp(alpha_logabs_D)

  list(
    outside_mu_L = 1e-6 + (1 - 2e-6) * plogis(outside_eta_L),
    outside_mu_D = 1e-6 + (1 - 2e-6) * plogis(outside_eta_D),
    phi_out_L = rep(exp(pmin(pmax(bank_param_scalar(params, "log_phi_bar_L"), log(1e-3)), log(1e5))), stan_data$M),
    phi_out_D = rep(exp(pmin(pmax(bank_param_scalar(params, "log_phi_bar_D"), log(1e-3)), log(1e5))), stan_data$M),
    alpha_L = alpha_L,
    alpha_D = alpha_D
  )
}

normalize_bank_draws <- function(parameters, data, draw_ids = NULL) {
  vars <- c("alpha_bar_L", "alpha_bar_D", "sigma_alpha_state_L", "sigma_alpha_state_D",
    "alpha_state_raw_L", "alpha_state_raw_D", "alpha_out_L", "alpha_out_D",
    "log_phi_bar_L", "log_phi_bar_D")
  if (ncol(data$Z_psi)) vars <- c(vars, "gamma_kappa")
  if (ncol(data$H_out_L)) vars <- c(vars, "theta_out_L")
  if (ncol(data$H_out_D)) vars <- c(vars, "theta_out_D")
  if (ncol(data$W_L)) vars <- c(vars, "eta_L")
  if (ncol(data$W_D)) vars <- c(vars, "eta_D")
  if (inherits(parameters, "CmdStanMLE")) parameters <- parameters$mle()
  if (inherits(parameters, "CmdStanMCMC")) {
    parameters <- parameters$draws(variables = vars)
  }
  if (inherits(parameters, "draws")) {
    if (!requireNamespace("posterior", quietly = TRUE))
      stop("Direct posterior ingestion requires the posterior package.")
    available <- posterior::variables(parameters)
    keep <- sub("(\\[|\\.[0-9]).*$", "", available) %in% vars
    parameters <- posterior::as_draws_df(posterior::subset_draws(parameters, variable = available[keep]))
    parameters <- as.data.frame(parameters)
  }
  if (is.numeric(parameters) && is.null(dim(parameters)))
    parameters <- matrix(parameters, nrow = 1L, dimnames = list(NULL, names(parameters)))
  if (!(is.matrix(parameters) || is.data.frame(parameters)) || !nrow(parameters) ||
      is.null(colnames(parameters)) || anyDuplicated(colnames(parameters)))
    stop("Supply named numeric bank parameters or draws with unique variable names.")
  ids <- seq_len(nrow(parameters))
  info <- data.frame(row = ids)
  for (nm in intersect(c(".chain", ".iteration", ".draw"), colnames(parameters)))
    info[[nm]] <- as.numeric(parameters[, nm])
  if (is.null(draw_ids)) draw_ids <- ids
  if (!is.numeric(draw_ids) || !length(draw_ids) || anyNA(draw_ids) ||
      any(!draw_ids %in% ids) || anyDuplicated(draw_ids))
    stop("draw_ids must be unique integer row positions within the supplied draws.")
  cols <- sub("(\\[|\\.[0-9]).*$", "", colnames(parameters)) %in% vars
  values <- as.matrix(parameters[draw_ids, cols, drop = FALSE])
  if (!is.numeric(values) || !ncol(values)) stop("No usable numeric bank parameter columns.")
  list(values = values, info = info[draw_ids, , drop = FALSE])
}

#' Extract a named-vector "draw" from a draws matrix (bracket/dot both supported)
#'
#' @param draws_mat A draws matrix as returned by `normalize_bank_draws()` (internal).
#' @param i A row index.
#' @return A named numeric vector (a single draw).
#' @keywords internal
#' @noRd
bank_draw_row <- function(draws_mat, i) {
  row <- draws_mat[i, ]
  stats::setNames(as.numeric(row), colnames(draws_mat))
}
