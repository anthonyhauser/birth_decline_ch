################################################################################
# SHP attitudes: age + period + cohort models with three Gaussian processes (HSGP) fitted in Stan
#   y = a0 + [a1*age + a2*year] + f_age(age) + f_yr(year) + f_coh(birth year) + u[woman] + e
# methods:
#   projection   : GPs without straight line (basis projected orthogonal to a constant and a line) + slopes a1, a2   (stan/apc_gp_constrained.stan)
#   conditioning : same model, the straight line is removed by conditioning the GP                                     (stan/apc_gp_conditioned.stan)
#   unconstrained: GPs centred (mean 0), slope free, no linear terms (reduced models only)                             (stan/apc_gp_unconstrained.stan)
# models: full (age, period, cohort), noage, noperiod, nocohort (the GP of the missing effect is switched off)
################################################################################

#Table of the analyses: one row per fit (item, method, model, prior of the lengthscale)
#ell_med: prior median of the lengthscale (fraction of the range of the variable), ell_sd: prior sd of log(lengthscale)
get_shp_apc_specs = function(vars                 = c("pd80", "pp20", "pp21", "pp22"),
                             full_methods         = c("projection", "conditioning"),
                             full_ell             = c(0.1, 0.3, 0.6),
                             full_ell_sd          = 0.3,
                             unconstrained_models = c("noage", "noperiod", "nocohort"),
                             unconstrained_ell    = 0.3,
                             unconstrained_ell_sd = 0.8){
  full = expand.grid(ell_med = full_ell, var = vars, method = full_methods, stringsAsFactors = FALSE) %>%
    dplyr::mutate(model = "full", ell_sd = full_ell_sd)
  unconstrained = expand.grid(model = unconstrained_models, var = vars, stringsAsFactors = FALSE) %>%
    dplyr::mutate(method = "unconstrained", ell_med = unconstrained_ell, ell_sd = unconstrained_ell_sd)
  rbind(full[, c("var", "method", "model", "ell_med", "ell_sd")], unconstrained[, c("var", "method", "model", "ell_med", "ell_sd")])
}

#One fit: one item, one method, one model, one prior of the lengthscale
#The result is saved in paste0(code_root_path, res_path) and the path of the file is returned.
#The file is not fitted again if it exists, unless rerun = TRUE.
#compile_dir: folder where the Stan model is compiled (NULL: next to the Stan file; on the cluster, a folder specific to the job)
fit_shp_apc_gp = function(p_df, shp_var, method, model, ell_med, ell_sd,
                          M = 24, c_boundary = 1.25, age_range = 15:50,
                          chains = 4, iter_warmup = 500, iter_sampling = 500, adapt_delta = 0.99, max_treedepth = 12,
                          alpha_sd = 1, n_women_max = Inf, seed = 1,
                          save.date, res_path = "results/shp_apc/", rerun = FALSE, compile_dir = NULL, refresh = 100){
  if(!(method %in% c("projection", "conditioning", "unconstrained"))) stop(paste("Unknown method:", method))
  if(!(model %in% c("full", "noage", "noperiod", "nocohort"))) stop(paste("Unknown model:", model))
  if(method == "unconstrained" && model == "full") stop("unconstrained + full (3 plain GPs, no linear terms) is not identified: not run")
  if(!(shp_var %in% colnames(p_df))) stop(paste("Unknown variable:", shp_var))
  # straight-line terms a1, a2 exist in every model except "unconstrained" (GPs only)
  slopes = if(method == "unconstrained") character(0) else c("a1", "a2")
  # GPs in the model (1) or switched off (0)
  use_gp = switch(model, full = c(1, 1, 1), noage = c(0, 1, 1), noperiod = c(1, 0, 1), nocohort = c(1, 1, 0))

  res_dir = paste0(code_root_path, res_path)
  dir.create(res_dir, showWarnings = FALSE, recursive = TRUE)
  file_out = paste0(res_dir, save.date, "_shp_apc_", shp_var, "_ell", ell_med, "_", method, "_", model, "_n", n_women_max, "_M", M, ".RDS")
  if(file.exists(file_out) && !rerun){
    message("result exists, not fitted again: ", file_out)
    return(invisible(file_out))
  }

  ##########################################
  #Data: women in age_range at the interview that answered the item
  dat = p_df %>%
    filter(sex == "woman", age %in% age_range, !is.na(.data[[shp_var]])) %>%
    dplyr::transmute(idpers = as.character(idpers), y = as.numeric(.data[[shp_var]]),
                     age = as.numeric(age), yr = as.numeric(year), cohort = yr - age) %>%
    filter(is.finite(y))
  set.seed(seed)
  keep = sample(unique(dat$idpers), min(n_women_max, n_distinct(dat$idpers)))
  dat = dat %>% filter(idpers %in% keep)
  message(shp_var, ", ", method, ", ", model, ", ell_med ", ell_med, ": ", nrow(dat), " answers from ", n_distinct(dat$idpers), " women")

  # distinct values of each variable scaled to [-0.5, 0.5] (the HSGP basis is built inside Stan), number of answers at each value,
  # and the yearly grid without gaps (same scaling) on which the effects are predicted
  grids = lapply(list(age = dat$age, yr = dat$yr, cohort = dat$cohort), function(x){
    ug = sort(unique(x)); ng = seq(min(ug), max(ug), by = 1)
    list(x = (ug - mean(range(ug))) / diff(range(ug)), idx = match(x, ug), ug = ug, cnt = as.vector(table(x)),
         ng = ng, x_new = (ng - mean(range(ug))) / diff(range(ug)))
  })
  stan_data = list(
    N = nrow(dat), W = n_distinct(dat$idpers), y = dat$y, woman = match(dat$idpers, unique(dat$idpers)),
    age_c = dat$age - mean(dat$age), yr_c = dat$yr - mean(dat$yr),
    M = M, G_age = length(grids$age$ug), G_yr = length(grids$yr$ug), G_coh = length(grids$cohort$ug),
    x_age = grids$age$x, x_yr = grids$yr$x, x_coh = grids$cohort$x,
    cnt_age = grids$age$cnt, cnt_yr = grids$yr$cnt, cnt_coh = grids$cohort$cnt, c_boundary = c_boundary,
    K_age = length(grids$age$ng), K_yr = length(grids$yr$ng), K_coh = length(grids$cohort$ng),
    x_new_age = grids$age$x_new, x_new_yr = grids$yr$x_new, x_new_coh = grids$cohort$x_new,
    age_new_c = grids$age$ng - mean(dat$age), yr_new_c = grids$yr$ng - mean(dat$yr),
    idx_age = grids$age$idx, idx_yr = grids$yr$idx, idx_coh = grids$cohort$idx,
    age_g_c = grids$age$ug - mean(dat$age), yr_g_c = grids$yr$ug - mean(dat$yr),
    y_mean = mean(dat$y), ell_med = ell_med, alpha_sd = alpha_sd, ell_sd = ell_sd,
    use_age = use_gp[1], use_yr = use_gp[2], use_coh = use_gp[3])

  ##########################################
  #Run model
  stan_file = switch(method, projection = "stan/apc_gp_constrained.stan", conditioning = "stan/apc_gp_conditioned.stan",
                     unconstrained = "stan/apc_gp_unconstrained.stan")
  mod = cmdstan_model(paste0(code_root_path, stan_file), dir = compile_dir)
  fit = mod$sample(data = stan_data, chains = chains, parallel_chains = chains,
                   iter_warmup = iter_warmup, iter_sampling = iter_sampling,
                   adapt_delta = adapt_delta, max_treedepth = max_treedepth, refresh = refresh, seed = seed)

  ##########################################
  #Diagnostics
  ds = fit$diagnostic_summary(quiet = TRUE)
  sm = fit$summary()
  diag_df = data.frame(var = shp_var, ell_med = ell_med, method = method, ell_sd = ell_sd, n_women = n_distinct(dat$idpers), n_obs = nrow(dat), M = M, n_women_max = n_women_max,
                       n_divergent = sum(ds$num_divergent), n_treedepth = sum(ds$num_max_treedepth),
                       max_rhat = max(sm$rhat, na.rm = TRUE), min_ess_bulk = min(sm$ess_bulk, na.rm = TRUE))
  # log-likelihood of the data (summed over answers) at each posterior draw, random intercepts integrated out
  ll_marginal = as.vector(posterior::as_draws_matrix(fit$draws("ll_marginal")))
  diag_df$model = model
  diag_df$ll_marginal_mean = mean(ll_marginal); diag_df$ll_marginal_sd = sd(ll_marginal); diag_df$ll_marginal_max = max(ll_marginal)

  # per-woman marginal log-likelihood, to compute WAIC afterwards without refitting:
  # one value per woman and posterior draw; every 4th iteration of each chain is kept
  arr = fit$draws("ll_woman", format = "draws_array")                 # iteration x chain x woman
  it_keep = seq(1, dim(arr)[1], by = 4)
  ll_woman = matrix(NA_real_, length(it_keep) * dim(arr)[2], dim(arr)[3])
  for(ch in 1:dim(arr)[2]) ll_woman[(ch - 1) * length(it_keep) + seq_along(it_keep), ] = arr[it_keep, ch, ]
  ll_woman = round(ll_woman, 4)
  ll_woman_chain = rep(1:dim(arr)[2], each = length(it_keep))          # chain of each retained draw
  woman_id = unique(dat$idpers)                                         # woman of each column
  rm(arr)

  # all draws of all parameters, except the two big per-woman blocks (z_u and ll_woman); columns .chain .iteration .draw identify the draw
  vars_keep = setdiff(fit$metadata()$stan_variables, c("z_u", "ll_woman"))
  draws = as.data.frame(posterior::as_draws_df(fit$draws(vars_keep)))
  main_par = c("a0", slopes, "alpha_age", "alpha_yr", "alpha_coh", "ell_age", "ell_yr", "ell_coh", "sd_u", "sigma", "ll_marginal")
  par_df = as.data.frame(fit$summary(main_par))
  print(diag_df)
  print(par_df)

  ##########################################
  #Curves of the three effects: posterior median and 95% credible interval, at the values present in the data and on the yearly grids
  effect_label = c(age = "Age (years)", yr = "Period (calendar year)", coh = "Cohort (birth year)")
  x_data = list(age = grids$age$ug, yr = grids$yr$ug, coh = grids$cohort$ug)
  x_grid = list(age = grids$age$ng, yr = grids$yr$ng, coh = grids$cohort$ng)
  summ_effects = function(prefix, suffix, x){
    dm = posterior::as_draws_matrix(fit$draws(paste0(prefix, "_", names(effect_label), suffix)))
    bind_rows(lapply(names(effect_label), function(e){
      m = dm[, grep(paste0("^", prefix, "_", e, suffix, "\\["), colnames(dm)), drop = FALSE]
      data.frame(effect = effect_label[[e]], x = x[[e]], est = apply(m, 2, median), lwb = apply(m, 2, quantile, 0.025), upb = apply(m, 2, quantile, 0.975))
    }))
  }
  net_effect = summ_effects("net", "", x_data)        # at the values in the data: straight line + GP (the cohort has no straight line in the model)
  curve_effect = summ_effects("f", "", x_data)        # GP only
  net_grid = summ_effects("net", "_new", x_grid)      # yearly grid: straight line + GP
  curve_grid = summ_effects("f", "_new", x_grid)      # yearly grid: GP only
  int_grid = summ_effects("int", "_new", x_grid)      # yearly grid: intercept + straight line + GP
  rownames(net_effect) = NULL; rownames(curve_effect) = NULL

  ##########################################
  #Save
  res = list(diagnostic = diag_df,                      # settings (var, ell_med, method, model, ...) + sampler diagnostics + ll summary
             draws = draws,                             # all draws of all parameters except z_u and ll_woman
             net_effect = net_effect, curve_effect = curve_effect,   # at the values present in the data
             net_grid = net_grid, curve_grid = curve_grid, int_grid = int_grid,   # yearly grids: net effect, GP only, net effect + intercept
             parameters = par_df,                       # summary of the main parameters (incl. ll_marginal)
             ll_woman = ll_woman, ll_woman_chain = ll_woman_chain, woman_id = woman_id,
             x = list(age = grids$age$ug, yr = grids$yr$ug, cohort = grids$cohort$ug),
             x_grid = list(age = grids$age$ng, yr = grids$yr$ng, cohort = grids$cohort$ng),
             x_mean = list(age = mean(dat$age), yr = mean(dat$yr)))
  saveRDS(res, file_out)
  message("saved: ", file_out)
  invisible(file_out)
}
