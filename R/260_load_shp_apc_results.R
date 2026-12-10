################################################################################
# SHP attitudes: load the results saved by fit_shp_apc_gp() for the analyses of specs (get_shp_apc_specs())
# Returns a list:
#   diag: one row per fit with the diagnostics (divergences, max treedepth hits, max Rhat, min ESS) and ok = no divergence and max Rhat <= 1.05
#   res : list of the fits (named "var method model ell_med"): curves on the yearly grids (net_grid, curve_grid, int_grid), parameters,
#         per-woman WAIC terms (elpd_i, p_i) computed from the marginal log-likelihood, and the draws of a0, a1, a2 and of the GPs on the yearly grids
# save.date: date of the run (NULL: the latest file of each analysis)
################################################################################
load_shp_apc_results = function(specs, res_path = "results/shp_apc/", save.date = NULL, n_women_max = Inf, M = 24){
  res_dir = paste0(code_root_path, res_path)
  key = paste(specs$var, specs$method, specs$model, specs$ell_med)
  files = sapply(seq_len(nrow(specs)), function(i){
    pat = paste0(ifelse(is.null(save.date), "", paste0("^", save.date)), "_?shp_apc_", specs$var[i], "_ell", specs$ell_med[i], "_", specs$method[i], "_", specs$model[i],
                 "_n", n_women_max, "_M", M, "\\.RDS$")
    f = sort(list.files(res_dir, pattern = pat, full.names = TRUE))
    if(length(f) == 0) NA_character_ else f[length(f)]
  })
  if(any(is.na(files))) stop(sum(is.na(files)), " result file(s) missing in ", res_dir, ", rows of specs: ", paste(which(is.na(files)), collapse = ", "),
                             " (e.g. ", paste(head(key[is.na(files)], 3), collapse = " | "), ")")

  res = setNames(lapply(files, function(f){
    r = readRDS(f)
    ll = r$ll_woman                                    # WAIC by woman from the marginal log-likelihood (draws x women)
    mx = apply(ll, 2, max)
    lppd = log(colMeans(exp(sweep(ll, 2, mx)))) + mx
    p = apply(ll, 2, var)
    keep = grep("^(a0|a1|a2|f_age_new|f_yr_new|f_coh_new)(\\[|$)", colnames(r$draws))
    list(diagnostic = r$diagnostic, parameters = r$parameters,
         net_grid = r$net_grid, curve_grid = r$curve_grid, int_grid = r$int_grid,
         x_grid = r$x_grid, x_mean = r$x_mean, draws = r$draws[, keep, drop = FALSE],
         elpd_i = lppd - p, p_i = p)
  }), key)

  diag = bind_rows(lapply(res, function(r) r$diagnostic[, c("var", "method", "model", "ell_med", "n_women", "n_obs", "n_divergent", "n_treedepth", "max_rhat", "min_ess_bulk")])) %>%
    dplyr::mutate(ok = n_divergent == 0 & max_rhat <= 1.05)
  rownames(diag) = NULL
  list(diag = diag, res = res)
}
