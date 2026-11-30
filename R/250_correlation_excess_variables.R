# Correlation between municipality-level variables and the relative excess/deficit of births,
# computed IN EACH POSTERIOR DRAW and then summarised (posterior median and credible interval).
#
# For each posterior draw:
#   relative excess of municipality m = sum(n_exc) / sum(n_pred) over year_range
# then, for each variable x:
#   unadjusted (weighted) correlation of x with the relative excess across municipalities
#   partial correlation, adjusted for one variable (population density or population size),
#   either continuous or by decile group.
#
# Arguments
#   save.date, mod_name, seed_id, res_path, use.p_childless : which draws are loaded, i.e.
#       paste0(res_path, save.date, "_", mod_name, ifelse(use.p_childless, "_childless", ""),
#              "_seedid", seed_id, "_excess_birth_year_mun_draw_df.RDS")
#       (main analysis 2025: mod_name = "mod8_2025", res_path = "results/2025/")
#   pop_mun_df, pop_dens_df, sep_df3, childcare_institutions_df, vote_mun_df : municipality data
#       (as for excess_by_ntiles)
#   year_range : period over which the excess is summed; the weights (women 15-50) are those of
#       max(year_range), month 1
#   variables : variables whose correlation with the excess is computed
#   adjust_var : variable adjusted for in the partial correlation ("pop_dens_building" or "n_pop")
#   adjust_type : "continuous" or "decile" (adjustment for the decile group of adjust_var)
#   log_adjust : continuous adjustment on log10(adjust_var)
#   variable_in_deciles : TRUE to replace each variable by its decile group (the excess stays continuous)
#   n_groups : number of groups for the deciles
#   exclude_smallest_share : share of the smallest municipalities (by n_pop) left out (0 = none)
#   exclude_n_biggest : number of the biggest municipalities (by n_pop) left out (0 = none)
#   weighted : TRUE = municipalities weighted by n_pop (women 15-50), FALSE = equal weights
#   probs : quantiles of the credible interval
#   save : save the result in res_path
#
# Returns a data frame: variable, estimate (Unadjusted / Adjusted for ...), r (posterior median),
# lwb, upb (credible interval), n_mun and the settings used.

get_correlation_excess_variables = function(save.date, mod_name, seed_id,
                                            pop_mun_df, pop_dens_df, sep_df3,
                                            childcare_institutions_df, vote_mun_df,
                                            year_range = 2017:2025,
                                            use.p_childless = FALSE,
                                            variables = c("pop_dens_building", "prop_individual_houses",
                                                          "rel_empl_mean", "sep",
                                                          "votation_paternity_leave",
                                                          "votation_reduce_childcare_tax",
                                                          "votation_family_tax_education_support",
                                                          "votation_womens_suffrage"),
                                            adjust_var = "pop_dens_building",
                                            adjust_type = c("continuous", "decile"),
                                            log_adjust = FALSE,
                                            variable_in_deciles = FALSE,
                                            n_groups = 10,
                                            exclude_smallest_share = 0,
                                            exclude_n_biggest = 0,
                                            weighted = TRUE,
                                            probs = c(0.025, 0.975),
                                            res_path = "results/2025/",
                                            save = TRUE){
  adjust_type = match.arg(adjust_type)

  #1) posterior draws of the relative excess by municipality (municipalities x draws)
  excess_birth_year_mun_draw_df = readRDS(paste0(res_path, save.date, "_", mod_name,
                                                 ifelse(use.p_childless, "_childless", ""),
                                                 "_seedid", seed_id, "_excess_birth_year_mun_draw_df.RDS"))
  rel_draws = excess_birth_year_mun_draw_df %>%
    filter(year %in% year_range) %>%
    group_by(mun_id, draw) %>%
    dplyr::summarise(rel_exc = sum(n_exc) / sum(n_pred), .groups = "drop") %>%
    pivot_wider(id_cols = mun_id, names_from = draw, values_from = rel_exc)
  Y = as.matrix(rel_draws[, -1])

  #2) municipality variables, in the same order as the rows of Y
  d = data.frame(mun_id = rel_draws$mun_id) %>%
    left_join(pop_mun_df %>% filter(year == max(year_range), month == 1) %>%
                group_by(mun_id) %>% dplyr::summarise(n_pop = sum(n), .groups = "drop"), by = "mun_id") %>%
    left_join(pop_dens_df %>% pivot_wider(id_cols = mun_id, names_from = "variable", values_from = "value"),
              by = "mun_id") %>%
    left_join(sep_df3 %>% dplyr::select(mun_id, sep = ssep3_d_mean), by = "mun_id") %>%
    left_join(childcare_institutions_df %>% dplyr::select(mun_id, rel_empl_mean), by = "mun_id") %>%
    left_join(vote_mun_df %>%
                dplyr::mutate(vote_object = paste0("votation_", vote_object)) %>%
                group_by(mun_id, vote_object) %>%
                dplyr::summarise(yes_prop = sum(yes_prop * n_pop) / sum(n_pop), .groups = "drop") %>%
                pivot_wider(id_cols = mun_id, names_from = vote_object, values_from = yes_prop),
              by = "mun_id")

  #3) municipalities kept
  keep = is.finite(d$n_pop)
  if(exclude_smallest_share > 0){
    keep = keep & d$n_pop > quantile(d$n_pop[keep], exclude_smallest_share, names = FALSE)
  }
  if(exclude_n_biggest > 0){
    biggest = d$mun_id[keep][order(d$n_pop[keep], decreasing = TRUE)][seq_len(exclude_n_biggest)]
    keep = keep & !(d$mun_id %in% biggest)
  }
  d = d[keep, , drop = FALSE]
  Y = Y[keep, , drop = FALSE]
  w = if(weighted) d$n_pop else rep(1, nrow(d))

  #4) variable adjusted for
  z = d[[adjust_var]]
  if(adjust_type == "continuous"){
    if(log_adjust) z = log10(z)
  }else{
    z = factor(.decile_group(z, n_groups))
  }

  #5) correlation in each draw, then summarise over the draws
  qfun = function(x) c(r = median(x, na.rm = TRUE),
                       lwb = quantile(x, probs[1], na.rm = TRUE, names = FALSE),
                       upb = quantile(x, probs[2], na.rm = TRUE, names = FALSE))
  adj_label = paste0("Adjusted for ", adjust_var, ifelse(adjust_type == "decile", " (deciles)", ""))
  res = bind_rows(lapply(variables, function(v){
    x = d[[v]]
    if(variable_in_deciles) x = .decile_group(x, n_groups)
    cc = .cor_draws(x, z, w, Y)
    n_mun = sum(is.finite(x) & !is.na(z) & is.finite(w))
    bind_rows(data.frame(variable = v, estimate = "Unadjusted", t(qfun(cc$before)), n_mun = n_mun),
              data.frame(variable = v, estimate = adj_label, t(qfun(cc$after)), n_mun = n_mun))
  })) %>%
    dplyr::mutate(mod_name = mod_name, save.date = save.date, seed_id = seed_id,
                  use.p_childless = use.p_childless,
                  year_min = min(year_range), year_max = max(year_range),
                  adjust_var = adjust_var, adjust_type = adjust_type, log_adjust = log_adjust,
                  variable_in_deciles = variable_in_deciles,
                  exclude_smallest_share = exclude_smallest_share, exclude_n_biggest = exclude_n_biggest,
                  weighted = weighted, n_draw = ncol(Y))

  #6) save
  if(save){
    saveRDS(res, paste0(res_path, save.date, "_", mod_name, ifelse(use.p_childless, "_childless", ""),
                        "_seedid", seed_id, "_mun_correlation_", adjust_var, "_", adjust_type,
                        ifelse(variable_in_deciles, "_variabledeciles", ""),
                        "_excl", exclude_smallest_share, "smallest", exclude_n_biggest, "biggest",
                        ifelse(weighted, "", "_unweighted"), ".RDS"))
  }
  res
}


# decile group (1..n_groups) of x; ties stay together (fewer groups if many identical values)
.decile_group = function(x, n_groups = 10){
  ok = is.finite(x)
  br = unique(quantile(x[ok], probs = seq(0, 1, length.out = n_groups + 1), names = FALSE))
  out = rep(NA_integer_, length(x))
  if(length(br) >= 3) out[ok] = cut(x[ok], breaks = br, include.lowest = TRUE, labels = FALSE)
  out
}

# weighted correlation (before) and partial correlation given z (after) of ONE variable x with ALL draws
# (columns of Y) at once. z: numeric (linear adjustment) or factor (adjustment by group).
.cor_draws = function(x, z, w, Y){
  ok = is.finite(x) & !is.na(z) & is.finite(w) & rowSums(!is.finite(Y)) == 0
  x = x[ok]; z = z[ok]; w = w[ok]; Y = Y[ok, , drop = FALSE]
  if(length(unique(z)) < 2) return(list(before = rep(NA_real_, ncol(Y)), after = rep(NA_real_, ncol(Y))))
  w = w / sum(w)
  xc = x - sum(w * x)
  Yc = sweep(Y, 2, colSums(w * Y))
  before = colSums(w * xc * Yc) / sqrt(sum(w * xc^2) * colSums(w * Yc^2))
  if(is.factor(z)){
    z = droplevels(z)
    sw = as.vector(rowsum(w, z))
    idx = as.integer(z)
    rY = Y - (rowsum(w * Y, z) / sw)[idx, , drop = FALSE]          # residuals given the group (weighted means)
    rx = x - (as.vector(rowsum(w * x, z)) / sw)[idx]
  }else{
    zc = z - sum(w * z)
    b  = colSums(w * zc * Yc) / sum(w * zc^2)                       # weighted regression of each draw on z
    rY = Yc - outer(zc, b)
    rx = xc - (sum(w * zc * xc) / sum(w * zc^2)) * zc
  }
  after = colSums(w * rx * rY) / sqrt(sum(w * rx^2) * colSums(w * rY^2))
  list(before = before, after = after)
}
