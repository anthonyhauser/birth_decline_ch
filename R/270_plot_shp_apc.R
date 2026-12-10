################################################################################
# SHP attitudes: figure comparing the three approaches to the age-period-cohort identification problem, for each item
#   1. best two-effect model (highest WAIC among the unconstrained models without age, without period, without cohort)
#   2. full model (conditioning) with the linear trend carried by the two variables of the best model (the third one has no slope)
#   3. full model (conditioning) with the smallest sum of the absolute values of the three slopes
# shp: result of load_shp_apc_results() with the unconstrained models (ell_unconstrained) and the conditioning full models (ell_full)
################################################################################

#Data of the figure: curves (posterior median and 95% credible interval) of the three approaches on the yearly grids
get_shp_apc_approaches = function(shp, vars, ell_unconstrained = 0.3, ell_full = 0.3){
  res = shp$res
  effect_label = c(age = "Age (years)", yr = "Period (calendar year)", coh = "Cohort (birth year)")
  model_label = c(noage = "period + cohort", noperiod = "age + cohort", nocohort = "age + period")
  present = list(noage = c("yr", "coh"), noperiod = c("age", "coh"), nocohort = c("age", "yr"))
  approach_label = c("1. best two-effect model", "2. full model, linear effect on the two variables of the best model", "3. full model, smallest sum of absolute slopes")

  # curves of the full model for given slopes (vectors over the draws; per year of age, calendar year and birth year): straight line + GP on the yearly grids
  net_from_slopes = function(r, sl){
    x_mean = list(age = r$x_mean$age, yr = r$x_mean$yr, coh = r$x_mean$yr - r$x_mean$age)
    x_grid = list(age = r$x_grid$age, yr = r$x_grid$yr, coh = r$x_grid$cohort)
    bind_rows(lapply(names(effect_label), function(e){
      m = as.matrix(r$draws[, grep(paste0("^f_", e, "_new\\["), colnames(r$draws)), drop = FALSE]) + outer(sl[[e]], x_grid[[e]] - x_mean[[e]])
      data.frame(effect = effect_label[[e]], x = x_grid[[e]], est = apply(m, 2, median), lwb = apply(m, 2, quantile, 0.025), upb = apply(m, 2, quantile, 0.975))
    }))
  }

  net_app = bind_rows(lapply(vars, function(v){
    # best model: highest WAIC (sum over women of elpd_i)
    keys = paste(v, "unconstrained", names(model_label), ell_unconstrained)
    best = names(model_label)[which.max(sapply(res[keys], function(r) sum(r$elpd_i)))]
    r1 = res[[paste(v, "unconstrained", best, ell_unconstrained)]]
    a1_curve = r1$net_grid %>% filter(effect %in% effect_label[present[[best]]])
    # full model
    r2 = res[[paste(v, "conditioning", "full", ell_full)]]
    a1 = r2$draws$a1; a2 = r2$draws$a2; zero = 0 * a1
    sl_best = switch(best, nocohort = list(age = a1, yr = a2, coh = zero),
                           noperiod = list(age = a1 + a2, yr = zero, coh = a2),
                           noage = list(age = zero, yr = a1 + a2, coh = -a1))
    g = pmax(pmin(-a1, a2), pmin(pmax(-a1, a2), 0))        # cohort slope minimising |age| + |period| + |cohort|: median of (-a1, a2, 0)
    sl_min = list(age = a1 + g, yr = a2 - g, coh = g)
    bind_rows(cbind(var = v, best_model = model_label[[best]], approach = approach_label[1], a1_curve[, c("effect", "x", "est", "lwb", "upb")]),
              cbind(var = v, best_model = model_label[[best]], approach = approach_label[2], net_from_slopes(r2, sl_best)),
              cbind(var = v, best_model = model_label[[best]], approach = approach_label[3], net_from_slopes(r2, sl_min)))
  }))
  net_app$approach = factor(net_app$approach, approach_label)
  net_app$effect = factor(net_app$effect, effect_label)
  rownames(net_app) = NULL
  net_app
}

#Figure: one row per item, one column per effect, colour = approach
plot_shp_apc_approaches = function(net_app, var_labels){
  net_app$variable = factor(net_app$var, names(var_labels), var_labels)
  # approaches 2 and 3 are identical when the age and period slopes have the same sign (cohort slope 0 in both): different line types keep both visible
  ggplot(net_app, aes(x, est, colour = approach, fill = approach, linetype = approach)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
    geom_ribbon(aes(ymin = lwb, ymax = upb), alpha = 0.15, colour = NA) +
    geom_line(linewidth = 0.8) +
    scale_linetype_manual(values = c("solid", "dashed", "dotted")) +
    facet_grid(variable ~ effect, scales = "free", labeller = labeller(variable = label_wrap_gen(22))) +
    scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73")) +
    scale_fill_manual(values = c("#0072B2", "#D55E00", "#009E73")) +
    labs(x = NULL, y = "Total effect on the answer, median and 95% CrI", colour = NULL, fill = NULL, linetype = NULL) +
    guides(colour = guide_legend(nrow = 3), fill = guide_legend(nrow = 3), linetype = guide_legend(nrow = 3)) +
    theme_bw() + theme(legend.position = "bottom")
}
