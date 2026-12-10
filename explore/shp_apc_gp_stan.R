# SHP age / period / cohort GP models: load the cluster results (cluster/estimate_trend_shp_apc.R), compare and plot them.
# Run locally from the project folder.
source("R/000_setup.R")

# ---- settings ----
res_dir <- "results/shp_apc"   # folder with the cluster result files
n_tag <- "Inf"                 # n_women_max used in the cluster run (Inf = all women)
M <- 24
ell_levels <- c(0.1, 0.3, 0.6)
ell_mid <- 0.3
out_dir <- "explore/shp_apc_gp_out"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
options(width = 200)

vars <- c(pd80 = "Total number of children wanted", pd91 = "Job preserves independence",
          pd92 = "Child suffers with working mother", pp20 = "Women penalized in Switzerland",
          pp21 = "Personally penalized vs opposite sex", pp22 = "Favours more steps to promote women")
effects <- c("Age (years)", "Period (calendar year)", "Cohort (birth year)")

# ---- the fits needed: 1) unconstrained GPs (reduced models), 2) linear terms + GPs without straight line ----
specs <- rbind(
  expand.grid(var = names(vars), method = "unconstrained", model = c("noage", "noperiod", "nocohort"), ell_med = ell_mid, stringsAsFactors = FALSE),
  expand.grid(var = names(vars), method = "projection", model = "full", ell_med = ell_levels, stringsAsFactors = FALSE),
  expand.grid(var = names(vars), method = "conditioning", model = "full", ell_med = ell_levels, stringsAsFactors = FALSE))
specs$key <- paste(specs$var, specs$method, specs$model, specs$ell_med)

# ---- check that the cluster results exist ----
files <- sapply(seq_len(nrow(specs)), function(i){   # latest file of each spec (the file name starts with the run date)
  pat <- paste0("_shp_apc_", specs$var[i], "_ell", specs$ell_med[i], "_", specs$method[i], "_", specs$model[i], "_n", n_tag, "_M", M, "\\.RDS$")
  f <- sort(list.files(res_dir, pattern = pat, full.names = TRUE))
  if(length(f) == 0) NA_character_ else f[length(f)]
})
if(any(is.na(files))){
  miss <- specs[is.na(files), ]
  par_lines <- readLines("cluster/parameters_shp_apc.txt")
  idx <- match(paste(miss$var, miss$ell_med, miss$method, miss$model), par_lines)
  stop(nrow(miss), " result file(s) missing in ", res_dir, ", e.g. ", paste(head(miss$key, 3), collapse = " | "),
       "\nRun them on the cluster: sbatch --array=", paste(idx[!is.na(idx)], collapse = ","), " estimate_trend_shp_apc.job")
}

# ---- load the results (only what the comparisons need is kept) ----
waic_pointwise <- function(ll){   # WAIC by woman from the marginal log-likelihood (draws x women)
  mx <- apply(ll, 2, max)
  lppd <- log(colMeans(exp(sweep(ll, 2, mx)))) + mx
  p <- apply(ll, 2, var)
  list(elpd_i = lppd - p, p_i = p)
}
# total effect (straight line + GP) on the yearly grids, for given slopes (per year of age, calendar year, birth year); slopes are vectors over the draws
conv_labels <- c("age + period", "age + cohort", "period + cohort")
net_from_slopes <- function(r, sl){
  dr <- r$draws
  xmean <- list(age = r$x_mean$age, yr = r$x_mean$yr, coh = r$x_mean$yr - r$x_mean$age)
  one <- function(name, slope, x, mean_x, effect){
    m <- as.matrix(dr[, grep(paste0("^", name, "\\["), colnames(dr)), drop = FALSE]) + outer(slope, x - mean_x)
    data.frame(effect = effect, x = x, est = apply(m, 2, median), lwb = apply(m, 2, quantile, 0.025), upb = apply(m, 2, quantile, 0.975))
  }
  rbind(one("f_age_new", sl$age, r$x_grid$age, xmean$age, effects[1]), one("f_yr_new", sl$yr, r$x_grid$yr, xmean$yr, effects[2]),
        one("f_coh_new", sl$coh, r$x_grid$cohort, xmean$coh, effects[3]))
}
# the three conventions: the straight line is carried by two of the three variables (the third one gets no slope)
net_by_convention <- function(r){
  a1 <- r$draws$a1; a2 <- r$draws$a2
  slopes <- list(list(age = a1, yr = a2, coh = 0 * a1),
                 list(age = a1 + a2, yr = 0 * a1, coh = a2),
                 list(age = 0 * a1, yr = a1 + a2, coh = -a1))
  bind_rows(lapply(seq_along(slopes), function(i) cbind(conv_label = conv_labels[i], net_from_slopes(r, slopes[[i]]))))
}
# the decomposition with the smallest sum of absolute slopes |age| + |period| + |cohort|: cohort slope g, age = a1 + g, period = a2 - g
# the minimum is at the median of the three break points (-a1, a2, 0), draw by draw
net_min_l1 <- function(r){
  a1 <- r$draws$a1; a2 <- r$draws$a2; g <- pmax(pmin(-a1, a2), pmin(pmax(-a1, a2), 0))
  net_from_slopes(r, list(age = a1 + g, yr = a2 - g, coh = g))
}
read_result <- function(f){
  r <- readRDS(f); d <- r$diagnostic; pr <- r$parameters
  w <- waic_pointwise(r$ll_woman)
  net_conv <- if(d$method == "conditioning") net_by_convention(r) else NULL
  net_min <- if(d$method == "conditioning") net_min_l1(r) else NULL
  list(net = r$net_grid, curv = r$curve_grid, net_conv = net_conv, net_min = net_min, elpd_i = w$elpd_i, p_i = w$p_i,
       diag = data.frame(var = d$var, method = d$method, model = d$model, ell_med = d$ell_med,
                         n_women = d$n_women, n_obs = d$n_obs, n_divergent = d$n_divergent,
                         max_rhat = max(pr$rhat, na.rm = TRUE), min_ess = min(pr$ess_bulk, na.rm = TRUE),
                         ll_marginal = d$ll_marginal_mean, elpd_waic = sum(w$elpd_i), p_waic = sum(w$p_i)))
}
res <- setNames(lapply(files, read_result), specs$key)
message(length(res), " results loaded from ", res_dir)

# ---- 0) diagnostics of ALL the cluster fits found in res_dir (latest run of each configuration) ----
all_files <- list.files(res_dir, pattern = paste0("_n", n_tag, "_M", M, "\\.RDS$"), full.names = TRUE)
all_files <- sort(all_files)[!duplicated(sub("^.*/[0-9]+_", "", sort(all_files)), fromLast = TRUE)]
diag_all <- bind_rows(lapply(all_files, function(f){
  d <- readRDS(f)$diagnostic
  data.frame(var = d$var, method = d$method, model = d$model, ell_med = d$ell_med, n_women = d$n_women, n_obs = d$n_obs,
             n_divergent = d$n_divergent, n_treedepth = d$n_treedepth, max_rhat = d$max_rhat, min_ess_bulk = d$min_ess_bulk)
})) %>% arrange(method, var, model, ell_med) %>% mutate(ok = n_divergent == 0 & max_rhat <= 1.05)
write.csv(diag_all, file.path(out_dir, "table_0_diagnostics.csv"), row.names = FALSE)
cat("\n0) diagnostics of all fits (max_rhat and min_ess_bulk over all saved variables; ok = no divergence and max_rhat <= 1.05)\n")
print(diag_all %>% mutate(across(where(is.numeric), ~ round(.x, 3))) %>% as.data.frame(), row.names = FALSE)
cat(sum(diag_all$ok), "of", nrow(diag_all), "fits ok\n")

# ---- plots and tables ----
compare_waic <- function(fits, labels){   # WAIC differences vs the best fit of one question (same women)
  d <- bind_rows(lapply(seq_along(fits), function(i) cbind(label = labels[i], fits[[i]]$diag)))
  best <- which.max(d$elpd_waic)
  W <- length(fits[[1]]$elpd_i)
  d$d_elpd <- d$elpd_waic - d$elpd_waic[best]
  d$se_d_elpd <- sapply(seq_along(fits), function(i) if(i == best) NA_real_ else sqrt(W * var(fits[[i]]$elpd_i - fits[[best]]$elpd_i)))
  d$d_ll <- d$ll_marginal - d$ll_marginal[best]
  d
}
plot_grid <- function(df, colour, colour_lab, ylab){
  df$variable <- factor(df$var, names(vars), vars); df$effect <- factor(df$effect, effects)
  ggplot(df, aes(x, est, colour = .data[[colour]], fill = .data[[colour]])) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
    geom_ribbon(aes(ymin = lwb, ymax = upb), alpha = 0.15, colour = NA) +
    geom_line() +
    facet_grid(variable ~ effect, scales = "free", labeller = labeller(variable = label_wrap_gen(22))) +
    labs(x = NULL, y = ylab, colour = colour_lab, fill = colour_lab) +
    theme_bw() + theme(legend.position = "bottom")
}

# 1) unconstrained GPs: the three reduced models, two curves per effect
model_lab <- c(noage = "period + cohort", noperiod = "age + cohort", nocohort = "age + period")
present <- list(noage = effects[2:3], noperiod = effects[c(1, 3)], nocohort = effects[1:2])
res1 <- res[specs$key[specs$method == "unconstrained"]]
net1 <- bind_rows(lapply(res1, function(r) cbind(r$diag[, c("var", "method", "model", "ell_med")], r$net))) %>% filter(mapply(function(e, m) e %in% present[[m]], effect, model)) %>%
  mutate(model_label = model_lab[model])
p_1 <- plot_grid(net1, "model_label", "Model with", "Effect on the answer (centred), median and 95% CrI")
print(p_1)
ggsave(file.path(out_dir, "plot_1_unconstrained_effects.png"), p_1, width = 11, height = 10, dpi = 150, bg = "white")
cmp1 <- bind_rows(lapply(names(vars), function(v)
  compare_waic(res[paste(v, "unconstrained", names(model_lab), ell_mid)], model_lab[names(model_lab)])))
write.csv(cmp1, file.path(out_dir, "table_1_unconstrained_waic.csv"), row.names = FALSE)
cat("\n1) unconstrained models: WAIC by woman (d_elpd vs best model of the question; d_ll = marginal log-likelihood difference)\n")
print(cmp1 %>% dplyr::select(var, label, n_divergent, max_rhat, min_ess, ll_marginal, elpd_waic, p_waic, d_elpd, se_d_elpd, d_ll) %>%
        mutate(across(where(is.numeric), ~ round(.x, 2))) %>% as.data.frame(), row.names = FALSE)

# 2) linear terms + GPs: total effect and GP effect only, by method (middle lengthscale) and by lengthscale (projection)
res2 <- res[specs$key[specs$method != "unconstrained"]]
net2 <- bind_rows(lapply(res2, function(r) cbind(r$diag[, c("var", "method", "model", "ell_med")], r$net)))
curv2 <- bind_rows(lapply(res2, function(r) cbind(r$diag[, c("var", "method", "model", "ell_med")], r$curv)))
p_2a <- plot_grid(net2 %>% filter(ell_med == ell_mid) %>% mutate(method_label = method), "method_label", "Method", "Total effect (straight line + GP), median and 95% CrI")
p_2b <- plot_grid(curv2 %>% filter(ell_med == ell_mid) %>% mutate(method_label = method), "method_label", "Method", "GP effect only, median and 95% CrI")
p_2c <- plot_grid(net2 %>% filter(method == "conditioning") %>% mutate(ell_label = factor(ell_med)), "ell_label", "Lengthscale prior", "Total effect (straight line + GP), median and 95% CrI")
p_2d <- plot_grid(curv2 %>% filter(method == "conditioning") %>% mutate(ell_label = factor(ell_med)), "ell_label", "Lengthscale prior", "GP effect only, median and 95% CrI")
cond <- res[specs$key[specs$method == "conditioning" & specs$ell_med == ell_mid]]
net_conv <- bind_rows(lapply(cond, function(r) cbind(r$diag[, c("var", "method", "model", "ell_med")], r$net_conv)))
curv_conv <- bind_rows(lapply(conv_labels, function(l) cbind(conv_label = l, curv2 %>% filter(method == "conditioning", ell_med == ell_mid))))
net_conv$conv_label <- factor(net_conv$conv_label, conv_labels); curv_conv$conv_label <- factor(curv_conv$conv_label, conv_labels)
p_2e <- plot_grid(net_conv, "conv_label", "Linear effect on", "Total effect (straight line + GP), median and 95% CrI")
p_2f <- plot_grid(curv_conv, "conv_label", "Linear effect on", "GP effect only, median and 95% CrI")
# three approaches side by side, for each question: 1. best two-effect model (highest WAIC in table 1), 2. full model with the straight line
# carried by the same two variables as the best model, 3. full model with the smallest sum of absolute slopes
best <- cmp1 %>% group_by(var) %>% slice_max(elpd_waic, n = 1) %>% ungroup() %>% dplyr::select(var, best_label = label)
print(as.data.frame(best), row.names = FALSE)
net_min <- bind_rows(lapply(cond, function(r) cbind(r$diag[, c("var", "method", "model", "ell_med")], r$net_min)))
approach_lab <- c("1. best two-effect model", "2. full model, linear effect on the two variables of the best model", "3. full model, smallest sum of absolute slopes")
cols_keep <- c("var", "effect", "x", "est", "lwb", "upb")
net_app <- bind_rows(cbind(net1 %>% semi_join(best, by = c("var", "model_label" = "best_label")) %>% dplyr::select(all_of(cols_keep)), approach = approach_lab[1]),
                     cbind(net_conv %>% semi_join(best, by = c("var", "conv_label" = "best_label")) %>% dplyr::select(all_of(cols_keep)), approach = approach_lab[2]),
                     cbind(net_min %>% dplyr::select(all_of(cols_keep)), approach = approach_lab[3]))
net_app$approach <- factor(net_app$approach, approach_lab)
p_2g <- plot_grid(net_app, "approach", "Approach", "Total effect, median and 95% CrI")
for(p in c("p_2a", "p_2b", "p_2c", "p_2d", "p_2e", "p_2f", "p_2g")) print(get(p))
ggsave(file.path(out_dir, "plot_2a_total_by_method.png"), p_2a, width = 11, height = 10, dpi = 150, bg = "white")
ggsave(file.path(out_dir, "plot_2b_gp_by_method.png"), p_2b, width = 11, height = 10, dpi = 150, bg = "white")
ggsave(file.path(out_dir, "plot_2c_total_by_lengthscale.png"), p_2c, width = 11, height = 10, dpi = 150, bg = "white")
ggsave(file.path(out_dir, "plot_2d_gp_by_lengthscale.png"), p_2d, width = 11, height = 10, dpi = 150, bg = "white")
ggsave(file.path(out_dir, "plot_2e_total_by_convention.png"), p_2e, width = 11, height = 10, dpi = 150, bg = "white")
ggsave(file.path(out_dir, "plot_2f_gp_by_convention.png"), p_2f, width = 11, height = 10, dpi = 150, bg = "white")
ggsave(file.path(out_dir, "plot_2g_three_approaches.png"), p_2g, width = 11, height = 10, dpi = 150, bg = "white")
lab2 <- c(paste("projection, ell", ell_levels), paste("conditioning, ell", ell_mid))
cmp2 <- bind_rows(lapply(names(vars), function(v)
  compare_waic(res[c(paste(v, "projection full", ell_levels), paste(v, "conditioning full", ell_mid))], lab2)))
write.csv(cmp2, file.path(out_dir, "table_2_linear_gp_waic.csv"), row.names = FALSE)
cat("\n2) linear + GP models: WAIC by woman (d_elpd vs best fit of the question)\n")
print(cmp2 %>% dplyr::select(var, label, n_divergent, max_rhat, min_ess, ll_marginal, elpd_waic, p_waic, d_elpd, se_d_elpd, d_ll) %>%
        mutate(across(where(is.numeric), ~ round(.x, 2))) %>% as.data.frame(), row.names = FALSE)
message("plots and tables saved in ", out_dir)

