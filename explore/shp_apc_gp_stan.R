# SHP age / period / cohort GP models: load the cluster results (cluster/estimate_trend_shp_apc.R), compare and plot them.
# Run from the project folder (on the cluster, where the results are, or locally after copying results/shp_apc).
suppressMessages({library(dplyr); library(tidyr); library(ggplot2)})

# ---- settings ----
res_dir <- "results/shp_apc"   # folder with the cluster result files
n_tag <- "Inf"                 # n_women_max used in the cluster run (Inf = all women)
M <- 24
ell_levels <- c(0.1, 0.3, 0.6)
ell_mid <- 0.3
out_dir <- "explore/shp_apc_gp_out"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
options(width = 200)

vars <- c(pd80 = "Total number of children wanted", pp20 = "Women penalized in Switzerland",
          pp21 = "Personally penalized vs opposite sex", pp22 = "Favours more steps to promote women")
effects <- c("Age (years)", "Period (calendar year)", "Cohort (birth year)")

# ---- the fits needed: 1) unconstrained GPs (reduced models), 2) linear terms + GPs without straight line ----
specs <- rbind(
  expand.grid(var = names(vars), method = "unconstrained", model = c("noage", "noperiod", "nocohort"), ell_med = ell_mid, stringsAsFactors = FALSE),
  expand.grid(var = names(vars), method = "projection", model = "full", ell_med = ell_levels, stringsAsFactors = FALSE),
  expand.grid(var = names(vars), method = "conditioning", model = "full", ell_med = ell_mid, stringsAsFactors = FALSE))
spec_key <- function(s) paste(s$var, s$method, s$model, s$ell_med)

# ---- results: a compact file (small, to copy to your computer) is built from the big cluster files ----
if(!exists("make_plots")) make_plots <- TRUE        # FALSE on the cluster: only build the compact file, no plots
if(!exists("rebuild_compact")) rebuild_compact <- FALSE
compact_file <- file.path(res_dir, "compact_results.RDS")

find_file <- function(s){   # latest file of a spec (the file name starts with the run date)
  pat <- paste0("_shp_apc_", s$var, "_ell", s$ell_med, "_", s$method, "_", s$model, "_n", n_tag, "_M", M, "\\.RDS$")
  f <- sort(list.files(res_dir, pattern = pat, full.names = TRUE))
  if(length(f) == 0) NA_character_ else f[length(f)]
}
waic_pointwise <- function(ll){   # WAIC by woman from the marginal log-likelihood (draws x women)
  mx <- apply(ll, 2, max)
  lppd <- log(colMeans(exp(sweep(ll, 2, mx)))) + mx
  p <- apply(ll, 2, var)
  list(elpd_i = lppd - p, p_i = p)
}
read_result <- function(f){   # keeps only what the comparisons and plots need
  r <- readRDS(f); d <- r$diagnostic; pr <- r$parameters
  w <- waic_pointwise(r$ll_woman)
  list(net = r$net_effect, curv = r$curve_effect, elpd_i = w$elpd_i, p_i = w$p_i,
       diag = data.frame(var = d$var, method = d$method, model = d$model, ell_med = d$ell_med,
                         n_women = d$n_women, n_obs = d$n_obs, n_divergent = d$n_divergent,
                         max_rhat = max(pr$rhat, na.rm = TRUE), min_ess = min(pr$ess_bulk, na.rm = TRUE),
                         ll_marginal = d$ll_marginal_mean, elpd_waic = sum(w$elpd_i), p_waic = sum(w$p_i)))
}

if(file.exists(compact_file) && !rebuild_compact){
  res <- readRDS(compact_file)
  absent <- setdiff(spec_key(specs), names(res))
  if(length(absent) > 0) stop(length(absent), " fit(s) not in ", compact_file, ", e.g. ", paste(head(absent, 3), collapse = " | "),
                              "\nRebuild it where the cluster files are: set rebuild_compact <- TRUE")
  message(length(res), " results loaded from ", compact_file)
} else {
  files <- sapply(seq_len(nrow(specs)), function(i) find_file(specs[i, ]))
  if(any(is.na(files))){
    miss <- specs[is.na(files), ]
    par_lines <- readLines("cluster/parameters_shp_apc.txt")
    idx <- match(paste(miss$var, miss$ell_med, miss$method, miss$model), par_lines)
    stop(nrow(miss), " cluster result file(s) missing in ", res_dir, ", e.g. ", paste(head(spec_key(miss), 3), collapse = " | "),
         "\nRun them on the cluster: sbatch --array=", paste(idx[!is.na(idx)], collapse = ","), " estimate_trend_shp_apc.job")
  }
  res <- setNames(lapply(files, read_result), spec_key(specs))
  saveRDS(res, compact_file)
  message(length(res), " cluster results read, compact file saved: ", compact_file)
}

if(make_plots){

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
save_plot <- function(p, name) ggsave(file.path(out_dir, name), p, width = 11, height = 10, dpi = 150, bg = "white")
collect <- function(res_list, what) bind_rows(lapply(res_list, function(r) cbind(r$diag[, c("var", "method", "model", "ell_med")], r[[what]])))
show_table <- function(d) print(d %>% select(var, label, n_divergent, max_rhat, min_ess, ll_marginal, elpd_waic, p_waic, d_elpd, se_d_elpd, d_ll) %>%
                                  mutate(across(where(is.numeric), ~ round(.x, 2))) %>% as.data.frame(), row.names = FALSE)

# 1) unconstrained GPs: the three reduced models, two curves per effect
model_lab <- c(noage = "period + cohort", noperiod = "age + cohort", nocohort = "age + period")
present <- list(noage = effects[2:3], noperiod = effects[c(1, 3)], nocohort = effects[1:2])
res1 <- res[spec_key(specs[specs$method == "unconstrained", ])]
net1 <- collect(res1, "net") %>% filter(mapply(function(e, m) e %in% present[[m]], effect, model)) %>%
  mutate(model_label = model_lab[model])
p_1 <- plot_grid(net1, "model_label", "Model with", "Effect on the answer (centred), median and 95% CrI")
print(p_1)
save_plot(p_1, "plot_1_unconstrained_effects.png")
cmp1 <- bind_rows(lapply(names(vars), function(v)
  compare_waic(res[paste(v, "unconstrained", names(model_lab), ell_mid)], model_lab[names(model_lab)])))
write.csv(cmp1, file.path(out_dir, "table_1_unconstrained_waic.csv"), row.names = FALSE)
cat("\n1) unconstrained models: WAIC by woman (d_elpd vs best model of the question; d_ll = marginal log-likelihood difference)\n")
show_table(cmp1)

# 2) linear terms + GPs: total effect and GP effect only, by method (middle lengthscale) and by lengthscale (projection)
res2 <- res[spec_key(specs[specs$method != "unconstrained", ])]
net2 <- collect(res2, "net"); curv2 <- collect(res2, "curv")
by_method <- function(d) d %>% filter(ell_med == ell_mid) %>% mutate(method_label = method)
by_ell <- function(d) d %>% filter(method == "projection") %>% mutate(ell_label = factor(ell_med))
p_2a <- plot_grid(by_method(net2), "method_label", "Method", "Total effect (straight line + GP), median and 95% CrI")
p_2b <- plot_grid(by_method(curv2), "method_label", "Method", "GP effect only, median and 95% CrI")
p_2c <- plot_grid(by_ell(net2), "ell_label", "Lengthscale prior", "Total effect (straight line + GP), median and 95% CrI")
p_2d <- plot_grid(by_ell(curv2), "ell_label", "Lengthscale prior", "GP effect only, median and 95% CrI")
print(p_2a); print(p_2b); print(p_2c); print(p_2d)
save_plot(p_2a, "plot_2a_total_by_method.png"); save_plot(p_2b, "plot_2b_gp_by_method.png")
save_plot(p_2c, "plot_2c_total_by_lengthscale.png"); save_plot(p_2d, "plot_2d_gp_by_lengthscale.png")
lab2 <- c(paste("projection, ell", ell_levels), paste("conditioning, ell", ell_mid))
cmp2 <- bind_rows(lapply(names(vars), function(v)
  compare_waic(res[c(paste(v, "projection full", ell_levels), paste(v, "conditioning full", ell_mid))], lab2)))
write.csv(cmp2, file.path(out_dir, "table_2_linear_gp_waic.csv"), row.names = FALSE)
cat("\n2) linear + GP models: WAIC by woman (d_elpd vs best fit of the question)\n")
show_table(cmp2)
message("plots and tables saved in ", out_dir)
}
