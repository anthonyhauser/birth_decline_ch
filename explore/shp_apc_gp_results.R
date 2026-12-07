################################################################################
# Read the cluster results (results/shp_apc/*.RDS) and assess / visualise them.
# Run from the project root (on the cluster or locally):  source("explore/shp_apc_gp_results.R")
# Optional, set BEFORE sourcing:  res_dir, pattern, out_dir
# Outputs (out_dir):
#   diagnostics_all.csv        sampler diagnostics of every fit (+ flags)
#   model_comparison.csv       log-likelihood and WAIC of every model, and differences vs the full model
#   plot_loglik_differences.png   log-likelihood of each reduced model minus the full model
#   plot_net_effect_<var>.png     net effects of age / period / cohort (full model), rows = method, colour = lengthscale
#   plot_curvature_<var>.png      curvature only (GP part)
################################################################################
suppressMessages({library(dplyr); library(tidyr); library(ggplot2)})
if(!exists("res_dir"))  res_dir  <- "results/shp_apc"
if(!exists("pattern"))  pattern  <- "_nInf_"
if(!exists("out_dir"))  out_dir  <- "explore/results_shp_apc"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

var_label <- c(pd80 = "Total number of children wanted", pp20 = "Women penalized in Switzerland",
               pp21 = "Personally penalized vs opposite sex", pp22 = "Favours more steps to promote women")

## ---- WAIC by woman from the saved per-woman log-likelihood (draws x women) ----
waic_by_woman <- function(ll){
  mx <- apply(ll, 2, max)
  lppd <- log(colMeans(exp(sweep(ll, 2, mx)))) + mx
  p <- apply(ll, 2, var)
  c(elpd_waic = sum(lppd - p), p_waic = sum(p))
}

## ---- read all files (one at a time: only the summaries are kept) ----
files <- list.files(res_dir, pattern = paste0(pattern, ".*RDS$"), full.names = TRUE)
if(length(files) == 0) stop("No result files found in ", res_dir, " with pattern ", pattern)
message(length(files), " result files")
diag_l <- list(); net_l <- list(); curv_l <- list()
for(f in files){
  r <- readRDS(f); d <- r$diagnostic
  w <- waic_by_woman(r$ll_woman)
  diag_l[[f]] <- cbind(d, elpd_waic = w[["elpd_waic"]], p_waic = w[["p_waic"]])
  tag <- d[, c("var", "method", "model", "ell_med")]
  net_l[[f]]  <- cbind(tag, r$net_effect)
  curv_l[[f]] <- cbind(tag, r$curve_effect)
  rm(r)
}
diag_df <- bind_rows(diag_l); net_df <- bind_rows(net_l); curv_df <- bind_rows(curv_l)

## ---- 1. diagnostics: which fits are fine? ----
diag_df <- diag_df %>% mutate(ok = n_divergent == 0 & max_rhat < 1.01 & min_ess_bulk > 400)
write.csv(diag_df %>% arrange(var, method, ell_med, model), file.path(out_dir, "diagnostics_all.csv"), row.names = FALSE)
cat("\nfits:", nrow(diag_df), "| all checks ok:", sum(diag_df$ok), "| with divergences:", sum(diag_df$n_divergent > 0),
    "| max Rhat > 1.01:", sum(diag_df$max_rhat > 1.01), "| min ESS < 400:", sum(diag_df$min_ess_bulk < 400), "\n")
print(diag_df %>% filter(!ok) %>% select(var, method, ell_med, model, n_divergent, n_treedepth, max_rhat, min_ess_bulk), n = 50)

## ---- 2. model comparison within (variable, method, lengthscale) ----
cmp <- diag_df %>%
  select(var, method, ell_med, model, ll_marginal_mean, ll_marginal_sd, elpd_waic, p_waic) %>%
  group_by(var, method, ell_med) %>%
  mutate(d_ll_vs_full   = ll_marginal_mean - ll_marginal_mean[model == "full"][1],
         d_elpd_vs_full = elpd_waic - elpd_waic[model == "full"][1]) %>%
  ungroup() %>% arrange(var, method, ell_med, model)
write.csv(cmp, file.path(out_dir, "model_comparison.csv"), row.names = FALSE)
cat("\nModel comparison (differences vs the full model; negative = the reduced model fits worse):\n")
print(cmp %>% filter(model != "full") %>%
        mutate(across(c(d_ll_vs_full, d_elpd_vs_full, p_waic), ~ round(.x, 1))) %>%
        select(var, method, ell_med, model, d_ll_vs_full, d_elpd_vs_full, p_waic), n = 200)

p_ll <- cmp %>% filter(model != "full", !is.na(d_ll_vs_full)) %>%
  mutate(var = factor(var, names(var_label), var_label), model = factor(model, c("noage", "noperiod", "nocohort")),
         ell = factor(ell_med)) %>%
  ggplot(aes(model, d_ll_vs_full, colour = ell, shape = method)) +
  geom_hline(yintercept = 0, colour = "grey50") +
  geom_point(size = 2.5, position = position_dodge(width = 0.5)) +
  facet_wrap(~var, scales = "free_y") +
  labs(x = "Model without ...", y = "Log-likelihood minus log-likelihood of the full model",
       colour = "Prior lengthscale", shape = "Method",
       caption = "Marginal log-likelihood (random intercepts integrated out), posterior mean. Below 0 = that effect's curvature improves the fit.") +
  theme_bw() + theme(legend.position = "bottom")
ggsave(file.path(out_dir, "plot_loglik_differences.png"), p_ll, width = 11, height = 7, dpi = 150, bg = "white")

## ---- 3. effect curves of the full model ----
lev <- c("Age (years)", "Period (calendar year)", "Cohort (birth year)")
plot_eff <- function(df, v, ylab){
  d <- df %>% filter(var == v, model == "full") %>%
    mutate(effect = factor(effect, lev), ell = factor(ell_med), method = factor(method))
  if(nrow(d) == 0) return(NULL)
  ggplot(d, aes(x, est, colour = ell, fill = ell)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
    geom_ribbon(aes(ymin = lwb, ymax = upb), alpha = 0.12, colour = NA) +
    geom_line() + facet_grid(method ~ effect, scales = "free_x") +
    labs(title = var_label[[v]], x = NULL, y = ylab, colour = "Prior lengthscale\n(fraction of range)",
         fill = "Prior lengthscale\n(fraction of range)") +
    theme_bw() + theme(legend.position = "bottom")
}
for(v in unique(net_df$var)){
  p1 <- plot_eff(net_df,  v, "Net effect (straight line + GP), median and 95% CrI")
  p2 <- plot_eff(curv_df, v, "Curvature only (GP part), median and 95% CrI")
  if(!is.null(p1)) ggsave(file.path(out_dir, paste0("plot_net_effect_", v, ".png")), p1, width = 11, height = 3 + 2 * n_distinct(net_df$method), dpi = 150, bg = "white")
  if(!is.null(p2)) ggsave(file.path(out_dir, paste0("plot_curvature_", v, ".png")), p2, width = 11, height = 3 + 2 * n_distinct(net_df$method), dpi = 150, bg = "white")
}
message("saved in ", out_dir)
