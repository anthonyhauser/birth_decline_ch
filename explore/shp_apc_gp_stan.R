################################################################################
# Age + period + cohort with 3 Gaussian processes WITHOUT straight-line part (plain Stan, cmdstanr)
# Outcome: SHP pd80 "Total number of children wanted", women 15-50 at the interview.
#
#   y = a0 + a1*age + a2*year + f_age(age) + f_yr(year) + f_coh(birth year) + u[woman] + e
#
# a1, a2 : straight-line trends (identified combinations: a1 = age slope - cohort slope,
#                                                         a2 = period slope + cohort slope)
# f_*    : GPs (HSGP, squared exponential) projected orthogonal to a constant and to a line,
#          so they only describe curvature. Model: stan/apc_gp_constrained.stan
#
# Quick try: 500 women, 8 basis functions per GP, 500 warmup + 500 sampling, 4 chains.
# Run from the project root:   source("explore/shp_apc_gp_stan.R")
# Switch (set BEFORE sourcing):  apc_sim <- TRUE  -> replace y by simulated data with KNOWN effects
#                                (to check that the model recovers them) -- default FALSE = real data
################################################################################
#
# RESULTS MODE (assess the cluster fits, results/shp_apc/*.RDS) -- same file, switch set BEFORE sourcing:
#   apc_results <- TRUE ; source("explore/shp_apc_gp_stan.R")
#   optional: res_dir, pattern, out_dir, rhat_max (1.05), ess_min (100)  (defaults: "results/shp_apc", "_nInf_", "explore/results_shp_apc")
#   writes diagnostics_all.csv, model_comparison.csv, plot_loglik_differences.png,
#   plot_net_effect_<var>.png, plot_curvature_<var>.png into out_dir.
################################################################################
if(!exists("apc_results")) apc_results <- FALSE

if(apc_results){
suppressMessages({library(dplyr); library(tidyr); library(ggplot2)})
if(!exists("res_dir"))  res_dir  <- "results/shp_apc"
if(!exists("pattern"))  pattern  <- "_nInf_"
if(!exists("out_dir"))  out_dir  <- "explore/results_shp_apc"
if(!exists("rhat_max")) rhat_max <- 1.05   # a fit is ok if the main parameters have Rhat below this (1.10 for initial results)
if(!exists("ess_min"))  ess_min  <- 100    # ... and bulk ESS above this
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
  # Rhat / ESS of the MAIN parameters only (a0, slopes, amplitudes, lengthscales, sd_u, sigma, ll_marginal)
  pr <- r$parameters
  key <- data.frame(key_max_rhat = if("rhat" %in% names(pr)) max(pr$rhat, na.rm = TRUE) else NA_real_,
                    key_min_ess  = if("ess_bulk" %in% names(pr)) min(pr$ess_bulk, na.rm = TRUE) else NA_real_,
                    key_worst    = if("rhat" %in% names(pr)) pr$variable[which.max(pr$rhat)] else NA_character_)
  diag_l[[f]] <- cbind(d, key, elpd_waic = w[["elpd_waic"]], p_waic = w[["p_waic"]])
  tag <- d[, c("var", "method", "model", "ell_med")]
  net_l[[f]]  <- cbind(tag, r$net_effect)
  curv_l[[f]] <- cbind(tag, r$curve_effect)
  rm(r)
}
diag_df <- bind_rows(diag_l); net_df <- bind_rows(net_l); curv_df <- bind_rows(curv_l)
# unconstrained + full (3 plain GPs, no linear terms) is not identified: ignore it if present
drop_ <- function(d) d %>% filter(!(method == "unconstrained" & model == "full"))
diag_df <- drop_(diag_df); net_df <- drop_(net_df); curv_df <- drop_(curv_df)

## ---- 1. diagnostics: which fits are fine? ----
# a fit is ok if there are no divergences and the MAIN parameters have Rhat < rhat_max and bulk ESS > ess_min
diag_df <- diag_df %>% mutate(ok = n_divergent == 0 & key_max_rhat < rhat_max & key_min_ess > ess_min)
write.csv(diag_df %>% arrange(var, method, ell_med, model), file.path(out_dir, "diagnostics_all.csv"), row.names = FALSE)
cat("\nfits:", nrow(diag_df), "| ok (main parameters):", sum(diag_df$ok), "| with divergences:", sum(diag_df$n_divergent > 0),
    "| main-parameter Rhat >", rhat_max, ":", sum(diag_df$key_max_rhat > rhat_max, na.rm = TRUE),
    "| main-parameter ESS <", ess_min, ":", sum(diag_df$key_min_ess < ess_min, na.rm = TRUE), "\n")
cat("Fits that are not ok (worst main parameter shown):\n")
print(as.data.frame(diag_df %>% filter(!ok) %>% arrange(desc(key_max_rhat)) %>%
        select(var, method, ell_med, model, n_divergent, key_max_rhat, key_min_ess, key_worst) %>%
        mutate(across(c(key_max_rhat, key_min_ess), ~ round(.x, 2)))), row.names = FALSE)

## ---- 2. model comparison within (variable, method, lengthscale) ----
cmp <- diag_df %>%
  select(var, method, ell_med, model, ll_marginal_mean, ll_marginal_sd, elpd_waic, p_waic) %>%
  group_by(var, method, ell_med) %>%
  mutate(d_ll_vs_full   = ll_marginal_mean - ll_marginal_mean[model == "full"][1],
         d_elpd_vs_full = elpd_waic - elpd_waic[model == "full"][1]) %>%
  mutate(d_ll_vs_best_reduced = ifelse(model == "full", NA_real_, ll_marginal_mean - max(ll_marginal_mean[model != "full"]))) %>%
  ungroup() %>% arrange(var, method, ell_med, model)
# the unconstrained method has no full model of its own: compare its reduced models with the PROJECTION full model
# of the same variable and lengthscale (same likelihood, so the marginal log-likelihoods are comparable)
ref <- cmp %>% filter(method == "projection", model == "full") %>%
  select(var, ell_med, ll_ref = ll_marginal_mean, elpd_ref = elpd_waic)
cmp <- cmp %>% left_join(ref, by = c("var", "ell_med")) %>%
  mutate(d_ll_vs_full   = ifelse(is.na(d_ll_vs_full)   & method == "unconstrained", ll_marginal_mean - ll_ref, d_ll_vs_full),
         d_elpd_vs_full = ifelse(is.na(d_elpd_vs_full) & method == "unconstrained", elpd_waic - elpd_ref, d_elpd_vs_full)) %>%
  select(-ll_ref, -elpd_ref)
write.csv(cmp, file.path(out_dir, "model_comparison.csv"), row.names = FALSE)
cat("\nModel comparison (differences vs the full model; negative = the reduced model fits worse).\n")
cat("For method unconstrained the reference is the projection full model of the same variable and lengthscale.\n")
print(as.data.frame(cmp %>% filter(model != "full") %>%
        mutate(across(c(d_ll_vs_full, d_ll_vs_best_reduced, d_elpd_vs_full, p_waic), ~ round(.x, 1))) %>%
        select(var, method, ell_med, model, d_ll_vs_full, d_ll_vs_best_reduced, d_elpd_vs_full, p_waic)), row.names = FALSE)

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
}

if(!apc_results){      # ---- single fit on a subsample (quick try / simulation check) ----
source("R/000_setup.R")
library(cmdstanr)
if(!exists("apc_sim")) apc_sim <- FALSE

## ---- settings ----------------------------------------------------------------
n_women_max <- 25000       # subsample of women
M           <- 8         # number of basis functions per GP
chains      <- 4; iter_warmup <- 500; iter_sampling <- 500
ell_med     <- 0.3       # prior median of the GP lengthscale, as a fraction of the range of the variable
alpha_sd    <- 1         # prior scale of the GP amplitudes (answers are on a 0-10 scale)
set.seed(1)

cands <- list.files("C:/TEMP/.cmdstan", pattern = "^cmdstan-[0-9.]+$", full.names = TRUE)
if(length(cands) == 0) stop("No CmdStan found in C:/TEMP/.cmdstan")
cmdstan_dir <- cands[order(numeric_version(sub("^cmdstan-", "", basename(cands))), decreasing = TRUE)[1]]
set_cmdstan_path(cmdstan_dir)
message("CmdStan used: ", cmdstan_dir, "  |  data: ", if(apc_sim) "SIMULATED" else "SHP pd80")

## ---- data --------------------------------------------------------------------
p_df <- readRDS(paste0(code_root_path, "savepoint/cleaned_shp_p_df.RDS"))
dat <- p_df %>%
  filter(sex == "woman", age >= 15, age <= 50, !is.na(pd80)) %>%
  dplyr::transmute(idpers = as.character(idpers), y = as.numeric(pd80),
                   age = as.numeric(age), yr = as.numeric(year), cohort = yr - age) %>%
  filter(is.finite(y))
keep <- sample(unique(dat$idpers), min(n_women_max, n_distinct(dat$idpers)))
dat  <- dat %>% filter(idpers %in% keep)
message(nrow(dat), " answers from ", n_distinct(dat$idpers), " women")

## true effects used when apc_sim = TRUE (all curves are plain functions of x)
true_f <- list(age    = function(x) 1.0 * exp(-((x - 30) / 8)^2),           # hump around age 30
               yr     = function(x) 0.4 * sin(2 * pi * (x - 2000) / 20),     # wave over calendar time
               cohort = function(x) -0.5 * ((x - 1975) / 20)^2)              # generations: U-shape
true_a <- c(a1 = -0.02, a2 = -0.01)
if(apc_sim){
  u <- rnorm(n_distinct(dat$idpers), 0, 1)[match(dat$idpers, unique(dat$idpers))]
  # the true curves are used WITHOUT their own straight line, so that true_a are exactly the
  # identified slopes a1, a2 of the model
  dtr <- function(f, x) as.vector(residuals(lm(f ~ x)))
  dat$y <- 5 + true_a["a1"] * (dat$age - mean(dat$age)) + true_a["a2"] * (dat$yr - mean(dat$yr)) +
    dtr(true_f$age(dat$age), dat$age) + dtr(true_f$yr(dat$yr), dat$yr) + dtr(true_f$cohort(dat$cohort), dat$cohort) +
    u + rnorm(nrow(dat), 0, 1)
}

## ---- basis of one GP, projected orthogonal to a constant and a straight line ------
# x scaled to a unit range; HSGP sine basis on [-L, L] with L = 1.25 * 0.5.
# Projection weighted by the number of observations at each distinct x, so that
#   sum_n f(x_n) = 0  and  sum_n x_n f(x_n) = 0  over the observed data.
make_basis <- function(x, M, c = 1.25){
  ug  <- sort(unique(x)); cnt <- as.vector(table(x))
  xs  <- (ug - mean(range(ug))) / diff(range(ug)); L <- c * 0.5
  Phi <- sapply(1:M, function(j) sqrt(1 / L) * sin(j * pi * (xs + L) / (2 * L)))
  A   <- cbind(1, xs); W <- diag(cnt)
  P   <- diag(length(ug)) - A %*% solve(t(A) %*% W %*% A) %*% t(A) %*% W
  list(Phi = P %*% Phi, lam = (1:M) * pi / (2 * L), idx = match(x, ug), ug = ug, cnt = cnt)
}
b_age <- make_basis(dat$age, M); b_yr <- make_basis(dat$yr, M); b_coh <- make_basis(dat$cohort, M)

stan_data <- list(
  N = nrow(dat), W = n_distinct(dat$idpers), y = dat$y,
  woman = match(dat$idpers, unique(dat$idpers)),
  age_c = dat$age - mean(dat$age), yr_c = dat$yr - mean(dat$yr),
  M = M, G_age = length(b_age$ug), G_yr = length(b_yr$ug), G_coh = length(b_coh$ug),
  Phi_age = b_age$Phi, Phi_yr = b_yr$Phi, Phi_coh = b_coh$Phi,
  lam_age = b_age$lam, lam_yr = b_yr$lam, lam_coh = b_coh$lam,
  idx_age = b_age$idx, idx_yr = b_yr$idx, idx_coh = b_coh$idx,
  y_mean = mean(dat$y), ell_med = ell_med, alpha_sd = alpha_sd)

## ---- fit (the model is compiled next to the .stan file, like the other models) ----
mod <- cmdstan_model("stan/apc_gp_constrained.stan")
fit <- mod$sample(data = stan_data, chains = chains, parallel_chains = chains,
                  iter_warmup = iter_warmup, iter_sampling = iter_sampling,
                  adapt_delta = 0.99, max_treedepth = 12, refresh = 100, seed = 1)

## ---- diagnostics ------------------------------------------------------------------
print(fit$diagnostic_summary())                       # divergences, treedepth, E-BFMI
sm <- fit$summary()
message("max Rhat = ", round(max(sm$rhat, na.rm = TRUE), 3),
        " | min bulk ESS = ", round(min(sm$ess_bulk, na.rm = TRUE)))
print(fit$summary(c("a0", "a1", "a2", "alpha_age", "alpha_yr", "alpha_coh",
                    "ell_age", "ell_yr", "ell_coh", "sd_u", "sigma")))

## ---- curvature of the three effects (GP part only: no straight line by construction) ----
curve_df <- function(dm, name, b, label){
  m <- dm[, grep(paste0("^", name, "\\["), colnames(dm)), drop = FALSE]      # draws x distinct values
  data.frame(effect = label, x = b$ug, est = apply(m, 2, median),
             lwb = apply(m, 2, quantile, 0.025), upb = apply(m, 2, quantile, 0.975))
}
dm  <- posterior::as_draws_matrix(fit$draws(c("f_age", "f_yr", "f_coh")))
cur <- bind_rows(curve_df(dm, "f_age", b_age, "Age (years)"),
                 curve_df(dm, "f_yr",  b_yr,  "Period (calendar year)"),
                 curve_df(dm, "f_coh", b_coh, "Cohort (birth year)")) %>%
  dplyr::mutate(effect = factor(effect, c("Age (years)", "Period (calendar year)", "Cohort (birth year)")))

# simulated data: the true curves, with their own straight line removed in the same way
resid_line <- function(f, b) as.vector(residuals(lm(f ~ I(b$ug - mean(b$ug)), weights = b$cnt)))
truth <- NULL
if(apc_sim){
  truth <- bind_rows(
    data.frame(effect = "Age (years)",             x = b_age$ug, true = resid_line(true_f$age(b_age$ug),    b_age)),
    data.frame(effect = "Period (calendar year)",  x = b_yr$ug,  true = resid_line(true_f$yr(b_yr$ug),      b_yr)),
    data.frame(effect = "Cohort (birth year)",     x = b_coh$ug, true = resid_line(true_f$cohort(b_coh$ug), b_coh))) %>%
    dplyr::mutate(effect = factor(effect, levels(cur$effect)))
}

p <- ggplot(cur, aes(x, est)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
  geom_ribbon(aes(ymin = lwb, ymax = upb), alpha = 0.2) +
  geom_line() +
  facet_wrap(~effect, scales = "free_x") +
  labs(x = NULL, y = "Curvature only (GP part, no straight line), median and 95% CrI",
       caption = if(apc_sim) "red = true curve (straight line removed)" else NULL) +
  theme_bw()
if(apc_sim) p <- p + geom_line(data = truth, aes(x, true), colour = "red")
print(p)
ggsave(paste0("explore/shp_apc_gp_stan_curves", if(apc_sim) "_sim", ".png"), p,
       width = 11, height = 4, dpi = 150, bg = "white")
## ---- FULL effects: straight line (a1, a2) + GP -----------------------------------------
# age effect    = a1 * (age - mean age)  + f_age(age)
# period effect = a2 * (year - mean year) + f_yr(year)
# cohort effect = f_coh(birth year)                      (the model has no cohort slope)
# Convention: the straight-line trend that the data cannot split is attributed to age and period
# (cohort slope = 0). a1, a2 are the identified combinations; read the three curves with this in mind.
dm2 <- posterior::as_draws_matrix(fit$draws(c("a1", "a2", "f_age", "f_yr", "f_coh")))
a1 <- as.vector(dm2[, "a1"]); a2 <- as.vector(dm2[, "a2"])

# slopes (per year of age / calendar year / birth year) under the three conventions
# identified combinations: a1 = age slope - cohort slope,  a2 = period slope + cohort slope
conv <- list(
  "1. cohort slope = 0" = list(age = a1,      yr = a2,      coh = 0 * a1),
  "2. period slope = 0" = list(age = a1 + a2, yr = 0 * a1,  coh = a2),
  "3. age slope = 0"    = list(age = 0 * a1,  yr = a1 + a2, coh = -a1))

full_curve <- function(name, slope, b, xmean, label){
  m <- dm2[, grep(paste0("^", name, "\\["), colnames(dm2)), drop = FALSE]
  m <- m + outer(slope, b$ug - xmean)                        # straight line + GP
  data.frame(effect = label, x = b$ug, est = apply(m, 2, median),
             lwb = apply(m, 2, quantile, 0.025), upb = apply(m, 2, quantile, 0.975))
}
full3 <- bind_rows(lapply(names(conv), function(cn){
  s <- conv[[cn]]
  bind_rows(full_curve("f_age", s$age, b_age, mean(dat$age),    "Age (years)"),
            full_curve("f_yr",  s$yr,  b_yr,  mean(dat$yr),     "Period (calendar year)"),
            full_curve("f_coh", s$coh, b_coh, mean(dat$cohort), "Cohort (birth year)")) %>%
    dplyr::mutate(convention = cn)
})) %>%
  dplyr::mutate(effect = factor(effect, levels(cur$effect)),
                convention = factor(convention, names(conv)))

# simulated data: the same three conventions applied to the TRUE slopes
truth_full3 <- NULL
if(apc_sim){
  ta1 <- unname(true_a["a1"]); ta2 <- unname(true_a["a2"])
  conv_true <- list("1. cohort slope = 0" = c(age = ta1,       yr = ta2,       coh = 0),
                    "2. period slope = 0" = c(age = ta1 + ta2, yr = 0,         coh = ta2),
                    "3. age slope = 0"    = c(age = 0,         yr = ta1 + ta2, coh = -ta1))
  truth_full3 <- bind_rows(lapply(names(conv_true), function(cn){
    s <- conv_true[[cn]]
    truth %>% dplyr::mutate(convention = cn, true = true + dplyr::case_when(
      effect == "Age (years)"            ~ s["age"] * (x - mean(dat$age)),
      effect == "Period (calendar year)" ~ s["yr"]  * (x - mean(dat$yr)),
      TRUE                               ~ s["coh"] * (x - mean(dat$cohort))))
  })) %>% dplyr::mutate(convention = factor(convention, names(conv_true)))
}

p_full3 <- ggplot(full3, aes(x, est)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
  geom_ribbon(aes(ymin = lwb, ymax = upb), alpha = 0.2) +
  geom_line() +
  facet_grid(convention ~ effect, scales = "free_x") +
  labs(x = NULL, y = "Net effect on children wanted (centred), median and 95% CrI",
       caption = paste0("Net effect = straight line + GP. The GP parts are identical in the three rows; ",
                        "only the straight-line trend attributed to age / period / cohort changes",
                        if(apc_sim) "; red = true curve" else "")) +
  theme_bw()
if(apc_sim) p_full3 <- p_full3 + geom_line(data = truth_full3, aes(x, true), colour = "red")
print(p_full3)
ggsave(paste0("explore/shp_apc_gp_stan_full_effects_3conventions", if(apc_sim) "_sim", ".png"), p_full3,
       width = 11, height = 9, dpi = 150, bg = "white")
}
