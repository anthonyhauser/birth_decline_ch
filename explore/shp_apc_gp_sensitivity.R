################################################################################
# Sensitivity of the age / period / cohort GP model (stan/apc_gp_constrained.stan) to the prior
# lengthscale, for 4 SHP variables:
#   pd80 total number of children wanted, pp20 / pp21 / pp22 gender attitudes (0-10 answers)
#
# For each variable, each prior median lengthscale (fraction of the range of the variable) and each way of
# removing the straight line from the GPs:
#   ell_med = 0.1, 0.3, 0.6  x  method = projection | conditioning  ->  4 x 3 x 2 = 24 fits.
#   projection  : stan/apc_gp_constrained.stan  (basis projected orthogonal to a constant and a line)
#   conditioning: stan/apc_gp_conditioned.stan  (GP conditioned on sum w f = 0 and sum w x f = 0)
# Outputs (explore/):
#   shp_apc_gp_sens_<var>_full.png        age / period / cohort effects (straight line + GP), 3 priors
#   shp_apc_gp_sens_<var>_curvature.png   GP part only (curvature)
#   shp_apc_gp_sens_summary.csv           diagnostics + a1, a2 + lengthscale/amplitude posteriors
# Each fit is cached in explore/sens_cache/ : if the script stops, run it again and it continues.
#
# M = 24 basis functions for ALL settings (short lengthscales such as 0.1 need many basis functions).
# Run from the project root:   source("explore/shp_apc_gp_sensitivity.R")
################################################################################
source("R/000_setup.R")
library(cmdstanr)

## ---- settings ----------------------------------------------------------------
vars <- tibble::tribble(
  ~var,   ~label,
  "pd80", "Total number of children wanted",
  "pp20", "Women penalized in Switzerland",
  "pp21", "Personally penalized vs opposite sex",
  "pp22", "Favours more steps to promote women")
ell_meds    <- c(0.1, 0.3, 0.6)   # prior median of the lengthscale, as a fraction of the range
methods     <- c("projection", "conditioning")
M           <- 24                 # basis functions per GP
n_women_max <- 2000               # subsample of women (Inf = all women; much slower)
chains <- 4; iter_warmup <- 500; iter_sampling <- 500
alpha_sd    <- 1                  # prior scale of the GP amplitudes
cache_dir   <- "explore/sens_cache"; dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

cands <- list.files("C:/TEMP/.cmdstan", pattern = "^cmdstan-[0-9.]+$", full.names = TRUE)
if(length(cands) == 0) stop("No CmdStan found in C:/TEMP/.cmdstan")
cmdstan_dir <- cands[order(numeric_version(sub("^cmdstan-", "", basename(cands))), decreasing = TRUE)[1]]
set_cmdstan_path(cmdstan_dir)
message("CmdStan used: ", cmdstan_dir)

## ---- basis of one GP, projected orthogonal to a constant and a straight line ----------
# (same function as in explore/shp_apc_gp_stan.R)
make_basis <- function(x, M, c = 1.25, method = c("projection", "conditioning")){
  method <- match.arg(method)
  ug  <- sort(unique(x)); cnt <- as.vector(table(x))
  xs  <- (ug - mean(range(ug))) / diff(range(ug)); L <- c * 0.5
  Phi <- sapply(1:M, function(j) sqrt(1 / L) * sin(j * pi * (xs + L) / (2 * L)))
  A   <- cbind(1, xs); W <- diag(cnt)
  if(method == "projection"){            # basis projected orthogonal to a constant and a line
    P <- diag(length(ug)) - A %*% solve(t(A) %*% W %*% A) %*% t(A) %*% W
    return(list(Phi = P %*% Phi, C = NULL, lam = (1:M) * pi / (2 * L), idx = match(x, ug), ug = ug, cnt = cnt))
  }
  # conditioning: raw basis + the 2 linear constraints  C beta = 0, C = A' W Phi (done inside Stan)
  list(Phi = Phi, C = t(A) %*% W %*% Phi, lam = (1:M) * pi / (2 * L), idx = match(x, ug), ug = ug, cnt = cnt)
}

## ---- data of one variable: women 15-50 at the interview ------------------------------
p_df <- readRDS(paste0(code_root_path, "savepoint/cleaned_shp_p_df.RDS"))
get_data <- function(v){
  dat <- p_df %>%
    filter(sex == "woman", age >= 15, age <= 50, !is.na(.data[[v]])) %>%
    dplyr::transmute(idpers = as.character(idpers), y = as.numeric(.data[[v]]),
                     age = as.numeric(age), yr = as.numeric(year), cohort = yr - age) %>%
    filter(is.finite(y))
  set.seed(1)
  keep <- sample(unique(dat$idpers), min(n_women_max, n_distinct(dat$idpers)))
  dat %>% filter(idpers %in% keep)
}

## ---- one fit -> curves + diagnostics ---------------------------------------------------
summ_curve <- function(m, x, effect) data.frame(effect = effect, x = x, est = apply(m, 2, median),
                                                lwb = apply(m, 2, quantile, 0.025), upb = apply(m, 2, quantile, 0.975))
run_one <- function(v, ell_med, method, dat, bases){
  file <- file.path(cache_dir, paste0(v, "_ell", ell_med, "_", method, "_n", n_women_max, "_M", M, ".RDS"))
  if(file.exists(file)) return(readRDS(file))
  b <- bases
  stan_data <- list(
    N = nrow(dat), W = n_distinct(dat$idpers), y = dat$y, woman = match(dat$idpers, unique(dat$idpers)),
    age_c = dat$age - mean(dat$age), yr_c = dat$yr - mean(dat$yr),
    M = M, G_age = length(b$age$ug), G_yr = length(b$yr$ug), G_coh = length(b$coh$ug),
    Phi_age = b$age$Phi, Phi_yr = b$yr$Phi, Phi_coh = b$coh$Phi,
    lam_age = b$age$lam, lam_yr = b$yr$lam, lam_coh = b$coh$lam,
    idx_age = b$age$idx, idx_yr = b$yr$idx, idx_coh = b$coh$idx,
    age_g_c = b$age$ug - mean(dat$age), yr_g_c = b$yr$ug - mean(dat$yr),
    y_mean = mean(dat$y), ell_med = ell_med, alpha_sd = alpha_sd, ell_sd = 0.3,
      use_age = 1, use_yr = 1, use_coh = 1)
  if(method == "conditioning") stan_data <- c(stan_data, list(C_age = b$age$C, C_yr = b$yr$C, C_coh = b$coh$C))
  fit <- mods[[method]]$sample(data = stan_data, chains = chains, parallel_chains = chains,
                    iter_warmup = iter_warmup, iter_sampling = iter_sampling,
                    adapt_delta = 0.99, max_treedepth = 12, refresh = 0, seed = 1)
  dm <- posterior::as_draws_matrix(fit$draws(c("a1", "a2", "f_age", "f_yr", "f_coh", "net_age", "net_yr", "net_coh")))
  get <- function(name) dm[, grep(paste0("^", name, "\\["), colnames(dm)), drop = FALSE]
  a1 <- as.vector(dm[, "a1"]); a2 <- as.vector(dm[, "a2"])
  f_age <- get("f_age"); f_yr <- get("f_yr"); f_coh <- get("f_coh")
  # full (net) effects = straight line + GP, computed inside Stan (generated quantities)
  full <- bind_rows(summ_curve(get("net_age"), b$age$ug, "Age (years)"),
                    summ_curve(get("net_yr"),  b$yr$ug,  "Period (calendar year)"),
                    summ_curve(get("net_coh"), b$coh$ug, "Cohort (birth year)"))
  curv <- bind_rows(summ_curve(f_age, b$age$ug, "Age (years)"),
                    summ_curve(f_yr,  b$yr$ug,  "Period (calendar year)"),
                    summ_curve(f_coh, b$coh$ug, "Cohort (birth year)"))
  sm <- fit$summary(); ds <- fit$diagnostic_summary(quiet = TRUE)
  q <- function(x) c(median(x), quantile(x, 0.025), quantile(x, 0.975))
  par <- fit$summary(c("ell_age", "ell_yr", "ell_coh", "alpha_age", "alpha_yr", "alpha_coh"), "median")
  res <- list(full = full, curv = curv,
              diag = data.frame(var = v, ell_med = ell_med, method = method, n_women = n_distinct(dat$idpers), n_obs = nrow(dat),
                                n_divergent = sum(ds$num_divergent), n_treedepth = sum(ds$num_max_treedepth),
                                max_rhat = max(sm$rhat, na.rm = TRUE), min_ess_bulk = min(sm$ess_bulk, na.rm = TRUE),
                                a1_med = q(a1)[1], a1_lwb = q(a1)[2], a1_upb = q(a1)[3],
                                a2_med = q(a2)[1], a2_lwb = q(a2)[2], a2_upb = q(a2)[3],
                                setNames(as.list(par$median), par$variable)))
  saveRDS(res, file)
  res
}

## ---- run: compile once, then 4 variables x 3 priors ----------------------------------------
mods <- list(projection = cmdstan_model("stan/apc_gp_constrained.stan"),
             conditioning = cmdstan_model("stan/apc_gp_conditioned.stan"))
results <- list()
for(i in seq_len(nrow(vars))){
  v <- vars$var[i]
  dat <- get_data(v)
  bases <- lapply(setNames(methods, methods), function(m)
    list(age = make_basis(dat$age, M, method = m), yr = make_basis(dat$yr, M, method = m),
         coh = make_basis(dat$cohort, M, method = m)))
  message("\n=== ", v, " (", vars$label[i], "): ", nrow(dat), " answers, ", n_distinct(dat$idpers), " women")
  for(m in methods){
    for(el in ell_meds){
      message("  method = ", m, " | prior lengthscale median = ", el)
      key <- paste(v, el, m)
      results[[key]] <- run_one(v, el, m, dat, bases[[m]])
      d <- results[[key]]$diag
      message("    divergent: ", d$n_divergent, " | treedepth at limit: ", d$n_treedepth,
              " | max Rhat: ", round(d$max_rhat, 3), " | min bulk ESS: ", round(d$min_ess_bulk))
    }
  }
}

## ---- tables ---------------------------------------------------------------------------------
diag_df <- bind_rows(lapply(results, `[[`, "diag")) %>% left_join(vars, by = "var")
print(as.data.frame(diag_df %>% dplyr::mutate(dplyr::across(where(is.numeric), ~ signif(.x, 3)))))
write.csv(diag_df, "explore/shp_apc_gp_sens_summary.csv", row.names = FALSE)

## ---- plots: one figure per variable, colour = prior lengthscale ----------------------------
collect <- function(what, v) bind_rows(lapply(methods, function(m) bind_rows(lapply(ell_meds, function(el){
  r <- results[[paste(v, el, m)]][[what]]; r$prior_ell <- factor(el, ell_meds); r$method <- m; r }))))
lev <- c("Age (years)", "Period (calendar year)", "Cohort (birth year)")
plot_sens <- function(what, v, label, ylab){
  df <- collect(what, v) %>% dplyr::mutate(effect = factor(effect, lev), method = factor(method, methods))
  ggplot(df, aes(x, est, colour = prior_ell, fill = prior_ell)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
    geom_ribbon(aes(ymin = lwb, ymax = upb), alpha = 0.12, colour = NA) +
    geom_line() + facet_grid(method ~ effect, scales = "free_x") +
    labs(title = label, x = NULL, y = ylab, colour = "Prior lengthscale\n(fraction of range)",
         fill = "Prior lengthscale\n(fraction of range)") +
    theme_bw() + theme(legend.position = "bottom")
}
for(i in seq_len(nrow(vars))){
  v <- vars$var[i]
  p1 <- plot_sens("full", v, vars$label[i], "Net effect (straight line + GP), median and 95% CrI")
  p2 <- plot_sens("curv", v, vars$label[i], "Curvature only (GP part), median and 95% CrI")
  print(p1); print(p2)
  ggsave(paste0("explore/shp_apc_gp_sens_", v, "_full.png"), p1, width = 11, height = 7, dpi = 150, bg = "white")
  ggsave(paste0("explore/shp_apc_gp_sens_", v, "_curvature.png"), p2, width = 11, height = 7, dpi = 150, bg = "white")
}
