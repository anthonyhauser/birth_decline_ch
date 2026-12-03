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
# Switches (set BEFORE sourcing):  apc_method <- "projection" (default) | "conditioning"  = how the GPs are made free of a straight line
#                               apc_sim <- TRUE  -> replace y by simulated data with KNOWN effects
#                                (to check that the model recovers them) -- default FALSE = real data
################################################################################
source("R/000_setup.R")
library(cmdstanr)
if(!exists("apc_sim")) apc_sim <- FALSE
if(!exists("apc_method")) apc_method <- "projection"   # or "conditioning" (see stan/apc_gp_conditioned.stan)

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
message("CmdStan used: ", cmdstan_dir, "  |  method: ", apc_method, "  |  data: ", if(apc_sim) "SIMULATED" else "SHP pd80")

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
b_age <- make_basis(dat$age, M, method = apc_method); b_yr <- make_basis(dat$yr, M, method = apc_method)
b_coh <- make_basis(dat$cohort, M, method = apc_method)

stan_data <- list(
  N = nrow(dat), W = n_distinct(dat$idpers), y = dat$y,
  woman = match(dat$idpers, unique(dat$idpers)),
  age_c = dat$age - mean(dat$age), yr_c = dat$yr - mean(dat$yr),
  M = M, G_age = length(b_age$ug), G_yr = length(b_yr$ug), G_coh = length(b_coh$ug),
  Phi_age = b_age$Phi, Phi_yr = b_yr$Phi, Phi_coh = b_coh$Phi,
  lam_age = b_age$lam, lam_yr = b_yr$lam, lam_coh = b_coh$lam,
  idx_age = b_age$idx, idx_yr = b_yr$idx, idx_coh = b_coh$idx,
  age_g_c = b_age$ug - mean(dat$age), yr_g_c = b_yr$ug - mean(dat$yr),
  y_mean = mean(dat$y), ell_med = ell_med, alpha_sd = alpha_sd, ell_sd = 0.3,
    use_age = 1, use_yr = 1, use_coh = 1)
if(apc_method == "conditioning") stan_data <- c(stan_data, list(C_age = b_age$C, C_yr = b_yr$C, C_coh = b_coh$C))

## ---- fit (the model is compiled next to the .stan file, like the other models) ----
mod <- cmdstan_model(if(apc_method == "projection") "stan/apc_gp_constrained.stan" else "stan/apc_gp_conditioned.stan")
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
ggsave(paste0("explore/shp_apc_gp_stan_curves_", apc_method, if(apc_sim) "_sim", ".png"), p,
       width = 11, height = 4, dpi = 150, bg = "white")
## ---- FULL effects: straight line (a1, a2) + GP -----------------------------------------
# age effect    = a1 * (age - mean age)  + f_age(age)
# period effect = a2 * (year - mean year) + f_yr(year)
# cohort effect = f_coh(birth year)                      (the model has no cohort slope)
# Convention: the straight-line trend that the data cannot split is attributed to age and period
# (cohort slope = 0). a1, a2 are the identified combinations; read the three curves with this in mind.
dm2 <- posterior::as_draws_matrix(fit$draws(c("net_age", "net_yr", "net_coh")))   # computed inside Stan
full_curve <- function(name, b, label){
  m <- dm2[, grep(paste0("^", name, "\\["), colnames(dm2)), drop = FALSE]
  data.frame(effect = label, x = b$ug, est = apply(m, 2, median),
             lwb = apply(m, 2, quantile, 0.025), upb = apply(m, 2, quantile, 0.975))
}
full <- bind_rows(full_curve("net_age", b_age, "Age (years)"),
                  full_curve("net_yr",  b_yr,  "Period (calendar year)"),
                  full_curve("net_coh", b_coh, "Cohort (birth year)")) %>%
  dplyr::mutate(effect = factor(effect, levels(cur$effect)))
truth_full <- NULL
if(apc_sim){
  truth_full <- truth %>% dplyr::mutate(true = true + dplyr::case_when(
    effect == "Age (years)"            ~ unname(true_a["a1"]) * (x - mean(dat$age)),
    effect == "Period (calendar year)" ~ unname(true_a["a2"]) * (x - mean(dat$yr)),
    TRUE ~ 0))
}
p_full <- ggplot(full, aes(x, est)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
  geom_ribbon(aes(ymin = lwb, ymax = upb), alpha = 0.2) +
  geom_line() +
  facet_wrap(~effect, scales = "free_x") +
  labs(x = NULL, y = "Effect on children wanted (centred), median and 95% CrI",
       caption = paste0("age = a1*age + f(age), period = a2*year + f(year), cohort = f(birth year); ",
                        "straight-line trend attributed to age and period (cohort slope = 0)",
                        if(apc_sim) "; red = true curve" else "")) +
  theme_bw()
if(apc_sim) p_full <- p_full + geom_line(data = truth_full, aes(x, true), colour = "red")
print(p_full)
ggsave(paste0("explore/shp_apc_gp_stan_full_effects_", apc_method, if(apc_sim) "_sim", ".png"), p_full,
       width = 11, height = 4, dpi = 150, bg = "white")

if(apc_sim) message("true a1 = ", true_a["a1"], ", a2 = ", true_a["a2"], " (compare with the table above)")
