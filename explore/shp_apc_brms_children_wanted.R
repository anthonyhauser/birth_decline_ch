################################################################################
# Age + period + cohort with Gaussian processes (brms) -- "Total number of children wanted" (pd80)
#
#   pd80(i,t) = mu + f_age(age) + f_period(year) + f_cohort(birth year) + u_i + e(i,t)
#   f_* ~ GP (approximate, Hilbert space basis);  u_i ~ N(0, s_u^2) random intercept per woman
#
# The model is NOT identified by the data in the straight-line part of the three effects
# (birth year = year - age). The GP priors make it estimable, but the split of the linear trend between
# age / period / cohort is then decided by the PRIORS. That is why the script
#   (1) fits the model with 3 different lengthscale priors (sensitivity analysis),
#   (2) plots the curves after REMOVING each curve's straight line (this part is identified by the data),
#   (3) shows the straight-line slopes and the two combinations that ARE identified:
#         y = a*age + p*year + c*cohort,  cohort = year - age  =>  y = (a - c)*age + (p + c)*year
#       so  a - c  and  p + c  are identified, while a, p, c separately are not.
# Slopes that change a lot between the prior settings are not informed by the data.
#
# Run from the project root:  source("explore/shp_apc_brms_children_wanted.R")
# (needs brms + cmdstanr with CmdStan in C:/TEMP/.cmdstan; each fit can take several minutes -> fits are cached in savepoint/)
################################################################################
source("R/000_setup.R")
library(brms)

## ---- settings ----------------------------------------------------------------
lscale_settings <- c(short = 0.2, medium = 0.4, long = 0.8)   # prior median of the GP lengthscale, as a
                                                               # fraction of the range of each variable
n_women_max <- Inf         # set e.g. 2000 to subsample women and speed up a test run
# switches: set them BEFORE running the script (they are only given a default if they do not exist yet), e.g.
#   apc_debug <- TRUE ; source("explore/shp_apc_brms_children_wanted.R")
# apc_debug: TRUE = tiny single-chain run that PRINTS Stan's messages (to see why chains crash)
if(!exists("apc_debug")) apc_debug <- FALSE
k_basis     <- 15          # number of basis functions of each approximate GP
chains <- 4; iter <- 1500; warmup <- 750
# backend: always CmdStan (newest version installed in C:/TEMP/.cmdstan, i.e. 2.40.0)
library(cmdstanr)
cands <- list.files("C:/TEMP/.cmdstan", pattern = "^cmdstan-[0-9.]+$", full.names = TRUE)
if(length(cands) == 0) stop("No CmdStan found in C:/TEMP/.cmdstan")
cmdstan_dir <- cands[order(numeric_version(sub("^cmdstan-", "", basename(cands))), decreasing = TRUE)[1]]
set_cmdstan_path(cmdstan_dir)
backend <- "cmdstanr"
if(apc_debug){ n_women_max <- 500; chains <- 1; iter <- 100; warmup <- 50 }
message("CmdStan used: ", cmdstan_dir, if(apc_debug) "  [DEBUG run]" else "")

## ---- data: women 15-50 at the interview, pd80 --------------------------------
p_df <- readRDS(paste0(code_root_path, "savepoint/cleaned_shp_p_df.RDS"))
dat <- p_df %>%
  filter(sex == "woman", age >= 15, age <= 50, !is.na(pd80)) %>%
  dplyr::transmute(idpers = as.character(idpers), y = as.numeric(pd80),
                   age = as.numeric(age), yr = as.numeric(year), cohort = yr - age) %>%
  filter(is.finite(y))
if(is.finite(n_women_max)){
  keep <- sample(unique(dat$idpers), min(n_women_max, n_distinct(dat$idpers)))
  dat <- dat %>% filter(idpers %in% keep)
}
message(nrow(dat), " answers from ", n_distinct(dat$idpers), " women")

## ---- model -------------------------------------------------------------------
frm <- bf(y ~ gp(age, k = k_basis, c = 5/4) + gp(yr, k = k_basis, c = 5/4) +
              gp(cohort, k = k_basis, c = 5/4) + (1 | idpers))

fit_gp <- function(ls){
  # brms already has a default lscale prior for EACH gp term (coef), so a global lscale prior is ignored:
  # set it per term, using the coefficient names that brms itself gives
  gp_coefs <- get_prior(frm, data = dat) %>% filter(class == "lscale", nzchar(coef)) %>% pull(coef)
  pri <- c(set_prior("normal(0, 1)", class = "sdgp"),                           # amplitude of each GP
           set_prior("normal(0, 1)", class = "sd"),                               # between-women sd
           set_prior("normal(0, 2)", class = "sigma"),
           do.call(c, lapply(gp_coefs, function(cf)                               # lengthscale, per GP term
             set_prior(sprintf("lognormal(%f, 0.3)", log(ls)), class = "lscale", coef = cf))))
  brm(frm, data = dat, family = gaussian(), prior = pri,
      chains = chains, cores = chains, iter = iter, warmup = warmup, seed = 1,
      backend = backend, control = list(adapt_delta = 0.95),
      stan_model_args = list(dir = exe_dir),
      silent = if(apc_debug) 0 else 1, refresh = if(apc_debug) 10 else 100,
      file = if(apc_debug) NULL else paste0(code_root_path, "savepoint/brms_apc_pd80_lscale_", ls),
      file_refit = "on_change")
}
fits <- lapply(lscale_settings, fit_gp)

## ---- curves of the three effects ---------------------------------------------
terms <- list(age = 15:50, yr = min(dat$yr):max(dat$yr), cohort = min(dat$cohort):max(dat$cohort))
base  <- data.frame(age = median(dat$age), yr = median(dat$yr), cohort = median(dat$cohort),
                    idpers = dat$idpers[1])

get_effects <- function(fit, setting){
  out <- lapply(names(terms), function(tm){
    x  <- terms[[tm]]
    nd <- base[rep(1, length(x)), ]; nd[[tm]] <- x
    ep <- posterior_epred(fit, newdata = nd, re_formula = NA, ndraws = min(300, brms::ndraws(fit)))   # draws x grid
    ep <- ep - rowMeans(ep)                                                    # centred curve per draw
    xc <- x - mean(x)
    slope <- as.vector(ep %*% xc) / sum(xc^2)                                  # straight-line slope per draw
    det   <- ep - outer(slope, xc)                                             # curve without its straight line
    q <- function(m) data.frame(x = x, est = apply(m, 2, median),
                                lwb = apply(m, 2, quantile, 0.025), upb = apply(m, 2, quantile, 0.975))
    list(curve  = cbind(setting = setting, term = tm, q(ep)),
         detr   = cbind(setting = setting, term = tm, q(det)),
         slope  = data.frame(setting = setting, term = tm, draw = seq_along(slope), slope10 = 10 * slope))
  })
  list(curve = bind_rows(lapply(out, `[[`, "curve")),
       detr  = bind_rows(lapply(out, `[[`, "detr")),
       slope = bind_rows(lapply(out, `[[`, "slope")))
}
eff <- Map(get_effects, fits, names(fits))
curve_df <- bind_rows(lapply(eff, `[[`, "curve")) %>% dplyr::mutate(setting = factor(setting, names(lscale_settings)))
detr_df  <- bind_rows(lapply(eff, `[[`, "detr"))  %>% dplyr::mutate(setting = factor(setting, names(lscale_settings)))
slope_df <- bind_rows(lapply(eff, `[[`, "slope")) %>% dplyr::mutate(setting = factor(setting, names(lscale_settings)))

term_lab <- c(age = "Age (years)", yr = "Period (calendar year)", cohort = "Cohort (birth year)")
plot_curves <- function(df, ylab, file){
  p <- ggplot(df %>% dplyr::mutate(term = factor(term, names(term_lab), term_lab)),
              aes(x, est, colour = setting, fill = setting)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
    geom_ribbon(aes(ymin = lwb, ymax = upb), alpha = 0.12, colour = NA) +
    geom_line() +
    facet_wrap(~term, scales = "free_x") +
    labs(x = NULL, y = ylab, colour = "GP lengthscale prior", fill = "GP lengthscale prior") +
    theme_bw() + theme(legend.position = "bottom")
  print(p); ggsave(file, p, width = 11, height = 4.2, dpi = 150, bg = "white")
}
plot_curves(curve_df, "Effect on children wanted (centred), 95% CrI",
            "explore/shp_apc_brms_pd80_curves.png")
plot_curves(detr_df, "Effect after removing the straight line (identified part), 95% CrI",
            "explore/shp_apc_brms_pd80_curvature.png")

## ---- straight-line slopes: which are informed by the data? ------------------
sl <- slope_df %>% tidyr::pivot_wider(names_from = term, values_from = slope10) %>%
  dplyr::mutate("age - cohort (identified)" = age - cohort,
                "period + cohort (identified)" = yr + cohort) %>%
  dplyr::rename(age_slope = age, period_slope = yr, cohort_slope = cohort) %>%
  tidyr::pivot_longer(c(age_slope, period_slope, cohort_slope, `age - cohort (identified)`,
                        `period + cohort (identified)`), names_to = "quantity", values_to = "per10y") %>%
  dplyr::mutate(quantity = factor(quantity, c("age_slope", "period_slope", "cohort_slope",
                                              "age - cohort (identified)", "period + cohort (identified)")))
slope_sum <- sl %>% group_by(setting, quantity) %>%
  dplyr::summarise(est = median(per10y), lwb = quantile(per10y, 0.025), upb = quantile(per10y, 0.975), .groups = "drop")
print(as.data.frame(slope_sum %>% dplyr::mutate(dplyr::across(c(est, lwb, upb), ~ round(.x, 3)))))
write.csv(slope_sum, "explore/shp_apc_brms_pd80_slopes.csv", row.names = FALSE)

p_slope <- ggplot(slope_sum, aes(est, quantity, colour = setting)) +
  geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.4) +
  geom_pointrange(aes(xmin = lwb, xmax = upb), position = position_dodge(width = 0.6)) +
  labs(x = "Straight-line slope per 10 years (children wanted), 95% CrI", y = NULL,
       colour = "GP lengthscale prior",
       caption = "age, period and cohort slopes separately are prior-driven; the two combinations marked 'identified' are not") +
  theme_bw() + theme(legend.position = "bottom")
print(p_slope)
ggsave("explore/shp_apc_brms_pd80_slopes.png", p_slope, width = 9, height = 4.5, dpi = 150, bg = "white")







library(brms); library(dplyr); library(ggplot2)

fit1 <- readRDS("C:/TEMP/projects/birth_decline_ch/savepoint/brms_apc_pd80_lscale_0.2.rds")
d <- fit1$data     # columns: y, age, yr, cohort, idpers

# grid for each effect; the other two variables are held at their median
terms <- list(age    = min(d$age):max(d$age),
              yr     = min(d$yr):max(d$yr),
              cohort = min(d$cohort):max(d$cohort))
base <- data.frame(age = median(d$age), yr = median(d$yr), cohort = median(d$cohort),
                   idpers = d$idpers[1])

get_curve <- function(tm, detrend = FALSE){
  x  <- terms[[tm]]
  nd <- base[rep(1, length(x)), ]; nd[[tm]] <- x
  ep <- posterior_epred(fit1, newdata = nd, re_formula = NA, ndraws = 500)   # draws x grid
  ep <- ep - rowMeans(ep)                                    # centre each draw
  if(detrend){                                               # remove each draw's straight line
    xc <- x - mean(x)
    ep <- ep - outer(as.vector(ep %*% xc) / sum(xc^2), xc)
  }
  data.frame(term = tm, x = x, est = apply(ep, 2, median),
             lwb = apply(ep, 2, quantile, 0.025), upb = apply(ep, 2, quantile, 0.975))
}

lab <- c(age = "Age (years)", yr = "Period (calendar year)", cohort = "Cohort (birth year)")
plot_gp <- function(detrend, ylab){
  df <- bind_rows(lapply(names(terms), get_curve, detrend = detrend)) %>%
    mutate(term = factor(term, names(lab), lab))
  ggplot(df, aes(x, est)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
    geom_ribbon(aes(ymin = lwb, ymax = upb), alpha = 0.2) +
    geom_line() +
    facet_wrap(~term, scales = "free_x") +
    labs(x = NULL, y = ylab) + theme_bw()
}

p_full <- plot_gp(FALSE, "Effect on children wanted (centred), 95% CrI")
p_curv <- plot_gp(TRUE,  "Effect without its straight line, 95% CrI")
print(p_full); print(p_curv)
ggsave("explore/shp_apc_gp_fit1_effects.png",   p_full, width = 11, height = 4, dpi = 150, bg = "white")
ggsave("explore/shp_apc_gp_fit1_curvature.png", p_curv, width = 11, height = 4, dpi = 150, bg = "white")
