# SHP age / period / cohort GP models (Stan), 4 questions. Run locally from the project folder.
source("R/000_setup.R")

# ---- settings ----
run_mode <- "load"    # "run" = fit the models and save the results, "load" = load the saved results (stops if missing)
overwrite <- FALSE    # in "run" mode: refit even if the result file already exists
n_women_max <- 1000   # Inf = all women (slow)
M <- 24
chains <- 4; iter_warmup <- 500; iter_sampling <- 500
ell_levels <- c(0.1, 0.3, 0.6)
ell_mid <- 0.3
out_dir <- "explore/shp_apc_gp_out"
res_dir <- file.path(out_dir, "cache")
dir.create(res_dir, showWarnings = FALSE, recursive = TRUE)
options(width = 200)

vars <- c(pd80 = "Total number of children wanted", pp20 = "Women penalized in Switzerland",
          pp21 = "Personally penalized vs opposite sex", pp22 = "Favours more steps to promote women")
effects <- c("Age (years)", "Period (calendar year)", "Cohort (birth year)")

# ---- the fits: 1) unconstrained GPs (reduced models), 2) linear terms + GPs without straight line ----
specs <- rbind(
  expand.grid(var = names(vars), method = "unconstrained", model = c("noage", "noperiod", "nocohort"), ell_med = ell_mid, stringsAsFactors = FALSE),
  expand.grid(var = names(vars), method = "projection", model = "full", ell_med = ell_levels, stringsAsFactors = FALSE),
  expand.grid(var = names(vars), method = "conditioning", model = "full", ell_med = ell_mid, stringsAsFactors = FALSE))
spec_key <- function(s) paste(s$var, s$method, s$model, s$ell_med)
res_file <- function(s) file.path(res_dir, paste0(s$var, "_", s$method, "_", s$model, "_ell", s$ell_med, "_n", n_women_max, "_M", M, ".RDS"))

# ---- functions to run one fit ----
make_basis <- function(x, M, method, c = 1.25){
  ug <- sort(unique(x)); cnt <- as.vector(table(x))
  xs <- (ug - mean(range(ug))) / diff(range(ug)); L <- c * 0.5
  Phi <- sapply(1:M, function(j) sqrt(1 / L) * sin(j * pi * (xs + L) / (2 * L)))
  A <- cbind(1, xs); W <- diag(cnt)
  out <- list(Phi = Phi, C = NULL, lam = (1:M) * pi / (2 * L), idx = match(x, ug), ug = ug)
  if(method == "projection") out$Phi <- (diag(length(ug)) - A %*% solve(t(A) %*% W %*% A) %*% t(A) %*% W) %*% Phi
  if(method == "conditioning") out$C <- t(A) %*% W %*% Phi
  out
}
summ_curve <- function(m, x, effect) data.frame(effect = effect, x = x, est = apply(m, 2, median),
                                                lwb = apply(m, 2, quantile, 0.025), upb = apply(m, 2, quantile, 0.975))
waic_pointwise <- function(ll){   # WAIC by woman from the marginal log-likelihood (draws x women)
  mx <- apply(ll, 2, max)
  lppd <- log(colMeans(exp(sweep(ll, 2, mx)))) + mx
  p <- apply(ll, 2, var)
  list(elpd_i = lppd - p, p_i = p)
}
use_gp <- list(full = c(1, 1, 1), noage = c(0, 1, 1), noperiod = c(1, 0, 1), nocohort = c(1, 1, 0))
ell_sd_of <- c(projection = 0.3, conditioning = 0.3, unconstrained = 0.8)
stan_file_of <- c(projection = "stan/apc_gp_constrained.stan", conditioning = "stan/apc_gp_conditioned.stan",
                  unconstrained = "stan/apc_gp_unconstrained.stan")

fit_one <- function(s){   # fits one spec (one row of specs), saves and returns the result
  message("fit: ", spec_key(s))
  dat <- dat_list[[s$var]]
  b <- lapply(list(age = dat$age, yr = dat$yr, coh = dat$cohort), make_basis, M = M, method = s$method)
  g <- use_gp[[s$model]]
  stan_data <- list(N = nrow(dat), W = n_distinct(dat$idpers), y = dat$y, woman = match(dat$idpers, unique(dat$idpers)),
                    age_c = dat$age - mean(dat$age), yr_c = dat$yr - mean(dat$yr), M = M,
                    G_age = length(b$age$ug), G_yr = length(b$yr$ug), G_coh = length(b$coh$ug),
                    Phi_age = b$age$Phi, Phi_yr = b$yr$Phi, Phi_coh = b$coh$Phi,
                    lam_age = b$age$lam, lam_yr = b$yr$lam, lam_coh = b$coh$lam,
                    idx_age = b$age$idx, idx_yr = b$yr$idx, idx_coh = b$coh$idx,
                    age_g_c = b$age$ug - mean(dat$age), yr_g_c = b$yr$ug - mean(dat$yr),
                    y_mean = mean(dat$y), ell_med = s$ell_med, alpha_sd = 1, ell_sd = ell_sd_of[[s$method]],
                    use_age = g[1], use_yr = g[2], use_coh = g[3])
  if(s$method == "conditioning") stan_data <- c(stan_data, list(C_age = b$age$C, C_yr = b$yr$C, C_coh = b$coh$C))
  fit <- get_mod(s$method)$sample(data = stan_data, chains = chains, parallel_chains = chains,
                                  iter_warmup = iter_warmup, iter_sampling = iter_sampling,
                                  adapt_delta = 0.99, max_treedepth = 12, refresh = 0, seed = 1)
  dm <- posterior::as_draws_matrix(fit$draws(c("f_age", "f_yr", "f_coh", "net_age", "net_yr", "net_coh")))
  cols <- function(name) dm[, grep(paste0("^", name, "\\["), colnames(dm)), drop = FALSE]
  net <- rbind(summ_curve(cols("net_age"), b$age$ug, effects[1]), summ_curve(cols("net_yr"), b$yr$ug, effects[2]),
               summ_curve(cols("net_coh"), b$coh$ug, effects[3]))
  curv <- rbind(summ_curve(cols("f_age"), b$age$ug, effects[1]), summ_curve(cols("f_yr"), b$yr$ug, effects[2]),
                summ_curve(cols("f_coh"), b$coh$ug, effects[3]))
  w <- waic_pointwise(posterior::as_draws_matrix(fit$draws("ll_woman")))
  main <- c("a0", if(s$method != "unconstrained") c("a1", "a2"), "alpha_age", "alpha_yr", "alpha_coh",
            "ell_age", "ell_yr", "ell_coh", "sd_u", "sigma", "ll_marginal")
  sm <- fit$summary(main)
  ll_marg <- as.vector(posterior::as_draws_matrix(fit$draws("ll_marginal")))
  res <- list(net = net, curv = curv, elpd_i = w$elpd_i, p_i = w$p_i,
              diag = data.frame(var = s$var, method = s$method, model = s$model, ell_med = s$ell_med,
                                n_women = n_distinct(dat$idpers), n_obs = nrow(dat),
                                n_divergent = sum(fit$diagnostic_summary(quiet = TRUE)$num_divergent),
                                max_rhat = max(sm$rhat, na.rm = TRUE), min_ess = min(sm$ess_bulk, na.rm = TRUE),
                                ll_marginal = mean(ll_marg), elpd_waic = sum(w$elpd_i), p_waic = sum(w$p_i)))
  saveRDS(res, res_file(s))
  res
}

# ---- part A: run the models ----
if(run_mode == "run"){
  library(cmdstanr)
  cands <- list.files("C:/TEMP/.cmdstan", pattern = "^cmdstan-[0-9.]+$", full.names = TRUE)
  if(length(cands) == 0) stop("No CmdStan found in C:/TEMP/.cmdstan")
  set_cmdstan_path(cands[order(numeric_version(sub("^cmdstan-", "", basename(cands))), decreasing = TRUE)[1]])
  p_df <- readRDS(paste0(code_root_path, "savepoint/cleaned_shp_p_df.RDS"))
  get_data <- function(v){   # women 15-50 at the interview
    dat <- p_df %>%
      filter(sex == "woman", age >= 15, age <= 50, !is.na(.data[[v]])) %>%
      dplyr::transmute(idpers = as.character(idpers), y = as.numeric(.data[[v]]),
                       age = as.numeric(age), yr = as.numeric(year), cohort = yr - age) %>%
      filter(is.finite(y))
    set.seed(1)
    keep <- sample(unique(dat$idpers), min(n_women_max, n_distinct(dat$idpers)))
    dat %>% filter(idpers %in% keep)
  }
  dat_list <- lapply(setNames(names(vars), names(vars)), get_data)
  mods <- list()
  get_mod <- function(method){   # compiled only when a fit is needed
    if(is.null(mods[[method]])) mods[[method]] <<- cmdstan_model(stan_file_of[[method]])
    mods[[method]]
  }
  for(i in seq_len(nrow(specs))) if(overwrite || !file.exists(res_file(specs[i, ]))) fit_one(specs[i, ])
} else if(run_mode != "load") stop('run_mode must be "run" or "load"')

# ---- part B: load the results (checks that all of them exist) ----
files <- res_file(specs)
missing_files <- files[!file.exists(files)]
if(length(missing_files) > 0)
  stop(length(missing_files), " result file(s) missing, e.g. ", paste(head(basename(missing_files), 3), collapse = ", "),
       '\nSet run_mode <- "run" to produce them.')
res <- setNames(lapply(files, readRDS), spec_key(specs))
message(length(res), " results loaded from ", res_dir)

# ---- part C: plots and tables ----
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
