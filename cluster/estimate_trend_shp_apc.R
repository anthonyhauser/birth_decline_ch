##########################################
# Age + period + cohort with 3 constrained Gaussian processes (stan/apc_gp_constrained.stan)
# on one SHP variable and one prior lengthscale (one job of estimate_trend_shp_apc.job).
#   y = a0 + a1*age + a2*year + f_age(age) + f_yr(year) + f_coh(birth year) + u[woman] + e
# a1, a2: straight-line trends (identified combinations); f_*: GPs without straight-line part
# (method unconstrained: y = a0 + f_age + f_yr + f_coh + u + e, GPs centred, slope free).
# Output: results/shp_apc/<save.date>_shp_apc_<var>_ell<ell>_<method>_<model>_n<n_women_max>_M<M>.RDS
#   (curves, diagnostics and the draws of a1, a2, f_age, f_yr, f_coh)
#
# Arguments: var (pd80, pd82, pd91, pd92, pp20, pp21, pp22), ell_med (prior median lengthscale, fraction of the range),
#            method (projection | conditioning: GPs made free of a straight line, plus slopes a1, a2;
#                    unconstrained: GPs centred (mean 0) but with the slope free, no linear terms, wide untruncated lengthscale prior (ell_sd = 0.8)),
#            model (full | noage | noperiod | nocohort: which GP is switched off; the two slopes always stay),
#            save.date, [n_women_max = Inf], [M = 24]
#   projection  : stan/apc_gp_constrained.stan (basis projected orthogonal to a constant and a line)
#   conditioning: stan/apc_gp_conditioned.stan (GP conditioned on sum w f = 0 and sum w x f = 0)
##########################################
#Setting up paths
is.sim.cluster = TRUE
wd = getwd()
code_root_path = paste0(strsplit(wd, split="/cluster")[[1]][1],"/")
source(paste0(code_root_path,"R/000_setup.R"))

args_all    = commandArgs(TRUE)
shp_var     = as.character(args_all[1])
ell_med     = as.numeric(args_all[2])
method      = as.character(args_all[3])
model       = as.character(args_all[4])
save.date   = as.character(args_all[5])
n_women_max = ifelse(length(args_all) >= 6, as.numeric(args_all[6]), Inf)
M           = ifelse(length(args_all) >= 7, as.numeric(args_all[7]), 24)
if(!(method %in% c("projection", "conditioning", "unconstrained"))) stop(paste("Unknown method:", method))
# prior sd of log(lengthscale): narrow (0.3) for projection / conditioning, WIDE (0.8) for unconstrained
ell_sd = ifelse(method == "unconstrained", 0.8, 0.3)
# straight-line terms a1, a2 exist in every model except "unconstrained" (GPs only)
slopes = if(method == "unconstrained") character(0) else c("a1", "a2")
if(!(model %in% c("full", "noage", "noperiod", "nocohort"))) stop(paste("Unknown model:", model))
if(method == "unconstrained" && model == "full") stop("unconstrained + full (3 plain GPs, no linear terms) is not identified: not run")
# GPs in the model (1) or switched off (0)
use_gp = switch(model, full = c(1, 1, 1), noage = c(0, 1, 1), noperiod = c(1, 0, 1), nocohort = c(1, 1, 0))

print(paste("var:", shp_var))
print(paste("ell_med:", ell_med))
print(paste("method:", method))
print(paste("model:", model))
print(paste("save.date:", save.date))
print(paste("n_women_max:", n_women_max))
print(paste("M:", M))

chains = 4; iter_warmup = 500; iter_sampling = 500
alpha_sd = 1                      # prior scale of the GP amplitudes (answers on a 0-10 scale)
res_path = paste0(code_root_path, "results/shp_apc/")
dir.create(res_path, showWarnings = FALSE, recursive = TRUE)

##########################################
#Distinct values of one variable, scaled to [-0.5, 0.5]; the basis (HSGP) is built inside Stan
make_grid = function(x){
  ug = sort(unique(x))
  ng = seq(min(ug), max(ug), by = 1)       # yearly grid without gaps, same scaling
  list(x = (ug - mean(range(ug))) / diff(range(ug)), idx = match(x, ug), ug = ug, cnt = as.vector(table(x)),
       ng = ng, x_new = (ng - mean(range(ug))) / diff(range(ug)))
}

##########################################
#Data: women 15-50 at the interview
shp_file = paste0(code_root_path, "savepoint/cleaned_shp_p_df.RDS")
if(!file.exists(shp_file)) stop(paste("Missing file:", shp_file, "(copy it to savepoint/ on the cluster)"))
p_df = readRDS(shp_file)
if(!(shp_var %in% colnames(p_df))) stop(paste("Unknown variable:", shp_var))

dat = p_df %>%
  filter(sex == "woman", age >= 15, age <= 50, !is.na(.data[[shp_var]])) %>%
  dplyr::transmute(idpers = as.character(idpers), y = as.numeric(.data[[shp_var]]),
                   age = as.numeric(age), yr = as.numeric(year), cohort = yr - age) %>%
  filter(is.finite(y))
set.seed(1)
keep = sample(unique(dat$idpers), min(n_women_max, n_distinct(dat$idpers)))
dat  = dat %>% filter(idpers %in% keep)
print(paste(nrow(dat), "answers from", n_distinct(dat$idpers), "women"))

b_age = make_grid(dat$age); b_yr = make_grid(dat$yr); b_coh = make_grid(dat$cohort)
stan_data = list(
  N = nrow(dat), W = n_distinct(dat$idpers), y = dat$y, woman = match(dat$idpers, unique(dat$idpers)),
  age_c = dat$age - mean(dat$age), yr_c = dat$yr - mean(dat$yr),
  M = M, G_age = length(b_age$ug), G_yr = length(b_yr$ug), G_coh = length(b_coh$ug),
  x_age = b_age$x, x_yr = b_yr$x, x_coh = b_coh$x,
  cnt_age = b_age$cnt, cnt_yr = b_yr$cnt, cnt_coh = b_coh$cnt, c_boundary = 1.25,
  K_age = length(b_age$ng), K_yr = length(b_yr$ng), K_coh = length(b_coh$ng),
  x_new_age = b_age$x_new, x_new_yr = b_yr$x_new, x_new_coh = b_coh$x_new,
  age_new_c = b_age$ng - mean(dat$age), yr_new_c = b_yr$ng - mean(dat$yr),
  idx_age = b_age$idx, idx_yr = b_yr$idx, idx_coh = b_coh$idx,
  age_g_c = b_age$ug - mean(dat$age), yr_g_c = b_yr$ug - mean(dat$yr),
  y_mean = mean(dat$y), ell_med = ell_med, alpha_sd = alpha_sd, ell_sd = ell_sd,
  use_age = use_gp[1], use_yr = use_gp[2], use_coh = use_gp[3])

##########################################
#Run model (compiled in the temporary folder of the job: no clash between the jobs)
stan_file = switch(method, projection = "stan/apc_gp_constrained.stan", conditioning = "stan/apc_gp_conditioned.stan",
                   unconstrained = "stan/apc_gp_unconstrained.stan")
mod = cmdstan_model(paste0(code_root_path, stan_file), dir = wd)
fit = mod$sample(data = stan_data, chains = chains, parallel_chains = chains,
                 iter_warmup = iter_warmup, iter_sampling = iter_sampling,
                 adapt_delta = 0.99, max_treedepth = 12, refresh = 100, seed = 1)

##########################################
#Diagnostics
ds = fit$diagnostic_summary(quiet = TRUE)
sm = fit$summary()
diag_df = data.frame(var = shp_var, ell_med = ell_med, method = method, ell_sd = ell_sd, n_women = n_distinct(dat$idpers), n_obs = nrow(dat), M = M, n_women_max = n_women_max,
                     n_divergent = sum(ds$num_divergent), n_treedepth = sum(ds$num_max_treedepth),
                     max_rhat = max(sm$rhat, na.rm = TRUE), min_ess_bulk = min(sm$ess_bulk, na.rm = TRUE))
# log-likelihood of the data (summed over answers) at each posterior draw,
# random intercepts integrated out
ll_draws = data.frame(ll_marginal = as.vector(posterior::as_draws_matrix(fit$draws("ll_marginal"))))
diag_df$model = model
diag_df$ll_marginal_mean = mean(ll_draws$ll_marginal);  diag_df$ll_marginal_sd = sd(ll_draws$ll_marginal)
diag_df$ll_marginal_max = max(ll_draws$ll_marginal)

# per-woman marginal log-likelihood, to compute LOO / WAIC afterwards WITHOUT refitting:
# one value per woman and posterior draw; every 4th iteration of each chain is kept (500 draws in total)
arr = fit$draws("ll_woman", format = "draws_array")                 # iteration x chain x woman
it_keep = seq(1, dim(arr)[1], by = 4)
ll_woman = matrix(NA_real_, length(it_keep) * dim(arr)[2], dim(arr)[3])
for(ch in 1:dim(arr)[2]) ll_woman[(ch - 1) * length(it_keep) + seq_along(it_keep), ] = arr[it_keep, ch, ]
ll_woman = round(ll_woman, 4)
ll_woman_chain = rep(1:dim(arr)[2], each = length(it_keep))          # chain of each retained draw (for r_eff)
woman_id = unique(dat$idpers)                                         # woman of each column
rm(arr)

# all draws of all parameters, except the two big per-woman blocks (z_u and ll_woman, ~9000 columns each):
# a compact version of the fit (about 330 columns x 2000 draws); columns .chain .iteration .draw identify the draw
vars_keep = setdiff(fit$metadata()$stan_variables, c("z_u", "ll_woman"))
draws = as.data.frame(posterior::as_draws_df(fit$draws(vars_keep)))
print(diag_df)
print(fit$summary(c("a0", slopes, "alpha_age", "alpha_yr", "alpha_coh",
                    "ell_age", "ell_yr", "ell_coh", "sd_u", "sigma", "ll_marginal")))

##########################################
#Curves of the three effects
dm = posterior::as_draws_matrix(fit$draws(c(slopes, "f_age", "f_yr", "f_coh", "net_age", "net_yr", "net_coh")))
get_f = function(name) dm[, grep(paste0("^", name, "\\["), colnames(dm)), drop = FALSE]
f_age = get_f("f_age"); f_yr = get_f("f_yr"); f_coh = get_f("f_coh")

summ_curve = function(m, x, effect) data.frame(effect = effect, x = x, est = apply(m, 2, median),
                                               lwb = apply(m, 2, quantile, 0.025), upb = apply(m, 2, quantile, 0.975))
# full (net) effects = straight line + GP, computed inside Stan (generated quantities);
# cohort = GP only (cohort slope = 0 by convention)
net_effect = rbind(summ_curve(get_f("net_age"), b_age$ug, "Age (years)"),
                   summ_curve(get_f("net_yr"),  b_yr$ug,  "Period (calendar year)"),
                   summ_curve(get_f("net_coh"), b_coh$ug, "Cohort (birth year)"))
# curvature only (GP part)
curve_effect = rbind(summ_curve(f_age, b_age$ug, "Age (years)"),
                   summ_curve(f_yr,  b_yr$ug,  "Period (calendar year)"),
                   summ_curve(f_coh, b_coh$ug, "Cohort (birth year)"))

# the same on the yearly grids (ages, years, birth years without gaps): GP only, net effect, net effect + intercept
grid_effect = function(prefix) rbind(summ_curve(get_g(paste0(prefix, "_age_new")), b_age$ng, "Age (years)"),
                                     summ_curve(get_g(paste0(prefix, "_yr_new")),  b_yr$ng,  "Period (calendar year)"),
                                     summ_curve(get_g(paste0(prefix, "_coh_new")), b_coh$ng, "Cohort (birth year)"))
dg = posterior::as_draws_matrix(fit$draws(c("f_age_new", "f_yr_new", "f_coh_new", "net_age_new", "net_yr_new", "net_coh_new",
                                           "int_age_new", "int_yr_new", "int_coh_new")))
get_g = function(name) dg[, grep(paste0("^", name, "\\["), colnames(dg)), drop = FALSE]
curve_grid = grid_effect("f"); net_grid = grid_effect("net"); int_grid = grid_effect("int")

rownames(net_effect) = NULL; rownames(curve_effect) = NULL

par_df = fit$summary(c("a0", slopes, "alpha_age", "alpha_yr", "alpha_coh",
                       "ell_age", "ell_yr", "ell_coh", "sd_u", "sigma", "ll_marginal"))

##########################################
#Save
res = list(diagnostic = diag_df,                      # settings (var, ell_med, method, model, ...) + sampler diagnostics + ll summary
           draws = draws,                             # all draws of all parameters except z_u and ll_woman
           net_effect = net_effect, curve_effect = curve_effect,   # at the values present in the data
           net_grid = net_grid, curve_grid = curve_grid, int_grid = int_grid,   # yearly grids: net effect, GP only, net effect + intercept
           parameters = as.data.frame(par_df),        # summary of the main parameters (incl. ll_marginal)
           ll_woman = ll_woman, ll_woman_chain = ll_woman_chain, woman_id = woman_id,
           x = list(age = b_age$ug, yr = b_yr$ug, cohort = b_coh$ug),
           x_grid = list(age = b_age$ng, yr = b_yr$ng, cohort = b_coh$ng),
           x_mean = list(age = mean(dat$age), yr = mean(dat$yr)))
file_out = paste0(res_path, save.date, "_shp_apc_", shp_var, "_ell", ell_med, "_", method, "_", model,
                  "_n", n_women_max, "_M", M, ".RDS")
saveRDS(res, file_out)
print(paste("saved:", file_out))
