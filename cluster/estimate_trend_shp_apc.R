##########################################
# One job of estimate_trend_shp_apc.job: one SHP item, one method, one model, one prior lengthscale.
# The model and its output are in R/130_shp_apc_fit.R (fit_shp_apc_gp); the analyses considered are in get_shp_apc_specs().
# Output: results/shp_apc/<save.date>_shp_apc_<var>_ell<ell>_<method>_<model>_n<n_women_max>_M<M>.RDS
#
# Arguments: var (pd80, pp20, pp21, pp22), ell_med (prior median lengthscale, fraction of the range),
#            method (projection | conditioning | unconstrained),
#            model (full | noage | noperiod | nocohort),
#            save.date, [n_women_max = Inf], [M = 24]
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

# prior sd of the lengthscale of this analysis, from the table of the analyses
specs = get_shp_apc_specs(vars = shp_var)
spec = specs[specs$method == method & specs$model == model & specs$ell_med == ell_med, ]
if(nrow(spec) != 1) stop(paste("Analysis not in get_shp_apc_specs():", shp_var, ell_med, method, model))

shp_file = paste0(code_root_path, "savepoint/cleaned_shp_p_df.RDS")
if(!file.exists(shp_file)) stop(paste("Missing file:", shp_file, "(copy it to savepoint/ on the cluster)"))
p_df = readRDS(shp_file)

# the model is compiled in the temporary folder of the job: no clash between the jobs
fit_shp_apc_gp(p_df, shp_var = shp_var, method = method, model = model, ell_med = ell_med, ell_sd = spec$ell_sd,
               M = M, n_women_max = n_women_max,
               save.date = save.date, res_path = "results/shp_apc/", rerun = TRUE, compile_dir = wd)
