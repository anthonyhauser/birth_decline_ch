################################################################################
# Municipality-level correlations between the relative excess/deficit of births
# (2017-2025) and municipality characteristics. Population-weighted (women 15-50).
#
#   1. load data
#   1b. correlation matrix (heatmap) between all the variables
#   2.-3. scatterplots (unadjusted, linear fit): all municipalities, without the 10% smallest,
#         and without the 10 biggest municipalities, in one plot
#   4. partial correlation, CONTINUOUS adjustment (pop. size | pop. density) x (all | without 10% smallest | without 10 biggest)
#   5. partial correlation, adjustment by DECILE group (pop. size | pop. density) x (all | without 10% smallest | without 10 biggest)
#   6. same as 5, but the variable of interest is ALSO taken in deciles
#      (birth excess always stays continuous)
#
# Run from the project root:  source("reports/mun_correlations.R")
################################################################################

library(dplyr)
library(tidyr)
library(ggplot2)

################################################################################
## 1. LOAD DATA
################################################################################
if (!exists("code_root_path")) code_root_path <- ""   # "" = working dir is the project root

last_year  <- 2025
year_range <- 2017:last_year                      # period over which the excess is summed
save.date  <- "20260625"
mod_name   <- "mod8_2025"                         # main model (all citizenships, all parities)
seed_id    <- 1
res_path   <- paste0(code_root_path, "results/", ifelse(last_year == 2025, "2025/", ""))
fig_path   <- paste0(code_root_path, "figure/")

# provides: new_pop_mun_df, rural_urban_df, pop_dens_df, sep_df3,
#           childcare_institutions_df, vote_mun_df
load(paste0(code_root_path,
            ifelse(last_year == 2024, "savepoint/cleaned_df.RData",
                                      "savepoint/cleaned2025_df.RData")))

excess_birth_year_mun_draw_df <- readRDS(paste0(
  res_path, save.date, "_", mod_name, "_seedid", seed_id, "_",
  "excess_birth_year_mun_draw_df.RDS"))

# municipality characteristics (identical to df_var0 in R/230)
df_var0 <- excess_birth_year_mun_draw_df %>%
  dplyr::select(mun_id, mun_name) %>% distinct() %>%
  # population of the latest analysis year (women 15-50, month 1) = weight and "population size"
  left_join(new_pop_mun_df %>% filter(year == max(year_range), month == 1) %>%
              group_by(mun_id) %>% dplyr::summarise(n_pop = sum(n), .groups = "drop"),
            by = "mun_id") %>%
  left_join(rural_urban_df %>% dplyr::select(mun_id, urban_rural_type2), by = "mun_id") %>%
  left_join(pop_dens_df %>% pivot_wider(id_cols = mun_id, names_from = "variable",
                                        values_from = "value"), by = "mun_id") %>%
  left_join(sep_df3 %>% dplyr::select(mun_id, sep = ssep3_d_mean), by = "mun_id") %>%
  left_join(childcare_institutions_df %>% dplyr::select(mun_id, rel_empl_mean), by = "mun_id") %>%
  left_join(vote_mun_df %>%
              dplyr::mutate(vote_object = paste0("votation_", vote_object)) %>%
              group_by(mun_id, vote_object) %>%
              dplyr::summarise(yes_prop = sum(yes_prop * n_pop) / sum(n_pop), .groups = "drop") %>%
              pivot_wider(id_cols = mun_id, names_from = vote_object, values_from = yes_prop),
            by = "mun_id")

# relative excess per municipality: median over posterior draws of sum(n_exc)/sum(n_pred), 2017-2025
mun_rel <- excess_birth_year_mun_draw_df %>%
  filter(year %in% year_range) %>%
  group_by(mun_id, draw) %>%
  dplyr::summarise(rel_exc = sum(n_exc) / sum(n_pred), .groups = "drop") %>%
  group_by(mun_id) %>%
  dplyr::summarise(rel_exc = median(rel_exc), .groups = "drop")

d <- df_var0 %>% left_join(mun_rel, by = "mun_id")


################################################################################
## SETTINGS AND HELPERS (everything below only needs the data frame `d`)
################################################################################
dens_var       <- "pop_dens_building"   # density indicator used for the adjustment (the one of main Figure 4)
size_var       <- "n_pop"      # population size = women 15-50 (also the weight)
low_pop_share  <- 0.10         # "trimmed" analyses drop this share of the smallest municipalities
n_biggest      <- 10           # "no_biggest" analyses drop the n_biggest BIGGEST municipalities (a number, not a %)
n_groups       <- 10           # deciles
decile_weighted <- FALSE       # FALSE: ~10% of municipalities per decile; TRUE: ~10% of the population
log_adjust     <- FALSE        # TRUE: continuous adjustment on log10 of size/density (skewed variables)

# variables whose correlation with the excess is examined: those of explanatory_var_df
# (R/000_setup.R) + population size. The density / land-use indicators that are highly correlated
# with pop_dens_building (the one of main Figure 4) are left out here (they stay in the heatmap).
if (!exists("explanatory_var_df"))
  explanatory_var_df <- data.frame(explanatory_var = c(
    "pop_dens_building", "pop_dens", "pop_dens_tot", "prop_infrastructure", "prop_building",
    "prop_individual_houses", "rel_empl_mean", "sep", "votation_paternity_leave",
    "votation_reduce_childcare_tax", "votation_family_tax_education_support",
    "votation_womens_suffrage"))
drop_density <- c("pop_dens", "pop_dens_tot", "prop_infrastructure", "prop_building")
vars <- c(setdiff(intersect(explanatory_var_df$explanatory_var, names(d)), drop_density), size_var)

# weighted Pearson correlation
wcor <- function(x, y, w){
  ok <- is.finite(x) & is.finite(y) & is.finite(w)
  x <- x[ok]; y <- y[ok]; w <- w[ok]
  mx <- weighted.mean(x, w); my <- weighted.mean(y, w)
  sum(w * (x - mx) * (y - my)) / sqrt(sum(w * (x - mx)^2) * sum(w * (y - my)^2))
}

# weighted PARTIAL correlation of x and y given z: residualise both on z (weighted), correlate the
# residuals. z can be numeric (continuous adjustment) or a factor (adjustment by group).
wpcor <- function(x, y, z, w){
  ok <- is.finite(x) & is.finite(y) & is.finite(w) & !is.na(z)
  x <- x[ok]; y <- y[ok]; z <- z[ok]; w <- w[ok]
  if (is.factor(z)) z <- droplevels(z)
  if (length(unique(z)) < 2) return(NA_real_)
  wcor(residuals(lm(x ~ z, weights = w)), residuals(lm(y ~ z, weights = w)), w)
}

# decile group (1..n) of x; ties stay together (so fewer than n groups if many identical values)
wtd_quantile <- function(x, w, probs){
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- (cumsum(w) - 0.5 * w) / sum(w)
  approx(cw, x, xout = probs, rule = 2, ties = "ordered")$y
}
decile <- function(x, w = NULL, n = n_groups, weighted = decile_weighted){
  ok <- is.finite(x)
  br <- if (weighted && !is.null(w)) wtd_quantile(x[ok], w[ok], seq(0, 1, length.out = n + 1))
        else quantile(x[ok], probs = seq(0, 1, length.out = n + 1), names = FALSE)
  br <- unique(br)
  if (length(br) < 3) return(rep(NA_integer_, length(x)))
  out <- rep(NA_integer_, length(x))
  out[ok] <- cut(x[ok], breaks = br, include.lowest = TRUE, labels = FALSE)
  out
}

# the two datasets: all municipalities / without the smallest `low_pop_share` (by n_pop)
d_all  <- d %>% filter(is.finite(n_pop), is.finite(rel_exc))
cut_pop <- quantile(d_all$n_pop, low_pop_share, names = FALSE)
d_trim <- d_all %>% filter(n_pop > cut_pop)
big_ids <- (d_all %>% arrange(desc(n_pop)) %>% slice_head(n = n_biggest))$mun_id
d_nobig <- d_all %>% filter(!(mun_id %in% big_ids))
datasets <- list(all = d_all, trimmed = d_trim, no_biggest = d_nobig)
cat("\nMunicipalities: all =", nrow(d_all), "| without 10% smallest (n_pop >", round(cut_pop), "women 15-50) =", nrow(d_trim),
    "| without the", n_biggest, "biggest =", nrow(d_nobig), "\n")


################################################################################
## 1b. CORRELATION MATRIX BETWEEN THE VARIABLES (heatmap)
################################################################################
# variables = ALL those of explanatory_var_df (R/000_setup.R) + population size (no density variable dropped here)
heat_vars     <- unique(c(intersect(explanatory_var_df$explanatory_var, names(d)), size_var))
heat_weighted <- TRUE       # TRUE: population-weighted correlations (as in the rest); FALSE: plain Pearson

cor_mat <- sapply(heat_vars, function(a) sapply(heat_vars, function(b)
  if (heat_weighted) wcor(d_all[[a]], d_all[[b]], d_all$n_pop)
  else cor(d_all[[a]], d_all[[b]], use = "pairwise.complete.obs")))
dimnames(cor_mat) <- list(heat_vars, heat_vars)

# order the variables so that similar ones (|r| high) sit next to each other
cm0 <- cor_mat; cm0[is.na(cm0)] <- 0
ord <- hclust(as.dist(1 - abs(cm0)))$order
heat_df <- as.data.frame(as.table(cor_mat)) %>%
  dplyr::rename(var1 = Var1, var2 = Var2, r = Freq) %>%
  dplyr::mutate(var1 = factor(var1, levels = heat_vars[ord]),
                var2 = factor(var2, levels = rev(heat_vars[ord])))

p_heat <- ggplot(heat_df, aes(var1, var2, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 2.6) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                       midpoint = 0, limits = c(-1, 1), na.value = "grey90", name = "r") +
  labs(x = NULL, y = NULL,
       title = paste0("Correlation between the variables (", ifelse(heat_weighted, "population-weighted", "unweighted"),
                      ", ", nrow(d_all), " municipalities)")) +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank())
ggsave(paste0(fig_path, "mun_corr_heatmap_variables.png"), p_heat,
       width = 9, height = 8, dpi = 200, bg = "white")
write.csv(round(cor_mat, 3), paste0(res_path, save.date, "_", mod_name, "_seedid", seed_id,
                                     "_mun_variable_correlation_matrix.csv"))
print(p_heat)


################################################################################
## 2.-3. SCATTERPLOTS: unadjusted, linear fit (population weighted), 3 scenarios in ONE plot
##   - all municipalities (black line)
##   - without the 10% smallest municipalities (blue line)
##   - without the 10 biggest municipalities (green line)
##   points are coloured by size group: 10% smallest / middle / the 10 biggest municipalities
################################################################################
scatter_scenarios <- function(dat, file){
  dat <- dat %>% dplyr::mutate(
    size_group = factor(ifelse(n_pop <= cut_pop, "10% smallest",
                        ifelse(mun_id %in% big_ids, "10 biggest", "middle")),
                        levels = c("10% smallest", "middle", "10 biggest")))
  long <- dat %>%
    dplyr::mutate(w = n_pop) %>%                       # w = weight (n_pop is also a variable)
    dplyr::select(mun_id, w, size_group, rel_exc, all_of(vars)) %>%
    pivot_longer(all_of(vars), names_to = "variable", values_to = "value") %>%
    filter(is.finite(value))
  r_tab <- long %>% group_by(variable) %>%
    dplyr::summarise(
      r_all   = wcor(value, rel_exc, w),
      r_nosm  = wcor(value[size_group != "10% smallest"], rel_exc[size_group != "10% smallest"],
                     w[size_group != "10% smallest"]),
      r_nobig = wcor(value[size_group != "10 biggest"], rel_exc[size_group != "10 biggest"],
                     w[size_group != "10 biggest"]), .groups = "drop") %>%
    dplyr::mutate(lab = variable)
  r_long <- r_tab %>%
    dplyr::transmute(lab, `All municipalities` = r_all,
                     `Without the 10% smallest` = r_nosm,
                     `Without the 10 biggest`  = r_nobig) %>%
    pivot_longer(-lab, names_to = "scenario", values_to = "r") %>%
    dplyr::mutate(vj  = c("All municipalities" = 1.3, "Without the 10% smallest" = 2.7,
                          "Without the 10 biggest" = 4.1)[scenario],   # each scenario on its own line
                  txt = paste0("r = ", sprintf("%.2f", r)))
  long <- long %>% left_join(r_tab %>% dplyr::select(variable, lab), by = "variable")
  line_cols <- c("All municipalities" = "black",
                 "Without the 10% smallest" = "#0072B2",
                 "Without the 10 biggest" = "#009E73")
  p <- ggplot(long, aes(value, rel_exc)) +
    geom_point(data = long %>% arrange(size_group == "middle"  ) %>% arrange(desc(size_group == "middle")),   # middle first, small/big groups drawn on top
               aes(size = w, fill = size_group), shape = 21, colour = "white", stroke = 0.15, alpha = 0.7) +
    geom_smooth(data = long, aes(weight = w, colour = "All municipalities"),
                method = "lm", se = FALSE, linewidth = 0.8) +
    geom_smooth(data = filter(long, size_group != "10% smallest"),
                aes(weight = w, colour = "Without the 10% smallest"),
                method = "lm", se = FALSE, linewidth = 0.8) +
    geom_smooth(data = filter(long, size_group != "10 biggest"),
                aes(weight = w, colour = "Without the 10 biggest"),
                method = "lm", se = FALSE, linewidth = 0.8) +
    geom_text(data = r_long, aes(x = -Inf, y = Inf, label = txt, colour = scenario, vjust = vj),
              hjust = -0.08, size = 3, fontface = "bold", inherit.aes = FALSE, show.legend = FALSE) +
    scale_fill_manual(values = c("10% smallest" = "#E69F00", "middle" = "grey70",
                                 "10 biggest" = "#7B3294"), name = "Municipality size") +
    scale_colour_manual(values = line_cols, name = "Linear fit (weighted)") +
    scale_size(range = c(1.1, 5), trans = "sqrt", guide = "none") +   # even the tiny municipalities stay visible
    guides(fill = guide_legend(override.aes = list(size = 3.5, alpha = 1))) +
    facet_wrap(~ lab, scales = "free_x", ncol = 3) +
    labs(x = NULL, y = "Relative excess births (2017-2025)",
         title = paste0("Unadjusted correlations (n = ", nrow(dat), " municipalities)")) +
    theme_minimal(base_size = 9) + theme(legend.position = "bottom")
  ggsave(file, p, width = 12, height = 2.9 * ceiling(length(vars) / 3) + 1.5, dpi = 200, bg = "white")
  invisible(p)
}
p_scatter <- scatter_scenarios(d_all, paste0(fig_path, "mun_corr_scatter.png"))
print(p_scatter)


################################################################################
## 4.-6. PARTIAL CORRELATIONS: before / after adjustment
##   mode "continuous" : adjust for continuous size / density
##   mode "decile_adj" : adjust for the DECILE GROUP of size / density
##   mode "decile_both": same, and the variable of interest is also replaced by its decile
################################################################################
adjusters <- c(pop_size = size_var, pop_density = dens_var)

run_block <- function(mode, weighted = TRUE){   # weighted = FALSE: every municipality counts equally
  bind_rows(lapply(names(datasets), function(trim){
    dd <- datasets[[trim]]
    y  <- dd$rel_exc; w <- if (weighted) dd$n_pop else rep(1, nrow(dd))
    bind_rows(lapply(names(adjusters), function(adj){
      zv <- adjusters[[adj]]
      z  <- dd[[zv]]
      z  <- if (mode == "continuous") { if (log_adjust) log10(z) else z }
            else factor(decile(z, w))                         # decile group of the adjuster
      bind_rows(lapply(vars, function(v){
        x <- dd[[v]]
        if (mode == "decile_both") x <- decile(x, w)           # variable of interest in deciles
        data.frame(mode = paste0(mode, ifelse(weighted, "", "_unweighted")), sample = trim, adjusted_for = adj, variable = v,
                   n_mun    = sum(is.finite(x) & is.finite(y) & is.finite(w)),
                   r_before = wcor(x, y, w),
                   r_after  = if (v == zv) NA_real_ else wpcor(x, y, z, w))
      }))
    }))
  }))
}

# wide table: one row per variable; for each sample (all / trimmed): r before, and r after
# adjusting for size and for density
wide_table <- function(res){
  res %>%
    dplyr::mutate(r_before = round(r_before, 3), r_after = round(r_after, 3)) %>%
    pivot_wider(id_cols = variable,
                names_from = c(sample, adjusted_for),
                values_from = c(r_before, r_after),
                names_glue = "{.value}_{sample}_{adjusted_for}") %>%
    # r_before is identical for both adjusters within a sample: keep one column per sample
    dplyr::select(variable,
                  before_all     = r_before_all_pop_size,
                  after_all_size = r_after_all_pop_size,
                  after_all_dens = r_after_all_pop_density,
                  before_trim    = r_before_trimmed_pop_size,
                  after_trim_size = r_after_trimmed_pop_size,
                  after_trim_dens = r_after_trimmed_pop_density,
                  before_nobig    = r_before_no_biggest_pop_size,
                  after_nobig_size = r_after_no_biggest_pop_size,
                  after_nobig_dens = r_after_no_biggest_pop_density) %>%
    arrange(desc(abs(before_all)))
}

blocks <- list(
  continuous  = run_block("continuous"),     # 4. adjust for continuous size / density
  decile_adj  = run_block("decile_adj"),     # 5. adjust for decile group of size / density
  decile_both = run_block("decile_both"),    # 6. + variable of interest in deciles
  decile_both_unweighted = run_block("decile_both", weighted = FALSE)   # 6b. same, NOT population-weighted
)
titles <- c(continuous  = "4. Partial correlation - continuous adjustment",
            decile_adj  = "5. Partial correlation - adjustment by decile group (size / density)",
            decile_both = "6. Partial correlation - decile adjustment AND variable of interest in deciles",
            decile_both_unweighted = "6b. Same as 6 but UNWEIGHTED (every municipality counts equally)")

for (b in names(blocks)){
  cat("\n\n==", titles[[b]], "==\n",
      "(before_* = unadjusted r; after_*_size / _dens = partial r adjusting for population size / density;",
      " all = all municipalities, trim = without the ", 100 * low_pop_share, "% smallest,",
      " nobig = without the ", n_biggest, " biggest)\n", sep = "")
  tab <- wide_table(blocks[[b]])
  print(as.data.frame(tab), row.names = FALSE)
  write.csv(tab, paste0(res_path, save.date, "_", mod_name, "_seedid", seed_id,
                        "_mun_correlations_", b, "_", min(year_range), "_", max(year_range), ".csv"),
            row.names = FALSE)
}
write.csv(bind_rows(blocks),
          paste0(res_path, save.date, "_", mod_name, "_seedid", seed_id,
                 "_mun_correlations_all_blocks_long.csv"), row.names = FALSE)


################################################################################
## 7. VISUAL SUMMARY OF THE TABLES (dot plots: before vs after adjustment)
################################################################################
# ONE figure for the three blocks, one common x scale.
#   rows   = block (4 continuous / 5 decile adjustment / 6 decile adjustment + variable in deciles)
#   colour = type of municipalities kept (all | without the smallest 10%)
#   shape  = 3 categories: unadjusted | adjusted for population size | adjusted for population density
#   each colour is shifted slightly up/down so that the colours never overlap;
#   thin lines join the unadjusted estimate to each adjusted one
block_labels <- c(continuous  = "4. Continuous adjustment",
                  decile_adj  = "5. Adjusted by decile group",
                  decile_both = "6. Decile adjustment + variable in deciles",
                  decile_both_unweighted = "6b. Same as 6, unweighted")
est_levels <- c("Unadjusted", "Adjusted for population size", "Adjusted for population density")
plot_all_blocks <- function(blocks, shift = 0.22){
  long <- bind_rows(lapply(names(blocks), function(b) blocks[[b]] %>% dplyr::mutate(block = b))) %>%
    dplyr::mutate(
      block      = factor(block, levels = names(block_labels), labels = block_labels),
      sample_lab = factor(sample, levels = c("all", "trimmed", "no_biggest"),
                          labels = c("All municipalities",
                                     paste0("Without the ", 100 * low_pop_share, "% smallest"),
                                     paste0("Without the ", n_biggest, " biggest"))))
  # variables ordered by their unadjusted correlation (continuous block, full sample)
  ord <- blocks[["continuous"]] %>% filter(sample == "all", adjusted_for == "pop_size") %>%
    arrange(abs(r_before)) %>% pull(variable)
  long <- long %>%
    dplyr::mutate(y = as.numeric(factor(variable, levels = ord)) +
                      c(all = shift, trimmed = 0, no_biggest = -shift)[sample])   # vertical shift per colour
  # the three estimates per variable / sample / block
  unadj <- long %>% filter(adjusted_for == "pop_size") %>%
    dplyr::transmute(block, sample_lab, y, variable, r = r_before, estimate = est_levels[1])
  adj   <- long %>%
    dplyr::transmute(block, sample_lab, y, variable, r = r_after,
                     estimate = ifelse(adjusted_for == "pop_size", est_levels[2], est_levels[3]))
  pts <- bind_rows(unadj, adj) %>% filter(is.finite(r)) %>%
    dplyr::mutate(estimate = factor(estimate, levels = est_levels))
  seg <- adj %>% filter(is.finite(r)) %>%
    left_join(unadj %>% dplyr::select(block, sample_lab, variable, r0 = r),
              by = c("block", "sample_lab", "variable"))
  cols <- c("#0072B2", "#D55E00", "#009E73"); names(cols) <- levels(long$sample_lab)
  ggplot() +
    geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.4) +
    geom_segment(data = seg, aes(x = r0, xend = r, y = y, yend = y, colour = sample_lab),
                 linewidth = 0.4, alpha = 0.45) +
    geom_point(data = pts, aes(r, y, colour = sample_lab, shape = estimate), size = 2.4) +
    scale_colour_manual(values = cols, name = "Municipalities kept") +
    scale_shape_manual(values = c(16, 17, 15), name = NULL, breaks = est_levels,
                       labels = est_levels) +
    scale_y_continuous(breaks = seq_along(ord), labels = ord, name = NULL) +
    facet_wrap(~ block, ncol = 2) +                      # two columns, same x scale in every panel
    labs(x = "Correlation with the relative excess of births (2017-2025); population-weighted, except panel 6b (unweighted)") +
    theme_bw() +                                         # default theme
    theme(legend.position = "bottom", legend.box = "vertical")
}

p_summary <- plot_all_blocks(blocks)
ggsave(paste0(fig_path, "mun_corr_partial_summary.png"), p_summary,
       width = 14, height = 2 * (0.5 * length(vars) + 0.8) + 1.5, dpi = 200, bg = "white")
print(p_summary)


################################################################################
## 8. ONE-PANEL FIGURE: unadjusted vs adjusted for density, with confidence intervals
##    - continuous adjustment (as block 4), all municipalities, population-weighted
##    - population size and density themselves are not shown (y axis)
##    - 95% CI = percentile bootstrap over municipalities (re-draws the municipalities with
##      replacement, recomputes the weighted correlation and the weighted partial correlation)
################################################################################
boot_B   <- 500          # number of bootstrap draws (increase for smoother intervals)
ci_shift <- 0.15         # vertical shift between unadjusted and adjusted
vars_ci  <- setdiff(vars, c(dens_var, size_var))      # density and population removed

dd_ci <- d_all
z_ci  <- if (log_adjust) log10(dd_ci[[dens_var]]) else dd_ci[[dens_var]]
est_fun <- function(idx){
  w <- dd_ci$n_pop[idx]; y <- dd_ci$rel_exc[idx]; z <- z_ci[idx]
  t(vapply(vars_ci, function(v){
    x <- dd_ci[[v]][idx]
    c(before = wcor(x, y, w), after = wpcor(x, y, z, w))
  }, numeric(2)))
}
set.seed(1)
est0  <- est_fun(seq_len(nrow(dd_ci)))
boots <- lapply(seq_len(boot_B), function(b) est_fun(sample.int(nrow(dd_ci), replace = TRUE)))
ci_q  <- function(col) t(sapply(seq_along(vars_ci), function(i)
  quantile(sapply(boots, function(m) m[i, col]), c(0.025, 0.975), na.rm = TRUE, names = FALSE)))
ci_b  <- ci_q("before"); ci_a <- ci_q("after")

ci_df <- bind_rows(
  data.frame(variable = vars_ci, estimate = "Unadjusted",
             r = est0[, "before"], lwb = ci_b[, 1], upb = ci_b[, 2]),
  data.frame(variable = vars_ci, estimate = "Adjusted for population density",
             r = est0[, "after"],  lwb = ci_a[, 1], upb = ci_a[, 2])) %>%
  dplyr::mutate(estimate = factor(estimate, levels = c("Unadjusted", "Adjusted for population density")))
ord_ci <- ci_df %>% filter(estimate == "Unadjusted") %>% arrange(abs(r)) %>% pull(variable)
ci_df <- ci_df %>%
  dplyr::mutate(y = as.numeric(factor(variable, levels = ord_ci)) +
                    ifelse(estimate == "Unadjusted", ci_shift, -ci_shift))

p_ci <- ggplot(ci_df, aes(r, y, colour = estimate)) +
  geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.4) +
  geom_segment(aes(x = lwb, xend = upb, yend = y), linewidth = 0.7) +      # 95% CI
  geom_point(size = 2.6) +
  scale_colour_manual(values = c("Unadjusted" = "#0072B2",
                                 "Adjusted for population density" = "#D55E00"), name = NULL) +
  scale_y_continuous(breaks = seq_along(ord_ci), labels = ord_ci, name = NULL) +
  labs(x = paste0("Weighted correlation with the relative excess of births (2017-2025)\n",
                  "95% bootstrap confidence interval (", boot_B, " draws)"),
       title = "Continuous adjustment for population density, all municipalities") +
  theme_bw() +
  theme(legend.position = "bottom")
ggsave(paste0(fig_path, "mun_corr_density_adjusted_ci.png"), p_ci,
       width = 8, height = 0.55 * length(vars_ci) + 2, dpi = 200, bg = "white")
print(p_ci)
write.csv(ci_df %>% dplyr::select(variable, estimate, r, lwb, upb),
          paste0(res_path, save.date, "_", mod_name, "_seedid", seed_id,
                 "_mun_correlations_density_adjusted_ci.csv"), row.names = FALSE)


################################################################################
## 9. SAME FIGURE, BUT WITH THE POSTERIOR OF THE EXCESS (credible intervals)
##    For each posterior draw: relative excess per municipality (sum n_exc / sum n_pred, 2017-2025),
##    then the weighted correlation and the weighted partial correlation (adjusted for density).
##    The draws are then aggregated: point = posterior median, interval = 2.5% - 97.5% quantiles.
##    (This propagates the uncertainty of the excess estimates; the bootstrap in section 8
##     instead propagates the sampling variability of the municipalities.)
################################################################################
rel_draws <- excess_birth_year_mun_draw_df %>%
  filter(year %in% year_range) %>%
  group_by(mun_id, draw) %>%
  dplyr::summarise(rel_exc = sum(n_exc) / sum(n_pred), .groups = "drop") %>%
  pivot_wider(id_cols = mun_id, names_from = draw, values_from = rel_exc)
Y_all <- as.matrix(rel_draws[, -1])                       # municipalities x draws
Y_all <- Y_all[match(d_all$mun_id, rel_draws$mun_id), , drop = FALSE]   # same order as d_all

# weighted correlation / partial correlation of ONE variable x with ALL draws at once (vectorised)
post_cor <- function(x, z, w, Y){
  ok <- is.finite(x) & is.finite(z) & is.finite(w) & rowSums(!is.finite(Y)) == 0
  x <- x[ok]; z <- z[ok]; w <- w[ok]; Y <- Y[ok, , drop = FALSE]
  w <- w / sum(w)
  xc <- x - sum(w * x); zc <- z - sum(w * z)
  Yc <- sweep(Y, 2, colSums(w * Y))
  r_before <- colSums(w * xc * Yc) / sqrt(sum(w * xc^2) * colSums(w * Yc^2))
  b   <- colSums(w * zc * Yc) / sum(w * zc^2)             # weighted regression of each draw on z
  rYc <- Yc - outer(zc, b)                                # residuals of the excess given z
  rx  <- xc - (sum(w * zc * xc) / sum(w * zc^2)) * zc     # residuals of x given z
  r_after <- colSums(w * rx * rYc) / sqrt(sum(w * rx^2) * colSums(w * rYc^2))
  list(before = r_before, after = r_after)
}

z_post <- if (log_adjust) log10(d_all[[dens_var]]) else d_all[[dens_var]]
post <- lapply(vars_ci, function(v) post_cor(d_all[[v]], z_post, d_all$n_pop, Y_all))
names(post) <- vars_ci
qfun <- function(x) c(r = median(x), lwb = quantile(x, 0.025, names = FALSE),
                      upb = quantile(x, 0.975, names = FALSE))

cri_df <- bind_rows(lapply(vars_ci, function(v){
  rbind(data.frame(variable = v, estimate = "Unadjusted",                       t(qfun(post[[v]]$before))),
        data.frame(variable = v, estimate = "Adjusted for population density",  t(qfun(post[[v]]$after))))
})) %>%
  dplyr::mutate(estimate = factor(estimate, levels = c("Unadjusted", "Adjusted for population density")))
ord_cri <- cri_df %>% filter(estimate == "Unadjusted") %>% arrange(abs(r)) %>% pull(variable)
cri_df <- cri_df %>%
  dplyr::mutate(y = as.numeric(factor(variable, levels = ord_cri)) +
                    ifelse(estimate == "Unadjusted", ci_shift, -ci_shift))

p_cri <- ggplot(cri_df, aes(r, y, colour = estimate)) +
  geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.4) +
  geom_segment(aes(x = lwb, xend = upb, yend = y), linewidth = 0.7) +      # 95% credible interval
  geom_point(size = 2.6) +
  scale_colour_manual(values = c("Unadjusted" = "#0072B2",
                                 "Adjusted for population density" = "#D55E00"), name = NULL) +
  scale_y_continuous(breaks = seq_along(ord_cri), labels = ord_cri, name = NULL) +
  labs(x = paste0("Weighted correlation with the relative excess of births (2017-2025)\n",
                  "posterior median and 95% credible interval (", ncol(Y_all), " draws)"),
       title = "Continuous adjustment for population density, all municipalities (posterior)") +
  theme_bw() +
  theme(legend.position = "bottom")
ggsave(paste0(fig_path, "mun_corr_density_adjusted_cri.png"), p_cri,
       width = 8, height = 0.55 * length(vars_ci) + 2, dpi = 200, bg = "white")
print(p_cri)
write.csv(cri_df %>% dplyr::select(variable, estimate, r, lwb, upb),
          paste0(res_path, save.date, "_", mod_name, "_seedid", seed_id,
                 "_mun_correlations_density_adjusted_cri.csv"), row.names = FALSE)
