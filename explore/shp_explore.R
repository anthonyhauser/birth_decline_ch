################################################################################
# Quick exploration of the Swiss Household Panel (SHP) variables we may keep.
# Input : savepoint/cleaned_shp_p_df.RDS  (made by shp_raw.R / R/006_load_shp_data.R)
# Output: explore/shp_explore_*.png
# Run from the project root:  source("explore/shp_explore.R")
################################################################################
source("R/000_setup.R")      # code_root_path + packages (dplyr, tidyr, ggplot2, ...)

p_df <- readRDS(paste0(code_root_path, "savepoint/cleaned_shp_p_df.RDS"))

## ---- variables kept (group / label) -----------------------------------------
shp_vars <- tibble::tribble(
  ~var,   ~group,                         ~label,
  "pp20", "Gender attitudes",             "Women penalized in Switzerland",    # 0 not at all penalized .. 10 strongly: "...in Switzerland women are penalized compared with men in certain areas"
  "pp21", "Gender attitudes",             "Personally penalized vs opposite sex",    # 0 .. 10: "Do you, in your everyday life, feel penalized compared with the opposite sex"
  "pp22", "Gender attitudes",             "Favours more steps to promote women",    # 0 not at all in favour .. 10 totally: "...Switzerland taking more steps to ensure the promotion of women"
  # (pp23 "Personal action" left out: 3 gender variables kept; 0 not at all possible .. 10 totally possible:
  #  "In your own relationships with the opposite sex ... something can be done to increase equality")
  # Family preferences/opinions (pd82, pd90-pd95): commented out below; remove the "# " to add them back.
  "pd80", "Children wanted",              "Total number of children wanted",    # "All in all, how many children would you like to have?" (incl. adopted and children already born); numeric, capped at 10
  # "pd82", "Family preferences/opinions",  "Ideal family size",    # only asked in 2002-2005: not kept
  # "pd90", "Family preferences/opinions",  "Marriage is an outdated institution",
  "pd91", "Family preferences/opinions",  "Job preserves independence",
  "pd92", "Family preferences/opinions",  "Child suffers with working mother",
  # "pd93", "Family preferences/opinions",  "Child suffers with unmarried parents",
  # "pd94", "Family preferences/opinions",  "Happiness of child with single parent",
  # "pd95", "Family preferences/opinions",  "Happiness of child with same-sex parents"
)

## ---- women aged 15-50 at the interview, long format -------------------------
long_df <- p_df %>%
  filter(sex == "woman", age >= 15, age <= 50) %>%
  dplyr::select(idpers, year, age, all_of(shp_vars$var)) %>%
  tidyr::pivot_longer(-c(idpers, year, age), names_to = "var", values_to = "value") %>%
  filter(!is.na(value)) %>%
  dplyr::mutate(value = as.numeric(value)) %>%
  left_join(shp_vars, by = "var") %>%
  dplyr::mutate(birth_year = year - age,
                cohort = cut(birth_year, c(1948, 1969, 1979, 1989, 2010),
                             labels = c("1949-69", "1970-79", "1980-89", "1990+")))

## ---- 1. number of answers per year (to see where the data are thin) ---------
n_df <- long_df %>% count(group, label, year)
p_n <- ggplot(n_df, aes(year, n, colour = label)) +
  geom_line() + geom_point() +
  expand_limits(y = 0) +
  facet_wrap(~group, ncol = 1) +
  labs(x = NULL, y = "Number of answers (women 15-50)", colour = NULL) +
  theme_bw() + theme(legend.position = "bottom")
print(p_n)
ggsave("explore/shp_explore_n.png", p_n, width = 9, height = 10, dpi = 150, bg = "white")

## ---- 2. mean by year with 95% CI (n >= 30 answers) --------------------------
mean_df <- long_df %>%
  group_by(group, label, year) %>%
  dplyr::summarise(n = n(), mean = mean(value), se = sd(value) / sqrt(n), .groups = "drop") %>%
  filter(n >= 30)
p_mean <- ggplot(mean_df, aes(year, mean, colour = label, fill = label)) +
  geom_ribbon(aes(ymin = mean - 1.96 * se, ymax = mean + 1.96 * se), alpha = 0.15, colour = NA) +
  geom_line() + geom_point(size = 1.5) +
  facet_wrap(~group, ncol = 1, scales = "free_y") +
  labs(x = NULL, y = "Mean (women 15-50)", colour = NULL, fill = NULL) +
  theme_bw() + theme(legend.position = "bottom")
print(p_mean)
ggsave("explore/shp_explore_mean.png", p_mean, width = 9, height = 10, dpi = 150, bg = "white")

## ---- 2b. raw mean by year, one panel per variable ---------------------------
p_mean_var <- ggplot(mean_df, aes(year, mean)) +
  geom_ribbon(aes(ymin = mean - 1.96 * se, ymax = mean + 1.96 * se), alpha = 0.2) +
  geom_line() + geom_point(size = 1.2) +
  facet_wrap(~label, scales = "free_y", ncol = 2) +
  labs(x = NULL, y = "Mean (women 15-50)") +
  theme_bw()
print(p_mean_var)
ggsave("explore/shp_explore_mean_by_variable.png", p_mean_var, width = 9, height = 10, dpi = 150, bg = "white")

## ---- 3. generational (cohort) or temporal (period)? -------------------------
# Mean by birth cohort. Read the two plots together:
#  * lines of the cohorts on top of each other when x = YEAR      -> PERIOD effect (everybody changes together)
#  * lines of the cohorts on top of each other when x = AGE       -> AGE effect
#  * parallel lines at different levels (flat over year)          -> COHORT (generational) effect
# (age = year - birth year, so the three cannot be separated formally; this is a diagnostic.)
coh_df <- long_df %>%
  group_by(group, label, cohort, year) %>%
  dplyr::summarise(n = n(), age = mean(age), mean = mean(value), .groups = "drop") %>%
  filter(n >= 30)
for(g in unique(coh_df$group)){
  p_year <- coh_df %>% filter(group == g) %>%
    ggplot(aes(year, mean, colour = cohort)) + geom_line() + geom_point(size = 1.2) +
    facet_wrap(~label, scales = "free_y") + theme_bw() +
    labs(title = paste(g, "- by birth cohort, x = calendar year"), x = NULL, y = "Mean", colour = "Birth cohort")
  p_age <- coh_df %>% filter(group == g) %>%
    ggplot(aes(age, mean, colour = cohort)) + geom_line() + geom_point(size = 1.2) +
    facet_wrap(~label, scales = "free_y") + theme_bw() +
    labs(title = paste(g, "- by birth cohort, x = age"), x = "Age (mean in the cell)", y = "Mean", colour = "Birth cohort")
  pp <- cowplot::plot_grid(p_year, p_age, ncol = 1)
  print(pp)
  ggsave(paste0("explore/shp_explore_cohort_", gsub("[^A-Za-z]+", "_", g), ".png"),
         pp, width = 10, height = 9, dpi = 150, bg = "white")
}

## ---- 4. within-person change vs difference between generations --------------
# within  : slope of the answer on calendar year, using only changes WITHIN each woman (period + ageing)
# between : slope of the woman's average answer on her birth year (older vs younger generations)
# both per 10 years. If |between| is large and |within| small -> generational; the reverse -> temporal.
eff_df <- long_df %>%
  group_by(label, idpers) %>% filter(n() >= 2) %>%
  dplyr::mutate(value_w = value - mean(value), year_w = year - mean(year)) %>% ungroup() %>%
  group_by(label) %>%
  dplyr::summarise(within_per_10y = 10 * sum(value_w * year_w) / sum(year_w^2),
                   n_women = n_distinct(idpers), .groups = "drop") %>%
  left_join(long_df %>% group_by(label, idpers) %>%
              dplyr::summarise(m = mean(value), by = mean(birth_year), .groups = "drop") %>%
              group_by(label) %>%
              dplyr::summarise(between_per_10y_of_birth = 10 * coef(lm(m ~ by))[2], .groups = "drop"),
            by = "label")
print(as.data.frame(eff_df))
write.csv(eff_df, "explore/shp_explore_within_between.csv", row.names = FALSE)

## ---- 5. age + period + cohort: three models compared with AIC ---------------
# For each variable (continuous answer, linear mixed model with a random intercept per woman,
# fitted by maximum likelihood so that AICs of different fixed effects are comparable):
#   M1 "age + period"            : age group + calendar year
#   M2 "age + cohort"            : age group + birth cohort
#   M3 "age + period + cohort curvature"   : all three. Because cohort = year - age, the LINEAR cohort trend is
#                                  not identifiable: it is removed (orthogonal-polynomial contrasts of
#                                  the cohort bands without the linear term), so only the cohort
#                                  CURVATURE is estimated, and any linear drift goes to period/age.
# Lower AIC = better. dAIC = AIC - best AIC of that variable; weight = Akaike weight.
# Age: 5-year groups; period: year (factor); cohort: 5-year birth bands.
library(nlme)

apc_df <- long_df %>%
  dplyr::mutate(age_g    = cut(age, seq(15, 50, 5), include.lowest = TRUE),
                period   = factor(year),
                cohort_g = cut(birth_year, seq(1945, 2010, 5)))

# design matrix of a model; redundant columns (if any) are dropped by a QR decomposition
apc_design <- function(dd, with_period, cohort = c("none", "factor", "curvature")){
  cohort <- match.arg(cohort)
  X <- model.matrix(~ age_g, dd)
  if(with_period) X <- cbind(X, model.matrix(~ period, dd)[, -1, drop = FALSE])
  cmat <- NULL
  if(cohort == "factor") X <- cbind(X, model.matrix(~ cohort_g, dd)[, -1, drop = FALSE])
  if(cohort == "curvature"){
    k <- nlevels(dd$cohort_g)
    if(k >= 3){
      cmat <- contr.poly(k)[, -1, drop = FALSE]                 # without the linear term (k-2 columns)
      colnames(cmat) <- paste0("cohort_curv", seq_len(ncol(cmat)))
      X <- cbind(X, cmat[as.integer(dd$cohort_g), , drop = FALSE])
    }
  }
  keep <- sort(qr(X)$pivot[seq_len(qr(X)$rank)])
  list(X = X[, keep, drop = FALSE], cmat = cmat)
}

# mixed model with a random intercept per woman; several optimisers are tried before giving up
fit_apc <- function(dd, X){
  d2 <- data.frame(y = dd$value, X[, -1, drop = FALSE], idpers = dd$idpers, check.names = FALSE)
  nm <- colnames(X)[-1]
  colnames(d2)[2:(ncol(d2) - 1)] <- paste0("x", seq_along(nm))
  f  <- reformulate(colnames(d2)[2:(ncol(d2) - 1)], response = "y")
  ctrls <- list(lmeControl(),
                lmeControl(opt = "optim", maxIter = 200, msMaxIter = 200),
                lmeControl(opt = "optim", maxIter = 500, msMaxIter = 500, tolerance = 1e-5, returnObject = TRUE))
  err <- NULL
  for(ct in ctrls){
    m <- tryCatch(lme(f, random = ~ 1 | idpers, data = d2, method = "ML", control = ct),
                  error = function(e){ err <<- conditionMessage(e); NULL })
    if(!is.null(m)){ names(m$coefficients$fixed) <- c("(Intercept)", nm); return(m) }
  }
  message("  fit failed: ", err)
  NULL
}

apc_models <- list("age + period"          = list(with_period = TRUE,  cohort = "none"),
                   "age + cohort"          = list(with_period = FALSE, cohort = "factor"),
                   "age + period + cohort curvature" = list(with_period = TRUE,  cohort = "curvature"))

apc_res <- list(); apc_period <- list(); apc_cohort <- list()
for(l in unique(apc_df$label)){
  dd <- apc_df %>% filter(label == l) %>% tidyr::drop_na(age_g, cohort_g) %>%
    dplyr::mutate(age_g = droplevels(age_g), cohort_g = droplevels(cohort_g), period = droplevels(period))
  for(mn in names(apc_models)){
    message(l, " | ", mn)
    dz <- apc_design(dd, apc_models[[mn]]$with_period, apc_models[[mn]]$cohort)
    m  <- fit_apc(dd, dz$X)
    apc_res[[paste(l, mn)]] <- data.frame(label = l, model = mn, n_obs = nrow(dd), n_women = n_distinct(dd$idpers),
                                          df = if(is.null(m)) NA_real_ else attr(logLik(m), "df"),
                                          AIC = if(is.null(m)) NA_real_ else AIC(m))
    # effects from the full model (period + cohort curvature)
    if(mn == "age + period + cohort curvature" && !is.null(m)){
      b <- fixef(m); V <- m$varFix; dimnames(V) <- list(names(b), names(b))
      pn <- grep("^period", names(b), value = TRUE)
      apc_period[[l]] <- rbind(data.frame(label = l, year = levels(dd$period)[1], est = 0, lwb = 0, upb = 0),
                               data.frame(label = l, year = sub("^period", "", pn), est = b[pn],
                                          lwb = b[pn] - 1.96 * sqrt(diag(V)[pn]),
                                          upb = b[pn] + 1.96 * sqrt(diag(V)[pn])))
      cn <- intersect(colnames(dz$cmat), names(b))
      if(length(cn) > 0){
        C  <- dz$cmat[, cn, drop = FALSE]
        se <- sqrt(rowSums((C %*% V[cn, cn, drop = FALSE]) * C))
        apc_cohort[[l]] <- data.frame(label = l, cohort = levels(dd$cohort_g), est = drop(C %*% b[cn]),
                                      se = se, lwb = drop(C %*% b[cn]) - 1.96 * se, upb = drop(C %*% b[cn]) + 1.96 * se)
      }
    }
  }
}
apc_res <- bind_rows(apc_res) %>%
  group_by(label) %>%
  dplyr::mutate(dAIC = AIC - min(AIC, na.rm = TRUE),
                weight = exp(-dAIC / 2) / sum(exp(-dAIC / 2), na.rm = TRUE)) %>%
  ungroup() %>%
  left_join(shp_vars %>% dplyr::select(label, group), by = "label")
print(as.data.frame(apc_res %>% dplyr::mutate(dplyr::across(c(AIC, dAIC, weight), ~ round(.x, 2)))))
write.csv(apc_res, "explore/shp_explore_apc_aic.csv", row.names = FALSE)

p_apc <- ggplot(apc_res, aes(dAIC, label, fill = model)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  labs(x = "AIC - best AIC of the variable (0 = best model)", y = NULL, fill = NULL) +
  theme_bw() + theme(legend.position = "bottom")
print(p_apc)
ggsave("explore/shp_explore_apc_aic.png", p_apc, width = 9, height = 8, dpi = 150, bg = "white")

## ---- 6. estimated period and cohort effects (model age + period + cohort) ----
# Period: difference vs the first year (age and cohort curvature held fixed). With the linear cohort
#         trend removed, any linear generational drift is, by construction, inside the period effect.
# Cohort: deviation of each birth band from a straight line (curvature only) -- NOT the full cohort
#         effect. A flat line at 0 means no non-linear generational pattern.
period_df <- bind_rows(apc_period) %>% dplyr::mutate(year = as.numeric(year)) %>%
  left_join(shp_vars %>% dplyr::select(label, group), by = "label")
p_period <- ggplot(period_df, aes(year, est)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
  geom_ribbon(aes(ymin = lwb, ymax = upb, fill = group), alpha = 0.2) +
  geom_line(aes(colour = group)) + geom_point(aes(colour = group), size = 1) +
  facet_wrap(~label, ncol = 2, scales = "free_y") +
  labs(x = NULL, y = "Period effect vs first year (answer scale 0-10), 95% CI") +
  theme_bw() + theme(legend.position = "none")
print(p_period)
ggsave("explore/shp_explore_period_effects.png", p_period, width = 9, height = 6, dpi = 150, bg = "white")

cohort_df <- bind_rows(apc_cohort) %>%
  dplyr::mutate(cohort = factor(cohort, levels = unique(cohort))) %>%
  left_join(shp_vars %>% dplyr::select(label, group), by = "label")
p_cohort <- ggplot(cohort_df, aes(cohort, est, group = label)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
  geom_ribbon(aes(ymin = lwb, ymax = upb, fill = group), alpha = 0.2) +
  geom_line(aes(colour = group)) + geom_point(aes(colour = group), size = 1) +
  facet_wrap(~label, ncol = 2, scales = "free_y") +
  labs(x = "Birth cohort (5-year bands)", y = "Cohort curvature (deviation from linear trend), 95% CI") +
  theme_bw() + theme(legend.position = "none", axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 8))
print(p_cohort)
ggsave("explore/shp_explore_cohort_effects.png", p_cohort, width = 9, height = 6, dpi = 150, bg = "white")
write.csv(period_df, "explore/shp_explore_period_effects.csv", row.names = FALSE)
write.csv(cohort_df, "explore/shp_explore_cohort_effects.csv", row.names = FALSE)
