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
  "pp20", "Gender attitudes",             "Women in general penalized",
  "pp21", "Gender attitudes",             "Personally penalized",
  "pp22", "Gender attitudes",             "In favour of measures",
  # (pp23 "Personal action" left out: 3 gender variables kept)
  "pd80", "Children wanted",              "Total number of children wanted",
  "pd82", "Family preferences/opinions",  "Ideal family size",
  "pd90", "Family preferences/opinions",  "Marriage is an outdated institution",
  "pd91", "Family preferences/opinions",  "Job preserves independence",
  "pd92", "Family preferences/opinions",  "Child suffers with working mother",
  "pd93", "Family preferences/opinions",  "Child suffers with unmarried parents",
  "pd94", "Family preferences/opinions",  "Happiness of child with single parent",
  "pd95", "Family preferences/opinions",  "Happiness of child with same-sex parents"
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
#   M3 "age + period + cohort"   : all three; because cohort = year - age, some columns are
#                                  redundant -> they are dropped (QR), i.e. only the identifiable
#                                  (non-linear) part of the cohort effect is kept
# Lower AIC = better. dAIC = AIC - best AIC of that variable; weight = Akaike weight.
# Age: 5-year groups; period: year (factor); cohort: 5-year birth bands.
library(nlme)

apc_df <- long_df %>%
  dplyr::mutate(age_g    = cut(age, seq(15, 50, 5), include.lowest = TRUE),
                period   = factor(year),
                cohort_g = cut(birth_year, seq(1945, 2010, 5)))

fit_aic <- function(dd, rhs){
  X <- model.matrix(rhs, dd)                       # intercept, then the terms in the given order
  X <- X[, qr(X)$pivot[seq_len(qr(X)$rank)], drop = FALSE]    # drop redundant columns
  X <- X[, order(match(colnames(X), colnames(model.matrix(rhs, dd)))), drop = FALSE]
  colnames(X) <- paste0("x", seq_len(ncol(X)))
  d2 <- data.frame(y = dd$value, X[, -1, drop = FALSE], idpers = dd$idpers)
  f  <- reformulate(colnames(d2)[2:(ncol(d2) - 1)], response = "y")
  m  <- tryCatch(lme(f, random = ~ 1 | idpers, data = d2, method = "ML"), error = function(e) NULL)
  if(is.null(m)) return(data.frame(df = NA_real_, AIC = NA_real_))
  data.frame(df = attr(logLik(m), "df"), AIC = AIC(m))
}
mods <- list("age + period"          = ~ age_g + period,
             "age + cohort"          = ~ age_g + cohort_g,
             "age + period + cohort" = ~ age_g + period + cohort_g)

apc_res <- bind_rows(lapply(unique(apc_df$label), function(l){
  dd <- apc_df %>% filter(label == l) %>% tidyr::drop_na(age_g, cohort_g) %>%
    dplyr::mutate(age_g = droplevels(age_g), cohort_g = droplevels(cohort_g), period = droplevels(period))
  bind_rows(lapply(names(mods), function(mn)
    cbind(label = l, model = mn, n_obs = nrow(dd), n_women = n_distinct(dd$idpers), fit_aic(dd, mods[[mn]]))))
})) %>%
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
