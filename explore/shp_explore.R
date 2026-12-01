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
  dplyr::select(idpers, year, all_of(shp_vars$var)) %>%
  tidyr::pivot_longer(-c(idpers, year), names_to = "var", values_to = "value") %>%
  filter(!is.na(value)) %>%
  dplyr::mutate(value = as.numeric(value)) %>%
  left_join(shp_vars, by = "var")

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
