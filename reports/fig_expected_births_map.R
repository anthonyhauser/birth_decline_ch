################################################################################
# Map of the EXPECTED number of births in 2025 by municipality (counterfactual
# from the model, median over posterior draws). No lake, no frame, no legend.
# Output: figure/fig_expected_births_map.png (same 10 x 6 in format as fig3.png),
# which is picked up by manuscript/method_schematic2.tex (Municipality-level box).
#
# Run from the project root:  source("reports/fig_expected_births_map.R")
################################################################################

source("R/000_setup.R")      # provides new_mun_sf, packages (dplyr, ggplot2, sf), code_root_path

## ---- config (same conventions as reports/mun_correlations.R) ----------------
map_year  <- 2025
save.date <- "20260625"
mod_name  <- "mod8_2025"     # main model: all citizenships, all parities
seed_id   <- 1
res_path  <- paste0(code_root_path, "results/2025/")

## ---- expected births per municipality ---------------------------------------
draws <- readRDS(paste0(res_path, save.date, "_", mod_name, "_seedid", seed_id,
                        "_excess_birth_year_mun_draw_df.RDS"))

exp_mun_df <- draws %>%
  filter(year == map_year) %>%
  group_by(mun_id, draw) %>%
  dplyr::summarise(n_pred = sum(n_pred), .groups = "drop") %>%   # expected births, all ages, per draw
  group_by(mun_id) %>%
  dplyr::summarise(n_exp = median(n_pred), .groups = "drop") %>% # median over draws
  dplyr::mutate(mun_id = as.numeric(mun_id))

## ---- map (lake removed: it is simply not drawn) ------------------------------
map_sf <- exp_mun_df %>%
  left_join(new_mun_sf %>% dplyr::mutate(mun_id = as.numeric(mun_id)), by = "mun_id") %>%
  st_as_sf()

# Grey areas = municipalities whose fill is NA: log10 of an expected number of births of 0 (or a
# missing value) is not finite. They have (almost) no expected births, so give them the lightest
# colour instead of grey.
n_bad <- sum(!is.finite(log10(map_sf$n_exp)))
message(n_bad, " municipalities with 0/NA expected births -> lightest colour")
min_pos <- min(map_sf$n_exp[map_sf$n_exp > 0], na.rm = TRUE)
map_sf$n_exp[!is.finite(log10(map_sf$n_exp))] <- min_pos

## ---- the three biggest cities: dot + leader line + name (same logic/offsets as fig3) ----
# One colour per city (blue / green / purple: visible on the orange-red fill, colour-blind friendly).
# The SAME three colours are used for the three curves of "Municipal excess/deficit" in
# manuscript/method_schematic2.tex (colours cZur, cGen, cBas) -- change both together.
mpc <- 15000                 # metres of map per cm of the figure (tune like in figures.qmd)
city_offsets <- tibble::tribble(
  ~mun_name2, ~label,   ~dx_cm, ~dy_cm, ~hjust, ~col,
  "Genève",   "Geneva",    1.0,   -0.4,      0,   "#009E73",   # green
  "Basel",    "Basel",    -0.5,    0.5,      1,   "#7B3294",   # purple
  "Zürich",   "Zurich",   -1.4,    2.9,      1,   "#0057B8"    # blue
)
city_xy <- new_mun_sf %>%
  filter(mun_name2 %in% city_offsets$mun_name2) %>%
  group_by(mun_name2) %>% dplyr::summarise(.groups = "drop") %>%
  sf::st_point_on_surface() %>%
  dplyr::mutate(cx = sf::st_coordinates(.)[, 1], cy = sf::st_coordinates(.)[, 2]) %>%
  sf::st_drop_geometry() %>%
  left_join(city_offsets, by = "mun_name2") %>%
  dplyr::mutate(lx = cx + dx_cm * mpc, ly = cy + dy_cm * mpc)

# light orange -> dark red (same colours as the age-15 / age-50 curves of the schematic);
# log scale because municipality sizes are very skewed
fig_exp <- ggplot(map_sf) +
  geom_sf(aes(fill = n_exp), color = NA) +
  scale_fill_gradient(low = "#FBE3C2", high = "#9E2B25", trans = "log10",
                      guide = "none", na.value = "#FBE3C2") +   # no legend; NA = lightest colour (never grey)
  # leader line = white halo underneath + coloured line on top (readable on light and dark fill)
  geom_segment(data = city_xy, aes(x = cx, y = cy, xend = lx, yend = ly),
               inherit.aes = FALSE, linewidth = 3.2, colour = "white") +
  geom_segment(data = city_xy, aes(x = cx, y = cy, xend = lx, yend = ly, colour = col),
               inherit.aes = FALSE, linewidth = 1.4) +
  geom_point(data = city_xy, aes(x = cx, y = cy), inherit.aes = FALSE,
             shape = 19, size = 7, colour = "white") +           # halo for the dot
  geom_point(data = city_xy, aes(x = cx, y = cy, colour = col), inherit.aes = FALSE,
             shape = 19, size = 5) +
  # names sit outside the map (white background), bold, in the city's colour.
  # sizes are large on purpose: the PNG is shrunk to ~4.8 cm in the schematic (x0.19)
  geom_text(data = city_xy, aes(x = lx, y = ly, label = label, hjust = hjust, colour = col),
            inherit.aes = FALSE, vjust = 0.5, size = 10, fontface = "bold") +
  scale_colour_identity() +
  coord_sf(clip = "off") +                                       # labels may sit outside the map
  theme_void() +
  theme(legend.position = "none")

ggsave(paste0(code_root_path, "figure/fig_expected_births_map.png"),
       plot = fig_exp, width = 10, height = 6, units = "in", dpi = 600)
