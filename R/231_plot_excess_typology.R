# Relative excess births by the nine categories of the urban-rural typology of the municipalities (FSO municipal typology 2020, 9 types)
# excess_by_ntiles_df: output of excess_by_ntiles(); childless_plot: TRUE/FALSE, as in the decile figure
# The categories are ranked by their FSO code (11, 12, 13, 21, 22, 23, 31, 32, 33), see typology_labels
plot_excess_typology = function(excess_by_ntiles_df, childless_plot){
  typology_labels = c("Urban, large agglomeration", "Urban, medium agglomeration", "Urban, small or no agglomeration",
                      "Peri-urban, high density", "Peri-urban, medium density", "Peri-urban, low density",
                      "Rural centre", "Centrally located rural", "Peripheral rural")
  excess_by_ntiles_df %>%
    filter(explanatory_var == "urban_rural_type2_ntile", childless == childless_plot, !is.na(ntile)) %>%   # the aggregated Appenzell (31010) has no category
    ggplot(aes(x = factor(ntile, levels = 1:9, labels = typology_labels), y = rel_exc_mean, ymin = rel_exc_lwb, ymax = rel_exc_upb)) +
    geom_hline(aes(yintercept = 0), linetype = 2) +
    geom_pointrange() +
    scale_y_continuous(name = "Relative excess birth", labels = scales::percent) +
    labs(x = NULL) +
    theme(axis.text.x = element_text(angle = 40, hjust = 1))
}
