# ============================================================================
# 04_visualization.R - Generate Figures
# ============================================================================
# This script generates all publication-ready figures.
#
# Prerequisites:
#   - Run 00_setup.R through 03_classification.R first
#
# Outputs:
#   - Figure 2: ART ANOVA results
#   - Figure 3: ANCOVA results
#   - Figure 4: ROC curves and metrics
#   - Figure 5: Feature space visualization
#   - Supplementary correlation figures
#
# Usage:
#   source("scripts/04_visualization.R")
# ============================================================================

message("=== Generating Figures ===\n")

# ============================================================================
# Figure 2: ART ANOVA Results (Interaction Plot + Boxplot)
# ============================================================================

message("--- Figure 2: ART ANOVA Results ---\n")

# Panel A: Interaction Plot
p_2A <- plot_interaction(df_long2, measure_type = "intra_out_ratio") +
  ggplot2::annotate("text", x = 3,
                    y = max(df_long2 %>%
                              filter(measure_type == "intra_out_ratio") %>%
                              pull(value), na.rm = TRUE) * 0.95,
                    label = "ART ANOVA - Pathology x Condition: p < 0.001",
                    size = 3.5, fontface = "italic") +
  ggplot2::labs(tag = "A")

# Panel B: Boxplot
p_2B <- plot_condition_boxplot(df_long2, measure_type = "intra_out_ratio") +
  ggplot2::labs(tag = "B")

# Combine
fig2 <- p_2A / p_2B +
  patchwork::plot_layout(guides = "collect") &
  ggplot2::theme(legend.position = "right")

save_figure(fig2, file.path(OUTPUT_PATH, "Figure2_ART_ANOVA"),
            width = 10, height = 10)

# ============================================================================
# Figure 3: ANCOVA Results
# ============================================================================

message("--- Figure 3: ANCOVA Results ---\n")

# Load summary if not in memory
if (!exists("summary_rank_df")) {
  summary_rank_df <- readRDS(file.path(OUTPUT_PATH, "rank_ancova_summary.rds"))
}

# Panel A: Violin Theta Spike
theta_spike_data <- df_long2 %>%
  filter(measure_type == "intra_out_ratio",
         frequency == "theta",
         condition == "spike") %>%
  drop_na(value) %>%
  mutate(Pathology = factor(Pathology, levels = c("FCD1", "FCD2plus", "HS", "GLIAL", "NEGATIVE")))

my_comparisons <- list(
  c("FCD1", "FCD2plus"),
  c("FCD1", "HS"),
  c("HS", "NEGATIVE"),
  c("GLIAL", "HS")
)

p_3A <- ggpubr::ggviolin(theta_spike_data, x = "Pathology", y = "value",
                          fill = "Pathology", palette = "nejm",
                          add = "boxplot", add.params = list(fill = "white", width = 0.1)) +
  ggpubr::stat_compare_means(comparisons = my_comparisons, label = "p.signif",
                              method = "wilcox.test", hide.ns = TRUE) +
  ggpubr::stat_compare_means(label.y = max(theta_spike_data$value, na.rm = TRUE) * 1.25,
                              label.x = 1, method = "kruskal.test") +
  ggplot2::labs(x = "Pathology", y = "FC Ratio - Theta (Spike)",
                tag = "A", title = "Theta Band - Spike") +
  ggplot2::theme(legend.position = "none",
                 axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, face = "bold"),
                 plot.title = ggplot2::element_text(face = "bold", hjust = 0.5))

# Panel B: Violin Beta Silent
beta_silent_data <- df_long2 %>%
  filter(measure_type == "intra_out_ratio",
         frequency == "beta",
         condition == "silent") %>%
  drop_na(value) %>%
  mutate(Pathology = factor(Pathology, levels = c("FCD1", "FCD2plus", "HS", "GLIAL", "NEGATIVE")))

p_3B <- ggpubr::ggviolin(beta_silent_data, x = "Pathology", y = "value",
                          fill = "Pathology", palette = "nejm",
                          add = "boxplot", add.params = list(fill = "white", width = 0.1)) +
  ggpubr::stat_compare_means(comparisons = my_comparisons, label = "p.signif",
                              method = "wilcox.test", hide.ns = TRUE) +
  ggpubr::stat_compare_means(label.y = max(beta_silent_data$value, na.rm = TRUE) * 1.25,
                              label.x = 1, method = "kruskal.test") +
  ggplot2::labs(x = "Pathology", y = "FC Ratio - Beta (Silent)",
                tag = "B", title = "Beta Band - Silent") +
  ggplot2::theme(legend.position = "none",
                 axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, face = "bold"),
                 plot.title = ggplot2::element_text(face = "bold", hjust = 0.5))

# Panel C: Heatmap
p_3C <- plot_ancova_heatmap(summary_rank_df) +
  ggplot2::labs(tag = "C")

# Combine
fig3 <- (p_3A + p_3B) / (p_3C + patchwork::plot_spacer()) +
  patchwork::plot_annotation(
    title = "Figure 3: Feature Selection - Rank ANCOVA Results",
    theme = ggplot2::theme(plot.title = ggplot2::element_text(size = 14, face = "bold", hjust = 0.5))
  )

save_figure(fig3, file.path(OUTPUT_PATH, "Figure3_ANCOVA"),
            width = 14, height = 12)

# ============================================================================
# Figure 4: ROC Curves and Classification Metrics
# ============================================================================

message("--- Figure 4: ROC Curves and Metrics ---\n")

# Load results if not in memory
if (!exists("lopo_roc_results")) {
  lopo_roc_results <- readRDS(file.path(OUTPUT_PATH, "lopo_roc_results.rds"))
}
if (!exists("pairwise_results_ci")) {
  pairwise_results_ci <- readRDS(file.path(OUTPUT_PATH, "pairwise_results_ci.rds"))
}

# Panel A: ROC Curves
fig4a <- plot_roc_curves(lopo_roc_results, top_n = 5)

# Panel B: Metrics Bar Chart
fig4b <- plot_metrics_bars(pairwise_results_ci, top_n = 5)

# Combine
fig4 <- fig4a + fig4b +
  patchwork::plot_layout(widths = c(1, 1.4)) +
  patchwork::plot_annotation(
    tag_levels = 'A',
    title = 'Figure 4: Classification Performance',
    theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14, hjust = 0.5))
  )

save_figure(fig4, file.path(OUTPUT_PATH, "Figure4_Classification"),
            width = 16, height = 7)

# ============================================================================
# Figure 5: Feature Space Visualization
# ============================================================================

message("--- Figure 5: Feature Space ---\n")

# Get all pathology pairs
pathologies <- c("FCD1", "FCD2plus", "GLIAL", "HS", "NEGATIVE")
all_pairs <- combn(pathologies, 2, simplify = FALSE)

# Create scatter plots for all pairs
pair_plots <- lapply(all_pairs, function(paths) {
  pair_name <- paste(paths[1], "vs", paths[2])
  pair_name_alt <- paste(paths[2], "vs", paths[1])

  auc_val <- NULL
  if (pair_name %in% names(lopo_roc_results)) {
    auc_val <- lopo_roc_results[[pair_name]]$auc
  } else if (pair_name_alt %in% names(lopo_roc_results)) {
    auc_val <- lopo_roc_results[[pair_name_alt]]$auc
  }

  plot_feature_scatter(
    database_final,
    feature1 = "intra_out_ratio__theta",
    feature2 = "intra_out_ratio_silent__beta",
    path1 = paths[1],
    path2 = paths[2],
    auc_val = auc_val
  )
})

# Combine scatter plots
fig5a <- patchwork::wrap_plots(pair_plots, ncol = 5, nrow = 2) +
  patchwork::plot_annotation(
    title = "Feature Space Separation by Pathology Pairs",
    subtitle = "X-axis: Theta (Spike) | Y-axis: Beta (Silent) | Ellipses: 80% CI",
    theme = ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = ggplot2::element_text(size = 10, hjust = 0.5, color = "grey40")
    )
  )

# AUC Heatmap
fig5b <- plot_auc_heatmap(lopo_roc_results, pathologies)

# Combined Figure 5
fig5 <- fig5a / fig5b +
  patchwork::plot_layout(heights = c(2, 1.2)) +
  patchwork::plot_annotation(
    tag_levels = 'A',
    title = "Figure 5: Feature Distribution and Pairwise Discrimination",
    theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 16, hjust = 0.5))
  )

save_figure(fig5, file.path(OUTPUT_PATH, "Figure5_FeatureSpace"),
            width = 18, height = 14)

# ============================================================================
# Supplementary: Correlation Figures
# ============================================================================

message("--- Supplementary: Correlation Figures ---\n")

# Correlation analysis
cor_theta <- run_correlation_analysis(database_final, "intra_out_ratio__theta")
cor_beta <- run_correlation_analysis(database_final, "intra_out_ratio_silent__beta")

# Plot correlations
p_corr_theta <- plot_correlation(
  cor_theta$data,
  "intra_out_ratio__theta",
  cor_theta$overall
) +
  ggplot2::labs(y = "FC Ratio - Theta (Spike)", tag = "A")

p_corr_beta <- plot_correlation(
  cor_beta$data,
  "intra_out_ratio_silent__beta",
  cor_beta$overall
) +
  ggplot2::labs(y = "FC Ratio - Beta (Silent)", tag = "B")

fig_supp_corr <- p_corr_theta + p_corr_beta +
  patchwork::plot_layout(ncol = 2, guides = "collect") &
  ggplot2::theme(legend.position = "bottom")

save_figure(fig_supp_corr, file.path(OUTPUT_PATH, "Supplementary_Correlations"),
            width = 12, height = 6)

message("\n=== All Figures Generated ===\n")
