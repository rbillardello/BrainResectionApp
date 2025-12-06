#' Visualization Functions
#'
#' Functions for creating plots and figures for brain resection analysis.
#'
#' @name visualization
NULL

#' Plot Interaction Means
#'
#' Creates an interaction plot for Pathology x Condition.
#'
#' @param data Long format data frame
#' @param measure_type The measure type to plot
#' @return A ggplot object
#' @export
plot_interaction <- function(data, measure_type = "intra_out_ratio") {

  interaction_means <- data %>%
    dplyr::filter(measure_type == !!measure_type) %>%
    dplyr::group_by(Pathology, condition) %>%
    dplyr::summarise(
      mean_value = mean(value, na.rm = TRUE),
      se = sd(value, na.rm = TRUE) / sqrt(dplyr::n()),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      Pathology = factor(Pathology, levels = c("FCD1", "FCD2plus", "HS", "GLIAL", "NEGATIVE")),
      condition = factor(condition, levels = c("spike", "silent"))
    )

  ggplot2::ggplot(interaction_means, ggplot2::aes(x = Pathology, y = mean_value,
                                                   color = condition, group = condition)) +
    ggplot2::geom_line(linewidth = 1.2) +
    ggplot2::geom_point(size = 4) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = mean_value - se, ymax = mean_value + se),
                           width = 0.2, linewidth = 0.8) +
    ggplot2::labs(
      x = "Pathology",
      y = "FC Ratio (mean +/- SE)",
      color = "Condition"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::scale_color_manual(values = c("spike" = "#E74C3C", "silent" = "#3498DB"),
                                labels = c("Spike", "Silent")) +
    ggplot2::theme(
      legend.position = "right",
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 10, face = "bold"),
      axis.title = ggplot2::element_text(size = 11, face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )
}

#' Plot Condition Boxplot
#'
#' Creates a boxplot comparing conditions across pathologies.
#'
#' @param data Long format data frame
#' @param measure_type The measure type to plot
#' @return A ggplot object
#' @export
plot_condition_boxplot <- function(data, measure_type = "intra_out_ratio") {

  plot_data <- data %>%
    dplyr::filter(measure_type == !!measure_type) %>%
    tidyr::drop_na(value) %>%
    dplyr::mutate(
      Pathology = factor(Pathology, levels = c("FCD1", "FCD2plus", "HS", "GLIAL", "NEGATIVE")),
      condition = factor(condition, levels = c("spike", "silent"), labels = c("Spike", "Silent"))
    )

  ggplot2::ggplot(plot_data, ggplot2::aes(x = Pathology, y = value, fill = condition)) +
    ggplot2::geom_boxplot(alpha = 0.8, outlier.shape = 21, outlier.size = 1.5) +
    ggplot2::geom_point(ggplot2::aes(color = condition),
                        position = ggplot2::position_jitterdodge(jitter.width = 0.15, dodge.width = 0.75),
                        alpha = 0.4, size = 1) +
    ggplot2::scale_fill_manual(values = c("Spike" = "#E74C3C", "Silent" = "#3498DB"), name = "Condition") +
    ggplot2::scale_color_manual(values = c("Spike" = "#C0392B", "Silent" = "#2980B9"), guide = "none") +
    ggplot2::labs(x = "Pathology", y = "FC Ratio") +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "right",
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 10, face = "bold"),
      axis.title = ggplot2::element_text(size = 11, face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )
}

#' Plot ANCOVA Heatmap
#'
#' Creates a heatmap of ANCOVA p-values across frequency bands and conditions.
#'
#' @param summary_df Summary data frame from run_all_rank_ancova
#' @return A ggplot object
#' @export
plot_ancova_heatmap <- function(summary_df) {

  heatmap_data <- summary_df %>%
    dplyr::mutate(
      log_p = -log10(Pathology_p),
      Frequency = factor(Frequency, levels = c("delta", "theta", "alpha", "beta", "gammalow")),
      Condition = factor(Condition, levels = c("spike", "silent"), labels = c("Spike", "Silent")),
      p_label = ifelse(Pathology_p < 0.01, sprintf("%.3f*", Pathology_p), sprintf("%.2f", Pathology_p))
    )

  ggplot2::ggplot(heatmap_data, ggplot2::aes(x = Frequency, y = Condition, fill = log_p)) +
    ggplot2::geom_tile(color = "white", linewidth = 1.5) +
    ggplot2::geom_text(ggplot2::aes(label = p_label), size = 4, fontface = "bold") +
    ggplot2::scale_fill_gradient(low = "white", high = "#E74C3C", name = expression(-log[10](p))) +
    ggplot2::labs(
      x = "Frequency Band",
      y = "Condition",
      title = "Rank ANCOVA: Pathology Effect\n(adjusted for Age, Duration, Sex, Temporal, Sz type/freq)"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 11, face = "bold"),
      axis.text.y = ggplot2::element_text(size = 11, face = "bold"),
      axis.title = ggplot2::element_text(size = 11, face = "bold"),
      plot.title = ggplot2::element_text(size = 10, face = "bold", hjust = 0.5),
      legend.position = "right",
      panel.grid = ggplot2::element_blank()
    )
}

#' Plot Correlation
#'
#' Creates a correlation scatter plot with regression line.
#'
#' @param data Data frame with Resection Size and connectivity variable
#' @param connectivity_var Name of the connectivity variable
#' @param cor_result Correlation test result from run_correlation_analysis
#' @return A ggplot object
#' @export
plot_correlation <- function(data, connectivity_var, cor_result = NULL) {

  if (is.null(cor_result)) {
    cor_result <- cor.test(data$`Resection Size`, data[[connectivity_var]], method = "spearman")
  }

  rho <- as.numeric(cor_result$estimate)
  p_val <- cor_result$p.value
  label <- sprintf("rho = %.2f, p = %.3f", rho, p_val)

  ggplot2::ggplot(data, ggplot2::aes(x = `Resection Size`, y = .data[[connectivity_var]])) +
    ggplot2::geom_point(ggplot2::aes(color = Pathology), size = 3, alpha = 0.7) +
    ggplot2::geom_smooth(method = "lm", se = TRUE, color = "black", linetype = "dashed") +
    ggplot2::annotate("text",
                      x = min(data$`Resection Size`, na.rm = TRUE),
                      y = max(data[[connectivity_var]], na.rm = TRUE),
                      label = label,
                      hjust = 0, vjust = 1, size = 5, fontface = "bold") +
    ggplot2::labs(
      x = "Resection Volume (cm3)",
      y = gsub("_", " ", connectivity_var)
    ) +
    ggplot2::theme_minimal() +
    ggplot2::scale_color_brewer(palette = "Set1") +
    ggplot2::theme(legend.position = "bottom")
}

#' Create ROCit Empirical Object
#'
#' Creates an empirical ROC object with direction correction.
#'
#' @param roc_result A ROC result object from run_lopo_roc_for_pair
#' @return A list with ROCit object, pair name, and AUC
#' @export
create_rocit_empirical <- function(roc_result) {

  probs <- roc_result$probs
  actual <- roc_result$actual
  pair_name <- roc_result$pair

  # Determine correct negref
  mean_prob_0 <- mean(probs[actual == 0])
  mean_prob_1 <- mean(probs[actual == 1])

  if (mean_prob_0 > mean_prob_1) {
    actual_adj <- 1 - actual
  } else {
    actual_adj <- actual
  }

  # Empirical ROCit
  rocit_obj <- ROCit::rocit(score = probs, class = actual_adj, negref = 0, method = "emp")

  return(list(
    rocit = rocit_obj,
    pair = pair_name,
    auc = round(rocit_obj$AUC, 2)
  ))
}

#' Plot ROC Curves
#'
#' Creates ROC curve plot for top N pairs.
#'
#' @param lopo_roc_results List of ROC results from run_all_lopo_roc
#' @param top_n Number of top pairs to plot (default: 5)
#' @return A ggplot object
#' @export
plot_roc_curves <- function(lopo_roc_results, top_n = 5) {

  # Sort by AUC
  pair_order <- data.frame(
    Pair = names(lopo_roc_results),
    AUC = sapply(lopo_roc_results, function(x) x$auc)
  ) %>% dplyr::arrange(dplyr::desc(AUC))

  top_pairs <- pair_order$Pair[1:min(top_n, nrow(pair_order))]

  # Colors
  pair_colors <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00")
  names(pair_colors) <- top_pairs

  # Prepare ROC data
  roc_plot_data <- data.frame()
  ci_plot_data <- data.frame()

  for (i in seq_along(top_pairs)) {
    pair_name <- top_pairs[i]

    if (!pair_name %in% names(lopo_roc_results)) next

    rocit_result <- create_rocit_empirical(lopo_roc_results[[pair_name]])
    rocit_obj <- rocit_result$rocit

    roc_df <- data.frame(
      FPR = rocit_obj$FPR,
      TPR = rocit_obj$TPR,
      Pair = pair_name,
      AUC = rocit_result$auc,
      stringsAsFactors = FALSE
    )
    roc_plot_data <- rbind(roc_plot_data, roc_df)

    # CI
    ci_roc <- tryCatch({
      set.seed(123)
      ROCit::ciROC(rocit_obj, level = 0.95, nboot = 500)
    }, error = function(e) NULL)

    if (!is.null(ci_roc)) {
      ci_df <- data.frame(
        FPR = ci_roc$FPR,
        CI_Lower = ci_roc$LowerTPR,
        CI_Upper = ci_roc$UpperTPR,
        Pair = pair_name,
        stringsAsFactors = FALSE
      )
      ci_plot_data <- rbind(ci_plot_data, ci_df)
    }
  }

  # Factorize
  roc_plot_data$Pair <- factor(roc_plot_data$Pair, levels = top_pairs)
  if (nrow(ci_plot_data) > 0) {
    ci_plot_data$Pair <- factor(ci_plot_data$Pair, levels = top_pairs)
  }

  # Create labels
  pair_labels <- sapply(top_pairs, function(p) {
    auc_val <- unique(roc_plot_data$AUC[roc_plot_data$Pair == p])
    if (length(auc_val) == 0) return(p)
    paste0(p, " (", auc_val, ")")
  })

  # Create plot
  p <- ggplot2::ggplot()

  if (nrow(ci_plot_data) > 0) {
    p <- p +
      ggplot2::geom_line(data = ci_plot_data, ggplot2::aes(x = FPR, y = CI_Lower, color = Pair),
                         linetype = "dotted", linewidth = 0.5, alpha = 0.6) +
      ggplot2::geom_line(data = ci_plot_data, ggplot2::aes(x = FPR, y = CI_Upper, color = Pair),
                         linetype = "dotted", linewidth = 0.5, alpha = 0.6)
  }

  p <- p +
    ggplot2::geom_line(data = roc_plot_data, ggplot2::aes(x = FPR, y = TPR, color = Pair),
                       linewidth = 1.2) +
    ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey50") +
    ggplot2::scale_color_manual(values = pair_colors, labels = pair_labels,
                                name = "Pathology Pair (AUC)") +
    ggplot2::scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
    ggplot2::scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
    ggplot2::coord_equal() +
    ggplot2::labs(x = "1 - Specificity (FPR)", y = "Sensitivity (TPR)") +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
      legend.title = ggplot2::element_text(face = "bold", size = 9),
      legend.text = ggplot2::element_text(size = 8),
      axis.title = ggplot2::element_text(size = 10),
      panel.grid.minor = ggplot2::element_blank()
    ) +
    ggplot2::guides(color = ggplot2::guide_legend(nrow = 3, byrow = TRUE))

  return(p)
}

#' Plot Classification Metrics Bar Chart
#'
#' Creates a bar chart of classification metrics for top pairs.
#'
#' @param pairwise_results Data frame from run_all_pairwise_with_ci
#' @param top_n Number of top pairs to show
#' @return A ggplot object
#' @export
plot_metrics_bars <- function(pairwise_results, top_n = 5) {

  top_data <- pairwise_results %>%
    dplyr::arrange(dplyr::desc(AUC)) %>%
    utils::head(top_n)

  pair_order <- top_data$Pair
  pair_colors <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00")[1:length(pair_order)]
  names(pair_colors) <- pair_order

  metrics_long <- top_data %>%
    dplyr::select(Pair,
                  Accuracy, Accuracy_CI_Lower, Accuracy_CI_Upper,
                  Sensitivity, Sensitivity_CI_Lower, Sensitivity_CI_Upper,
                  Specificity, Specificity_CI_Lower, Specificity_CI_Upper,
                  PPV, PPV_CI_Lower, PPV_CI_Upper,
                  NPV, NPV_CI_Lower, NPV_CI_Upper) %>%
    tidyr::pivot_longer(
      cols = c(Accuracy, Sensitivity, Specificity, PPV, NPV),
      names_to = "Metric",
      values_to = "Value"
    ) %>%
    dplyr::mutate(
      CI_Lower = dplyr::case_when(
        Metric == "Accuracy" ~ Accuracy_CI_Lower,
        Metric == "Sensitivity" ~ Sensitivity_CI_Lower,
        Metric == "Specificity" ~ Specificity_CI_Lower,
        Metric == "PPV" ~ PPV_CI_Lower,
        Metric == "NPV" ~ NPV_CI_Lower
      ),
      CI_Upper = dplyr::case_when(
        Metric == "Accuracy" ~ Accuracy_CI_Upper,
        Metric == "Sensitivity" ~ Sensitivity_CI_Upper,
        Metric == "Specificity" ~ Specificity_CI_Upper,
        Metric == "PPV" ~ PPV_CI_Upper,
        Metric == "NPV" ~ NPV_CI_Upper
      )
    ) %>%
    dplyr::select(Pair, Metric, Value, CI_Lower, CI_Upper) %>%
    dplyr::mutate(
      CI_Lower = ifelse(is.na(CI_Lower), Value, CI_Lower),
      CI_Upper = ifelse(is.na(CI_Upper), Value, CI_Upper)
    )

  metrics_long$Pair <- factor(metrics_long$Pair, levels = pair_order)
  metrics_long$Metric <- factor(metrics_long$Metric,
                                levels = c("Accuracy", "Sensitivity", "Specificity", "PPV", "NPV"))

  ggplot2::ggplot(metrics_long, ggplot2::aes(x = Metric, y = Value, fill = Pair)) +
    ggplot2::geom_bar(stat = "identity", position = ggplot2::position_dodge(width = 0.8), width = 0.75) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = CI_Lower, ymax = CI_Upper),
                           position = ggplot2::position_dodge(width = 0.8),
                           width = 0.2, linewidth = 0.3, color = "black") +
    ggplot2::scale_fill_manual(values = pair_colors, name = "Pathology Pairs:") +
    ggplot2::scale_y_continuous(limits = c(0, 1.08),
                                breaks = seq(0, 1, 0.2),
                                labels = scales::percent_format(accuracy = 1)) +
    ggplot2::labs(x = NULL, y = "Performance") +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(size = 10, face = "bold"),
      axis.text.y = ggplot2::element_text(size = 9),
      axis.title.y = ggplot2::element_text(size = 10),
      legend.position = "none",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank()
    )
}

#' Plot Feature Space Scatter
#'
#' Creates scatter plots showing feature space separation for pathology pairs.
#'
#' @param data Data frame with features and Pathology
#' @param feature1 Name of x-axis feature
#' @param feature2 Name of y-axis feature
#' @param path1 First pathology
#' @param path2 Second pathology
#' @param auc_val Optional AUC value to display
#' @return A ggplot object
#' @export
plot_feature_scatter <- function(data, feature1, feature2, path1, path2, auc_val = NULL) {

  plot_data <- data %>%
    dplyr::filter(Pathology %in% c(path1, path2)) %>%
    dplyr::select(patient, Pathology, dplyr::all_of(c(feature1, feature2))) %>%
    tidyr::drop_na() %>%
    dplyr::mutate(Pathology = factor(Pathology, levels = c(path1, path2)))

  pair_name <- paste(path1, "vs", path2)
  plot_title <- ifelse(is.null(auc_val), pair_name, paste0(pair_name, "\nAUC = ", round(auc_val, 2)))

  path_colors <- c("#E41A1C", "#377EB8")
  names(path_colors) <- c(path1, path2)

  ggplot2::ggplot(plot_data, ggplot2::aes(x = .data[[feature1]], y = .data[[feature2]],
                                           color = Pathology, shape = Pathology)) +
    ggplot2::geom_point(size = 2.5, alpha = 0.8) +
    ggplot2::stat_ellipse(level = 0.80, linewidth = 0.8) +
    ggplot2::scale_color_manual(values = path_colors) +
    ggplot2::scale_shape_manual(values = c(16, 17)) +
    ggplot2::labs(x = NULL, y = NULL, title = plot_title) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 9, hjust = 0.5),
      axis.text = ggplot2::element_text(size = 7),
      legend.position = "bottom",
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = 7),
      legend.key.size = ggplot2::unit(0.4, "cm")
    )
}

#' Plot AUC Heatmap
#'
#' Creates a heatmap of pairwise AUC values.
#'
#' @param lopo_roc_results List of ROC results
#' @param pathologies Vector of pathology names
#' @return A ggplot object
#' @export
plot_auc_heatmap <- function(lopo_roc_results, pathologies = c("FCD1", "FCD2plus", "GLIAL", "HS", "NEGATIVE")) {

  heatmap_data <- data.frame()
  for (p1 in pathologies) {
    for (p2 in pathologies) {
      if (p1 == p2) {
        heatmap_data <- rbind(heatmap_data, data.frame(Path1 = p1, Path2 = p2, AUC = NA))
      } else {
        pair_name1 <- paste(p1, "vs", p2)
        pair_name2 <- paste(p2, "vs", p1)

        auc_val <- NA
        if (pair_name1 %in% names(lopo_roc_results)) {
          auc_val <- lopo_roc_results[[pair_name1]]$auc
        } else if (pair_name2 %in% names(lopo_roc_results)) {
          auc_val <- lopo_roc_results[[pair_name2]]$auc
        }

        heatmap_data <- rbind(heatmap_data, data.frame(Path1 = p1, Path2 = p2, AUC = auc_val))
      }
    }
  }

  heatmap_data$Path1 <- factor(heatmap_data$Path1, levels = pathologies)
  heatmap_data$Path2 <- factor(heatmap_data$Path2, levels = pathologies)

  ggplot2::ggplot(heatmap_data, ggplot2::aes(x = Path1, y = Path2, fill = AUC)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.8) +
    ggplot2::geom_text(ggplot2::aes(label = ifelse(is.na(AUC), "-", sprintf("%.2f", AUC))),
                       color = "black", size = 5, fontface = "bold") +
    ggplot2::scale_fill_gradient2(low = "#3288BD", mid = "#FFFFBF", high = "#D53E4F",
                                  midpoint = 0.7, na.value = "grey90",
                                  limits = c(0.5, 1), name = "AUC") +
    ggplot2::labs(x = NULL, y = NULL, title = "Pairwise Classification Performance") +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 12, hjust = 0.5),
      axis.text.x = ggplot2::element_text(size = 11, face = "bold", angle = 45, hjust = 1),
      axis.text.y = ggplot2::element_text(size = 11, face = "bold"),
      legend.position = "right",
      legend.title = ggplot2::element_text(face = "bold"),
      panel.grid = ggplot2::element_blank()
    ) +
    ggplot2::coord_fixed()
}
