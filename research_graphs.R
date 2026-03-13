# ==============================================================================
# รูปแบบกราฟที่ใช้ในงานวิจัยบ่อย (Research Graph Templates in R)
# ==============================================================================
# ต้องการแพ็กเกจ: ggplot2, dplyr, ggpubr, reshape2, survival, survminer
# ติดตั้งด้วยคำสั่ง:
#   install.packages(c("ggplot2", "dplyr", "ggpubr", "reshape2",
#                      "survival", "survminer", "ggrepel", "viridis"))
# ==============================================================================

library(ggplot2)
library(dplyr)

# ตั้งค่า theme กลาง (publication-ready)
theme_research <- function() {
  theme_classic(base_size = 13) +
    theme(
      plot.title    = element_text(face = "bold", hjust = 0.5, size = 14),
      plot.subtitle = element_text(hjust = 0.5, color = "gray40"),
      axis.title    = element_text(face = "bold"),
      legend.position = "right",
      legend.background = element_rect(fill = "white", color = "gray80"),
      panel.grid.major = element_line(color = "gray90", linewidth = 0.4)
    )
}

# ------------------------------------------------------------------------------
# 1. Scatter Plot พร้อม Regression Line
# ------------------------------------------------------------------------------
scatter_plot <- function(data, x, y, color_var = NULL,
                         title = "Scatter Plot with Regression Line") {
  p <- ggplot(data, aes(x = .data[[x]], y = .data[[y]])) +
    geom_smooth(method = "lm", se = TRUE, color = "#2166AC",
                fill = "#D1E5F0", linewidth = 1) +
    theme_research() +
    labs(title = title, x = x, y = y)

  if (!is.null(color_var)) {
    p <- p + geom_point(aes(color = .data[[color_var]]),
                        size = 2.5, alpha = 0.7) +
      scale_color_brewer(palette = "Set1")
  } else {
    p <- p + geom_point(size = 2.5, alpha = 0.7, color = "#4393C3")
  }

  # เพิ่มค่า R² และ p-value
  model <- lm(reformulate(x, y), data = data)
  r2    <- round(summary(model)$r.squared, 3)
  pval  <- round(summary(model)$coefficients[2, 4], 4)
  label <- paste0("R² = ", r2, "\np = ", pval)

  p + annotate("text", x = Inf, y = -Inf, label = label,
               hjust = 1.1, vjust = -0.5, size = 3.8, color = "gray30")
}

# ตัวอย่างการใช้งาน
# scatter_plot(mtcars, "wt", "mpg", color_var = "cyl")


# ------------------------------------------------------------------------------
# 2. Box Plot / Violin Plot
# ------------------------------------------------------------------------------
boxviolin_plot <- function(data, x, y, fill_var = NULL,
                           show_violin = TRUE,
                           title = "Distribution by Group") {
  p <- ggplot(data, aes(x = factor(.data[[x]]),
                        y = .data[[y]],
                        fill = factor(.data[[ifelse(is.null(fill_var), x, fill_var)]])))

  if (show_violin) {
    p <- p + geom_violin(alpha = 0.4, trim = FALSE, color = NA)
  }

  p <- p +
    geom_boxplot(width = 0.3, outlier.shape = 21,
                 outlier.size = 1.8, alpha = 0.8) +
    geom_jitter(width = 0.08, size = 1.2, alpha = 0.5, color = "gray30") +
    scale_fill_brewer(palette = "Pastel1") +
    theme_research() +
    theme(legend.position = "none") +
    labs(title = title, x = x, y = y)

  p
}

# ตัวอย่างการใช้งาน
# boxviolin_plot(iris, "Species", "Sepal.Length")


# ------------------------------------------------------------------------------
# 3. Bar Chart พร้อม Error Bars (Mean ± SD)
# ------------------------------------------------------------------------------
bar_plot <- function(data, x, y, fill_var = NULL,
                     error = c("sd", "se", "ci"),
                     title = "Bar Chart with Error Bars") {
  error <- match.arg(error)
  grp   <- if (!is.null(fill_var)) c(x, fill_var) else x

  summary_df <- data %>%
    group_by(across(all_of(grp))) %>%
    summarise(
      mean_val = mean(.data[[y]], na.rm = TRUE),
      sd_val   = sd(.data[[y]], na.rm = TRUE),
      n        = n(),
      se_val   = sd_val / sqrt(n),
      ci_val   = qt(0.975, df = n - 1) * se_val,
      .groups  = "drop"
    ) %>%
    mutate(error_val = switch(error,
      sd = sd_val, se = se_val, ci = ci_val
    ))

  fill_aes <- if (!is.null(fill_var)) fill_var else x

  ggplot(summary_df,
         aes(x = .data[[x]], y = mean_val,
             fill = factor(.data[[fill_aes]]))) +
    geom_col(position = position_dodge(0.8), width = 0.7, color = "white") +
    geom_errorbar(aes(ymin = mean_val - error_val,
                      ymax = mean_val + error_val),
                  position = position_dodge(0.8),
                  width = 0.2, linewidth = 0.8) +
    scale_fill_brewer(palette = "Set2") +
    theme_research() +
    labs(title = title, x = x,
         y = paste0("Mean ", y, " ± ", toupper(error)),
         fill = fill_aes)
}

# ตัวอย่างการใช้งาน
# bar_plot(iris, "Species", "Sepal.Length", error = "se")


# ------------------------------------------------------------------------------
# 4. Histogram พร้อม Density Curve
# ------------------------------------------------------------------------------
histogram_plot <- function(data, x, fill_var = NULL,
                           bins = 30,
                           title = "Histogram with Density Curve") {
  p <- ggplot(data, aes(x = .data[[x]]))

  if (!is.null(fill_var)) {
    p <- ggplot(data, aes(x = .data[[x]],
                          fill = factor(.data[[fill_var]]))) +
      geom_histogram(aes(y = after_stat(density)),
                     bins = bins, alpha = 0.5,
                     position = "identity", color = "white") +
      geom_density(aes(color = factor(.data[[fill_var]])),
                   linewidth = 1, fill = NA) +
      scale_fill_brewer(palette = "Set1") +
      scale_color_brewer(palette = "Set1")
  } else {
    p <- p +
      geom_histogram(aes(y = after_stat(density)), bins = bins,
                     fill = "#4393C3", color = "white", alpha = 0.8) +
      geom_density(linewidth = 1, color = "#D6604D")
  }

  p + theme_research() +
    labs(title = title, x = x, y = "Density",
         fill = fill_var, color = fill_var)
}

# ตัวอย่างการใช้งาน
# histogram_plot(iris, "Sepal.Length", fill_var = "Species")


# ------------------------------------------------------------------------------
# 5. Heatmap (Correlation Matrix)
# ------------------------------------------------------------------------------
correlation_heatmap <- function(data, title = "Correlation Matrix") {
  num_data <- data %>% select(where(is.numeric))
  cor_mat  <- cor(num_data, use = "pairwise.complete.obs")

  # แปลง matrix เป็น long format
  cor_df <- as.data.frame(as.table(cor_mat))
  names(cor_df) <- c("Var1", "Var2", "Correlation")

  ggplot(cor_df, aes(x = Var1, y = Var2, fill = Correlation)) +
    geom_tile(color = "white", linewidth = 0.5) +
    geom_text(aes(label = round(Correlation, 2)),
              size = 3, color = "black") +
    scale_fill_gradient2(
      low = "#D6604D", mid = "white", high = "#4393C3",
      midpoint = 0, limits = c(-1, 1),
      name = "Pearson\nCorrelation"
    ) +
    coord_fixed() +
    theme_research() +
    theme(
      axis.text.x  = element_text(angle = 45, hjust = 1),
      axis.title   = element_blank(),
      panel.grid   = element_blank()
    ) +
    labs(title = title)
}

# ตัวอย่างการใช้งาน
# correlation_heatmap(mtcars)


# ------------------------------------------------------------------------------
# 6. Line Plot (Time Series / Longitudinal Data)
# ------------------------------------------------------------------------------
line_plot <- function(data, x, y, group_var = NULL,
                      show_points = TRUE,
                      title = "Line Plot") {
  if (!is.null(group_var)) {
    p <- ggplot(data, aes(x = .data[[x]], y = .data[[y]],
                          color = factor(.data[[group_var]]),
                          group = factor(.data[[group_var]])))
  } else {
    p <- ggplot(data, aes(x = .data[[x]], y = .data[[y]], group = 1))
  }

  p <- p + geom_line(linewidth = 1.1)

  if (show_points) {
    p <- p + geom_point(size = 2.8)
  }

  if (!is.null(group_var)) {
    p <- p + scale_color_brewer(palette = "Set1",
                                name = group_var)
  }

  p + theme_research() +
    labs(title = title, x = x, y = y)
}

# ตัวอย่างการใช้งาน
# df <- data.frame(time = 1:10,
#                  value = cumsum(rnorm(10)),
#                  group = rep(c("A","B"), each = 5))
# line_plot(df, "time", "value", group_var = "group")


# ------------------------------------------------------------------------------
# 7. Kaplan-Meier Survival Curve
# ------------------------------------------------------------------------------
km_survival_plot <- function(data, time_var, status_var, group_var = NULL,
                              title = "Kaplan-Meier Survival Curve") {
  if (!requireNamespace("survival",  quietly = TRUE) ||
      !requireNamespace("survminer", quietly = TRUE)) {
    stop("ต้องติดตั้งแพ็กเกจ 'survival' และ 'survminer' ก่อน")
  }
  library(survival)
  library(survminer)

  if (!is.null(group_var)) {
    formula <- as.formula(
      paste0("Surv(", time_var, ", ", status_var, ") ~ ", group_var)
    )
  } else {
    formula <- as.formula(
      paste0("Surv(", time_var, ", ", status_var, ") ~ 1")
    )
  }

  fit <- survfit(formula, data = data)

  ggsurvplot(
    fit,
    data          = data,
    pval          = !is.null(group_var),
    conf.int      = TRUE,
    risk.table    = TRUE,
    risk.table.height = 0.25,
    palette       = "jco",
    xlab          = "Time",
    ylab          = "Survival Probability",
    title         = title,
    ggtheme       = theme_research()
  )
}

# ตัวอย่างการใช้งาน
# library(survival)
# km_survival_plot(lung, "time", "status", group_var = "sex")


# ------------------------------------------------------------------------------
# 8. Forest Plot (Meta-analysis / Subgroup Analysis)
# ------------------------------------------------------------------------------
forest_plot <- function(estimates, lower, upper, labels,
                        title = "Forest Plot") {
  df <- data.frame(
    label  = factor(labels, levels = rev(labels)),
    est    = estimates,
    lo     = lower,
    hi     = upper
  )

  ggplot(df, aes(x = est, y = label)) +
    geom_vline(xintercept = 1, linetype = "dashed",
               color = "gray50", linewidth = 0.8) +
    geom_errorbarh(aes(xmin = lo, xmax = hi),
                   height = 0.25, linewidth = 0.8, color = "#2166AC") +
    geom_point(size = 3.5, shape = 18, color = "#D6604D") +
    geom_text(aes(label = sprintf("%.2f (%.2f–%.2f)", est, lo, hi)),
              hjust = -0.15, size = 3.2, color = "gray20") +
    scale_x_continuous(trans = "log",
                       breaks = c(0.25, 0.5, 1, 2, 4)) +
    theme_research() +
    theme(axis.title.y = element_blank(),
          panel.grid.major.y = element_blank()) +
    labs(title = title, x = "Odds Ratio (95% CI)")
}

# ตัวอย่างการใช้งาน
# forest_plot(
#   estimates = c(0.72, 1.43, 0.89, 1.20, 0.55),
#   lower     = c(0.45, 0.98, 0.61, 0.85, 0.30),
#   upper     = c(1.15, 2.09, 1.30, 1.70, 1.01),
#   labels    = c("Study A", "Study B", "Study C", "Study D", "Study E")
# )


# ------------------------------------------------------------------------------
# 9. Volcano Plot (Genomics / Proteomics)
# ------------------------------------------------------------------------------
volcano_plot <- function(data, log2fc_col, neglog10p_col,
                         fc_cutoff = 1, p_cutoff = 0.05,
                         label_col = NULL, top_n = 10,
                         title = "Volcano Plot") {
  p_threshold <- -log10(p_cutoff)

  df <- data %>%
    mutate(
      status = case_when(
        .data[[log2fc_col]] >  fc_cutoff &
          .data[[neglog10p_col]] > p_threshold ~ "Up-regulated",
        .data[[log2fc_col]] < -fc_cutoff &
          .data[[neglog10p_col]] > p_threshold ~ "Down-regulated",
        TRUE ~ "Non-significant"
      )
    )

  colors <- c("Up-regulated"   = "#D6604D",
               "Down-regulated" = "#4393C3",
               "Non-significant" = "gray70")

  p <- ggplot(df, aes(x = .data[[log2fc_col]],
                      y = .data[[neglog10p_col]],
                      color = status)) +
    geom_point(size = 1.5, alpha = 0.7) +
    geom_vline(xintercept = c(-fc_cutoff, fc_cutoff),
               linetype = "dashed", color = "gray40") +
    geom_hline(yintercept = p_threshold,
               linetype = "dashed", color = "gray40") +
    scale_color_manual(values = colors, name = "") +
    theme_research() +
    labs(title = title,
         x = expression(log[2]~Fold~Change),
         y = expression(-log[10]~italic(p)))

  # เพิ่ม label สำหรับยีนที่มีนัยสำคัญสูงสุด
  if (!is.null(label_col) &&
      requireNamespace("ggrepel", quietly = TRUE)) {
    library(ggrepel)
    top_genes <- df %>%
      filter(status != "Non-significant") %>%
      arrange(desc(.data[[neglog10p_col]])) %>%
      head(top_n)

    p <- p + geom_label_repel(data = top_genes,
                               aes(label = .data[[label_col]]),
                               size = 2.8, max.overlaps = 20)
  }

  p
}

# ตัวอย่างการใช้งาน
# set.seed(42)
# n <- 500
# gene_df <- data.frame(
#   gene   = paste0("Gene", 1:n),
#   log2FC = rnorm(n, 0, 1.5),
#   neglog10p = rexp(n, rate = 0.5)
# )
# volcano_plot(gene_df, "log2FC", "neglog10p", label_col = "gene")


# ------------------------------------------------------------------------------
# 10. PCA Biplot
# ------------------------------------------------------------------------------
pca_biplot <- function(data, scale = TRUE,
                       group_var = NULL,
                       title = "PCA Biplot") {
  num_data <- data %>% select(where(is.numeric))
  pca_res  <- prcomp(num_data, scale. = scale)

  var_exp  <- round(summary(pca_res)$importance[2, 1:2] * 100, 1)

  scores   <- as.data.frame(pca_res$x[, 1:2])
  names(scores) <- c("PC1", "PC2")

  loadings <- as.data.frame(pca_res$rotation[, 1:2])
  loadings$variable <- rownames(loadings)
  scale_factor <- max(abs(scores)) / max(abs(loadings[, 1:2])) * 0.7

  if (!is.null(group_var)) {
    scores[[group_var]] <- factor(data[[group_var]])
  }

  p <- ggplot(scores, aes(x = PC1, y = PC2)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray60") +
    geom_vline(xintercept = 0, linetype = "dashed", color = "gray60")

  if (!is.null(group_var)) {
    p <- p + geom_point(aes(color = .data[[group_var]]),
                        size = 2.5, alpha = 0.8) +
      scale_color_brewer(palette = "Set1")
  } else {
    p <- p + geom_point(size = 2.5, alpha = 0.8, color = "#4393C3")
  }

  # เพิ่ม loading arrows
  p <- p +
    geom_segment(data = loadings,
                 aes(x = 0, y = 0,
                     xend = PC1 * scale_factor,
                     yend = PC2 * scale_factor),
                 arrow = arrow(length = unit(0.25, "cm")),
                 color = "#D6604D", linewidth = 0.8) +
    ggrepel::geom_text_repel(data = loadings,
                              aes(x = PC1 * scale_factor,
                                  y = PC2 * scale_factor,
                                  label = variable),
                              color = "#D6604D", size = 3.5) +
    theme_research() +
    labs(title = title,
         x = paste0("PC1 (", var_exp[1], "%)"),
         y = paste0("PC2 (", var_exp[2], "%)"))

  p
}

# ตัวอย่างการใช้งาน
# pca_biplot(iris, group_var = "Species")


# ==============================================================================
# ตัวอย่างการรันกราฟทั้งหมดพร้อมกัน (ใช้ข้อมูลจาก R)
# ==============================================================================
demo_all_plots <- function() {
  set.seed(42)

  p1 <- scatter_plot(mtcars, "wt", "mpg",
                     title = "1. Scatter Plot: Weight vs MPG")

  p2 <- boxviolin_plot(iris, "Species", "Sepal.Length",
                       title = "2. Box/Violin: Sepal Length by Species")

  p3 <- bar_plot(iris, "Species", "Sepal.Width", error = "se",
                 title = "3. Bar Chart: Mean Sepal Width ± SE")

  p4 <- histogram_plot(iris, "Sepal.Length", fill_var = "Species",
                       title = "4. Histogram: Sepal Length Distribution")

  p5 <- correlation_heatmap(mtcars,
                             title = "5. Correlation Matrix: mtcars")

  df_ts <- data.frame(
    time  = rep(1:10, 2),
    value = c(cumsum(rnorm(10, 0.5)), cumsum(rnorm(10, 0.3))),
    group = rep(c("Treatment", "Control"), each = 10)
  )
  p6 <- line_plot(df_ts, "time", "value", group_var = "group",
                  title = "6. Line Plot: Treatment vs Control")

  n <- 400
  gene_df <- data.frame(
    gene      = paste0("Gene", 1:n),
    log2FC    = rnorm(n, 0, 1.5),
    neglog10p = rexp(n, 0.4)
  )
  p7 <- volcano_plot(gene_df, "log2FC", "neglog10p",
                     title = "7. Volcano Plot: DE Genes")

  p8 <- pca_biplot(iris, group_var = "Species",
                   title = "8. PCA Biplot: Iris Dataset")

  list(scatter        = p1,
       boxviolin      = p2,
       barchart       = p3,
       histogram      = p4,
       heatmap        = p5,
       lineplot       = p6,
       volcano        = p7,
       pca            = p8)
}

# รันทั้งหมด:
# plots <- demo_all_plots()
# plots$scatter
# plots$boxviolin
# ...
