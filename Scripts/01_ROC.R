# Install packages if needed:
# install.packages(c("tidyverse", "pROC"))

library(tidyverse)
library(pROC)

# ---------------------------------------------------------
# 1. Load and prepare data
# ---------------------------------------------------------
# OPTION A: If saved in tidy/long format (columns: status, value)
df <- read_csv("Data/roc_data.csv", show_col_types = FALSE) %>%
    drop_na(Status, Value) %>%
    mutate(Status = factor(Status, levels = c("Negative", "Positive")))

# OPTION B: Uncomment below if exported directly from your 2-column Prism table
# (columns named: positive, negative)
# df <- read_csv("roc_data.csv", show_col_types = FALSE) %>%
#   pivot_longer(
#     cols = everything(),
#     names_to = "status",
#     values_to = "value"
#   ) %>%
#   drop_na(value) %>%
#   mutate(
#     status = recode(status, "negative" = "Negative", "positive" = "Positive"),
#     status = factor(status, levels = c("Negative", "Positive"))
#   )

# ---------------------------------------------------------
# 2. Compute ROC curve, AUC, and 95% Confidence Intervals
# ---------------------------------------------------------
# direction = "<" assumes Positive values are generally higher than Negative values
roc_obj <- roc(
    response  = df$Status,
    predictor = df$Value,
    levels    = c("Negative", "Positive"),
    direction = "<",
    quiet     = TRUE
)

# DeLong 95% CI for AUC
auc_ci <- ci.auc(roc_obj, method = "delong")
auc_label <- sprintf(
    "AUC = %.3f\n(95%% CI: %.3f\u2013%.3f)",
    auc_ci[2], auc_ci[1], auc_ci[3]
)

# Extract ROC coordinates for ggplot2
roc_df <- tibble(
    specificity = roc_obj$specificities,
    sensitivity = roc_obj$sensitivities,
    fpr         = 1 - roc_obj$specificities
) %>%
    arrange(fpr, sensitivity)

# Optional: Bootstrapped 95% CI ribbon around the ROC curve
set.seed(42)
ci_se_obj <- ci.se(roc_obj, specificities = seq(0, 1, by = 0.01), boot.n = 2000)
ci_df <- tibble(
    specificity = as.numeric(rownames(ci_se_obj)),
    fpr         = 1 - as.numeric(rownames(ci_se_obj)),
    se_low      = ci_se_obj[, 1],
    se_high     = ci_se_obj[, 3]
) %>%
    arrange(fpr)

# ---------------------------------------------------------
# 3. Build Nature-styled ggplot2 ROC figure
# ---------------------------------------------------------
# Nature single-column figure standard: Helvetica/Arial, 6-7 pt font, clean axes
npg_blue <- "#3C5488"

roc_plot <- ggplot(roc_df, aes(x = fpr, y = sensitivity)) +
    # 95% CI confidence band (remove these 4 lines if you prefer a bare ROC line)
    geom_ribbon(
        data = ci_df,
        aes(x = fpr, ymin = se_low, ymax = se_high),
        inherit.aes = FALSE,
        fill = npg_blue,
        alpha = 0.15
    ) +
    # Diagonal chance reference line
    geom_abline(
        intercept = 0, slope = 1,
        linetype = "dashed", color = "grey55", linewidth = 0.4
    ) +
    # Main ROC curve
    geom_path(color = npg_blue, linewidth = 0.8) +
    # AUC & 95% CI annotation inside bottom-right corner
    annotate(
        "text",
        x = 0.97, y = 0.06,
        label = auc_label,
        hjust = 1, vjust = 0,
        size = 6.5 / .pt,        # Exact 6.5 pt font size
        lineheight = 1.15,
        color = "black"
    ) +
    scale_x_continuous(
        name = "1 \u2212 Specificity (False positive rate)",
        limits = c(0, 1),
        breaks = seq(0, 1, by = 0.2),
        expand = c(0.01, 0.01)
    ) +
    scale_y_continuous(
        name = "Sensitivity (True positive rate)",
        limits = c(0, 1),
        breaks = seq(0, 1, by = 0.2),
        expand = c(0.01, 0.01)
    ) +
    coord_equal() +
    theme_classic(base_size = 7, base_family = "sans") +
    theme(
        axis.line        = element_line(color = "black", linewidth = 0.4),
        axis.ticks       = element_line(color = "black", linewidth = 0.4),
        axis.ticks.length = unit(1.2, "mm"),
        axis.text        = element_text(color = "black", size = 6.5),
        axis.title       = element_text(color = "black", size = 7),
        plot.margin      = margin(4, 6, 4, 4, unit = "mm")
    )

print(roc_plot)

# ---------------------------------------------------------
# 4. Export at exact Nature single-column dimensions
# ---------------------------------------------------------
# Preferred vector format (PDF) for Nature line art
ggsave(
    filename = "Figures/Figure_ROC_Nature.pdf",
    plot     = roc_plot,
    width    = 89,
    height   = 89,
    units    = "mm",
    device   = cairo_pdf
)

# Optional high-resolution raster backup (600 DPI TIFF)
ggsave(
    filename    = "Figures/Figure_ROC_Nature.tiff",
    plot        = roc_plot,
    width       = 89,
    height      = 89,
    units       = "mm",
    dpi         = 600,
    compression = "lzw"
)
