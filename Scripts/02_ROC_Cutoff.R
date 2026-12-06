# Full table of all thresholds, sensitivities, and specificities
all_cutoffs <- coords(
    roc_obj,
    x         = "all",
    ret       = c("threshold", "sensitivity", "specificity"),
    transpose = FALSE
) %>%
    as_tibble() %>%
    filter(is.finite(threshold)) %>%
    mutate(youden_j = sensitivity + specificity - 1)

# Example: highest sensitivity achieving at least 95% specificity
spec95_cutoff <- all_cutoffs %>%
    filter(specificity >= 0.95) %>%
    slice_max(sensitivity, n = 1)

print(spec95_cutoff)

# Optional: export full cutoff table for Supplementary / Source Data
write_csv(all_cutoffs, "Results/roc_all_cutoffs.csv")
