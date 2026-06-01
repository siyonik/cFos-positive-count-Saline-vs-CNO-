library(ggplot2)

# Per-sample averages from your spreadsheet
data <- data.frame(
    average = c(16, 15.67, 4, 6.33,      # Saline samples
                22, 29, 10.67, 28, 14.5), # CNO samples
    group = c("Saline", "Saline", "Saline", "Saline",
              "CNO", "CNO", "CNO", "CNO", "CNO")
)

# Set group order so Saline appears first
data$group <- factor(data$group, levels = c("Saline", "CNO"))

# Run t-test to get exact P value
ttest <- t.test(average ~ group, data = data)
p_value <- round(ttest$p.value, 3)
p_label <- paste0("P=", p_value)

# Calculate mean and SEM for each group
summary_data <- aggregate(average ~ group, data = data,
                          FUN = function(x) c(mean = mean(x),
                                              sem = sd(x)/sqrt(length(x))))
sem_df <- data.frame(
    group = summary_data$group,
    mean  = summary_data$average[, "mean"],
    sem   = summary_data$average[, "sem"]
)

# Plot
ggplot(sem_df, aes(x = group, y = mean, fill = group)) +
    geom_bar(stat = "identity", width = 0.5,
             color = "black", linewidth = 0.8) +
    geom_errorbar(aes(ymin = mean - sem, ymax = mean + sem),
                  width = 0.12, linewidth = 0.8) +
    geom_jitter(data = data, aes(x = group, y = average),
                width = 0.08, size = 3, alpha = 0.6,
                color = "grey40", inherit.aes = FALSE) +
    # P value bracket
    annotate("segment", x = 1, xend = 2,
             y = 34, yend = 34, linewidth = 0.7) +
    annotate("text", x = 1.5, y = 35.5,
             label = p_label, size = 4) +
    scale_fill_manual(values = c("Saline" = "white",
                                 "CNO"    = "#3778B8")) +
    scale_y_continuous(expand = c(0, 0), limits = c(0, 40)) +
    labs(
        title = "cFos Positive Count: Saline vs CNO",
        x     = NULL,
        y     = "cFos positive count"
    ) +
    theme_classic() +
    theme(
        legend.position  = "none",
        plot.title       = element_text(hjust = 0.5, face = "bold", size = 14),
        axis.text.x      = element_text(size = 13, face = "bold", color = "black"),
        axis.text.y      = element_text(size = 11),
        axis.title.y     = element_text(size = 12, face = "bold"),
        axis.line        = element_line(color = "black")
    )
