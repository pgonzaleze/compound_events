
############################################################
#          Relative hazard exposure distribution:          #   
#  Operating vs Discovered / In Development (oil and gas)  #
############################################################

library(tidyverse)   # loads ggplot2 + dplyr


# Columns used:
#   Exposure_score : 1-10 percentile rank of Cat 3 exceedance probability among
#                    sites with a projected value; blank (NA) = not ranked
#   Exposure_class : "No projected exposure", "Low", "Medium", "High"
#                    (tertiles among ranked sites, defined in the main script)

#### For Fig. 5b ####
# TRUE : denominator = all sites, four classes (incl. "No projected exposure")
# FALSE: denominator = ranked (exposed) sites only, three classes
include_no_exposure <- TRUE

#### Load data ####
df <- read.csv("Oil_Gas_Hazard_Exposure.csv", stringsAsFactors = FALSE)
class_levels <- c("No projected exposure", "Low", "Medium", "High")

#### Create the comparison group ####
# Status has 3 levels: "operating", "discovered", "in development".
# The latter two are merged into one group.
df <- df %>%
  mutate(
    Group = if_else(Status == "operating",
                    "Operating",
                    "Discovered / In Development"),
    Exposure_class = factor(Exposure_class, levels = class_levels)
  )

cat("Sites in file:", nrow(df), "\n")
cat("Ranked sites (Exposure_score present):", sum(!is.na(df$Exposure_score)), "\n")
cat("Not ranked (no projected exposure):", sum(is.na(df$Exposure_score)), "\n\n")

# Histograms and boxplots only make sense for ranked sites
df_ranked <- df %>% filter(!is.na(Exposure_score))

#### Histogram (Fig. 5a) ####
p_hist <- ggplot(df_ranked, aes(x = Exposure_score, fill = Group)) +
  geom_histogram(bins = 30, color = "white", alpha = 0.85) +
  facet_wrap(~ Group, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c(
    "Operating" = "#660033",
    "Discovered / In Development" = "#003366"
  )) +
  labs(
    x = "Relative hazard exposure (1-10)",
    y = "Count"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
print(p_hist)

#### Boxplot ####
p_box <- ggplot(df_ranked, aes(x = Group, y = Exposure_score, fill = Group)) +
  geom_boxplot(alpha = 0.7, outlier.color = "red") +
  scale_fill_manual(values = c(
    "Operating" = "#660033",
    "Discovered / In Development" = "#003366"
  )) +
  labs(x = "", y = "Relative hazard exposure (1-10)") +
  theme_minimal() +
  theme(legend.position = "none")
print(p_box)

#### Summary stats (ranked sites only) ####
summary_table <- df %>%
  group_by(Group) %>%
  summarise(
    n_sites   = n(),
    n_ranked  = sum(!is.na(Exposure_score)),
    pct_ranked = round(100 * n_ranked / n_sites, 1),
    mean      = mean(Exposure_score, na.rm = TRUE),
    median    = median(Exposure_score, na.rm = TRUE),
    sd        = sd(Exposure_score, na.rm = TRUE),
    min       = min(Exposure_score, na.rm = TRUE),
    max       = max(Exposure_score, na.rm = TRUE),
    .groups = "drop"
  )
print(as.data.frame(summary_table))


########## ========================================================== ########
# % SUMMARY STATS (Fig. 5b)
########## ========================================================== #######
# Exposure_class comes from the main script (tertiles among all ranked sites, 
# pooled across project stages),

df_b <- if (include_no_exposure) {
  df
} else {
  df %>% filter(Exposure_class != "No projected exposure") %>%
    mutate(Exposure_class = droplevels(Exposure_class))
}

pct_table <- df_b %>%
  count(Group, Exposure_class, .drop = FALSE) %>%
  group_by(Group) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ungroup()
print(as.data.frame(pct_table))

#### Stacked % bar chart ####
fill_cols <- c("No projected exposure" = "#CCCCCC",
               "Low"    = "#666699",
               "Medium" = "#996699",
               "High"   = "#CC3399")

p_bar <- ggplot(pct_table, aes(x = Group, y = pct, fill = Exposure_class)) +
  geom_col(position = position_fill(reverse = TRUE)) +
  scale_y_continuous(labels = scales::percent_format(scale = 1)) +
  scale_fill_manual(values = fill_cols, drop = FALSE) +
  labs(x = "", y = "% of Sites", fill = "Exposure class") +
  coord_flip() +
  theme_minimal()
print(p_bar)

##### % difference in mean exposure, Operating vs Discovered/In Development ####
# (ranked sites only)
means <- summary_table$mean
pct_diff <- round(100 * (means[summary_table$Group == "Operating"] -
                           means[summary_table$Group == "Discovered / In Development"]) /
                    means[summary_table$Group == "Discovered / In Development"], 1)
cat("Among ranked sites, Operating sites have a", pct_diff,
    "% higher mean relative hazard exposure than Discovered / In Development sites.\n")

# #### Save figures if needed ####
#ggsave("Fig5a_oilgas_hist.svg", p_hist, width = 6, height = 2.5)
# ggsave("Fig5b_oilgas_classes.svg", p_bar, width = 7, height = 3)
