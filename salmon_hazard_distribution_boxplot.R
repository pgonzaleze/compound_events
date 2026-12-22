


## ----------------------------------------------------------------------- ##
## Distribution of Salmon Aquaculture Relative Hazard Exposure by Country  ##
## Data: Salmon_Hazard_Exposure.csv                                        ##
## ----------------------------------------------------------------------- ##

library(ggplot2)
library(dplyr)

# Load data 
df <- read.csv("Salmon_Hazard_Exposure.csv", stringsAsFactors = FALSE)

# Country lookup 
# The hazard CSV has no Country column, only EEZID. Map the EEZ ids of the
# target countries here.
eez_lookup <- tribble(
  ~EEZID, ~Country,
  36,     "Australia",
  554,    "New Zealand",
  925,    "Canada",         # Pacific
  926,    "Canada",         # Atlantic
  924,    "Canada",         # Arctic / Hudson Bay
  826,    "United Kingdom",
  578,    "Norway",
  152,    "Chile"
)

target_countries <- c("Australia", "New Zealand", "Canada",
                      "United Kingdom", "Norway", "Chile")


cat("EEZIDs not mapped to a target country (top 10 by n):\n")
df %>%
  filter(!EEZID %in% eez_lookup$EEZID) %>%
  count(EEZID, sort = TRUE) %>%
  head(10) %>%
  as.data.frame() %>%
  print()

df_filtered <- df %>%
  inner_join(eez_lookup, by = "EEZID") %>%
  mutate(
    Exposure_score = round(Exposure_score, 2),
    Country = factor(Country, levels = target_countries)
  )

# Sample sizes per country (for axis labels) 
n_labels <- df_filtered %>%
  count(Country) %>%
  mutate(label = paste0(Country, "\n(n=", n, ")"))

label_map <- setNames(n_labels$label, n_labels$Country)
print(as.data.frame(n_labels))

# Plot 
colors <- c("#4C72B0", "#55A868", "#C44E52", "#8172B2", "#CCB974", "#64B5CD")

p <- ggplot(df_filtered, aes(x = Country, y = Exposure_score, fill = Country)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 21, outlier.size = 1.5) +
  scale_fill_manual(values = colors) +
  scale_x_discrete(labels = label_map) +
  labs(
    x = NULL,
    y = "Relative hazard exposure (1-10)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "none",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  )

print(p)

# Summary statistics (for the Results text) 
summary_country <- df_filtered %>%
  group_by(Country) %>%
  summarise(
    n         = n(),
    median    = round(median(Exposure_score), 1),
    q25       = round(quantile(Exposure_score, 0.25), 1),
    q75       = round(quantile(Exposure_score, 0.75), 1),
    pct_high  = round(100 * mean(Exposure_class == "High"), 1),
    pct_both_hazards = round(100 * mean(N_hazards == 2), 1),
    .groups = "drop"
  )
print(as.data.frame(summary_country))

# # Save 
#ggsave("exposure_distribution_boxplot.svg", p, width = 6, height = 3)
