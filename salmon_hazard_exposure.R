#### ================================================================= ####
# Relative hazard exposure — Salmon Aquaculture (actual / potential) sites
# Hazards: MHW    = marine heatwave intensity
#          TS_AEP = annual exceedance probability of tropical-storm conditions
# Logic:
#   1. Each hazard is converted to a percentile rank (1-10) among the sites
#      that have a value for that hazard.
#   2. A hazard that is absent at a site (NA) contributes 0, i.e. no exposure.
#      The index is therefore the SUM of the two hazard ranks, so adding a
#      hazard can never lower a site's exposure.
#   3. The sum is converted to a percentile rank among all scored sites and
#      rescaled to 1-10 (= relative to all scored sites of this sector).
#   4. Low / Medium / High = tertiles of the final score.
#   5. Sites with both MHW and TS_AEP missing are excluded (no hazard data).
#### ================================================================= ####

library(dplyr)
library(readr)

#### Read data ####
df <- read_csv("Salmon_Aquaculture_Compund_Events.csv")
cat("Total rows in file:", nrow(df), "\n")

#### Keep only actual or potential farm locations ####
df <- df %>% filter(Potential_Farm_Location == 1)
cat("Rows flagged as farm / potential-farm location:", nrow(df), "\n")

#### Drop rows with no hazard data at all ####
n_before <- nrow(df)
df <- df %>% filter(!(is.na(MHW) & is.na(TS_AEP)))
cat("Dropped", n_before - nrow(df), "rows missing both MHW and TS_AEP\n")
cat("Sites scored:", nrow(df), "\n")

# NA coding check: neither hazard contains zeros, so NA = no exposure / no value
cat("Zeros in MHW:", sum(df$MHW == 0, na.rm = TRUE),
    "| zeros in TS_AEP:", sum(df$TS_AEP == 0, na.rm = TRUE), "\n")

#### Percentile-rank normalisation to 1-10 ####
pct_rank_norm <- function(x) {
  r   <- rank(x, na.last = "keep", ties.method = "average")
  pct <- (r - 1) / (sum(!is.na(x)) - 1)
  1 + pct * 9
}

tertile_class <- function(x) {
  q <- quantile(x, probs = c(1/3, 2/3), na.rm = TRUE)
  factor(ifelse(x <= q[1], "Low", ifelse(x <= q[2], "Medium", "High")),
         levels = c("Low", "Medium", "High"))
}

df <- df %>%
  mutate(
    MHW_rank = pct_rank_norm(MHW),      # NA stays NA here
    TS_rank  = pct_rank_norm(TS_AEP)
  )

cat("\nSpearman rho MHW vs TS_AEP (sites with both):",
    round(cor(df$MHW, df$TS_AEP, use = "complete.obs", method = "spearman"), 3), "\n")

#### Relative hazard exposure: sum of hazard ranks (absent hazard = 0) ####
df <- df %>%
  mutate(
    Exposure_sum   = coalesce(MHW_rank, 0) + coalesce(TS_rank, 0),
    N_hazards      = (!is.na(MHW)) + (!is.na(TS_AEP)),
    Exposure_score = pct_rank_norm(Exposure_sum),
    Exposure_class = tertile_class(Exposure_score)
  )

cat("\nHazards present per site:\n")
print(table(df$N_hazards))
cat("Tertile cut-offs on the 1-10 score:",
    round(quantile(df$Exposure_score, c(1/3, 2/3)), 2), "\n")

#### Table 1: physical hazard values per class ####
tab_physical <- df %>%
  group_by(Exposure_class) %>%
  summarise(
    n               = n(),
    MHW_min         = min(MHW, na.rm = TRUE),
    MHW_median      = median(MHW, na.rm = TRUE),
    MHW_max         = max(MHW, na.rm = TRUE),
    pct_with_MHW    = 100 * mean(!is.na(MHW)),
    pct_with_storm  = 100 * mean(!is.na(TS_AEP)),
    TS_AEP_min      = min(TS_AEP, na.rm = TRUE),
    TS_AEP_median   = median(TS_AEP, na.rm = TRUE),
    TS_AEP_max      = max(TS_AEP, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.x), NA, round(.x, 3))))
cat("\n--- Physical hazard ranges per exposure class ---\n")
print(as.data.frame(tab_physical))

#### Table 2: class composition by EEZ (map EEZID -> country for Fig. 5c) ####
tab_eez <- df %>%
  count(EEZID, Exposure_class) %>%
  group_by(EEZID) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ungroup()
#print(tab_eez, n = Inf)

#### Table 3: bathymetry as a potential moderator (not part of the index) ####
cat("\n--- Exposure class x bathymetry class (counts) ---\n")
print(table(df$Exposure_class, df$bathymetry_class))
cat("\nSpearman rho, final score vs bathymetry_class:",
    round(cor(df$Exposure_score, df$bathymetry_class, method = "spearman"), 3), "\n")

#### Sensitivity of the aggregation ####
# A: main index (sum of ranks, absent hazard = 0)
# B: mean of available ranks (previous approach)
# C: maximum rank (closest to OR logic: worst hazard dominates)
# D: max rank, complete cases only (compared with the sum on the same sites)
# E: heatwave weighted 2:1 over storm (heatwaves feed two pathways in Fig. 1b:
#    extreme temperature and biological/environmental stressors)
sens <- df %>%
  mutate(
    A = Exposure_score,
    B = pct_rank_norm(rowMeans(cbind(MHW_rank, TS_rank), na.rm = TRUE)),
    C = pct_rank_norm(pmax(coalesce(MHW_rank, 0), coalesce(TS_rank, 0))),
    E = pct_rank_norm(2 * coalesce(MHW_rank, 0) + coalesce(TS_rank, 0))
  )

compare <- function(alt, label, data = sens) {
  tibble(
    alternative       = label,
    n_sites           = nrow(data),
    spearman_vs_main  = round(cor(data$A, data[[alt]], method = "spearman"), 3),
    pct_changing_tert = round(100 * mean(tertile_class(data$A) != tertile_class(data[[alt]])), 1)
  )
}

cc <- sens %>%
  filter(N_hazards == 2) %>%
  mutate(A = pct_rank_norm(MHW_rank + TS_rank),     # main index within complete cases
         D = pct_rank_norm(pmax(MHW_rank, TS_rank)))

sens_table <- bind_rows(
  compare("B", "Mean of available ranks"),
  compare("C", "Maximum rank"),
  compare("E", "Heatwave weighted 2:1 over storm"),
  compare("D", "Max rank, complete cases only", data = cc)
)
cat("\n--- Sensitivity of site ranking to the aggregation rule ---\n")
print(as.data.frame(sens_table))
# Note: sum vs mean is identical for complete cases (same ranking), so the
# only real difference between them is how sites with one missing hazard are
# treated.

#### Save results if needed ####
out <- df %>%
  select(LON, LAT, EEZID, Potential_Farm_Location,
         MHW, TS_AEP, bathymetry_class, N_hazards,
         Exposure_score, Exposure_class)
# na = "" writes blanks (not the text "NA") so ArcGIS Pro reads score fields as numeric
#write_csv(out, "Salmon_Hazard_Exposure.csv", na = "")
#write_csv(tab_physical, "Salmon_Exposure_Class_Physical_Ranges.csv", na = "")
#write_csv(sens_table, "Salmon_Aggregation_Sensitivity.csv", na = "")

#### MAP (interactive, for inspection) ####
#### --- MAP SECTION BELOW --- ####
library(leaflet)
library(htmlwidgets)

# Basemap. If a basemap shows "API key required", switch to another provider.
# Options that normally need no key: "Esri.WorldGrayCanvas", "Esri.OceanBasemap",
# "OpenTopoMap", or use addTiles() (OpenStreetMap) instead of addProviderTiles().
# Updating the provider list can also help: install.packages("leaflet.providers")
basemap <- "Esri.WorldGrayCanvas"

pal <- colorNumeric(
  palette = c("#2b83ba", "#abdda4", "#ffffbf", "#fdae61", "#d7191c"),
  domain = c(1, 10)
)

df$popup_html <- paste0(
  "<b>Relative hazard exposure:</b> ", round(df$Exposure_score, 1), " / 10 (",
  df$Exposure_class, ")<br>",
  "MHW: ", ifelse(is.na(df$MHW), "no value", round(df$MHW, 1)), "<br>",
  "TS_AEP: ", ifelse(is.na(df$TS_AEP), "no value", round(df$TS_AEP, 3)), "<br>",
  "Bathymetry class: ", df$bathymetry_class, "<br>",
  "Hazards present: ", df$N_hazards, "/2"
)

m <- leaflet(df) %>%
  addProviderTiles(basemap) %>%
  addCircleMarkers(
    lng = ~LON, lat = ~LAT,
    radius = 3,
    color = "#000000", opacity = 0.2, weight = 0.3,
    fillColor = ~pal(Exposure_score), fillOpacity = 0.85,
    popup = ~popup_html
  ) %>%
  addLegend(
    pal = pal, values = c(1, 10),
    title = "Relative hazard exposure (1-10)", position = "bottomright"
  )
m
#saveWidget(m, "Salmon_Hazard_Exposure_Map.html", selfcontained = TRUE)
