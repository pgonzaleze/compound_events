#### ============================================================== ####
# Relative hazard exposure — Offshore Oil & Gas Infrastructure
# Hazard: Cat_3 = annual exceedance probability (AEP) of Category 3 storm
#         conditions (projected to 2050).
#
# Logic:
#   1. Sites with a Cat_3 value are "exposed". Their Cat_3 values are
#      converted to a percentile rank (1-10) among the exposed sites.
#      This rank IS the relative hazard exposure (single hazard, so there is
#      nothing to aggregate).
#   2. Low / Medium / High = tertiles of that score among exposed sites.
#   3. Sites with Cat_3 = NA are NOT ranked. They form one class,
#      "No projected exposure" (the black points in Fig. 4a).
#### ============================================================== ####

library(dplyr)
library(readr)

storm_lat_limit <- 40   # degrees; used ONLY to flag sites (Beyond_40), not to filter

#### Read data ####
df <- read_csv("Oil_Gas_Compound_Events_Full.csv")
cat("Total sites in file:", nrow(df), "\n")

# Filter by status
df <- df %>% filter(Status %in% c("operating", "discovered", "in development"))
cat("Sites kept (operating / discovered / in development):", nrow(df), "\n")

#### Percentile-rank normalisation to 1-10 ####
# Ties get the average rank. NAs stay NA and are not part of the ranking.
pct_rank_norm <- function(x) {
  r   <- rank(x, na.last = "keep", ties.method = "average")
  pct <- (r - 1) / (sum(!is.na(x)) - 1)
  1 + pct * 9
}

#### Relative hazard exposure (exposed sites only) ####
df <- df %>%
  mutate(Exposure_score = pct_rank_norm(Cat_3))   # NA where Cat_3 is NA

cat("\nSites with Cat_3 (ranked):", sum(!is.na(df$Cat_3)), "of", nrow(df), "\n")
cat("Sites with Cat_3 = NA (not ranked):", sum(is.na(df$Cat_3)), "\n")
cat("Cat_3 zeros in data:", sum(df$Cat_3 == 0, na.rm = TRUE),
    "(NA is therefore the only 'no exposure' code)\n")

#### Tertile classes among exposed sites ####
tert <- quantile(df$Exposure_score, probs = c(1/3, 2/3), na.rm = TRUE)
cat("Tertile cut-offs on the 1-10 score:", round(tert, 2), "\n")

lvl <- c("No projected exposure", "Low", "Medium", "High")

df <- df %>%
  mutate(
    Exposure_class = case_when(
      is.na(Cat_3)             ~ "No projected exposure",
      Exposure_score <= tert[1] ~ "Low",
      Exposure_score <= tert[2] ~ "Medium",
      TRUE                      ~ "High"
    ),
    Exposure_class = factor(Exposure_class, levels = lvl),
    Beyond_40      = abs(Latitude) > storm_lat_limit   # flag only
  )

cat("\nSites beyond", storm_lat_limit, "deg:", sum(df$Beyond_40),
    "| of which ranked (Cat_3 present):", sum(df$Beyond_40 & !is.na(df$Cat_3)), "\n")

#### Table 1: physical hazard values per class ####
# NA-safe min / median / max (classes without a Cat_3 value return NA)
# smin <- function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
# smed <- function(x) if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)
# smax <- function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
# 
# tab_physical <- df %>%
#   group_by(Exposure_class) %>%
#   summarise(
#     n            = n(),
#     Cat3_AEP_min = smin(Cat_3),
#     Cat3_AEP_med = smed(Cat_3),
#     Cat3_AEP_max = smax(Cat_3),
#     score_min    = smin(Exposure_score),
#     score_max    = smax(Exposure_score),
#     .groups = "drop"
#   ) %>%
#   mutate(across(where(is.numeric), ~ round(.x, 3)))
# cat("\n--- Physical Cat_3 AEP range per exposure class (dataset units) ---\n")
# print(as.data.frame(tab_physical))

#### Table 2: class composition by project status (Fig. 5b) ####
df <- df %>%
  mutate(Stage = ifelse(Status == "operating", "Operating",
                        "Discovered / In development"))

tab_status_n <- table(df$Stage, df$Exposure_class)
cat("\n--- Sites per class and stage (counts) ---\n")
print(tab_status_n)
cat("\n--- % of sites per class within each stage (all sites) ---\n")
print(round(100 * prop.table(tab_status_n, 1), 1))

# Same, but only among exposed (ranked) sites
exposed <- df %>% filter(!is.na(Cat_3))
tab_exp <- table(exposed$Stage, droplevels(exposed$Exposure_class))
cat("\n--- % of EXPOSED sites per tertile within each stage ---\n")
print(round(100 * prop.table(tab_exp, 1), 1))

cat("\n--- Sites beyond 40 deg by class (reliability flag) ---\n")
print(table(df$Beyond_40, df$Exposure_class, dnn = c("Beyond_40", "class")))

#### Table 3: bathymetry as a potential moderator (not part of the index) ####
cat("\n--- Exposure class x bathymetry class (counts) ---\n")
print(table(df$Exposure_class, df$Bathymetry_class))
cat("\nSpearman rho, Cat_3 vs Bathymetry_class (exposed sites):",
    round(cor(exposed$Cat_3, exposed$Bathymetry_class, method = "spearman"), 3), "\n")

#### Save results if needed ####
out <- df %>%
  select(Unit_ID, Unit_Name, Country_Area, Status, Stage, Production_start_year,
         Operator, Latitude, Longitude, Cat_3, Bathymetry_class,
         Exposure_score, Exposure_class, Beyond_40)
# na = "" writes blanks (not the text "NA") so ArcGIS Pro reads score fields as numeric
#write_csv(out, "Oil_Gas_Hazard_Exposure.csv", na = "")
#write_csv(tab_physical, "Oil_Gas_Exposure_Class_Physical_Ranges.csv", na = "")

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
  "<b>", df$Unit_Name, "</b><br>",
  "Operator: ", df$Operator, "<br>",
  "Status: ", df$Status, "<br>",
  "<b>Relative hazard exposure:</b> ",
  ifelse(is.na(df$Exposure_score), as.character(df$Exposure_class),
         paste0(round(df$Exposure_score, 1), " / 10 (", df$Exposure_class, ")")), "<br>",
  "Cat_3 AEP: ", ifelse(is.na(df$Cat_3), "no value", round(df$Cat_3, 3)), "<br>",
  "Bathymetry class: ", df$Bathymetry_class
)

exp_df  <- df %>% filter(!is.na(Exposure_score))
none_df <- df %>% filter(is.na(Exposure_score))

m <- leaflet() %>%
  addProviderTiles(basemap) %>%
  # sites with no ranked exposure: black (as in Fig. 4a)
  addCircleMarkers(
    data = none_df, lng = ~Longitude, lat = ~Latitude,
    radius = 3, color = "#000000", opacity = 0.4, weight = 0.5,
    fillColor = "#000000", fillOpacity = 0.6, popup = ~popup_html
  ) %>%
  addCircleMarkers(
    data = exp_df, lng = ~Longitude, lat = ~Latitude,
    radius = ~3 + (Exposure_score - 1) * 0.45,
    color = "#000000", opacity = 0.25, weight = 0.5,
    fillColor = ~pal(Exposure_score), fillOpacity = 0.85, popup = ~popup_html
  ) %>%
  addLegend(
    pal = pal, values = c(1, 10),
    title = "Relative hazard exposure (1-10)", position = "bottomright"
  )
m
#saveWidget(m, "OilGas_Hazard_Exposure_Map.html", selfcontained = TRUE)
