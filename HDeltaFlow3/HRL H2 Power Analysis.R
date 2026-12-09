
# ============================================================
# Title: HRL Outflow Hypothesis 2 Power Analysis
  #Power to detect spatial shifts in YoY LFS distribution
# Author: Michael Tillotson, PhD
# Affiliation: ICF
# Date: 2026-06-15, Updated 2026-12-07
# Script version: 1.0
# Project: Healthy Rivers and Landscapes Science Plan
# ============================================================
#   Description:
#   This script implements a workflow for estimating spatial centroids
# of LFS survey data, projecting them onto a one-dimensional longitudinal
# axis, quantifying centroid shifts, and evaluating detectability of
# spatial changes using a bootstrap-based power analysis. Relationships
# between centroid metrics and environmental covariates are also explored.
# 
# ------------------------------------------------------------
#   Key Assumptions:
# - Station samples are representative and exchangeable for bootstrap
# - PCA axis adequately represents dominant spatial gradient
# - Sampling variability is independent between surveys
# - Relationships with covariates are approximately linear (for Pearson r)
# ------------------------------------------------------------
#   File Dependencies: 
#   `HRL H2 helper functions.R` `HRL H2 Data Prep.R`
# ============================================================

#Source script dependencies 

source("HRL H2 helper functions.R")
source("HRL H2 Data Prep.R")

#======================================================================
#Report data summary
#======================================================================
lfsSamples%>%group_by(Source)%>%summarise(length(unique(Station)))


# =====================================================================
#Calculate differences in weighted centroids, by survey for 20mm and SLS
# =====================================================================

surveyDiffs <- lfsSamples %>%
  arrange(Source,Date)%>%
  # 1. subset as needed
  filter(Survey<11|Source=="SLS") %>%
  
  # 2. weighted centroids per WY × Survey
  group_by(WY, Survey,Source) %>%
  group_modify(~ {
    wc <- weighted_centroid(.x)
    
    wc$WY <- unique(.x$WY)
    wc$Survey <- unique(.x$Survey)
    
    # Add median survey date
    wc$median_date <- median(as_date(.x$Date), na.rm = TRUE)
    wc$catch <- sum(.x$standardCatch, na.rm = TRUE)
    
    wc
  }) %>%
  ungroup() %>%
  st_as_sf() %>%
  
  filter(!st_is_empty(geometry)) %>%
  
  # 3. project to 1-D
  {
    coords <- st_coordinates(.)
    mutate(
      .,
      centroid_1d = ref_proj - as.numeric(coords %*% axis_vec_SLS)
    )
  } %>%
  as_tibble()%>%
  # 4. calculate differences between adjacent surveys within WY and study
  arrange(Source,median_date) %>%
  group_by(Source,WY) %>%
  mutate(
    centroid_delta = round(centroid_1d - lag(centroid_1d))
  ) %>%
  ungroup()



wytDiffs <- lfsSamples %>%
  left_join(dayflow%>%select(WY,SacWYType)%>%distinct())%>%
  replace_na(list(SacWYType="BN"))%>%
  arrange(Source,Month,SacWYType)%>%
  # 1. subset as needed
  filter(Month<7,Survey<9) %>%
  
  # 2. weighted centroids per WY × Survey
  group_by(SacWYType,Source) %>%
  group_modify(~ {
    wc <- weighted_centroid(.x)
    wc
  }) %>%
  ungroup() %>%
  st_as_sf() %>%
  
  filter(!st_is_empty(geometry)) %>%
  
  # 3. project to 1-D
  {
    coords <- st_coordinates(.)
    mutate(
      .,
      centroid_1d = ref_proj - as.numeric(coords %*% axis_vec_SLS)
    )
  } %>%
  as_tibble()%>%
  # 4. calculate differences between water year types
  arrange(Source,SacWYType) %>%
  group_by(Source) %>%
  mutate(
    centroid_delta = round(centroid_1d - lag(centroid_1d))
  ) %>%
  ungroup()

# ------------------------------------------------------------
#Calculate flow summary data with desired lookback period
# ------------------------------------------------------------
flow_summaries_7 <- calc_flow_summaries(lag_days = 6)
flow_summaries_14 <- calc_flow_summaries(lag_days = 13)
flow_summaries_28 <- calc_flow_summaries(lag_days = 27)

# ------------------------------------------------------------
#Combine the centroid, shift and flow  summary data
# ------------------------------------------------------------

modDat_7 <- surveyDiffs%>%
  filter(WY<2024)%>%
  left_join(flow_summaries_7,by=c("WY","Source","Survey","median_date"))%>%
  tibble()%>%
  select(-geometry)%>%
  mutate(centroid_delta=round(centroid_delta))%>%
  filter(SacWYType!="W")

modDat_14 <- surveyDiffs%>%
  filter(WY<2024)%>%
  left_join(flow_summaries_14,by=c("WY","Source","Survey","median_date"))%>%
  tibble()%>%
  select(-geometry)%>%
  mutate(centroid_delta=round(centroid_delta))%>%
  filter(is.na(SacWYType)==F)%>%
  filter(SacWYType!="W")

modDat_28 <- surveyDiffs%>%
  filter(WY<2024)%>%
  left_join(flow_summaries_28,by=c("WY","Source","Survey","median_date"))%>%
  tibble()%>%
  select(-geometry)%>%
  mutate(centroid_delta=round(centroid_delta))%>%
  filter(is.na(SacWYType)==F)%>%
  filter(SacWYType!="W")

# ------------------------------------------------------------
#Calculate a summary by WY and study for total centroid shift (first to last survey)
# ------------------------------------------------------------

wySummary <- surveyDiffs%>%
  left_join(flow_summaries_28%>%
              select(WY,SacWYType)%>%
              distinct())%>%
  filter(WY<2024,SacWYType!="W")%>%
  group_by(Source,SacWYType,WY)%>%
  summarise(season_shift_km = (centroid_1d[which.max(median_date)] - centroid_1d[which.min(median_date)])/1000)

#--------------------------------------------------------------
#Visualize variability in survey-to-survey shifts, by water year type
#--------------------------------------------------------------

#As empirical cumulative density function
modDat_14 %>%
  ggplot(aes(x = abs(centroid_delta/1000), color = SacWYType)) +
  stat_ecdf()+
  theme_bw() +
  scale_color_manual(values = rev(wesanderson::wes_palette("Zissou1"))) +
  coord_cartesian(clip = "off") +
  theme(
    plot.margin = margin(10, 10, 20, 10)
  )+
  labs(x="Absolute centroid shift between consecutive surveys (~2 weeks; km)",
       y="Cumulative Frequency",color="Sacramento \n Basin WYT")+
  facet_wrap(~Source)+geom_hline(yintercept = 0.5)

#As boxplot
modDat_14 %>%
  ggplot(aes(y = (centroid_delta/1000), x=Source,fill=SacWYType)) +
  geom_boxplot()+
  theme_bw() +
  scale_fill_manual(values = rev(wesanderson::wes_palette("Zissou1"))) +
  coord_cartesian(clip = "off") +
  theme(
    plot.margin = margin(10, 10, 20, 10)
  )+
  labs(y="Centroid shift between consecutive surveys (~2 weeks; km)",
       x="CDFW Study",fill="Sacramento \n Basin WYT")

summary(round(abs(modDat_14$centroid_delta)/1000,1)[modDat_14$Source=="20mm"])
summary(round(abs(modDat_14$centroid_delta)/1000,1)[modDat_14$Source=="SLS"])

modDat_14%>%filter(is.na(centroid_delta)==F)%>%group_by(Source)%>%summarize(n())
#=============================================================================
###Correlations of centroid and centroid shift with water summary variables
#=============================================================================

#Figure showing X2 by water year type
dayflow%>%
  group_by(SacWYType,dowy)%>%
  summarise(X2 = mean(X2,na.rm=T))%>%
  ggplot(aes(x=dowy,y=X2,color=SacWYType))+
  geom_line(linewidth=2)+
  scale_color_manual(values = rev(wesanderson::wes_palette("Zissou1")))+
  theme_bw()+
  labs(x="Day of Water Year",
       y="Mean X2 Position")

centroid_vars <- c("centroid_1d", "centroid_delta")

flow_vars <- names(modDat_14)[9:17]


cor_results_7 <- modDat_7 %>%
  select(all_of(c(centroid_vars, flow_vars)), Source) %>%
  pivot_longer(
    cols = all_of(flow_vars),
    names_to = "covariate",
    values_to = "flow_value"
  ) %>%
  pivot_longer(
    cols = all_of(centroid_vars),
    names_to = "centroid_var",
    values_to = "centroid_value"
  ) %>%
  group_by(centroid_var, covariate, Source) %>%
  summarise(
    n = sum(!is.na(centroid_value) & !is.na(flow_value)),
    r = cor(centroid_value, flow_value, use = "complete.obs"),
    p = round(cor.test(
      centroid_value,
      flow_value,
      method = "pearson"
    )$p.value,3),
    .groups = "drop"
  ) %>%
  arrange(desc(abs(r)))

cor_results_14 <- modDat_14 %>%
  select(all_of(c(centroid_vars, flow_vars)),Source) %>%
  pivot_longer(
    cols = all_of(flow_vars),
    names_to = "covariate",
    values_to = "flow_value"
  ) %>%
  pivot_longer(
    cols = all_of(centroid_vars),
    names_to = "centroid_var",
    values_to = "centroid_value"
  ) %>%
  group_by(centroid_var, covariate,Source) %>%
  summarise(
    n = sum(!is.na(centroid_value) & !is.na(flow_value)),
    r = cor(centroid_value, flow_value, use = "complete.obs"),
    .groups = "drop"
  ) %>%
  arrange(desc(abs(r)))

cor_results_28 <- modDat_28 %>%
  select(all_of(c(centroid_vars, flow_vars)),Source) %>%
  pivot_longer(
    cols = all_of(flow_vars),
    names_to = "covariate",
    values_to = "flow_value"
  ) %>%
  pivot_longer(
    cols = all_of(centroid_vars),
    names_to = "centroid_var",
    values_to = "centroid_value"
  ) %>%
  group_by(centroid_var, covariate,Source) %>%
  summarise(
    n = sum(!is.na(centroid_value) & !is.na(flow_value)),
    r = cor(centroid_value, flow_value, use = "complete.obs"),
    .groups = "drop"
  ) %>%
  arrange(desc(abs(r)))

#======================================================================
#Table showing strongest correlation across all windows

SLS_Cor <- cor_results_14%>%mutate(Window="14 Days")%>%
  bind_rows(cor_results_7%>%mutate(Window="7 Days"))%>%
  bind_rows(cor_results_28%>%mutate(Window="28 Days"))%>%
  mutate(r_Abs = abs(r),
         r=round(r,2))%>%
  arrange(-r_Abs)%>%
  filter(Source=="SLS")%>%select(-p,-r_Abs)

TMM_Cor <- cor_results_14%>%mutate(Window="14 Days")%>%
  bind_rows(cor_results_7%>%mutate(Window="7 Days"))%>%
  bind_rows(cor_results_28%>%mutate(Window="28 Days"))%>%
  mutate(r_Abs = abs(r),
         r=round(r,2))%>%
  arrange(-r_Abs)%>%
  filter(Source=="20mm")%>%select(-p,-r_Abs)


plot_dat_7 <- modDat_7 %>%
  pivot_longer(
    cols = all_of(flow_vars),
    names_to = "covariate",
    values_to = "flow_value"
  ) %>%
  pivot_longer(
    cols = all_of(centroid_vars),
    names_to = "centroid_var",
    values_to = "centroid_value"
  ) %>%
  left_join(
    cor_results_7,
    by = c("centroid_var", "covariate","Source")
  ) %>%
  mutate(
    covariate = factor(covariate,
                       levels = unique(cor_results_7$covariate))
  )

plot_dat_14 <- modDat_14 %>%
  pivot_longer(
    cols = all_of(flow_vars),
    names_to = "covariate",
    values_to = "flow_value"
  ) %>%
  pivot_longer(
    cols = all_of(centroid_vars),
    names_to = "centroid_var",
    values_to = "centroid_value"
  ) %>%
  left_join(
    cor_results_14,
    by = c("centroid_var", "covariate","Source")
  ) %>%
  mutate(
    covariate = factor(covariate,
                       levels = unique(cor_results_14$covariate))
  )

plot_dat_28 <- modDat_28 %>%
  pivot_longer(
    cols = all_of(flow_vars),
    names_to = "covariate",
    values_to = "flow_value"
  ) %>%
  pivot_longer(
    cols = all_of(centroid_vars),
    names_to = "centroid_var",
    values_to = "centroid_value"
  ) %>%
  left_join(
    cor_results_28,
    by = c("centroid_var", "covariate","Source")
  ) %>%
  mutate(
    covariate = factor(covariate,
                       levels = unique(cor_results_28$covariate))
  )


#Scatterplots - 7 day lookback, 20mm
plot_dat_7%>%filter(abs(r)>.5,Source=="20mm")%>%
ggplot(aes(x = flow_value, y = centroid_value/1000,color=SacWYType)) +
  geom_point(alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  facet_wrap(
    centroid_var ~ covariate,
    scales = "free_x"
  ) +
  scale_color_manual(values = rev(wesanderson::wes_palette("Zissou1"))) +
  theme_minimal() +
  labs(
    x = "Flow covariate",
    y = "Centroid Position (km from Old River)"
  )


#Scatterplots - 14 day lookback, 20mm
plot_dat_14%>%filter(abs(r)>.5,Source=="20mm")%>%
  ggplot(aes(x = flow_value, y = centroid_value/1000,color=SacWYType)) +
  geom_point(alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  facet_wrap(
    centroid_var ~ covariate,
    scales = "free_x"
  ) +
  scale_color_manual(values = rev(wesanderson::wes_palette("Zissou1"))) +
  theme_minimal() +
  labs(
    x = "Flow covariate",
    y = "Centroid Position (km from Old River)"
  )

#Scatterplots - 28 day lookback, 20mm
plot_dat_28%>%filter(abs(r)>.5,Source=="20mm")%>%
  ggplot(aes(x = flow_value, y = centroid_value/1000)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  facet_wrap(
    centroid_var ~ covariate,
    scales = "free_x"
  ) +  
  ggpubr::stat_cor(
    method = "pearson",
    label.x.npc = 0,
    label.y.npc = .1,
    aes(label = after_stat(r.label)),
    size = 3
  )+
  theme_minimal() +
  labs(
    x = "Flow covariate",
    y = "Centroid metric (km)",
    title = "Relationships between centroid metrics and flow covariates - 20mm",
    subtitle = "Panels ordered by strength of correlation"
  )



#Scatterplots - 7 day lookback, SLS
plot_dat_7%>%filter(abs(r)>.7,Source=="SLS")%>%
  ggplot(aes(x = flow_value, y = centroid_value/1000,color=SacWYType)) +
  geom_point(alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  facet_wrap(
    centroid_var ~ covariate,
    scales = "free_x"
  ) +
  scale_color_manual(values = rev(wesanderson::wes_palette("Zissou1"))) +
  theme_minimal() +
  labs(
    x = "Flow covariate",
    y = "Centroid Shift (km)"
  )

modDat_7%>%filter(Source=="SLS",is.na(centroid_delta)==F)%>%with(.,lm(centroid_delta~X2_delta))%>%summary()




#Scatterplots - 14 day lookback, 20mm
plot_dat_14%>%filter(abs(r)>.6,Source=="SLS")%>%
  ggplot(aes(x = flow_value, y = centroid_value/1000)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  facet_wrap(
    centroid_var ~ covariate,
    scales = "free"
  )+
  ggpubr::stat_cor(
    method = "pearson",
    label.x.npc = 0,
    label.y.npc = .1,
    aes(label = ..r.label..),
    size = 3
  )+
  theme_minimal() +
  labs(
    x = "Flow covariate",
    y = "Centroid metric (km)",
    title = "Relationships between centroid metrics and flow covariates - Smelt Larval Survey",
    subtitle = "Flow variables summarized 14 days before median survey date"
  )

#Scatterplots - 28 day lookback, 20mm
plot_dat_28%>%filter(abs(r)>.4,Source=="SLS")%>%
  ggplot(aes(x = flow_value, y = centroid_value/1000)) +
  geom_point(alpha = 0.6) +
  scale_color_manual(values = rev(wesanderson::wes_palette("Zissou1"))) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  facet_wrap(
    centroid_var ~ covariate,
    scales = "free_x"
  )+  
  ggpubr::stat_cor(
    method = "pearson",
    label.x.npc = 0,
    label.y.npc = .1,
    aes(label = ..r.label..),
    size = 3
  )+
  theme_minimal() +
  labs(
    x = "Flow covariate",
    y = "Centroid metric (km)",
    title = "Relationships between centroid metrics and flow covariates - Smelt Larval Survey",
    subtitle = "Flow variables summarized 28 days before median survey date"
  )

#Visualize the distribution of centroids by hydrology

# -------------------------------
#Load raster base layer (.tif)
# -------------------------------
r <- rast("baydelta.tif")

# Ensure CRS matches the samples
if (!st_crs(lfsSamples)$wkt == crs(r)) {
  r <- project(r, st_crs(lfsSamples)$wkt)
}

# Convert raster to data frame for ggplot
r_df <- as.data.frame(r, xy = TRUE, na.rm = TRUE)

#Select Below normal WYT
#years_to_plot <- c(2010,2012,2016,2018, 2024)

centroids_fl <- lfsSamples %>%
  filter(Survey<11) %>%
  group_by(WY,Source,Survey)%>%
  mutate(
    survCatch = sum(standardCatch))%>%
  group_by(Source, WY)%>%
  mutate(catchMax = max(survCatch),
         propCatch = survCatch/catchMax)%>%
  ungroup()%>%
  filter(propCatch>.05)%>%
  group_by(WY, Survey,Source) %>%
  group_modify(~ {
    wc <- weighted_centroid(.x)
    wc$WY <- unique(.x$WY)
    wc$Survey <- unique(.x$Survey)
    wc
  }) %>%
  ungroup() %>%
  left_join(flow_summaries_7%>%select(WY,SacWYType)%>%distinct())%>%
  replace_na(list(SacWYType="BN"))%>%
  st_as_sf() %>%
  filter(!st_is_empty(geometry))%>%
  arrange(Source)

arrow_segments <- centroids_fl %>%
  arrange(Source,WY, Survey) %>%
  group_by(Source,WY, SacWYType) %>%
  summarise(
    geometry = st_cast(st_combine(geometry), "LINESTRING"),
    .groups = "drop"
  ) %>%
  st_as_sf()


#Centroids with 95% ellipses, by water year type - SLS
ggplot() +
  
  # ---- Delta raster basemap ----
geom_raster(
  data = r_df,
  aes(x = x, y = y),
  fill = "aliceblue"
) +
  
  # ---- 95% ellipses by SacWYType ----
stat_ellipse(
  data = centroids_fl %>% filter(Source == "SLS"),
  aes(
    x = st_coordinates(geometry)[,1],
    y = st_coordinates(geometry)[,2],
    color = SacWYType
  ),
  type = "norm",
  level = 0.95,
  linewidth = 1
) +
  scale_color_manual(values = rev(wesanderson::wes_palette("Zissou1"))) +
  
  # ---- Centroid points ----
geom_sf(
  data = centroids_fl %>% filter(Source == "SLS"),
  aes(color = SacWYType),
  size = 1.5
) +
  
  coord_sf(
    expand = FALSE,
    xlim = c(-205000, -140000),
    ylim = c(2000, 22000)
  ) +
  
  theme_minimal() +
  labs(
    x = "Longitude",
    y = "Latitude",
    color = "Sacramento WY Type",
    title = "Weighted centroid locations by water year type - Smelt Larval Survey",
    subtitle = "Ellipses show 95% spatial dispersion"
  )+ 
  theme(
    panel.background = element_rect(
      fill = "lightyellow",
      color = NA
    )
  )

#Centroids with 95% ellipses, by water year type - 20mm
ggplot() +
  
  # ---- Delta raster basemap ----
geom_raster(
  data = r_df,
  aes(x = x, y = y),
  fill = "aliceblue"
) +
  
  # ---- 95% ellipses by SacWYType ----
stat_ellipse(
  data = centroids_fl %>% filter(Source == "20mm"),
  aes(
    x = st_coordinates(geometry)[,1],
    y = st_coordinates(geometry)[,2],
    color = SacWYType
  ),
  type = "norm",
  level = 0.95,
  linewidth = 1
) +
  scale_color_manual(values = rev(wesanderson::wes_palette("Zissou1"))) +
  
  # ---- Centroid points ----
geom_sf(
  data = centroids_fl %>% filter(Source == "20mm"),
  aes(color = SacWYType),
  size = 1.5
) +
  
  coord_sf(
    expand = FALSE,
    xlim = c(-205000, -140000),
    ylim = c(2000, 22000)
  ) +
  
  theme_minimal() +
  labs(
    x = "Longitude",
    y = "Latitude",
    color = "Sacramento WY Type",
    title = "Weighted centroid locations by water year type - 20mm Study",
    subtitle = "Ellipses show 95% spatial dispersion"
  )+ theme(
    panel.background = element_rect(
      fill = "lightyellow",
      color = NA
    )
  )



#=============================================================
#Map figure showing example of spatial resampling

# -------------------------------
# 1. Choose survey (example: SLS)
# -------------------------------
sf_sls <- lfsSamples %>%
  filter(Source == "SLS") %>%
  distinct(Station, .keep_all = TRUE)%>%
  st_as_sf()

set.seed(1)

example_stations <- sf_sls %>%
  filter(Station<905)%>%
  slice_sample(n = 10) %>%
  st_as_sf()

# -------------------------------
# 2. PCA axis from stations
# -------------------------------
coords_all <- st_coordinates(sf_sls)

pca <- prcomp(coords_all, center = TRUE, scale. = FALSE)
axis_vec <- pca$rotation[,1]

# center axis on station cloud for plotting
center_xy <- colMeans(coords_all)
slope <- axis_vec[2] / axis_vec[1]
intercept <- center_xy[2] - slope * center_xy[1]

# -------------------------------
# 3. Shared eastern reference
# -------------------------------
ref_point <- st_as_sf(
  data.frame(x = -138000, y = 10000),
  coords = c("x","y"),
  crs = st_crs(sf_sls)
)

ref_proj <- as.numeric(st_coordinates(ref_point) %*% axis_vec)

# -------------------------------
# 4. Project stations to 1‑D
# -------------------------------
coords_ex <- st_coordinates(example_stations)

example_stations$dist_from_ref_m <-
  ref_proj - as.numeric(coords_ex %*% axis_vec)

example_stations$label <- LETTERS[1:nrow(example_stations)]

# -------------------------------
# 5. Map panel (2‑D space)
# -------------------------------
p_map <- ggplot() +
  geom_raster(
    data = r_df,
    aes(x = x, y = y),
    fill = "cornflowerblue"
  ) +
  geom_sf(
    data = sf_sls,
    color = "black",
    size = 1
  ) +
  geom_sf(
    data = example_stations,
    color = "red",
    size = 2
  ) +
  geom_sf_text(
    data = example_stations,
    aes(label = label),
    nudge_x = 1200,   
    size = 4
  )+
  coord_sf(expand = FALSE,
           xlim = c(-200000, -120000),
           ylim = c(-2000, 30000)) +
  theme_minimal()+
  labs(
    x = "Longitude",
    y="Latitude"
  )

# -------------------------------
# 6. 1‑D projection panel
# -------------------------------)

p_1d <- ggplot(
  example_stations,
  aes(x = dist_from_ref_m, y = 0)
) +
  geom_hline(yintercept = 0, linewidth = 0.5) +
  geom_point(size = 3, color = "red") +
  geom_text(
    aes(label = label),
    vjust = -1.2,
    size = 4
  ) +
  scale_x_reverse(
    labels = label_comma(),
    breaks = breaks_extended(6)
  ) +
  scale_y_continuous(NULL, breaks = NULL) +
  theme_minimal() +
  labs(
    x = "Distance from eastern reference (m)",
    title = NULL
  )

# -------------------------------
# 7. Combine panels
# -------------------------------
(p_map + p_1d) +
  plot_layout(ncol = 1,heights = c(2,1))


#=============================================================
# Visualize Distributions of centroid shifts by study and water year type


modDat_7%>%filter(is.na(SacWYType)==F)%>%
  group_by(Source,SacWYType)%>%
  summarise(
    n = sum(!is.na(centroid_delta)),
    mean = mean(abs(centroid_delta)/1000, na.rm = TRUE),
    sd = sd(abs(centroid_delta)/1000, na.rm = TRUE),
    se = sd / sqrt(n),
    ci_lower = mean + qt(0.025, df = n - 1) * se,
    ci_upper = mean + qt(0.975, df = n - 1) * se,
    median(abs(centroid_delta),na.rm=T),
    quant_5 = quantile(abs(centroid_delta/1000),probs=.05,na.rm=T),
    quant_95 = quantile(abs(centroid_delta/1000),probs=.95,na.rm=T)
  )%>%
  ggplot(
         aes(x = Source, y = mean, fill = SacWYType)) +
  
  geom_bar(width = 0.7, color = "black",position = position_dodge(width = 0.7),stat="identity") +
  geom_errorbar(
    aes(
      ymin = quant_5,
      ymax = quant_95
    ),
    width = 0.1,
    position = position_dodge(width = 0.7)
  ) +
  
  theme_minimal() +
  labs(
    x = "Sacramento Water Year Type",
    y = "Mean centroid shift in kilometers (absolute value)"
  ) +
  guides(fill = "none")+
  scale_fill_manual(values = rev(wesanderson::wes_palette("Zissou1")))
  
#=============================================================
###POWER ANALYSIS


# ------------------------------------------------------------
#RUN FULL POWER ANALYSIS
# ------------------------------------------------------------
survey_results <- lfsSamples %>%
  left_join(dayflow%>%select(WY,SacWYType)%>%distinct())%>%
  filter(SacWYType!="W")%>%
  group_split(Source) |>
  set_names(lfsSamples |> distinct(Source) |> pull(Source)) |>
  purrr::map(function(sf_source) {
    
    source_name <- unique(sf_source$Source)
    
    message("======================================")
    message("Starting power analysis for Source = ", source_name)
    
    # Split by WY × Survey within this Source
    splits <- sf_source |>
      group_by(WY, Survey) |>
      group_split()
    
    n_groups <- length(splits)
    
    power_results <- purrr::map2_dfr(
      splits,
      seq_along(splits),
      function(sf_group, i) {
        
        wy <- unique(sf_group$WY)
        survey <- unique(sf_group$Survey)
        
        message(
          sprintf(
            "  Source %s | Group %d/%d | WY = %s, Survey = %s",
            source_name, i, n_groups, wy, survey
          )
        )
        
        centroid_power_analysis(
          sf_group,
          axis_vec = axis_vec_SLS,
          effort_levels = c(seq(5,50,5),100,200,250,300),
          shift_levels  = c(2500, 5000, 7500,10000),
          n_boot = 10000
        ) |>
          mutate(
            Source = source_name,
            WY = wy,
            Survey = survey
          )
      }
    )
    
    list(
      power = power_results
    )
  })

save(survey_results,file="7 December Power Results.rda")
load("7 December Power Results.rda")
#

#Emperical cumulative distribution  of mde - 20mm
survey_results$`20mm`$power%>%
  filter(n_samp==100,mde_m<20000)%>%
  transmute(Shift=mde_m)%>%
  mutate(Type = "MDE")%>%bind_rows(
  surveyDiffs%>%filter(Source=="20mm")%>%
  select(centroid_delta)%>%
  transmute(Shift = abs(centroid_delta))%>%
  mutate(Type = "Observed")%>%
  filter(is.na(Shift)==F))%>%
  ggplot(aes(x=Shift,color=Type))+
  stat_ecdf()+
  theme_bw()+
  scale_x_continuous(limits = c(0,20000))

#Emperical cumulative distribution  of mde - SLS
survey_results$`SLS`$power%>%
  filter(n_samp==15,mde_m<20000)%>%
  transmute(Shift=mde_m)%>%
  mutate(Type = "MDE")%>%bind_rows(
    surveyDiffs%>%filter(Source=="SLS")%>%
      select(centroid_delta)%>%
      transmute(Shift = abs(centroid_delta))%>%
      mutate(Type = "Observed")%>%
      filter(is.na(Shift)==F))%>%
  ggplot(aes(x=Shift,color=Type))+
  stat_ecdf()+
  theme_bw()+
  scale_x_continuous(limits = c(0,20000))


reportFig <- cowplot::plot_grid(
survey_results$`20mm`$power %>%
  filter(mde_m<25000)%>%
  mutate(shift_km=as_factor(shift_m/1000))%>%

  ggplot(aes(x = as.factor(n_samp), y = mde_m/1000)) +
  geom_boxplot(size = 1.25,width=.5)+
  theme_bw()+
  lims(y=c(0,20))+
  labs(x="Number of Samples per Survey",
       y="Minimum detectable shift (km)",
       title="20mm Survey")+
  geom_vline(xintercept = 10.5,linewidth=1.2)+
  geom_hline(yintercept=4,linetype="dashed"),

survey_results$`SLS`$power %>%
  filter(mde_m<25000)%>%
  mutate(shift_km=as_factor(shift_m/1000))%>%
  
  ggplot(aes(x = as.factor(n_samp), y = mde_m/1000)) +
  geom_boxplot(size = 1.25,width=.5)+
  theme_bw()+
  lims(y=c(0,20))+
  labs(x="Number of Samples per Survey",
       y="Minimum detectable shift (km)",
       title="Smelt Larval Survey")+
  geom_vline(xintercept = 7.5,linewidth=1.2)+
  geom_hline(yintercept=6,linetype="dashed")

)

ggsave(
  "HRL_DeltaFlow3_fig.png",
  reportFig,
  width = 8,
  height = 4,
  dpi = 300
)


survey_results$`20mm`$power %>%
  mutate(shift_m=as_factor(shift_m/1000))%>%
  group_by(n_samp,shift_m) %>%
  summarise(power = mean(power), .groups = "drop") %>%
  ggplot(aes(x = n_samp, y = power,color=shift_m)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_hline(yintercept = 0.8, linetype = "dashed", color = "grey40") +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  theme_minimal() +
  labs(
    x = "Number of samples",
    y = "Power to detect shift",
    title = "20mm Study - Power to detect defined centroid shifts of 2.5-10km",
    color = "Shift (km)"
  )+geom_vline(xintercept = 105,linewidth=1.2)

survey_results$`SLS`$power %>%
  mutate(shift_m=as_factor(shift_m/1000))%>%
  group_by(n_samp,shift_m) %>%
  summarise(power = mean(power), .groups = "drop") %>%
  ggplot(aes(x = n_samp, y = power,color=shift_m)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  geom_hline(yintercept = 0.8, linetype = "dashed", color = "grey40") +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  theme_minimal() +
  labs(
    x = "Number of samples",
    y = "Power to detect shift",
    title = "SLS Study - Power to detect defined centroid shifts of 2.5-10km",
    color = "Shift (km)"
  )+geom_vline(xintercept = 59,linewidth=1.2)


