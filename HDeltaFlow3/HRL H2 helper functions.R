


# ------------------------------------------------------------
# Helper: enforce sf integrity
# ------------------------------------------------------------
assert_sf <- function(x, where = "") {
  if (!inherits(x, "sf")) {
    stop("Object is not sf", if (where != "") paste0(" (", where, ")"))
  }
  x
}

# ------------------------------------------------------------
# Define longitudinal axis from stations (PER SURVEY)
# ------------------------------------------------------------
define_longitudinal_axis <- function(sf_samples) {
  
  sf_samples <- sf_samples |> ungroup() |> st_as_sf()
  assert_sf(sf_samples, "define_longitudinal_axis")
  
  coords <- st_coordinates(sf_samples)
  
  pca <- prcomp(coords, center = TRUE, scale. = FALSE)
  
  pca$rotation[, 1]
}

# ------------------------------------------------------------
# Project shared reference onto survey-specific axis
# ------------------------------------------------------------
define_reference_proj <- function(ref_point, axis_vec) {
  
  ref_point <- ref_point |> st_as_sf()
  assert_sf(ref_point, "define_reference_proj")
  
  as.numeric(st_coordinates(ref_point) %*% axis_vec)
}

# ------------------------------------------------------------
# Centroid calculators (UNCONSTRAINED)
# ------------------------------------------------------------
unweighted_centroid <- function(sf) {
  
  sf <- sf |> ungroup() |> st_as_sf()
  assert_sf(sf, "unweighted_centroid")
  
  coords <- st_coordinates(sf)
  
  st_as_sf(
    data.frame(
      x = mean(coords[,1]),
      y = mean(coords[,2])
    ),
    coords = c("x","y"),
    crs = st_crs(sf)
  )
}

weighted_centroid <- function(sf, weight_col = "standardCatch") {
  
  sf <- sf |> ungroup() |> st_as_sf()
  assert_sf(sf, "weighted_centroid")
  
  sf_w <- sf |>
    filter(!is.na(.data[[weight_col]]),
           .data[[weight_col]] > 0)
  
  if (nrow(sf_w) == 0) {
    return(
      st_sf(geometry = st_sfc(st_point(), crs = st_crs(sf)))[NA, ]
    )
  }
  
  coords <- st_coordinates(sf_w)
  w <- sf_w[[weight_col]]
  
  st_as_sf(
    data.frame(
      x = weighted.mean(coords[,1], w),
      y = weighted.mean(coords[,2], w)
    ),
    coords = c("x","y"),
    crs = st_crs(sf)
  )
}

# ------------------------------------------------------------
# Build centroids (WEIGHTED + UNWEIGHTED)
# ------------------------------------------------------------
build_centroids <- function(sf_samples) {
  
  sf_samples <- sf_samples |> ungroup() |> st_as_sf()
  assert_sf(sf_samples, "build_centroids")
  
  sf_samples |>
    group_by(WY, Survey) |>
    group_modify(~ {
      
      cw <- weighted_centroid(.x)
      cu <- unweighted_centroid(.x)
      
      cw$type <- "weighted"
      cu$type <- "unweighted"
      
      out <- bind_rows(cw, cu)
      
      out$WY     <- unique(.x$WY)
      out$Survey <- unique(.x$Survey)
      
      st_as_sf(out)
    }) |>
    ungroup() |>
    st_as_sf()
}

# ------------------------------------------------------------
# Project WEIGHTED centroids to 1-D (survey-specific axis)
# ------------------------------------------------------------
project_weighted_centroids <- function(centroids_sf,
                                       axis_vec,
                                       ref_proj) {
  
  centroids_sf <- centroids_sf |> ungroup() |> st_as_sf()
  assert_sf(centroids_sf, "project_weighted_centroids")
  
  wc <- centroids_sf |>
    filter(type == "weighted", !st_is_empty(geometry)) |>
    st_as_sf()
  
  coords <- st_coordinates(wc)
  
  wc$dist_from_ref_m <- ref_proj - as.numeric(coords %*% axis_vec)
  
  wc
}

# ------------------------------------------------------------
# Bootstrap centroid in 1-D
# ------------------------------------------------------------
bootstrap_centroid_1d <- function(sf,
                                  axis_vec,
                                  weight_col = "standardCatch",
                                  n_boot = 1000,
                                  n_samp = NULL) {
  
  sf <- sf |> ungroup() |> st_as_sf()
  assert_sf(sf, "bootstrap_centroid_1d")
  
  sf_w <- sf |>
    filter(!is.na(.data[[weight_col]]),
           .data[[weight_col]] > 0)
  
  n_avail <- nrow(sf_w)
  if (n_avail < 2) return(NA_real_)
  
  if (is.null(n_samp)) n_samp <- n_avail
  n_samp <- min(n_samp, n_avail)
  
  coords <- st_coordinates(sf_w)
  w <- sf_w[[weight_col]]
  
  replicate(n_boot, {
    idx <- sample(seq_len(n_avail), n_samp, replace = TRUE)
    c(
      weighted.mean(coords[idx,1], w[idx]),
      weighted.mean(coords[idx,2], w[idx])
    ) %*% axis_vec
  }) |> as.numeric()
}





# ------------------------------------------------------------
# Power analysis
# ------------------------------------------------------------
centroid_power_analysis <- function(sf,
                                    axis_vec,
                                    effort_levels,
                                    shift_levels,
                                    n_boot = 1000,
                                    alpha = 0.05,
                                    weight_col = "standardCatch") {
  
  # ---- maintain sf class ----
  sf <- sf |> ungroup() |> st_as_sf()
  stopifnot(inherits(sf, "sf"))
  
  purrr::map_dfr(effort_levels, function(n_samp) {
    
    # ---- Independent bootstrap centroids (null case) ----
    boot_t1 <- bootstrap_centroid_1d(
      sf,
      axis_vec = axis_vec,
      weight_col = weight_col,
      n_boot = n_boot,
      n_samp = n_samp
    )
    
    boot_t2 <- bootstrap_centroid_1d(
      sf,
      axis_vec = axis_vec,
      weight_col = weight_col,
      n_boot = n_boot,
      n_samp = n_samp
    )
    
    if (all(is.na(boot_t1)) || all(is.na(boot_t2))) return(NULL)
    
    # ---- Null difference distribution ----
    diff_null <- boot_t2 - boot_t1
    
    ci_null <- quantile(
      diff_null,
      probs = c(alpha / 2, 1 - alpha / 2),
      na.rm = TRUE
    )
    
    # ---- Minimum detectable shift ----
    mde <- max(abs(ci_null))
    
    # ---- Power for specified shifts ----
    purrr::map_dfr(shift_levels, function(delta) {
      
      # ---- Impose true shift ----
      diff_shifted <- (boot_t2 + delta) - boot_t1
      
      ci <- quantile(
        diff_shifted,
        probs = c(alpha / 2, 1 - alpha / 2),
        na.rm = TRUE
      )
      
      power <- as.numeric(ci[1] > 0 | ci[2] < 0)
      
      tibble(
        n_samp  = n_samp,
        shift_m = delta,
        power   = power,
        ci_lo   = ci[1],
        ci_hi   = ci[2],
        mde_m   = mde
      )
    })
  })
}



lm_slope <- function(x, date) {
  if (length(x) < 2 || all(is.na(x))) return(NA_real_)
  coef(lm(x ~ as.numeric(date)))[2]
}

#Function to calculate flow summaries relative to survey median dates with varying lag times

calc_flow_summaries <- function(
    survey_data = surveyDiffs,
    flow_data = dayflow,
    lag_days = 13
) {
  
  # Identify time windows before each median survey date
  survey_windows <- survey_data %>%
    dplyr::distinct(Source, WY, Survey, median_date) %>%
    dplyr::mutate(
      window_start = median_date - lag_days,
      window_end   = median_date
    )
  
  # Join Dayflow data and filter to window
  flow_windowed <- survey_windows %>%
    dplyr::left_join(
      flow_data %>%
        dplyr::mutate(Date = as.Date(Date, format = "%m/%d/%Y")),
      by = "WY",
      relationship = "many-to-many"
    ) %>%
    dplyr::filter(
      Date >= window_start,
      Date <= window_end
    )
  
  # Calculate flow summary metrics
  flow_summaries <- flow_windowed %>%
    dplyr::group_by(Source, WY, Survey, median_date, SacWYType) %>%
    dplyr::summarise(
      # ---- TOT ----
      #TOT_sum   = log(sum(TOT, na.rm = TRUE)),
      TOT_mean  = log(mean(TOT, na.rm = TRUE)),
      #TOT_min   = log(min(TOT, na.rm = TRUE)),
      #TOT_max   = log(max(TOT, na.rm = TRUE)),
      TOT_slope = lm_slope(TOT, Date),

      
      # ---- OUT ----
      #OUT_sum   = sum(OUT, na.rm = TRUE),
      OUT_mean  = log(mean(OUT, na.rm = TRUE)),
      #OUT_min   = min(OUT, na.rm = TRUE),
      #OUT_max   = max(OUT, na.rm = TRUE),
      OUT_slope = lm_slope(OUT, Date),

      
      # ---- EXPORT ----
     # EXPORT_sum   = sum(EXPORT, na.rm = TRUE),
      EXPORT_mean  = log(mean(EXPORT, na.rm = TRUE)),
      #EXPORT_min   = min(EXPORT, na.rm = TRUE),
      #EXPORT_max   = max(EXPORT, na.rm = TRUE),
      EXPORT_slope = lm_slope(EXPORT, Date),
      
      # ---- X2 ----
      X2_mean  = mean(X2, na.rm = TRUE),
      X2_slope = lm_slope(X2, Date),
      X2_delta = X2[which.max(Date)] - X2[which.min(Date)],
      
      .groups = "drop"
    )
  
  return(flow_summaries)
}
