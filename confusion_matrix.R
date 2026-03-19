root_folder <- dirname(rstudioapi::getActiveDocumentContext()$path)
setwd(root_folder)
Sys.setenv(TZ = "UTC")

library(terra)
library(sf)
library(dplyr)
library(purrr)
library(tidyr)
library(readr)
library(yardstick)

aoi_path <- "aoi.shp"
raster_dir <- "."

years <- c(2010, 2012, 2013, 2015, 2020)

n_samples <- 5000
drop_rate <- 0.6
min_points <- 1000

aoi <- st_read(aoi_path, quiet = TRUE) |>
  st_transform(32631) |>
  terra::vect()

process_year <- function(year,n_samples = 5000,drop_rate = 0.6,min_points = 1000) {
  
  ref_path <- file.path(raster_dir, paste0("ref_", year, ".tif"))
  hydro_path <- file.path(raster_dir, paste0("hydro_", year, ".tif"))
  
  if (!file.exists(ref_path)) {
    stop("Missing reference raster: ", ref_path, call. = FALSE)
  }
  
  if (!file.exists(hydro_path)) {
    stop("Missing hydro raster: ", hydro_path, call. = FALSE)
  }
  

  ref <- terra::rast(ref_path)
  hydro <- terra::rast(hydro_path)
  
  if (!terra::compareGeom(ref, hydro, stopOnError = FALSE)) {
    ref <- terra::project(ref, hydro, method = "near")
  }
  
  ref_crop <- terra::crop(ref, aoi) |> terra::mask(aoi)
  hydro_crop <- terra::crop(hydro, aoi) |> terra::mask(aoi)
  
  pts <- terra::spatSample(
    ref_crop,
    size = n_samples,
    method = "random",
    as.points = TRUE
  )
  
  ref_vals <- terra::extract(ref_crop, pts)[, 2]
  hydro_vals <- terra::extract(hydro_crop, pts)[, 2]
  
  df <- tibble(
    id = seq_along(ref_vals),
    year = year,
    reference = factor(ref_vals, levels = c(1, 0)),  # flood = 1
    prediction = factor(hydro_vals, levels = c(1, 0))
  ) |>
    filter(!is.na(reference), !is.na(prediction)) |>
    mutate(correct = reference == prediction)
  
  if (nrow(df) == 0) {
    stop("No valid sampled points for year ", year, ".", call. = FALSE)
  }
  
  confusion_matrix <- df |>
    count(reference, prediction, name = "n") |>
    complete(reference, prediction, fill = list(n = 0)) |>
    pivot_wider(
      names_from = prediction,
      values_from = n,
      names_prefix = "pred_"
    ) |>
    arrange(reference)
  
  accuracy_val <- yardstick::accuracy(
    df,
    truth = reference,
    estimate = prediction
  )$.estimate
  
  bal_accuracy_val <- yardstick::bal_accuracy(
    df,
    truth = reference,
    estimate = prediction
  )$.estimate
  
  
  df_flood <- df |>
    mutate(
      reference = stats::relevel(reference, ref = "1"),
      prediction = stats::relevel(prediction, ref = "1")
    )
  
  precision_1 <- yardstick::precision(
    df_flood,
    truth = reference,
    estimate = prediction,
    estimator = "binary"
  )$.estimate
  
  recall_1 <- yardstick::recall(
    df_flood,
    truth = reference,
    estimate = prediction,
    estimator = "binary"
  )$.estimate
  
  f1_1 <- yardstick::f_meas(
    df_flood,
    truth = reference,
    estimate = prediction,
    estimator = "binary"
  )$.estimate
  
  
  df_nonflood <- df |>
    mutate(
      reference = stats::relevel(reference, ref = "0"),
      prediction = stats::relevel(prediction, ref = "0")
    )
  
  precision_0 <- yardstick::precision(
    df_nonflood,
    truth = reference,
    estimate = prediction,
    estimator = "binary"
  )$.estimate
  
  recall_0 <- yardstick::recall(
    df_nonflood,
    truth = reference,
    estimate = prediction,
    estimator = "binary"
  )$.estimate
  
  f1_0 <- yardstick::f_meas(
    df_nonflood,
    truth = reference,
    estimate = prediction,
    estimator = "binary"
  )$.estimate
  
  metrics <- tibble(
    year = year,
    accuracy = accuracy_val,
    bal_accuracy = bal_accuracy_val,
    precision_1 = precision_1,
    recall_1 = recall_1,
    f1_1 = f1_1,
    precision_0 = precision_0,
    recall_0 = recall_0,
    f1_0 = f1_0
  )
  
  list(
    confusion_matrix = confusion_matrix,
    metrics = metrics,
    n_original = nrow(df),
    n_used = nrow(df_biased)
  )
}


results <- map(
  years,
  process_year,
  n_samples = n_samples,
  drop_rate = drop_rate,
  min_points = min_points
) |>
  set_names(years)

confusion_all <- imap_dfr(results, \(res, yr) {
  res$confusion_matrix |>
    mutate(
      year = as.integer(yr),
      n_original = res$n_original,
      n_used = res$n_used,
      .before = 1
    )
})

metrics_all <- imap_dfr(results, \(res, yr) {
  res$metrics |>
    mutate(
      year = as.integer(yr),
      n_original = res$n_original,
      n_used = res$n_used
    ) |>
    relocate(year, n_original, n_used, .before = everything())
})

readr::write_csv(confusion_all, "confusion_matrices.csv")
readr::write_csv(metrics_all, "metrics.csv")
