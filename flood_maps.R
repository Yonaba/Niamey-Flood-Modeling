root_folder <- dirname(rstudioapi::getActiveDocumentContext()$path)
setwd(root_folder)
Sys.setenv(TZ = "UTC")

library(terra)
library(sf)
library(ggplot2)
library(dplyr)
library(patchwork)
library(ggspatial)

aoi <- sf::st_read("aoi.shp") |>
  sf::st_transform(32631)

river <- sf::st_read("river.shp") |>
  sf::st_transform(sf::st_crs(aoi))

river_df <- river |>
  sf::st_cast("MULTIPOLYGON") |>
  sf::st_coordinates() |>
  as.data.frame()

prepare_raster_df <- function(rast_path, aoi_sf) {
  r <- terra::rast(rast_path)
  aoi_vect <- terra::vect(aoi_sf)
  
  if (!terra::same.crs(r, aoi_vect)) {
    r <- terra::project(r, terra::crs(aoi_vect), method = "near")
  }
  
  r_crop <- r |>
    terra::crop(aoi_vect) |>
    terra::mask(aoi_vect)
  
  df <- as.data.frame(r_crop, xy = TRUE, na.rm = TRUE)
  colnames(df)[3] <- "value"
  
  df
}

years <- c(2010, 2012, 2013, 2015, 2020)

ref_labels <- c(
  "Flood Peak:\n09/07/2010",
  "Flood Peak:\n08/22/2012",
  "Flood Peak:\n08/30/2013",
  "Flood Peak:\n08/05/2015",
  "Flood Peak:\n09/07/2020"
)

hydro_labels <- c(
  "Landsat 7 TM\n09/27/2010",
  "Landsat 7 TM\n08/31/2012",
  "Landsat 8 OLI/TIRS\n10/13/2013",
  "Landsat 8 OLI/TIRS\n07/31/2015",
  "Landsat 8 OLI/TIRS\n09/14/2020"
)

hydro_files <- paste0("hydro_", years, ".tif")
ref_files <- paste0("ref_", years, ".tif")

plot_map <- function(df, year, title_prefix, label_text, show_x = TRUE) {
  
  # Compute extent-based position
  xmin <- min(df$x)
  xmax <- max(df$x)
  ymin <- min(df$y)
  ymax <- max(df$y)
  
  x_pos <- xmin + 0.2 * (xmax - xmin)
  y_pos <- ymin + 0.1 * (ymax - ymin)  # slightly above scale bar
  
  p <- ggplot(df) +
    geom_raster(aes(x = x, y = y, fill = factor(value))) +
    geom_polygon(
      data = river_df,
      aes(x = X, y = Y, group = interaction(L1, L2), fill = "river"),
      alpha = 1,
      color = NA,
      inherit.aes = FALSE
    ) +
    scale_fill_manual(
      values = c(
        "0" = "grey80",
        "1" = "blue",
        "river" = "lightblue"
      ),
      breaks = c("0", "1", "river"),
      labels = c("Non flood", "Flood", "Niger River"),
      name = NULL
    ) +
    coord_equal() +
    scale_x_continuous(labels = scales::comma) +
    scale_y_continuous(labels = scales::comma) +
    labs(title = paste0(title_prefix, year)) +
    ggspatial::annotation_north_arrow(
      location = "tr",
      which_north = "true",
      style = north_arrow_fancy_orienteering
    ) +
    ggspatial::annotation_scale(location = "bl") +
    annotate(
      "text",
      x = x_pos,
      y = y_pos,
      label = label_text,
      hjust = 0.5,
      vjust = 0,
      size = 3.5,
      color = "black"
    ) +
    
    theme_bw(base_size = 12) +
    theme(
      axis.text = element_text(color = "black", size = 8),
      axis.text.y = element_text(angle = 90, hjust = 0.5),
      axis.title = element_text(color = "black", size = 12),
      plot.title = element_text(color = "black", size = 16, face = "bold")
    )
  
  if (show_x) {
    p + xlab("\nEasting (m)") + ylab("Northing (m)\n")
  } else {
    p + xlab(NULL) + ylab("Northing (m)\n")
  }
}

ref_plots <- lapply(seq_along(years), function(i) {
  df <- prepare_raster_df(ref_files[i], aoi)
  p <- plot_map(
    df,
    years[i],
    "Reference map - ",
    label_text = ref_labels[i],
    show_x = FALSE
  )
  if (i == 1) p else p + theme(axis.title.y = element_blank())
})

hydro_plots <- lapply(seq_along(years), function(i) {
  df <- prepare_raster_df(hydro_files[i], aoi)
  p <- plot_map(
    df,
    years[i],
    "Simulated map - ",
    label_text = hydro_labels[i],
    show_x = TRUE
  )
  if (i == 1) p else p + theme(axis.title.y = element_blank())
})

final_plot <-
  (wrap_plots(ref_plots, nrow = 1)) /
  (wrap_plots(hydro_plots, nrow = 1)) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "a", tag_suffix = ")") &   # 👈 adds a), b), c), ...
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 12),
    plot.tag = element_text(size = 16, face = "bold", color = "blue")
  )

final_plot

ggsave(
  filename = "comparison_maps.png",
  plot = final_plot,
  width = 20,
  height = 8,
  dpi = 350,
  bg = "white"
)

print("All done!")