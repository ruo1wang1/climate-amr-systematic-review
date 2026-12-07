#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(rnaturalearth)
})

script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- normalizePath(file.path(dirname(script), ".."))
args <- commandArgs(trailingOnly = TRUE)
dest <- if (length(args)) args[1] else file.path(root, "figures")
dir.create(dest, recursive = TRUE, showWarnings = FALSE)

counts <- read_csv(file.path(root, "data/figure1a_country_counts.csv"), show_col_types = FALSE)
stopifnot(!anyDuplicated(counts$ISO3), all(counts$study_count_unweighted >= 0))
world <- ne_countries(scale = 110, returnclass = "sf") |>
  filter(admin != "Antarctica") |>
  mutate(ISO3 = as.character(iso_a3)) |>
  left_join(counts, by = "ISO3") |>
  mutate(group = if_else(
    WB_income_HIC_LMIC_FY26 %in% c("HIC", "LMIC"),
    paste0(WB_region_FY26, " (", WB_income_HIC_LMIC_FY26, ")"), NA_character_
  ))

palette <- c(
  "East Asia & Pacific (HIC)" = "#4E99AF", "East Asia & Pacific (LMIC)" = "#C0E3F0",
  "Europe & Central Asia (HIC)" = "#B18FC0", "Europe & Central Asia (LMIC)" = "#D8CDDE",
  "Latin America & Caribbean (HIC)" = "#5066AE", "Latin America & Caribbean (LMIC)" = "#D7DDEC",
  "Middle East, North Africa, Afghanistan & Pakistan (HIC)" = "#FFE850",
  "Middle East, North Africa, Afghanistan & Pakistan (LMIC)" = "#EDD8A9",
  "North America (HIC)" = "#C85256", "North America (LMIC)" = "#D5B0AB",
  "South Asia (HIC)" = "#559E76", "South Asia (LMIC)" = "#D5B0AB",
  "Sub-Saharan Africa (HIC)" = "#559E76", "Sub-Saharan Africa (LMIC)" = "#DEECCA"
)
pts <- world |> filter(!is.na(study_count_unweighted), study_count_unweighted > 0) |>
  st_point_on_surface()
# Small territories absent from the coarse world boundaries are drawn as points.
small_places <- tibble::tribble(
  ~ISO3, ~longitude, ~latitude,
  "BHR", 50.56, 26.07, "MLT", 14.40, 35.90,
  "MUS", 57.55, -20.20, "PSE", 35.25, 31.90,
  "SGP", 103.80, 1.35, "HKG", 114.16, 22.30,
  "XKX", 21.00, 42.60
) |>
  inner_join(counts, by = "ISO3") |>
  filter(study_count_unweighted > 0, !ISO3 %in% world$ISO3) |>
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326)
fig <- ggplot() +
  geom_sf(data = world, aes(fill = group), color = "#FFFFFF", linewidth = 0.13) +
  geom_sf(data = pts, aes(size = study_count_unweighted), shape = 21,
          fill = "#20324A", color = "#FFFFFF", stroke = 0.15, alpha = 0.9) +
  geom_sf(data = small_places, aes(size = study_count_unweighted), shape = 21,
          fill = "#20324A", color = "#FFFFFF", stroke = 0.15, alpha = 0.9) +
  scale_fill_manual(values = palette, na.value = "#E6E6E6", drop = FALSE, name = "Region and income") +
  scale_size_area(max_size = 9, name = "Included studies") +
  coord_sf(expand = FALSE) +
  theme_void(base_size = 10) +
  theme(legend.position = "bottom", legend.box = "vertical", plot.margin = margin(8, 8, 8, 8),
        plot.background = element_rect(fill = "white", color = NA),
        panel.background = element_rect(fill = "white", color = NA))

ggsave(file.path(dest, "Figure1A.pdf"), fig, width = 12, height = 7.2, bg = "white")
ggsave(file.path(dest, "Figure1A.png"), fig, width = 12, height = 7.2, dpi = 300, bg = "white")
