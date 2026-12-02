# 01 — Geographic Data Preparation
# Builds municipal and region-aggregated sf polygons for Brazilian specialty
# coffee origin regions (BSCA) from IBGE/geobr 2024 municipal boundaries.

library(tidyverse)
library(terra)
library(geobr)
library(sf)

source("config.R")

ensure_dir(PATHS$geodata)

# Download Brazilian municipal boundaries (IBGE 2024 via geobr)
brazil_mun <- geobr::read_municipality(year = 2024) |>
  mutate(name_muni = str_to_title(name_muni))

# Load BSCA specialty coffee origin regions and harmonize municipality names
regions <- read_csv(file.path(PATHS$data_raw, "origin_regions.csv"), show_col_types = FALSE) |>
  rename(
    name_muni    = MUNICIPIO,
    name_state   = UF,
    bsca_region  = REGIAO,
    abbrev_state = UF_SIGLA
  ) |>
  mutate(
    name_muni = str_replace_all(name_muni, "d`", "D'"),
    name_muni = str_replace_all(name_muni, "Thomé", "Tomé"),
    name_muni = str_replace_all(name_muni, "Passa-", "Passa "),
    name_muni = str_replace_all(name_muni, "Dona Eusébia", "Dona Euzébia"),
    name_muni = str_to_title(name_muni),
    name_muni = str_replace_all(name_muni, "Santo Antônio Do Leverger", "Santo Antônio De Leverger"),
    name_muni = str_replace_all(name_muni, "Barão De Monte Alto", "Barão Do Monte Alto")
  )

# Join study municipalities with IBGE geometries
regions_geoloc <- brazil_mun |>
  inner_join(regions, by = c("name_muni", "name_state", "abbrev_state")) |>
  select(bsca_region, name_muni, everything(), -code_region) |>
  mutate(code_state = as.character(code_state)) |>
  arrange(bsca_region)

# Dissolve municipalities into BSCA origin region polygons
# Note: Caparaó spans MG and ES; assign primary state label explicitly after aggregation.
regions_geoloc_agg <- regions_geoloc |>
  terra::vect() |>
  terra::aggregate(by = "bsca_region") |>
  sf::st_as_sf() |>
  mutate(
    name_state   = tidyr::replace_na(name_state, "Espírito Santo"),
    abbrev_state = tidyr::replace_na(abbrev_state, "ES")
  )

# Export as compressed sf RDS objects
write_rds(
  regions_geoloc,
  file.path(PATHS$geodata, "origin_regions_geodata.rds"),
  compress = "xz"
)
write_rds(
  regions_geoloc_agg,
  file.path(PATHS$geodata, "origin_regions_geodata_agg.rds"),
  compress = "xz"
)

message("Saved origin_regions_geodata.rds and origin_regions_geodata_agg.rds.")
