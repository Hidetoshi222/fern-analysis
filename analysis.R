dir.create("data_raw", showWarnings = FALSE) #Never edit
dir.create("results", showWarnings = FALSE)

usethis::use_git_config(user.name = "Hidetoshi222", user.email = "hy0nezawa222@gmail.com")
usethis::git_sitrep("git", "user")
usethis::use_git()

#アクセス切れたら再実行。githubからトークン所得する
# usethis::create_github_token()
# gitcreds::gitcreds_set()
# usethis::use_git_ignore(c("data_raw/", "results/"))

library(tidyverse)
library(rgbif)

ferns_gbif <- occ_search(
  scientificName = "Hymenophyllaceae",   # コケシノブ科
  country        = "JP",                  # 日本
  hasCoordinate  = TRUE,                  # 緯度経度がある
  basisOfRecord  = "PRESERVED_SPECIMEN",  # 標本
  year           = "1980,2026",           # 1980年以降
  limit          = 10000
)

ferns_gbif$meta$count

ferns_raw <- ferns_gbif$data

#select only needed columns
ferns_raw <- ferns_raw |>
  select(
    key, species, scientificName, taxonRank,
    decimalLatitude, decimalLongitude, coordinateUncertaintyInMeters,
    year, institutionCode, catalogNumber
  )

write_csv(ferns_raw, "data_raw/hymenophyllaceae_gbif.csv")


ferns_raw <- read.csv("data_raw/hymenophyllaceae_gbif.csv")
ferns_raw

ferns_raw |>
  select(species, lat = decimalLatitude, Long = decimalLatitude)

ferns_raw |>
  filter(year >= 2020)

ferns_raw |>
  filter(!is.na(coordinateUncertaintyInMeters)) |>
  mutate(uncertainty_km = coordinateUncertaintyInMeters / 1000) |>
  select(coordinateUncertaintyInMeters, uncertainty_km)
ferns_raw |>
  count(taxonRank, sort = TRUE)
ferns_raw |>
  distinct(species) |>
  nrow()

ferns_raw |>
  count(species, sort = TRUE) |>
  head(5)

ferns <- ferns_raw |>
  filter(!is.na(species)) |>                          # 種名がある
  mutate(coordinateUncertaintyInMeters =
           replace_na(coordinateUncertaintyInMeters, 0)) |> # 誤差 NA → 0
  filter(coordinateUncertaintyInMeters <= 10000) |>    # 座標の誤差 10km 以下
  select(species, lat = decimalLatitude, long = decimalLongitude) |>
  distinct()                                           # 重複を除く

ferns

grid_size <- 0.2

ferns_grid <- ferns |>
  mutate(
    lat_cell  = floor(lat / grid_size) * grid_size + grid_size / 2,
    long_cell = floor(long / grid_size) * grid_size + grid_size / 2
  ) |>
  distinct(species, lat_cell, long_cell) |>
  mutate(present = 1)                      # この地点にいる = 1

ferns_grid

comm_matrix <- ferns_grid |>
  pivot_wider(
  names_from  = species,
  values_from = present,
  values_fill = 0
)

dim(comm_matrix)

richness <- ferns_grid |>
  count(lat_cell, long_cell, name = "richness")

richness |>
  arrange(desc(richness))

library(sf)
japan <- rnaturalearth::ne_countries(
  country = "Japan", scale = "medium", returnclass = "sf"
)

richness_map <- ggplot() +
  geom_sf(data = japan, fill = "grey90", color = "grey60") +
  geom_tile(
    data = richness,
    aes(x = long_cell, y = lat_cell, fill = richness)
  ) +
  scale_fill_viridis_c() +
  labs(x = NULL, y = NULL, fill = "Richness") +
  theme_bw()
ggsave("results/richness_map.png", richness_map, width = 6, height = 6)

richness |>
  group_by(lat_cell) |>
  summarise(mean_richness = mean(richness), .groups = "drop") |>
  # 種が記録されたセルのみで平均
  ggplot(aes(x = lat_cell, y = mean_richness)) +
  geom_line() +
  geom_point() +
  labs(x = "緯度", y = "平均種数") +
  theme_bw()
ggsave("results/richness_by_lat.png", width = 6, height = 6)

ferns_raw |>
  filter(!is.na(species), species != "") |>
  count(species, sort = TRUE) |>
  head(10) |>
  ggplot(aes(x = n, y = reorder(species, n))) +
  geom_col() +
  labs(x = "記録数", y = NULL) +
  theme_bw()

