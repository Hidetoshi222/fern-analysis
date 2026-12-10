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
