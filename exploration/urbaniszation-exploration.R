# This was a one-off just to identify what dataflows have z or s in the column
# for urban / rural split

# This script no longer works because we have standardised the spelling upstream
# and there is no longer an urbanization column. so this script is only of
# historical interest.

source("setup.R")

load("data/pacstat_pdo1_snapshot.rda")

pacstat_pdo1_snapshot |>
  mutate(
    has_urbanis = !is.na(urbanisation),
    has_urbaniz = !is.na(urbanization)
  ) |>
  filter(has_urbanis | has_urbaniz) |>
  distinct(series, dataset, has_urbanis, has_urbaniz) |>
  View()
