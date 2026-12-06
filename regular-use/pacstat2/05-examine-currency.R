source("setup.R")

# This script is to estimate how "current" the data in PDH.Stat that meets
# PacStat 2 "core statistics" definition. Where currency is defined as within 5
# years, except for CPI which is within 3 months, of today's date.
#
# This script is actually stand-alone, so long as you have previously run the
# code to take a snapshot of the data. That's because it loads up
# previously-prepared versions of the data. For reporting purposes, you should
# alwyas make sure you are working with a refreshed version of the data (very
# important given we are trying to measure the currency of the data).
#
# These next two files are created when you run the
# regular-use/pacstat2/pacstats2-pdo-monitor.R script. Git ignores them, so you
# need to re-run that in order to have them.
#
#

load("data/pacstat_pdo1_snapshot.rda")
load("data/sdg_series_codelist.rda")


#-----------------------

# this target is in the Project Paper and is unchangeable:
currency_target <- 0.37


latest <- pacstat_pdo1_snapshot |>
  # decided remittances are out of scope
  filter(dataset != "remittances") |>
  mutate(
    combined_country = coalesce(geo_pict, ref_area),
    # if series exists, then indicator doesn't and vice versa. series exists for
    # SDGs. indicator exists when a non-SDG dataset has more than one indicator.
    # Between them, the next line of code gives us a unique idnetifer of the
    # series-indicator-dataset combination:
    combined_series = paste(coalesce(series, indicator), dataset)
  ) |>
  group_by(
    combined_series,
    combined_country,
    sex,
    age,
    urbanisation,
    disability_status,
    economic_sector,
    commodity
  ) |>
  summarise(
    latest_date = max(obs_date),
    .groups = "drop"
  )


#------------------cutting down the indicators available to just the dimensions that match those used in October 2026-------------

baseline_combos <- read_csv(
  "raw-data/valid-indicator-combos-2026-10.csv",
  col_types = cols()
)

newer_combos <- latest |>
  anti_join(
    baseline_combos,
    by = join_by(
      sex,
      age,
      urbanisation,
      disability_status,
      economic_sector,
      commodity
    )
  )

# Next chunk doesn't achieve anything other than warn the user that we are
# removing some data and give some clues about what it is:
if (nrow(newer_combos) > 0) {
  warning(
    glue(
      "Found {nrow(newer_combos)} observations of data with combinations of indicators/breakdowns that weren't in the baseline and won't be counted (this is expected)."
    )
  )

  newer_combos |>
    group_by(combined_series) |>
    summarise(
      observations = n(),
      new_dimension_combos = length(unique(paste(
        sex,
        age,
        urbanisation,
        disability_status,
        economic_sector,
        commodity
      )))
    ) |>
    print()
}

# Now the actual functional bit, remove the indicator-breakdwon combinations
# that were not present in the original baseline data:
latest <- latest |>
  inner_join(
    baseline_combos,
    by = join_by(
      combined_series,
      sex,
      age,
      urbanisation,
      disability_status,
      economic_sector,
      commodity
    )
  )
# Note I'm a bit worried about the NAs present in some columns here but it seems to work.

# Some ad hoc tests that would fail without that inner join above:
stopifnot(
  latest |>
    filter(grepl("SI_COV_BENFTS", combined_series)) |>
    distinct(age, sex, urbanisation) |>
    nrow() ==
    3
)

stopifnot(
  latest |>
    filter(grepl("SE_ADT_LITR", combined_series)) |>
    distinct(age, sex) |>
    nrow() ==
    12
)

stopifnot(
  latest |>
    filter(grepl("SI_POV_NAHC", combined_series)) |>
    distinct(age, sex) |>
    nrow() ==
    1
)

#-----------------------

# we want all the combinations of sex, age, other composite breakdowns, and
# series that actually exist. As at October 2026 there were 803 rows in this.
# The step below could be skipped and just taken from our CSV but we keep it in
# here for the transparency on how it is derived:
valid_combos <- latest |>
  distinct(
    combined_series,
    sex,
    age,
    urbanisation,
    disability_status,
    economic_sector,
    commodity
  ) |>
  bind_rows(
    expand.grid(
      combined_series = "population from census",
      sex = c("_T", "M", "F"),
      age = LETTERS[1:8]
    ),
    expand.grid(combined_series = "migration", sex = c("_T", "M", "F"))
  )

# note that this includes only valid combinations, not a full cross join of all
# dimensions. For example we have poverty by age, poverty by sex, poverty by
# urbanisatio, but not poverty by age and sex at once:
filter(valid_combos, combined_series == "SI_POV_DAY1 sdgs")

# Or this next line could be run if you wanted to see all those with 'disability' in their name:
# filter(valid_combos, grepl("disability", combined_series)) |> View()

# A version of this for public / explanatory use. The version of this generated
# in October 2026 is copied over and committed to Git in the raw-data folder,
# but the chunk below will make an updated version of this which over time is
# expected to change from the october 2026 version:
today_ind_lis <- valid_combos |>
  count(combined_series) |>
  mutate(
    indicator = gsub(" sdgs$", "", combined_series),
    indicator = gsub("^NA ", "", indicator)
  ) |>
  left_join(sdg_series_codelist, by = c("indicator" = "series_id")) |>
  mutate(label = replace_na(label, "")) |>
  select(indicator, n, label) |>
  arrange(desc(n))


write_csv(today_ind_lis, "output/indicator-list.csv")


# this target should be 803
mi <- nrow(valid_combos)

# Note this test should not be needed now that we higher up in the script have already done
# an inner join to the definitive list of combinations
if (!mi == 803) {
  pp_ind_list <- read_csv(
    "raw-data/definitive-indicator-list-as-at-2026-10.csv",
    col_types = "cic"
  )

  today_ind_lis |>
    full_join(pp_ind_list, by = c("indicator")) |>
    filter(n.y != n.x | is.na(n.y)) |>
    select(indicator, today = n.x, oct2026 = n.y) |>
    print()

  stop(glue(
    "There are {mi} variable-breakdowns observed, differing from the 803 expected. "
  ))
}


# and we want all the countries that exist:
countries <- latest |>
  distinct(combined_country)

# we want every combination of series, sex and age that exists, for each
# country. And where there was no observation for that series/sex/age combo for
# that country, it gets a latest observation date of the year 1000.
all_combos <- latest |>
  right_join(
    crossing(
      countries,
      valid_combos
    ),
    by = c(
      "combined_country",
      "combined_series",
      "sex",
      "age",
      "urbanisation",
      "disability_status",
      "economic_sector",
      "commodity"
    )
  ) |>
  mutate(
    # if there's no data, we say the latest observation was in 1000 AD:
    latest_date = replace_na(latest_date, as.Date("1000-01-01")),
    target_date = if_else(
      combined_series == "IDX cpi",
      ymd(Sys.Date() - 120),
      ymd(paste0(year(Sys.Date()) - 5, "-01-01"))
    )
  )


#-------------------------what are the results - how many indicators are current and how many not?------------------

# In total, all countries pooled together. The value in the `prop_current`
# columns here is PDO 1. Running this in December 2026 but with October's data I
# get 26.4%, slightly different from the 27% we got in October (to be expected
# as the comparison made is to today's date):
currency_total <- all_combos |>
  summarise(
    number_possible = n(),
    number_present = sum(latest_date > as.Date("1500-01-01")),
    number_current = sum(latest_date >= target_date),
    prop_current = mean(latest_date >= target_date)
  )

message(
  glue(
    "We currently have total pooled currency of {percent(currency_total$prop_current, accuracy = 1)}, compared to our {currency_target * 100}% target by 2032."
  )
)


# By country:
currency_country <- all_combos |>
  group_by(combined_country) |>
  summarise(
    number_possible = n(),
    number_present = sum(latest_date > "1500-01-01"),
    number_current = sum(latest_date >= target_date),
    prop_current = mean(latest_date >= target_date)
  ) |>
  arrange(desc(prop_current))


p1 <- currency_country |>
  ggplot(aes(x = number_present, y = prop_current)) +
  # average line
  geom_hline(yintercept = currency_total$prop_current, colour = "darkred") +
  geom_hline(yintercept = currency_target, colour = "darkred") +
  geom_point(colour = spc_cols(2)) +
  geom_text_repel(
    aes(label = combined_country),
    colour = spc_cols(1),
    seed = 42
  ) +
  scale_y_continuous(label = percent) +
  expand_limits(y = 0:1, x = mi) +
  labs(
    x = "Number of actual indicators available in PDH.Stat",
    y = "Proportion of all indicators that are 'current'",
    title = glue(
      "A new target for IDA countries - {currency_target * 100}% of indicators 'current' by 2032"
    ),
    subtitle = "Current usually means 5 years old or less"
  )

svg("output/currency-by-country-proportion.svg", width = 8, height = 6)
print(p1)
dev.off()


p2 <- currency_country |>
  ggplot(aes(x = number_present, y = number_current)) +
  geom_hline(yintercept = currency_target * mi, colour = "darkred") +
  geom_point(colour = spc_cols(2), size = 4) +
  geom_text_repel(
    aes(label = combined_country),
    colour = spc_cols(1),
    seed = 42,
    size = 4
  ) +
  annotate(
    "text",
    x = 200,
    y = currency_target * mi + 20,
    label = "2032 target for recent data to be available",
    colour = "darkred"
  ) +
  expand_limits(y = c(0, mi), x = c(0, mi)) +
  labs(
    x = "Number of actual indicators available in PDH.Stat\n(out of 803 potential indicators as at late 2026)",
    y = "Number that are 'current'",
    title = glue(
      "A new target for IDA countries - {currency_target * 100}% of indicators 'current' by 2032"
    ),
    subtitle = "'Current' usually 5 years old or less for most indicators; 3 months for CPI.",
    caption = "Source: SPC analysis using PDH.Stat"
  ) +
  coord_equal()

svg("output/currency-by-country.svg", width = 6, height = 6.5)
print(p2)
dev.off()

# variant without such an emphasis on the target, used in more general presentations
p2a <- currency_country |>
  ggplot(aes(x = number_present, y = number_current)) +
  geom_point(colour = spc_cols(2), size = 4) +
  geom_text_repel(
    aes(label = combined_country),
    colour = spc_cols(1),
    seed = 42,
    size = 4
  ) +
  expand_limits(y = c(0, mi), x = c(0, mi)) +
  labs(
    x = "Number of actual indicators available in PDH.Stat\n(out of 803 'core statistics')",
    y = "Number that are 'current'",
    title = "We have more data available than before, but a lot of it is not 'current'",
    subtitle = "'Current' usually 5 years old or less for most indicators; 3 months for CPI.",
    caption = "Source: SPC analysis using PDH.Stat"
  ) +
  coord_equal()

svg("output/currency-by-country-no-target.svg", width = 6, height = 6.5)
print(p2a)
dev.off()

#--------------------------by indicator type-------------- This generates a
# table we would probably want to use in our actual reporting and is very useful
# for seeing where there is potential to improve the statistic, if we want to
# optimise around it (in general we do not want to be too focused on this! but
# we might find at some point we need to accelerate to be really sure we are
# going to meet the target)

# TODO - export this in some nice format suitable for a report, or perhaps this
# whole thing becomes a Quarto document.
all_combos |>
  mutate(series_type = gsub(".*\\s", "", combined_series)) |>
  group_by(series_type) |>
  summarise(
    number_possible = n(),
    number_present = sum(latest_date > "1500-01-01"),
    number_current = sum(latest_date >= target_date),
    prop_current = mean(latest_date >= target_date)
  ) |>
  arrange(desc(number_possible)) |>
  knitr::kable() |>
  print()
