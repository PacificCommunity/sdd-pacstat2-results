#------------------------Adjustments to bring back to what was in the baseline-------------
# this is a fairly ad hoc treatment of Issue 12. It needs to be improved upon to
# systematically take a definitive combination of dimensions and just inner join
# to that. So really this is more for interim work to get to that point. Probably eventually
# we will not need these functions at all.

#' Helper function to compact an indicator down to just one dimension, counting it as a score for
#' a country if they have any observation, regardless of dimensions
compact_sdg <- function(sdgs, this_indicator) {
  d1 <- sdgs |>
    filter(series == this_indicator) |>
    distinct(series, ref_area, country, obs_time) |>
    # we are going to presume/pretend that if a country has a single observation
    # the dimensions are all _T This is a bit dangerous so use with care, and
    # ideally put some check for the realism of this by seeing what comginations
    # of variables is actually present for this partciular indicator
    mutate(
      sex = "_T",
      age = "_T",
      urbanisation = "_T",
      disability_status = "_T"
    )

  d2 <- sdgs |>
    filter_out(series == this_indicator) |>
    rbind(d1)

  return(d2)
}

sdgs_per_baseline <- function(sdgs) {
  sdgs2 <- sdgs |>
    # Only total number under poverty line was in the db in October so that is what we have to keep reporting against:
    compact_sdg("SI_POV_NAHC") |>
    # coverage of benefits was only available by sex:
    filter_out(
      series == "SI_COV_BENFTS" &
        (age != "_T" |
          urbanisation != "_T" |
          disability_status != "_T")
    ) |>
    # coverage of youth/adult literacy was available by sex (3 categories) and age (4
    # categories: 15-24, 15-99, 25-64, 65-99) but since October one observation has
    # come in with sex = F anmd age = Y_GE15 so we have to filter that out:
    filter_out(series == "SE_ADT_LITR" & age == "Y_GE15") |>
    # coverage of prop young people with minimum reading and math used to have just one
    compact_sdg("SE_TOT_PRFL") |>
    # coverage of material footprint per capita used to have 4 dimensions, since
    # then age = Y_GE18 has come in so we knock that out:
    filter_out(series == "SD_MDP_MUHC" & age == "Y_GE18") |>
    # participation in organised learning was available by sex in October 2026 but
    # since then some rural/urban breakdowns came in so we knock them out:
    filter_out(
      series == "SE_PRE_PARTN" &
        (urbanisation != "_T" |
          disability_status != "_T" |
          age != "_T")
    ) |>
    # we had no gender parity index for achievement in education at all in
    # october so it was omitted by accident and sadly we have to keep omitting
    # it:
    filter_out(series == "SE_TOT_GPI")

  return(sdgs2)
}
