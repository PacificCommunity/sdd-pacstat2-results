# this script gets a snapshot of data from PDH.Stat and saves indicator counts,
# calculates the value of PDO 1 target.

# Set up R packages and other functionality
source("setup.R")

#------------------------PDO 1 currency of 803 indicators in 10 countries---------

# Coverage of the relevant SDGs, takes about 2-3 minutes:
system.time(
  source("regular-use/pacstat2/02-sdg-coverage.R")
)
# Coverage of the other statistics, takes about 4 minutes:
system.time(
  source("regular-use/pacstat2/03-non-sdgs-coverage.R")
)

# Bind them into one:
source("regular-use/pacstat2/04-bind-sdgs-and-non-sdgs.R")

# Calculate currency and produce outputs needed to monitor PDO 1:
source("regular-use/pacstat2/05-examine-currency.R")

#----------------------IR 1.5 Minimum Gender indicators in 10 countries---------------
# TODO
