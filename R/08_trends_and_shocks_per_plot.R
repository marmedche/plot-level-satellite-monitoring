###############################################################################
#                                                                             #
#  13_Trends_and_shocks.R                                                     #
#                                                                             #
#  Paper 2, Objective 1 - Marwan Ali, University of Cologne                   #
#                                                                             #
###############################################################################
#
# WHAT THIS SCRIPT DOES
#   Takes the ten numbers per farm per reason from script 09 and reduces them to
#   what the audit actually needs:
#
#     TREND   did it go up or down across the ten years, and how fast
#     SHOCK   how bad was the worst single year, and how long ago
#
# READS   02.Outputs/1301_farm_year_indicator.csv       script 08
#         02.Outputs/1201_farm_season_assignment.csv    script 07
#         02.Outputs/1401_farm_year_SWDI.csv            script 09
#         02.Outputs/1302_data_flags.csv                script 08
#         02.Outputs/1702_farm_year_pest_loss.csv
# WRITES  02.Outputs/1903_farm_trend_shock.csv       one row per farm
#         02.Outputs/1902_farm_trend_shock_long.csv  one row per reason
#         02.Outputs/1901_farm_trend_shock_annual.csv the ANNUAL variants
#
# ---------------------------------------------------------------------------
# WHY BOTH, AND WHY THAT IS THE POINT OF THE PAPER
# ---------------------------------------------------------------------------
# Every reason the farmers gave is phrased as a change - "declining",
# "increasing". Two different things could be behind that:
#
#   the slow slide      every year a little worse
#   the episodes        the year the water did not come, the year the crop went
#
# The trend measures the first. The shock measures the second. WHICH OF THE TWO
# better separates the farmers who named a reason from those who did not is the
# paper's central question, not a technical detail. If shocks discriminate and
# trends do not, then recall is built from events rather than from slow change,
# which is what the availability heuristic (Tversky and Kahneman 1973) and the
# peak-end rule (Kahneman and colleagues 1993) predict.
#
# ---------------------------------------------------------------------------
# WHY THE SHOCK IS "WORST AND MOST RECENT" AND NOT A COUNT
# ---------------------------------------------------------------------------
# The ten-year window is a limit on how far memory reaches. It is NOT a claim
# that the farmer holds an annual ledger in their head. A count of bad years
# assumes exactly that, and it also mixes two different things: a farm that had
# three bad years is not the same as a farm that is permanently at the bad end,
# yet a count treats them alike. In the earlier version of this pipeline, 420 of
# 677 irrigated farms had a count of zero and 25 had a count of ten - the second
# group were not repeatedly shocked, they were simply always dry.
#
# Worst and most recent are the two things recall actually keeps.
#
# ---------------------------------------------------------------------------
# WHY THEIL-SEN AND MANN-KENDALL RATHER THAN A STRAIGHT LINE
# ---------------------------------------------------------------------------
# With ten points, one odd year drags an ordinary least-squares line a long way.
# Theil-Sen takes the MEDIAN of every pairwise slope, so a single outlier moves
# it hardly at all. Mann-Kendall tests only the ORDERING of the values, so it
# does not assume the data are normal, which matters for counts of extreme days
# that are bounded below at zero.
#
# ---------------------------------------------------------------------------
# WHAT TEN POINTS CAN AND CANNOT DO
# ---------------------------------------------------------------------------
# Ten points is thin for testing ONE farm. Simulated on this design, a farm-level
# trend has to be about 1.5 standard deviations per decade before it is detected
# reliably.
#
# But the audit never tests one farm. It compares the DISTRIBUTION of slopes
# between the farms that cited a reason and those that did not, across hundreds
# of farms. Simulated: with 300 farms in each group, a difference of 0.25
# standard deviations per decade is detected 83% of the time, and 0.5 is detected
# every time. The noise in each farm's slope weakens the comparison but does not
# destroy it.
#
# So the per-farm p-value below is reported for completeness and is NOT the basis
# of any conclusion. The slope VALUE is what Objective 2 uses.
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
})

## ===========================================================================
## PART 0 - CONFIGURATION
## ===========================================================================

# ---------------------------------------------------------------------------
# PATHS: THIS SCRIPT RUNS AGAINST THE ORIGINAL Paper_2 FOLDER, NOT THIS ONE
# ---------------------------------------------------------------------------
# It was written for the old layout and reads inputs that are deliberately NOT
# copied into Paper_2_Hydrological_Audit because of their size:
#   Objective_1/data/seasons/farm_season_series.csv   154 MB
#   Objective_1/data/era5/ERA5_daily_farm.csv       1,271 MB
#   P2_OBJ1_landsat/                                  339 MB
# ROOT therefore points at the archive. Outputs land in the archive too, and the
# small analysis-ready results are copied across by hand.
# To make this script self-contained, copy those inputs in and repoint ROOT.
# ---------------------------------------------------------------------------
# Every path comes from one file, so moving the project means editing one line.
# or run line by line from inside 00.Rscripts.

# Find 00.paths.R by walking up from the working directory, so this works
# whether the script is run from the project root, from inside 00.Rscripts, or
# from anywhere below the project. No absolute path is hardcoded anywhere.
.find_paths_file <- function() {
  p <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  for (i in 1:6) {                                                     # walk up at most six levels
    hit <- c(file.path(p, "00.Rscripts", "00.paths.R"),                # p is the project root
             file.path(p, "00.paths.R"))                               # p is 00.Rscripts itself
    hit <- hit[file.exists(hit)]
    if (length(hit)) return(hit[1])
    parent <- dirname(p)
    if (identical(parent, p)) break                                    # reached the drive letter
    p <- parent
  }
  stop("Cannot find 00.paths.R by walking up from: ", getwd(), "\n",
       "  Set the working directory to the project folder, or source it by hand:\n",
       "  source(\"<project folder>/00.Rscripts/00.paths.R\")")
}
source(.find_paths_file())                                             # every path comes from there

# ---------------------------------------------------------------------------
# THIS SCRIPT NAMES ITS OWN OUTPUT FOLDER. Added 2026-11-07, and here it fixes
# a conflict rather than only a stale paths file.
#
# o() writes into whatever OUT holds. This script did not set OUT, so it used
# whatever the session left behind - and script 06b sets OUT to
# "2.6 Socioeconomic context". Run 06b and then this script in one session and
# the audit output landed in the socioeconomic folder. Scripts 11 to 18 each
# set their own and were already immune; this one was not.
# ---------------------------------------------------------------------------
OUT <- file.path(OUTPUTS, "2.5 The audit and the prediction test")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
message("writing to: ", OUT)
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

# The last year of the record, used to work out how long ago a shock was.
RECORD_END_YEAR <- 2023

# Minimum years a farm needs before a trend is fitted at all.
MIN_YEARS <- 6

# --- WHICH INDICATOR BELONGS TO WHICH REASON, AND WHICH WAY IS "BAD" --------
# direction says which way supports what the farmer said.
#   "up"   the farmer said it increased, so a rising value supports them
#   "down" the farmer said it declined, so a falling value supports them
#
# This is the only place the mapping lives. Change it here and every table below
# follows.
#
# WHY THESE COLUMNS AND NOT THE ORIGINAL ONES
#   water        was drought_index, which standardised WITHIN each farm. Every
#                farm ended up with the same ten numbers reshuffled and the
#                worst-season value had a standard deviation of exactly 0.0000,
#                so no farm could be compared with any other. Replaced by SWDI
#                on OPTRAM at 30 m (script 10), measured against the soil's own
#                field capacity and wilting point from iSDAsoil texture.
#                Between-farm sd is now 3.74, and it covers all ten years.
#
#                The 9 km SMAP version (now in zz_optional_and_superseded)
#                is joined as a SECONDARY
#                column for the robustness comparison only. It is not the
#                primary indicator: it starts in 2015, resolves the 1,512 farms
#                into just 424 cells, and ranks the farming systems BACKWARDS
#                against citation (rho -0.50) where the 30 m index ranks them
#                the right way (rho +0.50). A 9 km cell over an irrigation
#                scheme also contains canals, roads and bare ground, so its
#                average is not the average of the fields inside it.
#   temperature  was heat_days, counted over the whole calendar year. Sudan's
#                hottest months are April-June, outside most growing windows, so
#                that count credited farms with heat their crop never met. It
#                also ranks the three farming systems BACKWARDS against how often
#                farmers cite temperature (rho -0.50), where the seasonal count
#                reproduces the citation order exactly (rho +1.00).
#   fertility    was soc_median, a MODELLED soil carbon product whose authors
#                warn against trending it. Replaced by BARE-SOIL EXPOSURE from
#                script 06, which is an observation. Carbon stays in SECONDARY
#                as a level. NOTE THE SIGN FLIP - barer supports the farmer.
#   dust         same argument as temperature.
#   pest         growth-phase leaf loss, script 12: the share of steps between
#                green-up and the peak on which NDVI fell. Ten seasons, so it
#                takes trend+shock like the other Landsat indicators.

REASONS <- tribble(
  ~reason,      ~label,                          ~column,             ~direction, ~kind,
  # reason_01 WINDOW CHOICE - settled 2026-08-21 after testing BOTH.
  #
  # Script 10 produces every water metric twice: over the full padded extraction
  # window, and over the GREEN period only (SOS to EOS, 37% of composites).
  #
  # THE TWO WINDOWS WIN DIFFERENT TESTS, and this was measured, not assumed:
  #
  #   LEVEL  (are citers on drier land?)   GREEN wins
  #       POOLED  full -0.196   green -0.288
  #       significant in all three systems on both, green stronger throughout
  #
  #   TREND  (is their land drying faster?)   FULL wins, clearly
  #       stratum        full window            green window
  #       POOLED         +11.3 pp p<0.0001      +4.8 pp p=0.0005
  #       Irrigated      +10.0 pp p=0.010       +4.4 pp p=0.107  ns
  #       Traditional    +11.0 pp p=0.054       +0.9 pp p=0.490  ns
  #
  # WHY. The green window has 9 composites per season instead of 22, and 10.9%
  # of farm-years have none at all. A ten-year Theil-Sen slope is far more
  # sensitive to that thinning than a level is: the level gains from dropping
  # bare-soil contamination, the trend loses more to noise than it gains.
  #
  # SO: FULL WINDOW HERE, because this script fits trends and shocks. The green
  # window is the right choice for the LEVEL comparison, which happens in the
  # ledger and in Objective 2, not here. It is carried in SECONDARY below so
  # both are always reported side by side.
  #
  # The full-window trend reproduces the settled figure: +11.3 pp against the
  # +11.4 pp recorded in CLAUDE.md.
  #
  # NEITHER WINDOW SUPPORTS AN ABSOLUTE DROUGHT LEVEL. OPTRAM contains NDVI, so
  # a dense canopy reads as drier soil - corr(NDVI, OPTRAM) = -0.271 on summer
  # composites. Do not quote the published drought categories. See script 10.
  "reason_01",  "Decline of water",              "swdi_mean",         "down",     "trend+shock",
  "reason_02",  "Increasing temperature",        "heat_days_season",  "up",       "trend+shock",
  "reason_03",  "Increasing dust storms",        "wind_days_season",  "up",       "trend+shock",
  "reason_04",  "Increasing floods",             "flood_wetness",     "up",       "trend+shock"
  # reason_06 and reason_09 ARE NOT IN THIS TABLE - removed 2026-08-30.
  #
  # Both are cited by about 70% of farmers, so the non-citers are farms where the
  # reason was not NAMED, not farms without it. That makes the citer contrast
  # EMPTY rather than null, and a per-farm trend has nothing to be compared with.
  # They are tested by the AGREEMENT design instead - scripts 11 and 12 - which
  # correlates the signature against the citation rate across crop x system x
  # district cells. See methods 3.5 and CLAUDE.md sections 5o and 5p.
  #
  # Fitting a trend for them was also misleading in a second way. Both indicators
  # need a minimum amount of data PER YEAR, and MIN_YEARS = 6 then removes most
  # farms: weeds keeps 289 of 1,512 and pest 602. The farms that survive are the
  # ones whose canopies close most often - the wettest and densest - which is a
  # selection effect, not a sample. On those farms the weed trend came out at
  # 20.1% supporting against the agreement test's rho +0.561, and the two are not
  # comparable tests.
  # reason_05 IS NOT IN THIS TABLE - corrected 2026-08-30.
  #
  # It used to be BARE-SOIL EXPOSURE. That route is REFUTED: on 31 district cells
  # it gives rho -0.322, i.e. the cells with the MOST bare soil have the FEWEST
  # citers. It correlates -0.67 with peak greenness and -0.41 with season length,
  # so it measures CROPPING INTENSITY, not degradation. Exactly backwards.
  #
  # Soil carbon is not a substitute: the product authors restrict it to LEVEL
  # analysis, and carbon is blind to potassium (corr(C,K) = -0.035) which is the
  # largest national deficit.
  #
  # Declining soil fertility is assessed at TWO STATIC SCALES instead - iSDAsoil
  # Mehlich-3 P and K against agronomic critical values, and the FAOSTAT cropland
  # nutrient budget. Neither is a farm-year series, so there is no trend to fit.
  # See CLAUDE.md section 5q.
  #
  # reason_06 and reason_09 ARE NOT IN THIS TABLE - removed 2026-08-30.
  # Both are cited by ~70% of farmers, so the non-citers are farms where the
  # reason was not NAMED, not farms without it. The contrast is EMPTY, not null:
  # weeds rb +0.023 p 0.51, and traditional citers and non-citers are ONE
  # distribution (KS p 0.47). They are tested by the AGREEMENT design instead -
  # scripts 11 and 12. See methods 3.5 and CLAUDE.md sections 5o and 5p.
  #
  # A per-farm trend was also unfair to them for a second reason: both need a
  # minimum of data PER YEAR, so MIN_YEARS then keeps only the farms whose
  # canopies close most often - 289 of 1,512 for weeds. That is a selection
  # effect, not a sample.
  #
  # Their indicator columns are still joined above, because the ledger carries
  # them and the prediction test in scripts 17 and 18 uses them as features.
)

# The superseded counts are still computed, and reported beside the primary ones.
# The divergence between the annual and seasonal heat counts is itself a finding
# and belongs in the paper, so it must not be silently dropped.
SECONDARY <- tribble(
  ~reason,      ~label,                              ~column,          ~direction, ~kind,
  "reason_02",  "Increasing temperature (ANNUAL)",   "heat_days",      "up",       "trend",
  "reason_03",  "Increasing dust storms (ANNUAL)",   "wind_days",      "up",       "trend",
  # The GREEN-period water variant, reported beside the primary full-window one
  # so the window choice is visible rather than buried. The two rank farms
  # almost identically (Spearman +0.883), which is why the audit is safe either
  # way - but see the long note above for which test each window wins.
  #
  # NOTE ON THE OUTPUT LABEL. Every SECONDARY reason gets "_annual" appended to
  # its reason code, because SECONDARY was built for the annual-versus-seasonal
  # heat and wind counts. For water that suffix is MISLEADING - this is a
  # different WINDOW, not a different aggregation period. Read
  # reason_01_annual in the output as "water, green window".
  "reason_01",  "Decline of water (GREEN WINDOW)",   "swdi_mean_green","down",     "trend",
  # Soil carbon is kept here so its LEVEL is still reported beside exposure.
  # It is flagged NOT trendable in DATA_FLAGS.csv, so the trend machinery will
  # mark it NOT ASSESSED rather than printing a slope - which is correct. The
  # level comparison for reason_05 is done in the ledger and in script 06's own
  # citer test, not here.
  "reason_05",  "Declining soil fertility (CARBON, level only)",
                                                     "soc_median",     "down",     "trend"
)
# reason_07, inferior seed, is not here on purpose. Distance to market has no
# time dimension, so it has neither a trend nor a shock. It passes straight
# through to the ledger as a level and is tested that way in Objective 2.

# --- REASONS THAT ARE TESTED ON SUMMER FARMS ONLY ---------------------------
# Settled with Marwan 2026-08-14.
#
# reason_04, floods. The indicator IS alive on winter farms - 2,117 winter
# farm-years, mean -0.268, sd 0.074, and all 235 winter farms have non-zero
# variance - and what it measures there is real: no rain falls in the winter
# window, so standing water on irrigated land is WATERLOGGING from canals in bad
# shape and from over-irrigation. That is a genuine mechanism, not an empty
# window, which is why the window itself is NOT changed.
#
# The problem is the citation count, not the measurement. Only 10 of 235 winter
# farmers cited floods (4.3%, against 16.7% of summer farmers), so the winter
# citer test runs on ten observations and returns rank-biserial -0.112 at
# p = 0.551. Ten is not a sample.
#
# So the winter farms keep their indicator - it is written to the ledger and is
# available for Objective 2 - but they are EXCLUDED from the reason_04 trend
# statistics, and the paper reports floods as a summer result. For winter farms
# reason_04 is UNTESTED, not refuted. Those are different words.
#
# The headline is unaffected: 213 of the 223 flood citers are summer farms, and
# on summer farms alone the citer/non-citer gap is +18.8 points at p < 0.001.
SUMMER_ONLY <- c("reason_04")

## ===========================================================================
## PART 1 - THE STATISTICS
## ===========================================================================

# --- Theil-Sen slope --------------------------------------------------------
# The median of the slopes of every possible pair of points. Robust: with ten
# points there are 45 pairs, and one bad year affects only 9 of them.
theil_sen <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]; y <- y[ok]
  n <- length(y)
  if (n < 4) return(NA_real_)

  pairs <- utils::combn(n, 2)
  dx <- x[pairs[2, ]] - x[pairs[1, ]]
  dy <- y[pairs[2, ]] - y[pairs[1, ]]
  s  <- dy / dx
  median(s[is.finite(s)], na.rm = TRUE)
}

# --- Mann-Kendall -----------------------------------------------------------
# Counts how many later values are bigger than earlier ones, minus how many are
# smaller. It uses only the ordering, so it does not care about the shape of the
# distribution. Returns tau, which runs from -1 (always falling) through 0 (no
# order) to +1 (always rising), and a p-value.
mann_kendall <- function(y) {
  y <- y[is.finite(y)]
  n <- length(y)
  if (n < 4) return(list(tau = NA_real_, p = NA_real_))

  s <- 0
  for (i in seq_len(n - 1)) {
    s <- s + sum(sign(y[(i + 1):n] - y[i]))
  }

  # variance of S under the null, with the correction for tied values
  ties <- table(y)
  tie_term <- sum(ties * (ties - 1) * (2 * ties + 5))
  var_s <- (n * (n - 1) * (2 * n + 5) - tie_term) / 18

  if (var_s <= 0) return(list(tau = 0, p = 1))

  # the continuity correction, subtracting 1 from |S| before standardising
  z <- if (s > 0) (s - 1) / sqrt(var_s) else if (s < 0) (s + 1) / sqrt(var_s) else 0
  list(tau = s / (n * (n - 1) / 2),
       p   = 2 * (1 - stats::pnorm(abs(z))))
}

## ===========================================================================
## PART 2 - LOAD
## ===========================================================================

ind <- read_csv(o("1301_farm_year_indicator.csv"),
                show_col_types = FALSE, progress = FALSE, guess_max = Inf)

# Which season each farm is audited in, from script 08. Needed because floods
# is tested on summer farms only (see the SUMMER_ONLY note in PART 0). The
# indicator file itself does not carry the season, so it is joined here.
season_file <- o("1201_farm_season_assignment.csv")
if (!file.exists(season_file)) {
  stop("farm_season_assignment.csv not found - run 06b before this script.",
       call. = FALSE)
}
ind <- ind %>%
  left_join(read_csv(season_file, show_col_types = FALSE, progress = FALSE) %>%
              dplyr::select(farm_id, audit_season),
            by = "farm_id")

# Guard: every farm-year must know its season, or the SUMMER_ONLY filter would
# silently drop rows it should have kept.
if (any(is.na(ind$audit_season))) {
  stop(sum(is.na(ind$audit_season)), " farm-years have no audit_season after ",
       "the join. Check that 06b covered every farm.", call. = FALSE)
}

# --- TWO INDICATORS LIVE IN THEIR OWN FILES ---------------------------------
# They are built by later scripts than 07, so they are joined here rather than
# being columns of farm_year_indicator.csv.
#
#   farm_year_SWDI_smap.csv   now in zz_optional_and_superseded. Replaces
#                             drought_index, which was standardised WITHIN farm
#                             and therefore gave all 1,512 farms the same ten
#                             values reshuffled - worst-value sd exactly 0.0000.
#   1702_farm_year_pest_loss.csv  script 12. Growth-phase leaf loss on Landsat.
#                             Replaces the red-edge divergence, which failed.

# PRIMARY: OPTRAM at 30 m, script 10. This is the farm-scale index the paper is
# built on. The SMAP version (zz_optional_and_superseded) is a 9 km check and
# is joined below under different column names so the two cannot be confused.
swdi_file <- o("1401_farm_year_SWDI.csv")
if (file.exists(swdi_file)) {
  ind <- ind %>%
    left_join(read_csv(swdi_file, show_col_types = FALSE, progress = FALSE) %>%
                dplyr::select(farm_id, year,
                       # full padded window - kept for continuity and comparison
                       swdi_mean, swdi_min, n_severe, longest_spell_days,
                       # GREEN period only, SOS to EOS. THESE ARE THE PRIMARY
                       # COLUMNS - see the note below.
                       swdi_mean_green, swdi_min_green,
                       n_severe_green, longest_spell_green_days),
              by = c("farm_id", "year"))
  message("joined SWDI from OPTRAM 30 m (script 09) - PRIMARY water indicator")
  message("  both windows joined: full padded, and green (SOS-EOS)")
} else {
  warning("farm_year_SWDI.csv not found - run script 10. Water will be skipped.",
          call. = FALSE, immediate. = TRUE)
}

# SECONDARY: the SMAP 9 km version, kept for the robustness comparison only.
smap_file <- o("09_farm_year_SWDI_smap.csv")
if (file.exists(smap_file)) {
  ind <- ind %>%
    left_join(read_csv(smap_file, show_col_types = FALSE, progress = FALSE) %>%
                dplyr::select(farm_id, year,
                       swdi_mean_smap = swdi_mean, swdi_min_smap = swdi_min),
              by = c("farm_id", "year"))
  message("joined SWDI from SMAP 9 km - secondary, robustness only")
}

# PEST COMES FROM SCRIPT 12, ON LANDSAT, TEN SEASONS.
# This used to read farm_year_pest_S2.csv - the Sentinel-2 NDRE-minus-NDVI
# divergence. That design FAILED its own agreement test (rho -0.155, p 0.65) and
# covered only 2019-2022. It is not the pest indicator and is no longer read
# anywhere. Script 12 measures growth-phase leaf loss on Landsat over 2013-2022.
weed_file <- o("1602_farm_year_weed_stress.csv")
if (file.exists(weed_file)) {
  ind <- ind %>%
    left_join(read_csv(weed_file, show_col_types = FALSE, progress = FALSE) %>%
                dplyr::select(farm_id, year, weed_stress),
              by = c("farm_id", "year"))
  message("joined canopy stress (script 11, 2013-2022)")
} else {
  warning("1602_farm_year_weed_stress.csv not found - run script 11. Weeds will be ",
          "skipped.", call. = FALSE, immediate. = TRUE)
}

pest_file <- o("1702_farm_year_pest_loss.csv")
if (file.exists(pest_file)) {
  ind <- ind %>%
    left_join(read_csv(pest_file, show_col_types = FALSE, progress = FALSE) %>%
                dplyr::select(farm_id, year, pest_loss),
              by = c("farm_id", "year"))
  message("joined growth-phase leaf loss (script 12, 2013-2022)")
} else {
  warning("1702_farm_year_pest_loss.csv not found - run script 12. Pest will be ",
          "skipped.", call. = FALSE, immediate. = TRUE)
}

message("indicator table: ", format(nrow(ind), big.mark = ","), " farm-years, ",
        n_distinct(ind$farm_id), " farms")

# --- WHICH INDICATORS ARE ALLOWED TO HAVE A TREND FITTED --------------------
# Script 07 writes DATA_FLAGS.csv saying whether each indicator carries real
# year-to-year information. An indicator whose export is one repeated value per
# farm will produce a Theil-Sen slope of exactly zero and a Mann-Kendall tau of
# zero for all 1,512 farms. That is not the finding "the soil is stable", it is
# the finding "this file cannot answer the question", and the two must not be
# printed in the same column of the same table.
#
# Default is TRUE for everything: if the flags file is absent nothing is
# silently dropped, and the run behaves exactly as it did before this check.
flags_file <- o("1302_data_flags.csv")
NOT_TRENDABLE <- character(0)
if (file.exists(flags_file)) {
  fl <- read_csv(flags_file, show_col_types = FALSE, progress = FALSE)
  NOT_TRENDABLE <- fl$indicator[!fl$trendable]
  if (length(NOT_TRENDABLE)) {
    message("\nNOT TRENDABLE, flagged by script 08:")
    for (i in which(!fl$trendable))
      message("  ", fl$indicator[i], " - ", fl$note[i])
    message("  these reasons will be reported as NOT ASSESSED, not as null results")
  }
}

## ===========================================================================
## PART 3 - TREND AND SHOCK, ONE REASON AT A TIME
## ===========================================================================

# ---------------------------------------------------------------------------
# ONE OUTPUT SHAPE, ENFORCED - added 2026-08-22 after a real failure
# ---------------------------------------------------------------------------
# summarise_one_reason() has TWO exits: the normal path, and the NOT ASSESSED
# path for an indicator flagged not trendable. pmap_dfr stacks their results with
# bind_rows, and bind_rows refuses to combine a column that is character in one
# row-set and integer in another. That is exactly what happened:
#
#   Error in dplyr::bind_rows():
#   ! Can't combine `..1$n_years` <character> and `..4$n_years` <integer>.
#
# It only bit the SECONDARY list, because that is the only list containing an
# indicator flagged NOT trendable (soc_median). The primary list never exercises
# the second exit, which is why farm_trend_shock_long.csv was written fine while
# the annual file failed.
#
# Rather than track down which exit drifted, both exits now go through this
# function, so the two CANNOT disagree. The column set and the column types are
# declared once, here, and any future exit gets them for free.
#
# This also fails LOUDLY if a column goes missing, instead of letting a silently
# absent column propagate into the ledger.
standardise_reason_output <- function(x) {
  needed <- c("farm_id", "reason", "n_years", "slope", "tau", "p",
              "worst_value", "worst_year", "worst_z", "years_since_worst",
              "trend_supports_farmer")

  missing_cols <- setdiff(needed, names(x))
  if (length(missing_cols) > 0)
    stop("summarise_one_reason() produced a result without: ",
         paste(missing_cols, collapse = ", "),
         "\n  Both exits must return the same columns.")

  x %>%
    dplyr::select(all_of(needed)) %>%           # same columns, same order, every time
    mutate(
      farm_id               = as.character(farm_id),  # ids are labels, not maths
      reason                = as.character(reason),
      n_years               = as.integer(n_years),    # a count of years
      slope                 = as.numeric(slope),
      tau                   = as.numeric(tau),
      p                     = as.numeric(p),
      worst_value           = as.numeric(worst_value),
      worst_year            = as.integer(worst_year), # a calendar year
      worst_z               = as.numeric(worst_z),
      years_since_worst     = as.numeric(years_since_worst),
      trend_supports_farmer = as.logical(trend_supports_farmer)
    )
}

summarise_one_reason <- function(reason_code, label, column, direction, kind) {

  if (!column %in% names(ind)) {
    warning("column '", column, "' is missing - skipping ", label)
    return(NULL)
  }

  # An indicator flagged as not trendable gets a row in the output so the reason
  # is still visible in every downstream table, but with NA where a slope would
  # go and a status that says why. A reader must never mistake this for a test
  # that ran and found nothing.
  if (column %in% NOT_TRENDABLE) {
    warning(label, " (", column, ") is NOT ASSESSED - the input carries no ",
            "year-to-year variation, so a trend cannot be fitted.",
            call. = FALSE, immediate. = TRUE)
    # The columns and their order match exactly what the normal path returns at
    # the end of this function, so the rows stack cleanly in pmap_dfr and
    # pivot_wider downstream. Every statistic is NA - deliberately, so that any
    # summary taking a mean or a median of these columns returns NA rather than
    # a number, and the gap shows up instead of being averaged away.
    return(standardise_reason_output(tibble(
      farm_id               = sort(unique(ind$farm_id)),
      reason                = reason_code,
      n_years               = NA_integer_,
      slope                 = NA_real_,
      tau                   = NA_real_,
      p                     = NA_real_,
      worst_value           = NA_real_,
      worst_year            = NA_integer_,
      worst_z               = NA_real_,
      years_since_worst     = NA_real_,
      trend_supports_farmer = NA
    )))
  }

  message("\n", label, "  (", column, ", supports the farmer if it goes ", direction, ")")

  d <- ind %>%
    dplyr::select(farm_id, year, audit_season, value = all_of(column)) %>%
    dplyr::filter(is.finite(value))

  # Some reasons are only testable on summer farms. See the SUMMER_ONLY note in
  # PART 0: floods is measurable on winter farms but only 10 winter farmers
  # cited it, so the winter comparison has no sample behind it. Those farms are
  # dropped from this reason's statistics and reported as UNTESTED, not refuted.
  if (reason_code %in% SUMMER_ONLY) {
    n_before <- n_distinct(d$farm_id)
    d <- d %>% dplyr::filter(audit_season == "summer")
    message("  SUMMER ONLY: ", n_before - n_distinct(d$farm_id),
            " winter farms excluded (indicator is valid there, but only 10 ",
            "winter farmers cited this reason)")
  }

  d <- d %>% dplyr::select(-audit_season)

  # A shock-only reason needs fewer years than a trend does: you can identify the
  # worst season out of four, you just cannot fit a slope through them. Without
  # this, Sentinel-2 pest (4 seasons) would be dropped entirely by MIN_YEARS = 6.
  min_years_here <- if (kind == "shock") 3 else MIN_YEARS

  out <- d %>%
    group_by(farm_id) %>%
    dplyr::filter(n() >= min_years_here) %>%
    summarise(
      n_years = n(),

      # ---- THE TREND ------------------------------------------------------
      slope = theil_sen(year, value),
      tau   = mann_kendall(value)$tau,
      p     = mann_kendall(value)$p,

      # ---- THE SHOCK ------------------------------------------------------
      # "Worst" depends on which way is bad for this reason, so the direction
      # decides whether the worst year is the highest or the lowest value.
      worst_value = if (direction == "up") max(value) else min(value),
      worst_year  = if (direction == "up") year[which.max(value)]
                    else                   year[which.min(value)],

      # How unusual the worst year was, expressed against this farm's own other
      # nine years. Leave-one-out: the worst year is removed before the mean and
      # spread are calculated, so a year is never judged against a normal it
      # helped define. Without this the worst year always looks moderate,
      # because it is dragging its own baseline toward itself.
      worst_z = {
        i  <- if (direction == "up") which.max(value) else which.min(value)
        others <- value[-i]
        s <- stats::sd(others)
        if (!is.finite(s) || s == 0) NA_real_
        else (value[i] - mean(others)) / s * (if (direction == "up") 1 else -1)
      },

      .groups = "drop"
    ) %>%
    mutate(
      # how long before the end of the record the worst year happened. A recent
      # shock is more likely to be named than an old one.
      years_since_worst = RECORD_END_YEAR - worst_year,

      # Did the trend go the way the farmer said? Sign only, no significance -
      # significance at the farm level is not the basis of anything here.
      trend_supports_farmer = if (direction == "up") slope > 0 else slope < 0,

      reason = reason_code
    )

  message("  farms with a usable trend : ", nrow(out))
  message("  median slope              : ", signif(median(out$slope, na.rm = TRUE), 3),
          " per year")
  message("  farms trending the way the farmer said: ",
          round(100 * mean(out$trend_supports_farmer, na.rm = TRUE), 1), "%")
  message("  worst shock, median severity: ",
          round(median(out$worst_z, na.rm = TRUE), 2), " standard deviations")
  message("  worst shock happened, median: ",
          median(out$years_since_worst, na.rm = TRUE), " years before the record ends")

  # Which years produced most of the shocks? If one year dominates, the shock is
  # regional rather than farm-specific, and the between-farm test in Objective 2
  # will have little variation to work with. Worth knowing now.
  top <- out %>% dplyr::count(worst_year, sort = TRUE) %>% head(3)
  message("  most common worst year    : ",
          paste0(top$worst_year, " (", top$n, " farms)", collapse = ", "))

  if (kind == "trend") {
    # this reason has no meaningful shock - blank the shock columns rather than
    # reporting numbers that should not be used
    out <- out %>% mutate(worst_z = NA_real_, years_since_worst = NA_real_)
    message("  NOTE: this reason is trend-only. Shock columns left empty on purpose.")
  }

  if (kind == "shock") {
    # The reverse case: too few years for a trend, but the shock is real.
    # Sentinel-2 gives four usable seasons (2019-2022) against MIN_YEARS = 6.
    # Fitting Theil-Sen to four points would produce a number that looks like a
    # trend and is not one, so the trend columns are emptied deliberately.
    out <- out %>% mutate(slope = NA_real_, tau = NA_real_, p = NA_real_,
                          trend_supports_farmer = NA)
    message("  NOTE: this reason is SHOCK-ONLY - too few years for a trend.")
    message("        Trend columns left empty on purpose. Do not fill them.")
  }

  # Same exit contract as the NOT ASSESSED path above - see the note on
  # standardise_reason_output(). Do not replace this with a bare select().
  standardise_reason_output(out)
}

trend_shock <- pmap_dfr(
  list(REASONS$reason, REASONS$label, REASONS$column,
       REASONS$direction, REASONS$kind),
  summarise_one_reason
)

# The superseded annual heat and wind counts, run separately so they can be
# reported beside the seasonal ones without being mistaken for the primary
# indicator. Their reason code is suffixed so nothing collides downstream.
message("\n=== SECONDARY: the whole-year counts, kept for comparison ===")
secondary <- pmap_dfr(
  list(SECONDARY$reason, SECONDARY$label, SECONDARY$column,
       SECONDARY$direction, SECONDARY$kind),
  summarise_one_reason
)
if (nrow(secondary) > 0) {
  secondary <- secondary %>% mutate(reason = paste0(reason, "_annual"))
  write_csv(secondary, o("1901_farm_trend_shock_annual.csv"))
  message("written: ", o("1901_farm_trend_shock_annual.csv"))

  # print the contrast that justifies using the seasonal count
  cmp <- bind_rows(
    trend_shock %>% dplyr::filter(reason %in% c("reason_02", "reason_03")) %>%
      mutate(which = "seasonal"),
    secondary %>% mutate(which = "annual")
  ) %>%
    group_by(reason, which) %>%
    summarise(farms = n(),
              supports = round(100 * mean(trend_supports_farmer, na.rm = TRUE), 1),
              median_tau = round(median(tau, na.rm = TRUE), 3), .groups = "drop")

  message("\nseasonal versus annual, side by side:")
  print(as.data.frame(cmp), row.names = FALSE)
  message("The seasonal count is the primary indicator. The annual one is the")
  message("heat the FARMER experienced and is reported alongside it, because the")
  message("two disagreeing is itself a result.")
}

## ===========================================================================
## PART 4 - RESHAPE TO ONE ROW PER FARM
## ===========================================================================
# Objective 2 wants one row per farm with a column per reason, so the long table
# above is turned wide. Column names look like reason_01_slope,
# reason_01_worst_z and so on.

wide <- trend_shock %>%
  pivot_wider(
    id_cols     = farm_id,
    names_from  = reason,
    values_from = c(n_years, slope, tau, p, worst_value, worst_year,
                    worst_z, years_since_worst, trend_supports_farmer),
    names_glue  = "{reason}_{.value}"
  )

message("\n--- one row per farm ---")
message("farms: ", nrow(wide), " | columns: ", ncol(wide))

write_csv(trend_shock, o("1902_farm_trend_shock_long.csv"))
write_csv(wide,        o("1903_farm_trend_shock.csv"))

## ===========================================================================
## PART 5 - THE CHECK THAT DECIDES WHETHER OBJECTIVE 2 CAN WORK
## ===========================================================================
# The audit compares farms with each other. If a reason's shock hit every farm
# in the same year with the same severity, then there is no variation between
# farms, and no comparison is possible - however real the shock was.
#
# This is not hypothetical. The regional heat record shows 2022 as the most
# extreme year in forty, so if every farm's worst year is 2022 with the same
# severity, the heat test is dead before it starts. It is better to know that
# here than to discover it in the results.

message("\n--- can these indicators separate farms from each other? ---")
message(sprintf("%-28s %10s %10s %14s", "reason", "sd slope", "sd shock", "worst yr spread"))

for (i in seq_len(nrow(REASONS))) {
  r <- REASONS$reason[i]
  sub <- trend_shock %>% dplyr::filter(reason == r)
  if (nrow(sub) == 0) next

  sd_slope <- sd(sub$slope,   na.rm = TRUE)
  sd_shock <- sd(sub$worst_z, na.rm = TRUE)
  # how concentrated the worst years are: 1 means every farm shares one year
  yr_conc  <- max(table(sub$worst_year)) / nrow(sub)

  flag <- if (is.finite(yr_conc) && yr_conc > 0.6) "  <-- one year dominates" else ""

  message(sprintf("%-28s %10.4g %10.3f %13.0f%%%s",
                  REASONS$label[i], sd_slope, sd_shock, 100 * yr_conc, flag))
}

message("
  HOW TO READ THIS. 'sd slope' and 'sd shock' are how much farms differ from
  each other - the raw material every test in Objective 2 works on. If either is
  near zero, that reason cannot be audited between farms no matter how real it
  is. 'worst yr spread' is the share of farms whose worst year was the SAME
  year; above about 60% the shock is regional rather than farm-level, and it
  should be reported as a regional finding instead of being fed into an odds
  ratio that has nothing to compare.")

message("\nwritten to ", OUT, ":")
message("  farm_trend_shock_long.csv  one row per farm per reason")
message("  farm_trend_shock.csv       one row per farm, columns per reason")
message("\nnext: 14_Level_between_farms.R")
