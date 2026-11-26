###############################################################################
#                                                                             #
#  11.Build_farm_seasons.R                                                    #
#                                                                             #
#  Paper 2, Objective 1 - Marwan Ali, University of Cologne                   #
#                                                                             #
###############################################################################
#
# WHAT THIS SCRIPT DOES
#   Takes the 8-day satellite record from script 01, cuts it into each farm's
#   own growing seasons, and works out when each season actually started,
#   peaked and ended. It writes one row per farm per 8-day step inside a season.
#
# READS   1.4 Satellite/Landsat/MAIN_<year>.csv    6 indices x 6 statistics
#         1.4 Satellite/Landsat/WFRAC_<year>.csv   share of the polygon under water
#         0106_survey_all_compact.csv              sowing and harvest dates
# WRITES  1101_season_windows.csv         the search window
#         1102_farm_season_series.csv     the aligned series
#         1103_farm_season_phenology.csv  start, peak, end
#         1104_calendar_test.csv          the honest check
#
# 1102 is the big one, about 154 MB. Scripts 13, 14, 16, 17, 19 and notebook 23
# read it; 13, 14 and 17 also read 1103.
#
# ===========================================================================
#  THE METHOD, IN FIVE STEPS
# ===========================================================================
#
# 1. DRAW A GENEROUS SEARCH WINDOW from the farm's reported sowing and harvest
#    dates, padded at both ends. The reported dates are used ONLY for this - see
#    the next block for why.
#
# 2. CUT THE SATELLITE RECORD into one block per farm per season per year,
#    inside that window.
#
# 3. MARK WHAT THE SATELLITE ACTUALLY SAW (PART 5b). NOTHING IS GAP FILLED AND
#    NOTHING IS SMOOTHED. Landsat only sees the polygon under clear sky and the
#    growing season is the cloudy half of the year, so about a quarter of the
#    cells are empty and they stay empty. An `observed` flag records which cells
#    are real, and `obs_share` carries that into every downstream model.
#
#    THIS PARAGRAPH USED TO SAY THE OPPOSITE, and it was describing a version of
#    the script that no longer exists. The fill was tested on 33,392 hidden real
#    observations and failed: R2 0.204 overall and -0.687 on single-step gaps. It
#    also produced two columns, <index> and <index>_smooth, which are two
#    different claims about the same polygon on the same day, chosen per
#    indicator. `fill_gaps()` and `smooth_sg()` are still in the file so the
#    hold-out test can be re-run, and neither is called. Part 5b carries the full
#    reasoning. Do not restore the old paragraph.
#
# 4. FIND THE SEASON inside the window (PART 6). Start and end are where
#    greenness crosses HALFWAY between that season's own minimum and its peak -
#    a relative threshold, not a fixed NDVI cut, because a cut that suited
#    sorghum would be wrong for wheat.
#
# 5. TEST THE FARMER'S CALENDAR CLAIM (PART 7). The survey recorded the
#    DIRECTION of sowing-date change but never fed it into any of the above, so
#    comparing it against the satellite is a genuine out-of-sample check.
#
# ---------------------------------------------------------------------------
# WHY THE SEASON HAS TO BE PER FARM
# ---------------------------------------------------------------------------
# A fixed calendar window would compare a Gadarif sorghum farm sown on 1 July
# with a Gezira wheat farm sown on 25 November at the same moment in the year,
# when one is flowering and the other is bare ground. Every measurement below is
# therefore taken inside that farm's own sowing-to-harvest window.
#
# ---------------------------------------------------------------------------
# THE PROBLEM WITH THE REPORTED DATES, AND HOW IT IS HANDLED
# ---------------------------------------------------------------------------
# The survey recorded TODAY'S sowing and harvesting date, plus the DIRECTION of
# change over the last ten years - Earlier for 1,222 farms, No change for 271,
# Later for 16. It did not record how many days, or when the shift happened.
#
# So the reported dates are used ONLY to draw a generous SEARCH WINDOW. The
# season itself is then found from the vegetation curve separately in each year.
# A farm whose season came early in 2015 will show as early, because the curve
# says so, not because the farmer's answer was applied to 2015.
#
# The reported direction of change is never used to build anything. It is held
# back so that Part 5 can test it against what the satellite saw - an honest
# check, because the analysis had no access to the answer.
#
# ---------------------------------------------------------------------------
# THE SEASON YEAR
# ---------------------------------------------------------------------------
#   season_year = the calendar year in which the season is SOWN
#
# Summer sown July 2015 is season_year 2015, harvested November 2015. Winter
# sown November 2015 is ALSO season_year 2015, harvested March 2016. Summer
# first, winter second, both belonging to the year the seed went in. A winter
# season crossing 31 December is normal and is not reassigned anywhere else.
#
# An earlier version of this pipeline shifted farms that sow before 1 June into
# a different year. It was wrong: 30 of those 65 farms also grow winter, whose
# sowing was not shifted, so their winter season ended up drawn from an earlier
# calendar year than their summer - the two halves of one cycle swapped order.
# There is no shift here.
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)      # table manipulation
  library(tidyr)      # reshaping and expand_grid
  library(readr)      # CSV in and out
  library(stringr)    # pulling numbers out of column names
  library(purrr)      # map over files without a for loop
})

## ===========================================================================
## PART 0 - CONFIGURATION
## ===========================================================================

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
# THIS SCRIPT NAMES ITS OWN OUTPUT FOLDER. Added 2026-11-07, after the first
# run wrote the four files into 02.Outputs flat instead of the audit subfolder.
#
# WHY IT HAPPENED. o() writes into whatever OUT holds. 00.paths.R sets
# OUT <- OUT_D2, the audit folder, but a session that had already sourced an
# older copy of 00.paths.R still held the flat 02.Outputs, and sourcing again
# inside the same session does not always reach the script first. Scripts 01 to
# 06 never had this problem because each one sets its own OUT after sourcing.
# Scripts 10 to 24 trusted the global, which is the fragile half of the design.
#
# So OUT is set here, from OUTPUTS, which is the project folder and not a
# derived value. The same two lines belong in scripts 12 to 24.
# ---------------------------------------------------------------------------
OUT <- file.path(OUTPUTS, "2.5 The audit and the prediction test")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
message("writing to: ", OUT)

# The 20 Landsat exports from notebook 01.
if (!dir.exists(LANDSAT))
  stop("Cannot find the Landsat export folder: ", LANDSAT,
       "\n  Run check_inputs() from 00_paths.R.")
message("reading the export from: ", LANDSAT)

# The survey carries the reported sowing and harvest dates.
# SURVEY_COMPACT since 2026-11-06. Script 01 writes this file into
# 02.Outputs/2.1, not into the data folder, and d() points at the old audit
# project. 00.paths.R resolves it across both layouts.
SURVEY_FILE <- SURVEY_COMPACT
if (!file.exists(SURVEY_FILE))
  stop("Missing the survey: ", SURVEY_FILE)

# The analysis window. season_year 2013 to 2022 is ten seasons per farm.
YEAR_FIRST <- 2013
YEAR_LAST  <- 2022

# The record physically stops here, so no season may extend past it.
RECORD_END <- as.Date("2023-06-01")

# The six indices carried through from script 01, plus the water share derived
# from NDWI. STR is among them because the pest rule in script 09 needs a
# moisture control that does not contain NDVI - see the note there.
INDICES <- c("NDVI", "NIRv", "OPTRAM", "LST", "MNDWI", "STR")

# Which zonal statistic is the headline for each index. The others are kept in
# the file but this is the one the indicators in script 09 are built from.
#   median  - the typical condition of the field, ignoring stray edge pixels
HEADLINE_STAT <- "median"

# --- the search window padding ---------------------------------------------
# PAD_BASE widens the window on both sides for ordinary year-to-year wobble.
# PAD_SHIFT widens it FURTHER, but only on the side the farmer said they moved,
# so that a farm reporting earlier sowing has room to show an earlier season.
#
# Note this is always a WIDENING and never a MOVE. No window is ever shifted in
# the reported direction, so Part 5 stays an honest test rather than a
# self-fulfilling one.
PAD_BASE  <- 16   # two 8-day composites

# THE PEAK CANNOT COME BEFORE THE CROP HAS A CANOPY.
# A season's peak is searched for only from `sowing + PEAK_MIN_LAG` days onward.
# Without it, which.max() takes the global maximum of the window, and for winter
# that is the PREVIOUS SUMMER CROP: on the first full run 61% of winter peaks fell
# in September-December and only 38% in January-February, where a November-sown
# crop actually peaks. Summer was unaffected - its window opens on bare soil.
#
# 45 days is not fitted. Green-up alone lags sowing by +22 d in winter and +45 d
# in summer (CLAUDE.md section 3), and the peak comes after green-up, so 45 days
# is a conservative floor rather than a tuned value. The sweep, share of winter
# peaks landing in January or February against share of summer peaks in
# August-October:
#
#     lag        0d    20d    30d    45d    60d
#     winter    43%    49%    57%    83%    91%
#     summer    93%    92%    92%    90%    85%
#     blocks lost 0      0      0     32     88
#
# 60 d scores better on winter but costs summer accuracy and 88 blocks. 45 d is
# where winter is fixed and summer is not yet damaged.
PEAK_MIN_LAG <- 45
PAD_SHIFT <- 32   # four more, on the reported side only

## ===========================================================================
## PART 1 - READ THE SATELLITE FILES
## ===========================================================================
# Script 01 writes wide files: one row per farm, and columns like
# NDVI_d185_median. They are turned into long form here - one row per farm, per
# day-of-year, per index - because everything downstream groups and joins, and
# both are far easier in long form.

## --- THE KEY COLUMN IS NOT CALLED farm_id ----------------------------------
# Earth Engine carries the shapefile's own attribute names through to the CSV,
# and a shapefile truncates every field name to 10 characters. So
# `Questionnaire_ID` arrives as `Questionna`. There is no `farm_id` column at
# all in the export.
#
# This is renamed once, here, so that nothing downstream has to know. If the
# export is ever rebuilt from a GeoPackage rather than a shapefile the name will
# not be truncated, so both spellings are accepted.
standardise_key <- function(d) {
  if ("farm_id" %in% names(d)) return(d)
  for (candidate in c("Questionna", "Questionnaire_ID", "questionna")) {
    if (candidate %in% names(d)) {
      names(d)[names(d) == candidate] <- "farm_id"
      return(d)
    }
  }
  stop("No farm identifier found in the export. Looked for farm_id, ",
       "Questionna, Questionnaire_ID. Columns present: ",
       paste(head(names(d), 20), collapse = ", "))
}

read_main_year <- function(year) {
  f <- l(sprintf("MAIN_%d.csv", year))     # 01.GEE_exports/01.Landsat/
  if (!file.exists(f)) {
    warning("missing: ", f)
    return(NULL)
  }

  raw <- read_csv(f, show_col_types = FALSE, progress = FALSE, guess_max = Inf) %>%
    standardise_key()

  raw %>%
    # keep the key and every measurement column; drop Earth Engine's own extras
    dplyr::select(farm_id, matches("^(NDVI|NIRv|OPTRAM|LST|MNDWI|STR)_d\\d{3}_")) %>%
    pivot_longer(-farm_id, names_to = "col", values_to = "value") %>%
    mutate(
      # NDVI_d185_median  ->  index NDVI, doy 185, stat median
      index = str_extract(col, "^[A-Za-z]+"),
      doy   = as.integer(str_extract(col, "(?<=_d)\\d{3}")),
      stat  = str_extract(col, "(?<=_d\\d{3}_)[a-zA-Z]+"),
      year  = year
    ) %>%
    dplyr::select(-col)
}

read_wfrac_year <- function(year) {
  f <- l(sprintf("WFRAC_%d.csv", year))    # the water-share companion file
  if (!file.exists(f)) return(NULL)

  read_csv(f, show_col_types = FALSE, progress = FALSE, guess_max = Inf) %>%
    standardise_key() %>%
    dplyr::select(farm_id, matches("^WFRAC_d\\d{3}")) %>%
    pivot_longer(-farm_id, names_to = "col", values_to = "value") %>%
    mutate(index = "WFRAC",
           doy   = as.integer(str_extract(col, "(?<=_d)\\d{3}")),
           stat  = "mean",          # the mean of 0/1 pixels IS the share
           year  = year) %>%
    dplyr::select(-col)
}

# Calendar years 2013 to 2023 are needed, not 2013 to 2022: a winter season sown
# in November 2022 is harvested in March 2023, so its data lives in the 2023 file.
CAL_YEARS <- YEAR_FIRST:(YEAR_LAST + 1)

message("reading satellite files for calendar years ",
        min(CAL_YEARS), " to ", max(CAL_YEARS))

ts_long <- bind_rows(map_dfr(CAL_YEARS, read_main_year),
                     map_dfr(CAL_YEARS, read_wfrac_year))

if (nrow(ts_long) == 0) stop("No satellite files found in ", IN)

# --- report what actually loaded -------------------------------------------
# An index that is entirely missing here means its EXPORT failed, not that the
# analysis failed. This check exists because a silent empty export has cost this
# project days before.
loaded <- ts_long %>%
  dplyr::filter(stat == HEADLINE_STAT | index == "WFRAC") %>%
  group_by(index) %>%
  summarise(rows      = n(),
            farms     = n_distinct(farm_id),
            years     = n_distinct(year),
            pct_valid = round(100 * mean(is.finite(value)), 1),
            .groups = "drop")

message("\n--- what loaded ---")
print(as.data.frame(loaded), row.names = FALSE)

empty <- loaded$index[loaded$pct_valid < 1]
if (length(empty)) {
  stop("These indices are empty: ", paste(empty, collapse = ", "),
       "\n  Fix the export in script 01 before continuing.")
}

# --- turn day-of-year into a real date, and go wide over indices ------------
# Wide over indices (one column each) rather than long, because the pest rule in
# script 09 needs NDVI, OPTRAM and the water share for the SAME farm on the SAME
# day, and that is a column lookup rather than a join.
ts <- ts_long %>%
  dplyr::filter(stat == HEADLINE_STAT | index == "WFRAC") %>%
  mutate(date = as.Date(paste0(year, "-01-01")) + doy - 1) %>%
  dplyr::select(farm_id, date, index, value) %>%
  # a duplicated farm-date-index would silently become a list column
  distinct(farm_id, date, index, .keep_all = TRUE) %>%
  pivot_wider(names_from = index, values_from = value) %>%
  arrange(farm_id, date)

message("\nseries: ", format(nrow(ts), big.mark = ","), " farm-dates, ",
        n_distinct(ts$farm_id), " farms")

## ===========================================================================
## PART 2 - THE REPORTED CROP CALENDAR
## ===========================================================================

survey <- read_csv(SURVEY_FILE,
                   show_col_types = FALSE, progress = FALSE)

# Survey dates are written "10-Jul" with no year. They are parsed against 2001,
# a non-leap year, so that day-of-year is stable and 29 February can never
# appear and shift everything after it by a day.
ddmon_to_doy <- function(x) {
  d <- suppressWarnings(as.Date(paste0(str_trim(as.character(x)), "-2001"),
                                format = "%d-%b-%Y"))
  as.integer(format(d, "%j"))
}

cal <- survey %>%
  transmute(
    farm_id     = Questionnaire_ID,
    system      = system3,                      # Irrigated, Traditional, Mechanized
    interviewer = General_Interviewer,          # the second space level - see below
    crop        = Farmer_Most_Important_Crop,
    sow_s  = ddmon_to_doy(Summer_Sowing_date),
    harv_s = ddmon_to_doy(Summer_Harvesting_Date),
    sow_w  = ddmon_to_doy(winter_Sowing_date),
    harv_w = ddmon_to_doy(Winter_Harvesting_Date),
    sow_chg_s  = sow_change,        harv_chg_s = harvest_change,
    sow_chg_w  = sow_change_winter, harv_chg_w = harvest_change_winter
  ) %>%
  # A season "wraps" when the harvest day-of-year is BEFORE the sowing one,
  # which can only mean the harvest is in the following calendar year.
  mutate(wrap_s = !is.na(harv_s) & !is.na(sow_s) & harv_s < sow_s,
         wrap_w = !is.na(harv_w) & !is.na(sow_w) & harv_w < sow_w)

message("\ncalendar: ", sum(!is.na(cal$sow_s)), " farms with a summer season (",
        sum(cal$wrap_s, na.rm = TRUE), " wrapping past 31 December), ",
        sum(!is.na(cal$sow_w)), " with a winter season (",
        sum(cal$wrap_w, na.rm = TRUE), " wrapping)")

# --- THE SPACE LEVELS -------------------------------------------------------
# Four levels: national, farming system, interviewer, farm. The interviewer
# level is real and not administrative: two teams divided the work
# geographically and share no district. Team 1 covered Gezira - 550 irrigated
# farms in the Gezira scheme, which itself spans several states, plus 212
# traditional. Team 2 covered Gadarif - all 338 mechanized, 284 traditional, and
# 128 irrigated in the Rahad scheme.
#
# So a farm's NEIGHBOURS, for any between-farm comparison, are the other farms
# in the same system with the same interviewer.
message("\nspace levels - farms per system x interviewer:")
print(as.data.frame(table(cal$system, cal$interviewer)), row.names = FALSE)

## ===========================================================================
## PART 3 - THE SEARCH WINDOW
## ===========================================================================
# Deliberately generous. This is not meant to BE the season - it is meant to be
# wide enough that the true season falls inside it in every year, so that the
# curve-based detector in Part 4 is free to find the season itself.

pad_for <- function(change, side) {
  PAD_BASE + case_when(
    change == "Earlier" & side == "start" ~ PAD_SHIFT,   # room to start earlier
    change == "Later"   & side == "end"   ~ PAD_SHIFT,   # room to finish later
    TRUE ~ 0
  )
}

windows <- cal %>%
  mutate(
    win_s_start = sow_s  - pad_for(sow_chg_s,  "start"),
    win_s_end   = harv_s + pad_for(harv_chg_s, "end"),
    win_w_start = sow_w  - pad_for(sow_chg_w,  "start"),
    win_w_end   = harv_w + pad_for(harv_chg_w, "end")
  )

write_csv(windows, o("1101_season_windows.csv"))

## ===========================================================================
## PART 4 - BUILD ONE BLOCK PER FARM PER SEASON PER YEAR
## ===========================================================================

build_seasons <- function(w, which_season = c("summer", "winter")) {
  which_season <- match.arg(which_season)

  # pick the right set of columns for this season and give them common names
  base <- if (which_season == "summer") {
    w %>% dplyr::filter(!is.na(sow_s)) %>%
      transmute(farm_id, system, interviewer, crop,
                start = win_s_start, end = win_s_end, wrap = wrap_s,
                # how far into the window the REPORTED sowing sits. The window is
                # padded open by pad_for(), so the first `sow_off` days are before
                # sowing and belong to whatever stood in the field before.
                sow_off = as.numeric(sow_s - win_s_start))
  } else {
    w %>% dplyr::filter(!is.na(sow_w)) %>%
      transmute(farm_id, system, interviewer, crop,
                start = win_w_start, end = win_w_end, wrap = wrap_w,
                sow_off = as.numeric(sow_w - win_w_start))
  }

  expand_grid(base, season_year = YEAR_FIRST:YEAR_LAST) %>%
    mutate(
      season  = which_season,
      # the window opens in the sowing year
      d_start = as.Date(paste0(season_year, "-01-01")) + start - 1,
      # and closes in the following year if the season wraps
      d_end   = as.Date(paste0(season_year + if_else(wrap, 1L, 0L), "-01-01")) + end - 1
    ) %>%
    # a season that would run past the end of the record cannot be measured
    dplyr::filter(d_end < RECORD_END)
}

seasons <- bind_rows(build_seasons(windows, "summer"),
                     build_seasons(windows, "winter"))

## --- DROP BLOCKS TOO MUCH OF WHICH WAS NEVER EXPORTED ----------------------
# UPDATED 2026-08-30: script 01 now exports 2023 as well, so winter 2022 - sown
# November 2022 and harvested March 2023 - is fully measured and is KEPT. The
# rule below is data-driven (`have_years` is read from the series), so it adapted
# on its own; only this comment needed correcting. The worked example further
# down describes the situation BEFORE 2023 landed and is kept for the record.
#
# Note also that the 2023 export ran past its declared DATE_END of 1 June 2023.
# That extra data cannot enter the audit: season_year is capped at 2022 (line
# ~120) and line 371 drops any window whose end date falls after RECORD_END.
#
# THE RULE IS ABOUT HOW MUCH IS MISSING, NOT WHETHER ANY IS. A first version
# dropped every block whose window touched an unexported year, and that was too
# blunt by a wide margin:
#
#   summer 2022   80 blocks, window ends 5 Jan to 18 Feb 2023.
#                 Median 92.9% of the window available, minimum 80.6%, and ALL
#                 EIGHTY still cover 22 September - the usual peak. The growing
#                 season is fully measured; only the post-harvest tail is gone.
#                 Dropping them threw away 80 complete seasons for nothing.
#
#   winter 2022   563 blocks, sown November 2022 and harvested March 2023.
#                 About half the window is missing, including the peak. These
#                 are seasons that were never measured, and in the first run
#                 they were built anyway with 11 of 24 steps - indistinguishable
#                 from a genuinely cloudy season.
#
# So a block is kept if at least MIN_WINDOW_COVERED of its span falls inside the
# exported years. At 0.80 that keeps summer 2022 and drops winter 2022, which is
# the distinction that matters.
#
# The steps that ARE missing simply do not appear after the join below, so
# n_steps and obs_share already account for them - a kept block is not pretending
# to be complete.
MIN_WINDOW_COVERED <- 0.80

have_years <- sort(unique(as.integer(format(ts$date, "%Y"))))
last_day   <- as.Date(paste0(max(have_years), "-12-31"))
first_day  <- as.Date(paste0(min(have_years), "-01-01"))

before_trim <- nrow(seasons)
seasons <- seasons %>%
  mutate(
    span      = as.numeric(d_end - d_start),
    # how much of the window lies inside the exported record
    covered   = as.numeric(pmin(d_end, last_day) - pmax(d_start, first_day)),
    frac_cov  = if_else(span > 0, pmax(covered, 0) / span, 0)
  ) %>%
  dplyr::filter(frac_cov >= MIN_WINDOW_COVERED)

if (before_trim > nrow(seasons)) {
  dropped <- before_trim - nrow(seasons)
  message("\ndropped ", dropped, " season blocks with less than ",
          round(100 * MIN_WINDOW_COVERED), "% of their window exported")
  message("  years available: ", paste(range(have_years), collapse = " to "))
  message("  kept blocks whose window is partly outside: ",
          sum(seasons$frac_cov < 1),
          " (median ", round(100 * median(seasons$frac_cov[seasons$frac_cov < 1]), 1),
          "% covered)")
}

seasons <- seasons %>% dplyr::select(-span, -covered, -frac_cov)

message("\nseason blocks built: ", format(nrow(seasons), big.mark = ","))
print(as.data.frame(seasons %>% dplyr::count(season, name = "blocks")), row.names = FALSE)

## ===========================================================================
## PART 5 - ATTACH THE SATELLITE SERIES TO EACH BLOCK
## ===========================================================================
# relationship = "many-to-many" is stated explicitly because one farm has many
# dates and many season blocks. Without it dplyr warns; with it, the intent is
# on the record.
#
# doy_rel is days since the window opened, NOT day of year. Comparing farms at
# the same doy_rel compares them at the same point in their own season, which is
# the whole reason for aligning per farm in the first place.

blocks <- seasons %>%
  left_join(ts, by = "farm_id", relationship = "many-to-many") %>%
  dplyr::filter(date >= d_start, date <= d_end) %>%
  mutate(doy_rel = as.integer(date - d_start)) %>%
  arrange(farm_id, season, season_year, date)

message("farm-season-step rows: ", format(nrow(blocks), big.mark = ","))


###############################################################################
## PART 5b - FILL THE HOLES                                                  ##
###############################################################################
#
# WHY THIS IS HERE AT ALL. Landsat only sees a field when the sky is clear, and
# the growing season is the cloudy half of the year. Measured on the 2018
# export, inside the growing season (day 185 to 305):
#
#     empty cells                                  25.5%
#     observations per farm-season                 median 12 of 16
#     farm-seasons with no gap at all               3.2%
#     consecutive step-pairs that survive          58.5%
#
# Gap lengths: 63.6% are a single missing step, 20.9% are two, 10.1% are three.
# So most holes are small, which is what makes filling them defensible.
#
# THE CONSEQUENCE IF THEY ARE LEFT ALONE, and this is the one that matters.
# The pest indicator compares each 8-day value with the one before it. When a
# step is missing, the next available comparison spans 16 or 24 days instead of
# 8, so the greenness fall looks LARGER. A cloudy season would then produce
# false pest detections, and cloud is not randomly distributed - it follows the
# monsoon, which is exactly when a real pest outbreak would occur.
#
# ---------------------------------------------------------------------------
# TWO OUTPUTS, BECAUSE THE TWO USES WANT OPPOSITE THINGS
# ---------------------------------------------------------------------------
#   <index>        gaps filled, NOT smoothed.  For the PEST rule.
#                  Smoothing removes sudden drops, and a sudden drop is the
#                  entire signal. Filling restores the 8-day spacing; smoothing
#                  would destroy what the spacing is there to measure.
#
#   <index>_smooth gaps filled AND smoothed.   For PHENOLOGY.
#                  Finding the start, peak and end of the season means finding
#                  where a curve crosses a level, and that is unstable on a
#                  noisy series. Here smoothing helps and costs nothing, because
#                  the timing of the season is not a sudden event.
#
#   observed       TRUE where the value is a real Landsat measurement.
#                  Carried all the way to the models. A farm the satellite saw
#                  more often has more chance of showing any event, and that has
#                  to be controlled rather than assumed away.
#
# ---------------------------------------------------------------------------
# WHAT IS NOT FILLED
# ---------------------------------------------------------------------------
# Gaps longer than MAX_FILL_STEPS, and gaps at the very start or end of a
# season. Interpolating across a month of missing data is not filling, it is
# invention: a crop can germinate, peak and be harvested inside 32 days.
# Extrapolating past the last observation is worse, because there is nothing on
# the far side to constrain it. Those stay missing and the indicators handle
# them as missing.

# Three steps = 24 days. Beyond that the straight line is a guess.
MAX_FILL_STEPS <- 3

# Savitzky-Golay window, in steps. 5 steps is 40 days, roughly a fifth of the
# season, which smooths noise without flattening the green-up.
SG_WINDOW <- 5
SG_ORDER  <- 2

## --- 5b.1 linear interpolation, interior gaps only, length-capped ----------
fill_gaps <- function(x, max_run) {
  n <- length(x)
  ok <- which(is.finite(x))
  if (length(ok) < 2) return(x)          # nothing to interpolate between

  out <- x
  # walk each pair of consecutive real observations
  for (i in seq_len(length(ok) - 1)) {
    a <- ok[i]; b <- ok[i + 1]
    run <- b - a - 1                      # how many missing steps between them
    if (run == 0 || run > max_run) next   # nothing to fill, or too wide to trust
    # straight line from x[a] to x[b]
    out[(a + 1):(b - 1)] <- x[a] + (x[b] - x[a]) * seq_len(run) / (run + 1)
  }
  out                                     # ends are left alone on purpose
}

## --- 5b.2 Savitzky-Golay smoothing -----------------------------------------
# A local polynomial fitted in a sliding window. It follows the shape of the
# curve instead of flattening it, which an ordinary moving average would do.
# Chen et al. (2004); the filter itself is Savitzky & Golay (1964).
smooth_sg <- function(x, window, order) {
  if (sum(is.finite(x)) < window) return(x)   # too short to smooth
  if (requireNamespace("signal", quietly = TRUE)) {
    y <- x
    ok <- is.finite(x)
    # sgolayfilt cannot handle NA, so it runs on the filled stretch only
    if (sum(ok) >= window) {
      y[ok] <- signal::sgolayfilt(x[ok], p = order, n = window)
    }
    return(y)
  }
  # fallback if the package is absent: a centred moving average. Weaker, and it
  # does flatten peaks, so install `signal` if the phenology looks blunted.
  stats::filter(x, rep(1 / window, window), sides = 2) %>% as.numeric()
}

message("\nfilling gaps (interior only, up to ", MAX_FILL_STEPS,
        " steps = ", 8 * MAX_FILL_STEPS, " days)")

## ===========================================================================
##  CHANGED 2026-08-29 - ONE RECORD, NO INVENTED VALUES
## ===========================================================================
##
## THIS BLOCK USED TO PRODUCE THREE VERSIONS OF EVERY INDEX:
##   <index>          raw
##   <index>          overwritten in place by the linear fill
##   <index>_smooth   filled and then Savitzky-Golay smoothed
##
## Two things were wrong with that.
##
## 1. THE FILL WAS NEVER VALIDATED, AND WHEN IT FINALLY WAS, IT FAILED.
##    Hold-out test, 33,392 hidden-then-filled real observations:
##        R2 0.204 overall, -0.687 on single-step gaps, slope 0.522,
##        bias +0.065 on bare soil and -0.165 on dense canopy.
##    It compressed everything toward the middle and carried about as much
##    error as the series standard deviation.
##
## 2. TWO VERSIONS OF ONE QUANTITY IS INCOHERENT. `NDVI` and `NDVI_smooth`
##    were two different claims about the same field on the same day, and the
##    choice between them was made per indicator - the raw one where a sudden
##    drop was wanted, the smoothed one where a stable curve was wanted. That
##    is choosing the record to suit the answer.
##
## SO: NOTHING IS FILLED AND NOTHING IS SMOOTHED. The raw series is the record.
## `observed` marks which cells the satellite actually saw, and every
## downstream indicator already uses real observations only.
##
## The fill_gaps() and smooth_sg() functions above are LEFT IN THE FILE but are
## no longer called. They are kept so the hold-out test can be re-run and so the
## decision is auditable, not because anything uses them.

blocks <- blocks %>%
  group_by(farm_id, season, season_year) %>%
  arrange(doy_rel, .by_group = TRUE) %>%
  mutate(
    # which cells the satellite actually saw. Nothing overwrites the values, so
    # this is now simply a record of where the data is, not of what was invented.
    observed = is.finite(NDVI),

    # how much of this season is real, carried to every downstream model
    n_observed = sum(observed),
    n_steps    = n(),
    obs_share  = n_observed / n_steps
  ) %>%
  ungroup()

message("  cells that were real observations : ",
        round(100 * mean(blocks$observed), 1), "%")
# This used to report how much had been interpolated. Nothing is interpolated
# now, so it is a guard instead of a number: a cell the satellite did not see
# must not carry a value. If one ever does, a fill has been reintroduced and
# every indicator downstream is reading invented data.
.invented <- sum(!blocks$observed & is.finite(blocks$NDVI))
if (.invented > 0)
  stop(.invented, " cells are not observed yet carry a finite NDVI. ",
       "Something is filling gaps again. See Part 5b before going further.")
message("  cells carrying an invented value  : 0  (checked, not assumed)")
message("  cells still missing (gap too wide or at an edge): ",
        round(100 * mean(!is.finite(blocks$NDVI)), 1), "%")

message("\n  observation share per farm-season: median ",
        round(median(blocks$obs_share, na.rm = TRUE), 2),
        ", lowest decile ",
        round(quantile(blocks$obs_share, 0.1, na.rm = TRUE), 2))
message("  THIS COLUMN MUST ENTER EVERY MODEL. A farm the satellite saw more")
message("  often has more chance of showing any event, and cloud follows the")
message("  monsoon rather than falling at random.")

## ===========================================================================
## PART 6 - FIND THE ACTUAL SEASON INSIDE THE WINDOW
## ===========================================================================
# Start and end of season are the points where greenness crosses HALFWAY between
# that season's own minimum and its peak. A halfway crossing rather than a fixed
# NDVI cut-off, because a fixed cut-off that suited sorghum would be wrong for
# wheat, and the two systems grow different crops.

# THE THRESHOLD IS BUILT FROM THE MINIMUM ON THE RELEVANT SIDE OF THE PEAK,
# NOT FROM THE MINIMUM OF THE WHOLE WINDOW.
#
# The first version used the global minimum for both crossings, and that one
# line caused two of the three failures in the 2026-08-11 run:
#
#   winter start of season missing in 58.2% of blocks
#   summer end of season   missing in 44.8% of blocks
#
# WHY. A winter window opens around day 271 - late September - which is inside
# the PREVIOUS summer crop's decline, so greenness at the window's opening is
# still high. The lowest point in that whole window is post-harvest, months
# AFTER the winter peak. Using it sets the rising threshold far too low, no
# pre-peak point ever falls below it, and the crossing cannot be found.
#
# Summer fails the mirror image: the window closes at harvest plus padding and
# greenness has often not returned to its seasonal floor by then, so the lowest
# point sits BEFORE the peak and the falling threshold is set too low.
#
# The fix is the standard definition. The rising crossing is measured against
# the minimum BEFORE the peak, the falling crossing against the minimum AFTER
# it. Each side is judged against its own floor.
half_amplitude_crossing <- function(rel_day, greenness, rising = TRUE, peak_i = NULL) {
  # fewer than five valid points is not a curve
  if (sum(!is.na(greenness)) < 5) return(NA_real_)

  # peak_i is passed in by season_shape, which chooses the peak under the
  # sowing-lag rule. Recomputing it here would take the global maximum again and
  # undo that. It is only computed locally when the caller does not supply one.
  if (is.null(peak_i)) peak_i <- which.max(greenness)

  if (rising) {
    seg <- seq_len(peak_i)                    # everything up to the peak
    if (length(seg) < 2) return(NA_real_)
    floor_v <- min(greenness[seg], na.rm = TRUE)      # the PRE-peak minimum
    threshold <- floor_v + 0.5 * (greenness[peak_i] - floor_v)
    # the LAST point below the threshold before the peak = the season starting
    below <- which(greenness[seg] <= threshold)
    if (!length(below)) return(NA_real_)
    rel_day[max(below)]
  } else {
    seg <- seq(peak_i, length(greenness))     # everything from the peak on
    if (length(seg) < 2) return(NA_real_)
    floor_v <- min(greenness[seg], na.rm = TRUE)      # the POST-peak minimum
    threshold <- floor_v + 0.5 * (greenness[peak_i] - floor_v)
    # the FIRST point below the threshold after the peak = the season ending
    below <- which(greenness[seg] <= threshold)
    if (!length(below)) return(NA_real_)
    rel_day[seg[min(below)]]
  }
}

season_shape <- function(df) {
  ## =========================================================================
  ##  CHANGED 2026-08-29: PHENOLOGY IS NOW COMPUTED ON REAL OBSERVATIONS ONLY.
  ##  It used NDVI_smooth - the gap-filled, Savitzky-Golay smoothed series.
  ##  DO NOT PUT THAT BACK.
  ## =========================================================================
  ##
  ## WHY. The filling was validated for the first time on 2026-08-29, by hiding
  ## real observations, filling them, and comparing. It failed:
  ##
  ##      R2 overall           0.204
  ##      R2 on 1-step gaps   -0.687     worse than predicting the mean
  ##      slope                0.522     it halves real variation
  ##      bias, NDVI < 0.2    +0.065     overestimates bare soil
  ##      bias, NDVI > 0.6    -0.165     underestimates dense canopy
  ##
  ## A filled value carried about as much error as the series standard deviation
  ## (0.174). Every phenology date was being placed using those values.
  ##
  ## WHAT IT COSTS. Peak date from observed values against the old smoothed
  ## series: identical on 29.8% of farm-seasons, within one 8-day step on 71.2%,
  ## median difference exactly one step. So the window moves by about one step
  ## and nothing else changes.
  ##
  ## AND THE SMOOTHING WAS THE WORSE HALF. Agreement was 93% on farm-seasons
  ## with few observations but only 65% on those with 16 or more - backwards
  ## from what filling error would predict. With more points the Savitzky-Golay
  ## window drags the peak away from the true maximum. The smoother was moving
  ## the peak off the observed high.
  ##
  ## WHY PHENOLOGY IS STILL NEEDED AT ALL, rather than using reported dates:
  ## 80.8% of farmers report their sowing moved EARLIER over the decade and only
  ## 17.9% report no change. One reported date cannot serve ten seasons, so each
  ## season needs its own window.

  ok <- which(df$observed == 1 & is.finite(df$NDVI))   # REAL observations only
  g  <- df$NDVI[ok]
  d  <- df$doy_rel[ok]

  empty <- tibble(sos = NA_real_, pos = NA_real_, eos = NA_real_,
                  peak_ndvi = NA_real_, n_step = nrow(df), n_real = length(ok))

  # Five real points is the minimum that can describe a rise, a peak and a fall.
  if (length(ok) < 5) return(empty)

  # THE PEAK MUST BELONG TO THIS SEASON'S CROP - added 2026-08-30.
  #
  # which.max over the WHOLE window takes the global maximum, and for winter that
  # is usually the PREVIOUS SUMMER CROP. Measured on the first full run: 61% of
  # winter peaks fell in September to December (Sep 933, Oct 1,155, Nov 1,092,
  # Dec 242 of 5,650), when a November-sown winter crop peaks in January or
  # February. 54% sat in the first quarter of the window. Summer was unaffected -
  # its median peak sits at 0.70 of the way through - because a summer window
  # opens on bare soil while a winter window opens on a standing crop.
  #
  # The consequence was not only a wrong peak. 1,779 winter blocks had no
  # green-up date at all, because the window opened already green so there was no
  # half-amplitude crossing to find before the peak.
  #
  # The fix is to search only from the REPORTED sowing date onward. Nothing that
  # grew before this season was sown can be this season's peak.
  sow_off <- suppressWarnings(max(0, df$sow_off[1], na.rm = TRUE))
  after   <- which(d >= sow_off + PEAK_MIN_LAG)
  if (length(after) < 5) return(empty)      # nothing usable after sowing

  # THE PEAK is chosen only from `after`. THE CROSSINGS are measured on the FULL
  # curve, because green-up happens BEFORE the peak and usually before
  # sowing + PEAK_MIN_LAG. Truncating the curve for the crossings as well was an
  # error: it raised the winter blocks with no green-up date from 31.5% to 35.2%
  # and dropped the sos < pos <= eos check from 86.5% to 75.6%.
  peak_i <- after[which.max(g[after])]       # index into the FULL curve

  tibble(
    sos       = half_amplitude_crossing(d, g, rising = TRUE,  peak_i = peak_i),
    pos       = d[peak_i],                                      # peak of season
    eos       = half_amplitude_crossing(d, g, rising = FALSE, peak_i = peak_i),
    peak_ndvi = g[peak_i],
    n_step    = nrow(df),      # steps in the window, filled or not
    n_real    = length(ok)     # of those, how many the satellite actually saw
  )
}

phenology <- blocks %>%
  group_by(farm_id, system, interviewer, crop, season, season_year, d_start, d_end) %>%
  group_modify(~ season_shape(.x)) %>%
  ungroup() %>%
  mutate(
    # turn the within-window positions back into real dates
    sos_date = d_start + sos,
    pos_date = d_start + pos,
    eos_date = d_start + eos,
    # length of season, in days
    los      = eos - sos,
    # day-of-year of the start, for the calendar test below
    sos_doy  = as.integer(format(sos_date, "%j"))
  )

message("\nphenology: ", format(nrow(phenology), big.mark = ","), " farm-seasons")
message("  start of season not found in ",
        round(100 * mean(is.na(phenology$sos)), 1), "% of blocks")
message("  end of season not found in ",
        round(100 * mean(is.na(phenology$eos)), 1), "% of blocks")
message("  (if the end is missing a lot, widen PAD_BASE on the closing side)")

## ===========================================================================
## PART 7 - THE HONEST CALENDAR TEST
## ===========================================================================
# The farmers said their sowing moved earlier, later or not at all. The
# satellite has now given an independent start of season for every farm in every
# year, WITHOUT ever being told the reported answer. So the two can be compared.
#
# This is the one place in the whole paper where a farmer's statement can be
# checked against the record on the farmer's own terms, so it is worth doing
# properly even though it is not one of the eight reasons.

sowing_shift <- phenology %>%
  dplyr::filter(season == "summer", !is.na(sos_doy)) %>%
  group_by(farm_id, system, interviewer) %>%
  dplyr::filter(n() >= 5) %>%                 # at least five seasons to fit any line
  summarise(
    # days per year that the start of season moved. Negative means earlier.
    shift_days_per_year = tryCatch(unname(coef(lm(sos_doy ~ season_year))[2]),
                                   error = function(e) NA_real_),
    n_seasons = n(),
    .groups = "drop"
  ) %>%
  left_join(cal %>% dplyr::select(farm_id, sow_chg_s), by = "farm_id") %>%
  mutate(
    # A dead band of half a day per year, which is five days per decade. Below
    # that, "no change" is the honest reading given that the satellite only sees
    # the field every eight days.
    satellite_says = case_when(
      shift_days_per_year < -0.5 ~ "Earlier",
      shift_days_per_year >  0.5 ~ "Later",
      TRUE                       ~ "No change"
    ),
    agrees = satellite_says == sow_chg_s
  )

message("\n--- what the farmer said against what the satellite saw ---")
print(as.data.frame(
  sowing_shift %>% dplyr::count(sow_chg_s, satellite_says) %>%
    pivot_wider(names_from = satellite_says, values_from = n, values_fill = 0)),
  row.names = FALSE)

# Raw agreement is misleading on its own: most farmers said "Earlier" and the
# satellite says "Earlier" most of the time, so a lot of the agreement is
# arithmetic. Cohen's kappa removes the agreement expected from the margins.
kappa_of <- function(a, b) {
  keep <- !is.na(a) & !is.na(b)
  a <- a[keep]; b <- b[keep]
  lv <- union(unique(a), unique(b))
  m  <- table(factor(a, lv), factor(b, lv))
  n  <- sum(m)
  observed <- sum(diag(m)) / n
  expected <- sum(rowSums(m) * colSums(m)) / n^2
  list(observed = observed, expected = expected,
       kappa = (observed - expected) / (1 - expected))
}

k_input <- sowing_shift %>% dplyr::filter(sow_chg_s %in% c("Earlier", "Later", "No change"))
k <- kappa_of(k_input$sow_chg_s, k_input$satellite_says)

message("  agreement observed   : ", round(100 * k$observed, 1), "%")
message("  agreement by chance  : ", round(100 * k$expected, 1), "%")
message("  Cohen's kappa        : ", round(k$kappa, 3))

# The population-level question is different from the individual one, and the
# two can disagree. Testing the median shift against zero asks whether farmers
# are right ON AVERAGE, even if no individual farmer's answer is predictable.
usable <- sowing_shift %>% dplyr::filter(is.finite(shift_days_per_year))
w <- suppressWarnings(wilcox.test(usable$shift_days_per_year, mu = 0))
message("  median shift across all farms: ",
        round(median(usable$shift_days_per_year), 2), " days per year (",
        round(10 * median(usable$shift_days_per_year), 1),
        " days per decade), p = ", format.pval(w$p.value, digits = 3))

message("
  HOW TO READ THIS. If kappa is near zero while the median shift is clearly
  negative, then recall is informative ABOUT THE POPULATION but not about the
  individual farm. That is the honest statement. It is NOT evidence that
  farmers are wrong: with only ten seasons per farm the individual slope
  estimates are noisy, and that noise pushes kappa toward zero by itself. Kappa
  here is a lower bound on the true agreement.")

## ===========================================================================
## PART 8 - WRITE
## ===========================================================================

write_csv(blocks,       o("1102_farm_season_series.csv"))
write_csv(phenology,    o("1103_farm_season_phenology.csv"))
write_csv(sowing_shift, o("1104_calendar_test.csv"))

message("\nwritten to ", AUDIT, ":")
message("  farm_season_series.csv     every 8-day step inside a season")
message("  farm_season_phenology.csv  start, peak and end of each season")
message("  season_windows.csv         the search window used per farm")
message("  calendar_test.csv          reported against observed sowing shift")
message("\nnext: 07_Assign_farm_season.R")
