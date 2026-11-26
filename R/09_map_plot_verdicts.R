###############################################################################
#                                                                             #
#  28.Figure_5_hydroclimatic.R                                               #
#                                                                             #
#  Merged paper - Marwan Ali, University of Cologne                          #
#                                                                             #
#  Figure 5: the farm-level audit of the four HYDROCLIMATIC reasons.          #
#  ONE VERDICT PER CITING FARM, in that farm's own place and its own season.  #
#                                                                             #
#  Two panels per reason: a map, and the cited/not-cited distribution.         #
#                                                                             #
###############################################################################
#
# READS   02.Outputs/2105_LEDGER_objective_1.csv    1,512 x 126
#         FARM_SHP from 00.paths.R, Farms_starter_squares_ESS.shp  the farm polygons
#
# WRITES  (FIGS = 04. Maps and Figures, set in 00.paths.R)
#         Figure_5_hydroclimatic.png    600 dpi
#         Figure_5_hydroclimatic.tiff   600 dpi, LZW
#         Figure_5_verdict_counts.csv   the numbers shown
#         Figure_5_farm_verdicts.gpkg   polygons + verdicts
#
# ===========================================================================
#  WHAT THIS FIGURE IS - Marwan, 2026-08-23
# ===========================================================================
#   "we test farmer claim ... that means the verdict has a location, space,
#    and time window. for each farm we have either cited a reason, in specific
#    season with specific sowing and harvesting dates. this is the main core
#    of this analysis."
#
#   So the unit drawn is A CLAIM, not a farm and not a pixel:
#
#       one farmer  +  one reason he cited  +  his own field
#       +  his own audit season  +  his own sowing and harvest dates
#
#   ONLY THE FARMS THAT CITED THE REASON GET A VERDICT. A farm whose owner
#   never named flooding made no claim about flooding, so there is nothing to
#   audit on it. Non-citers are drawn as pale grey dots and nothing more - but
#   they must be drawn, because without them panel (b) reads as though eastern
#   Sudan has no farms, when what it has is no farmers who cited heat.
#
# ===========================================================================
#  THE TWO ENCODINGS ON THE MAP - Marwan asked for these to be combined
# ===========================================================================
#   SHAPE is the verdict.  COLOUR is how strongly the evidence runs.
#
#     filled circle   supported - the farm's own trend runs the way its owner
#                     described. Its SHADE is the size of that trend, so a
#                     reader sees not just that the farm agrees but by how much.
#     cross (X)       not supported - the trend runs the other way.
#     open circle     not tested - no indicator inside that farm's window.
#     pale grey dot   did not cite this reason. No claim, so no verdict.
#
#   Shape carries the verdict rather than colour because a verdict is a
#   category and a trend is a quantity, and mixing the two into one colour
#   scale was what made the first draft of this figure unreadable.
#
#   The cross is a single fixed vermillion and carries NO magnitude. A cross
#   cannot be filled, so shading it would mean colouring its strokes, and pale
#   strokes vanish on white at 600 dpi. "How strongly does this farm's record
#   contradict its owner?" is also the less interesting question - the count of
#   crosses is what matters, and a fixed colour makes them countable.
#
# ===========================================================================
#  SUPERSEDED 2026-11-18 FOR PANELS (b) AND (d): they now draw the LEVEL SHIFT
#  (see PANELS). The text below describes the slope, still used for (a) and (c).
#  THE VERDICT IS THE TREND, AND IT IS THE SAME TEST IN ALL FOUR PANELS
# ===========================================================================
#   Theil-Sen slope over the farm's own ten recall years. The slope is first
#   multiplied by `flip` so that a POSITIVE oriented slope always means "moved
#   the way the farmer described", whichever reason it is: for water that means
#   a FALLING SWDI, for the other three a RISING indicator. After that one
#   multiplication nothing else in the script has to remember the direction.
#
#   Expected, and worth checking on every re-run:
#
#     reason        citers  tested  supported          not supported  untested
#     water            954     954    510 (53.5%)         444             0
#     temperature      276     276    215 (77.9%)          61             0
#     floods           223     213    131 (61.5%)          82            10
#     dust              76      76     76 (100%)            0             0
#
#   Floods loses 10 citing farms to "not tested": they are winter farms and
#   script 08 sets SUMMER_ONLY <- c("reason_04"). Section 5f is explicit that
#   those ten are UNTESTED, not refuted, so they are drawn as open circles and
#   counted separately rather than dropped and quietly forgotten.
#
#   ONLY 4 TO 11 PER CENT OF CITING FARMS REACH p < 0.05 ON MANN-KENDALL, and
#   that is not shown on the map. Ten annual values cannot resolve a farm-level
#   trend - sections 5g and 5i prove it on data where the effect is certain
#   (the same temperature series gives p = 0.728 over ten years and p = 0.0001
#   over forty). Drawing per-farm significance would therefore paint a figure
#   that looks like a failure and is not one. The counts go in the caption
#   instead, with that explanation attached.
#
# ===========================================================================
#  THE LOWER PANEL, AND THE ONE PLACE IT CONTRADICTS THE PAPER
# ===========================================================================
#   The same oriented trend, split by whether the farmer cited the reason. This
#   is the group comparison the paper reports in Table 1, and it belongs under
#   the map because the map alone cannot show whether the citing farms differ
#   from everyone else.
#
#   [2026-11-18: no longer applies; panel (b) draws the level shift.]
#   PANEL (b) COMES OUT NEGATIVE AND MUST CARRY A WARNING. Temperature's
#   pooled rank-biserial is -0.241 at p = 3e-10: the citing farmers' land
#   warmed LESS than everyone else's (median slope +0.571 against +0.833 heat
#   days per year). Read bare, that says the heat citers were wrong - and the
#   paper's verdict is CORROBORATED.
#
#   It is the composition artefact of section 5e. The heat citers are 42%
#   winter and 75% irrigated farms; hold season and system fixed and the
#   contrast disappears (+1.9 pp, p = 0.72). The verdict rests on the level
#   shift, where 100% of farms in both seasons shifted upward, and on the
#   system-level ordering, where citation tracks the LEVEL of exposure exactly
#   (rho +1.00).
#
#   So panel (b) prints that warning on its own face. A figure that silently
#   contradicts its own paper is worse than a figure with an awkward note on it.
#
# ===========================================================================
#  COLOUR
# ===========================================================================
#   YlGnBu for the supported circles - ColorBrewer, colour-blind-safe, and it
#   runs pale to dark so the strongest evidence is the most visible mark on the
#   page. Vermillion #D55E00 for the crosses, from Okabe & Ito (2008); it is
#   the hue most reliably separable from the YlGnBu ramp under both
#   deuteranopia and protanopia.
#
#   The fill scale starts at zero, because zero is where support begins, and is
#   clipped at the 98th percentile so a handful of extreme farms cannot flatten
#   the shading for the rest. The clipping is a presentation choice and is
#   stated in the caption.
###############################################################################

suppressPackageStartupMessages({
  library(dplyr)      # data manipulation verbs
  library(tibble)     # tibble() and tribble(); loaded explicitly rather than
                      # relying on dplyr re-exporting them
  library(readr)      # fast csv reading
  library(ggplot2)    # the plots
  library(sf)         # farm geometry and map coordinate handling
  library(patchwork)  # map + distribution, and the four units into a grid
  library(scales)     # squish(), for clipping the fill scale without dropping data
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

# FIGS is the top-level "03.Figures and maps" folder. Defined here with a
# fallback rather than assumed, because a copy of 00_paths.R one version behind
# would otherwise stop this script with "object 'FIGS' not found".
if (!exists("FIGS")) FIGS <- file.path(ROOT, "03.Figures and maps")
dir.create(FIGS, showWarnings = FALSE, recursive = TRUE)
message("figures -> ", FIGS)

# The four hydroclimatic reasons, in the order they are laid out - which is
# descending citation, the same order Paper 1 uses.
#
#   supports_low  TRUE  -> the farmer's claim is a FALLING indicator (water)
#                 FALSE -> the farmer's claim is a RISING indicator
#   unit          axis label for the lower panel, in the indicator's own units
#   pt            point size on the map; 954 citers need smaller marks than 76
#
# NO EXPLANATORY SENTENCES ON ANY PANEL - Marwan, 2026-08-24.
#
# Panel (b) previously carried a two-line note under its box plot, because
# temperature's contrast is negative in Traditional (-0.298) and Irrigated
# (-0.142) and reads against the paper's own verdict. That note is now REMOVED
# FROM THE FIGURE and belongs in the Results text and the caption instead.
#
# The substance still has to be written somewhere, so it is recorded here:
# heat citers are 42% winter and 75% irrigated farms, and holding season AND
# system fixed together gives +1.9 pp at p = 0.72 (section 5e). Stratifying by
# system alone - which is what this figure shows - does NOT remove it. The
# verdict rests on the level shift and on the system-level ordering of the
# LEVEL, not on this contrast.
#
# Full reason names, exactly as Paper 1 words them. No RXX codes anywhere.
# THE MEASURE PER PANEL, 2026-11-18. Panels (b) and (d) now draw the LEVEL SHIFT,
# not the ten-year slope: the verdicts for temperature and dust in Table 3 rest on
# the level shift (days above the farm's own 95th percentile, recall decade 2013
# to 2022 against 1983 to 2012, inside its own growing window; script 15, 1501),
# and a ten-year slope has no power for them (section 5g). Drawing the slope made
# panel (b) contradict Table 3: rank-biserial -0.241 and "not supported" crosses
# on a reason where 100% of farms shifted upward. Water and floods keep the slope.
PANELS <- tribble(
  ~key,   ~letter, ~title,                                     ~reason,     ~supports_low, ~measure, ~unit,                                              ~pt,
  "water",  "a",   "Decline of rainfall and irrigation water", "reason_01", TRUE,          "slope",  "SWDI trend (units per year)",                      0.55,
  "temp",   "b",   "Increasing temperature",                   "reason_02", FALSE,         "shift",  "Extra extreme heat days, 2013 to 2022 against 1983 to 2012", 0.95,
  "flood",  "c",   "Increasing flood events",                  "reason_04", FALSE,         "slope",  "MNDWI trend (units per year)",                     1.00,
  "dust",   "d",   "Increasing dust storms",                   "reason_03", FALSE,         "shift",  "Extra extreme wind days, 2013 to 2022 against 1983 to 2012", 1.70
) %>%
  # -1 when a LOW value is the direction the farmer described, +1 when a HIGH
  # one is. Applied once, to the slope, before its sign is ever read.
  mutate(flip = ifelse(supports_low, -1, 1))

# ---------------------------------------------------------------------------
# THE FARMING SYSTEMS AND PAPER 1'S COLOURS FOR THEM
# ---------------------------------------------------------------------------
# These three hex codes are Paper 1's, and they were SAMPLED FROM THE PUBLISHED
# FIGURE rather than guessed: the legend swatches of Figure 2 in Paper_1.pdf,
# rendered at 400 dpi and read pixel by pixel. Roughly a thousand pixels of
# each, so there is no ambiguity.
#
#   Traditional  #440154   the dark end of viridis
#   Mechanized   #277F8E   the middle of viridis
#   Irrigated    #D55E00   Okabe & Ito vermillion
#
# It is a mixed palette - two viridis and one Okabe-Ito - but matching Paper 1
# exactly matters more than tidiness, because the two papers share a reader.
# All three are colour-blind-safe and well separated from each other.
#
# The order is Traditional, Mechanized, Irrigated, which is Paper 1's order and
# also runs from least to most water control.
SYSTEMS    <- c("Traditional", "Mechanized", "Irrigated")
SYS_COLOUR <- c(Traditional = "#440154",
                Mechanized  = "#277F8E",
                Irrigated   = "#D55E00")

# Cited farms get the solid system colour; farms that did not cite get the same
# colour at 30% opacity. One hue per system, two weights per claim - so a
# reader separates the systems first and the claim second.
GRP        <- c("did not cite", "cited")
GRP_ALPHA  <- c(`did not cite` = 0.30, cited = 1.00)

# TWO THRESHOLDS, BECAUSE "big enough to draw" AND "big enough to test" ARE
# DIFFERENT QUESTIONS.
#
# MIN_N_BOX - the fewest observations that may be drawn as a box. Nine is
# enough for five order statistics; two is not, and a "box" from two numbers is
# just the two numbers with a quartile story drawn round them. Below this the
# raw observations are plotted instead. One cell is affected:
#
#   temperature, Mechanized   2 citing farms   (slopes 0.667 and 1.143)
#
# MIN_N_TEST - the fewest observations that may carry a printed rank-biserial
# and p. Higher, because a drawable box is not a testable one. Both Mechanized
# cells fall below their OWN minimum detectable effect:
#
#   dust,        Mechanized   n = 9/329    rb +0.085,  MDE 0.547
#   temperature, Mechanized   n = 2/336    rb -0.034,  MDE 1.148
#
# Printing "rb +0.085, p = 0.660" beside the dust box would read as a null.
# It is not a null - it is a test that cannot see anything smaller than 0.55
# (section 5j: "underpowered" and "clean null" are different words). So those
# cells are drawn and left unlabelled, and the caption says why.
MIN_N_BOX  <- 5
MIN_N_TEST <- 10

# The four classes a farm can fall into, their shapes and their outline
# colours. Declared once, as a factor level order, so the map, the legend and
# the drawing order cannot drift apart.
#
# DRAWING ORDER IS THE FACTOR ORDER REVERSED: the data is sorted so that the
# pale background dots are written first and the supported circles last,
# otherwise 1,512 grey dots would be painted over the 76 marks that matter.
# SHORT LABELS ONLY. What "supported" means is a methods statement and belongs
# in section 3.4 and the caption, not on the figure - Marwan, 2026-08-23.
#
# "Not tested" is qualified with the panel it appears in, because it appears in
# ONLY ONE. Ten winter farms cited flooding and have no summer indicator; water,
# temperature and dust have none at all. An unqualified key in a shared legend
# would send a reader hunting for open circles in three panels that have none.
# The fourth label is "Not citing farm", not "Did not cite": the box legend
# beside it already says "Did not cite" for the pale boxes, and two keys with
# the same words for two different marks confused the reader - Marwan,
# 2026-11-18.
CLASSES <- c("Supported", "Not supported", "Not tested (panel c only)",
             "Not citing farm")

C_SHAPE  <- c(21, 4, 1, 16)                    # filled circle, X, open circle, dot
C_COLOUR <- c("grey25", "#D55E00", "grey35", "grey84")   # outline / stroke colour
# "Not tested" is drawn LARGER than the marks it sits among, and in a darker
# grey. Ten open circles among 213 filled ones are invisible at 600 dpi unless
# they are given some weight, and a class named in the legend has to be findable
# in the panel.
C_SIZE   <- c(1.00, 1.00, 1.55, 0.42)          # size multiplier, relative to pan$pt

names(C_SHAPE) <- names(C_COLOUR) <- names(C_SIZE) <- CLASSES

## ===========================================================================
## PART 1 - READ THE LEDGER
## ===========================================================================

# The ledger is the single source for every value in this figure: one row per
# farm, carrying the citation flags, the slopes, the Mann-Kendall p values and
# the audit season.
led <- read_csv(o("2105_LEDGER_objective_1.csv"),
                show_col_types = FALSE, guess_max = 5000)

# Stop early rather than plot a wrong figure quietly.
need <- c("farm_id", "gps_lon", "gps_lat", "audit_season",
          PANELS$reason,
          paste0(PANELS$reason, "_slope"),
          paste0(PANELS$reason, "_p"))
miss <- setdiff(need, names(led))
if (length(miss) > 0)
  stop("LEDGER_objective_1.csv is missing: ", paste(miss, collapse = ", "))
if (nrow(led) != 1512)
  stop("expected 1,512 farms in the ledger, found ", nrow(led))

# The per-farm level shift for temperature and dust (script 15). One row per
# farm per reason; shift_days > 0 means more extreme days in the recall decade,
# which is the direction the farmer described.
shf <- read_csv(o("1501_farm_level_shift.csv"), show_col_types = FALSE) %>%
  dplyr::filter(reason %in% c("reason_02", "reason_03")) %>%
  dplyr::select(farm_id, reason, shift_days) %>%
  tidyr::pivot_wider(names_from = reason, values_from = shift_days,
                     names_glue = "{reason}_shift")
stopifnot(nrow(shf) == 1512)                                          # every farm has a shift
led <- led %>% left_join(shf, by = "farm_id")

# The plotting window, shared by all four panels so they can be compared, and
# padded slightly so no farm sits on the frame.
# unname() because st_bbox returns a NAMED vector and those names travel into
# coord_sf and annotate(), where they surface as stray labels.
bb   <- st_bbox(st_as_sf(led, coords = c("gps_lon", "gps_lat"), crs = 4326))
XLIM <- unname(c(bb["xmin"] - 0.12, bb["xmax"] + 0.12))
YLIM <- unname(c(bb["ymin"] - 0.12, bb["ymax"] + 0.12))

# DECLINERS ONLY - Marwan, 2026-11-18. The 145 farmers who perceived no decline
# have no reasons (the survey form skips that section after a "no"), so they cannot count as "did not cite". They
# are dropped here, AFTER the map extent is set from all 1,512 farms, so the
# maps keep the same frame. Script 20 makes the same cut, so Figure 5, Table 3
# and the text all compare citing with non-citing decliners.
led <- led %>% dplyr::filter(decline == 1)                # the 1,367 decliners
if (nrow(led) != 1367)
  stop("expected 1,367 decliners, found ", nrow(led))

# Whole degrees inside the extent, which is 32.4-36.5 E and 12.6-15.4 N.
MAP_X <- 33:36
MAP_Y <- 13:15

# One minor tick between each pair of majors: the midpoints, with any major
# removed so nothing is drawn twice.
midpoints <- function(major) {
  m <- sort(unique(major))
  setdiff((head(m, -1) + tail(m, -1)) / 2, m)
}

# Minor tick MARKS need ggplot2 >= 3.5.0. On an older version the minor breaks
# degrade to nothing rather than failing, because their gridlines are off.
HAS_MINOR_TICKS <- utils::packageVersion("ggplot2") >= "3.5.0"
AX <- if (HAS_MINOR_TICKS) guide_axis(minor.ticks = TRUE) else waiver()
if (!HAS_MINOR_TICKS)
  message("note: ggplot2 < 3.5.0, minor tick marks unavailable")

## ===========================================================================
## PART 2 - THE ORIENTED TREND AND THE VERDICT, ONE PER FARM PER REASON
## ===========================================================================

# For one reason, return every farm with two new columns:
#
#   ov     the ORIENTED trend. Positive always means "moved as the farmer
#          described", for every reason, because flip has been applied.
#   class  which of the four CLASSES this farm falls into.
#
# All 1,512 farms are returned, not just the citers, because the lower panel
# needs the non-citers and the map needs them as background.
classify <- function(reason, flip, measure) {

  led %>%
    mutate(
      ov    = if (measure == "shift") .data[[paste0(reason, "_shift")]]   # level shift, days
              else .data[[paste0(reason, "_slope")]] * flip,              # oriented slope
      pval  = .data[[paste0(reason, "_p")]],              # Mann-Kendall p
      cited = .data[[reason]] == 1,
      class = case_when(
        !cited        ~ CLASSES[4],   # made no claim about this reason
        is.na(ov)     ~ CLASSES[3],   # claimed it, but no indicator in its window
        ov > 0        ~ CLASSES[1],   # claimed it, and its own record agrees
        TRUE          ~ CLASSES[2]    # claimed it, and its own record does not
      ),
      class = factor(class, levels = CLASSES)
    )
}

# Build the four sets once. The map, the lower panel and the counts all read
# from the same object, so they cannot disagree with each other.
SETS <- lapply(seq_len(nrow(PANELS)),
               function(i) classify(PANELS$reason[i], PANELS$flip[i], PANELS$measure[i]))
names(SETS) <- PANELS$key

## ===========================================================================
## PART 3 - THE NUMBERS PRINTED ON THE FIGURE
## ===========================================================================
## Computed here, once, written to a csv, and read back by the panel builder.
## Nothing on the figure is typed by hand, so the figure and the Results text
## cannot drift apart.

# Signed rank-biserial from a Mann-Whitney test on the ORIENTED trend, so that
# positive always means "the citing farmers' land moved as they described".
#
# R reports W = the number of (citer, non-citer) pairs in which the citer is
# larger. Dividing by n1*n2 gives that probability; 2p - 1 rescales to -1..+1.
rank_biserial <- function(ov, cited) {
  a <- ov[cited  & !is.na(ov)]                   # citing farms with an indicator
  b <- ov[!cited & !is.na(ov)]                   # everyone else
  n1 <- length(a); n2 <- length(b)

  # The minimum detectable effect at these sample sizes: the smallest
  # rank-biserial this comparison could have found at 80% power, two-sided.
  # Section 5j - a non-result is only worth reporting if the test had the power
  # to find something, so the MDE travels with every rb in this project.
  mde <- if (n1 > 0 && n2 > 0)
    2.80 * 2 * sqrt((n1 + n2 + 1) / (12 * n1 * n2)) else NA_real_

  # THE TEST IS COMPUTED WHENEVER IT CAN BE, AND SEPARATELY JUDGED PRINTABLE.
  # Two observations still give a Mann-Whitney statistic; what they do not give
  # is a number worth putting on a page. Computing it anyway means the csv
  # keeps the value - so the figure and the record do not disagree about what
  # was found - while `testable` decides what the figure prints.
  if (n1 < 2 || n2 < 2)
    return(list(rb = NA_real_, p = NA_real_, n1 = n1, n2 = n2,
                mde = mde, testable = FALSE))

  # exact = FALSE because these indicators contain ties, and the exact test
  # refuses to run when there are ties.
  w <- suppressWarnings(wilcox.test(a, b, exact = FALSE))
  list(rb = as.numeric(2 * w$statistic / (n1 * n2) - 1),
       p  = w$p.value, n1 = n1, n2 = n2, mde = mde,
       testable = n1 >= MIN_N_TEST && n2 >= MIN_N_TEST)
}

# The same test run WITHIN each farming system. This is the stratified version
# the project insists on - a pooled contrast is assumed to be a composition
# artefact until it survives stratification - and it is what the lower panels
# now show, six boxes rather than two.
#
# Two cells cannot be tested at all and must say so rather than showing a box
# built from nothing: temperature has 2 Mechanized citers and dust has 9,
# because those farmers almost never cite either reason.
sys_stats <- bind_rows(lapply(seq_len(nrow(PANELS)), function(i) {
  d <- SETS[[i]]
  bind_rows(lapply(SYSTEMS, function(s) {
    dd <- d %>% dplyr::filter(system == s)
    r  <- rank_biserial(dd$ov, dd$cited)
    tibble(key = PANELS$key[i], system = s,
           n_cite = r$n1, n_non = r$n2, rb = r$rb, p = r$p,
           # Kept in the csv even where the figure prints nothing, so the two
           # can never disagree about what the test actually returned.
           mde = r$mde, testable = r$testable,
           # The line printed at the RIGHT of each system's pair of boxes. The
           # sample sizes are not in it - they are printed beside their own box
           # on the left, so each n sits with the box it describes.
           #
           # EMPTY, NOT "too few to test", when the cell cannot be tested. The
           # words belong in the caption (Marwan, 2026-08-24); a phrase printed
           # inside the panel is a sentence of Results.
           #
           # p to three decimals throughout, so every p on the figure has the
           # same precision. signif() gave 0.0536 next to 0.123, which reads as
           # though the first were measured more finely than the second.
           label = if (!r$testable || is.na(r$rb))
             ""
           else
             # A TRUE MINUS SIGN (U+2212), not the hyphen sprintf prints for a
             # negative number - Marwan, 2026-11-18. So the sign is written by
             # hand and the absolute value printed after it.
             sprintf("rb %s%.3f   p %s",
                     ifelse(r$rb >= 0, "+", "−"), abs(r$rb),
                     ifelse(r$p < 0.01, "< 0.01", sprintf("= %.2f", r$p))))
  }))
}))

write_csv(sys_stats, file.path(FIGS, "Figure_5_system_statistics.csv"))

message("\ncited against not cited, within each farming system")
sys_stats %>%
  mutate(rb = round(rb, 3), p = round(p, 3), mde = round(mde, 3)) %>%
  dplyr::select(key, system, n_cite, n_non, rb, p, mde, testable) %>%
  as.data.frame() %>% print(row.names = FALSE)

# The two cells the figure draws but does not label. Printed so a re-run has to
# look at them rather than take them on trust: both sit BELOW their own MDE,
# which is why no rb is put on the page beside them.
sys_stats %>%
  dplyr::filter(!testable) %>%
  transmute(key, system, n_cite, n_non,
            rb = round(rb, 3), p = round(p, 3), mde = round(mde, 3),
            note = ifelse(abs(rb) < mde, "effect below its own MDE", "")) %>%
  as.data.frame() %>%
  { if (nrow(.) > 0) { message("\nnot labelled on the figure:"); print(., row.names = FALSE) } }

counts <- bind_rows(lapply(seq_len(nrow(PANELS)), function(i) {

  d <- SETS[[i]]
  r <- rank_biserial(d$ov, d$cited)

  tibble(
    key      = PANELS$key[i],
    reason   = PANELS$reason[i],
    title    = PANELS$title[i],
    citers   = sum(d$cited),                                  # farms that claimed it
    supported     = sum(d$class == CLASSES[1]),
    not_supported = sum(d$class == CLASSES[2]),
    untested      = sum(d$class == CLASSES[3]),
    # Farms that made a claim AND have an indicator to test it against.
    tested   = sum(d$class %in% CLASSES[1:2]),
    # How many of the supported ones also reach Mann-Kendall significance.
    # Reported in the caption, not drawn - see the header.
    sig      = sum(d$class == CLASSES[1] & d$pval < 0.05, na.rm = TRUE),
    n_summer = sum(d$cited & d$audit_season == "summer"),
    n_winter = sum(d$cited & d$audit_season == "winter"),
    rb = r$rb, p = r$p, n_cite = r$n1, n_non = r$n2
  ) %>%
    mutate(pct_supported = 100 * supported / tested)
}))

write_csv(counts, file.path(FIGS, "Figure_5_verdict_counts.csv"))

message("\nverdicts, citing farms only")
counts %>%
  dplyr::select(key, citers, tested, supported, not_supported, untested, sig,
         pct_supported, rb, p) %>%
  mutate(pct_supported = round(pct_supported, 1), rb = round(rb, 3),
         p = signif(p, 3)) %>%
  as.data.frame() %>% print(row.names = FALSE)

## ===========================================================================
## PART 4 - PANEL BUILDER
## ===========================================================================

# Shared themes. Small type, because four maps and four strips share 190 mm.
th_map <- theme_minimal(base_size = 7) +
  theme(
    panel.grid    = element_line(colour = "grey93", linewidth = 0.18),
    # A black frame, matching the box-plot panels below rather than the pale
    # grey the maps carried before.
    panel.border  = element_rect(colour = "black", fill = NA, linewidth = 0.85),
    axis.text     = element_text(size = 5.6, face = "bold", colour = "#3A3A38"),
    # Ticks on both axes, majors full length and minors 45% of that, matching
    # Figures 3 and 5.
    axis.ticks              = element_line(colour = "#3A3A38", linewidth = 0.5),
    axis.ticks.length       = unit(2.6, "pt"),
    axis.minor.ticks.length = rel(0.45),
    plot.title    = element_text(size = 7.8, face = "bold", hjust = 0,
                                 margin = margin(b = 1)),
    plot.subtitle = element_text(size = 6.0, colour = "grey30",
                                 margin = margin(b = 2)),
    legend.title  = element_text(size = 5.4, colour = "grey25"),
    legend.text   = element_text(size = 5.0, colour = "grey25"),
    legend.key.width  = unit(0.055, "in"),
    legend.key.height = unit(0.30, "in"),
    legend.margin = margin(l = -2),
    plot.margin   = margin(2, 2, 0, 2)
  )

th_low <- theme_minimal(base_size = 7) +
  theme(
    # A THICK BLACK FRAME round the plotting area (Marwan). theme_minimal draws
    # no border at all, which left the six boxes floating on the page with
    # nothing to say where the panel ended.
    panel.border       = element_rect(colour = "black", fill = NA,
                                      linewidth = 0.85),
    panel.grid.major.y = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.x = element_line(colour = "grey93", linewidth = 0.18),
    # STANDING RULE, Marwan 2026-11-18: ticks, coordinates and axis labels are
    # ALWAYS bold. So both axis texts and the title are bold, and the x axis
    # gets visible tick marks (theme_minimal draws none), matching the maps.
    axis.text.y  = element_text(size = 5.8, colour = "grey15", face = "bold"),
    axis.text.x  = element_text(size = 5.6, colour = "#3A3A38", face = "bold"),
    axis.title.x = element_text(size = 6.0, face = "bold"),
    axis.ticks.x       = element_line(colour = "#3A3A38", linewidth = 0.5),
    axis.ticks.length.x = unit(2.6, "pt"),
    plot.caption = element_text(size = 5.1, hjust = 0, colour = "grey30",
                                margin = margin(t = 1)),
    plot.margin  = margin(0, 2, 2, 2)
  )

## ---------------------------------------------------------------------------
## HOW TALL THE MAP ROW HAS TO BE - COMPUTED, NOT GUESSED
## ---------------------------------------------------------------------------
## coord_sf FIXES the panel's aspect ratio. If the row patchwork gives the map
## is taller than the map needs, ggplot centres the map inside it and leaves a
## white band under the title - which reads as though the title belongs to the
## panel above rather than the map below.
##
## This was "fixed" twice by lowering the ratio by eye, from 4 to 3.15, and it
## was still letterboxing by about 10 mm. So it is now solved arithmetically.
##
##   one degree of latitude  = 110.57 km
##   one degree of longitude = 111.32 km x cos(latitude)
##
## so the panel's height/width is fixed at
##   (dlat x 110.57) / (dlon x 111.32 x cos(phi)) = 0.680 on this extent.
MAP_ASPECT <- (diff(YLIM) * 110.57) /
              (diff(XLIM) * 111.32 * cos(mean(YLIM) * pi / 180))

## The figure, in millimetres. Declared here because the row ratio depends on
## them; PART 5 converts to inches for ggsave.
W_MM <- 190
H_MM <- 200

## Width actually left for a map panel: half the figure, less the y-axis text,
## the plot margins and the colour bar. Measured off the rendered figure rather
## than derived - it is the one number here that is an estimate.
PANEL_W  <- W_MM / 2 - 25
## Vertical space the title and the x-axis text take, on top of the panel.
ROW_EXTRA <- 7

## Two unit rows plus the 0.055 legend strip share the figure height.
UNIT_H   <- H_MM / 2.055
MAP_NEED <- MAP_ASPECT * PANEL_W + ROW_EXTRA

## Solve r / (r + LOW_H) * UNIT_H = MAP_NEED for r.
LOW_H     <- 2.05
MAP_H     <- LOW_H * MAP_NEED / (UNIT_H - MAP_NEED)

message(sprintf(
  "map aspect %.3f | panel %.0f x %.0f mm | map row needs %.1f of %.1f mm -> heights c(%.2f, %.2f)",
  MAP_ASPECT, PANEL_W, MAP_ASPECT * PANEL_W, MAP_NEED, UNIT_H, MAP_H, LOW_H))

if (MAP_H < 1.5 || MAP_H > 6)
  stop("computed map row ratio ", round(MAP_H, 2), " is implausible - ",
       "check W_MM, H_MM and the extent")

# One scale bar length for every panel. At latitude 14.1 degrees one degree of
# longitude is 111.32 * cos(14.1) = 107.98 km, so 100 km spans 0.926 degrees.
KM100 <- 100 / (111.32 * cos(14.1 * pi / 180))

make_panel <- function(i) {

  # CALLED `pan`, NOT `p`. THIS IS NOT A STYLE CHOICE.
  #
  # `sys_stats` has a column called `p` - the p value. Inside filter(), dplyr
  # resolves bare names against the DATA before the calling environment, so
  # `filter(key == pan$key)` found the numeric p-value column instead of this
  # local variable and failed with "$ operator is invalid for atomic vectors".
  #
  # It is the same trap as the n() collision recorded in 00_paths.R: a short
  # local name that happens to match a column. Had the column been a list
  # rather than a numeric vector it would have failed SILENTLY.
  #
  # Never name a local variable in this script after a column of `led`,
  # `sys_stats` or `counts`: p, rb, key, system, label, n, ok, class, ov.
  pan <- PANELS[i, ]
  d   <- SETS[[i]]

  # SORTED SO THE BACKGROUND IS DRAWN FIRST. geom_sf draws in row order, so
  # without this the 1,512 pale dots would be painted on top of the 76 marks
  # that carry the result. Descending factor level puts "Did not cite" first
  # and "Supported" last.
  d_sf <- d %>%
    st_as_sf(coords = c("gps_lon", "gps_lat"), crs = 4326, remove = FALSE) %>%
    arrange(desc(class))

  # The fill scale runs from zero - where support begins - to the 98th
  # percentile of the supported farms, so a few extreme farms cannot flatten
  # the shading for everyone else.
  hi <- quantile(d$ov[d$class == CLASSES[1]], 0.98, na.rm = TRUE)

  # ---- the map -----------------------------------------------------------
  # ONE geom, four classes. Shape and outline colour come from `class`; fill
  # comes from the oriented trend and is only visible on shape 21, which is the
  # only fillable shape of the four. That is deliberate: the crosses carry no
  # magnitude, for the reason given in the header.
  # stroke is set as a CONSTANT, not mapped. `stroke` is a valid point
  # aesthetic but has no built-in discrete scale, so mapping it would need
  # scale_discrete_manual("stroke", ...) - which works but is exotic enough to
  # be a real risk on a different ggplot2 version. One weight suits all four
  # marks well enough.
  g_map <- ggplot(d_sf) +
    geom_sf(aes(shape = class, colour = class, fill = ov, size = class),
            stroke = 0.30) +
    scale_shape_manual(values = C_SHAPE,  drop = FALSE, guide = "none") +
    scale_colour_manual(values = C_COLOUR, drop = FALSE, guide = "none") +
    scale_size_manual(values = C_SIZE * pan$pt, drop = FALSE, guide = "none") +
    scale_fill_distiller(
      palette = "YlGnBu",
      # direction = 1 IS SET ON PURPOSE. scale_fill_distiller() defaults to
      # direction = -1, the OPPOSITE of scale_fill_brewer(). Leaving it out
      # silently reverses the ramp, so the weakest evidence would be the
      # darkest mark on the page.
      direction = 1,
      limits = c(0, as.numeric(hi)),
      oob = scales::squish,                    # clip, do not drop
      na.value = "transparent",                # crosses and dots have no fill
      # The bar is titled by what it measures. For the two level-shift panels
      # the value is extra extreme days, not a trend - Marwan, 2026-11-18.
      name = if (pan$measure == "shift") "extra\ndays" else "strength\nof support",
      guide = guide_colourbar(ticks.colour = "grey30",
                              frame.colour = "grey60")) +
    # THE ONLY GUIDE ON A MAP IS ITS OWN COLOUR BAR. Each panel's bar is in its
    # own units - SWDI per year against days per year - so the four cannot be
    # merged and each must stay beside the map it belongs to.
    #
    # The shape legend is therefore NOT a ggplot guide at all. It is drawn once,
    # by hand, as its own small plot at the foot of the figure (see PART 5).
    # patchwork's guides = "collect" would have pulled the four colour bars down
    # there too and stacked them, which is why it is not used here.
    # Explicit graticule breaks, with ONE MINOR TICK between each pair. Left to
    # itself coord_sf picks its own breaks per panel; naming them keeps all four
    # maps on the same graticule, which is the point of sharing an extent.
    scale_x_continuous(breaks = MAP_X, minor_breaks = midpoints(MAP_X),
                       guide = AX) +
    scale_y_continuous(breaks = MAP_Y, minor_breaks = midpoints(MAP_Y),
                       guide = AX) +
    coord_sf(xlim = XLIM, ylim = YLIM, expand = FALSE) +
    # SCALE BAR AND NORTH ARROW, both drawn by hand so the script needs no
    # extra package, and both on panel (a) only - all four maps share one
    # extent, so repeating them three times is clutter.
    #
    # The bar is a THICK BLACK line (Marwan): at 600 dpi a 0.7 pt grey rule
    # reproduces as a faint hairline, which is not a scale bar.
    {if (pan$key == "water")
      list(annotate("segment", x = XLIM[1] + 0.16, xend = XLIM[1] + 0.16 + KM100,
                    y = YLIM[1] + 0.16, yend = YLIM[1] + 0.16,
                    linewidth = 1.4, colour = "black", lineend = "butt"),
           annotate("text", x = XLIM[1] + 0.16 + KM100 / 2, y = YLIM[1] + 0.32,
                    label = "100 km", size = 1.9, colour = "black"),
           # North arrow, top right. A plain shaft and head with an N above it -
           # a compass rose would be decoration at this size.
           annotate("segment", x = XLIM[2] - 0.22, xend = XLIM[2] - 0.22,
                    y = YLIM[2] - 0.52, yend = YLIM[2] - 0.20,
                    linewidth = 0.75, colour = "black",
                    arrow = arrow(length = unit(0.045, "in"), type = "closed")),
           annotate("text", x = XLIM[2] - 0.22, y = YLIM[2] - 0.11,
                    label = "N", size = 2.2, fontface = "bold", colour = "black"))} +
    # NO SUBTITLE. "954 farms cited it, 53.5% of them were supported" is a
    # sentence of Results and belongs in the text, not on the panel - Marwan,
    # 2026-08-23. The counts live in Figure_5_verdict_counts.csv and in the
    # caption; the sample sizes a reader needs while looking at the figure are
    # printed inside the lower panel instead.
    labs(title = paste0("(", pan$letter, ") ", pan$title), x = NULL, y = NULL) +
    th_map

  # ---- the lower panel: six boxes, cited against not cited, per system ----
  # STRATIFIED BY FARMING SYSTEM (Marwan, 2026-08-23). Two boxes per system,
  # three systems, six boxes. A pooled pair of boxes answers "did the citers
  # differ from everyone else?", which this project treats as a composition
  # artefact until it survives stratification - so the stratified version is
  # the one that belongs on the figure.
  #
  # Colour is the system, in Paper 1's own hexes. Opacity is the claim: solid
  # for the farmers who cited the reason, 30% for those who did not.
  #
  # Boxplot rather than violin: two cells here hold 2 and 9 citing farms, and a
  # violin would invent a smooth shape out of that.
  low <- d %>%
    dplyr::filter(!is.na(ov)) %>%
    mutate(
      # Reversed so that Traditional prints at the TOP of the panel, matching
      # the order the systems are named in everywhere else.
      system = factor(system, levels = rev(SYSTEMS)),
      grp    = factor(ifelse(cited, "cited", "did not cite"), levels = GRP))

  # THE AXIS IS THE PANEL'S OWN MEAN PLUS AND MINUS TWO STANDARD DEVIATIONS.
  #
  # Marwan asked for every box plot to run "-2 to +2". In natural units that is
  # impossible - the four indicators are on scales that differ by two orders of
  # magnitude, and an MNDWI trend forced onto -2..+2 would collapse all six
  # boxes onto a single vertical line. So the AXIS LIMITS are standardised
  # while the TICK LABELS stay in the indicator's own units: every panel spans
  # exactly four standard deviations, so the four look the same width and can
  # be compared by eye, and nothing in the data is transformed.
  #
  # CENTRED ON THE MEAN, NOT ON ZERO. Zero-centred limits were tried first and
  # discarded: they cover 95% of farms for water and floods but only 84% for
  # temperature and 58% for dust, because nearly every farm's wind and heat
  # trend is positive. Mean-centred covers 95-96% in all four.
  #
  # Zero is still drawn, as the dashed line. Where it falls differs by panel,
  # and that is informative in itself - in the dust panel it sits at the far
  # left because almost no farm has a falling wind trend.
  mu <- mean(low$ov); sdv <- sd(low$ov)
  xl <- c(mu - 2 * sdv, mu + 2 * sdv)

  # Which of the six boxes have enough observations to be a box at all.
  cell <- low %>% dplyr::count(system, grp, name = "n") %>% mutate(ok = n >= MIN_N_BOX)

  low  <- low %>% left_join(cell, by = c("system", "grp"))

  # ROWS ARE PLACED BY NUMBER, NOT BY position_dodge - changed 2026-11-18.
  # With dodge, a system whose citing farms are too few for a box (temperature,
  # Mechanized, 2 farms) had ONE box left to dodge, so ggplot centred it on the
  # row and stretched it to the full dodge width. It then looked like the
  # citers' box and sat on top of their two points. Placing each box at a fixed
  # height - cited above the row centre, not cited below - keeps every box the
  # same size and in its own half of the row, whatever is missing beside it.
  DODGE_W <- 0.62                               # spacing kept from the dodge version
  NUDGE   <- DODGE_W / 4                        # half-row offset, +/- 0.155
  low <- low %>%
    mutate(yy = as.numeric(system) +            # row centre: 1, 2, 3
             ifelse(grp == "cited", NUDGE, -NUDGE))   # cited above, not cited below

  # The per-system test result, right-aligned inside the panel.
  ann_r <- sys_stats %>%
    dplyr::filter(key == pan$key) %>%
    mutate(system = factor(system, levels = rev(SYSTEMS)),
           yy = as.numeric(system),             # on the row centre, between the two boxes
           # In the right-hand 5% padding, mirroring the n labels on the left,
           # so the label cannot sit on a box that reaches the axis limit
           # (floods, Irrigated did) - 2026-11-18.
           x = xl[2] + diff(xl) * 0.045)

  # The sample size for each individual box, left-aligned inside the panel and
  # sitting on its own box's row.
  #
  # THE OFFSET MUST MATCH position_dodge, AND position_dodge(width = w) DOES
  # NOT PUT TWO GROUPS AT +/- w/2. It spreads n groups across a total span of
  # w, so for n = 2 the centres land at +/- w/4. With DODGE_W = 0.62 the two
  # boxes therefore sit at +/- 0.155, which is what NUDGE reproduces below.
  # Getting this wrong does not error - it just prints every label half a row
  # away from the box it belongs to.
  # THE n LABEL SITS AT THE VERY LEFT EDGE, IN AN OPAQUE WHITE BOX - 2026-11-18.
  # It used to start 0.8% inside the axis limit, which left the strip between
  # the panel border and the label open, so a long whisker ran through it and
  # printed as "-n = 349". coord_cartesian pads each side by 5% of the range, so
  # x = xl[1] - 4.5% puts the label in that padding, and the opaque fill hides
  # whatever whisker passes behind it.
  ann_l <- cell %>%
    mutate(x  = xl[1] - diff(xl) * 0.045,
           yy = as.numeric(system) + ifelse(grp == "cited", NUDGE, -NUDGE),
           label = paste0("n = ", format(n, big.mark = ",", trim = TRUE)))

  # One median per drawn box, for the contrasting median lines below. Only the
  # cells big enough for a box (ok) get one; the small cells show points.
  med <- low %>%
    dplyr::filter(ok) %>%                       # boxes only
    group_by(system, grp, yy) %>%               # one row per box
    summarise(m = median(ov), .groups = "drop") # the box's own median

  g_low <- ggplot(low, aes(x = ov, y = yy, group = interaction(system, grp),
                           fill = system, alpha = grp)) +
    # Zero is where the farmer's claim starts being supported. Drawn under the
    # boxes so it reads as a reference line, not as data.
    geom_vline(xintercept = 0, linetype = "22", linewidth = 0.32,
               colour = "grey15") +
    # The boxes - only for cells with at least MIN_N_BOX observations.
    # orientation = "y" because y is now numeric: without it ggplot would try
    # to draw vertical boxes along x.
    geom_boxplot(data = low %>% dplyr::filter(ok), orientation = "y",
                 outlier.shape = NA, linewidth = 0.26, width = 0.26,
                 colour = "grey15") +
    # THE MEDIANS ARE REDRAWN ON TOP, IN A COLOUR THAT CONTRASTS WITH THE BOX -
    # Marwan, 2026-11-18. The boxplot's own median is grey15, which vanishes on
    # the solid Traditional purple. So each median is drawn again as a segment:
    # white on the solid (cited) boxes, near-black on the pale (not cited) ones.
    # The segment spans the box height, 0.26, centred on the box's own row.
    geom_segment(data = med, inherit.aes = FALSE,
                 aes(x = m, xend = m, y = yy - 0.13, yend = yy + 0.13,
                     colour = grp),
                 linewidth = 0.55) +
    scale_colour_manual(values = c(cited = "white", `did not cite` = "grey10"),
                        guide = "none") +
    # The cells too small for a box show every observation they have, on the
    # same half-row their box would have used.
    geom_point(data = low %>% dplyr::filter(!ok),
               shape = 21, size = 0.7, stroke = 0.28, colour = "grey15") +
    # n labels: opaque white so no whisker shows through. label.size = 0
    # removes the border.
    geom_label(data = ann_l, inherit.aes = FALSE,
               aes(x = x, y = yy, label = label),
               hjust = 0, size = 1.42, colour = "grey10",
               fontface = "bold",                     # bold n - Marwan, 2026-11-18
               fill = "white", label.size = 0,
               label.padding = unit(0.045, "lines")) +
    geom_label(data = ann_r, inherit.aes = FALSE,
               aes(x = x, y = yy, label = label),
               hjust = 1, size = 1.50, colour = "grey20",
               fill = "white", label.size = 0,        # opaque, like the n labels
               label.padding = unit(0.045, "lines")) +
    scale_fill_manual(values = SYS_COLOUR, guide = "none") +
    # The alpha legend is drawn by hand at the foot of the figure along with
    # the shape legend, so it is suppressed here.
    scale_alpha_manual(values = GRP_ALPHA, guide = "none") +
    # The numeric rows get their system names back as tick labels, in the
    # same order as before (Traditional at the top).
    scale_y_continuous(breaks = seq_along(levels(low$system)),
                       labels = levels(low$system),
                       limits = c(0.5, length(levels(low$system)) + 0.5),
                       expand = c(0, 0)) +
    coord_cartesian(xlim = xl) +
    # NO CAPTION. The lower panels now carry numbers and nothing else; every
    # explanatory sentence lives in the Results text and the figure caption.
    labs(x = paste0(pan$unit, "  \u2192  direction cited"), y = NULL) +
    th_low

  # Map on top, the six boxes beneath. 2.05 rather than 1.15 because six boxes
  # and their labels need far more vertical room than one pooled pair did.
  # MAP_H is computed from the extent - see the block above make_panel.
  g_map / g_low + plot_layout(heights = c(MAP_H, LOW_H))
}

## ===========================================================================
## PART 5 - ASSEMBLE AND WRITE
## ===========================================================================

units <- lapply(seq_len(nrow(PANELS)), make_panel)

# ---------------------------------------------------------------------------
# THE SHAPE LEGEND, DRAWN BY HAND AS ITS OWN PLOT
# ---------------------------------------------------------------------------
# Not a ggplot guide. Four marks and four labels placed at fixed coordinates in
# an empty panel, two per row.
#
# WHY NOT patchwork's guides = "collect": it collects EVERY guide, so the four
# colour bars would be torn off their maps and stacked at the foot of the
# figure beside this legend. Each bar is in its own units and is meaningless
# away from its own map. Drawing the one shared legend by hand costs fifteen
# lines and keeps the bars where they belong.
# Six keys in one row: the four map marks, then the two box weights.
#
# LABELS ARE SHORT. What "supported" means is a methods statement and goes in
# section 3.4 and the caption - Marwan, 2026-08-23. The legend says only which
# mark is which.
legend_pts <- tibble(
  class = factor(CLASSES, levels = CLASSES),
  # Spacing is set by hand because the labels differ in length; the third is
  # much the longest.
  x     = c(0.015, 0.155, 0.325, 0.585)
)

# The two box weights, drawn as small filled squares in a neutral grey so they
# read as "solid against pale" rather than as any one system's colour.
legend_box <- tibble(
  lab   = factor(GRP, levels = GRP),
  x     = c(0.845, 0.735),          # "did not cite" second, so it reads solid-then-pale
  alpha = unname(GRP_ALPHA[GRP]),
  # Printed text, capitalised like the four map keys beside it. `lab` keeps the
  # lower-case level so it still matches GRP_ALPHA - 2026-11-18.
  txt   = c("Did not cite", "Cited")
)

g_leg <- ggplot() +
  geom_point(data = legend_pts,
             aes(x = x, y = 1, shape = class, colour = class),
             size = 1.7, stroke = 0.5, fill = "#225EA8") +
  geom_text(data = legend_pts, aes(x = x + 0.016, y = 1, label = class),
            hjust = 0, size = 2.05, colour = "grey20") +
  geom_point(data = legend_box,
             aes(x = x, y = 1, alpha = lab),
             shape = 22, size = 2.0, stroke = 0.4,
             fill = "#4D4D4D", colour = "#4D4D4D") +
  geom_text(data = legend_box, aes(x = x + 0.016, y = 1, label = txt),
            hjust = 0, size = 2.05, colour = "grey20") +
  scale_shape_manual(values = C_SHAPE, guide = "none") +
  scale_colour_manual(values = C_COLOUR, guide = "none") +
  scale_alpha_manual(values = GRP_ALPHA, guide = "none") +
  # Room on the right for the last label, and a little air above and below.
  scale_x_continuous(limits = c(0, 1.02), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0.5, 1.5), expand = c(0, 0)) +
  theme_void() +
  theme(plot.margin = margin(1, 2, 1, 2))

fig <- (units[[1]] | units[[2]]) /
       (units[[3]] | units[[4]]) /
       g_leg +
  plot_layout(heights = c(1, 1, 0.055))

# W_MM and H_MM are set above, because the map row ratio is solved from them.
# 190 mm is the full double-column width of most Elsevier journals; 200 mm is
# what makes the map rows come out at their natural aspect with no letterboxing.
W_IN <- W_MM / 25.4
H_IN <- H_MM / 25.4

# PNG for drafting and for the co-authors.
ggsave(file.path(FIGS, "Figure_5_hydroclimatic.png"), fig,
       width = W_IN, height = H_IN, dpi = 600, units = "in", bg = "white")

# TIFF with LZW compression for submission. Same size, same dpi.
ggsave(file.path(FIGS, "Figure_5_hydroclimatic.tiff"), fig,
       width = W_IN, height = H_IN, dpi = 600, units = "in", bg = "white",
       compression = "lzw")

## ===========================================================================
## PART 6 - THE POLYGON LAYER, FOR QGIS
## ===========================================================================
## The figure draws points because the page cannot resolve a 290 m polygon -
## the median farm is 8.4 ha, about 290 m across, on a map spanning 420 km.
## The polygons themselves are written here with the four verdicts attached, so
## the same result can be inspected at any zoom.

# The shapefile truncates Questionnaire_ID to 'Questionna' - the ID trap named
# in 00_paths.R. Remap it before anything is joined on it.
#
# AND THE TYPES DIFFER. The shapefile stores the ID as a DOUBLE (123456789.0)
# because DBF has no 64-bit integer type; the ledger reads it as an integer
# (123456789). Joining those directly can match on one platform and silently
# return zero rows on another. Both sides are forced to a character string of
# the whole number here, which is unambiguous.
as_id <- function(x) format(as.numeric(x), scientific = FALSE, trim = TRUE)

shp <- st_read(FARM_SHP, quiet = TRUE) %>%
  dplyr::rename(farm_id = Questionna) %>%
  mutate(farm_id = as_id(farm_id)) %>%
  dplyr::select(farm_id)

# One verdict column and one oriented-trend column per reason.
verd <- led %>%
  dplyr::select(farm_id, system, State, audit_season, crop, sow_doy, harv_doy) %>%
  mutate(farm_id = as_id(farm_id))

for (i in seq_len(nrow(PANELS))) {
  k <- PANELS$key[i]
  v <- SETS[[i]] %>%
    transmute(farm_id = as_id(farm_id),
              !!paste0("verdict_", k) := as.character(class),
              !!paste0("trend_",   k) := ov)
  verd <- left_join(verd, v, by = "farm_id")
}

gpkg <- inner_join(shp, verd, by = "farm_id")

# 1,367 since 2026-11-18: led holds the decliners only (see PART 1).
if (nrow(gpkg) != 1367)
  stop("joining the ledger to the shapefile gave ", nrow(gpkg),
       " rows, not 1,367 - check the farm_id remap and the ID types")

st_write(gpkg, file.path(FIGS, "Figure_5_farm_verdicts.gpkg"),
         delete_dsn = TRUE, quiet = TRUE)

message("\nwritten to ", FIGS)
message("  Figure_5_hydroclimatic.png / .tiff   ",
        round(W_IN * 25.4), " x ", round(H_IN * 25.4), " mm, 600 dpi")
message("  Figure_5_verdict_counts.csv          the numbers printed on the figure")
message("  Figure_5_farm_verdicts.gpkg          1,367 polygons (decliners), verdict + trend per reason")
