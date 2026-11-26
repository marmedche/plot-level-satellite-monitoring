# =============================================================================
# 00. ONE STYLE FOR EVERY FIGURE IN THE PAPER
# =============================================================================
# Written 2026-11-04. Marwan: "we can not do this for every figure, it is
# exhausting."
#
# He is right. Six figures were each being styled by hand, which means six
# chances to pick a different grey, a different font size, a different word for
# the same thing, and six separate arguments about it. EVERY FIGURE SCRIPT NOW
# SOURCES THIS FILE AND STYLES NOTHING ITSELF.
#
#   source(file.path(SCRIPTS, "00.figure_style.R"))
#
# A figure script may choose its geometry, its panels and its labels. It must
# NOT set a colour, a font size, a grid line, a margin or an output size. If a
# figure needs something this file does not provide, it is added HERE, once,
# and every figure gets it.
#
# WHAT IS FIXED, AND WHY EACH ONE
#   fig_theme()      the panel: Arial, theme_bw, the greys from Paper 2's
#                    Figure 3, bold axis text, tick length 3 pt
#   SYS_COL          farming system colours, TAKEN FROM PAPER 1 so the two
#                    papers match: Traditional viridis purple, Mechanized
#                    viridis teal, Irrigated Wong burnt orange. Colour means
#                    FARMING SYSTEM everywhere in this paper and never
#                    anything else.
#   THEME_COL        agronomic / hydroclimatic / socioeconomic, used ONLY as a
#                    margin marker, never as the colour of a point or a bar,
#                    because colour is already spoken for by system.
#   CROP_COL         the six crops, Okabe and Ito, for the premise figure where
#                    no system is drawn.
#   REASON_LABEL     the reason dictionary, copied from Paper 1's script 08 so
#                    one code never gets two wordings.
#   fig_save()       600 dpi png plus LZW tiff, 180 mm wide unless told
#                    otherwise, both written in one call.
#
# RULES BAKED IN HERE RATHER THAN REMEMBERED
#   - no mathematical symbols in any label. "per cent", never a percent sign.
#   - no dashes anywhere in a label, a title or a caption.
#   - abbreviations are spelled out at first use by the script that uses them.
#   - "reason" and "cited", never "cause" or "said". Paper 1's words.
#   - "farm", never "holding".
# =============================================================================

library(ggplot2)
library(grid)

# ---- the one font ----------------------------------------------------------
# Paper 1 uses Arial throughout and so does Paper 2's submitted figure set.
if (.Platform$OS.type == "windows") {
  windowsFonts(Arial = windowsFont("TT Arial"))
}
FIG_FONT <- "Arial"

# ---- the greys, from Paper 2's Figure 3 so nothing drifts -------------------
GREY_GRID   <- "#EDEBE4"   # grid lines
GREY_BORDER <- "#8C8A82"   # panel border and ticks
GREY_TEXT   <- "#3A3A38"   # axis text
GREY_TITLE  <- "#2C2C2A"   # axis titles and panel headings
GREY_RULE   <- "#D8D5CC"   # hairline separators inside a panel
GREY_NULL   <- "#BFBDB6"   # something present but carrying no result

# =============================================================================
# COLOUR
# =============================================================================
# COLOUR MEANS FARMING SYSTEM. This is Paper 1's rule and this paper keeps it,
# so a reader who has seen Paper 1 reads these figures without a second legend.
# Paper 1's own comment: "CONSISTENT system colours across Figs 3, 4, 6, 7,
# colour-blind-safe (Viridis purple, Viridis teal, Wong burnt orange; high
# luminance contrast)."
SYS_COL <- c(Traditional = "#440154",    # viridis purple
             Mechanized  = "#277F8E",    # viridis teal
             Irrigated   = "#D55E00")    # Wong burnt orange
SYS_LEVELS <- c("Traditional", "Mechanized", "Irrigated")

# THE THEMATIC GROUP IS NOT A COLOUR. It is a marker in the left margin, so it
# can sit beside a system colour without competing with it.
THEME_COL <- c(agronomic     = "#4D4D4D",
               hydroclimatic = "#9A9A9A",
               socioeconomic = "#D6D4CC")
THEME_LEVELS <- c("agronomic", "hydroclimatic", "socioeconomic")

# THE CROPS. Used only where no farming system is drawn, which is the premise
# figure. Okabe and Ito, colour-blind-safe and distinct in greyscale.
CROP_COL <- c(Sorghum   = "#000000",
              Cotton    = "#D55E00",
              Wheat     = "#0072B2",
              Groundnut = "#CC79A7",
              Millet    = "#56B4E9",
              Sesame    = "#009E73")
CROP_LEVELS <- names(CROP_COL)

# SIGNIFICANCE AND POWER. One encoding for the whole paper: a result that the
# test could support is FILLED and SOLID, one it could not is OPEN and DASHED.
# Paper 1's script 08 does this and Reviewer 2's point 5 requires that a null
# and an underpowered test do not look the same.
SIG_SHAPE <- c(reported = 16, "not reported" = 1)
SIG_LINE  <- c(reported = "solid", "not reported" = "dashed")

# =============================================================================
# THE REASON DICTIONARY
# =============================================================================
# Copied from Paper 1's script 08 so a reason code can never carry two
# different wordings across the two papers.
REASON_LABEL <- c(
  reason_01 = "Decline of rainfall and/or irrigation water",
  reason_02 = "Increasing temperature",
  reason_03 = "Increasing dust storms",
  reason_04 = "Increasing flood events",
  reason_05 = "Declining soil fertility",
  reason_06 = "Increasing weed invasion",
  reason_07 = "Inferior seed",
  reason_08 = "No access to improved seeds",
  reason_09 = "Insects and pest invasion",
  reason_10 = "Shortage or unavailability of labour",
  reason_11 = "Unavailable agricultural inputs",
  reason_12 = "Mining activities",
  reason_13 = "Increasing rainfall",
  reason_14 = "Animals invasion",
  reason_15 = "Waterlogging",
  reason_16 = "Lack of funding",
  reason_17 = "Irrigation supply shortage",
  reason_18 = "Technological gap",
  reason_19 = "Increase of production due to technological advancement",
  reason_20 = "Poor land preparation",
  reason_21 = "Non-compliance with the crop rotation",
  reason_23 = "Delay the sowing date")

# which thematic group each reason belongs to. Descriptive only: the theme was
# dropped as a variable on 2026-10-31 and must never again be an outcome.
REASON_THEME <- c(
  reason_01 = "hydroclimatic", reason_02 = "hydroclimatic",
  reason_03 = "hydroclimatic", reason_04 = "hydroclimatic",
  reason_05 = "agronomic",     reason_06 = "agronomic",
  reason_09 = "agronomic",
  reason_07 = "socioeconomic", # moved from agronomic, as in script 01 (Table 2); fixed here 2026-11-19
  reason_08 = "socioeconomic", reason_10 = "socioeconomic",
  reason_11 = "socioeconomic")

# the twelve moderators, spelled the way the figures and the text must spell them
MODERATOR_LABEL <- c(
  gender              = "Gender",
  age                 = "Age",
  education           = "Education",
  experience_long     = "Years farming",
  experience_daily    = "Days per season",
  household_labour    = "Household labour",
  occupation_business = "Off farm business",
  farm_size_log       = "Farm size (log)",
  crop                = "Most important crop",
  irrigation_hours    = "Irrigation hours",
  sowing_change       = "Changed sowing date",
  harvest_change      = "Changed harvest date")

# =============================================================================
# THE PANEL
# =============================================================================
# base is the body text size in points. A figure that needs smaller text asks
# for a smaller base; it does not restyle the elements one by one.
fig_theme <- function(base = 8) {
  theme_bw(base_size = base, base_family = FIG_FONT) +
    theme(
      panel.grid.major  = element_line(colour = GREY_GRID, linewidth = 0.25),
      panel.grid.minor  = element_blank(),
      panel.border      = element_rect(colour = GREY_BORDER, linewidth = 0.5,
                                       fill = NA),
      axis.title        = element_text(size = base + 0.5, face = "bold",
                                       colour = GREY_TITLE),
      axis.text         = element_text(size = base - 0.8, face = "bold",
                                       colour = GREY_TEXT),
      axis.ticks        = element_line(linewidth = 0.5, colour = GREY_BORDER),
      axis.ticks.length = unit(3.0, "pt"),
      strip.background  = element_rect(fill = "#F0EEE8", colour = GREY_BORDER,
                                       linewidth = 0.5),
      strip.text        = element_text(size = base + 0.5, face = "bold",
                                       colour = GREY_TITLE,
                                       margin = margin(3, 3, 3, 3)),
      legend.title      = element_blank(),
      legend.text       = element_text(size = base - 0.4, face = "bold",
                                       colour = GREY_TEXT),
      legend.key        = element_blank(),
      legend.background = element_blank(),
      legend.margin     = margin(0, 0, 0, 0),
      # THE PANEL HEADING GETS A MARGIN so it never touches the plot frame.
      # Marwan, 2026-11-02. It is set here so no figure has to remember it.
      plot.title        = element_text(size = base + 0.5, face = "bold",
                                       colour = GREY_TITLE, hjust = 0,
                                       margin = margin(b = 4)),
      plot.margin       = margin(t = 6, r = 4, b = 2, l = 2))
}

# the panel letter, written the one way: "(a)  What the panel shows"
fig_tag <- function(letter, text = NULL)
  if (is.null(text)) sprintf("(%s)", letter) else sprintf("(%s)  %s", letter, text)

# =============================================================================
# SAVING
# =============================================================================
# 180 mm is the two-column width of most Elsevier titles, 90 mm the single
# column. Both files are written every time, because the journal wants tiff and
# everyone else wants png, and producing them separately is how they drift.
fig_save <- function(plot, path, width = 180, height = 120, dpi = 600) {
  ggsave(paste0(path, ".png"),  plot, width = width, height = height,
         units = "mm", dpi = dpi)
  ggsave(paste0(path, ".tiff"), plot, width = width, height = height,
         units = "mm", dpi = dpi, compression = "lzw")
  message("written: ", path, ".png and .tiff  (", width, " x ", height, " mm)")
  invisible(path)
}

# the caption is printed by the script and written beside the figure, so the
# words and the picture cannot drift apart
fig_caption <- function(text, path) {
  cat("\n", text, "\n", sep = "")
  writeLines(text, paste0(path, "_caption.txt"))
  invisible(text)
}

message("figure style loaded: one theme, one palette, one reason dictionary")
