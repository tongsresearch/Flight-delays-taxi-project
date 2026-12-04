# GA_graphical_abstract.R — the graphical abstract that accompanies the submission. Not an exhibit of the paper.
#   Rscript 2_code/analysis/GA_graphical_abstract.R exhibits
#
# In : <RESULTS>/airport_hours_2011.csv      pickups at the stand, hour by hour (script 04; Figure 2, Table 2)
#      <RESULTS>/receipts_by_hour_2011.csv   cumulative receipts of the drivers who dropped off (script 06; Figure 3)
#      <RESULTS>/ledger_2011.csv             who takes the additional airport receipts (script 10; Table 8)
# Out: 3_results/figures/graphical_abstract.tif    the file for the journal: 600 dpi, 3120 x 1248 pixels
#
# Every number in the picture is read from the results files: nothing is typed in. The picture reads from left to
# right: the comparison the regressions make, then the paper's three findings in the order of Sections 4, 5 and 6.
#
# The publisher shows a graphical abstract in a window of 500 x 200 pixels, asks for the same proportions
# (5 : 2), at least 1328 x 531 pixels at 300 dpi or more, and for Times, Arial, Courier or Symbol as the font
# (https://www.elsevier.com/researcher/author/tools-and-resources/graphical-abstract, read on 1 December 2026).
# The picture is drawn at 5.2 x 2.08 inches, so that one inch is about 96 pixels of that window, and no type is
# smaller than 6.5 points.
source('2_code/config.R')
source('2_code/analysis/functions.R')
task <- task_arg(years = character())
suppressPackageStartupMessages({library(ggplot2); library(patchwork)})

WIDTH <- 5.2; HEIGHT <- 2.08; DPI <- 600                 # inches, inches, pixels per inch of the TIFF
FONT  <- 'Arial'
BLUE  <- SERIES_COLOURS[1]; RED <- SERIES_COLOURS[2]; GREY <- 'grey62'
pt    <- function(size) size / ggplot2::.pt              # a size in points, for geom_text

# ---- the numbers ----------------------------------------------------------------------------------------------------------
airport <- read_results('airport_hours')[shock == 'delay10']
stand   <- airport[outcome == 'pickups' & startsWith(term, 'k = ')]
stand[, hour := as.integer(sub('k = ', '', term))]
stand   <- stand[hour %in% 0:12][order(hour)]
dip     <- airport[outcome == 'pickups' & term == 'scheduled hour', estimate]
rebound <- airport[outcome == 'pickups' & term == 'hours 2-5 after', estimate]
airport_hours <- airport[outcome == 'pickups' & term == 'scheduled hour', n]
mean_pickups  <- airport[outcome == 'pickups' & term == 'scheduled hour', mean_y]      # pickups per airport-hour

path <- read_results('receipts_by_hour')[panel == 'cumulative' & term == 'delay10' & scope == 'Both'][order(hour)]
path[, `:=`(low = estimate - qt(.975, df) * se, high = estimate + qt(.975, df) * se)]
dropoffs <- path[1, events_given]

# The results file keeps the ledger in panels A to D; Table 8 of the paper prints its panel D as Panel C.
ledger <- read_results('ledger')[outcome == 'receipts']
groups <- rbind(
  ledger[panel == 'B' & term == 'Arrived empty; previous drop-off from hour +2 on', .(who = 'later', share, share_low, share_high, ordinary_share)],
  ledger[panel == 'D' & term == 'Dropped off here from hour -2 to hour +1',         .(who = 'early', share, share_low, share_high, ordinary_share)])
stopifnot(nrow(stand) == 13, nrow(path) == 12, nrow(groups) == 2, length(dip) == 1, length(rebound) == 1,
          abs(sum(stand[hour %in% 2:5, estimate]) - rebound) < 1e-8,       # the hourly bars add up to the sum that is printed
          dip < 0, rebound > 0, all(path$estimate < 0), all(path$mean_y > 0), mean_pickups > 0,
          groups[, all(share_low <= share & share <= share_high)])

# The picture uses a minus sign and an en dash. They are made from their code points in a UTF-8 session, so that
# the picture is the same whatever the locale of the shell that starts the script.
if (!isTRUE(l10n_info()[['UTF-8']])) for (locale in c('en_US.UTF-8', 'C.UTF-8')) if (nzchar(suppressWarnings(Sys.setlocale('LC_CTYPE', locale)))) break
MINUS   <- intToUtf8(0x2212); DASH <- intToUtf8(0x2013)
number  <- function(x, digits = 0) paste0(ifelse(x < 0, MINUS, ''), formatC(abs(x), format = 'f', digits = digits))
signed  <- function(x, digits = 0) paste0(ifelse(x < 0, MINUS, '+'), formatC(abs(x), format = 'f', digits = digits))
dollars <- function(x) paste0(ifelse(x < 0, MINUS, '+'), '$', formatC(abs(x), format = 'f', digits = 3))   # three decimals, as in the paper
percent <- function(x) paste0(formatC(100 * x, format = 'f', digits = 0), '%')

# ---- the layout shared by the panels ------------------------------------------------------------------------------------
# A title in bold and one line under it, both short enough for a panel about 1.2 inches wide.
theme_panel <- function() {
  theme_paper() %+replace%
    theme(text = element_text(family = FONT, size = 7, colour = 'black'),
          plot.title = element_text(family = FONT, face = 'bold', size = 7.6, hjust = 0, margin = margin(0, 0, 2, 0)),
          plot.subtitle = element_text(family = FONT, size = 6.6, hjust = 0, margin = margin(0, 0, 4, 0)),
          plot.title.position = 'plot',
          axis.title = element_text(family = FONT, size = 6.6), axis.text = element_text(family = FONT, size = 6.6, colour = 'black'),
          axis.line = element_line(colour = 'black', linewidth = .3), axis.ticks = element_line(colour = 'black', linewidth = .3),
          axis.ticks.length = grid::unit(1.6, 'pt'), panel.grid.major = element_blank(), legend.position = 'none',
          plot.margin = margin(3, 4, 2, 4))
}
no_axes <- theme(axis.line = element_blank(), axis.ticks = element_blank(), axis.text = element_blank(), axis.title = element_blank())
label <- function(x, y, text, ..., size = 6.6) annotate('text', x = x, y = y, label = text, family = FONT, size = pt(size), lineheight = .95, ...)

# ---- left: the comparison ---------------------------------------------------------------------------------------------------
# Two airports in the same calendar hour. At one of them the flights due in the hour reach the gate later: the
# open marks are the scheduled arrivals, the filled marks the arrivals.
due <- c(.10, .34, .58)
p_design <- ggplot() +
  annotate('segment', x = 0, xend = 1, y = c(.66, .40), yend = c(.66, .40), colour = 'grey55', linewidth = .3) +
  annotate('point', x = due, y = .66, shape = 2, size = 1.7, colour = 'grey45', stroke = .35) +
  annotate('point', x = due + .13, y = .66, shape = 17, size = 1.8, colour = RED) +
  annotate('point', x = due, y = .40, shape = 17, size = 1.8, colour = 'black') +
  annotate('segment', x = due[3] + .17, xend = due[3] + .33, y = .66, yend = .66, colour = RED, linewidth = .4,
           arrow = grid::arrow(length = grid::unit(2.4, 'pt'), type = 'closed')) +
  label(0, .76, 'arrivals 10 min later', hjust = 0, vjust = 0) +
  label(0, .30, 'the other: no change', hjust = 0, vjust = 1) +
  label(0, .12, sprintf('same hour, 2011\nJFK and LaGuardia\n%.2f million drop-offs\n%s airport-hours', dropoffs / 1e6,
                        format(airport_hours, big.mark = ',')), hjust = 0, vjust = 1, colour = 'grey30') +
  scale_x_continuous(limits = c(0, 1.02), expand = c(0, 0)) + scale_y_continuous(limits = c(-.44, .92), expand = c(0, 0)) +
  labs(title = 'Flights run late', subtitle = 'at one of two airports') +
  theme_panel() + no_axes

# ---- 1: the taxi stand ------------------------------------------------------------------------------------------------------
p_stand <- ggplot(stand, aes(hour, estimate)) +
  geom_col(fill = BLUE, width = .72) +
  geom_hline(yintercept = 0, colour = 'black', linewidth = .3) +
  annotate('segment', x = 1.6, xend = 5.4, y = 4.5, yend = 4.5, colour = 'black', linewidth = .3) +
  label(1.6, 4.95, paste0(signed(rebound), ' over hours 2', DASH, '5'), hjust = 0, vjust = 0) +
  label(.75, dip + .1, paste(signed(dip), 'in the\nscheduled hour'), hjust = 0, vjust = 0) +
  scale_x_continuous(breaks = c(0, 2, 5, 8, 12), expand = expansion(add = .5)) +
  scale_y_continuous(limits = c(-6.9, 6.9), breaks = c(-6, -3, 0, 3), labels = number, expand = c(0, 0)) +
  labs(title = '1  The stand recovers', subtitle = sprintf('pickups per hour (mean %.0f)', mean_pickups), x = 'Hours after scheduled hour', y = NULL) +
  theme_panel()

# ---- 2: the drivers who were there ----------------------------------------------------------------------------------------
ends <- path[hour %in% c(2, 12)]
p_drivers <- ggplot(path, aes(hour, estimate)) +
  geom_hline(yintercept = 0, colour = 'black', linewidth = .3) +
  geom_ribbon(aes(ymin = low, ymax = high), fill = BLUE, alpha = .18) +
  geom_line(colour = BLUE, linewidth = .7) +
  geom_point(data = ends, colour = BLUE, size = 1.3) +
  label(ends$hour, ends$estimate + c(.028, -.03), sprintf('%s (%.1f%%)', dollars(ends$estimate), 100 * abs(ends$estimate) / ends$mean_y),
        hjust = c(.08, .92), vjust = c(0, 1)) +
  label(12.2, -.105, '95% interval', hjust = 1, vjust = 0, colour = 'grey35', size = 6.5) +
  scale_x_continuous(breaks = c(1, 2, 5, 8, 12), expand = expansion(add = .4)) +
  scale_y_continuous(limits = c(-.42, .04), breaks = c(-.4, -.2, 0), labels = function(x) number(x, 1), expand = c(0, 0)) +
  labs(title = '2  Early drivers lose', subtitle = 'receipts to date, all pickups', x = 'Hours after the drop-off', y = NULL) +
  theme_panel()

# ---- 3: who collects ----------------------------------------------------------------------------------------------------------
# For each group of drivers: its share of the additional airport receipts of hours 2 to 5, and under it the share
# of airport receipts it has in an average hour.
bars <- rbind(groups[, .(who, kind = 'added', value = share, low = share_low, high = share_high)],
              groups[, .(who, kind = 'usual', value = ordinary_share, low = NA_real_, high = NA_real_)])
bars[, y := c(later = 2.75, early = .95)[who] + c(added = .2, usual = -.2)[kind]]
p_collect <- ggplot(bars) +
  geom_rect(aes(xmin = 0, xmax = value, ymin = y - .17, ymax = y + .17, fill = kind)) +
  geom_segment(data = bars[kind == 'added'], aes(x = pmax(low, 0), xend = high, y = y, yend = y), colour = 'black', linewidth = .35) +
  geom_text(aes(pmax(value, high, na.rm = TRUE) + .02, y, label = paste0(percent(value), ifelse(kind == 'usual', ' usually', ''))), hjust = 0, family = FONT, size = pt(6.6)) +
  label(0, 3.22, 'Arrived empty, after a\nlater drop-off elsewhere', hjust = 0, vjust = 0) +
  label(0, 1.42, 'Dropped off there around\nthe delayed hour', hjust = 0, vjust = 0) +
  scale_fill_manual(values = c(added = BLUE, usual = GREY)) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + scale_y_continuous(limits = c(.45, 4.05), expand = c(0, 0)) +
  labs(title = '3  Later drivers collect', subtitle = 'share of added airport receipts') +
  theme_panel() + no_axes

picture <- (p_design | p_stand | p_drivers | p_collect) + plot_layout(widths = c(.98, 1.08, 1.08, 1.2)) &
  theme(plot.background = element_rect(fill = 'white', colour = NA))

# ---- the file ---------------------------------------------------------------------------------------------------------------
# A TIFF, the first of the publisher's preferred types. The ragg device draws the type itself, so the picture does
# not depend on the fonts of the machine that opens the file.
tif <- file.path(FIGURES, 'graphical_abstract.tif')
ggsave(tif, picture, width = WIDTH, height = HEIGHT, dpi = DPI, device = ragg::agg_tiff, compression = 'lzw', background = 'white')
say('graphical abstract written:', tif, sprintf('(%d x %d pixels)', as.integer(WIDTH * DPI), as.integer(HEIGHT * DPI)))
say('numbers in the picture:',
    sprintf('pickups %+.2f in the scheduled hour, %+.2f over hours 2-5; receipts %+.3f after 2 hours, %+.3f after 12;', dip, rebound,
            path[hour == 2, estimate], path[hour == 12, estimate]),
    sprintf('later arrivals %s of the added airport receipts (usually %s); drivers there around the delayed hour %s (usually %s);',
            percent(groups[who == 'later', share]), percent(groups[who == 'later', ordinary_share]),
            percent(groups[who == 'early', share]), percent(groups[who == 'early', ordinary_share])),
    sprintf('%s airport-hours, %s drop-offs', format(airport_hours, big.mark = ','), format(dropoffs, big.mark = ',')))
