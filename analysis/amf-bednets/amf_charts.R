# Two charts for the AMF post, from output/three-death-counts.csv (written by amf_igme_under5.R).
#   05-ranges-gbd-vs-un.png  each programme's range under GBD and under the UN death rates, vs the 6x bar
#   06-slope-gbd-to-un.png   each programme's average, GBD -> UN, showing who moves past whom
# Palette: categorical slots 1-2 of the dataviz reference palette (validated: CVD dE 24.7, contrast >= 3:1).
suppressPackageStartupMessages({ library(ggplot2); library(ragg) })

d <- read.csv("analysis/amf-bednets/output/three-death-counts.csv")
stopifnot(nrow(d) == 8)
col <- c(GBD = "#2a78d6", UN = "#eb6834")
ink <- "#0b0b0b"; ink2 <- "#52514e"; surface <- "#fcfcfb"; grid <- "#e6e5e0"
bar <- 6

theme_post <- theme_minimal(base_size = 13, base_family = "sans") +
  theme(plot.background = element_rect(fill = surface, colour = NA),
        panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(colour = grid, linewidth = 0.4),
        axis.text = element_text(colour = ink2), axis.title = element_text(colour = ink2),
        plot.title = element_text(colour = ink, face = "bold", size = 15),
        plot.subtitle = element_text(colour = ink2, size = 11, margin = margin(b = 10)),
        plot.caption = element_text(colour = ink2, size = 9, hjust = 0),
        legend.position = "top", legend.justification = "left", legend.text = element_text(colour = ink),
        plot.margin = margin(14, 18, 10, 14))

# ---- Chart 1: ranges ----
long <- rbind(
  data.frame(programme = d$programme, source = "GBD", mean = d$gw, p5 = d$gw_p5, p25 = d$gw_p25, p75 = d$gw_p75, p95 = d$gw_p95),
  data.frame(programme = d$programme, source = "UN", mean = d$un, p5 = d$un_p5, p25 = d$un_p25, p75 = d$un_p75, p95 = d$un_p95))
long$programme <- factor(long$programme, levels = d$programme[order(d$gw)])
long$source <- factor(long$source, levels = c("GBD", "UN"),
                      labels = c("GiveWell as published (GBD death rates)", "With UN death rates"))
names(col) <- levels(long$source)
dodge <- position_dodge(width = 0.55)

p1 <- ggplot(long, aes(y = programme, colour = source)) +
  geom_vline(xintercept = bar, colour = ink2, linewidth = 0.6, linetype = "22") +
  geom_linerange(aes(xmin = p5, xmax = p95), position = dodge, linewidth = 0.6, alpha = 0.8) +
  geom_linerange(aes(xmin = p25, xmax = p75), position = dodge, linewidth = 2.6, lineend = "round") +
  geom_point(aes(x = mean), position = dodge, size = 2.6, shape = 21, fill = surface, stroke = 1.2) +
  annotate("text", x = bar, y = 8.55, label = "GiveWell's funding bar (6x)", colour = ink2, size = 3.4, hjust = -0.05) +
  scale_colour_manual(values = col, name = NULL) +
  scale_x_log10(breaks = c(0.5, 1, 2, 6, 10, 20, 50), labels = function(x) paste0(x, "x")) +
  coord_cartesian(xlim = c(0.3, 90), clip = "off") +
  labs(title = "Swap the malaria death rates and AMF's best countries change",
       subtitle = "Cost-effectiveness of a $1m AMF grant, in multiples of GiveWell's benchmark (higher is better).\nThick bar: middle half of GiveWell's 5,000 simulation runs. Thin line: 5th to 95th percentile. Circle: average.",
       x = NULL, y = NULL,
       caption = "Source: GiveWell AMF cost-effectiveness model and Monte Carlo runs (downloaded 28 Oct 2026); GBD 2019 (GiveWell's input);\nUN IGME / WHO CA CODE malaria deaths aged 1-59 months, 2019. Runs re-scored with the UN rate in place of GBD's.") +
  theme_post
agg_png("analysis/amf-bednets/output/05-ranges-gbd-vs-un.png", width = 1000, height = 620, res = 110, background = surface)
print(p1); invisible(dev.off())

# ---- Chart 2: slope GBD -> UN (averages) ----
s <- data.frame(programme = d$programme, gbd = d$gw, un = d$un)
s$change <- ifelse(s$un > s$gbd * 1.15, "up", ifelse(s$un < s$gbd / 1.15, "down", "flat"))
lab_l <- s; lab_l$label <- sprintf("%s  %.1fx", s$programme, s$gbd)
lab_r <- s; lab_r$label <- sprintf("%.1fx  %s", s$un, s$programme)
# nudge overlapping labels apart on the log scale
spread <- function(v, gap = 0.028) {  # push overlapping labels apart symmetrically, on the log scale
  lv <- log10(v); o <- order(lv)
  for (k in 1:200) for (i in seq_along(o)[-1]) {
    a <- o[i - 1]; b <- o[i]; d <- lv[b] - lv[a]
    if (d < gap) { lv[a] <- lv[a] - (gap - d) / 2; lv[b] <- lv[b] + (gap - d) / 2 }
  }
  10^lv
}
lab_l$y <- spread(s$gbd); lab_r$y <- spread(s$un)

p2 <- ggplot(s) +
  geom_hline(yintercept = bar, colour = ink2, linewidth = 0.6, linetype = "22") +
  annotate("text", x = 1.5, y = bar, label = "funding bar (6x)", colour = ink2, size = 3.3, vjust = -0.5) +
  geom_segment(aes(x = 1, xend = 2, y = gbd, yend = un, colour = change), linewidth = 1.1) +
  geom_point(aes(x = 1, y = gbd), colour = col[[1]], size = 2.8) +
  geom_point(aes(x = 2, y = un), colour = col[[2]], size = 2.8) +
  geom_segment(data = lab_l, aes(x = 0.975, xend = 1, y = y, yend = gbd), colour = "#b8b7b0", linewidth = 0.3) +
  geom_segment(data = lab_r, aes(x = 2, xend = 2.025, y = un, yend = y), colour = "#b8b7b0", linewidth = 0.3) +
  geom_text(data = lab_l, aes(x = 0.97, y = y, label = label), hjust = 1, size = 3.6, colour = ink) +
  geom_text(data = lab_r, aes(x = 2.03, y = y, label = label), hjust = 0, size = 3.6, colour = ink) +
  scale_colour_manual(values = c(up = ink, down = ink, flat = "#b8b7b0"), guide = "none") +
  scale_x_continuous(breaks = 1:2, labels = c("GiveWell as published\n(GBD death rates)", "With UN\ndeath rates"),
                     limits = c(0.3, 2.7), position = "top") +
  scale_y_log10(breaks = c(5, 6, 10, 20, 30), labels = function(x) paste0(x, "x")) +
  labs(title = "Chad clears the bar; Uganda drops from 3rd to 6th",
       subtitle = "Average cost-effectiveness of AMF nets by programme, multiples of GiveWell's benchmark (higher is better).\nGrey: changes by less than 15%.",
       x = NULL, y = NULL,
       caption = "Source: as chart 1. Nigeria's two programmes share the national UN rate.") +
  theme_post + theme(panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = grid, linewidth = 0.4),
                     axis.text.x.top = element_text(colour = ink, face = "bold", size = 11))
agg_png("analysis/amf-bednets/output/06-slope-gbd-to-un.png", width = 900, height = 900, res = 110, background = surface)
print(p2); invisible(dev.off())
cat("Wrote 05-ranges-gbd-vs-un.png and 06-slope-gbd-to-un.png\n")
