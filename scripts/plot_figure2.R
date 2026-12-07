#!/usr/bin/env Rscript
suppressPackageStartupMessages(library(grid))
args <- commandArgs(trailingOnly = TRUE)
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- normalizePath(file.path(dirname(script), ".."))
dest <- if (length(args)) args[1] else file.path(root, "figures")
dir.create(dest, recursive = TRUE, showWarnings = FALSE)
read_rows <- function(name) read.csv(file.path(root, "data", paste0("figure2_", name, ".csv")),
                                     check.names = FALSE, stringsAsFactors = FALSE, na.strings = "")
pa_rows <- read_rows("pa_rows"); pb_rows <- read_rows("pb_rows"); pc_rows <- read_rows("pc_rows")
footF2 <- paste(readLines(file.path(root, "data", "figure2_note.txt"), warn = FALSE), collapse = "\n")
MORANDI <- list(grey = "#B5B5B5", text = "#2C2C2C", text_sub = "#5A5A5A", line = "#CCCCCC")
ROW_IN <- 0.30; HEAD_IN <- 0.62; AXIS_IN <- 0.70; TITLE_IN <- 0.35
foot_lines <- function(foot) if (is.null(foot)) 0 else length(strsplit(foot, "\n")[[1]])
fig_height <- function(rows, foot = NULL, title = NULL)
  HEAD_IN + nrow(rows) * ROW_IN + AXIS_IN + 0.20 * foot_lines(foot) + 0.15 + (if (is.null(title)) 0 else TITLE_IN)

FONT <- "Times"            # manuscript figures use a Times-style serif font
EFFECT_LAB <- "RR"         # ratio of resistance proportions, labelled RR and defined in the legend
draw_tf <- function(rows, cols, title = NULL, xlim = c(0.95, 1.15), ticks = c(0.95, 1, 1.05, 1.10, 1.15),
                    xlab = paste0(EFFECT_LAB, " per 1\u00b0C increase in ambient temperature"), forest = c(0.50, 0.68),
                    label_x = 0.03, foot = NULL, fs = 9, low_lab = "Reduced resistance", high_lab = "Increased resistance",
                    scale = "log", newpage = TRUE) {
  if (newpage) grid.newpage()
  H <- convertHeight(unit(1, "npc"), "inches", valueOnly = TRUE); inch <- function(v) v / H   # inches -> npc (vertical)
  pushViewport(viewport(gp = gpar(fontfamily = FONT)))
  y0 <- 1 - inch(0.12)
  if (!is.null(title)) { grid.text(title, 0.012, y0, just = c("left", "top"),
                                   gp = gpar(fontsize = fs + 9, fontface = "bold", col = MORANDI$text)); y0 <- y0 - inch(TITLE_IN) }
  yh <- y0 - inch(HEAD_IN / 2)                                  # column-header centre
  grid.text(names(cols)[1], label_x, yh, just = "left", gp = gpar(fontsize = fs + 1, fontface = "bold", col = MORANDI$text))
  for (j in 2:length(cols))
    grid.text(names(cols)[j], cols[j], yh, gp = gpar(fontsize = fs, fontface = "bold", col = MORANDI$text, lineheight = 0.95))
  ytop <- y0 - inch(HEAD_IN)
  grid.lines(c(0.02, 0.99), rep(ytop, 2), gp = gpar(col = MORANDI$text, lwd = 1.2))
  n <- nrow(rows); rh <- inch(ROW_IN); ybot <- ytop - n * rh
  y_axis <- ybot - inch(0.08)
  tr <- if (scale == "log") log else function(v) v
  null_v <- if (scale == "log") 1 else 0
  lx <- function(v) forest[1] + (tr(pmin(pmax(v, xlim[1]), xlim[2])) - tr(xlim[1])) /
                                (tr(xlim[2]) - tr(xlim[1])) * diff(forest)
  bw <- unit(0.095, "inches")
  for (i in seq_len(n)) {
    r <- rows[i, ]; y <- ytop - (i - 0.5) * rh
    if (r$type == "spacer") next
    if (r$type == "header") {
      grid.text(r$label, label_x, y, just = "left", gp = gpar(fontsize = fs + 0.5,
                fontface = if (grepl("^(A|E|K|P|S)\\. [a-z]", r$label)) "bold.italic" else "bold", col = MORANDI$text))
      grid.lines(c(label_x, 0.99), rep(y - rh * 0.42, 2), gp = gpar(col = MORANDI$line, lty = 3)); next
    }
    if (r$type == "group") {                       # subgroup heading (second level), separated by a dotted rule above
      if (i > 1) grid.lines(c(label_x, 0.99), rep(y + rh * 0.52, 2), gp = gpar(col = MORANDI$line, lty = 3))
      grid.text(r$label, label_x + 0.008, y, just = "left", gp = gpar(fontsize = fs + 0.3, fontface = "bold", col = MORANDI$text)); next
    }
    if (r$type == "pnote") {                       # P for subgroup difference, under the effect column
      grid.text(r$label, cols[grep("CI", names(cols))[1]], y, gp = gpar(fontsize = fs - 0.5, fontface = "italic", col = MORANDI$text)); next
    }
    if (r$type == "note") {
      grid.text(r$label, label_x + 0.02, y, just = "left", gp = gpar(fontsize = fs - 1, fontface = "italic", col = MORANDI$text_sub)); next
    }
    face <- if (r$type == "pooled" || (!is.null(r$bold) && isTRUE(as.logical(r$bold)))) "bold" else "plain"
    indent <- if (!is.null(r$indent) && !is.na(r$indent)) as.numeric(r$indent) else 0.015
    lab_face <- if (grepl("^(A|E|K|P|S)\\. [a-z]", r$label)) (if (face == "bold") "bold.italic" else "italic") else face   # species in italics
    grid.text(r$label, label_x + indent, y, just = "left", gp = gpar(fontsize = fs, fontface = lab_face, col = MORANDI$text))
    for (j in 2:length(cols)) {
      v <- r[[names(cols)[j]]]
      if (!is.null(v) && !is.na(v)) grid.text(v, cols[j], y, gp = gpar(fontsize = fs, fontface = face, col = MORANDI$text))
    }
    if (is.na(r$est)) next
    clip <- function(v) pmin(pmax(v, xlim[1]), xlim[2])
    ar <- arrow(length = unit(0.06, "inches"), type = "closed")
    if (!is.na(r$pi_lo)) {                                 # 95% prediction interval: dashed line (as in the original Figure 2)
      grid.lines(lx(clip(c(r$pi_lo, r$pi_hi))), rep(y, 2), gp = gpar(col = r$col, lwd = 1.1, lty = 2))
      # open arrow heads when the prediction interval runs beyond the axis, so that it is not hidden by the 95% CI line
      arp <- arrow(length = unit(0.05, "inches"), type = "open")
      if (r$pi_lo < xlim[1]) grid.lines(c(lx(xlim[1]) + 0.010, lx(xlim[1])), rep(y, 2), arrow = arp, gp = gpar(col = r$col, lwd = 1.1))
      if (r$pi_hi > xlim[2]) grid.lines(c(lx(xlim[2]) - 0.010, lx(xlim[2])), rep(y, 2), arrow = arp, gp = gpar(col = r$col, lwd = 1.1))
    }
    if (r$type == "pooled") {
      dh <- rh * 0.24
      grid.polygon(lx(clip(c(r$lo, r$est, r$hi, r$est))), y + c(0, dh, 0, -dh), gp = gpar(fill = r$col, col = r$col))
      if (r$lo < xlim[1]) grid.lines(c(lx(xlim[1]) + 0.012, lx(xlim[1])), rep(y, 2), arrow = ar, gp = gpar(col = r$col, fill = r$col, lwd = 1.6))
      if (r$hi > xlim[2]) grid.lines(c(lx(xlim[2]) - 0.012, lx(xlim[2])), rep(y, 2), arrow = ar, gp = gpar(col = r$col, fill = r$col, lwd = 1.6))
    } else {                                                # main figure: point marker (diamond = pooled; square = single study) with 95% CI line
      grid.lines(lx(clip(c(r$lo, r$hi))), rep(y, 2), gp = gpar(col = r$col, lwd = 2.4))
      if (r$lo < xlim[1]) grid.lines(c(lx(xlim[1]) + 0.012, lx(xlim[1])), rep(y, 2), arrow = ar, gp = gpar(col = r$col, fill = r$col, lwd = 2.4))
      if (r$hi > xlim[2]) grid.lines(c(lx(xlim[2]) - 0.012, lx(xlim[2])), rep(y, 2), arrow = ar, gp = gpar(col = r$col, fill = r$col, lwd = 2.4))
      sz <- if (!is.null(r$size) && !is.na(r$size)) r$size else 1
      if (r$type == "diamond") {
        hw <- convertWidth(unit(0.085, "inches"), "npc", valueOnly = TRUE); hh <- convertHeight(unit(0.085, "inches"), "npc", valueOnly = TRUE)
        grid.polygon(lx(clip(r$est)) + c(-hw, 0, hw, 0), y + c(0, hh, 0, -hh), gp = gpar(fill = r$col, col = r$col))
      } else grid.rect(lx(clip(r$est)), y, width = bw * sz, height = bw * sz, gp = gpar(fill = r$col, col = r$col))
    }
  }
  grid.lines(rep(lx(null_v), 2), c(ytop, y_axis), gp = gpar(col = MORANDI$grey, lty = 2, lwd = 1.1))
  grid.lines(forest, rep(y_axis, 2), gp = gpar(col = MORANDI$text))
  for (tk in ticks) {
    grid.lines(rep(lx(tk), 2), c(y_axis, y_axis - inch(0.06)), gp = gpar(col = MORANDI$text))
    grid.text(if (scale == "log") formatC(tk, format = "f", digits = 2) else format(tk, trim = TRUE), lx(tk), y_axis - inch(0.17), gp = gpar(fontsize = fs - 1, col = MORANDI$text))
  }
  grid.text(xlab, mean(forest), y_axis - inch(0.40), gp = gpar(fontsize = fs, col = MORANDI$text))
  ya <- y_axis - inch(0.58)
  grid.lines(c(lx(null_v) - 0.006, lx(null_v) - 0.045), rep(ya, 2), arrow = arrow(length = unit(0.06, "inches"), type = "closed"),
             gp = gpar(col = MORANDI$text_sub, fill = MORANDI$text_sub, lwd = 0.8))
  grid.lines(c(lx(null_v) + 0.006, lx(null_v) + 0.045), rep(ya, 2), arrow = arrow(length = unit(0.06, "inches"), type = "closed"),
             gp = gpar(col = MORANDI$text_sub, fill = MORANDI$text_sub, lwd = 0.8))
  grid.text(low_lab, lx(null_v) - 0.05, ya, just = "right", gp = gpar(fontsize = fs - 1, col = MORANDI$text_sub))
  grid.text(high_lab, lx(null_v) + 0.05, ya, just = "left", gp = gpar(fontsize = fs - 1, col = MORANDI$text_sub))
  if (!is.null(foot)) grid.text(foot, 0.02, inch(0.10), just = c("left", "bottom"),
                                gp = gpar(fontsize = fs - 1.5, col = MORANDI$text_sub, lineheight = 1.1))
  popViewport()
}

colsF <- function(first, ci = "RR (95% CI)") setNames(
  c(0, 0.300, 0.370, 0.445, 0.795, 0.890, 0.965),
  c(first, "No. of\nestimates", "No. of\nstudies", "No. of data\nsources", ci, "95% PI", "I²"))
FOREST <- c(0.50, 0.71)
lowl <- "Lower resistance"; highl <- "Higher resistance"
xlabR <- "RR per 1°C increase in ambient temperature"
xlabB <- "β per 1°C increase in ambient temperature (percentage points)"
hA <- fig_height(pa_rows, title = "A"); hB <- fig_height(pb_rows, title = "B")
hC <- fig_height(pc_rows, footF2, title = "C"); W <- 12.5
draw_main <- function() {
  grid.newpage()
  pushViewport(viewport(y = 1, height = unit(hA, "inches"), just = "top"))
  draw_tf(pa_rows, colsF("Ambient temperature"), title = "A", xlim = c(0.90, 1.25), ticks = c(0.90, 0.95, 1, 1.05, 1.10, 1.25),
          forest = FOREST, xlab = xlabR, low_lab = lowl, high_lab = highl, newpage = FALSE); popViewport()
  pushViewport(viewport(y = unit(hC + hB, "inches"), height = unit(hB, "inches"), just = "top"))
  draw_tf(pb_rows, colsF("Ambient temperature (absolute scale)", "\u03b2 (95% CI)"), title = "B", scale = "linear", xlim = c(-3, 3),
          ticks = c(-3, -2, -1, 0, 1, 2, 3), forest = FOREST, xlab = xlabB, low_lab = lowl, high_lab = highl, newpage = FALSE); popViewport()
  pushViewport(viewport(y = 0, height = unit(hC, "inches"), just = "bottom"))
  draw_tf(pc_rows, colsF("Subgroup"), title = "C", xlim = c(0.85, 1.30), ticks = c(0.85, 0.90, 1, 1.10, 1.20, 1.30),
          forest = FOREST, xlab = xlabR, low_lab = lowl, high_lab = highl, foot = footF2, newpage = FALSE); popViewport()
}

pdf(file.path(dest, "Figure2.pdf"), width = W, height = hA + hB + hC)
draw_main(); dev.off()
png(file.path(dest, "Figure2.png"), width = W, height = hA + hB + hC, units = "in", res = 300)
draw_main(); dev.off()
