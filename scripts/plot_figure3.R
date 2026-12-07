suppressPackageStartupMessages({library(grid); library(dplyr)})
args <- commandArgs(trailingOnly = TRUE)
script <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])
root <- normalizePath(file.path(dirname(script), ".."))
dest <- if (length(args)) args[1] else file.path(root, "figures")
dir.create(dest, recursive = TRUE, showWarnings = FALSE)
FIG_DIR <- dest
rd <- function(name) read.csv(file.path(root, "data", paste0("figure3_", name, ".csv")),
                               check.names = FALSE, stringsAsFactors = FALSE, na.strings = "")
sw <- rd("strata"); dvs <- rd("votes"); pB <- rd("pooled_rows"); rb <- rd("runoff")
stopifnot(all(dvs$n > 0), all(dvs$n == as.integer(dvs$n)))
MORANDI <- list(grey = "#B5B5B5", text = "#2C2C2C", text_sub = "#5A5A5A", line = "#CCCCCC")
COL <- list(H1 = "#5E6E8C", E1 = "#3B8EA5", E2 = "#B08A4E", H2 = "#8F7BB0", surf = "#B5706C", sub = "#4F7FA8", ratio = "#6C8EAA")
fmt <- function(x, d = 2) ifelse(is.na(x), "", formatC(x, format = "f", digits = d))
fci <- function(l, u, d = 2) ifelse(is.na(l), "", paste0("[", fmt(l, d), ", ", fmt(u, d), "]"))
fec <- function(e, l, u, d = 2) ifelse(is.na(e), "", paste0(fmt(e, d), " [", fmt(l, d), ", ", fmt(u, d), "]"))
fi2 <- function(x) ifelse(is.na(x), "–", paste0(formatC(x, format = "f", digits = 2), "%"))
pfmt <- function(p) if (p < 0.001) "< 0.001" else paste("=", formatC(p, format = "f", digits = 3))
FONT <- "Times"

ROW_IN <- 0.30; HEAD_IN <- 0.62; AXIS_IN <- 0.70; TITLE_IN <- 0.35
foot_lines <- function(foot) if (is.null(foot)) 0 else length(strsplit(foot, "\n")[[1]])
fig_height <- function(rows, foot = NULL, title = NULL)
  HEAD_IN + nrow(rows) * ROW_IN + AXIS_IN + 0.20 * foot_lines(foot) + 0.15 + (if (is.null(title)) 0 else TITLE_IN)

FONT <- "Times"            # manuscript figures use a Times-style serif font
EFFECT_LAB <- "RR"         # ratio of resistance proportions, labelled RR and defined in the legend
draw_tf <- function(rows, cols, title = NULL, xlim = c(0.95, 1.15), ticks = c(0.95, 1, 1.05, 1.10, 1.15),
                    xlab = paste0(EFFECT_LAB, " per 1\u00b0C increase in ambient temperature"), forest = c(0.50, 0.68),
                    label_x = 0.03, foot = NULL, fs = 9, low_lab = "Reduced resistance", high_lab = "Increased resistance",
                    scale = "log", newpage = TRUE, tdig = NULL) {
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
    if (!is.na(r$pi_lo))                                   # 95% prediction interval: dashed line (as in the original Figure 2)
      grid.lines(lx(clip(c(r$pi_lo, r$pi_hi))), rep(y, 2), gp = gpar(col = r$col, lwd = 1.1, lty = 2))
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
    grid.text(formatC(tk, format = "f", digits = if (!is.null(tdig)) tdig else if (scale == "log") 2 else 1), lx(tk), y_axis - inch(0.17), gp = gpar(fontsize = fs - 1, col = MORANDI$text))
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


colsF <- function(first, ci) setNames(c(0, 0.300, 0.370, 0.445, 0.795, 0.890, 0.965),
  c(first, "No. of\nestimates", "No. of\nstudies", "No. of data\nsources", ci, "95% PI", "I²"))
FOREST <- c(0.50, 0.71)
XLAB_R <- "Correlation coefficient (r)"
DIRC <- list(up = "#B5706C", down = "#4F7FA8", mix = "#8C8C8C")
mark <- function(x, y, dir, sub, rel, size = 0.105) {
  pch <- if (dir == "▲") 24 else if (dir == "▼") 25 else if (sub == "Null") 21 else if (sub == "Nonlinear") 22 else 23
  cl  <- if (dir == "▲") DIRC$up else if (dir == "▼") DIRC$down else DIRC$mix
  sz  <- if (pch %in% c(21, 22)) size * 0.85 else size
  grid.points(x, y, pch = pch, size = unit(sz, "inches"), gp = gpar(col = cl, fill = if (rel == "Standard") cl else "white", lwd = 1.2))
}

fpct <- function(p, l, u, m = 3) ifelse(is.na(p) | m < 3, "–", paste0(round(100 * p), "% [", round(100 * l), ", ", round(100 * u), "]"))
fP   <- function(p) ifelse(is.na(p), "–", ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))

swA <- sw
GROUPS <- list(list("Environmental samples (ARG abundance or resistant bacteria)", c("E1a", "E1b", "E3-water", "E3-sediment", "E2")),
               list("Clinical isolates (resistant proportion or resistance index)", c("C1", "C2", "C4a", "C3-surface", "C3-subsurface", "C4b-wet", "C4b-drought")))
nA <- sum(sapply(GROUPS, function(g) 1 + length(g[[2]])))
LEG_IN <- 0.95
hSW <- function(n, foot = NULL) TITLE_IN + HEAD_IN + 0.10 + n * ROW_IN + LEG_IN + 0.20 * foot_lines(foot) + 0.15
LIGHT <- list(up = "#E3C6C3", down = "#C5D3E0", mix = "#DADADA")
SHADE <- list(up = c(Low = "#9C5A56", Moderate = "#C99B97", High = "#EED9D7"),
              down = c(Low = "#3E6D95", Moderate = "#8EABC7", High = "#D7E2EC"),
              mix = c(Low = "#707070", Moderate = "#ABABAB", High = "#E2E2E2"))
draw_swim <- function(title = "A", fs = 9, groups = GROUPS, foot = NULL) {
  H <- convertHeight(unit(1, "npc"), "inches", valueOnly = TRUE); inch <- function(v) v / H
  pushViewport(viewport(gp = gpar(fontfamily = FONT)))
  y0 <- 1 - inch(0.12)
  grid.text(title, 0.012, y0, just = c("left", "top"), gp = gpar(fontsize = fs + 9, fontface = "bold", col = MORANDI$text))
  y0 <- y0 - inch(TITLE_IN)
  NMAX <- max(12, ceiling(max(c(sw$Up, sw$Down)[sw$Stratum %in% unlist(lapply(groups, `[[`, 2))]) / 2) * 2)
  cx <- c(lab = 0.03, ts = 0.225, ds = 0.325, mid = 0.545, mx0 = 0.748, pr = 0.910, p = 0.975)
  u  <- 0.175 / NMAX                       # width of one dataset block (same on both sides)
  bh <- inch(ROW_IN * 0.52)
  yh <- y0 - inch(HEAD_IN / 2)
  hdc <- gpar(fontsize = fs, fontface = "bold", col = MORANDI$text, lineheight = 0.95)
  grid.text("Exposure", cx["lab"], yh, just = "left", gp = gpar(fontsize = fs + 1, fontface = "bold", col = MORANDI$text))
  grid.text("Time scale", cx["ts"], yh, just = "left", gp = hdc)
  grid.text("Datasets\n(studies)", cx["ds"], yh, gp = hdc)
  grid.text("Lower resistance", cx["mid"] - 0.012, yh, just = "right", gp = gpar(fontsize = fs + 1, fontface = "bold", col = DIRC$down))
  grid.text("Higher resistance", cx["mid"] + 0.012, yh, just = "left", gp = gpar(fontsize = fs + 1, fontface = "bold", col = DIRC$up))
  grid.text("Inconsistent", cx["mx0"] + 0.035, yh, gp = gpar(fontsize = fs, fontface = "bold", col = "#6E6E6E"))
  grid.text("Higher resistance,\n% of directional\n[95% CI]", cx["pr"], yh, gp = hdc)
  grid.text("Sign test\nP", cx["p"], yh, gp = hdc)
  ytop <- y0 - inch(HEAD_IN); grid.lines(c(0.02, 0.995), rep(ytop, 2), gp = gpar(col = MORANDI$text, lwd = 1.2))
  ytop <- ytop - inch(0.10)
  rh <- inch(ROW_IN); nrow_ <- sum(sapply(groups, function(g) 1 + length(g[[2]]))); ybot <- ytop - nrow_ * rh
  for (k in seq(0, NMAX, by = 2)) for (sgn in c(-1, 1)) grid.lines(rep(cx["mid"] + sgn * k * u, 2), c(ytop, ybot),
                                                                   gp = gpar(col = if (k == 0) MORANDI$grey else "#ECECEC", lwd = if (k == 0) 1.1 else 0.6))
  i <- 0
  for (g in groups) {
    i <- i + 1; y <- ytop - (i - 0.5) * rh
    if (i > 1) grid.lines(c(cx["lab"], 0.995), rep(y + rh * 0.52, 2), gp = gpar(col = MORANDI$line, lty = 3))
    grid.text(g[[1]], cx["lab"] + 0.004, y, just = "left", gp = gpar(fontsize = fs + 0.3, fontface = "bold", col = MORANDI$text))
    for (s in g[[2]]) {
      i <- i + 1; y <- ytop - (i - 0.5) * rh; r <- sw[sw$Stratum == s, ]; stopifnot(nrow(r) == 1)
      d <- dvs %>% filter(Stratum == s)
      grid.text(paste0(r$Exposure, if (isTRUE(as.logical(r$In_meta))) " †" else "", if (s %in% c("C3-surface", "C3-subsurface")) " ‡" else ""),
                cx["lab"] + 0.022, y, just = "left", gp = gpar(fontsize = fs, col = MORANDI$text))
      grid.text(r$Timescale, cx["ts"], y, just = "left", gp = gpar(fontsize = fs - 0.5, col = MORANDI$text_sub))
      grid.text(paste0(r$Datasets, " (", r$Studies, ")"), cx["ds"], y, gp = gpar(fontsize = fs, col = MORANDI$text))
      blocks <- function(dir, sgn, x0, pal) {
        z <- d %>% filter(Direction == dir) %>% mutate(o = match(RoB, c("Low", "Moderate", "High"))) %>% arrange(o)
        stopifnot(all(!is.na(z$o)))
        shades <- rep(z$RoB, z$n)
        for (j in seq_along(shades)) { xl <- x0 + sgn * (j - 1) * u
          grid.rect(xl + sgn * u / 2, y, width = u * 0.92, height = bh, gp = gpar(fill = pal[[shades[j]]], col = "white", lwd = 0.6)) }
        length(shades) }
      nU <- blocks("▲", 1, cx["mid"], SHADE$up); nD <- blocks("▼", -1, cx["mid"], SHADE$down)
      nM <- blocks("◄►", 1, cx["mx0"], SHADE$mix)
      grid.text(nD, cx["mid"] - nD * u - 0.008, y, just = "right", gp = gpar(fontsize = fs, fontface = "bold", col = if (nD) DIRC$down else "#B5B5B5"))
      grid.text(nU, cx["mid"] + nU * u + 0.008, y, just = "left", gp = gpar(fontsize = fs, fontface = "bold", col = if (nU) DIRC$up else "#B5B5B5"))
      grid.text(nM, cx["mx0"] + nM * u + 0.008, y, just = "left", gp = gpar(fontsize = fs, fontface = "bold", col = if (nM) "#6E6E6E" else "#B5B5B5"))
      grid.text(fpct(r$Prop_up, r$Prop_up_L, r$Prop_up_U, r$Up + r$Down), cx["pr"], y, gp = gpar(fontsize = fs, col = MORANDI$text))
      grid.text(fP(r$Sign_test_P), cx["p"], y, gp = gpar(fontsize = fs, col = MORANDI$text))
    }
  }
  grid.lines(c(0.02, 0.995), rep(ybot, 2), gp = gpar(col = MORANDI$text, lwd = 0.8))
  ya <- ybot - inch(0.06)
  grid.lines(c(cx["mid"] - NMAX * u, cx["mid"] + NMAX * u), rep(ya, 2), gp = gpar(col = MORANDI$text))
  for (k in seq(0, NMAX, by = 2)) for (sgn in unique(c(-1, 1))) {
    xx <- cx["mid"] + sgn * k * u
    grid.lines(rep(xx, 2), c(ya, ya - inch(0.05)), gp = gpar(col = MORANDI$text))
    if (!(k == 0 && sgn == -1)) grid.text(k, xx, ya - inch(0.15), gp = gpar(fontsize = fs - 1, col = MORANDI$text)) }
  grid.text("Number of independent datasets (direction under the wetter, higher-flow or warmer condition)", cx["mid"], ya - inch(0.34), gp = gpar(fontsize = fs - 0.5, col = MORANDI$text))
  ly <- ya - inch(0.62); xs <- c(0.03, 0.17, 0.43)
  sw_ <- function(x, cols, lab) { for (k in seq_along(cols)) grid.rect(x + (k - 1) * 0.013, ly, width = 0.012, height = inch(0.13), gp = gpar(fill = cols[k], col = NA))
    grid.text(lab, x + length(cols) * 0.013 + 0.004, ly, just = "left", gp = gpar(fontsize = fs - 1, col = MORANDI$text)) }
  grid.text("Risk of bias:", xs[1], ly, just = "left", gp = gpar(fontsize = fs - 1, fontface = "bold", col = MORANDI$text))
  for (k in 1:3) { lv <- c("Low", "Moderate", "High")[k]
    sw_(xs[1] + 0.075 + (k - 1) * 0.105, c(SHADE$down[[lv]], SHADE$up[[lv]], SHADE$mix[[lv]]), lv) }
  grid.text("Inconsistent: mixed, no difference reported or nonlinear.   † Also pooled in panel B.   ‡ Estimates shown in panel C.", xs[3], ly + inch(0.10), just = "left", gp = gpar(fontsize = fs - 1, col = MORANDI$text))
  grid.text("Directional: datasets with higher or lower resistance.   – Proportion not shown (fewer than 3 directional datasets).",
            xs[3], ly - inch(0.10), just = "left", gp = gpar(fontsize = fs - 1, col = MORANDI$text))
  if (!is.null(foot)) grid.text(foot, 0.02, inch(0.10), just = c("left", "bottom"), gp = gpar(fontsize = fs - 1.5, col = MORANDI$text_sub, lineheight = 1.1))
  popViewport()
}
ch0 <- function(x) ifelse(is.na(x), "", x)

RG <- list(list("Overall", list(c("Average resistance", "All pathogens (average resistance)"))),
           list("Carbapenem resistance", list(c("CRAB", "A. baumannii"), c("CREC", "E. coli"), c("CRKP", "K. pneumoniae"), c("CRPA", "P. aeruginosa"))),
           list("Third-generation cephalosporin resistance", list(c("3GCREC", "E. coli"), c("3GCRKP", "K. pneumoniae"))))
HDR_F <- 0.86; PHE_F <- 1.50; SUB_OFF <- 0.230
nHdrC <- length(RG); nPheC <- sum(sapply(RG, function(g) length(g[[2]])))
draw_runoff <- function(title = "C", fs = 9, foot = NULL) {
  H <- convertHeight(unit(1, "npc"), "inches", valueOnly = TRUE); inch <- function(v) v / H
  pushViewport(viewport(gp = gpar(fontfamily = FONT)))
  y0 <- 1 - inch(0.12)
  grid.text(title, 0.012, y0, just = c("left", "top"), gp = gpar(fontsize = fs + 9, fontface = "bold", col = MORANDI$text))
  y0 <- y0 - inch(TITLE_IN)
  cx <- c(lab = 0.03); xl <- c(0.6, 3.6)
  PAN <- list(Surface = list(f = c(0.290, 0.500), t = 0.585, col = COL$surf, name = "Surface runoff"),
              `Sub-surface` = list(f = c(0.660, 0.870), t = 0.945, col = COL$sub, name = "Sub-surface runoff"))
  lx <- function(v, f) f[1] + (log(pmin(pmax(v, xl[1]), xl[2])) - log(xl[1])) / (log(xl[2]) - log(xl[1])) * diff(f)
  yh <- y0 - inch(HEAD_IN / 2)
  grid.text("Runoff, one study [51], not pooled", cx["lab"], yh, just = "left", gp = gpar(fontsize = fs + 1, fontface = "bold", col = MORANDI$text))
  for (P in PAN) {
    grid.text(P$name, mean(P$f), yh + inch(0.10), gp = gpar(fontsize = fs + 0.5, fontface = "bold", col = P$col))
    grid.lines(P$f, rep(yh - inch(0.04), 2), gp = gpar(col = P$col, lwd = 1.6))
    grid.text("OR (95% CrI)", P$t, yh, gp = gpar(fontsize = fs, fontface = "bold", col = MORANDI$text)) }
  ytop <- y0 - inch(HEAD_IN); grid.lines(c(0.02, 0.99), rep(ytop, 2), gp = gpar(col = MORANDI$text, lwd = 1.2))
  rh <- inch(ROW_IN); y <- ytop; first <- TRUE
  for (g in RG) {
    overall <- g[[1]] == "Overall"
    if (!first) grid.lines(c(cx["lab"], 0.99), rep(y, 2), gp = gpar(col = MORANDI$line, lty = 3)); first <- FALSE
    yc <- y - HDR_F * rh / 2; y <- y - HDR_F * rh
    grid.text(g[[1]], cx["lab"] + 0.004, yc, just = "left", gp = gpar(fontsize = fs + 0.3, fontface = "bold", col = MORANDI$text))
    for (pi_ in seq_along(g[[2]])) { p <- g[[2]][[pi_]]
      ph <- PHE_F * rh; ym <- y - ph / 2
      if (overall) grid.rect(0.505, ym, width = 0.97, height = ph, gp = gpar(fill = "#F1F1EE", col = NA))
      if (pi_ > 1) grid.lines(c(cx["lab"] + 0.020, 0.99), rep(y, 2), gp = gpar(col = "#E4E4E4", lwd = 0.6))
      sp <- grepl("^[A-Z]\\. [a-z]", p[2])
      grid.text(p[2], cx["lab"] + 0.022, ym, just = "left", gp = gpar(fontsize = fs, fontface = if (overall) "bold" else if (sp) "italic" else "plain", col = MORANDI$text))
      for (rg in c("Global", "Europe")) {
        ys <- ym + (if (rg == "Global") 1 else -1) * SUB_OFF * ph; pch <- if (rg == "Global") 21 else 24
        for (nm in names(PAN)) { P <- PAN[[nm]]; z <- rb %>% filter(Phenotype == p[1], Reg == rg, Runoff == nm); stopifnot(nrow(z) == 1)
          grid.lines(lx(c(z$lo, z$hi), P$f), rep(ys, 2), gp = gpar(col = P$col, lwd = if (overall) 2.2 else 1.6))
          grid.points(lx(z$est, P$f), ys, pch = pch, size = unit(if (overall) 0.115 else 0.095, "inches"),
                      gp = gpar(col = P$col, fill = if (z$sig) P$col else "white", lwd = 1.3))
          grid.points(P$t - 0.060, ys, pch = pch, size = unit(0.065, "inches"), gp = gpar(col = MORANDI$text_sub, fill = "white", lwd = 0.9))
          grid.text(fec(z$est, z$lo, z$hi), P$t + 0.004, ys, gp = gpar(fontsize = fs - 0.5, fontface = if (overall) "bold" else "plain", col = MORANDI$text)) }
      }
      y <- y - ph
    }
  }
  ybot <- y; y_axis <- ybot - inch(0.08)
  grid.lines(c(0.02, 0.99), rep(ybot, 2), gp = gpar(col = MORANDI$text, lwd = 0.8))
  for (P in PAN) {
    grid.lines(rep(lx(1, P$f), 2), c(ytop, ybot), gp = gpar(col = MORANDI$grey, lty = 2, lwd = 1.1))
    grid.lines(P$f, rep(y_axis, 2), gp = gpar(col = MORANDI$text))
    for (tk in c(0.6, 1, 1.5, 2.5, 3.5)) { grid.lines(rep(lx(tk, P$f), 2), c(y_axis, y_axis - inch(0.06)), gp = gpar(col = MORANDI$text))
      grid.text(formatC(tk, format = "f", digits = 1), lx(tk, P$f), y_axis - inch(0.17), gp = gpar(fontsize = fs - 1, col = MORANDI$text)) }
    grid.text("OR per 100 mm (log scale)", mean(P$f), y_axis - inch(0.37), gp = gpar(fontsize = fs - 0.5, col = MORANDI$text)) }
  items <- list(list(21, "#8A8A8A", "white", "Global data"), list(24, "#8A8A8A", "white", "EARS-Net subset (Europe)"),
                list(21, "#8A8A8A", "#8A8A8A", "Filled: 95% CrI excludes 1"), list(21, "#8A8A8A", "white", "Open: 95% CrI includes 1"))
  kx <- c(0.035, 0.165); ky <- y_axis - inch(c(0.17, 0.37))
  for (k in seq_along(items)) { it <- items[[k]]; xx <- kx[(k - 1) %/% 2 + 1]; yy <- ky[(k - 1) %% 2 + 1]
    grid.points(xx, yy, pch = it[[1]], size = unit(0.10, "inches"), gp = gpar(col = it[[2]], fill = it[[3]], lwd = 1.3))
    grid.text(it[[4]], xx + 0.009, yy, just = "left", gp = gpar(fontsize = fs - 1.5, col = MORANDI$text)) }
  if (!is.null(foot)) grid.text(foot, 0.02, inch(0.10), just = c("left", "bottom"), gp = gpar(fontsize = fs - 1.5, col = MORANDI$text_sub, lineheight = 1.1))
  popViewport()
}
hC <- function(foot = NULL) TITLE_IN + HEAD_IN + (nHdrC * HDR_F + nPheC * PHE_F) * ROW_IN + 0.08 + 0.52 + 0.20 * foot_lines(foot) + 0.10
W <- 12.5
ROW_IN_SUPP <- ROW_IN; ROW_IN <- 0.27        # slightly tighter rows for the main figure only
hA <- hSW(nA); hBp <- fig_height(pB, title = "B"); hCm <- hC()
draw_main <- function() {
  grid.newpage()
  pushViewport(viewport(y = 1, height = unit(hA, "inches"), just = "top")); draw_swim("A"); popViewport()
  pushViewport(viewport(y = unit(hCm + hBp, "inches"), height = unit(hBp, "inches"), just = "top"))
  draw_tf(pB, colsF("Environmental water (ARG absolute abundance)", "r (95% CI)"), title = "B", scale = "linear", xlim = c(-1, 1), ticks = c(-1, -0.5, 0, 0.5, 1),
          xlab = XLAB_R, forest = FOREST, low_lab = "Negative correlation", high_lab = "Positive correlation", newpage = FALSE); popViewport()
  pushViewport(viewport(y = 0, height = unit(hCm, "inches"), just = "bottom")); draw_runoff("C"); popViewport()
}
save_dev <- function(name, w, h, fun) {
  if (capabilities("cairo")) cairo_pdf(file.path(FIG_DIR, paste0(name, ".pdf")), width = w, height = h) else pdf(file.path(FIG_DIR, paste0(name, ".pdf")), width = w, height = h)
  fun(); dev.off()
  png(file.path(FIG_DIR, paste0(name, ".png")), width = w, height = h, units = "in", res = 600); fun(); dev.off()
}

save_dev("Figure3", W, hA + hBp + hCm, draw_main)
