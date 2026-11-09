#' Shared plotting / formatting helpers for `cv_diagnostics.R`.
#'
#' Sourced once from the package-loading chunk (immediately after the
#' `library()` calls), so it may assume `ggplot2`, `khroma`, `ggrepel`,
#' `scales` and the other notebook packages are already attached.  Kept
#' separate from the notebook so the repeated trust palette / trust
#' factor / reference-point geom / interval-coverage plot are defined
#' once rather than re-inlined in every per-method results chunk.

# ── Trust-level palette and factor ──

# Display levels for the per-cell trusted-share classification, shared
# by every calibration / coverage figure (green = all runs trusted,
# yellow = some, red = none).  The level order is fixed so the colour
# mapping is stable across figures.  Renamed 2026-09-08 from
# "all/some/no reps OK" to match the notebook's "trusted %" column.
# The percentage ranges were dropped from the labels 2026-09-14: the
# three-entry legend clipped at the right edge at fig.width = 6, and every
# caption already defines the levels ("green all 100 runs, yellow 1-99,
# red none").
TRUST_LEVELS <- c("all runs trusted", "some runs trusted", "no runs trusted")

# "bright" qualitative trust colours, keyed by TRUST_LEVELS.
TRUST_COLS <- local({
  b <- khroma::colour("bright")(7)
  setNames(c(unname(b[3]), unname(b[4]), unname(b[2])), TRUST_LEVELS)
})

# Classify a per-cell trusted count into the three-level trust factor.
# `n_ok` is the number of trusted runs (or a 0-100 percentage); `n` is the
# total against which "all trusted" is judged (default 100, so a
# percentage can be passed as the single argument).
trust_factor <- function(n_ok, n = 100L) {
  factor(ifelse(n_ok == n, TRUST_LEVELS[1],
         ifelse(n_ok == 0, TRUST_LEVELS[3], TRUST_LEVELS[2])),
         levels = TRUST_LEVELS)
}

# ── Calibration-plot reference-point geom ──

# Grey reference marker linking each point to its (xb, yb) baseline
# (e.g. plain brute-force under gated MM, or standard mixis under
# balanced-alpha mixis).  Returns a list of geoms to add to a ggplot.
# By default the baseline is drawn as a grey open circle.  Two optional
# bare column names refine that:
#
#   shape_by  — map the baseline's shape through the plot's shape scale
#               (typically the base/integrated `kind`), so shape encodes
#               the cell kind and open-vs-filled encodes the method role.
#               The scale must then use fillable symbols (`KIND_SHAPES`),
#               since the open look comes from `fill = NA`.
#   colour_by — map the baseline's colour through the plot's colour
#               scale.  Pass the BASELINE method's own trust column, so
#               the segment shows the change in trust as well as in
#               error; both ends then read on the same palette.
#
# The baseline stays out of the legend in every case.
ref_pt <- function(xb, yb, shape_by, colour_by, colour = "grey55") {
  seg <- geom_segment(aes(xend = {{xb}}, yend = {{yb}}), colour = "grey75",
                      linewidth = 0.3, show.legend = FALSE)
  m <- aes(x = {{xb}}, y = {{yb}})
  if (!missing(shape_by))
    m <- utils::modifyList(m, aes(shape = {{shape_by}}))
  if (!missing(colour_by))
    m <- utils::modifyList(m, aes(colour = {{colour_by}}))
  pars <- list(size = 2, fill = NA, show.legend = FALSE)
  if (missing(shape_by))  pars$shape  <- 1
  if (missing(colour_by)) pars$colour <- colour
  list(seg, do.call(geom_point, c(list(mapping = m), pars)))
}

# ── Cell-kind shape scales ──

# Shape encodes the cell kind in every calibration scatter: circle for a
# base cell, triangle for its integrated counterpart.  Two variants of
# the same symbols: `KIND_SHAPES_SOLID` for figures showing one method
# (no baseline layer), `KIND_SHAPES` for figures that also draw a
# baseline method, whose fillable symbols let the baseline be drawn open
# (`fill = NA`) while the method itself is filled.  Filled/open is thus
# free to encode the method role, and colour stays the trust palette on
# both.
KIND_SHAPES_SOLID <- c(base = 16, integrated = 17)
KIND_SHAPES       <- c(base = 21, integrated = 24)

# ── Base-to-integrated link segments ──

# Pairing key for a base cell and its integrated counterpart: strips the
# self-comparison dagger, then either the display label suffix
# ("sleep_group (int-an)") or the raw id suffix ("sleep_group_int"),
# because the calibration figures differ in which of the two their `cell`
# column carries.
.int_pair_key <- function(cell) {
  k <- sub("\u2020$", "", cell)
  k <- sub(" \\(int-[a-z]+\\)$", "", k)
  sub("_int$", "", k)
}

# Thin segment linking each base cell to its integrated counterpart in a
# calibration scatter, so the per-cell effect of integrating out the
# group parameters is visible.  `d` must carry `cell`; `x` / `y` are the
# panel's aesthetics as bare column names.  A pair is drawn only when
# both members have a finite coordinate in this panel, so a panel whose
# integrated points are absent (e.g. no bias predictor is stored for the
# integrated PSIS+MM and brute-force rows) silently gets no segments, and
# gains them once those columns land.  Returns NULL when nothing is
# drawable, so the layer can be added unconditionally.  Drawn before
# geom_point() so the points sit on top.
int_link <- function(d, x, y, colour = "grey55", linewidth = 0.3) {
  p <- data.frame(key = .int_pair_key(d$cell),
                  is_int = grepl("_int$|\\(int-[a-z]+\\)\u2020?$", d$cell),
                  x = dplyr::pull(d, {{x}}), y = dplyr::pull(d, {{y}}))
  p <- p[is.finite(p$x) & is.finite(p$y), ]
  seg <- merge(p[!p$is_int, c("key", "x", "y")],
               p[p$is_int, c("key", "x", "y")],
               by = "key", suffixes = c("", "end"))
  if (!nrow(seg)) return(NULL)
  geom_segment(data = seg, aes(x = x, y = y, xend = xend, yend = yend),
               inherit.aes = FALSE, colour = colour, linewidth = linewidth)
}

# ── Calibration panels on one log scale ──

# `calib_panels()` draws predicted against realized SD, |bias| and RMSE,
# one point per cell, all three panels on the same log scale, so the reader
# can see whether the SD or the bias drives the RMSE. `d` needs the columns
# mcse, sd, bias_pred, bias, rmse_pred, rmse, trust and kind (base /
# integrated), and `label` if `label_cells` is given; the cells whose
# label is in `label_cells` get a text label. In the |bias| panel, a hollow
# marker shows a bias predictor with the wrong sign (|realized bias| >
# WRONG_SIGN_MIN). Returns a list of three ggplots; the scales from
# `calib_scales()` let other panels share the legend.
WRONG_SIGN     <- "bias predictor has the wrong sign"
WRONG_SIGN_MIN <- 0.1

# ── Figure text size ──

# Base text size of every figure on the page, in pt.  LaTeX scales each
# figure from `fig-width` to `out-width`, so the base_size in R must be
# FIG_PT times that scale.  Axis, legend and label text are 0.9 * FIG_PT.
FIG_PT    <- 8
TEXTWIDTH <- 6.27  # in: a4paper, margin = 1in (predoc2cvdiag.cls)

# base_size that gives FIG_PT on the page for the current knitr chunk
fig_base <- function() {
  # outside a render, knitr still reports fig.width = 7: use the width
  # that preview_fig() sets instead
  if (!isTRUE(getOption("knitr.in.progress")))
    return(FIG_PT * getOption("fig_preview_width", TEXTWIDTH) / TEXTWIDTH)
  w   <- knitr::opts_current$get("fig.width")
  out <- knitr::opts_current$get("out.width")
  if (is.null(w)) return(FIG_PT)
  frac <- 1
  if (!is.null(out)) {
    n <- suppressWarnings(as.numeric(sub("^([0-9.]*).*$", "\\1", out)))
    if (grepl("%", out)) frac <- n / 100
    else if (grepl("linewidth|textwidth", out) && !is.na(n)) frac <- n
  }
  FIG_PT * w / (TEXTWIDTH * frac)
}

# Save a figure as it appears in the paper, without a render. `width` and
# `height` are fig-width and fig-height of its chunk in main.qmd; `out` is
# out-width as a fraction.  Example: preview_fig(fig_mixis_calib, 13, 9)
preview_fig <- function(fig, width, height, out = 1,
                        file = "preview.pdf") {
  old <- options(fig_preview_width = width / out)
  on.exit(options(old))
  set.seed(1)  # as the setup chunk: same ggrepel placement
  ggplot2::ggsave(file, fig(), width = width, height = height,
                  device = grDevices::cairo_pdf)
  invisible(file)
}

# geom_text / geom_label size (mm) for 0.9 * FIG_PT on the page
fig_label_size <- function() 0.9 * fig_base() / ggplot2::.pt

fig_theme <- function(base_size = fig_base())
  theme_minimal(base_size = base_size) +
  theme(axis.text   = element_text(size = rel(0.9)),
        legend.text = element_text(size = rel(0.9)),
        strip.text  = element_text(size = rel(0.9)),
        plot.title  = element_text(size = rel(1), face = "bold"))

# Cell name as shown in every figure: "_group" is shortened to "_grp".
# Apply it only where the name is drawn; the data keep the full names.
cell_lab <- function(x) gsub("_group", "_grp", x, fixed = TRUE)

calib_theme <- function()
  fig_theme() +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        plot.margin = margin(5, 12, 5, 12))

calib_scales <- function(tcol = TRUST_COLS, wrong = TRUE, shapes = TRUE) {
  list(
    scale_colour_manual(values = tcol, drop = FALSE, name = NULL),
    scale_fill_manual(values = c(tcol, setNames("white", WRONG_SIGN)),
                      breaks = if (wrong) WRONG_SIGN else character(0),
                      drop = FALSE, name = NULL),
    scale_shape_manual(values = KIND_SHAPES, drop = FALSE, name = NULL),
    guides(colour = guide_legend(order = 1),
           shape = if (shapes) guide_legend(order = 2, override.aes = list(
             colour = "grey30", fill = "grey30")) else "none",
           fill = if (wrong) guide_legend(order = 3, override.aes = list(
             shape = 21, colour = "grey30")) else "none"))
}

# `label_nudge`: named list of c(x, y) label shifts, in log10 units.
# `bg` (optional, same columns as `d`) is drawn faint behind `d`, for a
# comparison with a second method on the same cells.
calib_panels <- function(d, tcol = TRUST_COLS, shapes = TRUE,
                         label_cells = NULL, label_nudge = NULL,
                         bg = NULL, bg_alpha = 0.2,
                         pair_cells = NULL, pair_nudge = c(-1, 0.8)) {
  cols <- c("mcse", "sd", "abias", "abias_pred", "rmse_pred", "rmse")
  prep <- function(x) dplyr::mutate(x,
    abias = abs(bias), abias_pred = abs(bias_pred),
    wrong = sign(bias) != sign(bias_pred) & abs(bias) > WRONG_SIGN_MIN,
    fill_t = factor(as.character(trust), c(names(tcol), WRONG_SIGN)),
    fill_b = factor(ifelse(wrong %in% TRUE, WRONG_SIGN, as.character(trust)),
                    c(names(tcol), WRONG_SIGN)))
  d <- prep(d)
  if (!is.null(bg)) bg <- prep(bg)
  lim <- range(unlist(rbind(d[, cols], if (!is.null(bg)) bg[, cols])),
               na.rm = TRUE)
  lim[1] <- max(lim[1], 1e-3)
  d[cols] <- lapply(d[cols], pmax, lim[1])
  if (!is.null(bg)) bg[cols] <- lapply(bg[cols], pmax, lim[1])
  brk <- 10^(floor(log10(lim[1])):ceiling(log10(lim[2])))
  lab <- scales::label_number(drop0trailing = TRUE, big.mark = "")
  sc  <- calib_scales(tcol, any(d$wrong, na.rm = TRUE), shapes)
  # `label_cells`: a vector (labels in every panel) or a list with the
  # elements sd, bias and rmse (labels per panel)
  cells_of <- function(p) if (is.list(label_cells)) label_cells[[p]] else label_cells
  # `label_nudge`: a list by label (every panel) or a list with the elements
  # sd, bias and rmse, each a list by label (per panel)
  per_pan <- length(label_nudge) &&
    all(names(label_nudge) %in% c("sd", "bias", "rmse"))
  nudge <- function(cells, i, p) {
    ln <- if (per_pan) label_nudge[[p]] else label_nudge
    vapply(d$label[d$label %in% cells], function(l)
      if (is.null(ln[[l]])) 0 else ln[[l]][i], numeric(1))
  }
  # `pair_cells`: cells in both `d` and `bg` that get one label with a line
  # to each of the two points; a vector (every panel) or a list with the
  # elements sd, bias and rmse. The label sits at the log-scale midpoint of
  # the two points, shifted by `pair_nudge` (log10 units): one c(x, y) for
  # every label, or a list by panel of lists by label (default c(-1, 0.8))
  pair <- function(x, y, p) {
    pc <- if (is.list(pair_cells)) pair_cells[[p]] else pair_cells
    if (is.null(bg) || !length(pc)) return(NULL)
    m <- merge(d[d$label %in% pc, c("label", x, y)],
               bg[bg$label %in% pc, c("label", x, y)],
               by = "label", suffixes = c("_f", "_b"))
    if (!nrow(m)) return(NULL)
    mid <- function(v) 10^((log10(m[[paste0(v, "_f")]]) +
                            log10(m[[paste0(v, "_b")]])) / 2)
    nu <- t(vapply(m$label, function(l) {
      v <- if (is.list(pair_nudge)) pair_nudge[[p]][[l]] else pair_nudge
      if (is.null(v)) c(-1, 0.8) else v
    }, numeric(2)))
    lab <- data.frame(label = cell_lab(m$label), lx = mid(x) * 10^nu[, 1],
                      ly = mid(y) * 10^nu[, 2])
    seg <- rbind(
      data.frame(lab, px = m[[paste0(x, "_f")]], py = m[[paste0(y, "_f")]],
                 col = "black"),
      data.frame(lab, px = m[[paste0(x, "_b")]], py = m[[paste0(y, "_b")]],
                 col = "grey60"))  # line to the faint `bg` point in grey
    list(
      geom_segment(data = seg, aes(x = lx, y = ly, xend = px, yend = py),
                   inherit.aes = FALSE, linewidth = 0.3, colour = seg$col),
      geom_label(data = lab, aes(lx, ly, label = label), inherit.aes = FALSE,
                 size = fig_label_size(), colour = "grey25", fill = "white",
                 linewidth = 0, label.padding = unit(0.1, "lines")))
  }
  pan <- function(x, y, fill, xl, yl, title, ref = NULL, cells = NULL,
                  p = NULL) {
    ggplot(d, aes(.data[[x]], .data[[y]], colour = trust,
                  fill = .data[[fill]], shape = kind)) +
      geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey50") +
      (if (!is.null(ref)) list(
        geom_vline(xintercept = ref, linewidth = 0.25, colour = "grey50"),
        geom_hline(yintercept = ref, linewidth = 0.25, colour = "grey50"))) +
      (if (!is.null(bg)) geom_point(data = bg, size = 2.4, stroke = 0.8,
                                    alpha = bg_alpha)) +
      geom_point(size = 2.4, stroke = 0.8) +
      pair(x, y, p) +
      (if (length(cells)) ggrepel::geom_text_repel(
        data = d[d$label %in% cells, ], aes(label = cell_lab(label)),
        nudge_x = nudge(cells, 1, p), nudge_y = nudge(cells, 2, p),
        colour = "grey25", size = fig_label_size(), max.overlaps = Inf,
        segment.size = 0.3, segment.colour = "black", show.legend = FALSE,
        min.segment.length = 0, box.padding = 1, point.padding = 0.2,
        seed = 1)) +
      scale_x_log10(limits = lim, breaks = brk, labels = lab) +
      scale_y_log10(limits = lim, breaks = brk, labels = lab) +
      coord_equal() + sc +
      (if (fill == "fill_t") guides(fill = "none")) +
      labs(x = xl, y = yl, title = title) + calib_theme()
  }
  list(
    pan("mcse", "sd", "fill_t", "MCSE (nat)", "realized SD (nat)", "SD",
        cells = cells_of("sd"), p = "sd"),
    pan("abias_pred", "abias", "fill_b",
        TeX("$|\\textrm{bias}_{\\textrm{pred}}|$ (nat)"),
        "|realized bias| (nat)", "|bias|", cells = cells_of("bias"), p = "bias"),
    pan("rmse_pred", "rmse", "fill_t",
        TeX("$\\textrm{rmse}_{\\textrm{pred}}$ (nat)"),
        "realized RMSE (nat)", "RMSE", ref = 1, cells = cells_of("rmse"), p = "rmse"))
}

# `arrow_panels()` shows a change per cell: one row per key, an arrow from
# the "from" point to the "to" point, for realized SD, bias and RMSE. `d`
# needs key, end ("from" / "to"), kind, trust, sd, bias, rmse; rows are
# ordered by the RMSE of the "from" point.
# Arrows stop short of the points (gap in transformed units); pairs too
# close for an arrow get none. `bg` (optional, same columns) is drawn faint
# and shifted up by `nudge`, `d` then shifted down by the same amount.
arrow_panels <- function(d, tcol = TRUST_COLS, bg = NULL,
                         nudge = 0.2, bg_alpha = 0.2, bold_keys = NULL) {
  both <- function(x) x[x$key %in% x$key[x$end == "from"] &
                          x$key %in% x$key[x$end == "to"], ]
  d   <- both(d)
  fr  <- d[d$end == "from", ]
  ord <- fr$key[order(fr$rmse)]
  # y labels; the keys in `bold_keys` are set in bold with plotmath
  ylabs <- as.expression(lapply(ord, function(k)
    if (k %in% bold_keys) bquote(bold(.(cell_lab(k)))) else cell_lab(k)))
  if (!is.null(bg)) bg <- both(bg[bg$key %in% ord, ]) else nudge <- 0
  sc  <- calib_scales(tcol, wrong = FALSE)
  db <- function(v, tf, xs, xl, title, ref, ylab) {
    span <- diff(range(tf$transform(c(d[[v]], bg[[v]])), na.rm = TRUE))
    layers <- function(x, dy, alpha) {
      dd <- data.frame(key = x$key, end = x$end, trust = x$trust,
                       kind = x$kind, v = x[[v]])
      seg <- merge(dd[dd$end == "from", c("key", "v")],
                   dd[dd$end == "to", c("key", "v")],
                   by = "key", suffixes = c("0", "1"))
      t0 <- tf$transform(seg$v0); t1 <- tf$transform(seg$v1)
      g <- 0.07 * span / 3 * sign(t1 - t0)
      seg$x <- tf$inverse(t0 + g); seg$xend <- tf$inverse(t1 - g)
      seg <- seg[abs(t1 - t0) > 3 * abs(g), ]
      list(
        geom_segment(data = seg,
                     aes(x = x, xend = xend, y = key, yend = key),
                     colour = "grey55", linewidth = 0.3, alpha = alpha,
                     position = position_nudge(y = dy),
                     arrow = arrow(length = unit(0.25, "cm"),
                                   type = "closed")),
        geom_point(data = dd, aes(v, key, colour = trust, fill = trust,
                                  shape = kind),
                   size = 2.4, stroke = 0.8, alpha = alpha,
                   position = position_nudge(y = dy)))
    }
    ggplot() +
      geom_vline(xintercept = ref, linewidth = 0.25, colour = "grey50") +
      (if (!is.null(bg)) layers(bg, nudge, bg_alpha)) +
      layers(d, -nudge, 1) +
      xs + scale_y_discrete(limits = ord, labels = ylabs) + sc +
      labs(x = xl, y = NULL, title = title) +
      calib_theme() +
      theme(panel.grid.major.y = element_blank(),
            axis.text.y = if (ylab) element_text() else element_blank())
  }
  psl <- scales::pseudo_log_trans(sigma = 0.1, base = 10)
  lg  <- scales::log10_trans()
  rb  <- range(c(d$bias, bg$bias), na.rm = TRUE)
  bb  <- c(-300, -100, -30, -10, -3, -1, 0, 1, 3, 10, 30, 100, 300)
  bb  <- bb[bb >= min(rb[1], 0) * 1.5 - 1e-9 & bb <= max(rb[2], 0) * 1.5 + 1e-9]
  list(
    db("sd", lg, scale_x_log10(), "realized SD (nat)", "SD", 1, TRUE),
    db("bias", psl, scale_x_continuous(trans = psl, breaks = bb),
       "realized bias (nat)", "bias", 0, FALSE),
    db("rmse", lg, scale_x_log10(), "realized RMSE (nat)", "RMSE", 1, FALSE))
}

# `int_panels()`: arrow_panels() from each base cell to its integrated cell.
# `d` (and `bg`) need cell, is_int, kind, trust, sd, bias, rmse.
int_panels <- function(d, tcol = TRUST_COLS, bg = NULL, bold_keys = NULL) {
  prep <- function(x) {
    if (is.null(x)) return(NULL)
    x$key <- .int_pair_key(x$cell)
    x$end <- ifelse(x$is_int, "to", "from")
    x
  }
  arrow_panels(prep(d), tcol, bg = prep(bg),
               bold_keys = bold_keys)
}

# `calib_int_fig()`: top row calib_panels() of the base cells, bottom row
# int_panels(), one shared legend. `d` needs the columns of both, and
# `label` for the cells named in `label_cells`. `bg`: a second method,
# drawn faint behind `d` in both rows.
calib_int_fig <- function(d, tcol = TRUST_COLS, label_cells = NULL,
                          label_nudge = NULL, bg = NULL, bold_keys = NULL,
                          pair_cells = NULL, pair_nudge = c(-1, 0.8)) {
  top <- calib_panels(d[!d$is_int, ], tcol = tcol, shapes = FALSE,
                      label_cells = label_cells, label_nudge = label_nudge,
                      pair_cells = pair_cells, pair_nudge = pair_nudge,
                      bg = if (!is.null(bg)) bg[!bg$is_int, ])
  patchwork::wrap_plots(c(top, int_panels(d, tcol, bg, bold_keys)), ncol = 3,
                        heights = c(1, 1)) +
    plot_layout(guides = "collect") & theme(legend.position = "bottom")
}

# ── Interval-calibration plotting helper ──

# `coverage_plot()` draws the per-cell empirical coverage of the symmetric
# (+/-1.96 mcse, circle) and asymmetric (bias-widened, triangle) intervals
# at nominal 95%, used by every `fig-*-asym` figure.  The two interval
# markers are vertically dodged within each cell row so they don't
# overlap, and each point carries a Wilson 95% score interval computed
# from the per-cell rep count `n` (the binomial denominator), showing the
# Monte-Carlo uncertainty in the coverage estimate from having only ~100
# reps.  `covl` is the long-format table with one row per (cell, interval)
# carrying `coverage`, `n`, `trust`, `ylab` (factor, levels = display
# order), and `interval` (factor symmetric < asymmetric).
.wilson_ci <- function(x, n, z = 1.96) {
  p <- x / n
  d <- 1 + z^2 / n
  ctr <- (p + z^2 / (2 * n)) / d
  hw  <- z / d * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))
  data.frame(lo = pmax(0, ctr - hw), hi = pmin(1, ctr + hw))
}
# Mix colour `col` with white; `f` = share of white (0 keeps `col`).
.mix_white <- function(col, f) {
  n <- max(length(col), length(f))
  m <- grDevices::col2rgb(rep_len(col, n)) / 255
  f <- rep_len(f, n)
  grDevices::rgb(t(sweep(m, 2, 1 - f, "*") + rep(f, each = 3)))
}

coverage_plot <- function(covl, point_size = 3, base_size = fig_base(), dodge = 0.22,
                          lighten = c(symmetric = 0, asymmetric = 0),
                          open_sym = FALSE, bold_cells = NULL,
                          xlim = c(0, 1)) {
  lev <- levels(covl$ylab)
  # y labels; the cells in `bold_cells` (matched on the name before " (")
  # are set in bold with plotmath
  ylabs <- as.expression(lapply(lev, function(l)
    if (sub(" \\(.*$", "", trimws(l)) %in% bold_cells) bquote(bold(.(cell_lab(l)))) else cell_lab(l)))
  covl$ynum   <- as.integer(covl$ylab)
  covl$ydodge <- covl$ynum + ifelse(covl$interval == "asymmetric", dodge, -dodge)
  wci     <- .wilson_ci(round(covl$coverage * covl$n), covl$n)
  covl$lo <- wci$lo
  covl$hi <- wci$hi
  # one colour per trust level and interval type; the symmetric interval
  # gets a paler tint and is drawn last, so it shows on top of the triangle
  ckey <- function(t, i) paste(t, i, sep = "|")
  tcol <- unlist(lapply(names(lighten), function(i)
    setNames(.mix_white(TRUST_COLS, lighten[[i]]), ckey(names(TRUST_COLS), i))))
  covl$ckey <- factor(ckey(covl$trust, covl$interval), levels = names(tcol))
  # symmetric drawn last, so the circle shows on top of the triangle;
  # open_sym: white-filled circle drawn first, below the triangle
  covl <- covl[order(covl$interval != "symmetric", decreasing = !open_sym), ]
  vbrk <- seq(xlim[1], xlim[2], length.out = 5)  # vertical grid lines
  ggplot(covl, aes(coverage, ydodge)) +
    geom_segment(data = data.frame(y = which(trimws(lev) != "")),
                 aes(y = y, yend = y),
                 x = xlim[1], xend = xlim[2], inherit.aes = FALSE,
                 colour = "grey90", linewidth = 0.4) +
    geom_segment(data = expand.grid(x = vbrk), aes(x = x, xend = x),
                 y = 0.4, yend = length(lev) + 0.6, inherit.aes = FALSE,
                 colour = "grey92", linewidth = 0.3) +
    geom_vline(xintercept = 0.95, linetype = 2, colour = "grey50") +
    geom_errorbarh(aes(xmin = lo, xmax = hi, colour = ckey),
                   height = 0, linewidth = 0.4, show.legend = FALSE) +
    geom_point(aes(colour = ckey, shape = interval), size = point_size,
               fill = "white", stroke = if (open_sym) 0.8 else 0.5) +
    scale_colour_manual(values = tcol, drop = FALSE, name = NULL,
                        breaks = ckey(names(TRUST_COLS), "asymmetric"),
                        labels = names(TRUST_COLS)) +
    scale_shape_manual(values = c(symmetric = if (open_sym) 21 else 16,
                                  asymmetric = 17), name = NULL) +
    scale_x_continuous("empirical coverage at nominal 95%",
                       breaks = sort(c(vbrk, 0.95)),
                       labels = scales::label_number(drop0trailing = TRUE),
                       expand = expansion(mult = 0.05),
                       guide = guide_axis(check.overlap = FALSE)) +
    scale_y_continuous(breaks = seq_along(lev), labels = ylabs,
                       limits = c(1, length(lev)),  # blank end rows count too
                       expand = expansion(add = 0.6)) +
    labs(y = NULL) + fig_theme(base_size) +
    theme(panel.grid = element_blank(), plot.margin = margin(6, 14, 6, 6),
          legend.position = "inside", legend.position.inside = c(0.01, 0.01),
          legend.justification = c(0, 0), legend.box = "vertical",
          legend.box.just = "left", legend.spacing.y = unit(0, "pt"),
          legend.background = element_rect(fill = "white", colour = NA),
          legend.box.background = element_rect(fill = "white", colour = NA),
          legend.key = element_rect(fill = "white", colour = NA))
}

# Dotted lines that join a base row (left panel) with the row of its
# integrated cell (right panel).  Left panel: from x = 1 to the panel edge.
# Right panel: from the left panel's edge, across the gap, to the start of
# the row label, then from the label to x = 0.  The gap is the right
# panel's y-axis column (as wide as the longest left label, as patchwork
# aligns the axes) plus the plot margins (14 pt right, 6 pt left).
.link_rows <- function(p, rows, lev, base_size, right, left_lev) {
  lty <- "13"; col <- "grey80"; lwd <- 0.35  # 1 on, 3 off
  # the lines go first in the layer list, so every object is drawn on top
  behind <- function(p, layers) { p$layers <- c(layers, p$layers); p }
  if (!right) return(p)  # the right panel draws the line into the left one
  fs   <- base_size * 0.9                    # fig_theme() axis text
  pad  <- grid::unit(base_size * 0.2 + base_size / 4, "pt")  # margin + tick
  maxw <- max(grid::stringWidth(cell_lab(left_lev)))
  # x0 ends just inside the left panel edge, right of its points at x <= 1
  layers <- lapply(rows, function(r) annotation_custom(grid::segmentsGrob(
    x0 = grid::unit(0, "npc") - pad - maxw - grid::unit(29, "pt"),
    x1 = grid::unit(0, "npc") - pad - grid::stringWidth(cell_lab(trimws(lev[r]))) -
      grid::unit(3, "pt"),
    y0 = grid::unit(0.5, "npc"), y1 = grid::unit(0.5, "npc"),
    gp = grid::gpar(col = col, lty = lty, lwd = lwd * ggplot2::.pt,
                    fontsize = fs)), ymin = r, ymax = r))
  layers <- c(layers, list(annotate("segment", x = -Inf, xend = 0, y = rows,
                                    yend = rows, linetype = lty, colour = col,
                                    linewidth = lwd)))
  behind(p, layers) + coord_cartesian(clip = "off")
}

# Interval coverage with base cells (left panel) and integrated cells (right
# panel) side by side.  `covl` as for coverage_plot() plus a logical
# `is_int`.  Both panels have the same number of rows (blank rows below the
# integrated cells), so the row spacing is equal.  The legend sits in the
# empty part of the right panel's label column, left of its plot area.
# `extra`: optional data frame (ylab, x, trust) drawn as open circles.
coverage_plot_split <- function(covl, point_size = 2.4, base_size = fig_base(),
                                extra = NULL, legend_box = "vertical",
                                dodge = 0.22,
                                lighten = c(symmetric = 0, asymmetric = 0),
                                align_int = FALSE, legend_bottom = FALSE,
                                open_sym = FALSE, bold_cells = NULL) {
  lev_of <- function(d) as.character(levels(droplevels(d$ylab)))
  base_lev <- lev_of(covl[!covl$is_int, ])
  int_lev  <- lev_of(covl[covl$is_int, ])
  link_rows <- integer(0)
  if (align_int) {
    # each integrated cell on the row of its base cell (needs `cell`), labelled
    # with the integration method only; leading spaces keep the labels unique
    b <- covl[!covl$is_int, ]
    base_cell <- b$cell[match(base_lev, as.character(b$ylab))]
    ii <- covl$is_int
    row <- match(sub("_int$", "", covl$cell[ii]), base_cell)
    if (anyNA(row)) stop("integrated cell without a base cell")
    short <- sub("^.*\\((int-[^)]*)\\)", "\\1", as.character(covl$ylab[ii]))
    covl$ylab <- as.character(covl$ylab)
    covl$ylab[ii] <- paste0(strrep(" ", row), short)
    int_lev <- strrep(" ", seq_along(base_lev))
    int_lev[row] <- covl$ylab[ii]
    int_lev <- unique(int_lev)
    link_rows <- sort(unique(row))
    covl$ylab <- factor(covl$ylab, levels = c(base_lev, int_lev))
  }
  n_rows <- max(length(base_lev), length(int_lev))
  xs <- scale_x_continuous("coverage at nominal 95%", breaks = c(0, 0.5, 0.95),
                           labels = c("0", "0.5", "0.95"), limits = c(0, 1),
                           expand = expansion(mult = 0.05))
  panel <- function(d, lev, title, legend) {
    blanks <- strrep(" ", seq_len(n_rows - length(lev)))
    d$ylab <- factor(as.character(d$ylab), levels = c(blanks, lev))
    p <- suppressMessages(
      coverage_plot(d, point_size = point_size, base_size = base_size,
                    dodge = dodge, lighten = lighten,
                    open_sym = open_sym, bold_cells = bold_cells) + xs) +
      labs(title = title)
    if (length(link_rows)) p <- .link_rows(p, link_rows, lev, base_size,
                                           right = identical(lev, int_lev),
                                           left_lev = base_lev)
    if (!is.null(extra)) {
      e <- extra[extra$ylab %in% lev, ]
      e$y <- match(e$ylab, levels(d$ylab))
      p <- p + geom_point(data = e, aes(x, y, colour = trust),
                          inherit.aes = FALSE, shape = 1,
                          size = point_size * 0.75, show.legend = FALSE)
    }
    if (!legend) return(if (legend_bottom)
      p + guides(colour = "none", shape = "none")
      else p + theme(legend.position = "none"))
    # invisible points so that every trust level and interval type has a key
    dummy <- expand.grid(trust = factor(levels(covl$trust), levels(covl$trust)),
                         interval = factor(levels(covl$interval),
                                           levels(covl$interval)))
    dummy$coverage <- 0.5
    dummy$y <- 1
    dummy$ckey <- paste(dummy$trust, "asymmetric", sep = "|")
    p + geom_point(data = dummy, aes(coverage, y, colour = ckey, shape = interval),
                   inherit.aes = FALSE, alpha = 0, size = point_size) +
      guides(colour = guide_legend(order = 1, nrow = if (legend_bottom) 1,
                                   override.aes = list(alpha = 1, shape = 16)),
             shape = guide_legend(order = 2, nrow = if (legend_bottom) 1,
                                  override.aes = list(alpha = 1, fill = "white",
                                    colour = .mix_white(
                                    "grey20", lighten[levels(covl$interval)])))) +
      theme(legend.position = "inside",
            legend.position.inside = c(-0.04, 0.02),
            legend.justification = c(1, 0),
            legend.box = legend_box,
            legend.box.just = if (legend_box == "horizontal") "top" else "left",
            legend.key.size = unit(base_size * 0.9, "pt"),
            legend.spacing.y = unit(2, "pt"),
            legend.margin = margin(0, 0, 0, 0))
  }
  pw <- patchwork::wrap_plots(
    panel(covl[!covl$is_int, ], base_lev, "base cells", FALSE),
    panel(covl[covl$is_int, ], int_lev, "integrated cells", TRUE),
    nrow = 1)
  if (!legend_bottom) return(pw)
  # justification "center" overrides the c(1, 0) of the inside legend
  pw + patchwork::plot_layout(guides = "collect") &
    theme(legend.position = "bottom", legend.box = "horizontal",
          legend.box.just = "center", legend.justification = "center")
}
