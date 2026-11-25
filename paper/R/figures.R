## Figures for the Results section of main.qmd.
##
## The code is copied from the notebook cv_diagnostics.R
## (repository wip, casestudies/cv_diagnostics, commit 504f8aa).
## The data in ../data/ are the notebook's precomputed/*.rds files.
## Each fig_*() function returns one ggplot/patchwork object.
## Keep the code in step with the notebook: copy, do not rewrite.

library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)
library(scales)
library(latex2exp)
library(khroma)
library(patchwork)
library(ggrepel)
theme_set(bayesplot::theme_default(base_family = "sans", base_size = 14))

if (!exists("PRE")) PRE <- "data"
source(file.path(dirname(PRE), "R", "helpers.R"))

## ---- shared objects (notebook lines 205, 279, 1678-1720) ----
refsum <- readRDS(file.path(PRE, "reference_summary.rds"))
.am_prose <- readRDS(file.path(PRE, "audit_methods.rds"))
cell_meta <- tibble::tribble(
  ~cell,                                            ~label,         ~family,                         ~p,    ~hier, ~misspec,
  "sleep",                                          "sleep",        "Gaussian hier.",                42,    "yes", "yes",
  "sleep_t",                                        "sleep_t",      "Student-t hier.",               43,    "yes", "no",
  "nabiximols",                                     "nabiximols",   "beta-binomial",                 114,   "yes", "no",
  "voice",                                          "voice",        "Gaussian + horseshoe",          626,   "no",  "no",
  "roaches",                                        "roaches",      "Poisson, (1|obs)",              267,   "yes", "no",
  "roaches_nb",                                     "roaches_nb",   "neg-binomial",                  5,     "no",  "no",
  "roaches_p",                                      "roaches_p",    "Poisson",                       4,     "no",  "yes",
  "student_r2d2",                                   "student_r2d2", "Gaussian + R2D2",               55,    "no",  "no",
  "phase2a",                                        "phase2a",      "Poisson, rigid 4-param",        4,     "no",  "yes",
  "phase3",                                         "phase3",       "linear regression",             32,    "no",  "no",
  "Mh_data-Mh_model",                               "Mh",           "capture-recapture (Bernoulli)", 388,   "yes", "no",
  "Mtbh_data-Mtbh_model",                           "Mtbh",         "capture-recapture",             154,   "yes", "no",
  "Mth_data-Mth_model",                             "Mth",          "capture-recapture",             394,   "yes", "no",
  "lsat_data-lsat_model",                           "lsat",         "Rasch / ordinal",               1006,  "yes", "no",
  "mcycle_gp-accel_gp",                             "mcycle_gp",    "GP regression",                 66,    "no",  "no",
  "sleep_group",                                    "sleep_group",  "Gaussian LOGO (analytic int.)", 42,    "yes", "no",
  "sleep_t_group",                                  "sleep_t_group","Student-t LOGO (quadr.)",       43,    "yes", "no",
  "nabiximols_group",                               "nabiximols_group","beta-binomial LOGO (quadr.)",114,   "yes", "no",
  "verbagg_group",                                  "verbagg_group","ordered-logistic LOGO (Laplace)",1601, "yes", "no",
  "gcse_n_group",                                   "gcse_n_group", "Gaussian LOGO (analytic int.)", 152,   "yes", "no",
  "gcse_bb_group",                                  "gcse_bb_group","beta-binomial LOGO (quadr.)",   77,    "yes", "no",
  "bangladesh_group",                               "bangladesh_group","Bernoulli LOGO (Laplace)",   125,   "yes", "no",
  "pupil_group",                                    "pupil_group",  "Gaussian LOGO (analytic int.)", 46,    "yes", "no",
  "pupil_sigma_group",                              "pupil_sigma_group","distributional-Gaussian LOGO",67,  "yes", "no"
)

## Integrated cells inherit the base cell's metadata; the label gains
## the integration-mode suffix "(int-an)" / "(int-qu)" / "(int-srqis)".
## The mode annotations move out of the base Family strings, since
## integration is now a cell property, not a family property.
cell_meta$family <- sub(" \\((analytic int\\.|quadr\\.|Laplace)\\)", "",
                        cell_meta$family)
.int_modes <- refsum$cells[!is.na(refsum$cells$int_mode),
                           c("cell", "int_mode")]
.int_modes$base <- sub("_int$", "", .int_modes$cell)
.cm_int <- merge(.int_modes, cell_meta, by.x = "base", by.y = "cell")
cell_meta <- rbind(cell_meta, data.frame(
  cell = .cm_int$cell,
  label = sprintf("%s (int-%s)", .cm_int$label, .cm_int$int_mode),
  family = .cm_int$family, p = .cm_int$p, hier = .cm_int$hier,
  misspec = .cm_int$misspec, stringsAsFactors = FALSE))

## ---- PSIS tables (notebook lines 2501-2530, 2767-2786) ----
.psis_pr <- readRDS(file.path(PRE, "psis_per_rep.rds"))
psis_tab <- .psis_pr |>
  dplyr::group_by(scope, cell, method) |>
  dplyr::summarise(mcse = mean(mcse), sd = stats::sd(err),
                   bias_pred = mean(bias_pred), bias = mean(err),
                   rmse = sqrt(mean(err^2)),
                   trusted = round(100 * mean(trusted)),
                   is_int = any(is_int), circular = any(circular),
                   .groups = "drop") |>
  ## Cell-level override (2026-08-06): where the re-run sweeps carry the
  ## genuine truncGPD Jensen predictor for the integrated arm (currently
  ## sleep + nabiximols intloo; more cells as their re-runs land), use
  ## it in place of the leading-order IS Jensen term; the per-rep trust
  ## shares keep the IS Jensen term until the per-rep files sync.
  dplyr::left_join(
    .am_prose |>
      dplyr::filter(method == "psis", S == 4000, is_int %in% TRUE) |>
      dplyr::transmute(cell, bp_audit = tot_bias_pred_hyb),
    by = "cell") |>
  dplyr::mutate(bias_pred = dplyr::coalesce(bp_audit, bias_pred),
                bp_audit = NULL,
                rmse_pred = sqrt(bias_pred^2 + mcse^2)) |>
  dplyr::left_join(cell_meta[, c("cell", "label")], by = "cell") |>
  ## the dagger marks the self-comparing (cell, method) pair -- here the
  ## psis row scored against a reference that is the same estimator
  dplyr::mutate(cell = dplyr::coalesce(label, cell),
                cell = ifelse(circular, paste0(cell, "\u2020"), cell)) |>
  dplyr::arrange(factor(scope, levels = c("LOO", "LOGO")), cell)
.psis_trustf <- function(trusted) trust_factor(trusted)
.psis_tcol <- TRUST_COLS
.psismm_pr <- readRDS(file.path(PRE, "psis_mm_per_rep.rds"))
## plain-PSIS trusted % on the same cells, so the table shows which cells
## the MM k_w diagnostic upgrades from untrusted PSIS to trusted.  Base
## cells: the same loobench fits as PSIS + MM (`psis_err` rows; plain PSIS
## rule = no fold with k_psis > 0.7 AND plain rmse_pred_r < 1).
## Integrated cells: psis_per_rep (trust diagnostic (c)).
.psis_same <- .psismm_pr |>
  dplyr::filter(!is.na(psis_err)) |>
  dplyr::mutate(err = psis_err,
                trusted = n_fired == 0 &
                  dplyr::coalesce(psis_rmse_pred_r, Inf) < 1)
.psis_trust_in_mm <- dplyr::bind_rows(
  .psis_same |> dplyr::group_by(cell) |>
    dplyr::summarise(psis_trusted = round(100 * mean(trusted)),
                     .groups = "drop"),
  readRDS(file.path(PRE, "psis_per_rep.rds")) |>
    dplyr::filter(method == "psis", !cell %in% unique(.psis_same$cell)) |>
    dplyr::group_by(cell) |>
    dplyr::summarise(psis_trusted = round(100 * mean(trusted)),
                     .groups = "drop"))

## ---- balanced MixIS data and plot (notebook lines 3382-3482) ----
.mb_cal <- local({
  THR <- 1
  su <- readRDS(file.path(PRE, "mixis_bal_summary.rds"))
  pr <- readRDS(file.path(PRE, "mixis_bal_per_rep.rds")) |>
    dplyr::group_by(cell) |>
    dplyr::summarise(n_ok = sum(dplyr::coalesce(rmse_pred_r, mcse) < THR),
                     n = dplyr::n(), .groups = "drop")
  lab_of <- function(x) dplyr::coalesce(
    cell_meta$label[match(x, cell_meta$cell)], sub("(_data-|-).*$", "", x))
  gd <- su |>
    dplyr::left_join(pr, by = "cell") |>
    dplyr::mutate(label = lab_of(cell),
      trust = trust_factor(n_ok, n),
      kind = factor(ifelse(is_int %in% TRUE, "integrated", "base"),
                    levels = c("base", "integrated")))
  bd <- readRDS(file.path(PRE, "audit_methods.rds")) |>
    dplyr::filter(method == "mixis", S == 4000) |>
    dplyr::select(cell, mcse_b = tot_mcse, sd_b = tot_sd,
                  bp_b = tot_bias_pred_hyb, bias_b = tot_bias,
                  rp_b = rmse_pred, rmse_b = tot_rmse)
  ## the baseline's OWN trust, on the same diagnostic and palette as the
  ## balanced one (@fig-mixis-calib), so a link that changes colour is a
  ## cell whose trust balancing changed
  bt <- readRDS(file.path(PRE, "per_rep_diagnostics.rds")) |>
    dplyr::filter(method == "mixis", S == 4000) |>
    dplyr::group_by(cell) |>
    dplyr::summarise(n_ok_b = sum(dplyr::coalesce(rmse_pred_r, mcse) < THR),
                     n_b = dplyr::n(), .groups = "drop") |>
    dplyr::mutate(trust_std = trust_factor(n_ok_b, n_b)) |>
    dplyr::select(cell, trust_std)
  gd |>
    dplyr::left_join(bd, by = "cell") |>
    dplyr::left_join(bt, by = "cell")
})

## ======================== figures ========================

## Label shifts of Figure 1 (left panel): a named list of c(x, y), in log10
## units, as `label_nudge` of calib_int_fig(). The names are the labels as
## drawn ("_grp" or "_group" both match). ggrepel still moves each label
## a little after the shift, so that no labels overlap. A label not in the
## list gets the default shift: LOGO labels left of their dots, LOO labels
## right of them (NUDGE_REF_DEFAULT, distance from the dot). ggrepel moves
## the labels only up or down, so they keep the order of the dots.
## Example: list("roaches" = c(0.3, -0.2), "pupil_grp (int)" = c(-0.5, 0))
NUDGE_REF <- list("pupil_grp (int)" = c(0.3, 0),   # right instead of left
                  "roaches (int)"   = c(-0.3, 0),  # left instead of right
                  "phase2a"         = c(-0.3, 0),  # left instead of right
                  "pupil_sigma_grp (int)" = c(0.3, 0),  # right instead of left
                  "roaches"         = c(-0.3, 0),  # left instead of right
                  "gcse_bb_grp"     = c(0.3, 0.1), # right, between lsat and Mth
                  "sleep"           = c(-0.3, 0),  # left instead of right
                  "sleep_t"         = c(-0.3, 0))  # left instead of right
NUDGE_REF_DEFAULT <- 0.3
## Exception to the shared text size: the labels of this panel are smaller
## (pt on the page; the other figures use 0.9 * FIG_PT = 7.2 pt).
LABEL_PT_REF <- 6

## notebook chunk: fig-between-mcse
fig_between_mcse <- function(label_nudge = NUDGE_REF) {
  ij <- readRDS(file.path(PRE, "reference_mcse_ij.rds"))
  ij$label <- sub("(_data-|-).*$", "", ij$cell)
  ij$label <- ifelse(ij$int, paste0(ij$label, " (int)"), ij$label)
  names(label_nudge) <- cell_lab(names(label_nudge))
  side <- ifelse(ij$scope == "LOGO", -1, 1)  # -1: left, 1: right
  def  <- cbind(side * NUDGE_REF_DEFAULT, 0)
  nudge <- function(i) vapply(seq_len(nrow(ij)), function(k) {
    v <- label_nudge[[cell_lab(ij$label[k])]]
    if (is.null(v)) def[k, i] else v[i]
  }, numeric(1))
  nx <- nudge(1); ny <- nudge(2)
  ij$hjust <- ifelse(nx < 0, 1, 0)  # left of the dot: text ends there
  b <- khroma::colour("bright")(7)
  scol <- c(LOO = unname(b[1]), LOGO = unname(b[5]))
  ggplot(ij, aes(ij, sd_realized, colour = scope)) +
    geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "grey50") +
    geom_point(size = 2.2) +
    ggrepel::geom_text_repel(aes(label = cell_lab(label), hjust = hjust),
      size = fig_label_size() * LABEL_PT_REF / (0.9 * FIG_PT),
      nudge_x = nx, nudge_y = ny, max.overlaps = Inf,
      direction = "y", box.padding = 0.15, point.padding = 0.2,
      segment.size = 0.2,
      segment.colour = "grey70", show.legend = FALSE,
      min.segment.length = 0, seed = 1) +
    scale_x_log10(expand = expansion(mult = c(0.2, 0.05))) + scale_y_log10() +
    scale_colour_manual(values = scol, name = NULL) +
    labs(x = "predicted cell-total MCSE (nat)",
         y = "realized cross-run SD (nat)") +
    fig_theme() +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())
}

## notebook chunk: fig-between-cov
fig_between_cov <- function() {
  cov <- readRDS(file.path(PRE, "reference_coverage.rds")) |>
    dplyr::left_join(cell_meta[, c("cell", "label")], by = "cell") |>
    dplyr::mutate(
      label = dplyr::coalesce(label, sub("(_data-|-).*$", "", cell)),
      label = ifelse(estimator %in% c("intpsis", "bbmm-int", "intbridge"),
                     paste0(label, " (int)"), label),
      label = ifelse(kind == "RSS", paste0(label, " (RSS)"), label),
      ## trust = the CV-bridge per-fold rule of the Methods (finite,
      ## mcse < 0.3, gap <= 50 on every fold after the hybrid pick),
      ## evaluated on the canonical S=4000 per-fold sweep.
      trust_pct = round(100 * n_trust_ok / n_trust),
      trust = trust_factor(n_trust_ok, n_trust),
      ylab = sprintf("%s (%d%%)", label, trust_pct))
  ord <- cov$ylab[order(abs(cov$bias))]
  covl <- cov |>
    dplyr::mutate(ylab = factor(ylab, levels = ord),
                  interval = factor("symmetric",
                                    levels = c("symmetric", "asymmetric")))
  ## one interval type only: no shape legend, points on the row centre.
  ## The x axis starts at 0.6: the lowest interval bound is 0.61.
  ## Invisible points give every trust level a legend key.
  dummy <- data.frame(coverage = 0.8, y = 1,
                      ckey = paste(levels(covl$trust), "asymmetric", sep = "|"))
  coverage_plot(covl, point_size = 3, dodge = 0, xlim = c(0.6, 1)) +
    geom_point(data = dummy, aes(coverage, y, colour = ckey),
               inherit.aes = FALSE, alpha = 0, size = 3) +
    guides(shape = "none",
           colour = guide_legend(nrow = 1,
                                 override.aes = list(alpha = 1, shape = 16))) +
    theme(legend.position = "bottom")
}

## paper figure nb01_02_ref: the two reference panels side by side
fig_ref_calib <- function() {
  (fig_between_mcse() | fig_between_cov()) +
    plot_layout(widths = c(3, 2), guides = "collect") &
    theme(legend.position = "bottom")
}

## Cells named in the text of each results section. Not shown for now
## (too crowded); pass as `label_cells` to calib_int_fig() to label them.
LABEL_BF    <- c("gcse_n_group", "phase2a", "pupil_group", "pupil_sigma_group",
                 "roaches", "roaches_p", "sleep_group", "verbagg_group")
LABEL_PSIS  <- c("lsat", "Mtbh", "Mth", "phase3", "pupil_group", "roaches",
                 "roaches_nb", "sleep", "sleep_t", "student_r2d2", "voice")
LABEL_MIXIS <- c("lsat", "mcycle_gp", "Mh", "Mtbh", "Mth", "nabiximols",
                 "phase2a", "phase3", "pupil_group", "roaches", "roaches_nb",
                 "roaches_p", "sleep", "sleep_t", "student_r2d2", "voice")
LABEL_BAL   <- c("bangladesh_group", "lsat", "Mh", "nabiximols_group",
                 "phase2a", "pupil_group", "pupil_sigma_group", "roaches_p",
                 "sleep", "sleep_group", "verbagg_group")

## notebook chunk: fig-bf-calib
fig_bf_calib <- function() {
  am <- readRDS(file.path(PRE, "audit_methods.rds")) |>
    dplyr::filter(method == "brute_force", S == 4000)
  tr <- readRDS(file.path(PRE, "per_rep_diagnostics.rds")) |>
    dplyr::filter(method == "brute_force", S == 4000) |>
    dplyr::group_by(cell) |>
    dplyr::summarise(n_ok = sum(dplyr::coalesce(rmse_pred_r, mcse) < 1),
                     n = dplyr::n(), .groups = "drop")
  dplyr::left_join(am, tr, by = "cell") |>
    dplyr::transmute(
      cell, label = sub("(_data-|-).*$", "", cell),
      is_int = is_int %in% TRUE, trust = trust_factor(n_ok, n),
      kind = factor(ifelse(is_int, "integrated", "base"),
                    levels = c("base", "integrated")),
      mcse = tot_mcse, sd = tot_sd, bias_pred = tot_bias_pred_hyb,
      bias = tot_bias, rmse_pred, rmse = tot_rmse) |>
    calib_int_fig(label_cells = list(
                    sd   = c("gcse_n_group", "sleep_group", "roaches"),
                    bias = c("gcse_n_group", "sleep_group", "roaches",
                             "phase2a", "pupil_sigma_group"),
                    rmse = c("gcse_n_group", "sleep_group", "roaches")),
                  label_nudge = list(
                    sd   = list(roaches = c(0.5, -0.5)),
                    bias = list(roaches = c(0.5, -0.5)),
                    rmse = list(roaches = c(0.5, -0.5),
                                gcse_n_group = c(-1.1, 0.45))
                  ))
}

## notebook chunk: fig-bf-asym
fig_bf_asym <- function() {
  THR <- 1
  pr <- readRDS(file.path(PRE, "per_rep_diagnostics.rds")) |>
    dplyr::filter(method == "brute_force", S == 4000,
                  is.finite(err), is.finite(mcse)) |>
    dplyr::mutate(
      in_a = ifelse(is.finite(bias_pred),
                    err >= -1.96 * mcse + pmin(0, bias_pred) &
                    err <=  1.96 * mcse + pmax(0, bias_pred),
                    NA),
      in_s = err >= -1.96 * mcse & err <= 1.96 * mcse,
      ok_r = dplyr::coalesce(rmse_pred_r, mcse) < THR)
  cov <- pr |>
    dplyr::group_by(cell) |>
    dplyr::summarise(asymmetric = mean(in_a), symmetric = mean(in_s),
                     bias = mean(err), n = dplyr::n(), n_ok = sum(ok_r),
                     .groups = "drop") |>
    dplyr::left_join(cell_meta[, c("cell", "label")], by = "cell") |>
    dplyr::mutate(
      is_int = grepl("_int$", cell),
      label = dplyr::coalesce(label, sub("(_data-|-).*$", "", cell)),
      trust_pct = round(100 * n_ok / n),
      trust = trust_factor(n_ok, n),
      ylab = sprintf("%s (%d%%)", label, trust_pct))
  ## integrated cells as their own block below the base cells
  cov  <- cov[order(-cov$is_int, abs(cov$bias)), ]
  ord  <- cov$ylab
  n_int <- sum(cov$is_int)
  covl <- cov |>
    tidyr::pivot_longer(c(symmetric, asymmetric), names_to = "interval",
                        values_to = "coverage") |>
    dplyr::filter(!is.na(coverage)) |>
    dplyr::mutate(ylab = factor(ylab, levels = ord),
                  interval = factor(interval, levels = c("symmetric", "asymmetric")))
  coverage_plot_split(covl, dodge = 0,
                      align_int = TRUE, legend_bottom = TRUE,
                      open_sym = TRUE)
}

## notebook chunk: fig-psis-calib
fig_psis_calib <- function() {
  dplyr::mutate(psis_tab, trust = .psis_trustf(trusted),
                is_int = is_int %in% TRUE,
                kind = factor(ifelse(is_int, "integrated", "base"),
                              levels = c("base", "integrated"))) |>
    dplyr::mutate(label = cell) |>
    calib_int_fig(tcol = .psis_tcol,
                  label_cells = list(
                    sd   = "pupil_group",
                    bias = "roaches",
                    rmse = c("sleep_t", "student_r2d2", "roaches_nb", "Mtbh")),
                  label_nudge = list(
                    sd   = list(pupil_group = c(-1.2, 0.8)),
                    bias = list(roaches     = c(-1.2, 0))))
}

## notebook chunk: fig-mcse-ij
fig_mcse_ij <- function() {
  d <- readRDS(file.path(PRE, "mcse_ij_comparison.rds"))
  long <- rbind(
    data.frame(cell = d$cell, n = d$n, type = "covariance-aware (IJ)",
               ratio = d$ratio_ij, coverage = d$cover_ij,
               stringsAsFactors = FALSE),
    data.frame(cell = d$cell, n = d$n, type = "RSS",
               ratio = d$ratio_naive, coverage = d$cover_naive,
               stringsAsFactors = FALSE))
  lev <- d$cell[order(d$ratio_naive)]
  long$cell <- factor(long$cell, levels = lev)
  long$type <- factor(long$type,
                      levels = c("covariance-aware (IJ)", "RSS"))
  wc <- .wilson_ci(round(long$coverage * long$n), long$n)
  long$lo <- wc$lo
  long$hi <- wc$hi
  long$yd <- as.integer(long$cell) +
    ifelse(long$type == "RSS", -0.18, 0.18)
  b    <- khroma::colour("bright")(7)
  tcol <- c("covariance-aware (IJ)" = unname(b[1]),
            RSS                     = unname(b[2]))
  shp  <- c("covariance-aware (IJ)" = 16, RSS = 1)
  th <- fig_theme() +
    theme(panel.grid.minor = element_blank(), legend.position = "bottom")
  p1 <- ggplot(long, aes(ratio, yd, colour = type, shape = type)) +
    geom_vline(xintercept = 1, linetype = 2, colour = "grey50") +
    geom_point(size = 2.6) +
    scale_colour_manual(values = tcol, name = NULL) +
    scale_shape_manual(values = shp, name = NULL) +
    scale_y_continuous(breaks = seq_along(lev), labels = cell_lab(lev),
                       expand = expansion(add = 0.6)) +
    labs(x = "MCSE / realized cross-run SD", y = NULL) + th
  p2 <- ggplot(long, aes(coverage, yd, colour = type, shape = type)) +
    geom_vline(xintercept = 0.95, linetype = 2, colour = "grey50") +
    geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, linewidth = 0.4,
                   show.legend = FALSE) +
    geom_point(size = 2.6) +
    scale_colour_manual(values = tcol, name = NULL) +
    scale_shape_manual(values = shp, name = NULL) +
    scale_x_continuous(breaks = c(0.5, 0.75, 0.95)) +
    scale_y_continuous(breaks = seq_along(lev), labels = NULL,
                       expand = expansion(add = 0.6)) +
    labs(x = "coverage of \u00b11.96 MCSE at nominal 95%", y = NULL) + th
  (p1 | p2) + plot_layout(guides = "collect") &
    theme(legend.position = "bottom")
}

## notebook chunk: fig-psismm-pairs
fig_psismm_pairs <- function() {
  agg <- function(d) d |>
    dplyr::group_by(cell) |>
    dplyr::summarise(sd = stats::sd(err), bias = abs(mean(err)),
                     rmse = sqrt(mean(err^2)),
                     tr = round(100 * mean(trusted)), .groups = "drop")
  ps <- dplyr::bind_rows(
    agg(.psis_same),
    readRDS(file.path(PRE, "psis_per_rep.rds")) |>
      dplyr::filter(method == "psis", !cell %in% unique(.psis_same$cell)) |>
      agg())
  a <- agg(.psismm_pr) |>
    dplyr::inner_join(ps, by = "cell", suffix = c("_m", "_p")) |>
    dplyr::mutate(is_int = grepl("_int$", cell)) |>
    dplyr::left_join(cell_meta[, c("cell", "label")], by = "cell") |>
    dplyr::mutate(
      label = dplyr::coalesce(label, sub("(_data-|-).*$", "", cell)),
      ## integrated cells: the block header replaces the "(int-..)" suffix
      lab = sprintf("%s (%d\u2192%d%%)", sub(" \\(int[^)]*\\)$", "", label),
                    tr_p, tr_m),
      block = factor(ifelse(is_int, "integrated cells", "base cells"),
                     c("base cells", "integrated cells")),
      trust = trust_factor(tr_m),
      ## plain PSIS keeps its own trust colour, so each pair shows the
      ## trust change (the escalation's point) as well as the error change
      trust_p = trust_factor(tr_p))
  a <- a[order(-a$is_int, a$rmse_p), ]
  a$y <- seq_len(nrow(a))
  ylabs <- cell_lab(a$lab)
  panel <- function(xp, xm, xlab, floor = NULL) {
    d <- a
    d$xp <- d[[xp]]; d$xm <- d[[xm]]
    if (!is.null(floor)) { d$xp <- pmax(d$xp, floor); d$xm <- pmax(d$xm, floor) }
    ggplot(d, aes(y = y)) +
      geom_segment(aes(x = xp, xend = xm, yend = y), colour = "grey75",
                   linewidth = 0.35) +
      geom_point(aes(x = xp, colour = trust_p), shape = 1, size = 2,
                 show.legend = FALSE) +
      geom_point(aes(x = xm, colour = trust), size = 2.4) +
      scale_x_log10() +
      scale_colour_manual(values = TRUST_COLS, drop = FALSE, name = NULL) +
      scale_y_continuous(breaks = a$y, labels = ylabs,
                         expand = expansion(add = 0.6)) +
      facet_wrap(~block, ncol = 1, scales = "free_y", space = "free_y") +
      labs(x = xlab, y = NULL) +
      fig_theme() +
      theme(panel.grid.minor = element_blank(), legend.position = "bottom",
            strip.text = element_text(size = rel(1), face = "bold", hjust = 0))
  }
  ## the block headers show in the first panel only
  strip_y <- theme(axis.text.y = element_blank(),
                   strip.text = element_text(colour = NA))
  (panel("sd_p", "sd_m", "cross-run sd (nat)") |
   (panel("bias_p", "bias_m", "|bias| (nat)", floor = 0.01) + strip_y) |
   (panel("rmse_p", "rmse_m", "rmse (nat)") + strip_y)) +
    plot_layout(guides = "collect") & theme(legend.position = "bottom")
}

## notebook chunk: fig-mixis-calib
.mixis_tab <- function() {
  am <- readRDS(file.path(PRE, "audit_methods.rds")) |>
    dplyr::filter(method == "mixis", S == 4000)
  tr <- readRDS(file.path(PRE, "per_rep_diagnostics.rds")) |>
    dplyr::filter(method == "mixis", S == 4000) |>
    dplyr::group_by(cell) |>
    dplyr::summarise(n_ok = sum(dplyr::coalesce(rmse_pred_r, mcse) < 1),
                     n = dplyr::n(), .groups = "drop")
  dplyr::left_join(am, tr, by = "cell") |>
    dplyr::transmute(
      cell, label = sub("(_data-|-).*$", "", cell),
      is_int = is_int %in% TRUE, trust = trust_factor(n_ok, n),
      kind = factor(ifelse(is_int, "integrated", "base"),
                    levels = c("base", "integrated")),
      mcse = tot_mcse, sd = tot_sd, bias_pred = tot_bias_pred_hyb,
      bias = tot_bias, rmse_pred, rmse = tot_rmse)
}

fig_mixis_calib <- function()
  calib_int_fig(.mixis_tab(),
                label_cells = list(sd   = "sleep",
                                   bias = "phase2a",
                                   rmse = c("phase2a", "sleep")),
                label_nudge = list(
                  sd   = list(sleep   = c( 1.0, -0.8)),
                  bias = list(phase2a = c(-1.3, -0.6)),
                  rmse = list(sleep   = c( 1.0, -0.8),
                              phase2a = c( 0.6, -0.9))))

## notebook chunk: fig-mixis-bal-calib
## Same layout as fig_mixis_calib(): balanced MixIS in front, standard MixIS
## faint behind it (bottom row: standard shifted up, balanced down).
fig_mixis_bal_calib <- function() {
  .mb_cal |>
    dplyr::transmute(cell, label, is_int = kind == "integrated", trust, kind,
                     mcse = tot_mcse, sd = tot_sd, bias_pred = tot_bias_pred,
                     bias = tot_bias, rmse_pred, rmse = tot_rmse) |>
    calib_int_fig(
      bg = .mixis_tab(),
      pair_cells = list(
        sd   = c("sleep", "verbagg_group", "roaches_p"),
        bias = c("sleep", "verbagg_group", "pupil_group",
                 "pupil_sigma_group", "phase2a"),
        rmse = "sleep"),
      pair_nudge = list(
        sd   = list(verbagg_group     = c( 0.51, -1.40),
                    roaches_p         = c(-1.04,  0.81)),
        bias = list(verbagg_group     = c( 0.30, -2.70),
                    pupil_group       = c(-2.36, -1.00),
                    pupil_sigma_group = c(-1.24,  0.42),
                    phase2a           = c(-1.89, -0.57))))
}

## notebook chunk: fig-bal-calib
## Standard against balanced MixIS, one row per cell: open circle = standard,
## filled = balanced, each coloured by its own trusted %. Panels: |realized
## bias| (floored at 0.01 nat), realized RMSE, predicted / realized RMSE
## (1 = calibrated). Base cells on top,
## integrated cells below; within a block, the largest RMSE gain on top.
fig_mixis_bal_pairs <- function() {
  tr_std <- readRDS(file.path(PRE, "per_rep_diagnostics.rds")) |>
    dplyr::filter(method == "mixis", S == 4000) |>
    dplyr::group_by(cell) |>
    dplyr::summarise(tr_s = round(100 * mean(
                       dplyr::coalesce(rmse_pred_r, mcse) < 1)),
                     .groups = "drop")
  a <- as.data.frame(.mb_cal) |>
    dplyr::left_join(tr_std, by = "cell") |>
    dplyr::mutate(
      is_int = is_int %in% TRUE,
      tr_b = round(100 * n_ok / n),
      name = ifelse(is_int & !grepl("\\(int", label),
                    paste0(label, " (int)"), label),
      ## integrated cells: the block header replaces the "(int-..)" suffix
      lab = sprintf("%s (%d\u2192%d%%)", sub(" \\(int[^)]*\\)$", "", name),
                    tr_s, tr_b),
      block = factor(ifelse(is_int, "integrated cells", "base cells"),
                     c("base cells", "integrated cells")),
      cal_s = rp_b / rmse_b, cal_m = rmse_pred / tot_rmse,
      ab_s = pmax(abs(bias_b), 0.01), ab_m = pmax(abs(tot_bias), 0.01))
  a <- a[order(a$is_int, -log(a$rmse_b / a$tot_rmse)), ]
  a$y <- rev(seq_len(nrow(a)))
  ylabs <- cell_lab(a$lab)
  meth <- c("standard MixIS", "balanced MixIS")
  panel <- function(xs, xm, xlab) {
    d <- a; d$xs <- d[[xs]]; d$xm <- d[[xm]]
    ggplot(d, aes(y = y)) +
      geom_vline(xintercept = 1, colour = "grey50", linetype = 2,
                 linewidth = 0.4) +
      geom_segment(aes(x = xs, xend = xm, yend = y), colour = "grey70",
                   linewidth = 0.4) +
      geom_point(aes(x = xs, colour = trust_std,
                     shape = factor(meth[1], meth)), size = 2.2, stroke = 0.7) +
      geom_point(aes(x = xm, colour = trust,
                     shape = factor(meth[2], meth)), size = 2.4) +
      scale_x_log10(labels = scales::label_number(drop0trailing = TRUE,
                                                  big.mark = "")) +
      scale_colour_manual(values = TRUST_COLS, drop = FALSE, name = NULL) +
      scale_shape_manual(values = c(1, 16), drop = FALSE, name = NULL) +
      guides(colour = guide_legend(order = 1),
             shape = guide_legend(order = 2,
                                  override.aes = list(colour = "grey30"))) +
      scale_y_continuous(breaks = a$y, labels = ylabs,
                         expand = expansion(add = 0.6)) +
      facet_wrap(~block, ncol = 1, scales = "free_y", space = "free_y") +
      labs(x = xlab, y = NULL) +
      fig_theme() +
      theme(panel.grid.minor = element_blank(),
            panel.grid.major.y = element_line(colour = "grey93"),
            strip.text = element_text(size = rel(1), face = "bold", hjust = 0))
  }
  ## the block headers show in the first panel only
  strip_y <- theme(axis.text.y = element_blank(),
                   strip.text = element_text(colour = NA))
  (panel("ab_s", "ab_m", "|realized bias| (nat)") |
   (panel("rmse_b", "tot_rmse", "realized RMSE (nat)") + strip_y) |
   (panel("cal_s", "cal_m", "predicted / realized RMSE") + strip_y)) +
    plot_layout(guides = "collect") & theme(legend.position = "bottom")
}

## notebook chunk: fig-mixis-bal-asym
fig_mixis_bal_asym <- function() {
  THR <- 1
  pr <- readRDS(file.path(PRE, "mixis_bal_per_rep.rds")) |>
    dplyr::filter(is.finite(err), is.finite(mcse),
                  is.finite(bias_pred)) |>
    dplyr::mutate(
      in_a = err >= -1.96 * mcse + pmin(0, bias_pred) &
             err <=  1.96 * mcse + pmax(0, bias_pred),
      in_s = err >= -1.96 * mcse & err <= 1.96 * mcse,
      ok_r = dplyr::coalesce(rmse_pred_r, mcse) < THR)
  cov <- pr |>
    dplyr::group_by(cell) |>
    dplyr::summarise(asymmetric = mean(in_a), symmetric = mean(in_s),
                     bias = mean(err), n = dplyr::n(), n_ok = sum(ok_r),
                     .groups = "drop") |>
    dplyr::left_join(cell_meta[, c("cell", "label")], by = "cell") |>
    dplyr::mutate(
      is_int = grepl("_int$", cell),
      label = dplyr::coalesce(label, sub("(_data-|-).*$", "", cell)),
      trust_pct = round(100 * n_ok / n),
      trust = trust_factor(n_ok, n),
      ylab = sprintf("%s (%d%%)", label, trust_pct))
  ## integrated cells as their own block below the base cells,
  ## |bias|-ordered within each block (as in @fig-psis-asym)
  cov  <- cov[order(-cov$is_int, abs(cov$bias)), ]
  ord  <- cov$ylab
  n_int <- sum(cov$is_int)
  covl <- cov |>
    tidyr::pivot_longer(c(symmetric, asymmetric), names_to = "interval",
                        values_to = "coverage") |>
    dplyr::mutate(ylab = factor(ylab, levels = ord),
                  interval = factor(interval, levels = c("symmetric", "asymmetric")))
  coverage_plot_split(covl, dodge = 0, align_int = TRUE, legend_bottom = TRUE,
                      open_sym = TRUE)
}

## notebook chunk: fig-bf-bounds
fig_bf_bounds <- function() {
  d <- readRDS(file.path(PRE, "bf_bound_comparison.rds")) |>
    dplyr::left_join(cell_meta[, c("cell", "label")], by = "cell") |>
    dplyr::mutate(label = dplyr::coalesce(label, sub("(_data-|-).*$", "", cell)),
                  r_phys = rmse_phys / rmse_realized,
                  r_hyb  = rmse_hyb  / rmse_realized) |>
    dplyr::arrange(r_phys)
  d$y <- seq_len(nrow(d))
  b <- khroma::colour("bright")(7)
  scol <- c(LOO = unname(b[1]), LOGO = unname(b[5]))
  ggplot(d, aes(y = y)) +
    geom_vline(xintercept = 1, linetype = 2, colour = "grey50") +
    geom_segment(aes(x = r_phys, xend = r_hyb, yend = y, colour = scope),
                 linewidth = 0.4, show.legend = FALSE) +
    geom_point(aes(x = r_phys, colour = scope, shape = "physical/soft"),
               size = 2.4) +
    geom_point(aes(x = r_hyb, colour = scope, shape = "hybrid"),
               size = 2.4) +
    scale_shape_manual(values = c("physical/soft" = 1, hybrid = 16),
                       breaks = c("physical/soft", "hybrid"),
                       labels = c("physical/soft bound alone", expression(p[max])),
                       name = NULL) +
    scale_colour_manual(values = scol, name = NULL) +
    scale_x_log10() +
    scale_y_continuous(breaks = d$y, labels = cell_lab(d$label),
                       expand = expansion(add = 0.6)) +
    labs(x = "predicted / realized cell-total RMSE", y = NULL) +
    fig_theme() +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())
}
