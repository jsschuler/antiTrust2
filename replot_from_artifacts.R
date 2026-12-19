#!/usr/bin/env Rscript

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
codeDir <- if (length(script_arg) == 1) dirname(normalizePath(sub("^--file=", "", script_arg))) else getwd()
suppressPackageStartupMessages(source(file.path(codeDir, "analysisFunctions.R")))

# Usage:
#   Rscript replot_from_artifacts.R
#   Rscript replot_from_artifacts.R /abs/path/to/analysis_artifacts/YYYYMMDD_HHMMSS
#   Rscript replot_from_artifacts.R /abs/path/to/artifacts /abs/path/to/output_dir

args <- commandArgs(trailingOnly = TRUE)
# dataAnalysisPVal.R writes its artifacts under its dataRoot
artifacts_root <- file.path("~/ResearchCode/antitrust2-data-v2", "analysis_artifacts")
latest_ptr <- file.path(artifacts_root, "LATEST_ARTIFACT_DIR.txt")

if (length(args) >= 1) {
  artifact_dir <- args[[1]]
} else {
  if (!file.exists(latest_ptr)) {
    stop("Could not find LATEST_ARTIFACT_DIR.txt. Pass artifact dir as first argument.")
  }
  artifact_dir <- readLines(latest_ptr, warn = FALSE)[1]
}

if (!dir.exists(artifact_dir)) {
  stop(paste0("Artifact directory does not exist: ", artifact_dir))
}

if (length(args) >= 2) {
  out_dir <- args[[2]]
} else {
  out_dir <- file.path(artifact_dir, "replots")
}
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
pdf(NULL)

read_obj <- function(name) {
  p <- file.path(artifact_dir, paste0(name, ".rds"))
  if (!file.exists(p)) return(NULL)
  readRDS(p)
}

# Load plots
loVPN <- read_obj("loVPN")
hiVPN <- read_obj("hiVPN")
loDel <- read_obj("loDel")
hiDel <- read_obj("hiDel")
loSharing <- read_obj("loSharing")
hiSharing <- read_obj("hiSharing")

# Load table for labels (optional)
effectTable <- read_obj("effectTable")
if (!is.null(effectTable)) writePValueReport(effectTable, out_dir)

title_with_p <- function(default_title, idx) {
  if (!is.null(effectTable) && nrow(effectTable) >= idx) {
    d <- round(effectTable$effect_size[idx], 1)
    # Recompute labels from p_plus1, including when opening older artifacts.
    p <- formatPlotP(effectTable$p_plus1[idx])
    return(paste0(default_title, "\n(d=", d, "pp, p ", p, ")"))
  }
  default_title
}

maybe_retitle <- function(p, ttl) {
  if (is.null(p)) return(NULL)
  p + ggtitle(ttl)
}

save_plot <- function(p, name, w = 7, h = 7) {
  if (is.null(p)) return(FALSE)
  ggsave(filename = file.path(out_dir, name), plot = p, width = w, height = h, bg = "white")
  TRUE
}

# Compare the six mean differences on one scale. Older snapshots have no
# run summary, so their original density plots can still be rendered.
summary_path <- file.path(artifact_dir, "run_summary.csv")
if (file.exists(summary_path)) {
  summary <- fread(summary_path)
  changes <- summary[experiment != "baseline"]
  changes[, policy := factor(experiment, levels = c("sharing", "deletion", "vpn"),
                             labels = c("Sharing", "Deletion", "VPN"))]
  changes[, preferences := ifelse(privacyVal == 1, "Uniform preferences", "More privacy-conscious")]
  overview <- ggplot(changes, aes(effect_pp, policy, colour = policy)) +
    facet_grid(preferences ~ ., switch = "y") +
    geom_vline(xintercept = 0, colour = "#74818B", linetype = 2) +
    geom_segment(aes(x = ci95_low_pp, xend = ci95_high_pp, yend = policy), linewidth = 1.4) +
    geom_point(size = 3.5) +
    geom_text(aes(x = ifelse(effect_pp > 0, ci95_high_pp + .8, ci95_low_pp - .8),
                  hjust = as.numeric(effect_pp < 0), label = sprintf("%+.2f", effect_pp)),
              fontface = "bold", size = 4) +
    scale_colour_manual(values = c(Sharing = "#B04518", Deletion = "#355C73", VPN = "#007568")) +
    scale_x_continuous(limits = c(-15, 20), breaks = seq(-10, 15, 5)) +
    labs(title = "Change in incumbent usage after intervention",
         subtitle = "Difference from the entrant-only baseline, averaged over ticks 50–500",
         x = "Percentage points", y = NULL,
         caption = "Bars show 95% Welch intervals based on 150 seed groups per scenario and privacy level.") +
    theme_minimal(base_size = 13) +
    theme(legend.position = "none", panel.grid.minor = element_blank(),
          panel.grid.major.y = element_blank(), strip.placement = "outside",
          strip.text.y.left = element_text(angle = 0, face = "bold", hjust = 0),
          plot.title = element_text(face = "bold"), plot.title.position = "plot",
          plot.caption.position = "plot", plot.caption = element_text(hjust = 0),
          plot.margin = margin(15, 20, 15, 20))
  save_plot(overview, "intervention_effects.png", 11, 5.5)
}

# Single-panel density plots
loVPN2 <- maybe_retitle(loVPN, title_with_p(populationLabs[["Low"]], 1))
hiVPN2 <- maybe_retitle(hiVPN, title_with_p(populationLabs[["High"]], 2))
loDel2 <- maybe_retitle(loDel, title_with_p(populationLabs[["Low"]], 3))
hiDel2 <- maybe_retitle(hiDel, title_with_p(populationLabs[["High"]], 4))
loSharing2 <- maybe_retitle(loSharing, title_with_p(populationLabs[["Low"]], 5))
hiSharing2 <- maybe_retitle(hiSharing, title_with_p(populationLabs[["High"]], 6))

save_plot(loVPN2, "vpn_low_density.png")
save_plot(hiVPN2, "vpn_high_density.png")
save_plot(loDel2, "deletion_low_density.png")
save_plot(hiDel2, "deletion_high_density.png")
save_plot(loSharing2, "sharing_low_density.png")
save_plot(hiSharing2, "sharing_high_density.png")

# Combined panels
if (!is.null(loVPN2) && !is.null(hiVPN2)) {
  vpnDist <- sharedLegendGrid(list(loVPN2, hiVPN2), align = "v", ncol = 1)
  save_plot(vpnDist, "vpnDist.png")
}
if (!is.null(loDel2) && !is.null(hiDel2)) {
  delDist <- sharedLegendGrid(list(loDel2, hiDel2), align = "v", ncol = 1)
  save_plot(delDist, "deletionDist.png")
}
if (!is.null(loSharing2) && !is.null(hiSharing2)) {
  sharingDist <- sharedLegendGrid(list(loSharing2, hiSharing2), align = "v", ncol = 1)
  save_plot(sharingDist, "sharingDist.png")
}

cat(paste0("Replots written to: ", out_dir, "\n"))
