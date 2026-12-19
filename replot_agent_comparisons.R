#!/usr/bin/env Rscript

# Additional presentation of the archived agent-level results.
# Existing analysis scripts, simulation code, figures and artifacts are preserved.
# Usage:
#   Rscript replot_agent_comparisons.R [artifact_directory] [new_output_directory]
# With no arguments, read the latest artifact snapshot and create a timestamped
# directory under ~/ResearchCode/antiTrustImages/agent_comparisons/.

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
codeDir <- if (length(script_arg) == 1) dirname(normalizePath(sub("^--file=", "", script_arg))) else getwd()
suppressPackageStartupMessages(source(file.path(codeDir, "analysisFunctions.R")))

readableAgentTheme <- function(){
  theme_minimal(base_size = 14) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = "#E2E6EA", linewidth = 0.35),
      axis.text = element_text(colour = "#374151"),
      axis.title = element_text(colour = "#111827"),
      plot.title = element_text(size = 16, face = "bold", hjust = 0),
      plot.subtitle = element_text(size = 11, colour = "#4B5563", margin = margin(b = 12)),
      plot.margin = margin(10, 15, 8, 10),
      plot.background = element_rect(fill = "white", colour = NA),
      legend.position = "bottom",
      legend.key.width = grid::unit(1.3, "cm"),
      legend.text = element_text(size = 13)
    )
}

agentAxes <- function(plot){
  plot +
    scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25),
                       labels = sprintf("%.2f", seq(0, 1, 0.25)), expand = expansion(mult = 0.01)) +
    scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25),
                       expand = expansion(mult = c(0.01, 0.04))) +
    labs(x = "Agent privacy index", y = "Hoogle usage (%)") + readableAgentTheme()
}

comparisonPanel <- function(baseline, intervention = NULL, name = NULL, title, subtitle = NULL){
  smry <- as.data.table(copy(baseline))[, scenario := "Baseline"]
  if (!is.null(intervention)) {
    smry <- rbind(smry, as.data.table(copy(intervention))[, scenario := name])
  }
  scenarios <- if (is.null(intervention)) "Baseline" else c("Baseline", name)
  smry[, scenario := factor(scenario, levels = scenarios)]
  colours <- setNames(c("#5C6670", "#0072B2")[seq_along(scenarios)], scenarios)
  styles <- setNames(c("longdash", "solid")[seq_along(scenarios)], scenarios)
  agentAxes(ggplot(smry, aes(x = privDex, y = mn, colour = scenario, linetype = scenario)) +
              geom_line(linewidth = 1.05, lineend = "round") +
              scale_colour_manual(name = NULL, values = colours, breaks = scenarios) +
              scale_linetype_manual(name = NULL, values = styles, breaks = scenarios) +
              labs(title = title, subtitle = subtitle))
}

distributionPanel <- function(smry, title, subtitle = NULL){
  agentAxes(ggplot(smry, aes(x = privDex)) +
              geom_ribbon(aes(ymin = q25, ymax = q75, fill = "25th-75th percentiles"), alpha = 0.14) +
              geom_line(aes(y = q05, colour = "5th / 95th percentiles", linetype = "5th / 95th percentiles"), linewidth = 0.45) +
              geom_line(aes(y = q95, colour = "5th / 95th percentiles", linetype = "5th / 95th percentiles"), linewidth = 0.45) +
              geom_line(aes(y = q50, colour = "Median", linetype = "Median"), linewidth = 0.65) +
              geom_line(aes(y = mn, colour = "Mean", linetype = "Mean"), linewidth = 0.95) +
              scale_colour_manual(name = NULL, breaks = c("Mean", "Median", "5th / 95th percentiles"),
                                  values = c("Mean" = "#0072B2", "Median" = "#374151", "5th / 95th percentiles" = "#87919B")) +
              scale_linetype_manual(name = NULL, breaks = c("Mean", "Median", "5th / 95th percentiles"),
                                    values = c("Mean" = "solid", "Median" = "longdash", "5th / 95th percentiles" = "dotted")) +
              scale_fill_manual(name = NULL, values = c("25th-75th percentiles" = "#0072B2")) +
              guides(colour = guide_legend(order = 1, nrow = 1),
                     linetype = guide_legend(order = 1, nrow = 1), fill = guide_legend(order = 2)) +
              labs(title = title, subtitle = subtitle))
}

assembleAgentFigure <- function(panels, title, caption){
  header <- ggdraw() + draw_label(title, x = 0.035, hjust = 0, size = 20, fontface = "bold")
  body <- plot_grid(plotlist = lapply(panels, function(p) p + theme(legend.position = "none")),
                    ncol = 2, align = "hv", axis = "tblr")
  footer <- ggdraw() + draw_label(caption, x = 0.035, hjust = 0, size = 10.5, colour = "#4B5563")
  plot_grid(header, body, plotLegend(panels[[1]]), footer,
            ncol = 1, rel_heights = c(0.10, 1, 0.10, 0.12))
}

main <- function(){
  args <- commandArgs(trailingOnly = TRUE)
  artifactRoot <- path.expand("~/ResearchCode/antitrust2-data-v2/analysis_artifacts")
  artifactDir <- if (length(args) >= 1) path.expand(args[[1]]) else
    path.expand(readLines(file.path(artifactRoot, "LATEST_ARTIFACT_DIR.txt"), warn = FALSE)[1])
  outputDir <- if (length(args) >= 2) path.expand(args[[2]]) else
    path.expand(file.path("~/ResearchCode/antiTrustImages/agent_comparisons", format(Sys.time(), "%Y%m%d_%H%M%S")))
  resultFile <- file.path(artifactDir, "permutation_results.rds")
  if (!file.exists(resultFile)) stop("Choose an audited artifact snapshot containing permutation_results.rds.")
  if (dir.exists(outputDir) && length(list.files(outputDir, all.files = TRUE, no.. = TRUE))) {
    stop("Choose a new or empty output directory to preserve existing files.")
  }
  results <- readRDS(resultFile)
  effects <- as.data.frame(readRDS(file.path(artifactDir, "effectTable.rds")))
  agentEffects <- effects[grepl("^Privacy - ", effects$label), , drop = FALSE]
  stopifnot(nrow(agentEffects) == 6)
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  dir.create(outputDir, recursive = TRUE, showWarnings = FALSE)
  populationKeys <- c("Low", "High")
  oldNames <- c(Low = "lower", High = "higher")
  interventions <- c(VPN = "vpn", Deletion = "deletion", Sharing = "sharing")
  plots <- list()
  baselines <- list()
  meanCaption <- "Lines show moving means for ticks 50-500; privacy window width 0.05.\nP-values compare the full intervention and baseline curves within each population; unadjusted."
  detailCaption <- "Ticks 50-500; privacy window width 0.05.\nBands and percentile curves describe variation among agents, not confidence intervals."
  saveFigure <- function(plot, name, height){
    for (extension in c("png", "pdf")) {
      ggsave(file.path(outputDir, paste0(name, ".", extension)), plot = plot,
             width = 14, height = height, dpi = 300, bg = "white", limitsize = TRUE)
    }
    plots[[name]] <<- plot
    message("Rendered ", name)
  }

  for (name in names(interventions)) {
    panels <- list()
    details <- list()
    for (lev in populationKeys) {
      label <- paste0("Privacy - ", name, " (", oldNames[[lev]], " privacy)")
      result <- results[[label]]
      row <- agentEffects[agentEffects$label == label, , drop = FALSE]
      stopifnot(!is.null(result), nrow(row) == 1,
                isTRUE(all.equal(row$effect_size, result$obs, tolerance = 1e-12)),
                isTRUE(all.equal(row$p_plus1, perm_pvals(result$obs, result$null)$p_plus1, tolerance = 1e-12)))
      for (smry in list(result$untreated, result$treated)) {
        stopifnot(all(is.finite(as.matrix(smry))), all(smry$mn >= 0 & smry$mn <= 100))
      }
      if (name == "VPN") baselines[[lev]] <- result$untreated
      subtitle <- paste0("Area between mean curves = ", sprintf("%.3f", row$effect_size),
                         "; p ", formatPlotP(row$p_plus1))
      panels[[lev]] <- comparisonPanel(result$untreated, result$treated, name,
                                       populationLabs[[lev]], subtitle)
      details[[length(details) + 1]] <- distributionPanel(result$untreated, "Baseline", populationLabs[[lev]])
      details[[length(details) + 1]] <- distributionPanel(result$treated, name, populationLabs[[lev]])
    }
    saveFigure(assembleAgentFigure(panels, paste(name, "and Hoogle usage"), meanCaption),
               paste0(interventions[[name]], "Agent_comparison"), 6.5)
    saveFigure(assembleAgentFigure(details, paste(name, "- agent distribution details"), detailCaption),
               paste0(interventions[[name]], "Agent_distribution"), 10)
  }
  baselinePanels <- lapply(populationKeys, function(lev) comparisonPanel(baselines[[lev]], title = populationLabs[[lev]]))
  baselineDetails <- lapply(populationKeys, function(lev) distributionPanel(baselines[[lev]], populationLabs[[lev]]))
  saveFigure(assembleAgentFigure(baselinePanels, "Baseline Hoogle usage and agent privacy",
                                 "Moving means for ticks 50-500; privacy window width 0.05.\nBaseline scenario: DuckDuckGo entry without VPN, deletion or sharing."), "base_comparison", 6.5)
  saveFigure(assembleAgentFigure(baselineDetails, "Baseline - agent distribution details", detailCaption),
             "base_distribution", 6.5)
  writePValueReport(agentEffects, outputDir)
  saveRDS(plots, file.path(outputDir, "agent_plot_objects.rds"))
  writeLines(c(paste("Source artifacts:", normalizePath(artifactDir)),
               "Presentation uses the stored moving-window summaries and audited test results.",
               "No simulation or permutation test was rerun; no existing code or figures were overwritten."),
             file.path(outputDir, "plot_provenance.txt"))
  message("Saved 8 figures as PNG and PDF in ", normalizePath(outputDir))
}

main()
