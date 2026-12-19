#!/usr/bin/env Rscript

# Monochrome PNG presentation of the archived agent-level results.
# Existing analysis scripts, simulation code, figures and artifacts are preserved.
# Usage:
#   Rscript replot_agent_comparisons_bw.R [artifact_directory] [new_output_directory]
# With no arguments, read the latest artifact snapshot and create a timestamped
# directory under ~/ResearchCode/antiTrustImages/agent_comparisons_bw/.

script_arg <- grep("^--file=", commandArgs(), value = TRUE)
codeDir <- if (length(script_arg) == 1) dirname(normalizePath(sub("^--file=", "", script_arg))) else getwd()
suppressPackageStartupMessages(source(file.path(codeDir, "analysisFunctions.R")))

readableAgentTheme <- function(){
  plotTheme() +
    theme(
      plot.subtitle = element_text(colour = "black", hjust = 0.5),
      legend.position = "bottom",
      legend.box = "horizontal"
    )
}

agentAxes <- function(plot){
  plot +
    scale_x_continuous(breaks = seq(0, 1, 0.25)) +
    ylim(0, 100) +
    labs(x = "Agent Privacy Index", y = "% Hoogle Usage") + readableAgentTheme()
}

comparisonPanel <- function(baseline, intervention = NULL, name = NULL, title, subtitle = NULL){
  smry <- as.data.table(copy(baseline))[, scenario := "Baseline"]
  if (!is.null(intervention)) {
    smry <- rbind(smry, as.data.table(copy(intervention))[, scenario := name])
  }
  scenarios <- if (is.null(intervention)) "Baseline" else c("Baseline", name)
  smry[, scenario := factor(scenario, levels = scenarios)]
  styles <- setNames(c("longdash", "solid")[seq_along(scenarios)], scenarios)
  agentAxes(ggplot(smry, aes(x = privDex, y = mn, linetype = scenario)) +
              geom_line(colour = "black", linewidth = 0.4) +
              scale_linetype_manual(name = NULL, values = styles, breaks = scenarios) +
              labs(title = title, subtitle = subtitle))
}

distributionPanel <- function(smry, title, subtitle = NULL){
  agentAxes(ggplot(smry, aes(x = privDex)) +
              geom_ribbon(aes(ymin = q25, ymax = q75, fill = "25th-75th percentiles"), alpha = 0.4) +
              geom_line(aes(y = q05, linetype = "5th / 95th percentiles"), colour = "black", alpha = 0.8, linewidth = 0.25) +
              geom_line(aes(y = q95, linetype = "5th / 95th percentiles"), colour = "black", alpha = 0.8, linewidth = 0.25) +
              geom_line(aes(y = q50, linetype = "Median"), colour = "black", linewidth = 0.4) +
              geom_line(aes(y = mn, linetype = "Mean"), colour = "black", linewidth = 0.4) +
              scale_linetype_manual(name = NULL, breaks = c("Mean", "Median", "5th / 95th percentiles"),
                                    values = c("Mean" = "solid", "Median" = "longdash", "5th / 95th percentiles" = "dotted")) +
              scale_fill_manual(name = NULL, values = c("25th-75th percentiles" = "black")) +
              guides(linetype = guide_legend(order = 1, nrow = 1), fill = guide_legend(order = 2)) +
              labs(title = title, subtitle = subtitle))
}

assembleAgentFigure <- function(panels, title, caption){
  header <- ggdraw() + draw_label(title, x = 0.5, hjust = 0.5, size = 14, fontface = "bold")
  body <- plot_grid(plotlist = lapply(panels, function(p) p + theme(legend.position = "none")),
                    ncol = 2, align = "hv", axis = "tblr")
  footer <- ggdraw() + draw_label(caption, x = 0.5, hjust = 0.5, size = 9, colour = "black")
  plot_grid(header, body, plotLegend(panels[[1]]), footer,
            ncol = 1, rel_heights = c(0.10, 1, 0.10, 0.12))
}

main <- function(){
  args <- commandArgs(trailingOnly = TRUE)
  artifactRoot <- path.expand("~/ResearchCode/antitrust2-data-v2/analysis_artifacts")
  artifactDir <- if (length(args) >= 1) path.expand(args[[1]]) else
    path.expand(readLines(file.path(artifactRoot, "LATEST_ARTIFACT_DIR.txt"), warn = FALSE)[1])
  outputDir <- if (length(args) >= 2) path.expand(args[[2]]) else
    path.expand(file.path("~/ResearchCode/antiTrustImages/agent_comparisons_bw", format(Sys.time(), "%Y%m%d_%H%M%S")))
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
  baselines <- list()
  meanCaption <- "Lines show moving means for ticks 50-500; privacy window width 0.05.\nP-values compare the full intervention and baseline curves within each population; unadjusted."
  detailCaption <- "Ticks 50-500; privacy window width 0.05.\nBands and percentile curves describe variation among agents, not confidence intervals."
  saveFigure <- function(plot, name, height){
    ggsave(file.path(outputDir, paste0(name, ".png")), plot = plot,
           width = 12, height = height, dpi = 300, bg = "white", limitsize = TRUE)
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
               paste0(interventions[[name]], "Agent_comparison"), 6)
    saveFigure(assembleAgentFigure(details, paste(name, "- agent distribution details"), detailCaption),
               paste0(interventions[[name]], "Agent_distribution"), 12)
  }
  baselinePanels <- lapply(populationKeys, function(lev) comparisonPanel(baselines[[lev]], title = populationLabs[[lev]]))
  baselineDetails <- lapply(populationKeys, function(lev) distributionPanel(baselines[[lev]], populationLabs[[lev]]))
  saveFigure(assembleAgentFigure(baselinePanels, "Baseline Hoogle usage and agent privacy",
                                 "Moving means for ticks 50-500; privacy window width 0.05.\nBaseline scenario: DuckDuckGo entry without VPN, deletion or sharing."), "base_comparison", 6)
  saveFigure(assembleAgentFigure(baselineDetails, "Baseline - agent distribution details", detailCaption),
             "base_distribution", 6)
  writePValueReport(agentEffects, outputDir)
  message("Saved 8 monochrome PNG figures and the exact-value report in ", normalizePath(outputDir))
}

main()
