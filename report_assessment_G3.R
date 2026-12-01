## Prepare plots and tables for report

## Before: model/assessment/fit.rds, retro_fit.rds, output/assessment,
##         data/catch.csv, data/survey_index.csv
## After: report/assessment: gadgetplots figures (png), stock summary,
##        retrospective and input plots (png), rounded tables (csv)

library(TAF)
taf.library(gadgetplots) # boot/SOFTWARE.bib

mkdir("report/assessment")

fit <- readRDS("model/assessment/fit.rds")
retro_fit <- readRDS("model/assessment/retro_fit.rds")

colours <- palette.colors(palette = "Okabe_Ito")

# ====================================================================
# gadgetplots: fit to the data, residuals, growth, selection, likelihood
# ====================================================================

gadget_plots(fit, "report/assessment/gadgetplots", file_type = "png",
             quiet = TRUE)

# ====================================================================
# Stock summary: recruitment, SSB, Fbar and catch
# ====================================================================

summ <- read.taf("output/assessment/tab_summary.csv")
taf.png("report/assessment/Stocksummary", width = 2200, height = 1500)
par(mfrow = c(2, 2), mar = c(4, 4, 1, 1), bty = "l")
barplot(summ$Landings, names.arg = summ$Year, xlab = "Year",
        ylab = "Landings (t)", col = colours[3], border = NA)
barplot(summ[[2]], names.arg = summ$Year, xlab = "Year",
        ylab = paste(names(summ)[2], "(thousands)"), col = colours[2],
        border = NA)
plot(summ$Year, summ[[5]], type = "l", lwd = 2, xlab = "Year",
     ylab = names(summ)[5], ylim = c(0, max(summ[[5]])))
plot(summ$Year, summ$SSB, type = "l", lwd = 2, xlab = "Year",
     ylab = "SSB (t)", ylim = c(0, max(summ$SSB)))
dev.off()

# ====================================================================
# Retrospective: recruitment, SSB and Fbar of each peel
# ====================================================================

rho <- read.taf("output/assessment/mohns_rho.csv")
retro <- read.taf("output/assessment/retro_summary.csv")
taf.png("report/assessment/Retro", width = 2200, height = 800)
par(mfrow = c(1, 3), mar = c(4, 4, 2, 1), bty = "l")
for (v in c("Recruitment", "SSB", "Fbar")) {
  base <- summ[[c(Recruitment = 2, SSB = 3, Fbar = 5)[[v]]]]
  lag <- if (v == "SSB") 0 else 1
  r <- rho[rho$lag == lag, c(Recruitment = "R", SSB = "SSB", Fbar = "Fbar")[[v]]]
  plot(summ$Year, base, type = "l", lwd = 2, xlab = "Year", ylab = v,
       ylim = c(0, 1.2 * max(base, retro[[v]], na.rm = TRUE)),
       main = sprintf("Mohn's rho (lag %d) %.3f", lag, r))
  for (p in unique(retro$peel)) {
    x <- retro[retro$peel == p, ]
    lines(x$Year, x[[v]], col = colours[1 + p])
  }
}
dev.off()

# ====================================================================
# Input data: landings by fleet and survey indices
# ====================================================================

catch <- read.taf("data/catch.csv")
taf.png("report/assessment/input_landings")
x <- xtabs(landings ~ fleet + year, catch)
barplot(x, col = colours[seq_len(nrow(x)) + 1], border = NA, xlab = "Year",
        ylab = "Landings (t)", legend.text = nrow(x) > 1)
dev.off()

si <- read.taf("data/survey_index.csv")
taf.png("report/assessment/input_survey_indices", width = 2200, height = 1500)
idx <- unique(si$index)
par(mfrow = n2mfrow(length(idx)), mar = c(4, 4, 2, 1), bty = "l")
for (i in idx) {
  x <- si[si$index == i, ]
  plot(x$year, x$value, type = "b", pch = 16, xlab = "Year", ylab = "Index",
       main = paste0(i, " (", x$length[1], " cm)"),
       ylim = c(0, max(x$value)))
}
dev.off()

# ====================================================================
# Tables
# ====================================================================

# F at age and N at age (thousands)
ftab <- read.taf("output/assessment/fatage.csv")
ftab[-1] <- round(ftab[-1], 3)
write.taf(ftab, "F_G3.csv", dir = "report/assessment")
ntab <- read.taf("output/assessment/natage.csv")
ntab[-1] <- round(ntab[-1])
write.taf(ntab, "N_G3.csv", dir = "report/assessment")

# Summary table: whole numbers, Fbar to 3 decimals
tab <- summ
tab[-c(1, 5)] <- round(tab[-c(1, 5)])
tab[[5]] <- round(tab[[5]], 3)
write.taf(tab, "summary_G3.csv", dir = "report/assessment")

# Parameters (signif, not round: some are small) and likelihood components
ptab <- read.taf("output/assessment/partab.csv")
ptab <- ptab[ptab$Estimated, c("Parameter", "Value", "Lower", "Upper")]
ptab[-1] <- lapply(ptab[-1], signif, 4)
write.taf(ptab, "G3_model_parameters.csv", dir = "report/assessment")
write.taf(read.taf("output/assessment/liktab.csv"), "G3_likelihood.csv",
          dir = "report/assessment")
