# ======================================================================
# Export the main-text figures as standalone files for the journal
# ----------------------------------------------------------------------
# PNAS Nexus requires one file per figure, named Figure 1, Figure 2, ...,
# vector or high-resolution, with every panel lettered A, B, C ... in its
# upper-left corner (the letters are added by tag_strips() in R/theme.R and
# in the plotting scripts). Captions live in the manuscript, not in the files.
#
# Usage:  Rscript scripts/13_export_figures.R [<out_dir>]
# Default out_dir: manuscript/figures
# ======================================================================

args    <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(args) >= 1) args[[1]] else here::here("manuscript", "figures")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Figure number -> source PDF (same files that are embedded in the paper).
figures <- c(
    "Figure1" = "01_plot_montecarlo_analysis/01_annual_trends.pdf",
    "Figure2" = "01_plot_montecarlo_analysis/02_obs_vs_simul.pdf",
    "Figure3" = "01_plot_montecarlo_analysis/03_by_field.pdf",
    "Figure4" = "01_plot_montecarlo_analysis/04_by_country.pdf",
    "Figure5" = "02_plot_covid_analysis/01_covid_coeffs.pdf",
    "Figure6" = "02_plot_covid_analysis/01_covid_sims.pdf",
    "Figure7" = "04_make_plots_v2/main_forest_plot.pdf",
    "Figure8" = "04_make_plots_v2/supp_temporal_stability.pdf",
    "Figure9" = "09_heterogeneity_analysis/supp_heterogeneity_stem.pdf"
)

for (nm in names(figures)) {
    src <- here::here("output", figures[[nm]])
    if (!file.exists(src)) stop("Missing figure: ", src, call. = FALSE)

    # PDF: vector, one page per figure.
    pdf_out <- file.path(out_dir, paste0(nm, ".pdf"))
    file.copy(src, pdf_out, overwrite = TRUE)
    npages <- as.integer(sub(".*Pages:\\s+", "",
        grep("Pages:", system2("pdfinfo", shQuote(pdf_out), stdout = TRUE), value = TRUE)))
    stopifnot(npages == 1)

    # PNG at 600 dpi as a raster fallback.
    system2("pdftoppm", c("-png", "-r", "600", "-singlefile",
                          shQuote(pdf_out), shQuote(file.path(out_dir, nm))))
    message(sprintf("%-8s <- %s", nm, figures[[nm]]))
}
message("Wrote figures to ", out_dir)
