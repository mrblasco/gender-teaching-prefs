# ======================================================================
# Export the AGGREGATE data behind every figure and table of the paper
# ----------------------------------------------------------------------
# Gathers the aggregate (non-microdata) results produced by the analysis
# scripts in scripts/ and writes one tidy CSV per figure/table to
# replication/data/, together with a manifest (MANIFEST.csv) that maps
# each file to the figure/table of the paper it reproduces.
#
# Nothing here touches the licensed OpenSyllabus microdata: it only reads
# outputs already written to output/ by `make all` (see README.md) and
# refuses to export any column that could identify an individual,
# a syllabus, or an institution.
#
# Usage (from the repository root):
#   Rscript replication/R/export_aggregate_data.R
# ======================================================================

suppressMessages(library(ggplot2))

root    <- here::here()
out_dir <- file.path(root, "replication", "data")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Columns that must never appear in a public file.
forbidden <- c("institution", "syllabus", "syllabus_id", "id", "instructor",
               "name", "url", "ror", "doi", "title")

# ---- Readers ---------------------------------------------------------
read_csv_file <- function(path) read.csv(path, check.names = FALSE)

# Data of a ggplot (or of a named element of a list of ggplots).
read_plot_data <- function(path, element = NULL) {
    x <- readRDS(path)
    if (!is.null(element)) x <- x[[element]]
    as.data.frame(x$data)
}

read_rds_df <- function(path) as.data.frame(readRDS(path))

# ---- Manifest --------------------------------------------------------
# id          : file name written to replication/data/
# item        : figure/table of the paper it reproduces
# description : what each row is
# source      : path under output/ the data are read from
# reader      : how to read it
# element     : (ggplot lists only) element holding the plot
manifest <- data.frame(
    stringsAsFactors = FALSE,
    id = c(
        # ---- main text
        "fig1_annual_trends",
        "fig2_observed_vs_simulated",
        "fig3_by_field",
        "fig4_by_region",
        "fig5_covid_coefficients",
        "fig6_covid_simulations",
        "fig7_pooled_estimates",
        "fig8_year_specific_estimates",
        "fig9_s6_heterogeneity",
        # ---- supplementary
        "tableS1_country",
        "tableS2_fields",
        "tableS3_years",
        "tableS4_team_composition",
        "tableS5_course_level",
        "figS1_trends",
        "figS2_representativeness_country",
        "figS2_correlations_country",
        "figS3_representativeness_field",
        "figS3_correlations_field",
        "figS4_covid_trends",
        "figS5_leading_instructor",
        "figS7_gaps_by_course_level",
        "figS7_composition_by_course_level",
        "figS7_solo_share_by_course_level",
        "figS7_attenuation",
        "figS8_gaps_vs_female_share",
        "figS8_female_share_by_year",
        "figS8_gap_share_correlation",
        "figS9_S13_robustness",
        # ---- supporting tables
        "supp_teams_count",
        "supp_teams_count_by_field",
        "supp_model_information"
    ),
    item = c(
        "Figure 1", "Figure 2", "Figure 3", "Figure 4", "Figure 5",
        "Figure 6", "Figure 7", "Figure 8", "Figure 9, Figure S6",
        "Table S1", "Table S2", "Table S3", "Table S4", "Table S5",
        "Figure S1", "Figure S2", "Figure S2", "Figure S3", "Figure S3",
        "Figure S4", "Figure S5", "Figure S7", "Figure S7", "Figure S7",
        "Figure S7", "Figure S8", "Figure S8", "Figure S8",
        "Figures S9-S13", "Team counts, observed vs simulated",
        "Team counts by field, observed vs simulated",
        "Number of estimates per outcome"
    ),
    source = c(
        "01_plot_montecarlo_analysis/data_fig_annual_trends.csv",
        "01_plot_montecarlo_analysis/data_fig_obs_vs_simul.csv",
        "01_plot_montecarlo_analysis/data_fig_by_field.csv",
        "01_plot_montecarlo_analysis/data_fig_by_region.csv",
        "02_plot_covid_analysis/fig_covid.rds",
        "02_plot_covid_analysis/fig_covid.rds",
        "04_make_plots_v2/results_pooled.rds",
        "04_make_plots_v2/results_year_specific.rds",
        "09_fit_heterogeneity/coeffs_heterogeneity.csv",
        "90_supplementary/si_table_country.csv",
        "90_supplementary/si_table_fields.csv",
        "90_supplementary/si_table_years.csv",
        "90_supplementary/si_table_composition.csv",
        "90_supplementary/si_course_level.csv",
        "90_supplementary/data_fig_trends.csv",
        "06_plots_representative/figs_representative.rds",
        "06_plots_representative/corr_by_country.csv",
        "06_plots_representative/figs_representative.rds",
        "06_plots_representative/corr_by_field.csv",
        "02_plot_covid_analysis/plot_covid_trends.rds",
        "09_fit_heterogeneity/coeffs_leading.csv",
        "09_fit_heterogeneity/age_t1_coeffs_by_level.csv",
        "09_fit_heterogeneity/age_composition_by_level.csv",
        "09_fit_heterogeneity/age_solo_share_by_level.csv",
        "09_heterogeneity_analysis/age_confound/t1_attenuation.csv",
        "09_fit_heterogeneity/age_t2_gap_vs_share.csv",
        "09_fit_heterogeneity/age_female_share_by_year.csv",
        "09_heterogeneity_analysis/age_confound/t2_gap_share_correlation.csv",
        "05_plot_robustness_checks/data_robustness_coefficients.csv",
        "01_plot_montecarlo_analysis/supp_teams_count_wide.csv",
        "01_plot_montecarlo_analysis/supp_teams_count_field_wide.csv",
        "04_make_plots_v2/supp_table_model_information.csv"
    ),
    reader = c(
        rep("csv", 4), "plot", "plot", "rds", "rds", "csv",
        rep("csv", 6),
        "plot", "csv", "plot", "csv", "plot",
        rep("csv", 8), "csv",
        "csv", "csv", "csv"
    )
)

# Element of the saved list that holds the ggplot (plot readers only).
manifest$element <- NA_character_
manifest$element[manifest$id == "fig5_covid_coefficients"]      <- "coeffs"
manifest$element[manifest$id == "fig6_covid_simulations"]       <- "simulations"
manifest$element[manifest$id == "figS2_representativeness_country"] <- "all"
manifest$element[manifest$id == "figS3_representativeness_field"]   <- "by_field"
stopifnot(nrow(manifest) == 32)

# ---- Export ----------------------------------------------------------
manifest$rows <- NA_integer_
manifest$cols <- NA_character_

for (i in seq_len(nrow(manifest))) {
    m    <- manifest[i, ]
    path <- file.path(root, "output", m$source)
    if (!file.exists(path)) stop("Missing source: ", path, call. = FALSE)

    d <- switch(
        m$reader,
        csv  = read_csv_file(path),
        rds  = read_rds_df(path),
        plot = read_plot_data(path, if (is.na(m$element)) NULL else m$element)
    )

    # Harmonise a label column / typo in the covid simulation plot data.
    if (m$id == "fig6_covid_simulations") {
        names(d)[names(d) == "name"] <- "formation"
        d$formation <- sub("gener-neutral", "gender-neutral", d$formation)
    }

    # Drop plotting artefacts.
    d <- d[, setdiff(names(d), ".group"), drop = FALSE]

    # Disclosure check: aggregate data only.
    bad <- intersect(tolower(names(d)), forbidden)
    if (length(bad)) {
        stop(m$id, ": refusing to export column(s): ",
             paste(bad, collapse = ", "), call. = FALSE)
    }

    write.csv(d, file.path(out_dir, paste0(m$id, ".csv")), row.names = FALSE)
    manifest$rows[i] <- nrow(d)
    manifest$cols[i] <- paste(names(d), collapse = "; ")
    message(sprintf("%-36s %6d rows  <- %s", m$id, nrow(d), m$source))
}

write.csv(
    manifest[, c("id", "item", "source", "rows", "cols")],
    file.path(out_dir, "MANIFEST.csv"), row.names = FALSE
)
message("\nWrote ", nrow(manifest), " files and MANIFEST.csv to ", out_dir)
