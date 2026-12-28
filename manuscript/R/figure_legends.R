# Main-text figures are submitted as standalone files (manuscript/figures/,
# see scripts/13_export_figures.R). The manuscript therefore carries only the
# figure legends, collected at the end; in-text references use fixed numbers.

figure_ids <- c(
    "trends", "montecarlo", "montecarlo-by-field", "montecarlo-by-cntry",
    "covid-coeffs", "covid-simulations", "associations",
    "temporal-stability", "stem"
)

.figure_legends <- new.env()

# Number of a main-text figure (replaces bookdown's \@ref(fig:<id>)).
fig_ref <- function(id) {
    n <- match(id, figure_ids)
    if (is.na(n)) stop("Unknown figure id: ", id, call. = FALSE)
    n
}

# Register the legend of a figure (called where the figure used to be).
fig_caption <- function(id, text) {
    fig_ref(id)
    assign(id, text, envir = .figure_legends)
    invisible(NULL)
}

# Print all legends in figure order (called once, at the end).
print_figure_legends <- function() {
    for (id in figure_ids) {
        if (!exists(id, envir = .figure_legends, inherits = FALSE)) {
            warning("No legend registered for figure: ", id, call. = FALSE)
            next
        }
        cat("**Figure ", fig_ref(id), ".** ",
            get(id, envir = .figure_legends), "\n\n", sep = "")
    }
}
