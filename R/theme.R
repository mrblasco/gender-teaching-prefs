require(ggplot2)

theme_custom <- function(base_size = 9, base_family = "Helvetica") {
    theme_minimal(
        base_family = base_family,
        base_size = base_size
    ) +
        theme(
            # Text
            plot.title = element_text(face = "bold"),
            plot.subtitle = element_text(face = "italic"),
            plot.caption = element_blank(),
            axis.title = element_text(
                size = rel(0.9),
                color = "black"
            ),

            # Panels
            panel.background = element_blank(),
            panel.border = element_blank(),
            panel.grid = element_blank(),
            panel.spacing = unit(1.25, "lines"),

            # Facets
            strip.background = element_blank(),
            strip.text = element_text(face = "bold", size = rel(0.95), margin = margin(b = 4)),

            # Axes
            axis.line = element_line(
                linewidth = 0.4,
                color = "black",
            ),
            axis.ticks = element_line(
                linewidth = 0.35,
                color = "black",
            ),
            axis.ticks.length = unit(2, "pt"),

            # Legend
            legend.position = "bottom",
            legend.title = element_blank(),
            legend.key.width = unit(.5, "in"),

            # General
            plot.margin = margin(
                t = 5, r = 5, b = 5, l = 5
            )
        )
}


# ------------------------------------------------------------
# Color palette
# ------------------------------------------------------------

my_colors <- c(
    "#1b9e77", "#d95f02",
    "#7570b3", "#e7298a",
    "#66a61e", "#e6ab02"
)

scale_color_discrete <- function(...) {
    ggplot2::scale_color_manual(values = my_colors, ...)
}
scale_fill_discrete <- function(...) {
    ggplot2::scale_fill_manual(values = my_colors, ...)
}


# ----------------------------------------------------------------------
# Panel letters (journal requirement: A, B, C ... in the upper-left
# corner of every panel of a multi-panel figure).
# ----------------------------------------------------------------------

# Prefix each facet strip with its panel letter and left-align the strip
# text, so the letter sits at the upper-left corner of the panel. Works
# for facet_wrap()/facet_grid() with a single faceting variable.
tag_strips <- function(p, sep = "  ") {
    lay <- ggplot2::ggplot_build(p)$layout$layout
    vars <- setdiff(names(lay), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y", "COORD"))
    stopifnot(length(vars) == 1)
    var <- vars[[1]]
    letters_by_value <- stats::setNames(
        LETTERS[seq_len(nrow(lay))], as.character(lay[[var]])
    )
    orig <- p$facet$params$labeller
    p$facet$params$labeller <- function(labels) {
        out <- orig(labels)
        key <- as.character(labels[[1]])
        out[[1]] <- paste0(letters_by_value[key], sep, out[[1]])
        out
    }
    p + ggplot2::theme(
        strip.text = ggplot2::element_text(hjust = 0, face = "bold")
    )
}
