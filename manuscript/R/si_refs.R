# Cross-references from the main manuscript into the Supplementary Material.
#
# The Supplementary Material is compiled separately (supplement.Rmd), so
# bookdown cannot resolve its labels. After compiling it, we read the
# resolved label numbers from its LaTeX .aux file and look them up here.
#
#   si_ref("tab:SI-country")  -> "S1"
#   si_ref("gender-disambiguation") -> "S1.1"

si_aux <- file.path("build", "supplement.aux")

si_labels <- local({
    if (!file.exists(si_aux)) {
        warning("Supplement not compiled yet (", si_aux, "): ",
                "Supplementary references will print as 'S?'. ",
                "Run `make supplement` first.", call. = FALSE)
        return(character())
    }
    aux <- readLines(si_aux, warn = FALSE)
    # \newlabel{<label>}{{<number>}{<page>}...}
    m <- regmatches(aux, regexec("^\\\\newlabel\\{([^}]+)\\}\\{\\{([^}]*)\\}", aux))
    m <- Filter(length, m)
    stats::setNames(
        vapply(m, `[`, "", 3),
        vapply(m, `[`, "", 2)
    )
})

si_ref <- function(label) {
    # bookdown prefixes labels of numbered headings ("sec:") in some versions
    for (l in c(label, paste0("sec:", label))) {
        if (l %in% names(si_labels)) return(unname(si_labels[[l]]))
    }
    warning("Unknown Supplementary label: ", label, call. = FALSE)
    "S?"
}
