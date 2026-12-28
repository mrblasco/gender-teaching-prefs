OUTDIR := build
INPUT := main.Rmd 
FILES := $(wildcard sections/*.Rmd) refs.bib _output.yml
PDF := $(OUTDIR)/main.pdf
SUPP := $(OUTDIR)/supplement.pdf

OPTS := output_dir = "$(OUTDIR)", output_format = "bookdown::pdf_document2"

# ---- Targets 

pdf :  $(OUTDIR) $(SUPP) $(PDF)
supplement : $(OUTDIR) $(SUPP)

$(OUTDIR):
	@mkdir -p "$@"

# The Supplementary Material is compiled separately and first: the main
# text reads the resolved numbers of its tables/figures from its .aux.
$(SUPP): supplement.Rmd sections/50-supporting.Rmd refs.bib _output.yml
	@echo "🚀 Rendering $@..."
	@Rscript -e 'rmarkdown::render("supplement.Rmd", $(OPTS))'
	@# rmarkdown deletes the .aux; recompile once to keep it (read by R/si_refs.R)
	@xelatex -interaction=nonstopmode -halt-on-error -output-directory=$(OUTDIR) $(OUTDIR)/supplement.tex > /dev/null
	@xelatex -interaction=nonstopmode -halt-on-error -output-directory=$(OUTDIR) $(OUTDIR)/supplement.tex > /dev/null
	@echo "Done"

$(PDF): $(INPUT) $(FILES) $(SUPP) R/si_refs.R
	@echo "🚀 Rendering $@..."
	@Rscript -e 'rmarkdown::render("$<", $(OPTS))'
	@echo "Done"

view:
	@open -a Skim $(PDF)





# ----- Canonical version
TIME := $(shell date '+%Y-%m-%d %H:%M:%S')
DAY := $(shell date '+%Y-%m-%d')
OLD := _canonical/second_revision_$(DAY)/_main.tex

canonical: $(OLD)
$(OLD): _build/_main.tex
	@mkdir -p "$(dir $@)"
	cp $< $@

# ---- Diff 
diff: $(PDF:.pdf=_diff.pdf)
	open -a Skim $<

$(PDF:.pdf=_diff.pdf): $(PDF) 
	@latexdiff _canonical/second_revision_2026-09-25/_main.tex $(PDF:.pdf=.tex) > $(@:.pdf=.tex)
	cd $(dir $@) && xelatex _main_diff.tex

# ----- Clean
clean:
	rm -rf $(DIR)
