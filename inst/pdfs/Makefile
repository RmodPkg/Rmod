# Makefile to build all vignettes in /inst/pdfs to PDFs and copy them to /docs/pdfs for pkgdown

DOCS_DIR := ../../docs/pdfs
SRC_DIR := ../../vignettes/articles
MAN_DIR := ../manual

RMD_FILES := $(wildcard *_pdf.Rmd)
# PDF_FILES := $(RMD_FILES:_pdf.Rmd=.pdf)
PDF_FILES := $(RMD_FILES:.Rmd=.pdf)

.PHONY: all clean rebuild

# Default target: build PDFs and copy them
all: .copy_stamp

# Pattern rule: build each PDF from its Rmd
%_pdf.pdf: %_pdf.Rmd $(SRC_DIR)/%.Rmd
	Rscript -e "library(Rmod); rmarkdown::render('$<', output_format = pinp::pinp(), output_file = '$@')"

# Extra dependencies
web_blocks_pdf.pdf: $(MAN_DIR)/blocks_details.Rmd
# web_calib_part_pdf.pdf:
web_get_started_pdf.pdf: $(MAN_DIR)/variables.Rmd $(MAN_DIR)/grammar.Rmd $(MAN_DIR)/blocks_short.Rmd $(MAN_DIR)/simpleRmod.Rmd $(MAN_DIR)/Rmodobj.Rmd $(MAN_DIR)/output.Rmd $(MAN_DIR)/reset.Rmd
web_multidim_pdf.pdf: $(MAN_DIR)/multidim_details.Rmd
web_preproc_pdf.pdf: $(MAN_DIR)/preproc_details.Rmd
# web_refactoring_pdf.pdf:
web_runtime_cond_pdf.pdf: $(MAN_DIR)/runtime_cond_details.Rmd
web_speed_pdf.pdf: $(SRC_DIR)/img/rbc_trade_off.pdf $(SRC_DIR)/img/blanchard_trade_off.pdf
# web_sugar_pdf.pdf:
# web_unanticipated_pdf.pdf:
# web_underhood_pdf.pdf:

.copy_stamp: $(PDF_FILES)
	@mkdir -p $(DOCS_DIR)
	@cp -u $(PDF_FILES) $(DOCS_DIR)/
	@echo "Copied PDFs to $(DOCS_DIR)/"
	@touch .copy_stamp

# Clean generated PDFs and auxiliary files
clean:
	@rm -f $(PDF_FILES)
	@rm -f *.log
	@rm -f *.tex
	@rm -f $(DOCS_DIR)/*.pdf
	@rm -f .copy_stamp
	@echo "Cleaned generated PDFs and auxiliary files."

# Force rebuild everything
rebuild:
	$(MAKE) clean
	$(MAKE) all
