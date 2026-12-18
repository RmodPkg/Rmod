# Makefile that builds all the documentation (roxygen, pdf vignettes, pkgdown)
# Usage:
# - update package documentation:                  > make man
# - update packaged skill:                         > make skill
# - update docu, skills, pdf vignettes and site:   > make site
# - preview site in browser:                       > make preview
# - stop fallback preview server:                  > make preview-stop
# - installs package:                              > make install
# - installs package (incl. vignettes):            > make install-full
# - runs check:                                    > make check
# - runs check without tests:                      > make check-only
# - runs full test suite:                          > make test
# - runs coverage test:                            > make covr
# - builds all docu, installs and checks pkg:      > make full
# - like "full" but also coverage test:            > make full-all
# - like "full-all":                               > make

# dependencies: man -> readme -> pdfs, skill -> site -> preview

PORT       := 3900
SERVE_DIR  := .
PID_FILE   := .http-server.pid

.PHONY: all man readme pdfs site preview preview-stop skill install install-full check test covr full full-all

# Default target executes the four core steps in strict order
all: full-all

# Document package
man:
	Rscript -e "devtools::document()"
	rsync -a --delete --include='*.Rmod' --exclude='*' inst/examples/ ../RmodExamples/

# Build README.md from README.Rmd (and derive pkgdown/index.md)
readme: man
	Rscript -e "devtools::build_readme()"
	sed -e '/<!-- badges: start -->/,/<!-- badges: end -->/d' \
	    -e '/<!-- github-only:start -->/,/<!-- github-only:end -->/d' \
	    -e '/<!-- pkgdown-only:start/d' \
	    -e '/pkgdown-only:end -->/d' \
	    README.md > pkgdown/index.md
	$(MAKE) skill

# Mirrors packaged Rmod skill (sugar/skills/rmod) with docs and examples
skill:
	@echo "Syncing packaged Rmod skill ..."
	mkdir -p sugar/skills/rmod/rd sugar/skills/rmod/manual sugar/skills/rmod/articles sugar/skills/rmod/examples
	rsync -a --delete --delete-excluded --include='*.Rd' --exclude='*' man/ sugar/skills/rmod/rd/
	rsync -a --delete --delete-excluded --include='*.Rmd' --exclude='*' inst/manual/ sugar/skills/rmod/manual/
	rsync -a --delete --delete-excluded --include='web_*.Rmd' --include='README.Rmd' --exclude='*' vignettes/articles/ README.Rmd sugar/skills/rmod/articles/
	rsync -a --delete --delete-excluded --include='*.Rmod' --exclude='*' inst/examples/ sugar/skills/rmod/examples/

	@echo "Installing to ~/.agents/skills/ ..."
	mkdir -p ~/.agents/skills/rmod
	rsync -a --delete sugar/skills/rmod/ ~/.agents/skills/rmod/

# Trigger the Makefile in ./inst/pdfs
pdfs: readme
	$(MAKE) -C inst/pdfs

# Build pkgdown site
site: pdfs skill
	Rscript -e "pkgdown::build_site()"
	$(MAKE) preview

# browser preview
preview: preview-stop
	@python3 -m http.server $(PORT) --directory $(SERVE_DIR) >/tmp/http-server.log 2>&1 & echo $$! > $(PID_FILE)
	@for i in $$(seq 1 20); do \
		curl -s -o /dev/null "http://localhost:$(PORT)/" && break; \
		sleep 0.2; \
	done
	@"$$BROWSER" "http://localhost:$(PORT)/docs/index.html" 2>/dev/null || true

# Stop the server
preview-stop:
	@if [ -f $(PID_FILE) ]; then \
		kill $$(cat $(PID_FILE)) 2>/dev/null || true; \
		rm -f $(PID_FILE); \
	fi

# Install package (importantly also installs packaged example Rmod files)
install:
	Rscript -e "devtools::install(dependencies = FALSE)"

# Install package including vignettes
install-full:
	Rscript -e "devtools::document()"
	Rscript -e "devtools::install(build_vignettes = TRUE)"

# Check (including CRAN only testing)
check:
	Rscript -e "devtools::check()"

# Check (excluding testing)
check-only:
	Rscript -e "devtools::check(args = \"--no-tests\")"

# run full test
test:
	Rscript -e "Sys.setenv(\"RMOD_TEST_FULL\" = \"true\"); devtools::load_all(); tinytest::test_all()"

# Run coverage test
covr:
	Rscript -e "covr::report(file = \"covr/covr_report.html\", browse = FALSE)"

# Do everything (no browser preview)
full:
	$(MAKE) install
	$(MAKE) site
	$(MAKE) install-full
	$(MAKE) check
	$(MAKE) test

# Do everything (no browser preview) including coverage test
full-all:
	$(MAKE) full
	$(MAKE) covr