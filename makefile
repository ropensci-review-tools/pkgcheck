LFILE = README
YFILE = data-raw/insert-yaml-in-use-action
VIGNETTE = extending-checks

all: help

doc: ## Update package documentation with `roxygen2`
	Rscript -e "roxygen2::roxygenise()"; \

init: ## Initialize pkgdown site
	echo "pkgdown::init_site()" | R --no-save -q

pkgdown: ## Build entire pkgdown site
	echo "pkgdown::build_site()" | R --no-save -q

pkgdowncheck: ## Check 'pkgdown' site structure
	echo "pkgdown::check_pkgdown()" | R --no-save -q

vignette: ## Build pkgdown article
	echo "pkgdown::build_article('$(VIGNETTE)',quiet=FALSE)" | R --no-save -q

knith: $(LFILE).Rmd ## Render README as HTML
	echo "rmarkdown::render('$(LFILE).Rmd',output_file='$(LFILE).html')" | R --no-save -q

knitr: $(LFILE).Rmd ## Render README as markdown
	echo "rmarkdown::render('$(LFILE).Rmd',output_file='$(LFILE).md')" | R --no-save -q

open: ## Open main HTML vignette in browser
	xdg-open docs/articles/$(VIGNETTE).html &

allcon: ## Run 'allcontributors::add_contributors'
	Rscript -e 'allcontributors::add_contributors()'

check: ## Run `rcmdcheck`
	Rscript -e 'rcmdcheck::rcmdcheck()'

checkcran: ## Run `rcmdcheck with '--as-cran'`
	Rscript -e 'rcmdcheck::rcmdcheck(args = list("--as-cran", "--run-donttest"))'

test: ## Run all tests
	RRT_TEST_ALL=true Rscript -e 'testthat::test_local()'

testfile: ## Run all tests in a test file
	RRRT_TEST_ALL=true Rscript -e 'testthat::test_local(filter = commandArgs(trailingOnly = TRUE)[1])' "$1"

pkgcheck: ## Run `pkgcheck` and print results to screen.
	Rscript -e 'library(pkgcheck); checks <- pkgcheck(); print(checks); summary (checks)'

urls: ## Apply 'urlchecker::url_update()' to update all URLs
	Rscript -e 'urlchecker::url_update()'

clean: ## Clean all junk files, including all pkgdown docs
	rm -rf *.html *.png README_cache docs/

help: ## Show this help
	@printf "Usage:\033[36m make [target]\033[0m\n"
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-20s\033[0m %s\n", $$1, $$2}'
