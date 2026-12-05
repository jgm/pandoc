SHELL:=bash
VERSION?=$(shell grep '^[Vv]ersion:' pandoc.cabal | awk '{print $$2;}')
PANDOC_CLI_VERSION?=$(shell grep '^[Vv]ersion:' pandoc-cli/pandoc-cli.cabal | awk '{print $$2;}')
SOURCEFILES?=$(shell git ls-files src pandoc-cli pandoc-server pandoc-lua-engine | grep "\.hs$$")
PANDOCSOURCEFILES?=$(shell git ls-files src | grep "\.hs$$")
DOCKERIMAGE=quay.io/benz0li/ghc-musl:9.10
TIMESTAMP=$(shell date "+%Y%m%d_%H%M")
LATESTBENCH=$(word 1,$(shell ls -t bench_*.csv 2>/dev/null))
BASELINE?=$(LATESTBENCH)
ROOT?=Text.Pandoc
ifeq ($(BASELINE),)
BASELINECMD=
else
BASELINECMD=--baseline $(BASELINE)
endif
WEBSITE=../../web/pandoc.org
REVISION?=1
BENCHARGS?=--csv bench_$(TIMESTAMP).csv $(BASELINECMD) --timeout=6 +RTS -T --nonmoving-gc -RTS $(if $(PATTERN),--pattern "$(PATTERN)",)
pandoc=$(shell cabal list-bin $(CABALOPTS) pandoc-cli)
OPTIMIZE_WASM?=1
ARTIFACTS?=artifacts

all: build test binpath ## build executable and run tests
.PHONY: all

build: ## build executable
	cabal build \
	  $(CABALOPTS) pandoc-cli
.PHONY: build

prof: ## build with profiling and optimizations
	cabal build --enable-profiling all
.PHONY: prof

binpath: ## print path of built pandoc executable
	@cabal list-bin -v0 $(CABALOPTS) pandoc-cli
.PHONY: binpath

ghcid: ## run ghcid
	ghcid -c 'cabal repl pandoc'
.PHONY: ghcid

repl:  ## run cabal repl
	cabal repl $(CABALOPTS) pandoc
.PHONY: repl

linecounts: ## print line counts for each module
	@wc -l $(SOURCEFILES) | sort -n
.PHONY: linecounts

# Note:  to accept current results of golden tests,
# make test TESTARGS='--accept'
test:  ## unoptimized build and run tests with cabal
	cabal test \
	  $(CABALOPTS) \
	  --test-options="--hide-successes --ansi-tricks=false $(TESTARGS)" all
.PHONY: test

flake.lock: flake.nix stack.yaml
	nix flake update all-cabal-hashes

quick-stack: ## unoptimized build and tests with stack
	stack install \
	  --system-ghc \
	  --fast \
	  --test \
	  --test-arguments='-j4 --hide-successes --ansi-tricks=false $(TESTARGS)'
.PHONY: quick-stack

prerelease: validate-epub README.md fix_spacing check-cabal check-stack checkdocs man check-version-sync check-changelog check-manversion uncommitted_changes ## prerelease checks
.PHONY: prerelease

release: ## build and download release binaries
	rm -rf $(ARTIFACTS)
	mkdir -p $(ARTIFACTS)
	make -j2 -C . github-build-release circleci-build-release
	make -j2 -C . sign-macos-arm64 sign-macos-x86_64
.PHONY: release

github-build-release: ## build Windows and intel mac release candidates on github
	sh tools/github-build-release.sh $(ARTIFACTS)
.PHONY: github-build-release

circleci-build-release: ## build linux, arm64 mac, and wasm release candidates on circleci
	sh tools/circleci-build-release.sh $(ARTIFACTS)
.PHONY: circleci-build-release

sign-macos-arm64: ## notarize macos arm64 and copy packages to ARTIFACTS
	unzip -d $(ARTIFACTS) $(ARTIFACTS)/macos-arm64.zip
	make -C $(ARTIFACTS)/macos-arm64 && \
		cp $(ARTIFACTS)/macos-arm64/pandoc-*.{pkg,zip} $(ARTIFACTS)/ && \
		rm -rf $(ARTIFACTS)/macos-arm64 $(ARTIFACTS)/macos-arm64.zip
.PHONY: sign-macos-arm64

sign-macos-x86_64: ## notarize macos x86 and copy packages to ARTIFACTS
	unzip -d $(ARTIFACTS) $(ARTIFACTS)/macos-x86_64.zip
	make -C $(ARTIFACTS)/macos-x86_64 && \
		cp $(ARTIFACTS)/macos-x86_64/pandoc-*.{pkg,zip} $(ARTIFACTS)/ && \
		rm -rf $(ARTIFACTS)/macos-x86_64 $(ARTIFACTS)/macos-x86_64.zip
.PHONY: sign-macos-x86_64

uncommitted_changes:
	! git diff | grep '.'
.PHONY: uncommitted_changes

authors:  ## prints unique authors since last released version
	git log --pretty=format:"%an" $$(git tag -l | grep '[^0-9]' | sort | tail -1)..HEAD | sort | uniq | while read -r; do grep -i -q "^- $$REPLY" AUTHORS.md || echo $$REPLY ; done

LOG.md:
	git log $$(git describe --tags --abbrev=0)..HEAD --mailmap --reverse --format=format:'  * %s%n    %aN%n%w(78,4,4)%b' | sed -e '/^ *John MacFarlane$$/d' | sed -e 's/  *$$//' > $@
.PHONY: LOG.md

check-stack:
	$$HOME/.local/bin/stack-lint-extra-deps --no-exit # check that stack.yaml dependencies are up to date
	! grep 'git:' stack.yaml # use only released versions
.PHONY: check-stack

check-cabal: check-released check-sdist cabal-check
.PHONY: check-cabal

check-sdist: git-files.txt sdist-files.txt  ## Check that all committed test/data files are in sdist
	@echo "Checking to see if all committed test/data files are in sdist."
	diff -u $^
.PHONY: check-sdist

check-released: ## Check that only released versions of dependencies are used
	! grep 'git:' cabal.project # use only released versions
.PHONY: check-released

cabal-check: ## Run cabal check on all packages
	@for pkg in . pandoc-lua-engine pandoc-server pandoc-cli; \
	do \
	     pushd $$pkg ; \
	     cabal check --ignore=missing-upper-bounds ; \
	     cabal outdated --exit-code || exit 1 ; \
	     popd ; \
	done
.PHONY: cabal-check

check-version-sync:
	@echo "Checking for match between pandoc and pandoc-cli versions"
	[ $(VERSION) == $(PANDOC_CLI_VERSION) ]
	@echo "Checking that pandoc-cli depends on this version of pandoc"
	grep 'pandoc == $(VERSION)' pandoc-cli/pandoc-cli.cabal
.PHONY: check-version-sync

check-changelog:
	@echo "Checking for changelog entry for this version"
	rg '## pandoc $(VERSION) \(\d\d\d\d-\d\d-\d\d\)' changelog.md
.PHONY: check-changelog

check-manversion:
	@echo "Checking version number in man pages"
	grep '"pandoc $(VERSION)"' "pandoc-cli/man/pandoc.1"
	grep '"pandoc $(VERSION)"' "pandoc-cli/man/pandoc-server.1"
	grep '"pandoc $(VERSION)"' "pandoc-cli/man/pandoc-lua.1"
.PHONY: check-manversion

checkdocs:
	@echo "Checking for tabs in manual."
	! rg -n -e '\t' \
	   MANUAL.txt changelog.md doc/pandoc-server.md doc/pandoc-lua.md
.PHONY: checkdocs

bench: ## build and run benchmarks
	cabal bench -O1 --benchmark-options='$(BENCHARGS)' 2>&1 | tee "bench_$(TIMESTAMP).txt"
.PHONY: bench

reformat: ## reformat with stylish-haskell
	for f in $(SOURCEFILES); do echo $$f; stylish-haskell -i $$f ; done
.PHONY: reformat

lint: ## run hlint
	hlint --report=hlint.html $(SOURCEFILES) || open hlint.html
.PHONY: lint

fix_spacing: ## fix trailing newlines and spaces
	@ERRORS=0; echo "Checking for spacing errors..." && for f in $(SOURCEFILES); do printf '%s\n' "`cat $$f`" | sed -e 's/  *$$//' > $$f.tmp; diff -u $$f $$f.tmp || ERRORS=1; mv $$f.tmp $$f; done; [ $$ERRORS -eq 0 ] || echo "Spacing errors have been fixed; please commit the changes."; exit $$ERRORS
.PHONY: fix_spacing

changes_github: ## copy this release's changes in gfm
	@$(pandoc) --lua-filter tools/extract-changes.lua changelog.md -t gfm --wrap=none --template tools/changes_template.html | sed -e 's/\\#/#/g'
.PHONY: changes_github

man: pandoc-cli/man/pandoc.1 pandoc-cli/man/pandoc-server.1 pandoc-cli/man/pandoc-lua.1 ## build man pages
.PHONY: man

latex-package-dependencies: ## print packages used by default latex template
	$(pandoc) lua tools/latex-package-dependencies.lua
.PHONY: latex-package-dependencies

coverage: ## code coverage information
	cabal test \
	  --ghc-option=-fhpc \
	  $(CABALOPTS) \
	  --test-options="--hide-successes --ansi-tricks=false $(TESTARGS)"
	hpc markup --destdir=coverage test/test-pandoc.tix
	open coverage/hpc_index.html
.PHONY: coverage

transitive-deps: ## print transitive dependencies
	cabal-plan topo | sort | sed -e 's/-[0-9]\..*//'
.PHONY: transitive-deps

debpkg: ## create linux package
	docker run -v `pwd`:/mnt \
                   -v `pwd`/linux/artifacts:/artifacts \
		   --user $$(id -u):$$(id -g) \
		   -e REVISION=$(REVISION) \
       -e CABALOPTS="-f-export-dynamic -fembed_data_files -fserver -flua --enable-executable-static -j4 --ghc-option=-j4 --ghc-option=-split-sections --ghc-option=-optc-Os --ghc-option=-optl=-pthread" \
		   -w /mnt \
		   --memory=0 \
		   --rm \
		   $(DOCKERIMAGE) \
		   bash \
		   /mnt/linux/make_artifacts.sh
.PHONY: debpkg

pandoc-cli/man/pandoc.1: MANUAL.txt man/pandoc.1.before man/pandoc.1.after pandoc.cabal | build
	$(pandoc) $< -f markdown -t man -s \
		--lua-filter man/manfilter.lua \
		--include-before-body man/pandoc.1.before \
		--include-after-body man/pandoc.1.after \
		--metadata author="" \
    --variable section="1" \
    --variable title="pandoc" \
    --variable header='Pandoc User\[cq]s Guide' \
		--variable footer="pandoc $(VERSION)" \
		-o $@

pandoc-cli/man/%.1: doc/%.md pandoc.cabal | build
	$(pandoc) $< -f markdown -t man -s \
		--lua-filter man/manfilter.lua \
		--metadata author="" \
    --variable section="1" \
    --variable title="$(basename $(notdir $@))" \
    --variable header='Pandoc User\[cq]s Guide' \
		--variable footer="pandoc $(VERSION)" \
    --include-after-body man/pandoc.1.after \
		-o $@


README.md: README.template MANUAL.txt tools/update-readme.lua | build
	$(pandoc) --lua-filter tools/update-readme.lua \
	      --reference-location=section -t gfm $< -o $@

doc/lua-filters.md: tools/update-lua-module-docs.lua  ## update lua-filters.md module docs
	cabal run pandoc-cli -- \
		--standalone \
		--reference-links \
		--columns=66 \
		--from=$< \
		--output=$@ \
		$@
.PHONY: doc/lua-filters.md

download_stats: ## print download stats from GitHub releases
	curl https://api.github.com/repos/jgm/pandoc/releases | \
		jq -r '.[] | .assets | .[] | "\(.download_count)\t\(.name)"'
.PHONY: download_stats

pandoc-templates: ## update pandoc-templates repo
	repo=$$(mktemp -d)/pandoc-templates && \
	git clone git@github.com:jgm/pandoc-templates $$repo && \
	git archive HEAD:data/templates | tar -x -C $$repo && \
	pushd $$repo && \
	git add * && \
	git commit --allow-empty -m "Updated templates for pandoc $(VERSION)" && \
	git tag $(VERSION) && \
	git push && \
	git push --tags && \
	popd
.PHONY: pandoc-templates

update-website: ## update website and upload
	make -C $(WEBSITE) update
	make -C $(WEBSITE)
	make -C $(WEBSITE) upload
.PHONY: update-website

update-translations: ## update data/translations from Babel and Polyglossia
	python3 tools/update-translations.py
.PHONY: update-translations

validate-docx-golden-tests: ## validate docx golden tests against schema
	which xmllint || (echo "xmllint is required" && exit 1)
	test -d ./docx-validator || \
		(git clone https://github.com/devoidfury/docx-validator && \
		cd docx-validator && patch -p1 <../wml.xsd.patch)
	sh ./tools/validate-docx.sh test/docx/golden/*.docx
.PHONY: validate-docx-golden-tests

validate-docx-golden-tests2: ## validate docx golden tests using OOXMLValidator
	which dotnet || (echo "dotnet is required" && exit 1)
	which jq || (echo "jq is required" && exit 1)
	test -d ./OOXML-Validator || \
		(git clone https://github.com/mikeebowen/OOXML-Validator.git \
		&& cd OOXML-Validator && dotnet build --configuration=Release)
	sh ./tools/validate-docx2.sh test/docx/golden/
.PHONY: validate-docx-golden-tests2

node_modules/.bin/ace:
	npm install @daisy/ace

validate-epub: node_modules/.bin/ace | build ## generate an epub and validate it with epubcheck and ace
	which epubcheck || exit 1
	tmp=$$(mktemp -d) && \
  for epubver in 2 3; do \
    file=$$tmp/ver$$epubver.epub ; \
	  $(pandoc) test/epub/wasteland.epub --epub-cover=test/lalune.jpg -Mtitle="The Wasteland" --resource-path test/epub -t epub$$epubver -o $$file --number-sections --toc --quiet && \
	  echo $$file && \
	  epubcheck $$file || exit 1 ; \
  done && \
	./node_modules/.bin/ace $$tmp/ver3.epub -o ace-report-v2 --force

modules.csv: $(PANDOCSOURCEFILES)
	@rg '^import.*Text\.Pandoc\.' --with-filename $^ \
		| rg -v 'Text\.Pandoc\.(Definition|Builder|Walk|Generic)' \
		| sort \
		| uniq \
		| sed -e 's/src\///' \
	        | sed -e 's/\//\./g' \
		| sed -e 's/\.hs:import *\(qualified *\)*\([^ ]*\).*/,\2/' \
		> $@

modules.dot: modules.csv
	@echo "digraph G {" > $@
	@echo "overlap=\"scale\"" >> $@
	@sed -e 's/\([^,]*\),\(.*\)/  "\1" -> "\2";/' $< >> $@
	@echo "}" >> $@

# To get the module dependencies of Text.Pandoc.Parsing:
# make modules.pdf ROOT=Text.Pandoc.Parsing
modules.pdf: modules.dot
	gvpr -f tools/cliptree.gvpr -a '"$(ROOT)"' $< | dot -Tpdf > $@

# make moduledeps ROOT=Text.Pandoc.Parsing
moduledeps: modules.csv  ## Print transitive dependencies of a module ROOT
	@echo "$(ROOT)"
	@$(pandoc) lua tools/moduledeps.lua transitive $(ROOT) | sort
.PHONY: moduledeps

clean: ## clean up
	cabal clean
.PHONY: clean

.PHONY: .FORCE

sdist-files.txt: .FORCE
	cabal sdist --list-only | sed 's/\.\///' | grep '^\(test\|data\)/' | sort > $@

git-files.txt: .FORCE
	git ls-tree -r --name-only HEAD | grep '^\(test\|data\)/' | sort > $@

help: ## display this help
	@echo "Targets:"
	@grep -E '^[ a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "%-16s %s\n", $$1, $$2}'
	@echo
	@echo "Environment variables with default values:"
	@printf "%-16s%s\n" "CABALOPTS" "$(CABALOPTS)"
	@printf "%-16s%s\n" "TESTARGS" "$(TESTARGS)"
	@printf "%-16s%s\n" "BASELINE" "$(BASELINE)"
	@printf "%-16s%s\n" "REVISION" "$(REVISION)"
.PHONY: help

release-checklist: release-checklist-$(VERSION).org
.PHONY: release-checklist

release-checklist-$(VERSION).org: RELEASE-CHECKLIST-TEMPLATE.org
	sed -e 's/RELEASE_VERSION/$(VERSION)/g' $< > $@

hie.yaml: ## regenerate hie.yaml
	gen-hie > $@
.PHONY: hie.yaml

pandoc.wasm: ## build pandoc.wasm
	-rm $@
	wasm32-wasi-cabal update
	wasm32-wasi-cabal build pandoc-cli
ifeq ($(OPTIMIZE_WASM),1)
	echo "Optimizing (this may take a long time, to avoid, set OPTIMIZE_WASM=0)..."
	wasm-opt -Oz $$(wasm32-wasi-cabal list-bin pandoc-cli | tail -1) -o $@
else
	echo "Copying unoptimized pandoc.wasm..."
	cp "$$(wasm32-wasi-cabal list-bin pandoc-cli | tail -1)" "$@"
endif
.PHONY: pandoc.wasm
