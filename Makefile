.PHONY: all update check-build-deps assets sync-assets clean-obsolete javascript translations extract doc test build demo-help-index install clean coverage \
	help help-html help-md help-zip help-index help-diff

js_src := $(wildcard javascript/*.js)
js_out := $(js_src:javascript/%.js=pytis/assets/resources/scripts/%.js)

all: doc update

update: check-build-deps clean-obsolete translations assets

# Report the build tools missing in the current environment before they are
# actually invoked by the targets below.  The tools are not installed here on
# purpose -- 'make' must not modify the environment it runs in (and it can not
# tell whether the right virtual environment is active).
check-build-deps:
	@tools/dependency-group.py --check build
	@for tool in rsync msgfmt msggrep; do \
		command -v $$tool >/dev/null || \
			{ echo "Missing program: $$tool (install 'rsync' and 'gettext')" >&2; exit 1; }; \
	done
	@rsync --info=help >/dev/null 2>&1 || \
		{ echo "rsync >= 3.1 is needed (on macOS install it from Homebrew)" >&2; exit 1; }

# The generated data directories moved under 'assets'.  Working copies created
# before that still contain them in their former locations, where they are no
# longer ignored by git, so they break the sdist build.  This target may be
# removed once all the working copies around are rebuilt.
clean-obsolete:
	rm -rf pytis/resources pytis/translations

assets: sync-assets javascript

sync-assets:
	git ls-files resources icons | grep -v '^icons/src/' | rsync -a --info=name --delete --files-from=- ./ pytis/assets/
	mkdir -p pytis/assets/help
	# The files are only updated (not created again), as the running
	# applications and exports may be using them.
	rsync -a --info=name --delete --delete-excluded \
		--exclude='.*' --exclude='*~' --exclude='search-index.*' \
		--exclude=/pytis/screenshots.py --include=/pytis --include=/demo --exclude='/*' \
		help/ pytis/assets/help/

javascript: $(js_out)

pytis/assets/resources/scripts/%.js: javascript/%.js
	mkdir -p $(@D)
	python3 -m rjsmin < $< > $@

translations:
	make -C translations

extract:
	make -C translations extract

doc:
	python -m lcg.make doc/tutorials/Fields.txt doc/html

# The help of Pytis Demo, see "Export" in doc/standards/help.md.  The exports
# connect to the database according to config.py (or make help CONFIG=<file>).
#
#   make help        all of the following (run in parallel)
#   make help-html   help/html              the complete help in HTML
#   make help-md     help/md                the complete help in Markdown
#   make help-zip    help/*.zip             archives of both exports
#   make help-index  help/demo/search-index.*.json  the index for searching in
#                    the application (the HTML export has its own data)
#   make help-diff   help/diff.html         changes of the texts since
#                    origin/master (or make help-diff BASE=<commit>)

help_output := help
HELP_LANG ?= cs
BASE ?= origin/master
CONFIG ?= config.py
# The interpreter itself, not the pyenv script, which would lose the variable
# DYLD_FALLBACK_LIBRARY_PATH on macOS.
PYTHON ?= $(shell pyenv which python 2>/dev/null || command -v python3)

run_help :=
ifeq ($(shell uname),Darwin)
# Homebrew libraries (libmagic) would not be found on macOS otherwise.
run_help += DYLD_FALLBACK_LIBRARY_PATH=/opt/homebrew/lib:/usr/local/lib:/usr/lib
endif
run_help += $(PYTHON) -m pytis.help

# Export by the command $(1) with the arguments $(3) into $(help_output)/$(2),
# logged to $(help_output)/$(2).log.  The previous export is only replaced when
# the new one is finished.  The exit status 1 without an exception only means
# reported problems (such as invalid references), the export is complete.
define help_export
@echo "$(help_output)/$(2): exporting..."
@mkdir -p $(help_output)
@rm -rf $(help_output)/$(2).new
@$(run_help) --config=$(CONFIG) $(1) $(help_output)/$(2).new $(3) --lang $(HELP_LANG) > $(help_output)/$(2).log 2>&1; status=$$?; \
if [ $$status -ne 0 ]; then \
	if [ $$status -ne 1 ] || grep -q '^Traceback' $(help_output)/$(2).log; then \
		echo "$(help_output)/$(2): failed, see $(help_output)/$(2).log" >&2; exit 1; \
	fi; \
	echo "$(help_output)/$(2): problems reported at the end of $(help_output)/$(2).log" >&2; \
fi
@rm -rf $(help_output)/$(2)
@mv $(help_output)/$(2).new $(help_output)/$(2)
@echo "$(help_output)/$(2): done"
endef

help: check-build-deps
	@$(MAKE) -j4 help-zip help-index help-diff

help-html: check-build-deps assets translations
	$(call help_export,html,html,--all)

help-md: check-build-deps assets translations
	$(call help_export,markdown,md,)

help-zip: help-html help-md
	@cd $(help_output) && for name in html md; do \
		rm -f $$name.zip && zip -qr $$name.zip $$name || exit 1; \
	done
	@echo "$(help_output)/*.zip: done"

help-index: check-build-deps assets translations
	@mkdir -p $(help_output)
	@$(run_help) --config=$(CONFIG) index --lang $(HELP_LANG) > $(help_output)/index.log 2>&1 || \
		{ echo "The help index failed, see $(help_output)/index.log" >&2; exit 1; }
	@echo "help/demo/search-index.*.json: done"

# The dumps must be made by the same version of the generator, so the original
# specifications and topics are combined with the current code of Pytis.  They
# are put into a system temporary directory (cleaned up by the system).
help-diff: check-build-deps assets translations
	@mkdir -p $(help_output)
	@old=$$(mktemp -d) && \
	{ rsync -a --exclude=/pytis/demo --exclude=/pytis/defs \
	        pytis "$$old/" && \
	  git archive -o "$$old/src.tar" $(BASE) pytis/demo pytis/defs help && \
	  tar -x -f "$$old/src.tar" -C "$$old" && cp $(CONFIG) "$$old/config.py" && \
	  (cd "$$old" && $(run_help) --config=config.py dump "$$old/old.json" --lang $(HELP_LANG)) && \
	  $(run_help) --config=$(CONFIG) dump "$$old/new.json" --lang $(HELP_LANG) && \
	  $(run_help) --config=$(CONFIG) diff "$$old/old.json" "$$old/new.json" $(help_output)/diff.html \
	              --lang $(HELP_LANG); \
	} > $(help_output)/diff.log 2>&1 || \
		{ echo "$(help_output)/diff.html: failed, see $(help_output)/diff.log" >&2; exit 1; }
	@echo "$(help_output)/diff.html: done (since $(BASE))"

test:
	python -m pytest doc pytis -v

# Check the published application API (pytis.api) against its recorded
# signature.  With REV=<revision>, report the changes which break applications
# against given Git revision instead.
check-api:
	tools/check-api.py $(if $(REV),--against $(REV))

build: update demo-help-index
	flit build

# The index for searching in the help of Pytis Demo installed from the package.
# It needs no configuration file nor database, but unlike the other targets
# needed by 'build', it reads the specifications, so Pytis must be able to run
# in the current environment.
demo-help-index: update
	for lang in cs en; do \
		PYTHONPATH=. $(run_help) index --module pytis.demo --module pytis.defs \
			--help-dir pytis/assets/help/demo --title 'Pytis Demo' --lang $$lang || exit 1; \
	done

install:
	# Only for development installs.  Use pip for production/user installs.
	flit install --symlink

clean: clean-obsolete
	rm -rf dist pytis/assets doc/html
	cd $(help_output) && rm -rf html md *.new *.zip *.log diff.html
	make -C translations clean

coverage:
	coverage run --source=pytis -m pytest doc pytis
	coverage report
