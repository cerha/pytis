# This Makefile is created according to the LCG's Makefile for translations.
# See the original for comments...  The logic here slightly differs because we
# don't have separate .cfg file for each domain, so we define the source file
# dependencies directly in the Makefile using find.

# Don't leave a truncated output file behind when a recipe fails.  The shell
# redirections used below create the target before the command which should
# produce its contents even runs, so a failure would result in an empty file
# which make would consider up to date on the next run.
.DELETE_ON_ERROR:

# TODO: Rename pytis-data to pytis-common (or pytis-core).  It is the domain of
# the texts common to all user interfaces (data, presentation, help), not only
# of the data layer.
domains := pytis-data pytis-defs pytis-web pytis-wx pytis-demo
web_domains := pytis-data pytis-web
mo_dir := ../pytis/assets/translations
json_dir := ../pytis/assets/resources/translations
mo_files := $(foreach d, $(domains), $(patsubst $(d).%.po,\
                                      $(mo_dir)/%/LC_MESSAGES/$(d).mo,\
                                      $(wildcard $(d).*.po)))
pot_files := $(patsubst %,%.pot,$(domains))
json_files := $(foreach d, $(web_domains), $(patsubst $(d).%.po,\
                                           $(json_dir)/$(d).%.po.json,\
                                           $(wildcard $(d).*.po)))

all: $(mo_files) $(json_files)
extract: $(wildcard *.po) $(pot_files) $(mo_files) $(json_files)

ifeq ($(MAKECMDGOALS),extract)

# Babel's default keywords include 'gettext', which would extract the domain
# name from JavaScript 'lcg.gettext(domain)' calls as a translatable string, so
# we define the recognized keywords explicitly.
keywords := --no-default-keywords -k _ -k N_ -k ngettext:1,2 -k pgettext:1c,2

# Find the source files matching pattern $(2) in directories $(1), ignoring the
# lock files of Emacs ('.#name' symbolic links to nonexistent targets).
sources = $(shell find $(1) -name '$(strip $(2))' ! -name '.\#*')

pytis-data.pot: $(call sources, $(addprefix ../pytis/, data presentation help), *.py)
pytis-defs.pot: $(call sources, $(addprefix ../pytis/, defs cms), *.py)
pytis-web.pot:  $(call sources, ../pytis/web, *.py) $(call sources, ../javascript, *.js)
pytis-wx.pot:   $(call sources, $(addprefix ../pytis/, form util extensions output remote), *.py)
pytis-demo.pot: $(call sources, ../pytis/demo, *.py) ../pytis/dbdefs/demo.py
$(pot_files):
	pybabel extract -F babel.cfg --add-comments=Translators: $(keywords) -s $(sort $^) -o $@

$(wildcard pytis-data.*.po): pytis-data.%.po: pytis-data.pot
$(wildcard pytis-defs.*.po): pytis-defs.%.po: pytis-defs.pot
$(wildcard pytis-web.*.po): pytis-web.%.po: pytis-web.pot
$(wildcard pytis-wx.*.po): pytis-wx.%.po: pytis-wx.pot
$(wildcard pytis-demo.*.po): pytis-demo.%.po: pytis-demo.pot
$(wildcard *.po):
	msgmerge -q --backup=none --update $@ $< && touch $@

endif

$(mo_dir)/%/LC_MESSAGES/pytis-data.mo: pytis-data.%.po
	@mkdir -p $(dir $@)
	msgfmt -v $< -o $@
$(mo_dir)/%/LC_MESSAGES/pytis-defs.mo: pytis-defs.%.po
	@mkdir -p $(dir $@)
	msgfmt -v $< -o $@
$(mo_dir)/%/LC_MESSAGES/pytis-web.mo: pytis-web.%.po
	@mkdir -p $(dir $@)
	msgfmt -v $< -o $@
$(mo_dir)/%/LC_MESSAGES/pytis-wx.mo: pytis-wx.%.po
	@mkdir -p $(dir $@)
	msgfmt -v $< -o $@
$(mo_dir)/%/LC_MESSAGES/pytis-demo.mo: pytis-demo.%.po
	@mkdir -p $(dir $@)
	msgfmt -v $< -o $@

# The JSON catalogs only contain the messages which actually appear
# in the JavaScript sources.
$(json_dir)/%.po.json: %.po
	@mkdir -p $(dir $@)
	msggrep -N '../javascript/*' $< > $@.po
	pojson $@.po > $@ && rm $@.po

clean:
	rm -rf *.pot $(mo_dir)

.PHONY: all extract clean
