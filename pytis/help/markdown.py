# -*- coding: utf-8 -*-

# Copyright (C) 2026 Tomáš Cerha <t.cerha@gmail.com>
#
# This program is free software; you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation; either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.

"""Export of the help of a Pytis application into Markdown files.

The export is used by `python -m pytis.help`.

"""
# TODO NOPY2: The module can't be imported under Python 2 (LCG for Python 2
# has no lcg.MarkdownExporter), so it is only imported by pytis.help.__main__
# conditionally.

from __future__ import unicode_literals

import os
import shutil

import lcg
import pytis
import pytis.form
import pytis.presentation
import pytis.util
from pytis.util import log, OPERATIONAL, translations

from .help import SpecHelpGenerator

_ = translations('pytis-data')


class MarkdownExporter(lcg.MarkdownExporter):
    """Export help pages to Markdown files linked by relative paths.

    The help URIs ('help:spec/...', 'help:pytis/...') are mapped to file paths
    by `MarkdownExporter.filename()` and links between the pages become links
    relative to the directory of the exported page.

    """

    @staticmethod
    def filename(uri):
        """Return the output file path for the help 'uri' relative to the output directory."""
        path = uri.split('#')[0]
        if path.startswith('help:'):
            path = path[5:]
        if path in ('', 'application') or path.startswith('application/'):
            return 'index.md'
        elif path == 'pytis':
            return 'pytis/index.md'
        else:
            return path + '.md'

    def _relative_uri(self, context, uri):
        fragment = uri.split('#', 1)[1:]
        target = self.filename(uri)
        current = os.path.dirname(self.filename(context.node().id()))
        return '#'.join([os.path.relpath(target, current or '.')] + fragment)

    def _uri_node(self, context, node, lang=None):
        return self._relative_uri(context, node.id())

    def _uri_external(self, context, target):
        uri = target.uri()
        if uri.startswith('help:'):
            uri = self._relative_uri(context, uri)
        return uri

    def _uri_resource(self, context, resource):
        # Images are copied to the directory 'img' by MarkdownHelpGenerator.export().
        if resource.uri() is not None:
            return resource.uri()
        current = os.path.dirname(self.filename(context.node().id()))
        return os.path.relpath(os.path.join('img', resource.filename()), current or '.')


class MarkdownHelpGenerator(SpecHelpGenerator):
    """Export the complete application help into a directory of Markdown files.

    The export covers the application menu, help pages of all specifications
    reachable from the menu (including their side forms, codebooks and links)
    and the general Pytis user guide.  It requires a running (headless)
    application, see `pytis.help.__main__`.

    The pages are exported regardless of the access rights of the current
    user and the menu is the union of the menu of the current user and
    `pytis.presentation.Application.help_menu()`.

    """

    def _menu(self):
        return pytis.form.app.help_menu

    def _has_access(self, spec_name):
        return True

    def _description(self, kind, spec_name, identifier, default):
        # The placeholder for missing descriptions is just noise in the export.
        return default or ''

    def _item(self, anchor, title, content, properties=(), spec_name=None):
        # The properties are described by sentences, links to the item itself
        # make no sense in Markdown and the title itself links to the related
        # view (an icon makes no sense in Markdown).
        return lcg.Section(title, lcg.coerce(content), id=anchor,
                           heading=self._spec_link(spec_name, title) if spec_name else None)

    def _field_properties(self, field):
        return ()

    def _details(self, content):
        # Markdown can't collapse content, the details just follow the description.
        return (lcg.p(lcg.strong(_("Details:"))), content)

    def _menu_content(self, items):
        result = []
        for item in items:
            if isinstance(item, pytis.presentation.MenuSeparator):
                continue
            title = item.title.replace('&', '')
            if isinstance(item, pytis.presentation.Menu):
                result.append(lcg.Container((lcg.TextContent(title),
                                             self._menu_content(item.items))))
            else:
                spec_name = self._command_spec_name(item.command)
                result.append(self._spec_link(spec_name, title) if spec_name else title)
        return lcg.ul(result)

    def _menu_spec_names(self, items):
        result = []
        for item in items:
            if isinstance(item, pytis.presentation.Menu):
                result.extend(self._menu_spec_names(item.items))
            elif not isinstance(item, pytis.presentation.MenuSeparator):
                spec_name = self._command_spec_name(item.command)
                if spec_name:
                    result.append(spec_name)
        return result

    def _related_spec_names(self, spec_name):
        try:
            view_spec = pytis.config.resolver.get(spec_name, 'view_spec')
        except pytis.util.ResolverError:
            return []
        names = [b.name() for b in view_spec.bindings()]
        for f in view_spec.fields():
            names.append(f.codebook())
            names.extend(link.name() for link in f.links())
        return [name for name in names if name]

    def _spec_pages(self, spec_names=None):
        # Generate (spec_name, title, content) of the help pages of given
        # specifications or of all specifications reachable from the menu.
        if spec_names is None:
            todo = self._menu_spec_names(self._menu())
            recursive = True
        else:
            todo = list(spec_names)
            recursive = False
        done = set()
        while todo:
            spec_name = todo.pop(0)
            if spec_name in done:
                continue
            done.add(spec_name)
            log(OPERATIONAL, "Generating help of specification:", spec_name)
            title, content = self._spec_help_content(spec_name)
            if content is None:
                continue
            yield spec_name, title, content
            if recursive:
                todo.extend(self._related_spec_names(spec_name))

    def _selected_spec_names(self, spec_names, agenda_names):
        # Return the names of given specifications and of the views of given
        # agendas together with the views directly related to them.
        result = list(spec_names or ())
        for name in agenda_names or ():
            for spec_name in self._agendas().spec_names(name):
                result.append(spec_name)
                result.extend(self._related_spec_names(spec_name))
        return result

    def agenda_names(self):
        """Return the names of the agendas of the application (see `Agendas`)."""
        return self._agendas().names()

    def references(self, spec_names=None, agenda_names=None):
        """Return the references found in the help texts of given specifications.

        Arguments:
          spec_names (Sequence[str]): Check only the help texts of given
            specifications.
          agenda_names (Sequence[str]): Check only given agendas and the help
            texts of their views and of the views directly related to them
            (together with 'spec_names' if given).  All agendas and all
            specifications reachable from the menu are checked when both
            'spec_names' and 'agenda_names' are None.

        Returns a list of pairs (spec_name, reference), see
        'References.references()'.  The references found in the agendas are
        included with the name of the agenda file (such as
        'help/statements.txt') in place of 'spec_name'.

        """
        if spec_names is None and agenda_names is None:
            pages = self._spec_pages()
        else:
            pages = self._spec_pages(self._selected_spec_names(spec_names, agenda_names))
        for spec_name, title, content in pages:
            pass
        result = self._references.references()
        if spec_names is None and agenda_names is None:
            result += self._agendas().references()
        elif agenda_names:
            result += self._agendas().references(agenda_names)
        return result

    def unassigned(self):
        """Return the names of the views of the menu which belong to no agenda.

        Only the views opened directly by the menu items are checked.  The
        result is empty when the application has no agendas.

        """
        agendas = self._agendas()
        if not agendas.names():
            return []
        spec_names = self._menu_spec_names(self._menu())
        return [name for i, name in enumerate(spec_names)
                if name not in spec_names[:i] and not agendas.agendas(name)]

    def unindexed(self):
        """Return the names of the agendas not referred from the index of agendas."""
        return self._agendas().unindexed()

    def _dump(self, exporter, directory, node, lang):
        exporter.dump(node, directory, filename=exporter.filename(node.id()), variant=lang)

    def export(self, directory, spec_names=None, agenda_names=None, lang=None):
        """Export the help into Markdown files in 'directory'.

        Arguments:
          directory (str): Output directory, created when it does not exist.
          spec_names (Sequence[str]): Export only the help pages of given
            specifications.
          agenda_names (Sequence[str]): Export only the pages of given agendas
            and the help pages of their views and of the views directly
            related to them (together with 'spec_names' if given).  The whole
            help is exported when both 'spec_names' and 'agenda_names' are
            None.
          lang (str): Language of the output, the current environment language
            by default.

        """
        if lang is None:
            lang = pytis.util.environment_language()
        exporter = MarkdownExporter(translations=pytis.util.translation_path())

        def dump(node):
            self._dump(exporter, directory, node, lang)
            for child in node.children():
                dump(child)
        if spec_names is None and agenda_names is None:
            content = self._menu_content(self._menu())
            agendas = self._agenda_nodes()
            if agendas:
                # The introduction (or the list of the agendas) precedes the menu.
                content = (
                    self._agendas().index_content() or
                    lcg.ul([lcg.link(node.id(), node.title()) for node in agendas]),
                    lcg.Section(_("Application menu"), content),
                )
            self._dump(exporter, directory, self.ContentNode(
                'help:application', title=_("%s application help") % pytis.config.application_name,
                content=content, resource_provider=self._resource_provider,
            ), lang)
            for node in agendas:
                self._dump(exporter, directory, node, lang)
            dump(self._pytis_help_nodes())
            pages = self._spec_pages()
        else:
            if agenda_names:
                for node in self._agenda_nodes():
                    if node.id()[len('help:agenda/'):] in agenda_names:
                        self._dump(exporter, directory, node, lang)
            pages = self._spec_pages(self._selected_spec_names(spec_names, agenda_names))
        for spec_name, title, content in pages:
            self._dump(exporter, directory, self.ContentNode(
                'help:spec/' + spec_name, title=title, content=content,
                resource_provider=self._resource_provider,
            ), lang)
        for image in self._resource_provider.resources(lcg.Image):
            if image.src_file():
                if not os.path.isdir(os.path.join(directory, 'img')):
                    os.makedirs(os.path.join(directory, 'img'))
                shutil.copy(image.src_file(), os.path.join(directory, 'img', image.filename()))
