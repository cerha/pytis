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

"""Export of the help of a Pytis application into static HTML files.

The exported pages look the same as in the help browser of the application
and may be browsed by any web browser without running the application.  The
export is used by `python -m pytis.help`.

"""

from __future__ import unicode_literals

import io
import os
import posixpath

import pytis.util

from .help import HelpExporter, help_generator


class StaticHelpExporter(HelpExporter):
    """Export help pages to static HTML files linked by relative paths.

    The help URIs are mapped to file paths by `StaticHelpExporter.filename()`
    and links between the pages become links relative to the directory of the
    exported page.  The resources used by the pages (style sheets, scripts,
    images) are recorded during the export to be written into the directory
    `RESOURCE_DIR` by `export_html()`.

    """

    RESOURCE_DIR = '_resources'
    """Directory of the resources relative to the output directory."""

    def __init__(self, page_uri, **kwargs):
        """Arguments:

          page_uri (Callable[[str], str]): Function returning the URI of the
            page displaying given help URI (see `HelpGenerator.page_uri()`).
          kwargs: Passed to the parent class constructor.

        """
        self._page_uri = page_uri
        self._targets = []
        self._resources = {}
        super(StaticHelpExporter, self).__init__(resource_base_uri='', **kwargs)

    @staticmethod
    def filename(uri):
        """Return the output file path of the help page 'uri' relative to the output directory."""
        assert uri.startswith('help:'), uri
        path = uri.split('#')[0][5:]
        return 'index.html' if path in ('', 'application') else path + '.html'

    def _head(self, context):
        # The browser of the application gets the encoding with the document,
        # static files must declare it.
        meta = self._generator.meta(http_equiv='Content-Type', content='text/html; charset=utf-8')
        return [meta] + super(StaticHelpExporter, self)._head(context)

    def _relative_uri(self, context, path):
        current = posixpath.dirname(self.filename(context.node().id()))
        return posixpath.relpath(path, current or '.')

    def _help_uri(self, context, uri):
        page = self._page_uri(uri)
        self._targets.append(page)
        fragment = uri.split('#', 1)[1:]
        return '#'.join([self._relative_uri(context, self.filename(page))] + fragment)

    def _uri_node(self, context, node, lang=None):
        return self._help_uri(context, node.id())

    def _uri_external(self, context, target):
        uri = target.uri()
        scheme = uri.split(':', 1)[0]
        if scheme == 'help':
            return self._help_uri(context, uri)
        elif scheme in ('form', 'call'):
            # Opening forms and calling procedures only works in the
            # application, the link is exported without the target.
            return None
        else:
            return uri

    def _uri_resource(self, context, resource):
        if resource.uri() is not None:
            return resource.uri()
        path = posixpath.join(self.RESOURCE_DIR, *[x for x in (resource.SUBDIR,
                                                               resource.filename()) if x])
        self._resources[path] = resource
        return self._relative_uri(context, path)

    def targets(self):
        """Return the page URIs linked since the last call and forget them."""
        targets, self._targets = self._targets, []
        return targets

    def resources(self):
        """Return the resources used by the exported pages as (path, resource) pairs.

        The path is relative to the output directory.

        """
        return sorted(self._resources.items())


def _write(directory, path, data):
    filename = os.path.join(directory, *path.split('/'))
    if not os.path.isdir(os.path.dirname(filename)):
        os.makedirs(os.path.dirname(filename))
    with io.open(filename, 'wb') as f:
        f.write(data)


def export_html(directory, lang=None, generator=None):
    """Export the whole help into static HTML files in 'directory'.

    Arguments:
      directory (str): Output directory, created when it does not exist.
      lang (str): Language of the output, the current environment language by
        default.
      generator (HelpGenerator): The generator of the help pages, the
        generator of the help browser of the application (`help_generator()`)
        by default, which generates the help of the current user (the menu
        and the access rights).  `CompleteHelpGenerator` generates the
        complete help regardless of the current user.

    All pages of the help menu are exported together with all pages linked
    from them (such as the help pages of the views of the application).
    'index.html' is the help of the application.

    Returns the list of the missing pages linked from the help as pairs (URI of
    the page containing the link, URI of the missing page).

    """
    if lang is None:
        lang = pytis.util.environment_language()
    if generator is None:
        generator = help_generator()
    exporter = StaticHelpExporter(generator.page_uri,
                                  translations=pytis.util.translation_path())
    root = generator.help_page('help:application').root()
    pending = [(None, node.id()) for node in root.linear() if node is not root]
    exported = set()
    missing = []
    while pending:
        source, uri = pending.pop(0)
        if uri in exported:
            continue
        exported.add(uri)
        node = generator.help_page(uri)
        if node.id() != uri:
            missing.append((source, uri))
            continue
        context = exporter.context(node, lang)
        html = context.localize(exporter.export(context))
        _write(directory, exporter.filename(uri), html.encode('utf-8'))
        pending.extend((uri, target) for target in exporter.targets())
    for path, resource in exporter.resources():
        data = resource.get()
        if data is not None:
            _write(directory, path, data)
    return missing
